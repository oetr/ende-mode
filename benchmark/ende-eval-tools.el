;;; ende-eval-tools.el --- Repository Q&A solver tools -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; ROOT is a prefiltered, immutable export, never a checkout or harness
;; directory.  The supervisor owns export construction and Bash execution.
;; Nothing here registers tools in the ordinary Ende runtime.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ende-tools)
(require 'ende-transport)

(defconst ende-eval-tools--native '(search_project read_file))
(defconst ende-eval-tools--query-bytes 512)
(defconst ende-eval-tools--glob-bytes 256)
(defconst ende-eval-tools--context-lines 20)
(defconst ende-eval-tools--read-lines 500)
(defvar ende-eval-tools--rg-timeout 5)
(defvar ende-eval-tools--native-timeout 30)
(defvar ende-eval-tools--limit nil "Whole-reply UTF-8 byte budget for this call.")

(defun ende-eval-tools--wait (start seconds)
  "Run START with delivery and cancellation-registration callbacks for SECONDS."
  (let ((deadline (+ (float-time) seconds)) done value failure cancel)
    (unwind-protect
        (progn
          (funcall start (lambda (reply err) (setq value reply failure err done t))
                   (lambda (function) (setq cancel function)))
          (while (and (not done) (< (float-time) deadline))
            (accept-process-output nil 0.025))
          (unless done (error "Tool timed out"))
          (when failure (error "%s" failure))
          value)
      (when cancel (funcall cancel)))))

(defun ende-eval-tools--call-native (tool args root)
  "Run the actual Ende TOOL with ARGS and the sole file grant ROOT."
  (when (< ende-eval-tools--limit 12) (error "Too few bytes for an Ende JSON reply"))
  (let ((ende-tools-max-browse-output-bytes ende-eval-tools--limit)
        (ende-tools-max-search-output-bytes nil)
        (call (list :id "eval" :name (symbol-name tool) :arguments (json-serialize args)))
        (config (list :root root :active-tools (list tool)
                      :tool-resources (list (list tool 'export))
                      :resources '((export :type file :include-regexps (".*"))))))
    (ende-eval-tools--wait
     (lambda (deliver register)
       (let ((ende-tools--register-cancellation-function register))
         (ende-tools-call-async call config (lambda (reply) (funcall deliver reply nil)))))
     ende-eval-tools--native-timeout)))

(defun ende-eval-tools--escape-path (path)
  "Escape record delimiters and literal percent in PATH, leaving slashes intact."
  (replace-regexp-in-string "[%:\r\n]" (lambda (s) (format "%%%02X" (aref s 0))) path t t))

(defun ende-eval-tools--rows (produce empty)
  "Render PRODUCE's (path line text) records, or EMPTY when there are none.
PRODUCE receives an emitter and returns non-nil for truncated input.  Never
present a partial source line as a record, even on a multibyte boundary."
  (let* ((used 0) rows
         (cut (catch 'full
                (funcall
                 produce
                 (lambda (path line text)
                   (let* ((row (ende-browse-unicode-text
                                (format "%s:%d:%s\n" (ende-eval-tools--escape-path path) line text)))
                          (size (string-bytes row)))
                     (when (> (+ used size) ende-eval-tools--limit) (throw 'full t))
                     (cl-incf used size)
                     (push row rows)))))))
    (when cut
      (let ((marker (ende-transport-byte-prefix "[truncated]\n" ende-eval-tools--limit)))
        (while (> (+ used (string-bytes marker)) ende-eval-tools--limit)
          (cl-decf used (string-bytes (pop rows))))
        (push marker rows)))
    (if rows (apply #'concat (nreverse rows))
      (ende-transport-byte-prefix empty ende-eval-tools--limit))))

(defun ende-eval-tools--bounded-pattern (value name max-bytes)
  "Check VALUE is a nonempty single-line NAME within MAX-BYTES."
  (unless (and (stringp value) (not (string-empty-p value))
               (<= (string-bytes value) max-bytes) (not (string-match-p "[\0\r\n]" value)))
    (error "%s must be a nonempty single line of at most %d UTF-8 bytes" name max-bytes))
  value)

(defun ende-eval-tools--rg-program (root)
  "Find rg only in trusted absolute local executable directories outside ROOT."
  ;; A symlink named rg in the export could choose an unrelated system
  ;; program.  Check the search directory, not just the executable's target.
  (let* ((exec-path (cl-remove-if-not
                     (lambda (dir)
                       (and (stringp dir) (file-name-absolute-p dir) (not (file-remote-p dir))
                            (not (string-prefix-p root (file-name-as-directory (expand-file-name dir))))
                            (not (file-in-directory-p dir root))))
                     exec-path))
         ;; A nil search path can fall back to `default-directory'.
         (program (and exec-path (executable-find "rg"))))
    (unless (and program (file-name-absolute-p program)
                 (not (file-in-directory-p (file-name-directory program) root))
                 (not (file-in-directory-p program root)))
      (error "A trusted rg executable outside the export is required"))
    (file-truename program)))

(defun ende-eval-tools--rg-rows (output truncated emit)
  "Emit records from rg's PATH NUL NUMBER DELIMITER TEXT LF in OUTPUT.
TRUNCATED means the bounded capture may end mid-record."
  (let ((pos 0))
    (catch 'partial
      (while (< pos (length output))
        (let* ((nul (string-search "\0" output pos))
               (start (and nul (1+ nul)))
               (lf (and start (string-search "\n" output start))))
          (unless lf
            (if truncated (throw 'partial t) (error "Incomplete rg record")))
          (unless (and (string-match "\\([0-9]+\\)[:-]" output start)
                       (= (match-beginning 0) start) (<= (match-end 0) lf))
            (error "Invalid rg line number"))
          (let ((line (string-to-number (match-string 1 output)))
                (text (substring output (match-end 0) lf)))
            (funcall emit (string-remove-prefix "./" (substring output pos nul))
                     line (string-remove-suffix "\r" text)))
          (setq pos (1+ lf))))
      truncated)))

(defun ende-eval-tools--rg (args root)
  "Search ROOT by direct, fixed rg argv constructed from ARGS."
  (ende-tools--assert-properties args '("query" "glob" "context") "rg")
  (let ((query (ende-eval-tools--bounded-pattern (alist-get 'query args) "query"
                                                ende-eval-tools--query-bytes))
        (glob (alist-get 'glob args)) (context (alist-get 'context args)))
    (unless (memq glob '(nil :null))
      (ende-eval-tools--bounded-pattern glob "glob" ende-eval-tools--glob-bytes))
    (when (memq context '(nil :null)) (setq context 0))
    (unless (and (natnump context) (<= context ende-eval-tools--context-lines))
      (error "context must be from 0 to %d" ende-eval-tools--context-lines))
    (let* ((argv (append (list (ende-eval-tools--rg-program root)
                               "--no-config" "--no-ignore" "--hidden" "--no-follow" "--text"
                               "--sort=path" "--no-heading" "--color=never" "--with-filename"
                               "--line-number" "--null" "--no-context-separator"
                               (format "--context=%d" context))
                         (unless (memq glob '(nil :null)) (list (concat "--glob=" glob)))
                         (list (concat "--regexp=" query) "--" ".")))
           (process-environment '("LC_ALL=C"))
           (result (ende-eval-tools--wait
                    (lambda (deliver register)
                      ;; This direct-argv primitive bounds *both* captured streams,
                      ;; installs a deadline and kills the process group on cancel.
                      (ende-tools--run-host-command-process argv root ende-eval-tools--rg-timeout deliver register))
                    ende-eval-tools--rg-timeout)))
      (pcase (plist-get result :exit_code)
        ((or 0 1)
         (ende-eval-tools--rows
          (apply-partially #'ende-eval-tools--rg-rows (plist-get result :stdout)
                           (eq t (plist-get result :stdout_truncated)))
          "[no matches]\n"))
        (124 (error "rg timed out"))
        (_ (error "rg failed: %s" (plist-get result :stderr)))))))

(defun ende-eval-tools--line-read (args root)
  "Read the requested inclusive line range in a plain file below ROOT."
  (ende-tools--assert-properties args '("path" "start_line" "end_line") "line_read")
  (let ((path (ende-tools--required-string args "path"))
        (start (alist-get 'start_line args)) (end (alist-get 'end_line args)))
    (unless (and (integerp start) (integerp end) (<= 1 start end)
                 (< (- end start) ende-eval-tools--read-lines))
      (error "Require 1 <= start_line <= end_line, at most %d lines" ende-eval-tools--read-lines))
    (when (or (string-search "\0" path) (file-name-absolute-p path) (file-remote-p path)
              (not (string-prefix-p root (expand-file-name path root))))
      (error "line_read requires a path relative to the export"))
    (let* ((file (ende-project-assert-readable-file (ende-project-path path root)))
           (relative (file-relative-name file root)))
      (ende-browse-with-file-buffer (coding file)
        (ende-browse-insert-window file (file-attribute-size (file-attributes file)) coding
                                   start 0 ende-eval-tools--limit (1+ (- end start)))
        (ende-eval-tools--rows
         (lambda (emit)
           (cl-loop for line from start to end until (eobp) do
                    (funcall emit relative line (buffer-substring-no-properties (point) (line-end-position)))
                    (forward-line 1))
           nil)
         "[no lines]\n")))))

(defun ende-eval-tools--supervisor-only (_args _root)
  (error "bash is available only through the isolated host supervisor"))

(defun ende-eval-tools--rg-schema (_config api)
  (let ((schema (ende-tools--schema-object
                 `((:query . ((:type . "string") (:minLength . 1) (:maxLength . ,ende-eval-tools--query-bytes)))
                   (:glob . ((:type . ["string" "null"]) (:minLength . 1) (:maxLength . ,ende-eval-tools--glob-bytes)))
                   (:context . ((:type . ["integer" "null"]) (:minimum . 0) (:maximum . ,ende-eval-tools--context-lines)))))))
    (unless (eq api 'openai-responses) (setf (alist-get :required schema) ["query"]))
    schema))

(defconst ende-eval-tools--restricted
  (let (ende-tools--registry)
    (ende-tool-register
     'rg (concat "Search the export for a ripgrep regexp (case-sensitive by default, not PCRE), up to 512 UTF-8 bytes. "
                 "Optionally filter by one glob (256 bytes) and include symmetric context (0–20 lines); null uses defaults. "
                 "Each match or context line is path:line:text, with %, colon, CR and LF percent-escaped in paths. "
                 "[truncated] means complete records were omitted.")
     #'ende-eval-tools--rg-schema #'ende-eval-tools--rg)
    (ende-tool-register
     'line_read (concat "Read an inclusive, 1-based range of at most 500 lines in a plain export-relative file. "
                        "Pass the original path, not its percent-escaped spelling. "
                        "Returns path:line:text records, with %, colon, CR and LF percent-escaped in paths. "
                        "[truncated] means complete records were omitted.")
     (ende-tools--schema-object '((:path . ((:type . "string") (:minLength . 1)))
                                  (:start_line . ((:type . "integer") (:minimum . 1)))
                                  (:end_line . ((:type . "integer") (:minimum . 1)))))
     #'ende-eval-tools--line-read)
    (ende-tool-register
     'bash (concat "Run a Bash command in the supervisor's isolated container over the read-only export. "
                   "For replayable source evidence, emit relative path:1-based-line:original text, without headings or colors. "
                   "For ordinary names use rg -Hn --no-heading --color=never -e PATTERN -- FILE. "
                   "If a path contains %, colon, CR or LF, encode those as %25, %3A, %0D or %0A in its output field.")
     (ende-tools--schema-object '((:command . ((:type . "string") (:minLength . 1)))))
     #'ende-eval-tools--supervisor-only)
    ende-tools--registry)
  "Eval-only registrations; Bash has a schema but no solver-side executor.")

(defun ende-eval-tools--entry (name)
  (assq name (if (memq name ende-eval-tools--native) ende-tools--registry ende-eval-tools--restricted)))

(defun ende-eval-tools-known-p (symbol)
  "Return non-nil if SYMBOL is a tool the eval can offer in a workflow."
  (and (ende-eval-tools--entry symbol) t))

(defun ende-eval-tools-menu (tools api)
  "Return a list of provider-neutral tool definitions for ordered TOOLS and API.
Use as Ende's profile :tool-definitions (wire field :tools).  TOOLS must be a
list of distinct catalog symbols.  No internal or always-on tools are added."
  (unless (and (proper-list-p tools) (= (length tools) (length (delete-dups (copy-sequence tools)))))
    (error "Expected a list of distinct eval tool symbols"))
  (let ((ende-tools--registry
         (mapcar (lambda (name) (or (ende-eval-tools--entry name) (error "Unknown eval tool: %S" name)))
                 tools)))
    (ende-tool-definitions nil t api)))

(defun ende-eval-tools--failure (caught)
  (let* ((message (ende-browse-unicode-text (ende-bounded-single-line (error-message-string caught) 512 t)))
         (json (json-serialize `((ok . :false) (error . ,message)))))
    (cond ((<= (string-bytes json) ende-eval-tools--limit) json)
          ((>= ende-eval-tools--limit 12) "{\"ok\":false}")
          (t (ende-transport-byte-prefix "[error]" ende-eval-tools--limit)))))

(defun ende-eval-tools-run (tool args root max-bytes)
  "Return TOOL's exact reply string to ARGS on ROOT within MAX-BYTES UTF-8 bytes.
ARGS is a JSON object as a symbol-key alist with vector arrays, :null and
:false.  ROOT must be the same immutable eligible export for every workflow.
MAX-BYTES is a nonnegative integer.  Native replies are Ende's JSON.  rg and
line_read return path:line:text records ending in LF, or the status lines
[truncated], [no matches], or [no lines].  Split records on the first two
colons; decode %25/%3A/%0D/%0A in paths in one pass.  Status lines are
shortened for tiny budgets.  Worker failures are JSON when at least 12 bytes
fit, otherwise a bounded prefix of [error].  Bash is never executed.
The caller must separately enforce membership in the selected workflow."
  (unless (natnump max-bytes) (error "MAX-BYTES must be a nonnegative integer"))
  (let ((ende-eval-tools--limit max-bytes)
        ;; Eligibility was applied once at export.  An ambient project filter
        ;; would silently change the corpus for just the native tools.
        (ende-project-excluded-path-patterns nil))
    (condition-case caught
        (let ((entry (or (ende-eval-tools--entry tool) (error "Unknown eval tool"))))
          (when (eq tool 'bash) (ende-eval-tools--supervisor-only args root))
          (unless (and (proper-list-p args)
                       (cl-every (lambda (pair) (and (consp pair) (symbolp (car pair)))) args))
            (error "Expected a JSON object with symbol keys"))
          (unless (and (stringp root) (file-name-absolute-p root) (not (file-remote-p root)))
            (error "Expected a local absolute export root"))
          (let* ((root (ende-project-normalize-root root))
                 (reply (if (memq tool ende-eval-tools--native)
                            (ende-eval-tools--call-native tool args root)
                          (funcall (ende-tool-handler (cdr entry)) args root))))
            (if (<= (string-bytes reply) max-bytes) reply (error "Reply exceeds byte limit"))))
      (error (ende-eval-tools--failure caught)))))

(provide 'ende-eval-tools)
;;; ende-eval-tools.el ends here
