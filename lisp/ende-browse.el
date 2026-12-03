;;; ende-browse.el --- Bounded text windows on disk -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Read decoded text from regular files without retaining skipped lines or
;; materializing the rest of the file.  Callers own authorization and stat checks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-worker)

(defconst ende-browse--chunk-bytes 32768
  "Raw bytes per disk read.  A few trailing bytes can carry into the next read.")

(defconst ende-browse--non-scalar "[^\0-\uD7FF\uE000-\U0010FFFF]"
  "Match an Emacs raw byte, surrogate or other non-Unicode character.")

(defun ende-browse-unicode-text (text)
  "Return TEXT with one replacement scalar per non-Unicode character.
This preserves character positions while giving JSON a valid text value."
  (if (string-match-p ende-browse--non-scalar text)
      (replace-regexp-in-string ende-browse--non-scalar "�" text t t)
    text))

(defun ende-browse--utf8-end (bytes)
  "Return the end of BYTES before any incomplete trailing UTF-8 character."
  (let* ((end (length bytes)) (i (1- end)))
    (while (and (> i 0) (<= #x80 (aref bytes i) #xbf) (< (- end i) 4))
      (cl-decf i))
    (let* ((lead (aref bytes i))
           (width (cond ((<= #xc2 lead #xdf) 2) ((<= #xe0 lead #xef) 3)
                        ((<= #xf0 lead #xf4) 4) (t 1))))
      (if (< (- end i) width) i end))))

(defun ende-browse--utf16-end (bytes endian)
  "Return the end of complete UTF-16 characters in nonfinal BYTES of ENDIAN."
  (let ((end (* 2 (/ (length bytes) 2))))
    (if (zerop end) 0
      (let* ((a (aref bytes (- end 2))) (b (aref bytes (1- end)))
             (unit (if (eq endian 'little) (+ a (ash b 8)) (+ (ash a 8) b))))
        (if (<= #xd800 unit #xdbff) (- end 2) end)))))

(defun ende-browse-plain-bytes (path &optional beg end)
  "Read literal bytes BEG..END of an already checked, plain local PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; Do not re-enable a global content handler disabled in the caller.
    (let ((file-name-handler-alist nil))
      (insert-file-contents-literally path nil beg end))
    (buffer-string)))

(defun ende-browse--block-reader (path size)
  "Return a reader of successive (BYTES . FINAL) blocks of plain PATH of SIZE."
  (let ((pos 0))
    (lambda ()
      (let* ((end (min size (+ pos ende-browse--chunk-bytes)))
             (bytes (ende-browse-plain-bytes path pos end)))
        (cl-incf pos (length bytes))
        (unless (= pos end) (error "Source changed while reading"))
        (cons bytes (= pos size))))))

(defun ende-browse--map-stateful (coding block next visit)
  "Decode BLOCK and subsequent blocks from NEXT continuously with CODING.
Emacs process decoders retain shift/designation state across reads.  The
relay only echoes bytes; it never opens the file or collects its contents."
  (let ((destination (current-buffer)) (more t))
    (with-temp-buffer
      (let* ((default-directory exec-directory)
             (process-adaptive-read-buffering nil)
             (cat (executable-find "cat"))
             (wait (if cat 0.05 ende-worker--startup-timeout))
             ;; Without cat, the executing Emacs can echo each bounded
             ;; string using the existing worker printer and Lisp reader.
             (command (if cat (list cat)
                        (list (expand-file-name invocation-name invocation-directory)
                              "-Q" "--batch" "--eval"
                              (prin1-to-string
                               '(progn
                                  (set-binary-mode 'stdout t)
                                  (condition-case nil
                                      (while t (send-string-to-terminal
                                                (read (read-from-minibuffer "" nil nil nil t))))
                                    (end-of-file nil)))))))
             (process (make-process :name "ende-browse-decoder" :buffer (current-buffer)
                                    :command command :connection-type 'pipe :noquery t
                                    :coding (cons coding 'binary) :sentinel #'ignore)))
        (unwind-protect
            (while (and block more)
              (process-send-string process (if cat (car block) (ende-worker--print (car block))))
              (if (cdr block)
                  (progn (process-send-eof process)
                         (while (accept-process-output process nil nil t))
                         (unless (zerop (process-exit-status process))
                           (error "Browse decoder relay failed")))
                ;; Allow the fallback Emacs to start before fetching another
                ;; block.  A block of control bytes may emit no text.
                (when (zerop (buffer-size)) (accept-process-output process wait nil t))
                (setq wait 0.05)
                (while (accept-process-output process 0 nil t)))
              (let ((text (buffer-string)))
                (erase-buffer)
                (setq more (with-current-buffer destination (funcall visit text))))
              (setq block (and more (not (cdr block)) (funcall next))))
          (delete-process process))))))

(defun ende-browse-canonical-coding (coding)
  "Return CODING without host-specific aliases, retaining its EOL convention."
  (when (and coding (coding-system-p coding))
    (let ((base (coding-system-base coding)) (eol (coding-system-eol-type coding)))
      (if (integerp eol) (coding-system-change-eol-conversion base eol) base))))

(defun ende-browse-file-codings ()
  "Return data-only filename coding hints suitable for a browsing worker.
Do not invoke detectors that may themselves open or inspect an entire file."
  (cl-loop for (regexp . value) in file-coding-system-alist
           for coding = (ende-browse-canonical-coding (if (consp value) (car value) value))
           when (and (stringp regexp) coding)
           collect (cons regexp coding)))

(defun ende-browse--coding-definition (coding)
  "Describe CODING if a worker can define it using only declarative properties."
  (let ((base (coding-system-base coding)))
    (when (and (memq (coding-system-get base :coding-type) '(charset utf-8 utf-16 raw-text))
               (not (cl-some (lambda (key) (coding-system-get base key))
                             '(:decode-translation-table :encode-translation-table
                               :post-read-conversion :pre-write-conversion)))
               (not (consp (coding-system-get base :bom))))
      (cons coding (cons base (cl-loop for key in '(:coding-type :mnemonic :charset-list :ascii-compatible-p
                                                    :for-unibyte :default-char :bom :endian :eol-type)
                                       for value = (coding-system-get base key)
                                       when value append (list key value)))))))

(defun ende-browse-worker-bindings (&optional write-coding)
  "Capture browsing settings as worker data, including WRITE-CODING if needed."
  (let* ((codings (ende-browse-file-codings))
         (read (ende-browse-canonical-coding coding-system-for-read))
         (write (ende-browse-canonical-coding write-coding))
         (priorities (mapcar #'ende-browse-canonical-coding (coding-system-priority-list)))
         (names (delq nil (delete-dups (append (list read write) (mapcar #'cdr codings) priorities nil)))))
    (list (cons 'ende-browse--worker-rules
                (list :codings codings :read read :write write :priorities priorities
                      :definitions (delq nil (mapcar #'ende-browse--coding-definition names))
                      :syntax (unless (eq (syntax-table) (standard-syntax-table)) (syntax-table))
                      :case (unless (eq (current-case-table) (standard-case-table)) (current-case-table))
                      :category (unless (eq (category-table) (standard-category-table)) (category-table))
                      :fold case-fold-search :spaces search-spaces-regexp
                      ;; Send the active content rules, never the handler functions.
                      :handlers (cl-loop for (re . handler) in file-name-handler-alist
                                         for ops = (and (symbolp handler) (get handler 'operations))
                                         when (and (stringp re) handler (or (null ops) (memq 'insert-file-contents ops))
                                                   (not (and (eq inhibit-file-name-operation 'insert-file-contents)
                                                             (memq handler inhibit-file-name-handlers))))
                                         collect (cons re t)))))))

(defvar ende-browse--worker-rules nil
  "Host filename rules and their matching environment for a browsing worker.")

;; On-disk workers can be newer than the running Emacs that starts them.
(defvar ende-browse--worker-priorities nil)
(defvar ende-browse--host-handlers nil)

(defun ende-browse--legacy-worker-rules ()
  "Recover file rules from a pre-snapshot request, or request a host reload."
  (when ende-browse--worker-priorities
    ;; Such a host sent the regexps but not the tables that these constructs
    ;; need.  It also did not send definitions for its own coding systems;
    ;; `ende-browse--require-coding' will reject those if actually selected.
    (when (cl-some (lambda (rule)
                     (string-match-p (rx (or (seq "\\" (any "wWsSbBcC<>_"))
                                             "[:word:]" "[:space:]" " ")) (car rule)))
                   (append file-coding-system-alist ende-browse--host-handlers))
      (error "Reload Ende to send caller-local browsing filename rules to the worker"))
    (list :codings file-coding-system-alist :read coding-system-for-read :write coding-system-for-write
          :priorities ende-browse--worker-priorities :handlers ende-browse--host-handlers :fold case-fold-search)))

(defvar ende-browse--rule-buffer nil
  "Worker buffer used only for matching the host's browsing filename rules.")

(defun ende-browse--require-coding (coding)
  "Return CODING, restoring its host definition in the worker if necessary."
  (unless (coding-system-p coding)
    (when-let* ((definition (assq coding (plist-get ende-browse--worker-rules :definitions))))
      ;; A referenced charset may itself exist only in the host.  Never
      ;; silently turn this hint into automatic detection or a different EOL.
      (ignore-errors (apply #'define-coding-system (cadr definition) "Host browsing coding." (cddr definition))))
    (unless (coding-system-p coding) (error "Unsupported host coding system in browsing worker: %s" coding)))
  coding)

(defun ende-browse-handled-file-p (path)
  "Return non-nil if browsing PATH could invoke a content handler."
  (if (not ende-browse--rule-buffer) (find-file-name-handler path 'insert-file-contents)
    (with-current-buffer ende-browse--rule-buffer
      (let ((file-name-handler-alist (plist-get ende-browse--worker-rules :handlers)))
        (find-file-name-handler path 'insert-file-contents)))))

(defun ende-browse-assert-plain-file (path)
  "Reject PATH if a handler could transform unbounded content before slicing."
  (when (ende-browse-handled-file-p path)
    (error "Unsupported file content handler for %s" path)))

(defun ende-browse--plain-file-coding (path)
  "Check that PATH is plain and resolve its coding hint, or `undecided'."
  (ende-browse-assert-plain-file path)
  (with-current-buffer (or ende-browse--rule-buffer (current-buffer))
    (ende-browse--require-coding
     (or (if ende-browse--rule-buffer (plist-get ende-browse--worker-rules :read)
           (ende-browse-canonical-coding coding-system-for-read))
         (assoc-default path (if ende-browse--rule-buffer (plist-get ende-browse--worker-rules :codings)
                               (ende-browse-file-codings)) #'string-match-p)
         'undecided))))

(cl-defmacro ende-browse-with-file-buffer ((coding path) &body body)
  "Check plain PATH and bind CODING before running BODY in a temporary buffer."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(let ((,coding (ende-browse--plain-file-coding ,path)))
     (with-temp-buffer ,@body)))

(defun ende-browse-call-with-worker-settings (function &rest arguments)
  "Call FUNCTION with ARGUMENTS under the captured browsing settings."
  (let ((ende-browse--worker-rules (or ende-browse--worker-rules (ende-browse--legacy-worker-rules)))
        (caller (current-buffer)))
    (if (not ende-browse--worker-rules) (apply function arguments)
      (with-temp-buffer
        (when-let* ((table (plist-get ende-browse--worker-rules :syntax))) (set-syntax-table table))
        (when-let* ((table (plist-get ende-browse--worker-rules :case))) (set-case-table table))
        (when-let* ((table (plist-get ende-browse--worker-rules :category))) (set-category-table table))
        (setq-local case-fold-search (plist-get ende-browse--worker-rules :fold)
                    search-spaces-regexp (plist-get ende-browse--worker-rules :spaces))
        (let ((ende-browse--rule-buffer (current-buffer)))
          ;; Do not change the tables used for path authorization or text search.
          (with-current-buffer caller
            (let ((coding-system-for-write (ende-browse--require-coding (plist-get ende-browse--worker-rules :write)))
                  (priorities (mapcar #'ende-browse--require-coding (plist-get ende-browse--worker-rules :priorities))))
              (with-coding-priority priorities (apply function arguments)))))))))

(defun ende-browse--sample-coding (bytes final hint)
  "Choose a character coding from HINT, a BOM or the first block BYTES.
FINAL means BYTES ends at EOF.  Ambiguous ASCII defaults to UTF-8."
  (cond ((string-prefix-p (unibyte-string #xff #xfe) bytes) 'utf-16le-with-signature)
        ((string-prefix-p (unibyte-string #xfe #xff) bytes) 'utf-16be-with-signature)
        ((string-prefix-p (unibyte-string #xef #xbb #xbf) bytes) 'utf-8-with-signature)
        ((and hint (not (eq (coding-system-get hint :coding-type) 'undecided))) hint)
        (t (let ((sample (if (or final (zerop (length bytes))) bytes
                           (substring bytes 0 (ende-browse--utf8-end bytes)))))
             ;; Terminals also emit ESC ( B to reset to ASCII.  Only count
             ;; another designation if its final byte is in the sample.
             (when (and (string-search "\e" sample)
                        (not (string-match-p "\e[()$*+,-./][ -/]*[0-~]"
                                             (string-replace "\e(B" "\n" sample))))
               (setq sample (string-replace "\e" " " sample)))
             (let ((detected (detect-coding-string sample t)))
               (if (eq (coding-system-get detected :coding-type) 'undecided)
                   'utf-8 detected))))))

(defun ende-browse--sample-eol (text final)
  "Choose an EOL rule once from decoded TEXT; FINAL means it ends at EOF.
A mixed sample follows Unix rules.  Without any complete terminator, use
universal newlines rather than allowing a later block to change the rule."
  (when (and (not final) (string-suffix-p "\r" text)) (setq text (substring text 0 -1)))
  (cond ((string-search "\r\n" text)
         (if (string-match-p "[\r\n]" (string-replace "\r\n" "" text)) 0 1))
        ((string-search "\n" text) 0)
        ((string-search "\r" text) 2)
        (t 'universal)))

(defun ende-browse--map-blocks (coding block next visit)
  "Decode BLOCK and blocks from NEXT with fixed CODING, passing text to VISIT."
  (let ((type (coding-system-get coding :coding-type))
        (endian (coding-system-get coding :endian)) carry)
    (if (not (or (memq type '(raw-text utf-8 utf-16))
                 (and (eq type 'charset)
                      (cl-every (lambda (set) (= (charset-dimension set) 1))
                                (coding-system-get coding :charset-list)))))
        (ende-browse--map-stateful coding block next visit)
      (while block
        (let* ((bytes (if carry (concat carry (car block)) (car block)))
               (cut (cond ((cdr block) (length bytes))
                          (endian (ende-browse--utf16-end bytes endian))
                          ((eq type 'utf-8) (ende-browse--utf8-end bytes))
                          (t (length bytes))))
               (text (decode-coding-string (substring bytes 0 cut) coding)))
          (setq carry (and (< cut (length bytes)) (substring bytes cut))
                ;; Consume a signature only at byte zero.
                coding (cond (endian (if (eq endian 'little) 'utf-16le-unix 'utf-16be-unix))
                             ((eq (coding-system-base coding) 'utf-8-with-signature) 'utf-8-unix)
                             (t coding))
                block (and (funcall visit text) (not (cdr block)) (funcall next))))))))

(defun ende-browse--map-text (path size hint visit)
  "Decode checked PATH (SIZE bytes) with HINT, passing chunks to VISIT until nil."
  (let* ((next (ende-browse--block-reader path size)) (block (funcall next))
         (sample (ende-browse--sample-coding (car block) (cdr block) hint))
         (coding (or (coding-system-change-eol-conversion sample 0)
                     (error "Unsupported browsing coding without a Unix EOL variant: %s" sample)))
         (hint-eol (and hint (coding-system-eol-type hint)))
         (eol (if (integerp hint-eol) hint-eol
                (ende-browse--sample-eol (decode-coding-string (car block) coding) (cdr block))))
         pending (more t))
    (ende-browse--map-blocks
     coding block next
     (lambda (text)
       (when (memq eol '(1 universal))
         (when pending (setq text (concat "\r" text)))
         (setq pending (string-suffix-p "\r" text))
         (when pending (setq text (substring text 0 -1)))
         (setq text (string-replace "\r\n" "\n" text)))
       (when (memq eol '(2 universal)) (setq text (string-replace "\r" "\n" text)))
       (setq more (funcall visit text))))
    (when (and more pending) (funcall visit (if (eq eol 'universal) "\n" "\r")))))

(defun ende-browse-insert-window (path size coding line offset chars &optional lines)
  "Insert up to CHARS plus one lookahead from checked PATH, using CODING.
SIZE counts bytes on disk.
Start at one-based LINE and zero-based decoded character OFFSET within it.
When LINES is given, stop after that many lines plus one character."
  (let ((remaining-lines (1- line)) (remaining-offset offset) (room (1+ chars)))
    (cl-labels
        ((accept (text)
           (let ((i 0) (len (length text)))
             (while (and (> remaining-lines 0) (< i len))
               (if-let* ((nl (string-search "\n" text i)))
                   (setq i (1+ nl) remaining-lines (1- remaining-lines))
                 (setq i len)))
             (when (< i len)
               (when (> remaining-offset 0)
                 (let ((skip (min remaining-offset (- len i))) (nl (string-search "\n" text i)))
                   (when (and nl (< nl (+ i skip)))
                     (error "char_offset %d is beyond the end of line %d" offset line))
                   (cl-incf i skip) (cl-decf remaining-offset skip)))
               (let ((take (min room (- len i))))
                 (when (and lines (> lines 0))
                   (let ((j i) nl)
                     (while (and (> lines 0) (setq nl (string-search "\n" text j))
                                 (< nl (+ i take)))
                       (setq j (1+ nl)) (cl-decf lines))
                     (when (zerop lines)
                       (setq room (min room (1+ (- j i))) take (min take room)))))
                 (insert (substring-no-properties text i (+ i take)))
                 (cl-decf room take)))
             (> room 0))))
      (ende-browse--map-text path size coding #'accept)
      (unless (zerop remaining-lines) (error "start_line %d is beyond the end of the source" line))
      (unless (zerop remaining-offset) (error "char_offset %d is beyond the end of line %d" offset line))
      (goto-char (point-min)))))

(defun ende-browse-insert-file (path size coding)
  "Insert the complete browsing text of checked PATH of SIZE bytes with CODING.
Whole-file Emacs autodetection can revise a coding or EOL decision based
on later bytes.  Positions must use the same decoding as an early window."
  (ende-browse--map-text path size coding (lambda (text) (insert (ende-browse-unicode-text text)) t)))

(defun ende-browse-count-lines (path size)
  "Count content lines in PATH of byte SIZE using the browsing decoder.
A final LF makes the following position addressable, not a content line."
  (let ((lines 0) last)
    (ende-browse--map-text
     path size (ende-browse--plain-file-coding path)
     (lambda (text)
       (unless (string-empty-p text)
         (cl-incf lines (cl-count ?\n text))
         (setq last (aref text (1- (length text)))))
       t))
    (+ lines (if (or (null last) (= last ?\n)) 0 1))))

(provide 'ende-browse)

;;; ende-browse.el ends here
