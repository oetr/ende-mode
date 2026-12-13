;;; ende-eval-plan.el --- Plans and pinned exports for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Host code.  The config is data; preflight in the pinned worker, not
;; this planner, determines whether an adapter can encode a profile.  Git
;; objects are read literally, never checked out, expanded as archives,
;; added to the host load-path, or loaded by the host.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ende-eval-box)
(require 'ende-eval-tools)

(defconst ende-eval-plan--suite-sources
  '(("pilot-v1" . "c589b16a679008fb4418d0d39e70032c3dfa8840"))
  "Source commits for which the corresponding suite's answer keys were vetted.")

(defconst ende-eval-plan-default
  `((version . 1) (runner_revision . "de24035e7638b6f4302a8011316e7548f507a59a")
    (source_revision . ,(cdr (assoc "pilot-v1" ende-eval-plan--suite-sources)))
    (suite . "pilot-v1") (ram . "/mnt/ramdisk") (image . "localhost/ende-eval:1")
    (repetitions . 3)
    (workflows . [((id . "native") (tools . ["search_project" "read_file"]))
                  ((id . "restricted") (tools . ["rg" "line_read"]))
                  ((id . "bash") (tools . ["bash"]))])
    (active_workflows . ["native" "restricted"])
    (profiles . [((id . "openai-low") (provider . "openai") (model . "gpt-5")
                  (api . "openai-responses") (effort . "low") (output_tokens . 4096) (key_env . "OPENAI_API_KEY"))
                 ((id . "openai-high") (provider . "openai") (model . "gpt-5")
                  (api . "openai-responses") (effort . "high") (output_tokens . 4096) (key_env . "OPENAI_API_KEY"))
                 ((id . "deepseek-default") (provider . "deepseek") (model . "deepseek-flash")
                  (api . "openai-chat-completions") (output_tokens . 4096) (key_env . "DEEPSEEK_API_KEY"))])
    (limits (rounds . 12) (calls . 24) (seconds . 600) (round_seconds . 90)
            (tool_seconds . 15) (tool_bytes . 16384) (context_bytes . 262144)))
  "Complete, nonsecret v1 example; print with `json-serialize'.
The profiles specify requested settings, not claims about service access.")

(defconst ende-eval-plan--limit-maxima
  `((rounds . 64) (calls . 512) (seconds . 3600)
    (round_seconds . ,ende-eval-box--max-seconds) (tool_seconds . ,ende-eval-box--max-seconds)
    (tool_bytes . ,ende-eval-box--max-bytes) (context_bytes . ,ende-eval-box--max-bytes)))

(defun ende-eval-plan--object (object name required &optional optional)
  "Check OBJECT has exactly REQUIRED and a subset of OPTIONAL properties."
  (let ((allowed (append required optional)) seen)
    (unless (and (proper-list-p object)
                 (cl-every (lambda (entry)
                             (and (consp entry) (memq (car entry) allowed) (not (memq (car entry) seen))
                                  (push (car entry) seen))) object)
                 (cl-every (lambda (key) (memq key seen)) required))
      (error "%s: expected one each of %S; optional %S; no other properties" name required optional))))

(defun ende-eval-plan--positive (number field max)
  (unless (and (integerp number) (<= 1 number max)) (error "%s must be an integer in 1..%d" field max)))

(defun ende-eval-plan--array (array field max)
  (unless (and (vectorp array) (<= 1 (length array) max)) (error "%s must be an array of 1..%d items" field max))
  array)

(defun ende-eval-plan--distinct (items field)
  (unless (= (length items) (length (delete-dups (append items nil)))) (error "%s must not repeat entries" field)))

(defun ende-eval-plan--identifier (text field)
  (let ((case-fold-search nil))
    (unless (and (stringp text) (<= (length text) 64) (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'" text))
      (error "%s must be a short ASCII identifier" field)))
  text)

(defun ende-eval-plan--sha (text)
  (let ((case-fold-search nil))
    (unless (and (stringp text) (string-match-p "\\`[0-9a-f]\\{40\\}\\'" text))
      (error "Revision must be a full lowercase SHA-1 commit ID")))
  text)

(defun ende-eval-plan--profile (profile)
  (if (equal (alist-get 'provider profile) "openai-codex")
      (progn
        (ende-eval-plan--object profile 'profile '(id provider model api auth_method effort))
        (unless (and (equal (alist-get 'auth_method profile) "chatgpt-plan-oauth")
                     (equal (alist-get 'api profile) "openai-responses"))
          (error "Subscription profiles require ChatGPT-plan OAuth and Responses")))
    (ende-eval-plan--object profile 'profile '(id provider model api key_env) '(effort output_tokens)))
  (ende-eval-plan--identifier (alist-get 'provider profile) 'provider)
  (dolist (field '(model effort))
    (when-let* ((entry (assq field profile)))
      (let ((text (cdr entry)))
        (unless (and (stringp text) (<= 1 (string-bytes text) 256) (not (string-match-p "[[:space:][:cntrl:]]" text)))
          (error "%s must be a nonempty request identifier" field)))))
  (unless (member (alist-get 'api profile) '("openai-responses" "openai-chat-completions" "anthropic-messages"))
    (error "Unknown profile API"))
  (when (assq 'key_env profile)
    (let ((key (alist-get 'key_env profile)) (case-fold-search nil))
      (unless (and (stringp key) (<= (length key) 128) (string-match-p "\\`[a-zA-Z_][a-zA-Z_0-9]*\\'" key))
        (error "key_env must name an environment variable, not supply a credential"))))
  (when-let* ((entry (assq 'output_tokens profile))) (ende-eval-plan--positive (cdr entry) 'output_tokens 1048576)))

(defun ende-eval-plan--workflow (workflow)
  (ende-eval-plan--object workflow 'workflow '(id tools))
  (let ((tools (ende-eval-plan--array (alist-get 'tools workflow) 'tools 32)))
    (ende-eval-plan--distinct tools 'tools)
    (unless (cl-every (lambda (tool) (and (stringp tool) (ende-eval-tools-known-p (intern-soft tool)))) tools)
      (error "Unknown solver tool in workflow"))))

(defun ende-eval-plan--validate (config)
  (ende-eval-plan--object config 'config '(version runner_revision source_revision suite ram image repetitions
                                                   workflows active_workflows profiles limits))
  (unless (eql (alist-get 'version config) 1) (error "Unsupported plan version"))
  (dolist (key '(runner_revision source_revision)) (ende-eval-plan--sha (alist-get key config)))
  (unless (equal (cdr (assoc (alist-get 'suite config) ende-eval-plan--suite-sources)) (alist-get 'source_revision config))
    (error "Unknown suite or unvetted source revision: revalidate the answer keys"))
  (let ((ram (alist-get 'ram config)) (image (alist-get 'image config)))
    (unless (and (stringp ram) (<= (length ram) 4096) (string-prefix-p "/" ram) (not (file-remote-p ram))
                 (not (string-match-p "[,:\"\\\\[:cntrl:]]\\|//\\|/\\.\\.?\\(?:/\\|\\'\\)" ram)))
      (error "ram must be a plain absolute local mount path"))
    (unless (and (stringp image) (<= (length image) 255) (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._:/@-]*\\'" image)
                 (not (string-match-p "//\\|:/" image)))
      (error "image must name a local image")))
  (ende-eval-plan--positive (alist-get 'repetitions config) 'repetitions 64)
  (let ((limits (alist-get 'limits config)))
    (ende-eval-plan--object limits 'limits (mapcar #'car ende-eval-plan--limit-maxima))
    (pcase-dolist (`(,field . ,max) ende-eval-plan--limit-maxima)
      (ende-eval-plan--positive (alist-get field limits) field max)))
  (dolist (field '(profiles workflows))
    (let ((items (ende-eval-plan--array (alist-get field config) field 32)))
      (mapc (if (eq field 'profiles) #'ende-eval-plan--profile #'ende-eval-plan--workflow) items)
      (ende-eval-plan--distinct (mapcar (lambda (v) (ende-eval-plan--identifier (alist-get 'id v) field)) items) field)))
  (let ((profiles (alist-get 'profiles config)))
    (unless (cl-every (lambda (p) (equal (alist-get 'auth_method p) (alist-get 'auth_method (aref profiles 0)))) profiles)
      (error "Do not mix subscription and API key profiles")))
  (let ((active (ende-eval-plan--array (alist-get 'active_workflows config) 'active_workflows 32))
        (ids (mapcar (lambda (w) (alist-get 'id w)) (alist-get 'workflows config))))
    (ende-eval-plan--distinct active 'active_workflows)
    (unless (cl-every (lambda (v) (member v ids)) active) (error "Unknown active workflow")))
  config)

(defun ende-eval-plan-config (&optional file)
  "Read and validate the complete v1 JSON plan in FILE, or copy the default.
Objects are symbol-key alists; arrays are vectors.  JSON null and false
are :null and :false, not missing fields or defaults.  FILE is a local
regular UTF-8 file of at most 256 KiB.  No Lisp is read or evaluated.
Menus, active workflows and profiles retain their order.  Subscription
profiles require effort and forbid output_tokens.  Separate API key plans
name credential variables in key_env.  Never look up credentials here."
  (ende-eval-plan--validate
   (if (null file) (copy-tree ende-eval-plan-default t)
     (unless (and (stringp file) (not (file-remote-p file)) (file-regular-p file)
                  (<= (file-attribute-size (file-attributes (file-truename file))) 262144))
       (error "Expected a local regular plan of at most 256 KiB"))
     (let* ((bytes (ende-browse-plain-bytes file 0 262145)) (text (decode-coding-string bytes 'utf-8-unix))
            (json-object-type 'alist) (json-key-type 'symbol) (json-array-type 'vector) (json-null :null) (json-false :false))
       (unless (and (<= (length bytes) 262144) (not (string-match-p ende-browse--non-scalar text)))
         (error "Expected a UTF-8 plan of at most 256 KiB"))
       ;; Enforce strict JSON syntax, then retain duplicate members even on
       ;; Emacs builds whose native parser collapses them before validation.
       (condition-case nil
           (progn
             (unless (hash-table-p (json-parse-string text)) (error "Expected a JSON object"))
             (json-read-from-string text))
         (error (error "Invalid plan JSON")))))))

(defun ende-eval-plan-schedule (config tasks)
  "Expand validated CONFIG and TASKS to a vector of adjacent matched blocks.
Each TASKS vector item has a unique id, family, and nonblank prompt; other
fields are not copied.  Each task/profile/repeat block contains every
active workflow exactly once.  Repeat and position are 1-based.  IDs are
strings, unique for their role within this schedule.  Order is deterministic:
rotate a balanced Latin row by task, profile and repeat; for odd arm counts
reverse alternate complete cycles of repeats to balance predecessors too."
  (ende-eval-plan--validate config)
  (ende-eval-plan--array tasks 'tasks 256)
  (let* ((profiles (alist-get 'profiles config)) (arms (alist-get 'active_workflows config)) (n (length arms))
         (repeats (alist-get 'repetitions config)) (entries (* (length tasks) (length profiles) repeats n)) rows)
    (when (> entries 100000) (error "Schedule exceeds 100000 trials"))
    (ende-eval-plan--distinct
     (mapcar (lambda (task)
               (unless (and (proper-list-p task) (cl-every #'consp task)
                            (stringp (alist-get 'prompt task)) (not (string-blank-p (alist-get 'prompt task))))
                 (error "Task must be an object with a nonblank prompt"))
               (ende-eval-plan--identifier (alist-get 'family task) 'family)
               (ende-eval-plan--identifier (alist-get 'id task) 'task)) tasks) 'tasks)
    (dotimes (r repeats)
      (cl-loop for task across tasks for ti from 0 do
               (cl-loop for profile across profiles for pi from 0
                        for block = (format "t%d-p%d-r%d" (1+ ti) (1+ pi) (1+ r)) do
                        (dotimes (j n)
                          (let* ((k (if (and (cl-oddp n) (cl-oddp (/ r n))) (- n 1 j) j))
                                 (step (if (cl-oddp k) (/ (1+ k) 2) (- (/ k 2))))
                                 (arm (aref arms (mod (+ ti pi r step) n))))
                            (push `((id . ,(concat block "-" arm)) (block . ,block) (task . ,(alist-get 'id task))
                                    (family . ,(alist-get 'family task)) (profile . ,(alist-get 'id profile))
                                    (workflow . ,arm) (repeat . ,(1+ r)) (position . ,(1+ j))) rows))))))
    (vconcat (nreverse rows))))

(defun ende-eval-plan--git (root action &rest args)
  "Return literal stdout of a successful local Git ACTION with ARGS in ROOT."
  (let ((default-directory (file-name-as-directory root)) (exec-path '("/usr/bin" "/bin"))
        (process-environment '("PATH=/usr/bin:/bin" "LC_ALL=C" "GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null"
                               "GIT_TERMINAL_PROMPT=0" "GIT_NO_LAZY_FETCH=1" "GIT_ALLOW_PROTOCOL=" "GIT_GRAFT_FILE=/dev/null"))
        (coding-system-for-read 'binary) (coding-system-for-write 'binary))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((code (apply #'call-process "git" nil (list t nil) nil "--no-optional-locks" "--no-replace-objects"
                         "-c" "core.fsmonitor=false" "-c" "core.hooksPath=/dev/null" args)))
        (unless (eql code 0) (error "Git could not %s (status %s)" action code))
        (buffer-string)))))

(defun ende-eval-plan--root (root)
  (unless (and (stringp root) (not (file-remote-p root)) (file-directory-p root)) (error "Expected a local repository"))
  (setq root (directory-file-name (file-truename (expand-file-name root))))
  (unless (equal "true\n\n" (ende-eval-plan--git root "identify worktree" "rev-parse" "--is-inside-work-tree" "--show-prefix"))
    (error "ROOT must be the worktree root"))
  root)

(defun ende-eval-plan--commit (root pin &optional on-main)
  (ende-eval-plan--sha pin)
  (unless (equal (concat pin "\n") (ende-eval-plan--git root "verify commit" "rev-parse" "--verify" (concat pin "^{commit}")))
    (error "Expected an exact commit object, not a peeled tag"))
  (when on-main (ende-eval-plan--git root "verify ancestry on local main" "merge-base" "--is-ancestor" pin "refs/heads/main")))

(defun ende-eval-plan--pins (root config)
  (ende-eval-plan--validate config)
  (dolist (key '(runner_revision source_revision)) (ende-eval-plan--commit root (alist-get key config) t)))

(defun ende-eval-plan-revisions (root config)
  "Validate CONFIG's commit pins against ROOT and freeze the host harness ID.
Runner and source must be exact commits reachable from refs/heads/main.
The harness is HEAD's commit.  Refuse staged or unstaged tracked changes
to the eval modules/tests, evals/, Makefile or Containerfile.  Ignore other
changes and untracked files.  No checkout, reset, fetch or index refresh.
Return a symbol-key alist of runner_revision, source_revision, harness_revision."
  (setq root (ende-eval-plan--root root))
  (ende-eval-plan--pins root config)
  (let ((harness (ende-eval-plan--sha (string-trim-right (ende-eval-plan--git root "freeze harness" "rev-parse" "--verify" "HEAD^{commit}") "\n")))
        (paths '("--" "benchmark/ende-eval*.el" "tests/ende-eval*.el" "evals" "Makefile" "Containerfile")))
    (dolist (against (list (list "--cached" harness) nil))
      (apply #'ende-eval-plan--git root "verify clean tracked eval machinery; commit its changes before launch"
             "diff" "--quiet" "--no-ext-diff" "--no-textconv" (append against paths)))
    `((runner_revision . ,(alist-get 'runner_revision config)) (source_revision . ,(alist-get 'source_revision config))
      (harness_revision . ,harness))))

(defconst ende-eval-plan--tree-bytes (* 256 1024))
(defconst ende-eval-plan--blob-bytes (* 2 1024 1024))
(defconst ende-eval-plan--export-bytes (* 32 1024 1024))
(defconst ende-eval-plan--private-name
  (rx (or string-start (any "-_."))
      (or "eval" "evals" "harness" "grade" "grader" "graders" "grading" "answer" "answers" "answerkey" "rubric" "rubrics")
      (or string-end (any "-_."))))

(defun ende-eval-plan--eligible (name role)
  (if (eq role 'harness) (member name ende-eval-box--worker-files)
    (and (string-suffix-p ".el" name) (not (string-prefix-p "." name))
         (not (let ((case-fold-search t)) (string-match-p ende-eval-plan--private-name name))))))

(defun ende-eval-plan--files (root revision dir role)
  "List eligible direct regular files as (NAME BLOB SIZE) in REVISION's DIR."
  (let ((entry (ende-eval-plan--git root "locate snapshot tree" "ls-tree" "-z" revision "--" dir))
        (case-fold-search nil) files)
    (when (string-match (concat "\\`040000 tree \\([0-9a-f]\\{40\\}\\)\t" dir "\0\\'") entry)
      (let* ((tree (match-string 1 entry)) (size (ende-eval-plan--git root "size snapshot tree" "cat-file" "-s" tree)))
        ;; Nonrecursive ls-tree of a size-checked tree also bounds the
        ;; metadata read, independently of the size of any included blob.
        (unless (and (string-match-p "\\`[0-9]+\n\\'" size) (<= (string-to-number size) ende-eval-plan--tree-bytes))
          (error "Invalid or oversized snapshot directory"))
        (dolist (row (split-string (ende-eval-plan--git root "list snapshot tree" "ls-tree" "-lz" tree) "\0" t))
          (unless (string-match "\\`\\([0-7]\\{6\\}\\) \\([a-z]+\\) \\([0-9a-f]\\{40\\}\\) +\\([0-9]+\\|-\\)\t" row)
            (error "Invalid Git tree entry"))
          (let ((name (substring row (match-end 0))) (mode (match-string 1 row)) (type (match-string 2 row))
                (blob (match-string 3 row)) (bytes (match-string 4 row)))
            (when (or (string-empty-p name) (string-search "/" name) (member name '("." ".."))) (error "Invalid Git basename"))
            (when (and (member mode '("100644" "100755")) (equal type "blob") (ende-eval-plan--eligible name role))
              (when (equal bytes "-") (error "Missing Git blob size"))
              (push (list name blob (string-to-number bytes)) files))))))
    (nreverse files)))

(defun ende-eval-plan-export (root config revisions session)
  "Stage literal blobs for CONFIG and frozen REVISIONS in private SESSION.
ROOT is a local worktree root.  SESSION must be an existing, owned 0700
directory outside ROOT with fresh runner, harness and source destinations.
Return those three keys mapped to absolute sibling directories.  Runner
is flat Lisp; harness is flat and includes only present worker modules.
Source retains lisp/ and tests/ paths but no eval, grading or answer files.
Only direct regular .el blobs of the specified commits are eligible: no
checkout contents, symlinks, gitlinks, recursive trees, or bytecode.
At most 2048 files, 2 MiB per blob and 32 MiB total.  On failure remove
only directories this call created.  No staged code is loaded."
  (setq root (ende-eval-plan--root root))
  (ende-eval-plan--pins root config)
  (ende-eval-plan--object revisions 'revisions '(runner_revision source_revision harness_revision))
  (dolist (key '(runner_revision source_revision))
    (unless (equal (alist-get key config) (alist-get key revisions)) (error "Revisions do not match the plan")))
  (ende-eval-plan--commit root (alist-get 'harness_revision revisions))
  (setq session (ende-eval-box--path session))
  (ende-eval-box--private-dir session nil)
  (when (or (equal root session) (file-in-directory-p session root) (file-in-directory-p root session))
    (error "Session and worktree must be disjoint"))
  (let ((file-name-handler-alist nil) (coding-system-for-write 'binary) (write-region-annotate-functions nil)
        (count 0) (total 0) created result done)
    (unwind-protect
        (progn
          (pcase-dolist (`(,role ,pin . ,dirs) '((runner runner_revision "lisp") (harness harness_revision "benchmark")
                                                (source source_revision "lisp" "tests")))
            (let ((dest (expand-file-name (symbol-name role) session)))
              (with-file-modes #o700 (make-directory dest))
              (push dest created) (push (cons role dest) result)
              (dolist (dir dirs)
                (let ((prefix (if (eq role 'source) (expand-file-name dir dest) dest)))
                  (unless (equal prefix dest) (with-file-modes #o700 (make-directory prefix)))
                  (pcase-dolist (`(,name ,blob ,size) (ende-eval-plan--files root (alist-get pin revisions) dir role))
                    (when (or (> size ende-eval-plan--blob-bytes) (> (cl-incf total size) ende-eval-plan--export-bytes)
                              (> (cl-incf count) 2048)) (error "Snapshot exceeds export budget"))
                    (let ((bytes (ende-eval-plan--git root "read snapshot blob" "cat-file" "blob" blob)))
                      (unless (= size (length bytes)) (error "Blob length differs from tree entry"))
                      (with-file-modes #o600
                        (write-region bytes nil (concat prefix "/" name) nil 'silent nil 'excl))))))))
          (setq done t) (nreverse result))
      (unless done (dolist (dir created) (delete-directory dir t))))))

(provide 'ende-eval-plan)
;;; ende-eval-plan.el ends here
