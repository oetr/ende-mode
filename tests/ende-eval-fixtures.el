;;; ende-eval-fixtures.el --- Shared offline eval test fixtures -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)
(require 'subr-x)
(require 'ende-sandbox)
(require 'ende-eval-box)
(require 'ende-eval-plan)
(require 'ende-eval-session)
(require 'ende-eval-worker)

(defun ende-eval-fixtures--git (root &rest args)
  "Run Git with ARGS in the synthetic repository ROOT and return stdout."
  (let ((default-directory (file-name-as-directory root))
        (process-environment '("PATH=/usr/bin:/bin" "LC_ALL=C" "GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null"
                               "GIT_AUTHOR_NAME=Fixture" "GIT_AUTHOR_EMAIL=f@example.invalid"
                               "GIT_COMMITTER_NAME=Fixture" "GIT_COMMITTER_EMAIL=f@example.invalid")))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil "-c" "core.hooksPath=/dev/null" args))
        (ert-fail (buffer-string)))
      (string-trim-right (buffer-string)))))

(defun ende-eval-fixtures--write-text (dir name text)
  "Write UTF-8 TEXT to NAME under DIR, creating parent directories."
  (let ((file (expand-file-name name dir)) (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t) (write-region text nil file nil 'silent)))

(defun ende-eval-fixtures--call-with-repo (function)
  "Call FUNCTION with temporary repository, private session, config and HEAD.
Only this synthetic repo has its own vetted source; no real checkout is
used for either revision checking or export."
  (let* ((tmp (make-temp-file "ende-eval-git-" t)) (root (expand-file-name "repo" tmp))
         (session (make-temp-file (expand-file-name "session-" tmp) t)) (config (ende-eval-plan-config)))
    (unwind-protect
        (progn
          (make-directory root) (ende-eval-fixtures--git root "init" "-b" "main" "--object-format=sha1")
          (ende-eval-fixtures--git root "commit" "--allow-empty" "-m" "base")
          (dolist (name '("lisp/fixture.el" "tests/test-%:x.el" "tests/ende-eval-worker-test.el" "tests/qa-harness-test.el"
                          "tests/internal-grader.el" "tests/answer-key.el" "lisp/a-grading.el" "lisp/stale.elc" "lisp/nested/skip.el"
                          "lisp/.hidden.el" "evals/answer.el" "Makefile" "Containerfile" "benchmark/unrelated.el" "notes"))
            (ende-eval-fixtures--write-text root name (concat "source λ\r\n" name "\r\n")))
          (make-symbolic-link "../evals/answer.el" (expand-file-name "lisp/link.el" root))
          (ende-eval-fixtures--git root "add" "-A")
          (ende-eval-fixtures--git root "update-index" "--add" "--cacheinfo"
                                   (concat "160000," (ende-eval-fixtures--git root "rev-parse" "HEAD") ",lisp/vendor.el"))
          (ende-eval-fixtures--git root "commit" "-m" "source")
          (setf (alist-get 'source_revision config) (ende-eval-fixtures--git root "rev-parse" "HEAD"))
          (ende-eval-fixtures--write-text root "lisp/fixture.el" "(error \"Runner must not load here\")\r\n")
          (ende-eval-fixtures--git root "add" "--" "lisp/fixture.el")
          (ende-eval-fixtures--git root "commit" "-m" "runner")
          (setf (alist-get 'runner_revision config) (ende-eval-fixtures--git root "rev-parse" "HEAD"))
          (dolist (name '("ende-eval-tools.el" "ende-eval-provider.el" "ende-eval-plan.el" "ende-eval-worker.elc"))
            (ende-eval-fixtures--write-text root (concat "benchmark/" name) "(error \"Harness blob\")\n"))
          (ende-eval-fixtures--git root "add" "--" "benchmark") (ende-eval-fixtures--git root "commit" "-m" "harness")
          (let ((ende-eval-plan--suite-sources (list (cons "pilot-v1" (alist-get 'source_revision config)))))
            (funcall function root session config (ende-eval-fixtures--git root "rev-parse" "HEAD"))))
      (delete-directory tmp t))))

(defconst ende-eval-fixtures--image (make-string 64 ?a))
(defconst ende-eval-fixtures--tasks
  [((id . "q1") (family . "lookup") (prompt . "What color is λ?")
    (facts . [((id . "color") (claim . "Private grading claim")
               (proofs . [[((path . "fixture.el") (start . 2) (end . 2))]]))]))])

(defun ende-eval-fixtures--write-bytes (file bytes)
  "Write BYTES to FILE, creating private files in the session."
  (let ((coding-system-for-write 'binary))
    (with-file-modes #o600 (write-region bytes nil file nil 'silent))))

(defun ende-eval-fixtures--export (root config revisions session)
  (should (equal root "/test-worktree"))
  (should (equal (alist-get 'runner_revision config) (alist-get 'runner_revision revisions)))
  (should (equal (alist-get 'source_revision config) (alist-get 'source_revision revisions)))
  (should (equal (alist-get 'harness_revision revisions) (make-string 40 ?f)))
  (dolist (name '("runner" "harness" "source" "source/lisp" "source/tests"))
    (with-file-modes #o700 (make-directory (expand-file-name name session))))
  (dolist (name '("runner/test.el" "harness/ende-eval-worker.el" "source/lisp/pilot-only.el"))
    (ende-eval-fixtures--write-bytes (expand-file-name name session) "exported blob\n"))
  (mapcar (lambda (role) (cons role (expand-file-name (symbol-name role) session))) '(runner harness source)))

(defun ende-eval-fixtures--call-with-store (function)
  ;; No disk fallback or real image, runtime, solver, subprocess or connection.
  (let ((mount (cl-find-if (lambda (dir)
                             (condition-case nil (ende-eval-box--verify-ram dir (expand-file-name "session-ert" dir))
                               (error nil))) '("/mnt/ramdisk" "/dev/shm"))))
    (unless mount (ert-skip "No verified writable tmpfs"))
    (let ((ram (with-file-modes #o700 (make-temp-file (expand-file-name "session-ert-" mount) t)))
          (native-comp-enable-subr-trampolines nil) forbidden)
      (unwind-protect
          (let* ((config (ende-eval-plan-config)) (box (ende-eval-box--spec ram (alist-get 'image config)))
                 (root (ende-eval-box--root box))
                 (revisions `((runner_revision . ,(alist-get 'runner_revision config))
                              (source_revision . ,(alist-get 'source_revision config)) (harness_revision . ,(make-string 40 ?f))))
                 (unexpected (lambda (&rest _) (setq forbidden t) (ert-fail "Unexpected process or runtime lookup"))))
            (setf (alist-get 'ram config) ram (ende-eval-box--id box) ende-eval-fixtures--image
                  (ende-eval-box--mount-id box) (ende-eval-box--verify-ram ram root))
            (with-file-modes #o700 (make-directory root) (make-directory (expand-file-name "sessions" root)))
            (cl-letf (((symbol-function 'ende-eval-plan-export) #'ende-eval-fixtures--export)
                      ((symbol-function 'ende-eval-box--storage) (lambda (b &optional create) (should (and (eq b box) (not create)))))
                      ((symbol-function 'ende-eval-box-doctor) unexpected) ((symbol-function 'ende-eval-box-image-id) unexpected)
                      ((symbol-function 'make-network-process) unexpected) ((symbol-function 'make-process) unexpected)
                      ((symbol-function 'call-process) unexpected))
              (funcall function config revisions box)
              (should-not forbidden)))
        (ende-sandbox--delete-tree ram)))))

(cl-defmacro ende-eval-fixtures--with-store ((config revisions box) &body body)
  "Run BODY with a private CONFIG, REVISIONS and BOX and a mock export."
  (declare (indent 1))
  `(ende-eval-fixtures--call-with-store (lambda (,config ,revisions ,box) ,@body)))

(defun ende-eval-fixtures--create-session (config revisions box mode &optional tasks)
  (ende-eval-session-create "/test-worktree" config revisions box ende-eval-fixtures--image mode
                            (or tasks ende-eval-fixtures--tasks)))

(defun ende-eval-fixtures--boundary (root kind request seconds bytes)
  ;; Use the real box codecs, never its launch path.  No live or shell kind
  ;; can accidentally enter a real worker during these tests.
  (unless (memq kind '(scripted tool)) (ert-fail "Unexpected live/shell dispatch"))
  (let* ((json (ende-eval-box--request kind request seconds bytes nil))
         (received (json-parse-string json :object-type 'alist :null-object :null :false-object :false))
         (reply (ende-eval-worker-step received root)))
    (ende-eval-box--json-reply kind (encode-coding-string (json-serialize reply :null-object :null :false-object :false) 'utf-8-unix)
                               bytes nil)))

(provide 'ende-eval-fixtures)
;;; ende-eval-fixtures.el ends here
