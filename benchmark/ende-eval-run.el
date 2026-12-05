;;; ende-eval-run.el --- Host orchestration for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; A run starts from plan data and exact local commits, not a previous
;; session.  Only the box runs workers.  No exported Lisp is loaded here.

;;; Code:

(require 'cl-lib)
(require 'ende-eval-pilot)
(require 'ende-eval-session)
(require 'ende-eval-report)

(defvar ende-eval-run-last-session nil
  "Most recently frozen private session directory, including on interruption.")

(defun ende-eval-run--new (root config mode function)
  (ende-eval-plan--validate config)
  (let* ((revisions (ende-eval-plan-revisions root config))
         (tasks (ende-eval-pilot-for-revision (alist-get 'source_revision revisions)))
         (box (ende-eval-box-open (alist-get 'ram config) (alist-get 'image config)))
         (image (ende-eval-box-image-id box))
         (session (ende-eval-session-create root config revisions box image mode tasks)))
    (setq ende-eval-run-last-session session)
    (message "Private %s eval session: %s" mode session)
    (funcall function session (ende-eval-session-manifest session) box)
    session))

(defun ende-eval-run--by-id (items id)
  (or (cl-find id items :key (lambda (item) (alist-get 'id item)) :test #'equal)
      (error "Unknown ID in frozen schedule")))

(defun ende-eval-run--check-probe (reply requested)
  "Return a preflight REPLY for REQUESTED, or signal on a protocol mismatch."
  (ende-eval-plan--object reply 'preflight '(status requested resolved encoded) '(error))
  (let ((status (alist-get 'status reply)) (reason (alist-get 'error reply))
        (resolved (alist-get 'resolved reply)) (encoded (alist-get 'encoded reply)) (case-fold-search nil))
    (unless (eq resolved :null)
      (ende-eval-plan--object resolved 'resolved '(provider service auth_method model api transport effort output_tokens max_output_tokens tools)))
    (unless (eq encoded :null)
      (ende-eval-plan--object encoded 'encoded '(model effort effort_path output_tokens output_tokens_field tools)))
    (unless (and (ende-eval-report--equal requested (alist-get 'requested reply))
                 (pcase status
                   ("ready" (and (not (assq 'error reply)) (listp resolved) (listp encoded)
                                 (cl-every (lambda (k) (equal (alist-get k requested) (alist-get k resolved))) '(provider model api tools))
                                 (cl-every (lambda (k) (equal (alist-get k requested) (alist-get k encoded))) '(model tools))))
                   ((or "unsupported" "error") (and (stringp reason) (string-match-p "\\`[a-z][a-z0-9-]\\{0,63\\}\\'" reason)))))
      (error "Unexpected preflight result")))
  reply)

(defun ende-eval-run--probe (box runner harness profile workflow seconds)
  (let* ((public (ende-eval-report--select profile '(provider model api effort output_tokens)))
         (tools (assq 'tools workflow)) (requested (append public (list tools)))
         (reply
          (condition-case err
              (ende-eval-run--check-probe
               (ende-eval-box-call box 'preflight runner harness nil nil `((profile . ,public) ,tools (messages . []))
                                   seconds ende-eval-box--max-bytes) requested)
            (quit '((status . "error") (error . "interrupt")))
            (ende-eval-box-error `((status . "error") (error . ,(concat "box-" (symbol-name (cadr err))))))
            (error '((status . "error") (error . "preflight-protocol"))))))
    `((profile . ,(alist-get 'id profile)) (workflow . ,(alist-get 'id workflow))
      (status . ,(alist-get 'status reply)) (reason . ,(alist-get 'error reply :null))
      (requested . ,requested) (resolved . ,(alist-get 'resolved reply :null)) (encoded . ,(alist-get 'encoded reply :null)))))

(defun ende-eval-run--preflights (session manifest box)
  "Save each completed probe in SESSION.  Return an index only on success."
  (let* ((config (alist-get 'config manifest)) (runner (expand-file-name "runner" session))
         (harness (expand-file-name "harness" session)) (seconds (alist-get 'round_seconds (alist-get 'limits config)))
         (index (make-hash-table :test #'equal)) rows)
    (cl-loop for profile across (alist-get 'profiles config) do
             (cl-loop for id across (alist-get 'active_workflows config)
                      for workflow = (ende-eval-run--by-id (alist-get 'workflows config) id)
                      for row = (ende-eval-run--probe box runner harness profile workflow seconds) do
                      (push row rows)
                      (ende-eval-session-write session "preflight.json" `((version . 1) (rows . ,(vconcat (reverse rows)))))
                      (when (equal (alist-get 'status row) "error")
                        (if (equal (alist-get 'reason row) "interrupt") (signal 'quit nil)
                          (error "Preflight failed; see %s/preflight.json" session)))
                      (puthash (cons (alist-get 'id profile) id) row index)))
    index))

(defun ende-eval-run-preflight (root config)
  "Freeze a new private session for validated CONFIG in checkout ROOT.
Run networkless adapter preflights for each profile and active workflow.
Return the session directory.  Its preflight.json records observations,
not service availability.  Unsupported settings do not start solves;
protocol, isolation and persistence failures stop the command."
  (ende-eval-run--new root config "preflight" #'ende-eval-run--preflights))

(provide 'ende-eval-run)
;;; ende-eval-run.el ends here
