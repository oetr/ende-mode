;;; ende-eval-batch.el --- Batch operators for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Invoke from the checkout root with the explicit eval-* Makefile targets.
;; The operation is literal argv; filenames are environment data, not code.

;;; Code:

(require 'ende-eval-run)

(defun ende-eval-batch--field (name)
  (let ((value (getenv name)))
    (unless (or (null value) (string-empty-p value)) value)))

(defun ende-eval-batch--config ()
  (ende-eval-plan-config (ende-eval-batch--field "EVAL_CONFIG")))

(defun ende-eval-batch--plan (config)
  (let* ((revisions (ende-eval-plan-revisions default-directory config))
         (tasks (ende-eval-pilot-for-revision (alist-get 'source_revision revisions)))
         (rows (ende-eval-session--schedule config tasks)))
    `((revisions . ,revisions) (trial_count . ,(length rows)) (schedule . ,rows))))

(defun ende-eval-batch--doctor (config)
  (mapcar (pcase-lambda (`(,key . ,value))
            (cons key (if (symbolp value) (symbol-name value) value)))
          (ende-eval-box-doctor (alist-get 'ram config) (alist-get 'image config))))

(defun ende-eval-batch--dispatch (args)
  (pcase args
    ('("config") (ende-eval-batch--config))
    ('("plan") (ende-eval-batch--plan (ende-eval-batch--config)))
    ('("doctor") (ende-eval-batch--doctor (ende-eval-batch--config)))
    (_ (user-error "Expected one eval operator; see the eval-* targets in Makefile"))))

(defun ende-eval-batch ()
  "Consume one operator and its arguments from `command-line-args-left'.
Config prints complete validated JSON (EVAL_CONFIG, or the default); plan
prints pinned revisions and public trials; doctor prints readiness JSON.
None starts a worker.  Failures, including an unready doctor, exit nonzero."
  (let ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
        (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (let ((result (ende-eval-batch--dispatch args))
              (json-encoding-pretty-print t) (json-null :null) (json-false :false))
          (princ (json-encode result))
          (terpri)
          (when (equal (alist-get 'status result) "error") (kill-emacs 1)))
      ;; In particular, never dump a backtrace of a private session.
      (error (message "%s" (error-message-string err)) (kill-emacs 1)))))

(provide 'ende-eval-batch)
;;; ende-eval-batch.el ends here
