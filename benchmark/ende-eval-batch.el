;;; ende-eval-batch.el --- Batch operators for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Invoke from the checkout root with the explicit eval-* Makefile targets.
;; The operation is literal argv; filenames are environment data, not code.

;;; Code:

(require 'json)
(require 'ende-eval-run)

(defun ende-eval-batch--field (name)
  (let ((value (getenv name)))
    (unless (or (null value) (string-empty-p value)) value)))

(defun ende-eval-batch--config ()
  (ende-eval-plan-config (ende-eval-batch--field "EVAL_CONFIG")))

(defun ende-eval-batch--session ()
  (or (ende-eval-batch--field "EVAL_SESSION") (user-error "Set EVAL_SESSION to the absolute frozen session directory")))

(defun ende-eval-batch--plan (config)
  (let* ((revisions (ende-eval-plan-revisions default-directory config))
         (tasks (ende-eval-pilot-for-revision (alist-get 'source_revision revisions)))
         (rows (ende-eval-session--schedule config tasks)))
    `((revisions . ,revisions) (trial_count . ,(length rows)) (schedule . ,rows))))

(defun ende-eval-batch--doctor (config)
  (mapcar (pcase-lambda (`(,key . ,value))
            (cons key (if (symbolp value) (symbol-name value) value)))
          (ende-eval-box-doctor (alist-get 'ram config) (alist-get 'image config))))

(defun ende-eval-batch--build (config)
  (ende-eval-plan-revisions default-directory config)
  ;; Unlike a frozen worker export, the build reads a worktree file.  A
  ;; clean tracked diff alone would also accept an untracked replacement.
  (ende-eval-plan--git default-directory "verify tracked Containerfile" "ls-files" "--error-unmatch" "--" "Containerfile")
  (ende-eval-box-build (ende-eval-box-open (alist-get 'ram config) (alist-get 'image config))
                       (expand-file-name "Containerfile" default-directory)))

(defun ende-eval-batch--dispatch (args)
  (pcase args
    ('("config") (ende-eval-batch--config))
    ('("plan") (ende-eval-batch--plan (ende-eval-batch--config)))
    ((or '("doctor") '("build") '("preflight") '("smoke") '("live" "RUN-SCORED"))
     (let ((ende-eval-box-oci-runtime (ende-eval-batch--field "EVAL_OCI_RUNTIME"))
           (config (ende-eval-batch--config)))
       (pcase (car args)
         ("doctor" (ende-eval-batch--doctor config))
         ("build" (ende-eval-batch--build config))
         ("preflight" (ende-eval-run-preflight default-directory config))
         ("smoke" (ende-eval-run-smoke default-directory config))
         ("live" (ende-eval-run-live default-directory config (cadr args))))))
    (`("live" . ,_) (user-error "Use make eval-live RUN-SCORED to confirm a scored run"))
    ('("packet") (ende-eval-run-packet (ende-eval-batch--session) (ende-eval-batch--field "EVAL_PACKET")))
    ('("report") (ende-eval-run-report (ende-eval-batch--session) (ende-eval-batch--field "EVAL_REVIEW")
                                       (ende-eval-batch--field "EVAL_PRICES")))
    (_ (user-error "Expected one eval operator; see the eval-* targets in Makefile"))))

(defun ende-eval-batch ()
  "Consume one operator and its arguments from `command-line-args-left'.
Config prints complete validated JSON (EVAL_CONFIG, or the default); plan
prints pinned revisions and public trials; doctor prints readiness JSON.
EVAL_OCI_RUNTIME optionally names a trusted absolute runtime executable
for doctor, build, preflight, smoke and live.  Empty uses Podman's default.
Build prints the local image ID.  Preflight, smoke and live print the new
private session directory.  Only `live RUN-SCORED' starts scored trials.
Packet and report print new or regraded JSON paths in frozen EVAL_SESSION;
EVAL_PACKET, EVAL_REVIEW and EVAL_PRICES are optional private basenames.
Failures, including an unready doctor, exit nonzero."
  (let ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
        (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (let ((result (ende-eval-batch--dispatch args))
              (json-encoding-pretty-print t) (json-null :null) (json-false :false))
          (princ (if (stringp result) result (json-encode result)))
          (terpri)
          (when (and (listp result) (equal (alist-get 'status result) "error")) (kill-emacs 1)))
      ;; In particular, never dump a backtrace of a private session.
      (quit (message "Evaluation interrupted") (kill-emacs 130))
      (error (message "%s" (error-message-string err)) (kill-emacs 1)))))

(provide 'ende-eval-batch)
;;; ende-eval-batch.el ends here
