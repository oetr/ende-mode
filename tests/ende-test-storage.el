;;; ende-test-storage.el --- Private archive for ERT -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Install before loading tests, including fixtures that start worker Emacsen.
;;; Code:

(require 'ende-test-wait)
(declare-function ende-recorder-open-reader "ende-recorder" (file &optional attach))
(declare-function ende-recorder-health "ende-recorder" ())
(defvar ende-recorder--pending)
(defvar ende-recorder--in-flight)
(defvar ende-dev-database-file)
(defvar ende-dev-recording-enabled)
(defvar ende-test-storage-directory (make-temp-file "ende-test-storage-" t))
(setq ende-dev-database-file (expand-file-name "archive.sqlite" ende-test-storage-directory))
(add-hook 'kill-emacs-hook (lambda () (delete-directory ende-test-storage-directory t)))

(defmacro ende-recorder-test--isolated (&rest body)
  (declare (indent 0) (debug t))
  `(let ((ende-recorder--worker nil) (ende-recorder--in-flight nil) (ende-recorder--single nil)
         (ende-recorder--logical 0) (ende-recorder--stored 0)
         (ende-recorder--pending nil) (ende-recorder--tail nil)
         (ende-recorder--timer nil) (ende-recorder--receive-timer nil) (ende-recorder--draining nil)
         (ende-recorder--stats (ende-recorder--stats)) (ende-recorder--watchdog nil))
     (unwind-protect (progn ,@body)
       (ende-recorder--stop-worker)
       (ende-recorder--cancel-drains)
       (ende-recorder--stop-watchdog))))

(defmacro ende-recorder-test--with-archive (&rest body)
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "ende-archive-" t))
          (ende-dev-database-file (expand-file-name "capture.sqlite" dir))
          (ende-dev-recording-enabled t))
     (unwind-protect (ende-recorder-test--isolated ,@body) (delete-directory dir t))))

(defun ende-recorder-test--await ()
  "Wait for a consistent archive snapshot, including intentional stalls."
  (ende-test--wait-for (lambda ()
                         (let ((health (ende-recorder-health)))
                           (or (not ende-recorder--pending) (eq 'commit-uncertain (plist-get health :cause))
                               (and (not ende-recorder--in-flight)
                                    (or (plist-get health :locked-since) (eq 'blocked (plist-get health :state)))))))
                       :description "archive worker reply"))

(defun ende-recorder-test--rows (sql &optional values)
  (ende-recorder-test--await)
  (let ((db (ende-recorder-open-reader ende-dev-database-file)))
    (unwind-protect (sqlite-select db sql values) (sqlite-close db))))

(provide 'ende-test-storage)
;;; ende-test-storage.el ends here
