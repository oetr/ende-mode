;;; ende-archive-query.el --- Read-only activity SQL -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Run in a batch worker or the activity-plot batch command.
;;; Code:

(require 'ende-recorder)

(defun ende-archive-query (file sql &optional params analytics)
  "Run one read-only SQL statement against FILE, binding vector PARAMS.
ANALYTICS, when non-nil, describes the private derived database to attach
with its :file, :application_id and :version.
Return the complete JSON result or signal an error; never return a prefix."
  (let ((archive (ende-recorder-checked-file file))
        (python (executable-find "python3"))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (unless python (user-error "Custom activity SQL needs Python 3.8+ with sqlite3 on the host"))
    ;; Keep both SQL and bound values off the process command line.
    ;; Emacs's SQLite binding doesn't expose sqlite3_set_authorizer.
    (with-temp-buffer
      (json-insert (vector sql (or params []) (or analytics :null) (emacs-pid)))
      (let ((status (call-process-region
                     (point-min) (point-max) python t '(t t) nil
                     "-I" "-S" "-X" "utf8"
                     (expand-file-name "ende-archive-query.py" ende-archive-directory) archive
                     (number-to-string ende-recorder--application-id)
                     (number-to-string ende-recorder--version))))
        (unless (equal status 0) (user-error "Activity SQL: %s" (string-trim (buffer-string))))
        (buffer-string)))))

(provide 'ende-archive-query)
;;; ende-archive-query.el ends here
