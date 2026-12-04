;;; ende-activity-query.el --- Batch entry point for activity-plot -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Loaded explicitly by the skill, never by the recorder or tool registry.

;;; Code:

(require 'ende-activity-plot)

(defconst ende-activity-query-archive "ende/activity.sqlite3"
  "Archive pinned for this checkout, absolute or under `user-emacs-directory'.")

(defconst ende-activity-query--reader
  (expand-file-name "query.py" (file-name-directory (or load-file-name buffer-file-name)))
  "Fixed SQLite authorizer backend shipped beside this file.")

(defun ende-activity-query--sql (file sql params)
  "Run one read-only SQL statement against FILE, binding JSON array PARAMS.
Return the complete JSON result or signal an error; never return a prefix."
  (let ((archive (ende-activity-plot--checked-file file))
        (python (executable-find "python3"))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (unless python (user-error "Custom activity SQL needs Python 3.8+ with sqlite3 on the host"))
    ;; No shell, Lisp reader, Python evaluation, or SQL string interpolation.
    ;; Emacs's SQLite binding doesn't expose sqlite3_set_authorizer.
    (with-temp-buffer
      (insert sql)
      (let ((status (call-process-region
                     (point-min) (point-max) python t '(t t) nil
                     "-I" "-S" "-X" "utf8" ende-activity-query--reader archive
                     (number-to-string ende-recorder--application-id)
                     (number-to-string ende-recorder--version) (or params "[]"))))
        (unless (equal status 0) (user-error "Activity SQL: %s" (string-trim (buffer-string))))
        (buffer-string)))))

(defun ende-activity-query-batch ()
  "Run the activity-plot skill command on its pinned archive; see SKILL.md."
  (let ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
        (file (expand-file-name ende-activity-query-archive user-emacs-directory))
        (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (pcase args
          (`("sql" ,sql . ,params)
           (unless (<= (length params) 1) (user-error "Usage: sql SQL [JSON-PARAMETERS]"))
           (princ (ende-activity-query--sql file sql (car params))))
          (`(,(and mode (or "data" "svg")) . ,options)
           (let ((command-line-args-left (cons mode (cons file options))))
             (ende-activity-plot-batch)))
          (_ (user-error "Usage: {data|svg} tool-durations, {data|svg} RECIPE FROM UNTIL [OPTIONS], or sql SQL [JSON-PARAMETERS]")))
      (error (message "activity-plot: %s" (error-message-string err)) (kill-emacs 1)))))

(provide 'ende-activity-query)
;;; ende-activity-query.el ends here
