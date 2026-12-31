;;; ende-activity-query.el --- Batch entry point for activity-plot -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Loaded explicitly by the skill, never by the recorder or tool registry.

;;; Code:

(require 'ende-activity-plot)
(require 'ende-archive-query)

(defconst ende-activity-query-archive "ende/activity.sqlite3"
  "Archive pinned for this checkout, absolute or under `user-emacs-directory'.")

(defun ende-activity-query-batch ()
  "Run the activity-plot skill command on its pinned archive; see SKILL.md."
  (let ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
        (file (expand-file-name ende-activity-query-archive user-emacs-directory))
        (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (pcase args
          (`("sql" ,sql . ,params)
           (unless (<= (length params) 1) (user-error "Usage: sql SQL [JSON-PARAMETERS]"))
           (princ (ende-archive-query file sql (when params (json-parse-string (car params))))))
          (`(,(and mode (or "data" "svg")) . ,options)
           (let ((command-line-args-left (cons mode (cons file options))))
             (ende-activity-plot-batch)))
          (_ (user-error "Usage: {data|svg} tool-durations, {data|svg} RECIPE FROM UNTIL [OPTIONS], or sql SQL [JSON-PARAMETERS]")))
      (error (message "activity-plot: %s" (error-message-string err)) (kill-emacs 1)))))

(provide 'ende-activity-query)
;;; ende-activity-query.el ends here
