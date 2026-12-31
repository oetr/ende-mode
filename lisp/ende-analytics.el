;;; ende-analytics.el --- Rebuildable activity analysis -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Batch-only projection.  The archive is attached read-only; the analytics
;; file contains measurements and references, never prompt or reply bodies.
;;; Code:

(require 'ende-recorder)

(defconst ende-analytics--application-id #x454e4441) ; ENDA

(defun ende-analytics--project (db file)
  "Project one snapshot of FILE into the private main schema of DB."
  (let ((version (caar (sqlite-select db "PRAGMA archive.user_version"))))
    (message "Ende analytics: grouping runs, requests and transport attempts...")
    (sqlite-execute db (format "PRAGMA main.application_id=%d" ende-analytics--application-id))
    (sqlite-execute db "PRAGMA main.user_version=1")
    (sqlite-execute db (if (= version 3)
                           "CREATE TEMP VIEW context AS SELECT * FROM archive.run_context"
                         "CREATE TEMP TABLE context(run TEXT PRIMARY KEY, conversation, question, org_request, role, project)"))
    (sqlite-execute-batch db (with-temp-buffer
                               (insert-file-contents (expand-file-name "ende-analytics.sql" ende-archive-directory))
                               (buffer-string)))
    (sqlite-execute db "INSERT INTO origin VALUES(?,?,?)" (vector file version (float-time)))
    (unless (equal (sqlite-select db "SELECT count(*) FROM agents WHERE task IS NULL") '((0)))
      (error "Unresolved agent ancestry in activity archive"))
    (unless (equal (sqlite-select db "PRAGMA main.quick_check") '(("ok")))
      (error "Invalid analytics database"))))

(defun ende-analytics--target (path file)
  "Require a new PATH or our closed analytics output for FILE."
  (ende-file-protect-sqlite path nil t)
  (when (cl-some #'file-exists-p (cdr (ende-file-sqlite-files path)))
    (user-error "Close the analytics database and check its sidecars: %s" path))
  (when (file-exists-p path)
    (let ((db (sqlite-open)))
      (unwind-protect
          (progn
            (sqlite-execute db "PRAGMA trusted_schema=OFF")
            (ende-archive-attach db path)
            (unless (and (equal (sqlite-select db "PRAGMA archive.application_id") (list (list ende-analytics--application-id)))
                         (equal (sqlite-select db "SELECT archive FROM archive.origin") (list (list file))))
              (user-error "Refusing to replace unrelated file: %s" path)))
        (sqlite-close db)))
    (let ((attrs (file-attributes path)))
      (list (file-attribute-inode-number attrs) (file-attribute-modification-time attrs)))))

(defun ende-analytics-rebuild (file)
  "Build FILE.analytics.sqlite3 from one read-only snapshot of archive FILE.
Use `make archive-analytics ARCHIVE=/absolute/path' in a separate process.
A failed build leaves the last published database intact.  Return its path."
  (unless noninteractive (user-error "Build activity analytics in batch Emacs"))
  (setq file (ende-recorder-checked-file file))
  (let* ((path (concat file ".analytics.sqlite3"))
         (previous (ende-analytics--target path file))
         (build (lambda (stage)
                  (ende-recorder-read-snapshot file (lambda (db) (ende-analytics--project db file)) stage))))
    (with-file-modes #o700
      (if (not previous) (ende-file-publish-new path build)
        (let ((stage (make-temp-file (expand-file-name ".ende-analytics-" (file-name-directory path)))))
          (unwind-protect
              (progn
                (funcall build stage)
                (unless (equal previous (ende-analytics--target path file))
                  (error "Analytics output changed during rebuild"))
                (rename-file stage path t))
            (when (file-exists-p stage) (delete-file stage))))))
    path))

(defun ende-analytics-batch ()
  "Rebuild local analytics for the explicit ARCHIVE supplied to make."
  (let ((file (getenv "ARCHIVE")))
    (unless (and file (not (string-empty-p file))) (user-error "Set ARCHIVE to a private local Ende archive"))
    (message "Ende analytics: published %s" (ende-analytics-rebuild file))))

(provide 'ende-analytics)
;;; ende-analytics.el ends here
