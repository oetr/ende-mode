;;; ende-recorder.el --- Write-only live activity archive -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; One archive across projects.  No archive data participates in prompt replay.
;;; Code:

(require 'cl-lib)
(require 'bindat)
(require 'sqlite)
(require 'ende-core)
(require 'ende-file)

(defcustom ende-dev-database-file (expand-file-name "ende/activity.sqlite3" user-emacs-directory)
  "Private local SQLite archive of live Ende activity, including payloads.
All jobs use this file independently of project and Org tool store.  Relative
paths are resolved against `user-emacs-directory', never the current project."
  :type 'file :group 'ende)

(defconst ende-recorder--application-id #x454e4445) ; ENDE
(defconst ende-recorder--version 1)
(defconst ende-recorder--schema
  '("CREATE TABLE blobs (hash TEXT PRIMARY KEY NOT NULL, bytes BLOB NOT NULL) WITHOUT ROWID"
    "CREATE TABLE runs (id TEXT PRIMARY KEY, job INTEGER, kind TEXT, source TEXT, directory TEXT,
                        parent_call TEXT REFERENCES tools, started REAL NOT NULL, finished REAL, status TEXT)"
    "CREATE TABLE requests (id TEXT PRIMARY KEY, run TEXT NOT NULL REFERENCES runs, ordinal INTEGER NOT NULL,
                            phase TEXT, settings TEXT REFERENCES blobs, started REAL NOT NULL, finished REAL,
                            UNIQUE(run,ordinal))"
    "CREATE TABLE messages (request TEXT NOT NULL REFERENCES requests, direction TEXT NOT NULL,
                            ordinal INTEGER NOT NULL, role TEXT, payload TEXT NOT NULL REFERENCES blobs,
                            PRIMARY KEY(request,direction,ordinal)) WITHOUT ROWID"
    "CREATE TABLE submissions (id TEXT PRIMARY KEY, started REAL NOT NULL)"
    "CREATE TABLE attempts (id TEXT PRIMARY KEY, request TEXT NOT NULL REFERENCES requests, ordinal INTEGER NOT NULL,
                            logical TEXT REFERENCES blobs, submission TEXT REFERENCES submissions, routing_id TEXT,
                            started REAL NOT NULL, finished REAL, status TEXT, result TEXT REFERENCES blobs,
                            error TEXT REFERENCES blobs, UNIQUE(request,ordinal), UNIQUE(submission,routing_id))"
    "CREATE TABLE tools (id TEXT PRIMARY KEY, attempt TEXT NOT NULL REFERENCES attempts, provider_id TEXT,
                         name TEXT, arguments TEXT NOT NULL REFERENCES blobs, result TEXT REFERENCES blobs,
                         error TEXT REFERENCES blobs, started REAL NOT NULL, finished REAL, status TEXT)"
    "CREATE TABLE events (seq INTEGER PRIMARY KEY, attempt TEXT REFERENCES attempts, submission TEXT REFERENCES submissions,
                          tool TEXT REFERENCES tools, kind TEXT NOT NULL, time REAL NOT NULL, payload TEXT REFERENCES blobs,
                          CHECK ((attempt IS NOT NULL)+(submission IS NOT NULL)+(tool IS NOT NULL)=1))"
    "CREATE TABLE attachments (request TEXT NOT NULL REFERENCES requests, message INTEGER NOT NULL, part INTEGER NOT NULL,
                               path TEXT, media TEXT, payload TEXT NOT NULL REFERENCES blobs,
                               PRIMARY KEY(request,message,part)) WITHOUT ROWID"))

(defvar ende-recorder--prefix (secure-hash 'sha256 (format "%S:%s:%s" (current-time) (emacs-pid) (random))))
(defvar ende-recorder--counter 0)
(defun ende-recorder--id () (format "%s-%d" ende-recorder--prefix (cl-incf ende-recorder--counter)))

(cl-defstruct (ende-recorder-run (:constructor ende-recorder--run))
  (id (ende-recorder--id)) (file (expand-file-name ende-dev-database-file user-emacs-directory))
  (requests 0) failed)

(defun ende-recorder--initialize (file)
  "Create a complete archive in private staging FILE before publication."
  (let ((db (sqlite-open file)))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA journal_mode=WAL")
          (with-sqlite-transaction db
            (dolist (sql ende-recorder--schema) (sqlite-execute db sql))
            (sqlite-execute db (format "PRAGMA application_id=%d" ende-recorder--application-id))
            (sqlite-execute db (format "PRAGMA user_version=%d" ende-recorder--version))))
      (sqlite-close db))))

(defun ende-recorder--check-header (file)
  "Reject foreign or unsupported FILE before SQLite can create any sidecar."
  (let ((header (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file nil 0 72)
                  (buffer-string))))
    (unless (and (= (length header) 72) (string-prefix-p "SQLite format 3\0" header)
                 (= (bindat-unpack (bindat-type uint 32) header 68) ende-recorder--application-id)
                 (= (bindat-unpack (bindat-type uint 32) header 60) ende-recorder--version))
      (error "Not a supported Ende activity archive: %s" file))))

(defun ende-recorder--transaction (file function)
  "Call FUNCTION in one immediate, non-waiting transaction on FILE."
  (with-file-modes #o700
    (when (file-remote-p file) (error "Ende activity archive must be local"))
    (unless (file-exists-p file)
      (ende-file-protect-sqlite file nil t)
      (when (cl-some #'file-exists-p (cdr (ende-file-sqlite-files file)))
        (error "Orphaned SQLite sidecars at %s" file))
      (make-directory (file-name-directory file) t)
      (condition-case nil (ende-file-publish-new file #'ende-recorder--initialize)
        (file-already-exists nil)))
    (ende-file-protect-sqlite file nil t)
    (ende-recorder--check-header file)
    (let ((db (sqlite-open file)))
      (unwind-protect
          (progn
            (sqlite-execute db "PRAGMA busy_timeout=0")
            (sqlite-execute db "PRAGMA foreign_keys=ON")
            (sqlite-execute db "BEGIN IMMEDIATE")
            (unless (and (= (caar (sqlite-select db "PRAGMA application_id")) ende-recorder--application-id)
                         (= (caar (sqlite-select db "PRAGMA user_version")) ende-recorder--version))
              (error "Activity archive changed identity or version"))
            (funcall function db)
            (sqlite-execute db "COMMIT"))
        ;; Closing also rolls back a failed transaction.
        (sqlite-close db)))))

(defun ende-recorder--blob (db bytes)
  "Put exact unibyte BYTES in DB and return their content address."
  (let ((hash (secure-hash 'sha256 bytes)))
    (sqlite-execute db "INSERT OR IGNORE INTO blobs VALUES (?,CAST(? AS BLOB))" (vector hash bytes))
    hash))

(defvar ende-recorder--pending nil)
(defvar ende-recorder--tail nil)
(defvar ende-recorder--timer nil)
(defvar ende-recorder--draining nil)

(defun ende-recorder--failed (run err)
  "Mark RUN incomplete once and report ERR outside the provider callbacks."
  (unless (ende-recorder-run-failed run)
    (setf (ende-recorder-run-failed run) t)
    (display-warning 'ende (format "Activity recording incomplete (%s): %s"
                                   (ende-recorder-run-file run) (error-message-string err)) :error)))

(defun ende-recorder--drain ()
  "Commit ordered records, yielding to Emacs on SQLite contention."
  (setq ende-recorder--timer nil)
  (let ((ende-recorder--draining t) (until (+ (float-time) 0.02)) delay)
    (while (and ende-recorder--pending (not delay))
      (pcase-let ((`(,run ,function ,queued) (car ende-recorder--pending)))
        (unless (ende-recorder-run-failed run)
          (condition-case err (ende-recorder--transaction (ende-recorder-run-file run) function)
            (sqlite-locked-error
             (if (< (- (float-time) queued) 30) (setq delay 0.05) (ende-recorder--failed run err)))
            (error (ende-recorder--failed run err))))
        (unless delay
          (pop ende-recorder--pending)
          (when (> (float-time) until) (setq delay 0)))))
    (if ende-recorder--pending
        (setq ende-recorder--timer (run-at-time delay nil #'ende-recorder--drain))
      (setq ende-recorder--tail nil))))

(defun ende-recorder--write (run function)
  "Queue atomic FUNCTION for RUN; never turn storage failure into chat failure."
  (unless (ende-recorder-run-failed run)
    (let ((cell (list (list run function (float-time)))))
      (if ende-recorder--pending (setcdr ende-recorder--tail cell) (setq ende-recorder--pending cell))
      (setq ende-recorder--tail cell))
    (unless (or ende-recorder--timer ende-recorder--draining) (ende-recorder--drain))))

(provide 'ende-recorder)
;;; ende-recorder.el ends here
