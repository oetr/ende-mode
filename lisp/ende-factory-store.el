;;; ende-factory-store.el --- Private factory ledger -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Registration and receipts live outside project and tool-payload stores.
;; Reads never bootstrap a factory.  Connections do not outlive a command.

;;; Code:

(require 'ende-file)
(require 'sqlite)
(require 'subr-x)

(defcustom ende-factory-store-file
  (expand-file-name "ende/factories.sqlite3" user-emacs-directory)
  "Private, absolute local factory database outside source checkouts.
Only the user-wide setting is consulted, never an Org file-local value."
  :type 'file :group 'ende :risky t)

(defconst ende-factory-store--application-id #x454e4446)

(defmacro ende-factory-store--with-transaction (db &rest body)
  "Return the value of BODY only after SQLite confirms its commit on DB."
  (declare (indent 1) (debug (form body)))
  ;; `with-sqlite-transaction' returns the body value even if COMMIT fails.
  (let ((connection (make-symbol "connection"))
        (committed (make-symbol "committed")))
    `(let ((,connection ,db) ,committed)
       (unless (sqlite-transaction ,connection)
         (user-error "Cannot start factory ledger transaction; check database access and retry"))
       (unwind-protect
           (prog1 (progn ,@body)
             (unless (setq ,committed (sqlite-commit ,connection))
               (user-error "Cannot commit factory ledger; check for open transactions and available disk space, then retry")))
         (unless ,committed (sqlite-rollback ,connection))))))

(defun ende-factory-store--schema (db create)
  "Validate DB, creating the schema in an empty database only when CREATE."
  (let ((id (caar (sqlite-select db "PRAGMA application_id")))
        (version (caar (sqlite-select db "PRAGMA user_version"))))
    (cond
     ((and (= id ende-factory-store--application-id) (= version 1)))
     ((and create (zerop id) (zerop version)
           (not (sqlite-select db "SELECT 1 FROM sqlite_master LIMIT 1")))
      (ende-factory-store--with-transaction db
        (sqlite-execute db "CREATE TABLE factories (name TEXT PRIMARY KEY, config TEXT NOT NULL, defaults TEXT NOT NULL, state TEXT NOT NULL)")
        (sqlite-execute db "CREATE TABLE inputs (factory TEXT NOT NULL REFERENCES factories(name), path TEXT NOT NULL, PRIMARY KEY(factory, path))")
        (sqlite-execute db (concat "CREATE TABLE tickets (id TEXT PRIMARY KEY, factory TEXT NOT NULL REFERENCES factories(name), "
                                   "source TEXT NOT NULL, heading TEXT NOT NULL, title TEXT NOT NULL, request TEXT NOT NULL, "
                                   "context TEXT NOT NULL, settings TEXT NOT NULL, UNIQUE(source, heading))"))
        (sqlite-execute db (concat "CREATE TABLE events (ticket TEXT NOT NULL REFERENCES tickets(id), seq INTEGER NOT NULL, "
                                   "kind TEXT NOT NULL, at TEXT NOT NULL, PRIMARY KEY(ticket,seq))"))
        (sqlite-execute db (concat "CREATE TABLE records (ticket TEXT NOT NULL REFERENCES tickets(id), "
                                   "id TEXT NOT NULL, kind TEXT NOT NULL, provider TEXT, item_kind TEXT, "
                                   "payload TEXT NOT NULL, PRIMARY KEY(ticket,id,kind))"))
        (sqlite-execute db (concat "CREATE TABLE artifacts (ticket TEXT NOT NULL REFERENCES tickets(id), "
                                   "path TEXT NOT NULL, media TEXT NOT NULL, data BLOB NOT NULL, PRIMARY KEY(ticket,path))"))
        (sqlite-execute db (format "PRAGMA application_id=%d" ende-factory-store--application-id))
        (sqlite-execute db "PRAGMA user_version=1")))
     (t (user-error "Not a supported Ende factory database; check ende-factory-store-file")))))

(defun ende-factory-store--call (create function)
  "Call FUNCTION with the private database; allow creation only when CREATE."
  (let ((file (default-value 'ende-factory-store-file)))
    (unless (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file)))
      (user-error "ende-factory-store-file must name an absolute local file"))
    (setq file (expand-file-name file))
    (when (locate-dominating-file (file-name-directory (file-truename file)) ".git")
      (user-error "Keep ende-factory-store-file outside Git checkouts"))
    (unless (sqlite-available-p) (user-error "Factory storage requires SQLite support in Emacs"))
    (with-file-modes #o700
      (ende-file-protect-sqlite file create)
      (when (or create (file-exists-p file))
        (let ((db (sqlite-open file)))
          (unwind-protect
              (progn
                (sqlite-execute db "PRAGMA foreign_keys=ON")
                (if create (sqlite-execute db "PRAGMA synchronous=FULL")
                  (sqlite-execute db "PRAGMA query_only=ON"))
                (ende-factory-store--schema db create)
                (funcall function db))
            (unwind-protect (sqlite-close db) (ende-file-protect-sqlite file))))))))

(defun ende-factory-store--encode (data)
  "Print plain snapshot DATA without truncation for private storage."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-escape-newlines t) (print-gensym nil))
    (prin1-to-string data)))

(defun ende-factory-store-register (name config defaults inputs)
  "Atomically register stopped factory NAME with CONFIG, DEFAULTS and INPUTS."
  (ende-factory-store--call
   t (lambda (db)
       (ende-factory-store--with-transaction db
         (sqlite-execute db (concat "INSERT INTO factories VALUES(?,?,?,'stopped') "
                                    "ON CONFLICT(name) DO UPDATE SET config=excluded.config, defaults=excluded.defaults")
                         (list name config (ende-factory-store--encode defaults)))
         (sqlite-execute db "DELETE FROM inputs WHERE factory=?" (list name))
         (dolist (file inputs)
           (sqlite-execute db "INSERT INTO inputs VALUES(?,?)" (list name file)))))))

(defun ende-factory-store-approved-p (file)
  "Whether canonical input FILE is approved by any registered factory."
  (ende-factory-store--call
   nil (lambda (db) (sqlite-select db "SELECT 1 FROM inputs WHERE path=? LIMIT 1" (list file)))))

(defun ende-factory-store-registration (name input)
  "Return registered factory NAME's defaults if INPUT is approved, else error."
  (or (ende-factory-store--call
       nil (lambda (db)
             (when-let* ((row (car (sqlite-select db "SELECT config,defaults,state FROM factories WHERE name=?" (list name)))))
               (unless (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list name input))
                 (user-error "%s is not an approved input for factory %s" input name))
               (list :config (car row) :defaults (read (nth 1 row)) :state (nth 2 row)))))
      (user-error "Unknown factory %s; register it with ende-factory-register" name)))

(defun ende-factory-store--source-id (db source heading)
  "Look up the immutable receipt for SOURCE and HEADING in DB."
  (caar (sqlite-select db "SELECT id FROM tickets WHERE source=? AND heading=?" (list source heading))))

(defun ende-factory-store-source-id (source heading)
  "Return the previously accepted ticket for SOURCE and HEADING, or nil."
  (ende-factory-store--call nil (lambda (db) (ende-factory-store--source-id db source heading))))

(defun ende-factory-store-accept (id source heading title snapshot settings)
  "Accept SNAPSHOT and SETTINGS for ID, SOURCE, HEADING and TITLE exactly once.
Return the committed ID, which can be the ID of a previous submission."
  (let ((factory (symbol-name (plist-get settings :factory))))
    (ende-factory-store--call
     t (lambda (db)
         (ende-factory-store--with-transaction db
           ;; Check approval in the write transaction as well as before capture.
           (unless (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list factory source))
             (user-error "%s is no longer approved by factory %s" source factory))
           (if (= 1 (sqlite-execute
                     db (concat "INSERT INTO tickets VALUES(?,?,?,?,?,?,?,?) "
                                "ON CONFLICT(source,heading) DO NOTHING")
                     (list id factory source heading title (plist-get snapshot :request)
                           (ende-factory-store--encode (plist-get snapshot :context))
                           (ende-factory-store--encode settings))))
               (progn
                 (dolist (record (plist-get snapshot :records))
                   (sqlite-execute db "INSERT INTO records VALUES(?,?,?,?,?,?)" (cons id record)))
                 (dolist (artifact (plist-get snapshot :artifacts))
                   (sqlite-execute db "INSERT INTO artifacts VALUES(?,?,?,CAST(? AS BLOB))" (cons id artifact)))
                 (sqlite-execute db "INSERT INTO events VALUES(?,1,'accepted',?)"
                                 (list id (format-time-string "%FT%T.%6NZ" nil t)))
                 id)
             (ende-factory-store--source-id db source heading)))))))

(defun ende-factory-store-tickets ()
  "List receipt IDs, factory names and request titles, newest first."
  (ende-factory-store--call
   nil (lambda (db) (sqlite-select db "SELECT id,factory,title FROM tickets ORDER BY rowid DESC"))))

(defun ende-factory-store-ticket (id)
  "Load ticket ID and its events, independent of all current sources."
  (or (ende-factory-store--call
       nil (lambda (db)
             (when-let* ((row (car (sqlite-select db (concat "SELECT source,heading,title,request,context,settings "
                                                             "FROM tickets WHERE id=?") (list id)))))
               (list :id id :source (nth 0 row) :heading-id (nth 1 row) :title (nth 2 row)
                     :request (nth 3 row) :context (read (nth 4 row)) :settings (read (nth 5 row))
                     :records (sqlite-select db "SELECT id,kind,provider,item_kind FROM records WHERE ticket=? ORDER BY id,kind" (list id))
                     :artifacts (sqlite-select db "SELECT path,media,length(data) FROM artifacts WHERE ticket=? ORDER BY path" (list id))
                     :events (sqlite-select db "SELECT kind,at FROM events WHERE ticket=? ORDER BY seq" (list id))))))
      (user-error "No factory ticket with receipt %s" id)))

(defun ende-factory-store-record (ticket id kind)
  "Read TICKET's original JSON payload for record ID and KIND."
  (ende-factory-store--call
   nil (lambda (db) (caar (sqlite-select db "SELECT payload FROM records WHERE ticket=? AND id=? AND kind=?"
                                         (list ticket id kind))))))

(defun ende-factory-store-artifact (ticket path)
  "Read TICKET's archived bytes for PATH, without accessing that path."
  (ende-factory-store--call
   nil (lambda (db) (caar (sqlite-select db "SELECT data FROM artifacts WHERE ticket=? AND path=?"
                                         (list ticket path))))))

(provide 'ende-factory-store)
;;; ende-factory-store.el ends here
