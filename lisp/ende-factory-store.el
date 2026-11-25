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

;; Only registration may create the ledger.  An existing-file connection
;; lets SQLite observe its normal locks and roll back an interrupted write,
;; even when the first command after restarting only displays a receipt.

;;; Code:

(require 'ende-file)
(require 'ende-factory-placement)
(require 'ende-project)
(require 'sqlite)
(require 'url-util)

(defcustom ende-factory-store-directory nil
  "Dedicated private directory allowed to contain the factory ledger.
Nil means the `ende/' directory under the user-wide `user-emacs-directory'.
For storage elsewhere, set this and `ende-factory-store-file' user-wide."
  :type '(choice (const :tag "Default Ende state directory" nil) directory)
  :group 'ende :risky t)

(defcustom ende-factory-store-file (expand-file-name "ende/factories.sqlite3" user-emacs-directory)
  "Absolute local factory database in `ende-factory-store-directory'.
Keep private state outside source directories and authorized checkouts.
Only the user-wide setting is consulted, never a file-local value."
  :type 'file :group 'ende :risky t)

(defconst ende-factory-store--application-id #x454e4446)
(defconst ende-factory-store--version 9)

(defvar ende-factory-store--origin nil "Identity of the ledger in the current transaction.")

(defun ende-factory-store--directory ()
  "Return the user-wide private directory spelling."
  (or (default-value 'ende-factory-store-directory)
      (expand-file-name "ende/" (default-value 'user-emacs-directory))))

(defun ende-factory-store--check-trees (directory sources roots)
  "Exclude ROOTS and both containing trees of selected SOURCES from DIRECTORY."
  (let ((home (ende-factory-placement-true (expand-file-name "~/")))
        (ignore-case (file-name-case-insensitive-p directory)))
    (dolist (source sources)
      (let ((parent (ende-factory-placement-true (file-name-directory (expand-file-name source)))))
        ;; A document directly in HOME does not make all private state a checkout.
        (unless (file-equal-p parent home) (push parent roots))))
    (when (seq-some (lambda (root) (and root (ende-project--contains-p directory root ignore-case))) roots)
      (user-error "Keep factory storage outside source directories and authorized checkouts; relocate the ledger"))))

(defun ende-factory-store--file (&optional sources policies)
  "Validate the user-wide ledger location against SOURCES and POLICIES."
  (let* ((process-environment (default-value 'process-environment))
         (state (ende-factory-store--directory)) (file (default-value 'ende-factory-store-file)))
    (dolist (path (list state file))
      (unless (and (stringp path) (file-name-absolute-p path) (not (file-remote-p path)))
        (user-error "Factory storage requires an absolute local directory and file")))
    (setq state (directory-file-name (expand-file-name state)) file (expand-file-name file))
    (when (or (directory-name-p file) (file-symlink-p state) (not (file-name-parent-directory state))
              (file-equal-p state (expand-file-name "~/")))
      (user-error "Choose a dedicated private factory directory and ledger file; relocate unsafe storage"))
    (ende-file-check-private-directory (file-name-directory file) state)
    (let ((directory (ende-factory-placement-true (file-name-directory file))))
      (when (locate-dominating-file directory (lambda (dir) (seq-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                                                                       '(".git" ".hg" ".svn"))))
        (user-error "Keep factory storage outside checkouts; relocate the ledger"))
      (setq file (expand-file-name (file-name-nondirectory file) directory))
      (ende-factory-store--check-trees directory sources (mapcar (lambda (p) (plist-get p :root)) policies))
      (ende-factory-placement-check-grants (ende-file-sqlite-files file) policies)
      file)))

(defun ende-factory-store--input-guard ()
  "Return a pre-read placement check for each explicitly selected file/import."
  (let* ((file (ende-factory-store--file))
         (tree (let ((process-environment (default-value 'process-environment)))
                 (ende-factory-placement-true (ende-factory-store--directory))))
         (ignore-case (file-name-case-insensitive-p tree)))
    (lambda (named true)
      (when (or (when-let* ((attrs (file-attributes true))) (> (file-attribute-link-number attrs) 1))
                (ende-project--contains-p true tree ignore-case)
                (ende-project--contains-p (ende-factory-placement-true (file-name-directory (expand-file-name named))) tree ignore-case))
        (user-error "Do not use private factory storage or a hard-linked file as factory input: %s" named))
      (let ((process-environment (default-value 'process-environment)))
        (ende-factory-store--check-trees (file-name-directory file) (list named true) nil)))))

(defmacro ende-factory-store--with-transaction (db &rest body)
  "Return BODY's value only after SQLite confirms the commit on DB."
  (declare (indent 1) (debug (form body)))
  (let ((connection (make-symbol "db")) (committed (make-symbol "committed")))
    `(let ((,connection ,db) ,committed)
       (sqlite-execute ,connection "BEGIN IMMEDIATE")
       (unwind-protect
           (prog1 (progn ,@body)
             (unless (setq ,committed (sqlite-commit ,connection))
               (user-error "Cannot commit factory ledger; check open transactions and disk space, then retry")))
         (unless ,committed (sqlite-rollback ,connection))))))

(defun ende-factory-store--schema (db file fresh write)
  "Initialize FRESH DB or validate it for FILE, checking placement for WRITE.
Return the identity of the open ledger."
  (if fresh
      (progn
        (dolist (sql '("CREATE TABLE ledger.origin (path TEXT NOT NULL, uuid TEXT NOT NULL)"
                       "CREATE TABLE ledger.documents (path TEXT PRIMARY KEY, selected TEXT NOT NULL)"
                       "CREATE TABLE ledger.factories (name TEXT PRIMARY KEY, config TEXT NOT NULL REFERENCES documents(path), defaults TEXT NOT NULL, state TEXT NOT NULL)"
                       "CREATE TABLE ledger.inputs (factory TEXT NOT NULL REFERENCES factories(name), path TEXT NOT NULL REFERENCES documents(path), PRIMARY KEY(factory,path))"
                       "CREATE TABLE ledger.tickets (id TEXT PRIMARY KEY, factory TEXT NOT NULL REFERENCES factories(name), source TEXT NOT NULL,
                         title TEXT NOT NULL, request TEXT NOT NULL, context TEXT NOT NULL, settings TEXT NOT NULL)"
                       "CREATE TABLE ledger.events (ticket TEXT NOT NULL REFERENCES tickets(id), seq INTEGER NOT NULL, kind TEXT NOT NULL, at TEXT NOT NULL, PRIMARY KEY(ticket,seq))"
                       "CREATE TABLE ledger.records (ticket TEXT NOT NULL REFERENCES tickets(id), id TEXT NOT NULL, kind TEXT NOT NULL, provider TEXT,
                         item_kind TEXT, payload TEXT NOT NULL, PRIMARY KEY(ticket,id,kind))"
                       "CREATE TABLE ledger.artifacts (ticket TEXT NOT NULL REFERENCES tickets(id), path TEXT NOT NULL, media TEXT NOT NULL, data BLOB NOT NULL, PRIMARY KEY(ticket,path))"
                       "CREATE TABLE ledger.image_links (ticket TEXT NOT NULL, link TEXT NOT NULL, path TEXT NOT NULL,
                         PRIMARY KEY(ticket,link), FOREIGN KEY(ticket,path) REFERENCES artifacts(ticket,path))"))
          (sqlite-execute db sql))
        (sqlite-execute db "INSERT INTO origin VALUES(?,hex(randomblob(16)))" (list file))
        (sqlite-execute db (format "PRAGMA ledger.application_id=%d" ende-factory-store--application-id))
        (sqlite-execute db (format "PRAGMA ledger.user_version=%d" ende-factory-store--version)))
    (unless (and (equal (caar (sqlite-select db "PRAGMA ledger.application_id")) ende-factory-store--application-id)
                 (equal (caar (sqlite-select db "PRAGMA ledger.user_version")) ende-factory-store--version))
      (user-error "Unsupported factory ledger; preserve it and set ende-factory-store-file to a fresh path")))
  (pcase (sqlite-select db "SELECT path,uuid FROM origin")
    (`((,path ,uuid))
     (when (and write (not (equal path file)))
       (user-error "Factory ledger moved from %s; reopen receipts here, but register new work in a fresh ledger" path))
     (list file uuid (unless fresh (file-attribute-file-identifier (file-attributes file)))))
    (_ (user-error "Missing or ambiguous factory ledger origin"))))

(defun ende-factory-store--connect (path file operation function &optional fresh origin)
  "Run FUNCTION in a transaction for OPERATION on PATH destined for FILE.
FRESH initializes a staged ledger.  ORIGIN requires a specific receipt ledger."
  ;; ATTACH with mode=rw works on Emacs 30 and cannot recreate a missing database.
  (let ((uri (concat "file:" (url-hexify-string (encode-coding-string path (or file-name-coding-system
                                                                              default-file-name-coding-system 'utf-8-unix))
                                                (default-value 'url-unreserved-chars)) "?mode=rw"))
        (db (sqlite-open)))
    (unwind-protect
        (condition-case err
            (progn
              (sqlite-execute db "ATTACH DATABASE ? AS ledger" (list uri))
              (if (eq operation 'read)
                  (progn
                    (sqlite-execute db "PRAGMA query_only=ON") (sqlite-execute db "BEGIN")
                    (let ((ende-factory-store--origin (ende-factory-store--schema db file nil nil)))
                      (when (and origin (not (equal origin ende-factory-store--origin)))
                        (user-error "Factory receipt ledger changed; reopen the original ledger"))
                      (funcall function db)))
                (sqlite-execute db "PRAGMA foreign_keys=ON")
                (sqlite-execute db "PRAGMA ledger.synchronous=FULL")
                (ende-factory-store--with-transaction db
                  (let ((ende-factory-store--origin (ende-factory-store--schema db file fresh t)))
                    (funcall function db)))))
          (sqlite-locked-error (user-error "Factory ledger locked; retry after the other transaction closes"))
          (sqlite-error (user-error "Cannot use factory ledger %s: %s; check the database or choose a fresh path"
                                    file (error-message-string err))))
      (sqlite-close db))))

(defun ende-factory-store--call (operation function &optional sources policies origin)
  "Call FUNCTION with the private database for OPERATION: read, register or accept.
SOURCES and POLICIES exclude storage locations.  ORIGIN pins an attachment read.
No connection spans Org I/O."
  (let* ((file (ende-factory-store--file sources policies))
         (exists (file-exists-p file)))
    (ende-file-protect-sqlite file nil t)
    (when (and (not exists) (seq-some #'file-attributes (cdr (ende-file-sqlite-files file))))
      (user-error "Orphaned factory SQLite sidecars; preserve them and check the ledger location"))
    (when (and origin (not (and exists (equal file (car origin)))))
      (user-error "Factory receipt ledger changed; reopen the original ledger"))
    (when (and (not exists) (eq operation 'accept)) (user-error "Register the factory before submitting"))
    (when (or exists (eq operation 'register))
      (unless (sqlite-available-p) (user-error "Factory storage requires SQLite support in Emacs"))
      (with-file-modes #o700
        (if exists (ende-factory-store--connect file file operation function nil origin)
          (make-directory (file-name-directory file) t)
          (ende-factory-store--file sources policies)
          (ende-file-publish-new
           file (lambda (stage)
                  (ende-factory-placement-check-grants (ende-file-sqlite-files stage) policies)
                  (ende-factory-store--connect stage file operation function t))))))))

(defun ende-factory-store--encode (data)
  "Print plain snapshot DATA without truncation for private storage."
  (let ((print-length nil) (print-level nil) (print-circle nil) (print-escape-newlines t) (print-gensym nil))
    (prin1-to-string data)))

(defun ende-factory-store--document (db binding name)
  "Save canonical and selected paths in BINDING for factory NAME on DB.
An explicit replacement may change a base only if no other factory uses it."
  (pcase-let* ((`(,path . ,selected) binding)
               (previous (caar (sqlite-select db "SELECT selected FROM documents WHERE path=?" (list path)))))
    (when (and previous (not (equal (file-name-directory previous) (file-name-directory selected)))
               (sqlite-select db "SELECT name FROM factories WHERE config=? AND name<>?
                                  UNION SELECT factory FROM inputs WHERE path=? AND factory<>? LIMIT 1" (list path name path name)))
      (user-error "Conflicting factory resolution bases for %s: %s and %s; register one base" path
                  (file-name-directory previous) (file-name-directory selected)))
    (sqlite-execute db "INSERT INTO documents VALUES(?,?) ON CONFLICT(path) DO UPDATE SET selected=excluded.selected" (list path selected))))

(defun ende-factory-store-register (name config defaults inputs policies)
  "Save NAME's CONFIG and INPUTS bindings, with DEFAULTS, outside POLICIES.
Each binding is (CANONICAL . SELECTED), checked together at registration."
  (ende-factory-store--call
   'register
   (lambda (db)
     (dolist (binding (cons config inputs)) (ende-factory-store--document db binding name))
     (sqlite-execute db "INSERT INTO factories VALUES(?,?,?,'stopped')
                         ON CONFLICT(name) DO UPDATE SET config=excluded.config, defaults=excluded.defaults"
                     (list name (car config) (ende-factory-store--encode defaults)))
     (sqlite-execute db "DELETE FROM inputs WHERE factory=?" (list name))
     (dolist (path (delete-dups (mapcar #'car inputs))) (sqlite-execute db "INSERT INTO inputs VALUES(?,?)" (list name path)))
     (sqlite-execute db "DELETE FROM documents WHERE path NOT IN (SELECT path FROM inputs UNION SELECT config FROM factories)"))
   (mapcar #'car (cons config inputs)) policies))

(defun ende-factory-store--registrations (db source)
  "Return approved factories and their receipt defaults for SOURCE in DB."
  (mapcar (pcase-lambda (`(,name ,config ,defaults ,state ,selected ,config-selected))
            (cons name (list :config config :config-selected config-selected :defaults (read defaults)
                             :state state :selected selected)))
          (sqlite-select db "SELECT f.name,f.config,f.defaults,f.state,d.selected,c.selected FROM inputs i
                             JOIN factories f ON f.name=i.factory JOIN documents d ON d.path=i.path
                             JOIN documents c ON c.path=f.config WHERE i.path=?" (list source))))

(defun ende-factory-store-registrations (source)
  "Return the approvals for canonical SOURCE, without interpreting its content.
Ordinary chat inspection needs no suitable factory location when no ledger
exists.  Validate all private storage before opening an existing ledger."
  (let ((file (default-value 'ende-factory-store-file))
        (process-environment (default-value 'process-environment)))
    (when (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file))
               (let ((file-name-handler-alist nil)) (file-attributes file)))
      (ende-factory-store--call 'read (lambda (db) (ende-factory-store--registrations db source))))))

(defun ende-factory-store--ticket (db id)
  "Load receipt ID, including attachment metadata, from DB."
  (when-let* ((row (car (sqlite-select db "SELECT source,factory,title,request,context,settings FROM tickets WHERE id=?" (list id)))))
    (list :id id :ledger ende-factory-store--origin :source (nth 0 row) :factory (nth 1 row) :title (nth 2 row)
          :request (nth 3 row) :context (read (nth 4 row)) :settings (read (nth 5 row))
          :records (sqlite-select db "SELECT id,kind,provider,item_kind FROM records WHERE ticket=? ORDER BY id,kind" (list id))
          :artifacts (sqlite-select db "SELECT path,media,length(data) FROM artifacts WHERE ticket=? ORDER BY path" (list id))
          :links (sqlite-select db "SELECT link,path FROM image_links WHERE ticket=? ORDER BY link" (list id))
          :events (sqlite-select db "SELECT kind,at FROM events WHERE ticket=? ORDER BY seq" (list id)))))

(defun ende-factory-store--existing (db source id registrations)
  "Reopen ID from its original SOURCE or an input with current REGISTRATIONS."
  (when (or registrations (sqlite-select db "SELECT 1 FROM tickets WHERE id=? AND source=?" (list id source)))
    (ende-factory-store--ticket db id)))

(defun ende-factory-store-intake (source id)
  "Look up receipt ID or return SOURCE's current approvals."
  (ende-factory-store--call
   'read (lambda (db)
           (let ((registrations (ende-factory-store--registrations db source)))
             (list :registrations registrations :ticket (ende-factory-store--existing db source id registrations))))
   (list source)))

(defun ende-factory-store-accept (id source title snapshot settings policies registration)
  "Accept SNAPSHOT and SETTINGS for ID, SOURCE and TITLE exactly once.
POLICIES exclude tool-accessible storage.  Recheck REGISTRATION inside the write
transaction and return the full committed ticket, including a concurrent winner."
  (let ((factory (symbol-name (plist-get settings :factory))))
    (ende-factory-store--call
     'accept
     (lambda (db)
       (let ((registrations (ende-factory-store--registrations db source)))
         (if-let* ((winner (ende-factory-store--existing db source id registrations))) winner
           (unless (and registration (equal registration (cdr (assoc factory registrations))))
             (user-error "Factory registration changed; check approval and retry"))
           (sqlite-execute db "INSERT INTO tickets VALUES(?,?,?,?,?,?,?)"
                           (list id factory source title (plist-get snapshot :request)
                                 (ende-factory-store--encode (plist-get snapshot :context)) (ende-factory-store--encode settings)))
           (dolist (record (plist-get snapshot :records))
             (sqlite-execute db "INSERT INTO records VALUES(?,?,?,?,?,?)" (cons id record)))
           (dolist (artifact (plist-get snapshot :artifacts))
             (sqlite-execute db "INSERT INTO artifacts VALUES(?,?,?,CAST(? AS BLOB))" (cons id artifact)))
           (dolist (link (plist-get snapshot :links))
             (sqlite-execute db "INSERT INTO image_links VALUES(?,?,?)" (cons id link)))
           (sqlite-execute db "INSERT INTO events VALUES(?,1,'accepted',?)" (list id (format-time-string "%FT%T.%6NZ" nil t)))
           (ende-factory-store--ticket db id))))
     (list source (plist-get registration :config)) policies)))

(defun ende-factory-store-tickets ()
  "List receipt IDs, factory names and request titles, newest first."
  (ende-factory-store--call 'read (lambda (db) (sqlite-select db "SELECT id,factory,title FROM tickets ORDER BY rowid DESC"))))

(defun ende-factory-store-ticket (id)
  "Load ticket ID and its events, independent of all current sources."
  (or (ende-factory-store--call 'read (lambda (db) (ende-factory-store--ticket db id)))
      (user-error "No factory ticket with receipt %s" id)))

(defun ende-factory-store-record (ticket id kind &optional origin)
  "Read TICKET's original JSON payload for record ID and KIND from ORIGIN."
  (ende-factory-store--call 'read (lambda (db) (caar (sqlite-select db "SELECT payload FROM records WHERE ticket=? AND id=? AND kind=?"
                                                                    (list ticket id kind)))) nil nil origin))

(defun ende-factory-store-artifact (ticket path &optional origin)
  "Read TICKET's archived bytes for PATH from ORIGIN without accessing PATH."
  (ende-factory-store--call 'read (lambda (db) (caar (sqlite-select db "SELECT data FROM artifacts WHERE ticket=? AND path=?" (list ticket path))))
                            nil nil origin))

(provide 'ende-factory-store)
;;; ende-factory-store.el ends here
