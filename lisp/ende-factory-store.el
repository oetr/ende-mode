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
(require 'ende-project)
(require 'sqlite)
(require 'subr-x)

(defcustom ende-factory-store-directory nil
  "Dedicated private directory allowed to contain the factory ledger.
Nil means the `ende/' directory under the user-wide `user-emacs-directory'.
For private storage elsewhere, set this and `ende-factory-store-file'
user-wide.  Neither an Org document nor its tool grants select storage."
  :type '(choice (const :tag "Default Ende state directory" nil) directory)
  :group 'ende :risky t)

(defcustom ende-factory-store-file
  (expand-file-name "ende/factories.sqlite3" user-emacs-directory)
  "Absolute local factory database in `ende-factory-store-directory'.
Keep private state outside source directories and authorized checkouts.
Relocate a misplaced existing ledger using a consistent SQLite backup;
Ende never moves it or discards its sidecars.
Only the user-wide setting is consulted, never an Org file-local value.
Intake checks an existing ledger without repairing it: use the factory's
normal, private rollback-journal database, not an externally enabled WAL."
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

(defun ende-factory-store--local-truename (path)
  "Resolve local PATH without dispatching through a symlink to a remote handler."
  (when (file-remote-p path) (user-error "Factory storage requires local paths"))
  (let ((true (let ((file-name-handler-alist nil)) (file-truename path))))
    (when (file-remote-p true) (user-error "Factory storage requires local paths"))
    true))

(defun ende-factory-store--checkout-p (directory)
  "Check DIRECTORY for commonplace checkout metadata without running a VCS.
This is an additional refusal, not the private storage boundary."
  (locate-dominating-file
   directory (lambda (dir) (cl-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                                    '(".git" ".hg" ".svn")))))

(defun ende-factory-store--file (&optional sources roots)
  "Return the user-wide ledger path, without touching storage.
SOURCES are input/config files, ROOTS explicit project directories.  They
can rule out a location, never grant one.  Receipt reads need neither."
  (let* ((process-environment (default-value 'process-environment))
         (emacs-dir (default-value 'user-emacs-directory))
         (state (or (default-value 'ende-factory-store-directory)
                    (expand-file-name "ende/" emacs-dir)))
         (file (default-value 'ende-factory-store-file)))
    (dolist (path (list state file))
      (unless (and (stringp path) (file-name-absolute-p path) (not (file-remote-p path)))
        (user-error "Factory storage requires an absolute local directory and file")))
    (let* ((state (directory-file-name (expand-file-name state)))
           ;; Resolve the parent, not the final component.  Redirecting the
           ;; dedicated directory itself must not redefine the boundary.
           (boundary (expand-file-name (file-name-nondirectory state)
                                       (ende-factory-store--local-truename (file-name-directory state))))
           (file (expand-file-name file))
           (directory (ende-factory-store--local-truename (file-name-directory file)))
           (home (ende-factory-store--local-truename (expand-file-name "~/"))))
      (when (or (directory-name-p file) (and (file-exists-p file) (not (file-regular-p file))))
        (user-error "ende-factory-store-file must name a regular file"))
      (unless (and (not (file-symlink-p state))
                   (not (file-equal-p boundary home)) (file-name-parent-directory boundary)
                   (ende-project--contains-p directory boundary (file-name-case-insensitive-p boundary)))
        (user-error "Keep ende-factory-store-file inside its dedicated private ende-factory-store-directory; relocate a misplaced ledger"))
      (when (and (default-value 'ende-factory-store-directory) (file-exists-p state)
                 (not (memq system-type '(ms-dos windows-nt)))
                 (not (and (file-directory-p state)
                           (equal (file-attribute-user-id (file-attributes state)) (user-uid))
                           (zerop (logand (file-modes state) #o077)))))
        (user-error "Use a user-owned private ende-factory-store-directory (0700); relocate unsafe storage"))
      (when (or (ende-factory-store--checkout-p directory)
                (cl-some (lambda (root) (and root (not (file-remote-p root))
                                             (file-in-directory-p directory root))) roots)
                (cl-some (lambda (source)
                           (let ((parent (ende-factory-store--local-truename
                                          (file-name-directory (expand-file-name source)))))
                             ;; A document directly in home does not turn
                             ;; its dedicated private state into a checkout.
                             (and (not (file-equal-p parent home))
                                  (file-in-directory-p directory parent)))) sources))
        (user-error "Keep factory storage outside source directories and authorized checkouts; relocate the ledger"))
      ;; Do not resolve the leaf away: the SQLite protector rejects symlinks
      ;; and hard links for it and each sidecar, before opening the database.
      (expand-file-name (file-name-nondirectory file) directory))))

(defun ende-factory-store--check-probe (file)
  "Refuse FILE if a preliminary lookup could modify storage.
Approval and retry queries precede resolution of the input's policy.  Do
not repair permissions, recover a journal or bootstrap WAL sidecars there."
  (condition-case failure
      (ende-file-protect-sqlite file nil t)
    (user-error (user-error "%s; verify the location and relocate unsafe storage" (error-message-string failure))))
  (unless (and (not (cl-some #'file-exists-p (cdr (ende-file-sqlite-files file))))
               ;; A clean rollback-mode ledger (the factory default) needs
               ;; no journal for SELECT.  Even a read-only WAL connection
               ;; can create -wal/-shm when neither exists yet.
               (equal (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally file nil 18 20)
                        (buffer-string)) "\1\1"))
    (user-error "Cannot safely probe factory storage: retry after other transactions close, or relocate with a consistent rollback-mode backup; do not discard sidecars")))

(defun ende-factory-store--call (create function &optional sources roots)
  "Call FUNCTION with private storage, checked against SOURCES and ROOTS.
Allow creation only when CREATE."
  (let* ((process-environment (default-value 'process-environment))
         (file (ende-factory-store--file sources roots))
         (emacs-dir (default-value 'user-emacs-directory))
         (user-emacs-directory (if (file-remote-p emacs-dir) emacs-dir
                                 (ende-factory-store--local-truename emacs-dir))))
    (unless (sqlite-available-p) (user-error "Factory storage requires SQLite support in Emacs"))
    (with-file-modes #o700
      (when (and (not (file-exists-p file))
                 (cl-some (lambda (name) (or (file-symlink-p name) (file-exists-p name)))
                          (ende-file-sqlite-files file)))
        (user-error "Refusing an orphaned or linked factory ledger; check its location before use"))
      (when (or create (file-exists-p file))
        (let* ((probe (and sources (file-exists-p file)
                           (not (and create (zerop (file-attribute-size (file-attributes file)))))))
               (protect (not probe))
               (db (progn
                     (if probe (ende-factory-store--check-probe file) (ende-file-protect-sqlite file create))
                     (sqlite-open file))))
          (unwind-protect
              (progn
                (sqlite-execute db "PRAGMA foreign_keys=ON")
                (if create (sqlite-execute db "PRAGMA synchronous=FULL")
                  (sqlite-execute db "PRAGMA query_only=ON"))
                (ende-factory-store--schema db create)
                ;; A legacy ledger may have been copied into a different
                ;; registered input/configuration tree.  Approval probes are
                ;; passive until those original canonical paths are known.
                (when sources
                  (ende-factory-store--file
                   (mapcar #'car (sqlite-select db "SELECT config FROM factories UNION SELECT path FROM inputs"))))
                (when create (setq protect t))
                (funcall function db))
            (unwind-protect (sqlite-close db) (ende-file-protect-sqlite file nil (not protect)))))))))

(defun ende-factory-store--encode (data)
  "Print plain snapshot DATA without truncation for private storage."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-escape-newlines t) (print-gensym nil))
    (prin1-to-string data)))

(defun ende-factory-store-register (name config defaults inputs &optional roots)
  "Register NAME with CONFIG, DEFAULTS and INPUTS, outside project ROOTS."
  (ende-factory-store--call
   t (lambda (db)
       (ende-factory-store--with-transaction db
         (sqlite-execute db (concat "INSERT INTO factories VALUES(?,?,?,'stopped') "
                                    "ON CONFLICT(name) DO UPDATE SET config=excluded.config, defaults=excluded.defaults")
                         (list name config (ende-factory-store--encode defaults)))
         (sqlite-execute db "DELETE FROM inputs WHERE factory=?" (list name))
         (dolist (file inputs)
           (sqlite-execute db "INSERT INTO inputs VALUES(?,?)" (list name file)))))
   (cons config inputs) roots))

(defun ende-factory-store-approved-p (file)
  "Whether canonical input FILE is approved by any registered factory."
  (ende-factory-store--call
   nil (lambda (db) (sqlite-select db "SELECT 1 FROM inputs WHERE path=? LIMIT 1" (list file)))
   (list file)))

(defun ende-factory-store-registration (name input &optional roots)
  "Return registered NAME's defaults if INPUT is approved, checking ROOTS."
  (or (ende-factory-store--call
       nil (lambda (db)
             (when-let* ((row (car (sqlite-select db "SELECT config,defaults,state FROM factories WHERE name=?" (list name)))))
               (unless (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list name input))
                 (user-error "%s is not an approved input for factory %s" input name))
               (list :config (car row) :defaults (read (nth 1 row)) :state (nth 2 row))))
       (list input) roots)
      (user-error "Unknown factory %s; register it with ende-factory-register" name)))

(defun ende-factory-store--source-id (db source heading)
  "Look up the immutable receipt for SOURCE and HEADING in DB."
  (caar (sqlite-select db "SELECT id FROM tickets WHERE source=? AND heading=?" (list source heading))))

(defun ende-factory-store-source-id (source heading)
  "Return the previously accepted ticket for SOURCE and HEADING, or nil."
  (ende-factory-store--call nil (lambda (db) (ende-factory-store--source-id db source heading))
                            (list source)))

(defun ende-factory-store-accept (id source heading title snapshot settings &optional roots)
  "Accept SNAPSHOT and SETTINGS for ID, SOURCE, HEADING and TITLE exactly once.
Return the committed ID, which can be the ID of a previous submission.
ROOTS are project directories to exclude, not part of the receipt."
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
             (ende-factory-store--source-id db source heading))))
     (list source) (cons (plist-get (plist-get settings :git) :checkout) roots))))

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
