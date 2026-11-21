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

(defun ende-factory-store--schema (db create)
  "Validate DB, creating the schema in an empty database only when CREATE."
  (let ((id (caar (sqlite-select db "PRAGMA application_id")))
        (version (caar (sqlite-select db "PRAGMA user_version"))))
    (cond
     ((and (= id ende-factory-store--application-id) (= version 1)))
     ((and create (zerop id) (zerop version)
           (not (sqlite-select db "SELECT 1 FROM sqlite_master LIMIT 1")))
      (with-sqlite-transaction db
        (sqlite-execute db "CREATE TABLE factories (name TEXT PRIMARY KEY, config TEXT NOT NULL, defaults TEXT NOT NULL, state TEXT NOT NULL)")
        (sqlite-execute db "CREATE TABLE inputs (factory TEXT NOT NULL REFERENCES factories(name), path TEXT NOT NULL, PRIMARY KEY(factory, path))")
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
       (with-sqlite-transaction db
         (sqlite-execute db (concat "INSERT INTO factories VALUES(?,?,?,'stopped') "
                                    "ON CONFLICT(name) DO UPDATE SET config=excluded.config, defaults=excluded.defaults")
                         (list name config (ende-factory-store--encode defaults)))
         (sqlite-execute db "DELETE FROM inputs WHERE factory=?" (list name))
         (dolist (file inputs)
           (sqlite-execute db "INSERT INTO inputs VALUES(?,?)" (list name file)))))))

(defun ende-factory-store-registration (name input)
  "Return registered factory NAME's defaults if INPUT is approved, else error."
  (or (ende-factory-store--call
       nil (lambda (db)
             (when-let* ((row (car (sqlite-select db "SELECT config,defaults,state FROM factories WHERE name=?" (list name)))))
               (unless (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list name input))
                 (user-error "%s is not an approved input for factory %s" input name))
               (list :config (car row) :defaults (read (nth 1 row)) :state (nth 2 row)))))
      (user-error "Unknown factory %s; register it with ende-factory-register" name)))

(provide 'ende-factory-store)
;;; ende-factory-store.el ends here
