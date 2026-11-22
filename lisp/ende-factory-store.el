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
(require 'ende-factory-placement)
(require 'ende-project)
(require 'sqlite)
(require 'subr-x)
(require 'url-util)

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
Intake supports SQLite crash recovery for a verified private rollback-mode
ledger, not an externally enabled WAL."
  :type 'file :group 'ende :risky t)

(defconst ende-factory-store--application-id #x454e4446)

(defcustom ende-factory-store-recovery-directory nil
  "Separate private directory for disposable factory rollback views.
Nil uses `ende-factory-recovery/' under the user-wide Emacs directory.
Explicit registration reserves a location outside all registered source
trees and project roots.  After moving storage, re-register the factories
on a clean ledger to renew that proof before crash recovery is needed."
  :type '(choice (const :tag "Default recovery directory" nil) directory)
  :group 'ende :risky t)

(defmacro ende-factory-store--with-transaction (db &rest body)
  "Return the value of BODY only after SQLite confirms its commit on DB."
  (declare (indent 1) (debug (form body)))
  ;; `with-sqlite-transaction' returns the body value even if COMMIT fails.
  (let ((connection (make-symbol "connection"))
        (committed (make-symbol "committed")))
    `(let ((,connection ,db) ,committed)
       ;; Serialize the duplicate/approval decision with other writers from
       ;; its first SELECT.  A real reader can still block the final commit.
       (condition-case nil (sqlite-execute ,connection "BEGIN IMMEDIATE")
         (sqlite-locked-error (user-error "Factory ledger locked; retry after the other transaction closes")))
       (unwind-protect
           (prog1 (progn ,@body)
             (unless (setq ,committed (sqlite-commit ,connection))
               (user-error "Cannot commit factory ledger; check for open transactions and available disk space, then retry")))
         (unless ,committed (sqlite-rollback ,connection))))))

(defun ende-factory-store--schema (db create)
  "Validate DB's attached ledger.  Bootstrap only at path CREATE.
With CREATE :probe, merely return :empty for an initializable database."
  (let* ((id (caar (sqlite-select db "PRAGMA ledger.application_id")))
         (version (caar (sqlite-select db "PRAGMA ledger.user_version")))
         (empty (and create (eql id 0) (eql version 0)
                     (equal '((0)) (sqlite-select db "SELECT count(*) FROM ledger.sqlite_master")))))
    (cond
     ((and (eql id ende-factory-store--application-id) (memq version '(1 2 3 4))))
     ((and empty (eq create :probe)) :empty)
     ((and empty (stringp create))
      (let ((reserved (ende-factory-store--before-first-transaction create)))
        (ende-factory-store--with-transaction db
          (ende-factory-store--begin-initialization create reserved)
          (sqlite-execute db "CREATE TABLE ledger.factories (name TEXT PRIMARY KEY, config TEXT NOT NULL, defaults TEXT NOT NULL, state TEXT NOT NULL)")
          (sqlite-execute db "CREATE TABLE ledger.inputs (factory TEXT NOT NULL REFERENCES factories(name), path TEXT NOT NULL, PRIMARY KEY(factory, path))")
          (sqlite-execute db (concat "CREATE TABLE ledger.tickets (id TEXT PRIMARY KEY, factory TEXT NOT NULL REFERENCES factories(name), "
                                     "source TEXT NOT NULL, heading TEXT NOT NULL, title TEXT NOT NULL, request TEXT NOT NULL, "
                                     "context TEXT NOT NULL, settings TEXT NOT NULL, UNIQUE(source, heading))"))
          (sqlite-execute db (concat "CREATE TABLE ledger.events (ticket TEXT NOT NULL REFERENCES tickets(id), seq INTEGER NOT NULL, "
                                     "kind TEXT NOT NULL, at TEXT NOT NULL, PRIMARY KEY(ticket,seq))"))
          (sqlite-execute db (concat "CREATE TABLE ledger.records (ticket TEXT NOT NULL REFERENCES tickets(id), "
                                     "id TEXT NOT NULL, kind TEXT NOT NULL, provider TEXT, item_kind TEXT, "
                                     "payload TEXT NOT NULL, PRIMARY KEY(ticket,id,kind))"))
          (sqlite-execute db (concat "CREATE TABLE ledger.artifacts (ticket TEXT NOT NULL REFERENCES tickets(id), "
                                     "path TEXT NOT NULL, media TEXT NOT NULL, data BLOB NOT NULL, PRIMARY KEY(ticket,path))"))
          (sqlite-execute db (format "PRAGMA ledger.application_id=%d" ende-factory-store--application-id))
          (ende-factory-store--generation-schema db))))
     (t (user-error "Not a supported Ende factory database; check ende-factory-store-file")))))

(defalias 'ende-factory-store--local-truename #'ende-factory-placement-true)

(defun ende-factory-store--checkout-p (directory)
  "Check DIRECTORY for commonplace checkout metadata without running a VCS.
This is an additional refusal, not the private storage boundary."
  (locate-dominating-file
   directory (lambda (dir) (cl-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                                    '(".git" ".hg" ".svn")))))

(defun ende-factory-store--check-source-trees (directory sources roots home)
  "Exclude checkouts, ROOTS and parent trees of SOURCES from DIRECTORY.
A document directly in HOME does not make its private state a checkout."
  (let ((ignore-case (file-name-case-insensitive-p directory)))
    (when (or (ende-factory-store--checkout-p directory)
              (cl-some (lambda (root)
                         (and root (not (file-remote-p root))
                              (ende-project--contains-p directory (ende-factory-store--local-truename root) ignore-case))) roots)
              (cl-some (lambda (dir)
                         (let ((parent (ende-factory-store--local-truename dir)))
                           (and (not (file-equal-p parent home)) (ende-project--contains-p directory parent ignore-case))))
                       (delete-dups (mapcar (lambda (source) (file-name-directory (expand-file-name source))) sources))))
      (user-error "Keep factory storage outside source directories and authorized checkouts; relocate the ledger"))))

(defun ende-factory-store--file (&optional sources roots)
  "Return the user-wide ledger path, without touching storage.
SOURCES are input/config files, ROOTS explicit project directories.  They
can rule out a location, never grant one.  Receipt reads need neither."
  (unless (and (proper-list-p roots) (cl-every (lambda (root) (or (null root) (stringp root))) roots))
    (user-error "Factory roots must be a list of excluded project directories"))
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
      (ende-file-check-private-directory (file-name-directory file) state)
      (ende-factory-store--check-source-trees directory sources roots home)
      ;; Do not resolve the leaf away: the SQLite protector rejects symlinks
      ;; and hard links for it and each sidecar, before opening the database.
      (expand-file-name (file-name-nondirectory file) directory))))

(defun ende-factory-store--dd (file &rest operands)
  "Read FILE with dd and OPERANDS in a SQLite-free process.
On POSIX, closing *any* descriptor for the database in this process can
drop another connection's SQLite locks.  In particular, do not supply
FILE as `call-process' standard input: Emacs itself would open it."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((default-directory (file-name-directory file))
          (exec-path (seq-filter (lambda (dir) (and dir (file-name-absolute-p dir)))
                                 (default-value 'exec-path)))
          (process-environment (default-value 'process-environment))
          (coding-system-for-write (or file-name-coding-system default-file-name-coding-system 'utf-8-unix))
          (coding-system-for-read 'no-conversion))
      (unless (equal 0 (apply #'call-process (or (executable-find "dd") (user-error "Factory I/O requires dd"))
                              nil '(t nil) nil (concat "if=" file) operands))
        (user-error "Cannot read factory storage: %s" file))
      (buffer-string))))

(defun ende-factory-store--initial-journal-hash (file)
  "Hash FILE if it is SQLite's header-only journal for an empty database.
No valid magic, no journaled pages, original size zero, one 512-byte
sector.  Bytes 12..15 are SQLite's random checksum seed.  Leave anything
ambiguous alone; SQLite itself handles locks and journal removal."
  (and (= 512 (file-attribute-size (file-attributes file)))
       (let* ((bytes (ende-factory-store--dd file "bs=512" "count=1"))
              (page (and (= 512 (length bytes)) (seq-reduce (lambda (n b) (+ (ash n 8) b)) (substring bytes 24 28) 0))))
         (and page (equal (substring bytes 0 12) (make-string 12 0))
              (equal (substring bytes 16 24) (unibyte-string 0 0 0 0 0 0 2 0))
              (<= 512 page 65536) (zerop (logand page (1- page)))
              (equal (substring bytes 28) (make-string (- 512 28) 0))
              (secure-hash 'sha256 bytes)))))

(defun ende-factory-store--check-probe (file &optional initialize)
  "Check FILE without modifying it.  Only INITIALIZE permits a zero-byte DB."
  (mapc #'ende-factory-store--private-leaf (ende-file-sqlite-files file))
  (unless (and (not (file-exists-p (concat file "-wal"))) (not (file-exists-p (concat file "-shm")))
               ;; Even a read-only WAL connection can create -wal/-shm.
               (let ((size (file-attribute-size (file-attributes file))) (journal (concat file "-journal")))
                 (if (zerop size)
                     (and initialize
                          (let ((main (ende-factory-store--initial-main file)))
                            ;; A prior publisher might have died before sync.
                            (ende-factory-store--barrier (if (file-attributes journal) (ende-factory-store--initial-pair file) main))
                            t))
                   ;; A nonempty unmarked SQLite file (even if it has no
                   ;; remaining tables) is not an interrupted bootstrap.
                   (and (>= size 72)
                        (let ((header (ende-factory-store--dd file "bs=72" "count=1")))
                          (and (= 72 (length header)) (string-prefix-p "SQLite format 3\0" header)
                               (equal (substring header 18 20) "\1\1")
                               (= (seq-reduce (lambda (n b) (+ (ash n 8) b)) (substring header 68) 0)
                                  ende-factory-store--application-id)))))))
    (user-error "Use a private rollback-mode factory ledger; relocate with a consistent SQLite backup")))

(define-error 'ende-factory-store--needs-rollback "Factory ledger needs SQLite recovery" 'user-error)

(defun ende-factory-store--registrations (db)
  "Return all committed source paths in DB or fail on an incomplete read."
  ;; `sqlite-select' can return partial rows on a sqlite3_step failure.
  (let ((rows (nreverse (sqlite-select db "SELECT config FROM factories UNION SELECT path FROM inputs UNION ALL SELECT NULL"))))
    (unless (equal (pop rows) '(nil)) (user-error "Cannot read factory registrations; check the database and retry"))
    (mapcar #'car rows)))

(defun ende-factory-store--probe-registrations (db create)
  "Read registered paths without bootstrapping an empty DB, even for CREATE."
  (unless (eq :empty (ende-factory-store--schema db (and create :probe)))
    (ende-factory-store--registrations db)))

(defun ende-factory-store--check-location (file sources &optional roots)
  "Check that FILE is still the private ledger outside SOURCES and ROOTS."
  (unless (equal file (ende-factory-store--file sources roots))
    (user-error "Factory ledger location changed; check the private directory and retry")))

(defun ende-factory-store--recovery-area (file sources roots)
  "Return FILE's independently configured recovery area, without creating it.
SOURCES and ROOTS can only exclude this location."
  (let* ((process-environment (default-value 'process-environment))
         (base (or (default-value 'ende-factory-store-recovery-directory)
                   (expand-file-name "ende-factory-recovery" (default-value 'user-emacs-directory)))))
    (unless (and (stringp base) (file-name-absolute-p base) (not (file-remote-p base)))
      (user-error "Set an absolute local factory recovery directory"))
    (setq base (directory-file-name (expand-file-name base)))
    (ende-file-check-private-directory base base)
    (let* ((base (ende-factory-store--local-truename base))
           (dir (file-name-directory file))
           (home (ende-factory-store--local-truename (expand-file-name "~/")))
           (area (expand-file-name (secure-hash 'sha256 file) base)))
      (when (or (file-equal-p base home) (not (file-name-parent-directory base))
                (ende-project--contains-p dir base (file-name-case-insensitive-p base))
                (ende-project--contains-p base dir (file-name-case-insensitive-p dir)))
        (user-error "Keep the factory recovery directory separate from the ledger; relocate storage"))
      (ende-file-check-private-directory area base)
      (ende-factory-store--check-source-trees area sources roots home)
      area)))

(defun ende-factory-store--input-guard ()
  "Return a pre-read check excluding both private factory storage trees."
  (let* ((file (ende-factory-store--file))
         (trees (list (ende-factory-placement-true
                       (or (default-value 'ende-factory-store-directory)
                           (expand-file-name "ende" (default-value 'user-emacs-directory))))
                      (ende-factory-store--recovery-area file nil nil))))
    (lambda (named true)
      ;; A hard-linked input has no unique containing tree.  In particular,
      ;; even opening and closing the ledger as text can drop SQLite locks.
      (when (or (when-let* ((attrs (file-attributes true))) (> (file-attribute-link-number attrs) 1))
                (cl-some (lambda (tree)
                           (let ((ignore-case (file-name-case-insensitive-p tree)))
                             (or (ende-project--contains-p true tree ignore-case)
                                 (ende-project--contains-p (ende-factory-placement-true (file-name-directory named)) tree ignore-case))))
                         trees))
        (user-error "Do not use private factory storage or a hard-linked file as factory input: %s" named)))))

(defun ende-factory-store--private-leaf (path)
  "Return PATH if absent or a private regular factory file; never repair it."
  (when-let* ((attrs (file-attributes path 'integer)))
    (unless (and (null (file-attribute-type attrs)) (file-regular-p path)
                 (= 1 (file-attribute-link-number attrs))
                 (or (memq system-type '(windows-nt ms-dos))
                     (and (= (user-uid) (file-attribute-user-id attrs)) (= #o600 (file-modes path 'nofollow)))))
      (user-error "Expected a private, user-owned factory file (0600) at %s; relocate unsafe storage" path)))
  path)

(defun ende-factory-store--seal-file (area)
  "Return the checked proof path in independent AREA."
  (ende-factory-store--private-leaf (expand-file-name "registration" area)))

(defun ende-factory-store--digest-p (value)
  "Whether VALUE can name a content-addressed factory certificate."
  (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun ende-factory-store--proof-text (path)
  "Read a bounded, private proof from PATH."
  (when-let* ((attrs (file-attributes (ende-factory-store--private-leaf path))))
    (when (> (file-attribute-size attrs) (* 4 1024 1024)) (user-error "Oversized factory placement proof"))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents path))
      (buffer-string))))

(defun ende-factory-store--placement-file (file hash)
  "Name the immutable placement certificate HASH beside private FILE."
  (unless (ende-factory-store--digest-p hash) (user-error "Missing factory placement certificate; re-register"))
  (concat file ".placement-" hash))

(defun ende-factory-store--save-placement (file placement)
  "Store independent PLACEMENT for FILE.  The ledger receives only its digest."
  (let* ((text (ende-factory-store--encode placement)) (hash (secure-hash 'sha256 text))
         (path (ende-factory-store--placement-file file hash)))
    (unless (file-exists-p (ende-factory-store--private-leaf path))
      (ende-file-write-new path text 'utf-8-unix #o600))
    (unless (equal text (ende-factory-store--proof-text path)) (user-error "Damaged factory placement proof"))
    hash))

(defun ende-factory-store--placement (file hash)
  "Read the certified placement HASH for FILE, or nil for missing evidence."
  (when-let* ((text (ende-factory-store--proof-text (ende-factory-store--placement-file file hash))))
    (unless (equal hash (secure-hash 'sha256 text)) (user-error "Damaged factory placement; re-register"))
    (read text)))

(defun ende-factory-store--check-placements (file area hashes &optional live renewal)
  "Check FILE and AREA against certificates HASHES, never against raw DB rows.
With LIVE check current documents outside any SQLite transaction.  RENEWAL
is a separately revalidated replacement, only during explicit registration."
  (let ((ende-chat-config--check-input (and live (ende-factory-store--input-guard))) sources roots)
    (dolist (hash (delete-dups (copy-sequence hashes)))
      (let ((placement (or (ende-factory-store--placement file hash) (user-error "Missing factory placement; re-register"))))
        (when live
          (condition-case failure (ende-factory-placement-check placement renewal)
            (file-error (user-error "Unavailable factory placement evidence; re-register (%s)" (error-message-string failure)))))
        (setq sources (nconc (ende-factory-placement-names placement :paths) sources)
              roots (nconc (ende-factory-placement-names placement :roots) roots))))
    (ende-factory-store--check-location file sources roots)
    (unless (equal area (ende-factory-store--recovery-area file sources roots))
      (user-error "Factory recovery location changed; re-register"))))

(defun ende-factory-store--witness-page (file page size)
  "Hash one opaque SQLite PAGE of SIZE bytes in FILE, or return nil.
Clean registration obtains its coordinates from SQLite itself.  Never
parse provisional rows, and never read or allocate an unbounded range."
  (when (and (> page 1) (<= 512 size 65536) (zerop (logand size (1- size)))
             (<= (* page size) (file-attribute-size (file-attributes file))))
    (let ((bytes (ende-factory-store--dd file (format "bs=%d" size) (format "skip=%d" (1- page)) "count=1")))
      (and (= size (length bytes)) (secure-hash 'sha256 bytes)))))

(defun ende-factory-store--id (path)
  "Return the device/inode identity at PATH, or nil when absent."
  (when-let* ((attrs (file-attributes path))) (file-attribute-file-identifier attrs)))

(defun ende-factory-store--binding (file area)
  "Identify the ledger FILE, actual AREA and its private reservation leaf."
  (list file (ende-factory-store--id file) area (ende-factory-store--id area)
        (ende-factory-store--id (ende-factory-store--seal-file area))))

(defun ende-factory-store--barrier (path)
  "Require a checked filesystem durability barrier for PATH and its directory.
Sync the filesystem, not just a leaf: publication can introduce multiple
new directory entries.  Do not fall back to bare rename or `unix-sync'."
  (let ((default-directory (file-name-directory path))
        (exec-path (seq-filter (lambda (dir) (and dir (file-name-absolute-p dir))) (default-value 'exec-path)))
        (process-environment (default-value 'process-environment)))
    (unless (equal 0 (call-process (or (executable-find "sync") (user-error "Factory registration needs sync -f"))
                                   nil nil nil "-f" "--" path))
      (user-error "Cannot durably publish factory proof (sync -f); check storage and retry"))))

(defun ende-factory-store--initial-id (path)
  "Return the device/inode identity of existing PATH or refuse."
  (file-attribute-file-identifier (or (file-attributes path) (user-error "Missing factory initialization object: %s" path))))

(defun ende-factory-store--initial-seal (file kind facts &optional publish after)
  "Check an exact initialization seal of KIND for FILE and FACTS.
PUBLISH exclusively creates a missing seal.  AFTER, if non-nil, is the
newest filesystem ctime in FACTS.  Require a strictly later filesystem
tick before relying on those stamps: inode numbers can be recycled."
  (let* ((area (concat file ".initializing"))
         (dir (directory-file-name (file-name-directory file)))
         (base (directory-file-name (ende-factory-store--local-truename
                                     (or (default-value 'ende-factory-store-directory)
                                         (expand-file-name "ende" (default-value 'user-emacs-directory))))))
         (binding (list (ende-factory-store--initial-id area))))
    (ende-file-check-private-directory area dir)
    (unless (equal (file-attribute-device-number (file-attributes area)) (file-attribute-device-number (file-attributes dir)))
      (user-error "Keep factory initialization proof on the ledger filesystem"))
    (while (progn (push (list dir (ende-factory-store--initial-id dir)) binding) (not (equal dir base)))
      (setq dir (directory-file-name (or (file-name-parent-directory dir) (user-error "Factory initialization boundary changed")))))
    ;; No member, config, receipt or placement can be encoded as authority
    ;; here.  Only compare text computed from the actual filesystem objects.
    (let* ((text (ende-factory-store--encode (list 'ende-initialization-1 kind file binding facts)))
           (path (expand-file-name (secure-hash 'sha256 text) area)))
      (when (and publish (not (file-attributes (ende-factory-store--private-leaf path))))
        (ende-file-write-new
         path text 'utf-8-unix #o600
         (when after
           (lambda (stage)
             (let ((tries 0))
               (while (and (< tries 100) (not (time-less-p after (file-attribute-status-change-time (file-attributes stage)))))
                 (cl-incf tries) (sleep-for 0.025) (set-file-times stage nil 'nofollow))
               (unless (time-less-p after (file-attribute-status-change-time (file-attributes stage)))
                 (user-error "Cannot distinguish factory initialization generations on this filesystem")))))))
      (unless (and (equal text (ende-factory-store--proof-text path))
                   (or (not after) (time-less-p after (file-attribute-status-change-time (file-attributes path)))))
        (user-error "Unidentified factory initialization; leave its files intact and relocate storage"))
      (when publish (ende-factory-store--barrier path))
      path)))

(defun ende-factory-store--initial-stamp (path)
  "Identify checked private PATH, including status time to guard inode reuse."
  (let ((attrs (file-attributes (ende-factory-store--private-leaf path))))
    (unless attrs (user-error "Missing factory initialization file: %s" path))
    (file-attribute-collect attrs 'device-number 'inode-number 'status-change-time 'modification-time 'size)))

(defun ende-factory-store--initial-main (file &optional publish)
  "Check the exclusively created, still empty main FILE.  Optionally PUBLISH."
  (let ((stamp (ende-factory-store--initial-stamp file)))
    (unless (zerop (nth 4 stamp)) (user-error "Not an empty factory ledger"))
    (ende-factory-store--initial-seal file 'main stamp publish (nth 2 stamp))))

(defun ende-factory-store--initial-pair (file &optional publish)
  "Check FILE and its particular journal in the protected directory.
PUBLISH may certify `empty' after exclusive creation or `begun' under lock."
  (let* ((journal (concat file "-journal")) (main (ende-factory-store--initial-stamp file))
         (side (ende-factory-store--initial-stamp journal)) (size (nth 4 side))
         (directory-time (file-attribute-status-change-time (file-attributes (file-name-directory file))))
         (hash (unless (zerop size) (or (ende-factory-store--initial-journal-hash journal)
                                        (user-error "Ambiguous factory initialization journal; leave it intact")))))
    (unless (and (zerop (nth 4 main)) (not (and hash (eq publish 'empty))))
      (user-error "Factory initialization changed before publication"))
    (ende-factory-store--initial-seal file (if hash 'begun 'empty) (list directory-time main side hash) publish
                                     (car (last (sort (list directory-time (nth 2 main) (nth 2 side)) #'time-less-p))))))

(defun ende-factory-store--initial-origin (path)
  "Identify an empty PATH across hard-link publication (which changes ctime)."
  (let ((stamp (ende-factory-store--initial-stamp path)))
    (unless (zerop (nth 4 stamp)) (user-error "Expected an empty factory initialization file"))
    (list (seq-take stamp 2) (nth 3 stamp))))

(defun ende-factory-store--reserve-initial (file fresh)
  "Exclusively publish FILE's new journal, also a new main file if FRESH.
Record the staged inodes durably *before* linking them to final names.
Never infer journal ownership from the main file or from a byte pattern."
  (let ((area (concat file ".initializing")) (journal (concat file "-journal")) objects)
    (if (not fresh) (ende-factory-store--initial-main file)
      (ende-file-check-private-directory area (file-name-directory file))
      (unless (file-directory-p area) (make-directory area)))
    (cl-labels ((reserve (main side)
                  (setq objects (mapcar #'ende-factory-store--initial-origin (list main side)))
                  (ende-factory-store--initial-seal file 'reserved objects t
                                                   (car (last (sort (mapcar #'cadr objects) #'time-less-p))))))
      (ende-file-write-new journal "" 'no-conversion #o600
                           (lambda (side)
                             (if fresh (ende-file-write-new file "" 'no-conversion #o600 (lambda (main) (reserve main side)))
                               (reserve file side)))))
    (unless (equal objects (mapcar #'ende-factory-store--initial-origin (list file journal)))
      (user-error "Factory initialization changed during exclusive publication"))
    (ende-factory-store--initial-seal file 'reserved objects)
    (ende-factory-store--initial-main file fresh)
    (ende-factory-store--initial-pair file 'empty)))

(defun ende-factory-store--initial-names (file journal)
  "Identify FILE and JOURNAL and detect re-linking, even with recycled inodes."
  (list (file-attribute-status-change-time (file-attributes (file-name-directory file)))
        (ende-factory-store--initial-id file) (ende-factory-store--initial-id journal)))

(defun ende-factory-store--before-first-transaction (file)
  "Return the reserved objects for FILE just before BEGIN IMMEDIATE.
SQLite itself can remove a confirmed header-only journal on its first
writable read.  Only reserve a new inode if the name is actually absent."
  (let ((journal (concat file "-journal")))
    (unless (file-attributes journal)
      (ende-factory-store--check-probe file t)
      (ende-factory-store--reserve-initial file nil))
    (prog1 (ende-factory-store--initial-names file journal)
      (ende-factory-store--check-probe file t))))

(defun ende-factory-store--begin-initialization (file names)
  "Under SQLite's writer lock certify FILE's actual first journal for NAMES."
  (unless (equal names (ende-factory-store--initial-names file (concat file "-journal")))
    (user-error "SQLite did not retain the reserved factory initialization objects"))
  (ende-factory-store--initial-main file)
  (ende-factory-store--initial-pair file 'begun))

(defun ende-factory-store--record-path (file kind)
  "Return the checked independent KIND record for FILE."
  (ende-factory-store--private-leaf (concat file (pcase-exhaustive kind ('stable ".registration") ('candidate ".candidate")))))

(defun ende-factory-store--record (file kind)
  "Read FILE's private KIND record, distinguishing absence from corruption."
  (when-let* ((text (ende-factory-store--proof-text (ende-factory-store--record-path file kind))))
    (or (condition-case nil
            (pcase (read text)
              (`(factory-4 ,data ,hash)
               (when (and (eq (plist-get data :kind) kind) (ende-factory-store--digest-p (plist-get data :to))
                          (equal hash (secure-hash 'sha256 (ende-factory-store--encode data)))) data)))
          (error nil))
        (user-error "Damaged private factory generation record; check storage and re-register"))))

(defun ende-factory-store--publish (file data)
  "Atomically publish and sync DATA without unlinking FILE's prior proof first."
  (let* ((kind (plist-get data :kind)) (path (ende-factory-store--record-path file kind))
         (text (ende-factory-store--encode (list 'factory-4 data (secure-hash 'sha256 (ende-factory-store--encode data)))))
         (stage (make-temp-file (expand-file-name ".registration-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix) (write-region-inhibit-fsync nil)) (write-region text nil stage nil 'silent))
          (ende-factory-store--private-leaf stage)
          (rename-file stage (ende-factory-store--record-path file kind) t)
          (ende-factory-store--barrier path)
          (unless (equal data (ende-factory-store--record file kind)) (user-error "Factory proof changed during publication; retry")))
      (when (file-exists-p stage) (delete-file stage)))))

(defun ende-factory-store--page-proof (db file table)
  "Measure TABLE's opaque nonce page in committed FILE while DB serializes writers."
  (let* ((page (caar (sqlite-select db "SELECT rootpage FROM ledger.sqlite_master WHERE name=?" (list table))))
         (size (caar (sqlite-select db "PRAGMA ledger.page_size")))
         (hash (ende-factory-store--witness-page file page size)))
    (unless hash (user-error "Cannot certify committed factory nonce page; retry"))
    (list page size hash)))

(defun ende-factory-store--matches-page (file record)
  "Check FILE's raw page against RECORD, never reading provisional membership."
  (pcase (plist-get record :page)
    (`(,page ,size ,hash) (and (ende-factory-store--digest-p hash) (equal hash (ende-factory-store--witness-page file page size))))))

(defun ende-factory-store--sealed-p (file area &optional live)
  "Return the certified binding of FILE and AREA, or nil.
With LIVE also check the current placement of every applicable factory."
  (let* ((stable (ende-factory-store--record file 'stable)) (next (ende-factory-store--record file 'candidate))
         ;; Once settled, even an undeletable candidate cannot authorize a
         ;; restore from BEFORE activation (its staged nonce is present there).
         (pending (unless (equal (plist-get next :to) (plist-get stable :to)) next))
         (binding (ende-factory-store--binding file area))
         (hashes (append (plist-get stable :new) (plist-get pending :old) (plist-get pending :new))))
    (when (and (cl-every #'identity binding) (consp hashes) (not (memq :uncertified hashes))
               (cl-every (lambda (record) (and (consp (plist-get record :new)) (equal binding (plist-get record :binding))))
                         (delq nil (list stable pending)))
               (or (ende-factory-store--matches-page file pending) (ende-factory-store--matches-page file stable)))
      ;; A nonce identifies the ledger, not a choice of which outstanding
      ;; placement to ignore.  Both must exclude the scratch destination.
      (when live (ende-factory-store--check-placements file area hashes t))
      binding)))

(defun ende-factory-store--placement-rows (db &optional legacy)
  "Read the complete committed per-factory placement references on DB."
  (let ((rows (nreverse (sqlite-select db (concat (if (memq legacy '(1 2)) "SELECT name,NULL,NULL FROM factories"
                                                    "SELECT f.name,r.location,p.digest FROM factories f
LEFT JOIN factory_recovery r ON r.factory=f.name LEFT JOIN factory_placement p ON p.factory=f.name")
                                                  " UNION ALL SELECT NULL,NULL,NULL")))))
    (unless (equal (pop rows) '(nil nil nil)) (user-error "Incomplete factory placement read"))
    rows))

(defun ende-factory-store--certificates (file rows key)
  "Return digests for FILE's ROWS at KEY; mark missing evidence :uncertified."
  (delete-dups (mapcar (lambda (row)
                         (let ((digest (nth 2 row)))
                           (if-let* (((equal key (cadr row))) ((ende-factory-store--digest-p digest))
                                     (placement (ende-factory-store--placement file digest))
                                     ((ende-factory-placement-current-p placement)))
                               digest :uncertified))) rows)))

(defun ende-factory-store--generation (db)
  "Read DB's active registration generation, independent of receipt traffic."
  (or (caar (sqlite-select db "SELECT active FROM factory_generation WHERE id=1")) (user-error "Missing factory generation")))

(defun ende-factory-store--generation-schema (db)
  "Install generation tables in DB's initialization or approval transaction."
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_recovery (factory TEXT PRIMARY KEY, location TEXT NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_placement (factory TEXT PRIMARY KEY, digest TEXT NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_witness (nonce BLOB NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_prepared (nonce TEXT NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_generation (id INTEGER PRIMARY KEY CHECK(id=1), active TEXT NOT NULL)")
  (sqlite-execute db "INSERT OR IGNORE INTO factory_generation VALUES(1,'legacy')")
  (sqlite-execute db "PRAGMA ledger.user_version=4"))

(defun ende-factory-store--settle (db file active &optional replacing)
  "Settle an already confirmed ACTIVE transition on DB for FILE.
Mint the stable witness only AFTER activation, so even a restored image of
an uncommitted spilled activation cannot match it.  Keep the conservative
candidate throughout both the nonce commit and durable stable publication.
When REPLACING, the next publication supersedes the obsolete candidate."
  (let ((next (ende-factory-store--record file 'candidate)))
    ;; A stable rename can have succeeded while its durability barrier failed.
    ;; If the candidate still exists, finish the barrier before reusing its page.
    (when (and next (equal active (plist-get next :to)))
      (ende-factory-store--with-transaction db
        (unless (equal active (ende-factory-store--generation db)) (user-error "Factory generation changed; retry"))
        (sqlite-execute db "INSERT INTO factory_witness SELECT randomblob(32) WHERE NOT EXISTS (SELECT 1 FROM factory_witness)"))
      (ende-factory-store--with-transaction db
        (unless (and (equal active (ende-factory-store--generation db)) (equal next (ende-factory-store--record file 'candidate))
                     (equal (list (list active)) (sqlite-select db "SELECT nonce FROM factory_prepared"))
                     (or (memq (plist-get next :from) '(1 2 3)) (ende-factory-store--matches-page file next)))
          (user-error "Factory generation changed; retry"))
        (ende-factory-store--publish file (list :kind 'stable :to active :binding (plist-get next :binding) :new (plist-get next :new)
                                               :page (ende-factory-store--page-proof db file "factory_witness")))
        (unless replacing
          (delete-file (ende-factory-store--record-path file 'candidate))
          (ende-factory-store--barrier (file-name-directory file)))))))

(defun ende-factory-store--recovery-stamp (file &optional expected)
  "Identify FILE and sidecars.  Refuse a change from EXPECTED during probing."
  (let ((stamp (mapcar (lambda (name)
                         (when-let* ((attrs (file-attributes name)))
                           (file-attribute-collect attrs 'device-number 'inode-number 'type 'link-number 'modes
                                                   'size 'modification-time 'status-change-time)))
                       (ende-file-sqlite-files file))))
    (when (and expected (not (equal expected stamp)))
      (user-error "Factory ledger changed during recovery checks; retry"))
    stamp))

(defun ende-factory-store--attached (file mode function)
  "Call FUNCTION with one connection to existing FILE in SQLite MODE.
ATTACH mode=ro works even on Emacs 30; mode=rw cannot create a database.
SQLite observes the real locks in both cases.  Never use immutable/nolock."
  (let ((stamp (when (file-exists-p (concat file "-journal")) (ende-factory-store--recovery-stamp file)))
        ;; Encode literal percent signs too: %2F in a filename isn't a slash.
        (uri (concat "file:" (url-hexify-string
                              (encode-coding-string file (or file-name-coding-system default-file-name-coding-system 'utf-8-unix))
                              (default-value 'url-unreserved-chars)) "?mode=" mode))
        (db (sqlite-open)))
    (unwind-protect
        (progn
          (condition-case err
              (sqlite-execute db "ATTACH DATABASE ? AS ledger" (list uri))
            (sqlite-locked-error (user-error "Factory ledger locked; retry after the other transaction closes"))
            (sqlite-error
             ;; ATTACH's sqlite3_step error is a message, not an extended
             ;; result code in Emacs.  Only handle read-only rollback here.
             (if (and (equal mode "ro") stamp (equal (cadr err) "attempt to write a readonly database"))
                 (signal 'ende-factory-store--needs-rollback (list stamp))
               (signal (car err) (cdr err)))))
          (funcall function db))
      (sqlite-close db))))

(defun ende-factory-store--check-scratch-journal (journal)
  "Refuse a multi-database JOURNAL before SQLite can use an external filename."
  (when (equal (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally journal nil (- (file-attribute-size (file-attributes journal)) 8))
                 (buffer-string)) (unibyte-string #xd9 #xd5 #x05 #xf9 #x20 #xa1 #x63 #xd7))
    (user-error "Cannot probe a multi-database factory journal; use a consistent SQLite backup")))

(defun ende-factory-store--with-recovered-copy (file stamp sources roots function)
  "Call FUNCTION on a committed scratch view of FILE matching STAMP.
SOURCES and ROOTS further restrict the pre-certified copy destination."
  (ende-factory-store--check-location file sources roots)
  (ende-factory-store--recovery-stamp file stamp)
  (let* ((area (ende-factory-store--recovery-area file sources roots))
         (binding (or (ende-factory-store--sealed-p file area t)
                      (user-error "Missing or stale factory recovery proof; relocate with a consistent backup and re-register")))
         scratch scratch-id copy owned)
    (cl-labels
        ((directory-check ()
           (unless (equal binding (ende-factory-store--binding file (ende-factory-store--recovery-area file sources roots)))
             (user-error "Factory recovery reservation changed; leaving storage intact"))
           (when scratch
             (unless (equal (file-name-directory scratch) (file-name-as-directory area)) (user-error "Unexpected factory scratch path"))
             (ende-file-check-private-directory scratch area)
             (unless (and scratch-id (equal scratch-id (ende-factory-store--id scratch)))
               (user-error "Factory scratch changed; leaving storage intact"))))
         (check (require-pair)
           (directory-check)
           (dolist (path (ende-file-sqlite-files copy))
             (let ((id (ende-factory-store--id (ende-factory-store--private-leaf path))))
               (unless (if id (equal id (cdr (assoc path owned)))
                         (not (and (or require-pair (equal path copy)) (assoc path owned))))
                 (user-error "Factory scratch file changed; leaving storage intact: %s" path)))))
         (copy-one (from to)
           (check t)
           (ende-factory-store--recovery-stamp file stamp)
           (with-file-modes #o600 (ende-factory-store--dd from "bs=65536" (concat "of=" to) "conv=excl"))
           (directory-check)
           (push (cons to (or (ende-factory-store--id (ende-factory-store--private-leaf to))
                              (user-error "Missing factory scratch copy"))) owned)))
      (ende-factory-store--recovery-stamp file stamp)
      (directory-check)
      (setq scratch (with-file-modes #o700 (make-temp-file (expand-file-name "probe-" area) t))
            scratch-id (ende-factory-store--id scratch) copy (expand-file-name "ledger" scratch))
      (unwind-protect
          (let ((journal (concat copy "-journal")))
            (copy-one file copy) (copy-one (concat file "-journal") journal)
            (ende-factory-store--recovery-stamp file stamp)
            (check t) (ende-factory-store--check-scratch-journal journal)
            ;; Only SQLite rolls back, only on the existing verified pair.
            (check t)
            (ende-factory-store--attached copy "rw" (lambda (db) (ende-factory-store--schema db nil)))
            (check nil)
            (ende-factory-store--attached copy "ro" function))
        ;; SQLite may have deleted the journal.  Never follow a replacement
        ;; directory, unlink a foreign leaf, or recursively erase leftovers.
        (while owned
          (check nil)
          (let ((path (car (pop owned)))) (when (file-exists-p path) (delete-file path))))
        (directory-check)
        (delete-directory scratch)))))

(defun ende-factory-store--exists-p (file)
  "Check availability and sidecars, returning non-nil if FILE exists."
  (unless (sqlite-available-p) (user-error "Factory storage requires SQLite support in Emacs"))
  (or (file-exists-p file)
      (when (cl-some #'file-attributes (ende-file-sqlite-files file))
        (user-error "Refusing an orphaned or linked factory ledger; check its location before use"))))

(defun ende-factory-store--view (file sources roots function &optional allow-empty)
  "Run FUNCTION with a read-only committed DB and its filesystem proof.
FILE is checked against SOURCES, ROOTS and the committed registrations.
ALLOW-EMPTY is only for the explicit registration probe."
  (ende-factory-store--check-probe file allow-empty)
  (let ((stamp (ende-factory-store--recovery-stamp file)))
    (cl-labels ((visit (db hot)
                  (sqlite-execute db "BEGIN")
                  (let ((registered (ende-factory-store--probe-registrations db allow-empty)))
                    (ende-factory-store--check-location file (append sources registered) roots)
                    (ende-factory-store--recovery-stamp file stamp)
                    (funcall function db (list :file file :registered registered :stamp stamp :hot hot)))))
      (condition-case err
          (ende-factory-store--attached file "ro" (lambda (db) (visit db nil)))
        (ende-factory-store--needs-rollback
         (ende-factory-store--recovery-stamp file (cadr err))
         (ende-factory-store--with-recovered-copy file stamp sources roots (lambda (db) (visit db t))))))))

(defun ende-factory-store--read (function &optional sources roots)
  "Call FUNCTION on committed private storage, excluding SOURCES and ROOTS.
Never create, chmod, or roll back the original ledger or its sidecars."
  (let ((file (ende-factory-store--file sources roots)))
    (when (ende-factory-store--exists-p file)
      (ende-factory-store--view file sources roots (lambda (db _view) (funcall function db))))))

(defun ende-factory-store--require-approval (db factory source)
  "Require FACTORY to approve SOURCE in DB's current transaction."
  (unless (equal '((1)) (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list factory source)))
    (user-error "%s is no longer approved by factory %s" source factory)))

(defun ende-factory-store--check-view-location (view sources roots &optional live)
  "Check VIEW against SOURCES and ROOTS.  With LIVE refresh hot placement."
  (let ((file (plist-get view :file)))
    (ende-factory-store--check-location file (append sources (plist-get view :registered)) roots)
    (when (and (plist-get view :hot)
               (not (ende-factory-store--sealed-p file (ende-factory-store--recovery-area file sources roots) live)))
      (user-error "Factory recovery reservation changed; retry"))))

(defun ende-factory-store--check-write-view (view sources roots &optional initialize)
  "Recheck VIEW's location, identity and live SQLite locks before writing."
  (let* ((file (plist-get view :file)) (stamp (plist-get view :stamp)) (journal (concat file "-journal")))
    (ende-factory-store--check-view-location view sources roots t)
    (ende-factory-store--check-probe file initialize)
    ;; PERSIST commits invalidate the 28-byte journal header.  Losing a
    ;; writer lock alone cannot make that header hot.  For any other header
    ;; recheck SQLite's real locks, even if the earlier read was cold.
    (when (and (file-exists-p journal)
               (or initialize (plist-get view :hot)
                   (not (equal (make-string 28 0) (ende-factory-store--dd journal "bs=28" "count=1")))))
      (let ((hot (condition-case err (progn (ende-factory-store--attached file "ro" #'ignore) nil)
                   (ende-factory-store--needs-rollback (cadr err)))))
        (unless (equal hot (and (plist-get view :hot) stamp))
          (user-error "Factory ledger changed during rollback checks; retry"))))
    (ende-factory-store--recovery-stamp file stamp)))

(defun ende-factory-store--admitted-view (admission file source factory)
  "Return ADMISSION's still-current view of FILE for SOURCE and FACTORY.
A concurrent commit on the same ledger needs a new authorization probe;
a replaced ledger must not receive the snapshot made for its predecessor."
  (when admission
    (let* ((view (plist-get admission :view)) (old (plist-get view :stamp))
           (stamp (ende-factory-store--recovery-stamp file)))
      (unless (and (equal file (plist-get view :file)) (equal source (plist-get admission :source))
                   (assoc factory (plist-get admission :registrations))
                   (equal (seq-take (car stamp) 2) (seq-take (car old) 2)))
        (user-error "Factory intake identity or approval changed; retry"))
      (when (equal old stamp) view))))

(defun ende-factory-store--write (operation function sources roots &optional factory heading admission)
  "Call FUNCTION on checked storage for OPERATION, either register or intake.
Only register may initialize.  Intake requires FACTORY to approve the
first of SOURCES unless HEADING already has a committed receipt there.
ROOTS are forbidden directories.
Reuse a current ADMISSION from the command's already closed read scope."
  (unless (memq operation '(register intake)) (error "Invalid factory write operation"))
  (let* ((register (eq operation 'register))
         (file (ende-factory-store--file sources roots))
         (exists (ende-factory-store--exists-p file))
         (initialize (and register (or (not exists) (zerop (file-attribute-size (file-attributes file)))))))
    (when initialize
      ;; The evidence directory is a child of the ledger directory.  A
      ;; selected checkout can exclude just that child, not the ledger.
      (let ((area (concat file ".initializing")) (process-environment (default-value 'process-environment)))
        (ende-file-check-private-directory area (file-name-directory file))
        (ende-factory-store--check-source-trees area sources roots (ende-factory-store--local-truename (expand-file-name "~/")))))
    (with-file-modes #o700
      (unless exists
        (unless register (user-error "Register the factory before submitting"))
        (make-directory (file-name-directory file) t)
        (ende-factory-store--check-location file sources roots)
        (ende-factory-store--reserve-initial file t))
      (when (and exists initialize (not (file-attributes (concat file "-journal"))))
        (ende-factory-store--check-probe file t)
        (ende-factory-store--reserve-initial file nil))
      (cl-labels ((probe (db view)
                    (unless register
                      (when-let* ((winner (ende-factory-store--intake-winner db (car sources) heading admission)))
                        ;; This receipt is already committed, even if the
                        ;; source was subsequently removed from the allowlist.
                        (throw 'ende-factory-receipt (ende-factory-store--ticket db winner)))
                      (ende-factory-store--require-approval db factory (car sources)))
                    view)
                  (write-db (db)
                    (sqlite-execute db "PRAGMA foreign_keys=ON")
                    (sqlite-execute db "PRAGMA ledger.synchronous=FULL")
                    (ende-factory-store--schema db (and initialize file))
                    (funcall function db)))
        (catch 'ende-factory-receipt
          (ende-factory-store--check-write-view
           (or (ende-factory-store--admitted-view admission file (car sources) factory)
               (ende-factory-store--view file sources roots #'probe initialize))
           sources roots initialize)
          (condition-case nil
              (ende-factory-store--attached file "rw" #'write-db)
            (sqlite-locked-error (user-error "Factory ledger locked; retry after the other transaction closes"))))))))

(defun ende-factory-store--encode (data)
  "Print plain snapshot DATA without truncation for private storage."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-escape-newlines t) (print-gensym nil))
    (prin1-to-string data)))

(defun ende-factory-store--prepare (db file)
  "Prepare only a fresh inactive nonce; return (PREDECESSOR CANDIDATE) on DB.
Before reusing the staging page, finish any interrupted settlement for FILE.
A numeric predecessor is a legacy schema: do not upgrade it before approval."
  (let ((before (caar (sqlite-select db "PRAGMA ledger.user_version"))) (next (caar (sqlite-select db "SELECT lower(hex(randomblob(32)))"))))
    (when (eql before 4)
      (setq before (ende-factory-store--generation db))
      (ende-factory-store--settle db file before t)
      (ende-factory-store--with-transaction db
        (unless (equal before (ende-factory-store--generation db)) (user-error "Concurrent factory registration; retry"))
        (sqlite-execute db "DELETE FROM factory_prepared")
        (sqlite-execute db "INSERT INTO factory_prepared VALUES(?)" (list next))))
    (list before next)))

(defun ende-factory-store--approval-proofs (file rows row)
  "Return the old and proposed certificate sets for FILE's ROWS and new ROW."
  (list (ende-factory-store--certificates file rows (cadr row))
        (ende-factory-store--certificates file (cons row (assoc-delete-all (car row) rows)) (cadr row))))

(defun ende-factory-store--candidate (db file area row transition sources roots proofs)
  "Publish both placements for TRANSITION before changing approvals on DB.
ROW is the candidate certification.  Check FILE and AREA against SOURCES
and ROOTS.  A legacy incomplete set is explicitly ineligible for copying."
  (when (integerp (car transition))
    (unless (equal (list (list (car transition))) (sqlite-select db "PRAGMA ledger.user_version"))
      (user-error "Concurrent factory migration; retry"))
    (ende-factory-store--generation-schema db)
    (sqlite-execute db "INSERT INTO factory_prepared VALUES(?)" (cdr transition)))
  (pcase-let* ((`(,before ,next) transition) (`(,old ,new) proofs)
               (registered (append sources (ende-factory-store--registrations db))))
    (unless (and (equal (if (integerp before) "legacy" before) (ende-factory-store--generation db))
                 (equal proofs (ende-factory-store--approval-proofs file (ende-factory-store--placement-rows db) row))
                 (equal (list (list next)) (sqlite-select db "SELECT nonce FROM factory_prepared")))
      (user-error "Concurrent factory registration; retry"))
    (unless (member (nth 2 row) new) (user-error "Missing candidate placement certificate; retry registration"))
    (ende-factory-store--record-path file 'stable)
    (ende-factory-store--check-location file registered roots)
    (unless (equal area (ende-factory-store--recovery-area file registered roots)) (user-error "Factory recovery location changed; retry"))
    (ende-factory-store--seal-file area)
    (ende-factory-store--check-placements file area (remq :uncertified (append old new)))
    (unless (memq :uncertified new)
      (make-directory area t)
      (ende-factory-store--recovery-area file registered roots)
      (let ((seal (ende-factory-store--seal-file area)))
        (unless (file-exists-p seal) (ende-file-write-new seal "Private factory recovery reservation\n" 'us-ascii #o600))
        ;; AREA and the ledger's private directory can be on different filesystems.
        (ende-factory-store--barrier seal)))
    (let ((binding (ende-factory-store--binding file area)))
      (ende-factory-store--publish file (list :kind 'candidate :from before :to next :binding binding :old old :new new
                                             ;; Migration has no committed staging page.  Its
                                             ;; candidate alone must never authorize rollback.
                                             :page (unless (integerp before) (ende-factory-store--page-proof db file "factory_prepared"))))
      (unless (equal binding (ende-factory-store--binding file (ende-factory-store--recovery-area file registered roots)))
        (user-error "Factory reservation changed during publication; retry")))))

(defun ende-factory-store-register (name config defaults inputs &optional roots placement)
  "Register NAME with CONFIG, DEFAULTS and INPUTS, outside project ROOTS.
Without precollected PLACEMENT, CONFIG and INPUTS are the explicit selected
spellings; never synthesize them from existing canonical membership rows.
Return nil on success, or a cleanup diagnostic if approval already committed."
  (unless placement
    (cl-flet ((binding (path) (ende-factory-placement-binding path (ende-factory-placement-true path))))
      (let ((cfg (binding config)) (selected (mapcar #'binding inputs))
            (ende-chat-config--check-input (ende-factory-store--input-guard)))
        (setq placement (ende-factory-placement-collect cfg selected #'ignore)
              config (cadr cfg) inputs (delete-dups (mapcar #'cadr selected))))))
  (when roots
    (setq placement (copy-sequence placement))
    (dolist (root roots)
      (when (and root (not (file-remote-p root)))
        (push (ende-factory-placement-binding root (ende-factory-placement-true root) t) (plist-get placement :roots)))))
  (let* ((sources (append (list config) inputs (ende-factory-placement-names placement :paths)))
         (roots (append roots (ende-factory-placement-names placement :roots)))
         (file (ende-factory-store--file sources roots))
         (area (ende-factory-store--recovery-area file sources roots))
         ;; Store certification, not the role policies or their literal roots.
         (key (secure-hash 'sha256 area)) committed)
    (condition-case err
        (ende-factory-store--write
         'register
         (lambda (db)
           (let* ((transition (ende-factory-store--prepare db file))
                  (row (list name key (ende-factory-store--save-placement file placement)))
                  (proofs (ende-factory-store--approval-proofs file (ende-factory-store--placement-rows db (car transition)) row)))
             (ende-factory-store--check-placements file area (remq :uncertified (cadr proofs)) t)
             (ende-factory-store--check-placements file area (remq :uncertified (cl-set-difference (car proofs) (cadr proofs) :test #'equal))
                                                   t placement)
             (ende-factory-store--with-transaction db
               (ende-factory-store--candidate db file area row transition sources roots proofs)
               (sqlite-execute db (concat "INSERT INTO factories VALUES(?,?,?,'stopped') "
                                          "ON CONFLICT(name) DO UPDATE SET config=excluded.config, defaults=excluded.defaults")
                               (list name config (ende-factory-store--encode defaults)))
               (sqlite-execute db "DELETE FROM inputs WHERE factory=?" (list name))
               (dolist (input inputs) (sqlite-execute db "INSERT INTO inputs VALUES(?,?)" (list name input)))
               (sqlite-execute db "INSERT OR REPLACE INTO factory_recovery VALUES(?,?)" (list name key))
               (sqlite-execute db "INSERT OR REPLACE INTO factory_placement VALUES(?,?)" (list name (nth 2 row)))
               (sqlite-execute db "DELETE FROM factory_witness")
               ;; A receipt can win just before re-registration.  Keep the
               ;; predecessor in the same commit, not in restorable path metadata.
               (sqlite-execute db "CREATE TABLE IF NOT EXISTS ledger.factory_ancestors (generation TEXT PRIMARY KEY)")
               (sqlite-execute db "INSERT OR IGNORE INTO factory_ancestors VALUES(?)" (list (car transition)))
               (sqlite-execute db "UPDATE factory_generation SET active=? WHERE id=1" (cdr transition)))
             (setq committed t)
             (ende-factory-store--settle db file (cadr transition))
             nil))
         sources roots)
      ((error quit) (if committed (error-message-string err) (signal (car err) (cdr err)))))))

(defun ende-factory-store-approved-p (file &optional roots)
  "Whether FILE is an approved input, excluding project ROOTS."
  (ende-factory-store--read
   (lambda (db) (sqlite-select db "SELECT 1 FROM inputs WHERE path=? LIMIT 1" (list file)))
   (list file) roots))

(defun ende-factory-store-registration (name input &optional roots)
  "Return registered NAME's defaults if INPUT is approved, checking ROOTS."
  (or (ende-factory-store--read
       (lambda (db)
         (when-let* ((row (car (sqlite-select db "SELECT config,defaults,state FROM factories WHERE name=?" (list name)))))
           (unless (sqlite-select db "SELECT 1 FROM inputs WHERE factory=? AND path=?" (list name input))
             (user-error "%s is not an approved input for factory %s" input name))
           (ende-factory-store--registration-row row)))
       (list input) roots)
      (user-error "Unknown factory %s; register it with ende-factory-register" name)))

(defun ende-factory-store--registration-row (row)
  "Decode a registration ROW of config, defaults and state."
  (list :config (car row) :defaults (read (nth 1 row)) :state (nth 2 row)))

(defun ende-factory-store--source-id (db source heading)
  "Look up the immutable receipt for SOURCE and HEADING in DB."
  (caar (sqlite-select db "SELECT id FROM tickets WHERE source=? AND heading=?" (list source heading))))

(defun ende-factory-store--admission-generation (db)
  "Return the unique active generation of attached DB, if it has one."
  (when (equal '((4)) (sqlite-select db "PRAGMA ledger.user_version"))
    (let ((generation (ende-factory-store--generation db)))
      (when (ende-factory-store--digest-p generation) generation))))

(defun ende-factory-store--intake-winner (db source heading admission)
  "Find the winning receipt for SOURCE and HEADING in this snapshot of DB.
Before using either the receipt or ADMISSION's captured settings, establish
continuity with its registration and append-only receipt history."
  (let ((winner (ende-factory-store--source-id db source heading)))
    (when admission
      (let ((generation (plist-get admission :generation)) (last (plist-get admission :last-ticket))
            (view (plist-get admission :view)))
        (unless (and (if (not generation)
                         ;; Legacy ledgers have no unique registration nonce.
                         (equal (plist-get view :stamp) (ende-factory-store--recovery-stamp (plist-get view :file)))
                       (or (equal generation (ende-factory-store--admission-generation db))
                           (and winner (sqlite-select db "SELECT 1 FROM ledger.sqlite_master WHERE name='factory_ancestors'")
                                (sqlite-select db "SELECT 1 FROM factory_ancestors WHERE generation=?" (list generation)))))
                     (or (not last) (sqlite-select db "SELECT 1 FROM tickets WHERE rowid=? AND id=?" last)))
          (user-error "Factory ledger no longer matches admission; retry submission"))))
    winner))

(defun ende-factory-store-source-id (source heading &optional roots)
  "Look up SOURCE and HEADING, excluding project ROOTS."
  (ende-factory-store--read (lambda (db) (ende-factory-store--source-id db source heading))
                            (list source) roots))

(defun ende-factory-store-intake (source heading candidate)
  "Read a full receipt or admission for SOURCE in one closed read scope.
HEADING is a candidate local ID or nil.  CANDIDATE is a proposed new ID.
Return nil for neither receipt nor approval.  The caller validates the
saved owner after close; no source policy has yet been interpreted."
  (let* ((sources (list source)) (file (ende-factory-store--file sources)))
    (when (ende-factory-store--exists-p file)
      (ende-factory-store--view
       file sources nil
       (lambda (db view)
         (if-let* ((id (ende-factory-store--source-id db source (or heading candidate))))
             (if heading (list :ticket (ende-factory-store--ticket db id))
               (user-error "Could not assign a fresh ENDE_CHAT_ID; retry submission"))
           (when-let* ((rows (sqlite-select db "SELECT f.name,f.config,f.defaults,f.state FROM factories f
JOIN inputs i ON i.factory=f.name WHERE i.path=?" (list source))))
             (list :source source :view view :generation (ende-factory-store--admission-generation db)
                   :last-ticket (car (sqlite-select db "SELECT rowid,id FROM tickets ORDER BY rowid DESC LIMIT 1")) :registrations
                   (mapcar (lambda (row) (cons (car row) (ende-factory-store--registration-row (cdr row)))) rows)))))))))

(defun ende-factory-store-accept (id source heading title snapshot settings &optional roots admission)
  "Accept SNAPSHOT and SETTINGS for ID, SOURCE, HEADING and TITLE exactly once.
Return the full committed ticket, possibly the winner of a concurrent intake.
ROOTS exclude project directories; ADMISSION is the pre-capture decision."
  (let ((factory (symbol-name (plist-get settings :factory))))
    (ende-factory-store--write
     'intake
     (lambda (db)
       (ende-factory-store--with-transaction db
         (let ((winner (ende-factory-store--intake-winner db source heading admission)))
           (unless winner
             (ende-factory-store--require-approval db factory source)
             (sqlite-execute db "INSERT INTO tickets VALUES(?,?,?,?,?,?,?,?)"
                             (list id factory source heading title (plist-get snapshot :request)
                                   (ende-factory-store--encode (plist-get snapshot :context))
                                   (ende-factory-store--encode settings)))
             (dolist (record (plist-get snapshot :records))
               (sqlite-execute db "INSERT INTO records VALUES(?,?,?,?,?,?)" (cons id record)))
             (dolist (artifact (plist-get snapshot :artifacts))
               (sqlite-execute db "INSERT INTO artifacts VALUES(?,?,?,CAST(? AS BLOB))" (cons id artifact)))
             (sqlite-execute db "INSERT INTO events VALUES(?,1,'accepted',?)"
                             (list id (format-time-string "%FT%T.%6NZ" nil t))))
           (ende-factory-store--ticket db (or winner id)))))
     (list source) (cons (plist-get (plist-get settings :git) :checkout) roots) factory heading admission)))

(defun ende-factory-store-tickets ()
  "List receipt IDs, factory names and request titles, newest first."
  (ende-factory-store--read
   (lambda (db) (sqlite-select db "SELECT id,factory,title FROM tickets ORDER BY rowid DESC"))))

(defun ende-factory-store--ticket (db id)
  "Load the full receipt ID, including archived attachment metadata, from DB."
  (when-let* ((row (car (sqlite-select db "SELECT source,heading,title,request,context,settings FROM tickets WHERE id=?" (list id)))))
    (list :id id :source (nth 0 row) :heading-id (nth 1 row) :title (nth 2 row)
          :request (nth 3 row) :context (read (nth 4 row)) :settings (read (nth 5 row))
          :records (sqlite-select db "SELECT id,kind,provider,item_kind FROM records WHERE ticket=? ORDER BY id,kind" (list id))
          :artifacts (sqlite-select db "SELECT path,media,length(data) FROM artifacts WHERE ticket=? ORDER BY path" (list id))
          :events (sqlite-select db "SELECT kind,at FROM events WHERE ticket=? ORDER BY seq" (list id)))))

(defun ende-factory-store-ticket (id)
  "Load ticket ID and its events, independent of all current sources."
  (or (ende-factory-store--read (lambda (db) (ende-factory-store--ticket db id)))
      (user-error "No factory ticket with receipt %s" id)))

(defun ende-factory-store-record (ticket id kind)
  "Read TICKET's original JSON payload for record ID and KIND."
  (ende-factory-store--read
   (lambda (db) (caar (sqlite-select db "SELECT payload FROM records WHERE ticket=? AND id=? AND kind=?"
                                         (list ticket id kind))))))

(defun ende-factory-store-artifact (ticket path)
  "Read TICKET's archived bytes for PATH, without accessing that path."
  (ende-factory-store--read
   (lambda (db) (caar (sqlite-select db "SELECT data FROM artifacts WHERE ticket=? AND path=?"
                                         (list ticket path))))))

(provide 'ende-factory-store)
;;; ende-factory-store.el ends here
