;;; ende-factory-test.el --- Tests for explicit factory intake -*- lexical-binding: t; -*-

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

;; All registrations, source files and ledger writes are disposable.

;;; Code:

(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)
(require 'ende-factory)

(defmacro ende-test--with-factory (&rest body)
  "Run BODY with a temporary ledger and a registered rootless inbox."
  (declare (indent 0) (debug body))
  `(ende-test--with-project (fixture)
     (let* ((dir (expand-file-name "source" fixture))
            (ende-factory-store-directory (expand-file-name "private" fixture))
            (ende-factory-store-recovery-directory (expand-file-name "recovery" fixture))
            (ende-factory-store-file (expand-file-name "ledger.sqlite3" ende-factory-store-directory))
            (config (expand-file-name "factory.org" dir))
            (source (expand-file-name "requests.org" dir))
            (other (expand-file-name "other.org" dir))
            (ende-providers '(local remote))
            (ende-custom-providers
             (append (ende-test--custom-profile 'local :models '("scheduler" "baseline" "one"))
                     (ende-test--custom-profile 'remote :models '("reviewer" "two" "not-the-scheduler")))))
       (make-directory dir)
       (with-temp-file config
         (insert (ende-test--chat-config-block
                  '((agent-config planner (provider local) (model "scheduler"))
                    (agent-config worker (provider local) (model "baseline"))
                    (agent-config critic (provider remote) (model "reviewer"))
                    (factory-role schedule planner) (factory-role work worker)
                    (factory-role review critic)))))
       (dolist (file (list source other))
         (with-temp-file file (insert (ende-test--chat-config-block '((factory studio))) "* Request\n")))
       (ende-factory-register "studio" config (list source other))
       ,@body)))

(defmacro ende-test--without-factory-io (&rest body)
  "Run BODY expecting location refusal before protection or SQLite access."
  (declare (indent 0) (debug body))
  `(let ((protect (symbol-function 'ende-file-protect-sqlite)))
     (cl-letf (((symbol-function 'ende-file-protect-sqlite)
                (lambda (path &optional create check-only)
                  (unless check-only (ert-fail "Touched the misplaced ledger or its sidecars"))
                  (funcall protect path create check-only)))
               ((symbol-function 'sqlite-open) (lambda (&rest _) (ert-fail "Opened the misplaced ledger"))))
       ,@body)))

(ert-deftest ende-test/factory-storage-refuses-non-git-source-and-config-trees ()
  (ende-test--with-factory
    (let* ((config-dir (expand-file-name "configuration" fixture))
           (separate (expand-file-name "factory.org" config-dir)))
      (make-directory config-dir)
      (copy-file config separate)
      (dolist (parent (list dir config-dir))
        (set-file-modes parent #o700)
        (let* ((ende-factory-store-file (expand-file-name "ledger.sqlite3" parent))
               (state ende-factory-store-directory))
          (ende-test--without-factory-io
            (dolist (ende-factory-store-directory (list state parent))
              (should-error (ende-factory-register "studio" separate (list source)) :type 'user-error)))
          (dolist (file (ende-file-sqlite-files ende-factory-store-file)) (should-not (file-exists-p file)))
          (let ((ende-factory-store-file (expand-file-name "missing/deep/ledger.sqlite3" parent))
                (ende-factory-store-directory parent))
            (should-error (ende-factory-register "studio" separate (list source)) :type 'user-error)
            (should-not (file-exists-p (expand-file-name "missing" parent)))))))))

(ert-deftest ende-test/factory-storage-refuses-redirected-parent-and-preserves-old-files ()
  (ende-test--with-factory
    (let* ((link (expand-file-name "nested" ende-factory-store-directory))
           (old (expand-file-name "old.sqlite3" dir)))
      (make-symbolic-link dir link)
      (dolist (file (ende-file-sqlite-files old))
        (with-temp-file file (insert "Old contents"))
        (set-file-modes file #o644))
      (let ((ende-factory-store-file (expand-file-name "old.sqlite3" link)))
        (ende-test--without-factory-io
          (should (string-match-p "relocate" (error-message-string (should-error (ende-factory-store-tickets)))))
          (with-current-buffer (find-file-noselect source)
            (goto-char (point-max))
            (should-error (ende-factory-submit) :type 'user-error)
            (should-not (org-entry-get nil ende-chat-id-property)))))
      (dolist (file (ende-file-sqlite-files old))
        (should (= (file-modes file) #o644))
        (should (equal (with-temp-buffer (insert-file-contents-literally file) (buffer-string)) "Old contents"))))))

(ert-deftest ende-test/factory-storage-excludes-separate-explicit-checkout ()
  (ende-test--with-factory
    (let* ((checkout (expand-file-name "checkout" fixture))
           (ende-factory-store-directory (expand-file-name "private" checkout))
           (ende-factory-store-file (expand-file-name "ledger.sqlite3" ende-factory-store-directory)))
      (make-directory checkout)
      (dolist (role-only '(nil t))
        (with-temp-file config
          (insert (ende-test--chat-config-block
                   `(,@(unless role-only `((root ,checkout)))
                     (agent-config planner ,@(when role-only `((root ,checkout))))
                     (factory-role schedule planner)))))
        (ende-test--without-factory-io
          (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))
        (should-not (file-exists-p ende-factory-store-directory))))))

(ert-deftest ende-test/factory-storage-validates-every-private-directory-before-io ()
  (skip-unless (not (memq system-type '(ms-dos windows-nt))))
  (ende-test--with-project (fixture)
    (let* ((user-emacs-directory (file-name-as-directory fixture))
           (state (expand-file-name "ende" fixture))
           (nested (expand-file-name "nested" state))
           (leaf (expand-file-name "deeper" nested))
           (ende-factory-store-file (expand-file-name "ledger" leaf)))
      (with-file-modes #o700 (make-directory leaf t))
      (dolist (file (ende-file-sqlite-files ende-factory-store-file))
        (with-temp-file file (insert "original:" file))
        (set-file-modes file #o600))
      (dolist (ende-factory-store-directory (list nil state))
        (dolist (unsafe (list state nested leaf))
          (set-file-modes unsafe #o777)
          (ende-test--without-factory-io
            (should-error (ende-factory-store-tickets) :type 'user-error))
          (dolist (dir (list state nested leaf))
            (should (= (file-modes dir) (if (equal dir unsafe) #o777 #o700))))
          (dolist (file (ende-file-sqlite-files ende-factory-store-file))
            (should (= #o600 (file-modes file)))
            (should (equal (concat "original:" file) (ende-test--factory-ledger-bytes file))))
          (set-file-modes unsafe #o700))))))

(ert-deftest ende-test/factory-registration-excludes-roots-in-approved-input-scopes ()
  (ende-test--with-factory
    (let* ((checkout (expand-file-name "checkout" fixture))
           (input (expand-file-name "new.org" dir))
           (import (expand-file-name "roles.ende" dir)))
      (make-directory checkout)
      (with-temp-file import
        (insert (format "(agent-config leaf (root %S))\n(agent-config runner (tools spawn_agent) (spawn-agent-config leaf))" checkout)))
      (dolist (forms `(((root ,checkout))
                       ((config ,import) (factory-role work runner))
                       ((config ,import) (tools spawn_agent) (spawn-agent-config runner))))
        (with-temp-file input
          (insert (ende-test--chat-config-block '((factory studio))) "* Parent\n** Only this scope conflicts\n"
                  (ende-test--chat-config-block forms)))
        (let ((ende-factory-store-recovery-directory (expand-file-name "scratch" checkout)))
          (ende-test--without-factory-io
            (should-error (ende-factory-register "studio" config (list input)) :type 'user-error))
          (should-not (file-exists-p ende-factory-store-recovery-directory)))
        (should-not (ende-factory-store-approved-p input))
        (should (ende-factory-store-approved-p source))))))

(ert-deftest ende-test/factory-resolves-each-selected-document-and-import-base ()
  (ende-test--with-factory
    (let* ((selected (expand-file-name "selected" fixture)) (library (expand-file-name "library" fixture))
           (cfg (expand-file-name "config.org" selected)) (target (expand-file-name "schedule.org" dir))
           (input (expand-file-name "requests.org" selected))
           (entry (expand-file-name "entry" library)) (role (expand-file-name "role" selected))
           (checkout (expand-file-name "project" selected)) (safe (expand-file-name "safe" fixture)))
      (dolist (d (list selected library safe (expand-file-name "project" dir))) (make-directory d))
      (make-symbolic-link target cfg) (make-symbolic-link source input) (make-symbolic-link safe checkout)
      (make-symbolic-link entry (expand-file-name "entry" selected))
      (with-temp-file target (insert (ende-test--chat-config-block '((config "entry") (factory-role schedule planner)))))
      (with-temp-file entry (insert "(config \"role\")"))
      (with-temp-file role (insert "(agent-config planner (provider local) (model \"one\"))"))
      (with-temp-file source (insert "* Scoped\n" (ende-test--chat-config-block '((root "project")))))
      (ende-factory-register "studio" cfg (list source input))
      (let ((defaults (plist-get (ende-factory-store-registration "studio" source) :defaults)))
        (should (equal "one" (plist-get (alist-get 'schedule (plist-get defaults :roles)) :model))))
      (ende-test--factory-crash-writer)
      (should (ende-factory-store-approved-p source))
      (delete-file checkout) (make-symbolic-link ende-factory-store-recovery-directory checkout)
      (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets)
      (delete-file checkout) (make-symbolic-link safe checkout)
      (with-temp-file role (insert "(agent-config planner (model \"changed\"))"))
      (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets))))

(ert-deftest ende-test/factory-storage-does-not-repair-on-preliminary-intake-lookups ()
  (ende-test--with-factory
    (with-temp-file source
      (insert (ende-test--chat-config-block `((factory studio) (root ,ende-factory-store-directory))) "* Request\n"))
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      ;; This input now claims the private state directory as its checkout.
      ;; Even looking up approval, before interpreting the input, must not
      ;; chmod an old ledger or let SQLite bootstrap WAL sidecars there.
      (set-file-modes ende-factory-store-file #o644)
      (ende-test--without-factory-io (should-error (ende-factory-submit) :type 'user-error))
      (should (= #o644 (file-modes ende-factory-store-file)))
      (set-file-modes ende-factory-store-file #o600)
      (let ((bytes (ende-test--factory-ledger-bytes)))
        (should-error (ende-factory-submit) :type 'user-error)
        (should (equal bytes (ende-test--factory-ledger-bytes))))
      (let ((db (sqlite-open ende-factory-store-file)))
        (unwind-protect (sqlite-select db "PRAGMA journal_mode=WAL") (sqlite-close db)))
      (ende-test--without-factory-io (should-error (ende-factory-submit) :type 'user-error))
      (dolist (file (cdr (ende-file-sqlite-files ende-factory-store-file))) (should-not (file-exists-p file)))
      (should-not (org-entry-get nil ende-chat-id-property)))))

(ert-deftest ende-test/factory-requires-private-owners-before-opening-ledger ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (ende-test--factory-inactive-journal)
    (dolist (foreign (list ende-factory-store-file (concat ende-factory-store-file "-journal")))
      (let ((attributes (symbol-function 'file-attributes)) (bytes (ende-test--factory-ledger-bytes foreign)))
        ;; No privilege is needed to exercise a different stat owner.
        (cl-letf (((symbol-function 'file-attributes)
                   (lambda (path &optional format)
                     (let ((attrs (funcall attributes path format)))
                       (when (and (equal path foreign) (eq format 'integer)) (setf (nth 2 attrs) (1+ (user-uid))))
                       attrs))))
          (ende-test--without-factory-io (should-error (ende-factory-store-tickets) :type 'user-error)))
        (should (equal bytes (ende-test--factory-ledger-bytes foreign))) (should (= #o600 (file-modes foreign)))))))

(ert-deftest ende-test/factory-storage-refuses-old-ledger-under-registered-config ()
  (ende-test--with-factory
    (let* ((external (expand-file-name "inbox/requests.org" fixture))
           (original ende-factory-store-file))
      (make-directory (file-name-directory external))
      (copy-file source external)
      (ende-factory-register "studio" config (list external))
      (let* ((ende-factory-store-directory (expand-file-name "old-state" dir))
             (ende-factory-store-file (expand-file-name "ledger.sqlite3" ende-factory-store-directory)))
        (make-directory ende-factory-store-directory)
        (set-file-modes ende-factory-store-directory #o700)
        (copy-file original ende-factory-store-file)
        (set-file-modes ende-factory-store-file #o600)
        (let ((bytes (ende-test--factory-ledger-bytes)))
          (with-current-buffer (find-file-noselect external)
            (goto-char (point-max))
            (should (string-search "relocate" (error-message-string (should-error (ende-factory-submit)))))
            (should-not (org-entry-get nil ende-chat-id-property)))
          (should (equal bytes (ende-test--factory-ledger-bytes)))
          (dolist (file (cdr (ende-file-sqlite-files ende-factory-store-file))) (should-not (file-exists-p file))))))))

(defun ende-test--factory-expect-blocked-commit (function)
  "Call FUNCTION with a second ledger connection blocking its commit."
  (let ((reader (with-file-modes #o700 (sqlite-open ende-factory-store-file))))
    (unwind-protect
        (progn
          ;; In rollback-journal mode a read transaction permits the writes,
          ;; but prevents their commit.  BEGIN alone does not take the lock.
          (sqlite-select reader "PRAGMA journal_mode=DELETE")
          (sqlite-execute reader "BEGIN")
          (sqlite-select reader "SELECT count(*) FROM sqlite_master")
          (let ((message (error-message-string (should-error (funcall function) :type 'user-error))))
            (should (string-match-p "commit" message))
            (should (string-match-p "retry" message))))
      (sqlite-close reader))))

(ert-deftest ende-test/factory-schema-requires-confirmed-commit ()
  (ende-test--with-project (fixture)
    (let* ((dir (expand-file-name "private" fixture))
           (ende-factory-store-directory dir)
           (ende-factory-store-recovery-directory (expand-file-name "recovery" fixture))
           (ende-factory-store-file (expand-file-name "empty.sqlite3" dir))
           (cfg (expand-file-name "source/config.org" fixture)) (input (expand-file-name "input.org" (file-name-directory cfg))))
      (make-directory (file-name-directory cfg))
      (with-temp-file cfg (insert "* Config\n")) (with-temp-file input (insert "* Input\n"))
      (with-file-modes #o700 (make-directory dir))
      ;; The second connection must not create an unmarked ledger on behalf
      ;; of the registrar.  Block the commit on the actual reserved pair.
      (with-file-modes #o700 (ende-factory-store--reserve-initial ende-factory-store-file t))
      (ende-test--factory-expect-blocked-commit
       (lambda () (ende-factory-store-register "studio" cfg nil (list input))))
      (let ((db (sqlite-open ende-factory-store-file)))
        (unwind-protect (should-not (sqlite-select db "SELECT name FROM sqlite_master"))
          (sqlite-close db)))
      (ende-factory-store-register "studio" cfg nil (list input))
      (should (equal cfg (plist-get (ende-factory-store-registration "studio" input) :config))))))

(ert-deftest ende-test/factory-registration-requires-confirmed-commit ()
  (ende-test--with-factory
    (let* ((old (ende-factory-store-registration "studio" (file-truename source)))
           (replacement (expand-file-name "replacement.org" dir)))
      (with-temp-file replacement
        (insert (ende-test--chat-config-block
                 '((agent-config alternate (provider remote) (model "two"))
                   (factory-role schedule alternate)))))
      (ende-test--factory-expect-blocked-commit
       (lambda () (ende-factory-register "studio" replacement (list other))))
      (dolist (input (list source other))
        (should (equal old (ende-factory-store-registration "studio" (file-truename input)))))
      (ende-factory-register "studio" replacement (list other))
      (let ((new (ende-factory-store-registration "studio" (file-truename other))))
        (should (equal (plist-get new :config) (file-truename replacement)))
        (should-not (equal (plist-get old :defaults) (plist-get new :defaults)))
        (should-not (ende-factory-store-approved-p (file-truename source)))))))

(ert-deftest ende-test/factory-submit-requires-confirmed-commit ()
  (ende-test--with-factory
    (let ((ende-factory-tag-submitted t))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (cl-letf (((symbol-function 'ende-factory--show-ticket) (lambda (&rest _) (ert-fail "Displayed an uncommitted receipt"))))
          (ende-test--factory-expect-blocked-commit #'ende-factory-submit))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (member "factory_submitted" (org-get-tags nil t)))
        (should-not (ende-factory-store-tickets))
        (should-not (ende-factory-store--read (lambda (db) (sqlite-select db "SELECT 1 FROM events"))))
        ;; Retry from the on-disk heading, which may have gained only its ID.
        (revert-buffer t t)
        (goto-char (point-max))
        (should (org-entry-get nil ende-chat-id-property))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (member "factory_submitted" (org-get-tags nil t)))
        (let ((id (save-current-buffer (ende-factory-submit))))
          (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))
          (should (member "factory_submitted" (org-get-tags nil t)))
          (should (equal id (save-current-buffer (ende-factory-submit))))
          (should (equal (mapcar #'car (ende-factory-store-tickets)) (list id)))
          (should (equal (mapcar #'car (plist-get (ende-factory-store-ticket id) :events)) '("accepted"))))))))

(ert-deftest ende-test/factory-rejects-blank-ids-before-receipt-lookup ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (dolist (blank '("" " \t " "\u2003"))
        (erase-buffer)
        (insert (ende-test--chat-config-block '((factory studio)))
                "* Unrelated request\n:PROPERTIES:\n:ENDE_CHAT_ID: " blank "\n:END:\n")
        (save-buffer)
        (if (equal blank "")
            (cl-letf (((symbol-function 'ende-factory-store-intake)
                       (lambda (&rest _) (ert-fail "Looked up a blank heading ID"))))
              (should-error (ende-factory-submit) :type 'user-error))
          (should-error (ende-factory-submit) :type 'user-error))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (buffer-modified-p))
        (when (equal blank "")
          (should-not (ende-factory-store-tickets))
          ;; Older intake could store this key; it must never identify a retry.
          (ende-factory-store-accept "old" (file-truename source) "" "Former request"
                                     '(:request "* Former request\n") '(:factory studio))))
      (should (equal (mapcar #'car (ende-factory-store-tickets)) '("old"))))))

(ert-deftest ende-test/factory-matches-saved-owner-with-visiting-file-coding ()
  (ende-test--with-factory
    (let ((coding-system-for-write 'windows-1251-unix))
      (with-temp-file source
        (insert (ende-test--chat-config-block '((factory studio)))
                "* Новый запрос\n:PROPERTIES:\n:ENDE_CHAT_ID: saved-owner\n:END:\n")))
    (with-current-buffer (let ((coding-system-for-read 'windows-1251-unix)) (find-file-noselect source))
      (goto-char (point-max))
      ;; There is no coding cookie.  A fresh decoding guess is not the
      ;; visiting buffer's decoding, even for precisely the same file bytes.
      (let* ((coding-system-for-read 'koi8-r) (id (save-current-buffer (ende-factory-submit)))
             (ticket (ende-factory-store-ticket id)))
        (should (equal "Новый запрос" (plist-get ticket :title)))
        (should (equal "saved-owner" (plist-get ticket :heading-id)))
        (should (equal id (save-current-buffer (ende-factory-submit))))))))

(ert-deftest ende-test/factory-unapproved-local-id-never-triggers-source-work ()
  (ende-test--with-factory
    (ende-factory-store-accept "receipt" (file-truename source) "copied" "Title" '(:request "* Title") '(:factory studio))
    (let ((outsider (expand-file-name "outsider.org" dir)))
      (with-temp-file outsider
        (insert (ende-test--chat-config-block '((import "never-read") (factory studio)))
                "* Outsider\n:PROPERTIES:\n:ENDE_CHAT_ID: copied\n:END:\n"))
      (with-current-buffer (find-file-noselect outsider)
        (goto-char (point-max))
        (let ((read-file (symbol-function 'insert-file-contents)))
          (cl-letf (((symbol-function 'insert-file-contents)
                     (lambda (path &rest args)
                       (when (equal path outsider) (ert-fail "Read the outsider's saved outline"))
                       (apply read-file path args)))
                    ((symbol-function 'org-map-region) (lambda (&rest _) (ert-fail "Scanned the outsider's headings")))
                    ((symbol-function 'ende-chat-config-resolve-environment) (lambda (&rest _) (ert-fail "Resolved outsider policy")))
                    ((symbol-function 'ende-factory-snapshot) (lambda (&rest _) (ert-fail "Captured an outsider")))
                    ((symbol-function 'ende-factory--show-ticket) (lambda (&rest _) (ert-fail "Displayed another source's ticket"))))
            (should (string-match-p "Approve" (error-message-string (should-error (ende-factory-submit) :type 'user-error))))))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (buffer-modified-p)))
      (should (equal '("receipt") (mapcar #'car (ende-factory-store-tickets)))))))

(ert-deftest ende-test/factory-requires-unique-id-in-buffer-and-saved-file ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (org-entry-put nil ende-chat-id-property "copied")
      (goto-char (point-max))
      (insert "* Old :ARCHIVE:\n** Copy\n:PROPERTIES:\n:ENDE_CHAT_ID: copied\n:END:\n")
      (save-buffer)
      (ende-test--chat-goto "* Request")
      (save-restriction
        (org-narrow-to-subtree)
        (should-error (ende-factory-submit) :type 'user-error))
      ;; Resolve only the live copy.  A revert would make the ID ambiguous again.
      (ende-test--chat-goto "** Copy")
      (org-entry-put nil ende-chat-id-property "resolved")
      (ende-test--chat-goto "* Request")
      (let ((edited (buffer-string)))
        (save-restriction
          (org-narrow-to-subtree)
          (should (string-match-p "[Ss]ave" (error-message-string
                                           (should-error (ende-factory-submit) :type 'user-error)))))
        (should (equal edited (buffer-string)))
        (should (buffer-modified-p)))
      (should-not (ende-factory-store-tickets))
      (revert-buffer t t)
      (ende-test--chat-goto "** Copy")
      (should (equal (org-entry-get nil ende-chat-id-property) "copied")))))

(ert-deftest ende-test/factory-rejects-unsaved-id-transfers-on-retry ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (insert "* Request\nA different request.\n* Other\n")
      (save-buffer)
      (ende-test--chat-goto "* Request")
      (let ((receipt (save-current-buffer (ende-factory-submit)))
            (id (org-entry-get nil ende-chat-id-property)))
        (org-entry-delete nil ende-chat-id-property)
        (ende-test--chat-goto "* Other")
        (org-entry-put nil ende-chat-id-property id)
        (should-error (ende-factory-submit) :type 'user-error)
        (org-entry-delete nil ende-chat-id-property)
        ;; Now remove the original.  Even title, outline path and ordinal of
        ;; the other Request would appear to match the saved owner at this point.
        (ende-test--chat-goto "* Request")
        (delete-region (point) (progn (outline-next-heading) (point)))
        (org-entry-put nil ende-chat-id-property id)
        (should (string-match-p "[Ss]ave" (error-message-string
                                         (should-error (ende-factory-submit) :type 'user-error))))
        ;; Replacing the missing twin restores even the owner's rank and the
        ;; size of its cohort, but neither request in that cohort is the same.
        (save-excursion
          (goto-char (point-max))
          (insert "* Request\nA new request.\n"))
        (should-error (ende-factory-submit) :type 'user-error)
        (should (buffer-modified-p))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should (equal (mapcar #'car (ende-factory-store-tickets)) (list receipt)))
        (revert-buffer t t)
        (ende-test--chat-goto "* Request")
        (should (equal id (org-entry-get nil ende-chat-id-property)))
        (should (equal receipt (org-entry-get nil ende-org-factory-ticket-property)))))))

(ert-deftest ende-test/factory-retry-ignores-distinct-sibling-edits ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (insert "* Later\nSaved sibling.\n* Request\nA separate request.\n")
      (save-buffer)
      (ende-test--chat-goto "* Request")
      (let* ((id (save-current-buffer (ende-factory-submit)))
             (saved (buffer-string)))
        (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))
        ;; Move and rename a distinct saved sibling, changing the selected
        ;; heading's absolute ordinal, then append the user's unsaved note.
        (ende-test--chat-goto "* Later")
        (org-move-subtree-up 1)
        (org-edit-headline "Earlier")
        (goto-char (point-max))
        ;; Even revising the other Request's metadata is harmless when the
        ;; selected Request stays intact in the same slot among its twins.
        (org-entry-put nil ende-chat-role-property "unfinished-role")
        (goto-char (point-max))
        (insert "* Unrelated unsaved note\nMy note\n")
        (ende-test--chat-goto "* Request")
        (let ((live (buffer-string)))
          (should (equal id (save-current-buffer (ende-factory-submit))))
          (should (and (buffer-modified-p) (equal live (buffer-string))))
          (should (equal saved (with-temp-buffer (insert-file-contents source) (buffer-string)))))
        (should (equal "* Request\n" (plist-get (ende-factory-store-ticket id) :request)))
        (should (equal (list id) (mapcar #'car (ende-factory-store-tickets))))))))

(ert-deftest ende-test/factory-rejects-transfer-between-same-title-parents ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (insert "** Child\n:PROPERTIES:\n:ENDE_CHAT_ID: child\n:END:\nOriginal.\n* Request\n")
      (save-buffer)
      (ende-test--chat-goto "** Child")
      (let ((id (save-current-buffer (ende-factory-submit))))
        ;; Only one Request/Child exists in either outline.  Even with all
        ;; its text and properties intact, it is now under the *other* Request.
        (let ((child (delete-and-extract-region (point) (progn (org-end-of-subtree t t) (point)))))
          (goto-char (point-max))
          (insert child))
        (should (equal (org-entry-get nil ende-chat-id-property) "child"))
        (should-error (ende-factory-submit) :type 'user-error)
        (should (buffer-modified-p))
        (should (equal (list id) (mapcar #'car (ende-factory-store-tickets))))))))

(ert-deftest ende-test/factory-checks-that-first-time-id-was-saved ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      ;; A write handler reporting success is not proof of a saved identity.
      (let ((write-contents-functions (list #'always)))
        (should-error (ende-factory-submit) :type 'user-error)
        (should-error (ende-factory-submit) :type 'user-error))
      (should-not (ende-factory-store-tickets))
      (revert-buffer t t)
      (should-not (org-entry-get nil ende-chat-id-property)))))

(ert-deftest ende-test/factory-needs-a-local-id-to-submit-unsaved-body-text ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (org-entry-put nil ende-chat-id-property "parent")
      (goto-char (point-max))
      (insert "** Child\n")
      (save-buffer)
      (let ((org-use-property-inheritance t))
        (insert "Child text.\n")
        (should (equal (org-entry-get nil ende-chat-id-property t) "parent"))
        (should-error (ende-factory-submit) :type 'user-error)
        (should (buffer-modified-p))
        (should-not (org-entry-get nil ende-chat-id-property nil))
        (should-not (ende-factory-store-tickets))
        (org-entry-put nil ende-chat-id-property "child")
        (save-buffer)
        ;; Neither a shifted heading offset nor a revised body changes the owner.
        (ende-test--chat-goto "** Child")
        (insert "Unsaved parent text.\n")
        (goto-char (point-max))
        (insert "Unsaved λ.  \n")
        (let* ((request (buffer-substring-no-properties (save-excursion (org-back-to-heading t) (point))
                                                        (point-max)))
               (ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
          (should (equal (plist-get ticket :heading-id) "child"))
          (should (equal (plist-get ticket :request) request))
          (should (buffer-modified-p))
          (should-not (org-entry-get nil ende-org-factory-ticket-property))
          (revert-buffer t t)
          (should-not (string-search "Unsaved" (buffer-string))))))))

(defun ende-test--factory-provider-model (identity)
  "Return the stored provider and model of IDENTITY, including unset fields."
  (should (plist-member identity :provider))
  (should (plist-member identity :model))
  (list (plist-get identity :provider) (plist-get identity :model)))

(ert-deftest ende-test/factory-intake-without-providers ()
  (ende-test--with-project (dir)
    (let ((ende-providers nil) (ende-custom-providers nil) (ende-builtin-provider-settings nil)
          (ende-factory-store-directory (expand-file-name "private" dir))
          (ende-factory-store-recovery-directory (expand-file-name "recovery" dir))
          (ende-factory-store-file (expand-file-name "private/ledger.sqlite3" dir))
          (file (expand-file-name "source/inbox.org" dir)))
      (make-directory (file-name-directory file))
      (with-temp-file file
        (insert (ende-test--chat-config-block
                 '((factory studio) (agent-config planner) (agent-config critic)
                   (agent-config worker (model "work-only") (tools spawn_agent) (spawn-agent-config helper))
                   (agent-config helper) (factory-role schedule planner)
                   (factory-role work worker) (factory-role review critic)))
                "* Request\n" (ende-test--chat-config-block '((model "request-model")))))
      (cl-letf (((symbol-function 'ende-enqueue) (lambda (&rest _) (ert-fail "Unexpected factory job"))))
        (ende-factory-register "studio" file (list file))
        (with-current-buffer (find-file-noselect file)
          (goto-char (point-max))
          (save-window-excursion (ende-inspect-config-at-point))
          (let* ((inspection (with-current-buffer "*ende config*"
                               (goto-char (point-min)) (search-forward "Factory submission:")
                               (read (current-buffer))))
                 (registration (ende-factory-store-registration "studio" (file-truename file)))
                 (defaults (plist-get registration :defaults))
                 (id (save-current-buffer (ende-factory-submit))))
            (should (equal (plist-get inspection :state) "stopped"))
            (dolist (summary (list defaults inspection))
              (let* ((roles (plist-get summary :roles))
                     (inherited (and (eq summary inspection) "request-model"))
                     (agents (plist-get (alist-get 'work roles) :agents)))
                (should (equal (mapcar (lambda (role) (ende-test--factory-provider-model (alist-get role roles)))
                                       '(schedule work review))
                               `((nil nil) (nil "work-only") (nil ,inherited))))
                ;; Delegates inherit the document template, not the worker's model.
                (should (equal (ende-test--factory-provider-model (alist-get 'helper agents))
                               (list nil inherited)))))
            (should (equal (plist-get (ende-factory-store-ticket id) :settings) inspection))
            (save-window-excursion
              (ende-factory-open-ticket id)
              (search-forward "Configuration at submission:")
              (should (equal (read (current-buffer)) inspection)))))))))

(ert-deftest ende-test/factory-configured-model-inheritance-needs-no-account ()
  (ende-test--with-project (dir)
    (let ((config (expand-file-name "factory.org" dir))
          (ende-providers '(openai-codex remote))
          (ende-builtin-provider-settings '((openai-codex :models ("first" "selected"))))
          (ende-custom-providers (ende-test--custom-profile 'remote :models '("remote-default")))
          looked-up)
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 '((model "selected") (agent-config planner) (agent-config worker (provider openai-codex))
                   (agent-config critic (provider remote)) (factory-role schedule planner)
                   (factory-role work worker) (factory-role review critic)))))
      (cl-letf (((symbol-function 'ende-codex-auth-lookup) (lambda (&rest _) (setq looked-up t) nil)))
        (let ((roles (plist-get (ende-factory--defaults 'studio config) :roles)))
          (should (equal (mapcar (lambda (role) (ende-test--factory-provider-model (alist-get role roles)))
                                 '(schedule work review))
                         '((openai-codex "selected") (openai-codex "selected") (remote "remote-default"))))))
      (should-not looked-up))))

(ert-deftest ende-test/factory-rejects-explicit-unconfigured-provider ()
  (ende-test--with-project (dir)
    (let ((config (expand-file-name "factory.org" dir)) (ende-providers nil))
      (dolist (provider '(openai unknown))
        (with-temp-file config
          (insert (ende-test--chat-config-block
                   `((agent-config planner (provider ,provider)) (factory-role schedule planner)))))
        (should (string-search "provider expects a configured provider name"
                               (error-message-string (should-error (ende-factory--defaults 'studio config)))))))))

(ert-deftest ende-test/factory-registration-isolates-input-roles ()
  (ende-test--with-factory
    (should (= #o600 (file-modes ende-factory-store-file)))
    (dolist (case `((,source local "one" first "https://one.example/**")
                    (,other remote "two" second "https://two.example/**")))
      (pcase-let ((`(,path ,provider ,model ,grant ,url) case))
        (with-temp-file path
          (insert (ende-test--chat-config-block
                   `((factory studio)
                     (resource ,grant :type url (include ,url))
                     (agent-config builder (provider ,provider) (model ,model)
                                   (tools web_fetch) (set-tool-resources web_fetch :resources ,grant))
                     (factory-role work builder)
                     (agent-config planner (provider remote) (model "not-the-scheduler"))))
                  "* Request\n"))))
    ;; Registration owns the scheduler; opening either input first cannot pick one.
    (delete-file config)
    (dolist (case `((,other remote "two" second first)
                    (,source local "one" first second)))
      (pcase-let ((`(,path ,provider ,model ,grant ,other-grant) case))
        (with-current-buffer (find-file-noselect path)
          (goto-char (point-max))
          (let* ((id (save-current-buffer (ende-factory-submit)))
                 (ticket (ende-factory-store-ticket id))
                 (summary (plist-get ticket :settings)))
            (save-window-excursion (ende-inspect-config-at-point))
            (with-current-buffer "*ende config*"
              (goto-char (point-min))
              (search-forward "Factory submission:")
              (should (equal (read (current-buffer)) summary)))
            (let* ((roles (plist-get summary :roles)) (work (cdr (assq 'work roles))))
              (should (eq (plist-get summary :factory) 'studio))
              (should (equal (plist-get summary :state) "stopped"))
              (should (eq (plist-get work :config) 'builder))
              (should (eq (plist-get work :provider) provider))
              (should (equal (plist-get work :model) model))
              (should (memq 'web_fetch (plist-get work :tools)))
              (should (equal (plist-get work :grants) `((web_fetch ,grant))))
              (should-not (memq other-grant (flatten-tree summary)))
              (let ((schedule (cdr (assq 'schedule roles))))
                (should (eq (plist-get schedule :config) 'planner))
                (should (eq (plist-get schedule :provider) 'local))
                (should (equal (plist-get schedule :model) "scheduler")))
              (should (equal (plist-get (cdr (assq 'review roles)) :model) "reviewer")))))))
    (let ((outsider (expand-file-name "unapproved.org" dir)))
      (with-temp-file outsider (insert (ende-test--chat-config-block '((factory studio))) "* Other\n"))
      (with-current-buffer (find-file-noselect outsider)
        (goto-char (point-max))
        (should (string-match-p "not an approved input" (error-message-string
                                                         (should-error (ende-inspect-config-at-point)))))))
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (insert (ende-test--chat-config-block '((factory-role schedule builder))))
      (should (string-match-p "Only the registered factory" (error-message-string
                                                             (should-error (ende-inspect-config-at-point))))))))

(ert-deftest ende-test/factory-narrowed-inspection-matches-submission ()
  (ende-test--with-factory
    (with-temp-file source
      (insert (ende-test--chat-config-block
               '((factory studio) (provider remote)
                 (resource docs :type url (include "https://docs.example/**"))))
              "* Project\n" (ende-test--chat-config-block
                              '((model "reviewer")
                                (agent-config builder (tools web_fetch)
                                              (set-tool-resources web_fetch :resources docs))
                                (factory-role work builder)))
              "** Queue\n*** Sibling\n" (ende-test--chat-config-block '((agent-config builder)))
              "*** Chosen\n" (ende-test--chat-config-block '((model "two")))
              "Inspect here.\n** Outside queue\n"
              "* Unrelated broken conversation\n:PROPERTIES:\n:ENDE_ROLE: unfinished\n:END:\n"))
    (save-window-excursion
      (let ((input (find-file source)))
        (ende-test--chat-goto "** Queue")
        (org-narrow-to-subtree)
        (search-forward "Inspect here")
        (let ((location (list (point-min) (point) (point-max))))
          (ende-inspect-config-at-point)
          (should (eq (current-buffer) (get-buffer "*ende config*")))
          (should (eq (window-buffer) (current-buffer)))
          (goto-char (point-min))
          (let ((policy (read (current-buffer))))
            (should (eq (plist-get policy :provider) 'remote))
            (should (equal (plist-get policy :model) "two")))
          (search-forward "Factory submission:")
          (let* ((summary (read (current-buffer)))
                 (work (alist-get 'work (plist-get summary :roles))))
            (should (eq (plist-get summary :factory) 'studio))
            (should (eq (plist-get work :config) 'builder))
            (should (equal (ende-test--factory-provider-model work) '(remote "two")))
            (should (equal (plist-get work :tools) '(about_thinking web_fetch)))
            (should (equal (plist-get work :grants) '((web_fetch docs))))
            (with-current-buffer input
              (should (buffer-narrowed-p))
              (should (equal (list (point-min) (point) (point-max)) location))
              (let ((ticket (ende-factory-store-ticket (ende-factory-submit))))
                (should (equal (plist-get ticket :title) "Chosen"))
                (should (equal (plist-get ticket :settings) summary))))))))))

(defun ende-test--factory-ledger-bytes (&optional file)
  "Read the disposable ledger or auxiliary FILE without dropping Emacs locks."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (should (equal 0 (call-process "cat" nil t nil (or file ende-factory-store-file)))))
    (buffer-string)))

(defun ende-test--factory-measure (function)
  "Measure actual factory database opens, file copies and elapsed time of FUNCTION.
Count SQLite ATTACH as a file open, not its in-memory host connection.
Count opens of the copied ledger separately from opens of the original."
  (let* ((file (file-truename ende-factory-store-file)) (files (ende-file-sqlite-files file))
        (open (symbol-function 'sqlite-open)) (execute (symbol-function 'sqlite-execute))
        (call (symbol-function 'call-process)) (copy (symbol-function 'copy-file))
        (opens 0) (scratch 0) (helpers 0) destinations)
    (cl-flet ((opened (path) (cond ((equal path file) (cl-incf opens)) ((member path destinations) (cl-incf scratch)))))
      (cl-letf (((symbol-function 'sqlite-open)
                 (lambda (&rest args) (opened (car args)) (apply open args)))
                ((symbol-function 'sqlite-execute)
                 (lambda (db sql &optional values)
                   (when (and (string-prefix-p "ATTACH DATABASE" sql)
                              (string-match "\\`file:\\(.*\\)[?]mode=" (car values)))
                     (opened (url-unhex-string (match-string 1 (car values)))))
                   (funcall execute db sql values)))
                ((symbol-function 'copy-file)
                 (lambda (from to &rest args)
                   (when (member from files) (push to destinations))
                   (apply copy from to args)))
                ((symbol-function 'call-process)
                 (lambda (program &optional input output display &rest args)
                   (when (and (equal "dd" (file-name-nondirectory program))
                              (seq-some (lambda (path) (member (concat "if=" path) args)) files))
                     (cl-incf helpers)
                     (when-let* ((to (seq-find (lambda (arg) (string-prefix-p "of=" arg)) args)))
                       (push (substring to 3) destinations)))
                   (apply call program input output display args))))
        (let* ((start (current-time)) (value (funcall function)) (seconds (float-time (time-since start))))
          (list :value value :opens opens :copies (length destinations) :destinations destinations
                :scratch-opens scratch :helpers helpers :seconds seconds))))))

(defun ende-test--factory-inactive-journal ()
  "Leave a real, inactive PERSIST journal without changing registrations."
  (let ((db (sqlite-open ende-factory-store-file)) (journal (concat ende-factory-store-file "-journal")))
    (unwind-protect
        (progn
          (should (equal '(("persist")) (sqlite-select db "PRAGMA journal_mode=PERSIST")))
          (sqlite-execute db "BEGIN IMMEDIATE")
          (sqlite-execute db "UPDATE factories SET state='fixture' WHERE state='stopped'")
          (sqlite-execute db "UPDATE factories SET state='stopped' WHERE state='fixture'")
          (should (sqlite-commit db)))
      (sqlite-close db))
    (should (> (file-attribute-size (file-attributes journal)) 512))
    (should (equal (make-string 8 0) (substring (ende-test--factory-ledger-bytes journal) 0 8)))))

(ert-deftest ende-test/factory-clean-and-inactive-journals-use-only-required-opens ()
  (dolist (persist '(nil t))
    (ende-test--with-factory
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (let (id)
          (dolist (phase '(fresh retry known))
            (when persist (ende-test--factory-inactive-journal))
            (let ((run (ende-test--factory-measure (lambda ()
                                                     (save-current-buffer
                                                       (if (eq phase 'known) (ende-factory-open-ticket id) (ende-factory-submit)))))))
              (should (= (if (eq phase 'fresh) 2 1) (plist-get run :opens)))
              (should (zerop (plist-get run :copies))) (should (zerop (plist-get run :scratch-opens)))
              (pcase phase
                ('fresh (setq id (plist-get run :value)))
                ('retry (should (equal id (plist-get run :value))))
                ('known (with-current-buffer (plist-get run :value) (should (string-search id (buffer-string)))))))))))))

(ert-deftest ende-test/factory-submit-bounds-real-ledger-opens-and-copies ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (cl-letf (((symbol-function 'ende-factory-store-ticket) (lambda (&rest _) (ert-fail "Reopened a receipt by ID"))))
        (let (id)
          (dolist (phase '(fresh retry missing-ack))
            (when (eq phase 'missing-ack) (org-entry-delete nil ende-org-factory-ticket-property) (save-buffer))
            (let* ((run (ende-test--factory-measure (lambda () (save-current-buffer (ende-factory-submit)))))
                   (receipt (plist-get run :value)))
              (should (= (if (eq phase 'fresh) 2 1) (plist-get run :opens)))
              (should (zerop (plist-get run :copies)))
              (if id (should (equal id receipt)) (setq id receipt))
              (should (equal id (org-entry-get nil ende-org-factory-ticket-property))))))))))

(ert-deftest ende-test/factory-submit-renders-the-winning-transaction ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "shared") (save-buffer)
      (let ((capture (symbol-function 'ende-factory-snapshot)))
        (cl-letf (((symbol-function 'ende-factory-snapshot)
                   (lambda (&rest args)
                     ;; A separate writer really commits while capture is in
                     ;; progress: the command cannot be holding a read lock.
                     (ende-factory-store-accept "winner" (file-truename source) "shared" "Earlier"
                                                '(:request "* Winning snapshot\n") '(:factory studio))
                     (apply capture args))))
          (should (equal "winner" (save-current-buffer (ende-factory-submit))))))
      (should (equal "winner" (org-entry-get nil ende-org-factory-ticket-property)))
      (with-current-buffer "*ende factory winner*" (should (string-search "* Winning snapshot" (buffer-string))))
      (should (equal '("accepted") (mapcar #'car (plist-get (ende-factory-store-ticket "winner") :events)))))))

(ert-deftest ende-test/factory-intake-rejects-proposed-id-already-in-ledger ()
  (ende-test--with-factory
    (ende-factory-store-accept "prior" (file-truename source) "collision" "Prior" '(:request "* Prior\n") '(:factory studio))
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (cl-letf (((symbol-function 'ende-chat--new-id) (lambda (_) "collision"))
                ((symbol-function 'ende-factory-snapshot) (lambda (&rest _) (ert-fail "Captured despite a known collision"))))
        (should-error (ende-factory-submit) :type 'user-error))
      (should-not (org-entry-get nil ende-chat-id-property))
      (should (equal '("prior") (mapcar #'car (ende-factory-store-tickets)))))))

(ert-deftest ende-test/factory-admission-rejects-in-place-restore ()
  (dolist (image '(older-generation foreign-winner lost-receipt))
    (ende-test--with-factory
      (let* ((file ende-factory-store-file) (identity (file-attribute-file-identifier (file-attributes file)))
             (bytes (pcase image
                      ('foreign-winner
                       (let ((ende-factory-store-file (expand-file-name "foreign" ende-factory-store-directory)))
                         (ende-factory-register "studio" config (list source))
                         (ende-factory-store-accept "foreign" source "shared" "Earlier" '(:request "Other ledger") '(:factory studio))
                         (ende-test--factory-ledger-bytes)))
                      (_ (ende-test--factory-ledger-bytes))))
             (capture (symbol-function 'ende-factory-snapshot)))
        (pcase image
          ('older-generation (ende-factory-register "studio" config (list source)))
          ('lost-receipt (ende-factory-store-accept "prior" other "prior" "Earlier" '(:request "Earlier") '(:factory studio))))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "shared") (save-buffer)
          (cl-letf (((symbol-function 'ende-factory-snapshot)
                     (lambda (&rest args)
                       ;; Both SQLite scopes are closed at this point.
                       (let ((coding-system-for-write 'no-conversion)) (write-region bytes nil file nil 'silent))
                       (should (equal identity (file-attribute-file-identifier (file-attributes file))))
                       (apply capture args))))
            (should-error (ende-factory-submit) :type 'user-error))
          (should-not (org-entry-get nil ende-org-factory-ticket-property))
          (should (equal bytes (ende-test--factory-ledger-bytes))))))))

(ert-deftest ende-test/factory-refreshed-receipt-precedes-revocation-during-capture ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (dolist (outcome '(revoked winner hot-winner))
    (ende-test--with-factory
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "shared") (save-buffer)
        (let ((capture (symbol-function 'ende-factory-snapshot)) files before)
          (cl-letf (((symbol-function 'ende-factory-snapshot)
                     (lambda (&rest args)
                       (ende-test--factory-fresh
                        fixture ende-factory-store-file
                        `(progn
                           ,@(unless (eq outcome 'revoked)
                               `((ende-factory-store-accept "won" ,source "shared" "Earlier"
                                                            '(:request "* Already accepted") '(:factory studio))))
                           ;; The concurrent administrator explicitly certifies
                           ;; the new allowlist, including its selected names.
                           (let ((ende-providers ',ende-providers) (ende-custom-providers ',ende-custom-providers))
                             (ende-factory-register "studio" ,config '(,other)))))
                       (when (eq outcome 'hot-winner)
                         (setq files (list ende-factory-store-file (ende-test--factory-crash-writer))
                               before (mapcar #'ende-test--factory-ledger-bytes files)))
                       (apply capture args))))
            (if (eq outcome 'revoked)
                (progn (should-error (ende-factory-submit) :type 'user-error)
                       (should-not (org-entry-get nil ende-org-factory-ticket-property))
                       (should-not (ende-factory-store-tickets)))
              (should (equal "won" (save-current-buffer (ende-factory-submit))))
              (should (equal "won" (org-entry-get nil ende-org-factory-ticket-property)))
              (with-current-buffer "*ende factory won*" (should (string-search "* Already accepted" (buffer-string))))
              (should (equal '("won") (mapcar #'car (ende-factory-store-tickets))))
              (should (equal '("accepted") (mapcar #'car (plist-get (ende-factory-store-ticket "won") :events))))
              (when before (should (equal before (mapcar #'ende-test--factory-ledger-bytes files)))))))))))

(ert-deftest ende-test/factory-persists-only-effective-grant-identities ()
  (ende-test--with-factory
    (let ((fixed "FIXED-ARG-CANARY") (prefix "PREFIX-ARG-CANARY")
          (url "URL-PATH-CANARY") (pattern "FILE-PATTERN-CANARY")
          (root (expand-file-name "ROLE-ROOT-CANARY" dir)))
      ;; These literals live only in the separate registration document, never
      ;; in the request, its conversation, or any referenced payload.
      (make-directory root)
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 `((resource docs :type url (include ,(concat "https://example.test/" url "/**")))
                   (resource files (include ,(concat pattern "/**")))
                   (agent-config planner (provider local) (model "scheduler") (root ,root)
                                 (tools web_fetch run_host_command spawn_agent)
                                 (set-tool-resources web_fetch :resources docs)
                                 (set-tool-resources read_file :resources files) ; inactive here
                                 (restrict-host-commands (:fixed-args "fixture-command" "--token" ,fixed))
                                 (spawn-agent-config helper))
                   (agent-config helper (provider remote) (model "two") (root ,root)
                                 (tools read_file run_host_command)
                                 (set-tool-resources read_file :resources files)
                                 (restrict-host-commands (:prefix-args "fixture-command" "--token" ,prefix))
                                 (spawn-agent-config unreachable)) ; no active spawn_agent
                   (agent-config unreachable)
                   (agent-config worker (root ,root) (tools run_host_command))
                   (agent-config critic (restrict-host-commands "fixture-command"))
                   (factory-role schedule planner) (factory-role work worker) (factory-role review critic)))))
      (ende-factory-register "studio" config (list source))
      (let* ((defaults (plist-get (ende-factory-store-registration "studio" (file-truename source)) :defaults))
             (ticket (with-current-buffer (find-file-noselect source)
                       (goto-char (point-max))
                       (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
             (settings (plist-get ticket :settings)))
        (should (equal (plist-get ticket :request) "* Request\n"))
        (dolist (metadata (list defaults settings))
          (let* ((roles (plist-get metadata :roles)) (schedule (cdr (assq 'schedule roles)))
                 (agents (plist-get schedule :agents)) (helper (cdr (assq 'helper agents))))
            (should (equal (plist-get schedule :tools) '(about_thinking run_host_command spawn_agent web_fetch)))
            (should (equal (plist-get schedule :grants) '((web_fetch docs))))
            (should (eq (plist-get schedule :host-commands) 'allowlist))
            (should (eq (plist-get schedule :spawn-agent-config) 'helper))
            (should (equal (mapcar #'car agents) '(helper)))
            (should (eq (plist-get helper :provider) 'remote))
            (should (equal (plist-get helper :model) "two"))
            (should (equal (plist-get helper :tools) '(about_thinking read_file run_host_command)))
            (should (equal (plist-get helper :grants) '((read_file files))))
            (should (eq (plist-get helper :host-commands) 'allowlist))
            (should-not (memq 'unreachable (flatten-tree metadata)))
            (should (eq (plist-get (cdr (assq 'work roles)) :host-commands) 'unrestricted))
            (should-not (plist-get (cdr (assq 'review roles)) :host-commands))))
        (dolist (text (list (ende-factory-store--encode defaults) (ende-factory-store--encode settings)
                            (ende-test--factory-ledger-bytes)))
          (dolist (literal (list fixed prefix url pattern root "fixture-command"))
            (should-not (string-search literal text))))))))

(ert-deftest ende-test/factory-legacy-defaults-block-new-submission-not-reopening ()
  (ende-test--with-factory
    (let* ((old-text (prin1-to-string
                      '(capabilities
                        (self (tools run_host_command) (grants) (resources)
                              (host-commands allowlist (open) (fixed ("cmd" "OLD-TOKEN")) (prefix)))
                        (agents))))
           (roles (cl-loop for (role name provider model) in
                           '((schedule planner local "scheduler") (work worker local "baseline")
                             (review critic remote "reviewer"))
                           collect (list role :config name :provider provider :model model :capabilities old-text)))
           (settings (list :factory 'studio :roles roles))
           (request "* Historical request\nKeep even literal OLD-TOKEN in submitted text.\n"))
      ;; Simulate the defaults and immutable receipt written by earlier intake.
      (ende-factory-store-register "studio" config (list :roles roles) (mapcar #'file-truename (list source other)))
      (ende-factory-store-accept "old" (file-truename other) "already-sent" "Historical request"
                                 (list :request request :context (list (cons "user" request))) settings)
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (let ((message (error-message-string (should-error (ende-factory-submit) :type 'user-error))))
          (should (string-search "ende-factory-register" message))
          (should-not (string-search "OLD-TOKEN" message)))
        (should-not (org-entry-get nil ende-chat-id-property)))
      (should (equal (mapcar #'car (ende-factory-store-tickets)) '("old")))
      (with-current-buffer (find-file-noselect other)
        (goto-char (point-max))
        (org-entry-put nil ende-chat-id-property "already-sent")
        (save-buffer)
        (should (equal (save-current-buffer (ende-factory-submit)) "old")))
      (ende-factory-register "studio" config (list source other))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (let ((new (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
          (should (equal (plist-get new :request) "* Request\n"))
          (should-not (string-search "OLD-TOKEN" (ende-factory-store--encode (plist-get new :settings))))))
      (let ((old (ende-factory-store-ticket "old")))
        (should (equal (plist-get old :settings) settings))
        (should (equal (plist-get old :request) request))
        (should (equal (plist-get old :context) (list (cons "user" request))))))))

(defun ende-test--factory-git (dir &rest args)
  "Run Git ARGS in the disposable fixture DIR."
  (let ((default-directory dir))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil "-c" "user.name=Fixture"
                            "-c" "user.email=fixture@example.invalid" "-c" "commit.gpgsign=false" args))
        (error "Fixture git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(ert-deftest ende-test/factory-git-defaults-are-independent-and-fail-closed ()
  (ende-test--with-project (root)
    (ende-test--factory-git root "init" "-b" "source")
    (should-error (ende-factory--git-metadata '(:delivery git) root)) ; unborn branch
    (ende-test--factory-git root "commit" "--allow-empty" "-m" "Start")
    (ende-test--factory-git root "branch" "release")
    (let ((first (ende-test--factory-git root "rev-parse" "HEAD")))
      (ende-test--factory-git root "commit" "--allow-empty" "-m" "Now")
      (let ((now (ende-test--factory-git root "rev-parse" "HEAD")))
        (dolist (case `(((:delivery git) ,now "source")
                        ((:delivery git :start-ref "release") ,first "source")
                        ((:delivery git :pr-target "release") ,now "release")))
          (let ((metadata (ende-factory--git-metadata (car case) root)))
            (should (equal (plist-get metadata :start-commit) (nth 1 case)))
            (should (equal (plist-get metadata :pr-target) (nth 2 case))))))
      (should-error (ende-factory--git-metadata '(:delivery git :start-ref "missing") root))
      (should-error (ende-factory--git-metadata '(:delivery git :pr-target "missing") root))
      (ende-test--factory-git root "tag" "source")
      (should-error (ende-factory--git-metadata '(:delivery git :start-ref "source") root))
      (should-error (ende-factory--git-metadata '(:delivery git :pr-target "source") root))
      (ende-test--factory-git root "tag" "-d" "source")
      (ende-test--factory-git root "switch" "--detach" "HEAD")
      (should-error (ende-factory--git-metadata '(:delivery git :start-ref "release") root))
      (should-error (ende-factory--git-metadata '(:delivery git :pr-target "release") root))
      (should (equal first (plist-get (ende-factory--git-metadata
                                       '(:delivery git :start-ref "release" :pr-target "source") root)
                                      :start-commit)))
      (should-not (ende-factory--git-metadata '(:delivery none :start-ref "missing") nil))
      (should-error (ende-factory--git-metadata '(:delivery git) nil)))))

(defun ende-test--factory-fresh (dir ledger form &optional killed)
  "Exercise FORM in a fresh batch Emacs with private DIR and LEDGER.
Normally require successful exit; KILLED expects termination by signal."
  (let ((lisp (file-name-directory (locate-library "ende.el"))))
    (with-temp-buffer
      (let ((status (call-process
                     (expand-file-name invocation-name invocation-directory) nil '(t t) nil
                     "-Q" "--batch" "-L" lisp "--eval"
                     (prin1-to-string `(setq user-emacs-directory ,(file-name-as-directory dir)
                                             load-prefer-newer t auth-sources nil))
                     "-l" "ende" "--eval"
                     (prin1-to-string `(let ((ende-factory-store-file ,ledger)
                                             (ende-factory-store-recovery-directory ,ende-factory-store-recovery-directory)
                                             (ende-factory-store-directory ,ende-factory-store-directory))
                                         (cl-letf (((symbol-function 'ende-enqueue)
                                                    (lambda (&rest _) (error "Unexpected job"))))
                                           ,form))))))
        (unless (if killed (stringp status) (equal status 0)) (ert-fail (buffer-string)))))))

(defconst ende-test--factory-first-ddl
  "CREATE TABLE factories (name TEXT PRIMARY KEY, config TEXT NOT NULL, defaults TEXT NOT NULL, state TEXT NOT NULL)")

(defun ende-test--factory-kill-first (dir ledger form)
  "Kill a fresh process executing FORM immediately AFTER the real first DDL."
  (ende-test--factory-fresh
   dir ledger
   `(let ((execute (symbol-function 'sqlite-execute)))
      (cl-letf (((symbol-function 'sqlite-execute)
                 (lambda (db sql &optional values)
                   (prog1 (funcall execute db sql values)
                     (when (equal (string-replace "ledger.factories" "factories" sql) ,ende-test--factory-first-ddl)
                       (signal-process (emacs-pid) 9))))))
        ,form)) t))

(defun ende-test--factory-initial-files ()
  "Snapshot actual private entries, identity, modes and file bytes."
  (mapcar (lambda (path)
            (list path (file-attribute-file-identifier (file-attributes path)) (file-modes path 'nofollow)
                  (unless (file-directory-p path) (ende-test--factory-ledger-bytes path))))
          (directory-files-recursively ende-factory-store-directory "" t)))

(ert-deftest ende-test/factory-register-finishes-killed-first-initialization ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((ende-factory-store-file (expand-file-name "first.sqlite3" ende-factory-store-directory))
           (journal (concat ende-factory-store-file "-journal")))
      (with-temp-file config
        (insert (ende-test--chat-config-block '((agent-config planner) (factory-role schedule planner)))))
      ;; Kill the retry too: if SQLite discarded the first generation, the
      ;; second interrupted header must have its own exclusive reservation.
      (dotimes (_ 2)
        (ende-test--factory-kill-first fixture ende-factory-store-file `(ende-factory-register "first" ,config '(,source))))
      (should (= 0 (file-attribute-size (file-attributes ende-factory-store-file))))
      (let ((bytes (ende-test--factory-ledger-bytes journal)))
        (should (= 512 (length bytes)))
        (should-error (ende-factory-store-tickets) :type 'user-error)
        (should-error (ende-factory-store-accept "id" source "h" "t" nil '(:factory first)) :type 'user-error)
        (should (equal bytes (ende-test--factory-ledger-bytes journal)))
        (should (equal "" (ende-test--factory-ledger-bytes))))
      (ende-test--factory-fresh fixture ende-factory-store-file
                                `(progn (ende-factory-register "first" ,config '(,source))
                                        (cl-assert (ende-factory-store-approved-p ,(file-truename source)))))
      (should-not (file-exists-p journal)))))

(ert-deftest ende-test/factory-register-does-not-take-over-live-foreign-or-ambiguous-init ()
  (ende-test--with-factory
    (let* ((ende-factory-store-file (expand-file-name "first.sqlite3" ende-factory-store-directory))
           (journal (concat ende-factory-store-file "-journal"))
           (db (with-file-modes #o700 (sqlite-open ende-factory-store-file))))
      (unwind-protect
          (progn
            (sqlite-execute db "BEGIN IMMEDIATE")
            (sqlite-execute db "CREATE TABLE foreign_data (v)")
            (let ((bytes (ende-test--factory-ledger-bytes journal)))
              (should (= 512 (length bytes)))
              (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error))
              (should (equal "" (ende-test--factory-ledger-bytes)))
              (should (equal bytes (ende-test--factory-ledger-bytes journal)))
              (should (sqlite-commit db)))
            (dolist (drop '(nil t))
              ;; A nonempty SQLite file with *no remaining tables* is not
              ;; evidence of interrupted first registration either.
              (when drop (sqlite-execute db "DROP TABLE foreign_data"))
              (let ((bytes (ende-test--factory-ledger-bytes)))
                (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error))
                (should (equal bytes (ende-test--factory-ledger-bytes)))
                (should-not (file-exists-p journal)))))
        (sqlite-close db))
      (delete-file ende-factory-store-file)
      (ende-file-write-new ende-factory-store-file "" 'no-conversion #o600)
      (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error))
      (ende-file-write-new journal (make-string 512 ?X) 'no-conversion #o600)
      (should-error (ende-factory-register "first" config (list source)) :type 'user-error)
      (should (equal "" (ende-test--factory-ledger-bytes)))
      (should (equal (make-string 512 ?X) (ende-test--factory-ledger-bytes journal))))))

(ert-deftest ende-test/factory-register-refuses-dead-foreign-at-identical-first-ddl ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (dolist (reserved '(nil t))
      (let* ((ende-factory-store-directory (expand-file-name (if reserved "reserved" "foreign") fixture))
             (file (expand-file-name "first.sqlite3" ende-factory-store-directory)) (ende-factory-store-file file)
             (journal (concat file "-journal")))
        (with-file-modes #o700
          (make-directory ende-factory-store-directory)
          ;; Even a genuine Ende reservation of BOTH inodes does not mean
          ;; a later foreign writer's uncommitted transaction was Ende's.
          (when reserved (ende-factory-store--reserve-initial file t)))
        (ende-test--factory-kill-first
         fixture file `(let ((db (with-file-modes #o700 (sqlite-open ,file))))
                         (sqlite-execute db "BEGIN IMMEDIATE") (sqlite-execute db ,ende-test--factory-first-ddl)))
        (should (equal "" (ende-test--factory-ledger-bytes)))
        (should (= 512 (length (ende-test--factory-ledger-bytes journal))))
        (should (ende-factory-store--initial-journal-hash journal)) ; valid format is NOT provenance
        (let ((before (ende-test--factory-initial-files)))
          (unless reserved (should (= 2 (length before))))
          (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error))
          (should (equal before (ende-test--factory-initial-files))))))))

(ert-deftest ende-test/factory-register-refuses-stale-first-initialization ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (with-temp-file config (insert (ende-test--chat-config-block '((agent-config planner) (factory-role schedule planner)))))
    (dolist (change '(main journal directory same-inode))
      (let* ((ende-factory-store-directory (expand-file-name (symbol-name change) fixture))
             (file (expand-file-name "first.sqlite3" ende-factory-store-directory)) (ende-factory-store-file file)
             (journal (concat file "-journal")))
        (ende-test--factory-kill-first fixture file `(ende-factory-store-register "first" ,config nil '(,source)))
        (pcase change
          ((or 'main 'journal)
           ;; Same bytes and even preserve the old mtime.  Replace only one
           ;; inode in the actual pair, not the database together with its journal.
           (let* ((leaf (if (eq change 'main) file journal)) (backup (concat leaf "-original")))
             (rename-file leaf backup) (copy-file backup leaf nil t)))
          ('directory
           (let ((old (concat ende-factory-store-directory "-original")))
             (rename-file ende-factory-store-directory old)
             (with-file-modes #o700 (make-directory ende-factory-store-directory))
             (dolist (path (directory-files old t directory-files-no-dot-files-regexp))
               (rename-file path (expand-file-name (file-name-nondirectory path) ende-factory-store-directory)))))
          ('same-inode
           ;; Neither file identity NOR bytes NOR directory entries change.
           (let ((coding-system-for-write 'no-conversion) (identity (file-attribute-file-identifier (file-attributes journal))))
             (write-region (ende-test--factory-ledger-bytes journal) nil journal nil 'silent)
             (should (equal identity (file-attribute-file-identifier (file-attributes journal)))))))
        (let ((before (ende-test--factory-initial-files)))
          (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error))
          (should (equal before (ende-test--factory-initial-files))))))))

(ert-deftest ende-test/factory-register-reserves-before-publication-and-observes-initial-writer ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((file (expand-file-name "new" ende-factory-store-directory)) (ende-factory-store-file file) (journal (concat file "-journal"))
           (sync (symbol-function 'ende-factory-store--barrier)) (begin (symbol-function 'ende-factory-store--begin-initialization))
           refused reserved busy)
      (with-temp-file config (insert (ende-test--chat-config-block '((agent-config planner) (factory-role schedule planner)))))
      (ende-test--without-factory-io
        (should-error (ende-factory-store-register "first" config nil (list source) (list (concat file ".initializing"))) :type 'user-error))
      (should-not (file-attributes (concat file ".initializing")))
      (cl-letf (((symbol-function 'ende-factory-store--barrier)
                 (lambda (record)
                   (when (and (not refused) (not (file-attributes file)))
                     (should-not (file-attributes journal))
                     (setq reserved (read (ende-factory-store--proof-text record)) refused t)
                     (user-error "Injected reservation barrier failure"))
                   (funcall sync record))))
        (ende-test--without-factory-io (should-error (ende-factory-register "first" config (list source)) :type 'user-error)))
      (should (eq (nth 1 reserved) 'reserved)) (should-not (file-attributes file)) (should-not (file-attributes journal))
      (cl-letf (((symbol-function 'ende-factory-store--begin-initialization)
                 (lambda (ledger names)
                   (funcall begin ledger names)
                   (let ((before (ende-test--factory-initial-files)))
                     (ende-test--factory-fresh
                      fixture file `(cl-assert (condition-case e (progn (ende-factory-store-register "other" ,config nil '(,other)) nil)
                                                 (user-error (string-match-p "locked" (error-message-string e))))))
                     (should (equal before (ende-test--factory-initial-files))) (setq busy t)))))
        (ende-factory-register "first" config (list source)))
      (should busy) (should (ende-factory-store-approved-p source)) (should-not (ende-factory-store-approved-p other)))))

(defun ende-test--factory-crash-writer (&optional uncommitted-config)
  "Leave a hot journal, optionally spilling UNCOMMITTED-CONFIG to disk."
  (let ((status
         (call-process
          (expand-file-name invocation-name invocation-directory) nil nil nil "-Q" "--batch" "--eval"
          (prin1-to-string
           `(let ((db (sqlite-open ,ende-factory-store-file)))
              (sqlite-execute db "PRAGMA cache_size=1")
              (sqlite-execute db "BEGIN IMMEDIATE")
              (sqlite-execute db "UPDATE factories SET state='uncommitted'")
              ,@(when uncommitted-config
                  `((sqlite-execute db "UPDATE factories SET config=?" (list ,uncommitted-config))))
              (sqlite-execute db "CREATE TABLE dirty_pages (v BLOB)")
              (sqlite-execute db "INSERT INTO dirty_pages VALUES(zeroblob(65536))")
              (signal-process (emacs-pid) 9))))))
    (should (stringp status))
    (let ((journal (concat ende-factory-store-file "-journal")))
      (should (> (file-attribute-size (file-attributes journal)) 512))
      (should (equal (substring (ende-test--factory-ledger-bytes journal) 0 8)
                     (unibyte-string #xd9 #xd5 #x05 #xf9 #x20 #xa1 #x63 #xd7)))
      journal)))

(ert-deftest ende-test/factory-storage-recovers-hot-journal-directly-on-intake ()
  (skip-unless (and (sqlite-available-p) (not (memq system-type '(windows-nt ms-dos)))))
  (ende-test--with-factory
    (let* ((prior (with-current-buffer (find-file-noselect other)
                    (goto-char (point-max)) (save-current-buffer (ende-factory-submit))))
           (journal (ende-test--factory-crash-writer))
           (bytes (ende-test--factory-ledger-bytes))
           (journal-bytes (ende-test--factory-ledger-bytes journal)))
      ;; A preliminary approval or receipt lookup is not authority to roll
      ;; back the database.  This new input policy now excludes its location.
      (with-temp-file source
        (insert (ende-test--chat-config-block `((factory studio) (root ,ende-factory-store-directory))) "* Request\n"))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (should-error (ende-factory-submit) :type 'user-error)
        (should-not (org-entry-get nil ende-chat-id-property))
        (kill-buffer (current-buffer)))
      (should (equal bytes (ende-test--factory-ledger-bytes)))
      (should (equal journal-bytes (ende-test--factory-ledger-bytes journal)))
      ;; A later legitimate submission in a fresh Emacs must recover the
      ;; committed registration itself, without first opening a ticket/list.
      (with-temp-file source (insert (ende-test--chat-config-block '((factory studio))) "* Request\n"))
      (ende-test--factory-fresh
       fixture ende-factory-store-file
       `(with-current-buffer (find-file-noselect ,source)
          (goto-char (point-max))
          (let* ((id (save-current-buffer (ende-factory-submit))) (ticket (ende-factory-store-ticket id)))
            (cl-assert (equal id (org-entry-get nil ende-org-factory-ticket-property)))
            (cl-assert (equal id (save-current-buffer (ende-factory-submit))))
            (cl-assert (equal "stopped" (plist-get (plist-get ticket :settings) :state)))
            (cl-assert (equal (list id ,prior) (mapcar #'car (ende-factory-store-tickets))))
            (cl-assert (equal "* Request\n" (plist-get (ende-factory-store-ticket ,prior) :request)))
            (cl-assert (not (file-exists-p ,journal)))
            (cl-assert (not (ende-factory-store--read
                             (lambda (db) (sqlite-select db "SELECT 1 FROM ledger.sqlite_master WHERE name='dirty_pages'")))))))))))

(ert-deftest ende-test/factory-rechecks-hot-placement-after-capture ()
  (ende-test--with-factory
    (let* ((files (list ende-factory-store-file (ende-test--factory-crash-writer)))
           (bytes (mapcar #'ende-test--factory-ledger-bytes files)) (capture (symbol-function 'ende-factory-snapshot)))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (cl-letf (((symbol-function 'ende-factory-snapshot)
                   (lambda (&rest args)
                     (with-temp-file other (insert (ende-test--chat-config-block `((root ,ende-factory-store-directory)))))
                     (apply capture args))))
          (should-error (ende-factory-submit) :type 'user-error))
        (should-not (org-entry-get nil ende-org-factory-ticket-property)))
      (should (equal bytes (mapcar #'ende-test--factory-ledger-bytes files))))))

(ert-deftest ende-test/factory-storage-refuses-misplaced-hot-copy ()
  (skip-unless (and (sqlite-available-p) (not (memq system-type '(windows-nt ms-dos)))))
  (ende-test--with-factory
    (let* ((external (expand-file-name "inbox/requests.org" fixture)) (original ende-factory-store-file))
      (make-directory (file-name-directory external))
      (copy-file source external)
      (ende-factory-register "studio" config (list external))
      (let* ((journal (ende-test--factory-crash-writer external))
             (ende-factory-store-directory (expand-file-name "old-state" dir))
             ;; Also require a literal filename, not a SQLite URI escape.
             (ende-factory-store-file (expand-file-name "copy%2F?#.sqlite3" ende-factory-store-directory))
             (copy-journal (concat ende-factory-store-file "-journal")))
        (with-file-modes #o700 (make-directory ende-factory-store-directory))
        (copy-file original ende-factory-store-file)
        (copy-file journal copy-journal)
        (dolist (lookup (list #'ende-factory-store-tickets
                              (lambda () (ende-factory-store-ticket "id"))
                              (lambda () (ende-factory-store-record "id" "r" "result"))
                              (lambda () (ende-factory-store-artifact "id" "path"))))
          (should-error (funcall lookup) :type 'user-error))
        (with-current-buffer (find-file-noselect external)
          (goto-char (point-max))
          ;; Only the *committed* config location rules out this copy.
          (should (string-search "relocate" (error-message-string (should-error (ende-factory-submit) :type 'user-error))))
          (should-not (org-entry-get nil ende-chat-id-property)))
        (should (equal (ende-test--factory-ledger-bytes) (ende-test--factory-ledger-bytes original)))
        (should (equal (ende-test--factory-ledger-bytes copy-journal) (ende-test--factory-ledger-bytes journal)))))))

(ert-deftest ende-test/factory-storage-copies-only-to-certified-recovery-area ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((second (expand-file-name "different-source" fixture))
           (external (expand-file-name "other.org" second))
           (area (ende-factory-store--recovery-area ende-factory-store-file nil nil)) destinations)
      (make-directory second)
      (copy-file other external)
      (ende-factory-register "second" config (list external))
      (ende-test--factory-crash-writer)
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (let ((temporary-file-directory (file-name-as-directory second)))
          (setq destinations (plist-get (ende-test--factory-measure (lambda () (save-current-buffer (ende-factory-submit))))
                                        :destinations))))
      (should (>= (length destinations) 2))
      (dolist (to destinations) (should (file-in-directory-p to area)) (should-not (file-in-directory-p to second))))))

(ert-deftest ende-test/factory-recovery-uses-its-verified-directory-through-cleanup ()
  (dolist (phase '(allocation copying cleanup))
    (ende-test--with-factory
      (let* ((file ende-factory-store-file) (area (ende-factory-store--recovery-area file nil nil))
             (files (list file (ende-test--factory-crash-writer))) (before (mapcar #'ende-test--factory-ledger-bytes files))
             (sealed (symbol-function 'ende-factory-store--sealed-p)) (dd (symbol-function 'ende-factory-store--dd))
             (attach (symbol-function 'ende-factory-store--attached)) changed)
        (cl-flet ((replace-directory (directory)
                    (setq changed (directory-file-name directory))
                    (rename-file changed (concat changed "-saved"))
                    (with-file-modes #o700 (make-directory changed))
                    (with-temp-file (expand-file-name "untouched" changed) (insert "fixture"))))
          (cl-letf (((symbol-function 'ende-factory-store--sealed-p)
                     (lambda (&rest args) (prog1 (apply sealed args) (when (eq phase 'allocation) (replace-directory area)))))
                    ((symbol-function 'ende-factory-store--dd)
                     (lambda (from &rest args)
                       (prog1 (apply dd from args)
                         (when-let* (((eq phase 'copying)) ((not changed)) (out (cl-find-if (lambda (arg) (string-prefix-p "of=" arg)) args)))
                           (replace-directory (file-name-directory (substring out 3)))))))
                    ((symbol-function 'ende-factory-store--attached)
                     (lambda (path mode fn)
                       (prog1 (funcall attach path mode fn)
                         ;; The scratch reader is already closed.
                         (when (and (eq phase 'cleanup) (not (equal path file)) (equal mode "ro"))
                           (replace-directory (file-name-directory path)))))))
            (should-error (ende-factory-store-approved-p source) :type 'user-error)))
        (should changed) (should (equal '("untouched") (directory-files changed nil directory-files-no-dot-files-regexp)))
        (should (equal before (mapcar #'ende-test--factory-ledger-bytes files)))))))

(ert-deftest ende-test/factory-passive-scratch-is-private-from-creation ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (ende-test--factory-crash-writer)
    (let ((call (symbol-function 'call-process)) modes)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program input output display &rest args)
                   (prog1 (apply call program input output display args)
                     (when-let* ((to (cl-find-if (lambda (arg) (string-prefix-p "of=" arg)) args)) (path (substring to 3)))
                       (should (= #o700 (file-modes (file-name-directory path))))
                       (push (file-modes path) modes))))))
        (with-file-modes #o777 (should (ende-factory-store-approved-p source))))
      (should (equal modes '(#o600 #o600))))))

(ert-deftest ende-test/factory-storage-recovery-excludes-named-org-alias-and-buffer-local-home ()
  (ende-test--with-factory
    (let* ((named (expand-file-name "named-source" fixture))
           (alias (expand-file-name "selected.org" named)) (before (ende-test--factory-ledger-bytes)))
      (make-directory named)
      (let ((ende-factory-store-recovery-directory (expand-file-name "scratch" named)))
        (dolist (target (list source config))
          (make-symbolic-link target alias)
          (should-error (if (equal target source) (ende-factory-register "studio" config (list alias))
                          (ende-factory-register "studio" alias (list source))) :type 'user-error)
          (delete-file alias)
          (should-not (file-exists-p ende-factory-store-recovery-directory))))
      (let ((ende-factory-store-recovery-directory (expand-file-name "scratch" dir)))
        (with-temp-buffer
          (setq-local process-environment (copy-sequence (default-value 'process-environment)))
          (setenv "HOME" dir)
          (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))
        (should-not (file-exists-p ende-factory-store-recovery-directory)))
      (should (equal before (ende-test--factory-ledger-bytes))))))

(defun ende-test--factory-refuses-before-scratch (function)
  "Require FUNCTION to refuse before scratch creation or the first copied byte."
  (let ((temp (symbol-function 'make-temp-file)) (dd (symbol-function 'ende-factory-store--dd)))
    (cl-letf (((symbol-function 'make-temp-file)
               (lambda (prefix &rest args)
                 (when (string-prefix-p "probe-" (file-name-nondirectory prefix)) (ert-fail "Created recovery scratch"))
                 (apply temp prefix args)))
              ((symbol-function 'ende-factory-store--dd)
               (lambda (file &rest args)
                 (when (seq-some (lambda (arg) (string-prefix-p "of=" arg)) args) (ert-fail "Copied recovery bytes"))
                 (apply dd file args))))
      (should-error (funcall function) :type 'user-error))))

(ert-deftest ende-test/factory-passive-org-inspection-does-not-read-setupfiles ()
  (ende-test--with-factory
    (let* ((setup (expand-file-name "options" dir)) (body (concat "#+SETUPFILE: " setup "\n* Request\n"))
           (read-file (symbol-function 'insert-file-contents)) (reads 0))
      (with-temp-file setup (insert "#+FILETAGS: :fixture:\n"))
      (with-temp-file source (insert body))
      (cl-letf (((symbol-function 'insert-file-contents)
                 (lambda (path &rest args)
                   (when (equal path setup) (cl-incf reads))
                   (apply read-file path args))))
        ;; The user's ordinary Org visit still sees the harmless local setup.
        (with-current-buffer (find-file-noselect source)
          (should (member "fixture" org-file-tags)) (should (> reads 0))
          (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "saved") (save-buffer)
          (setq reads 0)
          (ende-factory--validate-owner source "saved"))
        (ende-factory-register "studio" config (list source))
        (ende-test--factory-crash-writer)
        ;; Change the text hash so the passive check inspects the Org scopes.
        (write-region "More body\n" nil source t 'silent)
        (should (ende-factory-store-approved-p source))
        (should (zerop reads))))))

(ert-deftest ende-test/factory-checks-import-storage-before-reading-bytes ()
  (ende-test--with-factory
    (let* ((subdir (expand-file-name "nested" ende-factory-store-directory))
           (private (expand-file-name "ordinary-forms" subdir)) (alias (expand-file-name "alias" dir))
           (reserved (ende-factory-store--seal-file (ende-factory-store--recovery-area ende-factory-store-file nil nil)))
           (read-file (symbol-function 'insert-file-contents-literally)))
      (make-directory subdir) (with-temp-file private (insert "(model \"private\")"))
      (make-symbolic-link private alias)
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (file &rest args)
                   (when (cl-some (lambda (path) (file-equal-p path file)) (list private reserved ende-factory-store-file))
                     (ert-fail "Read private factory storage as config"))
                   (apply read-file file args))))
        (dolist (path (list ende-factory-store-file alias reserved))
          (with-temp-file source (insert (ende-test--chat-config-block `((config ,path))) "* Request\n"))
          (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))
        ;; Registration never approved these new imports; a passive recheck
        ;; compares authored scopes without running the resolver on them.
        (ende-test--factory-crash-writer)
        (cl-letf (((symbol-function 'ende-chat-config--expand-file) (lambda (&rest _) (ert-fail "Resolved a new passive import"))))
          (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets))))))

(ert-deftest ende-test/factory-hot-proof-rechecks-authored-expansions ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (dolist (kind '(root import))
    (ende-test--with-factory
      (let* ((process-environment (copy-sequence (default-value 'process-environment))) (default-directory (file-name-as-directory fixture))
             (h1 (expand-file-name "home1" fixture)) (h2 (expand-file-name "home2" fixture))
             (checkout (expand-file-name "checkout" h2)) (outsider (expand-file-name "role" h2))
             (ende-factory-store-recovery-directory (expand-file-name "scratch" checkout)))
        (make-directory (expand-file-name "checkout" h1) t) (make-directory checkout t)
        (setenv "HOME" h1)
        (with-temp-file (expand-file-name "role" h1) (insert "(agent-config planner)"))
        (with-temp-file outsider (insert (format "(agent-config planner (root %S))" checkout)))
        (with-temp-file config
          (insert (ende-test--chat-config-block (list (if (eq kind 'root) '(agent-config planner (root "~/checkout")) '(config "~/role"))
                                                      '(factory-role schedule planner)))))
        (ende-factory-register "studio" config (list source other))
        (ende-test--factory-crash-writer)
        (setenv "HOME" h2)
        (let ((true (symbol-function 'ende-factory-placement-true)))
          (cl-letf (((symbol-function 'ende-factory-placement-true)
                     (lambda (path) (when (equal path outsider) (ert-fail "Followed an uncertified expansion")) (funcall true path))))
            (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets)))
        (setenv "HOME" h1) (should (ende-factory-store-approved-p source))))))

(ert-deftest ende-test/factory-hot-proof-checks-other-factories-before-scratch ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((tree (expand-file-name "second" fixture)) (alias (expand-file-name "selected" fixture))
           (input (expand-file-name "input.org" tree)) (named (expand-file-name "input.org" alias))
           (root (expand-file-name "root" tree)) (safe (expand-file-name "checkout" tree))
           (import (expand-file-name "roles" tree)) (nested (expand-file-name "delegate" tree))
           (empty (expand-file-name "empty" tree)) (outside (expand-file-name "never-read" fixture))
           (body (concat "* Parent\n** Scoped\n" (ende-test--chat-config-block `((config ,import) (factory-role work runner)))))
           (leaf (format "(agent-config leaf (root %S))" root)))
      (make-directory safe t) (make-symbolic-link tree alias) (make-symbolic-link safe root)
      (with-temp-file input (insert body))
      (with-temp-file empty) (with-temp-file outside (insert "not policy"))
      (with-temp-file nested (insert leaf))
      (with-temp-file import
        (insert (format "(config %S %S)\n(agent-config runner (tools spawn_agent) (spawn-agent-config leaf))" nested empty)))
      ;; Keep BOTH selected spellings of one canonical approved row.
      (ende-factory-register "second" config (list input named))
      (let* ((journal (ende-test--factory-crash-writer)) (files (list ende-factory-store-file journal))
             (before (mapcar #'ende-test--factory-ledger-bytes files)))
        (cl-flet ((refuse () (ende-test--factory-refuses-before-scratch (lambda () (ende-factory-store-approved-p source)))))
          ;; Retarget the selected parent into the destination, leaving the
          ;; final target, canonical registration and witness page unchanged.
          (make-symbolic-link input (expand-file-name "input.org" ende-factory-store-recovery-directory))
          (delete-file alias) (make-symbolic-link ende-factory-store-recovery-directory alias)
          (refuse) (delete-file alias) (make-symbolic-link tree alias)
          (delete-file root) (make-symbolic-link ende-factory-store-recovery-directory root)
          (refuse) (delete-file root) (make-symbolic-link safe root)
          (with-temp-file nested (insert (format "(agent-config leaf (root %S))" ende-factory-store-recovery-directory)))
          (refuse) (with-temp-file nested (insert leaf))
          (with-temp-file input (insert body "*** More\n" (ende-test--chat-config-block `((root ,ende-factory-store-recovery-directory)))))
          (refuse) (with-temp-file input (insert body))
          ;; Even an originally empty nested import has an edge and a digest.
          (with-temp-file empty (insert (format "(config %S)" outside)))
          (let ((read-file (symbol-function 'insert-file-contents-literally)))
            (cl-letf (((symbol-function 'insert-file-contents-literally)
                       (lambda (file &rest args)
                         (when (equal file outside) (ert-fail "Followed a new import"))
                         (apply read-file file args)))) (refuse)))
          (with-temp-file empty)
          (should (equal before (mapcar #'ende-test--factory-ledger-bytes files)))
          ;; Only body/heading metadata changed; no saved resolver or provider
          ;; setup is needed to read the committed registration in a new Emacs.
          (with-temp-file input (insert "Unrelated\n" body "*** New heading\n:PROPERTIES:\n:ENDE_CHAT_ID: id\n:END:\n"))
          (ende-test--factory-fresh fixture ende-factory-store-file `(cl-assert (ende-factory-store-approved-p ,source))))))))

(ert-deftest ende-test/factory-storage-stale-reservation-refuses-before-copy ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((area (ende-factory-store--recovery-area ende-factory-store-file nil nil))
           (journal (ende-test--factory-crash-writer))
           (before (mapcar #'ende-test--factory-ledger-bytes (list ende-factory-store-file journal))))
      ;; Even at the certified pathname, a replacement directory has no proof.
      (rename-file area (concat area "-old"))
      (with-file-modes #o700 (make-directory area))
      (copy-file (ende-factory-store--seal-file (concat area "-old")) (ende-factory-store--seal-file area))
      (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets)
      (should (zerop (plist-get (ende-test--factory-measure
                                 (lambda () (should-error (ende-factory-register "studio" config (list other)) :type 'user-error)))
                                :copies)))
      (should (equal before (mapcar #'ende-test--factory-ledger-bytes (list ende-factory-store-file journal)))))))

(ert-deftest ende-test/factory-storage-in-place-restore-cannot-reuse-recovery-proof ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((original ende-factory-store-file) (journal (concat original "-journal"))
           (identity (file-attribute-file-identifier (file-attributes original)))
           (area (ende-factory-store--recovery-area original nil nil))
           (different-input (expand-file-name "inbox.org" area))
           (second (expand-file-name "second.sqlite3" ende-factory-store-directory)))
      (with-temp-file different-input (insert "* Other\n"))
      (let ((ende-factory-store-file second))
        ;; The other ledger explicitly approves the first ledger's reserved
        ;; area as a SOURCE.  Its own recovery area is a separate directory.
        (ende-factory-register "second" config (list different-input))
        (copy-file (ende-test--factory-crash-writer) journal))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (ende-test--factory-ledger-bytes second) nil original nil 'silent))
      (should (equal identity (file-attribute-file-identifier (file-attributes original))))
      (let ((files (list original journal)) (print-level 1) (print-length 1))
        (let ((before (mapcar #'ende-test--factory-ledger-bytes files)))
          (should (zerop (plist-get (ende-test--factory-measure
                                     (lambda () (should-error (ende-factory-store-tickets) :type 'user-error)))
                                    :copies)))
          (should (equal before (mapcar #'ende-test--factory-ledger-bytes files))))))))

(ert-deftest ende-test/factory-storage-recertifies-all-roots-on-clean-migration ()
  (ende-test--with-factory
    (let* ((old-area (ende-factory-store--recovery-area ende-factory-store-file nil nil))
           (next (expand-file-name "next" fixture)))
      ;; Even a root that does not exist yet excludes a later recovery area.
      (ende-factory-store-register "second" config nil (list other) (list next))
      (let ((ende-factory-store-recovery-directory (expand-file-name "private" next)))
        (ende-factory-register "studio" config (list source))
        (should-not (file-exists-p next))
        (should-not (ende-factory-store--sealed-p ende-factory-store-file old-area))
        (should-error (ende-factory-store-register "second" config nil (list other) (list next)) :type 'user-error)
        (should-not (file-exists-p next))
        (ende-factory-register "second" config (list other))
        (should (ende-factory-store--sealed-p ende-factory-store-file
                                              (ende-factory-store--recovery-area ende-factory-store-file nil nil)))))))

(defconst ende-test--factory-membership-sql
  "SELECT g.active,f.config,f.defaults,i.path FROM factory_generation g,factories f JOIN inputs i ON i.factory=f.name WHERE f.name='studio' ORDER BY i.path")

(defun ende-test--factory-membership ()
  "Return the fixture's committed generation, configuration, defaults and inputs."
  (ende-factory-store--read (lambda (db) (sqlite-select db ende-test--factory-membership-sql))))

(ert-deftest ende-test/factory-registration-refusal-preserves-entire-membership ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((old (ende-test--factory-membership)) (area (ende-factory-store--recovery-area ende-factory-store-file nil nil))
           (seal (ende-factory-store--seal-file area)) (backup (concat seal ".original"))
           (stable (ende-factory-store--record-path ende-factory-store-file 'stable)) (original (ende-factory-store--proof-text stable))
           (publish (symbol-function 'ende-factory-store--publish)) (sync (symbol-function 'ende-factory-store--barrier)))
      (dolist (fault '(symlink hardlink mode publication barrier activation-lock))
        (let (reader reached)
          (pcase fault
            ('symlink (rename-file seal backup) (make-symbolic-link backup seal))
            ('hardlink (add-name-to-file seal backup)) ('mode (set-file-modes seal #o644)))
          (unwind-protect
              (cl-letf (((symbol-function 'ende-factory-store--barrier)
                         (lambda (path)
                           (if (and (eq fault 'barrier) (equal path (ende-factory-store--record-path ende-factory-store-file 'candidate)))
                               (progn (setq reached t) (user-error "Injected candidate directory barrier failure")) (funcall sync path))))
                        ((symbol-function 'ende-factory-store--publish)
                         (lambda (file record)
                           (when (and (eq fault 'publication) (eq (plist-get record :kind) 'candidate))
                             (setq reached t) (user-error "Injected candidate publication failure"))
                           (prog1 (funcall publish file record)
                             (when (and (eq fault 'activation-lock) (eq (plist-get record :kind) 'candidate))
                               ;; PREPARE and publication have finished.  Block
                               ;; the *membership* commit with a real reader.
                               (setq reader (sqlite-open file) reached t)
                               (sqlite-execute reader "BEGIN") (sqlite-select reader "SELECT name FROM factories"))))))
                (should-error (ende-factory-register "studio" config (list other)) :type 'user-error)
                (when (memq fault '(publication barrier activation-lock)) (should reached)))
            (when reader (sqlite-close reader))
            (pcase fault ('symlink (delete-file seal) (rename-file backup seal)) ('hardlink (delete-file backup)) ('mode (set-file-modes seal #o600))))
          (should (equal original (ende-factory-store--proof-text stable)))
          (should (equal old (ende-test--factory-membership)))
          (ende-test--factory-fresh fixture ende-factory-store-file
                                    `(cl-assert (equal ',old (ende-factory-store--read (lambda (db) (sqlite-select db ,ende-test--factory-membership-sql)))))))))))

(ert-deftest ende-test/factory-renews-incomplete-placement-proofs-on-clean-ledger ()
  (ende-test--with-factory
    (let* ((selected (expand-file-name "selected/input.org" fixture)) (file ende-factory-store-file)
           (area (ende-factory-store--recovery-area file nil nil)))
      (make-directory (file-name-directory selected)) (make-symbolic-link other selected)
      (ende-factory-register "second" config (list selected))
      ;; Historical alias certificates kept both paths but resolved just the
      ;; canonical document.  Do not carry their digest forward as authority.
      (let ((db (sqlite-open file)))
        (unwind-protect
            (let* ((hash (caar (sqlite-select db "SELECT digest FROM factory_placement WHERE factory='second'")))
                   (legacy (cddr (ende-factory-store--placement file hash))))
              (setcar (assoc selected (plist-get legacy :documents)) other)
              (sqlite-execute db "UPDATE factory_placement SET digest=? WHERE factory='second'"
                              (list (ende-factory-store--save-placement file legacy))))
          (sqlite-close db)))
      (ende-factory-register "studio" config (list source))
      (should-not (ende-factory-store--sealed-p file area))
      (should (ende-factory-store-approved-p other))
      (ende-factory-register "second" config (list selected))
      (ende-test--factory-crash-writer)
      (should (ende-factory-store-approved-p other)))))

(ert-deftest ende-test/factory-schema-migration-commits-only-with-approval ()
  (dolist (version '(1 2 3))
    (ende-test--with-factory
      (ende-factory-store-accept "retained" source "id" "Earlier" '(:request "* Earlier") '(:factory studio))
      (let ((file ende-factory-store-file) (db (sqlite-open ende-factory-store-file))
            (publish (symbol-function 'ende-factory-store--publish)) emitted)
        (unwind-protect
            (progn
              (dolist (table (append '(factory_ancestors factory_generation factory_prepared)
                                     (when (< version 3) '(factory_placement)) (when (= version 1) '(factory_witness factory_recovery))))
                (sqlite-execute db (format "DROP TABLE %s" table)))
              (sqlite-execute db (format "PRAGMA user_version=%d" version)))
          (sqlite-close db))
        (delete-file (ende-factory-store--record-path file 'stable))
        (cl-flet ((schema () (ende-factory-store--read (lambda (db) (list (sqlite-select db "PRAGMA ledger.user_version")
                                                                         (sqlite-select db "SELECT name,sql FROM ledger.sqlite_master ORDER BY name"))))))
          (let ((old (schema)))
            (cl-letf (((symbol-function 'ende-factory-store--publish)
                       (lambda (ledger record) (funcall publish ledger record)
                         (setq emitted t) (user-error "Interrupted legacy approval"))))
              (should-error (ende-factory-register "studio" config (list other)) :type 'user-error))
            (should emitted) (should (equal old (schema)))
            (should (ende-factory-store-approved-p source))
            (should-not (ende-factory-store--sealed-p file (ende-factory-store--recovery-area file nil nil)))
            (ende-factory-register "studio" config (list other))
            (should (equal '((4)) (car (schema)))))))
      (should-not (ende-factory-store-approved-p source))
      (ende-test--factory-crash-writer)
      (should (equal "* Earlier" (plist-get (ende-factory-store-ticket "retained") :request))))))

(ert-deftest ende-test/factory-register-validates-retired-retained-and-submitted-proofs ()
  (ende-test--with-factory
    (let ((input (expand-file-name "new.org" dir)) (retained (expand-file-name "second.org" dir))
          (prepare (symbol-function 'ende-factory-store--prepare)))
      (with-temp-file input (insert "* New\n")) (with-temp-file retained (insert "* Other factory\n"))
      (ende-factory-register "second" config (list retained))
      (let ((old (ende-test--factory-membership)))
        (dolist (doc (list source retained input))
          (let ((bytes (with-temp-buffer (insert-file-contents doc) (buffer-string))))
            (cl-letf (((symbol-function 'ende-factory-store--prepare)
                       (lambda (db file) (prog1 (funcall prepare db file)
                                           (with-temp-file doc (insert (ende-test--chat-config-block `((root ,ende-factory-store-directory)))))))))
              (should-error (ende-factory-register "studio" config (list input)) :type 'user-error))
            (should (equal old (ende-test--factory-membership)))
            (with-temp-file doc (insert bytes)))))
      (ende-factory-register "studio" config (list input))
      (should (ende-factory-store-approved-p input)))))

(ert-deftest ende-test/factory-registration-rechecks-prepared-predecessor ()
  (ende-test--with-factory
    (let ((prepare (symbol-function 'ende-factory-store--prepare)) (old (ende-test--factory-membership)) winner)
      (cl-letf (((symbol-function 'ende-factory-store--prepare)
                 (lambda (db file)
                   (prog1 (funcall prepare db file)
                     ;; No membership transaction yet.  A second registrar wins.
                     (ende-test--factory-fresh fixture file `(let ((ende-providers ',ende-providers) (ende-custom-providers ',ende-custom-providers))
                                                              (ende-factory-register "studio" ,config '(,other))))
                     (setq winner (ende-test--factory-membership))))))
        (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))
      (should-not (equal old winner)) (should (equal (mapcar #'cadddr winner) (list other)))
      (should (equal winner (ende-test--factory-membership))))))

(ert-deftest ende-test/factory-registration-does-not-recreate-missing-checked-ledger ()
  (ende-test--with-factory
    (let ((check (symbol-function 'ende-factory-store--check-write-view)) (file ende-factory-store-file)
          (bytes (ende-test--factory-ledger-bytes)))
      (cl-letf (((symbol-function 'ende-factory-store--check-write-view)
                 (lambda (&rest args) (prog1 (apply check args) (rename-file file (concat file ".saved"))))))
        (should-error (ende-factory-register "studio" config (list other))))
      (should-not (file-attributes file))
      (should (equal bytes (ende-test--factory-ledger-bytes (concat file ".saved")))))))

(ert-deftest ende-test/factory-registration-reports-approval-after-close-error ()
  (ende-test--with-factory
    (let ((execute (symbol-function 'sqlite-execute)) (close (symbol-function 'sqlite-close)) writer)
      (cl-letf (((symbol-function 'sqlite-execute)
                 (lambda (db sql &optional args)
                   (when (and (string-prefix-p "ATTACH" sql) (string-suffix-p "?mode=rw" (car args))) (setq writer db))
                   (funcall execute db sql args)))
                ((symbol-function 'sqlite-close)
                 (lambda (db) (prog1 (funcall close db) (when (eq db writer) (error "Close fixture"))))))
        (let ((report (ende-factory-register "studio" config (list other))))
          (should (string-search "committed" report)) (should (string-search "Close fixture" report))))
      (should-not (ende-factory-store-approved-p source)) (should (ende-factory-store-approved-p other)))))

(ert-deftest ende-test/factory-replaces-settled-proof-after-cleanup-failure ()
  (ende-test--with-factory
    (let ((candidate (ende-factory-store--record-path ende-factory-store-file 'candidate))
          (del (symbol-function 'delete-file)))
      (cl-letf (((symbol-function 'delete-file)
                 (lambda (file &rest args) (if (equal file candidate) (error "Cleanup fixture") (apply del file args)))))
        (ende-factory-register "studio" config (list other))
        (should (file-exists-p candidate)) (should-not (ende-factory-store-approved-p source))
        (ende-factory-register "studio" config (list source))
        (should-not (ende-factory-store-approved-p other)))
      (ende-test--factory-crash-writer)
      (should (ende-factory-store-approved-p source)))))

(ert-deftest ende-test/factory-registration-postcommit-cleanup-and-preactivation-restore ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let* ((file ende-factory-store-file) (identity (file-attribute-file-identifier (file-attributes file)))
           (old (ende-test--factory-membership)) (del (symbol-function 'delete-file))
           (pending (ende-factory-store--record-path file 'candidate)) (publish (symbol-function 'ende-factory-store--publish))
           staged failed)
      (cl-letf (((symbol-function 'ende-factory-store--publish)
                 (lambda (ledger proof)
                   (prog1 (funcall publish ledger proof)
                     (when (eq 'candidate (plist-get proof :kind)) (setq staged (ende-test--factory-ledger-bytes))))))
                ((symbol-function 'delete-file)
                 (lambda (path &rest args)
                   (if (equal path pending) (progn (setq failed t) (error "Injected obsolete-proof cleanup failure"))
                     (apply del path args)))))
        (ende-factory-register "studio" config (list other)))
      (should (and staged failed (file-exists-p pending)))
      (let ((new (ende-test--factory-membership)))
        (should-not (equal (caar old) (caar new))) (should (equal (mapcar #'cadddr new) (list other)))
        (ende-factory-store-accept "id" other "heading" "Receipt" '(:request "* Receipt") '(:factory studio))
        (should (equal new (ende-test--factory-membership)))
        (ende-test--factory-fresh fixture file `(cl-assert (equal ',new (ende-factory-store--read (lambda (db) (sqlite-select db ,ende-test--factory-membership-sql)))))))
      ;; Same database and inode, SAME prepared nonce.  A stable certificate
      ;; minted from that nonce alone would admit the wrong generation here.
      (let ((coding-system-for-write 'no-conversion)) (write-region staged nil file nil 'silent))
      (should (equal identity (file-attribute-file-identifier (file-attributes file))))
      (ende-test--factory-crash-writer)
      (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets))))

(ert-deftest ende-test/factory-stable-witness-cannot-bypass-pending-placement ()
  (ende-test--with-factory
    (let ((bytes (ende-test--factory-ledger-bytes)) (input (expand-file-name "candidate.org" dir))
          (publish (symbol-function 'ende-factory-store--publish)))
      (with-temp-file input (insert "* Candidate\n"))
      (cl-letf (((symbol-function 'ende-factory-store--publish)
                 (lambda (file proof) (funcall publish file proof) (user-error "Interrupted registration"))))
        (should-error (ende-factory-register "studio" config (list input)) :type 'user-error))
      ;; Restore only after close.  The old stable page still matches, but
      ;; the prepared nonce from the outstanding candidate is absent.
      (let ((coding-system-for-write 'no-conversion)) (write-region bytes nil ende-factory-store-file nil 'silent))
      (ende-test--factory-crash-writer)
      (should (ende-factory-store-approved-p source))
      (with-temp-file input (insert (ende-test--chat-config-block `((root ,ende-factory-store-recovery-directory)))))
      (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets))))

(ert-deftest ende-test/factory-registration-death-around-membership-commit ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (dolist (side '(before after))
    (ende-test--with-factory
      (let* ((file ende-factory-store-file) (old (ende-test--factory-membership))
             (replacement (expand-file-name "replacement.org" dir)) (cfg (expand-file-name "new.org" dir))
             (blank "* Replacement\n"))
        (with-temp-file cfg (insert (ende-test--chat-config-block '((agent-config alternate) (factory-role schedule alternate)))))
        (with-temp-file replacement (insert blank))
        (ende-test--factory-fresh
         fixture file
         `(let ((execute (symbol-function 'sqlite-execute)) (commit (symbol-function 'sqlite-commit))
                (ende-providers ',ende-providers) (ende-custom-providers ',ende-custom-providers) armed)
            (cl-letf (((symbol-function 'sqlite-execute)
                       (lambda (db sql &optional values)
                         (when (string-prefix-p "INSERT INTO factories VALUES" sql) (funcall execute db "PRAGMA ledger.cache_size=1"))
                         (prog1 (funcall execute db sql values)
                           (when (string-prefix-p "UPDATE factory_generation" sql)
                             ;; A real spill may expose provisional rows.  Never
                             ;; use those to choose the destination or approval.
                             (funcall execute db "CREATE TABLE ledger.boundary_fixture(v BLOB)")
                             (funcall execute db "INSERT INTO boundary_fixture VALUES(zeroblob(65536))")
                             (setq armed t)))))
                      ((symbol-function 'sqlite-commit)
                       (lambda (db) (if (not armed) (funcall commit db)
                                      ,@(when (eq side 'after) '((cl-assert (funcall commit db))))
                                      (signal-process (emacs-pid) 9)))))
              (ende-factory-register "studio" ,cfg '(,replacement)))) t)
        (let* ((next (ende-factory-store--record file 'candidate))
               (new (list (list (plist-get next :to) cfg (ende-factory-store--encode (ende-factory--defaults 'studio cfg)) replacement)))
               (expected (if (eq side 'before) old new)))
          (should (equal (caar old) (plist-get next :from))) (should-not (equal (caar old) (caar new)))
          (if (eq side 'after) (ende-test--factory-crash-writer)
            (should (equal (substring (ende-test--factory-ledger-bytes (concat file "-journal")) 0 8)
                           (unibyte-string #xd9 #xd5 #x05 #xf9 #x20 #xa1 #x63 #xd7))))
          (ende-test--factory-fresh fixture file `(cl-assert (equal ',expected (ende-factory-store--read
                                                                               (lambda (db) (sqlite-select db ,ende-test--factory-membership-sql))))))
          (dolist (doc (list source replacement))
            (let ((saved (with-temp-buffer (insert-file-contents doc) (buffer-string))))
              ;; On BOTH sides of COMMIT, both old-only and candidate-only
              ;; policy still exclude the actual scratch area until settled.
              (with-temp-file doc (insert (ende-test--chat-config-block `((root ,ende-factory-store-recovery-directory))) blank))
              (ende-test--factory-refuses-before-scratch #'ende-factory-store-tickets)
              (with-temp-file doc (insert saved))))
          (should (equal expected (ende-test--factory-membership)))
          (ende-factory-register "studio" cfg (list replacement))
          (should (equal (mapcar #'cadddr (ende-test--factory-membership)) (list replacement))))))))

(ert-deftest ende-test/factory-storage-retries-after-live-writer ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (let ((writer (sqlite-open ende-factory-store-file)))
        (unwind-protect
            (progn
              (sqlite-execute writer "BEGIN EXCLUSIVE")
              (sqlite-execute writer "UPDATE factories SET state='busy'")
              (should (string-search "locked" (error-message-string (should-error (ende-factory-submit) :type 'user-error))))
              (should-not (org-entry-get nil ende-chat-id-property))
              (should (equal '(("busy")) (sqlite-select writer "SELECT state FROM factories"))))
          (sqlite-close writer)))
      (let* ((id (save-current-buffer (ende-factory-submit))) (ticket (ende-factory-store-ticket id)))
        (should (equal "stopped" (plist-get (plist-get ticket :settings) :state)))
        (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))))))

(ert-deftest ende-test/factory-list-preserves-another-connections-process-locks ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (ende-factory-store-accept "known" (file-truename source) "id" "Title" '(:request "* Title") '(:factory studio))
    (dolist (writer '(nil t))
      (let ((holder (sqlite-open ende-factory-store-file)))
        (unwind-protect
            (cl-flet ((try-lock (held)
                        (ende-test--factory-fresh
                         fixture ende-factory-store-file
                         `(let ((db (sqlite-open ende-factory-store-file)))
                            (unwind-protect
                                (progn
                                  (sqlite-execute db "PRAGMA busy_timeout=0")
                                  (cl-assert (eq ,held (condition-case nil
                                                          (progn (sqlite-execute db ,(if writer "BEGIN IMMEDIATE" "BEGIN EXCLUSIVE")) nil)
                                                        (sqlite-locked-error t)))))
                              (sqlite-close db))))))
              (sqlite-execute holder (if writer "BEGIN IMMEDIATE" "BEGIN"))
              (sqlite-select holder "SELECT id FROM tickets")
              (when writer (sqlite-execute holder "UPDATE factories SET state='busy'"))
              (try-lock t)
              (should (equal '("known") (mapcar #'car (ende-factory-store-tickets))))
              (try-lock t)
              (sqlite-rollback holder)
              (try-lock nil))
          (sqlite-close holder))))))

(ert-deftest ende-test/factory-storage-hot-reads-and-strangers-do-not-recover-original ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (ende-test--with-factory
    (let ((path (file-truename source)) (stranger (expand-file-name "never-approved.org" dir)))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "known") (save-buffer))
      (ende-factory-store-accept "accepted" path "known" "Request"
                                 '(:request "* Original\n" :records (("r" "result" nil nil "json"))
                                            :artifacts (("archived" "image/png" "bytes"))) '(:factory studio))
      (ende-factory-register "studio" config (list other))
      (with-temp-file stranger (insert "* New request\n"))
      (let* ((files (list ende-factory-store-file (ende-test--factory-crash-writer)))
             (before (mapcar #'ende-test--factory-ledger-bytes files)))
        (should (equal (mapcar #'car (ende-factory-store-tickets)) '("accepted")))
        (save-window-excursion (ende-factory-open-ticket "accepted"))
        (should (equal "json" (ende-factory-store-record "accepted" "r" "result")))
        (should (equal "bytes" (ende-factory-store-artifact "accepted" "archived")))
        (with-current-buffer (find-file-noselect other)
          (goto-char (point-max)) (save-window-excursion (ende-inspect-config-at-point)))
        (cl-letf (((symbol-function 'ende-chat--conversation-document)
                   (lambda (&rest _) (ert-fail "Interpreted a retry or unapproved document")))
                  ((symbol-function 'ende-factory-snapshot) (lambda (&rest _) (ert-fail "Captured an unapproved document"))))
          (with-current-buffer (find-file-noselect source)
            (goto-char (point-max)) (should (equal "accepted" (save-current-buffer (ende-factory-submit)))))
          (with-current-buffer (find-file-noselect stranger)
            (goto-char (point-max)) (should-error (ende-factory-submit) :type 'user-error)
            (should-not (org-entry-get nil ende-chat-id-property))))
        (should-error (ende-factory-store-accept "new" stranger "new" "New" nil '(:factory studio)) :type 'user-error)
        (should (equal before (mapcar #'ende-test--factory-ledger-bytes files)))))))

(ert-deftest ende-test/factory-storage-read-handle-is-read-only-and-intake-cannot-initialize ()
  (ende-test--with-factory
    (should-error (ende-factory-store-approved-p source (lambda () (ert-fail "Called roots as authority"))) :type 'user-error)
    (ende-factory-store--read
     (lambda (db)
       (sqlite-execute db "PRAGMA query_only=OFF")
       (should-error (sqlite-execute db "UPDATE factories SET state='bad'") :type 'sqlite-error)))
    (let ((ende-factory-store-file (expand-file-name "missing/fresh" ende-factory-store-directory)))
      (should-not (ende-factory-store-tickets))
      (should-error (ende-factory-store-accept "no" source "id" "title" nil '(:factory studio)) :type 'user-error)
      (should-not (file-exists-p (file-name-directory ende-factory-store-file))))))

(ert-deftest ende-test/factory-intake-rechecks-concurrent-revocation-in-transaction ()
  (ende-test--with-factory
    (let ((attach (symbol-function 'ende-factory-store--attached)) revoked)
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (cl-letf (((symbol-function 'ende-factory-store--attached)
                   (lambda (file mode fn)
                     (when (equal mode "rw")
                       ;; After the checked view, just before the intake writer.
                       (let ((other-db (sqlite-open file)))
                         (unwind-protect (sqlite-execute other-db "DELETE FROM inputs WHERE path=?" (list (file-truename source)))
                           (sqlite-close other-db)))
                       (setq revoked t))
                     (funcall attach file mode fn))))
          (should-error (ende-factory-submit) :type 'user-error))
        (should revoked)
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (ende-factory-store-tickets))))))

(ert-deftest ende-test/factory-storage-reopens-without-the-source-directory ()
  (ende-test--with-factory
    (let ((id (with-current-buffer (find-file-noselect source)
                (goto-char (point-max))
                (prog1 (save-current-buffer (ende-factory-submit)) (kill-buffer (current-buffer))))))
      (delete-directory dir t)
      (ende-test--factory-fresh
       fixture ende-factory-store-file
       `(let ((default-directory ,(file-name-as-directory dir)))
          (let ((call (symbol-function 'call-process)))
            (cl-letf (((symbol-function 'process-file) (lambda (&rest _) (error "Unexpected VCS process")))
                      ((symbol-function 'call-process)
                       (lambda (program &rest args)
                         (when (member (file-name-nondirectory program) '("git" "hg" "svn")) (error "Unexpected VCS process"))
                         (apply call program args))))
            (ende-factory-open-ticket ,id)
            (cl-assert (string-search "* Request" (buffer-string))))))))))

(ert-deftest ende-test/factory-storage-default-with-documents-directly-in-home ()
  (ende-test--with-project (home)
    (let* ((process-environment (copy-sequence process-environment))
           (user-emacs-directory (expand-file-name ".emacs.d/" home))
           (ende-factory-store-directory nil)
           (ende-factory-store-file (expand-file-name "ende/factories.sqlite3" user-emacs-directory))
           (config (expand-file-name "factory.org" home)))
      (setenv "HOME" home)
      (with-temp-file config
        (insert (ende-test--chat-config-block '((agent-config planner) (factory-role schedule planner)))))
      (ende-factory-register "studio" config (list config))
      (should (= #o600 (file-modes ende-factory-store-file)))
      (with-temp-buffer
        (setq-local ende-factory-store-file (expand-file-name "ledger.sqlite3" home))
        (setq-local ende-factory-store-directory home)
        (should (ende-factory-store-approved-p config))
        (should-not (file-exists-p ende-factory-store-file))))))

(ert-deftest ende-test/factory-reopens-snapshot-after-changing-branches ()
  (ende-test--with-factory
    (let* ((repo (expand-file-name "checkout" dir)) (input (expand-file-name "tasks.org" repo))
           (decoy (expand-file-name "decoy" fixture))
           (request "** Deliver λ\nPreserve the request.  \n*** Child\n\nExact final text.\n")
           (ende-factory-tag-submitted t) head id)
      (make-directory repo)
      (ende-test--factory-git repo "init" "-b" "trunk")
      (with-temp-file input (insert "* Different branch\n"))
      (ende-test--factory-git repo "add" "tasks.org")
      (ende-test--factory-git repo "commit" "-m" "Trunk")
      (ende-test--factory-git repo "switch" "-c" "requests")
      (with-temp-file input
        (insert (ende-test--chat-config-block `((factory studio) (root ,repo) (factory-delivery git)))
                "* Thread\nPrior conversation.\n" request "** Later\nNot yet in scope.\n"))
      (ende-test--factory-git repo "commit" "-am" "Request")
      (setq head (ende-test--factory-git repo "rev-parse" "HEAD"))
      (ende-factory-register "studio" config (list input))
      (make-directory decoy)
      (ende-test--factory-git decoy "init" "-b" "wrong")
      (ende-test--factory-git decoy "commit" "--allow-empty" "-m" "Wrong checkout")
      (let ((process-environment (copy-sequence process-environment)))
        (setenv "GIT_DIR" (expand-file-name ".git" decoy))
        (with-current-buffer (find-file-noselect input)
          (setq-local process-environment (copy-sequence process-environment))
          (ende-test--chat-goto "** Deliver λ")
          (setq id (save-current-buffer (ende-factory-submit)))
          (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))
          (should (member "factory_submitted" (org-get-tags nil t)))
          (kill-buffer (current-buffer))))
      (ende-test--factory-git repo "commit" "-am" "Receipt")
      (ende-test--factory-git repo "switch" "trunk")
      (ende-test--factory-fresh
       dir ende-factory-store-file
       `(progn
          (with-current-buffer (find-file-noselect ,input)
            (cl-assert (equal (buffer-string) "* Different branch\n")))
          (let* ((ticket (ende-factory-store-ticket ,id)) (settings (plist-get ticket :settings))
                 (git (plist-get settings :git)))
            (cl-assert (equal (plist-get ticket :request) ,request))
            (cl-assert (equal (plist-get git :start-commit) ,head))
            (cl-assert (equal (plist-get git :pr-target) "requests")))
          (ende-factory-open-ticket ,id)
          (cl-assert (and buffer-read-only (string-search ,id (buffer-string))
                          (string-search "Prior conversation." (buffer-string))
                          (not (string-search "Not yet in scope." (buffer-string))))))))))

(ert-deftest ende-test/factory-retries-after-accept-before-ack ()
  (ende-test--with-factory
    (let ((id (with-current-buffer (find-file-noselect source)
                (goto-char (point-max))
                (prog1 (catch 'interrupted
                         (cl-letf (((symbol-function 'ende-factory--acknowledge)
                                    (lambda (_heading receipt) (throw 'interrupted receipt))))
                           (ende-factory-submit)))
                  (should (org-entry-get nil ende-chat-id-property))
                  (should-not (org-entry-get nil ende-org-factory-ticket-property))
                  (kill-buffer (current-buffer))))))
      (ende-test--factory-fresh
       dir ende-factory-store-file
       `(with-current-buffer (find-file-noselect ,source)
          (goto-char (point-max))
          ;; No source receipt and no in-process state from the acceptance.
          (let ((saved (buffer-string)))
            (insert "* Unrelated unsaved note\nMy note\n")
            (re-search-backward "^\\* Request$")
            (let ((live (buffer-string)))
              (cl-assert (equal ,id (save-current-buffer (ende-factory-submit))))
              (cl-assert (and (buffer-modified-p) (equal live (buffer-string))))
              (cl-assert (not (org-entry-get nil ende-org-factory-ticket-property)))
              (cl-assert (equal saved (with-temp-buffer (insert-file-contents ,source) (buffer-string))))))
          (save-excursion (org-end-of-meta-data t) (insert "Unsaved revision.\n"))
          ;; An old receipt must not depend on the revised source being valid.
          (org-entry-put nil ende-chat-role-property "unfinished-role")
          (cl-assert (equal ,id (save-current-buffer (ende-factory-submit))))
          (cl-assert (and (buffer-modified-p) (string-search "Unsaved revision." (buffer-string))
                          (not (org-entry-get nil ende-org-factory-ticket-property))))
          (revert-buffer t t)
          (goto-char (point-max))
          (let ((ende-factory-tag-submitted t))
            (cl-assert (equal ,id (save-current-buffer (ende-factory-submit)))))
          (cl-assert (equal ,id (org-entry-get nil ende-org-factory-ticket-property)))
          (cl-assert (member "factory_submitted" (org-get-tags nil t)))
          (let ((ticket (ende-factory-store-ticket ,id)))
            (cl-assert (equal (plist-get ticket :request) "* Request\n"))
            (cl-assert (equal (mapcar #'car (plist-get ticket :events)) '("accepted")))
            (cl-assert (= 1 (length (ende-factory-store-tickets)))))))
      ;; In a new installation even a saved source receipt/tag is inert.
      (let ((empty (expand-file-name "empty.sqlite3" dir)))
        (ende-test--factory-fresh dir empty
                                  `(with-current-buffer (find-file-noselect ,source)
                                     (ende-mode 1) (cl-assert (not (file-exists-p ,empty)))))))))

(defconst ende-test--factory-png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAIAAAADCAIAAAA2iEnWAAAAFElEQVQI12NkYPjPwMDAxMDAgKAAEkIBBbnAb5QAAAAASUVORK5CYII="))

(ert-deftest ende-test/factory-archives-typed-image-results-without-markers ()
  (dolist (raw-only '(nil t))
    (ende-test--with-factory
      (let* ((image (expand-file-name "output/thread/painted.png" dir))
             (result (lambda (name) (ende-tools--json-encode-tool-result
                                     (list :ok t :tool "generate_image" :result (list :ok t :artifacts (vector name))))))
             id)
        (with-current-buffer (find-file-noselect source)
          (erase-buffer)
          (insert "#+ENDE_ARTIFACTS_BASE_PATH: output\n#+ENDE_TOOL_STORE_FILE: tools.sqlite3\n"
                  (ende-test--chat-config-block '((factory studio)))
                  "* Thread\n:PROPERTIES:\n:ENDE_CHAT_ID: thread\n:END:\n")
          (ende-tool-store--initialize-buffer)
          (ende-test--stored-tool-history
           (list (cons '(:id "paint" :name "generate_image" :arguments "{}") (funcall result "painted.png"))
                 (cons '(:id "read" :name "read_file" :arguments "{}") (funcall result "not-generated.png"))))
          (insert "** Submit\nNow.\n")
          (when raw-only
            (ende-test--chat-goto "** Agent: Work")
            (org-entry-put nil ende-chat-visibility-property "hidden"))
          (save-buffer)
          (ende-test--chat-goto (if raw-only "* Thread" "** Submit"))
          (should (string-search "painted.png" (error-message-string (should-error (ende-factory-submit)))))
          (should-not (ende-factory-store-tickets))
          (make-directory (file-name-directory image) t)
          (ende-file-write-new image ende-test--factory-png 'no-conversion)
          (setq id (save-current-buffer (ende-factory-submit)))
          (kill-buffer (current-buffer)))
        (delete-directory dir t)
        (let ((ticket (ende-factory-store-ticket id)))
          (should (equal (plist-get ticket :artifacts) (list (list image "image/png" (length ende-test--factory-png)))))
          (should (equal (ende-factory-store-artifact id image) ende-test--factory-png)))))))

(ert-deftest ende-test/factory-archives-marker-free-images-in-hidden-children ()
  (ende-test--with-factory
    (let* ((image (expand-file-name "diagram.png" (file-truename dir)))
           (request (concat "** Request\nVisible question.\n"
                            "*** Details\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n"
                            "[[file:./diagram.png]] and [[file:diagram.png][same diagram]].\n"
                            "[[file:unrelated.txt]]\n"
                            "#+begin_src org\n[[file:in-code.png]]\n#+end_src\n"
                            "#+begin_example\nfile:./literal.svg\n#+end_example\n"
                            "~[[file:inline.jpg]]~\n"))
           context id)
      (ende-file-write-new image ende-test--factory-png 'no-conversion)
      (with-current-buffer (find-file-noselect source)
        (erase-buffer)
        (insert (ende-test--chat-config-block '((factory studio))) "* Thread\n" request
                "** Later sibling\n[[file:outside.png]]\n")
        (save-buffer)
        (ende-test--chat-goto "** Request")
        (setq context (ende-chat-context-at-point))
        (should-not (string-search "diagram" (prin1-to-string context)))
        (setq id (save-current-buffer (ende-factory-submit)))
        (kill-buffer (current-buffer)))
      (delete-file image)
      (delete-file source)
      (let ((ticket (ende-factory-store-ticket id)))
        (should (equal (plist-get ticket :request) request))
        (should (equal (plist-get ticket :context) context))
        (should (equal (plist-get ticket :artifacts)
                       (list (list image "image/png" (length ende-test--factory-png)))))
        (should (equal (secure-hash 'sha256 (ende-factory-store-artifact id image))
                       (secure-hash 'sha256 ende-test--factory-png)))))))

(ert-deftest ende-test/factory-requires-valid-hidden-image-before-acceptance ()
  (ende-test--with-factory
    (let ((image (expand-file-name "diagram.png" dir)) (ende-factory-tag-submitted t))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (insert "** Details\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n[[file:./diagram.png]]\n")
        (save-buffer)
        (ende-test--chat-goto "* Request")
        (dolist (state '(missing invalid))
          (if (eq state 'missing)
              (should (string-search "diagram.png" (error-message-string (should-error (ende-factory-submit)))))
            (with-temp-file image (insert "Not a PNG"))
            (should-error (ende-factory-submit) :type 'ende-artifact-validation-error))
          (should-not (ende-factory-store-tickets))
          (should-not (org-entry-get nil ende-org-factory-ticket-property))
          (should-not (member "factory_submitted" (org-get-tags nil t))))))))

(ert-deftest ende-test/factory-raw-image-links-do-not-authorize-new-targets ()
  (ende-test--with-project (dir)
    (with-temp-buffer
      (let* ((buffer-file-name (expand-file-name "inbox.org" dir))
             (image (expand-file-name "diagram.png" dir))
             (images (make-hash-table :test #'equal)) touches)
        (ende-file-write-new image ende-test--factory-png 'no-conversion)
        (make-symbolic-link image (expand-file-name "alias.png" dir))
        (make-symbolic-link dir (expand-file-name "alias-dir" dir))
        (with-temp-file (expand-file-name "notes.txt" dir) (insert "Not an image."))
        (let ((file-name-handler-alist
               (cons (cons "\\`/test-remote:"
                           (lambda (op &rest _)
                             (if (eq op 'file-remote-p) "/test-remote:"
                               (push op touches) (error "Unexpected remote operation: %s" op))))
                     file-name-handler-alist)))
          (cl-letf (((symbol-function 'ende-artifact--read-bytes)
                     (lambda (path) (push path touches) (error "Unexpected read: %s" path))))
            (dolist (path '("alias.png" "alias-dir/diagram.png" "/test-remote:/diagram.png"))
              (should-error (ende-factory-snapshot--request-images (format "[[file:%s]]" path) images)))
            (ende-factory-snapshot--request-images "[[file:notes.txt]] [[file:/test-remote:/note.org]]" images)))
        (should-not touches)
        (should (zerop (hash-table-count images)))
        ;; The explicit marker still authorizes its image.  Its earlier
        ;; ordinary alias must neither veto that capture nor add another copy.
        (ende-factory-snapshot--request-images
         "[[file:alias-dir/diagram.png]]\n#+ENDE_ARTIFACT: alias.png\nfile:./alias.png\n" images)
        (should (equal (hash-table-values images)
                       (list (list (file-truename image) "image/png" ende-test--factory-png))))))))

(ert-deftest ende-test/factory-keeps-exact-records-and-artifacts-without-their-sources ()
  (ende-test--with-factory
    (let* ((history (expand-file-name "history.sqlite3" dir))
           (image (expand-file-name "prior.png" dir)) (hidden (expand-file-name "hidden.png" dir))
           (bytes ende-test--factory-png)
           (args "{ \"path\" : \"exact.el\" }") (result "Original λ result.\n")
           execution request-json result-json id)
      (ende-file-write-new image bytes 'no-conversion)
      (with-current-buffer (find-file-noselect source)
        (erase-buffer)
        (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n" (ende-test--chat-config-block '((factory studio)))
                "* Thread\n#+ENDE_ARTIFACT: prior.png\nfile:./prior.png\n\n** Question\nInspect.\n")
        (ende-tool-store--initialize-buffer)
        (setq execution (plist-get (car (ende-test--stored-tool-history
                                         (list (cons (list :id "original-call" :name "read_file" :arguments args) result))))
                                   :execution-id)
              request-json (ende-tool-store-get execution 'request)
              result-json (ende-tool-store-get execution 'result))
        (ende-tool-store-create-execution "unrelated" "read_file" "{}")
        (insert "** Submit\nCurrent request.\n*** Hidden\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n"
                "#+ENDE_ARTIFACT: hidden.png\nfile:./hidden.png\n"
                "** Later\n#+ENDE_ARTIFACT: irrelevant.png\nfile:./absent.png\n")
        (save-buffer)
        (kill-buffer (current-buffer)))
      (with-current-buffer (find-file-noselect source)
        (ende-test--chat-goto "** Submit")
        ;; Even hidden artifacts owned by the request must exist to acknowledge it.
        (should-error (ende-factory-submit))
        (should-not (ende-factory-store-tickets))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (ende-file-write-new hidden bytes 'no-conversion)
        (setq id (save-current-buffer (ende-factory-submit)))
        (kill-buffer (current-buffer)))
      (mapc #'delete-file (list image hidden source history config))
      (ende-test--factory-fresh
       dir ende-factory-store-file
       `(let* ((ticket (ende-factory-store-ticket ,id)) (messages (plist-get ticket :context))
               (call (cl-find-if (lambda (msg) (plist-get msg :tool-calls)) messages))
               (tool (cl-find "tool" messages :test #'equal :key #'ende-content-role)))
          (cl-assert (equal ,args (plist-get (car (plist-get call :tool-calls)) :arguments)))
          (cl-assert (equal ,result (plist-get tool :content)))
          (cl-assert (= 2 (length (plist-get ticket :records))))
          (cl-assert (equal ,request-json (ende-factory-store-record ,id ,execution "request")))
          (cl-assert (equal ,result-json (ende-factory-store-record ,id ,execution "result")))
          (cl-assert (= 2 (length (plist-get ticket :artifacts))))
          (dolist (path '(,image ,hidden))
            (cl-assert (equal ,(secure-hash 'sha256 bytes) (secure-hash 'sha256 (ende-factory-store-artifact ,id path)))))
          (ende-factory-open-ticket ,id)
          (cl-assert (string-search "Archived artifacts:" (buffer-string)))
          (search-forward "Archived records:") (forward-line 1)
          (button-activate (point))
          (cl-assert (member (buffer-string) '(,request-json ,result-json))))))))

(ert-deftest ende-test/factory-acceptance-is-atomic-and-excludes-runtime-profiles ()
  (ende-test--with-factory
    (let ((resolve (symbol-function 'ende-provider-config-resolve))
          (secret "SECRET-FACTORY-FIXTURE")
          (execute (symbol-function 'sqlite-execute)))
      (cl-letf (((symbol-function 'ende-provider-config-resolve)
                 (lambda (&rest args) (append (apply resolve args)
                                              (list :api-key secret :process-buffer (current-buffer)))))
                ((symbol-function 'ende-credentials-capture)
                 (lambda (&rest _) (error "Unexpected credential capture"))))
        (ende-factory-register "studio" config (list source))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max))
          (cl-letf (((symbol-function 'sqlite-execute)
                     (lambda (db sql &optional values)
                       (when (string-prefix-p "INSERT INTO events" sql) (error "Interrupted transaction"))
                       (funcall execute db sql values))))
            (should-error (ende-factory-submit)))
          (should-not (ende-factory-store-tickets))
          (should-not (org-entry-get nil ende-org-factory-ticket-property))
          (let ((id (save-current-buffer (ende-factory-submit))))
            (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))))
        (let ((bytes (ende-test--factory-ledger-bytes)))
          (should-not (string-search secret bytes))
          (should-not (string-search ":process-buffer" bytes)))))))

(provide 'ende-factory-test)
;;; ende-factory-test.el ends here
