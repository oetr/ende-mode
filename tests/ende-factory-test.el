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
(require 'ende-lock-test-helpers)
(require 'ende-factory)

(defconst ende-test--factory-png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAIAAAADCAIAAAA2iEnWAAAAFElEQVQI12NkYPjPwMDAxMDAgKAAEkIBBbnAb5QAAAAASUVORK5CYII="))

(defmacro ende-test--with-factory (&rest body)
  "Run BODY with a temporary ledger and a registered rootless inbox."
  (declare (indent 0) (debug body))
  `(ende-test--with-project (fixture)
     (let* ((dir (expand-file-name "source" fixture))
            (user-emacs-directory (expand-file-name "emacs/" fixture))
            (ende-factory-store-directory (expand-file-name "private" fixture))
            (ende-factory-store-file (expand-file-name "ledger.sqlite3" ende-factory-store-directory))
            (config (expand-file-name "factory.org" dir)) (source (expand-file-name "requests.org" dir))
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
                    (factory-role schedule planner) (factory-role work worker) (factory-role review critic)))))
       (dolist (file (list source other))
         (with-temp-file file (insert (ende-test--chat-config-block '((factory studio))) "* Request\n")))
       (ende-factory-register "studio" config (list source other))
       ,@body)))

(defun ende-test--factory-fresh (dir ledger form)
  "Exercise FORM in a fresh batch Emacs with private DIR and LEDGER."
  (let ((lisp (file-name-directory (locate-library "ende.el"))))
    (with-temp-buffer
      (let ((status (call-process
                     (expand-file-name invocation-name invocation-directory) nil '(t t) nil
                     "-Q" "--batch" "-L" lisp "--eval"
                     (prin1-to-string `(setq user-emacs-directory ,(file-name-as-directory dir)
                                             load-prefer-newer t auth-sources nil))
                     "-l" "ende" "--eval"
                     (prin1-to-string `(let ((ende-factory-store-file ,ledger)
                                             (ende-factory-store-directory ,ende-factory-store-directory))
                                         (cl-letf (((symbol-function 'ende-enqueue) (lambda (&rest _) (error "Unexpected job"))))
                                           ,form))))))
        (unless (equal status 0) (ert-fail (buffer-string)))))))

(defun ende-test--factory-crash-writer ()
  "Spill an uncommitted transaction and kill its writer without closing it."
  (let ((status
         (call-process
          (expand-file-name invocation-name invocation-directory) nil nil nil "-Q" "--batch" "--eval"
          (prin1-to-string
           `(let ((db (sqlite-open ,ende-factory-store-file)))
              (sqlite-execute db "PRAGMA cache_size=1") (sqlite-execute db "BEGIN IMMEDIATE")
              (sqlite-execute db "UPDATE factories SET state='uncommitted'")
              (sqlite-execute db "UPDATE tickets SET request='uncommitted'")
              (sqlite-execute db "CREATE TABLE dirty_pages (v BLOB)")
              (sqlite-execute db "INSERT INTO dirty_pages VALUES(zeroblob(65536))")
              (signal-process (emacs-pid) 9))))))
    (should (stringp status))
    (should (> (file-attribute-size (file-attributes (concat ende-factory-store-file "-journal"))) 512))))

(defun ende-test--factory-expect-blocked-commit (function)
  "Call FUNCTION with a second ledger connection blocking its commit."
  (let ((reader (sqlite-open ende-factory-store-file)))
    (unwind-protect
        (progn
          (sqlite-execute reader "BEGIN") (sqlite-select reader "SELECT count(*) FROM sqlite_master")
          (should (string-match-p "commit.*retry" (error-message-string (should-error (funcall function) :type 'user-error)))))
      (sqlite-close reader))))

(ert-deftest ende-test/factory-storage-opens-only-existing-user-wide-ledger ()
  (ende-test--with-factory
    (should (= #o600 (file-modes ende-factory-store-file)))
    (should (= #o700 (file-modes ende-factory-store-directory)))
    (with-current-buffer (find-file-noselect source)
      (setq-local ende-factory-store-directory dir)
      (setq-local ende-factory-store-file (expand-file-name "malicious" dir))
      (goto-char (point-max)) (should (save-current-buffer (ende-factory-submit)))
      (should-not (file-exists-p ende-factory-store-file)))
    (let ((ende-factory-store-file (expand-file-name "missing/fresh" ende-factory-store-directory)))
      (should-not (ende-factory-store-tickets)) (should-error (ende-factory-open-ticket "missing"))
      (with-current-buffer (find-file-noselect other)
        (goto-char (point-max)) (should-error (ende-factory-submit)))
      (should-not (file-exists-p (file-name-directory ende-factory-store-file))))))

(ert-deftest ende-test/factory-storage-default-with-documents-directly-in-home ()
  (ende-test--with-project (home)
    (let* ((process-environment (copy-sequence process-environment))
           (user-emacs-directory (expand-file-name ".emacs.d/" home)) (ende-factory-store-directory nil)
           (ende-factory-store-file (expand-file-name "ende/factories.sqlite3" user-emacs-directory))
           (config (expand-file-name "factory.org" home)))
      (setenv "HOME" home)
      (with-temp-file config (insert (ende-test--chat-config-block '((agent-config planner) (factory-role schedule planner)))))
      (ende-factory-register "studio" config (list config))
      (should (= #o600 (file-modes ende-factory-store-file)))
      (should (equal config (plist-get (cdr (assoc "studio" (ende-factory-store-registrations config))) :config))))))

(ert-deftest ende-test/factory-passive-org-inspection-does-not-read-setupfiles ()
  (ende-test--with-factory
    (let ((setup (expand-file-name "options" dir)) (read-file (symbol-function 'insert-file-contents)))
      (with-temp-file setup (insert "#+FILETAGS: :fixture:\n"))
      (with-temp-file source (insert "#+SETUPFILE: " setup "\n" (ende-test--chat-config-block '((factory studio))) "* Request\n"))
      (with-current-buffer (find-file-noselect source)
        (should (member "fixture" org-file-tags)) (goto-char (point-max))
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (path &rest args) (when (equal path setup) (ert-fail "Factory followed a SETUPFILE"))
                     (apply read-file path args))))
          (ende-factory-register "studio" config (list source)) (should (save-current-buffer (ende-factory-submit))))))))

(ert-deftest ende-test/factory-refuses-incompatible-ledger-without-changing-it ()
  (ende-test--with-factory
    (let ((db (sqlite-open ende-factory-store-file)))
      (unwind-protect
          (progn (sqlite-execute db "CREATE TABLE precious (item)")
                 (sqlite-execute db "INSERT INTO precious VALUES('preserve me')") (sqlite-execute db "PRAGMA user_version=4"))
        (sqlite-close db)))
    (should-error (ende-factory-store-tickets) :type 'user-error)
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (save-window-excursion
        (ende-inspect-config-at-point)
        (goto-char (point-min)) (search-forward "Ordinary chat:")
        (should (memq 'about_thinking (plist-get (read (current-buffer)) :active-tools)))
        (search-forward "Factory submission:") (should (search-forward "Unsupported factory ledger" nil t))))
    (should (string-match-p "Unsupported factory ledger" (error-message-string (should-error (ende-factory-register "new" config (list other))))))
    (let ((db (sqlite-open ende-factory-store-file)))
      (unwind-protect (should (equal '(("preserve me")) (sqlite-select db "SELECT item FROM precious"))) (sqlite-close db)))))

(ert-deftest ende-test/factory-refuses-unsafe-directory-ledger-and-sidecars-before-open ()
  (skip-unless (not (memq system-type '(ms-dos windows-nt))))
  (ende-test--with-factory
    (let ((original ende-factory-store-file) (state ende-factory-store-directory)
          (journal (concat ende-factory-store-file "-journal")))
      (cl-letf (((symbol-function 'sqlite-open) (lambda (&rest _) (ert-fail "Opened unsafe storage"))))
        (set-file-modes state #o755) (should-error (ende-factory-store-tickets)) (should (= #o755 (file-modes state)))
        (set-file-modes state #o700)
        (dolist (file (list original journal))
          (unless (file-exists-p file) (with-temp-file file))
          (set-file-modes file #o644) (should-error (ende-factory-store-tickets)) (should (= #o644 (file-modes file)))
          (set-file-modes file #o600)
          (let ((attributes (symbol-function 'file-attributes)))
            (cl-letf (((symbol-function 'file-attributes)
                       (lambda (path &optional format)
                         (let ((attrs (funcall attributes path format)))
                           (when (and (equal path file) (eq format 'integer)) (setf (nth 2 attrs) (1+ (user-uid)))) attrs))))
              (should-error (ende-factory-store-tickets)))))
        (delete-file journal) (make-symbolic-link original journal) (should-error (ende-factory-store-tickets))
        (delete-file journal) (add-name-to-file original journal) (should-error (ende-factory-store-tickets)) (delete-file journal)
        (let ((alias (expand-file-name "nested" state)))
          (make-symbolic-link dir alias)
          (let ((ende-factory-store-file (expand-file-name "ledger.sqlite3" alias))) (should-error (ende-factory-store-tickets))))))))

(ert-deftest ende-test/factory-storage-excludes-sources-imports-and-reachable-roots ()
  (ende-test--with-factory
    (let ((checkout (expand-file-name "checkout" fixture)) (import (expand-file-name "roles.ende" dir)))
      (make-directory checkout)
      (with-temp-file import
        (insert (ende-test--chat-config-block
                 `((agent-config leaf (root ,checkout)) (agent-config idle)
                   (agent-config runner (tools spawn_agent) (spawn-agent-config idle leaf))))))
      (dolist (forms `(((root ,checkout)) ((config ,import) (factory-role work runner))
                       ((config ,import) (tools spawn_agent) (spawn-agent-config runner))))
        (with-temp-file source
          (insert (ende-test--chat-config-block '((factory studio))) "* Parent\n** Conflicting scope\n" (ende-test--chat-config-block forms)))
        (dolist (parent (list dir checkout))
          (let* ((ende-factory-store-directory (expand-file-name "private" parent))
                 (ende-factory-store-file (expand-file-name "ledger" ende-factory-store-directory)))
            (cl-letf (((symbol-function 'sqlite-open) (lambda (&rest _) (ert-fail "Opened a misplaced ledger"))))
              (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))
            (should-not (file-exists-p ende-factory-store-directory)))))
      (let ((alias (expand-file-name "alias" dir)) (read-file (symbol-function 'insert-file-contents-literally)))
        (make-symbolic-link ende-factory-store-file alias)
        (with-temp-file source (insert (ende-test--chat-config-block `((config ,alias)))))
        (cl-letf (((symbol-function 'insert-file-contents-literally)
                   (lambda (path &rest args)
                     (when (file-equal-p path ende-factory-store-file) (ert-fail "Read the ledger as configuration"))
                     (apply read-file path args))))
          (should-error (ende-factory-register "studio" config (list source)) :type 'user-error))))))

(ert-deftest ende-test/factory-storage-excludes-only-active-file-grants ()
  (ende-test--with-factory
    (let ((role `((root ,dir) (tools read_file) (set-tool-resources read_file :resources independent))))
      (dolist (file (ende-file-sqlite-files ende-factory-store-file))
        (let ((relative (file-relative-name file fixture)))
          (dolist (declarations (list role
                                      `((agent-config worker ,@role) (factory-role work worker))
                                      `((agent-config worker (tools spawn_agent) (spawn-agent-config leaf))
                                        (agent-config leaf ,@role) (factory-role work worker))))
            (with-temp-file source
              (insert (ende-test--chat-config-block `((resource independent :root ,fixture (include ,relative)) ,@declarations))))
            (cl-letf (((symbol-function 'sqlite-open) (lambda (&rest _) (ert-fail "Opened tool-accessible ledger"))))
              (should (string-search file (error-message-string (should-error (ende-factory-register "studio" config (list source))))))))))
      (with-temp-file source
        (insert (ende-test--chat-config-block
                 `((resource independent :root ,fixture (include "private/*"))
                   (agent-config unbound ,@role)
                   (resource safe :root ,fixture (include "private/*") (exclude "private/ledger.sqlite3*"))
                   (root ,dir) (tools read_file) (set-tool-resources read_file :resources safe)))))
      (ende-factory-register "studio" config (list source)))))

(ert-deftest ende-test/factory-storage-grants-do-not-depend-on-registration-buffer ()
  (ende-test--with-factory
    (cl-flet ((refuse (suffix &rest rules)
                (with-temp-file source
                  (insert (ende-test--chat-config-block
                           `((resource state :root ,ende-factory-store-directory ,@rules)
                             (root ,dir) (tools read_file) (set-tool-resources read_file :resources state)))))
                (let ((err (should-error (ende-factory-register "studio" config (list source)) :type 'user-error)))
                  (should (string-search (concat ende-factory-store-file suffix " is accessible to read_file")
                                         (error-message-string err))))))
      (with-temp-buffer
        (cl-letf (((symbol-function 'sqlite-open) (lambda (&rest _) (ert-fail "Opened tool-accessible ledger"))))
          (setq-local ende-project-excluded-path-patterns '("ledger"))
          (refuse "" '(include "ledger.sqlite3"))
          (setq-local ende-project-excluded-path-patterns nil)
          (setq-local case-fold-search nil)
          (refuse "-wal" '(include "LEDGER.sqlite3-wal"))
          (setq-local case-fold-search t)
          (refuse "-shm" '(include "ledger.sqlite3-shm") '(exclude "LEDGER.sqlite3-shm")))))))

(ert-deftest ende-test/factory-publishes-only-a-committed-first-registration ()
  (ende-test--with-factory
    (let ((ende-factory-store-file (expand-file-name "fresh" ende-factory-store-directory))
          (link (symbol-function 'add-name-to-file)))
      (cl-letf (((symbol-function 'sqlite-commit)
                 (lambda (_) (should-not (file-exists-p ende-factory-store-file)) nil)))
        (should-error (ende-factory-register "loser" config (list source)) :type 'user-error))
      (should-not (file-exists-p ende-factory-store-file))
      (cl-letf (((symbol-function 'add-name-to-file)
                 (lambda (stage target &rest args)
                   (cl-letf (((symbol-function 'add-name-to-file) link))
                     (ende-factory-register "winner" config (list other)))
                   (apply link stage target args))))
        (should-error (ende-factory-register "loser" config (list source)) :type 'file-already-exists))
      (should-not (ende-factory-store-registrations source))
      (should (assoc "winner" (ende-factory-store-registrations other))))))

(ert-deftest ende-test/factory-relocated-ledger-is-for-reopening-only ()
  (ende-test--with-factory
    (let ((id (with-current-buffer (find-file-noselect source)
                (goto-char (point-max)) (save-current-buffer (ende-factory-submit))))
          (moved (expand-file-name "moved" ende-factory-store-directory)))
      (rename-file ende-factory-store-file moved)
      (let ((ende-factory-store-file moved))
        (should (equal "* Request\n" (plist-get (ende-factory-store-ticket id) :request)))
        (delete-file source)
        (should (string-search "ledger moved" (error-message-string (should-error (ende-factory-register "new" config (list other))))))
        (with-current-buffer (find-file-noselect other)
          (goto-char (point-max)) (should-error (ende-factory-submit) :type 'user-error))
        (should (equal (mapcar #'car (ende-factory-store-tickets)) (list id)))))))

(ert-deftest ende-test/factory-attachment-buttons-refuse-a-replaced-ledger ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max)) (insert "#+ENDE_ARTIFACT: sample.png\nfile:./sample.png\n") (save-buffer)
      (ende-file-write-new (expand-file-name "sample.png" dir) ende-test--factory-png 'no-conversion)
      (save-window-excursion
        (ende-factory-submit) (search-forward "Archived artifacts:") (forward-line 1)
        (let ((copy (concat ende-factory-store-file ".copy")))
          (copy-file ende-factory-store-file copy) (rename-file copy ende-factory-store-file t))
        (should (string-search "ledger changed" (error-message-string (should-error (button-activate (point))))))))))

(ert-deftest ende-test/factory-reopens-after-killed-writer-without-any-sources ()
  (skip-unless (not (memq system-type '(ms-dos windows-nt))))
  (ende-test--with-factory
    (let ((id (with-current-buffer (find-file-noselect source)
                (goto-char (point-max)) (save-current-buffer (ende-factory-submit)))))
      (ende-test--factory-crash-writer)
      (delete-directory dir t)
      (ende-test--factory-fresh
       fixture ende-factory-store-file
       `(let ((default-directory ,(file-name-as-directory dir)))
          (cl-letf (((symbol-function 'ende-chat-config-resolve-environment) (lambda (&rest _) (error "Unexpected policy read"))))
            (ende-factory-open-ticket ,id)
            (cl-assert (string-search "* Request" (buffer-string)))
            (let ((ticket (ende-factory-store-ticket ,id)))
              (cl-assert (equal "* Request\n" (plist-get ticket :request)))
              (cl-assert (equal '("accepted") (mapcar #'car (plist-get ticket :events))))))))
      (should-not (file-exists-p (concat ende-factory-store-file "-journal"))))))

(ert-deftest ende-test/factory-registration-replaces-retired-inputs-without-reading-them ()
  (ende-test--with-factory
    (let ((cfg (expand-file-name "replacement.org" dir)) (old (ende-factory-store-registrations source)))
      (rename-file config cfg) (delete-file source)
      (ende-test--factory-expect-blocked-commit (lambda () (ende-factory-register "studio" cfg (list other))))
      (should (equal old (ende-factory-store-registrations source)))
      (ende-factory-register "studio" cfg (list other))
      (should (equal cfg (plist-get (cdr (assoc "studio" (ende-factory-store-registrations other))) :config)))
      (should-not (ende-factory-store-registrations source)))))

(ert-deftest ende-test/factory-submit-requires-confirmed-commit ()
  (ende-test--with-factory
    (let ((ende-factory-tag-submitted t))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (cl-letf (((symbol-function 'ende-factory--show-ticket) (lambda (&rest _) (ert-fail "Displayed an uncommitted receipt"))))
          (ende-test--factory-expect-blocked-commit #'ende-factory-submit))
        (should-not (ende-factory-store-tickets))
        (revert-buffer t t) (goto-char (point-max))
        (should (org-entry-get nil ende-org-factory-id-property))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (member "factory_submitted" (org-get-tags nil t)))
        (let ((id (save-current-buffer (ende-factory-submit))))
          (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))
          (should (member "factory_submitted" (org-get-tags nil t)))
          (should (equal id (save-current-buffer (ende-factory-submit))))
          (should (equal (mapcar #'car (ende-factory-store-tickets)) (list id)))
          (should (equal (mapcar #'car (plist-get (ende-factory-store-ticket id) :events)) '("accepted"))))))))

(ert-deftest ende-test/factory-failed-commit-retry-preserves-exact-authored-subtree ()
  (ende-test--with-factory
    (dolist (request (list "* Heading only" "* Whitespace   \n \t\nλ  \n\n** Child\nlast line  "
                           "* Empty authored drawer\n:PROPERTIES:\n:END:\n\nBody\n\n"
                           "* Planning\nSCHEDULED: <2026-04-17 Fri>\n:PROPERTIES:\n:OWNER:  keep me\n:END:\n\nText  "
                           (format "* Authored ID\n:PROPERTIES:\n:ENDE_FACTORY_ID: %s\n:END:\n" (org-id-uuid))))
      (with-temp-file source (insert (ende-test--chat-config-block '((factory studio))) request))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-min)) (re-search-forward "^\\* ")
        (ende-test--factory-expect-blocked-commit #'ende-factory-submit)
        (kill-buffer (current-buffer)))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-min)) (re-search-forward "^\\* ")
        (let ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
          (should (equal request (plist-get ticket :request))))
        (kill-buffer (current-buffer))))))

(ert-deftest ende-test/factory-stale-saved-text-blocks-uuid-even-with-matching-modtime ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (let ((capture (symbol-function 'ende-factory-snapshot)) (time (visited-file-modtime))
            (replacement (string-replace "* Request" "* REQUEST" (buffer-string))))
        (cl-letf (((symbol-function 'ende-factory-snapshot)
                   (lambda (&rest args)
                     (prog1 (apply capture args)
                       (with-temp-file source (insert replacement)) (set-file-times source time)))))
          (should (string-search "changed on disk" (error-message-string (should-error (ende-factory-submit))))))
        (should-not (org-entry-get nil ende-org-factory-id-property)) (should-not (ende-factory-store-tickets))
        (should (equal replacement (with-temp-buffer (insert-file-contents source) (buffer-string))))))))

(ert-deftest ende-test/factory-conflicting-properties-do-not-reopen-a-preaccepted-ticket ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max)) (save-current-buffer (ende-factory-submit))
      (org-entry-put nil ende-org-factory-ticket-property (org-id-uuid))
      (cl-letf (((symbol-function 'ende-factory--show-ticket) (lambda (_) (ert-fail "Displayed a conflicting receipt"))))
        (should (string-search "disagree" (error-message-string (should-error (ende-factory-submit)))))
        (should (buffer-modified-p)) (save-buffer)
        (should (string-search "disagree" (error-message-string (should-error (ende-factory-submit)))))))))

(ert-deftest ende-test/factory-two-processes-race-to-assign-the-first-id ()
  (ende-test--with-factory
    (let* ((lisp (file-name-directory (locate-library "ende.el")))
           (form `(progn
                    (add-to-list 'load-path ,lisp)
                    (setq user-emacs-directory ,user-emacs-directory auth-sources nil load-prefer-newer t)
                    (require 'ende-factory)
                    (setq ende-factory-store-file ,ende-factory-store-file ende-factory-store-directory ,ende-factory-store-directory)
                    (with-current-buffer (find-file-noselect ,source)
                      (goto-char (point-max)) (cl-assert (not (ende-factory-source-id)))
                      (let ((establish (symbol-function 'ende-factory-source-establish)))
                        (cl-letf (((symbol-function 'ende-factory-source-establish)
                                   (lambda (&rest args) (princ "ready-to-assign\n") (read) (apply establish args))))
                          (condition-case err (princ (format "accepted: %s\n" (ende-factory-submit)))
                            (user-error (princ (format "stopped: %s\n" (error-message-string err))))))))
                    (princ "submission-finished\n")))
           processes)
      (unwind-protect
          (progn
            (dotimes (_ 2) (push (ende-lock-test--start form) processes))
            (dolist (process processes) (ende-lock-test--await process "ready-to-assign"))
            (dolist (process processes) (process-send-string process "t\n"))
            (dolist (process processes) (ende-lock-test--await process "submission-finished"))
            (let* ((tickets (ende-factory-store-tickets)) (id (caar tickets)) accepted)
              (should (= 1 (length tickets)))
              (dolist (process processes)
                (let ((output (with-current-buffer (process-buffer process) (buffer-string))))
                  (if (string-search (concat "accepted: " id) output) (setq accepted t)
                    (should (string-match-p "stopped: Factory \\(input changed on disk\\|source metadata is busy\\)" output)))))
              (should accepted)
              (with-current-buffer (find-file-noselect source)
                (goto-char (point-max)) (should (equal id (ende-factory-source-id)))
                (should (equal id (org-entry-get nil ende-org-factory-ticket-property))))
              (should (equal '("accepted") (mapcar #'car (plist-get (ende-factory-store-ticket id) :events))))))
        (mapc #'ende-lock-test--stop processes)))))

(ert-deftest ende-test/factory-intake-rechecks-concurrent-revocation ()
  (ende-test--with-factory
    (let ((capture (symbol-function 'ende-factory-snapshot)))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (cl-letf (((symbol-function 'ende-factory-snapshot)
                   (lambda (&rest args) (ende-factory-register "studio" config (list other)) (apply capture args))))
          (should-error (ende-factory-submit) :type 'user-error))
        (should-not (org-entry-get nil ende-org-factory-ticket-property)) (should-not (ende-factory-store-tickets))))))

(ert-deftest ende-test/factory-checks-that-first-time-id-was-saved ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (let ((write-contents-functions (list #'always))) (should-error (ende-factory-submit) :type 'user-error))
      (should-not (ende-factory-store-tickets))
      (revert-buffer t t) (should-not (org-entry-get nil ende-org-factory-id-property)))))

(ert-deftest ende-test/factory-retries-after-accept-before-ack ()
  (ende-test--with-factory
    (let (id subtree context)
      (with-current-buffer (find-file-noselect source)
        (ende-test--chat-goto "* Request") (setq context (ende-chat-context-at-point))
        (setq id (catch 'interrupted
                   (cl-letf (((symbol-function 'ende-factory-source-acknowledge) (lambda (receipt) (throw 'interrupted receipt))))
                     (ende-factory-submit))))
        (should (equal id (org-entry-get nil ende-org-factory-id-property)))
        (should-not (org-entry-get nil ende-org-factory-ticket-property)) (should-not (org-entry-get nil ende-chat-id-property))
        (setq subtree (buffer-substring-no-properties (point) (point-max))) (kill-buffer (current-buffer)))
      (delete-file source)
      (with-temp-file other (insert (ende-test--chat-config-block '((factory second))) subtree))
      (ende-factory-register "second" config (list other))
      (ende-test--factory-fresh
       fixture ende-factory-store-file
       `(with-current-buffer (find-file-noselect ,other)
          (let ((saved (buffer-string)))
            (goto-char (point-max)) (insert "* Unrelated unsaved note\nMy note\n") (goto-char (point-min)) (re-search-forward "^\\* Request")
            (let ((live (buffer-string)))
              (cl-assert (equal ,id (save-current-buffer (ende-factory-submit))))
              (cl-assert (and (buffer-modified-p) (equal live (buffer-string))))
              (cl-assert (equal saved (with-temp-buffer (insert-file-contents ,other) (buffer-string))))))
          (revert-buffer t t) (goto-char (point-max)) (cl-assert (equal ,id (save-current-buffer (ende-factory-submit))))
          (cl-assert (equal ,id (org-entry-get nil ende-org-factory-ticket-property)))
          (let ((ticket (ende-factory-store-ticket ,id)))
            (cl-assert (equal ,source (plist-get ticket :source))) (cl-assert (equal "studio" (plist-get ticket :factory)))
            (cl-assert (equal "* Request\n" (plist-get ticket :request))) (cl-assert (equal ',context (plist-get ticket :context)))
            (cl-assert (equal '("accepted") (mapcar #'car (plist-get ticket :events))))
            (cl-assert (= 1 (length (ende-factory-store-tickets))))))))))

(ert-deftest ende-test/factory-shares-only-factory-ids-in-approved-inputs ()
  (ende-test--with-factory
    (let (ids)
      (dolist (path (list source other))
        (with-current-buffer (find-file-noselect path)
          (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "shared-chat") (save-buffer)
          (push (save-current-buffer (ende-factory-submit)) ids)
          (should (equal (car ids) (org-entry-get nil ende-org-factory-id-property)))
          (should (equal "shared-chat" (org-entry-get nil ende-chat-id-property)))))
      (should-not (equal (car ids) (cadr ids)))
      (let ((outsider (expand-file-name "stranger.org" dir)))
        (copy-file source outsider)
        (with-current-buffer (find-file-noselect outsider)
          (goto-char (point-max))
          (cl-letf (((symbol-function 'ende-chat--conversation-document) (lambda (&rest _) (ert-fail "Interpreted an outsider")))
                    ((symbol-function 'ende-factory--show-ticket) (lambda (&rest _) (ert-fail "Displayed a copied receipt"))))
            (should (string-search "Approve" (error-message-string (should-error (ende-factory-submit))))))))
      (with-current-buffer (find-file-noselect other)
        (goto-char (point-max)) (insert "* Copied heading\n")
        (org-entry-put nil ende-org-factory-id-property (cadr ids)) (save-buffer)
        (should (equal (cadr ids) (save-current-buffer (ende-factory-submit)))))
      (should (equal ids (mapcar #'car (ende-factory-store-tickets)))))))

(ert-deftest ende-test/factory-submissions-of-the-same-uuid-render-the-winner ()
  (ende-test--with-factory
    (let ((id (org-id-uuid)) (capture (symbol-function 'ende-factory-snapshot)) submitting)
      (dolist (path (list source other))
        (with-current-buffer (find-file-noselect path)
          (goto-char (point-max)) (org-entry-put nil ende-org-factory-id-property id) (save-buffer)))
      (cl-letf (((symbol-function 'ende-factory-snapshot)
                 (lambda (&rest args)
                   (unless submitting
                     (setq submitting t)
                     (with-current-buffer (find-file-noselect other) (save-current-buffer (ende-factory-submit))))
                   (apply capture args))))
        (with-current-buffer (find-file-noselect source) (should (equal id (save-current-buffer (ende-factory-submit))))))
      (let ((ticket (ende-factory-store-ticket id)))
        (should (equal other (plist-get ticket :source))) (should (equal '("accepted") (mapcar #'car (plist-get ticket :events))))
        (with-current-buffer (format "*ende factory %s*" id) (should (string-search other (buffer-string))))))))

(ert-deftest ende-test/factory-new-dirty-heading-needs-a-saved-factory-id ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max)) (org-entry-put nil ende-chat-id-property "not-a-factory-id") (save-buffer)
      (goto-char (point-max)) (insert "Unsaved instructions.\n")
      (let ((live (buffer-string)))
        (should (string-search "Save" (error-message-string (should-error (ende-factory-submit)))))
        (should (equal live (buffer-string))) (should-not (org-entry-get nil ende-org-factory-id-property)))
      (org-entry-put nil ende-org-factory-id-property (org-id-uuid))
      (should-error (ende-factory-submit) :type 'user-error) (should-not (ende-factory-store-tickets))
      (save-buffer) (goto-char (point-max)) (insert "More unsaved instructions.\n")
      (let ((id (save-current-buffer (ende-factory-submit))))
        (should (string-search "More unsaved" (plist-get (ende-factory-store-ticket id) :request)))
        (should (buffer-modified-p)) (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (should-not (string-search "More unsaved" (with-temp-buffer (insert-file-contents source) (buffer-string))))))))

(defun ende-test--factory-inspect ()
  "Inspect the configuration and return its displayed factory settings."
  (save-window-excursion
    (ende-inspect-config-at-point)
    (goto-char (point-min)) (search-forward "Factory submission:") (read (current-buffer))))

(ert-deftest ende-test/factory-uses-selected-base-for-registration-inspection-and-intake ()
  (ende-test--with-factory
    (let* ((selected (expand-file-name "selected" fixture)) (library (expand-file-name "library" fixture))
           (input (expand-file-name "input.org" selected)) (cfg (expand-file-name "factory.org" selected))
           (roles (expand-file-name "roles.ende" selected)) (entry (expand-file-name "entry.ende" library))
           (root (expand-file-name "project" selected)))
      (dolist (d (list selected library root (expand-file-name "project" dir))) (make-directory d))
      (make-symbolic-link source input) (make-symbolic-link config cfg)
      (make-symbolic-link entry roles)
      (with-temp-file entry (insert "(config \"workers.ende\")"))
      (cl-flet ((workers (file provider model grant)
                  (with-temp-file file
                    (dolist (form `((resource ,grant :type url (include "https://example.test/**"))
                                    (agent-config planner (provider ,provider) (model ,model))
                                    (agent-config builder (provider ,provider) (model ,model) (tools web_fetch)
                                                  (set-tool-resources web_fetch :resources ,grant))))
                      (prin1 form (current-buffer)) (insert "\n")))))
        (workers (expand-file-name "workers.ende" selected) 'local "one" 'approved)
        (workers (expand-file-name "workers.ende" library) 'remote "two" 'wrong-nested)
        (workers (expand-file-name "roles.ende" dir) 'remote "two" 'wrong-document))
      (with-temp-file config
        (insert (ende-test--chat-config-block '((config "roles.ende") (factory-role schedule planner) (factory-role review planner)))))
      (with-temp-file source
        (insert (ende-test--chat-config-block '((factory studio) (config "roles.ende") (root "project") (factory-role work builder)))
                "* Link visit\n* Canonical visit\n* Not submitted\n"))
      (ende-factory-register "studio" cfg (list input))
      (dolist (visit '(nil t))
        (let ((find-file-visit-truename visit))
          (with-current-buffer (find-file-noselect input)
            (should (equal buffer-file-name (if visit source input)))
            (setq-local default-directory (file-name-as-directory dir))
            (ende-test--chat-goto (if visit "* Canonical visit" "* Link visit"))
            (let* ((summary (ende-test--factory-inspect)) (roles (plist-get summary :roles)) (work (alist-get 'work roles)))
              (with-current-buffer "*ende config*"
                (goto-char (point-min)) (search-forward "Ordinary chat:")
                (should (file-equal-p (expand-file-name "project" dir) (plist-get (read (current-buffer)) :root)))
                (search-forward "schedule (frozen registration identity)")
                (search-forward "work (live capabilities):")
                (let ((capabilities (read (current-buffer))))
                  (should (equal '(include "https://example.test/**")
                                 (assq 'include (alist-get 'approved (alist-get 'resources (alist-get 'self (cdr capabilities)))))))))
              (should (equal (plist-get (alist-get 'schedule roles) :model) "one"))
              (should (equal (plist-get work :model) "one")) (should (equal (plist-get work :grants) '((web_fetch approved))))
              (should (equal summary (plist-get (ende-factory-store-ticket (save-current-buffer (ende-factory-submit))) :settings))))
            (kill-buffer (current-buffer)))))
      (delete-file roles) (make-symbolic-link ende-factory-store-file roles)
      (with-current-buffer (find-file-noselect source)
        (ende-test--chat-goto "* Not submitted")
        (let ((read-file (symbol-function 'insert-file-contents-literally)))
          (cl-letf (((symbol-function 'insert-file-contents-literally)
                     (lambda (path &rest args) (when (file-equal-p path ende-factory-store-file) (ert-fail "Read private import"))
                       (apply read-file path args))))
            (save-window-excursion
              (ende-inspect-config-at-point)
              (goto-char (point-min)) (search-forward "Factory submission:") (should (search-forward "private factory storage" nil t)))
            (should (string-search "private factory storage" (error-message-string (should-error (ende-factory-submit)))))))))))

(ert-deftest ende-test/factory-requires-registration-after-input-retarget ()
  (ende-test--with-factory
    (let ((selected (expand-file-name "alias.org" dir)))
      (make-symbolic-link source selected)
      (ende-factory-register "studio" config (list selected other))
      (make-symbolic-link other selected t)
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (should (string-search "re-register" (error-message-string (should-error (ende-factory-submit)))))
        (should-not (org-entry-get nil ende-org-factory-id-property))
        (save-window-excursion
          (ende-inspect-config-at-point) (goto-char (point-min)) (search-forward "Factory submission:")
          (should (search-forward "re-register" nil t))))
      (should-not (ende-factory-store-tickets)))))

(ert-deftest ende-test/factory-submits-the-heading-in-the-indirect-view ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max)) (insert "* Chosen\nIndirect request.\n") (save-buffer)
      (ende-test--chat-goto "* Request")
      (with-current-buffer (clone-indirect-buffer nil nil)
        (unwind-protect
            (progn
              (ende-test--chat-goto "* Chosen") (org-narrow-to-subtree)
              (should (eq 'studio (plist-get (ende-test--factory-inspect) :factory)))
              (let ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
                (should (equal "* Chosen\nIndirect request.\n" (plist-get ticket :request)))
                (should (equal source (plist-get ticket :source))))
              (should (buffer-narrowed-p)))
          (kill-buffer (current-buffer))))
      (should-not (org-entry-get nil ende-org-factory-id-property)))))

(ert-deftest ende-test/factory-unknown-role-reports-import-and-input ()
  (ende-test--with-factory
    (let ((import (expand-file-name "roles.ende" dir)))
      (with-temp-file import (insert "(factory-role work absent)\n"))
      (with-temp-file other (insert (ende-test--chat-config-block '((config "roles.ende")))))
      (let ((error (error-message-string (should-error (ende-factory-register "studio" config (list other))))))
        (should (string-search "work selects unknown agent-config absent" error))
        (should (string-search import error)) (should (string-search other error))))))

(ert-deftest ende-test/factory-rejects-conflicting-document-bases ()
  (ende-test--with-factory
    (let* ((aliases (expand-file-name "aliases" fixture)) (alias (expand-file-name "input.org" aliases))
           (cfg (expand-file-name "config.org" aliases)) (before (ende-factory-store-registrations source)))
      (make-directory aliases) (make-symbolic-link source alias) (make-symbolic-link config cfg)
      (copy-file config source t)
      ;; Same proposal (input/input and config/input), then conflicts with other live registrations.
      (dolist (args `(("studio" ,config (,source ,alias)) ("studio" ,cfg (,config))
                      ("second" ,config (,alias)) ("second" ,alias (,other)) ("second" ,cfg (,other))))
        (should (string-search "Conflicting factory resolution bases" (error-message-string (should-error (apply #'ende-factory-register args)))))
        (should (equal before (ende-factory-store-registrations source))))
      ;; Sharing a base is unambiguous, but changing it requires releasing every conflicting approval.
      (ende-factory-register "second" config (list source))
      (should-error (ende-factory-register "studio" config (list alias)))
      (ende-factory-register "second" config (list other))
      (ende-factory-register "studio" config (list alias))
      (should (equal alias (plist-get (cdr (assoc "studio" (ende-factory-store-registrations source))) :selected))))))

(ert-deftest ende-test/factory-registration-isolates-input-roles ()
  (ende-test--with-factory
    (dolist (case `((,source local "one" first) (,other remote "two" second)))
      (pcase-let ((`(,path ,provider ,model ,grant) case))
        (with-temp-file path
          (insert (ende-test--chat-config-block
                   `((factory studio) (provider ,provider) (resource ,grant :type url (include "https://example.test/**"))
                     (agent-config planner (provider remote) (model "not-the-scheduler"))))
                  "* Parent\n" (ende-test--chat-config-block `((agent-config builder (tools web_fetch) (set-tool-resources web_fetch :resources ,grant))
                                                              (factory-role work builder)))
                  "** Sibling\n" (ende-test--chat-config-block '((agent-config builder)))
                  "** Chosen\n" (ende-test--chat-config-block `((model ,model)))
                  "* Unrelated broken conversation\n:PROPERTIES:\n:ENDE_ROLE: unfinished\n:END:\n"))))
    (delete-file config)
    (dolist (case `((,other remote "two" second) (,source local "one" first)))
      (pcase-let ((`(,path ,provider ,model ,grant) case))
        (with-current-buffer (find-file-noselect path)
          (ende-test--chat-goto "** Chosen") (org-narrow-to-subtree)
          (let* ((summary (ende-test--factory-inspect)) (roles (plist-get summary :roles))
                 (work (alist-get 'work roles)) (ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
            (should (buffer-narrowed-p)) (should (equal (plist-get ticket :settings) summary))
            (should (equal (plist-get (alist-get 'schedule roles) :model) "scheduler"))
            (should (equal (plist-get work :provider) provider)) (should (equal (plist-get work :model) model))
            (should (equal (plist-get work :grants) `((web_fetch ,grant))))
            (should (equal (plist-get (alist-get 'review roles) :model) "reviewer"))))))
    (with-current-buffer (find-file-noselect source)
      (widen) (ende-test--chat-goto "* Parent") (org-end-of-meta-data t)
      (re-search-forward "(factory-role work builder)") (insert "\n(factory-role schedule builder)")
      (save-window-excursion
        (ende-inspect-config-at-point)
        (goto-char (point-min)) (search-forward "Factory submission:") (should (search-forward "Only the registered factory" nil t))))))

(ert-deftest ende-test/factory-persists-only-effective-grant-identities ()
  (ende-test--with-factory
    (let ((root (expand-file-name "ROLE-ROOT-CANARY" dir)) (ende-providers nil))
      (make-directory root)
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 `((resource files (include "FILE-PATTERN-CANARY/**"))
                   (agent-config planner (tools spawn_agent) (spawn-agent-config worker helper))
                   (agent-config helper (purpose "PURPOSE-CANARY") (model "delegate") (root ,root) (tools read_file run_host_command)
                                 (set-tool-resources read_file :resources files)
                                 (restrict-host-commands (:fixed-args "fixture-command" "TOKEN-CANARY")))
                   (agent-config worker) (factory-role schedule planner) (factory-role work worker) (factory-role review worker)))))
      (cl-letf (((symbol-function 'ende-credentials-capture) (lambda (&rest _) (ert-fail "Looked up credentials")))
                ((symbol-function 'ende-enqueue) (lambda (&rest _) (ert-fail "Started a factory job")))
                ((symbol-function 'ende-factory--git-value) (lambda (&rest _) (ert-fail "Non-Git intake invoked Git"))))
        (ende-factory-register "studio" config (list source))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max))
          (let* ((summary (ende-test--factory-inspect)) (ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit))))
                 (planner (alist-get 'schedule (plist-get summary :roles))) (helper (alist-get 'helper (plist-get planner :agents))))
            (should (equal (plist-get ticket :settings) summary)) (should-not (plist-get planner :provider))
            (should (equal (plist-get planner :spawn-agent-config) '(helper worker)))
            (should (assq 'worker (plist-get planner :agents)))
            (should (equal (plist-get helper :model) "delegate")) (should (equal (plist-get helper :grants) '((read_file files))))
            (should (eq (plist-get helper :host-commands) 'allowlist)))))
      (with-temp-buffer
        (insert-file-contents-literally ende-factory-store-file)
        (dolist (literal (list root "fixture-command" "FILE-PATTERN-CANARY" "TOKEN-CANARY" "PURPOSE-CANARY"))
          (should-not (string-search literal (buffer-string))))))))

(ert-deftest ende-test/factory-rejects-ambiguous-model-choices-for-direct-bindings ()
  (ende-test--with-factory
    (let ((import (expand-file-name "models.el" dir))
          (before (ende-factory-store-registrations source)))
      (with-temp-file import
        (insert "(agent-config ambiguous (models (\"one\") (\"baseline\")))\n"
                "(factory-role work ambiguous)\n"))
      (with-temp-file other
        (insert (ende-test--chat-config-block '((config "models.el"))) "* Request\n"))
      (let ((failure (should-error (ende-factory-register "studio" config (list source other)))))
        (should (string-search (concat import ":2") (error-message-string failure)))
        (should (string-search other (error-message-string failure))))
      (should (equal before (ende-factory-store-registrations source))))))

(ert-deftest ende-test/factory-rejects-unsafe-delegate-choice-before-registration ()
  (ende-test--with-factory
    (let ((before (ende-factory-store-registrations source))
          (ende-providers nil))
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 `((agent-config planner (tools spawn_agent) (spawn-agent-config worker))
                   (agent-config worker (models ("one") (,(make-string 513 ?z))))
                   (factory-role schedule planner)))))
      (let ((failure (should-error (ende-factory-register "studio" config (list source)))))
        (should (string-search "model ID" (error-message-string failure))))
      (should (equal before (ende-factory-store-registrations source))))))

(ert-deftest ende-test/factory-persists-only-reachable-model-choice-identities ()
  (ende-test--with-factory
    (let* ((registration (cdr (assoc "studio" (ende-factory-store-registrations source))))
           (before (plist-get registration :defaults))
           (resolve (symbol-function 'ende-provider-config-resolve)))
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 '((provider local)
                   (agent-config planner (provider local) (model "scheduler")
                                 (tools spawn_agent) (spawn-agent-config worker))
                   (agent-config worker (tools spawn_agent web_fetch) (spawn-agent-config helper)
                                 (resource docs :type url (include "https://example.test/**"))
                                 (set-tool-resources web_fetch :resources docs)
                                 (models ("two" :provider remote :purpose "PURPOSE-CANARY") ("one")))
                   (agent-config helper (models ("baseline") :provider local))
                   (agent-config critic (provider remote) (model "reviewer"))
                   (agent-config catalog (models ("baseline") ("scheduler")))
                   (factory-role schedule planner) (factory-role work helper) (factory-role review critic)))))
      (cl-letf (((symbol-function 'ende-credentials-capture) (lambda (&rest _) (ert-fail "Looked up credentials")))
                ((symbol-function 'ende-provider-config-resolve)
                 (lambda (&rest args) (plist-put (apply resolve args) :api-key "PROFILE-CANARY"))))
        (ende-factory-register "studio" config (list source))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max))
          (let* ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit))))
                 (roles (plist-get (plist-get ticket :settings) :roles))
                 (agents (plist-get (alist-get 'schedule roles) :agents))
                 (worker (alist-get 'worker agents)))
            (should (equal (mapcar #'car agents) '(worker helper)))
            (should (equal (plist-get worker :models) '((:provider local :model "one") (:provider remote :model "two"))))
            (should (equal (plist-get worker :grants) '((web_fetch docs))))
            (should (equal (plist-get (alist-get 'helper agents) :models) '((:provider local :model "baseline"))))
            (should (equal (plist-get (alist-get 'work roles) :model) "baseline"))
            (should (equal (alist-get 'review roles) (alist-get 'review (plist-get before :roles)))))))
      (with-temp-buffer
        (insert-file-contents-literally ende-factory-store-file)
        (should-not (string-search "CANARY" (buffer-string)))))))

(ert-deftest ende-test/factory-verifies-purpose-and-effort-only-for-reachable-roles ()
  (ende-test--with-factory
    (let ((ende-providers '(deepseek))
          (ende-builtin-provider-settings '((deepseek :models ("deepseek-flash")))))
      (cl-labels ((write-roles (purpose effort unused)
                    (with-temp-file config
                      (insert (ende-test--chat-config-block
                               `((agent-config planner (tools spawn_agent) (spawn-agent-config builder reviewer))
                                 (agent-config builder)
                                 (agent-config reviewer (purpose ,purpose) (model "deepseek-flash" :reasoning-effort ,effort))
                                 (agent-config unused (purpose ,unused)) (factory-role schedule planner)
                                 (factory-role work builder) (factory-role review reviewer)))))))
        (write-roles "Inspect" "high" "Private")
        (ende-factory-register "studio" config (list source))
        (let ((registration (cdr (assoc "studio" (ende-factory-store-registrations source)))))
          (dolist (case '(("Inspect" "high" "Changed" t) ("Inspect" "max" "Private" nil) ("Audit" "high" "Private" nil)))
            (pcase-let ((`(,purpose ,effort ,unused ,matches) case))
              (write-roles purpose effort unused)
              (let ((verified (ende-factory--verified-capabilities 'studio registration)))
                (should (assq 'work verified))
                (should (eq (not (null (assq 'schedule verified))) matches))
                (should (eq (not (null (assq 'review verified))) matches))))))))))

(ert-deftest ende-test/factory-configured-model-inheritance-needs-no-account ()
  (ende-test--with-factory
    (let ((ende-providers '(openai-codex remote))
          (ende-builtin-provider-settings '((openai-codex :models ("first" "selected"))))
          (ende-custom-providers (ende-test--custom-profile 'remote :models '("remote-default"))))
      (with-temp-file config
        (insert (ende-test--chat-config-block
                 '((model "selected") (agent-config planner) (agent-config worker (provider openai-codex))
                   (agent-config critic (provider remote)) (factory-role schedule planner)
                   (factory-role work worker) (factory-role review critic)))))
      (cl-letf (((symbol-function 'ende-codex-auth-lookup) (lambda (&rest _) (ert-fail "Read account"))))
        (ende-factory-register "studio" config (list source))
        (let ((roles (plist-get (plist-get (cdr (assoc "studio" (ende-factory-store-registrations source))) :defaults) :roles)))
          (should (equal (mapcar (lambda (role) (list (plist-get (alist-get role roles) :provider)
                                                     (plist-get (alist-get role roles) :model))) '(schedule work review))
                         '((openai-codex "selected") (openai-codex "selected") (remote "remote-default"))))))
      (let ((ende-providers nil)) (should-error (ende-factory-register "studio" config (list source)))))))

(ert-deftest ende-test/factory-acceptance-is-atomic-and-excludes-runtime-profiles ()
  (ende-test--with-factory
    (let ((resolve (symbol-function 'ende-provider-config-resolve)) (secret "SECRET-FACTORY-FIXTURE")
          (execute (symbol-function 'sqlite-execute)))
      (cl-letf (((symbol-function 'ende-provider-config-resolve)
                 (lambda (&rest args) (append (apply resolve args) (list :api-key secret :process-buffer (current-buffer))))))
        (ende-factory-register "studio" config (list source))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max))
          (cl-letf (((symbol-function 'sqlite-execute)
                     (lambda (db sql &optional values)
                       (when (string-prefix-p "INSERT INTO events" sql) (error "Interrupted transaction"))
                       (funcall execute db sql values))))
            (should-error (ende-factory-submit)))
          (should-not (ende-factory-store-tickets)) (should-not (org-entry-get nil ende-org-factory-ticket-property))
          (should (save-current-buffer (ende-factory-submit))))
        (with-temp-buffer
          (insert-file-contents-literally ende-factory-store-file)
          (should-not (string-search secret (buffer-string))) (should-not (string-search ":process-buffer" (buffer-string))))))))

(defun ende-test--factory-git (dir &rest args)
  "Run Git ARGS in the disposable fixture DIR."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory dir)))
      (unless (zerop (apply #'call-process "git" nil t nil "-c" "user.name=Fixture"
                            "-c" "user.email=fixture@example.invalid" "-c" "commit.gpgsign=false" args))
        (error "Fixture git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(ert-deftest ende-test/factory-git-defaults-are-independent-and-fail-closed ()
  (ende-test--with-project (root)
    (ende-test--factory-git root "init" "-b" "source")
    (should-error (ende-factory--git-metadata '(:delivery git) root))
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
                                       '(:delivery git :start-ref "release" :pr-target "source") root) :start-commit)))
      (should-not (ende-factory--git-metadata '(:delivery none :start-ref "missing") nil))
      (should-error (ende-factory--git-metadata '(:delivery git) nil)))))

(ert-deftest ende-test/factory-reopens-snapshot-after-changing-branches ()
  (ende-test--with-factory
    (let* ((repo (expand-file-name "checkout" dir)) (input (expand-file-name "tasks.org" repo))
           (decoy (expand-file-name "decoy" fixture))
           (request "** Deliver λ\nPreserve the request.  \n*** Child\n\nExact final text.\n")
           (ende-factory-tag-submitted t) head id)
      (make-directory repo) (ende-test--factory-git repo "init" "-b" "trunk")
      (with-temp-file input (insert "* Different branch\n"))
      (ende-test--factory-git repo "add" "tasks.org") (ende-test--factory-git repo "commit" "-m" "Trunk")
      (ende-test--factory-git repo "switch" "-c" "requests")
      (with-temp-file input
        (insert (ende-test--chat-config-block `((factory studio) (root ,repo) (factory-delivery git)))
                "* Thread\nPrior conversation.\n" request "** Later\nNot yet in scope.\n"))
      (ende-test--factory-git repo "commit" "-am" "Request")
      (setq head (ende-test--factory-git repo "rev-parse" "HEAD"))
      (ende-factory-register "studio" config (list input))
      (make-directory decoy) (ende-test--factory-git decoy "init" "-b" "wrong")
      (ende-test--factory-git decoy "commit" "--allow-empty" "-m" "Wrong checkout")
      (let ((process-environment (copy-sequence process-environment)))
        (setenv "GIT_DIR" (expand-file-name ".git" decoy))
        (with-current-buffer (find-file-noselect input)
          (setq-local process-environment (copy-sequence process-environment))
          (ende-test--chat-goto "** Deliver λ") (setq id (save-current-buffer (ende-factory-submit)))
          (should (equal id (org-entry-get nil ende-org-factory-ticket-property)))
          (should (member "factory_submitted" (org-get-tags nil t))) (kill-buffer (current-buffer))))
      (ende-test--factory-git repo "commit" "-am" "Receipt") (ende-test--factory-git repo "switch" "trunk")
      (ende-test--factory-fresh
       dir ende-factory-store-file
       `(let* ((ticket (ende-factory-store-ticket ,id)) (git (plist-get (plist-get ticket :settings) :git)))
          (cl-assert (equal (plist-get ticket :request) ,request))
          (cl-assert (equal (plist-get git :start-commit) ,head)) (cl-assert (equal (plist-get git :pr-target) "requests"))
          (ende-factory-open-ticket ,id)
          (cl-assert (and buffer-read-only (string-search ,id (buffer-string)) (string-search "Prior conversation." (buffer-string))
                          (not (string-search "Not yet in scope." (buffer-string))))))))))

(ert-deftest ende-test/factory-archives-typed-image-results-without-markers ()
  (dolist (case '(visible hidden legacy))
    (ende-test--with-factory
      (let* ((image (expand-file-name "output/thread/painted.png" dir))
             (replacement (expand-file-name "changed/thread/painted.png" dir))
             (different (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="))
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
           (list (cons (list :id "paint" :name "generate_image" :arguments "{}"
                             :publications (unless (eq case 'legacy)
                                             (vector (list :path image :media "image/png" :sha256 (secure-hash 'sha256 ende-test--factory-png)))))
                       (funcall result "painted.png"))
                 (cons '(:id "read" :name "read_file" :arguments "{}") (funcall result "not-generated.png"))))
          (insert "** Submit\nNow.\n")
          (when (eq case 'hidden)
            (ende-test--chat-goto "** Agent: Work")
            (org-entry-put nil ende-chat-visibility-property "hidden"))
          (goto-char (point-min)) (search-forward "BASE_PATH: output") (replace-match "BASE_PATH: changed" t t) (save-buffer)
          (ende-test--chat-goto (if (eq case 'hidden) "* Thread" "** Submit"))
          (dolist (path (list replacement image))
            (make-directory (file-name-directory path) t) (ende-file-write-new path different 'no-conversion))
          (should (equal "image/png" (nth 1 (ende-artifact-snapshot replacement))))
          (should (string-search (if (eq case 'legacy) "Missing image provenance" "Published image changed")
                                 (error-message-string (should-error (ende-factory-submit)))))
          (should-not (ende-factory-store-tickets))
          (unless (eq case 'legacy)
            (delete-file image) (ende-file-write-new image ende-test--factory-png 'no-conversion)
            (setq id (save-current-buffer (ende-factory-submit))))
          (kill-buffer (current-buffer)))
        (delete-directory dir t)
        (when id
          (let ((ticket (ende-factory-store-ticket id)))
            (should (equal (plist-get ticket :artifacts) (list (list image "image/png" (length ende-test--factory-png)))))
            (should (equal (ende-factory-store-artifact id image) ende-test--factory-png))))))))

(ert-deftest ende-test/factory-selected-hidden-result-archives-its-execution-only ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-min)) (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n")
      (ende-tool-store--initialize-buffer) (goto-char (point-max))
      (let* ((call (car (ende-test--stored-tool-history
                         '(((:id "chosen" :name "read_file" :arguments "{}") . "Exact hidden result")
                           ((:id "unselected" :name "read_file" :arguments "{ }") . "Sibling result")))))
             (execution (plist-get call :execution-id)))
        (ende-test--chat-goto "** Agent: Work") (org-entry-put nil ende-chat-visibility-property "hidden")
        (search-forward (concat ":" ende-chat-tool-execution-id-property ": " execution) nil nil 2)
        (org-back-to-heading t) (save-buffer)
        (let* ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit))))
               (records (plist-get ticket :records)))
          (should (equal (mapcar (lambda (row) (seq-take row 2)) records)
                         (list (list execution "request") (list execution "result"))))
          (should-not (string-search "Exact hidden result" (prin1-to-string (plist-get ticket :context))))
          (should-not (string-search "chosen" (prin1-to-string (plist-get ticket :context)))))))))

(ert-deftest ende-test/factory-archives-a-hidden-fences-validated-retained-batch ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-min)) (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n") (ende-tool-store--initialize-buffer)
      (goto-char (point-max)) (insert "** Task\n:PROPERTIES:\n:ENDE_CHAT_ID: question-tool-store\n:END:\nRead.\n")
      (let* ((execution (plist-get (car (ende-test--stored-tool-history
                                         '(((:id "retained" :name "read_file" :arguments "{}") . "From the retained batch")))) :execution-id))
             (doc (ende-chat--build-document))
             (call (cl-find-if (lambda (node) (ende-chat--tool-call-protocol-p doc node)) (ende-chat--document-headlines doc)))
             (sources (list :task "question-tool-store" :work (ende-chat--property doc (ende-chat--parent doc call) :id)
                            :response (ende-chat--property doc call :response-id) :executions (vector execution)))
             (ende-chat-context-policy 'current-section-only))
        (insert "** Submit\nOnly visible text.\n*** Fence\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:ENDE_VISIBILITY: hidden\n"
                ":ENDE_CHAT_CONTEXT_FENCE: t\n:ENDE_CHAT_REPLY_TO: question-tool-store\n:END:\nSummary\n")
        (org-entry-put nil ende-chat-context-sources-property (json-encode (plist-put (copy-sequence sources) :executions ["wrong"])))
        (save-buffer) (ende-test--chat-goto "** Submit")
        (should (string-search "Retained tool execution identities changed" (error-message-string (should-error (ende-factory-submit)))))
        (ende-test--chat-goto "*** Fence") (org-entry-put nil ende-chat-context-sources-property (json-encode sources))
        (save-buffer) (ende-test--chat-goto "** Submit")
        (let ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
          (should (= 2 (length (plist-get ticket :records))))
          (should (equal (ende-tool-store-get execution 'result) (ende-factory-store-record (plist-get ticket :id) execution "result")))
          (should-not (string-search "From the retained batch" (prin1-to-string (plist-get ticket :context)))))))))

(ert-deftest ende-test/factory-keeps-exact-records-and-artifacts-without-their-sources ()
  (ende-test--with-factory
    (let* ((image (expand-file-name "prior.png" dir)) (hidden (expand-file-name "hidden.png" dir))
           (args "{ \"path\" : \"exact.el\" }") (result "Original λ result.\n") execution request-json result-json id)
      (ende-file-write-new image ende-test--factory-png 'no-conversion)
      (make-symbolic-link image (expand-file-name "original-alias.png" dir))
      (make-symbolic-link image (expand-file-name "assistant-alias.png" dir))
      (with-current-buffer (find-file-noselect source)
        (erase-buffer)
        (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n" (ende-test--chat-config-block '((factory studio)))
                "* Thread\n#+ENDE_ARTIFACT: prior.png\nfile:./original-alias.png\n\n"
                "** Earlier\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\nSee [[file:history-citation.png]].\n** Question\nInspect.\n")
        (ende-tool-store--initialize-buffer)
        (setq execution (plist-get (car (ende-test--stored-tool-history
                                         (list (cons (list :id "original-call" :name "read_file" :arguments args) result)))) :execution-id)
              request-json (ende-tool-store-get execution 'request) result-json (ende-tool-store-get execution 'result))
        (ende-tool-store-create-execution "unrelated" "read_file" "{}")
        (insert "** Submit\nCurrent request.\n*** Hidden\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n"
                "[[file:./hidden.png]] and [[file:hidden.png][same diagram]].\n#+begin_src org\n[[file:in-code.png]]\n#+end_src\n"
                "*** Assistant\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n**** Inherited\nCite [[file:unavailable.png]].\n"
                "#+ENDE_ARTIFACT: explicit.png\nfile:./assistant-alias.png\n"
                "** Later\n#+ENDE_ARTIFACT: irrelevant.png\nfile:./absent.png\n")
        (save-buffer) (ende-test--chat-goto "** Submit")
        (should-error (ende-factory-submit)) (should-not (ende-factory-store-tickets))
        (should-not (org-entry-get nil ende-org-factory-ticket-property))
        (ende-file-write-new hidden ende-test--factory-png 'no-conversion)
        (setq id (save-current-buffer (ende-factory-submit))) (kill-buffer (current-buffer)))
      (delete-directory dir t)
      (ende-test--factory-fresh
       fixture ende-factory-store-file
       `(let* ((ticket (ende-factory-store-ticket ,id)) (messages (plist-get ticket :context))
               (call (cl-find-if (lambda (msg) (plist-get msg :tool-calls)) messages))
               (tool (cl-find "tool" messages :test #'equal :key #'ende-content-role)))
          (cl-assert (equal ,args (plist-get (car (plist-get call :tool-calls)) :arguments)))
          (cl-assert (equal ,result (plist-get tool :content))) (cl-assert (= 2 (length (plist-get ticket :records))))
          (cl-assert (equal ,request-json (ende-factory-store-record ,id ,execution "request")))
          (cl-assert (equal ,result-json (ende-factory-store-record ,id ,execution "result")))
          (cl-assert (= 2 (length (plist-get ticket :artifacts))))
          (cl-assert (equal (cadr (assoc "./original-alias.png" (plist-get ticket :links))) ,image))
          (cl-assert (equal (cadr (assoc "./assistant-alias.png" (plist-get ticket :links))) ,image))
          (cl-assert (string-search "Cite [[file:unavailable.png]]" (plist-get ticket :request)))
          (cl-assert (string-search "See [[file:history-citation.png]]" (prin1-to-string messages)))
          (dolist (path '(,image ,hidden))
            (cl-assert (equal ,(secure-hash 'sha256 ende-test--factory-png) (secure-hash 'sha256 (ende-factory-store-artifact ,id path)))))
          (ende-factory-open-ticket ,id) (search-forward "Archived records:") (forward-line 1)
          (save-current-buffer (button-activate (point)) (cl-assert (member (buffer-string) '(,request-json ,result-json))))
          (search-forward "Archived artifacts:") (search-forward "original-alias.png")
          (button-activate (1- (point)))
          (cl-assert (equal (base64-encode-string (buffer-string) t) ,(base64-encode-string ende-test--factory-png t))))))))

(ert-deftest ende-test/factory-raw-image-links-do-not-authorize-new-targets ()
  (ende-test--with-project (dir)
    (with-temp-buffer
      (org-mode)
      (let* ((buffer-file-name (expand-file-name "inbox.org" dir)) (image (expand-file-name "diagram.png" dir)))
        (ende-file-write-new image ende-test--factory-png 'no-conversion)
        (make-symbolic-link image (expand-file-name "alias.png" dir)) (make-symbolic-link dir (expand-file-name "alias-dir" dir))
        (cl-flet ((images (text)
                    (erase-buffer) (insert "* Raw\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n" text) (goto-char (point-min))
                    (let ((doc (ende-chat--conversation-document))) (plist-get (ende-factory-snapshot doc (ende-chat--headline-at-point doc)) :artifacts))))
          (cl-letf (((symbol-function 'ende-artifact--read-bytes) (lambda (&rest _) (ert-fail "Read an unapproved image"))))
            (dolist (path '("alias.png" "alias-dir/diagram.png" "/ssh:remote:/diagram.png"))
              (should-error (images (format "[[file:%s]]" path))))
            (should-not (images "[[file:notes.txt]]")))
          (should (equal (images "[[file:alias-dir/diagram.png]]\n#+ENDE_ARTIFACT: alias.png\nfile:./alias.png\n")
                         (list (list (file-truename image) "image/png" ende-test--factory-png)))))))))

(provide 'ende-factory-test)
;;; ende-factory-test.el ends here
