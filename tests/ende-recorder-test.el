;;; ende-recorder-test.el --- Live archive tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Inspect the independent SQLite representation, not a recorder read API.
;;; Code:

(require 'ert)
(require 'ende-test-storage)
(require 'ende-recorder)
(require 'ende-lock-test-helpers)
(require 'ende-test-wait)
(require 'ende-chat-test-helpers)

(defmacro ende-recorder-test--with-archive (&rest body)
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "ende-archive-" t))
          (ende-dev-database-file (expand-file-name "capture.sqlite" dir)))
     (unwind-protect (progn ,@body) (delete-directory dir t))))

(defun ende-recorder-test--rows (sql &optional values)
  (let ((db (sqlite-open ende-dev-database-file t)))
    (unwind-protect (sqlite-select db sql values) (sqlite-close db))))

(ert-deftest ende-recorder/private-content-addressed-archive ()
  (ende-recorder-test--with-archive
    (let ((bytes (unibyte-string 0 128 255 65)))
      (ende-recorder--transaction
       ende-dev-database-file
       (lambda (db)
         (dotimes (_ 2) (ende-recorder--blob db bytes))
         (dolist (file (seq-filter #'file-exists-p (ende-file-sqlite-files ende-dev-database-file)))
           (should (= (file-modes file) #o600)))
         (should (file-exists-p (concat ende-dev-database-file "-wal")))))
      (should (equal (ende-recorder-test--rows "SELECT hash,hex(bytes),typeof(bytes) FROM blobs")
                     (list (list (secure-hash 'sha256 bytes) "0080FF41" "blob"))))
      (should (equal (ende-recorder-test--rows "SELECT count(*) FROM sqlite_schema WHERE type='table'") '((9)))))))

(ert-deftest ende-recorder/reject-before-mutation ()
  (dolist (kind '(symlink sidecar foreign newer))
    (ende-recorder-test--with-archive
      (let* ((target (expand-file-name "original" dir))
             (file (if (eq kind 'symlink) target ende-dev-database-file))
             (bytes (lambda () (with-temp-buffer (set-buffer-multibyte nil)
                                                 (insert-file-contents-literally file) (buffer-string)))))
        (if (eq kind 'foreign)
            (let ((db (sqlite-open file)))
              (sqlite-execute db "CREATE TABLE unrelated(note TEXT)") (sqlite-close db)
              (set-file-modes file #o600))
          (ende-recorder--transaction file #'ignore))
        (pcase kind
          ('symlink (make-symbolic-link target ende-dev-database-file))
          ('sidecar (make-symbolic-link target (concat file "-wal")))
          ('newer (let ((db (sqlite-open file))) (sqlite-execute db "PRAGMA user_version=2") (sqlite-close db))))
        (let ((before (funcall bytes)) (mode (file-modes file)) (names (directory-files dir)))
          (should-error (ende-recorder--transaction ende-dev-database-file (lambda (_) (ert-fail "writer ran"))))
          (should (equal before (funcall bytes)))
          (should (equal mode (file-modes file)))
          (should (equal names (directory-files dir))))))))

(ert-deftest ende-recorder/writers-recover-after-kill ()
  :tags '(integration)
  (ende-recorder-test--with-archive
    (let ((run (ende-recorder--run)) child)
      (unwind-protect
          (progn
            (setq child
                  (ende-lock-test--start
                   `(progn
                      (add-to-list 'load-path ,(file-name-directory (locate-library "ende-recorder")))
                      (setq ende-dev-database-file ,ende-dev-database-file)
                      (require 'ende-recorder)
                      (ende-recorder--transaction ende-dev-database-file (lambda (db) (ende-recorder--blob db "child")))
                      (ende-recorder--transaction
                       ende-dev-database-file (lambda (db) (ende-recorder--blob db "uncommitted")
                                                (message "transaction open") (sleep-for 60))))))
            (ende-lock-test--await child "transaction open")
            (ende-recorder--write run (lambda (db) (ende-recorder--blob db "parent")))
            (should ende-recorder--timer)
            (should-not (ende-recorder-run-failed run))
            (signal-process child 'SIGKILL)
            (ende-test--wait-for (lambda () (not ende-recorder--pending)))
            (should (equal (ende-recorder-test--rows "SELECT CAST(bytes AS TEXT) FROM blobs ORDER BY bytes")
                           '(("child") ("parent"))))
            (should (equal (ende-recorder-test--rows "PRAGMA integrity_check") '(("ok"))))
            (should-not (ende-recorder-test--rows "PRAGMA foreign_key_check")))
        (ende-lock-test--stop child)))))

(ert-deftest ende-recorder/one-archive-across-projects-and-org-stores ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((ende-llm-function (ende-test--fake-llm '("first" "second" "loose"))))
      (dolist (name '("first" "second" "loose"))
        (let ((root (expand-file-name name dir)))
          (make-directory root)
          (unless (equal name "loose") (should (zerop (call-process "git" nil nil nil "init" "-q" root))))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory root) buffer-file-name (expand-file-name "chat.org" root))
            (insert "#+ENDE_TOOL_STORE_FILE: " name "-tools.sqlite\n* Chat\n** Question\n" name "?\n")
            (org-mode)
            (ende-test--chat-goto "** Question")
            (should (equal (ende-tool-store-document-file) (expand-file-name (concat name "-tools.sqlite") root)))
            (let ((job (ende-ask)))
              (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed))
                                   :description (format "chat in %s" name))))))
      (should (equal (ende-recorder-test--rows
                      "SELECT runs.source,runs.status,CAST(bytes AS TEXT) FROM runs JOIN requests ON run=runs.id
                       JOIN messages ON messages.request=requests.id JOIN blobs ON hash=content
                       WHERE direction='output' ORDER BY runs.rowid")
                     (mapcar (lambda (s) (list (expand-file-name (concat s "/chat.org") dir) "completed" s))
                             '("first" "second" "loose")))))))

(ert-deftest ende-recorder/permanent-error-leaves-capture-open-not-chat ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((write (symbol-function 'ende-recorder--message)) warnings
          (ende-llm-function (ende-test--fake-llm '("accepted"))))
      (cl-letf (((symbol-function 'ende-recorder--message)
                 (lambda (db id direction &rest rest)
                   (if (equal direction "output") (error "injected record failure")
                     (apply write db id direction rest))))
                ((symbol-function 'display-warning) (lambda (_ text &rest _) (push text warnings))))
        (with-temp-buffer
          (org-mode) (insert "* Question\nAsk.\n") (goto-char (point-min))
          (should (eq (ende-job-state (ende-ask)) 'completed))
          (should (search-forward "accepted" nil t))))
      (should (cl-some (lambda (text) (string-match-p "Activity recording incomplete.*injected record failure" text)) warnings))
      (should (equal (ende-recorder-test--rows "SELECT finished,status FROM attempts") '((nil nil))))
      (should (equal (ende-recorder-test--rows "SELECT finished,status FROM runs") '((nil nil)))))))

(provide 'ende-recorder-test)
;;; ende-recorder-test.el ends here
