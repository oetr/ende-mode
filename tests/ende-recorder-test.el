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

(provide 'ende-recorder-test)
;;; ende-recorder-test.el ends here
