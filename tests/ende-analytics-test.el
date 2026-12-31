;;; ende-analytics-test.el --- Offline activity projection tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:
(require 'ert)
(require 'ende-test-storage)
(require 'ende-analytics)

(defun ende-analytics-test--rows (path sql)
  "Read SQL from standalone analytics PATH without an archive decoder."
  (let ((db (sqlite-open path)))
    (unwind-protect (sqlite-select db sql) (sqlite-close db))))

(ert-deftest ende-analytics/session-scope-children-and-rebuild ()
  (dolist (version '(1 2 3))
    (ende-recorder-test--with-archive
      (let* ((ende-recorder--new-version version)
             (instruction '(:conversation-id "same" :question-id "one" :request-id "first"))
             (a (ende-recorder-start-run 1 'chat "chat.org" "/a/sub/" nil instruction))
             (b (ende-recorder-start-run 2 'chat "chat.org" "/a/sub/" nil (plist-put (copy-sequence instruction) :question-id "two")))
             (c (ende-recorder-start-run 3 'chat "chat.org" "/b/" nil instruction))
             (turn (ende-recorder--begin a nil nil nil))
             (spawn (ende-recorder-start-tool turn "x" "spawn_agent" "{}"))
             (child (ende-recorder-start-run 4 'agent nil nil spawn '(:role worker)))
             (other (ende-recorder--begin child nil '(:request-phase compact) nil)))
        (ende-recorder-project a "/a/")
        (ende-recorder-project b "/a/")
        (ende-recorder-retry other "failure")
        (ende-recorder-submit "payload" (list (list turn "one" nil) (list other "two" nil)))
        (ende-recorder-test--await)
        (let* ((path (ende-analytics-rebuild ende-dev-database-file))
               (read-sql (lambda (sql) (ende-analytics-test--rows path sql))))
          (should (= (file-modes path) #o600))
          (should (equal (funcall read-sql "SELECT project,tasks FROM sessions ORDER BY project")
                         (if (= version 3) '(("/a/" 2) ("/b/" 1)) '(("/a/sub/" 1) ("/a/sub/" 1) ("/b/" 1)))))
          (should (equal (funcall read-sql "SELECT c.task=p.id,p.run,c.run FROM agents c JOIN agents p ON p.id=c.parent")
                         (list (list 1 (ende-recorder-run-id a) (ende-recorder-run-id child)))))
          (should (equal (funcall read-sql "SELECT count(*),count(sent),count(DISTINCT sent) FROM attempts") '((3 2 1))))
          (should (equal (funcall read-sql "SELECT count(*) FROM compactions") '((1))))
          (ende-recorder-finish-run c "completed")
          (ende-recorder-test--await)
          (should (equal (funcall read-sql "SELECT count(status) FROM tasks") '((0))))
          (ende-analytics-rebuild ende-dev-database-file)
          (should (equal (funcall read-sql "SELECT status FROM tasks WHERE status IS NOT NULL") '(("completed"))))
          (should-not (ende-recorder-test--rows "SELECT name FROM sqlite_master WHERE name='sessions'")))))))

(ert-deftest ende-analytics/no-partial-or-unrelated-replacement ()
  (ende-recorder-test--with-archive
    (ende-recorder--ensure ende-dev-database-file)
    (let* ((path (ende-analytics-rebuild ende-dev-database-file))
           (initial (file-attributes path)))
      (cl-letf (((symbol-function 'ende-analytics--project)
                 (lambda (db _file) (sqlite-execute db "CREATE TABLE archive.not_allowed(id)"))))
        (should-error (ende-analytics-rebuild ende-dev-database-file) :type 'sqlite-error))
      (should (= (file-attribute-inode-number initial) (file-attribute-inode-number (file-attributes path))))
      (let ((db (sqlite-open path)))
        (unwind-protect (sqlite-execute db "PRAGMA application_id=123") (sqlite-close db)))
      (should-error (ende-analytics-rebuild ende-dev-database-file) :type 'user-error)
      (should (equal (ende-analytics-test--rows path "PRAGMA application_id") '((123)))))))

(provide 'ende-analytics-test)
;;; ende-analytics-test.el ends here
