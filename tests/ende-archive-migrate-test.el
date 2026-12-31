;;; ende-archive-migrate-test.el --- Offline migration checks -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ende-archive-migrate)
(require 'ende-activity-plot-test)
(require 'ende-lock-test-helpers)

(defun ende-archive-migrate-test--digest (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(ert-deftest ende-archive-migrate/inspect-measures-unique-bytes-without-staging ()
  (ende-recorder-test--with-archive
    (let ((ende-recorder--new-version 1) (ende-dev-recording-enabled nil)
          (file ende-dev-database-file))
      (ende-recorder--transaction
       file (lambda (db)
              (dolist (bytes (list "" "abc" "abc" (make-string 2048 ?a) (make-string 1048576 ?b)))
                (ende-recorder--blob db bytes))))
      (let* ((names (directory-files dir)) (before (ende-archive-migrate-test--digest file))
             (report (ende-archive-inspect file)))
        (should (equal (mapcar (lambda (key) (plist-get report key))
                               '(:count :bytes :small :large :largest :sample))
                       '(4 1050627 2 1 1048576 1050627)))
        (should (< 0 (plist-get report :estimated-bytes) (plist-get report :bytes)))
        (should (equal names (directory-files dir)))
        (should (equal before (ende-archive-migrate-test--digest file)))))))

(ert-deftest ende-archive-migrate/inspect-charges-shared-payloads-once ()
  (ende-recorder-test--with-archive
    (let ((ende-recorder--new-version 1) (ende-dev-recording-enabled nil))
      (ende-recorder--transaction
       ende-dev-database-file
       (lambda (db)
         (let ((logical (ende-recorder--blob db "complete")) (wire (ende-recorder--blob db "delta"))
               (tool (ende-recorder--blob db "tool")) (fragment (ende-recorder--blob db "abc")))
           (sqlite-execute db "INSERT INTO runs(id,started) VALUES('r',1)")
           (sqlite-execute db "INSERT INTO requests(id,run,ordinal,started) VALUES('q','r',1,1)")
           (sqlite-execute db "INSERT INTO attempts(id,request,ordinal,logical,prepared,started)
                                VALUES('a','q',1,?1,?1,1),('b','q',2,?1,?2,2)" (vector logical wire))
           (sqlite-execute db "INSERT INTO tools(id,attempt,arguments,started) VALUES('t','b',?,2)" (vector tool))
           (sqlite-execute db "INSERT INTO messages VALUES('q','input',1,'user',?,?)" (vector tool tool))
           (sqlite-execute db "INSERT INTO events(attempt,kind,time,payload)
                                VALUES('b','send',3,?),('b','receive',4,?)" (vector wire fragment)))))
      (let* ((report (ende-archive-inspect ende-dev-database-file)) (roles (plist-get report :breakdown)))
        (should (= (plist-get report :bytes) 20 (apply #'+ (mapcar #'cdr roles))))
        (should (= 8 (cdr (assoc "logical requests" roles))))
        (should (= 5 (cdr (assoc "additional prepared bodies" roles))))
        (should (= 4 (cdr (assoc "tool I/O" roles))))
        (should (= 3 (cdr (assoc "events or unreferenced" roles))))))))

(ert-deftest ende-archive-migrate/resume-and-switch-after-kill ()
  :tags '(integration)
  (ende-recorder-test--with-archive
    (let* ((ende-recorder--new-version 1) (ende-dev-recording-enabled nil)
           (file ende-dev-database-file) (ready (concat file ".v2"))
           (part (concat ready ".part")) (backup (concat file ".v1"))
           (bytes (unibyte-string 0 128 255)) child)
      (ende-activity-plot-test--tools)
      (ende-recorder--transaction
       file (lambda (db)
              (dotimes (i 4100) (ende-recorder--blob db (number-to-string i)))
              (sqlite-execute db "UPDATE runs SET rowid=23 WHERE id='here'")
              (sqlite-execute db "INSERT INTO events(seq,tool,kind,time,payload) VALUES(9,'a','progress',100.25,?)"
                              (vector (ende-recorder--blob db bytes)))))
      (let ((digest (ende-archive-migrate-test--digest file))
            (series (ende-activity-plot-data file "read-file-latency" 100 200)))
        (unwind-protect
            (progn
              (setq child (ende-lock-test--start
                           `(progn
                              (add-to-list 'load-path ,ende-archive-directory)
                              (require 'ende-archive-migrate)
                              (advice-add 'ende-archive-migrate--page :after
                                          (lambda (&rest _) (message "page committed") (sleep-for 60)))
                              (ende-archive-migrate ,file))))
              (ende-lock-test--await child "page committed")
              (signal-process child 'SIGKILL)
              (ende-test--wait-for (lambda () (not (process-live-p child)))))
          (ende-lock-test--stop child))
        (should (file-exists-p part))
        (should-not (file-exists-p ready))
        (should-error (ende-recorder-open-reader part))
        (let ((inode (file-attribute-inode-number (file-attributes part))))
          (ende-archive-migrate file)
          (should (= inode (file-attribute-inode-number (file-attributes ready)))))
        (should (equal digest (ende-archive-migrate-test--digest file)))
        (should (= (file-modes ready) #o600))
        (should-error (ende-archive-migrate file) :type 'user-error)
        (ende-archive-migrate file t)
        (should (equal digest (ende-archive-migrate-test--digest backup)))
        (should (equal (ende-recorder-test--rows "PRAGMA user_version") '((2))))
        (should (equal (ende-recorder-test--rows "SELECT rowid FROM runs WHERE id='here'") '((23))))
        (should (equal (ende-recorder-test--rows "SELECT seq,time,bytes FROM events JOIN blobs ON payload=hash")
                       (list (list 9 100.25 bytes))))
        (should (equal series (ende-activity-plot-data file "read-file-latency" 100 200)))))))

(ert-deftest ende-archive-migrate/refuse-live-wal-and-divergent-targets ()
  (ende-recorder-test--with-archive
    (let* ((ende-recorder--new-version 1) (ende-dev-recording-enabled nil)
           (file ende-dev-database-file) (ready (concat file ".v2")))
      (ende-activity-plot-test--tools)
      (let ((db (sqlite-open file)))
        (unwind-protect
            (progn
              (sqlite-execute db "UPDATE tools SET name='committed'")
              (should-error (ende-archive-migrate file) :type 'user-error)
              (should (file-exists-p (concat file "-wal")))
              (should-not (file-exists-p ready)))
          (sqlite-close db)))
      (ende-archive-migrate file)
      (let ((digest (ende-archive-migrate-test--digest file)))
        (dolist (sql '("UPDATE tools SET name='different'" "UPDATE tools SET name='committed'; DELETE FROM parts"))
          (ende-recorder--transaction ready (lambda (db) (sqlite-execute-batch db sql)))
          (should-error (ende-archive-migrate file t))
          (should-not (file-exists-p (concat file ".v1")))
          (should (equal digest (ende-archive-migrate-test--digest file))))))))

(provide 'ende-archive-migrate-test)
;;; ende-archive-migrate-test.el ends here
