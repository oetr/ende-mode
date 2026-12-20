;;; ende-dedup-benchmark-test.el --- Check historical prompt replay -*- lexical-binding: t; -*-

(require 'ert)
(require 'ende-test-storage)
(require 'ende-dedup-benchmark)
(require 'ende-dedup-batch)

(defun ende-dedup-benchmark-test--seed (text)
  (ende-recorder--transaction
   ende-dev-database-file
   (lambda (db)
     (sqlite-execute db "INSERT INTO runs(id,kind,directory,started) VALUES
                         ('a','chat','/secret/',1),('b','agent','/else/',2)")
     (pcase-dolist (`(,id ,run ,ord ,phase ,end ,bodies)
                    `(("one" "a" 1 "work" 11 (,text))
                      ("two" "a" 2 "work" 12 (,text ,text))
                      ("retry" "a" 3 "work" 13 (,text ,text nil))
                      ("compact" "a" 4 "compact" 14 (,text ,text))
                      ("reset" "a" 5 "work" 15 (,text))
                      ("pending" "a" 6 "work" nil (,text ,text))
                      ("other" "b" 1 "work" 11 (,text))
                      ("late" "b" 2 "work" 20 (,text ,text))))
       (sqlite-execute db "INSERT INTO requests(id,run,ordinal,phase,started,finished) VALUES(?,?,?,?,10,?)"
                       (vector id run ord phase end))
       (cl-loop for body in bodies for i from 0 do
                (ende-recorder--message db id "input" i "tool" (ende-recorder--snapshot body)
                                        (and body (ende-recorder--text body))))
       (ende-recorder--message db id "output" 0 "assistant" "output" "not counted"))
     (sqlite-execute db "INSERT INTO attempts(id,request,ordinal,started) VALUES
                         ('t1','retry',1,10),('t2','retry',2,11)"))))

(defun ende-dedup-benchmark-test--variant (data name)
  (seq-find (lambda (row) (equal (plist-get row :variant) name)) (plist-get data :variants)))

(ert-deftest ende-dedup-benchmark-replays-current-prompt-not-run-or-attempt-history ()
  (ende-recorder-test--with-archive
    (let ((text (concat "{\"ok\":true,\"tool\":\"read_file\",\"result\":{\"path\":\"sensitive\",\"content\":\""
                        (make-string 1200 ?λ) "\"}}")))
      (ende-dedup-benchmark-test--seed text)
      (let* ((data (ende-dedup-benchmark-data ende-dev-database-file 10 20))
             (exact (ende-dedup-benchmark-test--variant data "exact"))
             (skills (ende-dedup-benchmark-test--variant data "skills"))
             (summary (json-serialize data :null-object nil)))
        (should (equal (mapcar (lambda (k) (plist-get data k))
                               '(:requests :runs :excluded_unfinished :prefix_reuses
                                 :string_messages :non_string_messages :eligible_messages))
                       '(5 2 2 2 7 1 7)))
        (should (= (plist-get data :original) (* 7 (string-bytes text))))
        (should (= (plist-get exact :copies) 2))
        (should (= (plist-get exact :replacements) 2))
        (should (= (plist-get (plist-get exact :per_request) :benefited) 2))
        (should (= (plist-get (plist-get exact :per_run) :benefited) 1))
        (should (< (plist-get (plist-get exact :per_request) :p50) 0))
        (should (= (plist-get skills :saved) (* -5 (string-bytes ende-dedup-view-instruction))))
        (should (= (plist-get exact :saved) (cl-loop for row across (plist-get exact :net_by_kind) sum (aref row 1))))
        (should-not (string-match-p "sensitive\\|secret\\|λλ" summary))
        (should (= (length (plist-get data :variants)) 7)))
      (let ((filtered (ende-dedup-benchmark-data ende-dev-database-file 10 20 "/else/" #'length "fixture")))
        (should (= (plist-get filtered :original) (length text)))
        (should (equal (plist-get filtered :unit) "tokens"))
        (should (zerop (plist-get (ende-dedup-benchmark-test--variant filtered "general") :copies))))
      (should-error (ende-dedup-benchmark-data ende-dev-database-file 11 20) :type 'user-error))))

(ert-deftest ende-dedup-benchmark-rejects-ambiguous-measurements ()
  (should-error (ende-dedup-benchmark-data nil 10 10) :type 'user-error)
  (should-error (ende-dedup-benchmark-data nil nil nil nil #'length) :type 'user-error)
  (should-error (ende-dedup-benchmark-data nil nil nil nil nil "unknown") :type 'user-error))

(ert-deftest ende-dedup-benchmark-batch-uses-literal-scope-and-explicit-units ()
  (ende-recorder-test--with-archive
    (ende-dedup-benchmark-test--seed "λ")
    (let ((process-environment (copy-sequence process-environment)))
      (setenv "DEDUP_FROM" "10") (setenv "DEDUP_UNTIL" "20")
      (setenv "DEDUP_DIRECTORY" "/else/") (setenv "DEDUP_TOKENIZER" "")
      (let ((data (ende-dedup-batch--data)))
        (should (equal (plist-get data :unit) "utf8_bytes"))
        (should (= (plist-get data :original) 2))
        (should (= (plist-get data :requests) 1)))
      (setenv "DEDUP_TOKENIZER" "unrecognized")
      (should-error (ende-dedup-batch--data) :type 'user-error)
      (setenv "DEDUP_FROM" "10.5")
      (should-error (ende-dedup-batch--option "DEDUP_FROM" t) :type 'user-error))))

(provide 'ende-dedup-benchmark-test)
;;; ende-dedup-benchmark-test.el ends here
