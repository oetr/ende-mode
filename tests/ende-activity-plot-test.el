;;; ende-activity-plot-test.el --- Recorded activity plot fixtures -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Real archive tables, fixed times, no user archive or display required.
;;; Code:

(require 'ert)
(require 'ende-test-storage)
(require 'ende-activity-plot)

(defun ende-activity-plot-test--tools ()
  "Seed two run directories and an explicit set of tool executions."
  (ende-recorder--transaction
   ende-dev-database-file
   (lambda (db)
     (dolist (run '("here" "elsewhere"))
       (sqlite-execute db "INSERT INTO runs(id,directory,started) VALUES(?,?,90)"
                       (vector run (concat "/" run "/")))
       (sqlite-execute db "INSERT INTO requests(id,run,ordinal,started) VALUES(?,?,1,95)" (vector run run))
       (sqlite-execute db "INSERT INTO attempts(id,request,ordinal,started) VALUES(?,?,1,95)" (vector run run)))
     (let ((args (ende-recorder--blob db "{}")))
       (pcase-dolist (`(,id ,run ,name ,start ,end ,reply)
                      '(("a" "here" "read_file" 100 100.5 "{\"ok\":true,\"result\":{\"content\":\"éé\"}}")
                        ("b" "here" "read_file" 110 110.125 "{\"ok\":true,\"result\":{\"content\":\"abcd\"}}")
                        ("c" "here" "read_file" 120 nil nil)
                        ("d" "here" "read_buffer" 130 130.75 "{\"ok\":true,\"result\":{\"content\":\"x\\u0000y\"}}")
                        ("e" "here" "read_file" 131 132 "{\"ok\":false,\"error\":\"result too large\"}")
                        ("f" "here" "read_file" 133 134 "not-json")
                        ("g" "here" "read_file" 135 200 "{\"ok\":true,\"result\":{\"content\":\"later\"}}")
                        ("h" "here" "read_file" 99 100 "{}") ("i" "here" "read_file" 200 200 "{}")
                        ("j" "elsewhere" "read_file" 140 140 "{\"ok\":true,\"result\":{\"content\":\"\"}}")
                        ("k" "here" "read_file" 141 140 "{}")))
         ;; A shared provider ID is not a single execution; envelope `ok'
         ;; can disagree with recorder status (e.g. the byte-limit reply).
         (sqlite-execute db "INSERT INTO tools(id,attempt,provider_id,name,started,finished,arguments,result,status)
                             VALUES(?,?,'same',?,?,?,?,?,?)"
                         (vector id run name start end args
                                 (and reply (ende-recorder--blob db (ende-recorder--text reply)))
                                 (and end "succeeded"))))))))

(ert-deftest ende-activity-plot/series-match-tool-rows ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (cl-flet ((series (recipe &optional directory)
                (ende-activity-plot-data ende-dev-database-file recipe 100 200 directory)))
      (let ((disk (series "read-file-latency" "/here/")))
        (should (equal (plist-get disk :rows) [["a" 4 500.0] ["b" 4 125.0]]))
        (should (equal (mapcar (lambda (k) (plist-get disk k)) '(:unfinished :failed :unusable)) '(2 1 2))))
      (should (equal (plist-get (series "read-buffer-latency" "/here/") :rows) [["d" 3 750.0]]))
      (should (equal (plist-get (series "read-file-latency" "/elsewhere/") :rows) [["j" 0 0.0]]))
      (should (equal (plist-get (series "tool-calls" "/here/") :rows) [["read_file" 7] ["read_buffer" 1]]))
      (should (equal (plist-get (series "tool-calls") :rows) [["read_file" 8] ["read_buffer" 1]]))
      (should (equal (plist-get (series "tool-calls" "/absent/") :rows) []))
      (let ((ende-activity-plot--read-limit 1) (select (symbol-function 'sqlite-select)) queries)
        (cl-letf (((symbol-function 'sqlite-select)
                   (lambda (db sql &rest more) (push sql queries) (apply select db sql more))))
          (should-error (series "read-file-latency" "/here/") :type 'user-error))
        (should-not (seq-some (lambda (sql) (string-search "blobs" sql)) queries))))))

(ert-deftest ende-activity-plot/durations-cover-all-recorded-executions ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let ((series (ende-activity-plot-data ende-dev-database-file "tool-durations")))
      ;; 0, 0, 125, 500, 750, 1000, 1000, 1000, 65000 ms, including the
      ;; failed reply and both run directories. All provider call IDs coincide.
      (should (equal (plist-get series :rows)
                     [["0 ms" 2] ["Over 0, under 100 ms" 0] ["100 ms to under 1 s" 3]
                      ["1 s to under 10 s" 3] ["10 s to under 1 min" 0] ["1 min or more" 1]]))
      (should (= (plist-get series :unfinished) 1))
      (should (= (plist-get series :invalid) 1)))
    (should-error (ende-activity-plot-data ende-dev-database-file "tool-durations" 100 200)
                  :type 'user-error)
    (ende-recorder--transaction
     ende-dev-database-file
     (lambda (db)
       (sqlite-execute db "UPDATE tools SET started=0, finished=CASE id
                             WHEN 'a' THEN .099 WHEN 'b' THEN .1 WHEN 'd' THEN 10 WHEN 'g' THEN 60
                             WHEN 'e' THEN 'bad clock' WHEN 'f' THEN 1e999 END")))
    (let ((series (ende-activity-plot-data ende-dev-database-file "tool-durations")))
      (should (equal (seq-map (lambda (r) (aref r 1)) (plist-get series :rows)) '(0 1 1 0 1 1)))
      (should (= (plist-get series :unfinished) 5))
      (should (= (plist-get series :invalid) 2)))))

(ert-deftest ende-activity-plot/retries-count-logical-requests-at-cutoff ()
  (ende-recorder-test--with-archive
    (ende-recorder--transaction
     ende-dev-database-file
     (lambda (db)
       (sqlite-execute db "INSERT INTO runs(id,directory,started) VALUES('run','/here/',1)")
       (cl-loop for statuses in '(("succeeded") ("failed") ("failed" "succeeded")
                                  ("failed" "failed" "failed") ("failed" nil) ("failed" "later"))
                for n from 1 for request = (number-to-string n) do
                (sqlite-execute db "INSERT INTO requests(id,run,ordinal,started) VALUES(?,'run',?,100)"
                                (vector request n))
                (cl-loop for status in statuses for ord from 1 do
                         (sqlite-execute db "INSERT INTO attempts(id,request,ordinal,started,finished,status)
                                             VALUES(?,?,?,?,?,?)"
                                         (vector (format "%s.%s" n ord) request ord (+ 108 (* 2 ord))
                                                 (and status (if (equal status "later") 200 (+ 109 (* 2 ord))))
                                                 (if (equal status "later") "succeeded" status)))))))
    (should (equal (plist-get (ende-activity-plot-data ende-dev-database-file "retry-outcomes" 100 200) :rows)
                   [["Failed after retry" 1] ["Not retried" 1] ["Recovered" 1] ["Unfinished or unknown" 2]]))))

(ert-deftest ende-activity-plot/refuses-missing-and-foreign-archives ()
  (ende-recorder-test--with-archive
    (let ((read-it (lambda () (ende-activity-plot-data ende-dev-database-file "tool-calls" 1 2))))
      (should-error (funcall read-it) :type 'user-error)
      (should-not (file-exists-p ende-dev-database-file))
      (let ((db (sqlite-open ende-dev-database-file)))
        (unwind-protect (sqlite-execute db "CREATE TABLE unrelated(note)") (sqlite-close db)))
      (set-file-modes ende-dev-database-file #o600)
      (should-error (funcall read-it))
      (let ((db (sqlite-open)))
        (unwind-protect
            (progn (ende-activity-plot--attach db ende-dev-database-file)
                   (should (equal (sqlite-select db "SELECT name FROM archive.sqlite_schema") '(("unrelated")))))
          (sqlite-close db))))))

(ert-deftest ende-activity-plot/read-only-attachment-sees-committed-wal ()
  (ende-recorder-test--with-archive
    (setq ende-dev-database-file (expand-file-name "é %23#?.sqlite" dir))
    (ende-activity-plot-test--tools)
    (let ((writer (sqlite-open ende-dev-database-file)) (reader (sqlite-open)))
      (unwind-protect
          (progn
            (sqlite-execute writer "UPDATE tools SET name='changed' WHERE id='d'")
            (should (> (file-attribute-size (file-attributes (concat ende-dev-database-file "-wal"))) 0))
            (ende-activity-plot--attach reader ende-dev-database-file)
            (should-error (sqlite-execute reader "UPDATE archive.tools SET name='wrong' WHERE id='d'") :type 'sqlite-error)
            (should (equal (plist-get (ende-activity-plot-data ende-dev-database-file "tool-calls" 100 200 "/here/") :rows)
                           [["read_file" 7] ["changed" 1]])))
        (sqlite-close reader)
        (sqlite-close writer)))))

(defun ende-activity-plot-test--document (svg)
  "Parse SVG through the actual artifact reader."
  (ende-artifact--svg (encode-coding-string svg 'utf-8-unix)))

(ert-deftest ende-activity-plot/marks-match-source-with-linear-domains ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let* ((data (ende-activity-plot-data ende-dev-database-file "read-file-latency" 100 200 "/here/"))
           (svg (ende-activity-plot-svg data)) (root (ende-activity-plot-test--document svg))
           (points (dom-by-tag root 'circle)) (labels (mapcar #'caddr (dom-by-tag root 'text))))
      ;; The two four-byte returns sit at 4/5 along [72,408]. Times of
      ;; 500 and 125 ms sit at 1 and 1/4 of the way up [232,88].
      (should (equal (mapcar (lambda (p) (string-to-number (dom-attr p 'cx))) points) '(340.8 340.8)))
      (should (equal (mapcar (lambda (p) (string-to-number (dom-attr p 'cy))) points) '(88.0 196.0)))
      (dolist (label '("500" "5" "0" "2 plotted · 2 unfinished · 1 failed · 2 unusable")) (should (member label labels)))
      (should (equal svg (ende-activity-plot-svg (ende-activity-plot-data ende-dev-database-file "read-file-latency" 100 200 "/here/"))))
      (should-error (ende-activity-plot-svg data 3 1000) :type 'user-error)
      (let ((locked (dom-by-tag (ende-activity-plot-test--document (ende-activity-plot-svg data 8 1000)) 'circle)))
        (should (equal (mapcar (lambda (p) (dom-attr p 'cx)) locked) '("240.0" "240.0")))
        (should (equal (mapcar (lambda (p) (dom-attr p 'cy)) locked) '("160.0" "214.0")))))
    (let* ((data (ende-activity-plot-data ende-dev-database-file "tool-calls" 100 200 "/here/"))
           (root (ende-activity-plot-test--document (ende-activity-plot-svg data)))
           (bars (dom-by-class root "bar")) (labels (mapcar #'caddr (dom-by-tag root 'text))))
      (should (equal (mapcar (lambda (b) (dom-attr b 'x)) bars) '("16" "16")))
      ;; Seven disk calls, one buffer call, axis 0–10, available width 400.
      (should (equal (mapcar (lambda (b) (string-to-number (dom-attr b 'width))) bars) '(280.0 40.0)))
      (dolist (label '("7" "1" "0" "10" "8 calls · 2 of 2 tools shown")) (should (member label labels))))))

(ert-deftest ende-activity-plot/zero-empty-and-ranked-tail ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let* ((data (ende-activity-plot-data ende-dev-database-file "read-file-latency" 100 200 "/elsewhere/"))
           (point (car (dom-by-tag (ende-activity-plot-test--document (ende-activity-plot-svg data)) 'circle))))
      (should (= (string-to-number (dom-attr point 'cx)) 72))
      (should (= (string-to-number (dom-attr point 'cy)) 232)))
    (should-error (ende-activity-plot-svg (ende-activity-plot-data ende-dev-database-file "tool-calls" 1 2)) :type 'user-error)
    (let* ((series '(:version 1 :recipe "tool-calls" :from 1 :until 2 :directory nil
                     :rows [["<a&b>" 7] ["b" 6] ["c" 5] ["d" 4] ["e" 3] ["f" 2] ["g" 1]]))
           (root (ende-activity-plot-test--document (ende-activity-plot-svg series)))
           (labels (mapcar #'caddr (dom-by-tag root 'text))))
      (should (member "28 calls · 6 of 7 tools shown" labels))
      (should (member "<a&b>" labels))
      (should-not (member "g" labels))
      (should (= (length (dom-by-class root "bar")) 6)))))

(ert-deftest ende-activity-plot/batch-output-replays-without-archive ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (ende-recorder--transaction ende-dev-database-file
                                (lambda (db) (sqlite-execute db "UPDATE runs SET directory='/café/' WHERE id='here'")))
    (cl-flet ((invoke (&rest args)
                (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (let ((coding-system-for-read 'no-conversion))
                    (should (zerop (apply #'call-process
                                          (expand-file-name invocation-name invocation-directory) nil t nil "-Q" "--batch"
                                          "-L" (file-name-directory (locate-library "ende-activity-plot"))
                                          "-l" "ende-activity-plot" "-f" "ende-activity-plot-batch" args))))
                  (buffer-string))))
      (let* ((args (list ende-dev-database-file "read-file-latency" "100" "200" "/café/"))
             (json (apply #'invoke "data" args)) (svg (apply #'invoke "svg" args))
             (file (expand-file-name "series.json" dir)))
        (should-not (string-search "abcd" json))
        (should (string-search (encode-coding-string "\"directory\":\"/café/\"" 'utf-8-unix) json))
        (should (string-search (secure-hash 'sha256 json) svg)) ; includes the final LF
        (let ((coding-system-for-write 'no-conversion))
          (with-temp-file file (set-buffer-multibyte nil) (insert json)))
        (delete-file ende-dev-database-file)
        (should (equal svg (invoke "replay" file)))
        (let ((series (json-parse-string (decode-coding-string json 'utf-8-unix) :object-type 'plist :null-object nil)))
          (should (equal (decode-coding-string (invoke "replay" file "8" "1000") 'utf-8-unix)
                         (concat (ende-activity-plot-svg series 8 1000) "\n"))))))))

(provide 'ende-activity-plot-test)
;;; ende-activity-plot-test.el ends here
