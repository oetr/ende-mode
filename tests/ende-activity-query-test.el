;;; ende-activity-query-test.el --- Activity SQL and batch command tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Use only the temporary, multi-project recorder fixture.  No user archive.
;;; Code:

(require 'ende-activity-plot-test)
(require 'ende-activity-query)
(require 'ende-analytics)

(defun ende-activity-query-test--sql (sql &optional params)
  "Run SQL with bound PARAMS on the current fixture; decode the whole result."
  (json-parse-string (ende-archive-query ende-dev-database-file sql params)
                     :object-type 'plist :null-object nil))

(defun ende-activity-query-test--batch (expected &rest args)
  "Run host Emacs with ARGS under the fixture HOME and return its output.
Fail unless the process exits with EXPECTED."
  (let ((default-directory (expand-file-name "../" (file-name-directory (locate-library "ende-activity-plot"))))
        (coding-system-for-read 'utf-8-unix))
    (with-temp-buffer
      (let ((code (apply #'call-process (expand-file-name invocation-name invocation-directory) nil '(t t) nil
                         "-Q" "--batch" "-L" "lisp" "-l" ".agents/skills/activity-plot/ende-activity-query.el"
                         "-f" "ende-activity-query-batch" args)))
        (unless (equal expected code) (ert-fail (list :exit code :output (buffer-string))))
        (buffer-string)))))

(ert-deftest ende-activity-query/pinned-command-plots-the-whole-archive ()
  (ende-recorder-test--with-archive
    (let ((process-environment (copy-sequence process-environment))
          (user-emacs-directory (expand-file-name ".emacs.d/" dir)))
      (setenv "HOME" dir)
      (setenv "XDG_CONFIG_HOME" (expand-file-name ".config" dir))
      (make-directory user-emacs-directory)
      (setq ende-dev-database-file (expand-file-name "ende/activity.sqlite3" user-emacs-directory))
      (should (string-search "No local Ende activity archive" (ende-activity-query-test--batch 1 "svg" "tool-durations")))
      (should-not (file-exists-p ende-dev-database-file))
      (ende-activity-plot-test--tools)
      (let* ((svg (ende-activity-query-test--batch 0 "svg" "tool-durations"))
             (root (ende-activity-plot-test--document svg))
             (labels (mapcar #'caddr (dom-by-tag root 'text)))
             (bars (dom-by-class root "bar"))
             (json (ende-activity-query-test--batch 0 "data" "tool-durations")))
        (should (string-search (secure-hash 'sha256 (encode-coding-string json 'utf-8-unix)) svg))
        (dolist (label '("Tool-call durations" "All projects · all recorded time" "9 timed · 1 unfinished · 1 invalid"
                         "0 ms" "1 min or more" "Tool executions per duration band"))
          (should (member label labels)))
        ;; Counts 2,0,3,3,0,1 on a 0–5 axis, all measured from the same x.
        (should (cl-every (lambda (b) (equal (dom-attr b 'x) "16")) bars))
        (should (equal (mapcar (lambda (b) (string-to-number (dom-attr b 'width))) bars)
                       '(160.0 0.0 240.0 240.0 0.0 80.0))))
      (should (equal (json-parse-string (ende-activity-query-test--batch
                                         0 "sql" "SELECT count(*) AS n FROM tools WHERE name=?" "[\"read_file\"]")
                                        :object-type 'plist)
                     '(:columns ["n"] :rows [[10]])))
      (let ((failure (ende-activity-query-test--batch 1 "sql" "SELECT 'first' AS s UNION ALL SELECT x'41'")))
        (should (string-search "raw BLOB" failure))
        (should-not (string-search "{\"columns\":" failure)))
      (ende-recorder--transaction ende-dev-database-file
                                  (lambda (db) (sqlite-execute db "UPDATE tools SET finished=NULL WHERE finished>=started")))
      (should (string-search "No plottable tool durations: 10 unfinished · 1 invalid"
                             (ende-activity-query-test--batch 1 "svg" "tool-durations"))))))

(ert-deftest ende-activity-query/joins-parameters-and-live-wal ()
  (ende-recorder-test--with-archive
    (setq ende-dev-database-file (expand-file-name "é#?% archive.sqlite" dir))
    (ende-activity-plot-test--tools)
    (let ((writer (sqlite-open ende-dev-database-file)))
      (unwind-protect
          (progn
            (sqlite-execute writer "UPDATE runs SET directory='/café/' WHERE id='here'")
            (should (> (file-attribute-size (file-attributes (concat ende-dev-database-file "-wal"))) 0))
            (should (equal (ende-activity-query-test--sql
                            "WITH calls AS (SELECT r.directory, t.name FROM tools t
                               JOIN attempts a ON t.attempt=a.id JOIN requests q ON a.request=q.id
                               JOIN runs r ON q.run=r.id)
                             SELECT directory,count(*) AS n FROM calls WHERE name=? GROUP BY 1 ORDER BY 1"
                            ["read_file"])
                           '(:columns ["directory" "n"] :rows [["/café/" 9] ["/elsewhere/" 1]])))
            (should (equal (ende-activity-query-test--sql
                            "SELECT ? AS s,? AS n,? AS f,? AS yes,? AS no,? AS missing"
                            ["α;β'\0γ" 9223372036854775807 1.25 t :false :null])
                           '(:columns ["s" "n" "f" "yes" "no" "missing"]
                                      :rows [["α;β'\0γ" 9223372036854775807 1.25 1 0 nil]])))
            (dolist (params '([] [1 2] [[1]] "not an array"))
              (should-error (ende-activity-query-test--sql "SELECT ?" params) :type 'user-error))
            (should (equal (ende-activity-query-test--sql "SELECT id FROM tools WHERE 0")
                           '(:columns ["id"] :rows []))))
        (sqlite-close writer)))))

(ert-deftest ende-activity-query/utf8-limits-include-json-escaping ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let* ((prefix "SELECT 1 AS x --")
           (sql (concat prefix (make-string (/ (- 32768 (length prefix)) 2) ?λ))))
      (should (equal (plist-get (ende-activity-query-test--sql sql) :rows) [[1]]))
      (should-error (ende-activity-query-test--sql (concat sql "x")) :type 'user-error))
    ;; Both λ and each escaped quote occupy two UTF-8 bytes.
    (let* ((envelope "{\"columns\":[\"x\"],\"rows\":[[\"\"]]}\n")
           (text (concat "λ" (make-string (1- (/ (- 32768 (length envelope)) 2)) ?\"))))
      (should (equal (plist-get (ende-activity-query-test--sql "SELECT ? AS x" (vector text)) :rows)
                     (vector (vector text))))
      (should-error (ende-activity-query-test--sql "SELECT ? AS x" (vector (concat text "x"))) :type 'user-error))))

(ert-deftest ende-activity-query/joins-verified-analytics-and-archive-payloads ()
  (dolist (version '(1 2 3))
    (ende-recorder-test--with-archive
      (setq ende-dev-database-file (expand-file-name "é#?% archive.sqlite" dir))
      (let ((ende-recorder--new-version version)) (ende-activity-plot-test--tools))
      (should (equal (ende-analytics-query
                      ende-dev-database-file
                      "SELECT a.project,CAST(b.bytes AS TEXT) AS reply FROM analytics.tool_activity a
                         JOIN main.tools t ON t.id=a.execution JOIN main.blobs b ON t.result=b.hash
                        WHERE t.id=?" ["f"] dir)
                     '(:columns ["project" "reply"] :rows [["/here/" "not-json"]])))
      ;; The skill's pinned archive-only command never gains a second input.
      (should-error (ende-activity-query-test--sql "SELECT * FROM analytics.origin") :type 'user-error))))

(ert-deftest ende-activity-query/only-the-matching-read-only-attachment ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let ((path (ende-analytics-rebuild ende-dev-database-file)))
      (cl-flet ((query (sql) (ende-analytics-query ende-dev-database-file sql nil nil)))
        (dolist (sql '("DELETE FROM analytics.tool_calls" "DETACH analytics"
                       "ATTACH DATABASE ':memory:' AS other" "PRAGMA analytics.user_version=7"))
          (should (string-match-p "not authorized" (error-message-string (should-error (query sql))))))
        (should (equal (plist-get (query "SELECT count(*) FROM analytics.tool_activity") :rows) [[11]]))
        (let ((db (sqlite-open path)))
          (unwind-protect (sqlite-execute db "UPDATE origin SET archive='unrelated'") (sqlite-close db)))
        (should-error (query "SELECT * FROM analytics.origin") :type 'user-error)))))

(ert-deftest ende-activity-query/denies-side-effects-and-incomplete-results ()
  (ende-recorder-test--with-archive
    (ende-activity-plot-test--tools)
    (let ((other (expand-file-name "other.sqlite" dir)))
      (pcase-dolist (`(,sql ,reason)
                     `(("DELETE FROM tools" "authorized")
                       ("WITH c AS (SELECT 1) UPDATE tools SET name='no' WHERE (SELECT * FROM c)" "authorized")
                       ("PRAGMA query_only=OFF" "authorized")
                       (,(format "ATTACH DATABASE '%s' AS other" other) "authorized")
                       ("CREATE TEMP TABLE scratch(x)" "authorized")
                       ("SELECT load_extension('not-loaded')" "authorized")
                       ("SELECT * FROM pragma_function_list" "authorized\\|prohibited\\|vtable constructor failed")
                       ("SELECT 1; SELECT 2" "one statement")
                       ("SELECT bytes FROM blobs LIMIT 1" "raw BLOB")
                       ("SELECT 1 UNION ALL SELECT abs(-9223372036854775808)" "integer overflow")
                       ("WITH RECURSIVE n(i) AS (VALUES(0) UNION ALL SELECT i+1 FROM n WHERE i<500) SELECT i FROM n" "500 rows")
                       ("SELECT printf('%040000d', 1)" "32768 bytes")))
        (let ((err (should-error (ende-activity-query-test--sql sql) :type 'user-error)))
          (should (string-match-p reason (error-message-string err)))
          (should-not (string-search "{\"columns\":" (error-message-string err)))))
      (should-not (file-exists-p other))
      (should (equal (plist-get (ende-activity-query-test--sql "SELECT count(*) FROM tools") :rows) [[11]])))))

(ert-deftest ende-activity-query/identical-analysis-and-only-the-fixed-view ()
  (let (results)
    (dolist (version '(1 2 3))
      (ende-recorder-test--with-archive
        (let ((ende-recorder--new-version version)) (ende-activity-plot-test--tools))
        (push (list (ende-activity-query-test--sql
                     "SELECT t.id,length(bytes),CAST(bytes AS TEXT) FROM tools t JOIN blobs ON hash=t.result ORDER BY t.id")
                    (ende-activity-plot-data ende-dev-database-file "read-file-latency" 100 200)) results)
        (when (>= version 2)
          ;; A caller's CTE can report the same source name as the verified view.
          (dolist (sql '("SELECT ende_unpack(1,2,3,4,5,6,7,8)"
                         "WITH blobs AS (SELECT ENDE_UNPACK(1,2,3,4,5,6,7,8)) SELECT * FROM blobs"))
            (should (string-match-p "not authorized" (error-message-string
                                                     (should-error (ende-activity-query-test--sql sql) :type 'user-error)))))
          (ende-recorder--transaction
           ende-dev-database-file (lambda (db)
                                    (sqlite-execute db "DROP VIEW blobs")
                                    (sqlite-execute db "CREATE VIEW blobs AS SELECT id AS hash,status AS bytes FROM tools")))
          (should-error (ende-activity-query-test--sql "SELECT count(*) FROM blobs") :type 'user-error))))
    (should (cl-every (lambda (result) (equal (car results) result)) (cdr results)))))

(ert-deftest ende-activity-query/identical-message-joins-and-only-the-fixed-view ()
  (dolist (version '(1 2 3))
    (ende-recorder-test--with-archive
      (let* ((ende-recorder--new-version version)
             (run (ende-recorder-start-run 1 'chat nil nil)))
        (ende-recorder--begin run '(("user" . "λ")) nil nil)
        (ende-recorder-settle (ende-recorder--begin run '(("user" . "λ") ("tool" . "tail")) nil nil) t "reply")
        (ende-recorder-test--await))
      (should (equal (ende-recorder-test--rows "PRAGMA user_version") (list (list version))))
      (should (equal (plist-get (ende-activity-query-test--sql
                                 "SELECT q.ordinal,m.direction,m.ordinal,m.role,length(b.bytes)
                                    FROM messages m JOIN requests q ON q.id=m.request JOIN blobs b ON b.hash=m.content
                                   ORDER BY q.ordinal,m.direction,m.ordinal") :rows)
                     [[1 "input" 0 "user" 2] [2 "input" 0 "user" 2]
                      [2 "input" 1 "tool" 4] [2 "output" 0 "assistant" 5]]))
      (when (= version 3)
        (ende-recorder--transaction
         ende-dev-database-file (lambda (db)
                                  (sqlite-execute db "DROP VIEW messages")
                                  (sqlite-execute db "CREATE VIEW messages AS SELECT * FROM message_rows")))
        (should-error (ende-activity-query-test--sql "SELECT count(*) FROM messages") :type 'user-error)))))

(ert-deftest ende-activity-query/large-blob-lengths-do-not-need-the-payload ()
  (dolist (version '(1 2 3))
    (ende-recorder-test--with-archive
      (let ((ende-recorder--new-version version))
        (ende-recorder--transaction
         ende-dev-database-file
         (lambda (db)
           (ende-recorder--blob db "abc")
           (let ((hash (ende-recorder--blob db (make-string (* 10 1024 1024) ?x))))
             (sqlite-execute db "INSERT INTO runs(id,started) VALUES('r',1)")
             (sqlite-execute db "INSERT INTO requests(id,run,ordinal,settings,started) VALUES('q','r',1,?,1)"
                             (vector hash))))))
      (should (equal (ende-activity-query-test--sql "SELECT sum(length(bytes)) FROM blobs")
                     '(:columns ["sum(length(bytes))"] :rows [[10485763]])))
      (should (equal (ende-activity-query-test--sql
                      "SELECT count(*), max(LeNgTh(b.\"bytes\")) AS n, 'length(bytes)' AS label
                         FROM requests q JOIN main.blobs b ON q.settings=b.hash
                        WHERE length(/* bytes */ b.bytes)>?" [32])
                     '(:columns ["count(*)" "n" "label"] :rows [[1 10485760 "length(bytes)"]])))
      (should (equal (ende-activity-query-test--sql
                      "WITH RECURSIVE q AS (SELECT settings FROM requests)
                       SELECT LeNgTh(/*x*/[b].`bytes`), length(b.bytes) = ? AS same
                         FROM main.blobs b JOIN q ON hash=q.settings" ["10485760"])
                     '(:columns ["LeNgTh(/*x*/[b].`bytes`)" "same"] :rows [[10485760 0]])))
      (should (equal (ende-activity-query-test--sql
                      "SELECT \"length(bytes)\" FROM (SELECT length(bytes) FROM blobs WHERE hash=?)"
                      (vector (secure-hash 'sha256 "abc")))
                     '(:columns ["length(bytes)"] :rows [[3]])))
      (should (equal (ende-activity-query-test--sql
                      "WITH blobs(bytes) AS (VALUES('abc')) SELECT length(bytes) FROM blobs")
                     '(:columns ["length(bytes)"] :rows [[3]])))
      (should (equal (ende-activity-query-test--sql
                      "SELECT length(bytes) AS n,(SELECT length(bytes) FROM (SELECT 'xx' AS bytes)) AS other
                         FROM blobs WHERE hash=?" (vector (secure-hash 'sha256 "abc")))
                     '(:columns ["n" "other"] :rows [[3 2]])))
      (should-error (ende-activity-query-test--sql "SELECT length(bytes),bytes FROM blobs") :type 'user-error)
      (should-error (ende-activity-query-test--sql "SELECT length(bytes),load_extension(?) FROM blobs" ["x"])
                    :type 'user-error))))

(provide 'ende-activity-query-test)
;;; ende-activity-query-test.el ends here
