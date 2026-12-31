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

(ert-deftest ende-analytics/tool-outcomes-availability-usage-and-recovery ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'chat nil "/game/"))
           (profile '(:api openai-responses :model "small"
                      :tool-definitions (((:function (:name . "read_file"))) ((:function (:name . "ignored"))))))
           (turn (ende-recorder--begin run '(("user" . "private query")) profile nil))
           (cmd "run_sandbox_command") (args "{\"command\":\"private command\"}")
           (pass "{\"ok\":true,\"result\":{\"exit_code\":0}}"))
      (ende-recorder-retry turn "HTTP 429")
      (ende-recorder-settle turn t (list :content "private answer" :usage
                                        (ende-protocol-json-read-string
                                         "{\"input_tokens\":40,\"output_tokens\":9,\"input_tokens_details\":{\"cached_tokens\":32}}")))
      (cl-flet ((call (name arguments reply &optional failure)
                  (ende-recorder-finish-tool (ende-recorder-start-tool turn "duplicate" name arguments) reply failure)))
        (call cmd args "{\"ok\":true,\"result\":{\"exit_code\":2,\"stdout_truncated\":true}}")
        (call cmd "{}" pass)
        (call "edit_file" "{\"path\":\"bad.gd\"}" "{\"ok\":false}" "anchor was not found")
        (call "read_file" "{}" "{\"ok\":false,\"error\":\"Browse metadata exceeds byte limit\"}")
        (call "read_file" "{}" (concat "{\"ok\":true,\"result\":{\"path\":\"a.gd\",\"source_version\":\"v1\",\"start_line\":4,"
                                          "\"end_line\":6,\"content\":\"private reply λ\",\"truncated\":false}}"))
        (call cmd args pass)
        (call "other" "not json" "non-JSON media"))
      (ende-recorder-start-tool turn "unfinished" "other" "{}")
      (ende-recorder-settle (ende-recorder--begin run nil '(:api anthropic-messages) nil) t
                            '(:usage (:input_tokens 5 :cache_read_input_tokens 10 :cache_creation_input_tokens 2)))
      (ende-recorder-test--await)
      (ende-recorder--transaction
       ende-dev-database-file
       (lambda (db) (sqlite-execute db "UPDATE tools SET started=rowid*2,finished=CASE WHEN finished IS NOT NULL THEN rowid*2+1 END")))
      (let ((path (ende-analytics-rebuild ende-dev-database-file)))
        (cl-flet ((rows (sql) (ende-analytics-test--rows path sql)))
          (should (equal (rows "SELECT name FROM tool_availability ORDER BY name") '(("ignored") ("read_file"))))
          (should (equal (rows "SELECT input_tokens,output_tokens,cached_tokens,cache_write_tokens FROM usage ORDER BY attempt")
                         '((40 9 32 nil) (17 nil 10 2))))
          (should (equal (rows "SELECT count(*),count(status),count(reply_ok) FROM tool_activity WHERE project='/game/' AND model='small'")
                         '((8 7 6))))
          (should (equal (rows "SELECT source,category FROM errors ORDER BY source")
                         '(("process" "command_failed") ("provider" "rate_limit") ("reply" "size_limit") ("tool" "edit_context"))))
          (should (equal (rows "SELECT status,reply_ok,operation_ok,exit_code,truncated,duration_ms FROM tool_activity WHERE exit_code=2")
                         '(("succeeded" 1 0 2 1 1000.0))))
          (should (equal (rows "SELECT recovery_seconds FROM verification WHERE operation_ok=0") '((10.0))))
          (should (equal (rows "SELECT path,version,start_line,end_line FROM file_access ORDER BY path")
                         '(("a.gd" "v1" 4 6) ("bad.gd" nil nil nil))))
          (should (equal (rows "SELECT next_tool FROM tool_sequences WHERE name='edit_file'") '(("read_file"))))
          (with-temp-buffer
            (insert-file-contents-literally path)
            (should-not (search-forward "private " nil t))))))))

(ert-deftest ende-analytics/first-sent-exact-unambiguous-results ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'chat nil nil))
           (other (ende-recorder-start-run 2 'agent nil nil))
           (source (ende-recorder--begin run nil nil nil))
           (body "{\"input\":[{\"type\":\"function_call_output\",\"call_id\":\"a\",\"output\":\"λ\"}]}"))
      (dolist (id '("a" "b" "c" "duplicate" "duplicate" "missing" "ambiguous"))
        (ende-recorder-finish-tool (ende-recorder-start-tool source id id "{}") "λ" nil))
      (cl-flet ((send (owner api text &optional unsent)
                  (let ((turn (ende-recorder--begin owner nil (list :api api) nil)))
                    (ende-recorder-prepared turn (encode-coding-string text 'utf-8-unix) nil nil)
                    (unless unsent (ende-recorder-delivered turn)))))
        (send other 'openai-responses body)
        (send run 'openai-responses body t)
        (send run 'openai-responses
              (concat "{\"input\":[{\"type\":\"function_call_output\",\"call_id\":\"a\",\"output\":\"wrong\"},"
                      "{\"type\":\"function_call_output\",\"call_id\":\"duplicate\",\"output\":\"λ\"},"
                      "{\"type\":\"function_call_output\",\"call_id\":\"ambiguous\",\"output\":\"λ\"},"
                      "{\"type\":\"function_call_output\",\"call_id\":\"ambiguous\",\"output\":\"other\"}]}"))
        (send run 'openai-responses body)
        (send run 'openai-responses body)
        (send run 'openai-chat-completions "{\"messages\":[{\"role\":\"tool\",\"tool_call_id\":\"b\",\"content\":\"λ\"}]}")
        (send run 'anthropic-messages
              "{\"messages\":[{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"c\",\"content\":\"λ\"}]}]}"))
      (ende-recorder-test--await)
      (should (equal (ende-analytics-test--rows
                      (ende-analytics-rebuild ende-dev-database-file)
                      "SELECT t.name,q.ordinal,d.event FROM deliveries d JOIN tool_calls t ON d.call=t.id
                         JOIN attempts a ON d.attempt=a.id JOIN requests q ON q.id=a.request ORDER BY d.event")
                     '(("a" 4 3) ("b" 6 5) ("c" 7 6)))))))

(ert-deftest ende-analytics/consumed-guidance-and-compaction-boundaries ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'agent nil nil))
           (job (ende--make-job :type 'agent :state 'queued :recording run))
           (before '(("user" . "topic") ("tool" . "λ") ("tool" . "λ") ("assistant" . "removed")))
           (after '(("user" . "summary") ("tool" . "λ") ("tool" . "λ"))))
      (ende-recorder--begin run before nil nil)
      (ende-queue-add-guidance job "λ")
      (ende-queue-add-guidance job "more")
      (should (equal (ende-job-take-pending-guidance job) '("λ" "more")))
      (should-not (ende-job-take-pending-guidance job))
      (ende-recorder--begin run before '(:request-phase compact) nil)
      (ende-recorder--begin run after nil nil)
      (ende-queue-add-guidance job "not consumed")
      (ende-recorder--begin run after '(:request-phase compact) nil)
      (should (equal (ende-recorder-test--rows
                      "SELECT CAST(bytes AS TEXT) FROM guidance JOIN blobs ON payload=hash ORDER BY seq")
                     '(("λ") ("more"))))
      (let ((path (ende-analytics-rebuild ende-dev-database-file)))
        (should (equal (ende-analytics-test--rows path "SELECT after_ordinal,bytes FROM interventions ORDER BY seq")
                       '((1 2) (1 4))))
        (should (equal (ende-analytics-test--rows path "SELECT input_messages,next_messages,shared_distinct_payloads
                                                        FROM compactions ORDER BY ordinal")
                       '((4 3 1) (3 nil nil))))))))

(provide 'ende-analytics-test)
;;; ende-analytics-test.el ends here
