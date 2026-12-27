;;; ende-chat-tools-test.el --- Chat tool tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: lisp, tools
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

;; Tests for chat tools.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)

(ert-deftest ende-test/chat-and-agents-share-guidance-after-reload ()
  (let ((ende-agent--tool-guidance "")
        (ende-agent--implementation-guidance "")
        (ende-agent--delegation-guidance "")
        (ende-agent--system-prompt "")
        (ende-chat--system ""))
    (ende-reload)
    (should-not (string-empty-p ende-agent--tool-guidance))
    (should-not (string-empty-p ende-agent--implementation-guidance))
    (should-not (string-empty-p ende-agent--delegation-guidance))
    (with-temp-buffer
      (org-mode)
      (dolist (prompt (list (ende-chat--system-prompt
                            (ende-chat--build-document))
                           ende-agent--system-prompt))
        (dolist (guidance (list ende-agent--tool-guidance
                               ende-agent--implementation-guidance
                               ende-agent--delegation-guidance))
          (should (string-match-p (regexp-quote guidance) prompt)))))))

(ert-deftest ende-test/chat-completions-tool-diagnostics-cover-local-and-openrouter ()
  (should (eq ende-tool-diagnostics t))
  (let* ((definition
          (cl-find-if
           (lambda (candidate)
             (equal (alist-get :name (alist-get :function candidate))
                    "read_file"))
           (ende-tool-definitions)))
         (tool-event
          (ende-protocol-json-read-string
           (concat
            "{\"choices\":[{\"delta\":{\"tool_calls\":["
            "{\"index\":0,\"id\":\"call-1\",\"type\":\"function\","
            "\"function\":{\"name\":\"read_file\","
            "\"arguments\":\"{\\\"path\\\":\\\"secret.el\\\"}\"}}]}}]}"))))
    (dolist (provider '(local openrouter))
      (let* ((profile (list :name provider :model "test-model"
                            :tool-definitions (list definition)))
             (body (ende-llm--request-body
                    (list (cons "user" "read the file")) profile))
             (events nil)
             (session
              (ende-llm--make-session
               :profile profile
               :callbacks (list :on-event
                                (lambda (event) (push event events)))
               :tool-calls (make-hash-table :test #'eql))))
        (ende-llm--diagnose-request session body)
        (ende-llm--handle-json session tool-event)
        (ende-llm--diagnose-result session)
        (let ((diagnostics
               (mapcar (lambda (event) (plist-get event :text))
                       (cl-remove-if-not
                        (lambda (event)
                          (eq (plist-get event :type) :diagnostic))
                        (nreverse events)))))
          (should (equal diagnostics
                         '("Chat Completions tools sent: read_file"
                           "Chat Completions output items: tool_call(read_file)")))
          (should-not (string-match-p
                       "secret\\.el" (mapconcat #'identity diagnostics "\n"))))))))

(ert-deftest ende-test/chat-completions-tool-only-stream-starts-generation-timing ()
  (let* ((clock 5.0)
         (session
          (ende-llm--make-session
           :profile '(:model "test-model")
           :callbacks nil
           :tool-calls (make-hash-table :test #'eql))))
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _) clock)))
      ;; A call ID alone announces the call but contains no generated output.
      (ende-llm--handle-json
       session
       (ende-protocol-json-read-string
        (concat
         "{\"choices\":[{\"delta\":{\"tool_calls\":[{"
         "\"index\":0,\"id\":\"call-1\",\"type\":\"function\"}]}}]}")))
      (should-not (ende-stream-session-generation-start
                   (ende-llm--session-stream session)))
      (setq clock 10.0)
      (ende-llm--handle-json
       session
       (ende-protocol-json-read-string
        (concat
         "{\"choices\":[{\"delta\":{\"tool_calls\":[{"
         "\"index\":0,\"function\":{\"arguments\":\"{}\"}}]}}]}")))
      (should (= (ende-stream-session-generation-start
                  (ende-llm--session-stream session))
                 10.0))
      (setq clock 12.0)
      (ende-llm--handle-json
       session
       (ende-protocol-json-read-string
        "{\"choices\":[],\"usage\":{\"completion_tokens\":40}}"))
      (should (= (plist-get (ende-llm--result session) :speed) 20.0)))))

(ert-deftest ende-test/chat-tool-messages-adapt-to-provider-protocols ()
  (let* ((transcript
          (list (list :role "assistant" :content nil
                      :tool-calls
                      (list (list :id "call-1" :name "read_file"
                                  :arguments "{ \"path\" : \"foo.el\" }")
                            (list :id "call-2" :name "read_file"
                                  :arguments "{\"path\":\"bar.el\"}")))
                (list :role "tool" :tool-call-id "call-1"
                      :content "{\"text\":\"first result\"}")
                (list :role "tool" :tool-call-id "call-2"
                      :content "{\"text\":\"second result\"}")))
         (chat-assistant (ende-llm--message-json (car transcript)))
         (responses (ende-codex--request-messages transcript)))
    (should (equal (alist-get :arguments
                              (alist-get :function
                                         (car (alist-get :tool_calls
                                                         chat-assistant))))
                   "{ \"path\" : \"foo.el\" }"))
    (should (equal (alist-get :call_id (nth 0 responses)) "call-1"))
    (should (equal (alist-get :call_id (nth 1 responses)) "call-2"))
    (should (equal (alist-get :output (nth 2 responses))
                   (plist-get (nth 1 transcript) :content)))))

(ert-deftest ende-test/chat-tool-call-list-accepts-proper-sequences-only ()
  (let* ((calls '((:id "call-1") (:id "call-2")))
         (result (list :tool-calls calls)))
    (should (equal (ende-agent--tool-call-list result) calls))
    (should (equal (ende-agent--tool-call-list
                    (list :tool-calls (vconcat calls)))
                   calls))
    (should-not (ende-agent--tool-call-list '(:tool-calls nil)))
    (dolist (invalid '("not a call array" 7))
      (should-error (ende-agent--tool-call-list (list :tool-calls invalid))))
    (should-error
     (ende-agent--tool-call-list
      (list :tool-calls (cons (car calls) 'improper-tail))))))

(ert-deftest ende-test/chat-tool-loop-filters-search-and-authorizes-calls ()
  (let* ((root (make-temp-file "ende-chat-tools-" t))
         (public (expand-file-name "main.el" root))
         (private-directory (expand-file-name "private" root))
         (private (expand-file-name "secret.txt" private-directory))
         (job nil))
    (ende-test--reset)
    (unwind-protect
        (progn
          (make-directory private-directory)
          (with-temp-file public (insert "public text\n"))
          (with-temp-file private (insert "classified text\n"))
          (let ((ende-llm-function
                 (ende-test--fake-llm
                  (list
                   (list :tool-calls
                         (list (list :id "call-project"
                                     :name "project_info" :arguments "{}")
                               (list :id "call-denied"
                                     :name "delete_file"
                                     :arguments "{\"path\":\"main.el\"}")
                               (list :id "call-search"
                                     :name "search_project"
                                     :arguments "{\"query\":\"classified\"}")))
                   (list :tool-calls
                         (list (list :id "call-project-round-2"
                                     :name "project_info" :arguments "{}")))
                   "Search complete")
                  t)))
            (with-temp-buffer
              (insert
               (format
                (concat
                 "#+begin_ende\n(root %S)\n"
                 "(group inspect project_info list_project_files read_file "
                 "search_project)\n"
                 "(resource project (include \"**\") "
                 "(exclude \"private/**\"))\n"
                 "(tools inspect)\n"
                 "(set-tool-resources inspect :resources project)\n"
                 "#+end_ende\n\n* Find classified text\nSearch now\n")
                root))
              (org-mode)
              (ende-test--chat-goto "* Find classified text")
              (setq job (ende-ask))
              (goto-char (point-min))
              (should (search-forward
                       "(resource project (include \"**\")" nil t))
              (replace-match
               "(resource project (include \"private/**\")" t t)
              (ende-test--complete-call (car ende-test--calls))
              (ende-test--wait-for (lambda () (= (length ende-test--calls) 2)))
              (should (= (ende-job-tool-call-count job) 3))
              (let* ((messages (ende-test--chat-protocol-messages
                                (plist-get (nth 1 ende-test--calls) :messages)))
                     (denied (cl-find "call-denied" messages :test #'equal
                                      :key (lambda (message)
                                             (plist-get message :tool-call-id))))
                     (reply (json-parse-string (plist-get denied :content)
                                               :object-type 'hash-table
                                               :false-object nil)))
                (should-not (gethash "ok" reply))
                (should (file-exists-p public)))
              (ende-test--complete-call (nth 1 ende-test--calls))
              (ende-test--wait-for (lambda () (= (length ende-test--calls) 3)))
              (should (= (ende-job-tool-call-count job) 4))
              (ende-test--complete-call (nth 2 ende-test--calls))
              (should (= (ende-job-tool-call-count job) 4))
              (should (string-match-p "Search complete" (buffer-string)))
              (should (= (length ende-test--calls) 3))
              (let* ((tool-reply
                      (car (last (plist-get (nth 1 ende-test--calls) :messages))))
                     (reply (json-parse-string
                             (plist-get tool-reply :content)
                             :object-type 'hash-table)))
                (should (equal (plist-get tool-reply :role) "tool"))
                (should-not (string-match-p "classified"
                                            (plist-get tool-reply :content)))
                (should (= (gethash "files_inspected"
                                    (gethash "result" reply)) 1))))))
      (ende-test--reset)
      (delete-directory root t))))

(ert-deftest ende-test/chat-guidance-joins-an-in-flight-final-turn-and-round-trips ()
  (ende-test--reset)
  (let ((ende-llm-function
         (ende-test--fake-llm
          (list '(:content "I was about to give the final answer.")
                "Final answer after guidance.")
          t))
        job)
    (unwind-protect
        (ende-test--with-buffer
            "* Conversation\n** Question\nConsider the request.\n"
          (org-mode)
          (ende-test--chat-goto "** Question")
          (setq job (ende-ask (ende-test--request-profile '(:name remote :model "fixture"))))
          (should (eq (ende-job-state job) 'running))
          (ende-queue-add-guidance job "First exact guidance.\nline two")
          (ende-queue-add-guidance job "Second guidance, unchanged.")
          (ende-test--complete-call (car ende-test--calls))
          (should (eq (ende-job-state job) 'running))
          (should (= (length ende-test--calls) 2))
          (should-not (ende-job-pending-guidance job))
          (should (= (ende-job-tool-call-count job) 0))
          (let* ((call (cadr ende-test--calls))
                 (messages (ende-test--chat-protocol-messages
                            (plist-get call :messages)))
                 (assistant
                  (cl-find-if
                   (lambda (message)
                     (plist-member message :tool-calls))
                   messages))
                 (results
                  (cl-remove-if-not
                   (lambda (message)
                     (equal (plist-get message :role) "tool"))
                   messages)))
            (should-not
             (member "user_guidance"
                     (ende-test--tool-definition-names
                      (plist-get (plist-get call :options)
                                 :tool-definitions))))
            (should (equal (plist-get assistant :role) "assistant"))
            (should (equal (plist-get assistant :content)
                           "I was about to give the final answer."))
            (should (equal (mapcar (lambda (tool-call)
                                     (plist-get tool-call :name))
                                   (plist-get assistant :tool-calls))
                           '("user_guidance" "user_guidance")))
            (should (equal (mapcar (lambda (tool-call)
                                     (plist-get tool-call :arguments))
                                   (plist-get assistant :tool-calls))
                           '("{}" "{}")))
            (should (= (length (delete-dups
                                (mapcar (lambda (tool-call)
                                          (plist-get tool-call :id))
                                        (plist-get assistant :tool-calls))))
                       2))
            (should (equal (mapcar (lambda (result)
                                     (plist-get result :content))
                                   results)
                           '("First exact guidance.\nline two"
                             "Second guidance, unchanged."))))
          (should-not (string-match-p "First exact guidance" (buffer-string)))
          (should-not (string-match-p "First exact guidance"
                                      (ende-chat--render-transcript job)))
          (ende-test--complete-call (cadr ende-test--calls))
          (should (eq (ende-job-state job) 'completed))
          (goto-char (point-max))
          (insert "** Follow-up\nContinue from that answer.\n")
          (ende-test--chat-goto "** Follow-up")
          (let* ((history (ende-chat-context-at-point))
                 (assistant
                  (cl-find-if
                   (lambda (message)
                     (and (equal (plist-get message :role) "assistant")
                          (cl-some
                           (lambda (tool-call)
                             (equal (plist-get tool-call :name) "user_guidance"))
                           (plist-get message :tool-calls))))
                   history))
                 (results
                  (cl-remove-if-not
                   (lambda (message)
                     (equal (plist-get message :role) "tool"))
                   history)))
            (should assistant)
            (should (equal (mapcar (lambda (tool-call)
                                     (plist-get tool-call :arguments))
                                   (plist-get assistant :tool-calls))
                           '("{}" "{}")))
            (should (equal (mapcar (lambda (result)
                                     (plist-get result :content))
                                   results)
                           '("First exact guidance.\nline two"
                             "Second guidance, unchanged.")))
            (should (string-match-p
                     "I was about to give the final answer"
                     (ende-test--chat-context-text history)))))
      (ende-test--reset))))

(ert-deftest ende-memory-tool-is-rootless-opt-in-and-work-only ()
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block '((tools updated_memory list_history))) "* Task\n")
    (let* ((doc (ende-chat--build-document))
           (policy (ende-chat-config-resolve (ende-chat--document-tree doc) (ende-chat--document-parent doc)
                                             (car (ende-chat--document-headlines doc))))
           (names (lambda (config)
                    (mapcar (lambda (tool) (alist-get :name (alist-get :function tool)))
                            (ende-tool-definitions config))))
           (ende-tools--execution-owner "owner")
           (ende-memory--messages '(("user" . "Task")))
           (args '(:remove ["gone"])))
      (should-not (member "updated_memory" (funcall names nil)))
      (should (member "updated_memory" (funcall names policy)))
      (should-not (member "list_history" (funcall names policy)))
      (should-not (plist-get (ende-tool-call 'updated_memory args nil '(:active-tools nil)) :ok))
      (dolist (phase '(title compact work))
        (let ((ende-tools--request-phase phase))
          (should (eq (eq phase 'work) (plist-get (ende-tool-call 'updated_memory args nil policy) :ok)))))
      (should-not (ende-evidence--substantive-p "updated_memory"))
      (should-not (ende-compact-work-batch-p '((:name "updated_memory") (:name "about_thinking")))))))

(ert-deftest ende-memory-tool-resumes-with-selected-turn-and-prior-results ()
  (ende-test--reset)
  (let ((ende--job-handlers '((insert . ignore))))
    (unwind-protect
        (with-temp-buffer
          (insert "Selected task")
          (let* ((job (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                 (calls (list '(:id "read" :name "file_info" :arguments "{}")
                              (list :id "old" :name "updated_memory" :arguments
                                    (json-encode '(:set [(:key "check" :value "old" :path "a" :source_version "v1")])))
                              (list :id "set" :name "updated_memory" :arguments
                                    (json-encode '(:set [(:key "check" :value "pass" :path "a" :source_version "v2")])))
                              (list :id "remove" :name "updated_memory" :arguments (json-encode '(:remove ["check"])))))
                 (history '(("user" . "Task")))
                 (assistant (ende-agent--assistant-tool-turn "" calls nil))
                 pending delivered)
            (ende-agent--run-tools
             job calls '(:active-tools (updated_memory))
             (list :tool-name (lambda (call) (plist-get call :name))
                   :execute-tool (lambda (call config callback)
                                   (if (equal "read" (plist-get call :id)) (setq pending callback)
                                     (ende-tools-call-async call config callback)))
                   :tool-result-message (lambda (_job call content)
                                          (list :role "tool" :tool-call-id (plist-get call :id) :content content)))
             (lambda (messages) (push messages delivered)) history assistant)
            (should-not delivered)
            (with-temp-buffer
              (funcall pending (json-encode '(:ok t :tool "file_info" :result (:path "a" :source_version "v2"))))
              (funcall pending "duplicate"))
            (should (= (length delivered) 1))
            (let* ((prefix (append history (list assistant)))
                   (results (car delivered))
                   (parsed (mapcar (lambda (msg) (json-parse-string (ende-content-body msg))) results)))
              (should (equal (mapcar (lambda (obj) (gethash "ok" obj)) parsed) '(t :false t t)))
              (should (= 1 (gethash "removed" (gethash "result" (car (last parsed))))))
              (should-not (plist-get (ende-memory-replay (append prefix results)) :facts))
              (should (equal '((:key "check" :value "pass" :path "a" :source_version "v2"))
                             (plist-get (ende-memory-replay (append prefix (butlast results))) :facts)))
              (should-not (ende-memory-replay results)))))
      (ende-test--reset))))

(ert-deftest ende-test/tool-status-follows-each-call-without-arguments ()
  (ende-test--reset)
  (let ((ende--job-handlers '((insert . ignore)))
        (ende-llm-function (ende-test--fake-llm nil t)))
    (unwind-protect
        (with-temp-buffer
          (insert "Tool status source")
          (let* ((job (ende-enqueue
                       (ende-test--dashboard-request ende-test--dashboard-profile)))
                 (calls '((:id "one" :name "read_file" :arguments "PRIVATE_ARGUMENTS")
                          (:id "two" :name "web_fetch" :arguments "PRIVATE_URL")))
                 pending executed results)
            (ende-agent--run-tools
             job calls nil
             (list :tool-name (lambda (call) (plist-get call :name))
                   :execute-tool
                   (lambda (call _configuration callback)
                     (push (ende-job-status job) executed)
                     (should (equal (ende-job-status job) (plist-get call :name)))
                     (setq pending callback))
                   :tool-result-message
                   (lambda (_job call content)
                     (list :role "tool" :tool-call-id (plist-get call :id)
                           :content content)))
             (lambda (messages)
               (setq results messages)
               (ende-agent--send job '(("user" . "Continue")) nil nil 1
                                  '(("user" . "Continue")))))
            (should (equal (ende-job-status job) "read_file"))
            (with-temp-buffer (funcall pending "first"))
            (should (equal (ende-job-status job) "web_fetch"))
            (with-temp-buffer (funcall pending "second"))
            (should (equal (nreverse executed) '("read_file" "web_fetch")))
            (should (equal (mapcar (lambda (message) (plist-get message :tool-call-id))
                                   results)
                           '("one" "two")))
            (should (equal (ende-job-status job) "Thinking"))))
      (ende-test--reset))))

(ert-deftest ende-test/synchronous-tools-yield-in-order-and-cancel-stale-continuations ()
  (dolist (cancel '(nil t))
    (ende-test--reset)
    (let ((ende--job-handlers '((insert . ignore)))
          (calls (cl-loop for index below 200
                          collect (list :id (number-to-string index) :name "read_file")))
          executed pending results)
      (unwind-protect
          (with-temp-buffer
            (let ((job (ende-enqueue
                        (ende-test--dashboard-request ende-test--dashboard-profile))))
              (let ((ende--queue-suspended t))
                (ende-agent--run-tools
                 job calls nil
                 (list :tool-name (lambda (call) (plist-get call :name))
                       :execute-tool
                       (lambda (call _configuration callback)
                         (let ((id (plist-get call :id)))
                           (push id executed)
                           (if (equal id "199")
                               (setq pending callback)
                             (funcall callback id))))
                       :tool-result-message
                       (lambda (_job call content)
                         (should (equal content (plist-get call :id)))
                         content))
                 (lambda (messages)
                   (setq results messages)
                   (ende-job-finish job messages))))
              (should (< 0 (length executed) (length calls)))
              (should (eq (ende-job-state job) 'queued))
              (let ((resume (ende-job-resume-function job))
                    (count (length executed)))
                (if cancel
                    (progn
                      (ende--cancel-live-jobs (list job))
                      (funcall resume)
                      (should (= count (length executed)))
                      (should-not results))
                  (ende-process-next)
                  (ende-test--wait-for (lambda () pending))
                  (funcall pending "199")
                  (funcall pending "duplicate")
                  (should (equal results (mapcar (lambda (call) (plist-get call :id)) calls)))
                  (should (equal (nreverse executed) results))
                  (should (eq (ende-job-state job) 'completed))))))
        (ende-test--reset)))))

(ert-deftest ende-test/chat-guidance-follows-all-results-in-an-async-tool-round ()
  (ende-test--reset)
  (let* ((ende-tools--registry (copy-sequence ende-tools--registry))
         (pending nil)
         (executed-tools nil)
         (original-tool-response-async
          (symbol-function #'ende-tools-call-async))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls
                       (list '(:id "real-one" :name "ende_test_guidance_tool"
                               :arguments "{}")
                             '(:id "real-two" :name "ende_test_guidance_tool"
                               :arguments "{}")))
                 "All work is complete.")
           t))
         job)
    (unwind-protect
        (progn
          (ende-tool-register
           'ende_test_guidance_tool "Guidance ordering fixture"
           ende-tools--empty-object-schema
           (lambda (_arguments _root callback) (push callback pending))
           '(:resource-kind none :requires-root nil :async t))
          (cl-letf (((symbol-function #'ende-tools-call-async)
                     (lambda (call configuration callback)
                       (push (ende-tools-call-value call :name) executed-tools)
                       (funcall original-tool-response-async
                                call configuration callback))))
            (ende-test--with-buffer
              (concat (ende-test--chat-config-block
                       '((tools ende_test_guidance_tool)))
                      "* Conversation\n** Question\nWork on both items.\n")
            (org-mode)
            (ende-test--chat-goto "** Question")
            (setq job (ende-ask (ende-test--request-profile '(:name remote :model "fixture"))))
            (ende-test--complete-call (car ende-test--calls))
            (should (= (length pending) 1))
            (ende-queue-add-guidance job "Wait until both tools finish.")
            (funcall (car pending) '(:first t) nil)
            (should (= (length ende-test--calls) 1))
            (should (= (length pending) 2))
            (funcall (car pending) '(:second t) nil)
            (should (= (length ende-test--calls) 2))
            (let* ((messages (ende-test--chat-protocol-messages
                              (plist-get (cadr ende-test--calls) :messages)))
                   (tool-round
                    (cl-find-if
                     (lambda (message)
                       (and (equal (plist-get message :role) "assistant")
                            (cl-some
                             (lambda (call)
                               (equal (plist-get call :name)
                                      "ende_test_guidance_tool"))
                             (plist-get message :tool-calls))))
                     messages))
                   (assistant-index (cl-position tool-round messages :test #'eq)))
              (should tool-round)
              (should (equal (mapcar (lambda (call) (plist-get call :id))
                                     (plist-get tool-round :tool-calls))
                             '("real-one" "real-two")))
              (should (equal
                       (mapcar (lambda (message)
                                 (plist-get message :tool-call-id))
                               (seq-take
                                (cl-remove-if-not
                                 (lambda (message)
                                   (equal (plist-get message :role) "tool"))
                                 messages)
                                2))
                       '("real-one" "real-two")))
              (should (equal
                       (plist-get (nth (+ assistant-index 3) messages) :role)
                       "assistant"))
              (let* ((guidance-turn (nth (+ assistant-index 3) messages))
                     (guidance-call (car (plist-get guidance-turn :tool-calls))))
                (should (equal (plist-get guidance-turn :role) "assistant"))
                (should (equal (plist-get guidance-call :name) "user_guidance"))
                (should (equal (plist-get guidance-call :arguments) "{}"))
                (should (equal (plist-get (nth (+ assistant-index 4) messages)
                                         :tool-call-id)
                               (plist-get guidance-call :id)))
                (should (equal (plist-get (nth (+ assistant-index 4) messages)
                                         :content)
                               "Wait until both tools finish."))))
              (should (equal (nreverse executed-tools)
                             '("ende_test_guidance_tool"
                               "ende_test_guidance_tool")))
              (should (= (ende-job-tool-call-count job) 2))
              (should-not (ende-job-pending-guidance job)))))
      (ende-test--reset))))

(ert-deftest ende-test/chat-plain-reply-needs-no-tool-exchange-or-work-viewer ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("A plain answer.") t)))
    (ende-test--with-buffer
     "* Topic\n** Question\nAnswer this.\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let ((job (ende-ask)))
       (should-not (ende-job-work-buffer job))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (should-not (ende-job-work-buffer job)))
     (let* ((document (ende-chat--build-document))
            (headlines (ende-chat--document-headlines document)))
       (should-not (cl-some (lambda (headline)
                              (or (ende-chat--tool-call-protocol-p document headline)
                                  (ende-chat--tool-result-protocol-p document headline)))
                            headlines))
       (should (= (cl-count-if
                   (lambda (headline)
                     (and (equal (org-element-property :raw-value headline)
                                 "Agent: Reply")
                          (equal (ende-chat--property document headline :role)
                                 "assistant")
                          (null (ende-chat--work-ancestor document headline))))
                   headlines)
                  1))))))

(provide 'ende-chat-tools-test)

;;; ende-chat-tools-test.el ends here
