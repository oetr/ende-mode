;;; ende-eval-provider-test.el --- Offline eval provider fixtures -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-eval-provider)
(require 'ende-test-storage)

(defconst ende-eval-provider-test--key "fixture-only-no-such-api-key")

(defun ende-eval-provider-test--wire (object)
  (json-parse-string (json-serialize object :null-object :null :false-object :false)
                     :object-type 'alist :array-type 'array :null-object :null :false-object :false))

(defun ende-eval-provider-test--request (op name model api &rest controls)
  (copy-tree `((op . ,op) (profile (provider . ,name) (model . ,model) (api . ,api) ,@controls)
               (tools . ["read_file" "rg"]) (seconds . 2)
               (messages . [((role . "user") (content . "question"))])) t))

(defun ende-eval-provider-test--step (request)
  (ende-eval-provider-test--wire (ende-eval-provider-step (ende-eval-provider-test--wire request))))

(defmacro ende-eval-provider-test--private (&rest body)
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "ende-eval-provider-test-" t))
          (ende-eval-provider-archive-file (expand-file-name "activity.sqlite3" dir))
          (process-environment (copy-sequence process-environment)))
     (unwind-protect
         (ende-recorder-test--isolated
           (setenv "HOME" dir) (setenv "ENDE_EVAL_API_KEY" ende-eval-provider-test--key) ,@body)
       (delete-directory dir t))))

(defun ende-eval-provider-test--query (sql &optional params)
  (let ((db (ende-recorder-open-reader ende-eval-provider-archive-file)))
    (unwind-protect (sqlite-select db sql params) (sqlite-close db))))

(defun ende-eval-provider-test--http (request fixture)
  "Run the pinned dispatcher, body builder and recorder, but no curl."
  (cl-letf (((symbol-function 'ende-request-start-http) fixture)
            ((symbol-function 'ende-curl-start-request) (lambda (&rest _) (ert-fail "Unexpected curl"))))
    (ende-eval-provider-test--step request)))

(defun ende-eval-provider-test--chunks (request chunks &optional finish)
  "Keep the real HTTP handoff, body observer and filter; no external process."
  (cl-letf (((symbol-function 'ende-curl-start-request)
             (lambda (&rest options)
               (let ((pipe (make-pipe-process :name "ende-eval-offline" :noquery t)))
                 (run-at-time 0 nil (lambda ()
                                      (dolist (chunk chunks)
                                        (funcall (plist-get options :observe-body) chunk)
                                        (funcall (plist-get options :filter) pipe chunk))
                                      (when finish (funcall finish options pipe))))
                 (list :process pipe)))))
    (ende-eval-provider-test--step request)))

(ert-deftest ende-eval-provider-preflight-actual-model-knobs-and-menu ()
  (let ((ende-builtin-provider-settings nil)
        (lookups 0) (process-environment (copy-sequence process-environment)))
    (setenv "ENDE_EVAL_API_KEY" nil)
    (cl-letf* ((forbidden (lambda (&rest _) (cl-incf lookups) (error "No credential or network in preflight")))
               ((symbol-function 'ende-credentials--resolve) forbidden)
               ((symbol-function 'ende-provider-discover) forbidden)
               ((symbol-function 'ende-curl-start-request) forbidden)
               ((symbol-function 'ende-llm-default) forbidden))
      (pcase-dolist (`(,provider ,model ,api ,effort ,path ,budget-field)
                     '(("openai" "gpt-5.3" "openai-responses" "high" ["reasoning" "effort"] "max_output_tokens")
                       ("openai" "o3" "openai-chat-completions" "low" ["reasoning_effort"] "max_completion_tokens")
                       ("deepseek" "deepseek-flash" "openai-chat-completions" "max" ["reasoning_effort"] "max_tokens")
                       ("openrouter" "other/fixture" "openai-chat-completions" "high" ["reasoning" "effort"] "max_tokens")
                       ("anthropic" "claude-fixture" "anthropic-messages" nil :null "max_tokens")))
        (let* ((request (apply #'ende-eval-provider-test--request "preflight" provider model api
                               (cons '(output_tokens . 128) (when effort `((effort . ,effort))))))
               (reply (ende-eval-provider-test--step request)) (wire (alist-get 'encoded reply)))
          (should (equal (alist-get 'status reply) "ready"))
          (should (equal (alist-get 'provider (alist-get 'resolved reply)) provider))
          (should (equal (alist-get 'model wire) model))
          (should (equal (alist-get 'effort wire) (or effort :null)))
          (should (equal (alist-get 'effort_path wire) path))
          (should (equal (alist-get 'output_tokens wire) 128))
          (should (equal (alist-get 'output_tokens_field wire) budget-field))
          (should (equal (alist-get 'tools wire) ["read_file" "rg"])))))
    (should (zerop lookups))))

(ert-deftest ende-eval-provider-no-silent-effort-or-budget-fallback ()
  (let* ((request (ende-eval-provider-test--request "preflight" "deepseek" "deepseek-flash" "openai-chat-completions"))
         (default (ende-eval-provider-test--step request)))
    ;; Documented service default "high" is not a request encoding.
    (should (equal (alist-get 'status default) "ready"))
    (should-not (assq 'effort (alist-get 'requested default)))
    (should (eq (alist-get 'effort (alist-get 'encoded default)) :null))
    (should (eq (alist-get 'output_tokens (alist-get 'encoded default)) :null))
    (setf (alist-get 'effort (alist-get 'profile request)) "medium")
    (should (equal (alist-get 'status (ende-eval-provider-test--step request)) "unsupported"))
    (setf (alist-get 'effort (alist-get 'profile request)) "high")
    (let ((explicit (ende-eval-provider-test--step request)))
      (should (equal (alist-get 'effort (alist-get 'encoded explicit)) "high")))
    (let* ((ende-builtin-provider-settings '((deepseek :thinking off)))
           (off (ende-eval-provider-test--step request)))
      (should (equal (alist-get 'status off) "unsupported"))
      (should (eq (alist-get 'effort (alist-get 'resolved off)) :null)))
    (setf (alist-get 'model (alist-get 'profile request)) "unmapped-model")
    (should (equal (alist-get 'status (ende-eval-provider-test--step request)) "unsupported")))
  (let* ((ende-builtin-provider-settings '((openai :max-output-tokens 12)))
         (request (ende-eval-provider-test--request "preflight" "openai" "gpt-5" "openai-responses" '(output_tokens . 14))))
    (should (equal (alist-get 'error (ende-eval-provider-test--step request)) "unsupported-output-tokens"))
    (setf (alist-get 'output_tokens (alist-get 'profile request)) 0)
    (should (equal (alist-get 'status (ende-eval-provider-test--step request)) "error")))
  (should (equal (alist-get 'status (ende-eval-provider-test--step
                                     (ende-eval-provider-test--request "preflight" "anthropic" "claude" "anthropic-messages"))) "unsupported")))

(ert-deftest ende-eval-provider-chatgpt-plan-round-uses-only-host-bearer ()
  (ende-eval-provider-test--private
    (let ((ende-builtin-provider-settings nil)
          (request (ende-eval-provider-test--request "preflight" "openai-codex" "gpt-6.3-astra" "openai-responses"
                                                    '(auth_method . "chatgpt-plan-oauth") '(effort . "max")))
          (lookups 0) headers)
      (cl-letf (((symbol-function 'ende-codex-auth-lookup) (lambda (&rest _) (cl-incf lookups) (error "No account")))
                ((symbol-function 'ende-stream-response-headers) (lambda (_) '(200 . "text/event-stream"))))
        (should (equal (alist-get 'status (ende-eval-provider-test--step request)) "ready"))
        (setf (alist-get 'op request) "round"
              (alist-get 'messages request) [((role . "tool") (id . "ack") (content . "result"))])
        (let ((reply (ende-eval-provider-test--chunks
                      request (list (concat "data: {\"type\":\"response.completed\",\"response\":{\"output\":[],"
                                            "\"reasoning\":{\"effort\":\"max\"},\"usage\":{\"output_tokens\":7}}}\n\n"))
                      (lambda (options pipe)
                        (setq headers (plist-get options :internal-headers))
                        (delete-process pipe)
                        (funcall (plist-get options :sentinel) pipe "finished")))))
          (should (equal (alist-get 'status reply) "ok"))
          (should (zerop lookups))
          (should (member (concat "Authorization: Bearer " ende-eval-provider-test--key) headers))
          (should (equal (alist-get 'auth_method (alist-get 'resolved reply)) "chatgpt-plan-oauth"))
          (should (equal (alist-get 'tools (alist-get 'encoded reply)) ["read_file" "rg"]))
          (should (eq (alist-get 'output_tokens (alist-get 'encoded reply)) :null))
          (dolist (field '(encoded reported)) (should (equal (alist-get 'effort (alist-get field reply)) "max")))
          (should (eql (alist-get 'output (alist-get 'usage reply)) 7))
          (should (equal (alist-get 'sha256 (aref (alist-get 'delivered reply) 0)) (secure-hash 'sha256 "result")))
          (should-not (string-search ende-eval-provider-test--key (json-serialize reply)))
          (should (equal (ende-eval-provider-test--query "SELECT COUNT(*) FROM blobs WHERE instr(bytes,CAST(? AS BLOB))>0"
                                                        (vector ende-eval-provider-test--key)) '((0)))))))))

(ert-deftest ende-eval-provider-rejects-implicit-oauth-batch-websocket-and-bad-menu ()
  (let ((ende-builtin-provider-settings '((codex-alias :provider openai-codex) (openrouter :transport openrouter-batch)
                                          (openai :transport websocket))) (oauth 0))
    (cl-letf (((symbol-function 'ende-codex--account-profile) (lambda (&rest _) (cl-incf oauth) (error "OAuth lookup"))))
      (pcase-dolist (`(,name ,api) '(("codex-alias" "openai-responses") ("openai-codex" "openai-responses")
                                     ("openrouter" "openai-chat-completions") ("openai" "openai-responses")
                                     ("deepseek" "anthropic-messages")))
        (let ((reply (ende-eval-provider-test--step (ende-eval-provider-test--request "preflight" name "fixture" api))))
          (should (equal (alist-get 'status reply) "unsupported"))))
      (should (zerop oauth))))
  (let ((request (ende-eval-provider-test--request "preflight" "openai" "gpt-5" "openai-responses")))
    (dolist (tools '(["read_file" "read_file"] ["run_host_command"]))
      (setf (alist-get 'tools request) tools)
      (should (equal (alist-get 'status (ende-eval-provider-test--step request)) "error")))))

(ert-deftest ende-eval-provider-round-rejects-missing-key-before-attempt ()
  (ende-eval-provider-test--private
    (setenv "ENDE_EVAL_API_KEY" nil) (setenv "OPENAI_API_KEY" "not-an-alternative")
    (let ((reply (ende-eval-provider-test--http (ende-eval-provider-test--request "round" "openai" "gpt-5" "openai-responses")
                                                (lambda (&rest _) (ert-fail "No work is allowed")))))
      (should (equal (alist-get 'status reply) "error"))
      (should (equal (alist-get 'error reply) "credential-unavailable"))
      (should (eq (alist-get 'attempted reply) :false)) (should (numberp (alist-get 'started reply)))
      (should (eq (alist-get 'sent_at reply) :null)) (should-not (file-exists-p ende-eval-provider-archive-file)))))

(ert-deftest ende-eval-provider-confirmed-wire-not-requested-history ()
  (ende-eval-provider-test--private
    (let ((ende-builtin-provider-settings nil)
          (request (ende-eval-provider-test--request "round" "openrouter" "mock/model" "openai-chat-completions"))
          (count 0) private-home isolated protected wait-safe)
      (setenv "UNRELATED_API_KEY" "another-unavailable-key")
      (setf (alist-get 'messages request)
            [((role . "assistant") (content . "") (calls . [((id . "wanted") (name . "rg") (arguments . "{}"))]))
             ((role . "tool") (id . "wanted") (content . "requested text"))])
      (let* ((reply
              (ende-eval-provider-test--http
               request
               (lambda (life bytes &rest options)
                 (cl-incf count)
                 (let* ((profile (plist-get options :profile)) (turn (ende-transport-recording life))
                        (wire (ende-protocol-json-read-string (decode-coding-string bytes 'utf-8-unix)))
                        (tool (aref (gethash "messages" wire) 1)))
                   (setq private-home (getenv "HOME")
                         isolated (and (not (getenv "UNRELATED_API_KEY")) (not (getenv "ENDE_EVAL_API_KEY"))
                                       (equal ende-eval-provider-test--key (ende-credentials-secret profile)))
                         protected (and (file-in-directory-p (car auth-sources) private-home)
                                        (= #o600 (file-modes (car auth-sources)))
                                        (equal private-home temporary-file-directory)))
                   ;; Deliberately contradict the supervisor history. Only these
                   ;; bytes count; neither the requested ID nor text may win.
                   (puthash "tool_call_id" "handed-off" tool) (puthash "content" "λ\r\n東京" tool)
                   (ende-recorder-prepared turn (encode-coding-string (json-encode (ende-protocol-json-for-request wire)) 'utf-8-unix) nil nil)
                   (ende-recorder-delivered turn)
                   (run-at-time
                    0 nil
                    (lambda ()
                      (setq wait-safe (and (not ende-provider-discovery-enabled)
                                           (not (funcall (symbol-function 'ende-openrouter-batch-auto-fallback-p) profile 404 "Batch API"))))
                      (ende-transport-session-invoke life :on-event '(:type :metadata :metadata (:source :response :model "reported" :provider "actual service")))
                      (ende-transport-session-invoke life :on-event '(:type :usage :estimated t :tokens 999))
                      (ende-transport-session-invoke life :on-event
                                                     (list :type :usage :usage (ende-protocol-json-read-string
                                                                                "{\"prompt_tokens\":7,\"completion_tokens\":0,\"prompt_tokens_details\":{\"cached_tokens\":3}}")))
                      (ende-transport-session-settle life 'success '(:content "answer" :model "configured" :provider "adapter" :finish-reason "stop"))))))))
             (expected (secure-hash 'sha256 (encode-coding-string "λ\r\n東京" 'utf-8-unix))))
        (should (equal (alist-get 'status reply) "ok")) (should (= count 1))
        (should (and protected isolated wait-safe)) (should-not (file-exists-p private-home))
        (should (eq t (alist-get 'attempted reply))) (should (eq t (alist-get 'delivery_known reply)))
        (should (<= (alist-get 'started reply) (alist-get 'sent_at reply)))
        (should (equal (alist-get 'delivered reply) (vector `((id . "handed-off") (sha256 . ,expected)))))
        (should (equal (alist-get 'model (alist-get 'reported reply)) "reported"))
        (should (equal (alist-get 'provider (alist-get 'reported reply)) "actual service"))
        (should (equal (alist-get 'usage reply) '((input . 7) (output . 0) (cached . 3) (cache_write . :null) (total . 7))))
        (should (equal (alist-get 'assistant reply) '((role . "assistant") (content . "answer") (calls . []))))
        (should (equal (ende-eval-provider-test--query "SELECT ordinal,status FROM attempts") '((1 "succeeded"))))
        (should (equal (ende-eval-provider-test--query "SELECT COUNT(*) FROM blobs WHERE instr(bytes,CAST(? AS BLOB))>0"
                                                      (vector ende-eval-provider-test--key)) '((0))))))))

(ert-deftest ende-eval-provider-finish-does-not-prove-send-or-report-model ()
  (ende-eval-provider-test--private
    (let ((request (ende-eval-provider-test--request "round" "openai" "gpt-5" "openai-responses")))
      ;; A send for another turn in the same archive never counts for this one.
      (dolist (send '(t nil))
        (let ((reply (ende-eval-provider-test--http
                      request (lambda (life _bytes &rest _)
                                (when send (ende-recorder-delivered (ende-transport-recording life)))
                                (ende-transport-session-invoke life :on-event '(:type :metadata :metadata (:source :response :provider "OpenAI")))
                                (ende-transport-session-invoke life :on-event '(:type :usage :estimated t :tokens 123))
                                (ende-transport-session-settle life 'success '(:content "x" :provider "OpenAI" :model "gpt-5" :tokens 123))))))
          (should (equal (alist-get 'status reply) "ok"))
          (should (eq (alist-get 'model (alist-get 'reported reply)) :null))
          (should (eq (alist-get 'provider (alist-get 'reported reply)) :null))
          (should (eq (alist-get 'output (alist-get 'usage reply)) :null))
          (should (eq (alist-get 'delivery_known reply) (or send :false)))
          (should (eq (numberp (alist-get 'sent_at reply)) send)) (should (equal (alist-get 'delivered reply) [])))))))

(ert-deftest ende-eval-provider-messages-partial-and-grouped-handoff-survive-credential-echo ()
  (dolist (split '(nil t))
    (ende-eval-provider-test--private
      (let* ((request (ende-eval-provider-test--request "round" "anthropic" "claude-fixture" "anthropic-messages" '(output_tokens . 64)))
             (prefix (concat "data: {\"type\":\"message_start\",\"message\":{\"model\":\"from-wire\",\"usage\":{\"input_tokens\":11,"
                             "\"cache_read_input_tokens\":4,\"cache_creation_input_tokens\":1}}}\n\n"
                             "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"partial\"}}\n\n"
                             "data: {\"type\":\"error\",\"error\":{\"message\":\""))
             (key ende-eval-provider-test--key) (suffix "\"}}\n\n"))
        (setf (alist-get 'messages request)
              [((role . "assistant") (content . "") (calls . [((id . "a") (name . "rg") (arguments . "{}"))
                                                              ((id . "b") (name . "rg") (arguments . "{}"))]))
               ((role . "tool") (id . "a") (content . "first")) ((role . "tool") (id . "b") (content . "second"))])
        (let ((reply (ende-eval-provider-test--chunks request (if split
                            (list (concat prefix (substring key 0 3)) (substring key 3 12) (concat (substring key 12) suffix))
                          (list (concat prefix key suffix))))))
          (should (equal (alist-get 'status reply) "error")) (should (equal (alist-get 'error reply) "provider"))
          (should (equal (alist-get 'model (alist-get 'reported reply)) "from-wire"))
          (should (equal (alist-get 'usage reply) '((input . 11) (output . :null) (cached . 4) (cache_write . 1) (total . :null))))
          (should (equal (alist-get 'content (alist-get 'partial_assistant reply)) "partial")) (should-not (alist-get 'assistant reply))
          (should (eq t (alist-get 'delivery_known reply))) (should (numberp (alist-get 'sent_at reply)))
          (should (equal (mapcar (lambda (r) (cons (alist-get 'id r) (alist-get 'sha256 r))) (alist-get 'delivered reply))
                         (list (cons "a" (secure-hash 'sha256 "first")) (cons "b" (secure-hash 'sha256 "second")))))
          (should-not (string-search key (json-serialize reply)))
          (should (equal (ende-eval-provider-test--query "SELECT COUNT(*) FROM blobs WHERE instr(bytes,CAST(? AS BLOB))>0" (vector key)) '((0))))
          ;; A per-blob check alone misses a credential split between receives.
          (should (equal prefix (mapconcat #'car (ende-eval-provider-test--query
                                                  "SELECT b.bytes FROM events e JOIN blobs b ON e.payload=b.hash WHERE e.kind='receive' ORDER BY e.seq")))))))))

(ert-deftest ende-eval-provider-rejects-contaminated-input-and-native-output ()
  (ende-eval-provider-test--private
    (let* ((request (ende-eval-provider-test--request "round" "openai" "gpt-5" "openai-responses"))
           (key ende-eval-provider-test--key) (hidden (make-hash-table :test #'equal)))
      (setf (alist-get 'content (aref (alist-get 'messages request) 0)) key)
      (let ((reply (ende-eval-provider-test--step request)))
        (should (equal (alist-get 'error reply) "credential-in-request")) (should (eq (alist-get 'attempted reply) :false))
        (should-not (string-search key (json-serialize reply))) (should-not (file-exists-p ende-eval-provider-archive-file)))
      (setf (alist-get 'messages request) [((role . "tool") (id . "ack") (content . "result"))])
      (puthash "nested" (vector key) hidden)
      (let ((reply (ende-eval-provider-test--http
                    request (lambda (life _data &rest _)
                              (ende-recorder-delivered (ende-transport-recording life))
                              (ende-transport-session-invoke life :on-event (list :type :metadata :metadata (list :source :response :model key)))
                              (ende-transport-session-invoke life :on-event (list :type :partial-result :result (list :content key)))
                              (ende-transport-session-settle life 'success (list :content "safe visible text" :protocol-items
                                                                                (list 'openai-responses hidden)))))))
        (should (equal (alist-get 'status reply) "error")) (should (eq (alist-get 'model (alist-get 'reported reply)) :null))
        (should-not (alist-get 'assistant reply)) (should-not (alist-get 'partial_assistant reply))
        (should (equal (alist-get 'delivered reply) (vector `((id . "ack") (sha256 . ,(secure-hash 'sha256 "result"))))))
        (should (equal (ende-eval-provider-test--query "SELECT ordinal,status FROM attempts") '((1 "failed"))))
        (should-not (string-search key (json-serialize reply)))
        (should (equal (ende-eval-provider-test--query "SELECT COUNT(*) FROM blobs WHERE instr(bytes,CAST(? AS BLOB))>0" (vector key)) '((0))))))))

(ert-deftest ende-eval-provider-timeout-cancels-and-keeps-send ()
  (ende-eval-provider-test--private
    (let ((request (ende-eval-provider-test--request "round" "openai" "gpt-5" "openai-responses")) life)
      (setf (alist-get 'seconds request) 1
            (alist-get 'messages request) [((role . "tool") (id . "r") (content . "é"))])
      (let ((reply (ende-eval-provider-test--http request (lambda (session _bytes &rest _)
                                                           (setq life session) (ende-recorder-delivered (ende-transport-recording session))))))
        (should (equal (alist-get 'status reply) "timeout")) (should (eq t (alist-get 'attempted reply)))
        (should (numberp (alist-get 'sent_at reply))) (should (eq t (alist-get 'delivery_known reply)))
        (should (equal (alist-get 'delivered reply) (vector `((id . "r") (sha256 . ,(secure-hash 'sha256 (encode-coding-string "é" 'utf-8-unix)))))))
        (should (ende-transport-session-terminal life))
        (should (equal (ende-eval-provider-test--query "SELECT ordinal,status FROM attempts") '((1 "failed"))))))))

(ert-deftest ende-eval-provider-malformed-send-keeps-time-but-not-inferred-content ()
  (ende-eval-provider-test--private
    (let* ((request (ende-eval-provider-test--request "round" "deepseek" "deepseek-flash" "openai-chat-completions"))
           (reply (ende-eval-provider-test--http
                   request (lambda (life _bytes &rest _)
                             (let ((turn (ende-transport-recording life)) (ende-recorder--draining t))
                               (ende-recorder-prepared turn "{}" nil nil) (ende-recorder-delivered turn)
                               ;; Writes are queued, so only a bounded recorder drain can see the send.
                               (run-at-time 0.01 nil #'ende-recorder--drain)
                               (ende-transport-session-settle life 'failure (ende-error-create :kind 'http :message "Fixture HTTP failure")))))))
      (should (equal (alist-get 'status reply) "error")) (should (numberp (alist-get 'sent_at reply)))
      (should (eq (alist-get 'delivery_known reply) :false)) (should (equal (alist-get 'delivered reply) [])))))

(ert-deftest ende-eval-provider-native-replay-roundtrip ()
  (pcase-dolist (`(,api ,items-text ,history-field)
                 '((openai-responses
                    "[{\"type\":\"reasoning\",\"encrypted_content\":\"opaque\",\"summary\":[],\"extra\":[false,null,{},[]]},{\"type\":\"function_call\",\"id\":\"fc1\",\"call_id\":\"one\",\"name\":\"rg\",\"arguments\":\"{}\"},{\"type\":\"message\",\"role\":\"assistant\",\"phase\":\"commentary\",\"content\":[{\"type\":\"output_text\",\"text\":\"interlude\"}]},{\"type\":\"function_call\",\"call_id\":\"two\",\"name\":\"rg\",\"arguments\":\"{}\"}]" "input")
                   (anthropic-messages
                    "[{\"type\":\"thinking\",\"thinking\":\"opaque\",\"signature\":\"sig\"},{\"type\":\"tool_use\",\"id\":\"one\",\"name\":\"rg\",\"input\":{\"odd:key\":[false,null,{},[]]}},{\"type\":\"text\",\"text\":\"interlude\"},{\"type\":\"tool_use\",\"id\":\"two\",\"name\":\"rg\",\"input\":{}}]" "messages")))
    (let* ((items (ende-protocol-json-read-string items-text))
           (calls '((:key 7 :id "one" :name "rg" :arguments "{ }") (:key 19 :id "two" :name "rg" :arguments "{}")))
           (message (ende-eval-provider-test--wire (ende-eval-provider--assistant (list :content "interlude" :protocol-items (cons api (append items nil)) :tool-calls calls))))
           (replay (ende-eval-provider--message message api))
           (body (funcall (ende-eval-provider--builder (list :api api)) (list replay) (list :model "fixture" :output-tokens 32)))
           (history (gethash history-field (ende-protocol-json-read-string (json-encode body)))))
      (should (equal (mapcar (lambda (c) (list (alist-get 'id c) (alist-get 'arguments c))) (alist-get 'calls message))
                     '(("one" "{ }") ("two" "{}"))))
      (should (ende-protocol-json-equal-p items (if (eq api 'anthropic-messages) (gethash "content" (aref history 0)) history)))
      (should-error (ende-eval-provider--message message 'openai-chat-completions) :type 'ende-eval-provider--invalid))))

(ert-deftest ende-eval-provider-chat-reasoning-roundtrip ()
  (let* ((api 'openai-chat-completions) (profile (ende-provider-profile-for-model 'deepseek "deepseek-flash" api))
         (message (ende-eval-provider-test--wire (ende-eval-provider--assistant
                                                 '(:content "" :reasoning-content "native reasoning" :tool-calls
                                                            ((:id "x" :name "rg" :arguments "{invalid"))))))
         (profile (plist-put profile :tool-definitions (ende-eval-tools-menu '(rg) api)))
         (body (ende-llm--request-body (list (ende-eval-provider--message message api)) profile))
         (row (car (alist-get :messages body))))
    (should (equal (alist-get :reasoning_content row) "native reasoning"))
    (should (equal (alist-get :id (car (alist-get :tool_calls row))) "x"))
    (should (equal (alist-get :arguments (alist-get :function (car (alist-get :tool_calls row)))) "{invalid"))))

(provide 'ende-eval-provider-test)
;;; ende-eval-provider-test.el ends here
