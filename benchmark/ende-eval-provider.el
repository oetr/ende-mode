;;; ende-eval-provider.el --- Isolated eval provider worker -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; One JSON request per worker.  Preflight uses the pinned adapter's body
;; builder, not a table of presumed model capabilities.  Round has exactly
;; one work dispatch; only a recorder send event proves local handoff.
;; Neither entry point calls an agent, executes tools, or selects another model.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'sqlite)
(require 'ende-llm)
(require 'ende-recorder)
(require 'ende-eval-tools)

(defvar ende-eval-provider-archive-file "/state/activity.sqlite3"
  "Activity archive retained across workers; bind to a private file in tests.")
(defvar ende-eval-provider--drain-seconds 1)

(define-error 'ende-eval-provider--unsupported "Unsupported eval profile")
(define-error 'ende-eval-provider--invalid "Invalid eval request")

(cl-defstruct (ende-eval-provider--state (:conc-name ende-eval-provider--s-))
  requested resolved encoded (status "error") error (started (float-time)) attempted
  sent-at delivery-known delivered model provider effort budget usage finish assistant partial)

(defun ende-eval-provider--invalid (code)
  (signal 'ende-eval-provider--invalid (list code)))

(defun ende-eval-provider--unsupported (code)
  (signal 'ende-eval-provider--unsupported (list code)))

(defun ende-eval-provider--string (value &optional allow-empty)
  (unless (and (stringp value) (or allow-empty (not (string-empty-p value))))
    (ende-eval-provider--invalid "invalid-string"))
  value)

(defun ende-eval-provider--array (value)
  (unless (vectorp value) (ende-eval-provider--invalid "expected-array"))
  value)

(defun ende-eval-provider--contains-key-p (object key)
  "Check the strings in a JSON or adapter OBJECT for the exact credential KEY."
  (let ((pending (list object)))
    (catch 'found
      (while pending
        (let ((v (pop pending)))
          (cond ((stringp v) (when (string-search key v) (throw 'found t)))
                ((consp v) (push (cdr v) pending) (push (car v) pending))
                ((vectorp v) (mapc (lambda (item) (push item pending)) v))
                ((hash-table-p v) (maphash (lambda (k item) (push k pending) (push item pending)) v)))))
      nil)))

(defun ende-eval-provider--receive-guard (record key)
  "Forward real bytes to RECORD up to, but never including, an echo of KEY.
Hold only a suffix that could start KEY in the next chunk.  Call with nil
after settlement to flush a harmless suffix and close the receiver."
  (let ((tail "") closed)
    (lambda (chunk)
      (unless closed
        (let* ((text (if (string-empty-p tail) (or chunk "") (concat tail chunk)))
               (size (length text)) (echo (string-search key text))
               (end (or echo (and chunk
                                  (cl-loop for i from (max 0 (- size (1- (length key)))) below size
                                           when (eq t (compare-strings text i nil key 0 (- size i))) return i))
                        size)))
          (setq closed (or echo (null chunk)) tail (if closed "" (substring text end)))
          (when (> end 0) (funcall record (if (= end size) text (substring text 0 end)))))))))

(defun ende-eval-provider--settings (request)
  "Select only the declared nonsecret settings from REQUEST."
  (let* ((profile (alist-get 'profile request)) (tools (alist-get 'tools request))
         (effort (assq 'effort profile)) (budget (assq 'output_tokens profile)))
    (mapc #'ende-eval-provider--string (ende-eval-provider--array tools))
    (when (and budget (not (and (integerp (cdr budget)) (> (cdr budget) 0))))
      (ende-eval-provider--invalid "invalid-output-tokens"))
    `((provider . ,(ende-eval-provider--string (alist-get 'provider profile)))
      (model . ,(ende-eval-provider--string (alist-get 'model profile)))
      (api . ,(ende-eval-provider--string (alist-get 'api profile)))
      ,@(when (assq 'auth_method profile) (list (assq 'auth_method profile)))
      ,@(when effort `((effort . ,(ende-eval-provider--string (cdr effort)))))
      ,@(when budget (list budget)) (tools . ,tools))))

(defun ende-eval-provider--key-profile (name model api)
  (unless (or (assq name ende-provider-config--services) (assq name ende-builtin-provider-settings)
              (assq name ende-custom-providers))
    (ende-eval-provider--unsupported "unsupported-provider"))
  ;; Reject OAuth aliases before profile composition consults the account store.
  (let ((base (ende-provider-config-resolve name)))
    (unless (and (eq (plist-get base :auth-method) 'auth-source)
                 (not (eq (plist-get base :service) 'openai-codex)))
      (ende-eval-provider--unsupported "api-key-required"))
    (unless (eq (plist-get base :transport) 'auto)
      (ende-eval-provider--unsupported "unsupported-transport"))
    (unless (memq api (ende-provider-config-supported-apis base))
      (ende-eval-provider--unsupported "unsupported-api"))
    (when (and (plist-get base :models-explicit-p) (not (member model (plist-get base :models))))
      (ende-eval-provider--unsupported "model-not-configured")))
  (ende-provider-profile-for-model name model api))

(defun ende-eval-provider--resolve (settings)
  "Resolve SETTINGS without looking up an account, credentials or live models."
  (let* ((name (intern-soft (alist-get 'provider settings)))
         (api (intern-soft (alist-get 'api settings))) (model (alist-get 'model settings))
         (profile
          (if (not (assq 'auth_method settings))
              (ende-eval-provider--key-profile name model api)
            (unless (and (equal (alist-get 'auth_method settings) "chatgpt-plan-oauth")
                         (eq name 'openai-codex) (eq api 'openai-responses))
              (ende-eval-provider--unsupported "unsupported-auth-method"))
            (when (assq 'output_tokens settings) (ende-eval-provider--unsupported "unsupported-output-tokens"))
            (ende-codex--account-profile
             (ende-provider-config-resolve name model api '(:auth-method chatgpt-plan-oauth :transport auto)))))
         (effort (alist-get 'effort settings)) (budget (alist-get 'output_tokens settings)))
    (when effort
      (setq profile (ende-provider-profile-with-control-preferences profile (list :reasoning-effort effort))))
    (when budget (setq profile (plist-put profile :output-tokens budget)))
    (plist-put profile :tool-definitions
               (ende-eval-tools-menu (mapcar #'intern-soft (alist-get 'tools settings)) api))))

(defun ende-eval-provider--builder (profile)
  (pcase (plist-get profile :api)
    ('openai-chat-completions #'ende-llm--request-body)
    ('openai-responses (if (eq (plist-get profile :auth-method) 'chatgpt-plan-oauth)
                           #'ende-codex--request-body #'ende-responses--request-body))
    ('anthropic-messages #'ende-messages--request-body)
    (_ (ende-eval-provider--unsupported "unsupported-api"))))

(defun ende-eval-provider--field (object path)
  (dolist (key path object) (setq object (ende-protocol-json-get key object))))

(defun ende-eval-provider--budget-key (profile)
  (cond ((eq (plist-get profile :api) 'openai-responses) "max_output_tokens")
        ((eq (plist-get profile :service) 'openai) "max_completion_tokens")
        (t "max_tokens")))

(defun ende-eval-provider--encoded (body profile)
  "Observe controls and the ordered tool menu on parsed request BODY."
  (let* ((path (plist-get (ende-provider-control-descriptor profile :reasoning-effort) :path))
         (value (and path (ende-eval-provider--field body path)))
         (field (ende-eval-provider--budget-key profile)) (budget (gethash field body))
         (tools (gethash "tools" body))
         (menu (if (eq (plist-get profile :auth-method) 'chatgpt-plan-oauth)
                   (and (= (length tools) 1) (equal (gethash "name" (aref tools 0)) "ende")
                        (gethash "tools" (aref tools 0)))
                 tools))
         (names (mapcar (lambda (item) (gethash "name" (or (gethash "function" item) item))) menu)))
    `((model . ,(or (gethash "model" body) :null)) (effort . ,(or value :null))
      (effort_path . ,(if value (vconcat path) :null)) (output_tokens . ,(or budget :null))
      (output_tokens_field . ,(if budget field :null)) (tools . ,(vconcat names)))))

(defun ende-eval-provider--prepare (state)
  "Check the resolved profile and the actual adapter encoding for STATE."
  (let* ((settings (ende-eval-provider--s-requested state)) (profile (ende-eval-provider--resolve settings))
         (api (plist-get profile :api)) (explicit (alist-get 'effort settings))
         (active (ende-provider-active-reasoning-effort profile))
         (desc (ende-provider-control-descriptor profile :reasoning-effort))
         (budget (plist-get profile :output-tokens)) (capacity (plist-get profile :max-output-tokens))
         (menu (vconcat (mapcar (lambda (tool) (alist-get :name (alist-get :function tool)))
                                (plist-get profile :tool-definitions)))))
    (setf (ende-eval-provider--s-resolved state)
          `((provider . ,(symbol-name (plist-get profile :name)))
            (service . ,(if-let* ((service (plist-get profile :service))) (symbol-name service) :null))
            (auth_method . ,(symbol-name (plist-get profile :auth-method))) (model . ,(plist-get profile :model))
            (api . ,(symbol-name api)) (transport . ,(symbol-name (plist-get profile :transport)))
            (effort . ,(or active :null)) (output_tokens . ,(or budget :null))
            (max_output_tokens . ,(or capacity :null)) (tools . ,menu)))
    (when (and explicit (or (not desc) (not (equal explicit active))
                            (ende-provider-control-compatibility-error profile)
                            (and (plist-member desc :choices) (not (member explicit (plist-get desc :choices))))
                            (and (plist-member desc :values) (not (assoc explicit (plist-get desc :values))))))
      (ende-eval-provider--unsupported "unsupported-effort"))
    (when (or (and budget capacity (> budget capacity)) (and (eq api 'anthropic-messages) (not budget)))
      (ende-eval-provider--unsupported "unsupported-output-tokens"))
    (ende-provider-validate-profile profile)
    ;; No prompt, tool result or credential is needed to validate model knobs.
    (let* ((body (funcall (ende-eval-provider--builder profile) '((:role "user" :content "preflight")) profile))
           (encoded (ende-eval-provider--encoded (ende-protocol-json-read-string (json-encode body)) profile)))
      (setf (ende-eval-provider--s-encoded state) encoded)
      (unless (and (equal (alist-get 'model settings) (alist-get 'model encoded))
                   (equal (alist-get 'tools settings) (alist-get 'tools encoded)))
        (ende-eval-provider--invalid "adapter-profile-mismatch"))
      (unless (equal (or budget :null) (alist-get 'output_tokens encoded))
        (ende-eval-provider--unsupported "output-tokens-not-encoded"))
      (unless (equal (if active (ende-controls--wire-value :reasoning-effort desc active) :null)
                     (alist-get 'effort encoded))
        (ende-eval-provider--unsupported "effort-not-encoded")))
    profile))

(defun ende-eval-provider--native-json (value)
  "Carry native VALUE as JSON text, preserving arbitrary keys and empty objects."
  (json-serialize value :null-object nil :false-object :false))

(defun ende-eval-provider--call (call)
  ;; Even a rejected tool call must be replayable beside its error response.
  (list :id (ende-eval-provider--string (alist-get 'id call))
        :name (ende-eval-provider--string (alist-get 'name call))
        :arguments (ende-eval-provider--string (alist-get 'arguments call) t)))

(defun ende-eval-provider--message (message api)
  "Restore a supervisor MESSAGE for API without duplicating native call items."
  (let* ((role (alist-get 'role message)) (text (ende-eval-provider--string (alist-get 'content message) t))
         (base (list :role role :content text)))
    (pcase role
      ((or "user" "system") base)
      ("tool" (append base (list :tool-call-id (ende-eval-provider--string (alist-get 'id message)))))
      ("assistant"
       (let* ((calls (mapcar #'ende-eval-provider--call (ende-eval-provider--array (alist-get 'calls message []))))
              (replay (alist-get 'replay message)) (items (alist-get 'items_json replay))
              (reasoning (alist-get 'reasoning_content replay)))
         (append base (list :tool-calls calls)
                 (when reasoning (list :reasoning-content (ende-eval-provider--string reasoning t)))
                 (when items
                   (unless (and (memq api '(openai-responses anthropic-messages))
                                (equal (alist-get 'api replay) (symbol-name api)))
                     (ende-eval-provider--invalid "replay-api-mismatch"))
                   (let ((native (ende-eval-provider--array (ende-protocol-json-read-string items))))
                     (unless (cl-every #'hash-table-p native) (ende-eval-provider--invalid "invalid-replay"))
                     (when (eq api 'openai-responses) (mapc #'ende-codex--validate-output-item native))
                     ;; Responses converts parsed booleans itself.  Messages
                     ;; forwards native blocks directly to the json-encode writer.
                     (list :protocol-items (cons api (if (eq api 'anthropic-messages)
                                                        (mapcar #'ende-protocol-json-for-request native)
                                                      (append native nil)))))))))
      (_ (ende-eval-provider--invalid "invalid-role")))))

(defun ende-eval-provider--assistant (result)
  "Project RESULT to an appendable, ordered assistant message."
  (let* ((calls (plist-get result :tool-calls)) (items (plist-get result :protocol-items))
         (reasoning (plist-get result :reasoning-content))
         (replay (append (when reasoning `((reasoning_content . ,reasoning)))
                         (when items `((api . ,(symbol-name (car items)))
                                       (items_json . ,(ende-eval-provider--native-json (vconcat (cdr items)))))))))
    `((role . "assistant") (content . ,(ende-eval-provider--string (plist-get result :content) t))
      (calls . ,(vconcat (mapcar (lambda (c) `((id . ,(ende-eval-provider--string (plist-get c :id)))
                                              (name . ,(ende-eval-provider--string (plist-get c :name)))
                                              (arguments . ,(ende-eval-provider--string (plist-get c :arguments) t)))) calls)))
      ,@(when replay `((replay . ,replay))))))

(defun ende-eval-provider--with-key (profile key function)
  "Run FUNCTION with a continuity-bound PROFILE in a private temporary HOME."
  (let ((home (getenv "HOME")))
    (unless (and key (not (string-empty-p key)) (not (string-match-p "[[:cntrl:]]" key)))
      (ende-eval-provider--invalid "credential-unavailable"))
    (unless (and home (file-name-absolute-p home) (not (file-remote-p home)))
      (ende-eval-provider--invalid "private-home-unavailable"))
    (let* ((dir (file-name-as-directory (make-temp-file (expand-file-name ".ende-eval-" home) t)))
           (auth-sources (list (expand-file-name "authinfo" dir))) (auth-source-debug nil)
           (temporary-file-directory dir) (default-directory dir) (user-emacs-directory dir)
           (make-backup-files nil) (auto-save-default nil) (coding-system-for-write 'utf-8-unix)
           ;; In particular, curl and preparation workers do not inherit ANY key.
           (process-environment (cl-remove-if-not (lambda (s) (string-match-p "\\`\\(?:PATH\\|LANG\\|LC_ALL\\|TZ\\)=" s))
                                                  process-environment)))
      (unwind-protect
          (progn
            (setenv "HOME" dir) (setenv "TMPDIR" dir)
            (if (eq (plist-get profile :auth-method) 'chatgpt-plan-oauth)
                ;; The host checked these grants on the bound registration.
                ;; Keep the one-round bearer outside the profile and recorder.
                (cl-letf (((symbol-function 'ende-codex--resolve-auth)
                           (lambda (callback connection)
                             (unless (eq (plist-get connection :auth-method) 'chatgpt-plan-oauth)
                               (ende-eval-provider--invalid "credential-unavailable"))
                             (funcall callback (list :auth-method 'chatgpt-plan-oauth :access-token key
                                                     :account (plist-get profile :account)
                                                     :scope "offline_access chatgpt.tokens.use.direct"))
                             nil)))
                  (funcall function profile key))
              (with-file-modes #o600
                (with-temp-file (car auth-sources)
                  (insert (format "machine %S port %d login %S password %S\n" (plist-get profile :auth-source-host)
                                  (plist-get profile :auth-source-port) (plist-get profile :auth-source-user) key))))
              (let ((bound (ende-credentials-capture profile)))
                (unless (equal key (ignore-errors (ende-credentials-secret bound)))
                  (ende-eval-provider--invalid "credential-unavailable"))
                (funcall function bound key))))
        (delete-directory dir t)))))

(defun ende-eval-provider--delivered (body api)
  "Return ID/UTF-8 digest pairs for actual tool reply text in wire BODY."
  (let ((rows (ende-eval-provider--array (gethash (if (eq api 'openai-responses) "input" "messages") body))) seen)
    (cl-flet ((record (id content)
                (push `((id . ,(ende-eval-provider--string id))
                        (sha256 . ,(secure-hash 'sha256 (encode-coding-string (ende-eval-provider--string content t) 'utf-8-unix)))) seen)))
      (seq-doseq (row rows)
        (pcase api
          ('openai-responses (when (equal (gethash "type" row) "function_call_output")
                               (record (gethash "call_id" row) (gethash "output" row))))
          ('openai-chat-completions (when (equal (gethash "role" row) "tool")
                                      (record (gethash "tool_call_id" row) (gethash "content" row))))
          ('anthropic-messages
           (when (equal (gethash "role" row) "user")
             (seq-doseq (block (ende-eval-provider--array (gethash "content" row)))
               (when (equal (gethash "type" block) "tool_result")
                 (record (gethash "tool_use_id" block) (gethash "content" block)))))))))
    (vconcat (nreverse seen))))

(defun ende-eval-provider--evidence (state turn profile)
  "Read only TURN's physical HTTP send, even after errors or cancellation."
  (let ((until (+ (float-time) ende-eval-provider--drain-seconds))
        (file (ende-recorder-run-file (ende-recorder-turn-run turn))))
    (while (and ende-recorder--pending (< (float-time) until)) (accept-process-output nil 0.02))
    (when (file-exists-p file)
      (let ((db (ende-recorder-open-reader file)))
        (unwind-protect
            (when-let* ((row (car (sqlite-select db "SELECT e.time,b.bytes FROM events e LEFT JOIN blobs b ON b.hash=e.payload
                           WHERE e.attempt=? AND e.kind='send' ORDER BY e.seq LIMIT 1" (vector (ende-recorder-turn-attempt turn))))))
              (setf (ende-eval-provider--s-sent-at state) (car row))
              (let ((body (ende-protocol-json-read-string (decode-coding-string (cadr row) 'utf-8-unix))))
                (setf (ende-eval-provider--s-delivered state) (ende-eval-provider--delivered body (plist-get profile :api))
                      (ende-eval-provider--s-delivery-known state) t
                      (ende-eval-provider--s-encoded state) (ende-eval-provider--encoded body profile))))
          (sqlite-close db))))))

(defun ende-eval-provider--observe (state api event key)
  "Collect additional wire reports not exposed as normalized metadata events."
  (let* ((wire (plist-get event :value))
         (data (pcase api
                 ('anthropic-messages (when (equal (ende-protocol-json-get "type" wire) "message_start")
                                        (gethash "message" wire)))
                 ('openai-responses (ende-protocol-json-get "response" wire))
                 ('openai-chat-completions wire)))
         (model (ende-protocol-json-get "model" data))
         (provider (ende-protocol-json-get "provider" data))
         (effort (or (ende-eval-provider--field data '("reasoning" "effort"))
                     (ende-protocol-json-get "reasoning_effort" data)))
         (budget (cl-loop for field in '("max_output_tokens" "max_completion_tokens" "max_tokens")
                          thereis (ende-protocol-json-get field data))))
    (when (and (stringp model) (not (string-search key model))) (setf (ende-eval-provider--s-model state) model))
    (when (and (stringp provider) (not (string-search key provider))) (setf (ende-eval-provider--s-provider state) provider))
    (when (and (stringp effort) (not (string-search key effort))) (setf (ende-eval-provider--s-effort state) effort))
    (when (natnump budget) (setf (ende-eval-provider--s-budget state) budget))))

(defun ende-eval-provider--event (state api event)
  (pcase (plist-get event :type)
    (:metadata
     (let ((meta (plist-get event :metadata)))
       (when (eq (plist-get meta :source) :response)
         (when (stringp (plist-get meta :model)) (setf (ende-eval-provider--s-model state) (plist-get meta :model)))
         ;; The Responses adapter supplies its own constant "OpenAI" label.
         (when (and (eq api 'openai-chat-completions) (stringp (plist-get meta :provider)))
           (setf (ende-eval-provider--s-provider state) (plist-get meta :provider))))))
    (:usage (when-let* (((not (plist-get event :estimated))) (usage (plist-get event :usage)))
              (setf (ende-eval-provider--s-usage state) usage)))
    (:partial-result (setf (ende-eval-provider--s-partial state) (plist-get event :result)))))

(defun ende-eval-provider--kind (failure)
  ;; Do not stringify provider text, headers, Lisp conditions or response bodies.
  (let ((kind (and (ende-error-p failure) (ende-error-kind failure))))
    (if (memq kind '(timeout cancelled http startup transport incomplete resource protocol provider unsupported)) kind 'provider)))

(defun ende-eval-provider--work (state messages seconds profile key)
  (when (ende-eval-provider--contains-key-p (cons messages (ende-recorder--settings profile)) key)
    (ende-eval-provider--invalid "credential-in-request"))
  ;; Runner mounts deliberately contain Elisp only, never native code.
  (let* ((ende-recorder--new-version 1)
         (ende-dev-database-file ende-eval-provider-archive-file) (ende-dev-recording-enabled t)
         (api (plist-get profile :api)) (deadline (+ (float-time) seconds)) done cancel value receive
         (callbacks (ende-recorder-callbacks
                     messages (list :on-start (lambda (fn) (setq cancel fn))
                                    :on-event (lambda (event)
                                                (when (and (memq (plist-get event :type) '(:metadata :usage :partial-result))
                                                           (not (ende-eval-provider--contains-key-p event key)))
                                                  (ende-eval-provider--event state api event)))
                                    :on-done (lambda (v) (setq value v done 'ok))
                                    :on-error (lambda (v) (setq done (ende-eval-provider--kind v)))) profile))
         (turn (plist-get callbacks :recording)) (complete (plist-get callbacks :on-done)) (failure (plist-get callbacks :on-error))
         (fail (lambda (v) (funcall failure (ende-error-create :kind (ende-eval-provider--kind v) :message "Provider request failed"))))
         (start-http (symbol-function 'ende-curl-start-request))
         (dispatch-events (symbol-function 'ende-stream-dispatch-events)))
    ;; The recorder settles before notifying the caller. Reject contaminated
    ;; results (including native replay) there, rather than editing a signature.
    (setf (plist-get callbacks :on-error) fail
          (plist-get callbacks :on-done) (lambda (v) (if (ende-eval-provider--contains-key-p v key)
                                                         (funcall fail nil) (funcall complete v))))
    (cl-letf (((symbol-function 'ende-openrouter-batch-auto-fallback-p) #'ignore)
              ((symbol-function 'ende-curl-start-request)
               (lambda (&rest options)
                 (when-let* ((record (plist-get options :observe-body)))
                   (setq receive (ende-eval-provider--receive-guard record key))
                   (setf (plist-get options :observe-body) receive))
                 (apply start-http options)))
              ;; Messages has no model metadata callback; Responses does not
              ;; expose echoed controls. Observe their already-parsed SSE events.
              ((symbol-function 'ende-stream-dispatch-events)
               (lambda (stream events fn)
                 (when (eq turn (ende-transport-recording (ende-stream-lifecycle stream)))
                   (dolist (event events) (ende-eval-provider--observe state api event key)))
                 (funcall dispatch-events stream events fn))))
      (unwind-protect
          (progn
            (setf (ende-eval-provider--s-attempted state) t (ende-eval-provider--s-started state) (float-time))
            (ende-llm-default messages callbacks profile)
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output nil (max 0 (min 0.05 (- deadline (float-time))))))
            (pcase done
              ('ok (setf (ende-eval-provider--s-assistant state) (ende-eval-provider--assistant value)
                         (ende-eval-provider--s-status state) "ok"))
              ((or 'nil 'timeout) (setf (ende-eval-provider--s-status state) "timeout" (ende-eval-provider--s-error state) "timeout"))
              (_ (setf (ende-eval-provider--s-error state) (symbol-name done)))))
        (unless done (when cancel (ignore-errors (funcall cancel))))
        (when receive (funcall receive nil))
        (let ((observed (or value (ende-eval-provider--s-partial state))))
          (when-let* ((usage (plist-get observed :usage))) (setf (ende-eval-provider--s-usage state) usage))
          (when-let* ((finish (plist-get observed :finish-reason)))
            (when (stringp finish) (setf (ende-eval-provider--s-finish state) finish))))
        (unless (ende-recorder-turn-settled turn)
          (ende-recorder-settle turn nil (ende-error-create :kind 'transport :message "Worker stopped")))
        ;; Missing or malformed recorder data means unknown, never inferred delivery.
        (ignore-errors (ende-eval-provider--evidence state turn profile))))))

(defun ende-eval-provider--reply (state round)
  (let* ((usage (ende-eval-provider--s-usage state)) (counts (ende--usage-token-counts usage))
         (partial (and (not (ende-eval-provider--s-assistant state)) (ende-eval-provider--s-partial state)
                       (ignore-errors (ende-eval-provider--assistant (ende-eval-provider--s-partial state))))))
    (unless (plist-get counts :cached)
      (setf (plist-get counts :cached) (ende--usage-number usage :cache_read_input_tokens)))
    `((status . ,(ende-eval-provider--s-status state))
      (requested . ,(or (ende-eval-provider--s-requested state) :null))
      (resolved . ,(or (ende-eval-provider--s-resolved state) :null)) (encoded . ,(or (ende-eval-provider--s-encoded state) :null))
      ,@(when round
          `((attempted . ,(or (ende-eval-provider--s-attempted state) :false)) (started . ,(ende-eval-provider--s-started state))
            (reported . ((model . ,(or (ende-eval-provider--s-model state) :null)) (provider . ,(or (ende-eval-provider--s-provider state) :null))
                         (effort . ,(or (ende-eval-provider--s-effort state) :null)) (output_tokens . ,(or (ende-eval-provider--s-budget state) :null))
                         (finish_reason . ,(or (ende-eval-provider--s-finish state) :null))))
            (usage . ,(cl-loop for (json . key) in '((input . :input) (output . :output) (cached . :cached) (cache_write . :cache-write) (total . :total))
                               collect (cons json (or (plist-get counts key) :null))))
            (sent_at . ,(or (ende-eval-provider--s-sent-at state) :null)) (delivery_known . ,(or (ende-eval-provider--s-delivery-known state) :false))
            (delivered . ,(or (ende-eval-provider--s-delivered state) []))
            ,@(when (ende-eval-provider--s-assistant state) `((assistant . ,(ende-eval-provider--s-assistant state))))
            ,@(when partial `((partial_assistant . ,partial)))))
      ,@(when (ende-eval-provider--s-error state) `((error . ,(ende-eval-provider--s-error state)))))))

(defun ende-eval-provider-step (request)
  "Run one offline preflight or recorded HTTP round from JSON alist REQUEST.
Return a JSON object with symbol keys, vector arrays, :null and :false."
  (let ((state (make-ende-eval-provider--state)) round
        (ende-provider-discovery-enabled nil) (ende-debugging-enabled nil)
        (auth-source-debug nil) (inhibit-message t) (message-log-max nil))
    (condition-case err
        (let* ((op (alist-get 'op request)) (seconds (alist-get 'seconds request))
               (key (and (setq round (equal op "round")) (getenv "ENDE_EVAL_API_KEY"))))
          (unless (or round (equal op "preflight")) (ende-eval-provider--invalid "invalid-operation"))
          (when (and key (not (string-empty-p key)) (ende-eval-provider--contains-key-p request key))
            (ende-eval-provider--invalid "credential-in-request"))
          (setf (ende-eval-provider--s-requested state) (ende-eval-provider--settings request))
          (unless (and (integerp seconds) (> seconds 0)) (ende-eval-provider--invalid "invalid-deadline"))
          (when-let* ((transport (assq 'transport (alist-get 'profile request))))
            (unless (equal (cdr transport) "auto") (ende-eval-provider--unsupported "unsupported-transport")))
          (let* ((profile (ende-eval-provider--prepare state)) (api (plist-get profile :api))
                 (messages (mapcar (lambda (m) (ende-eval-provider--message m api))
                                   (ende-eval-provider--array (alist-get 'messages request)))))
            (if round
                (ende-eval-provider--with-key profile key (apply-partially #'ende-eval-provider--work state messages seconds))
              (setf (ende-eval-provider--s-status state) "ready"))))
      (ende-eval-provider--unsupported (setf (ende-eval-provider--s-status state) (if round "error" "unsupported")
                                             (ende-eval-provider--s-error state) (cadr err)))
      (ende-eval-provider--invalid (setf (ende-eval-provider--s-error state) (cadr err)))
      ((error quit) (setf (ende-eval-provider--s-error state) "worker-error")))
    (ende-eval-provider--reply state round)))

(provide 'ende-eval-provider)
;;; ende-eval-provider.el ends here
