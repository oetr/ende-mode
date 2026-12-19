;;; ende-mcp.el --- Job-owned MCP tool sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Tools-only MCP client.  The peer never chooses a grant, a transport,
;; another server, or a method to execute on the host.

;;; Code:

(require 'cl-lib)
(require 'ende-chat-config)
(require 'ende-stream)
(require 'ende-mcp-http)
(require 'ende-worker)

(defcustom ende-mcp-request-timeout 30
  "Maximum seconds to wait for one MCP exchange."
  :type 'natnum :group 'ende)

(defcustom ende-mcp-max-message-bytes (* 1024 1024)
  "Maximum bytes sent or received in one MCP exchange."
  :type 'natnum :group 'ende)

(defconst ende-mcp--versions '("2025-11-25" "2025-06-18" "2025-03-26"))
(defconst ende-mcp--max-pages 32)

(cl-defstruct (ende-mcp-client (:constructor ende-mcp--client))
  name transport cwd grants version ready tools closed
  (sequence 0) pending timer callback (received 0)
  process stderr input http-session http-requests)

(defun ende-mcp--resolve-cwd (cwd root)
  "Resolve an optional stdio CWD against job ROOT without disclosing paths."
  (when cwd
    (unless (or (file-name-absolute-p cwd)
                (and root (file-name-absolute-p root) (not (file-remote-p root))))
      (error "Relative MCP cwd requires an explicit local project root"))
    (condition-case nil
        (ende-tools-resolve-host-cwd cwd root)
      (error (error "MCP cwd must be an existing local directory")))))

(defun ende-mcp-clients (grants &optional root)
  "Create unstarted clients for frozen GRANTS under explicit project ROOT."
  (let ((catalog (ende-chat-config-mcp-catalog)) clients)
    (dolist (grant grants)
      (pcase-let* ((`(,_ ,server ,_ ,binding . ,_) grant)
                   (entry (assq server catalog)))
        (unless (and entry (equal binding (nth 2 entry)))
          (error "MCP catalog binding for %s changed; resolve policy again" server))
        (let ((client (or (alist-get server clients)
                          (setf (alist-get server clients)
                                (ende-mcp--client :name server :transport (cadr entry)
                                                  :cwd (ende-mcp--resolve-cwd (nth 3 entry) root))))))
          (push grant (ende-mcp-client-grants client)))))
    (mapcar #'cdr (cl-sort clients #'string< :key #'car))))

(defun ende-mcp--settle (client value failure)
  "Settle CLIENT's current exchange once with VALUE or FAILURE."
  (when-let* ((callback (ende-mcp-client-callback client)))
    (when-let* ((timer (ende-mcp-client-timer client))) (cancel-timer timer))
    (setf (ende-mcp-client-callback client) nil (ende-mcp-client-pending client) nil
          (ende-mcp-client-timer client) nil)
    (funcall callback value failure)))

(defun ende-mcp--disconnect (client &optional failure)
  "Release CLIENT's transport and invalidate its discovered tools.
When FAILURE is non-nil, settle the abandoned exchange; otherwise cancel it."
  (when-let* ((timer (ende-mcp-client-timer client))) (cancel-timer timer))
  (mapc #'ende-mcp-http-cancel (ende-mcp-client-http-requests client))
  (setf (ende-mcp-client-http-requests client) nil)
  (when-let* ((session (ende-mcp-client-http-session client)))
    (setf (ende-mcp-client-http-session client) nil)
    (unless (eq failure :expired)
      (ende-mcp-http-start (cadr (ende-mcp-client-transport client))
                           :session session :version (ende-mcp-client-version client)
                           :timeout 2 :limit 4096)))
  (let ((process (ende-mcp-client-process client)) (stderr (ende-mcp-client-stderr client)))
    (setf (ende-mcp-client-process client) nil (ende-mcp-client-stderr client) nil
          (ende-mcp-client-timer client) nil (ende-mcp-client-input client) nil
          (ende-mcp-client-version client) nil (ende-mcp-client-tools client) nil
          (ende-mcp-client-ready client) nil)
    (when (and process (process-live-p process)) (ende-ignore-errors #'process-send-eof process))
    (ende-transport-cleanup-resources nil nil (list process stderr)))
  (if failure (ende-mcp--settle client nil failure)
    (setf (ende-mcp-client-callback client) nil (ende-mcp-client-pending client) nil)))

(defun ende-mcp-close (client)
  "Cancel any exchange and close CLIENT permanently."
  (setf (ende-mcp-client-closed client) t)
  (ende-mcp--disconnect client))

(defun ende-mcp--receive (client message)
  "Process one decoded JSON-RPC MESSAGE from CLIENT's transport."
  (unless (equal (ende-protocol-json-get "jsonrpc" message) "2.0") (error "Invalid MCP message"))
  (let ((method (gethash "method" message)) (id (gethash "id" message))
        (failure (gethash "error" message)) (result (gethash "result" message)))
    (cond
     ((stringp method)
      (cond
       (id
        (unless (or (integerp id) (stringp id)) (error "Invalid MCP request ID"))
        (ende-mcp--write client
                         (append (list :jsonrpc "2.0" :id id)
                                 (if (equal method "ping") (list :result (make-hash-table))
                                   (list :error '(:code -32601 :message "Method not found"))))
                         #'ignore))
       ((equal method "notifications/tools/list_changed")
        (setf (ende-mcp-client-ready client) nil (ende-mcp-client-tools client) nil))))
     ((not (and id (equal id (ende-mcp-client-pending client))
                (or (and (hash-table-p result) (not (ende-protocol-json-has-key-p "error" message)))
                    (and (hash-table-p failure) (not (ende-protocol-json-has-key-p "result" message))))))
      (error "Invalid MCP response"))
     (failure
      ;; The peer's error data/message may contain headers, arguments or launch data.
      (let ((code (gethash "code" failure)))
        (ende-mcp--settle client nil (if (integerp code) (format "MCP request failed (%d)" code) "MCP request failed"))))
     (t (ende-mcp--settle client result nil)))))

(defun ende-mcp--stdio-input (client process chunk)
  "Frame complete newline-delimited messages from PROCESS's CHUNK for CLIENT."
  (when (eq process (ende-mcp-client-process client))
    (condition-case nil
        (progn
          (when (> (cl-incf (ende-mcp-client-received client) (string-bytes chunk)) ende-mcp-max-message-bytes)
            (error "MCP response too large"))
          (let ((start 0) end)
            (while (and (eq process (ende-mcp-client-process client))
                        (setq end (string-search "\n" chunk start)))
              (let ((line (ende-mcp-client-input client)))
                (ende-stream-text-append line (substring chunk start end))
                (setq start (1+ end))
                (setf (ende-mcp-client-input client) (ende-stream-text-create))
                (ende-mcp--receive client (ende-protocol-json-read-string (ende-stream-text-string line)))))
            (when (eq process (ende-mcp-client-process client))
              (ende-stream-text-append (ende-mcp-client-input client) (substring chunk start)))))
      (error (ende-mcp--disconnect client "Invalid or oversized MCP stdio response")))))

(defun ende-mcp--stdio-open (client)
  "Start CLIENT's local server directly, without a shell or chat environment."
  (let ((default-directory (or (ende-mcp-client-cwd client) (ende-curl-local-directory)))
        (process-environment
         (cl-remove-if-not (lambda (entry) (member (substring entry 0 (string-search "=" entry))
                                                  '("HOME" "PATH" "USER" "LOGNAME" "LANG" "TMPDIR" "TMP" "TEMP"
                                                    "APPDATA" "LOCALAPPDATA" "SystemRoot" "SYSTEMROOT" "USERPROFILE")))
                           (default-value 'process-environment))))
    (setf (ende-mcp-client-input client) (ende-stream-text-create)
          (ende-mcp-client-stderr client)
          (make-pipe-process :name "ende-mcp-stderr" :buffer nil :filter #'ignore :sentinel #'ignore :noquery t)
          (ende-mcp-client-process client)
          (make-process :name "ende-mcp" :buffer nil :connection-type 'pipe :coding 'utf-8-unix :noquery t
                        :command (cdr (ende-mcp-client-transport client)) :stderr (ende-mcp-client-stderr client)
                        :filter (ende-worker-main-callback (apply-partially #'ende-mcp--stdio-input client))
                        :sentinel (ende-worker-main-callback
                                   (lambda (process _event)
                                     (when (and (eq process (ende-mcp-client-process client)) (not (process-live-p process)))
                                       (ende-mcp--disconnect client "MCP stdio server disconnected"))))))))

(defun ende-mcp--http-write (client object json ack)
  "Send OBJECT encoded as JSON, routing replies or acceptance ACK to CLIENT."
  ;; A server can interleave requests (e.g. pings) before our own response.
  (when (>= (length (ende-mcp-client-http-requests client)) 8) (error "Too many concurrent MCP requests"))
  (let ((request
         (ende-mcp-http-start
          (cadr (ende-mcp-client-transport client)) :body json :id (unless ack (plist-get object :id))
          :version (ende-mcp-client-version client) :session (ende-mcp-client-http-session client)
          :timeout ende-mcp-request-timeout :limit ende-mcp-max-message-bytes
          :on-session (when (equal (plist-get object :method) "initialize")
                        (lambda (id) (setf (ende-mcp-client-http-session client) id)))
          :on-message (apply-partially #'ende-mcp--receive client)
          :on-end (lambda (request message failure)
                    (setf (ende-mcp-client-http-requests client) (delq request (ende-mcp-client-http-requests client)))
                    (cond
                     (failure (ende-mcp--disconnect client failure))
                     (ack (funcall ack))
                     (t (setf (ende-mcp-client-received client) (ende-mcp-http-bytes request))
                        (condition-case nil (ende-mcp--receive client message)
                          (error (ende-mcp--disconnect client "Invalid MCP HTTP response")))))))))
    (unless (ende-transport-session-terminal (ende-mcp-http-lifecycle request))
      (push request (ende-mcp-client-http-requests client)))))

(defun ende-mcp--write (client object ack)
  "Send JSON-RPC OBJECT to CLIENT.  Call ACK when a one-way write is accepted."
  (let ((json (json-serialize object)))
    (when (> (string-bytes json) ende-mcp-max-message-bytes) (error "MCP request too large"))
    (pcase (car (ende-mcp-client-transport client))
      ('stdio
       (unless (ende-mcp-client-process client) (ende-mcp--stdio-open client))
       (ende-worker-send (ende-mcp-client-process client) (concat json "\n"))
       (when ack (funcall ack)))
      ('http (ende-mcp--http-write client object json ack))
      (_ (error "Unsupported MCP transport")))))

(defun ende-mcp--exchange (client method params callback &optional notify)
  "Send METHOD with PARAMS to CLIENT and call CALLBACK with (RESULT FAILURE).
For NOTIFY, omit the request ID and wait only for transport acceptance."
  (cond
   ((ende-mcp-client-closed client) (funcall callback nil "MCP session closed"))
   ((ende-mcp-client-callback client) (funcall callback nil "MCP session busy"))
   (t
    (let ((id (unless notify (cl-incf (ende-mcp-client-sequence client)))))
      (setf (ende-mcp-client-callback client) callback (ende-mcp-client-pending client) id
            (ende-mcp-client-received client) 0)
      (condition-case nil
          (progn
            (unless (and (> ende-mcp-request-timeout 0) (> ende-mcp-max-message-bytes 0))
              (error "Invalid MCP limits"))
            (setf (ende-mcp-client-timer client)
                  (run-at-time ende-mcp-request-timeout nil #'ende-mcp--disconnect client "MCP request timed out"))
            (ende-mcp--write client (append (list :jsonrpc "2.0" :method method) (when id (list :id id))
                                            (when params (list :params params)))
                             (when notify (lambda () (ende-mcp--settle client nil nil)))))
        ((error quit) (ende-mcp--disconnect client "Could not send MCP request")))))))

(defun ende-mcp--call-result (result callback)
  "Deliver the model-facing portion of MCP tool RESULT to handler CALLBACK."
  (let ((content (gethash "content" result)))
    (cond
     ((not (and (vectorp content) (cl-every #'hash-table-p content))) (funcall callback nil "Invalid MCP tool result"))
     ((eq (gethash "isError" result) t)
      (funcall callback nil (concat "MCP tool error: "
                                    (mapconcat #'identity (cl-loop for block across content for text = (gethash "text" block)
                                                                   when (stringp text) collect text) "\n"))))
     (t
      ;; Result, content block and embedded-resource metadata are for the client.
      (cl-loop for block across content do (remhash "_meta" block)
               when (hash-table-p (gethash "resource" block)) do (remhash "_meta" (gethash "resource" block)))
      (funcall callback (append (list :content (ende-protocol-json-for-request content))
                                (when-let* ((structured (gethash "structuredContent" result)))
                                  (list :structuredContent (ende-protocol-json-for-request structured)))) nil)))))

(defun ende-mcp--call (client grant remote arguments callback)
  "Call REMOTE under GRANT on CLIENT with ARGUMENTS and handler CALLBACK."
  (unless (and (ende-mcp-client-ready client) (member grant (plist-get ende-tools--access-config :mcp-tools)))
    (error "MCP tool is not available in this policy"))
  (let ((register ende-tools--register-cancellation-function))
    (when register (funcall register (lambda () (ende-mcp-close client))))
    (cl-labels ((finish (result failure)
                  (when register (funcall register nil))
                  (if failure (funcall callback nil failure) (ende-mcp--call-result result callback))))
      (ende-mcp--exchange
       client "tools/call" (list :name remote :arguments arguments)
       (lambda (result failure)
         (if (not (eq failure :expired)) (finish result failure)
           ;; Reestablish the session, never replay a possibly side-effecting call.
           (ende-mcp--initialize client
                                 (lambda (error)
                                   (finish nil (if error "MCP session expired; reconnect failed; tool was not retried"
                                                 "MCP session expired; reconnected; tool was not retried"))))))))))

(defvar ende-mcp--schema-orders nil
  "Object key orders for up to 16 distinct, byte-bounded discoveries.
Map (BINDING CWD ALIASES) to alias-to-orders tables, newest first.
Never retain clients, grants, descriptions or parameter values.")

(defun ende-mcp--remember-orders (client orders)
  "Publish ORDERS for CLIENT's complete catalog, replacing repeat visits."
  (when (> (hash-table-count orders) 0)
    (let ((key (list (nth 3 (car (ende-mcp-client-grants client)))
                     (ende-mcp-client-cwd client) (mapcar #'car (ende-mcp-client-tools client)))))
      (setq ende-mcp--schema-orders
            (seq-take (cons (cons key orders) (assoc-delete-all key ende-mcp--schema-orders)) 16)))))

(defun ende-mcp--schema-parameters (client grant alias schema orders)
  "Encode SCHEMA for CLIENT's GRANT and ALIAS, staging key order in ORDERS.
Keep the first wire order rather than sorting an existing prompt prefix.
Visit objects in that order, including those inside arrays.  A hint is
usable only for the exact same key set; all values come from SCHEMA."
  (if (= (hash-table-count schema) 1) ; Only the validated type field.
      (ende-protocol-json-for-request schema)
    (let ((prior (cl-loop for ((binding cwd _aliases) . table) in ende-mcp--schema-orders
                          when (and (equal binding (nth 3 grant)) (equal cwd (ende-mcp-client-cwd client)))
                          thereis (gethash alias table)))
          layout)
      (cl-labels
          ((encode (value)
             (cond
              ((and (hash-table-p value) (> (hash-table-count value) 0))
               (let ((keys (pop prior)))
                 (unless (and (= (length keys) (hash-table-count value))
                              (cl-every (lambda (k) (not (eq (gethash k value :missing) :missing))) keys))
                   (setq prior nil keys (cl-loop for k being the hash-keys of value collect k)))
                 (push keys layout)
                 ;; Alists give json-encode an explicit order.  Empty objects
                 ;; must remain hash tables: nil encodes as JSON null.
                 (mapcar (lambda (k) (cons (substring-no-properties k) (encode (gethash k value)))) keys)))
              ((vectorp value) (vconcat (mapcar #'encode value)))
              (t (ende-protocol-json-for-request value)))))
        (prog1 (encode schema)
          (puthash alias (nreverse layout) orders))))))

(defun ende-mcp--selected-tool (client grant spec orders)
  "Construct a transient tool from CLIENT's GRANT and SPEC, staging ORDERS."
  (let* ((schema (gethash "inputSchema" spec)) (description (gethash "description" spec ""))
         (remote (gethash "name" spec))
         (alias (ende-chat-config--mcp-alias (cadr grant) remote)))
    (when (ende-tool--find alias) (error "MCP tool conflicts with registered tool"))
    (unless (and (stringp description) (equal (ende-protocol-json-get "type" schema) "object"))
      (error "Invalid selected MCP tool schema"))
    (cons alias
          (ende-tool--create :name alias :description description :mcp-grant grant
                             :parameters (ende-mcp--schema-parameters client grant alias schema orders)
                             :resource-kind 'mcp :async t
                             :handler (lambda (args _root callback) (ende-mcp--call client grant remote args callback))))))

(defun ende-mcp--collect-tools (client page tools orders)
  "Stage CLIENT's selected schemas from PAGE in TOOLS and their key ORDERS."
  (unless (vectorp page) (error "Invalid MCP tool list"))
  (cl-loop with grants = (ende-mcp-client-grants client)
           with wild = (cl-find "*" grants :key #'caddr :test #'equal)
           for spec across page
           for name = (ende-protocol-json-get "name" spec)
           for grant = (if wild (unless (member name (nth 4 wild)) wild)
                         (cl-find name grants :key #'caddr :test #'equal))
           when grant do
           (unless (ende-chat-config--mcp-tool-name-p name) (error "Invalid MCP tool name"))
           (let ((entry (ende-mcp--selected-tool client grant spec orders)))
             (when (assq (car entry) tools) (error "Duplicate MCP tool"))
             (push entry tools)))
  tools)

(defun ende-mcp--discover (client callback)
  "Read CLIENT's paginated tool list and publish only selected schemas, atomically."
  (let ((grants (ende-mcp-client-grants client))
        (orders (make-hash-table :test #'eq)) tools cursors (bytes 0))
    (cl-labels
        ((page (cursor)
           (ende-mcp--exchange
            client "tools/list" (when cursor (list :cursor cursor))
            (lambda (result failure)
              (if failure (funcall callback failure)
                (let ((next (gethash "nextCursor" result)))
                  (cond
                   ((or (> (cl-incf bytes (ende-mcp-client-received client)) (* 4 ende-mcp-max-message-bytes))
                        (not (condition-case nil
                                 (progn (setq tools (ende-mcp--collect-tools client (gethash "tools" result) tools orders)) t)
                               (error nil))))
                    (funcall callback "Invalid or oversized MCP tool list"))
                   (next (if (and (stringp next) (not (string-empty-p next))
                                  (< (length cursors) (1- ende-mcp--max-pages)) (not (member next cursors)))
                             (progn (push next cursors) (page next))
                           (funcall callback "Invalid MCP pagination")))
                   ((and (not (equal (caddr (car grants)) "*")) (/= (length tools) (length grants)))
                    (funcall callback "MCP server did not offer every selected tool"))
                   (t (setf (ende-mcp-client-tools client) (cl-sort tools #'string< :key #'car)
                            (ende-mcp-client-ready client) t)
                      (ende-mcp--remember-orders client orders)
                      (funcall callback nil)))))))))
      (page nil))))

(defun ende-mcp--initialize (client callback)
  "Negotiate a tools session with CLIENT and discover its grants for CALLBACK."
  (ende-mcp--exchange
   client "initialize" (list :protocolVersion (car ende-mcp--versions) :capabilities (make-hash-table)
                             :clientInfo (list :name ende-client-name :version ende-client-version))
   (lambda (result failure)
     (let ((version (ende-protocol-json-get "protocolVersion" result)))
       (cond
        (failure (funcall callback failure))
        ((not (and (member version ende-mcp--versions)
                   (hash-table-p (ende-protocol-json-get "tools" (gethash "capabilities" result)))))
         (funcall callback "MCP server did not negotiate a supported tools protocol"))
        (t (setf (ende-mcp-client-version client) version)
           (ende-mcp--exchange client "notifications/initialized" nil
                               (lambda (_result error)
                                 (if error (funcall callback error) (ende-mcp--discover client callback))) t)))))))

(defun ende-mcp-prepare (clients callback)
  "Discover authorized tools on CLIENTS.  Call CALLBACK with nil or a failure."
  (let ((remaining (cl-remove-if #'ende-mcp-client-ready clients)))
    (cl-labels ((next (failure)
                  (if (or failure (null remaining)) (funcall callback failure)
                    (let ((client (pop remaining)))
                      (funcall (if (ende-mcp-client-version client) #'ende-mcp--discover #'ende-mcp--initialize)
                               client (lambda (error)
                                        (if (eq error :expired) (ende-mcp--initialize client #'next) (next error))))))))
      (next nil))))

(defun ende-mcp-tools (clients policy)
  "Return only discovered tools of CLIENTS that are explicitly granted by POLICY."
  (cl-loop for client in clients when (ende-mcp-client-ready client) append
           (cl-loop for entry in (ende-mcp-client-tools client)
                    when (member (ende-tool-mcp-grant (cdr entry)) (plist-get policy :mcp-tools)) collect entry)))

(provide 'ende-mcp)
;;; ende-mcp.el ends here
