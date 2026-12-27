;;; ende-mcp.el --- Job-owned MCP tool sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Tools-only MCP client.  The peer never chooses a grant, a transport,
;; another server, or a method to execute on the host.

;;; Code:

(require 'cl-lib)
(require 'url-util)
(require 'ende-chat-config)
(require 'ende-file)
(require 'ende-stream)
(require 'ende-mcp-http)
(require 'ende-web-fetch)
(require 'ende-worker)

(defcustom ende-mcp-request-timeout 30
  "Maximum seconds to wait for one MCP exchange."
  :type 'natnum :group 'ende)

(defcustom ende-mcp-max-message-bytes (* 1024 1024)
  "Maximum bytes sent or received in one MCP exchange."
  :type 'natnum :group 'ende)

(defconst ende-mcp--versions '("2025-11-25" "2025-06-18" "2025-03-26"))
(defconst ende-mcp--max-pages 32)
(defconst ende-mcp--max-downloads 8)
(defconst ende-mcp--max-download-bytes (* 128 1024 1024)
  "Maximum aggregate resource bytes in one tool result.")
(defconst ende-mcp--discovery-batch 256
  "Maximum tool schemas staged in one editor turn.")

(cl-defstruct (ende-mcp-client (:constructor ende-mcp--client))
  transport cwd grants version ready tools (catalog-generation 0) closed
  (sequence 0) pending timer callback (received 0)
  process stderr input stdio-stream (stdio-buffered 0) http-session http-requests codex-thread
  downloads download-cancel)

(defun ende-mcp--codex-app-p (client)
  "Whether CLIENT uses the Codex app-server protocol instead of direct MCP."
  (eq (car (ende-mcp-client-transport client)) 'codex-app))

(defun ende-mcp--local-root-p (root)
  "Whether ROOT is an explicit absolute local path."
  (and (stringp root) (file-name-absolute-p root) (not (file-remote-p root))))

(defun ende-mcp--resolve-cwd (cwd root)
  "Resolve an optional stdio CWD against job ROOT without disclosing paths."
  (when cwd
    (unless (or (file-name-absolute-p cwd) (ende-mcp--local-root-p root))
      (error "Relative MCP cwd requires an explicit local project root"))
    (condition-case nil
        (ende-tools-resolve-host-cwd cwd root)
      (error (error "MCP cwd must be an existing local directory")))))

(defun ende-mcp--download-directory-p (directory)
  "Whether DIRECTORY is missing or a directory, without any symlink hops."
  (let ((target (directory-file-name directory)))
    (and (equal target (file-truename target))
         (or (not (file-exists-p target)) (file-directory-p target)))))

(defun ende-mcp--resolve-downloads (downloads root)
  "Freeze DOWNLOADS under explicit job ROOT without creating directories."
  (when downloads
    (let* ((path (plist-get downloads :directory))
           (relative (not (file-name-absolute-p path))))
      (when (and relative (not (ende-mcp--local-root-p root)))
        (error "Relative MCP download directory requires an explicit local project root"))
      (let ((directory
             (condition-case nil
                 ;; Do not dispatch to a file handler while inspecting symlinks.
                 (let* ((file-name-handler-alist nil)
                        (base (when relative (ende-project-normalize-root root)))
                        (dir (file-name-as-directory (expand-file-name path (or base "/")))))
                   (and (or (not base) (string-prefix-p base dir))
                        (ende-mcp--download-directory-p dir)
                        dir))
               (error nil))))
        (unless (ende-mcp--local-root-p directory) (error "Invalid MCP download directory"))
        (plist-put downloads :directory directory)))))

(defun ende-mcp--download-host-allowed-p (downloads origin)
  "Whether DOWNLOADS permits the normalized DNS host in ORIGIN."
  (let ((host (plist-get origin :host)))
    (and (eq (plist-get origin :host-kind) 'dns)
         (cl-some (lambda (pattern)
                    (if-let* ((star (string-search "*" pattern)))
                        (and (string-prefix-p (substring pattern 0 star) host)
                             (when-let* ((dot (string-search "." host)))
                               (equal (substring pattern (1+ star)) (substring host dot))))
                      (equal pattern host)))
                  (plist-get downloads :allowed-hosts)))))

(defun ende-mcp-clients (grants &optional root)
  "Create unstarted clients for frozen GRANTS under explicit project ROOT."
  (let ((catalog (ende-chat-config-mcp-catalog)) clients)
    (pcase-dolist ((and grant `(,_ ,server ,_ ,binding . ,_)) grants)
      (pcase (assq server catalog)
        (`(,_ ,transport ,(pred (equal binding)) ,cwd ,downloads)
         (let ((client
                (or (alist-get server clients)
                    (setf (alist-get server clients)
                          (ende-mcp--client :transport transport
                                            :cwd (ende-mcp--resolve-cwd cwd root)
                                            :downloads (ende-mcp--resolve-downloads downloads root))))))
           (push grant (ende-mcp-client-grants client))))
        (_ (error "MCP catalog binding for %s changed; resolve policy again" server))))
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
  (when-let* ((stream (ende-mcp-client-stdio-stream client))
              (life (ende-stream-lifecycle stream)))
    (setf (ende-mcp-client-stdio-stream client) nil
          (ende-transport-session-terminal life) t)
    (ende-transport-session-cleanup life))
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
          (ende-mcp-client-stdio-buffered client) 0
          (ende-mcp-client-version client) nil (ende-mcp-client-codex-thread client) nil
          (ende-mcp-client-tools client) nil
          (ende-mcp-client-ready client) nil)
    (when (and process (process-live-p process)) (ende-ignore-errors #'process-send-eof process))
    (ende-transport-cleanup-resources nil nil (list process stderr)))
  (if failure (ende-mcp--settle client nil failure)
    (setf (ende-mcp-client-callback client) nil (ende-mcp-client-pending client) nil)))

(defun ende-mcp-close (client)
  "Cancel any exchange or download and close CLIENT permanently."
  (setf (ende-mcp-client-closed client) t)
  ;; A completed RPC's downloads can outlive its stdio process.
  (when-let* ((cancel (ende-mcp-client-download-cancel client)))
    (setf (ende-mcp-client-download-cancel client) nil)
    (funcall cancel))
  (ende-mcp--disconnect client))

(defun ende-mcp--peer-method (client method id)
  "Handle METHOD from CLIENT's peer without settling our pending request.
A non-nil ID requires a response.  Never grant approvals or provide input."
  (cond
   (id
    (unless (or (integerp id) (stringp id)) (error "Invalid MCP request ID"))
    (ende-mcp--write
     client (cond
             ((and (ende-mcp--codex-app-p client) (equal method "mcpServer/elicitation/request"))
              (list :id id :result '(:action "decline" :content :null)))
             ((and (not (ende-mcp--codex-app-p client)) (equal method "ping"))
              (list :id id :result (make-hash-table)))
             (t (list :id id :error '(:code -32601 :message "Method not found"))))
     #'ignore))
   ((and (not (ende-mcp--codex-app-p client)) (equal method "notifications/tools/list_changed"))
    (cl-incf (ende-mcp-client-catalog-generation client))
    (setf (ende-mcp-client-ready client) nil (ende-mcp-client-tools client) nil))))

(defun ende-mcp--receive (client message)
  "Process one decoded JSON-RPC MESSAGE from CLIENT's transport."
  (unless (and (hash-table-p message)
               (equal (gethash "jsonrpc" message :absent) (if (ende-mcp--codex-app-p client) :absent "2.0")))
    (error "Invalid MCP message"))
  (let ((method (gethash "method" message)) (id (gethash "id" message)))
    (cond
     ((stringp method) (ende-mcp--peer-method client method id))
     ((not (and id (equal id (ende-mcp-client-pending client)))) (error "Invalid MCP response"))
     (t
      ;; Exactly one object is required.  JSON null is present, not absent.
      (let ((result (gethash "result" message :absent)) (failure (gethash "error" message :absent)))
        (cond
         ((and (hash-table-p result) (eq failure :absent)) (ende-mcp--settle client result nil))
         ((and (hash-table-p failure) (eq result :absent))
          ;; The peer's error message and data may contain private information.
          (let ((code (gethash "code" failure)))
            (ende-mcp--settle client nil (if (integerp code) (format "MCP request failed (%d)" code)
                                           "MCP request failed"))))
         (t (error "Invalid MCP response"))))))))

(defun ende-mcp--stdio-reader (client)
  "Return a line reader for CLIENT, accounting for undelivered input.
A response callback can start a new exchange while later bytes are already
queued.  Transfer only complete lines to the current exchange's byte count."
  (let ((line (ende-mcp-client-input client)) (bytes 0))
    (lambda (chunk start end)
      (let* ((newline (ende-protocol-find-newline chunk start end))
             (next (if newline (1+ newline) end))
             ;; JSON accepts the delimiter as whitespace.  Keep whole chunks.
             (part (if (and (zerop start) (= next (length chunk))) chunk (substring chunk start next))))
        (ende-stream-text-append line part t)
        (cl-incf bytes (string-bytes part))
        (when newline
          (cl-decf (ende-mcp-client-stdio-buffered client) bytes)
          (cl-incf (ende-mcp-client-received client) bytes)
          (setq bytes 0))
        (cons next (and newline line))))))

(defun ende-mcp--stdio-stream (client)
  "Return the input queue for CLIENT's current server process."
  (or (ende-mcp-client-stdio-stream client)
      (setf (ende-mcp-client-stdio-stream client)
            (ende-stream-create-framed
             (ende-transport-session-create nil nil)
             (ende-mcp--stdio-reader client)
             (lambda (line) (ende-mcp--receive client (ende-stream-text-take-json line)))
             (lambda () (ende-mcp--disconnect client "Invalid or oversized MCP stdio response"))))))

(defun ende-mcp--stdio-input (client process chunk)
  "Charge PROCESS's CHUNK against CLIENT's limit before queueing it."
  (when (eq process (ende-mcp-client-process client))
    (if (> (+ (ende-mcp-client-received client)
              (cl-incf (ende-mcp-client-stdio-buffered client) (string-bytes chunk)))
           ende-mcp-max-message-bytes)
        (ende-mcp--disconnect client "Invalid or oversized MCP stdio response")
      (ende-stream-queue-input (ende-mcp--stdio-stream client) chunk))))

(defun ende-mcp--stdio-sentinel (client process _event)
  "Deliver any final frames before disconnecting CLIENT on PROCESS exit."
  (when (and (eq process (ende-mcp-client-process client)) (not (process-live-p process)))
    (let ((finish (lambda () (ende-mcp--disconnect client "MCP stdio server disconnected"))))
      (if-let* ((stream (ende-mcp-client-stdio-stream client)))
          (ende-stream-finish-input stream finish)
        (funcall finish)))))

(defun ende-mcp--stdio-open (client)
  "Start CLIENT's local server directly, without a shell or chat environment."
  (let* ((transport (ende-mcp-client-transport client))
         (codex (ende-mcp--codex-app-p client))
         (temporary-file-directory (if codex (default-value 'temporary-file-directory) temporary-file-directory))
         (default-directory (or (ende-mcp-client-cwd client) (ende-curl-local-directory)))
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
                        :command (if codex (cddr transport) (cdr transport)) :stderr (ende-mcp-client-stderr client)
                        :filter (ende-worker-main-callback (apply-partially #'ende-mcp--stdio-input client))
                        :sentinel (ende-worker-main-callback (apply-partially #'ende-mcp--stdio-sentinel client))))))

(defun ende-mcp--http-end (client ack request message failure)
  "Retire REQUEST before routing its MESSAGE, FAILURE or ACK to CLIENT."
  (setf (ende-mcp-client-http-requests client) (delq request (ende-mcp-client-http-requests client)))
  (cond
   (failure (ende-mcp--disconnect client failure))
   (ack (funcall ack))
   (t
    (setf (ende-mcp-client-received client) (ende-mcp-http-bytes request))
    (condition-case nil
        (ende-mcp--receive client message)
      (error (ende-mcp--disconnect client "Invalid MCP HTTP response"))))))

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
          :on-message (lambda (message) (ende-mcp--receive client message))
          :on-end (lambda (request message failure) (ende-mcp--http-end client ack request message failure)))))
    ;; A synchronous startup failure has already called `ende-mcp--http-end'.
    (unless (ende-transport-session-terminal (ende-mcp-http-lifecycle request))
      (push request (ende-mcp-client-http-requests client)))))

(defun ende-mcp--write (client object ack)
  "Send JSON-RPC OBJECT to CLIENT.  Call ACK when a one-way write is accepted."
  (let ((json (json-serialize (if (ende-mcp--codex-app-p client) object (append '(:jsonrpc "2.0") object)))))
    (when (> (string-bytes json) ende-mcp-max-message-bytes) (error "MCP request too large"))
    (pcase (car (ende-mcp-client-transport client))
      ((or 'stdio 'codex-app)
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
   ((or (ende-mcp-client-callback client) (ende-mcp-client-download-cancel client))
    (funcall callback nil "MCP session busy"))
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
            (ende-mcp--write client (append (list :method method) (when id (list :id id))
                                            (when params (list :params params)))
                             (when notify (lambda () (ende-mcp--settle client nil nil)))))
        ((error quit) (ende-mcp--disconnect client "Could not send MCP request")))))))

(defun ende-mcp--check-download-target (client path)
  "Require a live CLIENT and an unused PATH in its frozen directory."
  (let ((file-name-handler-alist nil)
        (directory (plist-get (ende-mcp-client-downloads client) :directory)))
    (unless (and (not (ende-mcp-client-closed client))
                 (equal directory (file-name-directory path))
                 (ende-mcp--download-directory-p directory)
                 (not (file-attributes path 'integer)))
      (error "Unavailable MCP download target"))))

(defun ende-mcp--publish-download (client path buffer)
  "Publish CLIENT's verified binary BUFFER at new PATH."
  (let ((file-name-handler-alist nil))
    (ende-mcp--check-download-target client path)
    (make-directory (file-name-directory path) t)
    (ende-mcp--check-download-target client path)
    (ende-file-publish-new
     path (lambda (stage)
            (ende-file--set-modes stage #o600)
            (with-current-buffer buffer
              (let ((coding-system-for-write 'no-conversion) (buffer-file-format nil) (create-lockfiles nil)
                    (write-region-annotate-functions nil) (write-region-post-annotation-function nil))
                (write-region nil nil stage nil 'silent)))
            (ende-mcp--check-download-target client path)
            path))))

(defun ende-mcp--download-next (client queue result callback)
  "Download QUEUE serially for CLIENT before delivering RESULT to CALLBACK."
  (if (null queue) (funcall callback result nil)
    (pcase-let ((`((,path ,url ,size ,type) . ,rest) queue)
                (active t))
      (ende-web-fetch-download
       url (apply-partially #'ende-mcp--download-host-allowed-p (ende-mcp-client-downloads client))
       size type (lambda (body) (when active (ende-mcp--publish-download client path body)))
       (lambda (saved failure)
         (when active
           (setq active nil)
           (if (or failure (not (equal saved path)) (ende-mcp-client-closed client))
               (funcall callback nil "MCP resource download failed")
             (ende-mcp--download-next client rest result callback))))
       (lambda (cancel) (when active (setf (ende-mcp-client-download-cancel client) cancel)))))))

(defun ende-mcp--download-plan (client content)
  "Plan CLIENT's downloads, replacing selected CONTENT links with local ones.
Check names, types and budgets for the whole batch before the first fetch."
  (let* ((downloads (ende-mcp-client-downloads client))
         (key (plist-get downloads :metadata-key))
         (case-fold-search nil) (total 0) queue)
    (cl-loop for block across content for meta = (gethash "_meta" block)
             when (and (equal (gethash "type" block) "resource_link") (ende-protocol-json-has-key-p key meta)) do
             (let ((url (gethash key meta)) (name (gethash "name" block)) (size (gethash "size" block))
                   (type (ende-chat-config--mcp-download-type (gethash "mimeType" block))))
               (unless (and (length< queue ende-mcp--max-downloads)
                            (integerp size) (> size 0) (<= (cl-incf total size) ende-mcp--max-download-bytes)
                            (seq-contains-p (plist-get downloads :allowed-types) type)
                            (stringp url) (not (string-empty-p url))
                            (stringp name) (<= (length name) 255)
                            (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9_.-]*\\'" name)
                            (not (string-suffix-p "." name)))
                 (error "Invalid MCP download"))
               (let ((path (concat (plist-get downloads :directory) name)))
                 (when (assoc path queue) (error "Duplicate MCP download"))
                 (ende-mcp--check-download-target client path)
                 (push (list path url size type) queue)
                 (clrhash block)
                 (puthash "type" "resource_link" block)
                 (puthash "name" name block)
                 (puthash "mimeType" type block)
                 (puthash "size" size block)
                 (puthash "path" path block)
                 (puthash "uri" (concat "file://" (url-hexify-string path (cons ?/ url-unreserved-chars))) block))))
    (nreverse queue)))

(defun ende-mcp--public-result (client content structured queue)
  "Return CLIENT's public CONTENT and STRUCTURED data without QUEUE's URLs."
  (if (not (ende-mcp-client-downloads client))
      ;; Outside protocol metadata slots, _meta can be application data.
      (cl-loop for block across content do (remhash "_meta" block)
               when (hash-table-p (gethash "resource" block)) do (remhash "_meta" (gethash "resource" block)))
    (cl-labels ((private (text) (cl-some (lambda (entry) (string-search (cadr entry) text)) queue))
                (clean (value)
                  (cond
                   ((hash-table-p value)
                    (maphash (lambda (key data)
                               (if (or (equal key "_meta") (private key)) (remhash key value)
                                 (puthash key (clean data) value))) value)
                    value)
                   ((vectorp value) (dotimes (i (length value)) (aset value i (clean (aref value i)))) value)
                   ((and (stringp value) (private value)) "[redacted]")
                   (t value))))
      (clean content)
      (setq structured (clean structured))))
  (append (list :content (ende-protocol-json-for-request content))
          (when structured (list :structuredContent (ende-protocol-json-for-request structured)))))

(defun ende-mcp--call-result (client result callback)
  "Deliver the model-facing portion of CLIENT's MCP tool RESULT to CALLBACK."
  (let ((content (gethash "content" result)) (failed (gethash "isError" result)))
    (cond
     ((not (and (vectorp content) (cl-every #'hash-table-p content) (memq failed '(nil :false t))))
      (funcall callback nil "Invalid MCP tool result"))
     ((and (eq failed t) (ende-mcp-client-downloads client)) (funcall callback nil "MCP tool failed"))
     ((eq failed t)
      (funcall callback nil (concat "MCP tool error: "
                                    (mapconcat #'identity (cl-loop for block across content for text = (gethash "text" block)
                                                                   when (stringp text) collect text) "\n"))))
     (t
      (let* (queue
             (public (condition-case nil
                         (progn (when (ende-mcp-client-downloads client)
                                  (setq queue (ende-mcp--download-plan client content)))
                                (ende-mcp--public-result client content (gethash "structuredContent" result) queue))
                       ((error quit) nil))))
        (if public (ende-mcp--download-next client queue public callback)
          (funcall callback nil "Invalid MCP tool result")))))))

(defun ende-mcp--call (client grant remote arguments callback)
  "Call REMOTE under GRANT on CLIENT with ARGUMENTS and handler CALLBACK."
  (unless (and (ende-mcp-client-ready client) (member grant (plist-get ende-tools--access-config :mcp-tools)))
    (error "MCP tool is not available in this policy"))
  (let ((register ende-tools--register-cancellation-function)
        (thread (ende-mcp-client-codex-thread client)))
    (when register (funcall register (lambda () (ende-mcp-close client))))
    (cl-labels ((finish (value failure)
                  (when register (funcall register nil))
                  (unless (ende-mcp-client-closed client) (funcall callback value failure))))
      (ende-mcp--exchange
       client (if thread "mcpServer/tool/call" "tools/call")
       (if thread (list :threadId thread :server "codex_apps" :tool remote :arguments arguments)
         (list :name remote :arguments arguments))
       (lambda (result failure)
         (cond
          ((and thread (eq (ende-protocol-json-get "isError" result) t)) (finish nil "Codex app tool failed"))
          ((eq failure :expired)
           ;; Reestablish the session, never replay a possibly side-effecting call.
           (ende-mcp--initialize client
                                 (lambda (error)
                                   (finish nil (if error "MCP session expired; reconnect failed; tool was not retried"
                                                 "MCP session expired; reconnected; tool was not retried")))))
          (failure (finish nil failure))
          (t (ende-mcp--call-result client result #'finish))))))))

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

(defun ende-mcp--grant-index (grants wildcard)
  "Index GRANTS by remote name for one discovery, across all pages.
Config grants either named tools or a single WILDCARD.  In the latter
case an absent key grants the wildcard and an explicit nil excludes it."
  (let ((index (make-hash-table :test #'equal)))
    (if wildcard
        (dolist (name (nth 4 wildcard)) (puthash name nil index))
      (dolist (grant grants) (puthash (caddr grant) grant index)))
    index))

(defun ende-mcp--collect-tools (client page start index wildcard staged orders)
  "Stage a batch of CLIENT's tools from PAGE at START; return the next offset.
Use INDEX with WILDCARD as default.  Key STAGED and ORDERS by alias."
  (unless (vectorp page) (error "Invalid MCP tool list"))
  (cl-loop with end = (min (length page) (+ start ende-mcp--discovery-batch))
           for i from start below end
           for spec = (aref page i)
           for name = (ende-protocol-json-get "name" spec)
           for grant = (gethash name index wildcard)
           when grant do
           (unless (ende-chat-config--mcp-tool-name-p name) (error "Invalid MCP tool name"))
           (let ((entry (ende-mcp--selected-tool client grant spec orders)))
             (when (gethash (car entry) staged) (error "Duplicate MCP tool"))
             (puthash (car entry) entry staged))
           finally return end))

(defun ende-mcp--yield-discovery (client callback)
  "Keep CLIENT busy until CALLBACK resumes or its transport disconnects.
Use the exchange slots so close cancels the timer and failure settles once."
  (let (timer)
    (setq timer (run-at-time 0.001 nil
                             (lambda ()
                               (when (eq timer (ende-mcp-client-timer client))
                                 (ende-mcp--settle client nil nil)))))
    (setf (ende-mcp-client-timer client) timer
          (ende-mcp-client-callback client) callback)))

(defun ende-mcp--codex-tools (client result)
  "Extract CLIENT's connector tools from one Codex status RESULT, or nil on error.
The server-side filter is not authorization.  A call addresses only the
server and tool name, not the connector."
  (let ((servers (gethash "data" result))
        (connector (cadr (ende-mcp-client-transport client))) selected)
    (when (vectorp servers)
      (cl-loop for server across servers
               when (equal (ende-protocol-json-get "name" server) "codex_apps") do
               (let ((tools (gethash "tools" server)))
                 (when (or (gethash "toolsError" server) (not (hash-table-p tools))) (cl-return nil))
                 (maphash (lambda (name spec)
                            (when (and (equal name (ende-protocol-json-get "name" spec))
                                       (equal connector (ende-protocol-json-get "connector_id" (gethash "_meta" spec))))
                              (push spec selected)))
                          tools))
               finally return (vconcat selected)))))

(defun ende-mcp--discover (client callback)
  "Read CLIENT's paginated tool list and publish only selected schemas, atomically."
  (let* ((grants (ende-mcp-client-grants client))
         (thread (ende-mcp-client-codex-thread client))
         (wildcard (and (equal (caddr (car grants)) "*") (car grants)))
         (index (ende-mcp--grant-index grants wildcard))
         (staged (make-hash-table :test #'eq))
         (orders (make-hash-table :test #'eq))
         (bytes 0) (pages 0) cursors generation refreshed)
    (cl-labels
        ((page (cursor)
           (cl-incf pages)
           (let ((params (when cursor (list :cursor cursor))))
             (if thread
                 (ende-mcp--exchange
                  client "mcpServerStatus/list"
                  (append (list :threadId thread :serverName "codex_apps" :detail "toolsAndAuthOnly"
                                :connectorId (cadr (ende-mcp-client-transport client))) params) #'receive)
               (ende-mcp--exchange client "tools/list" params #'receive))))
         (receive (result failure)
           (cond
            (failure (funcall callback failure))
            ((> (cl-incf bytes (ende-mcp-client-received client)) (* 4 ende-mcp-max-message-bytes))
             (funcall callback "Invalid or oversized MCP tool list"))
            (t
             (unless cursors (setq generation (ende-mcp-client-catalog-generation client)))
             (let ((specs (if thread (ende-mcp--codex-tools client result) (gethash "tools" result))))
               (if (and thread (not specs)) (funcall callback "Could not list Codex app tools")
                 (stage specs 0 (gethash "nextCursor" result)))))))
         (stage (specs start next)
           (if (/= generation (ende-mcp-client-catalog-generation client))
               ;; A notification between batches or pages invalidates the whole
               ;; snapshot.  Retry only this read, within the original limits.
               (if (or refreshed (>= pages ende-mcp--max-pages))
                   (funcall callback "MCP tool list changed during discovery")
                 (setq refreshed t cursors nil)
                 (clrhash staged)
                 (clrhash orders)
                 (page nil))
             (let ((end (condition-case nil
                            (ende-mcp--collect-tools client specs start index wildcard staged orders)
                          (error nil))))
               (cond
                ((not end) (funcall callback "Invalid or oversized MCP tool list"))
                ((< end (length specs))
                 (ende-mcp--yield-discovery
                  client (lambda (_ failure)
                           (if failure (funcall callback failure) (stage specs end next)))))
                (t (advance next))))))
         (advance (next)
           (cond
            (next
             (if (and (stringp next) (not (string-empty-p next))
                      (< pages ende-mcp--max-pages) (not (member next cursors)))
                 (progn (push next cursors) (page next))
               (funcall callback "Invalid MCP pagination")))
            ((and (not wildcard) (/= (hash-table-count staged) (length grants)))
             (funcall callback "MCP server did not offer every selected tool"))
            (t
             (setf (ende-mcp-client-tools client) (cl-sort (hash-table-values staged) #'string< :key #'car)
                   (ende-mcp-client-ready client) t)
             (ende-mcp--remember-orders client orders)
             (funcall callback nil)))))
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

(defun ende-mcp--codex-initialize (client callback)
  "Start one ephemeral Codex thread on CLIENT for discovery and direct calls.
Report readiness or failure to CALLBACK without starting a model turn."
  (cl-labels
      ((finish (failure)
         ;; A busy rejection must not tear down the exchange already in progress.
         (when (and failure (not (ende-mcp-client-callback client))) (ende-mcp--disconnect client))
         (funcall callback failure))
       (started (result failure)
         (let ((id (ende-protocol-json-get "id" (ende-protocol-json-get "thread" result))))
           (if (not (and (stringp id) (not (string-empty-p id))))
               (finish (or failure "Missing Codex thread ID"))
             (setf (ende-mcp-client-codex-thread client) id)
             (ende-mcp--discover client #'finish))))
       (start (_result failure)
         (if failure (finish failure)
           (ende-mcp--exchange client "thread/start" '(:ephemeral t) #'started)))
       (initialized (_result failure)
         (if failure (finish failure)
           (ende-mcp--exchange client "initialized" nil #'start t))))
    (ende-mcp--exchange client "initialize" (list :clientInfo (list :name ende-client-name :version ende-client-version))
                        #'initialized)))

(defun ende-mcp-prepare (clients callback)
  "Discover authorized tools on CLIENTS.  Call CALLBACK with nil or a failure."
  (let ((remaining (cl-remove-if #'ende-mcp-client-ready clients)))
    (cl-labels ((next (failure)
                  (if (or failure (null remaining)) (funcall callback failure)
                    (let ((client (pop remaining)))
                      (if (ende-mcp--codex-app-p client)
                          (ende-mcp--codex-initialize client #'next)
                        (funcall (if (ende-mcp-client-version client) #'ende-mcp--discover #'ende-mcp--initialize)
                                 client (lambda (error)
                                          (if (eq error :expired) (ende-mcp--initialize client #'next) (next error)))))))))
      (next nil))))

(defun ende-mcp-call-tools (clients policy name)
  "Return the first POLICY-granted NAME in ready CLIENTS as a tool alist."
  (when-let* ((clients) (grants (plist-get policy :mcp-tools))
              (name (if (symbolp name) (symbol-name name) name))
              ;; Both plain and hashed `ende-chat-config--mcp-alias' names start this way.
              ((and (stringp name) (string-prefix-p "mcp" name))))
    (cl-loop for client in clients
             for entry = (and (ende-mcp-client-ready client)
                              (assoc-string name (ende-mcp-client-tools client)))
             when (and entry (member (ende-tool-mcp-grant (cdr entry)) grants))
             return (list entry))))

(defun ende-mcp-tools (clients policy)
  "Return only discovered tools of CLIENTS that are explicitly granted by POLICY."
  (when-let* ((clients) (grants (plist-get policy :mcp-tools)))
    ;; Never cache authorization across calls.  Match the full grant as
    ;; `member' does, not just its alias or the identity of the policy.
    (let ((index (when (length> grants 16)
                   (make-hash-table :test #'equal :size (length grants))))
          previous allowed tools)
      (when index
        (dolist (grant grants) (puthash grant t index)))
      (dolist (client clients)
        (when (ende-mcp-client-ready client)
          (dolist (entry (ende-mcp-client-tools client))
            ;; All tools selected by one wildcard share a single grant.
            (let ((grant (ende-tool-mcp-grant (cdr entry))))
              (unless (eq grant previous)
                (setq previous grant
                      allowed (if index (gethash grant index) (member grant grants))))
              (when allowed (push entry tools))))))
      (nreverse tools))))

(provide 'ende-mcp)
;;; ende-mcp.el ends here
