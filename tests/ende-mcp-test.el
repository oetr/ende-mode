;;; ende-mcp-test.el --- Policy and wire tests for MCP tools -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Local fixtures for the external tool boundary.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-chat-test-helpers)
(require 'ende-test-helpers)
(require 'ende-test-http)

(defun ende-mcp-test--environment (forms)
  "Return the document-level environment for FORMS."
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block forms))
    (ende-chat--environment (ende-chat--build-document) nil)))

(ert-deftest ende-test/mcp-grants-resolve-offline-in-their-own-scopes ()
  (ende-mcp-test--with-catalog
      '((mcp-server docs (stdio "/not-an-executable" "private-launch-argument"))
        (mcp-server issues (http "https://private.example/mcp")))
    (with-temp-buffer
      (org-mode)
      (setq-local ende-mcp-catalog-file "/untrusted/buffer-local-override")
      (insert (ende-test--chat-config-block
               '((root ".") (resource project (include "*.el"))
                 (tools read_file (mcp docs "search" "lookup"))
                 (set-tool-resources read_file :resources project)
                 (agent-config worker (tools (mcp issues "lookup")))
                 (agent-config empty)))
              "* Narrow\n" (ende-test--chat-config-block '((clear-tools read_file (mcp docs "search"))))
              "** None\n" (ende-test--chat-config-block '((clear-tools))) "* Sibling\n")
      (let* ((document (ende-chat--build-document))
             (headlines (ende-chat--document-headlines document)))
        (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (ert-fail "process during config")))
                  ((symbol-function 'make-network-process) (lambda (&rest _) (ert-fail "network during config"))))
          (cl-flet ((scope (n) (ende-chat--environment document (nth n headlines)))
                    (names (policy) (mapcar #'car (plist-get policy :mcp-tools))))
            (let* ((narrow (plist-get (scope 0) :access-policy))
                   (sibling (scope 2))
                   (policy (plist-get sibling :access-policy))
                   (roles (plist-get sibling :registry))
                   (snapshot (ende-chat-config-capabilities sibling)))
              (should-not (memq 'read_file (plist-get narrow :active-tools)))
              (should (equal (names narrow) '(mcp__docs__lookup)))
              (should-not (names (plist-get (scope 1) :access-policy)))
              (should (memq 'read_file (plist-get policy :active-tools)))
              (should (equal (sort (names policy) #'string<) '(mcp__docs__lookup mcp__docs__search)))
              (should (equal (names (cdr (assq 'worker roles))) '(mcp__issues__lookup)))
              (should-not (names (cdr (assq 'empty roles))))
              (should (string-match-p "mcp__docs__search" snapshot))
              (should-not (string-match-p "private\\|executable\\|mcp__issues" snapshot))
              (should-not (assq 'mcp__docs__search ende-tools--registry)))))))))

(ert-deftest ende-test/mcp-wildcard-offline-selection ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/not-an-executable"))
                                 (mcp-server other (stdio "/other")))
    (let* ((forms '((tools (mcp docs "lookup") (mcp other "read"))
                    (tools (mcp docs "*"))
                    (clear-tools (mcp docs "lookup" "delete"))
                    (tools (mcp docs "lookup"))))
           (env (ende-mcp-test--environment forms))
           (grants (plist-get (plist-get env :access-policy) :mcp-tools)))
      (should (= (length grants) 2))
      (should (equal (nth 4 (car grants)) '("delete")))
      (should (string-search "(mcp docs \"*\" :except (\"delete\"))" (ende-chat-config-capabilities env)))
      (let ((cleared (ende-mcp-test--environment (append forms '((clear-tools (mcp docs "*")))))))
        (should (equal (plist-get (plist-get cleared :access-policy) :mcp-tools) (cdr grants)))))))

(ert-deftest ende-test/mcp-rejects-chat-launch-data-and-untrusted-catalogs ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/bin/server")))
    (dolist (form '((tools (mcp other "search")) (tools (mcp docs))
                    (tools (mcp docs (stdio "/bin/server")))
                    (tools (mcp docs "search" (cwd ".")))
                    (mcp-server other (http "http://localhost/override"))
                    (agent-config child (mcp-server docs (stdio "/bin/other")))))
      (should-error (ende-mcp-test--environment (list form))))
    (set-file-modes ende-mcp-catalog-file #o666)
    (should-error (ende-mcp-test--environment '((tools (mcp docs "search"))))))
  (ende-mcp-test--with-catalog '((mcp-server docs (http "https://x/?token=secret")))
    (let ((failure (should-error (ende-mcp-test--environment '((tools (mcp docs "search")))))))
      (should-not (string-match-p "token\\|secret" (error-message-string failure))))))

(ert-deftest ende-test/mcp-cwd-is-one-literal-stdio-option ()
  (dolist (spec '(((http "https://example.org/mcp") (cwd "."))
                  ((stdio "/bin/server" (cwd ".")))
                  ((stdio "/bin/server") (cwd ".") (cwd ".."))
                  ((stdio "/bin/server") (cwd (getenv "HOME")))
                  ((stdio "/bin/server") (cwd ""))
                  ((stdio "/bin/server") (cwd "bad\0path"))
                  ((stdio "/bin/server") (cwd "/ssh:private:/path"))))
    (ende-mcp-test--with-catalog `((mcp-server docs ,@spec))
      (should-error (ende-chat-config-mcp-catalog)))))

(ert-deftest ende-test/mcp-cwd-is-private-and-bound-separately-from-argv ()
  (ende-test--with-project (root)
    (ende-mcp-test--with-catalog `((mcp-server docs (stdio "/bin/server") (cwd ,root)))
      (let* ((env (ende-mcp-test--environment '((tools (mcp docs "search")))))
             (grants (plist-get (plist-get env :access-policy) :mcp-tools)))
        (should-not (string-search root (prin1-to-string env)))
        (dolist (entry `((mcp-server docs (stdio "/bin/server") (cwd "."))
                         (mcp-server docs (stdio "/bin/server" ,root))))
          (ende-mcp-test--with-catalog (list entry)
            (should-error (ende-mcp-clients grants root))))))))

(ert-deftest ende-test/mcp-relative-cwd-requires-a-root-and-an-existing-directory ()
  (ende-test--with-project (root)
    (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/bin/server") (cwd "private-dir")))
      (let* ((env (ende-mcp-test--environment '((tools (mcp docs "search")))))
             (grants (plist-get (plist-get env :access-policy) :mcp-tools))
             (failure (should-error (ende-mcp-clients grants root))))
        (should-not (string-search "private-dir" (error-message-string failure)))
        (let ((default-directory (file-name-as-directory root)))
          (make-directory "private-dir")
          (should-error (ende-mcp-clients grants)))))))

(defun ende-mcp-test--cwd-server (cwd)
  "Return a server entry reporting its actual CWD as a tool description."
  `(mcp-server docs (stdio ,(executable-find "python3") "-u" "-c" ,ende-mcp-test--stdio-server "--cwd")
               ,@(when cwd `((cwd ,cwd)))))

(defun ende-mcp-test--job-cwd (policy)
  "Start a job under POLICY and return its server's observed working directory."
  (let* ((job (ende--make-job :type 'agent :state 'running :access-policy policy :request-phase 'work))
         (ende--active-jobs (list job)) ready)
    (unwind-protect
        (progn
          (ende-agent--with-work-tools job policy (lambda () (setq ready t)))
          (ende-test--wait-for (lambda () ready))
          (let ((clients (gethash job ende-agent--mcp-clients)))
            (ende-tool-description (cdar (ende-mcp-tools clients policy)))))
      (ende-job-emit-event job '(:type :settled)))))

(ert-deftest ende-test/mcp-stdio-cwd-follows-each-project-root ()
  (skip-unless (executable-find "python3"))
  (ende-test--with-project (project)
    (ende-test--with-project (other)
      (ende-mcp-test--with-catalog (list (ende-mcp-test--cwd-server "."))
        (let ((env (ende-mcp-test--environment
                    `((tools (mcp docs "lookup")) (root ,project)
                      (agent-config worker (root ,other) (tools (mcp docs "lookup")))))))
          (should (file-equal-p project (ende-mcp-test--job-cwd (plist-get env :access-policy))))
          (should (file-equal-p other (ende-mcp-test--job-cwd (alist-get 'worker (plist-get env :registry))))))))))

(ert-deftest ende-test/mcp-stdio-launches-in-the-selected-local-directory ()
  (skip-unless (executable-find "python3"))
  (ende-test--with-project (home)
    (let ((process-environment (copy-sequence process-environment))
          (music (expand-file-name "Music" home))
          (literal (expand-file-name "src/$HOME" home)))
      (setenv "HOME" home)
      (make-directory music)
      (make-directory literal t)
      (pcase-dolist (`(,cwd ,root ,expected) `((nil ,home ,temporary-file-directory)
                                               (,music nil ,music)
                                               ("~/Music" nil ,music)
                                               ("src/$HOME" ,home ,literal)
                                               (".." ,music ,home)))
        (ende-mcp-test--with-catalog (list (ende-mcp-test--cwd-server cwd)
                                           '(mcp-server unused (stdio "/bin/server") (cwd "missing")))
          (let ((env (ende-mcp-test--environment
                      `((tools (mcp docs "lookup")) ,@(when root `((root ,root)))))))
            (should (file-equal-p expected (ende-mcp-test--job-cwd (plist-get env :access-policy))))))))))

(defun ende-mcp-test--schema-profile (client schema &optional description)
  "Prepare CLIENT against a server offering SCHEMA and DESCRIPTION."
  (let* ((grants (ende-mcp-client-grants client))
         (policy (list :mcp-tools grants))
         (ende-tools--registry nil)
         (page (ende-protocol-json-read-string
                (format "{\"tools\":[{\"name\":\"read\",\"description\":%s,\"inputSchema\":%s}]}"
                        (json-encode (or description "Read")) schema)))
         replies)
    (cl-letf (((symbol-function 'ende-mcp--exchange)
               (lambda (_client method _params reply &optional _notify)
                 (funcall reply
                          (pcase-exhaustive method
                            ("initialize" (ende-protocol-json-read-string
                                           "{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{\"tools\":{}}}"))
                            ("notifications/initialized" nil)
                            ("tools/list" page)) nil))))
      (ende-mcp-prepare (list client) (lambda (failure) (push failure replies))))
    (should (equal replies '(nil)))
    (list :codex-session-id "fixture" :model "synthetic-model" :output-tokens 512
          :tool-definitions (ende-tool-definitions policy nil nil nil (ende-mcp-tools (list client) policy)))))

(ert-deftest ende-test/mcp-schema-wire-order-survives-refresh-and-reconnect ()
  (let* ((ende-mcp--schema-orders nil)
         (grants '((mcp__docs__read docs "read" "binding")))
         (client (ende-mcp--client :grants grants))
         (original (concat "{\"type\":\"object\",\"properties\":{\"z\":{},\"a\":{\"anyOf\":[{\"type\":\"string\",\"minLength\":1},{}]}},"
                           "\"required\":[\"z\",\"a\"],\"additionalProperties\":false}"))
         (reordered (concat "{\"additionalProperties\":false,\"required\":[\"z\",\"a\"],"
                            "\"properties\":{\"a\":{\"anyOf\":[{\"minLength\":1,\"type\":\"string\"},{}]},\"z\":{}},\"type\":\"object\"}"))
         (first (ende-mcp-test--schema-profile client original))
         (messages '(("user" . "hello")))
         (snapshot (list :source (list :full-body (ende-codex--request-body messages first))
                         :response-id "previous" :output [])))
    (dolist (event '(changed expired followup))
      (pcase event
        ('changed (ende-mcp--receive client (ende-protocol-json-read-string
                                            "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\"}")))
        ('expired (ende-mcp--disconnect client :expired))
        ('followup (ende-mcp-close client) (setq client (ende-mcp--client :grants (copy-tree grants)))))
      (should-not (ende-mcp-client-ready client))
      (let ((next (ende-mcp-test--schema-profile client reordered)))
        (dolist (builder '(ende-codex--request-body ende-responses--request-body
                           ende-llm--request-body ende-messages--request-body))
          (let ((tools (json-encode (alist-get :tools (funcall builder messages first)))))
            (should (string-search original tools))
            (should (equal tools (json-encode (alist-get :tools (funcall builder messages next)))))))
        (let* ((body (ende-codex--request-body (append messages '(("user" . "more"))) next))
               (frame (ende-responses-ws-finalize body nil snapshot)))
          (should (equal (alist-get :previous_response_id frame) "previous"))
          (should (= (length (alist-get :input frame)) 1)))))))

(ert-deftest ende-test/mcp-schema-order-never-replays-values-or-crosses-bindings ()
  (let ((ende-mcp--schema-orders nil)
        (first "{\"type\":\"object\",\"properties\":{\"z\":{},\"a\":{}},\"required\":[\"z\",\"a\"],\"additionalProperties\":false}")
        (changed "{\"required\":[\"a\",\"z\"],\"properties\":{\"a\":{},\"z\":{\"default\":null}},\"additionalProperties\":true,\"type\":\"object\"}"))
    (cl-flet ((wire (binding cwd schema description)
                (let* ((client (ende-mcp--client :grants `((mcp__docs__read docs "read" ,binding)) :cwd cwd))
                       (profile (ende-mcp-test--schema-profile client schema description)))
                  (json-encode (plist-get profile :tool-definitions)))))
      (should (string-search first (wire "old" "/a" first "Original")))
      (let* ((tools (ende-protocol-json-read-string (wire "old" "/a" changed "Revised")))
             (fn (gethash "function" (aref tools 0))))
        (should (equal (gethash "description" fn) "Revised"))
        (should (ende-protocol-json-equal-p (gethash "parameters" fn) (ende-protocol-json-read-string changed))))
      (should (string-search changed (wire "new" "/a" changed "Revised")))
      ;; Repeated requests in another project must not crowd out this one.
      (dotimes (_ 20) (should (string-search changed (wire "old" "/b" changed "Revised"))))
      (should (string-search "\"type\":\"object\",\"properties\":{\"z\":" (wire "old" "/a" changed "Revised"))))))

(ert-deftest ende-test/mcp-tool-order-is-independent-of-grants-and-pages ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/docs"))
                                 (mcp-server issues (stdio "/issues")))
    (let* ((env (ende-mcp-test--environment '((tools (mcp issues "*") (mcp docs "*")))))
           (policy (plist-get env :access-policy))
           (grants (plist-get policy :mcp-tools)))
      (dolist (order (list grants (reverse grants)))
        (let ((clients (ende-mcp-clients order)))
          (dolist (names '(("read" "find") ("find" "read")))
            (cl-letf (((symbol-function 'ende-mcp--exchange)
                       (lambda (_client _method params reply)
                         (let* ((tool (list :name (if params (cadr names) (car names))
                                            :inputSchema '(:type "object")))
                                (page (json-parse-string (json-serialize (list :tools (vector tool))))))
                           (unless params (puthash "nextCursor" "next" page))
                           (funcall reply page nil)))))
              (dolist (client clients)
                (ende-mcp--discover client (lambda (failure) (should-not failure)))))
            (should (equal (mapcar #'car (ende-mcp-tools clients policy))
                           '(mcp__docs__find mcp__docs__read mcp__issues__find mcp__issues__read)))))))))

(ert-deftest ende-test/mcp-wildcard-discovers-pages-and-calls-by-name ()
  (skip-unless (executable-find "python3"))
  (ende-mcp-test--with-catalog `((mcp-server docs (stdio ,(executable-find "python3") "-u" "-c" ,ende-mcp-test--stdio-server)))
    (dolist (exclude '(nil t))
      (let* ((forms (append '((tools (mcp docs "*"))) (when exclude '((clear-tools (mcp docs "hidden"))))))
             (policy (plist-get (ende-mcp-test--environment forms) :access-policy))
             (clients (ende-mcp-clients (plist-get policy :mcp-tools)))
             ready reply)
        (unwind-protect
            (progn
              (ende-mcp-prepare clients (lambda (error) (setq ready (or error t))))
              (should (eq t (ende-test--wait-for (lambda () ready))))
              (let ((ende-tools--local-tools (ende-mcp-tools clients policy)))
                (should (equal (mapcar #'car ende-tools--local-tools)
                               (if exclude '(mcp__docs__lookup) '(mcp__docs__hidden mcp__docs__lookup))))
                (should-not (ende-mcp-tools clients nil))
                (ende-tools-call-async '(:id "one" :name "mcp__docs__lookup" :arguments "{\"key\":\"needle\"}")
                                       policy (lambda (value) (setq reply value)))
                (should (string-search "found: needle" (ende-test--wait-for (lambda () reply))))))
          (mapc #'ende-mcp-close clients))))))

(ert-deftest ende-test/mcp-stdio-schemas-and-calls-use-the-requesting-job ()
  (skip-unless (executable-find "python3"))
  (ende-mcp-test--with-catalog `((mcp-server docs (stdio ,(executable-find "python3") "-u" "-c" ,ende-mcp-test--stdio-server)))
    (let* ((process-environment (cons "ENDE_MCP_TEST_SECRET=private" process-environment))
           (policy (plist-get (ende-mcp-test--environment '((tools (mcp docs "lookup")))) :access-policy))
           (job (ende--make-job :id 42 :type 'agent :state 'running :access-policy policy
                                :profile '(:api openai-chat-completions :model "test")))
           (ende--active-jobs (list job)) (ende-agent-auto-compact nil)
           (ende-test--calls nil) (ende-test--fake-responses nil)
           (ende-llm-function (ende-test--fake-llm
                               '((:tool-calls ((:id "one" :name "mcp__docs__lookup" :arguments "{\"key\":\"needle\"}")
                                               (:id "two" :name "mcp__docs__hidden" :arguments "{}"))) "Done") t)))
      (unwind-protect
          (progn
            (ende-agent-run job '(("user" . "Look it up")) policy
                            (list :omit-source-metadata t :tool-calls #'ende-agent--tool-call-list
                                  :tool-name (lambda (c) (plist-get c :name)) :execute-tool #'ende-tools-call-async
                                  :assistant-message #'ende-agent--assistant-message :tool-result-message #'ende-agent--tool-result-message
                                  :on-final #'ignore))
            (let* ((call (ende-test--wait-for (lambda () (car ende-test--calls))))
                   (wire (json-encode (ende-llm--request-body (plist-get call :messages) (plist-get call :options))))
                   (tools (gethash "tools" (json-parse-string wire)))
                   (functions (mapcar (lambda (tool) (gethash "function" tool)) tools))
                   (lookup (cl-find "mcp__docs__lookup" functions :key (lambda (f) (gethash "name" f)) :test #'equal))
                   (schema (gethash "parameters" lookup)))
              (should (equal (gethash "description" lookup) "Find a document"))
              (should (eq (gethash "additionalProperties" schema) :false))
              (should (equal (gethash "type" (gethash "key" (gethash "properties" schema))) "string"))
              (should-not (string-match-p "ungranted description\\|mcp__docs__hidden" wire))
              (should-not (ende-tool--find 'mcp__docs__lookup))
              (let ((ende-tools--local-tools (ende-mcp-tools (gethash job ende-agent--mcp-clients) policy)) denied)
                (ende-tools-call-async '(:id "guess" :name "mcp__docs__lookup" :arguments "{}")
                                       '(:active-tools (about_thinking)) (lambda (value) (setq denied value)))
                (should (eq (gethash "ok" (json-parse-string denied)) :false)))
              (ende-test--complete-call call))
            (let* ((next (ende-test--wait-for (lambda () (cadr ende-test--calls))))
                   (results (last (plist-get next :messages) 2))
                   (text (ende-content-body (car results)))
                   (reply (gethash "result" (json-parse-string text))))
              (should (equal (gethash "text" (aref (gethash "content" reply) 0)) "found: needle"))
              (should (eq (gethash "flag" (gethash "structuredContent" reply)) :false))
              (should-not (string-search "never-forward" text))
              (should (eq (gethash "ok" (json-parse-string (ende-content-body (cadr results)))) :false))))
        (let ((server (ende-mcp-client-process (car (gethash job ende-agent--mcp-clients)))))
          (ende-job-emit-event job '(:type :settled))
          (should-not (gethash job ende-agent--mcp-clients))
          (should-not (process-live-p server)))))))

(ert-deftest ende-test/mcp-stalled-handshake-settles-once-and-releases-stdio ()
  (skip-unless (executable-find "python3"))
  (let* ((client (ende-mcp--client :transport `(stdio ,(executable-find "python3") "-c" "import time; time.sleep(60)")))
         (ende-mcp-request-timeout 0.1) failures process)
    (unwind-protect
        (progn
          (ende-mcp-prepare (list client) (lambda (failure) (push failure failures)))
          (setq process (ende-mcp-client-process client))
          (should (process-live-p process))
          (ende-test--wait-for (lambda () failures))
          (should (equal failures '("MCP request timed out")))
          (should-not (process-live-p process))
          (should-not (ende-mcp-client-timer client)))
      (ende-mcp-close client))))

(defun ende-mcp-test--http-reply (connection status headers body)
  "Send a complete HTTP response to CONNECTION."
  (process-send-string connection (format "HTTP/1.1 %s\r\n%sContent-Length: %d\r\n\r\n%s"
                                          status headers (string-bytes body) body))
  (process-send-eof connection))

(defun ende-mcp-test--http-route ()
  "Return a stateful MCP endpoint with a streamed reply and a session expiry."
  (let ((sessions 0) (calls 0) stream stream-id)
    (lambda (connection raw)
      (let* ((body (substring raw (+ 4 (string-search "\r\n\r\n" raw))))
             (message (unless (string-empty-p body) (json-parse-string body)))
             (method (ende-protocol-json-get "method" message)) (id (ende-protocol-json-get "id" message)))
        (cl-flet ((reply (result &optional headers)
                    (ende-mcp-test--http-reply connection "200 OK" (concat "Content-Type: application/json\r\n" headers)
                                               (json-serialize (list :jsonrpc "2.0" :id id :result result)))))
          (pcase method
            ("initialize"
             (cl-incf sessions)
             (reply '(:protocolVersion "2025-03-26" :capabilities (:tools ()) :serverInfo (:name "issue" :version "1"))
                    (format "Mcp-Session-Id: private-%d\r\n" sessions)))
            ("notifications/initialized" (ende-mcp-test--http-reply connection "202 Accepted" "" ""))
            ("tools/list"
             (reply (list :tools (vector (list :name "lookup" :description (format "Catalog %d" sessions)
                                               :inputSchema '(:type "object"))
                                         '(:name "not-granted" :description "unused schema" :inputSchema (:type "object"))))))
            ("tools/call"
             (pcase (cl-incf calls)
               (1 (setq stream connection stream-id id)
                  (process-send-string stream (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream; charset=utf-8\r\n\r\n"
                                                      ": heartbeat\r\n\r\nevent: message\r\n"
                                                      "data: {\"jsonrpc\":\"2.0\",\"id\":\"ask\",\"method\":\"ping\"}\r\n\r\n")))
               (2 (ende-mcp-test--http-reply connection "404 Not Found" "" "private failure body"))
               (_ (reply '(:content [(:type "text" :text "new session")])))))
            (_ (if (not message) (ende-mcp-test--http-reply connection "204 No Content" "" "")
                 (ende-mcp-test--http-reply connection "202 Accepted" "" "")
                 ;; Neither EOF nor [DONE] follows.  Completing this call
                 ;; requires reading the response while the POST is open.
                 (process-send-string stream
                                      (concat "data: " (json-serialize (list :jsonrpc "2.0" :id stream-id
                                                                             :result '(:content [(:type "text" :text "streamed")]))) "\r\n\r\n"))))))))))

(defun ende-mcp-test--call-lookup (clients policy)
  "Call the configured HTTP tool using CLIENTS and POLICY and await its reply."
  (let ((ende-tools--local-tools (ende-mcp-tools clients policy)) output)
    (ende-tools-call-async '(:name "mcp__issues__lookup" :id "x" :arguments "{}") policy
                           (lambda (value) (setq output value)))
    (json-parse-string (ende-test--wait-for (lambda () output)))))

(defun ende-mcp-test--check-http-requests (server)
  "Check the complete HTTP exchange subsequently captured by SERVER."
  (let ((generation 0) (case-fold-search t) methods)
    (dolist (entry (funcall (plist-get server :requests)))
      (let* ((raw (cdr entry)) (body (substring raw (+ 4 (string-search "\r\n\r\n" raw))))
             (message (unless (string-empty-p body) (json-parse-string body)))
             (method (or (ende-protocol-json-get "method" message) (if message "pong" "delete"))))
        (push method methods)
        (if (equal method "delete") (should (string-prefix-p "DELETE /mcp " raw))
          (should (string-prefix-p "POST /mcp " raw))
          (should (string-match-p "Accept: application/json, text/event-stream" raw)))
        (if (equal method "initialize")
            (progn (cl-incf generation) (should-not (string-match-p "Mcp-Session-Id:\\|MCP-Protocol-Version:" raw)))
          (should (string-match-p (format "Mcp-Session-Id: private-%s\r\n" generation) raw))
          (should (string-match-p "MCP-Protocol-Version: 2025-03-26\r\n" raw)))))
    (should (equal (nreverse methods) '("initialize" "notifications/initialized" "tools/list" "tools/call" "pong" "tools/call"
                                        "initialize" "notifications/initialized" "tools/list" "tools/call" "delete")))))

(ert-deftest ende-test/mcp-http-json-stream-and-expired-session ()
  (skip-unless (executable-find "curl"))
  (let ((server (ende-test--web-http-server (list (cons "/mcp" (ende-mcp-test--http-route))) nil nil t)) clients)
    (unwind-protect
        (ende-mcp-test--with-catalog `((mcp-server issues (http ,(format "http://127.0.0.1:%s/mcp" (plist-get server :port)))))
          (let ((policy (plist-get (ende-mcp-test--environment '((tools (mcp issues "lookup")))) :access-policy)) response)
            (setq clients (ende-mcp-clients (plist-get policy :mcp-tools)))
            (ende-mcp-prepare clients (lambda (failure) (setq response (or failure :ready))))
            (should (eq (ende-test--wait-for (lambda () response)) :ready))
            (should (equal (mapcar #'car (ende-mcp-tools clients policy)) '(mcp__issues__lookup)))
            (cl-flet ((text () (gethash "text" (aref (gethash "content" (gethash "result" (ende-mcp-test--call-lookup clients policy))) 0))))
              (should (equal (text) "streamed"))
              (let ((failed (ende-mcp-test--call-lookup clients policy)))
                (should (eq (gethash "ok" failed) :false))
                (should (equal (gethash "error" failed) "MCP session expired; reconnected; tool was not retried")))
              (should (equal (ende-tool-description (cdar (ende-mcp-tools clients policy))) "Catalog 2"))
              (should (equal (text) "new session")))
            (mapc #'ende-mcp-close clients)
            (ende-test--wait-for (lambda () (cl-find-if (lambda (entry) (string-prefix-p "DELETE " (cdr entry)))
                                                        (funcall (plist-get server :requests)))))
            (ende-mcp-test--check-http-requests server)))
      (mapc #'ende-mcp-close clients)
      (funcall (plist-get server :stop)))))

(ert-deftest ende-test/mcp-http-cancel-releases-private-request-resources ()
  (skip-unless (executable-find "curl"))
  (let ((server (ende-test--web-http-server '(("/mcp" . :hold)))) request completed)
    (unwind-protect
        (progn
          (setq request (ende-mcp-http-start (format "http://127.0.0.1:%s/mcp" (plist-get server :port))
                                             :session "private-session" :version "2025-11-25" :body "private-body" :id 42
                                             :timeout 5 :limit 4096 :on-end (lambda (&rest _) (setq completed t))))
          (ende-test--wait-for (plist-get server :requests))
          (let* ((life (ende-mcp-http-lifecycle request)) (process (ende-transport-session-process life))
                 (files (list (ende-transport-session-config-file life) (ende-transport-session-headers-file life)))
                 (buffers (list (ende-transport-session-process-buffer life) (ende-transport-session-stderr-buffer life))))
            (should-not (string-match-p "private-session\\|private-body" (prin1-to-string (process-command process))))
            (should (cl-every (lambda (file) (= (file-modes file) #o600)) files))
            (ende-mcp-http-cancel request)
            (should-not (or (process-live-p process) (cl-some #'buffer-live-p buffers) (cl-some #'file-exists-p files)))
            (should-not completed)))
      (when request (ende-mcp-http-cancel request))
      (funcall (plist-get server :stop)))))

(provide 'ende-mcp-test)
;;; ende-mcp-test.el ends here
