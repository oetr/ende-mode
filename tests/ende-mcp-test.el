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
                    (tools (mcp docs (codex-app "private")))
                    (tools (mcp docs "search" (cwd ".")))
                    (mcp-server other (http "http://localhost/override"))
                    (agent-config child (mcp-server docs (stdio "/bin/other")))))
      (should-error (ende-mcp-test--environment (list form))))
    (set-file-modes ende-mcp-catalog-file #o666)
    (should-error (ende-mcp-test--environment '((tools (mcp docs "search"))))))
  (ende-mcp-test--with-catalog '((mcp-server docs (http "https://x/?token=secret")))
    (let ((failure (should-error (ende-mcp-test--environment '((tools (mcp docs "search")))))))
      (should-not (string-match-p "token\\|secret" (error-message-string failure))))))

(ert-deftest ende-test/mcp-codex-app-is-one-literal-connector ()
  (let ((exec-path nil))
    (dolist (spec '(((codex-app "")) ((codex-app "bad\nname")) ((codex-app connector))
                    ((codex-app "private" "--extra")) ((codex-app "private") (cwd "."))))
      (ende-mcp-test--with-catalog `((mcp-server app ,@spec))
        (should-error (ende-chat-config-mcp-catalog))))
    (ende-mcp-test--with-catalog '((mcp-server app (codex-app "private")) (mcp-server docs (stdio "/docs")))
      (should (ende-mcp-test--environment '((tools (mcp docs "lookup")))))
      (should-error (ende-mcp-test--environment '((tools (mcp app "*"))))))))

(defun ende-mcp-test--install-codex (directory script)
  "Write the fake codex SCRIPT in DIRECTORY, returning its absolute path."
  (let ((program (expand-file-name "codex" directory)))
    (with-temp-file program (insert script))
    (set-file-modes program #o700)
    program))

(ert-deftest ende-test/mcp-codex-app-binds-connector-and-global-launch ()
  (ende-test--with-project (root)
    (let* ((default-directory (file-name-as-directory root))
           (bin (expand-file-name "bin" root))
           (exec-path (list nil "." bin)))
      (make-directory bin)
      (ende-mcp-test--install-codex root "")
      (ende-mcp-test--with-catalog '((mcp-server app (codex-app "private-id")))
        (let* ((program (ende-mcp-test--install-codex bin ""))
               (env (ende-mcp-test--environment '((tools (mcp app "*")))))
               (grants (plist-get (plist-get env :access-policy) :mcp-tools)))
          (should-not (string-match-p (regexp-opt (list "private-id" root)) (prin1-to-string grants)))
          (with-temp-buffer
            (setq-local exec-path (list root) exec-suffixes '(".untrusted"))
            (should (equal (ende-mcp-client-transport (car (ende-mcp-clients grants)))
                           (list 'codex-app "private-id" program "app-server"))))
          (let ((exec-path (list root))) (should-error (ende-mcp-clients grants)))
          (ende-mcp-test--with-catalog '((mcp-server app (codex-app "other")))
            (should-error (ende-mcp-clients grants))))))))

(defconst ende-mcp-test--codex-server
  "import sys, os, json
assert sys.argv[1:] == ['app-server']
home = os.path.dirname(__file__)
assert os.environ['HOME'] == home and 'ENDE_MCP_TEST_SECRET' not in os.environ
def send(**msg): print(json.dumps(msg), flush=True)
def read():
    msg = json.loads(sys.stdin.readline())
    assert 'jsonrpc' not in msg
    return msg
def request(method, **params):
    msg = read()
    assert msg == dict(id=msg['id'], method=method, params=params)
    return msg['id']
init = read()
assert init['method'] == 'initialize' and init['params']['clientInfo']['version']
send(id=init['id'], result={'userAgent':'private-agent'})
assert read() == {'method':'initialized'}
rid = request('thread/start', ephemeral=True)
thread = 'private-thread-' + str(os.getpid())
send(method='thread/started', params={})
send(id=rid, result={'thread':{'id':None if mode == 'bad-thread' else thread}})
connector = 'private-connector'
params = dict(threadId=thread, serverName='codex_apps', connectorId=connector, detail='toolsAndAuthOnly')
def tool(name, tag=connector):
    return dict(name=name, description='private-description', inputSchema={'type':'object'}, _meta={'connector_id':tag})
rid = request('mcpServerStatus/list', **params)
tools = {'excluded':tool('excluded'), 'foreign':tool('foreign','another'), 'missing':tool('missing',None),
         'wrong-key':tool('different')}
send(id=rid, result=dict(data=[dict(name='other',tools={'other':tool('other')}),
    dict(name='codex_apps', tools=tools, toolsError=None)], nextCursor='more'))
rid = request('mcpServerStatus/list', cursor='more', **params)
schema = {'type':'object','properties':{'query':{'type':'string'}}, 'additionalProperties':False}
marker = os.path.join(home,'started')
if os.path.exists(marker): schema = dict(reversed(list(schema.items())))
open(marker,'w').close()
spec = dict(tool('notes.find'), description='Find a note', inputSchema=schema)
send(id=rid, result=dict(data=[dict(name='codex_apps',tools={'notes.find':spec},
    toolsError='private-failure' if mode == 'tools-error' else None, authStatus='private-status',
    toolListMeta={'openai/apps':'private-apps'})], nextCursor=None))
for query in (['rpc-error','tool-error','wait'] if mode == 'errors' else ['needle']):
    rid = request('mcpServer/tool/call', threadId=thread, server='codex_apps', tool='notes.find', arguments={'query':query})
    send(id=rid, method='mcpServer/elicitation/request', params={})
    assert read() == dict(id=rid, result={'action':'decline','content':None})
    send(id='ask', method='item/commandExecution/requestApproval', params={})
    denied = read()
    assert denied['id'] == 'ask' and 'error' in denied and 'result' not in denied
    if query == 'rpc-error': send(id=rid, error=dict(code=-1,message='private-error'))
    elif query == 'tool-error': send(id=rid, result=dict(isError=True,content=[dict(type='text',text='private-failure')]))
    elif query == 'wait': open(os.path.join(home,'waiting'),'w').close()
    else: send(id=rid, result=dict(content=[dict(type='text',text='found',_meta={'private':1})],
        structuredContent={'matched':True}, isError=False, _meta={'private':2}))
sys.stdin.read()
")

(cl-defmacro ende-mcp-test--with-codex ((directory mode) &body body)
  "Run BODY with a private codex in DIRECTORY serving MODE."
  (declare (indent 1))
  `(progn
     (skip-unless (executable-find "python3"))
     (ende-test--with-project (,directory)
       (ende-mcp-test--install-codex
        ,directory (concat (format "#!%s\nmode='%s'\n" (executable-find "python3") ,mode) ende-mcp-test--codex-server))
       (let ((exec-path (list ,directory))
             (process-environment (list (concat "HOME=" ,directory) "ENDE_MCP_TEST_SECRET=private")))
         (ende-mcp-test--with-catalog '((mcp-server notes (codex-app "private-connector"))) ,@body)))))

(ert-deftest ende-test/mcp-codex-app-schemas-and-calls-stay-with-the-granted-child ()
  (ende-mcp-test--with-codex (bin 'normal)
    (let* ((env (ende-mcp-test--environment
                 '((tools spawn_agent) (spawn-agent-config named wild)
                   (agent-config named (tools (mcp notes "notes.find")))
                   (agent-config wild (tools (mcp notes "*")) (clear-tools (mcp notes "excluded"))))))
           (main (plist-get env :access-policy))
           (parent (ende--make-job :type 'agent :state 'running :access-policy main :request-phase 'work))
           (before (json-encode (ende-agent-tool-definitions parent main)))
           (alias (ende-chat-config--mcp-alias 'notes "notes.find"))
           (ende-mcp--schema-orders nil) previous)
      (should-not (plist-get main :mcp-tools))
      (dolist (role '(named wild))
        (let* ((policy (alist-get role (plist-get env :registry)))
               (child (ende--make-job :type 'agent :state 'running :access-policy policy :request-phase 'work :parent parent))
               (ende--active-jobs (list parent child)) ready server reply)
          (unwind-protect
              (progn
                (ende-agent--with-work-tools child policy (lambda () (setq ready t)))
                (ende-test--wait-for (lambda () ready))
                (let* ((clients (gethash child ende-agent--mcp-clients))
                       (wire (json-encode (ende-agent-tool-definitions child policy)))
                       (tool (cl-find (symbol-name alias) (json-parse-string wire) :test #'equal
                                      :key (lambda (entry) (gethash "name" (gethash "function" entry)))))
                       (fn (gethash "function" tool)))
                  (setq server (ende-mcp-client-process (car clients)))
                  (should (equal (mapcar #'car (ende-mcp-tools clients policy)) (list alias)))
                  (should-not (ende-mcp-tools clients main))
                  (should (equal (gethash "description" fn) "Find a note"))
                  (should (eq (gethash "additionalProperties" (gethash "parameters" fn)) :false))
                  (should-not (string-search "private-" wire))
                  (when previous (should (equal wire previous)))
                  (setq previous wire))
                (should (equal before (json-encode (ende-agent-tool-definitions parent main))))
                (should-not (string-search "Find a note" before))
                (ende-agent--execute-tool
                 child (list :name (symbol-name alias) :id "one" :arguments "{\"query\":\"needle\"}")
                 policy #'ende-tools-call-async (lambda (value) (setq reply value)))
                (let ((result (gethash "result" (json-parse-string (ende-test--wait-for (lambda () reply))))))
                  (should (equal (gethash "text" (aref (gethash "content" result) 0)) "found"))
                  (should (eq (gethash "matched" (gethash "structuredContent" result)) t))
                  (should-not (string-search "private" reply))))
            (ende-job-emit-event child '(:type :settled))
            (should-not (process-live-p server))))))))

(ert-deftest ende-test/mcp-codex-app-discovery-fails-atomically ()
  (dolist (mode '(bad-thread tools-error missing-grant))
    (ende-mcp-test--with-codex (bin mode)
      (let* ((forms (if (eq mode 'missing-grant) '((tools (mcp notes "foreign"))) '((tools (mcp notes "*")))))
             (policy (plist-get (ende-mcp-test--environment forms) :access-policy))
             (clients (ende-mcp-clients (plist-get policy :mcp-tools))) failures)
        (unwind-protect
            (progn
              (ende-mcp-prepare clients (lambda (error) (push error failures)))
              (ende-test--wait-for (lambda () failures))
              (should (equal failures (list (pcase mode
                                              ('bad-thread "Missing Codex thread ID")
                                              ('tools-error "Could not list Codex app tools")
                                              ('missing-grant "MCP server did not offer every selected tool")))))
              (should-not (ende-mcp-tools clients policy))
              (should-not (ende-mcp-client-process (car clients))))
          (mapc #'ende-mcp-close clients))))))

(ert-deftest ende-test/mcp-codex-app-calls-redact-errors-and-stop-without-replay ()
  (dolist (action '(cancel timeout))
    (ende-mcp-test--with-codex (bin 'errors)
      (let* ((policy (plist-get (ende-mcp-test--environment '((tools (mcp notes "notes.find")))) :access-policy))
             (clients (ende-mcp-clients (plist-get policy :mcp-tools)))
             (client (car clients)) ready cancel replies)
        (unwind-protect
            (progn
              (ende-mcp-prepare clients (lambda (error) (setq ready (or error t))))
              (should (eq t (ende-test--wait-for (lambda () ready))))
              (let* ((server (ende-mcp-client-process client))
                     (ende-tools--local-tools (ende-mcp-tools clients policy))
                     (name (caar ende-tools--local-tools))
                     (ende-tools--register-cancellation-function (lambda (fn) (setq cancel fn))))
                (pcase-dolist (`(,query ,error) '(("rpc-error" "MCP request failed (-1)")
                                                  ("tool-error" "Codex app tool failed")))
                  (let ((args (json-parse-string (json-serialize (list :query query)))))
                    (should (equal (plist-get (ende-test--tool-call name args nil policy) :error) error))))
                (let ((ende-mcp-request-timeout 0.5))
                  (ende-tool-call-async name (json-parse-string "{\"query\":\"wait\"}") nil policy
                                        (lambda (value) (push value replies))))
                (ende-test--wait-for (lambda () (file-exists-p (expand-file-name "waiting" bin))))
                (should (and cancel (not replies)))
                (if (eq action 'cancel)
                    (progn (funcall cancel) (should-not replies))
                  (ende-test--wait-for (lambda () replies))
                  (should (equal (mapcar (lambda (reply) (plist-get reply :error)) replies) '("MCP request timed out")))
                  (should-not cancel))
                (should-not (process-live-p server))
                (should-not (or (ende-mcp-client-codex-thread client) (ende-mcp-client-timer client)
                                (ende-mcp-client-callback client) (ende-mcp-tools clients policy)))))
          (mapc #'ende-mcp-close clients))))))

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

(defun ende-mcp-test--discover (client &rest pages)
  "Discover CLIENT's tools from PAGES of (CURSOR NAME...), returning failure."
  (let (replies)
    (cl-letf (((symbol-function 'ende-mcp--exchange)
               (lambda (_client method _params reply)
                 (should (equal method "tools/list"))
                 (should pages)
                 (pcase-let* ((`(,next . ,names) (pop pages))
                              (tools (cl-loop for name in names collect
                                              (list :name name :inputSchema '(:type "object"))))
                              (page (ende-protocol-json-read-string
                                     (json-serialize (list :tools (vconcat tools))))))
                   (when next (puthash "nextCursor" next page))
                   (funcall reply page nil)))))
      (ende-mcp--discover client (lambda (failure) (push failure replies))))
    (should (= (length replies) 1))
    (car replies)))

(ert-deftest ende-test/mcp-discovery-stages-all-pages-or-none ()
  (let ((client (ende-mcp--client :grants '((mcp__docs__a docs "a" "binding")
                                             (mcp__docs__b docs "b" "binding")))))
    (should (equal (ende-mcp-test--discover client '("p" "a") '(nil "a" "b"))
                   "Invalid or oversized MCP tool list"))
    (should-not (ende-mcp-client-tools client))
    (should (equal (ende-mcp-test--discover client '("p" "a") '("p" "b")) "Invalid MCP pagination"))
    (should (equal (ende-mcp-test--discover client '(nil "a" "other"))
                   "MCP server did not offer every selected tool"))
    (let ((ende-mcp-max-message-bytes 10))
      (setf (ende-mcp-client-received client) 9)
      (should (equal (ende-mcp-test--discover client '("1" "a") '("2") '("3") '("4") '(nil "b"))
                     "Invalid or oversized MCP tool list")))
    (should-not (ende-mcp-client-ready client))
    (should-not (ende-mcp-client-tools client))
    (should-not (ende-mcp-test--discover client '("p" "b" "hidden") '(nil "hidden" "a")))
    (should (equal (mapcar #'car (ende-mcp-client-tools client)) '(mcp__docs__a mcp__docs__b)))))

(ert-deftest ende-test/mcp-large-discovery-yields-and-cancels-atomically ()
  (let* ((specs (cl-loop for i below 600 collect (list :name (format "tool%d" i) :inputSchema '(:type "object"))))
         (page (ende-protocol-json-read-string (json-serialize (list :tools (vconcat specs))))))
    (cl-letf (((symbol-function 'ende-mcp--exchange)
               (lambda (_client _method _params reply) (funcall reply page nil))))
      (dolist (action '(finish cancel fail))
        (let ((client (ende-mcp--client :grants '((wild docs "*" "binding")))) replies)
          (unwind-protect
              (progn
                (ende-mcp--discover client (lambda (error) (push (or error :ready) replies)))
                (should-not (or replies (ende-mcp-client-ready client) (ende-mcp-client-tools client)))
                (let* ((timer (ende-mcp-client-timer client)) (stale (timer--function timer)))
                  (pcase action
                    ('finish
                     (ende-test--wait-for (lambda () replies))
                     (should (equal replies '(:ready)))
                     (should (= (length (ende-mcp-client-tools client)) 600)))
                    ('cancel (ende-mcp-close client) (should-not replies))
                    ('fail (ende-mcp--disconnect client "closed") (should (equal replies '("closed")))))
                  (funcall stale)
                  (should-not (ende-mcp-client-timer client))
                  (unless (eq action 'finish) (should-not (ende-mcp-client-tools client)))))
            (ende-mcp-close client)))))))

(ert-deftest ende-test/mcp-discovery-discards-a-snapshot-invalidated-while-yielding ()
  (let* ((specs (cl-loop for i to ende-mcp--discovery-batch collect
                         (list :name (format "tool%d" i) :inputSchema '(:type "object"))))
         (old (ende-protocol-json-read-string (json-serialize (list :tools (vconcat specs)))))
         (new (ende-protocol-json-read-string "{\"tools\":[{\"name\":\"new\",\"inputSchema\":{\"type\":\"object\"}}]}"))
         (changed (ende-protocol-json-read-string "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\"}")))
    (dolist (again '(nil t))
      (let ((client (ende-mcp--client :grants '((wild docs "*" "binding")))) (calls 0) replies)
        (cl-letf (((symbol-function 'ende-mcp--exchange)
                   (lambda (_client method params reply)
                     (should (and (equal method "tools/list") (null params)))
                     (funcall reply (if (or (= (cl-incf calls) 1) again) old new) nil))))
          (unwind-protect
              (progn
                (ende-mcp--discover client (lambda (error) (push (or error :ready) replies)))
                (dotimes (_ (if again 2 1))
                  (should-not (or replies (ende-mcp-client-tools client)))
                  (ende-mcp--receive client changed)
                  (let ((timer (ende-mcp-client-timer client)))
                    (cancel-timer timer)
                    (funcall (timer--function timer))))
                (should (= calls 2))
                (if again
                    (progn
                      (should (equal replies '("MCP tool list changed during discovery")))
                      (should-not (ende-mcp-client-ready client)))
                  (should (equal replies '(:ready)))
                  (should (equal (mapcar #'car (ende-mcp-client-tools client)) '(mcp__docs__new)))))
            (ende-mcp-close client)))))))

(ert-deftest ende-test/mcp-filter-rechecks-complete-grants-on-each-use ()
  (let* ((grants (cl-loop for i below 48 for name = (format "tool%02d" i)
                          collect (list (ende-chat-config--mcp-alias 'docs name) 'docs name "binding")))
         (wild '(wild issues "*" "binding" ("skip")))
         (docs (ende-mcp--client :grants grants))
         (issues (ende-mcp--client :grants (list wild)))
         (clients (list docs issues))
         (policy (list :mcp-tools (copy-tree (cons wild grants)))))
    (should-not (ende-mcp-test--discover docs (cons nil (mapcar #'caddr grants))))
    (should-not (ende-mcp-test--discover issues '(nil "skip" "z" "a")))
    (let ((tools (ende-mcp-tools clients policy)))
      (should (equal (mapcar #'car tools) (append (mapcar #'car grants) '(mcp__issues__a mcp__issues__z))))
      ;; Callers may reorder the returned list, never the client's catalog.
      (should (eq (caar (nreverse tools)) 'mcp__issues__z)))
    (let ((allowed (plist-get policy :mcp-tools)))
      (setf (nth 4 (car allowed)) '("skip" "z")
            (nth 3 (cadr allowed)) "new-binding"))
    (should (equal (mapcar #'car (ende-mcp-tools clients policy)) (mapcar #'car (cdr grants))))
    (should-not (ende-mcp-tools clients nil))
    (ende-mcp--receive docs (ende-protocol-json-read-string
                             "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\"}"))
    (should-not (ende-mcp-tools clients policy))))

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
         (ende-mcp-request-timeout 0.1) failures process heartbeat ticked)
    (unwind-protect
        (progn
          (ende-mcp-prepare (list client) (lambda (failure) (push failure failures)))
          (setq process (ende-mcp-client-process client))
          (should (process-live-p process))
          (setq heartbeat (run-at-time 0 nil (lambda () (setq ticked (and (not failures) (process-live-p process))))))
          (ende-test--wait-for (lambda () failures))
          (should ticked)
          (should (equal failures '("MCP request timed out")))
          (should-not (process-live-p process))
          (should-not (ende-mcp-client-timer client)))
      (when heartbeat (cancel-timer heartbeat))
      (ende-mcp-close client))))

(ert-deftest ende-test/mcp-rpc-requires-one-correlated-object-and-redacts-errors ()
  (let* (replies
         (client (ende-mcp--client :pending 7 :callback (lambda (value error) (push (or value error) replies)))))
    (should-error (ende-mcp--receive client (ende-protocol-json-read-string "{\"id\":7,\"result\":{}}")))
    (cl-flet ((receive (fields)
                (ende-mcp--receive client (ende-protocol-json-read-string
                                           (concat "{\"jsonrpc\":\"2.0\"," fields "}")))))
      (dolist (invalid '("\"id\":6,\"result\":{}" "\"id\":7" "\"id\":7,\"result\":[]"
                         "\"id\":7,\"result\":{},\"error\":null" "\"id\":7,\"result\":null,\"error\":{}"
                         "\"id\":7,\"result\":{},\"error\":{}"))
        (should-error (receive invalid)))
      (should-not replies)
      (receive "\"id\":7,\"error\":{\"code\":-1,\"message\":\"private\"}")
      (should-error (receive "\"id\":7,\"result\":{}"))
      (should (equal replies '("MCP request failed (-1)"))))))

(ert-deftest ende-test/mcp-stdio-split-and-coalesced-frames ()
  (let* ((process (make-pipe-process :name "mcp-test" :noquery t))
         (client (ende-mcp--client :process process :input (ende-stream-text-create) :ready t :pending 1))
         (wire (concat "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\"}\r\n"
                       "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"text\":\"café😀\"}}\n"))
         (ende-mcp-max-message-bytes (string-bytes wire)) replies)
    (unwind-protect
        (dolist (width (list 1 11 (length wire)))
          (setq replies nil)
          (setf (ende-mcp-client-ready client) t (ende-mcp-client-received client) 0
                (ende-mcp-client-pending client) 1
                (ende-mcp-client-callback client) (lambda (value error) (push (or error (gethash "text" value)) replies)))
          (dolist (chunk (seq-partition wire width)) (ende-mcp--stdio-input client process chunk))
          (should-not replies)
          (ende-test--wait-for (lambda () replies))
          (should (equal replies '("café😀")))
          (should-not (ende-mcp-client-ready client))
          (should (= (ende-mcp-client-received client) (string-bytes wire)))
          (should (eq (ende-mcp-client-process client) process)))
      (ende-mcp-close client))))

(ert-deftest ende-test/mcp-stdio-drains-last-reply-before-disconnect ()
  (let* ((process (make-pipe-process :name "mcp-test" :noquery t)) replies
         (client (ende-mcp--client :process process :input (ende-stream-text-create) :pending 1
                                   :callback (lambda (value error) (push (or error (gethash "text" value)) replies)))))
    (unwind-protect
        (progn
          (ende-mcp--stdio-input client process "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"text\":\"final\"}}\n")
          (delete-process process)
          (ende-mcp--stdio-sentinel client process "finished")
          (should-not replies)
          (ende-test--wait-for (lambda () (not (ende-mcp-client-process client))))
          (should (equal replies '("final")))
          (should-not (ende-mcp-client-stdio-stream client)))
      (ende-mcp-close client))))

(ert-deftest ende-test/mcp-stdio-byte-limit-survives-a-reentrant-exchange ()
  (let* ((first "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\n")
         (prefix (concat "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"text\":\"" (make-string 9 ?😀)))
         (suffix (concat (make-string 80 ?b) "\"}}\n"))
         (size (+ (string-bytes prefix) (string-bytes suffix))))
    (dolist (limit (list 128 size))
      (let* ((ende-mcp-max-message-bytes limit) replies
             (process (make-pipe-process :name "mcp-test" :noquery t))
             (client (ende-mcp--client :transport '(stdio "unused") :process process :input (ende-stream-text-create))))
        (unwind-protect
            (cl-letf (((symbol-function 'ende-worker-send) #'ignore))
              (ende-mcp--exchange client "tools/list" nil
                                  (lambda (_result _error)
                                    (ende-mcp--exchange client "tools/list" nil
                                                        (lambda (_ error) (push (or error :ok) replies)))))
              (ende-mcp--stdio-input client process first)
              (ende-mcp--stdio-input client process prefix)
              (ende-test--wait-for (lambda () (eql (ende-mcp-client-pending client) 2)))
              (should (= (ende-mcp-client-stdio-buffered client) (string-bytes prefix)))
              (ende-mcp--stdio-input client process suffix)
              (ende-test--wait-for (lambda () replies))
              (should (equal replies (if (= size limit) '(:ok) '("Invalid or oversized MCP stdio response"))))
              (should (zerop (ende-mcp-client-stdio-buffered client))))
          (ende-mcp-close client))))))

(ert-deftest ende-test/mcp-stdio-size-failure-settles-once ()
  (let* ((process (make-pipe-process :name "mcp-test" :noquery t))
         (client (ende-mcp--client :process process :input (ende-stream-text-create)))
         (ende-mcp-max-message-bytes 4) failures)
    (unwind-protect
        (progn
          (setf (ende-mcp-client-callback client) (lambda (_result error) (push error failures)))
          (ende-mcp--stdio-input client process "😀")
          (should-not failures)
          (ende-mcp--stdio-input client process "a")
          (ende-mcp--stdio-input client process "late\n")
          (should (equal failures '("Invalid or oversized MCP stdio response")))
          (should-not (process-live-p process)))
      (ende-mcp-close client))))

(defun ende-mcp-test--http-decode (type chunks &optional limit)
  "Feed CHUNKS with media TYPE and byte LIMIT through a successful curl exit."
  (let* ((kill-emacs-hook nil) events
         (request (ende-mcp-http--create
                   :lifecycle (ende-transport-session-create nil nil) :id 3 :limit (or limit 4096)
                   :on-message (lambda (message) (push (gethash "method" message) events))
                   :on-end (lambda (_request message failure)
                             (push (or failure (gethash "text" (gethash "result" message))) events)))))
    (cl-letf (((symbol-function 'ende-curl--final-response-headers) (lambda (&rest _) (list 200 type)))
              ((symbol-function 'process-status) (lambda (_) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_) 0)))
      (dolist (chunk chunks) (ende-mcp-http--input request nil chunk))
      (ende-mcp-http--sentinel request nil "finished")
      (ende-mcp-http--input request nil "late"))
    (ende-test--wait-for (lambda () (ende-transport-session-terminal (ende-mcp-http-lifecycle request))))
    (nreverse events)))

(ert-deftest ende-test/mcp-http-decoders-follow-headers-and-release-on-cancel ()
  (pcase-dolist (`(,mode ,status ,type ,id) '((json 200 "application/json" 1)
                                               (sse 200 "text/event-stream" 1)
                                               (ack 202 nil nil) (delete 204 nil nil)))
    (let ((kill-emacs-hook nil) (reads 0)
          (request (ende-mcp-http--create :lifecycle (ende-transport-session-create nil nil)
                                          :id id :deleting (eq mode 'delete))))
      (cl-letf (((symbol-function 'ende-curl--final-response-headers)
                 (lambda (&rest _) (cl-incf reads) (list status type))))
        (dotimes (_ 2) (ende-mcp-http--headers request)))
      (should (= reads 1))
      (should (eq (ende-mcp-http-mode request) mode))
      (should (eq (not (ende-mcp-http-text request)) (not (eq mode 'json))))
      (should (eq (not (ende-mcp-http-stream request)) (not (eq mode 'sse))))
      (ende-mcp-http-cancel request)
      (should-not (or (ende-mcp-http-text request) (ende-mcp-http-stream request))))))

(ert-deftest ende-test/mcp-http-queues-bursts-and-cancels-pending-eof ()
  (let* ((kill-emacs-hook nil) (count 0) ended
         (request (ende-mcp-http--create :lifecycle (ende-transport-session-create nil nil) :id 3 :limit 1048576
                                         :on-message (lambda (_) (cl-incf count))
                                         :on-end (lambda (&rest _) (setq ended t))))
         (event "data: {\"jsonrpc\":\"2.0\",\"method\":\"notice\"}\n\n"))
    (cl-letf (((symbol-function 'ende-curl--final-response-headers) (lambda (&rest _) '(200 "text/event-stream")))
              ((symbol-function 'process-status) (lambda (_) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_) 0)))
      (ende-mcp-http--input request nil (apply #'concat (make-list 1024 event)))
      (ende-mcp-http--sentinel request nil "finished"))
    (should (zerop count))
    (should-not ended)
    (let* ((stream (ende-mcp-http-stream request)) (timer (ende-stream-session-drain-timer stream)))
      (cancel-timer timer)
      (funcall (timer--function timer))
      (should (< 0 count 1024))
      (let ((stale (timer--function (ende-stream-session-drain-timer stream))) (before count))
        (ende-mcp-http-cancel request)
        (funcall stale)
        (should (= count before))
        (should-not (or ended (ende-stream-session-input-head stream) (ende-stream-session-pending-terminal stream)))))))

(ert-deftest ende-test/mcp-http-yields-on-comments-and-incomplete-fragments ()
  (dolist (chunks (list (list (apply #'concat (make-list 4096 ":\n\n")))
                        (append (make-list 1024 ":") '("\n"))))
    (let* ((kill-emacs-hook nil) replies
           (request (ende-mcp-http--create :lifecycle (ende-transport-session-create nil nil) :id 3 :limit 65536
                                           :on-end (lambda (_ message failure) (push (or failure (gethash "id" message)) replies)))))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'ende-curl--final-response-headers) (lambda (&rest _) '(200 "text/event-stream"))))
              (dolist (chunk chunks) (ende-mcp-http--input request nil chunk))
              (ende-mcp-http--input request nil "data: {\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{}}\n\n"))
            (let ((timer (ende-stream-session-drain-timer (ende-mcp-http-stream request))))
              (cancel-timer timer)
              (funcall (timer--function timer)))
            (should-not replies)
            (ende-test--wait-for (lambda () replies))
            (should (equal replies '(3))))
        (ende-mcp-http-cancel request)))))

(ert-deftest ende-test/mcp-http-decoding-is-bounded-and-correlated ()
  (let* ((json "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"text\":\"naïve😀\"}}")
         (sse (concat "data: {\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":9}\r\n\r\n"
                      "data: " json "\r\n\r\ndata: invalid\n\n")))
    (dolist (size '(1 7 4096))
      (should (equal (ende-mcp-test--http-decode "Application/JSON ; charset=utf-8" (seq-partition json size)
                                                 (string-bytes json)) '("naïve😀")))
      (should (equal (ende-mcp-test--http-decode "text/event-stream" (seq-partition sse size)) '("ping" "naïve😀"))))
    (should (equal (ende-mcp-test--http-decode "application/json" (list json "{}")) '("Invalid MCP HTTP response")))
    (dolist (case `(("text/event-stream" ("data: [DONE]\n\n"))
                    ("text/event-stream" ("data: {\"jsonrpc\":\"2.0\",\"id\":4,\"result\":{}}\n\n"))
                    ("application/jsonx" (,json))
                    ("application/json" (,json) ,(1- (string-bytes json)))))
      (should (equal (apply #'ende-mcp-test--http-decode case) '("Invalid or oversized MCP HTTP response"))))))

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
