;;; ende-mcp-test.el --- Policy and wire tests for MCP tools -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Local fixtures for the external tool boundary.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-chat-test-helpers)
(require 'ende-test-helpers)

(defmacro ende-mcp-test--with-catalog (forms &rest body)
  "Run BODY with a private catalog containing data FORMS."
  (declare (indent 1))
  `(let ((ende-mcp-catalog-file (make-temp-file "ende-mcp-test-")))
     (unwind-protect
         (progn
           (with-temp-file ende-mcp-catalog-file
             (dolist (entry ,forms) (prin1 entry (current-buffer)) (insert "\n")))
           ,@body)
       (delete-file ende-mcp-catalog-file))))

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

(ert-deftest ende-test/mcp-rejects-chat-launch-data-and-untrusted-catalogs ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/bin/server")))
    (dolist (form '((tools (mcp other "search")) (tools (mcp docs))
                    (tools (mcp docs (stdio "/bin/server")))
                    (mcp-server other (http "http://localhost/override"))
                    (agent-config child (mcp-server docs (stdio "/bin/other")))))
      (should-error (ende-mcp-test--environment (list form))))
    (set-file-modes ende-mcp-catalog-file #o666)
    (should-error (ende-mcp-test--environment '((tools (mcp docs "search"))))))
  (ende-mcp-test--with-catalog '((mcp-server docs (http "https://x/?token=secret")))
    (let ((failure (should-error (ende-mcp-test--environment '((tools (mcp docs "search")))))))
      (should-not (string-match-p "token\\|secret" (error-message-string failure))))))

(defconst ende-mcp-test--stdio-server
  "import sys, json, os
assert 'ENDE_MCP_TEST_SECRET' not in os.environ
def send(obj): print(json.dumps(dict(jsonrpc='2.0', **obj)), flush=True)
ready = False
for line in sys.stdin:
    m = json.loads(line); method = m.get('method'); args = m.get('params', {})
    if method == 'initialize':
        assert args['capabilities'] == {} and args['clientInfo']['version']
        send(dict(id=m['id'], result=dict(protocolVersion='2025-06-18', capabilities={'tools':{}}, serverInfo={'name':'test','version':'1'})))
    elif method == 'notifications/initialized': ready = True
    elif method == 'tools/list':
        assert ready
        if not args:
            send(dict(id='ask', method='roots/list'))
            send(dict(id=m['id'], result={'tools':[{'name':'hidden','description':'ungranted description','inputSchema':{'type':'object'}}], 'nextCursor':'second'}))
        else:
            assert args == {'cursor':'second'}
            send(dict(id=m['id'], result={'tools':[{'name':'lookup','description':'Find a document','inputSchema':{'type':'object','properties':{'key':{'type':'string'}}, 'additionalProperties':False}}]}))
    elif method == 'tools/call':
        assert args['name'] == 'lookup' and args['arguments'] == {'key':'needle'}
        send(dict(id=m['id'], result={'content':[{'type':'text','text':'found: needle','_meta':{'secret':'never-forward'}}], 'structuredContent':{'flag':False}, '_meta':{'secret':'never-forward'}}))
    else: assert m['id'] == 'ask' and m['error']['code'] == -32601
")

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

(provide 'ende-mcp-test)
;;; ende-mcp-test.el ends here
