;;; ende-chat-test-helpers.el --- Shared chat test helpers -*- lexical-binding: t; -*-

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

;; Fixtures for constructing and inspecting Org chat configurations.

;;; Code:

(require 'ende-test-helpers)
(require 'cl-lib)
(require 'org)
(require 'ende-chat)

(defun ende-test--chat-config-block (forms)
  "Render data FORMS as an Org chat configuration block."
  (concat "#+begin_ende\n"
          (mapconcat #'prin1-to-string forms "\n")
          "\n#+end_ende\n"))

(defun ende-test--chat-headline (document title)
  "Return the first headline named TITLE in DOCUMENT, failing if absent."
  (should (cl-find-if (lambda (node)
                        (equal (org-element-property :raw-value node) title))
                      (ende-chat--document-headlines document))))

(defun ende-test--chat-config-at (document title)
  "Resolve configuration for the headline named TITLE in DOCUMENT."
  (ende-chat-config-resolve (ende-chat--document-tree document)
                            (ende-chat--document-parent document)
                            (ende-test--chat-headline document title)))

(defun ende-test--tool-definition-names (definitions)
  "Return the provider names in tool DEFINITIONS."
  (mapcar (lambda (definition)
            (alist-get :name (alist-get :function definition)))
          definitions))

;;;; MCP chat fixtures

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

(defconst ende-mcp-test--stdio-server
  "import sys, json, os
assert 'ENDE_MCP_TEST_SECRET' not in os.environ
description = os.getcwd() if sys.argv[1:] == ['--cwd'] else 'Find a document'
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
            send(dict(id=m['id'], result={'tools':[{'name':'lookup','description':description,'inputSchema':{'type':'object','properties':{'key':{'type':'string'}}, 'additionalProperties':False}}]}))
    elif method == 'tools/call':
        assert args['name'] == 'lookup' and args['arguments'] == {'key':'needle'}
        send(dict(id=m['id'], result={'content':[{'type':'text','text':'found: needle','_meta':{'secret':'never-forward'}}], 'structuredContent':{'flag':False}, '_meta':{'secret':'never-forward'}}))
    else: assert m['id'] == 'ask' and m['error']['code'] == -32601
")

(defun ende-mcp-test--stdio-transport (&rest args)
  "Return a stdio transport for the Python test server with script ARGS."
  `(stdio ,(executable-find "python3") "-u" "-c" ,ende-mcp-test--stdio-server ,@args))

;;;; Org-backed chat

(defun ende-test--native-tool-result (backend)
  "Return a tool call with the original replay data supplied by BACKEND."
  (append
   '(:tool-calls ((:key (tool-call . 0) :name "about_thinking" :arguments "{}" :id "one")))
   (pcase backend
     ('deepseek '(:reasoning-content "Native reasoning, not display text."))
     ((or 'openai-responses 'anthropic-messages)
      (let ((items (if (eq backend 'openai-responses)
                       '("{\"type\":\"reasoning\",\"encrypted_content\":\"ciphertext\",\"summary\":[]}"
                         "{\"type\":\"function_call\",\"id\":\"fc1\",\"call_id\":\"one\",\"name\":\"about_thinking\",\"arguments\":\"{}\",\"status\":\"completed\"}")
                     '("{\"type\":\"thinking\",\"thinking\":\"Checking\",\"signature\":\"signed\"}"
                       "{\"type\":\"tool_use\",\"id\":\"one\",\"name\":\"about_thinking\",\"input\":{}}"))))
        (list :protocol-items (cons backend (mapcar #'ende-protocol-json-read-string items))))))))

(defun ende-test--stored-tool-history (entries &optional normalized)
  "Insert completed tool ENTRIES with optional NORMALIZED assistant content."
  (let* ((question-id "question-tool-store")
         (request-id "request-tool-store")
         (calls (mapcar (lambda (entry)
                          (ende-chat--prepare-tool-call (car entry)))
                        entries))
         (normalized (or normalized '(:content "Checking both sources.")))
         (job (ende--make-job
               :type 'chat
               :target (ende-target-create :buffer (current-buffer)
                                           :review-policy 'ignore)
               :instruction (list :response-level 2 :question-id question-id
                                  :request-id request-id
                                  :tool-store-file (ende-tool-store--filename)))))
    (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
      (ende-chat--record-response
       job (list :content (plist-get normalized :content)) calls
       (list :normalized normalized))
      (cl-mapc (lambda (call entry)
                 (ende-chat--record-tool-result job call (cdr entry)))
               calls entries)
      (ende-transcript-begin-response (ende-job-transcript job))
      (ende-chat--record-response
       job '(:content "Final stored answer.") nil nil t))
    (insert (ende-chat--render-transcript job))
    (save-excursion
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Agent: Work")
      (org-back-to-heading t)
      (org-entry-delete nil ende-chat-state-property))
    calls))

(defun ende-test--chat-goto (heading)
  "Move point to the Org headline HEADING, ignoring trailing tags."
  (goto-char (point-min))
  (let ((regexp
         (concat "^" (regexp-quote heading)
                 "\\(?:[ \t]+:[-[:alnum:]_@#%:]+:\\)?[ \t]*$")))
    (unless (re-search-forward regexp nil t)
      (error "No Org headline matching %s" heading))
    (org-back-to-heading t)))

(defun ende-test--chat-ordinary-message-p (message)
  "Return non-nil when MESSAGE is a (ROLE . CONTENT) pair with a string role."
  (and (consp message) (stringp (car message))))

(defun ende-test--chat-context-text (messages)
  "Return all serialized chat message text in MESSAGES."
  (mapconcat (lambda (message)
               (if (ende-test--chat-ordinary-message-p message)
                   (cdr message)
                 (prin1-to-string message)))
             messages "\n"))

(defun ende-test--chat-context-headings (messages)
  "Return the headings present in serialized MESSAGES, in order."
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-context-text messages))
    (org-element-map (org-element-parse-buffer) 'headline
		     (lambda (headline) (org-element-property :raw-value headline)))))

(defun ende-test--chat-message-role (message)
  "Return the role of an ordinary or protocol-shaped chat MESSAGE."
  (if (ende-test--chat-ordinary-message-p message)
      (car message)
    (plist-get message :role)))

(defun ende-test--chat-protocol-messages (messages)
  "Return protocol-shaped messages from serialized MESSAGES."
  (cl-remove-if-not
   (lambda (message)
     (and (not (ende-test--chat-ordinary-message-p message))
          (plist-member message :role)))
   messages))

(defun ende-test--chat-control-drawers ()
  "Return the Ende control property drawers in the current buffer."
  (cl-remove-if-not
   (lambda (drawer)
     (cl-every #'ende-chat--reserved-property-p
               (org-element-map drawer 'node-property #'identity)))
   (org-element-map (org-element-parse-buffer) 'property-drawer #'identity)))

(defun ende-test--chat-control-drawer-hidden-p (drawer)
  "Return non-nil when DRAWER's first property line is folded."
  (save-excursion
    (goto-char (org-element-property :begin drawer))
    (forward-line 1)
    (invisible-p (point))))

(defun ende-test--chat-response-headlines ()
  "Return generated Agent: Reply headlines in document order."
  (cl-remove-if-not
   (lambda (headline)
     (string= (org-element-property :raw-value headline) "Agent: Reply"))
   (org-element-map (org-element-parse-buffer) 'headline #'identity)))

(defun ende-test--chat-reasoning-headlines ()
  "Return generated Agent: Reasoning headlines in document order."
  (cl-remove-if-not
   (lambda (headline)
     (string= (org-element-property :raw-value headline) "Agent: Reasoning"))
   (org-element-map (org-element-parse-buffer) 'headline #'identity)))

(defun ende-test--chat-headline-property (headline property)
  "Return PROPERTY from HEADLINE."
  (save-excursion
    (goto-char (org-element-property :begin headline))
    (org-entry-get nil property)))

(defun ende-test--chat-headline-text-hidden-p (headline text)
  "Return non-nil when TEXT in HEADLINE's subtree is folded."
  (save-excursion
    (goto-char (org-element-property :begin headline))
    (when (search-forward text (org-element-property :end headline) t)
      (invisible-p (1- (point))))))

(provide 'ende-chat-test-helpers)

;;; ende-chat-test-helpers.el ends here
