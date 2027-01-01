;;; ende-codex-session-test.el --- Session affinity -*- lexical-binding: t; -*-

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

;; Tests for Codex session affinity.

;;; Code:

(require 'ert)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)
(require 'ende-codex-auth-test)
(require 'ende-chat)
(require 'ende-agent)

(ert-deftest ende-codex-session-identity-and-account-isolation ()
  (let ((first (ende-codex--session-id-for-identity "root-a" 'personal)))
    (should (equal first (ende-codex--session-id-for-identity "root-a" 'personal)))
    (should-not (equal first (ende-codex--session-id-for-identity "root-b" 'personal)))
    (should-not (equal first (ende-codex--session-id-for-identity "root-a" 'work)))
    (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'" first))))

(ert-deftest ende-codex-session-job-fallback-and-child-isolation ()
  (with-temp-buffer
    (let* ((target (ende-target-create :buffer (current-buffer) :start 1 :end 1 :cursor 1))
           (profile (ende-codex-auth-test--profile 'personal))
           (first (ende--job-from-request (list 'insert :target target :profile profile)))
           (second (ende--job-from-request (list 'insert :target target :profile profile)))
           (id (plist-get (ende-job-profile first) :codex-session-id))
           (family (ende--make-job-family :inference-template (ende-job-inference-template first)))
           (child-profile (ende-agent-profile-for-policy family nil)))
      (unwind-protect
          (progn
            (should id)
            (dotimes (_round 3)
              (should (equal id (plist-get (ende-codex--ensure-session-id
                                           (ende-job-profile first)) :codex-session-id))))
            (should-not (equal id (plist-get (ende-job-profile second) :codex-session-id)))
            (should-not (plist-get profile :codex-session-id))
            (should-not (plist-get child-profile :codex-session-id))
            (should-not (equal id (plist-get (ende-codex--ensure-session-id child-profile)
                                            :codex-session-id))))
        (ende-target-release target)))))

(defun ende-codex-session-test--enqueue (text heading &optional account compact)
  "Queue HEADING in Org TEXT without dispatch; return profile and saved text."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (goto-char (point-min))
    (search-forward heading)
    (beginning-of-line)
    (let ((document (ende-chat--build-document)) captured)
      (cl-letf (((symbol-function 'ende-enqueue)
                 (lambda (request)
                   (setq captured (plist-get (cdr request) :profile))
                   (ende--make-job :id 1)))
                ((symbol-function 'ende-process-next) #'ignore))
        (ende-chat--enqueue document (ende-chat--headline-at-point document)
                            (ende-codex-auth-test--profile (or account 'personal)) compact))
      (list captured (buffer-string)))))

(ert-deftest ende-codex-session-org-followup-and-reload ()
  (let* ((first (ende-codex-session-test--enqueue "* Root\n** First\nQuestion\n" "** First"))
         (id (plist-get (car first) :codex-session-id))
         ;; A new Org buffer reparses the persisted text, just as after reload.
         (followup (ende-codex-session-test--enqueue
                    (concat (cadr first) "\n** Followup\nQuestion\n") "** Followup"))
         (independent (ende-codex-session-test--enqueue "* Other\n** First\nQuestion\n" "** First")))
    (should (equal id (plist-get (car followup) :codex-session-id)))
    (should-not (equal id (plist-get (car independent) :codex-session-id)))))

(defun ende-codex-session-test--org-wires (heading command &rest exchanges)
  "Run COMMAND at HEADING and return wire bytes for (PHASE . RESULT) EXCHANGES."
  (let ((remaining exchanges) calls wires)
    ;; Intercept the bytes offered to HTTP, not the pre-encoding message list.
    (cl-letf (((symbol-function 'ende-request-start-http)
               (lambda (lifecycle data &rest options)
                 (let ((profile (plist-get options :profile)))
                   (push (list (plist-get profile :job-id)
                               (plist-get profile :request-phase)
                               (cl-find-if (lambda (h) (string-prefix-p "session-id: " h))
                                           (plist-get options :internal-headers))) calls))
                 (push (if (stringp data) data
                         (ende-artifact--read-bytes (plist-get data :file))) wires)
                 (ende-transport-session-settle lifecycle 'success (cdr (pop remaining))))))
      (ende-test--chat-goto heading)
      (let ((job (funcall command (ende-codex-auth-test--profile 'personal))))
        (ende-test--wait-for (lambda () (ende-job-terminal-p job)) :description heading)
        (should (eq (ende-job-state job) 'completed))
        (let ((header (concat "session-id: " (plist-get (ende-job-profile job) :codex-session-id))))
          (should (equal (nreverse calls)
                         (mapcar (lambda (exchange) (list (ende-job-id job) (car exchange) header))
                                 exchanges))))
        (nreverse wires)))))

(defmacro ende-codex-session-test--with-org (&rest body)
  "Run BODY with isolated Codex credentials and the normal request encoder."
  (declare (indent 0) (debug t))
  `(progn
     (ende-test--reset)
     (unwind-protect
         (ende-codex-auth-test--with-store
           (ende-codex-auth--register 'chatgpt-plan-oauth 'personal (ende-codex-auth-test--credentials))
           (let ((ende-llm-function #'ende-llm-default)
                 (ende-credentials--bindings (make-hash-table :test #'eq))
                 (ende-provider-discovery-enabled nil)
                 (ende-dev-recording-enabled nil) (ende-debugging-enabled nil)
                 (ende-test--title-prelude nil) (ende-auto-compact nil) (ende-agent-auto-compact nil)
                 (default-directory (file-name-as-directory root)))
             ,@body))
       (ende-test--reset))))

(defun ende-codex-session-test--decode (wire)
  "Decode the UTF-8 request bytes in WIRE."
  (ende-protocol-json-read-string (decode-coding-string wire 'utf-8)))

(defun ende-codex-session-test--suffix (first next)
  "Check that NEXT preserves FIRST's cache prefix and return the new input."
  (let ((key (gethash "prompt_cache_key" first))
        (prefix (gethash "input" first)) (input (gethash "input" next)))
    (should (stringp key))
    (should-not (string-empty-p key))
    (should (equal key (gethash "prompt_cache_key" next)))
    (should (> (length input) (length prefix)))
    (should (ende-protocol-json-equal-p prefix (cl-subseq input 0 (length prefix))))
    (should (> (length (gethash "tools" first)) 0))
    (dolist (field '("model" "instructions" "tools" "tool_choice"))
      (should (ende-protocol-json-equal-p (gethash field first :absent)
                                          (gethash field next :absent))))
    (cl-subseq input (length prefix))))

(defun ende-codex-session-test--has-text (items role text)
  "Whether any of the input ITEMS contains TEXT under ROLE."
  (cl-some (lambda (item)
             (and (equal (gethash "role" item) role)
                  (cl-some (lambda (part) (string-search text (gethash "text" part)))
                           (gethash "content" item)))) items))

(defun ende-codex-session-test--check-org-prefix (command task)
  "Check the Codex wire prefix for an Org ask followed by COMMAND on TASK."
  (ende-codex-session-test--with-org
    (with-temp-buffer
      (org-mode)
      (let ((question "Remember the blue door.") (reply "I noted the door color."))
        (insert "* Conversation\n** First\n" question "\n** Next\n" task "\n")
        (cl-flet ((body (heading action text)
                    (ende-codex-session-test--decode
                     (car (ende-codex-session-test--org-wires
                           heading action `(,(if (eq action #'ende-compact) 'compact 'work) :content ,text))))))
          (let* ((first (body "** First" #'ende-ask reply))
                 (next (body "** Next" command "Blue."))
                 (prefix (gethash "input" first)) (suffix (ende-codex-session-test--suffix first next)))
            (should (ende-codex-session-test--has-text prefix "developer" ende-chat--system))
            (should (ende-codex-session-test--has-text prefix "user" question))
            (should (ende-codex-session-test--has-text suffix "assistant" reply))
            (should (ende-codex-session-test--has-text suffix "user" task))))))))

(ert-deftest ende-codex-session-org-followup-wire-prefix ()
  (ende-codex-session-test--check-org-prefix #'ende-ask "What color was the door?"))

(ert-deftest ende-codex-session-org-manual-compaction-wire-prefix ()
  (ende-codex-session-test--check-org-prefix #'ende-compact "Keep only the door color."))

(defun ende-codex-session-test--tools-bytes (wire)
  "Return the original tools field in WIRE without parsing and re-encoding it."
  (let* ((start (string-search "\"tools\":" wire))
         (end (string-search ",\"tool_choice\":" wire start)))
    (should (and start end))
    (substring wire start end)))

(ert-deftest ende-codex-session-refreshes-optional-child-tools-between-rounds ()
  (ende-codex-session-test--with-org
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block '((tools spawn_agent) (spawn-agent-config reader)
                                              (agent-config reader (tools query_dev_db))))
              "* Conversation\n** First\nCheck availability.\n")
      (let ((available t))
        (cl-letf (((symbol-function 'ende-tools--query-dev-db-available-p) (lambda () available))
                  ((symbol-function 'ende-tools-call-async)
                   (lambda (_call _policy done) (setq available nil) (funcall done "Tool reply"))))
          (pcase-let* ((wires (ende-codex-session-test--org-wires
                               "** First" #'ende-ask `(work ,@(ende-test--native-tool-result 'openai-responses))
                               '(work :content "Done.")))
                       (`(,first ,next) (mapcar #'ende-codex-session-test--decode wires))
                       (suffix (ende-codex-session-test--suffix first next)))
            (should (ende-codex-session-test--has-text (gethash "input" first) "developer" "query_dev_db"))
            (should (ende-codex-session-test--has-text suffix "developer" "(capabilities "))
            (should-not (ende-codex-session-test--has-text suffix "developer" "query_dev_db"))))))))

(ert-deftest ende-codex-session-swarm-wait-wire-prefix ()
  (ende-codex-session-test--with-org
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block '((tools spawn_agent) (spawn-agent-config worker) (agent-config worker)))
              "* Conversation\n** Delegate\nCheck the project.\n")
      (ende-test--chat-goto "** Delegate")
      (let ((profile (ende-plist-merge (ende-codex-auth-test--profile 'personal)
                                       '(:swarm t :parallel t :max-concurrency 1)))
            wires headers owners)
        (cl-labels ((tool (id name arguments)
                      (let* ((args (json-encode arguments))
                             (native (ende-protocol-json-read-string
                                      (json-serialize `(:id ,(concat "fc_" id) :call_id ,id :type "function_call"
                                                        :name ,name :arguments ,args :status "completed")))))
                        `(:tool-calls ((:key (tool-call . 0) :id ,id :name ,name :arguments ,args))
                          :protocol-items (openai-responses ,native))))
                    (capture (lifecycle data &rest options)
                      (push (plist-get (plist-get options :profile) :job-id) owners)
                      (push (cl-find-if (lambda (h) (string-prefix-p "session-id: " h))
                                        (plist-get options :internal-headers)) headers)
                      (push (if (stringp data) data (ende-artifact--read-bytes (plist-get data :file))) wires)
                      (ende-transport-session-settle
                       lifecycle 'success
                       (pcase (length wires)
                         (1 (tool "one" "spawn_agent" '(:title "Test" :task "Check" :mode "background")))
                         (2 (tool "two" "wait_agents" '(:until "all")))
                         (3 '(:content "Private report"))
                         (_ '(:content "Done"))))))
          (cl-letf (((symbol-function 'ende-request-start-http) #'capture))
            (let* ((main (ende-ask profile)) (id (ende-job-id main)))
              (ende-test--wait-for (lambda () (ende-job-terminal-p main)) :description "swarm wire continuation")
              (should (eq (ende-job-state main) 'completed))
              (should (equal (nreverse owners) (list id id (ende-job-id (cadr (ende-job-family-members (ende-job-family main)))) id)))
              (setq wires (nreverse wires) headers (nreverse headers))
              (pcase-let* ((`(,first ,wait ,worker ,resume) (mapcar #'ende-codex-session-test--decode wires))
                           (suffix (ende-codex-session-test--suffix wait resume))
                           (tools (ende-codex-session-test--tools-bytes (car wires))))
                (ende-codex-session-test--suffix first wait)
                (should (string-search "wait_agents" tools))
                (dolist (i '(0 1 3))
                  (should (equal tools (ende-codex-session-test--tools-bytes (nth i wires))))
                  (should (equal (nth i headers) (concat "session-id: " (gethash "prompt_cache_key" first)))))
                (should-not (equal (gethash "prompt_cache_key" first) (gethash "prompt_cache_key" worker)))
                (should (equal (gethash "call_id" (aref suffix 1)) "two"))
                (should (string-search "completed" (gethash "output" (aref suffix 1))))
                (should-not (string-search "Private report" (nth 3 wires)))))))))))

(ert-deftest ende-codex-session-org-mcp-compaction-wire-prefix ()
  (skip-unless (executable-find "python3"))
  (ende-codex-session-test--with-org
    (ende-mcp-test--with-catalog
        `((mcp-server docs ,(ende-mcp-test--stdio-transport)))
      (let* ((ende-auto-compact '(:tokens 10000)) (ende-source-name-disclosure nil)
             (name "mcp__docs__lookup") (args "{\"key\":\"needle\"}")
             (native (ende-protocol-json-read-string
                      (json-serialize `(:id "fc1" :call_id "one" :type "function_call"
                                            :name ,name :arguments ,args :status "completed"))))
             wires saved)
        (with-temp-buffer
          (org-mode)
          (insert (ende-test--chat-config-block '((tools (mcp docs "*"))))
                  "* Conversation\n:PROPERTIES:\n:ENDE_CHAT_ID: stable-mcp-test\n:END:\nOlder context.\n"
                  "** First\nLookup needle.\n** Next\nCarry on.\n** Compact\nKeep the result.\n")
          (setq wires (append (ende-codex-session-test--org-wires
                               "** First" #'ende-ask
                               `(work :tool-calls ((:key (tool-call . 0) :id "one" :name ,name :arguments ,args))
                                      :protocol-items (openai-responses ,native) :usage (:input_tokens 10001))
                               '(compact :content "First summary.") '(work :content "Found it."))
                              (ende-codex-session-test--org-wires "** Next" #'ende-ask '(work :content "Done.")))
                saved (buffer-string)))
        (with-temp-buffer
          (org-mode)
          (insert saved)
          (setq wires (append wires (ende-codex-session-test--org-wires
                                     "** Compact" #'ende-compact '(compact :content "Summary.")))))
        (let ((tools (ende-codex-session-test--tools-bytes (car wires))))
          (should (string-search name tools))
          (should (string-search "mcp__docs__hidden" tools))
          (dolist (wire (cdr wires)) (should (equal tools (ende-codex-session-test--tools-bytes wire)))))
        (pcase-let* ((`(,first ,auto ,resumed ,next ,manual) (mapcar #'ende-codex-session-test--decode wires))
                     (batch (ende-codex-session-test--suffix first auto)))
          (should (string-search "found: needle" (gethash "output" (aref batch 1))))
          (should (equal (gethash "prompt_cache_key" first) (gethash "prompt_cache_key" resumed)))
          (should (ende-codex-session-test--has-text (ende-codex-session-test--suffix resumed next) "user" "Carry on."))
          (should (ende-codex-session-test--has-text (ende-codex-session-test--suffix next manual)
                                                    "user" "Keep the result.")))))))

(ert-deftest ende-codex-session-org-mcp-compaction-uses-only-available-schemas ()
  (skip-unless (executable-find "python3"))
  (ende-codex-session-test--with-org
    (ende-mcp-test--with-catalog
        `((mcp-server broken (stdio ,(executable-find "python3") "-c" "pass"))
          (mcp-server docs ,(ende-mcp-test--stdio-transport)))
      (with-temp-buffer
        (org-mode)
        (insert (ende-test--chat-config-block '((tools (mcp broken "search") (mcp docs "lookup"))))
                "* Conversation\nOlder context.\n** Compact\nKeep the result.\n")
        (ende-test--chat-goto "** Compact")
        (let* (calls finish
               (ende-llm-function
                (lambda (_messages callbacks &optional _profile)
                  (push (list (current-buffer) ende-tools--request-phase
                              (ende-tools-phase-allows-p "mcp__docs__lookup" ende-tools--request-phase)) calls)
                  (setq finish (plist-get callbacks :on-done))))
               (job (ende-compact (ende-codex-auth-test--profile 'personal)))
               (clients (gethash job ende-agent--mcp-clients)))
          (should (eq (ende-job-request-phase job) 'compact))
          (should (equal (ende-job-access-policy job) '(:active-tools nil)))
          (should (= (length clients) 2))
          (should-not calls)
          (with-temp-buffer (ende-test--wait-for (lambda () (or calls (ende-job-terminal-p job)))))
          (should (equal calls (list (list (current-buffer) 'compact nil))))
          (should (cl-every #'ende-mcp-client-closed clients))
          (should-not (gethash job ende-agent--mcp-clients))
          (let ((names (ende-test--tool-definition-names (plist-get (ende-job-profile job) :tool-definitions))))
            (should (member "about_thinking" names))
            (should (equal (cl-remove-if-not (lambda (name) (string-prefix-p "mcp__" name)) names)
                           '("mcp__docs__lookup"))))
          (funcall finish '(:content "Summary."))
          (should (eq (ende-job-state job) 'completed)))))))

(ert-deftest ende-codex-session-org-mcp-compaction-cancels-discovery ()
  (skip-unless (executable-find "python3"))
  (ende-codex-session-test--with-org
    (ende-mcp-test--with-catalog
        `((mcp-server docs (stdio ,(executable-find "python3") "-c" "import time; time.sleep(20)")))
      (with-temp-buffer
        (org-mode)
        (insert (ende-test--chat-config-block '((tools (mcp docs "*"))))
                "* Conversation\nOlder context.\n** Compact\nKeep it.\n")
        (ende-test--chat-goto "** Compact")
        (let* ((ende-llm-function (ende-test--fake-llm '("Summary.") t))
               (job (ende-compact (ende-codex-auth-test--profile 'personal)))
               (client (car (gethash job ende-agent--mcp-clients)))
               (process (ende-mcp-client-process client)) (late (ende-mcp-client-callback client)))
          (should (process-live-p process))
          (ende-queue-cancel-ids (list (ende-job-id job)))
          (funcall late nil "Disconnected")
          (should (eq (ende-job-state job) 'cancelled))
          (should-not (or (gethash job ende-agent--mcp-clients) (ende-mcp-client-timer client)
                          (process-live-p process) ende-test--calls)))))))

(defun ende-codex-session-test--archive-wires (native unrelated)
  "Auto-compact NATIVE, reopen and ask again with UNRELATED text in another root."
  (ende-codex-session-test--with-org
    (let ((ende-auto-compact '(:tokens 10000))
          ;; Temporary buffer names vary between otherwise identical requests.
          (ende-source-name-disclosure nil)
          wires saved)
      (cl-letf (((symbol-function 'ende-tools-call-async)
                 (lambda (_call _policy done) (funcall done "Tool result λ")))
                ((symbol-function 'ende-skills-capture)
                 (lambda (_policy text &optional _messages)
                   (when (string-search "$review" text) "Captured review skill."))))
        (with-temp-buffer
          (org-mode)
          (insert "#+ENDE_CHAT_STORAGE: reply-only\n" (ende-test--chat-config-block '((skills t)))
                  "* Elsewhere\n" unrelated "\n* Conversation\n:PROPERTIES:\n:ENDE_CHAT_ID: stable-root\n:END:\n"
                  "Older context.\n** Task\nUse $review.\n** Next\nContinue.\n* Other root\n")
          (setq wires (ende-codex-session-test--org-wires
                       "** Task" #'ende-ask `(work :usage (:input_tokens 10001) ,@native)
                       '(compact :content "Useful summary.") '(work :content "Final reply.")))
          (ende-test--chat-goto "** Agent: Reply")
          (should (org-entry-get nil ende-chat-archive-property))
          (setq saved (buffer-string)))
        (with-temp-buffer
          (org-mode)
          (insert saved)
          (append wires (ende-codex-session-test--org-wires "** Next" #'ende-ask '(work :content "Done."))))))))

(ert-deftest ende-codex-session-org-archived-auto-compaction-wire ()
  (let* ((native (ende-test--native-tool-result 'openai-responses))
         ;; A quoted identity forces conservative whole-document resolution without
         ;; introducing a second Org property or changing the active conversation.
         (reference (ende-codex-session-test--archive-wires
                     native "#+begin_example\n:ENDE_CHAT_ID: stable-root\n#+end_example"))
         (wires (ende-codex-session-test--archive-wires native "Unrelated edit.")))
    (should (equal wires reference))
    (pcase-let* ((`(,first ,compact ,resumed ,next) (mapcar #'ende-codex-session-test--decode wires))
                 (batch (ende-codex-session-test--suffix first compact))
                 (input (gethash "input" resumed))
                 (suffix (ende-codex-session-test--suffix resumed next)))
      (dolist (body (list first resumed))
        (should (equal (gethash "prompt_cache_key" body)
                       (ende-codex--session-id-for-identity "stable-root" 'personal))))
      (should (ende-protocol-json-equal-p (cl-subseq batch 0 2) (vconcat (cdr (plist-get native :protocol-items)))))
      (should (equal (gethash "call_id" (aref batch 2)) "one"))
      (should (equal (gethash "output" (aref batch 2)) "Tool result λ"))
      (should (ende-protocol-json-equal-p (cl-subseq batch 0 3) (cl-subseq input -3)))
      (should (ende-codex-session-test--has-text input "assistant" "Useful summary."))
      (should-not (ende-codex-session-test--has-text input "user" "Older context."))
      (should (ende-codex-session-test--has-text input "user" "Use $review."))
      (should (ende-codex-session-test--has-text input "user" "Captured review skill."))
      (should (ende-codex-session-test--has-text input "developer"
                                                (ende-chat-config-capabilities
                                                 (list :access-policy (list :active-tools (ende-test--work-tools))))))
      (should (ende-codex-session-test--has-text suffix "assistant" "Final reply."))
      (should (ende-codex-session-test--has-text suffix "user" "Continue.")))))

(defconst ende-codex-session-test--completion-chunks
  '("data: {\"type\":\"response.completed\",\"response\":{\"output\":[]}}\n\n")
  "SSE chunks for a completed response with no output.")

(ert-deftest ende-codex-session-explicit-key-preserves-header ()
  (let* ((profile (append (ende-codex-auth-test--profile 'personal)
                          '(:codex-session-id "stable-test-session"
                            :parameters (:prompt_cache_key "explicit-cache-key"))))
         (messages '(("user" . "hello")))
         (original (ende-codex--request-body messages profile)))
    (dotimes (_round 3)
      (let ((result (ende-test--run-stream-request
                     'codex ende-codex-session-test--completion-chunks
                     :profile profile :messages messages)))
        (should-not (plist-get result :error))
        (should (string-match-p "session-id: stable-test-session" (plist-get result :config-text)))
        (should (equal (ende-protocol-json-get
                        "prompt_cache_key" (ende-protocol-json-read-string
                                            (plist-get result :request-body)))
                       "explicit-cache-key"))
        (should-not (string-match-p "stable-test-session" (prin1-to-string (plist-get result :command))))))
    (should (equal (json-encode original)
                   (json-encode (ende-codex--request-body
                                 messages (plist-put (copy-tree profile) :codex-session-id "different")))))
    (should (equal (cdr (assoc "prompt_cache_key" original)) "explicit-cache-key"))
    (should (eq (alist-get :store original) json-false))
    (should (eq (alist-get :stream original) t))
    (let ((public (ende-test--run-stream-request 'chat '("data: [DONE]\n\n"))))
      (should-not (string-match-p "session-id:" (or (plist-get public :config-text) ""))))))

(ert-deftest ende-codex-session-automatic-serialized-affinity ()
  (let* ((profile (ende-codex--ensure-session-id
                   (ende-codex-auth-test--profile 'personal)))
         (id (plist-get profile :codex-session-id)))
    (dotimes (_round 3)
      (let* ((result (ende-test--run-stream-request
                      'codex ende-codex-session-test--completion-chunks :profile profile))
             (wire (plist-get result :request-body))
             (body (ende-protocol-json-read-string wire)))
        (should-not (plist-get result :error))
        (should (string-match-p (concat "session-id: " id) (plist-get result :config-text)))
        (should (equal (gethash "prompt_cache_key" body) id))
        (should (= (ende-test--count-matches "\"prompt_cache_key\"[[:space:]]*:" wire) 1))
        (should (eq (gethash "store" body) :false))
        (should (eq (gethash "stream" body) t))
        (should (equal (gethash "include" body) ["reasoning.encrypted_content"]))))
    (dolist (parameters '((:prompt_cache_key "keyword")
                          ("prompt_cache_key" "string")
                          (:prompt_cache_key nil)))
      (let* ((copy (plist-put (copy-tree profile) :parameters parameters))
             (result (ende-test--run-stream-request
                      'codex ende-codex-session-test--completion-chunks :profile copy))
             (wire (plist-get result :request-body)))
        (should-not (plist-get result :error))
        (should (equal (ende-protocol-json-get "prompt_cache_key"
                                              (ende-protocol-json-read-string wire))
                       (car (last parameters))))
        (should (= (ende-test--count-matches "\"prompt_cache_key\"[[:space:]]*:" wire) 1))
        (should (string-match-p (concat "session-id: " id) (plist-get result :config-text)))))
    (let* ((other (ende-codex--ensure-session-id
                   (plist-put (copy-tree profile) :account 'work)))
           (result (ende-test--run-stream-request
                    'codex ende-codex-session-test--completion-chunks :profile other)))
      (should-not (equal id (plist-get other :codex-session-id)))
      (should (equal (ende-protocol-json-get "prompt_cache_key"
                                            (ende-protocol-json-read-string
                                             (plist-get result :request-body)))
                     (plist-get other :codex-session-id))))))

(ert-deftest ende-codex-session-direct-and-public-provider-isolation ()
  (let* ((profile (ende-codex-auth-test--profile 'personal))
         (result (ende-test--run-stream-request
                  'codex ende-codex-session-test--completion-chunks :profile profile))
         (body (ende-protocol-json-read-string
                (plist-get result :request-body)))
         (key (gethash "prompt_cache_key" body)))
    (should (stringp key))
    (should (string-match-p (concat "session-id: " key) (plist-get result :config-text)))
    (should-not (plist-get profile :codex-session-id))
    (dolist (transport '(responses chat messages))
      (let* ((public (list :name 'public :service 'openai :model "test-model"
                           :api (pcase transport
                                  ('responses 'openai-responses)
                                  ('messages 'anthropic-messages)
                                  (_ 'openai-chat-completions))
                           :auth-method 'none :url "https://example.test/v1/responses"
                           :output-tokens 100))
             (request (ende-test--run-stream-request
                       transport ende-codex-session-test--completion-chunks :profile public)))
        (should-not (string-match-p "session-id:" (or (plist-get request :config-text) "")))
        (should-not (string-match-p "prompt_cache_key" (or (plist-get request :request-body) "")))))))

(ert-deftest ende-codex-session-org-compaction-fence-and-accounts ()
  (let* ((first (ende-codex-session-test--enqueue
                 "* Root\n** First\nQuestion\n" "** First"))
         (id (plist-get (car first) :codex-session-id))
         (text (concat (cadr first) "\n** Compact\nSummarize.\n"))
         (compacted (ende-codex-session-test--enqueue text "** Compact" 'personal t))
         (work (ende-codex-session-test--enqueue text "** Compact" 'work t))
         (fenced (ende-codex-session-test--enqueue
                  (concat (cadr first)
                          "\n** Summary\n:PROPERTIES:\n:ENDE_CHAT_CONTEXT_FENCE: t\n:END:\nSummary.\n** Followup\nContinue.\n")
                  "** Followup")))
    (should (equal id (plist-get (car compacted) :codex-session-id)))
    (should (equal id (plist-get (car fenced) :codex-session-id)))
    (should-not (equal id (plist-get (car work) :codex-session-id)))))

(ert-deftest ende-codex-session-queued-parent-child-wire-rounds ()
  (with-temp-buffer
    (let* ((target (ende-target-create :buffer (current-buffer) :start 1 :end 1 :cursor 1))
           (template (ende-codex-auth-test--profile 'personal))
           (parent (ende--job-from-request (list 'insert :target target :profile template)))
           (family (ende--make-job-family :inference-template (ende-job-inference-template parent)))
           (inherited (ende-agent-profile-for-policy family nil))
           (child (ende--job-from-request (list 'insert :target target :profile inherited)))
           (id (plist-get (ende-job-profile parent) :codex-session-id))
           (child-id (plist-get (ende-job-profile child) :codex-session-id)))
      (unwind-protect
          (progn
            (should-not (equal id child-id))
            (should (eq (plist-get (ende-job-profile parent) :codex-binding)
                        (plist-get (ende-job-profile child) :codex-binding)))
            ;; Credentials are synthetic; this test verifies queue snapshots and
            ;; serialized rounds, not the separately tested credential store.
            (cl-letf (((symbol-function 'ende-codex--check-binding) #'ignore)
                      ((symbol-function 'ende-codex--profile-auth)
                       (lambda (_profile) '(:account personal))))
              (dolist (job (list parent child))
                (let ((profile (ende-job-profile job)) (messages '(("user" . "hello"))))
                  (dotimes (round 3)
                    (let* ((result (ende-test--run-stream-request
                                    'codex ende-codex-session-test--completion-chunks
                                    :profile profile :messages messages))
                           (key (plist-get profile :codex-session-id)))
                      (should-not (plist-get result :error))
                      (should (equal (ende-protocol-json-get
                                      "prompt_cache_key"
                                      (ende-protocol-json-read-string
                                       (plist-get result :request-body))) key))
                      (should (string-match-p (concat "session-id: " key) (plist-get result :config-text)))
                      (setq messages
                            (append messages
                                    (list (list :role "assistant" :content ""
                                                :tool-calls (list (list :id (format "call-%d" round)
                                                                        :name "read_file" :arguments "{}")))
                                          (list :role "tool" :tool-call-id (format "call-%d" round)
                                                :content "result")))))))))
            (should-not (plist-get template :codex-session-id))
            (should-not (plist-get inherited :codex-session-id)))
        (ende-target-release target)))))

(ert-deftest ende-codex-session-request-invariants-and-merged-override ()
  (let* ((profile (ende-codex--ensure-session-id (ende-codex-auth-test--profile 'personal)))
         (parameters (ende-provider-config-merge-parameters
                      '(:prompt_cache_key "old") '("prompt_cache_key" "override" :include ["message.output_text.logprobs"])))
         (request (plist-put (copy-tree profile) :parameters parameters))
         (result (ende-test--run-stream-request
                  'codex ende-codex-session-test--completion-chunks :profile request))
         (wire (plist-get result :request-body))
         (body (ende-protocol-json-read-string wire)))
    (should-not (plist-get result :error))
    (should (= (ende-test--count-matches "\"prompt_cache_key\"[[:space:]]*:" wire) 1))
    (should (= (ende-test--count-matches "\"include\"[[:space:]]*:" wire) 1))
    (should (equal (gethash "prompt_cache_key" body) "override"))
    (should (equal (gethash "include" body)
                   ["message.output_text.logprobs" "reasoning.encrypted_content"]))
    (dolist (parameters '((:previous_response_id "resp-old") (:store t) (:stream :json-false)
                          (:temperature 0.5) (:max_output_tokens 100)))
      (should-error (ende-codex--request-body
                     '(("user" . "hello"))
                     (plist-put (copy-tree profile) :parameters parameters))))
    (let* ((bad (plist-put (copy-tree profile) :request-headers '("Session-ID: manual")))
           (session (ende-codex--make-session :profile bad)))
      (should-error (ende-codex--start-prepared session '(:access-token "synthetic") "{}" nil nil)))))

(provide 'ende-codex-session-test)
;;; ende-codex-session-test.el ends here
