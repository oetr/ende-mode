;;; ende-codex-test.el --- Codex contracts -*- lexical-binding: t; -*-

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

;; Tests for Codex contracts.

;;; Code:

(require 'ert)
(require 'ende-test-helpers)
(require 'ende-codex-auth-test)

(ert-deftest ende-codex-audio-rejection-fields ()
  (let* ((path "input[96].content[1].audio_url")
         (code "string_above_max_length")
         (header (format "[_AudioUrlParam] [%s] [%s] Invalid '%s': string too long." path code path)))
    (cl-labels ((report (status fields)
                  (ende-codex--provider-error 'provider (ende-protocol-json-read-string (json-encode fields)) status)))
      (dolist (fields `(((code . ,code) (param . ,path) (message . "data:audio/wav;base64,private"))
                        ((message . ,header))))
        (let ((failure (report 400 fields)))
          (should (equal (ende-error-details failure) `(:code ,code :param ,path :status 400)))
          (should-not (string-search "private" (prin1-to-string failure))))
        (should-not (plist-get (ende-error-details (report 429 fields)) :code)))
      (dolist (fields `(((message . ,(concat "Quoted: " header)))
                        ((message . ,header) (code . "other"))
                        ((message . ,header) (param . "model"))
                        ((code . ,code) (param . "input[96].content[1].audio_url.more"))
                        ((code . ,code) (param . "input[96].content[0].audio_url"))
                        ((code . ,code) (param . "input[0].content[1].image_url"))))
        (should-not (plist-get (ende-error-details (report 400 fields)) :code))))))

(ert-deftest ende-codex-cancel-retained-responses-sessions ()
  ;; A direct caller, unlike a queue job, can keep either layout across reload.
  (dolist (old-flag '((t) nil))
    (let ((replay (make-hash-table :test #'eql))
          (item (ende-protocol-json-read-string "{\"type\":\"reasoning\",\"id\":\"saved\"}"))
          cancel partials outcomes)
      (puthash 7 item replay)
      (cl-letf (((symbol-function 'ende-codex--allocate-session)
                 (lambda (&rest args)
                   ;; Use the layouts a pre-reload caller could hold,
                   ;; independently of today's constructor.
                   (apply #'record 'ende-codex--session (plist-get args :profile)
                          nil (plist-get args :tool-calls) nil nil
                          (append old-flag (list replay nil)))))
                ((symbol-function 'ende-curl-command) (lambda (&rest _) '("sleep" "30"))))
        (let* ((process (ende-responses-default
                         '(("user" . "fixture"))
                         (list :on-start (lambda (op) (setq cancel op))
                               :on-event (lambda (event)
                                           (when (eq (plist-get event :type) :partial-result)
                                             (push (plist-get event :result) partials)))
                               :on-error (lambda (err) (push (ende-error-kind err) outcomes))
                               :on-done (lambda (_) (push 'done outcomes)))
                         '(:model "fixture" :auth-method none :url "https://example.test/responses"
                           :request-headers ("X-Fixture: local"))))
               (processes (list process (process-get process :ende-stderr-process)))
               (buffers (list (process-get process :ende-response-buffer)
                              (process-get process :ende-stderr-buffer)))
               (files (list (process-get process :ende-headers-file)
                            (process-get process :ende-config-file))))
          (unwind-protect
              (progn
                (should (cl-every #'process-live-p processes))
                (should (cl-every #'buffer-live-p buffers))
                (should (cl-every #'file-exists-p files))
                (funcall cancel)
                (funcall cancel)
                (should (equal outcomes '(cancelled)))
                (should (= (length partials) 1))
                (should (equal (plist-get (car partials) :protocol-item-keys) '(7)))
                (should (equal (plist-get (car partials) :protocol-items) (list 'openai-responses item)))
                (should-not (cl-some #'process-live-p processes))
                (should-not (cl-some #'buffer-live-p buffers))
                (should-not (cl-some #'file-exists-p files))
                (should-not (process-get process :ende-idle-timer)))
            (when (process-live-p process)
              (set-process-sentinel process #'ignore)
              (ende-curl--cancel-idle-timer process))
            (ende-transport-cleanup-resources buffers files processes)))))))

(ert-deftest ende-codex-arguments-and-summaries-use-fragments ()
  (let* ((transcript (ende-transcript-create))
         (session (ende-codex--make-session
                   :callbacks (list :on-event
                                    (lambda (event) (ende-transcript-event transcript event)))))
         (stream (ende-codex--session-stream session)))
    (ende-codex--observe-output
     session (ende-protocol-json-read-string
              "{\"type\":\"function_call\",\"call_id\":\"c\",\"name\":\"read\",\"arguments\":\"\"}") 0)
    (cl-letf (((symbol-function 'ende-stream-text-string)
               (lambda (&rest _) (ert-fail "Materialized a streaming argument or summary"))))
      (dolist (fragment '("{\"a\":" "1}"))
        (ende-codex--update-tool-call-arguments session 0 fragment t)
        (ende-codex--emit-reasoning-summary session "s" fragment)))
    (should (equal (ende-transcript-entry-arguments
                    (gethash '(tool-call . 0) (ende-transcript-sources transcript)))
                   "{\"a\":1}"))
    (let ((call (car (ende-codex--tool-call-list session))))
      (should (equal (plist-get call :arguments) "{\"a\":1}"))
      (aset (plist-get call :arguments) 0 ?x)
      (should (equal (plist-get (car (ende-codex--tool-call-list session)) :arguments)
                     "{\"a\":1}")))
    (ende-stream-complete-reasoning-summary
     stream "s" "replaced" (apply-partially #'ende-codex--fail session))
    (ende-codex--update-tool-call-arguments session 0 "{}")
    (should (equal (plist-get (car (ende-codex--tool-call-list session)) :arguments) "{}"))
    (ende-codex--cancel session)))

(ert-deftest ende-codex-output-budget-covers-text-representations ()
  (dolist (event
           '("{\"type\":\"response.reasoning_summary_text.delta\",\"output_index\":0,\"delta\":\"abc\"}"
             "{\"type\":\"response.reasoning_summary_text.done\",\"output_index\":0,\"text\":\"abc\"}"
             "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"abc\"}]}}"
             "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"summary\":[{\"text\":\"abc\"}]}}"
             "{\"type\":\"response.completed\",\"response\":{\"output\":[{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"abc\"}]}]}}"))
    (dolist (ende-max-output-chars '(3 4 nil))
      (let* (failure events
             (session (ende-codex--make-session
                       :callbacks (list :on-error (lambda (error) (setq failure error))
                                        :on-event (lambda (event) (push event events)))))
             (stream (ende-codex--session-stream session)))
        (ende-codex--emit-delta session :content "x" 1)
        (ende-codex--handle-event session (ende-protocol-json-read-string event))
        (if (equal ende-max-output-chars 3)
            (progn
              (should (eq (ende-error-kind failure) 'resource))
              (should (= (ende-stream-session-estimated-chars stream) 1))
              (should-not (ende-codex--session-replay-items session))
              (should-not (ende-codex--session-terminal-event session))
              (should (= (hash-table-count (ende-stream-session-reasoning-summaries stream)) 0))
              (should-not (string-match-p "abc" (prin1-to-string events))))
          (should-not failure)
          (should (= (ende-stream-session-estimated-chars stream) 4)))))))

(ert-deftest ende-codex-output-budget-deduplicates-and-replaces ()
  (let* ((ende-max-output-chars 8)
         failure
         (session (ende-codex--make-session
                   :callbacks (list :on-error (lambda (error) (setq failure error)))))
         (stream (ende-codex--session-stream session)))
    (cl-labels ((send (json)
                 (ende-codex--handle-event session (ende-protocol-json-read-string json)))
                (message-item (text)
                  (send (format "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"%s\"}]}}" text))))
      (ende-codex--emit-delta session :content "abc" 0)
      (send "{\"type\":\"response.reasoning_summary_text.delta\",\"output_index\":1,\"item_id\":\"r\",\"summary_index\":0,\"delta\":\"de\"}")
      (send "{\"type\":\"response.reasoning_summary_text.done\",\"output_index\":1,\"item_id\":\"r\",\"summary_index\":0,\"text\":\"de\"}")
      (send "{\"type\":\"response.reasoning_summary_text.done\",\"output_index\":1,\"item_id\":\"r\",\"summary_index\":1,\"text\":\"fgh\"}")
      (dotimes (_ 2)
        (message-item "abc")
        (send "{\"type\":\"response.output_item.done\",\"output_index\":1,\"item\":{\"type\":\"reasoning\",\"summary\":[{\"text\":\"de\"},{\"text\":\"fgh\"}]}}"))
      (should-not failure)
      (should (= (ende-stream-session-estimated-chars stream) 8))
      (send "{\"type\":\"response.output_item.done\",\"output_index\":1,\"item\":{\"type\":\"reasoning\",\"summary\":[]}}")
      (send "{\"type\":\"response.reasoning_summary_text.done\",\"output_index\":1,\"item_id\":\"r\",\"summary_index\":1,\"text\":\"f\"}")
      (should (= (ende-stream-session-estimated-chars stream) 6))
      (message-item "abcde")
      (should (= (ende-stream-session-estimated-chars stream) 8))
      (message-item "a")
      (should (= (ende-stream-session-estimated-chars stream) 6))
      (ende-codex--reset-attempt session)
      (setq stream (ende-codex--session-stream session))
      (should (= (ende-stream-session-output-offset stream) 6))
      (message-item "ab")
      (should-not failure)
      (message-item "abc")
      (should (eq (ende-error-kind failure) 'resource))
      (should (= (ende-stream-session-estimated-chars stream) 2))
      (should (equal (ende-protocol-json-get
                      "text" (aref (ende-protocol-json-get
                                    "content" (gethash 0 (ende-codex--session-replay-items session))) 0))
                     "ab")))))

(ert-deftest ende-codex-account-isolation-and-refresh ()
  (ende-codex-auth-test--with-store
   (let* ((personal (ende-codex-auth--register 'chatgpt-plan-oauth 'personal (ende-codex-auth-test--credentials)))
          (work (ende-codex-auth--register 'chatgpt-plan-oauth 'work (ende-codex-auth-test--credentials "work")))
          (profile (ende-codex-capture-binding (ende-codex-auth-test--profile 'personal)))
          (payload (ende-codex-auth--json
                    "{\"access_token\":\"rotated-access\",\"refresh_token\":\"rotated-refresh\",\"token_type\":\"Bearer\",\"expires_in\":3600}"))
          resolved)
     (ende-codex--resolve-auth (lambda (auth) (setq resolved auth)) profile)
     (should (equal personal resolved))
     (let ((next (ende-codex--store-refresh personal "rotated-access" "rotated-refresh" 3600 nil payload)))
       (should (ende-codex-auth--same-registration-p personal next))
       (should (equal (plist-get personal :scope) (plist-get next :scope)))
       (should-error (ende-codex--store-refresh personal "stale" "stale" 3600 nil payload)
                     :type 'ende-codex-auth-conflict)
       (should-not (ende-codex--check-binding profile next))
       (should (equal work (ende-codex-auth-read 'chatgpt-plan-oauth 'work)))
       (puthash "scope" "openid offline_access" payload)
       (setq next (ende-codex--store-refresh next "limited" "limited-refresh" 3600 nil payload))
       (ende-codex--resolve-auth (lambda (auth) (setq resolved auth)) profile)
       (should (ende-error-p resolved))
       (setq next (ende-codex-auth--require-login next))
       (should (plist-get next :needs-login))
       (should-not (plist-get next :access-token))
       (should-not (plist-get next :refresh-token))
       (should (ende-codex-auth--same-registration-p personal next)))
     (should-not (string-match-p "scope=" (ende-codex--refresh-body 'chatgpt-plan-oauth personal)))
     (should (string-match-p "resource=" (ende-codex--refresh-body 'chatgpt-plan-oauth personal)))
     (should (equal (ende-codex--validated-refresh-url 'chatgpt-plan-oauth) (ende-codex--auth-property 'chatgpt-plan-oauth :token-url))))))

(ert-deftest ende-codex-stream-contract ()
  (let* ((stream (concat "data: {\"type\":\"response.output_text.delta\",\"delta\":\"answer\"}\n\n"
                         "data: {\"type\":\"response.completed\",\"response\":{\"usage\":{\"output_tokens\":7}}}\n\n"))
         (out (ende-test--run-stream-request 'codex (list stream))))
    (should-not (plist-get out :error))
    (should (equal (plist-get (plist-get out :result) :content) "answer"))
    (should-not (string-match-p "transport-test-token" (prin1-to-string (plist-get out :command))))
    (should (string-match-p "Authorization: Bearer transport-test-token" (plist-get out :config-text))))
  (let* ((definition
          (list (cons :type "function")
                (cons :function (list (cons :name "read_file")
                                      (cons :description "Read a file")
                                      (cons :parameters '((:type . "object")))))))
         (body (ende-codex--request-body
                (list '("system" . "Be brief") '("user" . "Read it")
                      (list :tool-call-id "call_1" :content "File contents"))
                (list :model "model-a" :tool-definitions (list definition))))
         (input (alist-get :input body))
         (tools (alist-get :tools body)))
    (should (eq (alist-get :store body) json-false))
    (should (eq (alist-get :stream body) t))
    (should (equal (alist-get :model body) "model-a"))
    (should (equal (alist-get :role (car input)) "developer"))
    (should (equal (alist-get :call_id (car (last input))) "call_1"))
    (should (equal (alist-get :type (car tools)) "namespace"))
    (should (equal (alist-get :name (car (alist-get :tools (car tools)))) "read_file"))
    (should-not (alist-get :max_output_tokens body))))

(ert-deftest ende-codex-endpoints-are-pinned ()
  (dolist (url (list (ende-codex--auth-property 'chatgpt-plan-oauth :authorize-url) (ende-codex--auth-property 'chatgpt-plan-oauth :token-url)
                     ende-codex--jwks-url (ende-codex--auth-property 'chatgpt-plan-oauth :models-url)
                     (ende-codex--auth-property 'chatgpt-plan-oauth :responses-url)))
    (should (equal (ende-codex-auth--endpoint url url) url)))
  (should-error (ende-codex-auth--endpoint
                 "https://auth.openai.com:8443/api/accounts/authorize"
                 (ende-codex--auth-property 'chatgpt-plan-oauth :authorize-url)))
  (should-error (ende-codex-auth--endpoint
                 (ende-codex--auth-property 'chatgpt-plan-oauth :models-url) (ende-codex--auth-property 'chatgpt-plan-oauth :responses-url)))
  (should-error (ende-codex-auth--endpoint
                 "https://attacker.test/api/accounts/authorize"
                 (ende-codex--auth-property 'chatgpt-plan-oauth :authorize-url)))
  (dolist (url '("http://auth.openai.com/api/accounts/authorize"
                 "https://auth.openai.com/api/accounts/authorize?x=1"
                 "https://auth.openai.com/api/accounts/authorize#x"
                 "https://auth.openai.com/api/accounts/token"))
    (should-error (ende-codex-auth--endpoint url (ende-codex--auth-property 'chatgpt-plan-oauth :authorize-url)))))

(ert-deftest ende-codex-requires-completion-event ()
  (let ((completed (ende-test--run-stream-request
                    'codex
                    (list "data: {\"type\":\"response.completed\",\"response\":{\"output\":[]}}\n\n")))
        (done (ende-test--run-stream-request
               'codex
               (list (concat "data: {\"type\":\"response.done\",\"response\":{"
                             "\"output\":[{\"type\":\"reasoning\",\"id\":\"r1\"}],"
                             "\"usage\":{\"output_tokens\":7}}}\n\n"))))
        (missing (ende-test--run-stream-request
                  'codex
                  (list "data: {\"type\":\"response.output_text.delta\",\"delta\":\"partial\"}\n\n"))))
    (should-not (plist-get completed :error))
    (should (plist-get completed :result))
    (should (eq (ende-error-kind (plist-get done :error)) 'protocol))
    (let* ((event (cl-find :partial-result (plist-get done :events)
                           :key (lambda (entry) (plist-get entry :type))))
           (partial (plist-get event :result)))
      (should (equal (plist-get partial :tokens) 7))
      (should (equal (ende-protocol-json-get "id" (cadr (plist-get partial :protocol-items)))
                     "r1")))
    (should (ende-error-p (plist-get missing :error)))))

(ert-deftest ende-codex-catalog-keeps-listed-metadata ()
  (let* ((models (json-parse-string
                  (json-encode
                   (list (cons 'models
                               (vector
                                (list (cons 'slug "model-a")
                                      (cons 'display_name "Model A")
                                      (cons 'visibility "list")
                                      (cons 'context_window 272000)
                                      (cons 'max_input_tokens 260000)
                                      (cons 'max_output_tokens 32000)
                                      (cons 'default_reasoning_level "high")
                                      (cons 'supported_reasoning_levels
                                            (vector (list (cons 'effort "low"))
                                                    (list (cons 'effort "high")))))
                                (list (cons 'slug "internal")
                                      (cons 'visibility "hidden"))))))))
         (entries (delq nil (mapcar #'ende-codex--catalog-entry
                                    (append (gethash "models" models) nil))))
         (catalog (ende-provider--catalog-from-models entries)))
    (should (equal (plist-get catalog :models) (list "model-a")))
    (should (equal (plist-get (car (plist-get catalog :details)) :name) "Model A"))
    (dolist (field '((:context-window . 272000)
                     (:max-input-tokens . 260000)
                     (:max-output-tokens . 32000)))
      (should (= (plist-get (car (plist-get catalog :details)) (car field)) (cdr field))))
    (should (equal (plist-get (car entries) :efforts) (list "low" "high")))
    (should (equal (plist-get (car entries) :default) "high"))))

(ert-deftest ende-codex-cache-key-follows-registration ()
  (let* ((base (list :name 'codex :service 'openai-codex :api 'openai-responses
                     :account 'personal :model-discovery-function #'ignore))
         (first (ende-provider--catalog-key
                 (plist-put (copy-sequence base) :model-discovery-key '("registration-a"))))
         (second (ende-provider--catalog-key
                  (plist-put (copy-sequence base) :model-discovery-key '("registration-b")))))
    (should first)
    (should-not (equal first second))))

(provide 'ende-codex-test)
;;; ende-codex-test.el ends here
