;;; ende-responses-ws-test-helpers.el --- Local Responses provider fixture -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende)

(defmacro ende-responses-ws-test--with-server (&rest body)
  "Run BODY with real local sockets and deterministic authentication."
  (declare (indent 0) (debug t))
  `(let ((ende-responses-ws--connections (make-hash-table :test #'equal))
         (ende-provider-discovery-enabled nil)
         (ende-debugging-enabled nil)
         (sockets nil) (wires nil) (wire-text nil) (headers nil) (clients nil)
         (token "fixture-api-key")
         (connect (symbol-function 'ende-websocket-connect)) listener)
     (setq listener
           (ende-websocket-listen
            :service t
            :admit (lambda (_socket request)
                     (push (plist-get request :headers) headers)
                     '(:accept t))
            :on-open (lambda (socket) (push socket sockets))
            :on-message (lambda (socket type text)
                          (should (eq type 'text))
                          (push text wire-text)
                          (push (cons socket (ende-protocol-json-read-string text)) wires))))
     (cl-letf (((symbol-function 'ende-responses-ws--retry-delay) (lambda (_reason _retry) 0))
               ((symbol-function 'ende-credentials-secret) (lambda (_) token))
               ((symbol-function 'ende-codex--resolve-auth)
                (lambda (callback profile)
                  (funcall callback
                           (list :auth-method (plist-get profile :auth-method)
                                 :account (plist-get profile :account)
                                 :registration-id "fixture-registration"
                                 :access-token token :client-id ende-codex-native-client-id
                                 :chatgpt-account-id "fixture-account"
                                 :scope "offline_access chatgpt.tokens.use.direct"))
                  nil))
               ((symbol-function 'ende-curl-start-request)
                (lambda (&rest _) (ert-fail "WebSocket fell back to HTTP")))
               ((symbol-function 'ende-websocket-connect)
                (lambda (url &rest options)
                  (should (string-prefix-p "wss://" url))
                  (should-not (file-remote-p default-directory))
                  (let ((socket (apply connect
                                       (format "ws://127.0.0.1:%d/responses"
                                               (ende-websocket-listener-port listener))
                                       options)))
                    (push socket clients)
                    socket))))
       (unwind-protect (progn ,@body)
         (ende-responses-ws-close-all)
         (dolist (socket clients) (ende-websocket-abort socket))
         (ende-websocket-stop-listener listener)))))

(defun ende-responses-ws-test--profile (&optional owner phase method)
  "Resolve a fixture connection for OWNER, PHASE and OAuth METHOD."
  (let* ((ende-providers nil) (ende-builtin-provider-settings nil) (ende-custom-providers nil)
         (profile (ende-provider-config-resolve
                   (if method 'openai-codex 'openai) "test-model" nil
                   (when method (list :auth-method method :account 'personal)))))
    (ende-plist-merge profile
                      (append (list :transport 'websocket :job-id owner :request-phase (or phase 'work))
                              (when method '(:codex-auth-source ende :codex-session-id "fixture-session"))))))

(defun ende-responses-ws-test--event (socket text)
  "Queue TEXT from the local server SOCKET."
  (ende-websocket-send-text socket text))

(defun ende-responses-ws-test--complete (socket &optional id output)
  "Complete SOCKET with response ID and JSON OUTPUT."
  (ende-responses-ws-test--event
   socket (format "{\"type\":\"response.created\",\"response\":{\"id\":\"%s\"}}"
                  (or id "resp-fixture")))
  (ende-responses-ws-test--event
   socket (format "{\"type\":\"response.completed\",\"response\":{\"id\":\"%s\",\"output\":%s}}"
                  (or id "resp-fixture") (or output "[]"))))

(provide 'ende-responses-ws-test-helpers)
;;; ende-responses-ws-test-helpers.el ends here
