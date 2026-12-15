;;; ende-mcp-http.el --- MCP Streamable HTTP exchanges -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; One hardened curl request per JSON-RPC message.  SSE replies settle on
;; their correlated JSON-RPC response, not on EOF or a provider [DONE] marker.

;;; Code:

(require 'cl-lib)
(require 'ende-stream)
(require 'ende-worker)

(cl-defstruct (ende-mcp-http (:constructor ende-mcp-http--create))
  lifecycle id session deleting mode text parser (bytes 0) limit
  on-session on-message on-end exit-cleanup)

(defun ende-mcp-http-cancel (request)
  "Stop REQUEST silently and release its processes, buffers and private files."
  (let ((life (ende-mcp-http-lifecycle request)))
    (unless (ende-transport-session-terminal life)
      (setf (ende-transport-session-terminal life) t)
      (remove-hook 'kill-emacs-hook (ende-mcp-http-exit-cleanup request))
      (ende-transport-session-cleanup life))))

(defun ende-mcp-http--end (request message failure)
  "Settle REQUEST exactly once with its final MESSAGE or FAILURE."
  (unless (ende-transport-session-terminal (ende-mcp-http-lifecycle request))
    (ende-mcp-http-cancel request)
    (when-let* ((callback (ende-mcp-http-on-end request))) (funcall callback request message failure))))

(defun ende-mcp-http--headers (request)
  "Select the body decoder for REQUEST from the final HTTP headers."
  (unless (ende-mcp-http-mode request)
    (let ((ende-max-response-header-bytes (min (or ende-max-response-header-bytes 65536) 65536)))
      (pcase-let ((`(,status ,type ,_ ,session)
                   (ende-curl--final-response-headers
                    (ende-transport-session-headers-file (ende-mcp-http-lifecycle request)) "Mcp-Session-Id")))
        (cond
         ((ende-mcp-http-deleting request) (setf (ende-mcp-http-mode request) 'delete))
         ((and (eql status 404) (ende-mcp-http-session request)) (ende-mcp-http--end request nil :expired))
         ((not (ende-stream-http-success-p status))
          (ende-mcp-http--end request nil (format "MCP endpoint returned HTTP %s" (or status "error"))))
         (t
          (when-let* ((set-session (ende-mcp-http-on-session request)) (id session))
            (unless (and (<= 1 (length id) 4096) (string-match-p "\\`[!-~]+\\'" id))
              (error "Invalid MCP session ID"))
            (funcall set-session id))
          (setf (ende-mcp-http-mode request)
                (cond
                 ((not (ende-mcp-http-id request)) (if (= status 202) 'ack (error "MCP notification not accepted")))
                 ((ende-curl-event-stream-p type) 'sse)
                 ((and (stringp type) (equal (downcase (string-trim (car (split-string type ";")))) "application/json")) 'json)
                 (t (error "Unexpected MCP response type"))))))))))

(defun ende-mcp-http--message (request message)
  "Route decoded MESSAGE only on the originating HTTP REQUEST."
  (unless (equal (ende-protocol-json-get "jsonrpc" message) "2.0") (error "Invalid JSON-RPC message"))
  (cond
   ((and (eq (ende-mcp-http-mode request) 'sse) (stringp (gethash "method" message)))
    (funcall (ende-mcp-http-on-message request) message))
   ((and (not (gethash "method" message)) (equal (gethash "id" message) (ende-mcp-http-id request)))
    (ende-mcp-http--end request message nil))
   (t (error "Uncorrelated MCP HTTP response"))))

(defun ende-mcp-http--input (request _process chunk)
  "Decode the next body CHUNK of REQUEST."
  (unless (ende-transport-session-terminal (ende-mcp-http-lifecycle request))
    (condition-case nil
        (progn
          (when (> (cl-incf (ende-mcp-http-bytes request) (string-bytes chunk)) (ende-mcp-http-limit request))
            (error "MCP response too large"))
          (ende-mcp-http--headers request)
          (pcase (ende-mcp-http-mode request)
            ('json (ende-stream-text-append (ende-mcp-http-text request) chunk))
            ('sse
             (let ((start 0) (end (length chunk)))
               (while (and (< start end) (not (ende-transport-session-terminal (ende-mcp-http-lifecycle request))))
                 (pcase-let ((`(,next . ,event) (ende-protocol-sse-read (ende-mcp-http-parser request) chunk start end)))
                   (setq start next)
                   (when event
                     (unless (eq (plist-get event :type) :json) (error "Invalid MCP event"))
                     (ende-mcp-http--message request (plist-get event :value)))))))
            ('ack (error "Unexpected MCP notification body"))))
      (error (ende-mcp-http--end request nil "Invalid or oversized MCP HTTP response")))))

(defun ende-mcp-http--sentinel (request process _event)
  "Finish REQUEST on PROCESS exit unless its streamed reply already settled it."
  (when (and (memq (process-status process) '(exit signal closed failed))
             (not (ende-transport-session-terminal (ende-mcp-http-lifecycle request))))
    (condition-case nil
        (if (not (zerop (process-exit-status process))) (ende-mcp-http--end request nil "MCP HTTP transport failed")
          (ende-mcp-http--headers request)
          (pcase (ende-mcp-http-mode request)
            ((or 'ack 'delete) (ende-mcp-http--end request nil nil))
            ('json (ende-mcp-http--message request (ende-protocol-json-read-string
                                                    (ende-stream-text-string (ende-mcp-http-text request)))))
            ('sse (ende-mcp-http--end request nil "MCP stream ended before its response"))))
      (error (ende-mcp-http--end request nil "Invalid MCP HTTP response")))))

(cl-defun ende-mcp-http-start (url &key body id session version timeout limit on-session on-message on-end)
  "POST BODY to URL, or DELETE a SESSION when BODY is nil.  Return the request.
ID identifies the expected JSON-RPC response, or nil for transport acceptance.
Deliver the initialize session header to ON-SESSION and SSE requests and
notifications to ON-MESSAGE.  ON-END receives (REQUEST MESSAGE FAILURE).
VERSION is the negotiated protocol.  TIMEOUT and LIMIT bound the exchange."
  (let* ((profile (list :url url :request-timeout timeout))
         (life (ende-transport-session-create nil nil))
         (request (ende-mcp-http--create :lifecycle life :id id :session session :deleting (null body)
                                         :limit limit :text (ende-stream-text-create) :parser (ende-protocol-make-sse)
                                         :on-session on-session :on-message on-message :on-end on-end)))
    (setf (ende-mcp-http-exit-cleanup request) (lambda () (ende-mcp-http-cancel request)))
    (add-hook 'kill-emacs-hook (ende-mcp-http-exit-cleanup request))
    (condition-case nil
        (let* ((ende-max-response-bytes (min limit (or ende-max-response-bytes limit)))
               (resources
                (ende-curl-start-request
                 :profile profile :name "ende-mcp-http" :buffer-name " *ende-mcp-http*" :stderr-name " *ende-mcp-http-stderr*"
                 :internal-headers (append (when session (list (concat "Mcp-Session-Id: " session)))
                                           (when version (list (concat "MCP-Protocol-Version: " version))))
                 :command (lambda (headers config)
                            (ende-curl-json-command profile headers config (if body "POST" "DELETE")
                                                    "application/json, text/event-stream" body))
                 :filter (apply-partially #'ende-mcp-http--input request)
                 :sentinel (apply-partially #'ende-mcp-http--sentinel request)))
               (process (plist-get resources :process)))
          (ende-transport-session-set-resources life resources)
          (set-process-coding-system process 'utf-8-unix 'utf-8-unix)
          (if body (ende-worker-send process body t) (process-send-eof process)))
      ((error quit) (ende-mcp-http--end request nil "Could not start MCP HTTP request")))
    request))

(provide 'ende-mcp-http)
;;; ende-mcp-http.el ends here
