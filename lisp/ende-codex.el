;;; ende-codex.el --- ChatGPT/Codex transport for ende -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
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

;; Two isolated OAuth protocols sharing the Responses transport.

;;; Code:

(require 'cl-lib)
(require 'ende-content)
(require 'json)
(require 'subr-x)
(require 'url-util)
(require 'ende-core)
(require 'ende-file)
(require 'ende-controls)
(require 'ende-curl)
(require 'ende-protocol)
(require 'ende-transport)
(require 'ende-stream)
(require 'ende-debug)
(require 'ende-request)
(require 'ende-responses-ws)
(require 'ende-provider-config)
(require 'ende-codex-auth)
(require 'ende-codex-login)

(declare-function ende-provider-validate-profile "ende-provider" (profile))

(cl-defstruct (ende-codex--refresh-waiter
               (:constructor ende-codex--make-refresh-waiter))
  "One callback waiting for a shared OAuth refresh flight."
  callback cancelled)

(cl-defstruct (ende-codex--refresh-flight
               (:constructor ende-codex--make-refresh-flight))
  "One coalesced OAuth refresh and its waiting callbacks."
  key auth waiters process response-buffer stderr-buffer stderr-process
  headers-file
  received-bytes finished timer verification (attempts 0))

(defvar ende-codex--refresh-flights (make-hash-table :test #'equal)
  "In-flight refreshes keyed by method, account, and registration.")

(defvar ende-codex--model-probe-processes nil
  "In-flight ChatGPT/Codex model discovery processes.")

(defvar ende-codex--usage-probe-processes nil
  "In-flight Codex OAuth quota discovery processes.")

(cl-defstruct (ende-codex--session
               (:constructor ende-codex--allocate-session))
  profile stream tool-calls terminal-event debug-record
  ;; Access these through `ende-codex--output-slot' on live sessions.
  replay-items ws-request)

(defmacro ende-codex--output-slot (session slot)
  "Access SLOT (`replay-items' or `ws-request') in a live SESSION."
  ;; Original filters and cancellers can retain SESSION across `ende-reload'.
  ;; Older requests have an always-t flag where a new one has its replay table.
  (let ((index (cl-struct-slot-offset 'ende-codex--session slot)))
    (macroexp-let2 nil s session
      `(aref ,s (if (eq (ende-codex--session-replay-items ,s) t)
                    ,(1+ index) ,index)))))

(defun ende-codex--audio-callbacks (callbacks)
  "Keep one correction for CALLBACKS scoped to the current logical request."
  (let (messages rows offset corrected)
    (cl-list*
     :http-identity nil
     :on-tool-audio
     (lambda (original positions prefix)
       ;; Refinalization can change the wire prefix, not the original input.
       (unless corrected
         (setq messages (or original messages) rows positions offset prefix)))
     :correct-tool-audio
     (lambda (index)
       (when-let* ((input messages)
                   (id (alist-get (+ index offset) rows))
                   (result (ende-content-rejected-audio input id)))
         (let* ((reason "Recording not delivered: the provider rejected its size. Use a shorter recording or a smaller MP3.")
                (replacement (ende-content-audio-error result reason)))
           (setq corrected t messages nil)
           (when-let* ((remember (plist-get callbacks :on-audio-rejected)))
             (funcall remember result replacement))
           (cl-substitute replacement result input :test #'eq :count 1))))
     callbacks)))

(defun ende-codex--make-session (&rest arguments)
  "Create a Codex protocol session from ARGUMENTS.
The :callbacks argument initializes the composed transport lifecycle."
  (let* ((callbacks (plist-get arguments :callbacks))
         (session
          (apply #'ende-codex--allocate-session
                 (cl-loop for (key value) on arguments by #'cddr
                          unless (eq key :callbacks)
                          append (list key value)))))
    (when (eq (plist-get (ende-codex--session-profile session) :transport) 'websocket)
      (setf (ende-codex--session-profile session)
            (ende-provider-config-copy (ende-codex--session-profile session))))
    (let ((lifecycle
           (ende-transport-session-create
            (ende-codex--audio-callbacks callbacks) (apply-partially #'ende-codex--fail session)
            (ende-codex--session-profile session))))
      (setf (ende-codex--session-stream session)
            (ende-stream-create lifecycle (ende-protocol-make-sse)))
      session)))

(defun ende-codex--lifecycle (session)
  "Return the composed transport lifecycle for SESSION."
  (ende-stream-lifecycle (ende-codex--session-stream session)))

(defun ende-codex--terminal-p (session)
  "Return non-nil when SESSION's transport has settled."
  (ende-stream-terminal-p (ende-codex--session-stream session)))

;;;; Credential handling

(defun ende-codex--session-id-for-identity (identity &optional account)
  "Return an opaque session ID for stable IDENTITY, isolated by ACCOUNT."
  (secure-hash 'sha256 (prin1-to-string (list "ende-codex-session" account identity))))

(defun ende-codex--new-session-id (&optional account)
  "Return a fresh job-scoped session ID for ACCOUNT."
  (ende-codex--session-id-for-identity
   (format "job:%s:%s:%s" (emacs-pid) (float-time)
           (random most-positive-fixnum)) account))

(defun ende-codex--ensure-session-id (profile)
  "Return detached PROFILE with one account-bound session ID.
Retain an existing ID unless its recorded account has changed."
  (let* ((profile (ende-provider-config-copy profile))
         (account (plist-get profile :account)))
    (when (or (not (plist-get profile :codex-session-id))
              (and (plist-member profile :codex-session-account)
                   (not (eq account (plist-get profile :codex-session-account)))))
      (setq profile
            (plist-put profile :codex-session-id
                       (ende-codex--new-session-id account))))
    (plist-put profile :codex-session-account account)))

(defun ende-codex--validated-generation-url (profile)
  "Require PROFILE's endpoint to match its selected OAuth method."
  (let ((expected (ende-codex--auth-property (plist-get profile :auth-method) :responses-url)))
    (unless (equal (plist-get profile :url) expected)
      (error "Codex endpoint does not match selected OAuth method"))
    (ende-codex-auth--endpoint expected expected)))

(defun ende-codex--catalog-url (profile)
  "Return PROFILE's fixed model endpoint, rejecting mismatches."
  (let ((expected (ende-codex--auth-property (plist-get profile :auth-method) :models-url)))
    (unless (equal (plist-get profile :models-url) expected)
      (error "Codex catalog does not match selected OAuth method"))
    (ende-codex-auth--endpoint expected expected)))

(defun ende-codex--catalog-request-url (profile)
  "Build the trusted discovery URL for PROFILE with method-owned parameters."
  (let* ((method (plist-get profile :auth-method))
         (base (ende-codex--catalog-url profile))
         (parameters (ende-codex--auth-property method :models-query)))
    (if (not parameters)
        base
      (concat base "?"
              (ende-codex-auth--form
               (mapcar (lambda (key)
                         (cons key
                               (if (equal key "client_version")
                                   ende-client-version
                                 (error "Unsupported catalog query parameter"))))
                       parameters))))))

(defun ende-codex--usage-url (profile)
  "Return PROFILE's fixed OAuth usage endpoint, refusing other auth methods."
  (unless (eq (plist-get profile :auth-method) 'codex-oauth)
    (error "Codex quota is available only for codex-oauth"))
  (let ((url (ende-codex--auth-property 'codex-oauth :usage-url)))
    (ende-codex-auth--endpoint url url)))

(defun ende-codex--validated-refresh-url (method)
  "Return METHOD's fixed official OAuth token endpoint."
  (let ((url (ende-codex--auth-property method :token-url)))
    (ende-codex-auth--endpoint url url)))

(defun ende-codex--access-token (auth)
  "Return the access token from private AUTH, never from a request profile."
  (plist-get auth :access-token))

(defun ende-codex--auth-fresh-p (auth)
  "Return non-nil when AUTH can authenticate a request without refresh."
  (let ((expires (plist-get auth :expires-at))
        (earliest (plist-get auth :earliest-refresh-at))
        (now (floor (float-time))))
    (and (not (plist-get auth :needs-login))
         (ende-codex-auth--text-p (ende-codex--access-token auth))
         (integerp expires)
         (> expires now)
         (or (> expires (+ now 30))
             (and earliest (> earliest now))))))

(defun ende-codex--account-profile (profile)
  "Return a detached PROFILE bound exclusively to Ende-owned account storage."
  (ende-codex-auth--alias (plist-get profile :account))
  (plist-put (ende-provider-config-copy profile) :codex-auth-source 'ende))

(defun ende-codex--account-binding-state (auth)
  "Return private registration continuity for AUTH, without tokens."
  (list 'ende (expand-file-name ende-codex-auth--directory)
        (plist-get auth :auth-method) (plist-get auth :account) (plist-get auth :host-id)
        (plist-get auth :registration-id) (plist-get auth :client-id)
        (plist-get auth :subject) (plist-get auth :chatgpt-account-id)))

(defun ende-codex--profile-auth (profile)
  "Read the Ende-owned registration selected by PROFILE."
  (unless (eq (plist-get profile :codex-auth-source) 'ende)
    (error "Codex requires Ende-owned account storage"))
  (or (ende-codex-auth-lookup (plist-get profile :auth-method) (plist-get profile :account))
      (user-error "Codex account is not connected; use the connection selector")))

(defun ende-codex-capture-binding (profile)
  "Bind queued PROFILE to its account registration without copying tokens.
An inherited binding, including an unusable one, survives delegation."
  (if (plist-member profile :codex-binding) profile
    (let ((id (make-symbol "ende-codex-binding"))
          state)
      (condition-case nil
          (setq state (ende-codex--account-binding-state
                       (ende-codex--profile-auth profile)))
        (error nil))
      (puthash id state ende-credentials--bindings)
      (plist-put profile :codex-binding id))))

(defun ende-codex--check-binding (profile auth)
  "Require captured PROFILE continuity before using AUTH."
  (when (plist-member profile :codex-binding)
    (let ((captured (gethash (plist-get profile :codex-binding)
                             ende-credentials--bindings))
          (current (and (eq (plist-get profile :codex-auth-source) 'ende)
                        (eq (plist-get profile :account) (plist-get auth :account))
                        (eq (plist-get profile :auth-method) (plist-get auth :auth-method))
                        (ende-codex--account-binding-state auth))))
      (unless (and captured current (equal captured current))
        (error "Queued Codex credentials changed or cannot be verified; submit a new request")))))

(defun ende-codex--refresh-body (method auth)
  "Return METHOD's refresh form for private AUTH."
  (unless (eq method (plist-get auth :auth-method)) (error "OAuth method mismatch"))
  (ende-codex-auth--validate-method method auth)
  (when (equal (plist-get auth :client-id) "dynamic_agent_client")
    (error "An issued Codex client ID is required"))
  (ende-codex-auth--form
   (append `(("grant_type" . "refresh_token") ("client_id" . ,(plist-get auth :client-id))
             ("refresh_token" . ,(plist-get auth :refresh-token)))
           (when-let* ((resource (ende-codex--auth-property method :resource)))
             (list (cons "resource" resource))))))

(defun ende-codex--refresh-command (url headers-file)
  "Build the curl command for an OAuth refresh request to URL."
  (append
   (ende-curl-base-command url)
   (ende-curl-response-options headers-file)
   (list "--request" "POST"
         "--header" "Content-Type: application/x-www-form-urlencoded"
         "--header" "Accept: application/json"
         "--data-binary" "@-")
   (ende-curl-timeout-options ende-request-timeout
                              ende-max-oauth-refresh-bytes)
   (list "--url" url)))

(defun ende-codex--refresh-finish (flight result &optional cancelled)
  "Finish FLIGHT and notify its remaining waiters with RESULT."
  (unless (ende-codex--refresh-flight-finished flight)
    (setf (ende-codex--refresh-flight-finished flight) t)
    (when (eq (gethash (ende-codex--refresh-flight-key flight)
                       ende-codex--refresh-flights)
              flight)
      (remhash (ende-codex--refresh-flight-key flight)
               ende-codex--refresh-flights))
    (let ((process (ende-codex--refresh-flight-process flight))
          (waiters (ende-codex--refresh-flight-waiters flight)))
      (setf (ende-codex--refresh-flight-waiters flight) nil)
      (let ((timer (ende-codex--refresh-flight-timer flight))
            (verification (ende-codex--refresh-flight-verification flight)))
        (setf (ende-codex--refresh-flight-process flight) nil
              (ende-codex--refresh-flight-timer flight) nil
              (ende-codex--refresh-flight-verification flight) nil)
        (ende-ignore-errors #'cancel-timer timer)
        (when (and (processp process) (process-live-p process))
          (ende-ignore-errors #'delete-process process))
        (ende-ignore-errors
         #'ende-curl-cleanup-resources
         (list (ende-codex--refresh-flight-response-buffer flight)
               (ende-codex--refresh-flight-stderr-buffer flight))
         (list (ende-codex--refresh-flight-headers-file flight))
         (list (ende-codex--refresh-flight-stderr-process flight)))
        (ende-ignore-errors #'funcall verification))
      (unless cancelled
        (dolist (waiter waiters)
          (unless (ende-codex--refresh-waiter-cancelled waiter)
            (condition-case nil
                (funcall (ende-codex--refresh-waiter-callback waiter)
                         result)
              ((error quit) nil))))))))

(defun ende-codex--refresh-cancel-waiter (flight waiter)
  "Cancel WAITER from FLIGHT without disturbing other waiters."
  (unless (ende-codex--refresh-waiter-cancelled waiter)
    (setf (ende-codex--refresh-waiter-cancelled waiter) t)
    (when (and (not (ende-codex--refresh-flight-finished flight))
               (eq (gethash (ende-codex--refresh-flight-key flight)
                            ende-codex--refresh-flights)
                   flight))
      (setf (ende-codex--refresh-flight-waiters flight)
            (delq waiter (ende-codex--refresh-flight-waiters flight)))
      (when (null (ende-codex--refresh-flight-waiters flight))
        (ende-codex--refresh-finish flight nil t)))))

(defun ende-codex--refresh-filter (flight _process chunk)
  "Consume refresh response CHUNK for FLIGHT within its byte budget."
  (unless (ende-codex--refresh-flight-finished flight)
    (let* ((received (ende-codex--refresh-flight-received-bytes flight))
           (total (+ received (string-bytes chunk))))
      (setf (ende-codex--refresh-flight-received-bytes flight) total)
      (if (and ende-max-oauth-refresh-bytes
               (> total ende-max-oauth-refresh-bytes))
          (ende-codex--refresh-finish
           flight
           (ende-error-create
            :kind 'resource
            :message
            "OAuth refresh response exceeds ende-max-oauth-refresh-bytes"))
        (let ((buffer (ende-codex--refresh-flight-response-buffer flight)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (goto-char (point-max))
              (insert chunk))))))))

(defun ende-codex--store-refresh (auth access refresh expires-in id-token &optional payload)
  "Rotate AUTH atomically using verified ID-TOKEN and its registration identity.
PAYLOAD supplies optional updated scopes and earliest refresh time."
  (let ((credentials (ende-codex-auth--credentials auth)))
    (dolist (key '(:needs-login :earliest-refresh-at)) (cl-remf credentials key))
    (setq credentials (ende-plist-merge
                       credentials (list :access-token access :refresh-token (or refresh (plist-get auth :refresh-token))
                                         :expires-at (+ (floor (float-time)) expires-in)
                                         :id-token (or id-token (plist-get auth :id-token)))))
    (when (ende-protocol-json-has-key-p "scope" payload)
      (setq credentials (plist-put credentials :scope (gethash "scope" payload))))
    (when (and payload (gethash "earliest_refresh_at" payload))
      (setq credentials (plist-put credentials :earliest-refresh-at (gethash "earliest_refresh_at" payload))))
    (ende-codex-auth--rotate auth credentials)))

(defun ende-codex--refresh-refusal ()
  "Return the error for refreshed credentials that could not be verified."
  (ende-error-create
   :kind 'auth
   :message "Codex refresh could not be verified; connect through the connection selector"))

(defun ende-codex--refresh-rotate (flight payload id-token)
  "Rotate FLIGHT's credentials from PAYLOAD carrying verified ID-TOKEN."
  (let ((auth (ende-codex--refresh-flight-auth flight)))
    (condition-case nil
        (ende-codex--refresh-finish
         flight
         (ende-codex--store-refresh
          auth (gethash "access_token" payload) (gethash "refresh_token" payload)
          (gethash "expires_in" payload) id-token payload))
      (ende-codex-auth-conflict
       (ende-codex--refresh-finish
        flight (or (ende-codex--refresh-newer auth)
                   (ende-codex--refresh-refusal))))
      ((error quit)
       (ende-codex--refresh-finish flight (ende-codex--refresh-refusal))))))

(defun ende-codex--refresh-verified (flight payload id-token _claims failure)
  "Finish FLIGHT after verifying ID-TOKEN from PAYLOAD, or refuse FAILURE."
  (unless (ende-codex--refresh-flight-finished flight)
    (if failure
        (ende-codex--refresh-finish
         flight (or (ende-codex--refresh-newer (ende-codex--refresh-flight-auth flight))
                    (ende-codex--refresh-refusal)))
      (ende-codex--refresh-rotate flight payload id-token))))

(defun ende-codex--refresh-latest (auth)
  "Return the stored record only while it retains AUTH's registration."
  (let ((current (ende-codex-auth-read
                  (plist-get auth :auth-method) (plist-get auth :account))))
    (and (ende-codex-auth--same-registration-p auth current) current)))

(defun ende-codex--refresh-newer (auth)
  "Return a changed record for AUTH's registration, if one is stored."
  (condition-case nil
      (let ((current (ende-codex--refresh-latest auth)))
        (and current
             (not (equal (plist-get auth :revision) (plist-get current :revision)))
             current))
    ((error quit) nil)))

(defun ende-codex--refresh-fresh-winner (auth)
  "Return a fresh concurrent winner for AUTH's retained registration."
  (condition-case nil
      (let ((current (ende-codex--refresh-latest auth)))
        (and current (ende-codex--auth-fresh-p current) current))
    ((error quit) nil)))

(defun ende-codex--refresh-response (flight status payload)
  "Apply token PAYLOAD with HTTP STATUS to FLIGHT."
  (let* ((auth (ende-codex--refresh-flight-auth flight))
         (code (gethash "error" payload))
         (terminal (member code '("invalid_grant" "invalid_refresh_token" "token_expired"
                                  "refresh_token_expired" "refresh_token_invalidated" "refresh_token_reused"))))
    (if (equal status 200)
        (progn
          (ende-codex-auth--token-payload (plist-get auth :auth-method) payload t)
          (let ((id-token (gethash "id_token" payload)))
            (if id-token
                (setf (ende-codex--refresh-flight-verification flight)
                      (ende-codex-auth--verify-refresh
                       id-token auth
                       (apply-partially #'ende-codex--refresh-verified
                                        flight payload id-token)))
              (ende-codex--refresh-rotate flight payload nil))))
      (let ((winner (ende-codex--refresh-fresh-winner auth)))
        (cond
         (winner (ende-codex--refresh-finish flight winner))
         (terminal (ende-codex--refresh-rejected flight status code))
         (t (ende-codex--refresh-finish
             flight (ende-error-create
                     :kind 'transport
                     :message "OpenAI refresh was rejected; credentials retained"
                     :details (list :status status
                                    :code (and (stringp code) (<= (length code) 100)
                                               (string-match-p "\\`[a-z_]+\\'" code) code))))))))))

(defun ende-codex--refresh-sentinel (flight process _event)
  "Handle terminal PROCESS for refresh FLIGHT without leaking token responses."
  (when (and (not (ende-codex--refresh-flight-finished flight))
             (memq (process-status process) '(exit signal closed)))
    (let ((debug-on-error nil) (debug-on-quit nil) (debug-on-signal nil)
          (auth (ende-codex--refresh-flight-auth flight)))
      (condition-case failure
          (if (/= (process-exit-status process) 0)
              (ende-codex--refresh-finish
               flight (or (process-get process :ende-idle-error)
                          (ende-error-create :kind 'transport :message "OpenAI token refresh failed; credentials retained")))
            (ende-codex--refresh-response
             flight (car (ende-curl-response-headers (ende-codex--refresh-flight-headers-file flight)))
             (with-current-buffer (ende-codex--refresh-flight-response-buffer flight)
               (ende-codex-auth--json (buffer-string)))))
        ((error quit)
         (ende-codex--refresh-finish
          flight (or (and (eq (car failure) 'ende-codex-auth-conflict)
                          (ende-codex--refresh-newer auth))
                     (ende-codex--refresh-refusal))))))))

(defun ende-codex--start-refresh-flight (flight)
  "Start the process belonging to refresh FLIGHT."
  (let ((debug-on-error nil) (debug-on-quit nil) (debug-on-signal nil)
        (response-buffer nil)
        (stderr-buffer nil)
        (stderr-process nil)
        (headers-file nil)
        (process nil))
    (condition-case nil
        (let ((default-directory (ende-curl-local-directory)))
          (ende-validate-resource-options)
          (setq response-buffer (generate-new-buffer " *ende-openai-refresh*"))
          (setf (ende-codex--refresh-flight-response-buffer flight)
                response-buffer)
          (setq stderr-buffer
                (generate-new-buffer " *ende-openai-refresh-stderr*"))
          (setf (ende-codex--refresh-flight-stderr-buffer flight) stderr-buffer)
          (setq headers-file (ende-file-ram-temp "ende-openai-headers-"))
          (setf (ende-codex--refresh-flight-headers-file flight) headers-file)
          (set-file-modes headers-file #o600)
          (setq stderr-process
                (make-pipe-process
                 :name (generate-new-buffer-name
                        "ende-openai-refresh-stderr")
                 :filter (apply-partially #'ende-curl-stderr-filter
                                          stderr-buffer)
                 :noquery t))
          (setf (ende-codex--refresh-flight-stderr-process flight)
                stderr-process)
          (let ((url (ende-codex--validated-refresh-url
                      (plist-get (ende-codex--refresh-flight-auth flight) :auth-method))))
            (setq process
                  (make-process
                   :name "ende-openai-refresh"
                   :buffer response-buffer
                   :stderr stderr-process
                   :connection-type 'pipe
                   :noquery t
                   :command (ende-codex--refresh-command url headers-file)
                   :filter (apply-partially
                            #'ende-codex--refresh-filter flight)
                   :sentinel (apply-partially
                              #'ende-codex--refresh-sentinel flight)))
            (setf (ende-codex--refresh-flight-process flight) process)
            (ende-curl-watch-idle process)
            (process-send-string
             process
             (let ((auth (ende-codex--refresh-flight-auth flight)))
               (ende-codex--refresh-body (plist-get auth :auth-method) auth)))
            (process-send-eof process)))
      ((error quit)
       (ende-codex--refresh-finish
        flight
        (ende-error-create
         :kind 'auth
         :message "Codex credential refresh could not be started"))))))

(defun ende-codex--refresh-key (auth)
  "Return AUTH's in-process flight key."
  (list (plist-get auth :auth-method) (plist-get auth :account)
        (plist-get auth :registration-id)))

(defun ende-codex--refresh-rejected (flight status code)
  "Recheck a rejected refresh before invalidating FLIGHT's credentials."
  (unless (ende-codex--refresh-flight-finished flight)
    (let* ((auth (ende-codex--refresh-flight-auth flight))
           (current (condition-case nil (ende-codex--refresh-latest auth)
                      ((error quit) nil))))
      (cond
       ((and current
             (not (equal (plist-get auth :revision) (plist-get current :revision))))
        (ende-codex--refresh-finish flight current))
       ((< (ende-codex--refresh-flight-attempts flight) 2)
        (cl-incf (ende-codex--refresh-flight-attempts flight))
        (setf (ende-codex--refresh-flight-timer flight)
              (run-at-time 0.2 nil #'ende-codex--refresh-rejected flight status code)))
       ((null current)
        (ende-codex--refresh-finish flight (ende-codex--refresh-refusal)))
       (t
        (condition-case nil
            (progn
              (ende-codex-auth--require-login auth)
              (ende-codex--refresh-finish
               flight (ende-error-create
                       :kind 'auth
                       :message "Codex requires sign-in; connect through the connection selector"
                       :details (list :status status
                                      :code (and (stringp code) (<= (length code) 100)
                                                 (string-match-p "\\`[a-z_]+\\'" code) code)))))
          (ende-codex-auth-conflict
           (ende-codex--refresh-finish
            flight (or (ende-codex--refresh-newer auth)
                       (ende-codex--refresh-refusal))))
          ((error quit)
           (ende-codex--refresh-finish flight (ende-codex--refresh-refusal)))))))))

(defun ende-codex--refresh-flight-begin (flight)
  "Re-read credentials before starting FLIGHT's single HTTP request."
  (unless (ende-codex--refresh-flight-finished flight)
    (condition-case nil
        (let* ((auth (ende-codex--refresh-flight-auth flight))
               (current (ende-codex--refresh-latest auth)))
          (unless current (signal 'ende-codex-auth-conflict nil))
          (cond
           ((ende-codex--auth-fresh-p current)
            (ende-codex--refresh-finish flight current))
           ((plist-get current :needs-login)
            (ende-codex--refresh-finish flight (ende-codex--refresh-refusal)))
           (t
            (setf (ende-codex--refresh-flight-auth flight) current)
            (ende-codex--start-refresh-flight flight))))
      ((error quit)
       (ende-codex--refresh-finish flight (ende-codex--refresh-refusal))))))

(defun ende-codex--refresh-auth (auth callback)
  "Coalesce a refresh for AUTH and register CALLBACK as a waiter.
Return a cancellation function that only removes this callback."
  (let* ((default-directory (ende-curl-local-directory))
         (key (ende-codex--refresh-key auth))
         (flight (gethash key ende-codex--refresh-flights))
         (new-flight (null flight))
         (waiter (ende-codex--make-refresh-waiter :callback callback)))
    (when new-flight
      (setq flight
            (ende-codex--make-refresh-flight
             :key key :auth auth :waiters nil :received-bytes 0))
      (puthash key flight ende-codex--refresh-flights))
    (setf (ende-codex--refresh-flight-waiters flight)
          (cons waiter (ende-codex--refresh-flight-waiters flight)))
    (when new-flight
      (ende-codex--refresh-flight-begin flight))
    (apply-partially #'ende-codex--refresh-cancel-waiter flight waiter)))

(defun ende-codex--scopes (auth)
  "Return AUTH's granted scope tokens."
  (let ((scope (plist-get auth :scope)))
    (and scope (ende-codex-auth--scopes scope))))

(defun ende-codex--require-permission (method auth)
  "Require METHOD's renewable inference permission and exact AUTH binding."
  (unless (eq method (plist-get auth :auth-method)) (error "OAuth method mismatch"))
  (ende-codex-auth--validate-method method auth)
  (when (plist-get auth :needs-login)
    (user-error "Codex account requires sign-in through the connection selector"))
  (let ((scopes (ende-codex--scopes auth)))
    (unless (member "offline_access" scopes)
      (user-error "Renewable OAuth access was not authorized"))
    (when (ende-codex--auth-property method :resource)
      (unless (member "chatgpt.tokens.use.direct" scopes)
        (user-error "ChatGPT-plan inference was not authorized")))))

(defun ende-codex--resolved-account (profile callback auth)
  "Check retained PROFILE again before delivering private AUTH to CALLBACK."
  (unless (ende-error-p auth)
    (setq auth (condition-case nil
                   (let ((current (ende-codex--profile-auth profile)))
                     (unless (ende-codex-auth--same-registration-p auth current)
                       (error "Codex registration changed"))
                     (ende-codex--check-binding profile current)
                     (ende-codex--require-permission (plist-get profile :auth-method) current)
                     current)
                 ((error quit)
                  (ende-error-create :kind 'auth :message "Queued Codex registration changed or cannot be verified")))))
  (funcall callback auth))

(defun ende-codex--resolve-auth (callback profile)
  "Resolve PROFILE's exact Ende account and deliver private AUTH to CALLBACK."
  (let ((debug-on-error nil) (debug-on-quit nil) (debug-on-signal nil))
    (condition-case failure
        (let* ((profile (ende-codex-capture-binding profile))
               (auth (ende-codex--profile-auth profile))
               (deliver (apply-partially #'ende-codex--resolved-account profile callback)))
          (ende-codex--check-binding profile auth)
          (ende-codex--require-permission (plist-get profile :auth-method) auth)
          (if (ende-codex--auth-fresh-p auth)
              (progn (funcall deliver auth) nil)
            (ende-codex--refresh-auth auth deliver)))
      ((error quit)
       (funcall callback
                (ende-error-create
                 :kind 'auth
                 :message (if (eq (car failure) 'user-error)
                              (error-message-string failure)
                            "Codex account is unavailable or changed; connect through the connection selector")))
       nil))))

;;;; Model discovery

(defun ende-codex--probe-command (url headers-file config-file)
  "Build the curl GET command for a model catalog or quota probe at URL."
  (append
   (ende-curl-base-command url)
   (ende-curl-response-options headers-file)
   (list "--request" "GET" "--header" "Accept: application/json")
   (when config-file (list "--config" config-file))
   (ende-curl-timeout-options ende-request-timeout
                              ende-provider-max-discovery-bytes)
   (list "--url" url)))

(defun ende-codex--catalog-efforts (entry)
  "Return advertised reasoning EFFORTS and DEFAULT from catalog ENTRY."
  (let ((levels (ende-protocol-json-get "supported_reasoning_levels" entry))
        (seen nil) (efforts nil))
    (dolist (level (cond ((vectorp levels) (append levels nil))
                         ((listp levels) levels)))
      (let ((effort (ende-protocol-json-get "effort" level)))
        (when (and (stringp effort) (not (string-empty-p effort))
                   (not (member effort seen)))
          (push effort seen)
          (push effort efforts))))
    (setq efforts (nreverse efforts))
    (let ((default (ende-protocol-json-get "default_reasoning_level" entry)))
      (list :efforts efforts
            :default (and (stringp default) (member default efforts) default)))))

(defun ende-codex--catalog-entry (entry)
  "Return normalized listed model metadata from catalog ENTRY, or nil."
  (when (and (hash-table-p entry)
             (equal (ende-protocol-json-get "visibility" entry) "list"))
    (let ((slug (ende-protocol-json-get "slug" entry))
          (name (ende-protocol-json-get "display_name" entry)))
      (when (and (stringp slug) (not (string-empty-p slug)))
        (let ((options (ende-codex--catalog-efforts entry)))
          (append
           (list :id slug
                 :name (and (stringp name) (not (string-empty-p name)) name)
                 :efforts (plist-get options :efforts)
                 :default (plist-get options :default))
           (ende-protocol-model-limits entry)))))))

(defun ende-codex--parse-catalog (text method)
  "Decode a recognized model catalog schema for METHOD from TEXT."
  (let* ((payload (ende-protocol-json-read-string text))
         (public (eq (ende-codex--auth-property method :catalog-schema) 'public))
         (data (ende-protocol-json-get "data" payload))
         (models (ende-protocol-json-get "models" payload)))
    (cond
     ((and public (vectorp data))
      (unless (cl-every (lambda (entry)
                          (and (hash-table-p entry)
                               (ende-codex-auth--text-p (gethash "id" entry)))) data)
        (error "Public model catalog data is missing valid model IDs"))
      (mapcar (lambda (entry)
                (append (list :id (gethash "id" entry))
                        (ende-protocol-model-limits entry)))
              (append data nil)))
     ;; Some ChatGPT-plan catalog responses use the documented slug/visibility
     ;; shape even when reached through the public models URL. Accept it only
     ;; when every entry has that recognized shape; do not guess field names.
     ((and (vectorp models)
           (cl-every (lambda (entry)
                       (and (hash-table-p entry)
                            (ende-codex-auth--text-p (gethash "slug" entry))
                            (stringp (gethash "visibility" entry)))) models))
      (delq nil (mapcar #'ende-codex--catalog-entry (append models nil))))
     (t
      (error (if public
                 "Unrecognized public model catalog schema (expected data IDs or models slugs)"
               "Unrecognized native model catalog schema"))))))

(defun ende-codex--usage-window (entry)
  "Normalize one quota WINDOW JSON object, or return nil."
  (when (hash-table-p entry)
    (let ((used (ende-protocol-json-get "used_percent" entry))
          (reset (ende-protocol-json-get "reset_at" entry))
          (duration (ende-protocol-json-get "limit_window_seconds" entry)))
      (when (numberp used)
        (list :used-percent (max 0 (min 100 used))
              :reset-at (and (numberp reset) reset)
              :window-seconds (and (numberp duration) (> duration 0) duration))))))

(defun ende-codex--parse-usage (text)
  "Parse TEXT into primary and secondary quota windows."
  (let* ((payload (ende-protocol-json-read-string text))
         (rate (ende-protocol-json-get "rate_limit" payload))
         (primary (and (hash-table-p rate)
                       (ende-codex--usage-window
                        (ende-protocol-json-get "primary_window" rate))))
         (secondary (and (hash-table-p rate)
                         (ende-codex--usage-window
                          (ende-protocol-json-get "secondary_window" rate)))))
    (unless (or primary secondary)
      (error "Usage response has no quota windows"))
    (list :primary primary :secondary secondary)))

(defun ende-codex--usage-duration (seconds)
  "Format SECONDS as a compact duration."
  (let* ((seconds (max 0 (floor seconds)))
         (days (/ seconds 86400))
         (hours (/ (% seconds 86400) 3600))
         (minutes (/ (% seconds 3600) 60)))
    (cond ((> days 0) (format "%dd %dh" days hours))
          ((> hours 0) (format "%dh%s" hours
                              (if (> minutes 0) (format " %dm" minutes) "")))
          ((> minutes 0) (format "%dm" minutes))
          (t "now"))))

(defun ende-codex-usage-string (quota &optional now)
  "Format normalized Codex OAuth QUOTA for the selector."
  (let ((now (or now (float-time))) segments reset-at)
    (dolist (key '(:primary :secondary))
      (let ((window (plist-get quota key)))
        (when window
          (let ((seconds (if (and (eq key :primary)
                                  (numberp (plist-get window :reset-at)))
                             (- (plist-get window :reset-at) now)
                           (plist-get window :window-seconds))))
            (push (format "%s: %d%% left"
                          (cond ((and (numberp seconds) (>= seconds (* 7 86400))) "weekly")
                                ((numberp seconds) (ende-codex--usage-duration seconds))
                                (t "quota"))
                          (round (- 100 (plist-get window :used-percent))))
                  segments))
          (when (numberp (plist-get window :reset-at))
            (setq reset-at (if reset-at
                               (min reset-at (plist-get window :reset-at))
                             (plist-get window :reset-at)))))))
    (setq segments (nreverse segments))
    (when reset-at
      (setq segments
            (append segments
                    (list (format "reset in %s"
                                  (ende-codex--usage-duration (- reset-at now)))))))
    (mapconcat #'identity segments " · ")))

(defun ende-codex--probe-catalog
    (profile callback &optional request-url parser request-name process-slot usage-p)
  "Probe PROFILE and call CALLBACK with parsed account-bound JSON.
CALLBACK receives (VALUE ERROR).  Return a cancellation function.  Optional
REQUEST-URL, PARSER, REQUEST-NAME, PROCESS-SLOT and USAGE-P customize
the request while preserving the shared Codex OAuth lifecycle."
  (let ((response-buffer nil)
        (stderr-buffer nil)
        (stderr-process nil)
        (headers-file nil)
        (config-file nil)
        (process nil)
        (auth-cancel nil)
        (received-bytes 0)
        (finished nil))
    (cl-labels
        ((finish (value &optional error cancelled)
           (unless finished
             (setq finished t)
             (if process-slot
                 (set process-slot (delq process (symbol-value process-slot)))
               (setq ende-codex--model-probe-processes
                     (delq process ende-codex--model-probe-processes)))
             (when (and process (process-live-p process))
               (delete-process process))
             (ende-curl-cleanup-resources
              (list response-buffer stderr-buffer)
              (list headers-file config-file)
              (list stderr-process))
             (unless cancelled
               (funcall callback value error))))
         (start (auth)
           (let* ((default-directory (ende-curl-local-directory))
                  (url (or request-url (ende-codex--catalog-request-url profile)))
                  (request
                   (ende-curl-start-request
                    :profile (list :url (if usage-p url (ende-codex--catalog-url profile)))
                    :name (or request-name "ende-codex-model-probe")
                    :internal-headers
                    (if usage-p
                        (ende-codex--usage-headers profile auth)
                      (ende-codex--inference-headers
                       (plist-get profile :auth-method) auth profile))
                    :command (apply-partially #'ende-codex--probe-command url)
                    :filter
                    (lambda (_probe-process chunk)
                      (unless finished
                        (cl-incf received-bytes (string-bytes chunk))
                        (if (and ende-provider-max-discovery-bytes
                                 (> received-bytes
                                    ende-provider-max-discovery-bytes))
                            (finish
                             nil
                             (ende-error-create
                              :kind 'resource
                              :message
                              "Codex model response exceeds ende-provider-max-discovery-bytes"))
                          (with-current-buffer response-buffer
                            (goto-char (point-max))
                            (insert chunk)))))
                    :sentinel
                    (lambda (probe-process event)
                      (when (memq (process-status probe-process)
                                  '(exit signal closed))
                        (if (/= (process-exit-status probe-process) 0)
                            (finish
                             nil
                             (or (process-get probe-process :ende-idle-error)
                                 (ende-error-create
                                  :kind 'transport
                                  :message
                                  (format "Codex model discovery failed: %s"
                                          (string-trim event)))))
                          (condition-case parse-error
                              (let* ((status
                                      (car (ende-curl-response-headers
                                            headers-file)))
                                     (text
                                      (with-current-buffer response-buffer
                                        (buffer-string))))
                                (if (equal status 200)
                                    (finish (if parser
                                              (funcall parser text)
                                            (ende-codex--parse-catalog
                                             text (plist-get profile :auth-method))))
                                  (finish
                                   nil
                                   (ende-error-create
                                    :kind 'http
                                    :message
                                    (format "HTTP status %s: %s"
                                            (or status "unknown")
                                            (if usage-p "Codex usage request failed"
                                              (or (ende-transport-error-detail text)
                                                  "Codex model discovery failed")))))))
                            ((error quit)
                             (finish
                              nil
                              (ende-error-create
                               :kind 'protocol
                               :message
                               (error-message-string parse-error)))))))))))
             (setq process (plist-get request :process)
                   response-buffer (plist-get request :response-buffer)
                   stderr-buffer (plist-get request :stderr-buffer)
                   stderr-process (plist-get request :stderr-process)
                   headers-file (plist-get request :headers-file)
                   config-file (plist-get request :config-file))
             (if process-slot
                 (set process-slot (cons process (symbol-value process-slot)))
               (push process ende-codex--model-probe-processes)))))
      (condition-case startup-error
          (progn
            (ende-validate-resource-options)
            (setq auth-cancel
                  (ende-codex--resolve-auth
                   (lambda (auth-or-error)
                     (unless finished
                       (if (ende-error-p auth-or-error)
                           (finish nil auth-or-error)
                         (condition-case request-error
                             (start auth-or-error)
                           ((error quit)
                            (finish
                             nil
                             (ende-error-create
                              :kind 'startup
                              :message
                              (error-message-string request-error))))))))
                   profile)))
        ((error quit)
         (finish
          nil
          (ende-error-create
           :kind 'startup
           :message (error-message-string startup-error)))))
      (lambda ()
        (when auth-cancel
          (funcall auth-cancel))
        (finish nil nil t)))))

(defun ende-codex-probe-models (profile callback)
  "Probe PROFILE's ChatGPT account catalog and call CALLBACK with model details.
CALLBACK receives (MODELS ERROR), where each model is an `:id'/`:name' plist."
  (ende-codex--probe-catalog
   profile
   (lambda (entries error)
     (funcall callback
              (and entries
                   (mapcar (lambda (entry)
                             (list :id (plist-get entry :id)
                                   :name (plist-get entry :name)))
                           entries))
              error))))

(defun ende-codex-probe-reasoning-efforts (profile model callback)
  "Query PROFILE's account for MODEL's advertised reasoning efforts.
CALLBACK receives (EFFORTS DEFAULT ERROR).  A model that advertises no
explicit efforts yields no choices instead of an error."
  (ende-codex--probe-catalog
   profile
   (lambda (entries error)
     (if error
         (funcall callback nil nil error)
       (let ((entry (cl-find model entries
                             :key (lambda (value) (plist-get value :id))
                             :test #'equal)))
         (if entry
             (funcall callback (plist-get entry :efforts)
                      (plist-get entry :default) nil)
           (funcall callback nil nil
                    (ende-error-create
                     :kind 'capability
                     :message
                     (format "ChatGPT does not advertise model %s" model)))))))))

;;;; Responses transport

(defun ende-codex--tool-call-snapshot (call &optional metadata-only)
  "Return detached CALL, consuming argument fragments unless METADATA-ONLY."
  (ende-provider-config-copy
   (append
    (cl-loop for (key value) on call by #'cddr
             unless (eq key :argument-text) append (list key value))
    (unless metadata-only
      (list :arguments (ende-stream-text-string (plist-get call :argument-text)))))))

(defun ende-codex--tool-call-list (session)
  "Return collected function calls from SESSION in output order."
  (let (calls)
    (when (hash-table-p (ende-codex--session-tool-calls session))
      (maphash (lambda (index call)
                 (push (cons index (ende-codex--tool-call-snapshot call)) calls))
               (ende-codex--session-tool-calls session)))
    (mapcar #'cdr
            (sort calls (lambda (left right) (< (car left) (car right)))))))

(defun ende-codex--ordered-output (session)
  "Return SESSION's replay entries in output-index order."
  (let (items)
    (when-let* ((table (ende-codex--output-slot session replay-items)))
      (maphash (lambda (index item) (push (cons index item) items)) table))
    (sort items (lambda (a b) (< (car a) (car b))))))

(defun ende-codex--validate-output-item (item)
  "Reject ITEM unless it has Responses output authority and direction."
  (let ((type (ende-protocol-json-get "type" item)))
    (unless
        (if (equal type "message")
            (and (equal (ende-protocol-json-get "role" item) "assistant")
                 (vectorp (ende-protocol-json-get "content" item))
                 (cl-every (lambda (part)
                             (member (ende-protocol-json-get "type" part)
                                     '("output_text" "refusal")))
                           (ende-protocol-json-get "content" item)))
          (and (member type '("reasoning" "function_call" "file_search_call"
                              "web_search_call" "computer_call" "code_interpreter_call"
                              "image_generation_call" "local_shell_call" "shell_call"
                              "apply_patch_call" "custom_tool_call" "mcp_call"
                              "mcp_list_tools" "mcp_approval_request" "compaction"))
               (not (ende-protocol-json-has-key-p "role" item))))
      (error "Invalid Responses output item"))))

(defun ende-codex--remember-output (session item index)
  "Capture replay ITEM at output INDEX for SESSION, returning the accepted copy."
  (ende-codex--validate-output-item item)
  (when (and (integerp index) (>= index 0) (hash-table-p item)
             (not (equal (ende-protocol-json-get "type" item)
                         "image_generation_call")))
    (let* ((type (ende-protocol-json-get "type" item))
           (field (pcase type ("message" "content") ("reasoning" "summary")))
           (table (ende-codex--output-slot session replay-items))
           (failure (ende-protocol-output-items-error
                     (+ (if table (hash-table-count table) 0)
                        (if (and table (gethash index table)) 0 1)))))
      (when failure (ende-codex--fail session failure))
      (when (and (not (ende-codex--terminal-p session))
                 (or (null field)
                     (ende-stream-account-output
                      (ende-codex--session-stream session)
                      (cons (if (equal type "message") :content :reasoning-summary) index)
                      (cl-loop for part in (ende-codex--output-items
                                           (ende-protocol-json-get field item))
                               sum (length (ende-protocol-json-get "text" part)))
                      (apply-partially #'ende-codex--fail session) t)))
        (unless table
          (setq table (make-hash-table :test #'eql))
          (setf (ende-codex--output-slot session replay-items) table))
        (puthash index (ende-provider-config-copy item) table)))))

(defun ende-codex--result-fields (session)
  "Return SESSION's tool calls and replay items with their output indices."
  (let ((entries (ende-codex--ordered-output session)))
    (list :tool-calls (ende-codex--tool-call-list session)
          :protocol-items (when entries (cons 'openai-responses (mapcar #'cdr entries)))
          :protocol-item-keys (mapcar #'car entries))))

(defun ende-codex--result (session)
  "Build a normalized result plist for SESSION."
  (ende-stream-result
   (ende-codex--session-stream session) "output_tokens"
   (plist-get (ende-codex--session-profile session) :model) "OpenAI"
   (ende-codex--result-fields session)))

(defun ende-codex--response-status (session)
  "Return SESSION's HTTP response status, or nil."
  (condition-case nil
      (car (ende-stream-response-headers
            (ende-codex--session-stream session)))
    (error nil)))

(defun ende-codex--settle (session outcome value)
  "Settle SESSION once with OUTCOME and VALUE."
  (unless (ende-codex--terminal-p session)
    (ende-transport-session-duration (ende-codex--lifecycle session))
    (when-let* ((request (ende-codex--output-slot session ws-request)))
      (setf (ende-transport-session-diagnostic-details (ende-codex--lifecycle session))
            (ende-responses-ws--details request))
      (ende-responses-ws-finish
       request outcome
       (ende-protocol-json-get "id" (ende-protocol-json-get "response" (ende-codex--session-terminal-event session)))
       (when (eq outcome 'success)
         (when-let* ((items (plist-get value :protocol-items)))
           (ende-codex--request-messages
            (list (list :role "assistant" :protocol-items items))
            (ende-codex--session-profile session)))))
      (setf (ende-codex--output-slot session ws-request) nil))
    (let ((record (ende-codex--session-debug-record session)))
      (when record
        (condition-case nil
            (ende-debug-record-http-request-id
             record
             (ende-curl-response-request-id
              (ende-transport-session-headers-file
               (ende-codex--lifecycle session))))
          ((error quit) nil))
        (condition-case nil
            (ende-debug-record-completion
             record outcome
             (ende-stream-session-usage (ende-codex--session-stream session))
             (ende-codex--response-status session) value)
          ((error quit) nil))))
    (ende-stream-settle-generation
     (ende-codex--session-stream session) outcome value "output_tokens"
     (plist-get (ende-codex--session-profile session) :model) "OpenAI"
     (ende-codex--result-fields session)
     (ende-codex--output-slot session replay-items))))

(defun ende-codex--fail (session error)
  "Settle SESSION with structured ERROR."
  (ende-codex--settle session 'failure error))

(defun ende-codex--cancel (session)
  "Cancel SESSION."
  (ende-codex--fail
   session (ende-error-create :kind 'cancelled :message "Process cancelled")))

(defun ende-codex--emit (session event)
  "Emit EVENT unless SESSION has settled."
  (ende-stream-emit (ende-codex--session-stream session) event))

(defun ende-codex--emit-delta (session channel text &optional item-key)
  "Record and emit TEXT on CHANNEL."
  (ende-stream-record-delta
   (ende-codex--session-stream session) channel text
   (apply-partially #'ende-codex--fail session) item-key))

(defun ende-codex--emit-reasoning-summary (session item text &optional item-key)
  "Record and emit summary TEXT for provider ITEM."
  (ende-stream-record-reasoning-summary
   (ende-codex--session-stream session) item text
   (apply-partially #'ende-codex--fail session) item-key))

(defun ende-codex--handle-usage (session usage)
  "Record and emit Responses API USAGE."
  (when (hash-table-p usage)
    (ende-stream-record-usage
     (ende-codex--session-stream session) usage "output_tokens")))

(defun ende-codex--tool-call-table (session)
  "Return the function-call table for SESSION, creating it if needed."
  (or (ende-codex--session-tool-calls session)
      (let ((table (make-hash-table :test #'eql)))
        (setf (ende-codex--session-tool-calls session) table)
        table)))

(defun ende-codex--collect-tool-call-item (session item output-index)
  "Collect function-call ITEM for SESSION at OUTPUT-INDEX."
  (when (equal (ende-protocol-json-get "type" item) "function_call")
    (let* ((table (ende-codex--tool-call-table session))
           (old (gethash output-index table))
           (arguments (ende-protocol-json-get "arguments" item)))
      (puthash
       output-index
       (list :key output-index
             :id (or (ende-protocol-json-get "call_id" item)
                     (plist-get old :id))
             :name (or (ende-protocol-json-get "name" item)
                       (plist-get old :name))
             :namespace (or (ende-protocol-json-get "namespace" item)
                            (plist-get old :namespace))
             :argument-text
             (if (and (stringp arguments) (not (string-empty-p arguments)))
                 (ende-stream-text-append (ende-stream-text-create) arguments)
               (or (plist-get old :argument-text) (ende-stream-text-create))))
       table))))

(defun ende-codex--observe-output (session item index)
  "Record and emit provider ITEM at output INDEX for SESSION."
  (when-let* ((accepted (ende-codex--remember-output session item index)))
    (let* ((type (ende-protocol-json-get "type" item))
           (call (ende-codex--collect-tool-call-item session item index))
           (text (when (equal type "message")
                   (mapconcat
                    (lambda (part) (or (ende-protocol-json-get "text" part) ""))
                    (ende-codex--output-items
                     (ende-protocol-json-get "content" item)) ""))))
      (apply #'ende-stream-emit-item
             (ende-codex--session-stream session) index
             (cond (call 'tool-call) ((equal type "message") 'text) (t 'opaque))
             "openai-responses"
             (append
              (list :item accepted)
              (when call (list :call (ende-codex--tool-call-snapshot call)))
              (when text (list :text text)))))))

(defun ende-codex--update-tool-call-arguments
    (session output-index arguments &optional append)
  "Update the call at OUTPUT-INDEX with ARGUMENTS.
When APPEND is non-nil, append the argument delta to the stored value."
  (let* ((table (ende-codex--session-tool-calls session))
         (call (and (hash-table-p table) (gethash output-index table))))
    (when (and call (stringp arguments))
      (setq call (plist-put call :argument-text
                            (ende-stream-text-append
                             (if append (plist-get call :argument-text)
                               (ende-stream-text-create)) arguments)))
      (puthash output-index call table)
      (apply #'ende-stream-emit-item
             (ende-codex--session-stream session) output-index 'tool-call
             "openai-responses"
             (append (list :call (ende-codex--tool-call-snapshot call append)
                           :append append)
                     (when append (list :arguments-delta arguments)))))))

(defun ende-codex--output-items (items)
  "Return ITEMS as a list from a Responses API JSON array."
  (cond
   ((and (vectorp items) (not (stringp items))) (append items nil))
   ((listp items) items)))

(defun ende-codex--diagnostic-tool-names (tools)
  "Return a safe summary of tool NAMES from Responses API TOOLS."
  (if tools
      (mapconcat (lambda (tool)
                   (or (alist-get :name tool) "<unknown>"))
                 tools ", ")
    "(none)"))

(defun ende-codex--diagnostic-output-items (items)
  "Return a safe summary of output-item TYPES in ITEMS."
  (let ((items (ende-codex--output-items items)))
    (if items
        (mapconcat
         (lambda (item)
           (let ((type (or (ende-protocol-json-get "type" item) "<unknown>"))
                 (name (ende-protocol-json-get "name" item)))
             (if (and (equal type "function_call") name)
                 (format "%s(%s)" type name)
               type)))
         items ", ")
      "(none)")))

(defun ende-codex--emit-diagnostic (session text)
  "Emit diagnostic TEXT for SESSION when diagnostics are enabled."
  (when ende-tool-diagnostics
    (ende-codex--emit session (list :type :diagnostic :text text))))

(defun ende-codex--diagnose-request (session body)
  "Record the tool names in Responses request BODY for SESSION."
  (ende-codex--emit-diagnostic
   session
   (format "OpenAI Responses tools sent: %s"
           (ende-codex--diagnostic-tool-names (alist-get :tools body)))))

(defun ende-codex--diagnose-output-item (session event-type item)
  "Record the safe summary of ITEM received in EVENT-TYPE."
  (ende-codex--emit-diagnostic
   session
   (format "OpenAI Responses %s: %s"
           event-type
           (ende-codex--diagnostic-output-items (list item)))))

(cl-defun ende-codex--handle-event (session json)
  "Handle one parsed Responses API event JSON object."
  (let* ((stream (ende-codex--session-stream session))
         (type (ende-protocol-json-get "type" json))
         (response (ende-protocol-json-get "response" json))
         (output (ende-protocol-json-get "output" response))
         (item (ende-protocol-json-get "item" json))
         (output-index (ende-protocol-json-get "output_index" json))
         (metadata (or response json))
         (model (ende-protocol-json-get "model" metadata))
         (check-current
          (lambda ()
            (unless (and (eq stream (ende-codex--session-stream session))
                         (not (ende-codex--terminal-p session)))
              (cl-return-from ende-codex--handle-event nil)))))
    (when-let* ((failure (and (sequencep output)
                             (ende-protocol-output-items-error (length output)))))
      (ende-codex--fail session failure)
      (cl-return-from ende-codex--handle-event nil))
    (ende-ignore-errors
     #'ende-debug-record-response (ende-codex--session-debug-record session) response
     (member type '("response.completed" "response.done")))
    (when (and (equal type "response.output_item.done")
               (equal (ende-protocol-json-get "type" item) "image_generation_call"))
      (ende-stream-record-image
       (ende-codex--session-stream session)
       (ende-content-generated-image (ende-protocol-json-get "result" item))))
    (when (member type '("response.completed" "response.done" "response.incomplete" "response.failed"))
      (when (vectorp output)
        (setf (ende-codex--session-tool-calls session) nil))
      (cl-loop for entry in (ende-codex--output-items output) for index from 0
               do (ende-codex--observe-output
                   session entry (or (ende-protocol-json-get "output_index" entry) index))
               do (funcall check-current)))
    (when (member type '("response.completed" "response.done"))
      (when (cl-some (lambda (entry)
                       (equal (ende-protocol-json-get "type" entry) "image_generation_call"))
                     (ende-codex--output-items output))
        (setf (ende-stream-session-output-parts (ende-codex--session-stream session))
              (reverse
               (cl-mapcan
                (lambda (entry)
                  (pcase (ende-protocol-json-get "type" entry)
                    ("message" (ende-content-output-parts
                                (ende-protocol-json-get "content" entry) nil))
                    ("image_generation_call"
                     (list (ende-content-generated-image (ende-protocol-json-get "result" entry))))))
                (ende-codex--output-items output)))))
      (unless (ende-codex--session-terminal-event session)
        (ende-codex--emit-diagnostic
         session
         (format "OpenAI Responses output items: %s"
                 (ende-codex--diagnostic-output-items output))))
      (funcall check-current))
    (when (and item
               (member type '("response.output_item.added"
                              "response.output_item.done")))
      (ende-codex--observe-output session item output-index)
      (funcall check-current)
      (ende-codex--diagnose-output-item session type item)
      (funcall check-current))
    (when (member type '("response.function_call_arguments.delta"
                         "response.function_call_arguments.done"))
      (let ((arguments (ende-protocol-json-get
                        (if (string-suffix-p ".delta" type) "delta"
                          "arguments")
                        json)))
        (when (and (string-suffix-p ".delta" type)
                   (stringp arguments) (> (length arguments) 0))
          (ende-stream-note-generation-start
           (ende-codex--session-stream session)))
        (ende-codex--update-tool-call-arguments
         session output-index arguments
         (string-suffix-p ".delta" type)))
      (funcall check-current)
      (when (string-suffix-p ".done" type)
        (ende-codex--emit-diagnostic
         session
         (format "OpenAI Responses %s at output index %s"
                 type (or output-index "<unknown>"))))
      (funcall check-current))
    (when (stringp model)
      (setf (ende-stream-session-actual-model
             (ende-codex--session-stream session)) model))
    (when (or (stringp model)
              (member type '("response.created" "response.completed")))
      (ende-codex--emit
       session
       (list :type :metadata
             :metadata (list :source :response
                             :model (ende-stream-session-actual-model
                                     (ende-codex--session-stream session))
                             :service-tier (ende-protocol-json-get "service_tier" metadata)
                             :provider "OpenAI"))))
    (funcall check-current)
    (cond
     ((string= type "response.output_text.delta")
      (ende-codex--emit
       session '(:type :status :status "Generating"))
      (funcall check-current)
      (ende-codex--emit-delta
       session :content (ende-protocol-json-get "delta" json) output-index))
     ((string= type "response.reasoning_summary_text.delta")
      (ende-codex--emit
       session '(:type :status :status "Thinking"))
      (funcall check-current)
      (ende-codex--emit-reasoning-summary
       session (ende-codex--reasoning-summary-key json)
       (ende-protocol-json-get "delta" json) output-index))
     ((string= type "response.reasoning_summary_text.done")
      (ende-stream-complete-reasoning-summary
       (ende-codex--session-stream session)
       (ende-codex--reasoning-summary-key json)
       (ende-protocol-json-get "text" json)
       (apply-partially #'ende-codex--fail session) output-index))
     ((member type '("response.completed" "response.done" "response.incomplete"))
      (ende-codex--handle-usage
       session (ende-protocol-json-get "usage" response))
      (funcall check-current)
      (setf (ende-stream-session-finish-reason
             (ende-codex--session-stream session))
            (if (equal type "response.incomplete") "incomplete" "stop"))
      (setf (ende-codex--session-terminal-event session) json))
     ((member type '("response.failed" "error"))
      (pcase-let ((`(,error . ,status) (ende-protocol-responses-error json)))
        (ende-codex--rejection session (ende-codex--provider-error 'provider error status)))))))

(defconst ende-codex--error-hints
  '(("invalid_api_key" . "API key is invalid; check the selected connection's credentials")
    ("invalid_json_schema" . "Invalid JSON schema")
    ("unsupported_parameter" . "A request parameter is not supported")
    ("subscription_sharing_user_not_eligible" .
     "ChatGPT-plan use is unavailable for this account")
    ("subscription_sharing_usage_limit_exceeded" .
     "ChatGPT-plan usage limit reached")
    ("subscription_sharing_usage_unavailable" .
     "ChatGPT-plan usage is temporarily unavailable; retry later")
    ("subscription_sharing_unsupported_capability" .
     "ChatGPT-plan does not support this request")
    ("subscription_sharing_invalid_user" .
     "ChatGPT authorization is no longer valid; connect through the connection selector")
    ("chatpass_v2_scope_not_authorized" .
     "ChatGPT-plan permission is insufficient; connect through the connection selector")
    ("chatpass_v2_invalid_authorization_context" .
     "ChatGPT authorization context is invalid; connect through the connection selector"))
  "Known Responses error codes and their safe descriptions.")

(defun ende-codex--error-param (param)
  "Return PARAM if it names a recognized request field or tool schema."
  (let ((case-fold-search nil))
    (when (and (stringp param)
               (or (member param '("model" "input" "instructions" "tools" "tool_choice"
                                   "max_output_tokens" "reasoning" "text"
                                   "prompt_cache_options" "prompt_cache_options.comparison_response_id"))
                   (string-match-p (rx string-start "tools[" (repeat 1 6 digit) "]"
                                       (optional ".tools[" (repeat 1 6 digit) "]")
                                       ".parameters" string-end)
                                   param)))
      param)))

(defconst ende-codex--audio-param
  (rx "input[" (group (repeat 1 6 (any "0-9"))) "].content[1].audio_url")
  "Responses field occupied by audio following a tool label.")

(defun ende-codex--audio-rejection (error status)
  "Return the validated audio parameter of a size rejection in ERROR at STATUS.
Some Responses endpoints put the validation fields in a tagged header
instead of returning separate JSON fields.  Never search arbitrary prose."
  (when (eql status 400)
    (let* ((case-fold-search nil)
           (code (ende-protocol-json-get "code" error))
           (param (ende-protocol-json-get "param" error))
           (text (or (ende-protocol-json-get "message" error) (ende-protocol-json-get "detail" error) error))
           (tag (when (and (stringp text)
                           (string-match (concat "\\`\\[_AudioUrlParam] \\[\\(" ende-codex--audio-param
                                                 "\\)] \\[string_above_max_length]\\(?: \\|\\'\\)") text))
                  (match-string 1 text))))
      (cond
       (tag (and (or (null code) (equal code "string_above_max_length"))
                 (or (null param) (equal param tag)) tag))
       ((and (equal code "string_above_max_length") (stringp param)
             (string-match-p (concat "\\`" ende-codex--audio-param "\\'") param)) param)))))

(defun ende-codex--provider-error (kind error &optional status)
  "Build a public error of KIND from untrusted ERROR and optional STATUS."
  (let* ((audio (ende-codex--audio-rejection error status))
         (hint (if audio '("string_above_max_length" . "Audio exceeds the provider limit; use a shorter recording or a smaller MP3")
                 (assoc (ende-protocol-json-get "code" error) ende-codex--error-hints)))
         (param (or audio (ende-codex--error-param (ende-protocol-json-get "param" error))))
         (status (and (integerp status) (<= 100 status 599) status)))
    (ende-error-create
     :kind kind
     :message (concat (cond ((eq kind 'http) (format "HTTP status %s: " (or status "unknown")))
                            (status (format "Status %d: " status)))
                      (when hint (concat (car hint) " "))
                      (when param (format "[%s] " param))
                      (or (unless audio (ende-transport-error-message error))
                          (cdr hint) "OpenAI Responses request failed"))
     :details (append (when hint (list :code (car hint)))
                      (when param (list :param param))
                      (when status (list :status status))))))

(defun ende-codex--rejection (session failure)
  "Settle FAILURE unless SESSION can correct one rejected audio tool result."
  (let* ((details (ende-error-details failure))
         (stream (ende-codex--session-stream session))
         (request (ende-codex--output-slot session ws-request))
         (callbacks (ende-transport-session-callbacks (ende-stream-lifecycle stream))))
    (if-let* (((equal (plist-get details :code) "string_above_max_length"))
              ((eql (plist-get details :status) 400))
              ((not (or (ende-codex--session-terminal-event session)
                        (ende-stream-session-generation-start stream)
                        (> (ende-stream-session-output-offset stream) 0)
                        (ende-stream-has-result-p stream (ende-codex--output-slot session replay-items)))))
              (correct (plist-get callbacks :correct-tool-audio))
              (param (plist-get details :param))
              ((string-match ende-codex--audio-param param))
              (messages (funcall correct (string-to-number (match-string 1 param)))))
        (if request
            (ende-responses-ws-retry-audio
             request (if (eq (plist-get (ende-codex--session-profile session) :service) 'openai-codex)
                         #'ende-codex--request-body #'ende-responses--request-body)
             messages)
          (ende-codex--retry-http-audio session messages))
      (ende-codex--fail session failure))))

(defun ende-codex--http-error (session &optional response-status)
  "Return a structured, token-free HTTP error for SESSION."
  (let* ((status (or response-status
                     (condition-case nil
                         (car (ende-stream-response-headers
                               (ende-codex--session-stream session)))
                       (error nil))))
         (payload (ende-stream-preview-json (ende-codex--session-stream session))))
    (ende-codex--provider-error
     'http (or (ende-protocol-json-get "error" payload) payload) status)))

(defun ende-codex--handle-sse-events (session events)
  "Decode Codex JSON EVENTS for SESSION, ignoring Chat Completions markers."
  (let ((stream (ende-codex--session-stream session)))
    (dolist (event events)
      (when (and (eq stream (ende-codex--session-stream session))
                 (not (ende-codex--terminal-p session))
                 (eq (plist-get event :type) :json))
        (ende-codex--handle-event session (plist-get event :value))))))

(defun ende-codex--filter-error (session error _over-limit)
  "Settle SESSION for SSE parser ERROR."
  (ende-codex--fail
   session (ende-error-create :kind 'protocol
                              :message (error-message-string error))))

(defun ende-codex--filter (session process chunk)
  "Consume curl output CHUNK for SESSION."
  (unless (process-get process :ende-settled)
    (ende-stream-filter
     (ende-codex--session-stream session) chunk
     (apply-partially #'ende-codex--handle-sse-events session)
     (apply-partially #'ende-codex--fail session)
     (apply-partially #'ende-codex--filter-error session))))

(defun ende-codex--process-error (session process event idle-error)
  "Settle SESSION for failed PROCESS with sentinel EVENT or IDLE-ERROR."
  (ende-codex--fail
   session
   (or idle-error
       (ende-error-create
        :kind (if (= (process-exit-status process) 28) 'timeout 'transport)
        :message (format "curl exited with status %d (%s)"
                         (process-exit-status process)
                         (string-trim event))))))

(defun ende-codex--header-error (session error)
  "Settle SESSION for response-header parsing ERROR."
  (ende-codex--fail
   session (ende-error-create :kind 'protocol
                              :message (error-message-string error))))

(defun ende-codex--completion-error (session)
  "Return an error unless SESSION received a valid response.completed event."
  (let* ((event (ende-codex--session-terminal-event session))
         (response (ende-protocol-json-get "response" event))
         (status (ende-protocol-json-get "status" response))
         (incomplete (equal (ende-stream-session-finish-reason
                             (ende-codex--session-stream session)) "incomplete")))
    (unless (and (equal (ende-protocol-json-get "type" event) "response.completed")
                 (not incomplete)
                 (or (null status) (equal status "completed"))
                 (null (ende-protocol-json-get "error" response))
                 (not (cl-some
                       (lambda (entry)
                         (let* ((item (cdr entry))
                                (status (ende-protocol-json-get "status" item)))
                           (and (equal (ende-protocol-json-get "type" item) "function_call")
                                status (not (equal status "completed")))))
                       (ende-codex--ordered-output session))))
      (ende-error-create
       :kind (if incomplete 'incomplete 'protocol)
       :message (or (ende-transport-error-message (ende-protocol-json-get "error" response))
                    (ende-transport-error-message
                     (ende-protocol-json-get "reason" (ende-protocol-json-get "incomplete_details" response)))
                    "Responses generation is incomplete or has an invalid completion event")))))

(defun ende-codex--complete (session)
  "Validate and settle SESSION's terminal Responses event."
  (unless (ende-codex--terminal-p session)
    (if-let* ((failure (ende-codex--completion-error session)))
        (ende-codex--fail session failure)
      (ende-codex--settle session 'success (ende-codex--result session)))))

(defun ende-codex--finish-response (session headers)
  "Validate response HEADERS and finalize Codex's terminal Responses event."
  (condition-case finish-error
      (let* ((status (car headers))
             (content-type (cdr headers))
             (content-type-error
              (ende-stream-content-type-error content-type 'if-present)))
        (cond
         ((not (ende-stream-http-success-p status))
          (ende-codex--rejection session (ende-codex--http-error session status)))
         (content-type-error
          (ende-codex--fail session content-type-error))
         (t
          (let ((stream (ende-codex--session-stream session)))
            (ende-stream-dispatch-events
             stream (ende-protocol-sse-flush (ende-stream-session-parser stream))
             (apply-partially #'ende-codex--handle-sse-events session))
            (when (eq stream (ende-codex--session-stream session))
              (ende-codex--complete session))))))
    ((error quit)
     (ende-codex--fail
      session
      (ende-error-create :kind 'protocol
                         :message (error-message-string finish-error))))))

(defun ende-codex--sentinel (session process event)
  "Handle terminal PROCESS EVENT for SESSION."
  (unless (process-get process :ende-settled)
    (ende-stream-sentinel
     (ende-codex--session-stream session) process event
     (apply-partially #'ende-codex--process-error session)
     (apply-partially #'ende-codex--finish-response session)
     (apply-partially #'ende-codex--header-error session))))

(defun ende-codex--message-content (role content &optional profile)
  "Return CONTENT in the Responses shape required for ROLE."
  (ende-content-provider-content role content 'responses profile))

(defun ende-codex--message-role (role)
  "Return the Responses role for internal ROLE."
  (if (equal role "system") "developer" role))

(defun ende-codex--function-call-item (call)
  "Return a replayed Responses function_call item for CALL."
  (if (and (equal (plist-get call :protocol-provider) "openai-responses")
           (plist-get call :protocol-item))
      (ende-protocol-json-for-request (plist-get call :protocol-item))
    (append
     (list (cons :type "function_call")
           (cons :call_id (plist-get call :id)))
     (when (plist-get call :namespace)
       (list (cons :namespace (plist-get call :namespace))))
     (list (cons :name (plist-get call :name))
           (cons :arguments (plist-get call :arguments))))))

(defun ende-codex--request-messages (messages &optional profile)
  "Convert internal MESSAGES to Responses API input objects."
  (ende-codex--request-rows (ende-content-provider-messages messages nil profile) profile))

(defun ende-codex--request-rows (messages profile)
  "Encode already projected provider MESSAGES for PROFILE."
  (cl-mapcan
   (lambda (message)
     (if (and (consp message) (stringp (car message)))
         (let ((role (ende-codex--message-role (car message))))
           (list (list (cons :role role)
                       (cons :content
                             (ende-codex--message-content
                              role (cdr message) profile)))))
       (let ((items (plist-get message :protocol-items))
             (calls (plist-get message :tool-calls))
             (content (plist-get message :content))
             (opaque (plist-get message :protocol-opaque))
             (provider (plist-get message :protocol-provider))
             (call-id (plist-get message :tool-call-id)))
         (cond
          ((eq (car-safe items) 'openai-responses)
           (append (mapcar #'ende-protocol-json-for-request (cdr items))
                   (ende-codex--request-messages
                    (ende-content-assistant-images content) profile)
                   (mapcar #'ende-codex--function-call-item
                           (cl-remove-if
                            (lambda (call)
                              (cl-some (lambda (item)
                                         (equal (ende-protocol-json-get "call_id" item)
                                                (plist-get call :id))) (cdr items))) calls))))
          ((and opaque (equal provider "openai-responses"))
           (cons (ende-protocol-json-for-request opaque)
                 (ende-codex--request-messages
                  (ende-content-assistant-images content) profile)))
          (opaque (ende-codex--request-messages
                   (ende-content-assistant-images content) profile))
          (calls
           (append
            (when (and (stringp content) (not (string-empty-p content)))
              (list (list (cons :role "assistant")
                          (cons :content
                                (ende-codex--message-content
                                 "assistant" content profile)))))
            (mapcar #'ende-codex--function-call-item calls)))
          (call-id
           (list (list (cons :type "function_call_output")
                       (cons :call_id call-id)
                       (cons :output (if (stringp content) content
                                       (ende-codex--message-content "tool" content profile))))))
          (t
           (let* ((role (ende-codex--message-role (plist-get message :role)))
                  (row (list (cons :role role) (cons :content (ende-codex--message-content role content profile)))))
             (when-let* ((id (plist-get message :media-call-id))
                         (observe ende-request--observe-tool-audio))
               (funcall observe row id))
             (list row)))))))
   messages))

(defun ende-codex--reasoning-summary-key (json)
  "Return the identity of a reasoning-summary part in JSON."
  (cons (or (ende-protocol-json-get "item_id" json)
            (ende-protocol-json-get "output_index" json))
        (or (ende-protocol-json-get "summary_index" json) 0)))

(defun ende-responses-worker-profile (builder profile)
  "Prepare BUILDER's non-input settings in the host for one worker request.
A fresh worker can load a newer adapter from disk than the running chat.
Send the resulting wire schema, not a second copy of the raw definitions."
  (let ((template (funcall builder nil profile))
        (copy (copy-sequence profile)))
    (cl-remf copy :tool-definitions)
    (plist-put copy :responses-template template)))

(defun ende-responses-worker-body (messages profile)
  "Fill the host-built Responses template in PROFILE with resolved MESSAGES."
  (let ((body (copy-alist (plist-get profile :responses-template))))
    (setf (alist-get :input body) (ende-codex--request-messages messages profile))
    body))

(defun ende-responses--projection-message (message)
  "Return MESSAGE with captured media replaced by their byte identities.
Return nil for file inputs: those still require signature checks, conversion
and capture of the originals for recording."
  (let ((content (ende-content-body message)))
    (if (not (consp content)) message
      (catch 'external
        (let ((parts
               (cl-loop for part in content
                        if (memq (plist-get part :type) '(:image :audio))
                        collect (let ((data (plist-get part :data)))
                                  (unless (and (stringp data) (not (multibyte-string-p data)))
                                    (throw 'external nil))
                                  (plist-put (copy-sequence part) :data (secure-hash 'sha256 data)))
                        else collect part)))
          (if (stringp (car message)) (cons (car message) parts)
            (plist-put (copy-sequence message) :content parts)))))))

(defun ende-responses--projection-keys (messages profile count)
  "Fingerprint the effective adapter inputs at COUNT and end of MESSAGES.
Include the loaded adapter's source signature and media admission settings,
which are not part of PROFILE's wire template."
  (catch 'external
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (ende-worker--print
               (list (ende-worker--source-signature) (plist-get profile :responses-template)
                     (plist-get profile :api) (plist-get profile :service)
                     (and (plist-member profile :image-input) (list (plist-get profile :image-input)))
                     (and (plist-member profile :audio-input) (list (plist-get profile :audio-input)))) t))
      (let (prefix)
        (cl-loop for message in messages for i from 0
                 when (eql count i) do (setq prefix (secure-hash 'sha256 (current-buffer)))
                 do (insert (ende-worker--print (or (ende-responses--projection-message message)
                                                   (throw 'external nil)) t)))
        (let ((key (secure-hash 'sha256 (current-buffer))))
          (cons (if (eql count (length messages)) key prefix) key))))))

(defun ende-responses-worker-segment (messages profile snapshot)
  "Return (BODY INDEX MATCHED) for a file-backed Responses request.
Check the projection after deduplication and grouping, before Base64.  A
miss falls back to the full normalized comparison, not a forced full send."
  (let* ((projected (ende-content-provider-messages messages nil profile))
         (source (plist-get snapshot :source))
         (old (plist-get source :segment))
         (count (plist-get old :count))
         (files (plist-get old :files))
         (output (plist-get snapshot :output))
         (id (plist-get snapshot :response-id))
         (body (copy-alist (plist-get profile :responses-template)))
         (keys (ende-responses--projection-keys projected profile count))
         rows matched)
    ;; Rebase periodically to bound file count and reader depth.
    (when (and (car keys) (< (length files) 31) (stringp id) (not (string-empty-p id))
               (equal (plist-get old :key) (car keys)))
      (setq rows (ende-codex--request-rows (nthcdr count projected) profile))
      (when (ende-responses-ws--output-matches-p (vconcat rows) 0 output)
        (setq matched (length output))))
    (unless matched (setq rows (ende-codex--request-rows projected profile)))
    (setf (alist-get :input body) rows)
    (list body
          (when keys
            (list :key (cdr keys) :count (length projected)
                  :rows (+ (if matched (plist-get old :rows) 0) (length rows))
                  :files (when matched (cons (plist-get source :full-file) files))))
          matched)))

(defun ende-responses--tool-definitions (definitions)
  "Convert Chat Completions DEFINITIONS to flat Responses API tools."
  (mapcar
   (lambda (definition)
     (let ((function (alist-get :function definition)))
       (list (cons :type "function")
             (cons :name (alist-get :name function))
             (cons :description (alist-get :description function))
             ;; Unlike Chat Completions, Responses may make every property
             ;; required when strict is omitted.  Omission means inline output
             ;; for commands and the first page for history, among other things.
             (cons :strict (alist-get :strict function :json-false))
             (cons :parameters (alist-get :parameters function)))))
   definitions))

(defun ende-responses--request-body (messages profile)
  "Build a Responses API request body for MESSAGES and PROFILE."
  (let ((body
         (list (cons :model (plist-get profile :model))
               (cons :input (ende-codex--request-messages messages profile))
               (cons :store json-false)
               (cons :stream t))))
    (when (plist-get profile :tool-definitions)
      (setq body
            (append body
                    (list (cons :tools
                                (ende-responses--tool-definitions
                                 (plist-get profile :tool-definitions)))
                          (cons :tool_choice "auto")))))
    (let ((budget (plist-get profile :output-tokens)))
      (when budget
        (setq body (append body (list (cons :max_output_tokens budget))))))
    (ende-responses--include-reasoning
     (ende-provider-config-encode-parameters
      (ende-controls-encode body (plist-get profile :controls) profile) profile))))

(defun ende-responses--include-reasoning (body)
  "Include encrypted reasoning in BODY so completed output can be replayed."
  (let* ((entry (cl-find "include" body
                         :key (lambda (entry) (ende-controls--json-key-name (car entry)))
                         :test #'equal))
         (include (cdr entry)))
    (unless (and (vectorp include) (not (stringp include))
                 (cl-every #'stringp include))
      (when entry (error "Responses include must be an array of field names"))
      (setq include []))
    (ende-controls--set-path
     body '("include")
     (vconcat (delete-dups (append include '("reasoning.encrypted_content")))))))

(defconst ende-codex--forbidden-body-fields
  '("background" "conversation" "previous_response_id" "max_output_tokens" "max_tool_calls" "metadata"
    "moderation" "multi_agent" "prompt" "prompt_cache_retention"
    "safety_identifier" "temperature" "top_logprobs" "top_p" "truncation"
    "user")
  "Request fields the ChatGPT-plan Responses API does not accept.")

(defun ende-codex--json-name (key)
  "Return the JSON member name for plist or alist KEY."
  (if (symbolp key) (substring (symbol-name key) 1) (format "%s" key)))

(defun ende-codex--validate-body (body)
  "Reject unsupported ChatGPT-plan request fields in BODY."
  (dolist (entry body)
    (when (member (ende-codex--json-name (car entry))
                  ende-codex--forbidden-body-fields)
      (error "ChatGPT-plan requests do not support %s; remove it from the profile"
             (ende-codex--json-name (car entry)))))
  body)

(defun ende-codex--tool-definitions (definitions)
  "Wrap Chat Completions DEFINITIONS in Ende's local tool namespace."
  (when definitions
    (list (list (cons :type "namespace")
                (cons :name "ende")
                (cons :description "Local coding and agent tools")
                (cons :tools
                      (ende-responses--tool-definitions definitions))))))

(defun ende-codex--request-body (messages profile)
  "Build the shared Codex OAuth Responses request for MESSAGES and PROFILE."
  (let ((provenance (plist-get profile :provenance)))
    (dolist (key '(:temperature :output-tokens))
      (when (plist-get provenance key)
        (error "ChatGPT-plan requests do not support %s; remove it from this profile"
               (ende-codex--json-name key)))))
  (let* ((body (list (cons :model (plist-get profile :model))
                     (cons :input (ende-codex--request-messages messages profile))
                     (cons :include ["reasoning.encrypted_content"])
                     (cons :store json-false)
                     (cons :stream t)))
         (tools (ende-codex--tool-definitions
                 (plist-get profile :tool-definitions))))
    (when tools
      (setq body
            (append body
                    (list (cons :tools tools)
                          (cons :tool_choice "auto")))))
    (unless (or (eq (plist-get profile :thinking) 'off)
                (equal (plist-get profile :reasoning-effort) "none"))
      (setq body
            (ende-controls--set-path body '("reasoning" "summary") "auto")))
    (setq body
          (ende-provider-config-encode-parameters
           (ende-controls-encode body (plist-get profile :controls) profile)
           profile))
    (setq body (ende-responses--include-reasoning body))
    ;; Keep the cache key aligned with the session header by default.  Apply
    ;; this after parameter encoding so explicit keyword/string keys win.
    (when-let* ((session (plist-get profile :codex-session-id)))
      (unless (cl-find "prompt_cache_key" body
                       :key (lambda (entry) (ende-controls--json-key-name (car entry)))
                       :test #'equal)
        (push (cons :prompt_cache_key session) body)))
    (ende-codex--validate-body body)))

(defun ende-responses--start-prepared (session body _request-body record)
  "Start a public Responses SESSION with prepared BODY and debug RECORD."
  (let ((profile (ende-codex--session-profile session)))
    (setf (ende-codex--session-debug-record session) record)
    (ende-request-start-http
     (ende-codex--lifecycle session) body :profile profile :name "ende-responses"
     :command (lambda (headers config)
                (ende-curl-command profile headers config (and (listp body) (plist-get body :file))))
     :filter (apply-partially #'ende-codex--filter session)
     :sentinel (apply-partially #'ende-codex--sentinel session))))

(defun ende-responses-default (messages callbacks profile)
  "Send MESSAGES using public Responses and PROFILE's explicit authentication."
  (let ((session (ende-codex--make-session
                  :profile profile :callbacks callbacks
                  :tool-calls (make-hash-table :test #'eql))))
    (condition-case failure
        (progn
          (ende-validate-resource-options)
          (ende-transport-session-invoke
           (ende-codex--lifecycle session) :on-start
           (apply-partially #'ende-codex--cancel session))
          (unless (ende-codex--terminal-p session)
            (ende-codex--start-generation session messages nil)))
      ((error quit)
       (ende-codex--fail session (ende-error-create
                                  :kind 'startup :message (error-message-string failure)))))
    (ende-transport-session-process (ende-codex--lifecycle session))))

(defun ende-codex--usage-headers (profile auth)
  "Build usage headers only for PROFILE's exact native Codex registration."
  (unless (and (eq (plist-get profile :service) 'openai-codex)
               (eq (plist-get profile :auth-method) 'codex-oauth)
               (eq (plist-get auth :auth-method) 'codex-oauth)
               (eq (plist-get profile :account) (plist-get auth :account)))
    (error "Codex quota requires its exact codex-oauth account"))
  (ende-codex--require-permission 'codex-oauth auth)
  (list (concat "Authorization: Bearer " (ende-codex--access-token auth))
        "originator: opencode"
        (concat "ChatGPT-Account-Id: " (plist-get auth :chatgpt-account-id))))

(defun ende-codex-probe-usage (profile callback)
  "Probe PROFILE's Codex OAuth quota and call CALLBACK with (QUOTA ERROR).
Return a cancellation function.  ChatGPT-plan OAuth is deliberately refused."
  (condition-case failure
      (progn
        (unless (and (eq (plist-get profile :service) 'openai-codex)
                     (eq (plist-get profile :auth-method) 'codex-oauth))
          (error "Codex quota is available only for codex-oauth"))
        (ende-codex--probe-catalog
         profile callback
         (ende-codex--usage-url profile)
         #'ende-codex--parse-usage
         "ende-codex-usage-probe"
         'ende-codex--usage-probe-processes t))
    ((error quit)
     (funcall callback nil
              (ende-error-create :kind 'startup
                                 :message (error-message-string failure)))
     nil)))

(defun ende-codex--inference-headers (method auth profile)
  "Build headers only for the exact METHOD, AUTH and PROFILE connection."
  (unless (and (eq method (plist-get profile :auth-method))
               (eq method (plist-get auth :auth-method))
               (eq (plist-get profile :account) (plist-get auth :account)))
    (error "OAuth connection binding mismatch"))
  (ende-codex--require-permission method auth)
  (let ((headers (list (concat "Authorization: Bearer " (ende-codex--access-token auth)))))
    (when-let* ((session (plist-get profile :codex-session-id)))
      (push (concat "session-id: " session) headers))
    (when-let* ((header (ende-codex--auth-property method :account-header)))
      (push (concat header ": " (plist-get auth :chatgpt-account-id)) headers))
    headers))

(defun ende-codex--image-headers (auth profile)
  "Build private headers for one image turn using AUTH and PROFILE."
  (let ((id (string-remove-prefix "urn:uuid:" (ende-codex-auth--new-id))))
    (cons (concat "x-codex-image-turn-id: " id)
          (ende-codex--inference-headers 'codex-oauth auth profile))))

(defun ende-codex-resolve-image-request (profile callback)
  "Resolve an image request for the queued native Codex chat PROFILE.
Call CALLBACK with (URL INTERNAL-HEADERS ERROR-STRING).  Only pass the
private headers to the returned URL.  Return an auth canceller or nil."
  (let ((url (ende-codex--auth-property 'codex-oauth :images-url))
        finished)
    (if (and (eq (plist-get profile :service) 'openai-codex)
             (eq (plist-get profile :auth-method) 'codex-oauth)
             (plist-get profile :codex-binding)
             (condition-case nil
                 (and (ende-provider-validate-profile profile)
                      (ende-codex-auth--endpoint url url))
               ((error quit) nil)))
        (ende-codex--resolve-auth
         (lambda (auth)
           (unless finished
             (setq finished t)
             (let ((headers (condition-case nil
                                (unless (ende-error-p auth)
                                  (ende-codex--image-headers auth profile))
                              ((error quit) nil))))
               (if headers
                   (funcall callback url headers nil)
                 (funcall callback nil nil "Codex image authentication failed; check the connection selector")))))
         profile)
      (funcall callback nil nil "Image generation requires a valid codex-oauth connection")
      nil)))

(defun ende-codex--start-prepared (session auth data body record)
  "Start SESSION with AUTH, prepared DATA, BODY and debug RECORD."
  (let* ((default-directory (ende-curl-local-directory))
         (profile (ende-codex--session-profile session))
         (url (ende-codex--validated-generation-url profile)))
    (setf (ende-codex--session-debug-record session) record)
    (ende-codex--diagnose-request session body)
    (ende-request-start-http
     (ende-codex--lifecycle session) data :profile profile :url url
     :internal-headers (ende-codex--inference-headers (plist-get profile :auth-method) auth profile)
     :name (format "ende-codex-%s" (or (plist-get profile :job-id) "request"))
     :command (lambda (headers config)
                (ende-curl-command profile headers config (and (listp data) (plist-get data :file))))
     :filter (apply-partially #'ende-codex--filter session)
     :sentinel (apply-partially #'ende-codex--sentinel session))))

(defun ende-codex--start-generation (session messages auth)
  "Prepare Responses MESSAGES for SESSION, with AUTH for OAuth connections."
  (let ((profile (ende-codex--session-profile session))
        (lifecycle (ende-codex--lifecycle session)))
    (cond
     ((eq (plist-get profile :transport) 'websocket)
      (ende-codex--start-websocket session messages auth))
     ((not auth)
      (ende-request-prepare
       lifecycle 'ende-codex #'ende-responses--request-body messages profile
       (list "openai-responses" (plist-get profile :url))
       (apply-partially #'ende-responses--start-prepared session)))
     (t
      (let ((identity (ende-codex--account-binding-state auth)))
        (setf (plist-get (ende-transport-session-callbacks lifecycle) :http-identity) identity)
        (ende-request-prepare
         lifecycle 'ende-codex #'ende-codex--request-body messages profile
         (list "openai-responses" (ende-codex--validated-generation-url profile)
               (when (ende-codex-auth--text-p (plist-get auth :registration-id))
                 (let ((print-length nil) (print-level nil))
                   (secure-hash 'sha256 (prin1-to-string identity)))))
         (apply-partially #'ende-codex--start-prepared session auth)))))))

(defun ende-codex--websocket-prepared (session body record)
  "Associate actual WebSocket BODY and capture RECORD with SESSION."
  (setf (ende-codex--session-debug-record session) record)
  (ende-codex--diagnose-request session body))

(defun ende-codex--reset-attempt (session)
  "Reset SESSION's protocol accumulator, retaining its logical output budget."
  (let* ((old (ende-codex--session-stream session))
         (stream (ende-stream-create (ende-stream-lifecycle old) (ende-protocol-make-sse))))
    (setf (ende-stream-session-output-offset stream)
          (+ (ende-stream-session-output-offset old) (ende-stream-session-estimated-chars old))
          (ende-codex--session-stream session) stream
          (ende-codex--session-tool-calls session) (make-hash-table :test #'eql)
          (ende-codex--session-terminal-event session) nil
          (ende-codex--output-slot session replay-items) nil
          (ende-codex--session-debug-record session) nil)))

(defun ende-codex--websocket-headers (profile auth)
  "Resolve validated handshake headers for the bound PROFILE and AUTH."
  (let* ((method (plist-get profile :auth-method))
         (properties (when auth (ende-codex--auth-property method :websocket))))
    (ende-curl-inference-headers
     profile (when auth
               (append (ende-codex--inference-headers method auth profile)
                       (plist-get properties :headers))))))

(cl-defun ende-codex--retry-auth-ready (session identity attempt continuation auth)
  "Revalidate AUTH and resume SESSION's current ATTEMPT through CONTINUATION."
  (let ((request (ende-codex--output-slot session ws-request)))
    (unless (and request (ende-responses-ws--preparation-live-p request attempt))
      (cl-return-from ende-codex--retry-auth-ready nil))
    (if (ende-error-p auth)
        (ende-codex--fail session auth)
      (condition-case nil
          (let ((profile (ende-codex--session-profile session)))
            (when identity
              (unless (equal identity (ende-codex--account-binding-state auth))
                (error "OAuth connection binding mismatch"))
              (ende-codex--check-binding profile auth))
            (let ((headers (ende-codex--websocket-headers profile auth)))
              (when (ende-responses-ws--preparation-live-p request attempt)
                (funcall continuation headers))))
        ((error quit)
         (when (ende-responses-ws--preparation-live-p request attempt)
           (ende-codex--fail session
                             (ende-error-create :kind 'startup
                                                :message "Responses credentials could not be revalidated"))))))))

(defun ende-codex--restart-attempt (session event)
  "Preserve SESSION's output and emit EVENT before starting a fresh attempt."
  (let* ((stream (ende-codex--session-stream session))
         (duration (ende-transport-session-duration (ende-codex--lifecycle session)))
         (partial (when (ende-stream-has-result-p stream (ende-codex--output-slot session replay-items))
                    (ende-codex--result session))))
    (when duration
      (ende-codex--emit session (list :type :duration :duration-ms duration))
      (when partial
        (setq partial (plist-put partial :duration-ms duration))))
    (ende-ignore-errors #'ende-debug-record-completion
                        (ende-codex--session-debug-record session) 'interrupted
                        (ende-stream-session-usage stream) nil partial)
    (when partial
      (ende-codex--emit session (list :type :partial-result :result partial)))
    (unless (ende-codex--terminal-p session)
      (ende-codex--reset-attempt session)
      (setf (ende-transport-session-started-at (ende-codex--lifecycle session)) nil
            (ende-transport-session-duration-ms (ende-codex--lifecycle session)) nil)
      (ende-codex--emit session event))))

(defun ende-codex--retry-websocket (session identity attempt event continuation)
  "Preserve SESSION's output and emit EVENT before authenticating ATTEMPT."
  (ende-codex--restart-attempt session event)
  (unless (ende-codex--terminal-p session)
    (let ((ready (apply-partially #'ende-codex--retry-auth-ready session identity attempt continuation)))
      (if identity
          (ende-transport-session-add-canceller
           (ende-codex--lifecycle session)
           (ende-codex--resolve-inference-auth session ready))
        (funcall ready nil)))))

(defun ende-codex--retry-http-audio (session messages)
  "Retire the rejected HTTP attempt and send corrected MESSAGES in SESSION."
  (let* ((lifecycle (ende-codex--lifecycle session))
         (identity (plist-get (ende-transport-session-callbacks lifecycle) :http-identity)))
    ;; Deleting a live curl process can run its sentinel during SSE dispatch.
    (when-let* ((process (ende-transport-session-process lifecycle)))
      (process-put process :ende-settled t))
    (ende-transport-session-cleanup lifecycle)
    (ende-transport-session-next-attempt lifecycle 'audio-size)
    (ende-codex--restart-attempt session (ende-responses-retry-event 'audio-size 1 1 0))
    (unless (ende-codex--terminal-p session)
      (condition-case failure
          (if (not identity)
              (ende-codex--start-generation session messages nil)
            (ende-transport-session-add-canceller
             lifecycle
             (ende-codex--resolve-inference-auth
              session (lambda (auth)
                        (if (or (ende-error-p auth) (equal identity (ende-codex--account-binding-state auth)))
                            (ende-codex--auth-ready session messages auth)
                          (ende-codex--fail session (ende-error-create :kind 'auth :message "Codex registration changed")))))))
        ((error quit)
         (ende-codex--fail session (ende-error-create :kind 'startup :message (error-message-string failure))))))))

(defun ende-codex--start-websocket (session messages auth)
  "Prepare Responses SESSION over a persistent socket using optional AUTH."
  (let* ((profile (ende-codex--session-profile session))
         (method (plist-get profile :auth-method))
         (properties (when auth (ende-codex--auth-property method :websocket)))
         (headers (ende-codex--websocket-headers profile auth))
         (debug (list "openai-responses-websocket" (plist-get profile :url)
                      (when auth
                        (let ((print-length nil) (print-level nil))
                          (secure-hash 'sha256 (prin1-to-string (ende-codex--account-binding-state auth)))))))
         (request (ende-responses-ws-create-request
                   profile headers properties (ende-codex--lifecycle session)
                   (apply-partially #'ende-codex--handle-event session)
                   (apply-partially #'ende-codex--complete session)
                   (apply-partially #'ende-codex--websocket-prepared session)
                   (when auth (ende-codex--account-binding-state auth))
                   (apply-partially #'ende-codex--retry-websocket session
                                    (when auth (ende-codex--account-binding-state auth))))))
    (when (and request (not (ende-codex--terminal-p session)))
      (setf (ende-codex--output-slot session ws-request) request
            (ende-responses-ws-request-debug request) debug)
      (ende-responses-ws-prepare
       request
       (if auth #'ende-codex--request-body #'ende-responses--request-body)
       messages))))

(defun ende-codex--resolve-inference-auth (session callback)
  "Resolve SESSION's inference credentials and call CALLBACK as before.
Keep diagnostic timing and identity local to this authentication attempt."
  (let* ((lifecycle (ende-codex--lifecycle session))
         (context (ende-transport-session-diagnostics lifecycle))
         (started (and context (float-time))))
    (ende-diagnostics-record 'auth-started context)
    (ende-codex--resolve-auth
     (lambda (auth)
       (when (and (not (ende-transport-session-terminal lifecycle))
                  (eq context (ende-transport-session-diagnostics lifecycle))
                  (not (ende-error-p auth)))
         (ende-diagnostics-record 'auth-ready context
                                  :elapsed (and started (max 0 (- (float-time) started)))))
       (funcall callback auth))
     (ende-codex--session-profile session))))

(defun ende-codex--auth-ready (session messages auth)
  "Start generation for SESSION when AUTH is valid, or fail it."
  (unless (ende-codex--terminal-p session)
    (if (ende-error-p auth)
        (ende-codex--fail session auth)
      (condition-case startup-error
          (progn
            (ende-codex--check-binding
             (ende-codex--session-profile session) auth)
            (ende-codex--require-permission (plist-get auth :auth-method) auth)
            (ende-codex--start-generation session messages auth))
        ((error quit)
         (ende-codex--fail
          session
          (ende-error-create
           :kind 'startup
           :message (error-message-string startup-error))))))))

(defun ende-codex-default (messages callbacks &optional options)
  "Send MESSAGES through the official Responses API for an Ende account."
  (let* ((profile (ende-codex--ensure-session-id options))
         (session
          (ende-codex--make-session
           :profile profile :callbacks callbacks
           :tool-calls (make-hash-table :test #'eql))))
    (condition-case startup-error
        (progn
          (ende-validate-resource-options)
          (ende-provider-validate-profile profile)
          (ende-transport-session-invoke
           (ende-codex--lifecycle session) :on-start
           (apply-partially #'ende-codex--cancel session))
          (unless (ende-codex--terminal-p session)
            (when (plist-member profile :codex-binding)
              (ende-codex--check-binding
               profile (ende-codex--profile-auth profile)))
            (ende-transport-session-add-canceller
             (ende-codex--lifecycle session)
             (ende-codex--resolve-inference-auth
              session (apply-partially #'ende-codex--auth-ready session messages)))))
      ((error quit)
       (ende-codex--fail
        session
        (ende-error-create
         :kind 'startup
         :message (error-message-string startup-error)))))
    (ende-transport-session-process (ende-codex--lifecycle session))))

(defun ende-codex-abort-background ()
  "Cancel login, token refresh, model and usage discovery before reload."
  (ende-codex-cancel-login)
  (let (flights)
    (maphash (lambda (_key flight) (push flight flights))
             ende-codex--refresh-flights)
    (dolist (flight flights) (ende-codex--refresh-finish flight nil t)))
  (dolist (process (append ende-codex--model-probe-processes
                           ende-codex--usage-probe-processes))
    (when (and (processp process) (process-live-p process))
      (delete-process process))))

(add-hook 'ende-queue-abort-functions #'ende-codex-abort-background)

(provide 'ende-codex)

;;; ende-codex.el ends here
