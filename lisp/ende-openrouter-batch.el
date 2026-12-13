;;; ende-openrouter-batch.el --- OpenRouter Batch transport for ende -*- lexical-binding: t; -*-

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

;; Asynchronous OpenRouter Batch API transport.  A batch group collects compatible
;; logical requests, submits them together, polls the remote batch, and routes
;; each completed result by its custom id.  The transport deliberately does not
;; use the streaming Chat Completions endpoint.

;;; Code:

(require 'cl-lib)
(require 'ende-content)
(require 'json)
(require 'subr-x)
(require 'url-util)
(require 'ende-core)
(require 'ende-controls)
(require 'ende-curl)
(require 'ende-protocol)
(require 'ende-provider)
(require 'ende-request)
(require 'ende-llm)

;;;; User options

(defcustom ende-openrouter-batch-window 0.05
  "Seconds to collect compatible requests before submitting a batch."
  :type 'number
  :group 'ende)

(defcustom ende-openrouter-batch-max-requests 16
  "Maximum number of logical requests submitted in one batch."
  :type 'integer
  :group 'ende)

(defcustom ende-openrouter-batch-max-request-bytes (* 16 1024 1024)
  "Maximum encoded request body size for one OpenRouter batch."
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Maximum bytes"))
  :group 'ende)

(defcustom ende-openrouter-batch-poll-initial-delay 2.0
  "Seconds to wait before the first Batch API poll."
  :type 'number
  :group 'ende)

(defcustom ende-openrouter-batch-poll-not-found-max-age (* 5 60)
  "Maximum seconds to retry an initially invisible batch."
  :type 'number
  :group 'ende)

(defcustom ende-openrouter-batch-poll-max-delay 60.0
  "Maximum delay between Batch API polls."
  :type 'number
  :group 'ende)

(defcustom ende-openrouter-batch-max-age (* 24 60 60)
  "Maximum age of a submitted batch before local polling gives up."
  :type 'number
  :group 'ende)

(defcustom ende-openrouter-batch-poll-jitter 0.15
  "Fractional random jitter applied to Batch API poll delays."
  :type 'number
  :group 'ende)

;;;; State

(cl-defstruct (ende-openrouter-batch--request
               (:constructor ende-openrouter-batch--make-request))
  "One logical ende request waiting for or belonging to a batch."
  custom-id messages callbacks profile cancelled settled started-at duration-ms)

(cl-defstruct (ende-openrouter-batch--group
               (:constructor ende-openrouter-batch--make-group))
  "A group of compatible logical requests submitted as one remote batch."
  key profile requests timer preparation stage body capture submission delivery batch-id status poll-attempt
  not-found-attempt batch-visible-p poll-timer submitted-at deadline terminal)

(defvar ende-openrouter-batch--groups (make-hash-table :test #'equal)
  "Pending OpenRouter Batch groups keyed by their request shape.")

(defvar ende-openrouter-batch--known-groups nil
  "Batch groups with pending local timers or remote work.")

(defvar ende-openrouter-batch--next-request-id 0
  "Next local identifier used for Batch API custom ids.")

(defun ende-openrouter-batch--register-group (group)
  "Track GROUP until its local lifecycle is terminal."
  (cl-pushnew group ende-openrouter-batch--known-groups :test #'eq)
  group)

(defun ende-openrouter-batch--unregister-group (group)
  "Stop tracking terminal GROUP."
  (setq ende-openrouter-batch--known-groups
        (delq group ende-openrouter-batch--known-groups))
  group)

(defun ende-openrouter-batch--profile-value (profile key default)
  "Return PROFILE's KEY, or DEFAULT when KEY is absent."
  (if (plist-member profile key)
      (plist-get profile key)
    default))

(defun ende-openrouter-batch--validate-options (profile)
  "Validate Batch options in PROFILE and global defaults."
  (dolist (option
           (list (cons 'ende-openrouter-batch-window
                       (ende-openrouter-batch--profile-value
                        profile :batch-window
                        ende-openrouter-batch-window))
                 (cons 'ende-openrouter-batch-poll-initial-delay
                       (ende-openrouter-batch--profile-value
                        profile :batch-poll-initial-delay
                        ende-openrouter-batch-poll-initial-delay))
                 (cons 'ende-openrouter-batch-poll-not-found-max-age
                       (ende-openrouter-batch--profile-value
                        profile :batch-poll-not-found-max-age
                        ende-openrouter-batch-poll-not-found-max-age))
                 (cons 'ende-openrouter-batch-poll-max-delay
                       (ende-openrouter-batch--profile-value
                        profile :batch-poll-max-delay
                        ende-openrouter-batch-poll-max-delay))
                 (cons 'ende-openrouter-batch-max-age
                       (ende-openrouter-batch--profile-value
                        profile :batch-max-age
                        ende-openrouter-batch-max-age))
                 (cons 'ende-openrouter-batch-poll-jitter
                       (ende-openrouter-batch--profile-value
                        profile :batch-poll-jitter
                        ende-openrouter-batch-poll-jitter))))
    (unless (and (numberp (cdr option)) (>= (cdr option) 0)
                 (or (not (eq (car option)
                              'ende-openrouter-batch-poll-jitter))
                     (<= (cdr option) 1)))
      (error "%s must be a nonnegative number" (car option))))
  (let ((max-requests
         (ende-openrouter-batch--profile-value
          profile :batch-max-requests ende-openrouter-batch-max-requests))
        (max-bytes
         (ende-openrouter-batch--profile-value
          profile :batch-max-request-bytes
          ende-openrouter-batch-max-request-bytes)))
    (unless (and (integerp max-requests) (> max-requests 0))
      (error "Batch max requests must be a positive integer"))
    (unless (or (null max-bytes) (and (integerp max-bytes) (> max-bytes 0)))
      (error "Batch max request bytes must be nil or a positive integer")))
  (let* ((url (plist-get profile :batch-url))
         (parsed (and (stringp url) (url-generic-parse-url url)))
         (path (and parsed (url-filename parsed))))
    (unless (and (stringp url)
                 (not (string-empty-p url))
                 (string= (downcase (or (and parsed (url-type parsed)) ""))
                          "https")
                 (string-match-p "\\`/api/v1/batches/?\\'" (or path "")))
      (error "Batch profile must use an HTTPS /api/v1/batches endpoint"))
    (ende-curl--validated-url profile url))
  (unless (and (stringp (plist-get profile :batch-endpoint))
               (string-prefix-p "/v" (plist-get profile :batch-endpoint)))
    (error "Batch profile has an invalid :batch-endpoint"))
  t)

(defun ende-openrouter-batch--profile-key (profile &optional recorded-p)
  "Return a stable key for requests compatible with PROFILE and RECORDED-P."
  (secure-hash
   'sha256
   (prin1-to-string
    ;; Shared wire data and provider errors can contain every member's payload.
    (list recorded-p (plist-get profile :name)
          (plist-get profile :batch-url)
          (plist-get profile :batch-endpoint)
          (plist-get profile :auth-source-host)
          (plist-get profile :auth-source-user)
          (plist-get profile :auth-source-port)
          (plist-get profile :credential-binding)
          (plist-get profile :model)
          (and (plist-member profile :audio-input) (not (plist-get profile :audio-input)))
          (ende-provider-config-chat-system-layout profile)
          (plist-get profile :output-tokens)
          (plist-get profile :parameters)
          (plist-get profile :request-timeout)
          (ende-controls-encode nil (plist-get profile :controls) profile)
          (plist-get profile :request-headers))
    nil t))) ; Hash the complete key regardless of display limits.

(defun ende-openrouter-batch--active-requests (group)
  "Return unsettled requests in GROUP."
  (cl-remove-if
   (lambda (request)
     (or (ende-openrouter-batch--request-cancelled request)
         (ende-openrouter-batch--request-settled request)))
   (ende-openrouter-batch--group-requests group)))

(defun ende-openrouter-batch--invoke (request name &rest arguments)
  "Invoke callback NAME for REQUEST without leaking callback failures."
  (let ((callback (plist-get (ende-openrouter-batch--request-callbacks request)
                             name)))
    (when callback
      (condition-case callback-error
          (apply callback arguments)
        ((error quit)
         (unless (eq name :on-error)
           (let ((error-callback
                  (plist-get
                   (ende-openrouter-batch--request-callbacks request)
                   :on-error)))
             (when error-callback
               (ende-ignore-errors
                error-callback
                (ende-error-create
                 :kind 'callback
                 :message (error-message-string callback-error)))))))))))

(defun ende-openrouter-batch--emit (request event)
  "Emit EVENT for REQUEST while it remains live."
  (unless (or (ende-openrouter-batch--request-cancelled request)
              (ende-openrouter-batch--request-settled request))
    (ende-openrouter-batch--invoke request :on-event event)))

(defun ende-openrouter-batch--diagnostic (request text)
  "Emit diagnostic TEXT for REQUEST when tool diagnostics are enabled."
  (when ende-tool-diagnostics
    (ende-openrouter-batch--emit
     request (list :type :diagnostic :text text))))

(defun ende-openrouter-batch--diagnose-request (request)
  "Record the tools present in REQUEST's Batch API body."
  (ende-openrouter-batch--diagnostic
   request "OpenRouter Batch request tools: (none)"))

(defun ende-openrouter-batch--diagnostic-output-items (body)
  "Return a safe summary of completion output item types in BODY."
  (let* ((choice (ende-openrouter-batch--choice body))
         (message (ende-protocol-json-get "message" choice))
         (calls (ende-protocol-json-get "tool_calls" message))
         (calls (cond
                 ((and (vectorp calls) (not (stringp calls)))
                  (append calls nil))
                 ((listp calls) calls)))
         (items (when (stringp (ende-protocol-json-get "content" message))
                  (list "message"))))
    (dolist (call calls)
      (let* ((function (ende-protocol-json-get "function" call))
             (name (ende-protocol-json-get "name" function)))
        (push (if name (format "tool_call(%s)" name) "tool_call") items)))
    (if items
        (mapconcat #'identity (nreverse items) ", ")
      "(none)")))

(defun ende-openrouter-batch--diagnose-result (request body)
  "Record the output item types in Batch completion BODY for REQUEST."
  (ende-openrouter-batch--diagnostic
   request
   (format "OpenRouter Batch output items: %s"
           (ende-openrouter-batch--diagnostic-output-items body))))

(defun ende-openrouter-batch--status (group status)
  "Emit STATUS to all live requests in GROUP."
  (unless (ende-openrouter-batch--group-terminal group)
    (setf (ende-openrouter-batch--group-status group) status)
    (dolist (request (ende-openrouter-batch--active-requests group))
      (ende-openrouter-batch--emit
       request (list :type :status :status status)))))

(defun ende-openrouter-batch--release-request (request)
  "Release REQUEST's callbacks and input."
  (setf (ende-openrouter-batch--request-callbacks request) nil
        (ende-openrouter-batch--request-messages request) nil))

(defun ende-openrouter-batch--settle-request
    (request outcome &optional result error)
  "Settle REQUEST with OUTCOME, RESULT, and ERROR exactly once."
  (unless (or (ende-openrouter-batch--request-cancelled request)
              (ende-openrouter-batch--request-settled request))
    (setf (ende-openrouter-batch--request-settled request) outcome)
    (unwind-protect
        (progn
          (when-let* ((duration (or (ende-openrouter-batch--request-duration-ms request)
                                   (ende-duration-ms (ende-openrouter-batch--request-started-at request)))))
            (setf (ende-openrouter-batch--request-duration-ms request) duration)
            (when result
              (setq result (append (list :duration-ms duration :duration-kind 'batch) result)))
            (ende-openrouter-batch--invoke
             request :on-event (list :type :duration :duration-ms duration :duration-kind 'batch)))
          (if (eq outcome 'success)
              (ende-openrouter-batch--invoke request :on-done result)
            (ende-openrouter-batch--invoke
             request :on-event
             (list :type :error :error error :result result))
            (ende-openrouter-batch--invoke request :on-error error)))
      (ende-openrouter-batch--release-request request))))

(defun ende-openrouter-batch--cancel-timer (timer)
  "Cancel TIMER when it is a live timer."
  (when (timerp timer)
    (ende-ignore-errors #'cancel-timer timer)))

(defun ende-openrouter-batch--cleanup-stage (stage)
  "Release resources owned by STAGE."
  (when stage
    (let ((request (plist-get stage :request)))
      (setf (plist-get stage :request) nil
            (plist-get stage :callback) nil)
      (when-let* ((process (plist-get request :process)))
        (ende-curl--cancel-idle-timer process)
        (set-process-filter process nil)
        (set-process-sentinel process #'ignore))
      (ende-curl-cleanup-resources
       (list (plist-get request :response-buffer)
             (plist-get request :stderr-buffer))
       (list (plist-get request :headers-file)
             (plist-get request :config-file))
       (list (plist-get request :process)
             (plist-get request :stderr-process))))))

(defun ende-openrouter-batch--group-cleanup (group)
  "Cancel timers and release the active HTTP stage for GROUP."
  (ende-openrouter-batch--cancel-timer
   (ende-openrouter-batch--group-timer group))
  (ende-openrouter-batch--cancel-timer
   (ende-openrouter-batch--group-poll-timer group))
  (setf (ende-openrouter-batch--group-timer group) nil
        (ende-openrouter-batch--group-poll-timer group) nil)
  (ende-openrouter-batch--cleanup-stage
   (ende-openrouter-batch--group-stage group))
  (setf (ende-openrouter-batch--group-stage group) nil)
  (when-let* ((delivery (ende-openrouter-batch--group-delivery group)))
    (setf (plist-get delivery :requests) nil
          (plist-get delivery :results) nil
          (plist-get delivery :usage) nil
          (plist-get delivery :error) nil
          (ende-openrouter-batch--group-delivery group) nil))
  (ende-openrouter-batch--release-preparation group))

(defun ende-openrouter-batch--release-preparation (group)
  "Stop preparation and release its payload file for GROUP."
  (let ((lifecycle (ende-openrouter-batch--group-preparation group)))
    (setf (ende-openrouter-batch--group-preparation group) nil
          (ende-openrouter-batch--group-capture group) nil
          (ende-openrouter-batch--group-body group) nil)
    (when lifecycle
      (setf (ende-transport-session-terminal lifecycle) t
            (ende-transport-session-callback-error-handler lifecycle) nil)
      (ende-transport-session-cleanup lifecycle))))

(defun ende-openrouter-batch--stop (group)
  "Stop GROUP's local work without cancelling its remote batch."
  (setf (ende-openrouter-batch--group-terminal group) t)
  (when (eq group (gethash (ende-openrouter-batch--group-key group)
                           ende-openrouter-batch--groups))
    (remhash (ende-openrouter-batch--group-key group)
             ende-openrouter-batch--groups))
  (ende-openrouter-batch--group-cleanup group)
  (ende-openrouter-batch--unregister-group group))

(defun ende-openrouter-batch--finish-timing (group &optional finished-at)
  "Freeze GROUP's request durations before running callbacks."
  (let ((finished-at (or finished-at (float-time))))
    (dolist (request (ende-openrouter-batch--active-requests group))
      (unless (ende-openrouter-batch--request-duration-ms request)
        (setf (ende-openrouter-batch--request-duration-ms request)
              (ende-duration-ms (ende-openrouter-batch--request-started-at request) finished-at))))))

(defun ende-openrouter-batch--group-fail (group error)
  "Fail all live requests in GROUP with structured ERROR."
  (unless (ende-openrouter-batch--group-terminal group)
    (ende-openrouter-batch--finish-timing group)
    (ende-openrouter-batch--stop group)
    (dolist (request (ende-openrouter-batch--active-requests group))
      (ende-openrouter-batch--settle-request request 'failure nil error))))

(defun ende-openrouter-batch--response-error
    (status body &optional stage-error)
  "Build an error for HTTP STATUS, BODY, or STAGE-ERROR."
  (or stage-error
      (let* ((detail (and (stringp body)
                          (ende-transport-error-detail body)))
             (message (or detail
                          (and (stringp body) (not (string-empty-p body)) body)
                          (format "HTTP status %s" status))))
        (ende-error-create
         :kind (if (and status (>= status 400)) 'http 'transport)
         :message (if status
                      (format "HTTP status %s: %s" status message)
                    message)
         :details body))))

(defun ende-openrouter-batch--request-body (messages profile custom-id)
  "Build one OpenRouter Batch request for MESSAGES and PROFILE."
  (when (cl-some (lambda (message) (plist-get message :tool-calls)) messages)
    (error "Batch image context cannot contain tool calls"))
  (let ((body (list (cons :messages (ende-llm--request-messages messages profile)))))
    (setq body (ende-controls-encode body (plist-get profile :controls) profile))
    (when (plist-get profile :output-tokens)
      (setq body (append body (list (cons :max_tokens (plist-get profile :output-tokens))))))
    (setq body (ende-provider-config-encode-parameters body profile))
    (list (cons :custom_id custom-id)
          (cons :body body))))

(defun ende-openrouter-batch--check-size (bytes profile)
  "Reject BYTES above PROFILE's aggregate request limit."
  (let ((limit (ende-openrouter-batch--profile-value
                profile :batch-max-request-bytes
                ende-openrouter-batch-max-request-bytes)))
    (when (and limit (> bytes limit))
      (signal 'ende-content-input-error
              (list (format "Batch request exceeds ende-openrouter-batch-max-request-bytes (%d bytes); reduce attachments or batch size" limit))))
    limit))

(defun ende-openrouter-batch--members (group)
  "Return serializable preparation input for GROUP's live requests."
  (mapcar (lambda (request)
            (list :custom-id (ende-openrouter-batch--request-custom-id request)
                  :messages (ende-openrouter-batch--request-messages request)))
          (ende-openrouter-batch--active-requests group)))

(defun ende-openrouter-batch--body (members profile)
  "Build the ordered batch object for MEMBERS under PROFILE."
  (let* ((body `((:endpoint . ,(plist-get profile :batch-endpoint))
                 (:model . ,(plist-get profile :model))
                 (:requests . [])))
         (bytes (string-bytes (encode-coding-string (json-encode body) 'utf-8)))
         (limit (ende-openrouter-batch--check-size bytes profile))
         requests)
    (dolist (member members)
      (let ((request (ende-openrouter-batch--request-body
                      (ende-request-resolve-messages (plist-get member :messages)) profile
                      (plist-get member :custom-id))))
        (when limit
          (cl-incf bytes (+ (if requests 1 0)
                           (string-bytes (encode-coding-string
                                          (json-encode request) 'utf-8))))
          (ende-openrouter-batch--check-size bytes profile))
        (push request requests)))
    (setf (alist-get :requests body) (nreverse requests))
    body))

(defun ende-openrouter-batch--append-response (process chunk)
  "Append CHUNK to PROCESS's bounded JSON response buffer."
  (let* ((buffer (process-get process :ende-response-buffer))
         (used (or (process-get process :ende-batch-response-bytes) 0))
         (total (+ used (string-bytes chunk)))
         (remaining (and ende-max-response-bytes
                         (- ende-max-response-bytes used))))
    (if (and ende-max-response-bytes
             (> total ende-max-response-bytes))
        (progn
          (process-put
           process :ende-batch-response-error
           (ende-error-create
            :kind 'resource
            :message "Batch API response exceeds ende-max-response-bytes"))
          (when (process-live-p process)
            (delete-process process)))
      (when (and (buffer-live-p buffer) (> (length chunk) 0))
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert (if remaining
                      (ende-transport-byte-prefix chunk remaining)
                    chunk))))
      (process-put process :ende-batch-response-bytes total))))

(defun ende-openrouter-batch--stage-body (stage)
  "Return the accumulated response body for STAGE."
  (let ((buffer (plist-get (plist-get stage :request) :response-buffer)))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer (buffer-string))
      "")))

(defun ende-openrouter-batch--stage-sentinel
    (group stage process event)
  "Finish one HTTP STAGE for GROUP."
  (when (and (not (ende-openrouter-batch--group-terminal group))
             (eq stage (ende-openrouter-batch--group-stage group))
             (memq (process-status process) '(exit signal closed failed)))
    (setf (ende-openrouter-batch--group-stage group) nil)
    (let* ((callback (plist-get stage :callback))
           (request (plist-get stage :request))
           (status (condition-case nil
                       (car (ende-curl-response-headers
                             (plist-get request :headers-file)))
                     (error nil)))
           (body (ende-openrouter-batch--stage-body stage))
           (stage-error
            (or (process-get process :ende-batch-response-error)
                (process-get process :ende-idle-error)
                (unless (= (process-exit-status process) 0)
                  (ende-error-create
                   :kind 'transport
                   :message
                   (format "curl exited with status %d (%s)"
                           (process-exit-status process)
                           (string-trim event)))))))
      (ende-openrouter-batch--cleanup-stage stage)
      (unless (ende-openrouter-batch--group-terminal group)
        (funcall callback status body stage-error)))))

(cl-defun ende-openrouter-batch--start-stage
    (group method url body callback)
  "Start one JSON HTTP STAGE for GROUP.
CALLBACK receives STATUS, BODY, and a structured transport error or nil."
  (when (ende-openrouter-batch--group-terminal group)
    (cl-return-from ende-openrouter-batch--start-stage nil))
  (when (ende-openrouter-batch--group-stage group)
    (error "Batch group already has an active HTTP stage"))
  (let* ((stage nil)
         (send-body (not (null body)))
         (preparation (and send-body (ende-openrouter-batch--group-preparation group)))
         (input-file (and (listp body) (plist-get body :file)))
         (request
          (ende-curl-start-request
           :profile (ende-openrouter-batch--group-profile group)
           :url url
           :current-p (lambda ()
                        (if (not preparation) (not (ende-openrouter-batch--group-terminal group))
                          (ende-openrouter-batch--check-inputs group)
                          (ende-openrouter-batch--preparation-current-p group preparation)))
           :name (format "ende-openrouter-batch-%s"
                         (or (plist-get
                              (ende-openrouter-batch--group-profile group)
                              :job-id)
                             "request"))
           :command
           (lambda (headers-file config-file)
             (ende-curl-json-command
              (ende-openrouter-batch--group-profile group)
              headers-file config-file method "application/json"
              send-body url input-file))
           :filter #'ende-openrouter-batch--append-response
           :observe-body (when (or (ende-openrouter-batch--group-capture group)
                                   (ende-openrouter-batch--group-submission group))
                           (lambda (text) (ende-recorder-submission-received
                                           (ende-openrouter-batch--group-submission group) text)))
           :sentinel
           (lambda (process event)
             (ende-openrouter-batch--stage-sentinel
              group stage process event)))))
    (unless request (cl-return-from ende-openrouter-batch--start-stage nil))
    (setq stage (list :request request :callback callback))
    (if (ende-openrouter-batch--group-terminal group)
        (ende-openrouter-batch--cleanup-stage stage)
      (setf (ende-openrouter-batch--group-stage group) stage)
      ;; Curl can now read the file.  Until this point a withdrawn member
      ;; invalidates the whole preparation; keep the survivors' inputs.
      (when send-body
        (setf (ende-openrouter-batch--group-body group) body)
        (let ((start (or (plist-get request :started-at) (float-time))))
          (dolist (member (ende-openrouter-batch--active-requests group))
            (setf (ende-openrouter-batch--request-started-at member) start
                  (ende-openrouter-batch--request-messages member) nil))))
      (ende-request-send (plist-get request :process) body)
      (when-let* ((capture (and send-body (ende-openrouter-batch--group-capture group))))
        (setf (ende-openrouter-batch--group-submission group) (apply #'ende-recorder-submit capture)
              (ende-openrouter-batch--group-capture group) nil)))
    (setq body nil)
    request))

(defun ende-openrouter-batch--batch-url (group)
  "Return the status URL for GROUP's remote batch."
  (concat (string-remove-suffix "/"
                                (plist-get
                                 (ende-openrouter-batch--group-profile group)
                                 :batch-url))
          "/"
          (url-hexify-string
           (ende-openrouter-batch--group-batch-id group))))

(defun ende-openrouter-batch--retryable-status-p (status)
  "Return non-nil when HTTP STATUS is safe to retry while polling."
  (memq status '(408 425 429 500 502 503 504 524 529)))

(defun ende-openrouter-batch--jittered-delay (group &optional attempt)
  "Return the poll delay for GROUP and retry ATTEMPT."
  (let* ((profile (ende-openrouter-batch--group-profile group))
         (initial (ende-openrouter-batch--profile-value
                   profile :batch-poll-initial-delay
                   ende-openrouter-batch-poll-initial-delay))
         (maximum (ende-openrouter-batch--profile-value
                   profile :batch-poll-max-delay
                   ende-openrouter-batch-poll-max-delay))
         (attempt (or attempt
                      (ende-openrouter-batch--group-poll-attempt group)))
         (base (min maximum (* initial (expt 2 attempt))))
         (jitter (ende-openrouter-batch--profile-value
                  profile :batch-poll-jitter
                  ende-openrouter-batch-poll-jitter)))
    (if (zerop jitter)
        base
      (* base (+ 1.0 (* jitter (- (random 2001) 1000) 0.001))))))

(defun ende-openrouter-batch--initial-not-found-retry-p (group)
  "Return non-nil while GROUP may still be propagating remotely."
  (let* ((profile (ende-openrouter-batch--group-profile group))
         (max-age (ende-openrouter-batch--profile-value
                   profile :batch-poll-not-found-max-age
                   ende-openrouter-batch-poll-not-found-max-age))
         (submitted-at (ende-openrouter-batch--group-submitted-at group)))
    (and (not (ende-openrouter-batch--group-batch-visible-p group))
         (numberp submitted-at)
         (< (- (float-time) submitted-at) max-age))))

(defun ende-openrouter-batch--not-found-error (group body)
  "Build a terminal not-found error for GROUP and response BODY."
  (let* ((batch-id (ende-openrouter-batch--group-batch-id group))
         (url (ende-openrouter-batch--batch-url group))
         (visibility
          (if (ende-openrouter-batch--group-batch-visible-p group)
              "after it was previously visible"
            "without ever being observed; the initial retry window expired")))
    (ende-error-create
     :kind 'http
     :message (format "OpenRouter batch %s was not found at %s; %s"
                      batch-id url visibility)
     :details body)))

(defun ende-openrouter-batch--retry-not-found (group body)
  "Retry an initially invisible GROUP, or fail it with BODY."
  (if (ende-openrouter-batch--initial-not-found-retry-p group)
      (let* ((profile (ende-openrouter-batch--group-profile group))
             (max-age (ende-openrouter-batch--profile-value
                       profile :batch-poll-not-found-max-age
                       ende-openrouter-batch-poll-not-found-max-age))
             (submitted-at (ende-openrouter-batch--group-submitted-at group))
             (remaining (- max-age (- (float-time) submitted-at)))
             (delay
              (ende-openrouter-batch--jittered-delay
               group
               (ende-openrouter-batch--group-not-found-attempt group))))
        (if (< delay remaining)
            (progn
              (cl-incf
               (ende-openrouter-batch--group-not-found-attempt group))
              (ende-openrouter-batch--schedule-poll group delay))
          (ende-openrouter-batch--group-fail
           group (ende-openrouter-batch--not-found-error group body))))
    (ende-openrouter-batch--group-fail
     group (ende-openrouter-batch--not-found-error group body))))

(defun ende-openrouter-batch--schedule-poll (group &optional delay)
  "Schedule a status poll for GROUP after DELAY seconds."
  (ende-openrouter-batch--cancel-timer
   (ende-openrouter-batch--group-poll-timer group))
  (let* ((profile (ende-openrouter-batch--group-profile group))
         (max-age (ende-openrouter-batch--profile-value
                   profile :batch-max-age ende-openrouter-batch-max-age))
         (deadline (ende-openrouter-batch--group-deadline group))
         (now (float-time)))
    (unless (or (ende-openrouter-batch--group-terminal group)
                (ende-openrouter-batch--group-delivery group))
      (if (or (>= now deadline)
              (> (- now (ende-openrouter-batch--group-submitted-at group))
                 max-age))
          (ende-openrouter-batch--group-fail
           group (ende-error-create
                  :kind 'timeout :message "OpenRouter batch exceeded its deadline"))
        (setf (ende-openrouter-batch--group-poll-timer group)
              (run-at-time (or delay (ende-openrouter-batch--jittered-delay group))
                           nil #'ende-openrouter-batch--poll group))))))

(defun ende-openrouter-batch--terminal-status-p (status)
  "Return non-nil when remote STATUS is terminal."
  (member status '("completed" "failed" "expired" "cancelled")))

(defun ende-openrouter-batch--status-label (status)
  "Return a concise UI status for remote STATUS."
  (pcase status
    ("validating" "Batch validating")
    ("in_progress" "Batch processing")
    ("finalizing" "Batch finalizing")
    ("cancelling" "Batch cancelling")
    ("cancelled" "Batch cancelled")
    ("completed" "Retrieving batch results")
    (_ "Batch processing")))

(defun ende-openrouter-batch--parse-object (body)
  "Parse nonempty JSON BODY or return a protocol error."
  (condition-case caught
      (if (and (stringp body) (not (string-empty-p (string-trim body))))
          (ende-protocol-json-read-string body)
        (ende-error-create :kind 'protocol :message "Batch API returned an empty body"))
    ((error quit)
     (ende-error-create
      :kind 'protocol
      :message (format "Malformed Batch API JSON: %s"
                       (error-message-string caught))))))

(defun ende-openrouter-batch--json-error-p (value)
  "Return non-nil when VALUE is a structured parsing error."
  (ende-error-p value))

(cl-defun ende-openrouter-batch--submit-finished
    (group status body stage-error)
  "Handle the response to GROUP's batch submission."
  (when (or (ende-openrouter-batch--group-terminal group)
            (ende-openrouter-batch--group-delivery group))
    (cl-return-from ende-openrouter-batch--submit-finished nil))
  (ende-openrouter-batch--release-preparation group)
  (cond
   (stage-error
    (ende-openrouter-batch--group-fail
     group (ende-error-create
            :kind 'submission-unknown
            :message "OpenRouter batch submission outcome is unknown"
            :details stage-error)))
   ((not (= status 202))
    (ende-openrouter-batch--group-fail
     group (ende-openrouter-batch--response-error status body)))
   (t
    (let* ((payload (ende-openrouter-batch--parse-object body))
           (batch-id (and (not (ende-openrouter-batch--json-error-p payload))
                          (ende-protocol-json-get "id" payload)))
           (status-name (and (not (ende-openrouter-batch--json-error-p payload))
                             (ende-protocol-json-get "status" payload))))
      (cond
       ((ende-openrouter-batch--json-error-p payload)
        (ende-openrouter-batch--group-fail group payload))
       ((or (not (stringp batch-id)) (string-empty-p batch-id))
        (ende-openrouter-batch--group-fail
         group (ende-error-create
                :kind 'protocol :message "Batch submission returned no id"
                :details payload)))
       ((not (stringp status-name))
        (ende-openrouter-batch--group-fail
         group (ende-error-create
                :kind 'protocol :message "Batch submission returned no status"
                :details payload)))
       (t
        (setf (ende-openrouter-batch--group-batch-id group) batch-id
              (ende-openrouter-batch--group-status group) status-name
              (ende-openrouter-batch--group-submitted-at group) (float-time)
              (ende-openrouter-batch--group-deadline group)
              (+ (float-time)
                 (ende-openrouter-batch--profile-value
                  (ende-openrouter-batch--group-profile group)
                  :batch-max-age ende-openrouter-batch-max-age)))
        (ende-openrouter-batch--status
         group (ende-openrouter-batch--status-label status-name))
        (ende-openrouter-batch--schedule-poll
         group
         (ende-openrouter-batch--profile-value
          (ende-openrouter-batch--group-profile group)
          :batch-poll-initial-delay
          ende-openrouter-batch-poll-initial-delay))))))))

(defun ende-openrouter-batch--preparation-current-p (group lifecycle)
  "Return non-nil while LIFECYCLE owns GROUP's preparation."
  (and (not (ende-openrouter-batch--group-terminal group))
       (eq lifecycle (ende-openrouter-batch--group-preparation group))))

(defun ende-openrouter-batch--check-inputs (group)
  "Withdraw stale members before preparing or submitting GROUP's payload."
  (dolist (request (ende-openrouter-batch--active-requests group))
    (let ((callbacks (ende-openrouter-batch--request-callbacks request)))
      (when-let* ((check (plist-get callbacks :check-input)))
        (condition-case failure (funcall check)
          ((error quit)
           (ende-openrouter-batch--cancel-request request)
           (when-let* ((failed (plist-get callbacks :on-error)))
             (ende-ignore-errors failed (ende-error-create :kind 'callback :message (error-message-string failure))))))))))

(defun ende-openrouter-batch--prepared (group lifecycle data _body _record)
  "Submit prepared DATA while LIFECYCLE still owns GROUP."
  (when (ende-openrouter-batch--preparation-current-p group lifecycle)
    (condition-case caught
        (progn
          (ende-openrouter-batch--check-size
           (if (stringp data) (string-bytes data)
             (file-attribute-size (file-attributes (plist-get data :file))))
           (ende-openrouter-batch--group-profile group))
          (dolist (request (ende-openrouter-batch--active-requests group))
            (ende-openrouter-batch--diagnose-request request))
          (ende-openrouter-batch--check-inputs group)
          (when (ende-openrouter-batch--preparation-current-p group lifecycle)
            (ende-openrouter-batch--start-stage
             group "POST"
             (plist-get (ende-openrouter-batch--group-profile group) :batch-url)
             data (apply-partially #'ende-openrouter-batch--submit-finished group))))
      ((error quit)
       (ende-openrouter-batch--group-fail
        group (ende-error-create
               :kind 'startup :message (error-message-string caught)))))))

(defun ende-openrouter-batch--submit (group)
  "Prepare GROUP off the main thread, then submit it to OpenRouter."
  (unless (or (ende-openrouter-batch--group-terminal group)
              (ende-openrouter-batch--group-delivery group)
              (ende-openrouter-batch--group-preparation group)
              (ende-openrouter-batch--group-stage group)
              (ende-openrouter-batch--group-batch-id group))
    (ende-openrouter-batch--cancel-timer (ende-openrouter-batch--group-timer group))
    (setf (ende-openrouter-batch--group-timer group) nil)
    (ende-openrouter-batch--status group "Submitting batch")
    (ende-openrouter-batch--check-inputs group)
    (unless (ende-openrouter-batch--group-terminal group)
      (let* ((profile (ende-openrouter-batch--group-profile group))
             (recorded (cl-loop for member in (ende-openrouter-batch--active-requests group)
                                for turn = (plist-get (ende-openrouter-batch--request-callbacks member) :recording)
                                when turn collect (cons turn member)))
             (lifecycle (ende-transport-session-create
                         (when recorded
                           (list :capture-prepared
                                 (lambda (wire _logical entries)
                                   (setf (ende-openrouter-batch--group-capture group)
                                         (list wire (cl-loop for (turn . member) in recorded
                                                             collect (list turn (ende-openrouter-batch--request-custom-id member)
                                                                           (ende-request-captured-attachments
                                                                            (ende-openrouter-batch--request-messages member) entries))))))
                                 :capture-failed
                                 (lambda (err) (dolist (pair recorded)
                                                 (ende-recorder--failed (ende-recorder-turn-run (car pair)) err)))))
                         (apply-partially #'ende-openrouter-batch--group-fail group))))
        (setf (ende-openrouter-batch--group-profile group)
              (plist-put profile :batch-max-request-bytes
                         (ende-openrouter-batch--profile-value
                          profile :batch-max-request-bytes
                          ende-openrouter-batch-max-request-bytes))
              (ende-openrouter-batch--group-preparation group) lifecycle)
        (condition-case caught
            (ende-request-prepare
             lifecycle 'ende-openrouter-batch #'ende-openrouter-batch--body
             (ende-openrouter-batch--members group)
             (ende-openrouter-batch--group-profile group) nil
             (apply-partially #'ende-openrouter-batch--prepared group lifecycle)
             nil t nil nil
             (apply-partially #'ende-openrouter-batch--preparation-current-p group lifecycle))
          ((error quit)
           (ende-openrouter-batch--group-fail
            group (ende-error-create
                   :kind 'startup :message (error-message-string caught)))))))))

(defun ende-openrouter-batch--flush (group)
  "Submit pending requests in GROUP."
  (when (and (not (ende-openrouter-batch--group-terminal group))
             (eq group (gethash (ende-openrouter-batch--group-key group)
                                ende-openrouter-batch--groups)))
    (remhash (ende-openrouter-batch--group-key group)
             ende-openrouter-batch--groups)
    (ende-openrouter-batch--cancel-timer (ende-openrouter-batch--group-timer group))
    (setf (ende-openrouter-batch--group-timer group) nil)
    (if (ende-openrouter-batch--active-requests group)
        (ende-openrouter-batch--submit group)
      (ende-openrouter-batch--stop group))))

(cl-defun ende-openrouter-batch--poll-finished
    (group status body stage-error)
  "Handle one status response for GROUP."
  (when (or (ende-openrouter-batch--group-terminal group)
            (ende-openrouter-batch--group-delivery group))
    (cl-return-from ende-openrouter-batch--poll-finished nil))
  (cond
   (stage-error
    (if (and (ende-error-p stage-error)
             (memq (ende-error-kind stage-error) '(timeout transport))
             (< (ende-openrouter-batch--group-poll-attempt group) 8))
        (progn
          (cl-incf (ende-openrouter-batch--group-poll-attempt group))
          (ende-openrouter-batch--schedule-poll group))
      (ende-openrouter-batch--group-fail group stage-error)))
   ((not (= status 200))
    (cond
     ((= status 404)
      (ende-openrouter-batch--retry-not-found group body))
     ((ende-openrouter-batch--retryable-status-p status)
      (cl-incf (ende-openrouter-batch--group-poll-attempt group))
      (ende-openrouter-batch--schedule-poll group))
     (t
      (ende-openrouter-batch--group-fail
       group (ende-openrouter-batch--response-error status body)))))
   (t
    (setf (ende-openrouter-batch--group-batch-visible-p group) t
          (ende-openrouter-batch--group-not-found-attempt group) 0)
    (let* ((payload (ende-openrouter-batch--parse-object body))
           (remote-status
            (and (not (ende-openrouter-batch--json-error-p payload))
                 (ende-protocol-json-get "status" payload))))
      (cond
       ((ende-openrouter-batch--json-error-p payload)
        (ende-openrouter-batch--group-fail group payload))
       ((not (stringp remote-status))
        (ende-openrouter-batch--group-fail
         group (ende-error-create
                :kind 'protocol :message "Batch status returned no status"
                :details payload)))
       ((string= remote-status "completed")
        (ende-openrouter-batch--finish-completed group payload))
       ((ende-openrouter-batch--terminal-status-p remote-status)
        (ende-openrouter-batch--group-fail
         group (ende-error-create
                :kind (if (string= remote-status "cancelled")
                          'cancelled 'provider)
                :message (format "OpenRouter batch ended with status %s"
                                 remote-status)
                :details payload)))
       (t
        (setf (ende-openrouter-batch--group-poll-attempt group) 0)
        (ende-openrouter-batch--status
         group (ende-openrouter-batch--status-label remote-status))
        (ende-openrouter-batch--schedule-poll group)))))))

(defun ende-openrouter-batch--poll (group)
  "Poll GROUP's remote batch."
  (when (and (not (ende-openrouter-batch--group-terminal group))
             (not (ende-openrouter-batch--group-delivery group))
             (null (ende-openrouter-batch--group-stage group)))
    (if (>= (float-time) (ende-openrouter-batch--group-deadline group))
        (ende-openrouter-batch--group-fail
         group (ende-error-create
                :kind 'timeout :message "OpenRouter batch exceeded its deadline"))
      (ende-openrouter-batch--status
       group (ende-openrouter-batch--status-label
              (ende-openrouter-batch--group-status group)))
      (ende-openrouter-batch--start-stage
       group "GET" (ende-openrouter-batch--batch-url group) nil
       (apply-partially #'ende-openrouter-batch--poll-finished group)))))

(defun ende-openrouter-batch--choice (body)
  "Return the first completion choice from BODY."
  (let ((choices (ende-protocol-json-get "choices" body)))
    (cond
     ((and (vectorp choices) (> (length choices) 0)) (aref choices 0))
     ((and (listp choices) choices) (car choices)))))

(defun ende-openrouter-batch--normalize-result (body profile batch-usage)
  "Normalize one non-streaming completion BODY."
  (let* ((choice (ende-openrouter-batch--choice body))
         (message (ende-protocol-json-get "message" choice))
         (content (or (ende-protocol-json-get "content" message)
                      (ende-protocol-json-get "text" choice)))
         (reasoning (or (ende-protocol-json-get "reasoning_content" message)
                        (ende-protocol-json-get "reasoning" message)))
         (usage (ende-protocol-json-get "usage" body))
         (reported-model (ende-protocol-json-get "model" body))
         (finish-reason (ende-protocol-json-get "finish_reason" choice)))
    (let* ((parts (ende-content-output-parts content (ende-protocol-json-get "images" message)))
           (text (mapconcat (lambda (p) (if (eq (plist-get p :type) :text)
                                           (plist-get p :text) "")) parts "")))
     (list :content text :output-parts parts
          :thinking (and (stringp reasoning) reasoning)
          :usage (or usage batch-usage)
          :batch-usage batch-usage
          :tokens (or (ende-protocol-json-get
                       "completion_tokens" (or usage batch-usage))
                      (ende-protocol-json-get
                       "output_tokens" (or usage batch-usage))
                      0)
          :estimated nil
          :speed 0.0
          :finish-reason finish-reason
          :provider (ende-provider-client-name profile)
          :model (or reported-model (plist-get profile :model))))))

(defun ende-openrouter-batch--result-error (result)
  "Return the structured error represented by RESULT, or nil."
  (let ((error-payload (ende-protocol-json-get "error" result))
        (response (ende-protocol-json-get "response" result)))
    (cond
     (error-payload
      (ende-error-create
       :kind 'provider
       :message (format "%s"
                        (or (ende-protocol-json-get "message" error-payload)
                            error-payload))
       :details error-payload))
     ((and response
           (numberp (ende-protocol-json-get "status_code" response))
           (not (= 200 (ende-protocol-json-get "status_code" response))))
      (ende-error-create
       :kind 'provider
       :message (format "Batch request returned status %s"
                        (ende-protocol-json-get "status_code" response))
       :details response)))))

(defun ende-openrouter-batch--deliver-result (request result usage)
  "Normalize and settle one live REQUEST's RESULT with batch USAGE."
  (condition-case caught
      (let* ((error (ende-openrouter-batch--result-error result))
             (response (ende-protocol-json-get "response" result))
             (body (and response (ende-protocol-json-get "body" response))))
        (if error
            (ende-openrouter-batch--settle-request request 'failure nil error)
          (ende-openrouter-batch--diagnose-result request body)
          (unless (or (ende-openrouter-batch--request-cancelled request)
                      (ende-openrouter-batch--request-settled request))
            (let ((normalized (ende-openrouter-batch--normalize-result
                               body (ende-openrouter-batch--request-profile request) usage)))
              (ende-openrouter-batch--emit
               request (list :type :metadata
                             :metadata (list :source :response
                                             :model (plist-get normalized :model)
                                             :provider (plist-get normalized :provider))))
              (ende-openrouter-batch--emit
               request (list :type :usage :tokens (plist-get normalized :tokens)
                             :speed 0.0 :estimated nil :usage (plist-get normalized :usage)))
              (ende-openrouter-batch--settle-request request 'success normalized nil)))))
    ((error quit)
     (ende-openrouter-batch--settle-request
      request 'failure nil
      (ende-error-create :kind 'protocol :message (error-message-string caught))))))

(defun ende-openrouter-batch--schedule-delivery (group delivery)
  "Schedule GROUP's sole continuation while it still owns DELIVERY."
  (when (and delivery (not (ende-openrouter-batch--group-terminal group))
             (eq delivery (ende-openrouter-batch--group-delivery group)))
    (ende-openrouter-batch--cancel-timer (ende-openrouter-batch--group-timer group))
    (setf (ende-openrouter-batch--group-timer group)
          (run-at-time 0.01 nil #'ende-openrouter-batch--deliver group delivery))))

(defun ende-openrouter-batch--deliver (group delivery)
  "Deliver at most one result while GROUP still owns DELIVERY."
  (when (and delivery (not (ende-openrouter-batch--group-terminal group))
             (eq delivery (ende-openrouter-batch--group-delivery group)))
    (ende-openrouter-batch--cancel-timer (ende-openrouter-batch--group-timer group))
    (setf (ende-openrouter-batch--group-timer group) nil)
    (let* ((request (pop (plist-get delivery :requests)))
           (by-id (plist-get delivery :results))
           (result (and by-id request
                        (gethash (ende-openrouter-batch--request-custom-id request) by-id))))
      (when (and by-id request)
        (remhash (ende-openrouter-batch--request-custom-id request) by-id))
      (when (and request
                 (not (ende-openrouter-batch--request-cancelled request))
                 (not (ende-openrouter-batch--request-settled request)))
        (if-let* ((error (plist-get delivery :error)))
            (ende-openrouter-batch--settle-request request 'failure nil error)
          (ende-openrouter-batch--deliver-result request result (plist-get delivery :usage)))))
    (when (and (not (ende-openrouter-batch--group-terminal group))
               (eq delivery (ende-openrouter-batch--group-delivery group)))
      (if (plist-get delivery :requests)
          (ende-openrouter-batch--schedule-delivery group delivery)
        (ende-openrouter-batch--stop group)))))

(cl-defun ende-openrouter-batch--finish-completed (group payload)
  "Validate all completed PAYLOAD ids before delivering GROUP's results."
  (when (or (ende-openrouter-batch--group-terminal group)
            (ende-openrouter-batch--group-delivery group))
    (cl-return-from ende-openrouter-batch--finish-completed nil))
  (let* ((results (ende-protocol-json-get "results" payload))
         (usage (ende-protocol-json-get "usage" payload))
         (finished-at (float-time))
         (expected (make-hash-table :test #'equal))
         (by-id (make-hash-table :test #'equal))
         (valid (or (vectorp results) (listp results)))
         (failure nil))
    (dolist (request (ende-openrouter-batch--group-requests group))
      (puthash (ende-openrouter-batch--request-custom-id request) request expected))
    (unless valid
      (setq failure
            (ende-error-create
             :kind 'protocol :message "Completed batch returned no results"
             :details payload)))
    (when valid
      (dolist (result (if (vectorp results) (append results nil) results))
        (let ((custom-id (ende-protocol-json-get "custom_id" result)))
          (if (or (not (stringp custom-id))
                  (gethash custom-id by-id)
                  (not (gethash custom-id expected)))
              (setq failure
                    (ende-error-create
                     :kind 'protocol
                     :message "Batch results contain an unknown, missing, or duplicate custom id"
                     :details result))
            (puthash custom-id result by-id)))))
    (dolist (request (ende-openrouter-batch--group-requests group))
      (unless (or failure
                  (ende-openrouter-batch--request-cancelled request)
                  (ende-openrouter-batch--request-settled request))
        (unless (gethash (ende-openrouter-batch--request-custom-id request) by-id)
          (setq failure
                (ende-error-create
                 :kind 'protocol
                 :message "Completed batch omitted a requested custom id")))))
    (ende-openrouter-batch--finish-timing group finished-at)
    (ende-openrouter-batch--group-cleanup group)
    (dolist (request (ende-openrouter-batch--group-requests group))
      (when (or (ende-openrouter-batch--request-cancelled request)
                (ende-openrouter-batch--request-settled request))
        (remhash (ende-openrouter-batch--request-custom-id request) by-id)))
    (let ((delivery (list :requests (ende-openrouter-batch--active-requests group)
                          :results (unless failure by-id) :usage usage :error failure)))
      (setf (ende-openrouter-batch--group-delivery group) delivery)
      (ende-openrouter-batch--schedule-delivery group delivery))))

(defun ende-openrouter-batch--cancel-request (request)
  "Cancel REQUEST locally, stopping shared work only when no member needs it."
  (unless (or (ende-openrouter-batch--request-cancelled request)
              (ende-openrouter-batch--request-settled request))
    (setf (ende-openrouter-batch--request-cancelled request) t)
    (ende-openrouter-batch--release-request request)
    (let ((group (cl-find-if
                  (lambda (group)
                    (memq request (ende-openrouter-batch--group-requests group)))
                  ende-openrouter-batch--known-groups)))
      (when group
        (when-let* ((delivery (ende-openrouter-batch--group-delivery group)))
          (setf (plist-get delivery :requests)
                (delq request (plist-get delivery :requests)))
          (when-let* ((results (plist-get delivery :results)))
            (remhash (ende-openrouter-batch--request-custom-id request) results)))
        (cond
         ((null (ende-openrouter-batch--active-requests group))
          (ende-openrouter-batch--stop group))
         ((and (ende-openrouter-batch--group-preparation group)
               (not (ende-openrouter-batch--group-body group)))
          (ende-openrouter-batch--release-preparation group)
          (setf (ende-openrouter-batch--group-timer group)
                (run-at-time 0 nil #'ende-openrouter-batch--submit group)))))))
  nil)

(defun ende-openrouter-batch-auto-fallback-p (profile status detail)
  "Return non-nil when PROFILE's STATUS and DETAIL request Batch fallback."
  (and (eq (plist-get profile :service) 'openrouter)
       (eq (plist-get profile :transport) 'auto)
       (numberp status)
       (= status 404)
       (string-match-p "[Bb]atch API" (or detail ""))))

(defun ende-openrouter-batch-handoff (messages callbacks profile)
  "Handoff MESSAGES and CALLBACKS through OpenRouter Batch for PROFILE.
Return a structured error when the request cannot be transferred."
  (if (plist-get profile :tool-definitions)
      (ende-error-create
       :kind 'unsupported
       :message "Tool calls are unavailable with the OpenRouter batch transport")
    (let ((batch-profile (copy-tree profile)))
      (setq batch-profile
            (plist-put batch-profile :transport 'openrouter-batch))
      (condition-case caught
          (progn
            (ende-recorder-retry (plist-get callbacks :recording) 'batch-required)
            (ende-openrouter-batch-default
             messages callbacks batch-profile)
            nil)
        ((error quit)
         (ende-error-create
          :kind 'startup :message (error-message-string caught)))))))

(defun ende-openrouter-batch-default (messages callbacks &optional options)
  "Submit MESSAGES through OpenRouter's asynchronous Batch API.
CALLBACKS uses the standard ende transport callback contract.  OPTIONS is a
provider profile snapshot.  Compatible calls are collected and submitted in
one remote batch."
  (let* ((callbacks (ende-recorder-callbacks messages callbacks options))
         (profile (copy-tree options))
         (key nil)
         (request nil)
         (group nil))
    (ende-openrouter-batch--validate-options profile)
    (setq key (ende-openrouter-batch--profile-key profile (and (plist-get callbacks :recording) t))
          request
          (ende-openrouter-batch--make-request
           :custom-id
           (format "ende-job-%s-%d"
                   (or (plist-get profile :job-id) "request")
                   (cl-incf ende-openrouter-batch--next-request-id))
           :messages messages
           :callbacks callbacks
           :profile profile))
    (setq group
          (or (gethash key ende-openrouter-batch--groups)
              (let ((new-group
                     (ende-openrouter-batch--make-group
                      :key key :profile profile :requests nil
                      :poll-attempt 0 :not-found-attempt 0)))
                (puthash key new-group ende-openrouter-batch--groups)
                (ende-openrouter-batch--register-group new-group))))
    (push request (ende-openrouter-batch--group-requests group))
    (ende-openrouter-batch--invoke
     request :on-start
     (apply-partially #'ende-openrouter-batch--cancel-request request))
    (ende-openrouter-batch--emit
     request (list :type :status :status "Batch queued"))
    (unless (ende-openrouter-batch--group-terminal group)
      (let ((limit (ende-openrouter-batch--profile-value
                    profile :batch-max-requests
                    ende-openrouter-batch-max-requests)))
        (if (>= (length (ende-openrouter-batch--group-requests group)) limit)
            (ende-openrouter-batch--flush group)
          (unless (ende-openrouter-batch--group-timer group)
            (setf (ende-openrouter-batch--group-timer group)
                  (run-at-time
                   (ende-openrouter-batch--profile-value
                    profile :batch-window ende-openrouter-batch-window)
                   nil #'ende-openrouter-batch--flush group))))))
    request))

(defun ende-openrouter-batch-abort ()
  "Cancel pending Batch groups and all local Batch timers."
  (interactive)
  (let ((groups (copy-sequence ende-openrouter-batch--known-groups)))
    (clrhash ende-openrouter-batch--groups)
    (dolist (group groups)
      (ende-openrouter-batch--stop group)
      (dolist (request (ende-openrouter-batch--group-requests group))
        (setf (ende-openrouter-batch--request-cancelled request) t)
        (ende-openrouter-batch--release-request request)))))

(provide 'ende-openrouter-batch)

;;; ende-openrouter-batch.el ends here
