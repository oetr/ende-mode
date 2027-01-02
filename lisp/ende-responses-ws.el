;;; ende-responses-ws.el --- Persistent Responses sockets -*- lexical-binding: t; -*-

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

;; Connection ownership and lifecycle for asynchronous Responses requests.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'ende-websocket)
(require 'ende-curl)
(require 'ende-request)
(require 'ende-provider-config)

(defcustom ende-responses-ws-max-retries 3
  "Maximum preparation and connection retries per Responses WebSocket request.
Overloads use `ende-responses-ws-max-overload-retries' instead."
  :type 'natnum
  :group 'ende)

(defcustom ende-responses-ws-max-overload-retries 6
  "Maximum automatic retries after overload per Responses WebSocket request.
The initial send does not count.  Set to zero to disable overload retries.
Delays start near two seconds and double with jitter up to sixty seconds."
  :type 'natnum
  :group 'ende)

(defconst ende-responses-ws--response-history-limit 256
  "Maximum completed response identities retained before retiring a socket.")

(defconst ende-responses-ws--reuse-age-limit (* 59 60)
  "Retire idle sockets at this age in seconds, one minute before expiry.")

(cl-defstruct ende-responses-ws-connection
  owner identity socket active chain closed closing key url headers properties
  header-limit output-limit diagnostics diagnostic-limits
  (completed-ids (make-hash-table :test #'equal))
  (generation 1) (phase 'disconnected) created close-info)

(cl-defstruct ende-responses-ws-chain
  response-id logical-request output)

(cl-defstruct ende-responses-ws-budget
  (retries 0) limit)

(cl-defstruct ende-responses-ws-request
  connection lifecycle logical-request on-json on-complete on-prepared on-retry
  connect-timer deadline-timer idle-timer retry-timer deadline idle-start
  (recovery (make-ende-responses-ws-budget :limit ende-responses-ws-max-retries))
  (overload (make-ende-responses-ws-budget :limit ende-responses-ws-max-overload-retries))
  retry-reason
  payload (delivery 'unsent) (attempt 0) prepared-generation
  profile debug connect-timeout idle-timeout request-timeout byte-limit event-limit
  reused last-event response-id items-by-index item-indices
  (received-bytes 0) (messages 0)
  (audio (make-ende-responses-ws-budget :limit 1)))

(defvar ende-responses-ws--connections (make-hash-table :test #'equal)
  "Private live connections, including ownerless ephemeral requests.")

(defvar ende-responses-ws--closing nil
  "Non-nil while shutdown prohibits allocation of replacement connections.")

(defun ende-responses-ws--record (kind request &rest fields)
  "Record KIND and typed FIELDS for REQUEST's current physical attempt."
  (when-let* ((context (ende-transport-session-diagnostics (ende-responses-ws-request-lifecycle request))))
    (apply #'ende-diagnostics-record kind context
           (append fields (ende-responses-ws--details request)))))

(defun ende-responses-ws--correlate (connection request &optional fresh)
  "Attach REQUEST's frozen context to CONNECTION; FRESH starts a new socket."
  (let* ((lifecycle (ende-responses-ws-request-lifecycle request))
         (context (ende-transport-session-diagnostics lifecycle))
         (previous (ende-responses-ws-connection-diagnostics connection)))
    (when context
      (setq context (copy-ende-diagnostics-context context))
      (setf (ende-diagnostics-context-connection context)
            (if (and (not fresh) previous
                     (eql (ende-diagnostics-context-session previous)
                          (ende-diagnostics-context-session context)))
                (ende-diagnostics-context-connection previous)
              (when (eql (ende-diagnostics-context-session context) ende-diagnostics-session)
                (ende-diagnostics-next-connection)))
            (ende-transport-session-diagnostics lifecycle) context))
    ;; Never retain the request, profile, or callbacks for idle diagnostics.
    (setf (ende-responses-ws-connection-diagnostics connection) context)))

(defun ende-responses-ws--timeout-limit (request deadline)
  "Return REQUEST's captured effective limit for DEADLINE."
  (pcase deadline
    ('request (ende-responses-ws-request-request-timeout request))
    ('idle (ende-responses-ws-request-idle-timeout request))
    ('connect (ende-responses-ws-request-connect-timeout request))
    (_ (plist-get
        (ende-responses-ws-connection-diagnostic-limits (ende-responses-ws-request-connection request))
        (pcase deadline ('handshake :handshake-timeout) ('assembly :message-timeout) ('close :closing-timeout))))))

(defun ende-responses-ws--eligible-p (connection)
  "Return whether CONNECTION is available for submission or reuse."
  (and connection
       (not (ende-responses-ws-connection-closed connection))
       (not (ende-responses-ws-connection-closing connection))
       (let ((socket (ende-responses-ws-connection-socket connection)))
         (or (not socket)
             (not (memq (ende-websocket-state socket) '(closing closed)))))))

(defun ende-responses-ws--live-p (request)
  "Return non-nil while REQUEST is attached and unsettled."
  (let ((connection (ende-responses-ws-request-connection request))
        (lifecycle (ende-responses-ws-request-lifecycle request)))
    (and connection lifecycle
         (not (ende-responses-ws-connection-closed connection))
         (eq request (ende-responses-ws-connection-active connection))
         (not (ende-transport-session-terminal lifecycle)))))

(defun ende-responses-ws--clear-chain (connection)
  "Detach CONNECTION's lineage and release its retained logical request."
  (when-let* ((chain (ende-responses-ws-connection-chain connection)))
    (setf (ende-responses-ws-connection-chain connection) nil)
    (ende-request-retained-release (ende-responses-ws-chain-logical-request chain) chain)))

(defun ende-responses-ws--drop-socket (connection)
  "Invalidate CONNECTION's socket and lineage before immediate abort."
  (let ((socket (ende-responses-ws-connection-socket connection)))
    (when (and socket (not (ende-responses-ws-connection-close-info connection)))
      (ende-diagnostics-record 'ws-closed (ende-responses-ws-connection-diagnostics connection)
                               :transport 'websocket :cause 'abort :clean nil))
    (cl-incf (ende-responses-ws-connection-generation connection))
    (ende-responses-ws--clear-chain connection)
    (clrhash (ende-responses-ws-connection-completed-ids connection))
    (setf (ende-responses-ws-connection-socket connection) nil
          (ende-responses-ws-connection-phase connection) 'disconnected
          (ende-responses-ws-connection-closing connection) nil
          (ende-responses-ws-connection-created connection) nil
          (ende-responses-ws-connection-diagnostic-limits connection) nil
          (ende-responses-ws-connection-close-info connection) nil)
    ;; Cancellation and replacement must not drain an accepted request.
    (when socket (ende-websocket-abort socket))))

(defun ende-responses-ws--discard (connection)
  "Close CONNECTION and forget its private identity and lineage."
  (unless (ende-responses-ws-connection-closed connection)
    (setf (ende-responses-ws-connection-closed connection) t)
    (when (eq connection (gethash (ende-responses-ws-connection-key connection)
                                  ende-responses-ws--connections))
      (remhash (ende-responses-ws-connection-key connection) ende-responses-ws--connections))
    (setf (ende-responses-ws-connection-active connection) nil)
    (ende-responses-ws--drop-socket connection)
    (setf (ende-responses-ws-connection-phase connection) 'closed
          (ende-responses-ws-connection-headers connection) nil
          (ende-responses-ws-connection-identity connection) nil)))

(defun ende-responses-ws-finish (request outcome &optional response-id output)
  "Detach REQUEST before completion callbacks; retain a successful job socket.
OUTCOME is the transport-independent settlement outcome.  RESPONSE-ID and
replay-normalized OUTPUT commit a successful continuation before callbacks."
  (let ((connection (ende-responses-ws-request-connection request)))
    (when (and connection (eq request (ende-responses-ws-connection-active connection)))
      (ende-responses-ws--clear-chain connection)
      (when (and (eq outcome 'success) (stringp response-id))
        (let ((history (ende-responses-ws-connection-completed-ids connection))
              (socket (ende-responses-ws-connection-socket connection)))
          (puthash response-id t history)
          (when (or (>= (hash-table-count history) ende-responses-ws--response-history-limit)
                    (and socket (ende-websocket-receive-pending-p socket)))
            (ende-responses-ws--discard connection))))
      (when (and (eq outcome 'success) (ende-responses-ws-connection-owner connection)
                 (ende-responses-ws--eligible-p connection)
                 (stringp response-id) (not (string-empty-p response-id)))
        (let* ((retained (ende-responses-ws-request-logical-request request))
               (chain (make-ende-responses-ws-chain
                       :response-id response-id :logical-request retained
                       :output (ende-responses-ws--normalized (vconcat output)))))
          (setf (ende-request-retained-owner retained) chain
                (ende-responses-ws-connection-chain connection) chain)))
      (setf (ende-responses-ws-connection-active connection) nil)
      (unless (and (eq outcome 'success) (ende-responses-ws-connection-owner connection)
                   (ende-responses-ws--eligible-p connection))
        (ende-responses-ws--discard connection)))
    (dolist (timer (list (ende-responses-ws-request-connect-timer request)
                         (ende-responses-ws-request-deadline-timer request)
                         (ende-responses-ws-request-idle-timer request)
                         (ende-responses-ws-request-retry-timer request)))
      (when timer (cancel-timer timer)))
    (setf (ende-responses-ws-request-connect-timer request) nil
          (ende-responses-ws-request-deadline-timer request) nil
          (ende-responses-ws-request-idle-timer request) nil
          (ende-responses-ws-request-retry-timer request) nil
          (ende-responses-ws-request-logical-request request) nil
          (ende-responses-ws-request-payload request) nil
          (ende-responses-ws-request-on-json request) nil
          (ende-responses-ws-request-on-complete request) nil
          (ende-responses-ws-request-on-prepared request) nil
          (ende-responses-ws-request-on-retry request) nil
          (ende-responses-ws-request-profile request) nil
          (ende-responses-ws-request-debug request) nil
          (ende-responses-ws-request-response-id request) nil
          (ende-responses-ws-request-items-by-index request) nil
          (ende-responses-ws-request-item-indices request) nil
          (ende-responses-ws-request-lifecycle request) nil
          (ende-responses-ws-request-connection request) nil)))

(defun ende-responses-ws--age (connection)
  "Return the age of CONNECTION's socket in seconds, or nil if absent."
  (when-let* ((created (ende-responses-ws-connection-created connection)))
    (max 0 (- (float-time) created))))

(defun ende-responses-ws--retry-budget (request)
  "Return REQUEST's budget for the current retry reason."
  (pcase (ende-responses-ws-request-retry-reason request)
    ('overload (ende-responses-ws-request-overload request))
    ('audio-size (ende-responses-ws-request-audio request))
    (_ (ende-responses-ws-request-recovery request))))

(defun ende-responses-ws--details (request)
  "Return allowlisted diagnostics for REQUEST, never dependency error data."
  (let* ((connection (ende-responses-ws-request-connection request))
         (budget (ende-responses-ws--retry-budget request))
         (phase (ende-responses-ws-connection-phase connection)))
    (append
     (list :transport 'websocket
           :transport-phase (if (eq phase 'connecting) phase
                              (pcase (ende-responses-ws-request-delivery request)
                                ('accepted 'generation)
                                (_ (if (ende-responses-ws-request-payload request) 'sending 'preparing))))
           :delivery (ende-responses-ws-request-delivery request)
           :reused (and (ende-responses-ws-request-reused request) t)
           :connection-age (ende-responses-ws--age connection)
           :last-data-age (when-let* ((socket (ende-responses-ws-connection-socket connection))
                                     (received (ende-websocket-last-data-time socket)))
                            (max 0 (- (float-time) received)))
           :messages (ende-responses-ws-request-messages request)
           :retries (ende-responses-ws-budget-retries budget)
           :retry-limit (ende-responses-ws-budget-limit budget)
           :byte-limit (ende-responses-ws-request-byte-limit request)
           :event-limit (ende-responses-ws-request-event-limit request)
           :bytes (ende-responses-ws-request-received-bytes request)
           :last-event (ende-responses-ws-request-last-event request))
     (when (eq (ende-transport-session-diagnostic-failure (ende-responses-ws-request-lifecycle request))
               'retries-exhausted)
       (list :reason (ende-responses-ws-request-retry-reason request)))
     (copy-sequence (ende-responses-ws-connection-close-info connection)))))

(defun ende-responses-ws--fail (request kind message &optional deadline)
  "Fail live REQUEST with safe KIND, MESSAGE and optional DEADLINE subtype."
  (when (ende-responses-ws--live-p request)
    (let ((details (ende-responses-ws--details request)))
      (when deadline
        (setq details (plist-put details :deadline deadline)
              details (plist-put details :timeout-limit (ende-responses-ws--timeout-limit request deadline))))
      (funcall (ende-transport-session-callback-error-handler
                (ende-responses-ws-request-lifecycle request))
               (ende-error-create :kind kind :message message :details details)))))

(defun ende-responses-ws-close-owner (owner)
  "Cancel and close the connection belonging to OWNER, if any."
  (when-let* ((connection (gethash owner ende-responses-ws--connections)))
    (when-let* ((request (ende-responses-ws-connection-active connection)))
      (ende-responses-ws--fail request 'cancelled "Responses connection cancelled"))
    (ende-responses-ws--discard connection)))

(defun ende-responses-ws-close-all ()
  "Idempotently cancel active requests and close all active and idle sockets."
  (let ((ende-responses-ws--closing t) keys)
    (maphash (lambda (key _connection) (push key keys)) ende-responses-ws--connections)
    (dolist (key keys) (ende-responses-ws-close-owner key))))

(cl-defun ende-responses-ws-create-request
    (profile headers properties lifecycle on-json on-complete on-prepared
             &optional authentication-identity on-retry)
  "Allocate a request on PROFILE's job-owned connection.
HEADERS are the effective validated handshake headers; PROPERTIES describes
the endpoint's WebSocket protocol.  LIFECYCLE owns per-request cleanup.
ON-JSON interprets provider events, ON-COMPLETE validates a terminal event,
and ON-PREPARED accepts the actual wire body and its debug capture.
AUTHENTICATION-IDENTITY privately identifies an OAuth registration.
ON-RETRY receives a physical attempt number, a restart event and a
continuation to call with fresh validated handshake headers."
  (when (ende-transport-session-terminal lifecycle)
    (cl-return-from ende-responses-ws-create-request nil))
  (when ende-responses-ws--closing (error "Responses connections are shutting down"))
  (unless (natnump ende-responses-ws-max-retries)
    (error "ende-responses-ws-max-retries must be a nonnegative integer"))
  (unless (natnump ende-responses-ws-max-overload-retries)
    (error "ende-responses-ws-max-overload-retries must be a nonnegative integer"))
  (ende-provider-config-validate-transport profile)
  (let* ((url (ende-curl--validated-url profile))
         (phase (or (plist-get profile :request-phase) 'work))
         ;; A correction forks before the pending tool exchange.  Use an
         ;; ephemeral socket so it cannot replace the job's work continuation.
         (owner (unless (eq phase 'spawn-correction) (plist-get profile :job-id)))
         (key (or owner (make-symbol "ende-responses-ephemeral")))
         (identity
          ;; Compaction can append to work history.  Payload settings
          ;; and exact input/output prefixes still decide continuation.
          (list (if (eq phase 'compact) 'work phase) url
                (plist-get profile :service) (plist-get profile :auth-method)
                (plist-get profile :account) (plist-get profile :codex-binding)
                (plist-get profile :credential-binding) authentication-identity
                ende-max-sse-event-bytes ende-max-response-bytes ende-max-response-header-bytes
                ende-response-idle-timeout))
         (connection (gethash key ende-responses-ws--connections)))
    (unless (string-prefix-p "https://" url)
      (error "Responses WebSockets require a trusted HTTPS endpoint"))
    (dolist (header headers)
      (unless (ende-curl--valid-header-p header) (error "Invalid WebSocket header")))
    (when (and connection (ende-responses-ws-connection-active connection))
      (error "A Responses connection already has an active request"))
    (when (and connection
               (or (not (ende-responses-ws--eligible-p connection))
                   (>= (or (ende-responses-ws--age connection) 0) ende-responses-ws--reuse-age-limit)
                   (not (equal identity (ende-responses-ws-connection-identity connection)))
                   (not (equal headers (ende-responses-ws-connection-headers connection)))))
      (ende-responses-ws--discard connection)
      (setq connection nil))
    (unless connection
      (setq connection (make-ende-responses-ws-connection
                        :owner owner :key key :identity identity
                        :url (concat "wss://" (substring url 8))
                        :headers (mapcar #'copy-sequence headers) :properties properties))
      (puthash key connection ende-responses-ws--connections))
    (let ((request (make-ende-responses-ws-request
                    :connection connection :lifecycle lifecycle :profile profile
                    :reused (eq (ende-responses-ws-connection-phase connection) 'open)
                    :on-json on-json :on-complete on-complete :on-prepared on-prepared
                    :on-retry on-retry
                    :connect-timeout (or ende-connect-timeout (ende-transport-session-idle-timeout lifecycle))
                    :idle-timeout (ende-transport-session-idle-timeout lifecycle)
                    :byte-limit ende-max-response-bytes
                    :event-limit ende-max-sse-event-bytes))
          (timeout (if (plist-member profile :request-timeout)
                       (plist-get profile :request-timeout) ende-request-timeout)))
      (setf (ende-responses-ws-connection-active connection) request
            (ende-responses-ws-request-request-timeout request) timeout
            (ende-responses-ws-connection-header-limit connection) ende-max-response-header-bytes)
      (when (ende-responses-ws-request-reused request)
        (ende-responses-ws--correlate connection request))
      (ende-transport-session-add-canceller
       lifecycle (lambda () (ende-responses-ws-finish request 'failure)))
      (when (and timeout (ende-responses-ws--live-p request))
        (setf (ende-responses-ws-request-deadline request) (+ (float-time) timeout)
              (ende-responses-ws-request-deadline-timer request)
              (run-at-time timeout nil #'ende-responses-ws--fail
                           request 'timeout "Responses request deadline exceeded" 'request)))
      (when (ende-responses-ws--live-p request) request))))

(defun ende-responses-ws--normalized (value)
  "Return the parsed JSON shape of request VALUE for prefix comparisons.
Follow `json-encode' list disambiguation, sharing immutable string values."
  (cond
   ((eq value json-false) :false)
   ((eq value json-null) nil)
   ((or (eq value t) (numberp value) (stringp value)) value)
   ((symbolp value) (ende-controls--json-key-name value))
   ((or (hash-table-p value) (json-alist-p value) (json-plist-p value))
    (let ((object (make-hash-table :test #'equal)))
      (map-do (lambda (key item)
                (puthash (ende-controls--json-key-name key)
                         (ende-responses-ws--normalized item) object)) value)
      object))
   (t (cl-map 'vector #'ende-responses-ws--normalized value))))

(defun ende-responses-ws--settings (body)
  "Return logical BODY's settings in wire order, excluding transport fields."
  (cl-remove-if (lambda (entry)
                  (member (ende-controls--json-key-name (car entry))
                          '("type" "input" "previous_response_id" "stream" "background" "stream_options")))
                body))

(defun ende-responses-ws--input (body)
  "Return logical BODY's input as an array, even when empty."
  (vconcat (cdr (cl-find-if (lambda (entry) (ende-controls--matching-key-p entry "input")) body))))

(defun ende-responses-ws--output-matches-p (input offset output)
  "Check that INPUT from OFFSET begins with the entire prior OUTPUT."
  (and (<= (+ offset (length output)) (length input))
       (cl-loop for item across output for i from offset
                always (ende-protocol-json-equal-p item (ende-responses-ws--normalized (aref input i))))))

(defun ende-responses-ws--prefix (settings input snapshot)
  "Return the reusable length of INPUT under SETTINGS, or nil for a full send."
  (let ((id (plist-get snapshot :response-id)))
    (when (and (stringp id) (not (string-empty-p id)))
      (let* ((previous (ende-request--retained-body (plist-get snapshot :source) nil))
             (expected (ende-responses-ws--input previous))
             (output (plist-get snapshot :output))
             (prefix (+ (length expected) (length output))))
        (and (<= prefix (length input))
             (ende-protocol-json-equal-p (ende-responses-ws--normalized settings)
                                         (ende-responses-ws--normalized (ende-responses-ws--settings previous)))
             (cl-loop for item across expected for i from 0
                      always (ende-protocol-json-equal-p (ende-responses-ws--normalized item)
                                                         (ende-responses-ws--normalized (aref input i))))
             (ende-responses-ws--output-matches-p input (length expected) output)
             prefix)))))

(defun ende-responses-ws-finalize (body properties &optional snapshot matched)
  "Frame BODY using PROPERTIES and immutable SNAPSHOT.
MATCHED is the length to omit in a verified incremental input segment."
  (let* ((settings (ende-responses-ws--settings body))
         (input (ende-responses-ws--input body))
         (prefix (or matched (ende-responses-ws--prefix settings input snapshot))))
    (append (list (cons :type "response.create")) settings
            (when prefix (list (cons :previous_response_id (plist-get snapshot :response-id))))
            (list (cons :input (if prefix (substring input prefix) input)))
            (when (plist-get properties :stream) (list (cons :stream t))))))

(defun ende-responses-ws-finalization (request)
  "Return serializable transport finalization arguments for REQUEST."
  (let* ((connection (ende-responses-ws-request-connection request))
         (chain (and (ende-responses-ws--eligible-p connection)
                     (ende-responses-ws-connection-chain connection))))
    (list #'ende-responses-ws-finalize
          (ende-responses-ws-connection-properties connection)
          (when chain
            (list :response-id (ende-responses-ws-chain-response-id chain)
                  :source (ende-request-retained-source (ende-responses-ws-chain-logical-request chain))
                  :output (ende-responses-ws-chain-output chain))))))

(defun ende-responses-ws-prepare (request builder messages)
  "Prepare REQUEST's MESSAGES, protecting any retained continuation baseline."
  (when (ende-responses-ws--live-p request)
    (let* ((connection (ende-responses-ws-request-connection request))
           (attempt (ende-responses-ws-request-attempt request))
           (chain (ende-responses-ws-connection-chain connection))
           (baseline (and chain (ende-responses-ws-chain-logical-request chain))))
      (ende-request-prepare
       (ende-responses-ws-request-lifecycle request) 'ende-codex builder messages
       (ende-responses-ws-request-profile request) (ende-responses-ws-request-debug request)
       (apply-partially #'ende-responses-ws--initial-prepared request
                        attempt
                        (ende-responses-ws-connection-generation connection))
       (ende-responses-ws-finalization request)
       (and baseline (plist-get (ende-request-retained-source baseline) :full-file))
       nil baseline (apply-partially #'ende-responses-ws--live-p request)
       (lambda (failure)
         ;; No logical source exists until the first worker succeeds.
         (ende-responses-ws--retry request 'preparation failure
                                   (apply-partially #'ende-responses-ws-prepare request builder messages)))))))

(defun ende-responses-ws--initial-prepared (request attempt generation data body record)
  "Publish immutable DATA even if initial wire preparation was superseded."
  (if (ende-responses-ws--preparation-live-p request attempt)
      (ende-responses-ws-send-prepared request attempt generation data body record)
    (ende-request-retained-release (plist-get data :wire-source)
                                   (ende-responses-ws-request-lifecycle request))
    (ende-ignore-errors #'ende-debug-record-completion record 'discarded nil nil nil)
    (when (ende-responses-ws--live-p request)
      (setf (ende-responses-ws-request-logical-request request) (plist-get data :retained))
      (when (eq (ende-responses-ws-connection-phase
                 (ende-responses-ws-request-connection request)) 'preparing)
        (ende-responses-ws--refinalize request)))))

(defun ende-responses-ws--preparation-live-p (request attempt)
  "Return whether preparation still belongs to REQUEST's ATTEMPT."
  (and (ende-responses-ws--live-p request)
       (= attempt (ende-responses-ws-request-attempt request))))

(defun ende-responses-ws--idle (request &optional submitting)
  "Start REQUEST's idle deadline for response data or, if SUBMITTING, delivery."
  (when-let* ((timer (ende-responses-ws-request-idle-timer request)))
    (cancel-timer timer))
  (setf (ende-responses-ws-request-idle-start request) (float-time)
        (ende-responses-ws-request-idle-timer request)
        (run-at-time (ende-responses-ws-request-idle-timeout request) nil
                     #'ende-responses-ws--attempt-timeout request
                     (ende-responses-ws-request-attempt request) (if submitting 'submit 'idle))))

(defun ende-responses-ws--attempt-timeout (request attempt kind)
  "Handle KIND's physical deadline only for REQUEST's current ATTEMPT."
  (when (ende-responses-ws--preparation-live-p request attempt)
    (pcase kind
      ('connect
       (when (eq (ende-responses-ws-connection-phase
                  (ende-responses-ws-request-connection request)) 'connecting)
         (ende-responses-ws--retry request 'connect-timeout
                                   (ende-error-create :kind 'timeout :message "Responses connection timed out"))))
      ('submit
       (unless (eq (ende-responses-ws-request-delivery request) 'accepted)
         (ende-responses-ws--fail request 'timeout "Responses request submission timed out" 'idle)))
      ('idle
       (let* ((socket (ende-responses-ws-connection-socket
                       (ende-responses-ws-request-connection request)))
              (last-data (max (ende-responses-ws-request-idle-start request)
                              (or (ende-websocket-last-data-time socket) 0)))
              (remaining (- (ende-responses-ws-request-idle-timeout request)
                            (- (float-time) last-data))))
         (setf (ende-responses-ws-request-idle-timer request) nil)
         (if (> remaining 0)
             (setf (ende-responses-ws-request-idle-timer request)
                   (run-at-time remaining nil #'ende-responses-ws--attempt-timeout
                                request attempt 'idle))
           (ende-responses-ws--fail request 'timeout "Responses response-idle deadline exceeded" 'idle)))))))

(defun ende-responses-ws--attempt-live-p (request attempt socket)
  "Return whether ATTEMPT still owns REQUEST's accepted SOCKET."
  (and (ende-responses-ws--live-p request)
       (= attempt (ende-responses-ws-request-attempt request))
       (let ((connection (ende-responses-ws-request-connection request)))
         (and (eq socket (ende-responses-ws-connection-socket connection))
              (eq (ende-responses-ws-connection-phase connection) 'open)
              (eq (ende-websocket-state socket) 'open)
              (= (ende-responses-ws-request-prepared-generation request)
                 (ende-responses-ws-connection-generation connection))))))

(defun ende-responses-ws--send (request)
  "Offer REQUEST once per attempt, retaining it under backpressure."
  (when (and (ende-responses-ws--live-p request)
             (eq (ende-responses-ws-request-delivery request) 'unsent)
             (ende-responses-ws-request-payload request))
    ;; ON-WRITABLE may never arrive, or repeatedly offer too little space.
    (unless (ende-responses-ws-request-idle-timer request)
      (ende-responses-ws--idle request t))
    (let* ((attempt (ende-responses-ws-request-attempt request))
           (connection (ende-responses-ws-request-connection request))
           (socket (ende-responses-ws-connection-socket connection)))
      (condition-case nil
          (let* ((data (ende-responses-ws-request-payload request))
                 (file (plist-get data :file)))
            (when (and (ende-responses-ws--attempt-live-p request attempt socket)
                       (ende-transport-session-input-valid-p (ende-responses-ws-request-lifecycle request)))
              (if (ende-websocket-receive-pending-p socket)
                  (ende-responses-ws--retry request 'unsent-replacement)
                (setf (ende-responses-ws-request-delivery request) 'sending)
                (ende-responses-ws--record 'request-offered request
                                          :bytes (ende-responses-ws--payload-size data))
                (ende-websocket-set-receive-budget
                 socket (when-let* ((limit (ende-responses-ws-request-byte-limit request)))
                          (max 0 (- limit (ende-responses-ws-request-received-bytes request)))))
                (if (not file) (ende-websocket-send-text-bytes socket (plist-get data :data))
                  (let* ((source (plist-get data :wire-source))
                         (release (ende-request-retained-read source)))
                    (unwind-protect
                        (progn
                          (ende-websocket-send-text-file socket file release)
                          (setq release nil)
                          (ende-request-retained-release source (ende-responses-ws-request-lifecycle request)))
                      (when release (funcall release)))))
                (when (ende-responses-ws--attempt-live-p request attempt socket)
                  (setf (ende-responses-ws-request-payload request) nil
                        (ende-responses-ws-request-delivery request) 'accepted)
                  (ende-recorder-delivered (ende-transport-recording (ende-responses-ws-request-lifecycle request)))
                  (ende-responses-ws--record 'request-accepted request :scope 'local-queue)
                  (ende-responses-ws--idle request)))))
        (ende-websocket-backpressure
         ;; Rejected atomically: retain the offer until ON-WRITABLE.
         (when (ende-responses-ws--preparation-live-p request attempt)
           (setf (ende-responses-ws-request-delivery request) 'unsent)
           (ende-responses-ws--record 'request-blocked request)))
        ((error quit)
         (when (ende-responses-ws--preparation-live-p request attempt)
           (ende-responses-ws--fail request 'transport "Responses request submission failed")))))))

(defun ende-responses-ws--payload-size (data)
  "Return prepared DATA's byte count without reading its payload."
  (or (plist-get data :bytes)
      (if-let* ((file (plist-get data :file)))
          (file-attribute-size (file-attributes file))
        (length (plist-get data :data)))))

(defun ende-responses-ws--release-payload (request)
  "Release REQUEST's unaccepted wire source before retiring an attempt."
  (ende-request-retained-release
   (plist-get (ende-responses-ws-request-payload request) :wire-source)
   (ende-responses-ws-request-lifecycle request)))

(defun ende-responses-ws--refinalize (request &optional restart)
  "Prepare REQUEST from retained input, or RESTART a failed initial preparation."
  (let ((generation (ende-responses-ws-connection-generation
                     (ende-responses-ws-request-connection request)))
        (attempt (ende-responses-ws-request-attempt request)))
    (condition-case failure
        (if restart (funcall restart)
          (ende-request-reprepare
           (ende-responses-ws-request-lifecycle request) 'ende-responses-ws
           (ende-responses-ws-request-logical-request request)
           (ende-responses-ws-request-profile request) (ende-responses-ws-request-debug request)
           (apply-partially #'ende-responses-ws-send-prepared request attempt generation)
           (ende-responses-ws-finalization request)
           (apply-partially #'ende-responses-ws--preparation-live-p request attempt)
           (apply-partially #'ende-responses-ws--retry request 'preparation)))
      ((error quit)
       (when (ende-responses-ws--preparation-live-p request attempt)
         (let ((lifecycle (ende-responses-ws-request-lifecycle request)))
           (funcall (ende-transport-session-callback-error-handler lifecycle)
                    (ende-request-preparation-error
                     'ende-responses-ws (ende-responses-ws-request-profile request)
                     (ende-transport-session-callbacks lifecycle) "Responses preparation" failure))))))))

(defconst ende-responses-ws--connection-limit-message
  (concat "Responses websocket connection limit reached (60 minutes). "
          "Create a new websocket connection to continue.")
  "Exact expiry message for status 400 errors without a provider code.")

(defun ende-responses-ws--overloaded-p (error code status)
  "Match an explicit overload in raw Responses ERROR, CODE and STATUS."
  (let ((signals (list code (ende-protocol-json-get "type" error)))
        (status (or status (ende-protocol-json-get "status_code" error)
                    (ende-protocol-json-get "status" error))))
    (and (or (null status) (and (integerp status) (<= 500 status 599)))
         (not (cl-intersection signals '("authentication_error" "invalid_api_key" "permission_error"
                                         "insufficient_quota" "quota_exceeded" "usage_limit_reached"
                                         "subscription_sharing_usage_limit_exceeded"
                                         "rate_limit_error" "rate_limit_exceeded") :test #'equal))
         (or (cl-intersection signals '("overload" "overloaded" "overloaded_error" "server_overloaded"
                                        "server_is_overloaded" "model_overloaded" "engine_overloaded")
                              :test #'equal)
             (equal (or (ende-protocol-json-get "message" error)
                        (ende-protocol-json-get "detail" error) error)
                    "Our servers are currently overloaded. Please try again later.")))))

(defun ende-responses-ws--recover (request json)
  "Handle recoverable failures in validated JSON for REQUEST."
  (let ((type (ende-protocol-json-get "type" json)))
    (when (member type '("error" "response.failed"))
      (pcase-let* ((`(,error . ,status) (ende-protocol-responses-error json))
                   (rejection-code (ende-protocol-json-get "code" (ende-protocol-json-get "error" json)))
                   (code (or (ende-protocol-json-get "code" error) rejection-code
                             (ende-protocol-json-get "code" json)))
                   (reason
                    (cond
                     ((or (equal code "websocket_connection_limit_reached")
                          (and (null code) (eql status 400)
                               (equal (ende-protocol-json-get "message" error)
                                      ende-responses-ws--connection-limit-message)))
                      'connection-limit)
                     ((and (equal rejection-code "previous_response_not_found")
                           (equal type "error") (not (ende-responses-ws-request-response-id request)))
                      'missing-response)
                     ((ende-responses-ws--overloaded-p error code status) 'overload))))
        (when reason
          (ende-responses-ws--retry request reason error))))))

(defun ende-responses-ws--deadline-expired-p (request)
  "Return non-nil after REQUEST's original logical deadline."
  (when-let* ((deadline (ende-responses-ws-request-deadline request)))
    (>= (float-time) deadline)))

(defun ende-responses-ws--retry-delay (reason retry)
  "Return jittered backoff in seconds for REASON and one-based RETRY."
  (let ((jitter (/ (+ 800 (random 401)) 1000.0)))
    (if (eq reason 'overload)
        (min 60 (* (expt 2 (min 6 retry)) jitter))
      (min 4 (* (expt 2 (min 2 (1- retry))) jitter)))))

(defun ende-responses-retry-event (reason retry limit delay)
  "Describe RETRY of LIMIT for REASON and its scheduled DELAY in seconds."
  (list :type :response-restarted :reason reason :attempt retry :limit limit :delay delay
        :text (pcase reason
                ('audio-size "Audio exceeded the provider limit; retrying with a tool error.")
                ('overload (format "Server overloaded; retrying in %.1f seconds — attempt %d of %d."
                                   delay retry limit))
                ('preparation (format "Request preparation failed; retrying automatically — attempt %d of %d."
                                      retry limit))
                (_ (format "Connection interrupted; reconnecting automatically — attempt %d of %d."
                           retry limit)))))

(defun ende-responses-ws-retry-audio (request builder messages)
  "Replace REQUEST's rejected logical input using BUILDER and corrected MESSAGES."
  (ende-request-retained-release (ende-responses-ws-request-logical-request request)
                                 (ende-responses-ws-request-lifecycle request))
  (setf (ende-responses-ws-request-logical-request request) nil)
  (ende-responses-ws--retry request 'audio-size nil
                            (apply-partially #'ende-responses-ws-prepare request builder messages)))

(cl-defun ende-responses-ws--retry (request reason &optional rejection restart)
  "Retry REQUEST for REASON, reporting provider or worker REJECTION on exhaustion.
RESTART prepares input when there is no reusable logical request.
Return nil to let the provider handle an exhausted overload as usual."
  (unless (ende-responses-ws--live-p request) (cl-return-from ende-responses-ws--retry t))
  (setf (ende-responses-ws-request-retry-reason request) reason)
  (let ((budget (ende-responses-ws--retry-budget request)))
    (cond
     ((ende-responses-ws--deadline-expired-p request)
      (ende-responses-ws--fail request 'timeout "Responses request deadline exceeded" 'request))
     ((>= (ende-responses-ws-budget-retries budget) (ende-responses-ws-budget-limit budget))
      (setf (ende-transport-session-diagnostic-failure (ende-responses-ws-request-lifecycle request))
            'retries-exhausted)
      (when (eq reason 'overload) (cl-return-from ende-responses-ws--retry nil))
      (ende-responses-ws--fail
       request (if (ende-error-p rejection) (ende-error-kind rejection) 'transport)
       (if (ende-error-p rejection)
           (format "%s (automatic retries: %d)" (ende-error-message rejection)
                   (ende-responses-ws-budget-retries budget))
         (or (ende-transport-error-message rejection)
             "Responses automatic reconnection exhausted; completed work was preserved"))
       (when (eq reason 'connect-timeout) 'connect)))
     ((memq reason '(audio-size preparation connect-timeout missing-response connection-limit
                     unsent-replacement connection-lost overload))
      (let ((connection (ende-responses-ws-request-connection request)))
        (unless (or (eq reason 'preparation) (ende-responses-ws-connection-close-info connection))
          (ende-responses-ws--record 'ws-interrupted request :reason reason
                                    :deadline (when (eq reason 'connect-timeout) 'connect)
                                    :timeout-limit (when (eq reason 'connect-timeout)
                                                     (ende-responses-ws-request-connect-timeout request))))
        (ende-responses-ws--release-payload request)
        (cl-incf (ende-responses-ws-budget-retries budget))
        (cl-incf (ende-responses-ws-request-attempt request))
        (dolist (timer (list (ende-responses-ws-request-connect-timer request)
                            (ende-responses-ws-request-retry-timer request)
                            (ende-responses-ws-request-idle-timer request)))
          (when timer (cancel-timer timer)))
        (setf (ende-responses-ws-request-connect-timer request) nil
              (ende-responses-ws-request-retry-timer request) nil
              (ende-responses-ws-request-idle-timer request) nil
              (ende-responses-ws-request-payload request) nil
              (ende-responses-ws-request-delivery request) 'unsent
              (ende-responses-ws-request-response-id request) nil
              (ende-responses-ws-request-items-by-index request) nil
              (ende-responses-ws-request-item-indices request) nil
              (ende-responses-ws-request-prepared-generation request) nil)
        (ende-responses-ws--drop-socket connection)
        (ende-transport-session-next-attempt (ende-responses-ws-request-lifecycle request)
                                             (or rejection reason))
        (setf (ende-responses-ws-connection-phase connection) 'authenticating)
        (let* ((attempt (ende-responses-ws-request-attempt request))
               (retry (ende-responses-ws-budget-retries budget))
               (limit (ende-responses-ws-budget-limit budget))
               (delay (if (eq reason 'audio-size) 0 (ende-responses-ws--retry-delay reason retry))))
          (condition-case nil
              (funcall (ende-responses-ws-request-on-retry request) attempt
                       (ende-responses-retry-event reason retry limit delay)
                       (lambda (headers)
                         (ende-responses-ws--retry-ready request attempt headers delay restart)))
            ((error quit)
             (when (ende-responses-ws--preparation-live-p request attempt)
               (ende-responses-ws--fail request 'callback "Responses retry callback failed")))))))
     (t (ende-responses-ws--fail request 'transport "Responses connection failed"))))
  t)

(defun ende-responses-ws--retry-ready (request attempt headers delay &optional restart)
  "Accept HEADERS for REQUEST's ATTEMPT and schedule RESTART after DELAY."
  (when (and (ende-responses-ws--preparation-live-p request attempt)
             (eq (ende-responses-ws-connection-phase
                  (ende-responses-ws-request-connection request)) 'authenticating))
    (if (ende-responses-ws--deadline-expired-p request)
        (ende-responses-ws--fail request 'timeout "Responses request deadline exceeded" 'request)
      (let ((connection (ende-responses-ws-request-connection request)))
        (dolist (header headers)
          (unless (ende-curl--valid-header-p header) (error "Invalid WebSocket header")))
        (setf (ende-responses-ws-connection-headers connection) (mapcar #'copy-sequence headers)
              (ende-responses-ws-connection-phase connection) 'backoff)
        (setf (ende-responses-ws-request-retry-timer request)
              (run-at-time delay nil #'ende-responses-ws--begin-attempt request attempt restart))
        (ende-responses-ws--record 'retry-scheduled request :delay delay
                                  :reason (ende-responses-ws-request-retry-reason request))))))

(defun ende-responses-ws--begin-attempt (request attempt &optional restart)
  "Prepare REQUEST after ATTEMPT's backoff, using RESTART if needed."
  (when (and (ende-responses-ws--preparation-live-p request attempt)
             (eq (ende-responses-ws-connection-phase
                  (ende-responses-ws-request-connection request)) 'backoff))
    (setf (ende-responses-ws-request-retry-timer request) nil)
    (if (ende-responses-ws--deadline-expired-p request)
        (ende-responses-ws--fail request 'timeout "Responses request deadline exceeded" 'request)
      (setf (ende-responses-ws-connection-phase
             (ende-responses-ws-request-connection request)) 'preparing)
      (when (or restart (ende-responses-ws-request-logical-request request))
        (ende-responses-ws--refinalize request restart)))))

(defun ende-responses-ws--open (connection socket)
  "Send the prepared request when CONNECTION's current SOCKET opens."
  (when (and (ende-responses-ws--eligible-p connection)
             (eq socket (ende-responses-ws-connection-socket connection)))
    (setf (ende-responses-ws-connection-phase connection) 'open)
    (when-let* ((request (ende-responses-ws-connection-active connection)))
      (ende-responses-ws--record 'ws-open request :http-status 101)
      (when-let* ((timer (ende-responses-ws-request-connect-timer request)))
        (cancel-timer timer)
        (setf (ende-responses-ws-request-connect-timer request) nil))
      (ende-responses-ws--send request))))

(defun ende-responses-ws--validate-item (request index id &optional introduce item)
  "Validate INDEX and ID for REQUEST, optionally INTRODUCE ITEM's identity."
  (unless (and (natnump index) (stringp id) (not (string-empty-p id)))
    (error "Missing Responses item identity"))
  (let* ((items (ende-responses-ws-request-items-by-index request))
         (indices (ende-responses-ws-request-item-indices request))
         (known (gethash index items))
         (known-id (car known))
         (identity
          (when item
            (let* ((type (ende-protocol-json-get "type" item))
                   (identity (list id type)))
              (when (equal type "function_call")
                (setq identity
                      (append identity
                              (list (ende-protocol-json-get "call_id" item)
                                    (ende-protocol-json-get "name" item))))
                (unless (stringp (ende-protocol-json-get "arguments" item))
                  (error "Missing Responses function arguments")))
              (unless (cl-every (lambda (value) (and (stringp value) (not (string-empty-p value))))
                                identity)
                (error "Missing Responses item identity"))
              (append identity (list (ende-protocol-json-get "namespace" item))))))
         (known-index (gethash id indices)))
    (when (and identity known (not (equal identity known)))
      (error "Responses item identity changed"))
    (unless (if introduce
                (and (or (null known-id) (equal known-id id))
                     (or (null known-index) (eql known-index index)))
              (and (equal known-id id) (eql known-index index)))
      (error "Responses item does not belong to this output index"))
    (when introduce
      (puthash index identity items)
      (puthash id index indices))))

(defun ende-responses-ws--validate-event (request json)
  "Validate JSON's response and item ownership for REQUEST's current attempt."
  (let* ((type (ende-protocol-json-get "type" json))
         (response (ende-protocol-json-get "response" json))
         (id (ende-protocol-json-get "id" response))
         (current (ende-responses-ws-request-response-id request))
         (terminal (member type '("response.completed" "response.done"
                                  "response.incomplete" "response.failed"))))
    (if (equal type "response.created")
        (progn
          (unless (and (not current) (stringp id) (not (string-empty-p id))
                       (not (gethash id (ende-responses-ws-connection-completed-ids
                                         (ende-responses-ws-request-connection request)))))
            (error "Invalid Responses creation event"))
          (setq current id)
          (setf (ende-responses-ws-request-response-id request) id
                (ende-responses-ws-request-items-by-index request) (make-hash-table :test #'eql)
                (ende-responses-ws-request-item-indices request) (make-hash-table :test #'equal)))
      (when (and (string-prefix-p "response." type) (not current))
        (error "Responses event precedes creation")))
    (when (or terminal (member type '("response.created" "response.in_progress"))
              (ende-protocol-json-has-key-p "response" json))
      (unless (and current (equal id current))
        (error "Responses snapshot belongs to another response")))
    (when (ende-protocol-json-has-key-p "response_id" json)
      (unless (and current (equal (ende-protocol-json-get "response_id" json) current))
        (error "Responses event belongs to another response")))
    (let ((index (ende-protocol-json-get "output_index" json))
          (item-id (ende-protocol-json-get "item_id" json))
          (indexed (member type '("response.output_text.delta" "response.output_text.done"
                                  "response.reasoning_summary_text.delta" "response.reasoning_summary_text.done"
                                  "response.function_call_arguments.delta" "response.function_call_arguments.done"))))
      (when (member type '("response.output_item.added" "response.output_item.done"))
        (let ((item (ende-protocol-json-get "item" json))
              (added (equal type "response.output_item.added")))
          (when (and added (gethash index (ende-responses-ws-request-items-by-index request)))
            (error "Duplicate Responses output item"))
          (ende-responses-ws--validate-item
           request index (ende-protocol-json-get "id" item) added item)))
      (when (or indexed (ende-protocol-json-has-key-p "item_id" json)
                (ende-protocol-json-has-key-p "output_index" json))
        (ende-responses-ws--validate-item
         request
         (if (or indexed (ende-protocol-json-has-key-p "output_index" json)) index
           (gethash item-id (ende-responses-ws-request-item-indices request)))
         (if (or indexed (ende-protocol-json-has-key-p "item_id" json)) item-id
           (car (gethash index (ende-responses-ws-request-items-by-index request)))))))
    (when (and terminal
               (or (member type '("response.completed" "response.done"))
                   (ende-protocol-json-has-key-p "output" response)))
      (let ((output (ende-protocol-json-get "output" response)))
        (unless (vectorp output) (error "Invalid Responses output snapshot"))
        (cl-loop for item across output for index from 0 do
                 (when (and (ende-protocol-json-has-key-p "output_index" item)
                            (not (eql (ende-protocol-json-get "output_index" item) index)))
                   (error "Responses snapshot reorders output items"))
                 (ende-responses-ws--validate-item
                  request index (ende-protocol-json-get "id" item) t item))
        (unless (= (length output) (hash-table-count (ende-responses-ws-request-items-by-index request)))
          (error "Responses snapshot omits known output items"))))))

(cl-defun ende-responses-ws--message (connection socket message-type text)
  "Consume a complete decoded event from CONNECTION's current SOCKET."
  (when (and (ende-responses-ws--eligible-p connection)
             (eq socket (ende-responses-ws-connection-socket connection)))
    (when-let* ((request (ende-responses-ws-connection-active connection)))
      (when (and (ende-responses-ws--live-p request)
                 (memq (ende-responses-ws-request-delivery request) '(sending accepted)))
        (let ((attempt (ende-responses-ws-request-attempt request))
              (bytes (string-bytes text)))
          (condition-case nil
              (progn
                (unless (eq message-type 'text) (error "Expected text event"))
                (ende-recorder-received (ende-transport-recording (ende-responses-ws-request-lifecycle request)) text)
                ;; Transport framing/UTF-8 and partial-message bounds belong to
                ;; ende-websocket.  These counters describe application input.
                (cl-incf (ende-responses-ws-request-received-bytes request) bytes)
                (if (or (and (ende-responses-ws-request-byte-limit request)
                             (> (ende-responses-ws-request-received-bytes request)
                                (ende-responses-ws-request-byte-limit request)))
                        (and (ende-responses-ws-request-event-limit request)
                             (> bytes (ende-responses-ws-request-event-limit request))))
                    (ende-responses-ws--fail request 'resource "Responses input exceeds byte limit")
                  (let* ((json (ende-protocol-json-read-string text))
                         (type (ende-protocol-json-get "type" json)))
                    (cl-incf (ende-responses-ws-request-messages request))
                    (unless (stringp type) (error "Missing Responses event type"))
                    (when-let* ((output (ende-protocol-json-get
                                        "output" (ende-protocol-json-get "response" json)))
                                (failure (ende-protocol-output-items-error (length output))))
                      (ende-responses-ws--fail request 'resource (ende-error-message failure))
                      (cl-return-from ende-responses-ws--message nil))
                    (when (memq (intern-soft type)
                                '(response.created response.in_progress response.completed response.done
                                  response.incomplete response.failed error response.output_text.delta
                                  response.output_item.added response.output_item.done
                                  response.reasoning_summary_text.delta response.function_call_arguments.delta
                                  response.function_call_arguments.done))
                      (setf (ende-responses-ws-request-last-event request) (intern-soft type)))
                    (unless (ende-transport-session-response-seen (ende-responses-ws-request-lifecycle request))
                      (apply #'ende-transport-session-first-response
                             (ende-responses-ws-request-lifecycle request)
                             (ende-responses-ws--details request)))
                    (ende-responses-ws--validate-event request json)
                    (unless (ende-responses-ws--recover request json)
                      (funcall (ende-responses-ws-request-on-json request) json)
                      (when (and (ende-responses-ws--attempt-live-p request attempt socket)
                                 (member type '("response.completed" "response.done" "response.incomplete")))
                        (funcall (ende-responses-ws-request-on-complete request)))))))
            ((error quit)
             (when (ende-responses-ws--preparation-live-p request attempt)
               (ende-responses-ws--fail request 'protocol "Invalid Responses WebSocket event")))))))))

(defun ende-responses-ws--closed (connection socket info)
  "Retire SOCKET using only public, structured close INFO."
  (when (and (not (ende-responses-ws-connection-closed connection))
             (eq socket (ende-responses-ws-connection-socket connection)))
    (setf (ende-responses-ws-connection-closing connection) t
          (ende-responses-ws-connection-close-info connection)
          (list :close-code (plist-get info :code) :cause (plist-get info :cause)
                :clean (plist-get info :clean) :deadline (plist-get info :deadline)
                :timeout-limit
                (plist-get (ende-responses-ws-connection-diagnostic-limits connection)
                           (pcase (plist-get info :deadline)
                             ('handshake :handshake-timeout) ('assembly :message-timeout) ('close :closing-timeout)))))
    (apply #'ende-diagnostics-record 'ws-closed (ende-responses-ws-connection-diagnostics connection)
           :transport 'websocket (ende-responses-ws-connection-close-info connection))
    (let ((request (ende-responses-ws-connection-active connection))
          (cause (plist-get info :cause))
          (code (plist-get info :code)))
      (when request
        (ende-responses-ws--record 'ws-interrupted request))
      (cond
       ((not request) (ende-responses-ws--discard connection))
       ((eq cause 'size)
        (ende-responses-ws--fail request 'resource "Responses transport limit exceeded"))
       ((memq cause '(protocol utf8 application))
        (ende-responses-ws--fail request 'protocol "Invalid Responses WebSocket event"))
       ((or (null code) (memq code '(1000 1001 1006 1011 1012 1013 1014)))
        (ende-responses-ws--retry request 'connection-lost))
       (t (ende-responses-ws--fail request 'transport "Responses connection rejected"))))))

(defun ende-responses-ws--connect (connection)
  "Start CONNECTION through the public asynchronous WebSocket API."
  (let* ((request (ende-responses-ws-connection-active connection))
         (data (ende-responses-ws-request-payload request))
         (size (ende-responses-ws--payload-size data))
         (message-limit (min (or (ende-responses-ws-request-event-limit request) most-positive-fixnum)
                             (or (ende-responses-ws-request-byte-limit request) most-positive-fixnum)))
         (output-limit (max 1 size message-limit))
         (header-limit (or (ende-responses-ws-connection-header-limit connection)
                           most-positive-fixnum))
         (limits (list :message-bytes message-limit
                       :frame-bytes message-limit
                       :write-frame-bytes (min 16384 output-limit)
                       :write-message-bytes output-limit
                       :output-bytes output-limit
                       :input-bytes (max 14 (+ 14 message-limit) (or header-limit 0))
                       :handshake-timeout (max 1 (ceiling (ende-responses-ws-request-connect-timeout request))))))
    (setq limits (append limits (list :header-bytes header-limit :line-bytes header-limit)))
    (ende-responses-ws--correlate connection request t)
    (setf (ende-responses-ws-connection-diagnostic-limits connection)
          (append limits ende-websocket--default-limits))
    (setf (ende-responses-ws-connection-output-limit connection) output-limit
          (ende-responses-ws-request-reused request) nil
          (ende-responses-ws-connection-phase connection) 'connecting
          (ende-responses-ws-connection-created connection) (float-time))
    (ende-responses-ws--record 'ws-connecting request
                              :timeout-limit (ende-responses-ws-request-connect-timeout request))
    (setf (ende-responses-ws-request-connect-timer request)
          (run-at-time (ende-responses-ws-request-connect-timeout request) nil
                       #'ende-responses-ws--attempt-timeout request
                       (ende-responses-ws-request-attempt request) 'connect))
    (let ((default-directory (ende-curl-local-directory)))
      (setf (ende-responses-ws-connection-socket connection)
            (ende-websocket-connect
             (ende-responses-ws-connection-url connection)
             :headers (mapcar (lambda (header)
                                (string-match ": *" header)
                                (cons (substring header 0 (match-beginning 0))
                                      (substring header (match-end 0))))
                              (ende-responses-ws-connection-headers connection))
             :limits limits
             :on-open (apply-partially #'ende-responses-ws--open connection)
             :on-message (apply-partially #'ende-responses-ws--message connection)
             :on-close (apply-partially #'ende-responses-ws--closed connection)
             :on-writable (lambda (socket)
                            (when (eq socket (ende-responses-ws-connection-socket connection))
                              (when-let* ((active (ende-responses-ws-connection-active connection)))
                                (when (and (eq (ende-responses-ws-request-delivery active) 'unsent)
                                           (ende-responses-ws-request-payload active))
                                  (ende-responses-ws--record 'request-writable active))
                                (ende-responses-ws--send active)))))))))

(defun ende-responses-ws-send-prepared (request attempt generation data body record)
  "Open or reuse REQUEST's socket and send prepared DATA, BODY and RECORD."
  (if (not (ende-responses-ws--preparation-live-p request attempt))
      (progn
        (ende-request-retained-release (plist-get data :wire-source)
                                       (ende-responses-ws-request-lifecycle request))
        (ende-ignore-errors #'ende-debug-record-completion record 'discarded nil nil nil))
    (condition-case nil
        (let ((connection (ende-responses-ws-request-connection request)))
          (setf (ende-responses-ws-request-prepared-generation request) generation
                (ende-responses-ws-request-logical-request request) (plist-get data :retained)
                (ende-responses-ws-request-payload request) data)
          (cond
           ((/= generation (ende-responses-ws-connection-generation connection))
            (ende-ignore-errors #'ende-debug-record-completion record 'discarded nil nil nil)
            (ende-responses-ws--retry request 'unsent-replacement))
           ((and (eq (ende-responses-ws-connection-phase connection) 'open)
                 (> (ende-responses-ws--payload-size data)
                    (ende-responses-ws-connection-output-limit connection)))
            (ende-ignore-errors #'ende-debug-record-completion record 'discarded nil nil nil)
            (ende-responses-ws--release-payload request)
            (setf (ende-responses-ws-request-payload request) nil
                  (ende-responses-ws-request-prepared-generation request) nil)
            (ende-responses-ws--drop-socket connection)
            (setf (ende-responses-ws-connection-phase connection) 'preparing)
            (ende-responses-ws--refinalize request))
           (t
            (funcall (ende-responses-ws-request-on-prepared request) body record)
            (when (ende-responses-ws--preparation-live-p request attempt)
              (ende-transport-session-start (ende-responses-ws-request-lifecycle request))
              (if (eq (ende-responses-ws-connection-phase connection) 'open)
                  (progn
                    (ende-responses-ws--record 'ws-reused request)
                    (ende-responses-ws--send request))
                (unless (ende-responses-ws-connection-socket connection)
                  (ende-responses-ws--connect connection)))))))
      (ende-websocket-backpressure
       (when (ende-responses-ws--preparation-live-p request attempt)
         (ende-responses-ws--retry request 'connection-limit)))
      ((error quit)
       (when (ende-responses-ws--preparation-live-p request attempt)
         (ende-responses-ws--fail request 'transport "Could not send Responses WebSocket request"))))))

(provide 'ende-responses-ws)
;;; ende-responses-ws.el ends here
