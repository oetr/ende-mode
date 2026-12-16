;;; ende-transport.el --- Shared transport helpers for ende -*- lexical-binding: t; -*-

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

;; Small, protocol-independent helpers shared by streaming transports.

;;; Code:

(require 'cl-lib)
(require 'ende-core)
(require 'ende-recorder)
(require 'ende-protocol)
(require 'ende-diagnostics)

(cl-defstruct (ende-transport-session
               (:constructor ende-transport--make-session))
  "Shared lifecycle state for one asynchronous transport request."
  callbacks callback-error-handler process process-buffer stderr-buffer
  stderr-process headers-file config-file terminal auxiliary-cancellers
  (idle-timeout ende-response-idle-timeout)
  started-at duration-ms diagnostics diagnostic-details diagnostic-failure response-seen)

(defun ende-transport-session-create (callbacks callback-error-handler &optional profile)
  "Create a session for CALLBACKS and CALLBACK-ERROR-HANDLER.
Freeze numeric correlation from optional PROFILE, without retaining it."
  (ende-transport--make-session
   :callbacks callbacks
   :callback-error-handler callback-error-handler
   :diagnostics (ende-diagnostics-context-create (plist-get profile :job-id) t)))

(defun ende-transport-session-next-attempt (session reason)
  "Advance SESSION's physical attempt for REASON without changing logical identity."
  (ende-recorder-retry (ende-transport-recording session) reason)
  (when-let* ((context (ende-transport-session-diagnostics session)))
    (setq context (copy-ende-diagnostics-context context))
    (cl-incf (ende-diagnostics-context-attempt context))
    (setf (ende-diagnostics-context-connection context) nil
          (ende-transport-session-diagnostics session) context))
  (setf (ende-transport-session-response-seen session) nil
        (ende-transport-session-diagnostic-details session) nil
        (ende-transport-session-diagnostic-failure session) nil))

(defun ende-transport-recording (session)
  "Return SESSION's logical recorder turn, independent of diagnostics."
  (plist-get (ende-transport-session-callbacks session) :recording))

(defun ende-transport-session-first-response (session &rest fields)
  "Record the first response milestone for SESSION's attempt with FIELDS."
  (unless (ende-transport-session-response-seen session)
    (setf (ende-transport-session-response-seen session) t)
    (apply #'ende-diagnostics-record 'response-first
           (ende-transport-session-diagnostics session)
           :elapsed (when-let* ((start (ende-transport-session-started-at session)))
                      (max 0 (- (float-time) start)))
           fields)))

(defun ende-transport-session-start (session &optional started-at)
  "Start a fresh request interval for SESSION."
  (setf (ende-transport-session-started-at session) (or started-at (float-time))
        (ende-transport-session-duration-ms session) nil))

(defun ende-transport-session-duration (session)
  "Freeze and return SESSION's request duration in milliseconds."
  (or (ende-transport-session-duration-ms session)
      (setf (ende-transport-session-duration-ms session)
            (ende-duration-ms (ende-transport-session-started-at session)))))

(defun ende-transport-session-invoke (session name &rest arguments)
  "Invoke callback NAME for SESSION with ARGUMENTS, safely."
  (when (plist-get (ende-transport-session-callbacks session) name)
    (condition-case callback-error
        (apply (plist-get (ende-transport-session-callbacks session) name)
               arguments)
      ((error quit)
       (unless (eq name :on-error)
         (let ((handler
                (ende-transport-session-callback-error-handler session)))
           (when handler
             (funcall
              handler
              (ende-error-create
               :kind 'callback
               :message (error-message-string callback-error))))))))))

(defun ende-transport-session-input-valid-p (session)
  "Check SESSION's immutable input before preparing or offering it for delivery."
  (and (not (ende-transport-session-terminal session))
       (if-let* ((check (plist-get (ende-transport-session-callbacks session) :check-input)))
           (condition-case failure (progn (funcall check) t)
             ((error quit)
              (funcall (ende-transport-session-callback-error-handler session)
                       (ende-error-create :kind 'callback :message (error-message-string failure)))
              nil))
         t)))

(defun ende-transport-session-add-canceller (session cancel)
  "Register CANCEL as an auxiliary resource owned by SESSION."
  (when (functionp cancel)
    (if (ende-transport-session-terminal session)
        (ende-ignore-errors cancel)
      (push cancel (ende-transport-session-auxiliary-cancellers session)))))

(defun ende-transport-session-set-resources (session request)
  "Copy transport resource handles from REQUEST into SESSION."
  (when-let* ((started-at (plist-get request :started-at)))
    (ende-transport-session-start session started-at))
  (setf (ende-transport-session-process session)
        (plist-get request :process)
        (ende-transport-session-process-buffer session)
        (plist-get request :response-buffer)
        (ende-transport-session-stderr-buffer session)
        (plist-get request :stderr-buffer)
        (ende-transport-session-stderr-process session)
        (plist-get request :stderr-process)
        (ende-transport-session-headers-file session)
        (plist-get request :headers-file)
        (ende-transport-session-config-file session)
        (plist-get request :config-file)))

(defun ende-transport-cleanup-resources (buffers files &optional processes)
  "Kill BUFFERS, delete FILES, and terminate PROCESSES safely."
  (dolist (process processes)
    (when (processp process)
      (ende-ignore-errors #'delete-process process)))
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (ende-ignore-errors #'kill-buffer buffer)))
  (dolist (file files)
    (when (and file (file-exists-p file))
      (ende-ignore-errors #'delete-file file))))

(defun ende-transport-session-cleanup (session)
  "Release all process resources owned by SESSION."
  (let ((cancellers (ende-transport-session-auxiliary-cancellers session)))
    (setf (ende-transport-session-auxiliary-cancellers session) nil)
    (dolist (cancel cancellers)
      (ende-ignore-errors cancel)))
  (ende-transport-cleanup-resources
   (list (ende-transport-session-process-buffer session)
         (ende-transport-session-stderr-buffer session))
   (list (ende-transport-session-headers-file session)
         (ende-transport-session-config-file session))
   (list (ende-transport-session-process session)
         (ende-transport-session-stderr-process session)))
  (setf (ende-transport-session-process session) nil
        (ende-transport-session-process-buffer session) nil
        (ende-transport-session-stderr-buffer session) nil
        (ende-transport-session-stderr-process session) nil
        (ende-transport-session-headers-file session) nil
        (ende-transport-session-config-file session) nil))

(defun ende-transport-session-transfer (session)
  "Mark SESSION transferred to another transport and release its callbacks."
  (unless (ende-transport-session-terminal session)
    (setf (ende-transport-session-terminal session) 'transferred
          (ende-transport-session-callbacks session) nil)))

(defun ende-transport-session-settle
    (session outcome value &optional partial-result)
  "Settle SESSION once and dispatch VALUE with optional PARTIAL-RESULT."
  (unless (ende-transport-session-terminal session)
    (when-let* ((duration (ende-transport-session-duration session)))
      (when (and (eq outcome 'success) (listp value))
        (setq value (plist-put (copy-sequence value) :duration-ms duration)))
      (when partial-result
        (setq partial-result (plist-put (copy-sequence partial-result) :duration-ms duration))))
    (setf (ende-transport-session-terminal session) outcome)
    (let ((context (ende-transport-session-diagnostics session))
          (fields (append
                   (ende-transport-session-diagnostic-details session)
                   (list :elapsed (when-let* ((duration (ende-transport-session-duration-ms session)))
                                    (/ duration 1000.0))))))
      (if (eq outcome 'success)
          (apply #'ende-diagnostics-record 'response-done context fields)
        (ende-diagnostics-fail context value fields
                               (ende-transport-session-diagnostic-failure session))))
    (let ((process (ende-transport-session-process session)))
      (when (processp process)
        (process-put process :ende-settled t)
        (when (process-live-p process)
          (ende-ignore-errors #'delete-process process))))
    (ende-transport-session-cleanup session)
    (unwind-protect
        (progn
          (when-let* ((duration (ende-transport-session-duration-ms session)))
            (ende-transport-session-invoke
             session :on-event (list :type :duration :duration-ms duration)))
          (when partial-result
            (ende-transport-session-invoke
             session :on-event
             (list :type :partial-result :result partial-result)))
          (if (eq outcome 'success)
              (ende-transport-session-invoke session :on-done value)
            (ende-transport-session-invoke
             session :on-event
             (list :type :error :error value :result partial-result))
            (ende-transport-session-invoke session :on-error value)))
      (setf (ende-transport-session-callbacks session) nil))))

(defun ende-transport-byte-prefix (text max-bytes)
  "Return the longest character prefix of TEXT within MAX-BYTES."
  (if (<= (string-bytes text) max-bytes)
      text
    (let ((low 0)
          (high (length text)))
      (while (< low high)
        (let ((middle (/ (+ low high 1) 2)))
          (if (<= (string-bytes (substring text 0 middle)) max-bytes)
              (setq low middle)
            (setq high (1- middle)))))
      (substring text 0 low))))

(defun ende-transport-safe-error-text (text)
  "Prevent private provider payloads from entering error messages."
  (let ((case-fold-search t))
    (cond
     ((not (stringp text)) text)
     ((string-match-p
       "encrypted_content\\|prompt_cache_key\\|session[-_]id\\|authorization[\"[:space:]]*[:=]\\|\\bbearer[[:space:]]+\\|\\(?:access\\|refresh\\|id\\)[-_]token"
       text)
      "Provider error contained private replay or cache data (payload redacted)")
     ((string-match-p "data:image/\\|b64_json\\|image_generation_call" text)
      "Provider error contained image data (payload redacted)")
     (t
      (setq text (replace-regexp-in-string ende-protocol-audio-payload-regexp "[encoded payload redacted]" text t t))
      (replace-regexp-in-string
       (rx word-start "api" (any " _-") "key" (optional " provided")
           (* (any "\"' ")) (any ":=") (* (any "\"' "))
           (group (+ (not (any "\"' \t\r\n,;")))))
       "[redacted]" (replace-regexp-in-string
                     (rx word-start "sk-" (+ (any alnum "_*-"))) "[redacted]" text t t)
       t t 1)))))

(defun ende-transport-error-message (payload)
  "Return the bounded, safe explanation from a parsed provider error PAYLOAD."
  (let ((error (ende-protocol-json-get "error" payload)))
    (cl-loop for text in (list (ende-protocol-json-get "message" error)
                               (ende-protocol-json-get "detail" error) error
                               (ende-protocol-json-get "message" payload)
                               (ende-protocol-json-get "detail" payload) payload)
             when (stringp text)
             thereis (ende-bounded-single-line (ende-transport-safe-error-text text) 1000 t))))

(defun ende-transport-error-detail (preview)
  "Return a useful provider error detail parsed from PREVIEW, or nil."
  (ende-transport-error-message (ignore-errors (ende-protocol-json-read-string preview))))

(provide 'ende-transport)

;;; ende-transport.el ends here
