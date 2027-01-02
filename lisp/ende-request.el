;;; ende-request.el --- Asynchronous multimodal request preparation -*- lexical-binding: t; -*-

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

;; Asynchronous multimodal request preparation for Ende.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ende-core)
(require 'ende-file)
(require 'ende-transport)
(require 'ende-content)
(require 'ende-dedup)
(require 'ende-curl)
(require 'ende-debug)
(require 'ende-worker)
(require 'ende-provider-config)

(declare-function ende-queue-live-job-by-id "ende-queue" (id))
(declare-function ende--validate-messages "ende-operations" (messages))
(declare-function ende-responses-worker-profile "ende-codex" (builder profile))
(declare-function ende-responses-worker-body "ende-codex" (messages profile))
(declare-function ende-responses-worker-segment "ende-codex" (messages profile snapshot))

(define-error 'ende-request-history-unavailable
  "Native reasoning history unavailable: restore the chat store and enable replay, or start a fresh context with a visible handoff")

(cl-defstruct ende-request-retained
  source owner (readers 0) debug-origin release-parent)

(defun ende-request-retained--collect (retained)
  "Release RETAINED's source only after its owner and worker readers leave."
  (when (and (not (ende-request-retained-owner retained))
             (zerop (ende-request-retained-readers retained)))
    (when-let* ((source (ende-request-retained-source retained))
                (file (or (plist-get source :full-file) (plist-get source :file))))
      (ende-ignore-errors #'delete-file file))
    (when-let* ((release (ende-request-retained-release-parent retained)))
      (setf (ende-request-retained-release-parent retained) nil)
      (funcall release))
    (setf (ende-request-retained-source retained) nil
          (ende-request-retained-debug-origin retained) nil)))

(defun ende-request-retained-release (retained owner)
  "Idempotently release OWNER's claim on RETAINED."
  (when (and retained (eq owner (ende-request-retained-owner retained)))
    (setf (ende-request-retained-owner retained) nil)
    (ende-request-retained--collect retained)))

(defun ende-request-retained-read (retained)
  "Protect RETAINED during preparation; return an idempotent reader release."
  (when retained
    (cl-incf (ende-request-retained-readers retained))
    (let (released)
      (lambda ()
        (unless released
          (setq released t)
          (cl-decf (ende-request-retained-readers retained))
          (ende-request-retained--collect retained))))))

(defun ende-request--retain (source lifecycle)
  "Give LIFECYCLE initial ownership of immutable logical SOURCE."
  (let ((retained (make-ende-request-retained :source source :owner lifecycle)))
    (ende-transport-session-add-canceller
     lifecycle (lambda () (ende-request-retained-release retained lifecycle)))
    retained))

(defconst ende-request--media-byte-limit (* 64 1024 1024))
(defconst ende-request--media-file-limit 128)

(defvar ende-request--media-files nil
  "Retained captures across live jobs and in-flight request workers.
Unowned files count against the same budget until the last reader leaves.")

(defun ende-request--release-media (readers)
  "Release READERS and forget collected media files."
  (mapc #'funcall readers)
  (setq ende-request--media-files
        (cl-delete-if-not #'ende-request-retained-source ende-request--media-files)))

(defun ende-request--clear-media (&optional job event)
  "On settlement EVENT release JOB's media, or all owners on queue abort."
  (when (or (not event) (eq (plist-get event :type) :settled))
    (dolist (entry ende-request--media-files)
      (ende-request-retained-release entry (or job (ende-request-retained-owner entry))))
    (ende-request--release-media nil)))

(defun ende-request--shutdown-media ()
  "Remove even files whose worker callbacks cannot run at Emacs exit."
  (dolist (entry ende-request--media-files)
    (ende-ignore-errors #'delete-file (plist-get (ende-request-retained-source entry) :file))))

(add-hook 'ende-job-event-functions #'ende-request--clear-media)
(add-hook 'ende-queue-abort-functions #'ende-request--clear-media)
(add-hook 'kill-emacs-hook #'ende-request--shutdown-media)

(defun ende-request--store-media (job bytes digest)
  "Stage BYTES with DIGEST for JOB, without inheriting buffer write hooks."
  (when-let* ((directory (ende-file-ram-directory))
              (available (nth 2 (file-system-info directory)))
              ((<= (length bytes) available)))
    (let* ((file-name-handler-alist nil)
           (file (make-temp-file (expand-file-name "ende-media-" directory)))
           (coding-system-for-write 'no-conversion) (buffer-file-format nil) (create-lockfiles nil)
           (write-region-annotate-functions nil) (write-region-post-annotation-function nil)
           stored)
      (unwind-protect
          (progn
            (write-region bytes nil file nil 'silent)
            (let ((entry (make-ende-request-retained
                          :owner job :source (list :file file :size (length bytes) :digest digest))))
              (push entry ende-request--media-files)
              (setq stored entry)))
        (unless stored (ende-ignore-errors #'delete-file file))))))

(defun ende-request--media-file (job bytes)
  "Retain BYTES for JOB or return nil to send them through the pipe.
Without a live JOB, only the preparing worker holds the file."
  (let ((size (length bytes)) (digest (secure-hash 'sha256 bytes)))
    (or (and job
             (cl-loop for entry in ende-request--media-files
                      for source = (ende-request-retained-source entry)
                      when (and (eq job (ende-request-retained-owner entry))
                                (equal digest (plist-get source :digest))
                                (file-regular-p (plist-get source :file))) return entry))
        (when (and (< (length ende-request--media-files) ende-request--media-file-limit)
                   (<= (+ size (cl-loop for entry in ende-request--media-files
                                        sum (plist-get (ende-request-retained-source entry) :size)))
                       ende-request--media-byte-limit))
          (ignore-errors (ende-request--store-media job bytes digest))))))

(defun ende-request--worker-input (messages job-id &optional batch)
  "Return (INPUT REFERENCES RELEASE) for one worker reading MESSAGES.
Only the separate position table carries host-generated filenames.  BATCH
members have no individual JOB-ID here, so never use the group owner's cache."
  (let ((job (and (not batch) job-id (fboundp 'ende-queue-live-job-by-id)
                  (ende-queue-live-job-by-id job-id)))
        references readers)
    (cl-labels
        ((pack (items &optional member)
           (cl-loop for message in items for i from 0
                    for content = (ende-content-body message)
                    for parts = content do
                    (when (consp content)
                      (cl-loop for part in content for j from 0
                               for data = (plist-get part :data)
                               when (and (memq (plist-get part :type) '(:image :audio))
                                         (stringp data) (not (multibyte-string-p data))) do
                               (when-let* ((entry (ende-request--media-file job data)))
                                 (push (ende-request-retained-read entry) readers)
                                 (push (list member i j (ende-request-retained-source entry)) references)
                                 (when (eq content parts) (setq parts (copy-sequence content)))
                                 (setf (nth j parts) (plist-put (copy-sequence part) :data nil)))))
                    collect (cond ((eq content parts) message)
                                  ((stringp (car message)) (cons (car message) parts))
                                  (t (plist-put (copy-sequence message) :content parts))))))
      (condition-case err
          (let ((input (if batch
                           (cl-loop for member in messages for index from 0
                                    collect (plist-put (copy-sequence member) :messages
                                                       (pack (plist-get member :messages) index)))
                         (pack messages))))
            (list input references (and readers (apply-partially #'ende-request--release-media readers))))
        ((error quit) (ende-request--release-media readers) (signal (car err) (cdr err)))))))

(defun ende-request--restore-media (messages references)
  "Restore captured bytes at REFERENCES in the worker's private MESSAGES."
  (pcase-dolist (`(,member ,i ,j ,source) references)
    (let* ((items (if member (plist-get (nth member messages) :messages) messages))
           (part (nth j (ende-content-body (nth i items))))
           (file (plist-get source :file))
           (bytes (and (not (file-symlink-p file)) (file-regular-p file)
                       (ende-artifact--read-bytes file (plist-get source :size)))))
      (unless (and bytes (equal (secure-hash 'sha256 bytes) (plist-get source :digest)))
        (error "Captured media changed during request preparation"))
      (setf (plist-get part :data) bytes))))

(defun ende-request-resolve-messages (messages)
  "Resolve deferred sources in MESSAGES and validate their actual size."
  (let ((resolved (ende-content-resolve-messages messages)))
    (unless (eq resolved messages)
      (require 'ende-operations)
      (ende--validate-messages resolved))
    resolved))

(defun ende-request-check-sources (messages &optional references)
  "Restore REFERENCES and check MESSAGES before a preliminary provider call."
  (ende-request--restore-media messages references)
  (and (ende-request-resolve-messages messages) t))

(defun ende-request-check-sources-async (messages job-id callback register)
  "Check JOB-ID's MESSAGES with worker CALLBACK and cancellation REGISTER."
  (pcase-let ((`(,input ,references ,release) (ende-request--worker-input messages job-id)))
    (condition-case err
        (ende-worker-run
         'ende-request #'ende-request-check-sources (list input references)
         (list (cons 'ende-max-request-chars ende-max-request-chars))
         (lambda (valid failure)
           (when release (funcall release))
           (funcall callback valid failure))
         register)
      ((error quit) (when release (funcall release)) (signal (car err) (cdr err))))))

(defun ende-request--auto-truncation-p (profile)
  "Return non-nil when PROFILE lets the provider drop earlier literals."
  (let ((parameters (plist-get profile :parameters)))
    (equal (or (plist-get parameters :truncation)
               (plist-get parameters "truncation" #'equal))
           "auto")))

(defvar ende-request--observe-tool-audio nil
  "Function called with a generated Responses audio row and its tool call ID.")

(defun ende-request--encode (builder messages profile debug preparation &optional finalization replay)
  "Build MESSAGES for PROFILE with immutable debug PREPARATION.
Return wire bytes, body, optional debug record and tool audio positions."
  (unless replay
    (setq messages (ende-request-resolve-messages messages)))
  (let* ((ende-debugging-enabled (and debug t))
         (ende-debug--session-directory (or (plist-get preparation :directory) ende-debug--session-directory))
         (dedup (and ende-dedup-enabled (not replay) (not (ende-request--auto-truncation-p profile))))
         (audio-rows nil)
         (ende-request--observe-tool-audio
          (lambda (row id)
            (unless audio-rows (setq audio-rows (make-hash-table :test #'eq)))
            (puthash row id audio-rows)))
         (input (if dedup (ende-dedup-messages messages) messages))
         ;; Debug preparation can change settings after the builder returns.
         (plan (and (not debug) (eq builder 'ende-responses-worker-body)
                    (eq (car finalization) 'ende-responses-ws-finalize)
                    (ende-responses-worker-segment input profile (nth 2 finalization))))
         (segment (nth 1 plan))
         (matched (nth 2 plan))
         (prior (and matched (plist-get (nth 2 finalization) :source)))
         (base (or (plist-get (plist-get prior :segment) :rows) 0))
         (body (if plan (car plan) (funcall builder input profile)))
         ;; Identify generated rows before finalization copies them.  Neither
         ;; user-written labels nor matching audio bytes establish provenance.
         (audio (if replay (plist-get messages :tool-audio)
                  (append (plist-get prior :tool-audio)
                          (when audio-rows
                            (cl-loop for row in (alist-get :input body) for index from base
                                     for id = (gethash row audio-rows) when id collect (cons index id))))))
         (prepared (when debug
                     (if replay
                         (cons body preparation)
                     (condition-case nil (ende-debug-prepare-body body preparation)
                       ((error quit) (cons body preparation))))))
         (body (if prepared (car prepared) body))
         (full-body (when finalization
                      (if replay body (ende-provider-config-copy body))))
         (body (if finalization
                   (apply (car finalization) body (if matched (append (cdr finalization) (list matched))
                                                    (cdr finalization)))
                 body))
         (data (encode-coding-string (json-encode body) 'utf-8))
         (record (when debug
                   (ende-debug-record-request data body messages profile
                                              (car debug) (cadr debug) (cdr prepared)))))
    (list (if finalization (list :data data :full-body full-body :segment segment :debug-preparation (cdr prepared)) data)
          body record audio)))

(cl-defstruct ende-request-capture file entries (end 0) error)

(defun ende-request--capture-bytes (capture key bytes)
  "Save BYTES under KEY without letting capture errors affect preparation."
  (unless (or (ende-request-capture-error capture) (assoc key (ende-request-capture-entries capture)))
    (condition-case err
        (let ((file (ende-request-capture-file capture)) (start (ende-request-capture-end capture)))
          (push (cons key (if (not file) bytes
                            (let ((coding-system-for-write 'no-conversion))
                              (write-region bytes nil file t 'silent))
                            (cons start (cl-incf (ende-request-capture-end capture) (length bytes)))))
                (ende-request-capture-entries capture)))
      (error (setf (ende-request-capture-error capture) (error-message-string err))))))

(defun ende-request-captured-attachments (messages entries)
  "Associate original attachment ENTRIES with their positions in MESSAGES."
  (cl-loop for message in messages for i from 0 for content = (ende-content-body message)
           when (listp content) append
           (cl-loop for part in content for j from 0 for path = (plist-get part :path)
                    for bytes = (cdr (assoc path entries)) when bytes
                    collect (list i j path (or (plist-get part :media-type) "text/plain") bytes))))

(defun ende-request--write-segment (file body segment)
  "Save BODY's template and new JSON input rows in FILE for SEGMENT.
The Lisp header preserves adapter settings for recovery.  Store byte ranges
into compact JSON so recording can read the original rows without another
round of parsing, encoding and spooling the entire logical request."
  (let* ((template (copy-alist body))
         (input (assq :input template))
         (rows (vconcat (cdr input)))
         (json-encoding-pretty-print nil))
    (setcdr input [])
    (let* ((header (encode-coding-string (ende-worker--print template) 'utf-8-unix))
           (shell (encode-coding-string (json-encode template) 'utf-8-unix))
           ;; Locate the empty array by construction, never by searching
           ;; arbitrary user strings or nested schemas for a key or marker.
           (head (seq-take template (1+ (cl-position input template))))
           (at (- (string-bytes (json-encode head)) 2)) ; before ]}
           (bytes (encode-coding-string (json-encode rows) 'utf-8-unix))
           (start (+ (length header) at))
           (end (+ start (- (length bytes) 2))))
      (unless (equal (substring shell (1- at) (1+ at)) "[]")
        (error "Unexpected Responses input encoding"))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert header (substring shell 0 (1- at)) bytes (substring shell (1+ at)))
        (let ((coding-system-for-write 'no-conversion))
          (write-region (point-min) (point-max) file nil 'silent)))
      (push (list file (length header) start end) (plist-get segment :files)))))

(defun ende-request--segment-data (segment &optional input-only)
  "Read SEGMENT's logical bytes, or parse its rows for INPUT-ONLY recovery."
  (pcase-let* ((files (plist-get segment :files))
               (`(,file ,header ,first ,last) (car files))
               (comma nil))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (if input-only (insert "[")
        (insert-file-contents-literally file nil header first))
      (pcase-dolist (`(,path ,_ ,start ,end) (reverse files))
        (when (< start end)
          (goto-char (point-max))
          (when comma (insert ","))
          (setq comma t)
          (unless (= (- end start) (cadr (insert-file-contents-literally path nil start end)))
            (error "Incomplete Responses recovery segment"))))
      (goto-char (point-max))
      (if input-only
          (progn
            (insert "]")
            (goto-char (point-min))
            (append (ende-protocol-json-for-request (ende-protocol-json-read-buffer)) nil))
        (insert-file-contents-literally file nil last)
        (buffer-string)))))

(defun ende-request--capture-prepared (receive failed data capture)
  "Deliver prepared DATA and original CAPTURE to RECEIVE while files are live."
  (when receive
    (condition-case err
        (progn
          (when-let* ((failure (ende-request-capture-error capture))) (error "%s" failure))
          (let* ((file (ende-request-capture-file capture))
                 (spool (and file (ende-request-capture-entries capture) (ende-artifact--read-bytes file)))
                 (entries (mapcar (lambda (entry)
                                    (cons (car entry) (if spool (substring spool (cadr entry) (cddr entry)) (cdr entry))))
                                  (ende-request-capture-entries capture)))
                 (segment (and (listp data) (plist-get data :segment)))
                 (logical (or (and segment (ende-request--segment-data segment))
                              (alist-get :logical entries)
                              (and (listp data) (plist-get data :full-body)
                                   (encode-coding-string (json-encode (plist-get data :full-body)) 'utf-8-unix))))
                 (wire (cond ((stringp data) data) ((plist-get data :data))
                             (t (ende-artifact--read-bytes (plist-get data :file))))))
            (when segment (push (cons :logical logical) entries))
            (funcall receive wire logical entries)))
      (error (funcall failed err)))))

(defun ende-request--write (library builder messages profile file full-file debug preparation finalization replay
                                    &optional capture-file references)
  "Restore REFERENCES and write the request to FILE, returning diagnostics.
If supplied, CAPTURE-FILE receives the original bytes for recording."
  (require library)
  (ende-request--restore-media messages references)
  (condition-case failure
      (pcase-let* ((capture (and capture-file (make-ende-request-capture :file capture-file)))
                   (ende-artifact--observe-original (and capture (apply-partially #'ende-request--capture-bytes capture)))
                   (`(,data ,body ,record ,audio) (ende-request--encode builder messages profile debug preparation finalization replay))
                   (origin (and finalization (plist-get data :debug-preparation)))
                   (segment (and finalization (plist-get data :segment)))
                   (offset (when (and audio finalization)
                             (- (or (plist-get segment :rows) (length (alist-get :input (plist-get data :full-body))))
                                (length (alist-get :input body)))))
                   (coding-system-for-write 'no-conversion))
        (when (and finalization full-file)
          (if segment (ende-request--write-segment full-file (plist-get data :full-body) segment)
            (write-region (encode-coding-string (ende-worker--print (plist-get data :full-body)) 'utf-8)
                          nil full-file nil 'silent)))
        (when (and finalization capture (not segment) (not (and replay (plist-get messages :segment))))
          (ende-request--capture-bytes capture :logical
                                       (encode-coding-string (json-encode (plist-get data :full-body)) 'utf-8-unix)))
        (when finalization (setq data (plist-get data :data)))
        (write-region data nil file nil 'silent)
        (list :bytes (length data) :body (list (assq :tools body))
              :segment segment :tool-audio audio :input-offset (or offset 0)
              :capture capture :debug-preparation origin :debug-record record))
    ((ende-request-history-unavailable ende-content-input-error ende-artifact-validation-error user-error)
     (list :input-error (error-message-string failure)))))

(defconst ende-request--worker-threshold (* 64 1024))

(defun ende-request--worker-p (payload)
  "Return non-nil when PAYLOAD warrants asynchronous preparation.
Bound the estimate by charging for string bytes and traversed structure."
  (let ((pending (list payload))
        (budget ende-request--worker-threshold))
    (catch 'worker
      (while pending
        (let ((value (pop pending)))
          (cl-decf budget
                   (cond ((stringp value) (1+ (string-bytes value)))
                         ((vectorp value) (1+ (length value)))
                         ((hash-table-p value) (1+ (* 2 (hash-table-count value))))
                         (t 1)))
          (when (< budget 0) (throw 'worker t))
          (cond
           ((consp value)
            (when (and (eq (car value) :type)
                       (memq (car-safe (cdr value)) '(:image :audio :source)))
              (throw 'worker t))
            (push (cdr value) pending)
            (push (car value) pending))
           ((vectorp value)
            (mapc (lambda (item) (push item pending)) value))
           ((hash-table-p value)
            (maphash (lambda (key item)
                       (push key pending)
                       (push item pending)) value)))))
      nil)))

(defun ende-request-preparation-error (library profile callbacks step cause &optional kind)
  "Describe a failure at STEP for LIBRARY without printing the request.
Use only public identifiers from PROFILE and CALLBACKS.  CAUSE can be a
worker message or a local condition; never copy worker stderr into chat.
KIND defaults to `startup'."
  (let* ((job (plist-get profile :job-id))
         (id (plist-get callbacks :chat-request-id))
         (model (plist-get profile :model))
         (text (if (consp cause) (error-message-string cause) cause))
         (detail (when (stringp text)
                   (if (string-prefix-p "worker failed:" text)
                       "Worker process exited unexpectedly"
                     (ende-bounded-single-line
                      (ende-transport-safe-error-text (substring text 0 (string-match "[\r\n]" text))) 400 t)))))
    (ende-error-create
     :kind (or kind 'startup)
     :message
     (format "%s failed for %s request (%s over %s%s%s%s): %s"
             step (or (plist-get profile :request-phase) 'work)
             (or (plist-get profile :api) library) (or (plist-get profile :transport) 'http)
             (if (ende-valid-model-id-p model) (format ", model %s" (ende-bounded-single-line model 100)) "")
             (if (natnump job) (format ", job %d" job) "")
             (if (and (stringp id) (string-match-p "\\`[[:alnum:]_-]+\\'" id))
                 (format ", %s" (ende-bounded-single-line id 100)) "")
             (or detail "No error details returned")))))

(cl-defun ende-request-prepare (lifecycle library builder messages profile debug callback
                                          &optional finalization file-backed retained baseline current-p worker-failed)
  "Prepare MESSAGES for PROFILE and call CALLBACK with data, body and record.
Media-bearing and large requests use a worker and a file owned by LIFECYCLE.
DEBUG contains transport, endpoint, and optional OAuth account continuity.
FINALIZATION is (FUNCTION . ARGUMENTS), containing only serializable data.
It converts the complete logical body to the actual captured wire request.
Finalized data retains :full-body or :full-file separately for recovery.
FILE-BACKED forces worker preparation.  RETAINED reuses a logical source;
BASELINE protects the predecessor source while finalization reads it.
CURRENT-P optionally checks that an asynchronous result still owns its attempt.
WORKER-FAILED optionally handles a pre-delivery worker failure instead of
settling LIFECYCLE.  Input errors, quits and CALLBACK errors never use it.
File attachments enter the worker as source descriptors; media tool results
use the captured bytes, never the original tool paths."
  (unless (ende-transport-session-input-valid-p lifecycle) (cl-return-from ende-request-prepare nil))
  (let* ((replay (and retained t))
         (turn (ende-transport-recording lifecycle))
         (callbacks (ende-transport-session-callbacks lifecycle))
         (receive (if turn
                      (unless (ende-recorder-run-failed (ende-recorder-turn-run turn))
                        (lambda (wire logical entries)
                          (ende-recorder-prepared turn wire logical
                                                  (unless replay (ende-request-captured-attachments messages entries)))))
                    (plist-get callbacks :capture-prepared)))
         (capture-failed (if turn (apply-partially #'ende-recorder--failed (ende-recorder-turn-run turn))
                           (plist-get callbacks :capture-failed)))
         (context (ende-transport-session-diagnostics lifecycle))
         (started (and context (float-time)))
         (origin (and retained (ende-request-retained-debug-origin retained)))
         (debug (if replay (plist-get origin :debug)
                  (and ende-debugging-enabled ende-debug--session-directory debug)))
         (responses (memq builder '(ende-responses--request-body ende-codex--request-body)))
         (preparation (when debug
                        (if replay (ende-debug-prepare-retry origin)
                          (ende-debug-prepare-request
                           profile (car debug) (cadr debug) (nth 2 debug) responses))))
         (counter (if replay (plist-get origin :counter) ende-debug--sequence-context))
         (worker (or file-backed (ende-request--worker-p (list messages finalization))))
         release-baseline)
    (ende-diagnostics-record 'prep-started context
                             :transport (if worker 'worker
                                          (if (eq (plist-get profile :transport) 'websocket) 'websocket 'http)))
    (if (not worker)
        (unwind-protect
            (progn
              (setq release-baseline (ende-request-retained-read baseline))
              (pcase-let* ((capture (and receive (make-ende-request-capture)))
                           (ende-artifact--observe-original (and capture (apply-partially #'ende-request--capture-bytes capture)))
                           (`(,data ,body ,record ,_audio)
                           (ende-request--encode builder messages profile debug preparation finalization replay)))
              (when finalization
                (unless retained
                  (setq retained (ende-request--retain (list :full-body (plist-get data :full-body)) lifecycle)))
                (when (and debug (not replay))
                  (setf (ende-request-retained-debug-origin retained)
                        (list :debug debug :preparation (plist-get data :debug-preparation) :counter counter)))
                (setq data (plist-put data :retained retained)))
              (if (or (and current-p (not (funcall current-p)))
                      (not (ende-transport-session-input-valid-p lifecycle)))
                  (ende-ignore-errors #'ende-debug-record-completion record 'discarded nil nil nil)
                (ende-diagnostics-record 'prep-ready context
                                         :bytes (length (if finalization (plist-get data :data) data))
                                         :elapsed (and started (max 0 (- (float-time) started))))
                (ende-request--capture-prepared receive capture-failed data capture)
                (funcall callback data body record))))
          (when release-baseline (funcall release-baseline)))
      (let* (file wire full-file capture-file release-wire release-source release-media
             (bindings (list (cons 'ende-debugging-enabled (and debug t))
                             (cons 'ende-dedup-enabled ende-dedup-enabled)
                             (cons 'ende-max-request-chars ende-max-request-chars)
                             (cons 'ende-debug--session-directory (plist-get preparation :directory))
                             (cons 'ende-debug--sequence (or (plist-get preparation :sequence) 0))))
             (failed (ende-transport-session-callback-error-handler lifecycle))
             (limit (ende-transport-session-idle-timeout lifecycle))
             timer expired cancel finished)
        (cl-labels
            ((stop ()
               (unless finished
                 ;; Cancellation stops the process synchronously and normally
                 ;; calls finish itself.  Do not depend on that notification.
                 (when cancel (funcall cancel))
                 (finish nil "worker cancelled")))
             (finish (result error &optional setup)
               ;; The worker has stopped before any file protection is released.
               (unless finished
                 (setq finished t cancel nil)
                 (when timer (cancel-timer timer))
                 (when release-media (funcall release-media))
                 (when release-wire (funcall release-wire))
                 (when-let* ((segment (plist-get result :segment)))
                   (setf (plist-get (ende-request-retained-source retained) :segment) segment)
                   ;; Transfer the worker's reader before releasing the baseline.
                   ;; Its connection may already have closed during preparation.
                   (when (cdr (plist-get segment :files))
                     (setf (ende-request-retained-release-parent retained) release-baseline)
                     (setq release-baseline nil)))
                 (when release-source (funcall release-source))
                 (when release-baseline (funcall release-baseline))
                 (let ((stale (or (and current-p (not (funcall current-p)))
                                  (not (ende-transport-session-input-valid-p lifecycle))))
                       (input-error (plist-get result :input-error)))
                   (when (or stale expired error input-error)
                     (ende-request-retained-release wire lifecycle)
                     (unless replay (ende-request-retained-release retained lifecycle)))
                   (cond
                    (stale
                     (ende-ignore-errors #'ende-debug-record-completion
                                         (plist-get result :debug-record) 'discarded nil nil nil))
                    (expired
                     (funcall (or worker-failed failed)
                              (ende-request-preparation-error
                               library profile callbacks "Request preparation worker"
                               (format "Timed out after %s seconds" limit) 'timeout)))
                    (input-error
                     (funcall failed (ende-error-create :kind 'startup :message input-error)))
                    (error
                     (let ((handler (if (or (eq (car-safe error) 'quit)
                                            (member error '("Quit" "worker cancelled")))
                                        failed (or worker-failed failed))))
                       (funcall handler (ende-request-preparation-error
                                         library profile callbacks
                                         (if setup "Request worker setup" "Request preparation worker") error))))
                    (t
                     (condition-case failure
                         (progn
                           (when-let* ((audio (plist-get result :tool-audio))
                                       (observe (plist-get callbacks :on-tool-audio)))
                             (when (and retained (not replay))
                               (setf (plist-get (ende-request-retained-source retained) :tool-audio) audio))
                             (funcall observe (unless replay messages) audio (plist-get result :input-offset)))
                           (when (and retained debug (not replay))
                             (setf (ende-request-retained-debug-origin retained)
                                   (list :debug debug :preparation (plist-get result :debug-preparation) :counter counter)))
                           (ende-diagnostics-record 'prep-ready context :transport 'worker
                                                    :bytes (plist-get result :bytes)
                                                    :elapsed (and started (max 0 (- (float-time) started))))
                           (ende-request--capture-prepared
                            receive capture-failed
                            (list :file file :segment (and retained
                                                           (plist-get (ende-request-retained-source retained) :segment)))
                            (plist-get result :capture))
                           (funcall callback
                                  (if finalization
                                      (append (list :file file :bytes (plist-get result :bytes)
                                                    :wire-source wire :retained retained)
                                              (ende-request-retained-source retained))
                                    (list :file file :bytes (plist-get result :bytes) :wire-source wire))
                                  (plist-get result :body) (plist-get result :debug-record)))
                       ((error quit)
                        (funcall failed (ende-request-preparation-error
                                         library profile callbacks "Prepared request handoff" failure))))))))))
          (ende-transport-session-add-canceller
           lifecycle (lambda ()
                       (stop)
                       (when finished (ende-request-retained-release wire lifecycle))))
          (condition-case failure
              (let* ((default-directory (ende-curl-local-directory))
                     (temporary-file-directory (ende-file-ram-directory)))
                (setq file (make-temp-file "ende-request-"))
                (setq wire (ende-request--retain (list :file file) lifecycle)
                      release-wire (ende-request-retained-read wire))
                (when (and finalization (not retained))
                  (setq full-file (make-temp-file "ende-request-full-")
                        retained (ende-request--retain (list :full-file full-file) lifecycle)))
                (setq release-source (ende-request-retained-read retained)
                      release-baseline (ende-request-retained-read baseline))
                (when receive
                  (condition-case err
                      (progn
                        (setq capture-file (make-temp-file "ende-capture-"))
                        (ende-transport-session-add-canceller lifecycle (lambda () (delete-file capture-file))))
                    (error (funcall capture-failed err) (setq receive nil))))
                (when responses
                  (require library)
                  ;; A stored recording can be tens of MiB.  Do not print it
                  ;; to the worker pipe just to discard it during encoding.
                  (setq messages (mapcar (lambda (message) (ende-content-preflight-audio message profile)) messages)
                        profile (ende-responses-worker-profile builder profile)
                        builder #'ende-responses-worker-body))
                (let ((input messages) references)
                  (unless replay
                    (pcase-setq `(,input ,references ,release-media)
                      (ende-request--worker-input messages (plist-get profile :job-id)
                                                  (eq builder 'ende-openrouter-batch--body))))
                  (setq timer (run-at-time limit nil (lambda () (setq expired t) (stop))))
                  (ende-worker-run
                   'ende-request #'ende-request--write
                   (list library builder input profile file full-file debug preparation finalization replay
                         capture-file references) bindings
                   #'finish
                   (lambda (function)
                     (setq cancel function)
                     (when (and function (ende-transport-session-terminal lifecycle))
                       (funcall function))))))
            ((ende-request-history-unavailable ende-content-input-error ende-artifact-validation-error user-error)
             (finish (list :input-error (error-message-string failure)) nil))
            ((error quit)
             (when cancel (funcall cancel))
             (finish nil failure t))))))))

(defun ende-request--retained-body (data _profile)
  "Read the complete logical request retained in DATA."
  (if-let* ((file (plist-get data :full-file)))
      (with-temp-buffer
        (let* ((segment (plist-get data :segment))
               (header (cadar (plist-get segment :files)))
               (coding-system-for-read 'utf-8-unix))
          (insert-file-contents file nil 0 header)
          (goto-char (point-min))
          (let ((body (read (current-buffer))))
            (when segment (setf (alist-get :input body) (ende-request--segment-data segment t)))
            body)))
    (plist-get data :full-body)))

(defun ende-request-reprepare (lifecycle library retained profile debug callback finalization
                                        &optional current-p worker-failed)
  "Finalize RETAINED again without rebuilding or changing logical input.
LIFECYCLE owns any files; LIBRARY provides FINALIZATION.  PROFILE and DEBUG
scope a fresh capture.  CALLBACK, CURRENT-P and WORKER-FAILED are as in
`ende-request-prepare'."
  (let ((source (ende-request-retained-source retained)))
    (ende-request-prepare lifecycle library #'ende-request--retained-body
                          source profile debug callback finalization
                          (plist-get source :full-file) retained nil current-p worker-failed)))

(defun ende-request-send (process data)
  "Send prepared DATA to PROCESS, unless curl reads it from a file."
  (unless (listp data)
    (process-send-string process data))
  (process-send-eof process))

(defun ende-request-start-http (lifecycle data &rest options)
  "Submit prepared DATA with curl OPTIONS, guarded by LIFECYCLE's input check."
  (when-let* (((not (ende-transport-session-terminal lifecycle)))
              (request (apply #'ende-curl-start-request
                              :observe-body (when-let* ((turn (ende-transport-recording lifecycle)))
                                              (apply-partially #'ende-recorder-received turn))
                              :current-p (apply-partially #'ende-transport-session-input-valid-p lifecycle)
                              options)))
    (ende-transport-session-set-resources lifecycle request)
    ;; A file body was offered at process creation.  Stdin is offered here.
    (let ((process (plist-get request :process)) (turn (ende-transport-recording lifecycle)))
      (when (or (listp data) (ende-transport-session-input-valid-p lifecycle))
        (unless (listp data) (process-send-string process data))
        (ende-recorder-delivered turn)
        (process-send-eof process)))))

(provide 'ende-request)

;;; ende-request.el ends here
