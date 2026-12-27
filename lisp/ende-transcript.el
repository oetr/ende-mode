;;; ende-transcript.el --- Job-owned execution transcripts -*- lexical-binding: t; -*-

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

;; Job-owned execution transcripts for Ende.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-content)
(require 'ende-core)
(require 'ende-protocol)
(require 'ende-stream)

(declare-function ende-job-instruction "ende-queue" (job))
(declare-function ende-job-ensure-transcript "ende-queue" (job))
(declare-function ende-tool-store-save-capabilities "ende-tool-store"
                  (request-id question-id text &optional filename))
(declare-function ende-tool-store-save-skills "ende-tool-store"
                  (request-id question-id text &optional filename))

(cl-defstruct (ende-transcript (:constructor ende-transcript-create))
  task entries tail (next-id 0) (round 0) response terminal metadata usage
  (sources (make-hash-table :test #'equal)) initial-messages
  (summaries (make-hash-table :test #'equal)))

(cl-defstruct (ende-transcript-entry (:constructor ende-transcript--entry))
  id kind round response-id text status data thinking)

;; The former struct accessor's inliner survives a live source reload.
(put 'ende-transcript-entry-content 'compiler-macro nil)

(defun ende-transcript-entry-content (entry)
  "Return ENTRY's detached full text snapshot."
  (let ((text (ende-transcript-entry-text entry)))
    (if (ende-stream-text-p text) (ende-stream-text-string text)
      (and text (copy-sequence text)))))

(gv-define-setter ende-transcript-entry-content (value entry)
  `(setf (ende-transcript-entry-text ,entry)
         (let ((text ,value)) (and text (copy-sequence text)))))

(defun ende-transcript-entry-length (entry)
  "Return ENTRY's text length without materializing it."
  (let ((text (ende-transcript-entry-text entry)))
    (if (ende-stream-text-p text) (ende-stream-text-length text) (length text))))

(defun ende-transcript-entry-substring (entry start &optional end)
  "Return detached ENTRY text between START and END."
  (let ((text (ende-transcript-entry-text entry)))
    (if (ende-stream-text-p text) (ende-stream-text-substring text start end)
      (substring (or text "") start end))))

(defun ende-transcript-entry-cursor (entry)
  "Return a reader's position at the end of ENTRY's fragments, or nil."
  (when-let* ((text (ende-transcript-entry-text entry))
              ((ende-stream-text-p text))
              (tail (ende-stream-text-tail text)))
    (cons text tail)))

(defun ende-transcript-entry-suffix (entry start cursor)
  "Return detached text appended to ENTRY since START.
CURSOR is the `ende-transcript-entry-cursor' captured at START.
An append guarantees the prefix, not the identity of its stream."
  (if (and cursor (eq (car cursor) (ende-transcript-entry-text entry)))
      (ende-stream-text-after (cdr cursor))
    (ende-transcript-entry-substring entry start)))

(defun ende-transcript-entry-prefix (entry limit)
  "Return at most LIMIT characters of ENTRY without materializing its tail."
  (ende-transcript-entry-substring entry 0 (min limit (ende-transcript-entry-length entry))))

(defun ende-transcript-entry-arguments (entry)
  "Return detached tool arguments for ENTRY, materializing only on demand."
  (or (ende-transcript-entry-content entry)
      (let ((arguments (plist-get (plist-get (ende-transcript-entry-data entry) :call) :arguments)))
        (and arguments (copy-sequence arguments)))))

(defun ende-transcript--append-text (entry text)
  "Append TEXT to ENTRY's authoritative fragments."
  (unless (ende-stream-text-p (ende-transcript-entry-text entry))
    (setf (ende-transcript-entry-text entry)
          (ende-stream-text-append (ende-stream-text-create)
                                   (ende-transcript-entry-text entry))))
  (ende-stream-text-append (ende-transcript-entry-text entry) text))

(defun ende-transcript--flush-thinking (entry)
  "Publish ENTRY's aggregate reasoning at a response consumption boundary."
  (when-let* ((thinking (ende-transcript-entry-thinking entry)))
    (setf (ende-transcript-entry-data entry)
          (plist-put (ende-transcript-entry-data entry) :thinking
                     (ende-stream-text-string thinking))
          (ende-transcript-entry-thinking entry) nil)))

(defvar ende-transcript-change-functions nil
  "Presentation observers called with TRANSCRIPT, ENTRY, and CHANGE.
CHANGE is `append', `replace', or `metadata'.")

(defun ende-transcript-notify (transcript entry change)
  "Notify observers of ENTRY's CHANGE in TRANSCRIPT, isolating errors.
`append' guarantees an unchanged raw content prefix; `replace' permits any
content change; `metadata' changes only status, headings, or attribution."
  (dolist (function ende-transcript-change-functions)
    (condition-case failure
        (funcall function transcript entry change)
      (error (display-warning 'ende (format "Work display: %s" (error-message-string failure)))))))

(defun ende-transcript-new-entry (transcript kind &optional content data status)
  "Allocate an unattached KIND entry in TRANSCRIPT."
  (ende-transcript--entry :id (cl-incf (ende-transcript-next-id transcript))
                          :kind kind :round (ende-transcript-round transcript)
                          :text (and content (copy-sequence content)) :data data :status status))

(defun ende-transcript-append (transcript kind &optional content data status)
  "Record a KIND entry in TRANSCRIPT and return it."
  (ende-transcript--append-entry
   transcript (ende-transcript-new-entry transcript kind content data status)))

(defun ende-transcript--append-entry (transcript entry)
  "Attach ENTRY to TRANSCRIPT's observation order."
  (let ((cell (list entry)))
    (if (ende-transcript-tail transcript)
        (setcdr (ende-transcript-tail transcript) cell)
      (setf (ende-transcript-entries transcript) cell))
    (setf (ende-transcript-tail transcript) cell)
    ;; An observer can deliver another delta during the first notification.
    (when (and (eq (ende-transcript-entry-kind entry) 'summary)
               (= (ende-transcript-entry-round entry) (ende-transcript-round transcript)))
      (let ((summaries (ende-transcript-summaries transcript))
            (item (plist-get (ende-transcript-entry-data entry) :item)))
        (unless (gethash item summaries)
          (puthash item entry summaries))))
    (ende-transcript-notify transcript entry 'replace)
    entry))

(defun ende-transcript--record-host-text (job kind text save &optional request-id question-id)
  "Record JOB's exact TEXT as KIND, using SAVE before publishing the entry.
REQUEST-ID and QUESTION-ID default to the owning chat instruction."
  (require 'ende-tool-store)
  (let* ((instruction (ende-job-instruction job))
         (transcript (ende-job-ensure-transcript job))
         (entries (ende-transcript-entries transcript)))
    (unless (or (null entries)
                (and (eq kind 'skills) (null (cdr entries))
                     (eq (ende-transcript-entry-kind (car entries)) 'capabilities)))
      (error "Misplaced host %s transcript entry" kind))
    (let ((id (funcall save
               (or request-id (plist-get instruction :request-id))
               (or question-id (plist-get instruction :question-id)) text
               (plist-get instruction :tool-store-file))))
      (ende-transcript-append transcript kind text (list :item-id id) 'complete))))

(defun ende-transcript-record-capabilities (job text &optional request-id question-id)
  "Durably record JOB's exact capability TEXT as its first transcript entry.
REQUEST-ID and QUESTION-ID default to JOB's instruction properties."
  (ende-transcript--record-host-text job 'capabilities text #'ende-tool-store-save-capabilities
                                    request-id question-id))

(defun ende-transcript-record-skills (job text)
  "Durably record JOB's exact skill TEXT after any initial capability snapshot."
  (ende-transcript--record-host-text job 'skills text #'ende-tool-store-save-skills))

(defun ende-transcript--interrupt-response (transcript)
  "Retain unfinished entries in TRANSCRIPT as interrupted."
  (when-let* ((response (ende-transcript-response transcript)))
    (when (eq (ende-transcript-entry-status response) 'streaming)
      (ende-transcript--flush-thinking response)
      (setf (ende-transcript-entry-status response) 'interrupted)
      (maphash (lambda (_key entry)
                 (when (eq (ende-transcript-entry-status entry) 'streaming)
                   (setf (ende-transcript-entry-status entry) 'interrupted)
                   (ende-transcript-notify transcript entry 'metadata)))
               (ende-transcript-sources transcript))
      (ende-transcript-notify transcript response 'metadata))))

(defun ende-transcript-record-context-fence (transcript summary &optional tokens-before response-data)
  "Append a completed context fence containing SUMMARY to TRANSCRIPT.
TOKENS-BEFORE is the matching work request's reported input count, when known.
When supplied, record the summary call's RESPONSE-DATA without starting a
work round or changing the current work response."
  (unless (and (stringp summary) (not (string-blank-p summary)))
    (error "A context fence needs a nonblank summary"))
  (let* ((response (when response-data
                     (ende-transcript-append transcript 'response nil response-data 'complete)))
         (fence (ende-transcript-new-entry transcript 'context-fence summary
                                           (list :completed-at (ende-transcript-utc-now)
                                                 :duration-ms (plist-get response-data :duration-ms)
                                                 :tokens-before tokens-before) 'complete)))
    (when response
      (setf (ende-transcript-entry-response-id fence) (ende-transcript-entry-id response)))
    (ende-transcript--append-entry transcript fence)))

(defun ende-transcript-utc-now ()
  "Return the UTC completion time in sortable, second-resolution form."
  (format-time-string "%FT%TZ" nil t))

(defun ende-transcript-begin-response (transcript)
  "Start a provider response boundary in TRANSCRIPT."
  (ende-transcript--interrupt-response transcript)
  (cl-incf (ende-transcript-round transcript))
  (clrhash (ende-transcript-summaries transcript))
  (setf (ende-transcript-response transcript) nil
        (ende-transcript-metadata transcript) nil
        (ende-transcript-usage transcript) nil
        (ende-transcript-sources transcript) (make-hash-table :test #'equal)))

(defun ende-transcript--response (transcript)
  "Return TRANSCRIPT's current response, allocating it when necessary."
  (or (ende-transcript-response transcript)
      (setf (ende-transcript-response transcript)
            (ende-transcript-append
             transcript 'response ""
             (list :response-metadata (ende-transcript-metadata transcript)
                   :usage (ende-transcript-usage transcript)) 'streaming))))

(defun ende-transcript--snapshot-metadata (transcript)
  "Retain TRANSCRIPT's metadata on its current streaming response."
  (when-let* ((entry (ende-transcript-response transcript))
              ((eq (ende-transcript-entry-status entry) 'streaming)))
    (setf (ende-transcript-entry-data entry)
          (ende-plist-merge
           (ende-transcript-entry-data entry)
           (list :response-metadata (ende-transcript-metadata transcript)
                 :usage (ende-transcript-usage transcript))))
    (ende-transcript-notify transcript entry 'metadata)))

(defun ende-transcript-item-text (item)
  "Return the visible text in a Responses ITEM."
  (let ((content (ende-protocol-json-get "content" item)))
    (if (stringp content) content
      (mapconcat
       (lambda (part) (ende-protocol-json-get "text" part))
       (cl-remove-if-not
        (lambda (part)
          (and (member (ende-protocol-json-get "type" part) '("text" "output_text" "refusal"))
               (stringp (ende-protocol-json-get "text" part))))
        (append content nil)) ""))))

(defun ende-transcript-protocol-events (protocol-items &optional item-keys)
  "Return semantic events in PROTOCOL-ITEMS order with parallel ITEM-KEYS."
  (when (memq (car-safe protocol-items) '(openai-responses anthropic-messages))
    (let ((provider (symbol-name (car protocol-items))))
      (cl-loop
       for item in (cdr protocol-items) for index from 0
       for key = (if item-keys (pop item-keys) index)
       for type = (ende-protocol-json-get "type" item)
       collect
       (append
        (list :key key :provider provider :item item)
        (cond
         ((and (equal provider "openai-responses") (equal type "message"))
          (list :type 'text :text (ende-transcript-item-text item)))
         ((and (equal provider "anthropic-messages") (equal type "text"))
          (list :type 'text :text (ende-protocol-json-get "text" item)))
         ((or (and (equal provider "openai-responses") (equal type "function_call"))
              (and (equal provider "anthropic-messages") (equal type "tool_use")))
          (list :type 'tool-call :id (ende-protocol-json-get
                                    (if (equal type "function_call") "call_id" "id") item)))
         (t (list :type 'opaque :kind (concat "opaque-" (or type "unknown"))))))))))

(defun ende-transcript--upsert (transcript sources response event &optional append status)
  "Reconcile semantic EVENT in SOURCES, appending only its first observation.
RESPONSE supplies attribution, not ownership.  APPEND appends text instead of
replacing it; STATUS defaults to streaming."
  (let* ((kind (plist-get event :type))
         (key (cons kind (plist-get event :key)))
         (entry (gethash key sources))
         (new (not entry))
         (text (plist-get event :text)))
    (when (or entry (not (memq kind '(text thinking)))
              (and (stringp text) (not (string-empty-p text))))
      (unless entry
        (setq entry (ende-transcript-new-entry transcript kind)))
      (when (stringp text)
        (if append (ende-transcript--append-text entry text)
          (setf (ende-transcript-entry-content entry) text)))
      (when (eq kind 'tool-call)
        (if (plist-member event :arguments-delta)
            (ende-transcript--append-text entry (plist-get event :arguments-delta))
          (when-let* ((arguments (plist-get (plist-get event :call) :arguments)))
            (setf (ende-transcript-entry-content entry) arguments))))
      (setf (ende-transcript-entry-data entry)
            (ende-plist-merge (ende-transcript-entry-data entry) event)
            (ende-transcript-entry-status entry) (or status 'streaming))
      (when response
        (setf (ende-transcript-entry-response-id entry) (ende-transcript-entry-id response)))
      (puthash key entry sources)
      (if new (ende-transcript--append-entry transcript entry)
        (ende-transcript-notify transcript entry (if append 'append 'replace)))
      ;; A thinking block has both readable reasoning and an opaque replay facet.
      (when (eq kind 'opaque)
        (when-let* ((thinking (ende-protocol-json-get "thinking" (plist-get event :item))))
          (ende-transcript--upsert
           transcript sources response
           (list :type 'thinking :key (plist-get event :key) :text thinking) nil status)))
      entry)))

(defun ende-transcript--fallback-text (transcript sources response kind text status)
  "Reconcile aggregate TEXT of KIND when no individually keyed facets exist."
  (let ((key (if (eq kind 'thinking) :thinking :content)))
    (when (or (gethash (cons kind key) sources)
              (not (cl-loop for source being the hash-keys of sources
                            thereis (eq (car source) kind))))
      (ende-transcript--upsert transcript sources response
                              (list :type kind :key key :text text) nil status))))

(defun ende-transcript-items (transcript result calls &optional synthetic partial)
  "Reconcile RESULT and CALLS, returning canonical items in provider order.
SYNTHETIC uses fresh leaves without touching the current response's source map.
PARTIAL retains incomplete observations without preparing or executing calls."
  (let* ((response (unless synthetic (ende-transcript--response transcript)))
         (sources (if synthetic (make-hash-table :test #'equal)
                    (ende-transcript-sources transcript)))
         (status (if partial 'streaming 'complete))
         (events (ende-transcript-protocol-events
                  (plist-get result :protocol-items) (plist-get result :protocol-item-keys)))
         seen items)
    (dolist (event events)
      (let* ((kind (plist-get event :type))
             (call (and (eq kind 'tool-call)
                        (or (cl-find (plist-get event :key) calls
                                     :key (lambda (call) (plist-get call :key)) :test #'equal)
                            (cl-find (plist-get event :id) calls
                                     :key (lambda (call) (plist-get call :id)) :test #'equal)))))
        (when (or (not (eq kind 'tool-call)) call partial)
          (when call (push call seen))
          (when call (setq event (plist-put event :call call)))
          (when (and partial (eq kind 'text))
            (when-let* ((streamed (gethash (cons kind (plist-get event :key)) sources))
                        (text (ende-transcript-entry-content streamed))
                        (snapshot (or (plist-get event :text) ""))
                        ((string-prefix-p snapshot text)))
              (setq event (plist-put event :text text))))
          (when-let* ((entry (ende-transcript--upsert transcript sources response event nil status)))
            (push entry items)))))
    (ende-transcript--fallback-text
     transcript sources response 'thinking
     (or (plist-get result :thinking) (plist-get result :reasoning-content)) status)
    (unless events
      (when-let* ((entry (ende-transcript--fallback-text
                         transcript sources response 'text (plist-get result :content) status)))
        (push entry items)))
    (dolist (call calls)
      (unless (memq call seen)
        (push (ende-transcript--upsert
               transcript sources response
               (list :type 'tool-call :key (or (plist-get call :key) (plist-get call :id))
                     :call call) nil status) items)))
    (nreverse items)))

(defun ende-transcript-accept (transcript result calls &optional data final)
  "Accept a completed RESULT and CALLS, retaining prepared semantic DATA.
DATA may include :items, :prepared, :metadata, and :synthetic.
The :items list must contain already attached entries in provider order,
which may differ from TRANSCRIPT's observation order.  FINAL marks one
final reply; accepting the current response again does not duplicate it."
  (let* ((synthetic (plist-get data :synthetic))
         (entry (if synthetic
                    (ende-transcript-append transcript 'response "" '(:synthetic t) 'streaming)
                  (ende-transcript--response transcript))))
    (when (eq (ende-transcript-entry-status entry) 'streaming)
      (ende-transcript--flush-thinking entry)
      (let ((time (ende-transcript-utc-now))
            (items (if (plist-member data :items) (plist-get data :items)
                     (ende-transcript-items transcript result calls synthetic))))
        (setf (ende-transcript-entry-content entry) (or (plist-get result :content) "")
              (ende-transcript-entry-data entry)
              (ende-plist-merge
               (ende-transcript-entry-data entry)
               (append data
                       (list :result result :calls calls :final final
                             :response-metadata (ende-transcript-metadata transcript)
                             :usage (or (plist-get result :usage) (ende-transcript-usage transcript))
                             :duration-ms (or (plist-get result :duration-ms)
                                              (plist-get (ende-transcript-entry-data entry) :duration-ms))
                             :duration-kind (or (plist-get result :duration-kind)
                                                (plist-get (ende-transcript-entry-data entry) :duration-kind))
                             :items items
                             :thinking (if (plist-member data :thinking) (plist-get data :thinking)
                                         (or (plist-get result :thinking)
                                             (plist-get result :reasoning-content)
                                             (plist-get (ende-transcript-entry-data entry) :thinking))))))
              (ende-transcript-entry-status entry) 'complete)
        (dolist (item items)
          (setf (ende-transcript-entry-response-id item) (ende-transcript-entry-id entry)
                (ende-transcript-entry-status item) 'complete)
          (when (eq (ende-transcript-entry-kind item) 'text)
            (setf (plist-get (ende-transcript-entry-data item) :completed-at) time))
          (ende-transcript-notify transcript item
                                  (if (eq (ende-transcript-entry-kind item) 'tool-call)
                                      'replace 'metadata)))
        (unless synthetic
          (maphash (lambda (_key item)
                     (when (eq (ende-transcript-entry-status item) 'streaming)
                       (setf (ende-transcript-entry-status item) 'complete)
                       (ende-transcript-notify transcript item
                                               (if (eq (ende-transcript-entry-kind item) 'tool-call)
                                                   'replace 'metadata))))
                   (ende-transcript-sources transcript))))
      (ende-transcript-notify transcript entry 'metadata))
    entry))

(defun ende-transcript-next-execution-id (transcript job-id)
  "Allocate a tool execution identity for JOB-ID in TRANSCRIPT."
  (format "%s:%s" job-id (cl-incf (ende-transcript-next-id transcript))))

(defun ende-transcript-startup-call (transcript job-id spec)
  "Record host-scheduled SPEC for JOB-ID, without inventing a model response.
Return the prepared call used for execution and result attribution."
  (let* ((execution-id (ende-transcript-next-execution-id transcript job-id))
         (id (concat "startup-" execution-id))
         (call (append (list :id id :execution-id execution-id :host-kind 'startup) spec)))
    (ende-transcript--upsert transcript (ende-transcript-sources transcript) nil
                             (list :type 'tool-call :key id :call call) nil 'complete)
    call))

(defun ende-transcript-tool-call-entry (transcript call)
  "Return TRANSCRIPT's current entry for prepared CALL."
  (let ((entry (gethash (cons 'tool-call (or (plist-get call :key) (plist-get call :id)))
                        (ende-transcript-sources transcript))))
    (if (and entry (eq call (plist-get (ende-transcript-entry-data entry) :call)))
        entry
      (when-let* ((response (ende-transcript-response transcript)))
        (cl-find call (plist-get (ende-transcript-entry-data response) :items)
                 :key (lambda (item) (plist-get (ende-transcript-entry-data item) :call))
                 :test #'eq)))))

(defun ende-transcript-result-status (content)
  "Classify CONTENT by its outer JSON boolean `ok' or captured media."
  (if (ende-content-tool-media content) 'succeeded
    (pcase (ignore-errors (ende-protocol-json-get "ok" (ende-protocol-json-read-string content)))
      ('t 'succeeded) (:false 'failed) (_ 'returned))))

(defun ende-transcript-tool-result (transcript call content &optional time status)
  "Record tool CONTENT for CALL, displaying a descriptor for a media result.
TIME and STATUS may reuse the durable record's completion metadata."
  (let* ((response (cl-find-if
                    (lambda (entry)
                      (and entry (eq (ende-transcript-entry-kind entry) 'response)
                           (memq call (plist-get (ende-transcript-entry-data entry) :calls))))
                    (cons (ende-transcript-response transcript) (ende-transcript-entries transcript))))
         (call-data (when-let* ((e (ende-transcript-tool-call-entry transcript call))) (ende-transcript-entry-data e)))
         (entry (ende-transcript-new-entry
                 transcript 'tool-result (ende-content-readable content)
                 (list :call call :text-result (stringp content) :completed-at (or time (ende-transcript-utc-now))
                       :media (ende-content-tool-media-header content)
                       :observation (plist-get call-data :observation) :outcome (plist-get call-data :outcome)
                       :web-metrics (plist-get call-data :web-metrics)
                       :duration-ms (plist-get call-data :duration-ms))
                 (or status (ende-transcript-result-status content)))))
    (when response
      (setf (ende-transcript-entry-response-id entry) (ende-transcript-entry-id response)))
    (ende-transcript--append-entry transcript entry)))

(defun ende-transcript-event (transcript event)
  "Record public streaming and activity EVENT in TRANSCRIPT."
  (pcase (plist-get event :type)
    (:duration
     (let ((entry (ende-transcript--response transcript)))
       (setf (ende-transcript-entry-data entry)
             (ende-plist-merge
              (ende-transcript-entry-data entry)
              (list :duration-ms (plist-get event :duration-ms)
                    :duration-kind (plist-get event :duration-kind))))
       (ende-transcript-notify transcript entry 'metadata)))
    (:response-restarted
     (ende-transcript-begin-response transcript)
     (ende-transcript-append transcript 'progress (plist-get event :text)
                             '(:title "Reconnecting")))
    (:metadata
     (let ((metadata (plist-get event :metadata)))
       (unless (and (eq (plist-get (ende-transcript-metadata transcript) :source) :response)
                    (not (eq (plist-get metadata :source) :response)))
         (unless (equal metadata (ende-transcript-metadata transcript))
           (setf (ende-transcript-metadata transcript) metadata)
           (ende-transcript--snapshot-metadata transcript)))))
    (:usage
     (when-let* ((usage (plist-get event :usage))
                 ((not (equal usage (ende-transcript-usage transcript)))))
       (setf (ende-transcript-usage transcript) usage)
       (ende-transcript--snapshot-metadata transcript)))
    (:partial-result
     (let* ((entry (ende-transcript--response transcript))
            (result (plist-get event :result)))
       (when (eq (ende-transcript-entry-status entry) 'streaming)
         (ende-transcript--flush-thinking entry)
         (ende-transcript-items transcript result (plist-get result :tool-calls) nil t)
         (setf (ende-transcript-entry-data entry)
               (plist-put (ende-transcript-entry-data entry) :partial-result result))
         (when (plist-member result :content)
           (setf (ende-transcript-entry-content entry) (plist-get result :content)))
         (when (plist-member result :thinking)
           (setf (ende-transcript-entry-data entry)
                 (plist-put (ende-transcript-entry-data entry) :thinking (plist-get result :thinking))))
         (ende-transcript-notify transcript entry 'metadata))))
    (:delta
     (when (memq (plist-get event :channel) '(:content :thinking))
       (let* ((entry (ende-transcript--response transcript))
              (text (plist-get event :text)))
         (when (and (stringp text) (eq (ende-transcript-entry-status entry) 'streaming))
           (ende-transcript--upsert
            transcript (ende-transcript-sources transcript) entry
            (list :type (if (eq (plist-get event :channel) :thinking) 'thinking 'text)
                  :key (or (plist-get event :item-key) (plist-get event :channel)) :text text) t)
           (if (eq (plist-get event :channel) :thinking)
               (ende-stream-text-append
                (or (ende-transcript-entry-thinking entry)
                    (setf (ende-transcript-entry-thinking entry)
                          (ende-stream-text-append
                           (ende-stream-text-create)
                           (plist-get (ende-transcript-entry-data entry) :thinking)))) text)
             (ende-transcript--append-text entry text))))))
    (:item
     (let ((response (ende-transcript--response transcript))
           (observation (plist-put (copy-sequence event) :type (plist-get event :kind))))
       (when (eq (ende-transcript-entry-status response) 'streaming)
         (when (eq (plist-get event :kind) 'opaque)
           (setq observation
                 (plist-put observation :kind
                            (concat "opaque-" (or (ende-protocol-json-get
                                                   "type" (plist-get event :item)) "unknown")))))
         (ende-transcript--upsert transcript (ende-transcript-sources transcript)
                                 response observation (plist-get event :append)))))
    (:reasoning-summary
     (let* ((item (plist-get event :item))
            (entry (or (gethash item (ende-transcript-summaries transcript))
                       (ende-transcript-append
                        transcript 'summary ""
                        (list :item item :item-key (plist-get event :item-key))))))
       (when (plist-member event :item-key)
         (setf (ende-transcript-entry-data entry)
               (plist-put (ende-transcript-entry-data entry) :item-key (plist-get event :item-key))))
       (if (plist-get event :replace)
           (setf (ende-transcript-entry-content entry) (plist-get event :text))
         (ende-transcript--append-text entry (plist-get event :text)))
       (ende-transcript-notify transcript entry (if (plist-get event :replace) 'replace 'append))))
    (:agent-activity
     (ende-transcript-append transcript 'progress (plist-get event :status)
                             (list :title (plist-get event :title))))))

(defun ende-transcript-finish (transcript state &optional error)
  "Retain terminal STATE and ERROR in TRANSCRIPT exactly once."
  (ende-transcript--interrupt-response transcript)
  (let ((entry (or (ende-transcript-terminal transcript)
                   (setf (ende-transcript-terminal transcript)
                         (ende-transcript-append transcript 'status)))))
    (setf (ende-transcript-entry-status entry) state
          (ende-transcript-entry-data entry) (list :error error))
    (ende-transcript-notify transcript entry 'replace)))

(provide 'ende-transcript)
;;; ende-transcript.el ends here
