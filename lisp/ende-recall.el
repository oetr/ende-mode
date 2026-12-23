;;; ende-recall.el --- Browse selected compacted history -*- lexical-binding: t; -*-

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

;; Browse completed events selected by the host.  Entries are in observation
;; order, with small headers and readers restricted to their exact text fields.

;;; Code:

(require 'cl-lib)
(require 'ende-observation)
(require 'ende-queue)
(require 'ende-tool-store)
(require 'ende-tools)
(require 'subr-x)

(declare-function ende-chat-history "ende-chat" (job &optional full callback register))

(defconst ende-recall--max-page 32)
(defconst ende-recall--max-read 4096)
(defconst ende-recall--max-scan-windows 4
  "Maximum windows per history search, stopping at the first one with hits.")
(defconst ende-recall--scan-seconds 0.01
  "Soft elapsed time limit for searching beyond the first window.")
(defconst ende-recall--kinds '("tool" "compaction" "user" "guidance" "assistant"))
(defconst ende-recall--fields '("arguments" "result" "summary" "text"))

(defun ende-recall--outcome (name page entries)
  "Keep only the outcome of NAME's final fitted PAGE over ENTRIES.
Bind returned public positions to durable keys while this selection is live."
  (let ((keys (make-hash-table :test #'equal)))
    (dolist (entry entries) (puthash (plist-get entry :id) (plist-get entry :key) keys))
    (if (eq name 'read_history)
        (append (list :key (gethash (plist-get page :id) keys) :field (plist-get page :field))
                (when-let* ((start (plist-get page :start)))
                  (list :start start :end (+ start (length (plist-get page :text))))))
      (list :keys (vconcat (cl-loop for item across (plist-get page (if (eq name 'search_history) :hits :items))
                                    collect (gethash (plist-get item :id) keys)))
            :more (if (plist-get page :next_cursor) t :false)))))

(defun ende-recall--project-outcome (header positions)
  "Describe HEADER's historical result using only currently selected POSITIONS.
Counts and ranges belong to the original page.  Never follow a reference."
  (let ((outcome (plist-get header :outcome)) (status (plist-get header :status)))
    (cond
     ((equal status "failed") '(:status "failed"))
     ((not (and (equal status "succeeded") (consp outcome))) nil)
     ((equal (plist-get header :tool) "read_history")
      (when-let* ((id (gethash (plist-get outcome :key) positions))
                  (field (plist-get outcome :field)) ((member field ende-recall--fields)))
        (let ((start (plist-get outcome :start)) (end (plist-get outcome :end)))
          (cond ((and (natnump start) (natnump end) (<= start end))
                 (list :id id :field field :start start :end end))
                ((and (equal field "result") (not start) (not end)) (list :id id :field field))))))
     (t
      (when-let* ((keys (plist-get outcome :keys)) ((vectorp keys)) ((<= (length keys) ende-recall--max-page))
                  (more (plist-get outcome :more)) ((memq more '(t :false))))
        (list :returned_count (length keys) :more more
              :ids (vconcat (cl-loop for key across keys for id = (gethash key positions) when id collect id))))))))

(defun ende-recall--outcome-subject (outcome)
  "Describe a previous lookup from its currently visible OUTCOME."
  (cond ((null outcome) "unavailable")
        ((plist-get outcome :returned_count)
         (format "%d returned%s" (plist-get outcome :returned_count) (if (eq t (plist-get outcome :more)) "; more" "")))
        ((plist-get outcome :id)
         (concat (plist-get outcome :id) "/" (plist-get outcome :field)
                 (when-let* ((start (plist-get outcome :start))) (format "[%d:%d]" start (plist-get outcome :end)))))))

(defun ende-recall--history-row (row positions)
  "Replace ROW's replay result and header with its outcome in POSITIONS."
  (let* ((h (plist-get row :header)) (read (plist-get row :read))
         (outcome (ende-recall--project-outcome h positions))
         (text (json-serialize (or outcome '(:available :false)))))
    (list :key (plist-get row :key) :kind "tool" :revision (secure-hash 'sha256 text)
          :header (list :tool (plist-get h :tool) :time (plist-get h :time) :status (plist-get h :status)
                        :arguments_chars (plist-get h :arguments_chars) :subject (ende-recall--outcome-subject outcome)
                        :result_chars (length text))
          :read (lambda (field i n) (if (equal field "arguments") (funcall read field i n) (substring text i (+ i n)))))))

(defun ende-recall--seconds (utc)
  "Return integer seconds for a canonical UTC timestamp, otherwise nil."
  (when (and (stringp utc) (= (length utc) 20))
    (ignore-errors
      (let ((time (date-to-time utc)))
        (when (equal utc (format-time-string "%FT%TZ" time t)) (time-convert time 'integer))))))

(defun ende-recall-number (events rows started)
  "Return selected ROWS in logical EVENTS order, dated from STARTED (UTC).
Each event is a durable key, or t for a gap.  Selection never compresses
the numbering and readers never see the keys."
  (let ((selected (make-hash-table :test #'equal)) (positions (make-hash-table :test #'equal))
        (origin (ende-recall--seconds started)) ordered)
    (dolist (row rows) (puthash (plist-get row :key) row selected))
    (cl-loop for key in events for position from 1
             for row = (gethash key selected)
             when row do (remhash key selected) (puthash key (number-to-string position) positions) (push row ordered))
    (cl-loop for source in (nreverse ordered)
             for row = (if (ende-tools-history-name-p (plist-get (plist-get source :header) :tool))
                           (ende-recall--history-row source positions) source)
             for time = (ende-recall--seconds (plist-get (plist-get row :header) :time))
             do (unless time (setf (plist-get (plist-get row :header) :time) nil))
             when (and origin time) do
             (setf (plist-get (plist-get row :header) :elapsed) (ende-format-offset (- time origin) t))
             collect (append (list :id (gethash (plist-get row :key) positions) :origin origin) row))))

(defun ende-recall--child-key (job entry)
  "Return the private transcript identity of JOB's ENTRY."
  (format "%s-%s:%s" (ende-transcript-entry-kind entry) (ende-job-id job) (ende-transcript-entry-id entry)))

(defun ende-recall-response-events (entry &optional child)
  "Return logical Work keys for accepted response ENTRY in provider order.
The final reply has its own editable heading outside Work, except in a
private CHILD transcript where accepted text items are the source."
  (let* ((data (ende-transcript-entry-data entry)) (items (plist-get data :items))
         (reply (and (not child) (plist-get data :final) (cl-find 'text items :key #'ende-transcript-entry-kind :from-end t))))
    (cl-loop for item in items unless (eq item reply)
             collect (pcase (ende-transcript-entry-kind item)
                       ('tool-call (plist-get (plist-get (ende-transcript-entry-data item) :call) :execution-id))
                       ('text (if child (ende-recall--child-key child item) t))
                       (_ t)))))

(defun ende-recall--child-events (job entries)
  "Return JOB's private event order through the committed ENTRIES."
  (let ((events (when (ende-transcript-task (ende-job-transcript job)) (list t)))
        (calls (make-hash-table :test #'equal)))
    (cl-labels ((event (key)
                  (unless (and (stringp key) (gethash key calls))
                    (when (stringp key) (puthash key t calls))
                    (push key events))))
      (dolist (entry entries)
        (let ((data (ende-transcript-entry-data entry)))
          (pcase (ende-transcript-entry-kind entry)
            ('response
             (when (eq (ende-transcript-entry-status entry) 'complete)
               (mapc #'event (ende-recall-response-events entry job))))
            ('tool-result (event (plist-get (plist-get data :call) :execution-id)))
            ('tool-call
             (when (eq (plist-get (plist-get data :call) :host-kind) 'startup)
               (event (plist-get (plist-get data :call) :execution-id))))
            ((or 'progress 'summary) (event t))
            ('context-fence (event (ende-recall--child-key job entry)))))))
    (nreverse events)))

(defun ende-recall-text-row (key kind size reader &optional time revision)
  "Describe a KIND message of SIZE characters using its bounded READER.
KEY and REVISION are internal; TIME is the optional completion timestamp."
  (list :key key :kind kind :revision revision
        :header (list :time time :status "complete" :text_chars size)
        :read (lambda (_field start count) (funcall reader start count))))

(defun ende-recall--transcript-row (job entry)
  "Describe a completed child JOB's transcript ENTRY without copying its body."
  (let* ((data (ende-transcript-entry-data entry))
         (size (ende-transcript-entry-length entry))
         (reader (lambda (i n) (ende-transcript-entry-substring entry i (+ i n))))
         (time (plist-get data :completed-at)))
    (pcase (ende-transcript-entry-kind entry)
      ('text
       (when (eq (ende-transcript-entry-status entry) 'complete)
         (ende-recall-text-row (ende-recall--child-key job entry) "assistant" size reader time)))
      ('context-fence
       (when (eq (ende-transcript-entry-status entry) 'complete)
         (list :key (ende-recall--child-key job entry) :kind "compaction"
               :header (list :time time :status "complete" :summary_chars size)
               :read (lambda (_field i n) (funcall reader i n)))))
      ('tool-result
       (let* ((call (plist-get data :call)) (name (plist-get call :name)) (args (plist-get call :arguments))
              (id (plist-get call :execution-id)) (media (plist-get data :media)) (status (ende-transcript-entry-status entry))
              (note (plist-get data :observation)))
         (when (and (stringp id) (stringp name) (stringp args) (memq status '(succeeded failed returned))
                    (not (ende-tools-bookkeeping-p name)))
           (if (equal name "user_guidance") (ende-recall-text-row id "guidance" size reader time)
             (list :key id :kind "tool"
                   :header (append (list :time time :tool name :status (symbol-name status) :arguments_chars (length args)
                                         :subject (when (consp note) (ende-observation-detail note status)))
                                   (cond ((ende-tools-history-name-p name) (list :outcome (plist-get data :outcome)))
                                         (media media)
                                         (t (list :result_chars size))))
                   :read (lambda (field i n) (if (equal field "arguments") (substring args i (+ i n)) (funcall reader i n)))))))))))

(defun ende-recall-scope (job &optional full)
  "Check JOB's own selected history for a committed fence, or return FULL rows."
  (pcase (ende-job-type job)
    ('chat (ende-chat-history job full))
    ('agent
     (when-let* ((transcript (ende-job-transcript job)) (entries (ende-transcript-entries transcript))
                 (last (cl-find-if (lambda (e) (and (eq (ende-transcript-entry-kind e) 'context-fence)
                                                    (eq (ende-transcript-entry-status e) 'complete))) entries :from-end t)))
       (if (not full) t
         (let* ((covered (cl-loop for entry in entries collect entry until (eq entry last)))
                (events (ende-recall--child-events job covered))
                (retained (plist-get (ende-transcript-entry-data last) :retained-response))
                (rows (cl-loop for entry in covered until (eq entry last)
                               unless (and retained (eql retained (ende-transcript-entry-response-id entry)))
                               collect (ende-recall--transcript-row job entry))))
           (ende-recall-number events (delq nil rows) (format-time-string "%FT%TZ" (ende-job-enqueued-at job) t))))))))

(defun ende-recall--call (name function args _root callback)
  "Run history tool NAME with FUNCTION and ARGS in its owner's scope.
Deliver the page or failure to CALLBACK after any pending chat index build."
  (let* ((owner ende-tools--execution-owner) (entry ende-tools--call-entry)
         (job (ende-queue-live-job-by-id owner)))
    (cl-labels
        ((check ()
           (unless (and job (ende-job-current-p job) (eq (ende-job-request-phase job) 'work)
                        (memq name (plist-get (ende-job-access-policy job) :active-tools)))
             (error "History tool is not available in this job or phase")))
         (finish (entries failure)
           (if failure (funcall callback nil failure)
             (condition-case result
                 (let* ((_ (check)) (ende-tools--execution-owner owner)
                        (file (and (eq (ende-job-type job) 'chat) (plist-get (ende-job-instruction job) :tool-store-file)))
                        (page (if file (ende-tool-store-call-with-replay (lambda () (funcall function entries args)) file)
                                (funcall function entries args)))
                        (call (and entry (plist-get (ende-transcript-entry-data entry) :call))))
                   (when (and call (equal (plist-get call :name) (symbol-name name))
                              (eq entry (ende-transcript-tool-call-entry (ende-job-transcript job) call)))
                     (setf (plist-get (ende-transcript-entry-data entry) :outcome) (ende-recall--outcome name page entries)))
                   page)
               ((error quit) (funcall callback nil result))
               (:success (funcall callback result nil))))))
      (check)
      (unless (eq ende-tools--request-phase 'work) (error "History tool is not available in this phase"))
      (if (eq (ende-job-type job) 'chat)
          (ende-chat-history job t #'finish ende-tools--register-cancellation-function)
        (unless (ende-recall-scope job) (error "No committed context fence in selected history"))
        (finish (ende-recall-scope job t) nil)))))

(defun ende-recall--bound (args key origin)
  "Read KEY in ARGS as UTC, resolving positive offsets from ORIGIN.
An empty scope has no row carrying ORIGIN; keep offsets in seconds."
  (when-let* ((value (ende-tools--argument args key)))
    (let ((case-fold-search nil))
      (cond
       ((ende-recall--seconds value) value)
       ((and (stringp value) (<= 3 (length value) 48)
             (string-match (rx string-start "+" (? (group (+ (in "0-9"))) "d") (? (group (+ (in "0-9"))) "h")
                               (? (group (+ (in "0-9"))) "m") (? (group (+ (in "0-9"))) "s") string-end) value))
        (let ((seconds (cl-loop for unit in '(86400 3600 60 1) for i from 1
                                sum (* unit (string-to-number (or (match-string i value) "0"))))))
          (when (> (+ (or origin 0) seconds) (ende-recall--seconds "9999-12-31T23:59:59Z"))
            (error "%s exceeds year 9999" key))
          (if origin (format-time-string "%FT%TZ" (+ origin seconds) t) seconds)))
       (t (error "%s must be a UTC timestamp (YYYY-MM-DDTHH:MM:SSZ) or offset such as +2h30m" key))))))

(defun ende-recall--choices (args key &optional allowed)
  "Validate KEY in ARGS as one or more strings, optionally from ALLOWED."
  (when-let* ((value (ende-tools--argument args key)))
    (let ((choices (if (stringp value) (list value) (ende-tools--sequence value))))
      (unless (and choices (cl-every (lambda (s) (and (stringp s) (not (string-empty-p s))
                                                      (or (not allowed) (member s allowed)))) choices))
        (error "%s must be a nonempty string or array of such strings%s" key
               (if allowed (format " from %s" allowed) "")))
      choices)))

(defun ende-recall--filters (args entries)
  "Validate shared event filters in ARGS against ENTRIES' conversation clock."
  (let* ((kind (ende-recall--choices args "kind" ende-recall--kinds))
         (tool (ende-recall--choices args "tool"))
         (status (ende-tools--enum args "status" '("succeeded" "failed" "returned" "complete")))
         (origin (plist-get (car entries) :origin))
         (since (ende-recall--bound args "since" origin)) (until (ende-recall--bound args "until" origin)))
    (when (and entries (or (numberp since) (numberp until))) (error "Missing conversation start time"))
    (when (or (and (numberp since) (numberp until) (>= since until))
              (and (stringp since) (stringp until) (not (string< since until))))
      (error "since must precede until"))
    (list kind tool status since until)))

(defun ende-recall--matches (entry filters &optional ignore-time)
  "Whether ENTRY meets FILTERS, optionally checking only its non-time filters."
  (pcase-let* ((`(,kind ,tool ,status ,since ,until) filters)
               (h (plist-get entry :header)) (time (plist-get h :time)))
    (and (or (not kind) (member (plist-get entry :kind) kind))
         (or (not tool) (member (plist-get h :tool) tool))
         (or (not status) (equal status (plist-get h :status)))
         (or ignore-time
             (and (or (not since) (and time (not (string< time since))))
                  (or (not until) (and time (string< time until))))))))

(defun ende-recall--entry-length (entry field)
  "Return the length in characters of ENTRY's text FIELD, or nil."
  (let ((h (plist-get entry :header)))
    (pcase field ("arguments" (plist-get h :arguments_chars)) ("result" (plist-get h :result_chars))
           ("summary" (plist-get h :summary_chars)) ("text" (plist-get h :text_chars)))))

(defun ende-recall--excerpt (entry field at count)
  "Read exactly COUNT characters from ENTRY's FIELD at AT."
  (let ((text (funcall (plist-get entry :read) field at count)))
    (unless (and (stringp text) (= (length text) count)) (error "Retained text is no longer available"))
    text))

(defun ende-recall--fit (tool low high build)
  "Fit BUILD's complete TOOL response to the byte budget over LOW..HIGH."
  (let ((limit (ende-tools--browse-byte-limit (symbol-name tool))))
    (or (ende-tools--fit-window low high build (lambda (page) (<= (ende-tools--browse-response-bytes tool page) limit)))
        (error "Browse byte limit too small for a history response"))))

(defun ende-recall--default-field (entry)
  "Return the default read and preview field of ENTRY."
  (pcase (plist-get entry :kind) ("tool" "result") ("compaction" "summary") (_ "text")))

(defun ende-recall--identify (entry &optional field)
  "Identify ENTRY and optional FIELD for listings, reads and hits."
  (let ((h (plist-get entry :header)))
    (append (list :id (plist-get entry :id) :kind (plist-get entry :kind))
            (when-let* ((name (plist-get h :tool))) (list :tool name))
            (when-let* ((elapsed (plist-get h :elapsed))) (list :elapsed elapsed))
            (when field (list :field field)))))

(defun ende-recall-read (entries args)
  "Read a bounded field window in one of ENTRIES, selected by ARGS."
  (ende-tools--assert-properties args '("id" "field" "start" "count") "read_history")
  (let* ((id (ende-tools--required-string args "id"))
         (e (or (cl-find id entries :test #'equal :key (lambda (r) (plist-get r :id))) (error "ID is not in selected history")))
         (h (plist-get e :header))
         (field (ende-tools--enum args "field" ende-recall--fields (ende-recall--default-field e)))
         (size (ende-recall--entry-length e field)))
    (if (not size)
        (if (and (equal field "result") (plist-get h :media_type))
            (ende-recall--fit 'read_history 0 0
                              (lambda (_) (append (ende-recall--identify e field)
                                                  (list :media_type (plist-get h :media_type) :bytes (plist-get h :bytes)))))
          (error "No such text field in this history entry"))
      (let* ((at (ende-tools--bounded-integer args "start" 0 size 0))
             (n (min (- size at) (ende-tools--bounded-integer args "count" 2048 ende-recall--max-read)))
             (text (ende-recall--excerpt e field at n)))
        (ende-recall--fit
         'read_history (min 1 n) n
         (lambda (k) (append (ende-recall--identify e field) (list :length_chars size :start at :text (substring text 0 k))
                             (when (< (+ at k) size) (list :next_start (+ at k))))))))))

(defun ende-recall--page-state (entries cursor key &optional both)
  "Select the original prefix of ENTRIES for CURSOR and KEY.
BOTH allows a search to resume between a tool's result and arguments."
  (ende-tools--page-state entries cursor key
                          (lambda (e) (list (plist-get e :id) (plist-get e :key) (plist-get e :revision)
                                            (plist-get e :origin) (plist-get (plist-get e :header) :time)))
                          (if both 2 1) both))

(defun ende-recall--header (e preview)
  "Return E's bounded public header with optional PREVIEW samples."
  (let* ((h (plist-get e :header)) (field (ende-recall--default-field e))
         (size (ende-recall--entry-length e field))
         (read (lambda (i n) (ende-recall--excerpt e field i n)))
         (subject (if (plist-get h :tool) (ende-observation-field (plist-get h :subject) 192)
                    (ende-observation-field (or (plist-get h :subject) (funcall read 0 (min 97 size))) 96))))
    (append (ende-recall--identify e)
            (when (and (not (plist-get h :elapsed)) (plist-get h :time)) (list :time (plist-get h :time)))
            (when subject (list :subject subject))
            (cl-loop for key in '(:status :text_chars :summary_chars :arguments_chars :result_chars :media_type :bytes)
                     for value = (plist-get h key) when value append (list key value))
            (when (and preview size)
              (list :samples (or (plist-get h :samples) (ende-tool-store-samples size read)))))))

(defun ende-recall--page-limit (args tool fields default)
  "Validate ARGS for TOOL with extra FIELDS and return the limit or DEFAULT."
  (dolist (name '("page_size" "returned_count"))
    (when (ende-tools--argument args name)
      (error "Remove %s; use max_results (1 to %d) to limit events" name ende-recall--max-page)))
  (ende-tools--assert-properties args (append fields '("cursor" "max_results" "kind" "tool" "status" "since" "until")) tool)
  (ende-tools--bounded-integer args "max_results" default ende-recall--max-page))

(defun ende-recall-list (entries args)
  "Browse a page of selected ENTRIES according to ARGS."
  (let* ((limit (ende-recall--page-limit args "list_history" '("order" "anchor" "preview") 12))
         (order (ende-tools--enum args "order" '("top" "bottom") "bottom"))
         (preview (equal "samples" (ende-tools--enum args "preview" '("samples" "none") "none")))
         (filters (ende-recall--filters args entries)) (cursor (ende-tools--argument args "cursor"))
         (anchor (ende-tools--argument args "anchor"))
         (step (if (equal order "top") 1 -1)))
    (when (and anchor cursor)
      (error "To resume, pass next_cursor as cursor without anchor. To jump to an ID, pass anchor without cursor"))
    (pcase-let* ((`(,rows ,sig ,pos) (ende-recall--page-state entries cursor (list 'list filters order)))
                 (size (length rows))
                 (at (cond (pos (car pos)) (anchor (+ step (or (cl-position anchor rows :test #'equal :key (lambda (e) (plist-get e :id)))
                                                               (error "Anchor is not in selected history"))))
                           ((> step 0) 0) (t (1- size))))
                 (visible 0) (undated 0) (indices nil))
      (dotimes (i size)
        (let ((e (aref rows i)))
          (cond ((and (or (nth 3 filters) (nth 4 filters)) (not (plist-get (plist-get e :header) :time)))
                 (when (ende-recall--matches e filters t) (cl-incf undated)))
                ((ende-recall--matches e filters) (cl-incf visible)
                 (when (if (> step 0) (>= i at) (<= i at)) (push i indices))))))
      (when (> step 0) (setq indices (nreverse indices)))
      (let* ((n (min limit (length indices)))
             (headers (cl-loop for i in indices repeat n collect (ende-recall--header (aref rows i) preview))))
        (ende-recall--fit
         'list_history (min 1 n) n
         (lambda (k) (append (list :items (vconcat (seq-take headers k)) :returned_count k :visible_count visible)
                             (when (or (nth 3 filters) (nth 4 filters)) (list :undated_excluded undated))
                             (when-let* ((next (nth k indices))) (list :next_cursor (ende-tools--page-cursor size sig (list next 0 0)))))))))))

(defun ende-recall--hit (entry field at query also)
  "Describe ENTRY's match for QUERY in FIELD at AT, noting ALSO in arguments."
  (let* ((from (max 0 (- at 40))) (end (+ at (length query)))
         (to (min (ende-recall--entry-length entry field) (+ end 40)))
         (snippet (ende-recall--excerpt entry field from (- to from))))
    (unless (equal query (substring snippet (- at from) (- end from))) (error "History match changed"))
    (append (ende-recall--identify entry field) (list :start at :snippet_start from :snippet snippet)
            (when also '(:also ["arguments"])))))

(defun ende-recall--check-search-owner (job generation)
  "Stop if JOB's GENERATION was cancelled during a field or snippet read."
  (when (and job (not (ende-job-execution-current-p job generation)))
    (error "History search cancelled")))

(defun ende-recall--scan (rows pos filters query only limit)
  "Scan ROWS from POS for QUERY with FILTERS, restricting to ONLY if given.
Return up to LIMIT indexed hits and the next scan position.  Skip empty
windows while time and input allow.  A tool result match stays pending
until we know whether the arguments match as well."
  (let* ((index (or (car pos) (1- (length rows)))) (second (eql (cadr pos) 1))
         (offset (or (caddr pos) 0)) (pending (nth 3 pos))
         (job (and ende-tools--execution-owner (ende-queue-live-job-by-id ende-tools--execution-owner)))
         (generation (and job (or (ende-job-execution-generation job) 0)))
         (deadline (+ (float-time) ende-recall--scan-seconds)) (window 1)
         (budget ende-tools--scan-chars) (visits ende-tools--scan-fields) hits)
    (while (and (>= index 0) (> visits 0) (> budget 0) (> limit 0)
                (or (= window 1) (and (< (float-time) deadline) (not (input-pending-p)))))
      (cl-decf visits)
      (let* ((entry (aref rows index)) (eligible (ende-recall--matches entry filters))
             (both (and eligible (not only) (>= (or (ende-recall--entry-length entry "arguments") 0) (length query))))
             (field (or only (if second "arguments" (ende-recall--default-field entry))))
             (size (or (and eligible (ende-recall--entry-length entry field)) 0)))
        (when (or (and second (not both))
                  (and pending (or (not second)
                                   (> (+ pending (length query)) (or (ende-recall--entry-length entry "result") 0)))))
          (error "Invalid history search position"))
        (pcase-let ((`(,hit ,next ,span) (ende-tools--literal-window
                                          size offset query budget (lambda (i n) (ende-recall--excerpt entry field i n)))))
          (ende-recall--check-search-owner job generation)
          (cl-decf budget span)
          (cond (next (setq offset next))
                ((and both (not second)) (setq second t offset 0 pending hit))
                (t
                 (when-let* ((start (or pending hit)))
                   (push (cons index (ende-recall--hit entry (if pending "result" field) start query (and pending hit))) hits)
                   (ende-recall--check-search-owner job generation)
                   (cl-decf limit))
                 (cl-decf index)
                 (setq second nil offset 0 pending nil)))))
      (when (and (null hits) (< window ende-recall--max-scan-windows) (or (zerop visits) (zerop budget)))
        (cl-incf window)
        (setq visits ende-tools--scan-fields budget ende-tools--scan-chars)))
    (list (nreverse hits) (append (list index (if second 1 0) offset) (when pending (list pending))))))

(defun ende-recall-search (entries args)
  "Search selected ENTRIES for a literal, returning one hit per event."
  (pcase-let* ((limit (ende-recall--page-limit args "search_history" '("query" "field") 8))
               (query (ende-tools--literal-query args t)) (only (ende-tools--enum args "field" ende-recall--fields))
               (filters (ende-recall--filters args entries)) (cursor (ende-tools--argument args "cursor"))
               (`(,rows ,sig ,pos) (ende-recall--page-state entries cursor (list 'search filters query only) (not only)))
               (`(,hits ,resume) (ende-recall--scan rows pos filters query only limit))
               (n (length hits)))
    (ende-recall--fit
     'search_history (min 1 n) n
     (lambda (k)
       (let* ((omitted (nth k hits)) (next (if omitted (list (car omitted) 0 0) resume))
              (token (ende-tools--page-cursor (length rows) sig next)))
         (append (list :hits (vconcat (mapcar #'cdr (seq-take hits k))) :returned_count k)
                 (when (or (nth 3 filters) (nth 4 filters)) (list :undated_policy "excluded"))
                 (when token (list :next_cursor token))))))))

(defun ende-recall--choices-schema (item description)
  "Accept ITEM or a nonempty array of ITEMs with DESCRIPTION."
  `((:description . ,description)
    (:anyOf . [,item ((:type . "array") (:minItems . 1) (:items . ,item))])))

(defconst ende-recall--filters-schema
  `((:kind . ,(ende-recall--choices-schema
               `((:type . "string") (:enum . ,(vconcat ende-recall--kinds)))
               "Match any listed kind, e.g. [\"user\",\"guidance\"] for corrections. All other filters must also match."))
    (:tool . ,(ende-recall--choices-schema '((:type . "string") (:minLength . 1))
                                           "Only tool calls with any of these exact names."))
    (:status . ((:type . "string") (:enum . ["succeeded" "failed" "returned" "complete"])
                (:description . "Messages and compactions use complete.")))
    (:since . ((:type . "string") (:description . "Inclusive UTC time YYYY-MM-DDTHH:MM:SSZ or elapsed since first request (+0s, +2h30m, +3d); undated entries excluded.")))
    (:until . ((:type . "string") (:description . "Exclusive UTC time or elapsed offset in the same formats.")))
    (:cursor . ((:type . "string") (:minLength . 1)
                (:description . "Pass next_cursor here with unchanged filters and order or query and field.")))
    (:max_results . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-recall--max-page)
                     (:description . "Limit events per page. The response reports returned_count for this page.")))))

(ende-tool-register
 'list_history
 (concat "Browse selected compacted events outside the active context. Default: 12 newest first (bottom); top starts oldest. "
         "IDs are conversation positions and can have gaps. max_results limits a page; visible_count counts all matches. "
         "Omit anchor and cursor to start. To resume, send next_cursor as cursor and omit anchor.")
 `((:type . "object")
   (:properties . ((:order . ((:type . "string") (:enum . ["bottom" "top"])))
                   (:anchor . ((:type . "string") (:minLength . 1)
                               (:description . "Jump before this history ID (bottom) or after it (top). Never combine with cursor.")))
                   (:preview . ((:type . "string") (:enum . ["samples" "none"])
                                (:description . "Default none. Samples add first, middle and last excerpts of text, summary or result.")))
                   ,@ende-recall--filters-schema))
   (:additionalProperties . :json-false))
 (apply-partially #'ende-recall--call 'list_history #'ende-recall-list) '(:resource-kind none :requires-root nil :async t))

(ende-tool-register
 'search_history
 (concat "Find a case-sensitive literal in selected compacted history, newest first (default 8 events). "
         "One snippet per event; start is the first match’s zero-based character offset in field. "
         "If both tool fields match, field=\"result\" and also=[\"arguments\"]. "
         "Scans full fields in bounded windows; follow next_cursor even on an empty page.")
 `((:type . "object")
   (:properties . ((:query . ((:type . "string") (:minLength . 1) (:maxLength . ,ende-tools--max-literal-query)))
                   (:field . ((:type . "string") (:enum . ,(vconcat ende-recall--fields))
                              (:description . "Restrict to one field. Default: message text, summaries, tool arguments and results.")))
                   ,@ende-recall--filters-schema))
   (:required . ["query"]) (:additionalProperties . :json-false))
 (apply-partially #'ende-recall--call 'search_history #'ende-recall-search) '(:resource-kind none :requires-root nil :async t))

(ende-tool-register
 'read_history
 (concat "Read an exact excerpt by history ID without rerunning a tool. Defaults: text for messages, summary for compactions, "
         "result for tools. Prior history calls retain arguments and compact outcomes, not copies of retrieved text. "
         "Images return descriptors. Use a hit’s id, field and start. Continue with next_start.")
 `((:type . "object")
   (:properties . ((:id . ((:type . "string") (:minLength . 1)))
                   (:field . ((:type . "string") (:enum . ,(vconcat ende-recall--fields))))
                   (:start . ((:type . "integer") (:minimum . 0) (:description . "Zero-based character offset (default 0).")))
                   (:count . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-recall--max-read)
                              (:description . "Maximum characters (default 2048).")))))
   (:required . ["id"]) (:additionalProperties . :json-false))
 (apply-partially #'ende-recall--call 'read_history #'ende-recall-read) '(:resource-kind none :requires-root nil :async t))

(provide 'ende-recall)
;;; ende-recall.el ends here
