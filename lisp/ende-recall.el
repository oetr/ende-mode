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
(require 'ende-queue)
(require 'ende-tool-store)
(require 'ende-tools)
(require 'subr-x)

(declare-function ende-chat-history "ende-chat" (job &optional full))

(defconst ende-recall--max-page 32)
(defconst ende-recall--max-read 4096)
(defconst ende-recall--max-query 256)
(defconst ende-recall--scan-chars 65536)
(defconst ende-recall--scan-fields 128)

(defun ende-recall--transcript-row (job entry)
  "Describe a completed child JOB's transcript ENTRY without copying its body."
  (let* ((data (ende-transcript-entry-data entry))
         (size (ende-transcript-entry-length entry))
         (reader (lambda (i n) (ende-transcript-entry-substring entry i (+ i n))))
         (time (plist-get data :completed-at)))
    (pcase (ende-transcript-entry-kind entry)
      ('context-fence
       (when (eq (ende-transcript-entry-status entry) 'complete)
         (list :id (format "compact-%s:%s" (ende-job-id job) (ende-transcript-entry-id entry)) :kind "compaction"
               :header (list :time time :status "complete" :subject (funcall reader 0 (min 96 size))
                             :summary_chars size :samples (ende-tool-store-samples size reader))
               :read (lambda (_field i n) (funcall reader i n)))))
      ('tool-result
       (let* ((call (plist-get data :call)) (name (plist-get call :name)) (args (plist-get call :arguments))
              (id (plist-get call :execution-id)) (image (plist-get data :image)) (status (ende-transcript-entry-status entry)))
         (when (and (stringp id) (stringp name) (stringp args) (memq status '(succeeded failed returned))
                    (not (member name '("about_thinking" "user_guidance"))))
           (list :id id :kind "tool"
                 :header (append (list :time time :tool name :status (symbol-name status) :arguments_chars (length args)
                                       :subject (substring args 0 (min 96 (length args))))
                                 (or image (list :result_chars size :samples (ende-tool-store-samples size reader))))
                 :read (lambda (field i n) (if (equal field "arguments") (substring args i (+ i n)) (funcall reader i n))))))))))

(defun ende-recall-scope (job &optional full)
  "Check JOB's own selected history for a committed fence, or return FULL rows."
  (pcase (ende-job-type job)
    ('chat (ende-chat-history job full))
    ('agent
     (when-let* ((transcript (ende-job-transcript job)) (entries (ende-transcript-entries transcript))
                 (last (cl-find-if (lambda (e) (and (eq (ende-transcript-entry-kind e) 'context-fence)
                                                    (eq (ende-transcript-entry-status e) 'complete))) entries :from-end t)))
       (if (not full) t
         (let ((seen (make-hash-table :test #'equal)) rows)
           (catch 'done
             (dolist (entry entries)
               (when-let* ((row (ende-recall--transcript-row job entry)) (id (plist-get row :id)) ((not (gethash id seen))))
                 (puthash id t seen) (push row rows))
               (when (eq entry last) (throw 'done nil))))
           (nreverse rows)))))))

(defun ende-recall--call (name function args)
  "Execute history tool NAME with FUNCTION and ARGS only in its owner's scope."
  (let ((job (ende-queue-live-job-by-id ende-tools--execution-owner)))
    (unless (and job (ende-job-current-p job) (eq (ende-job-request-phase job) 'work)
                 (eq ende-tools--request-phase 'work) (memq name (plist-get (ende-job-access-policy job) :active-tools)))
      (error "History tool is not available in this job or phase"))
    (let ((rows (ende-recall-scope job t)))
      (unless rows (error "No committed context fence in selected history"))
      (funcall function rows args))))

(defun ende-recall--enum (args key values &optional default)
  "Read KEY from ARGS, restricted to VALUES, with optional DEFAULT."
  (if-let* ((value (ende-tools--argument args key)))
      (if (member value values) value (error "Invalid %s: expected one of %s" key values))
    default))

(defun ende-recall--utc (args key)
  "Read an optional UTC timestamp from ARGS at KEY."
  (when-let* ((value (ende-tools--argument args key)))
    (unless (and (stringp value) (= (length value) 20)
                 (equal value (ignore-errors (format-time-string "%FT%TZ" (date-to-time value) t))))
      (error "%s must be a UTC timestamp (YYYY-MM-DDTHH:MM:SSZ)" key))
    value))

(defun ende-recall--filters (args)
  "Validate the shared event filters in ARGS."
  (let ((kind (ende-recall--enum args "kind" '("tool" "compaction")))
        (tool (ende-tools--argument args "tool"))
        (status (ende-recall--enum args "status" '("succeeded" "failed" "returned" "complete")))
        (since (ende-recall--utc args "since")) (until (ende-recall--utc args "until")))
    (when tool (ende-tools--required-string args "tool"))
    (when (and since until (not (string< since until))) (error "since must precede until"))
    (list kind tool status since until)))

(defun ende-recall--matches (entry filters &optional ignore-time)
  "Whether ENTRY meets FILTERS, optionally checking only its non-time filters."
  (pcase-let* ((`(,kind ,tool ,status ,since ,until) filters)
               (h (plist-get entry :header)) (time (plist-get h :time)))
    (and (or (not kind) (equal kind (plist-get entry :kind)))
         (or (not tool) (equal tool (plist-get h :tool)))
         (or (not status) (equal status (plist-get h :status)))
         (or ignore-time
             (and (or (not since) (and time (not (string< time since))))
                  (or (not until) (and time (string< time until))))))))

(defun ende-recall--entry-length (entry field)
  "Return the length in characters of ENTRY's text FIELD, or nil."
  (let ((h (plist-get entry :header)))
    (pcase field ("arguments" (plist-get h :arguments_chars)) ("result" (plist-get h :result_chars))
           ("summary" (plist-get h :summary_chars)))))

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

(defun ende-recall-read (entries args)
  "Read a bounded field window in one of ENTRIES, selected by ARGS."
  (ende-tools--assert-properties args '("id" "field" "start" "count") "read_history")
  (let* ((id (ende-tools--required-string args "id"))
         (e (or (cl-find id entries :test #'equal :key (lambda (r) (plist-get r :id))) (error "ID is not in selected history")))
         (h (plist-get e :header))
         (field (ende-recall--enum args "field" '("arguments" "result" "summary")
                                  (if (equal (plist-get e :kind) "tool") "result" "summary")))
         (size (ende-recall--entry-length e field)))
    (if (not size)
        (if (and (equal field "result") (plist-get h :media_type))
            (ende-recall--fit 'read_history 0 0
                              (lambda (_) (list :id id :field field :media_type (plist-get h :media_type) :bytes (plist-get h :bytes))))
          (error "No such text field in this history entry"))
      (let* ((at (ende-tools--bounded-integer args "start" 0 size 0))
             (n (min (- size at) (ende-tools--bounded-integer args "count" 2048 ende-recall--max-read)))
             (text (ende-recall--excerpt e field at n)))
        (ende-recall--fit
         'read_history (min 1 n) n
         (lambda (k) (append (list :id id :field field :length_chars size :start at :text (substring text 0 k))
                             (when (< (+ at k) size) (list :next_start (+ at k))))))))))

(defun ende-recall--page-state (entries cursor key)
  "Revalidate CURSOR in chronological ENTRIES against KEY and its original prefix.
Return (PREFIX SIGNATURE POSITION); appending entries cannot shift a page."
  (let ((size (length entries)) pos signature)
    (when cursor
      (unless (and (stringp cursor) (< (length cursor) 140)
                   (string-match (rx string-start "h1." (group (+ digit)) "." (group (+ digit)) "."
                                     (group (+ digit)) "." (group (+ digit)) "." (group (= 32 xdigit)) string-end) cursor))
        (error "Malformed history cursor"))
      (setq signature (match-string 5 cursor)
            pos (cl-loop for i from 2 to 4 collect (string-to-number (match-string i cursor)))
            size (string-to-number (match-string 1 cursor)))
      (unless (and (> size 0) (<= size (length entries)) (< (car pos) size) (< (cadr pos) 3))
        (error "History cursor is outside this scope")))
    (let* ((print-level nil) (print-length nil) (prefix (seq-take entries size))
           (digest (substring (secure-hash 'sha256 (prin1-to-string
                                                    (cons key (mapcar (lambda (e) (cons (plist-get e :id) (plist-get e :revision))) prefix)))) 0 32)))
      (when (and signature (not (equal signature digest))) (error "History selection or query changed; start a new page"))
      (list (vconcat prefix) digest pos))))

(defun ende-recall--cursor (size signature pos)
  "Encode POS in a snapshot of SIZE with SIGNATURE."
  (when (and pos (<= 0 (car pos)) (< (car pos) size))
    (format "h1.%d.%d.%d.%d.%s" size (car pos) (cadr pos) (caddr pos) signature)))

(defun ende-recall--header (e preview)
  "Return E's bounded public header with optional PREVIEW samples."
  (let ((h (plist-get e :header)))
    (append (list :id (plist-get e :id) :kind (plist-get e :kind))
            (cl-loop for (k v) on h by #'cddr unless (or (eq k :owner) (and (not preview) (eq k :samples))) append (list k v)))))

(defun ende-recall-list (entries args)
  "Browse a page of selected ENTRIES according to ARGS."
  (ende-tools--assert-properties args '("order" "anchor" "cursor" "max_results" "preview" "kind" "tool" "status" "since" "until") "list_history")
  (let* ((order (ende-recall--enum args "order" '("top" "bottom") "bottom"))
         (preview (equal "samples" (ende-recall--enum args "preview" '("samples" "none") "samples")))
         (filters (ende-recall--filters args)) (cursor (ende-tools--argument args "cursor"))
         (anchor (ende-tools--argument args "anchor"))
         (limit (ende-tools--bounded-integer args "max_results" 12 ende-recall--max-page))
         (step (if (equal order "top") 1 -1)))
    (when (and anchor cursor) (error "Choose either anchor or cursor"))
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
         (lambda (k) (append (list :items (vconcat (seq-take headers k)) :page_size k :visible_count visible)
                             (when (or (nth 3 filters) (nth 4 filters)) (list :undated_excluded undated))
                             (when-let* ((next (nth k indices))) (list :next_cursor (ende-recall--cursor size sig (list next 0 0)))))))))))

(defun ende-recall-search (entries args)
  "Search literal text in selected ENTRIES, including beyond header previews."
  (ende-tools--assert-properties args '("query" "cursor" "max_results" "kind" "tool" "status" "since" "until") "search_history")
  (let* ((query (ende-tools--required-string args "query")) (qlen (length query))
         (limit (ende-tools--bounded-integer args "max_results" 8 ende-recall--max-page))
         (filters (ende-recall--filters args)) (cursor (ende-tools--argument args "cursor")))
    (when (> qlen ende-recall--max-query) (error "History query is too long"))
    (pcase-let* ((`(,rows ,sig ,pos) (ende-recall--page-state entries cursor (list 'search filters query)))
                 (size (length rows)) (i (or (car pos) (1- size))) (f (or (cadr pos) 0)) (at (or (caddr pos) 0))
                 (budget ende-recall--scan-chars) (visits ende-recall--scan-fields)
                 (hits nil) (after nil))
      (while (and (>= i 0) (> budget 0) (> visits 0) (< (length hits) limit))
        (let* ((e (aref rows i)) (field (aref ["arguments" "result" "summary"] f))
               (len (and (ende-recall--matches e filters) (ende-recall--entry-length e field)))
               (positions (if len (max 0 (1+ (- len at qlen))) 0))
               (span (min positions budget)))
          (cl-decf visits)
          (when (> span 0)
            (let* ((start at) (text (ende-recall--excerpt e field start (+ span (1- qlen)))) (p 0) hit)
              (while (and (< (length hits) limit) (setq hit (string-search query text p)))
                (let* ((from (max 0 (- hit 40))) (end (min (length text) (+ hit qlen 40))))
                  (push (list :id (plist-get e :id) :field field :start (+ start hit) :end (+ start hit qlen)
                              :snippet_start (+ start from) :snippet (substring text from end)) hits))
                (setq p (+ hit qlen))
                (push (list i f (+ start p)) after))
              (setq at (+ start (if (= (length hits) limit) p span)))
              (cl-decf budget span)))
          (when (or (not len) (> (+ at qlen) len))
            (setq at 0 f (1+ f))
            (when (= f 3) (setq f 0 i (1- i))))))
      (setq hits (nreverse hits) after (nreverse after))
      (let ((n (length hits)) (resume (list i f at)))
        (ende-recall--fit
         'search_history (min 1 n) n
         (lambda (k) (append (list :hits (vconcat (seq-take hits k)) :page_size k)
                             (when (or (nth 3 filters) (nth 4 filters)) (list :undated_policy "excluded"))
                             (when-let* ((next (ende-recall--cursor size sig (if (< k n) (nth (1- k) after) resume))))
                               (list :next_cursor next)))))))))

(defconst ende-recall--filters-schema
  '((:kind . ((:type . "string") (:enum . ["tool" "compaction"])))
    (:tool . ((:type . "string") (:minLength . 1)))
    (:status . ((:type . "string") (:enum . ["succeeded" "failed" "returned" "complete"])))
    (:since . ((:type . "string") (:description . "Inclusive UTC time: YYYY-MM-DDTHH:MM:SSZ; undated entries excluded.")))
    (:until . ((:type . "string") (:description . "Exclusive UTC time in the same format.")))
    (:cursor . ((:type . "string") (:description . "Resume next_cursor with the same filters and order/query.")))
    (:max_results . ((:type . "integer") (:minimum . 1) (:maximum . 32)))))

(ende-tool-register
 'list_history
 "Browse selected tools and summaries covered by your own committed context fences. Newest first (bottom), or oldest first (top). An optional exclusive anchor ID starts beside a known entry. Headers include character lengths and result samples unless preview is none. page_size is this page; visible_count includes all matching entries. Use next_cursor to continue."
 `((:type . "object")
   (:properties . ((:order . ((:type . "string") (:enum . ["bottom" "top"])))
                   (:anchor . ((:type . "string") (:minLength . 1)))
                   (:preview . ((:type . "string") (:enum . ["samples" "none"]))) ,@ende-recall--filters-schema))
   (:additionalProperties . :json-false))
 (lambda (args _root) (ende-recall--call 'list_history #'ende-recall-list args)) '(:resource-kind none :requires-root nil))

(ende-tool-register
 'search_history
 "Search your selected compacted history, newest first, for a case-sensitive literal in retained arguments, results and summaries. Hits identify a field, zero-based character offsets and a snippet. Resume next_cursor even on an empty page: each search scans bounded windows, not just listing samples."
 `((:type . "object")
   (:properties . ((:query . ((:type . "string") (:minLength . 1) (:maxLength . ,ende-recall--max-query))) ,@ende-recall--filters-schema))
   (:required . ["query"]) (:additionalProperties . :json-false))
 (lambda (args _root) (ende-recall--call 'search_history #'ende-recall-search args)) '(:resource-kind none :requires-root nil))

(ende-tool-register
 'read_history
 "Read exact text by ID from your selected compacted history, never rerunning a tool. Field defaults to result for tools or summary for compactions. start is a zero-based character offset (default 0); count caps the excerpt (default 2048). Resume with next_start. A nontext result returns its descriptor, not binary data."
 `((:type . "object")
   (:properties . ((:id . ((:type . "string") (:minLength . 1)))
                   (:field . ((:type . "string") (:enum . ["arguments" "result" "summary"])))
                   (:start . ((:type . "integer") (:minimum . 0)))
                   (:count . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-recall--max-read)))))
   (:required . ["id"]) (:additionalProperties . :json-false))
 (lambda (args _root) (ende-recall--call 'read_history #'ende-recall-read args)) '(:resource-kind none :requires-root nil))

(provide 'ende-recall)
;;; ende-recall.el ends here
