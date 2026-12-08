;;; ende-evidence.el --- Frozen text observations for delegation -*- lexical-binding: t; -*-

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

;; Only a producing job can designate its observations for a spawn.  The
;; resulting grant contains item references, not authority to inspect a job,
;; archive, project, or original source.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'ende-chat-config)
(require 'ende-observation)
(require 'ende-queue)
(require 'ende-tools)
(require 'ende-transcript)

(cl-defstruct (ende-evidence-item (:constructor ende-evidence--item) (:copier nil))
  id streams heading detail)

(cl-defstruct (ende-evidence--index (:constructor ende-evidence--make-index))
  items last (count 0) tail (delivered 0))

(defconst ende-evidence-max-attachments 8
  "Maximum distinct items granted to one delegated job.")
(defconst ende-evidence--max-page 32)
(defconst ende-evidence--max-read 4096)
(defconst ende-evidence--max-query 256)
(defconst ende-evidence--search-window 65536)

(defun ende-evidence--id (job index)
  "Return the public ID for JOB's one-based item INDEX."
  (format "e%d.%d" (ende-job-id job) index))

(defun ende-evidence--next-id (job index)
  "Return the ID of the next item to be inserted in JOB's INDEX."
  (ende-evidence--id job (1+ (ende-evidence--index-count index))))

(defun ende-evidence--offset (job completed)
  "Format COMPLETED as an offset from JOB's creation, to the second."
  (let* ((seconds (max 0 (floor (- completed (ende-job-enqueued-at job)))))
         (h (/ seconds 3600)) (m (% (/ seconds 60) 60)) (s (% seconds 60)))
    (concat "+" (when (> h 0) (format "%dh" h)) (when (> m 0) (format "%dm" m))
            (when (or (> s 0) (= seconds 0)) (format "%ds" s)))))

(defun ende-evidence--stream-note (streams)
  "Describe only clipping and choices needed to read STREAMS."
  (if (cdr streams)
      (concat "streams=" (mapconcat (lambda (s) (concat (car s) (when (caddr s) "(clipped)"))) streams ","))
    (when (caddr (car streams)) "clipped")))

(defun ende-evidence--insert (job index streams name detail completed)
  "Retain detached STREAMS with NAME and DETAIL at COMPLETED in JOB's INDEX."
  (let* ((id (ende-evidence--next-id job index))
         (heading (format "%s %s %s" (ende-evidence--offset job completed) id (or name "capture")))
         (detail (string-join (delq nil (list detail (ende-evidence--stream-note streams))) "; "))
         (cell (list (ende-evidence--item :id id :streams streams :heading heading :detail detail))))
    (if-let* ((last (ende-evidence--index-last index))) (setcdr last cell)
      (setf (ende-evidence--index-items index) cell))
    (setf (ende-evidence--index-last index) cell)
    (cl-incf (ende-evidence--index-count index))
    id))

(defun ende-evidence--substantive-p (name)
  "Whether a text result from NAME can be an observation."
  (not (member name '("about_thinking" "generate_title" "user_guidance" "list_evidence" "read_evidence"))))

(defun ende-evidence-observer (entry arguments)
  "Return an observer for call ENTRY using only selected fields of ARGUMENTS."
  (let ((name (plist-get (plist-get (ende-transcript-entry-data entry) :call) :name)))
    (when (ende-evidence--substantive-p name)
      (let ((invocation (ende-observation-invocation name arguments)))
        (lambda (result)
          (let ((value (plist-get result :result)))
            (setf (plist-get (ende-transcript-entry-data entry) :observation)
                  (if (and (listp value) (plist-get value :evidence)) 'receipt
                    (list :time (float-time) :invocation invocation
                          :description (when (plist-get result :ok) (ende-observation-description name invocation value)))))))))))

(defun ende-evidence--owned-index (job)
  "Return JOB's index, adding only newly completed transcript text results."
  (let* ((index (or (plist-get (ende-job-instruction job) :evidence-index)
                    (let ((new (ende-evidence--make-index)))
                      (setf (plist-get (ende-job-instruction job) :evidence-index) new)
                      new)))
         (tail (ende-evidence--index-tail index))
         (rest (if tail (cdr tail)
                 (when-let* ((transcript (ende-job-transcript job))) (ende-transcript-entries transcript)))) pending)
    (while rest
      (let* ((entry (car rest)) (data (ende-transcript-entry-data entry)) (note (plist-get data :observation))
             (name (plist-get (plist-get data :call) :name)))
        (when (and (eq (ende-transcript-entry-kind entry) 'tool-result) (plist-get data :text-result)
                   (memq (ende-transcript-entry-status entry) '(succeeded failed returned))
                   (ende-evidence--substantive-p name) (not (eq note 'receipt)))
          (push (list (or (plist-get note :time) (float-time (date-to-time (plist-get data :completed-at))))
                      (ende-observation-field name)
                      (if (eq (ende-transcript-entry-status entry) 'failed)
                          (string-join (delq nil (list (plist-get note :invocation) "failed")) "; ")
                        (plist-get note :description))
                      (ende-transcript-entry-text entry)) pending))
        (setf (ende-evidence--index-tail index) rest)
        (setq rest (cdr rest))))
    ;; A spawn batch publishes results together in request order, not finish order.
    (pcase-dolist (`(,time ,name ,detail ,text) (cl-stable-sort (nreverse pending) #'< :key #'car))
      (ende-evidence--insert job index (list (list "result" text)) name detail time))
    index))

(defun ende-evidence-register (job streams &optional label detail)
  "Freeze STREAMS owned by JOB and return a short, delegable item ID.
Each stream is (NAME TEXT [CLIPPED]); TEXT is precisely the retained text,
including any trailing newline.  CLIPPED is t when the producer omitted
source text.  Lengths and read positions count characters, not bytes.
LABEL and DETAIL are optional display text, not grants of access."
  (unless (and (proper-list-p streams) (<= 1 (length streams) 8)
               (or (null label) (stringp label)) (or (null detail) (stringp detail)))
    (error "Expected one to eight evidence streams and optional text labels"))
  (let ((completed (float-time)) names frozen)
    (dolist (stream streams)
      (pcase-let ((`(,name ,text . ,flags) stream))
        (unless (and (proper-list-p stream) (<= 2 (length stream) 3)
                     (stringp name) (<= (length name) 32) (string-match-p "\\`[[:alnum:]_-]+\\'" name)
                     (not (member name names)) (stringp text) (booleanp (car flags)))
          (error "Expected distinct named text streams with optional clipped flags"))
        (push name names)
        (push (list (substring-no-properties name) (substring-no-properties text) (car flags)) frozen)))
    (copy-sequence (ende-evidence--insert job (ende-evidence--owned-index job) (nreverse frozen)
                                          (ende-observation-field label) (ende-observation-field detail 512) completed))))

(defun ende-evidence-owned-items (job)
  "Return JOB's authorized owned catalog in observation order, oldest first.
Attached grants do not confer ownership.  Do not modify the returned list."
  (ende-evidence--index-items (ende-evidence--owned-index job)))

(defun ende-evidence--find (id items)
  "Find an immutable item by ID in authorized ITEMS only."
  (cl-find id items :key #'ende-evidence-item-id :test #'equal))

(defun ende-evidence-resolve (job ids)
  "Return JOB's immutable items for IDS in spawn order, or signal an error."
  (when ids
    (unless (and (proper-list-p ids) (<= (length ids) ende-evidence-max-attachments)
                 (cl-every #'stringp ids) (= (length ids) (length (delete-dups (copy-sequence ids)))))
      (error "Expected up to %d distinct evidence IDs" ende-evidence-max-attachments))
    (let ((items (ende-evidence-owned-items job)))
      (mapcar (lambda (id) (or (ende-evidence--find id items) (error "No such evidence in this job"))) ids))))

(defun ende-evidence--summary (id label streams)
  "Describe ID, LABEL and retained STREAMS without including body text."
  (append (list :id id) (when label (list :label label))
          (list :streams (vconcat (cl-loop for (name text clipped) in streams
                                           collect (list :name name :length (length text) :clipped clipped))))))

(defun ende-evidence--row (item)
  "Return ITEM's compact catalog row, without any body text."
  (let ((heading (ende-evidence-item-heading item)) (detail (ende-evidence-item-detail item)))
    (if (string-empty-p detail) heading (concat heading " " detail))))

(defun ende-evidence-catalog (items)
  "Return a short task preamble for granted ITEMS, without any body text."
  (when items
    (concat "Assigned evidence (read_evidence; frozen text, not source access):\n"
            (mapconcat #'ende-evidence--row items "\n")
            "\n\n")))

(defun ende-evidence--caller ()
  "Return only the current tool execution's actual job."
  (let ((job (ende-queue-live-job-by-id ende-tools--execution-owner)))
    (unless (and job (ende-job-current-p job) (memq (ende-job-type job) '(chat agent)))
      (error "Evidence tools require an active Ende job"))
    job))

(defun ende-evidence-capture-writer (label arguments)
  "Bind LABEL, ARGUMENTS' invocation, and owner now for a completed capture.
Spawned agents may capture only when their policy permits delegation.
The writer accepts streams, receipt metadata and an optional observed window."
  (let* ((job (ende-evidence--caller))
         (generation (or (ende-job-execution-generation job) 0))
         (tool ende-tools--access-tool) (name (symbol-name tool))
         (limit (when (member name ende-tools--browse-names) (ende-tools--browse-byte-limit name)))
         (invocation (ende-observation-invocation name arguments)) (label (ende-observation-field label)))
    (when (and (eq (ende-job-type job) 'agent)
               (not (ende-chat-config-spawn-roles (ende-job-access-policy job))))
      (error "This agent cannot delegate; omit destination for inline output"))
    (lambda (streams metadata &optional window)
      (unless (ende-job-execution-current-p job generation)
        (error "Evidence capture no longer belongs to a current job execution"))
      (cl-flet ((receipt (id) (cons :evidence (cons (ende-evidence--summary id label streams) metadata))))
        (when (and limit (> (ende-tools--browse-response-bytes
                             tool (receipt (ende-evidence--next-id job (ende-evidence--owned-index job)))) limit))
          (error "Browse byte limit too small for an evidence receipt"))
        (let ((detail (ende-observation-description name invocation (or window metadata))))
          (receipt (ende-evidence-register job streams name (string-join (delq nil (list detail (unless (equal label name) label))) "; "))))))))

(defun ende-evidence--page (items pending)
  "Fit catalog ITEMS in one page, with `more' only if some of PENDING remain."
  (let ((rows (mapcar #'ende-evidence--row items)) (limit (ende-tools--browse-byte-limit "list_evidence")))
    (cl-labels ((build (lines) (append (list :items (vconcat lines)) (when (< (length lines) pending) (list :more t))))
                (fits (value) (<= (ende-tools--browse-response-bytes 'list_evidence value) limit)))
      (or (ende-tools--fit-window (if rows 1 0) (length rows) (lambda (n) (build (seq-take rows n))) #'fits)
          ;; Keep the ID and tool even when a long description alone fills the budget.
          (when-let* ((row (car rows)) (minimum (length (ende-evidence-item-heading (car items))))
                      ((< minimum (length row))))
            (ende-tools--fit-window minimum (1- (length row))
                                    (lambda (n) (build (list (concat (substring row 0 n) "…")))) #'fits))
          (error "Browse byte limit too small for an evidence listing")))))

(defun ende-evidence--list-tool (arguments _root)
  "Deliver the next bounded page of this job's observations for ARGUMENTS."
  (ende-tools--assert-properties arguments '("max_results") "list_evidence")
  (let ((job (ende-evidence--caller)))
    (unless (ende-chat-config-spawn-roles (ende-job-access-policy job)) (error "Delegation is not enabled"))
    (let* ((index (ende-evidence--owned-index job)) (items (ende-evidence-owned-items job))
           (delivered (ende-evidence--index-delivered index)) (pending (- (length items) delivered))
           (count (min pending (ende-tools--bounded-integer arguments "max_results" 12 ende-evidence--max-page)))
           (records (seq-take (nthcdr delivered items) count))
           (page (ende-evidence--page records pending)))
      (cl-incf (ende-evidence--index-delivered index) (length (plist-get page :items)))
      page)))

(defun ende-evidence--search (query text start)
  "Find literal QUERY in a bounded window of TEXT from START.
Return (MATCH . NEXT); NEXT resumes a miss without losing split matches."
  (unless (and (stringp query) (<= 1 (length query) ende-evidence--max-query))
    (error "Expected a nonempty literal query of at most %d characters" ende-evidence--max-query))
  (let* ((next (+ start ende-evidence--search-window))
         (end (+ next (1- (length query)))))
    (if (>= end (length text)) (cons (string-search query text start) nil)
      (let ((offset (string-search query (substring-no-properties text start end))))
        (if offset (cons (+ start offset) nil) (cons nil next))))))

(defun ende-evidence--read-tool (arguments _root)
  "Search or read one bounded range in the caller's owned or attached items."
  (ende-tools--assert-properties arguments '("id" "stream" "start" "count" "query") "read_evidence")
  (let* ((job (ende-evidence--caller))
         (id (ende-tools--required-string arguments "id"))
         (item (or (ende-evidence--find id (plist-get (ende-job-instruction job) :assigned-evidence))
                   (ende-evidence--find id (ende-evidence-owned-items job))
                   (error "Evidence is not owned by or attached to this job")))
         (streams (ende-evidence-item-streams item))
         (name (ende-tools--argument arguments "stream"))
         (stream (or (if name (assoc name streams) (and (not (cdr streams)) (car streams)))
                     (error "Select a named stream from the evidence catalog")))
         (text (cadr stream)) (size (length text))
         (start (ende-tools--bounded-integer arguments "start" 0 size 0))
         (count (ende-tools--bounded-integer arguments "count" 2048 ende-evidence--max-read))
         (query (ende-tools--argument arguments "query"))
         (search (when query (ende-evidence--search query text start)))
         (at (if query (car search) start))
         (base (list :id id :stream (car stream) :length size :clipped (caddr stream))))
    (if (null at)
        (append base (list :found nil) (when (cdr search) (list :next_start (cdr search))))
      (let ((limit (ende-tools--browse-byte-limit "read_evidence")))
        (or (ende-tools--fit-window
             (if (< at size) 1 0) (min count (- size at))
             (lambda (n) (append base (when query (list :found t))
                                 (list :start at :content (substring-no-properties text at (+ at n)))
                                 (when (< (+ at n) size) (list :next_start (+ at n)))))
             (lambda (page) (<= (ende-tools--browse-response-bytes 'read_evidence page) limit)))
            (error "Browse byte limit too small for an evidence excerpt"))))))

(ende-tool-register
 'list_evidence
 "List this job's new observations once, oldest first. Rows give +time since job creation, evidence ID, and description (no bodies). Call again if more is true. Pass selected IDs in spawn_agent.evidence_ids. Requires delegation."
 `((:type . "object")
   (:properties . ((:max_results . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-evidence--max-page)))))
   (:additionalProperties . :json-false))
 #'ende-evidence--list-tool '(:resource-kind job-evidence :requires-root nil))

(ende-tool-register
 'read_evidence
 "Read frozen text from one owned or attached item. Omit stream for a single-stream item. Read from zero-based character start (default 0). With query, search a bounded window for the first case-sensitive literal match and read from there. Count caps returned characters. Resume a search miss with query and next_start; omit query to continue reading a hit. Clipped describes the retained stream, not this page."
 `((:type . "object")
   (:properties . ((:id . ((:type . "string") (:minLength . 1)))
                   (:stream . ((:type . "string") (:minLength . 1)))
                   (:start . ((:type . "integer") (:minimum . 0)))
                   (:count . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-evidence--max-read)))
                   (:query . ((:type . "string") (:minLength . 1) (:maxLength . ,ende-evidence--max-query)))))
   (:required . ["id"]) (:additionalProperties . :json-false))
 #'ende-evidence--read-tool '(:resource-kind job-evidence :requires-root nil))

(provide 'ende-evidence)

;;; ende-evidence.el ends here
