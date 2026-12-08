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
(require 'ende-provider-config)
(require 'ende-queue)
(require 'ende-tools)
(require 'ende-transcript)

(cl-defstruct (ende-evidence-item (:constructor ende-evidence--item) (:copier nil))
  id streams label metadata)

(cl-defstruct (ende-evidence--index (:constructor ende-evidence--make-index))
  (items (make-hash-table :test #'equal)) tail)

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
  (ende-evidence--id job (1+ (hash-table-count (ende-evidence--index-items index)))))

(defun ende-evidence--insert (job index streams label metadata)
  "Retain already detached STREAMS, LABEL, and METADATA in JOB's INDEX."
  (let ((id (ende-evidence--next-id job index)))
    (puthash id (ende-evidence--item :id id :streams streams :label label :metadata metadata)
             (ende-evidence--index-items index))
    id))

(defun ende-evidence--short-label (value)
  "Return a bounded plain label for VALUE, or nil."
  (when (stringp value) (substring-no-properties value 0 (min (length value) 120))))

(defun ende-evidence--owned-index (job)
  "Return JOB's index, adding only newly completed transcript text results."
  (let* ((index (or (plist-get (ende-job-instruction job) :evidence-index)
                    (let ((new (ende-evidence--make-index)))
                      (setf (plist-get (ende-job-instruction job) :evidence-index) new)
                      new)))
         (tail (ende-evidence--index-tail index))
         (rest (if tail (cdr tail)
                 (when-let* ((transcript (ende-job-transcript job))) (ende-transcript-entries transcript)))))
    (while rest
      (let* ((entry (car rest)) (data (ende-transcript-entry-data entry)) (call (plist-get data :call)))
        (when (and (eq (ende-transcript-entry-kind entry) 'tool-result) (plist-get data :text-result))
          ;; A completed result already owns detached text.  Do not materialize
          ;; or parse its body just to list it, or copy it again for each child.
          (ende-evidence--insert job index (list (list "result" (ende-transcript-entry-text entry)))
                                 (ende-evidence--short-label (plist-get call :name))
                                 (list :call_id (ende-evidence--short-label (plist-get call :id))
                                       :round (ende-transcript-entry-round entry)
                                       :status (symbol-name (ende-transcript-entry-status entry)))))
        (setf (ende-evidence--index-tail index) rest)
        (setq rest (cdr rest))))
    index))

(defun ende-evidence-register (job streams &optional label metadata)
  "Freeze STREAMS owned by JOB and return a short, delegable item ID.
Each stream is (NAME TEXT [CLIPPED]); TEXT is precisely the retained text,
including any trailing newline.  CLIPPED is t when the producer omitted
source text.  Lengths and read positions count characters, not bytes.
LABEL is optional display text; METADATA is optional public JSON object
metadata (a plist with keyword or string keys, at most 512 encoded bytes).
Neither conveys authority.  Registration does not grant another job access."
  (unless (and (proper-list-p streams) (<= 1 (length streams) 8) (or (null label) (stringp label)))
    (error "Expected one to eight evidence streams and an optional text label"))
  (when metadata
    (setq metadata (ende-provider-config--json-object metadata nil))
    (when (> (ende-tools--browse-json-bytes metadata) 512) (error "Evidence metadata exceeds 512 bytes")))
  (let (names frozen)
    (dolist (stream streams)
      (pcase-let ((`(,name ,text . ,flags) stream))
        (unless (and (proper-list-p stream) (<= 2 (length stream) 3)
                     (stringp name) (<= (length name) 32) (string-match-p "\\`[[:alnum:]_-]+\\'" name)
                     (not (member name names)) (stringp text) (booleanp (car flags)))
          (error "Expected distinct named text streams with optional clipped flags"))
        (push name names)
        (push (list (substring-no-properties name) (substring-no-properties text) (car flags)) frozen)))
    (copy-sequence (ende-evidence--insert job (ende-evidence--owned-index job) (nreverse frozen)
                                          (ende-evidence--short-label label) metadata))))

(defun ende-evidence-resolve (job ids)
  "Return JOB's immutable items for IDS in spawn order, or signal an error."
  (when ids
    (unless (and (proper-list-p ids) (<= (length ids) ende-evidence-max-attachments)
                 (cl-every #'stringp ids) (= (length ids) (length (delete-dups (copy-sequence ids)))))
      (error "Expected up to %d distinct evidence IDs" ende-evidence-max-attachments))
    (let ((items (ende-evidence--index-items (ende-evidence--owned-index job))))
      (mapcar (lambda (id) (or (gethash id items) (error "No such evidence in this job"))) ids))))

(defun ende-evidence--summary (id label streams)
  "Describe ID, LABEL and retained STREAMS without including body text."
  (append (list :id id) (when label (list :label label))
          (list :streams (vconcat (cl-loop for (name text clipped) in streams
                                           collect (list :name name :length (length text) :clipped clipped))))))

(defun ende-evidence--describe (item)
  "Describe ITEM's public metadata without including body text."
  (append (ende-evidence--summary (ende-evidence-item-id item) (ende-evidence-item-label item)
                                  (ende-evidence-item-streams item))
          (when-let* ((metadata (ende-evidence-item-metadata item))) (list :metadata metadata))))

(defun ende-evidence-catalog (items)
  "Return a short task preamble for granted ITEMS, without any body text."
  (when items
    (concat "Assigned evidence (read_evidence; frozen text, not source access):\n"
            (mapconcat (lambda (item) (ende-tools--browse-json (ende-evidence--describe item))) items "\n")
            "\n\n")))

(defun ende-evidence--caller ()
  "Return only the current tool execution's actual job."
  (let ((job (ende-queue-live-job-by-id ende-tools--execution-owner)))
    (unless (and job (ende-job-current-p job) (memq (ende-job-type job) '(chat agent)))
      (error "Evidence tools require an active Ende job"))
    job))

(defun ende-evidence-capture-writer (label)
  "Bind LABEL and its owner now; return a writer for a completed capture.
Spawned agents may capture only when their policy permits delegation.
The writer accepts STREAMS and public METADATA and returns only a receipt."
  (let* ((job (ende-evidence--caller))
         (generation (or (ende-job-execution-generation job) 0))
         (tool ende-tools--access-tool) (name (symbol-name tool))
         (limit (when (member name ende-tools--browse-names) (ende-tools--browse-byte-limit name)))
         (label (ende-evidence--short-label label)))
    (when (and (eq (ende-job-type job) 'agent)
               (not (ende-chat-config-spawn-roles (ende-job-access-policy job))))
      (error "This agent cannot delegate; omit destination for inline output"))
    (lambda (streams metadata)
      (unless (ende-job-execution-current-p job generation)
        (error "Evidence capture no longer belongs to a current job execution"))
      (cl-flet ((receipt (id) (cons :evidence (cons (ende-evidence--summary id label streams) metadata))))
        (when (and limit (> (ende-tools--browse-response-bytes
                             tool (receipt (ende-evidence--next-id job (ende-evidence--owned-index job)))) limit))
          (error "Browse byte limit too small for an evidence receipt"))
        (receipt (ende-evidence-register job streams label (cons :tool (cons name metadata))))))))

(defun ende-evidence--list-tool (arguments _root)
  "List a bounded page of the calling job's item metadata for ARGUMENTS."
  (ende-tools--assert-properties arguments '("before" "max_results") "list_evidence")
  (let ((job (ende-evidence--caller)))
    (unless (ende-chat-config-spawn-roles (ende-job-access-policy job)) (error "Delegation is not enabled"))
    (let* ((items (ende-evidence--index-items (ende-evidence--owned-index job)))
           (size (hash-table-count items))
           (before (ende-tools--bounded-integer arguments "before" (1+ size) most-positive-fixnum))
           (top (min size (1- before)))
           (count (min top (ende-tools--bounded-integer arguments "max_results" 12 ende-evidence--max-page)))
           (records (cl-loop for i from top downto (1+ (- top count))
                             collect (ende-evidence--describe (gethash (ende-evidence--id job i) items))))
           (limit (ende-tools--browse-byte-limit "list_evidence")))
      (or (ende-tools--fit-window
           (min 1 count) count
           (lambda (n) (append (list :items (vconcat (seq-take records n)))
                               (when (< n top) (list :next_before (1+ (- top n))))))
           (lambda (page) (<= (ende-tools--browse-response-bytes 'list_evidence page) limit)))
          (when (> count 0)
            (append (list :items [] :omitted_id (ende-evidence--id job top))
                    (when (> top 1) (list :next_before top))))
          (error "Browse byte limit too small for an evidence listing")))))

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
  "Search or read one bounded range in an item granted to the calling job."
  (ende-tools--assert-properties arguments '("id" "stream" "start" "count" "query") "read_evidence")
  (let* ((job (ende-evidence--caller))
         (id (ende-tools--required-string arguments "id"))
         (item (or (cl-find id (plist-get (ende-job-instruction job) :assigned-evidence)
                            :key #'ende-evidence-item-id :test #'equal)
                   (error "Evidence is not assigned to this job")))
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
 "List your job's completed text observations, newest first. Returns short IDs and metadata only, not result bodies or tool arguments. Pass next_before as before to resume; omitted_id marks a record that could not fit. Attach selected IDs in spawn_agent.evidence_ids. Requires delegation."
 `((:type . "object")
   (:properties . ((:before . ((:type . "integer") (:minimum . 1)))
                   (:max_results . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-evidence--max-page)))))
   (:additionalProperties . :json-false))
 #'ende-evidence--list-tool '(:resource-kind job-evidence :requires-root nil))

(ende-tool-register
 'read_evidence
 "Read frozen text from one assigned item only. Omit stream for a single-stream item. Read from zero-based character start (default 0). With query, search a bounded window for the first case-sensitive literal match and read from there. Count caps returned characters. Resume a search miss with query and next_start; omit query to continue reading a hit. Clipped describes the retained stream, not this page."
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
