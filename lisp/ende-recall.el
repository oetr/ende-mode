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
(require 'ende-tool-store)
(require 'ende-tools)
(require 'subr-x)

(defconst ende-recall--max-page 32)
(defconst ende-recall--max-read 4096)
(defconst ende-recall--max-query 256)
(defconst ende-recall--scan-chars 65536)
(defconst ende-recall--scan-fields 128)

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

(defun ende-recall--matches (entry filters)
  "Whether ENTRY meets FILTERS.  Undated entries never match a time window."
  (pcase-let* ((`(,kind ,tool ,status ,since ,until) filters)
               (h (plist-get entry :header)) (time (plist-get h :time)))
    (and (or (not kind) (equal kind (plist-get entry :kind)))
         (or (not tool) (equal tool (plist-get h :tool)))
         (or (not status) (equal status (plist-get h :status)))
         (or (not since) (and time (not (string< time since))))
         (or (not until) (and time (string< time until))))))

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
            (list :id id :field field :media_type (plist-get h :media_type) :bytes (plist-get h :bytes))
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
    (let* ((prefix (seq-take entries size))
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
          (when (and (or (nth 3 filters) (nth 4 filters)) (not (plist-get (plist-get e :header) :time))) (cl-incf undated))
          (when (ende-recall--matches e filters) (cl-incf visible)
                (when (if (> step 0) (>= i at) (<= i at)) (push i indices)))))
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

(provide 'ende-recall)
;;; ende-recall.el ends here
