;;; ende-dedup.el --- Literal references within one request -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only literal fields are targets.  Source identities nominate candidates;
;; actual string equality, not metadata, establishes a reusable range.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ende-content)

(defcustom ende-dedup-enabled nil
  "Replace repeated tool output with references in provider requests.
This experimental presentation requires the model to resolve references
to earlier literal fields.  It never skips tool calls or changes stored
observations.  Changing it mid-conversation can invalidate cached prefixes."
  :type 'boolean
  :group 'ende)

(defconst ende-dedup-minimum 512)
(defconst ende-dedup-copies 8)

(cl-defstruct ende-dedup-input kind envelope fields)

(defun ende-dedup--source (tool result)
  "Return matching hints for TOOL's RESULT, never evidence of equality."
  (pcase tool
    ((or "read_file" "read_buffer")
     (when-let* ((id (gethash (if (equal tool "read_file") "path" "buffer_id") result)))
       (list :key (list tool id) :version (gethash "source_version" result)
             :line (when (equal (gethash "char_offset" result 0) 0)
                     (gethash "start_line" result)))))
    ("web_fetch"
     (when-let* ((url (or (gethash "final_url" result) (gethash "ref" result))))
       (list :key (list tool url (gethash "view" result)))))))

(defun ende-dedup--fields (tool)
  (pcase tool
    ((or "read_file" "read_buffer" "web_fetch" "read_evidence") '("content"))
    ("read_history" '("text"))
    ((or "run_host_command" "run_sandbox_command") '("stdout" "stderr"))))

(defun ende-dedup-tool-input (text &optional expected)
  "Extract large decoded fields of a successful tool envelope in TEXT.
When EXPECTED is supplied, require that tool name from the calling turn."
  (when-let* ((object (ignore-error json-error (json-parse-string text)))
              ((hash-table-p object)) ((eq (gethash "ok" object) t))
              (result (gethash "result" object)) ((hash-table-p result))
              (tool (gethash "tool" object)) ((or (not expected) (equal tool expected)))
              (names (ende-dedup--fields tool))
              (fields (cl-loop for name in names for value = (gethash name result)
                               when (and (stringp value) (>= (length value) ende-dedup-minimum))
                               collect (list name value (ende-dedup--source tool result)))))
    (let ((path (gethash "path" result)) (case-fold-search nil))
      (make-ende-dedup-input
       :kind (if (and (equal tool "read_file") (stringp path)
                      (string-match-p "\\`\\.agents/skills/[^/]+/SKILL\\.md\\'" path)
                      (equal (gethash "start_line" result) 1) (equal (gethash "char_offset" result) 0)
                      (eq (gethash "truncated" result) :false))
                 "skill_file" tool)
       :envelope object :fields fields))))

(defun ende-dedup-render (input changes)
  "Replace just the fields in CHANGES without mutating tool INPUT."
  (let* ((object (copy-hash-table (ende-dedup-input-envelope input)))
         (result (copy-hash-table (gethash "result" object))))
    (dolist (change changes) (puthash (car change) (cdr change) result))
    (puthash "result" result object)
    (decode-coding-string (json-serialize object) 'utf-8-unix)))

(cl-defstruct (ende-dedup-index (:constructor ende-dedup-index-create))
  (exact (make-hash-table :test 'equal)) (ranges (make-hash-table :test 'equal)) range-limit)

(defun ende-dedup--range-key (source)
  (let ((key (plist-get source :key)) (version (plist-get source :version))
        (line (plist-get source :line)))
    (when (and key version (integerp line) (> line 0))
      (cons key version))))

(defun ende-dedup--lines (text)
  "Return a vector of line starts in TEXT."
  (let ((pos 0) (starts (list 0)))
    (while (setq pos (string-search "\n" text pos))
      (push (cl-incf pos) starts))
    (vconcat (nreverse starts))))

(defun ende-dedup-index-add (index text source id)
  "Index immutable literal TEXT from SOURCE as ID for this prefix only."
  (when (>= (length text) ende-dedup-minimum)
    (puthash text id (ende-dedup-index-exact index))
    (when-let* ((ranges (ende-dedup-index-ranges index))
                (range (ende-dedup--range-key source)))
      (let ((entries (gethash range ranges)) (limit (ende-dedup-index-range-limit index)))
        (puthash range (cons (list (plist-get source :line) (ende-dedup--lines text) (cons id text))
                             (if limit (take (1- limit) entries) entries)) ranges)))))

(defun ende-dedup-overlap (index text source)
  "Find verified spans of TEXT from SOURCE in INDEX, in source order."
  (when-let* ((ranges (ende-dedup-index-ranges index))
              (key (ende-dedup--range-key source)) (matches (gethash key ranges)))
    (let ((line (plist-get source :line)) (lines (ende-dedup--lines text)) spans)
      (pcase-dolist (`(,old-line ,old-lines (,id . ,old)) matches)
        (let ((to (max 0 (- old-line line))) (from (max 0 (- line old-line))))
          (when (and (< to (length lines)) (< from (length old-lines)))
            (let* ((start (aref lines to)) (offset (aref old-lines from))
                   (size (min (- (length text) start) (- (length old) offset))))
              (when (and (>= size ende-dedup-minimum)
                         (eq t (compare-strings text start (+ start size) old offset (+ offset size))))
                (push (list start size offset id) spans))))))
      (sort spans (lambda (a b)
                    (if (= (car a) (car b)) (> (cadr a) (cadr b))
                      (< (car a) (car b))))))))

(defun ende-dedup-recipe (text spans)
  "Turn ordered (START SIZE OFFSET ID) SPANS into (COPIED . RECIPE) for TEXT."
  (let ((pos 0) (count 0) (copied 0) parts)
    (while (and spans (< count ende-dedup-copies))
      (pcase-let* ((`(,start ,size ,offset ,id) (pop spans))
                   (skip (max 0 (- pos start)))
                   (take (- size skip)))
        (when (>= take ende-dedup-minimum)
          (when (< pos start) (push (substring text pos start) parts))
          (push (list :copy id :start (+ offset skip) :length take) parts)
          (setq pos (+ start size))
          (cl-incf count)
          (cl-incf copied take))))
    (when parts
      (when (< pos (length text)) (push (substring text pos) parts))
      (cons copied (nreverse parts)))))

(defun ende-dedup--replacement (index value source skill-key)
  "Refer to a prior literal in INDEX for VALUE, or leave it unchanged."
  (if-let* ((id (gethash (or skill-key value) (ende-dedup-index-exact index))))
      (list :same_as id)
    (when-let* (((not skill-key))
                (spans (ende-dedup-overlap index value source))
                (parts (cdr (ende-dedup-recipe value spans))))
      (list :join "Concatenate strings and copies in order; start is zero-based in decoded characters."
            :parts (vconcat parts)))))

(defun ende-dedup--project (index input text id occurrence)
  "Index literal fields of INPUT and return a smaller envelope or nil.
TEXT is the original output for call ID at its one-based OCCURRENCE."
  (let* ((fields (ende-dedup-input-fields input))
         ;; A complete skill may only reference the same complete path,
         ;; version and text.  Its catalog entry relies on that literal.
         (skill-key (and (equal (ende-dedup-input-kind input) "skill_file")
                         (cdar fields)))
         changes candidate)
    (pcase-dolist (`(,field ,value ,source) fields)
      (when-let* ((replacement (ende-dedup--replacement index value source skill-key)))
        (push (cons field replacement) changes)))
    (when changes
      (setq candidate (ende-dedup-render input changes))
      (unless (<= (* 2 (string-bytes candidate)) (string-bytes text))
        (setq candidate nil changes nil)))
    ;; Never index a reference, including a partially literal recipe.
    (pcase-dolist (`(,field ,value ,source) fields)
      (unless (assoc field changes)
        (let ((ref (list :tool_call_id id :occurrence occurrence :result_field field)))
          (if skill-key (puthash skill-key ref (ende-dedup-index-exact index))
            (ende-dedup-index-add index value source ref)))))
    candidate))

(defun ende-dedup-messages (messages)
  "Project repeated observations in MESSAGES for provider encoding only.
Build the index in prompt order so appending work never revises a prefix.
Start afresh after selection or compaction; no references survive a call."
  (let ((calls (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        index projected changed)
    (dolist (message messages)
      (let ((role (ende-content-role message)))
        (if (not (equal role "tool"))
            (progn
              (clrhash calls)
              (when (and (equal role "assistant") (not (stringp (car-safe message))))
                (dolist (call (plist-get message :tool-calls))
                  (let ((id (plist-get call :id)))
                    (puthash id (if (gethash id calls) :ambiguous (plist-get call :name)) calls)))))
          (when-let* ((id (plist-get message :tool-call-id)) ((stringp id))
                      (occurrence (cl-incf (gethash id seen 0)))
                      (tool (prog1 (gethash id calls) (remhash id calls)))
                      ((ende-dedup--fields tool))
                      (text (plist-get message :content)) ((stringp text))
                      ((>= (length text) ende-dedup-minimum))
                      ((<= (string-bytes text) (* 1024 1024)))
                      ((string-prefix-p "{\"ok\":true,\"tool\":\"" text))
                      (input (ende-dedup-tool-input text tool))
                      (state (or index (setq index (ende-dedup-index-create :range-limit ende-dedup-copies))))
                      (replacement (ende-dedup--project state input text id occurrence)))
            (setq changed t message (plist-put (copy-sequence message) :content replacement))))
        (push message projected)))
    (if changed (nreverse projected) messages)))

(provide 'ende-dedup)
;;; ende-dedup.el ends here
