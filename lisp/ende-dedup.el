;;; ende-dedup.el --- Literal references within one request -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only literal fields are targets.  Source identities nominate candidates;
;; actual string equality, not metadata, establishes a reusable range.

;;; Code:

(require 'cl-lib)
(require 'json)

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

(defun ende-dedup-tool-input (text &optional expected)
  "Extract large decoded fields of a successful tool envelope in TEXT.
When EXPECTED is supplied, require that tool name from the calling turn."
  (when-let* ((object (ignore-error json-error (json-parse-string text)))
              ((hash-table-p object)) ((eq (gethash "ok" object) t))
              (result (gethash "result" object)) ((hash-table-p result))
              (tool (gethash "tool" object)) ((or (not expected) (equal tool expected)))
              (names (pcase tool
                       ((or "read_file" "read_buffer" "web_fetch" "read_evidence") '("content"))
                       ("read_history" '("text"))
                       ((or "run_host_command" "run_sandbox_command") '("stdout" "stderr"))))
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

(provide 'ende-dedup)
;;; ende-dedup.el ends here
