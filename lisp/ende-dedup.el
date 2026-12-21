;;; ende-dedup.el --- Literal references within one request -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only literal fields are targets.  Source identities nominate candidates;
;; actual string equality, not metadata, establishes a reusable range.

;;; Code:

(require 'cl-lib)

(defconst ende-dedup-minimum 512)
(defconst ende-dedup-copies 8)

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
