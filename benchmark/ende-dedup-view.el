;;; ende-dedup-view.el --- Candidate prompt text for offline replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Simulate presentation only, not avoided calls.  M labels refer to literal
;; fields of earlier messages in this prompt, not to the evidence store.

;;; Code:

(require 'ende-dedup-match)
(require 'ende-recorder)
(require 'ende-content)

(defconst ende-dedup-view-variants '(baseline skills exact combined overlap delta general))

(defconst ende-dedup-view-instruction
  (concat "[M#] labels a result. same_as names an identical earlier field. "
          "Join parts in order: strings are literal; copy takes length characters "
          "from the named decoded field at zero-based start. Metadata is current."))

(cl-defstruct (ende-dedup-view (:constructor ende-dedup-view--make))
  variant matcher (literals (make-hash-table :test 'equal))
  (skills (make-hash-table :test 'equal)))

(defun ende-dedup-view-create (variant)
  "Start one independent VARIANT of an ordered prompt."
  (ende-dedup-view--make
   :variant variant
   :matcher (pcase variant
              ((or 'baseline 'skills) nil)
              ('combined (ende-dedup-match-create 'exact))
              (_ (ende-dedup-match-create variant)))))

(defun ende-dedup-view-input (role text payload-hash)
  "Classify recorded ROLE and TEXT without reading Lisp from the archive.
Require the recorder's exact host snapshot identity PAYLOAD-HASH for skills;
user-authored text can contain an identical catalog heading."
  (when (>= (length text) ende-dedup-minimum)
    (pcase role
      ("tool" (ende-dedup-tool-input text))
      ("user"
       (when (and (string-prefix-p "[Ende project skills for this request only]" text)
                  (equal payload-hash (secure-hash 'sha256 (ende-recorder--snapshot (ende-content-skills text)))))
         (make-ende-dedup-input :kind "skill_catalog" :fields (list (list "skills" text nil))))))))

(defun ende-dedup-view--check (view text parts)
  "Require PARTS to reproduce TEXT using only VIEW's earlier literals."
  (let ((at 0))
    (dolist (part parts)
      (let* ((literal (stringp part))
             (old (if literal part (gethash (plist-get part :copy) (ende-dedup-view-literals view))))
             (start (if literal 0 (plist-get part :start)))
             (n (if literal (length part) (plist-get part :length))))
        (unless (and old (natnump start) (natnump n) (<= (+ start n) (length old))
                     (<= (+ at n) (length text))
                     (eq t (compare-strings text at (+ at n) old start (+ start n))))
          (error "Invalid reference in benchmark projection"))
        (cl-incf at n)))
    (unless (= at (length text)) (error "Incomplete benchmark projection"))))

(defun ende-dedup-view--replacement (view text source skill-key)
  "Propose a checked replacement for TEXT in VIEW, using SOURCE or SKILL-KEY."
  (if skill-key
      (when-let* ((id (gethash skill-key (ende-dedup-view-skills view))))
        (list :same_as id))
    (when-let* ((parts (ende-dedup-match-find (ende-dedup-view-matcher view) text source)))
      (ende-dedup-view--check view text parts)
      (let ((id (and (null (cdr parts)) (plist-get (car parts) :copy))))
        (if (and id (equal text (gethash id (ende-dedup-view-literals view))))
            (list :same_as id)
          (list :parts (vconcat parts)))))))

(defun ende-dedup-view--render (input changes)
  "Replace just the fields in CHANGES without mutating INPUT."
  (if (ende-dedup-input-envelope input)
      (ende-dedup-render input changes)
    (format "Same project skills as %s. Apply for this request only."
            (plist-get (cdar changes) :same_as))))

(defun ende-dedup-view-project (view input text ordinal)
  "Observe INPUT once in VIEW; return (PRESENTATION . COPIES) or nil if untouched.
TEXT is the original message at zero-based ORDINAL.  Charge labels even
when never used.  A mixed field is not a target for subsequent matches."
  (let* ((variant (ende-dedup-view-variant view)) (kind (ende-dedup-input-kind input))
         (catalog (equal kind "skill_catalog")) (skills-only (eq variant 'skills)))
    (unless (or (eq variant 'baseline) (and catalog (eq variant 'exact))
                (and skills-only (not (or catalog (equal kind "skill_file")))))
      (let* ((label (format "M%d" (1+ ordinal))) (prefix (concat "[" label "] "))
             (result (ende-dedup-input-envelope input))
             (skill-key (when (or catalog skills-only)
                          (cons (if catalog 'catalog (gethash "path" (gethash "result" result)))
                                (cadar (ende-dedup-input-fields input)))))
             (copies 0) changes candidate)
        (pcase-dolist (`(,field ,value ,source) (ende-dedup-input-fields input))
          (when-let* ((replacement (ende-dedup-view--replacement view value source skill-key)))
            (cl-incf copies (if (plist-get replacement :same_as) 1
                              (cl-count-if #'consp (plist-get replacement :parts))))
            (push (cons field replacement) changes)))
        (when (and changes (<= copies ende-dedup-copies))
          (setq candidate (concat prefix (ende-dedup-view--render input changes))))
        (unless (and candidate (<= (* 2 (string-bytes candidate)) (string-bytes text)))
          (setq changes nil copies 0 candidate (concat prefix text)))
        (pcase-dolist (`(,field ,value ,source) (ende-dedup-input-fields input))
          (unless (assoc field changes)
            (let ((id (concat label "." field)))
              (if skill-key (puthash skill-key id (ende-dedup-view-skills view))
                (puthash id value (ende-dedup-view-literals view))
                (ende-dedup-match-add (ende-dedup-view-matcher view) value source id)))))
        (cons candidate copies)))))

(provide 'ende-dedup-view)
;;; ende-dedup-view.el ends here
