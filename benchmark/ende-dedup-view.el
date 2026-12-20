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

(cl-defstruct (ende-dedup-input (:constructor ende-dedup-view--input))
  kind envelope fields)

(defun ende-dedup-view--source (tool result)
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

(defun ende-dedup-view--tool (text)
  "Extract large decoded fields of known successful tool envelopes in TEXT."
  (when-let* ((object (ignore-error json-error (json-parse-string text)))
              ((hash-table-p object)) ((eq (gethash "ok" object) t))
              (result (gethash "result" object)) ((hash-table-p result))
              (tool (gethash "tool" object))
              (names (pcase tool
                       ((or "read_file" "read_buffer" "web_fetch") '("content"))
                       ((or "run_host_command" "run_sandbox_command") '("stdout" "stderr"))))
              (fields (cl-loop for name in names for value = (gethash name result)
                               when (and (stringp value) (>= (length value) ende-dedup-match--minimum))
                               collect (list name value (ende-dedup-view--source tool result)))))
    (let ((path (gethash "path" result)) (case-fold-search nil))
      (ende-dedup-view--input
       :kind (if (and (equal tool "read_file") (stringp path)
                      (string-match-p "\\`\\.agents/skills/[^/]+/SKILL\\.md\\'" path)
                      (equal (gethash "start_line" result) 1) (equal (gethash "char_offset" result) 0)
                      (eq (gethash "truncated" result) :false))
                 "skill_file" tool)
       :envelope object :fields fields))))

(defun ende-dedup-view-input (role text payload-hash)
  "Classify recorded ROLE and TEXT without reading Lisp from the archive.
Require the recorder's exact host snapshot identity PAYLOAD-HASH for skills;
user-authored text can contain an identical catalog heading."
  (when (>= (length text) ende-dedup-match--minimum)
    (pcase role
      ("tool" (ende-dedup-view--tool text))
      ("user"
       (when (and (string-prefix-p "[Ende project skills for this request only]" text)
                  (equal payload-hash (secure-hash 'sha256 (ende-recorder--snapshot (ende-content-skills text)))))
         (ende-dedup-view--input :kind "skill_catalog" :fields (list (list "skills" text nil))))))))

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
  (if-let* ((original (ende-dedup-input-envelope input)))
      (let* ((object (copy-hash-table original)) (result (copy-hash-table (gethash "result" object))))
        (dolist (change changes) (puthash (car change) (cdr change) result))
        (puthash "result" result object)
        (decode-coding-string (json-serialize object) 'utf-8-unix))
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
        (when (and changes (<= copies ende-dedup-match--copies))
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
