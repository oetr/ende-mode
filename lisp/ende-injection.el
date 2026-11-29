;;; ende-injection.el --- Explicit Org file requests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Keep file requests as source-positioned slots until a selected chat has
;; been reviewed.  Neither Org links nor the contents of a slot produce slots.

;;; Code:

(require 'cl-lib)
(require 'org-element)
(require 'subr-x)
(require 'ende-org)
(require 'ende-content)

(defvar ende-injection--collecting nil
  "Non-nil while building a private message plan with file request slots.")

(defun ende-injection-keywords (tree)
  "Index authored injection keyword lines in Org TREE by owning headline.
The nil key denotes the preamble.  Do not interpret paths until selection."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (unit (org-element-contents tree))
      (let ((keywords
             (org-element-map unit 'keyword
               (lambda (node)
                 (and (equal (org-element-property :key node) "ENDE_INJECT_FILES")
                      (not (cl-some (lambda (parent) (org-element-property :results parent))
                                    (org-element-lineage node nil t)))
                      node)) nil nil '(drawer property-drawer))))
        (when keywords
          ;; Org can expose keywords inside unfinished blocks, even across a
          ;; heading.  Scan just this parsed root (or preamble), not other chats.
          (save-restriction
            (narrow-to-region (org-element-begin unit) (org-element-end (car (last keywords))))
            (let ((ranges (plist-get (ende-org--scan-blocks) :ranges)))
              (dolist (node keywords)
                (let ((begin (org-element-post-affiliated node)))
                  (while (and ranges (<= (cdar ranges) begin)) (pop ranges))
                  (unless (and ranges (<= (caar ranges) begin))
                    (push (list begin (save-excursion (goto-char begin) (forward-line) (point))
                                (org-element-property :value node))
                          (gethash (org-element-lineage node '(headline)) table))))))))))
    (maphash (lambda (owner lines) (puthash owner (nreverse lines) table)) table)
    table))

(defun ende-injection--slots (line owner)
  "Parse the literal filenames on LINE into ordered request slots for OWNER."
  (let ((value (string-trim (nth 2 line))) (offset 0) slots)
    (while (< offset (length value))
      (unless (and (string-match (rx (or (seq ?\" (group (+ (not (any ?\" cntrl)))) ?\")
                                         (group (+ (not (any ?\" space cntrl)))))
                                     (or (+ blank) string-end)) value offset)
                   (= (match-beginning 0) offset))
        (error "Malformed ENDE_INJECT_FILES at position %d: %s" (car line) value))
      (push (list :type :injection :file (or (match-string 1 value) (match-string 2 value))
                  :owner owner :position (car line)) slots)
      (setq offset (match-end 0)))
    (or (nreverse slots) (error "Empty ENDE_INJECT_FILES at position %d" (car line)))))

(defun ende-injection-content (text defer-threshold)
  "Split marked TEXT into ordinary content and unexpanded file slots.
DEFER-THRESHOLD has the same meaning as in `ende-artifact-content'."
  (let ((start 0) contents)
    (while (< start (length text))
      (let ((end (next-single-property-change start 'ende-injection text (length text))))
        (push (or (get-text-property start 'ende-injection text)
                  (ende-artifact-content (substring text start end) defer-threshold)) contents)
        (setq start end)))
    (ende-content-concat (nreverse contents))))

(defun ende-injection-requests (messages)
  "Return ordered file request slots from the selected user MESSAGES."
  (cl-loop for message in messages for body = (ende-content-body message)
           when (and (ende-content-user-task-p message) (listp body))
           append (cl-loop for part in body when (eq (plist-get part :type) :injection) collect part)))

(defun ende-injection-render (messages resolve)
  "Replace slots in planned MESSAGES using RESOLVE, without rescanning.
RESOLVE receives one slot and returns one permitted part, or nil to omit it."
  (mapcar
   (lambda (message)
     (let ((body (ende-content-body message)))
       (if (or (not (ende-content-user-task-p message)) (stringp body)
               (not (cl-find :injection body :key (lambda (part) (plist-get part :type)))))
           message
         (let* ((parts (cl-loop for part in body
                                for resolved = (if (eq (plist-get part :type) :injection)
                                                   (funcall resolve part) part)
                                when resolved collect (if (eq (plist-get resolved :type) :text)
                                                          (plist-get resolved :text) (list resolved))))
                (content (ende-content-concat parts)))
           (if (stringp content) (cons "user" content) (list :role "user" :content content))))))
   messages))

(provide 'ende-injection)
;;; ende-injection.el ends here
