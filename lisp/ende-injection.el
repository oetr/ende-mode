;;; ende-injection.el --- Explicit Org file requests -*- lexical-binding: t; -*-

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
  (let ((table (make-hash-table :test #'eq))
        (keywords (org-element-map tree 'keyword
                    (lambda (node)
                      (and (equal (org-element-property :key node) "ENDE_INJECT_FILES")
                           (not (cl-some (lambda (parent) (org-element-property :results parent))
                                         (org-element-lineage node nil t)))
                           node)) nil nil '(drawer property-drawer dynamic-block))))
    ;; A parsed root can start at a heading-looking line *inside* a block.
    ;; Keep delimiter state from the actual document start, not that root.
    (when keywords
      (org-with-wide-buffer
       (narrow-to-region (point-min) (org-element-end (car (last keywords))))
       (let* ((scan (ende-org--scan-blocks nil t))
              (ranges (plist-get scan :ranges))
              (preamble-end (plist-get scan :preamble-end)))
         (dolist (node keywords)
           (let ((begin (org-element-post-affiliated node)))
             (while (and ranges (<= (cdar ranges) begin)) (pop ranges))
             (unless (and ranges (<= (caar ranges) begin))
               (goto-char begin)
               (forward-line)
               (push (list begin (point) (org-element-property :value node))
                     (gethash (and (>= begin preamble-end) (org-element-lineage node '(headline))) table))))))))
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

;;;; Live scopes and file choices

(defvar-local ende-injection--choices nil
  "Weak table of file choices keyed by this document or a live heading anchor.")

(add-hook 'clone-indirect-buffer-hook (lambda () (kill-local-variable 'ende-injection--choices)))

(defun ende-injection--heading-anchor (&optional create)
  "Find the scope on the heading at point, or CREATE its live anchor.
Anchor the stars and separator together: Org replaces the stars when changing
levels and may replace the separator when titling a blank heading."
  (save-excursion
    (beginning-of-line)
    (when (looking-at org-outline-regexp-bol)
      (or (cl-find-if (lambda (o) (and (= (point) (overlay-start o))
                                       (overlay-get o 'ende-injection-scope))) (overlays-at (point)))
          (when create
            (let ((anchor (make-overlay (point) (match-end 0) nil t nil)))
              (overlay-put anchor 'ende-injection-scope t)
              (overlay-put anchor 'evaporate t)
              anchor))))))

(defun ende-injection-scope (heading)
  "Capture HEADING's identity, or the current document when HEADING is nil."
  (if (not heading) (current-buffer)
    (save-excursion
      (goto-char heading)
      (or (ende-injection--heading-anchor t) (error "File request scope is not an Org heading")))))

(defun ende-injection-source (scope)
  "Return the live Org buffer owning SCOPE, or signal if the scope is gone."
  (let ((source (if (bufferp scope) scope (overlay-buffer scope))))
    (unless (and (buffer-live-p source)
                 (with-current-buffer source
                   (and (derived-mode-p 'org-mode)
                        (or (bufferp scope)
                            (org-with-wide-buffer
                             (goto-char (overlay-start scope))
                             (eq scope (ende-injection--heading-anchor)))))))
      (user-error "The file injection scope no longer exists; review again"))
    source))

(defun ende-injection--scope-label (scope)
  "Describe SCOPE by its source and, for a subtree, its outline path."
  (with-current-buffer (ende-injection-source scope)
    (let ((name (if buffer-file-name (file-name-nondirectory buffer-file-name) (buffer-name))))
      (if (bufferp scope) (concat name " (document)")
        (org-with-wide-buffer
         (goto-char (overlay-start scope))
         (concat (mapconcat (lambda (part) (if (string-empty-p part) "(untitled)" part))
                            (cons name (org-get-outline-path t)) " › ") " (subtree)"))))))

(defun ende-injection--target (file)
  "Identify local FILE without opening it, including not-yet-existing files.
Return nil when it cannot identify a local target in this Org buffer."
  (condition-case nil
      (let* ((absolute (ende-artifact--absolute-path file))
             (target (let (file-name-handler-alist) (file-truename absolute))))
        (unless (file-remote-p target) target))
    (error nil)))

(defun ende-injection-choice (scope file target)
  "Resolve FILE's choice for TARGET, walking from asking SCOPE to document.
A changed target requires fresh consent, even when a parent allowed the file."
  (with-current-buffer (ende-injection-source scope)
    (let ((decision
           (when ende-injection--choices
             (or (when (overlayp scope)
                   (org-with-wide-buffer
                    (goto-char (overlay-start scope))
                    (cl-loop for anchor = (ende-injection--heading-anchor)
                             thereis (assoc file (gethash anchor ende-injection--choices))
                             while (org-up-heading-safe))))
                 (assoc file (gethash (current-buffer) ende-injection--choices))))))
      (if (and decision (equal target (nth 1 decision))) (nth 2 decision) 'ask))))

(defun ende-injection-set (scope file target choice)
  "Remember an explicit CHOICE for FILE and TARGET only in captured SCOPE."
  (unless (memq choice '(include skip ask)) (error "Invalid file injection choice: %S" choice))
  (with-current-buffer (ende-injection-source scope)
    (unless ende-injection--choices
      (setq ende-injection--choices (make-hash-table :test #'eq :weakness 'key)))
    (setf (alist-get file (gethash scope ende-injection--choices) nil nil #'equal)
          (list target choice))))

(cl-defstruct ende-injection-row file target choice edit)

(defun ende-injection-rows (scope requests)
  "Resolve one row per distinct requested spelling in REQUESTS from SCOPE."
  (with-current-buffer (ende-injection-source scope)
    (cl-loop for file in (delete-dups (mapcar (lambda (slot) (plist-get slot :file)) requests))
             for target = (ende-injection--target file)
             collect (make-ende-injection-row :file file :target target
                                              :choice (ende-injection-choice scope file target)))))

(defun ende-injection-permitted (scope admitted)
  "Return the ADMITTED rows still included for their original targets in SCOPE."
  (when admitted
    (with-current-buffer (ende-injection-source scope)
      (cl-loop for row in admitted for file = (ende-injection-row-file row)
               for target = (ende-injection-row-target row)
               when (and target (equal target (ende-injection--target file))
                         (eq 'include (ende-injection-choice scope file target)))
               collect row))))

(defun ende-injection--render-files (messages rows part)
  "Splice PART's value for each included row in MESSAGES, once per target."
  (let ((seen (make-hash-table :test #'equal)))
    (ende-injection-render
     messages
     (lambda (slot)
       (let* ((file (plist-get slot :file))
              (row (cl-find file rows :key #'ende-injection-row-file :test #'equal))
              (target (and row (ende-injection-row-target row))))
         (when (and row (eq (ende-injection-row-choice row) 'include))
           (unless (and target (equal target (ende-injection--target file)))
             (error "File injection has no matching reviewed local target: %s" file))
           (unless (gethash target seen)
             (puthash target t seen)
             (funcall part row))))))))

(defun ende-injection-materialize (messages rows defer-threshold)
  "Splice permitted ROWS into MESSAGES once per resolved target.
Only Include reaches the attachment loader, with its usual DEFER-THRESHOLD."
  (ende-injection--render-files
   messages rows (lambda (row)
                   (let ((target (ende-injection-row-target row)))
                     (ende-artifact-file-part target defer-threshold target)))))

(defun ende-injection-selected-input (plan rows)
  "Identify the actual file-bearing user turns in PLAN admitted by ROWS.
Use the same splices as materialization, but retain file identities and
placement in the outgoing task, never attachment bytes or Org positions."
  (when rows
    (let ((tasks (ende-injection--render-files
                  (cl-remove-if-not #'ende-content-user-task-p plan) rows
                  (lambda (row)
                    (let ((target (ende-injection-row-target row)))
                      (list :type :admitted :file (ende-injection-row-file row)
                            :target target :signature (ende-artifact--file-signature target)))))))
      (cl-loop for task in tasks for index from 0 for body = (ende-content-body task)
               when (and (listp body) (cl-find :admitted body :key (lambda (p) (plist-get p :type))))
               collect (cons index body)))))

(defun ende-injection-input-check (plan rows reselect)
  "Return a check that RESELECT still matches the file input from PLAN and ROWS.
Return nil if no files were admitted.  A deferred request must not send a file
whose selection or contents have changed."
  (when-let* ((expected (ende-injection-selected-input plan rows)))
    (lambda ()
      (unless (equal expected (funcall reselect))
        (user-error "File injection context changed after preparation; review again")))))

;;;; Transactional manager

(defun ende-injection-apply-rows (scope reviewed current)
  "Apply staged edits from REVIEWED to SCOPE only if CURRENT still agrees.
Return CURRENT with applied choices.  Untouched choices stay inherited."
  (let ((staged (mapcar (lambda (row) (cl-find (ende-injection-row-file row) reviewed
                                              :key #'ende-injection-row-file :test #'equal)) current)))
    (unless (and (= (length reviewed) (length current))
                 (cl-every (lambda (old new)
                             (and old (equal (ende-injection-row-target old) (ende-injection-row-target new))
                                  (eq (ende-injection-row-choice old) (ende-injection-row-choice new))))
                           staged current))
      (user-error "File requests, targets or choices changed; review again"))
    (cl-mapc (lambda (old row)
               (when-let* ((edit (ende-injection-row-edit old)))
                 (ende-injection-set scope (ende-injection-row-file row) (ende-injection-row-target row) edit)
                 (setf (ende-injection-row-choice row) edit))) staged current))
  current)

(defvar-local ende-injection--label nil)
(defvar-local ende-injection--rows nil)
(defvar-local ende-injection--apply nil)
(defvar-local ende-injection--action nil)
(defvar-local ende-injection--cancel nil)

(defconst ende-injection--columns "%-13s %-10s %-9s %s\n")

(defun ende-injection--row ()
  (get-text-property (line-beginning-position) 'ende-injection-row))

(defun ende-injection--display (&optional selected)
  "Draw the manager, leaving point on SELECTED's row."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert "Scope: " ende-injection--label "\n\n")
    (insert (format ende-injection--columns "Include (i)" "Skip (s)" "Ask (a)" "File"))
    (dolist (row ende-injection--rows)
      (let* ((choice (or (ende-injection-row-edit row) (ende-injection-row-choice row)))
             (file (ende-injection-row-file row)) (target (ende-injection-row-target row))
             (label (if (equal file target) file (format "%s → %s" file (or target "(not a local target)")))))
        (insert (propertize (apply #'format ende-injection--columns
                                   (append (mapcar (lambda (c) (if (eq choice c) "[X]" "[ ]"))
                                                   '(include skip ask)) (list label)))
                            'ende-injection-row row))))
    (unless ende-injection--rows (insert "No requested files in this context.\n"))
    (insert "\np/n: previous/next   RET: " ende-injection--action
            "   q/C-g: cancel\n")
    (goto-char (or (text-property-any (point-min) (point-max) 'ende-injection-row
                                      (or selected (car ende-injection--rows))) (point-min)))))

(defun ende-injection--move (step)
  (when-let* ((index (cl-position (ende-injection--row) ende-injection--rows))
              (row (nth (max 0 (min (1- (length ende-injection--rows)) (+ index step))) ende-injection--rows)))
    (goto-char (text-property-any (point-min) (point-max) 'ende-injection-row row))))

(defun ende-injection--edit (choice)
  (let ((row (or (ende-injection--row) (user-error "No requested file on this line"))))
    (setf (ende-injection-row-edit row) choice)
    (ende-injection--display row)))

(defun ende-injection--cancelled ()
  (when ende-injection--cancel (funcall ende-injection--cancel)))

(defun ende-injection-close ()
  "Close this manager without applying staged file choices."
  (interactive)
  (if-let* ((window (get-buffer-window (current-buffer)))) (quit-window 'kill window)
    (kill-buffer (current-buffer))))

(defun ende-injection-apply ()
  "Apply staged choices; resume only the send that opened this manager."
  (interactive)
  (let ((apply-choices ende-injection--apply) (rows ende-injection--rows))
    (setq ende-injection--cancel nil)
    (ende-injection-close)
    (funcall apply-choices rows)))

(defvar-keymap ende-injection-mode-map
  "p" (lambda () (interactive) (ende-injection--move -1))
  "n" (lambda () (interactive) (ende-injection--move 1))
  "i" (lambda () (interactive) (ende-injection--edit 'include))
  "s" (lambda () (interactive) (ende-injection--edit 'skip))
  "a" (lambda () (interactive) (ende-injection--edit 'ask))
  "RET" #'ende-injection-apply
  "q" #'ende-injection-close
  "C-g" #'ende-injection-close)

(define-derived-mode ende-injection-mode special-mode "Ende file injections"
  "Review requested files.  Set Include, Skip or Ask, then apply or cancel."
  (setq truncate-lines t)
  (add-hook 'kill-buffer-hook #'ende-injection--cancelled nil t))

(defun ende-injection-manage (scope rows apply-choices &optional send cancel)
  "Open a manager for ROWS in fixed SCOPE and return its buffer.
On RET, APPLY-CHOICES receives the staged rows to revalidate and apply.
SEND labels a pending send; CANCEL runs if the review is dismissed instead."
  (let ((label (ende-injection--scope-label scope))
        (buffer (generate-new-buffer "*Ende file injections*")))
    (with-current-buffer buffer
      (ende-injection-mode)
      (setq ende-injection--label label ende-injection--rows rows ende-injection--apply apply-choices
            ende-injection--action (if send "Send included files" "Apply choices") ende-injection--cancel cancel)
      (ende-injection--display))
    (pop-to-buffer buffer)
    buffer))

(provide 'ende-injection)
;;; ende-injection.el ends here
