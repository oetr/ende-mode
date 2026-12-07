;;; ende-chat-convert.el --- Verified conversion of expanded turns -*- lexical-binding: t; -*-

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
;; by the Free Software Foundation, version 3 of the License, or
;; (at your option) any later version.

;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Verify both the original Org presentation and the replayed protocol on
;; a private copy before replacing generated Work with an archive witness.

;;; Code:

(require 'ende-chat)

(defun ende-chat-convert--text (node)
  "Return NODE's exact Org subtree."
  (buffer-substring-no-properties (org-element-begin node) (org-element-end node)))

(defun ende-chat-convert--verify-work (document work)
  "Require complete stored references and replay of every tool in WORK."
  (let ((calls (make-hash-table :test #'equal)) call-ids result-ids)
    (dolist (node (ende-chat--children document work))
      (ende-chat--reasoning-reference document node)
      (cond
       ((ende-chat--host-reference-p document node) (ende-chat--protocol-host-message document node))
       ((ende-chat--opaque-reference-p document node) (ende-chat--protocol-opaque-message document node))
       ((ende-chat--tool-reference-p document node)
        (let* ((id (ende-chat--property document node :tool-execution-id))
               (name (ende-chat--property document node :tool-name)))
          (if (ende-chat--tool-call-protocol-p document node)
              (let ((execution (ende-tool-store-load-execution id)))
                (unless (and (not (gethash id calls)) (plist-get execution :request-present-p)
                             (plist-get execution :result-present-p) (equal (plist-get execution :name) name))
                  (error "Missing, duplicate or mismatched tool execution: %s" id))
                (puthash id execution calls)
                (push (plist-get execution :provider-call-id) call-ids))
            (let ((execution (gethash id calls)))
              (unless (and (listp execution) (equal (plist-get execution :name) name))
                (error "Unpaired tool result: %s" id))
              (puthash id 'complete calls)
              (push (plist-get execution :provider-call-id) result-ids)))))))
    (let ((messages (ende-chat--protocol-work-messages document work)))
      (unless (and (cl-loop for state being the hash-values of calls always (eq state 'complete))
                   (equal (nreverse call-ids)
                          (cl-loop for msg in messages append
                                   (mapcar (lambda (c) (plist-get c :id)) (plist-get msg :tool-calls))))
                   (equal (nreverse result-ids)
                          (cl-loop for msg in messages when (equal (ende-content-role msg) "tool")
                                   collect (plist-get msg :tool-call-id))))
        (error "Cannot verify every tool call/result in Agent: Work")))))

(defun ende-chat-convert--plan (document request)
  "Prepare lossless per-section events and bounded edits for REQUEST."
  (let* ((works (ende-chat--request-work-sections document request))
         (reply (car (ende-chat--request-final-replies document request)))
         (question (ende-chat--property document reply :reply-to))
         (level (org-element-property :level reply))
         (reasoning (ende-chat--linked-reasoning document request))
         (siblings (ende-chat--children document (ende-chat--parent document reply)))
         (task (ende-chat--answer-task document reply))
         (sections (cl-remove-if-not (lambda (node) (equal request (ende-chat--answer-id document node))) siblings))
         (index 0) rows remove cap)
    (unless (and works task (eq (car (last sections)) reply) (not (ende-chat--property document reply :state))
                 (not (ende-chat--property document reply :archive)) (not (ende-chat--property document reply :archive-capabilities)))
      (user-error "Select a completed expanded turn with one final reply and its task"))
    (ende-chat--validate-generated-work-section document (car works))
    (unless (and (or (not reasoning)
                     (and (eq (cadr (memq reasoning sections)) reply)
                          (equal (ende-chat--property document reasoning :role) "assistant")
                          (equal (ende-chat--property document reasoning :visibility) "reasoning")
                          (equal (ende-chat--property document reasoning :reply-to) question)))
                 (cl-loop for node in (memq (car sections) siblings) until (eq node reply)
                          always (or (memq node sections)
                                     (and (eq node task) (ende-chat--initial-fence-p document (car sections) task)))))
      (error "Cannot move interleaved or ambiguous request sections into an archive"))
    (cl-labels ((event (kind &rest fields)
                  (push (list kind (json-serialize (append (list :index (cl-incf index) :level level) fields)
                                                   :null-object nil)) rows)))
      (dolist (node sections)
        (cond
         ((memq node works)
          (let ((id (ende-chat--property document node :id)) (children (ende-chat--children document node)))
            (when (and id (not (string-prefix-p (concat request "-work-") id)))
              (error "Cannot verify retained references to nonstandard Work ID: %s" id))
            (ende-chat-convert--verify-work document node)
            (event "section" :section (buffer-substring-no-properties
                                       (org-element-begin node) (if children (org-element-begin (car children)) (org-element-end node))))
            (dolist (child children)
              (when (ende-chat--host-reference-p document child "capabilities")
                (when cap (error "Ambiguous capability archive"))
                (setq cap (ende-chat--property document child :protocol-item-id)))
              (event "section" :section (ende-chat-convert--text child)))))
         ((eq node reply)
          (ende-chat--reasoning-reference document reply)
          (event "section" :reply (ende-chat-convert--text reply)))
         ((eq node reasoning) (event "section" :reasoning (ende-chat-convert--text reasoning)))
         ((ende-chat--context-fence-p document node)
          (event "context-fence" :fence (ende-chat--property document node :id)
                 :beforeTask (and (ende-chat--initial-fence-p document node task) t) :fenceText (ende-chat-convert--text node)))
         (t (error "Unrecognized generated request section")))
        (when (or (memq node works) (eq node reasoning))
          (push (cons (org-element-begin node) (org-element-end node)) remove))))
    (list :request request :question question :cap cap :rows (nreverse rows) :remove remove
          :reply (org-element-begin reply) :original (mapconcat #'ende-chat-convert--text sections ""))))

(defun ende-chat-convert--apply (plan count)
  "Apply PLAN's verified edits to the unchanged text, using witness COUNT."
  (goto-char (plist-get plan :reply))
  (org-entry-put nil ende-chat-archive-property (number-to-string count))
  (when-let* ((cap (plist-get plan :cap))) (org-entry-put nil ende-chat-archive-capabilities-property cap))
  (dolist (range (plist-get plan :remove)) (delete-region (car range) (cdr range))))

(defun ende-chat-convert--messages (document request)
  "Read REQUEST through its reply, checking both reasoning visibility policies."
  (let* ((reply (car (ende-chat--request-final-replies document request)))
         (task (ende-chat--answer-task document reply))
         (ende-chat--defer-attachments 0) (ende-chat-context-policy 'root-prefix))
    (mapcar (lambda (include)
              (let ((ende-chat-include-reasoning include))
                (ende-injection-render
                 (ende-chat--injection-plan document (lambda () (ende-chat--request-context document task reply t)))
                 (lambda (slot) (list :type :injection :file (plist-get slot :file)))))) '(nil t))))

;;;###autoload
(defun ende-chat-convert-turn-at-point ()
  "Archive one completed legacy turn at point in a reply-only document.
Validate the stored payloads, round-trip the exact Org sections, and compare
protocol replay on a private copy.  Only then remove generated Work and
linked reasoning.  Leave the visible final reply and any fences editable.
Refuse interleaved, ambiguous or incomplete turns without changing them."
  (interactive)
  (barf-if-buffer-read-only)
  (org-with-wide-buffer
   (unless (ende-chat--reply-only-p) (user-error "Set #+ENDE_CHAT_STORAGE: reply-only before converting Work"))
   (let ((source (current-buffer)) (text (buffer-substring-no-properties (point-min) (point-max)))
         (position (point)) (tick (buffer-chars-modified-tick)) (store (ende-tool-store--filename))
         (file (buffer-file-name (buffer-base-buffer))) (directory default-directory) plan count)
     (with-temp-buffer
       (ende-chat--projection-org-mode source)
       (setq-local ende-tool-store--local-file store)
       (insert text) (goto-char position)
       (let* ((buffer-file-name file) (default-directory directory) (create-lockfiles nil)
              (ende-chat--strict-archive t) (ende-chat-replay-opaque-reasoning t) (ende-chat-include-reasoning t)
              (doc (ende-chat--build-document)) (owner (ende-chat--generated-section-owner doc (ende-chat--headline-at-point doc)))
              (request (ende-chat--answer-id doc owner)) expected)
         (unless request (user-error "Point is not in an expanded turn"))
         (ende-tool-store-call-with-replay
          (lambda () (setq plan (ende-chat-convert--plan doc request) expected (ende-chat-convert--messages doc request))))
         (setq count
               (ende-tool-store-append-events
                request (plist-get plan :question) 0 (plist-get plan :rows) store
                (lambda (end)
                  (unless (equal (plist-get plan :original)
                                 (mapconcat #'ende-chat--archive-original
                                            (ende-chat--archive-groups request (plist-get plan :question) end) ""))
                    (error "Archive does not reproduce the original Org turn"))
                  (ende-chat-convert--apply plan end)
                  (unless (ende-chat--context-equal-p expected (ende-chat-convert--messages (ende-chat--build-document) request))
                    (error "Archive does not reproduce the original request context")))))))
     (unless (and (= tick (buffer-chars-modified-tick)) (equal store (ende-tool-store--filename)))
       (error "Roadmap or tool store changed during verification; no Work removed"))
     (atomic-change-group (ende-chat-convert--apply plan count))
     (message "Archived %d verified events for %s" count (plist-get plan :request)))))

(provide 'ende-chat-convert)
;;; ende-chat-convert.el ends here
