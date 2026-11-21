;;; ende-factory-snapshot.el --- Self-contained Org ticket capture -*- lexical-binding: t; -*-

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

;; Normal chat context decides what history is applicable.  Additionally
;; retain actual references in the exact subtree (including hidden children).
;; Never sweep the source tool store or the conversation's artifact directory.

;;; Code:

(require 'ende-chat)

(defun ende-factory-snapshot--record (doc node)
  "Read records referenced by NODE in DOC into the current capture scope."
  (let ((parent (ende-chat--parent doc node)))
    (cond
     ((ende-chat--tool-reference-p doc node)
      (unless (ende-chat--work-section-p doc parent)
        (user-error "Tool reference outside generated Agent: Work"))
      (ende-chat--validate-tool-reference doc parent node)
      (let* ((id (ende-chat--property doc node :tool-execution-id))
             (kind (if (ende-chat--tool-call-protocol-p doc node) 'request 'result)))
        (ende-tool-store--decode-payload (ende-tool-store-get id kind) id kind)))
     ((ende-chat--host-reference-p doc node) (ende-chat--protocol-host-message doc node))
     ((ende-chat--opaque-reference-p doc node)
      (ende-chat--validate-opaque-reference doc parent node)
      (ende-tool-store-load-opaque (ende-chat--property doc node :protocol-item-id)
                                   (ende-chat--property doc node :protocol-provider)
                                   (ende-chat--property doc node :protocol-item-kind))))
    (when-let* ((id (ende-chat--property doc node :reasoning-id)))
      (unless (ende-tool-store-load-reasoning id (ende-chat--property doc node :request-id)
                                              (ende-chat--property doc node :response-id) nil)
        (user-error "Missing or mismatched reasoning record %s" id)))))

(defun ende-factory-snapshot--image (images path &optional expected)
  "Capture PATH once in IMAGES, validating optional EXPECTED media type."
  (let ((path (ende-artifact--local-path path)))
    (unless (gethash path images)
      (puthash path (ende-artifact-snapshot path expected) images))))

(defun ende-factory-snapshot--message (message images)
  "Capture MESSAGE's image parts in IMAGES and detach lazy store references."
  (unless (stringp (ende-content-body message))
    (dolist (part (ende-content-body message))
      (when (eq (plist-get part :type) :image)
        (ende-factory-snapshot--image images (plist-get part :path) (plist-get part :media-type)))))
  (let ((ref (and (not (stringp (car message))) (plist-get message :reasoning-ref))))
    (if (not (consp ref)) message
      (let ((copy (copy-sequence message))
            (text (or (apply #'ende-tool-store-load-reasoning ref)
                      (user-error "Missing or mismatched reasoning record %s" (car ref)))))
        (cl-remf copy :reasoning-ref)
        (plist-put copy :reasoning-content text)))))

(defun ende-factory-snapshot (doc node)
  "Capture NODE's subtree, context, referenced records and images from DOC."
  (let* ((begin (org-element-property :begin node)) (end (org-element-property :end node))
         (request (buffer-substring-no-properties begin end))
         (images (make-hash-table :test #'equal))
         (ende-tool-store--local-file (ende-tool-store-document-file))
         (capture
          (ende-tool-store-capture
           (lambda ()
             (dolist (headline (ende-chat--document-headlines doc))
               (let ((pos (org-element-property :begin headline)))
                 (when (and (>= pos begin) (< pos end)) (ende-factory-snapshot--record doc headline))))
             (save-excursion
               (goto-char begin)
               (mapcar (lambda (message) (ende-factory-snapshot--message message images))
                       (ende-content-resolve-messages (ende-chat-context-at-point doc))))))))
    (let ((case-fold-search t))
      (when (string-match-p "#\\+ENDE_ARTIFACT:" request)
        (dolist (ref (ende-artifact--references request))
          (ende-factory-snapshot--image images (or (plist-get ref :path)
                                                   (user-error "Artifact %s needs its file link" (plist-get ref :name)))))))
    (list :request request :context (car capture) :records (cadr capture) :artifacts (hash-table-values images))))

(provide 'ende-factory-snapshot)
;;; ende-factory-snapshot.el ends here
