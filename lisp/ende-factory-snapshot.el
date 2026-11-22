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
(require 'ende-factory-source)

(defun ende-factory-snapshot--record (doc node images)
  "Capture records referenced by NODE in DOC, archiving retained IMAGES."
  (let ((parent (ende-chat--parent doc node)))
    (cond
     ((ende-chat--tool-reference-p doc node)
      (unless (ende-chat--work-section-p doc parent)
        (user-error "Tool reference outside generated Agent: Work"))
      (ende-chat--validate-tool-reference doc parent node)
      (let* ((id (ende-chat--property doc node :tool-execution-id))
             (name (if (ende-chat--tool-result-protocol-p doc node)
                       (plist-get (ende-tool-store-load-execution id) :name)
                     (gethash "tool_name" (ende-tool-store--decode-payload (ende-tool-store-get id 'request) id 'request)))))
        (unless (equal name (ende-chat--property doc node :tool-name))
          (user-error "Mismatched tool name for execution %s" id))))
     ((ende-chat--property doc node :context-sources)
      (let ((ende-chat-replay-opaque-reasoning t))
        (dolist (message (ende-content-resolve-messages (ende-chat--retained-fence-messages doc node)))
          (ende-factory-snapshot--message message images))))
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
    (or (gethash path images)
        (puthash path (ende-artifact-snapshot path expected) images))))

(defun ende-factory-snapshot--capture-publications (request result id images)
  "Archive verified images from execution ID's REQUEST and RESULT in IMAGES."
  (let* ((record (ende-tool-store--decode-payload result id 'result))
         (envelope (condition-case nil (ende-protocol-json-read-string (gethash "content" record))
                     (json-parse-error nil))))
    (unless (equal (gethash "provider_call_id" request) (gethash "provider_call_id" record))
      (user-error "Mismatched image generation records for execution %s" id))
    (when (eq t (ende-protocol-json-get "ok" envelope))
      (unless (equal "generate_image" (ende-protocol-json-get "tool" envelope))
        (user-error "Mismatched image tool result for execution %s" id))
      (let ((names (ende-protocol-json-get "artifacts" (gethash "result" envelope)))
            (publications (gethash "artifacts" record)))
        (unless (and (vectorp names) (> (length names) 0) (vectorp publications) (= (length names) (length publications)))
          (user-error "Missing image provenance for execution %s: %S" id names))
        (cl-mapc
         (lambda (name publication)
           (let ((path (ende-protocol-json-get "path" publication)) (media (ende-protocol-json-get "media" publication))
                 (digest (ende-protocol-json-get "sha256" publication)))
             (unless (and (ende-artifact--valid-name-p name) (stringp path) (file-name-absolute-p path)
                          (equal name (file-name-nondirectory path)) (equal path (ende-artifact--local-path path)))
               (user-error "Invalid image provenance for execution %s: %s" id name))
             (pcase-let ((`(,_ ,actual ,bytes) (ende-factory-snapshot--image images path media)))
               (unless (and (equal media actual) (equal digest (secure-hash 'sha256 bytes)))
                 (user-error "Published image changed for execution %s: %s" id path)))))
         names publications)))))

(defun ende-factory-snapshot--generated-images (records images)
  "Archive completed image executions in RECORDS into IMAGES."
  (let ((results (make-hash-table :test #'equal)))
    (pcase-dolist (`(,id ,kind ,_ ,_ ,payload) records)
      (when (equal kind "result") (puthash id payload results)))
    (pcase-dolist (`(,id ,kind ,_ ,_ ,payload) records)
      (when-let* (((equal kind "request")) (result (gethash id results))
                  (request (ende-tool-store--decode-payload payload id 'request))
                  ((equal (gethash "tool_name" request) "generate_image")))
        (ende-factory-snapshot--capture-publications request result id images)))))

(defun ende-factory-snapshot--link-alias (path)
  "Return the redirected name if local PATH introduces a symlink.
Ancestors of the approved Org file are already resolved by the source visit."
  (let ((base (and buffer-file-name (file-name-directory buffer-file-name)))
        ;; A local symlink's spelling must never dispatch to a remote handler.
        (file-name-handler-alist nil))
    (while (and base (not (string-prefix-p base path)))
      (setq base (file-name-parent-directory base)))
    (let ((true (file-truename path))
          (named (if base (concat (file-truename base) (substring path (length base))) path)))
      (unless (equal true named) true))))

(defun ende-factory-snapshot--section-images (text role images)
  "Archive active image references in ROLE's own TEXT, without adding to context."
  (let ((case-fold-search t))
    (when (string-match-p "file:\\|#\\+ENDE_ARTIFACT:" text)
      (dolist (ref (ende-artifact--references text nil (eq role 'user)))
        (let ((target (or (plist-get ref :path)
                          (user-error "Artifact %s needs its file link" (plist-get ref :name)))))
          (if (not (plist-get ref :attachment))
              (funcall ende-artifact--record-image-link target (car (ende-factory-snapshot--image images target)))
            (when-let* ((media (let ((file-name-handler-alist nil))
                                 (ende-artifact--image-media target t)))
                        (path (ende-artifact--local-name target)))
              (funcall ende-artifact--record-image-link target
                       (or (ende-factory-snapshot--link-alias path) (car (ende-factory-snapshot--image images path media)))))))))))

(defun ende-factory-snapshot--links (links images)
  "Return LINKS, verifying that every target has authorized bytes in IMAGES."
  (let (rows)
    (maphash (lambda (link path)
               (unless (gethash path images) (user-error "Refusing to archive image through a symlink: %s" link))
               (push (list link path) rows)) links)
    rows))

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
         (request (ende-factory-source-request begin end))
         (images (make-hash-table :test #'equal))
         (links (make-hash-table :test #'equal))
         (ende-artifact--record-image-link (lambda (link path)
                                             (when-let* ((previous (gethash link links)) ((not (equal previous path))))
                                               (user-error "Image link changed during intake: %s" link))
                                             (puthash link path links)))
         (ende-tool-store--local-file (ende-tool-store-document-file))
         (capture
          (ende-tool-store-capture
           (lambda ()
             (dolist (headline (ende-chat--document-headlines doc))
               (let ((pos (org-element-property :begin headline)))
                 (when (and (>= pos begin) (< pos end))
                   (ende-factory-snapshot--record doc headline images)
                   (ende-factory-snapshot--section-images (ende-chat--section-text doc headline)
                                                         (ende-chat--effective-role doc headline) images))))
             (save-excursion
               (goto-char begin)
               (mapcar (lambda (message) (ende-factory-snapshot--message message images))
                       (ende-content-resolve-messages (ende-chat-context-at-point doc))))))))
    (ende-factory-snapshot--generated-images (cadr capture) images)
    (list :request request :context (car capture) :records (cadr capture) :artifacts (hash-table-values images)
          :links (ende-factory-snapshot--links links images))))

(provide 'ende-factory-snapshot)
;;; ende-factory-snapshot.el ends here
