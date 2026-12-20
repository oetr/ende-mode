;;; ende-web-html.el --- Extract readable text from HTML -*- lexical-binding: t; -*-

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

;; Extract text, block boundaries and link references without rendering the
;; document.  URL resolution and authorization belong to the fetcher.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'subr-x)

(defconst ende-web-html--blocks
  '(address article blockquote caption dd details div dl dt fieldset figcaption
            figure header hr li main ol p pre section summary table tr ul))

(defconst ende-web-html--levels
  '((h1 . 1) (h2 . 2) (h3 . 3) (h4 . 4) (h5 . 5) (h6 . 6)))

(defun ende-web-html--collapse (text)
  "Replace runs of whitespace in TEXT with single spaces."
  (replace-regexp-in-string "[[:blank:]\r\n\f]+" " " text t t))

(defun ende-web-html--title (head)
  "Return the first nonempty title in HEAD."
  (cl-loop for node in (dom-children head)
           when (and (consp node) (eq (dom-tag node) 'title))
           thereis (let* ((parts (cl-remove-if-not #'stringp (dom-children node)))
                          (title (string-trim (ende-web-html--collapse (string-join parts)))))
                     (unless (string-empty-p title) title))))

(defun ende-web-html--href (node)
  "Return NODE's HTTP(S) or relative link target, excluding local anchors."
  (let ((href (dom-attr node 'href))
        (case-fold-search t))
    (and href (not (string-empty-p href))
         (not (string-prefix-p "#" href))
         (not (string-match-p "[[:space:][:cntrl:]\\\\]" href))
         (or (string-match-p "\\`\\(?:https?:\\)?//[^/?#]" href)
             (not (string-match-p "\\`\\(?://\\|[^/?#]*:\\)" href)))
         href)))

(defun ende-web-html--collect (document)
  "Collect readable blocks from DOCUMENT in the current empty buffer."
  (let (title blocks links start gap header in-link (link-id 0))
    (cl-labels
        ((finish (&optional kind extra)
           (when start
             (push (list (or kind 'paragraph) (1- start) (buffer-size) extra) blocks))
           (setq start nil gap nil))
         (emit (raw &optional literal)
           ;; Defer a space across inline markup until there is text on both sides.
           (let* ((value (if literal raw (ende-web-html--collapse raw)))
                  (text (if literal value (string-trim value))))
             (unless (string-empty-p text)
               (cond ((not start)
                      (unless (bolp) (insert "\n"))
                      (setq start (point)))
                     ((and (not literal) (or gap (string-prefix-p " " value)))
                      (insert " ")))
               (insert text))
             (unless (string-empty-p value)
               (setq gap (and (not literal) (string-suffix-p " " value))))))
         (children (node kind)
           (dolist (child (dom-children node))
             (walk child kind (dom-tag node))))
         (link (node kind href)
           ;; Don't copy overlapping labels for malformed nested anchors.
           (let ((from (point)))
             (setq in-link t)
             (children node kind)
             (setq in-link nil)
             (let* ((raw (buffer-substring from (point)))
                    (label (string-trim (ende-web-html--collapse raw))))
               (unless (string-empty-p label)
                 (push (list label href) links)
                 (insert (format "[%d]" (cl-incf link-id)))
                 ;; An anchor can wrap a whole block, e.g. a heading.
                 (unless start (setf (nth 2 (car blocks)) (buffer-size)))))))
         (row (node thead)
           (let ((from (point)) cell data content)
             (dolist (child (dom-children node))
               (when (and (consp child) (memq (dom-tag child) '(th td)))
                 (when cell (emit " | "))
                 (setq cell t)
                 (when (eq (dom-tag child) 'td) (setq data t)))
               (let ((before (point)))
                 (walk child 'row 'tr)
                 (when (< before (point)) (setq content t))))
             (cond ((not content)
                    (delete-region from (point))
                    (setq start nil))
                   ((or thead (and cell (not data)))
                    ;; Offsets keep repeated row headers compact across worker IPC.
                    (setq header (cons (1- start) (buffer-size)))
                    (finish 'row))
                   (t (finish 'row header)))))
         (walk (node kind parent)
           (let* ((tag (and (consp node) (dom-tag node)))
                  (level (cdr (assq tag ende-web-html--levels)))
                  (href (and (eq tag 'a) (not in-link) (ende-web-html--href node))))
             (cond
              ((stringp node) (emit node (eq kind 'code)))
              ((eq tag 'head) (unless title (setq title (ende-web-html--title node))))
              ((or (memq tag '(comment title script style template nav footer svg iframe))
                   (dom-attr node 'hidden) (equal (dom-attr node 'aria-hidden) "true")))
              ((eq tag 'img)
               (when-let* ((alt (dom-attr node 'alt))) (emit alt (eq kind 'code))))
              (href (link node kind href))
              ((eq tag 'br)
               (cond ((eq kind 'code) (emit "\n" t))
                     (kind (setq gap t))
                     (t (finish))))
              ((not (or level (memq tag ende-web-html--blocks))) (children node kind))
              (kind
               ;; Block markup inside a cell must not split the enclosing row.
               (setq gap t)
               (children node kind)
               (setq gap t))
              ((eq tag 'tr) (finish) (row node (eq parent 'thead)))
              (t
               (finish)
               (let ((type (cond (level 'heading) ((eq tag 'pre) 'code))))
                 (children node type)
                 (finish type level))
               (when (eq tag 'table) (setq header nil)))))))
      (walk document nil nil)
      (finish)
      (let ((text (buffer-string)))
        (when (string-match-p "[^[:blank:]\r\n\f]" text)
          (list :text text :title title
                :blocks (vconcat (nreverse blocks)) :links (vconcat (nreverse links))))))))

(defun ende-web-html-extract (source)
  "Extract readable content from decoded HTML SOURCE.
Return nil if parsing is unavailable, fails or yields no readable text.
Otherwise return :text, :title (possibly nil), and vectors :blocks and :links.
Each block is (KIND START END EXTRA), with zero-based character offsets
into :text, END exclusive.  EXTRA is the level for a heading, the column
header range (START . END) for a row if present, else nil.
Marker [N] refers to (LABEL HREF) at index N-1; HREF is not resolved."
  (when (and (libxml-available-p) (fboundp 'libxml-parse-html-region))
    (save-match-data
      (ignore-errors
        (with-temp-buffer
          (insert source)
          (when-let* ((document (libxml-parse-html-region (point-min) (point-max))))
            (erase-buffer)
            (ende-web-html--collect document)))))))

(provide 'ende-web-html)
;;; ende-web-html.el ends here
