;;; ende-merge.el --- Three-way file merges for Ende -*- lexical-binding: t; -*-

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

;; Merge snapshots in a batch worker, without visiting or publishing files.
;; Only divergent text edits need Git.  Its conflict output is diagnostic
;; only: diff3 markers can obscure a missing final newline.

;;; Code:

(require 'cl-lib)

(defun ende-merge--choose (base current proposed)
  "Choose between non-nil CURRENT and PROPOSED relative to BASE, or nil."
  (cond ((or (equal current proposed) (equal base proposed)) current)
        ((equal base current) proposed)))

(defun ende-merge--text (bytes)
  "Decode BYTES for diagnostics, or return nil for non-text data."
  (when bytes
    (let ((text (decode-coding-string bytes 'utf-8-unix t))
          (case-fold-search nil))
      ;; Exclude controls, surrogates and Emacs raw bytes (invalid UTF-8).
      (unless (string-match-p "[^\t\n\f\r -~\u00A0-\uD7FF\uE000-\U0010FFFF]" text)
        text))))

(defun ende-merge--conflict (reason &optional base current proposed)
  "Report REASON with short excerpts of decoded BASE, CURRENT and PROPOSED."
  (let* ((first (or base current proposed ""))
         (offset (length first)))
    ;; Even a single changed line may have a very long common prefix.
    (dolist (text (list current proposed))
      (when text
        (let ((match (compare-strings first nil nil text nil nil)))
          (unless (eq match t)
            (setq offset (min offset (1- (abs match))))))))
    (let ((start (max 0 (- offset 80))))
      (cl-flet ((excerpt (text)
                  (if text (substring text start (min (+ start 320) (length text))) "")))
        (list :conflict reason :base (excerpt base)
              :current (excerpt current) :proposed (excerpt proposed))))))

(defun ende-merge--aligned (base current proposed)
  "Merge adjacent line substitutions in BASE, CURRENT and PROPOSED.
Git groups touching edits into one conflict.  Only refine it when both
sides preserve line counts and no changed line was moved or copied from
BASE.  Always take complete lines, including terminators, from the inputs."
  (let ((original (string-lines base nil t))
        (ours (string-lines current nil t))
        (theirs (string-lines proposed nil t))
        (known (make-hash-table :test #'equal)))
    (when (= (length original) (length ours) (length theirs))
      (dolist (line original) (puthash line t known))
      (catch 'conflict
        (string-join
         (cl-mapcar
          (lambda (old here there)
            (let ((line (ende-merge--choose old here there)))
              (when (or (not line) (and (not (equal old line)) (gethash line known)))
                (throw 'conflict nil))
              line))
          original ours theirs))))))

(defun ende-merge--marker-size (base current proposed)
  "Choose a marker width absent from BASE, CURRENT and PROPOSED."
  (let ((seen (make-hash-table :test #'eql))
        (width 7))
    (dolist (bytes (list base current proposed))
      (let ((pos 0))
        (while (string-match "^[<|=>]\\{7,\\}" bytes pos)
          (puthash (- (match-end 0) (match-beginning 0)) t seen)
          (setq pos (match-end 0)))))
    (while (gethash width seen) (setq width (1+ width)))
    width))

(defun ende-merge--first-conflict (width)
  "Extract the first diff3 conflict with marker WIDTH in the current buffer."
  (goto-char (point-min))
  (cl-flet ((marker (char label)
              (re-search-forward (concat "^" (make-string width char) label "\r?\n"))
              (cons (match-beginning 0) (match-end 0)))
            (section (from to)
              (ende-merge--text (buffer-substring-no-properties (cdr from) (car to)))))
    (let* ((ours (marker ?< " current"))
           (original (marker ?| " base"))
           (separator (marker ?= ""))
           (theirs (marker ?> " proposed")))
      (ende-merge--conflict "overlapping text edits"
                            (section original separator)
                            (section ours original)
                            (section separator theirs)))))

(defun ende-merge--git (mode base current proposed)
  "Merge BASE, CURRENT and PROPOSED bytes with Git and retain MODE.
The current directory must be a fresh private directory."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; The explicit, nonexistent Git directory disables repository discovery.
    (let ((process-environment '("LC_ALL=C" "GIT_DIR=.git" "GIT_CONFIG_NOSYSTEM=1"
                                 "GIT_CONFIG_GLOBAL=/dev/null" "GIT_ATTR_NOSYSTEM=1"))
          (coding-system-for-write 'no-conversion)
          (coding-system-for-read 'no-conversion)
          (write-region-annotate-functions nil)
          (write-region-post-annotation-function nil)
          (case-fold-search nil)
          (width (ende-merge--marker-size base current proposed)))
      (write-region current nil "current" nil 'silent)
      (write-region base nil "base" nil 'silent)
      (write-region proposed nil "proposed" nil 'silent)
      (let ((status (call-process "git" nil '(t nil) nil "merge-file" "--stdout" "--diff3"
                                  (format "--marker-size=%d" width)
                                  "--" "current" "base" "proposed")))
        (cond
         ((eq status 0) (list :value (cons mode (buffer-string))))
         ((and (integerp status) (<= 1 status 127))
          ;; A positive exit alone does not establish a valid conflict.
          (let ((conflict (ende-merge--first-conflict width))
                (aligned (ende-merge--aligned base current proposed)))
            (if aligned (list :value (cons mode aligned)) conflict)))
         (t (ende-merge--conflict "git merge-file failed")))))))

(defun ende-merge--merge-text (mode base current proposed)
  "Run a private merge of BASE, CURRENT and PROPOSED for MODE."
  (condition-case nil
      (progn
        (unless (and (file-name-absolute-p temporary-file-directory)
                     (not (file-remote-p temporary-file-directory)))
          (error "Expected a local temporary directory"))
        (let* ((file-name-handler-alist nil)
               (directory (make-temp-file "ende-merge-" t)))
          (unwind-protect
              (let ((default-directory (file-name-as-directory directory)))
                (ende-merge--git mode base current proposed))
            (delete-directory directory t))))
    (file-missing (ende-merge--conflict "git merge-file unavailable"))
    (error (ende-merge--conflict "git merge-file failed"))))

(defun ende-merge--divergent (mode base current proposed)
  "Resolve divergent BASE, CURRENT and PROPOSED bytes with merged MODE."
  (let ((before (ende-merge--text base))
        (here (ende-merge--text current))
        (there (ende-merge--text proposed)))
    (cond
     ((or (and base (not before)) (and current (not here)) (and proposed (not there)))
      (ende-merge--conflict "binary changes"))
     ((not base) (ende-merge--conflict "divergent additions" nil here there))
     ((not (and current proposed)) (ende-merge--conflict "edit/delete" before here there))
     (t (ende-merge--merge-text mode base current proposed)))))

(defun ende-merge-file (base current proposed)
  "Merge CURRENT and PROPOSED file snapshots relative to BASE.
A snapshot is nil for absence, or (MODE . BYTES), with permission bits
MODE and a unibyte string BYTES.  Return (:value SNAPSHOT), including
nil for deletion, or (:conflict REASON :base TEXT :current TEXT
:proposed TEXT) with bounded fragments and no binary content."
  (save-match-data
    (cond
     ((or (equal current proposed) (equal base proposed)) (list :value current))
     ((equal base current) (list :value proposed))
     (t
      (let* ((complete (and base current proposed))
             (mode (and complete (ende-merge--choose (car base) (car current) (car proposed))))
             (bytes (and complete (ende-merge--choose (cdr base) (cdr current) (cdr proposed)))))
        (cond
         ((and complete (not mode))
          (ende-merge--conflict "incompatible permission changes"
                                (format "%04o" (car base)) (format "%04o" (car current))
                                (format "%04o" (car proposed))))
         (bytes (list :value (cons mode bytes)))
         (t (ende-merge--divergent mode (cdr base) (cdr current) (cdr proposed)))))))))

(provide 'ende-merge)

;;; ende-merge.el ends here
