;;; ende-merge-test.el --- Three-way file merge tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: lisp, tools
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

;; Test snapshot merging independently of the sandbox and file publication.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ende-merge)

(defun ende-test--merge-file (text &optional mode)
  "Make a raw UTF-8 file snapshot from TEXT and optional MODE."
  (cons (or mode #o644) (encode-coding-string text 'utf-8-unix)))

(ert-deftest ende-test/merge-file-fast-paths ()
  (let ((exec-path nil)
        (old (cons #o600 (unibyte-string 0 1 255)))
        (new (cons #o755 (unibyte-string 0 2 255))))
    (dolist (base (list nil old))
      (dolist (side (list nil old new))
        (should (equal (ende-merge-file base side side) (list :value side)))
        (should (equal (ende-merge-file base side base) (list :value side)))
        (should (equal (ende-merge-file base base side) (list :value side)))))))

(ert-deftest ende-test/merge-file-permissions-independent-of-bytes ()
  (let* ((exec-path nil)
         (base (cons #o644 (unibyte-string 0 255)))
         (chmod (cons #o000 (cdr base)))
         (edit (cons #o644 (unibyte-string 0 1)))
         (both (cons #o000 (cdr edit))))
    (should (equal (ende-merge-file base chmod edit) (list :value both)))
    (should (equal (ende-merge-file base edit chmod) (list :value both)))
    (should (equal (ende-merge-file base both edit) (list :value both)))
    (let ((conflict (ende-merge-file base chmod (cons #o755 (cdr edit)))))
      (should (plist-get conflict :conflict))
      (should (equal (plist-get conflict :base) "0644"))
      (should (equal (plist-get conflict :current) "0000"))
      (should (equal (plist-get conflict :proposed) "0755")))))

(ert-deftest ende-test/merge-file-add-add-and-edit-delete ()
  (let* ((exec-path nil)
         (prefix (make-string 2000 ?x))
         (a (ende-test--merge-file (concat prefix "first")))
         (b (ende-test--merge-file (concat prefix "second"))))
    (dolist (result (list (ende-merge-file nil a b)
                          (ende-merge-file a nil b)
                          (ende-merge-file a b nil)))
      (should (plist-get result :conflict))
      (should-not (plist-member result :value))
      (let ((excerpts (mapcar (lambda (key) (plist-get result key))
                              '(:base :current :proposed))))
        (should (member "" excerpts))
        (should (string-search "first" (string-join excerpts)))
        (should (string-search "second" (string-join excerpts)))
        (should (cl-every (lambda (text) (<= (length text) 320)) excerpts))))))

(ert-deftest ende-test/merge-file-binary-conflict-never-exposes-bytes ()
  (let ((exec-path nil)
        (a (ende-test--merge-file "before"))
        (b (ende-test--merge-file "after")))
    (dolist (bytes (list (concat (make-string 10000 ?x) "\0secret")
                         (unibyte-string 255 254 65) "\001private"))
      (let ((binary (cons #o600 bytes)))
        (dolist (result (list (ende-merge-file binary a b)
                              (ende-merge-file a binary b)
                              (ende-merge-file a b binary)
                              (ende-merge-file nil binary b)
                              (ende-merge-file a nil binary)))
          (should (string-search "binary" (plist-get result :conflict)))
          (dolist (key '(:base :current :proposed))
            (should (equal "" (plist-get result key)))))))))

(ert-deftest ende-test/merge-file-multiple-hunks-preserve-exact-bytes ()
  (skip-unless (executable-find "git"))
  (let* ((base (ende-test--merge-file "\uFEFFa\r\nb\r\nc\r\nd\r\ne"))
         (ours (ende-test--merge-file "\uFEFFA\r\nb\r\nc\r\nd\r\nE" #o755))
         (theirs (ende-test--merge-file "\uFEFFa\r\nb\r\n猫\r\nλ\r\nd\r\ne"))
         (expected (ende-test--merge-file "\uFEFFA\r\nb\r\n猫\r\nλ\r\nd\r\nE" #o755))
         (result (ende-merge-file base ours theirs)))
    (should (equal result (list :value expected)))
    (should-not (multibyte-string-p (cdr (plist-get result :value))))
    (should (equal result (ende-merge-file base theirs ours)))))

(ert-deftest ende-test/merge-file-adjacent-substitutions ()
  (skip-unless (executable-find "git"))
  (let ((base (ende-test--merge-file "a\r\nb\r\nc\r\nd"))
        (ours (ende-test--merge-file "A\r\nb\r\nC\r\nd"))
        (theirs (ende-test--merge-file "a\r\nβ\r\nc\r\nδ"))
        (expected (ende-test--merge-file "A\r\nβ\r\nC\r\nδ")))
    (should (equal (ende-merge-file base ours theirs) (list :value expected)))
    (should (equal (ende-merge-file base theirs ours) (list :value expected)))))

(ert-deftest ende-test/merge-file-balanced-insert-delete-is-not-substitution ()
  (skip-unless (executable-find "git"))
  ;; Removing a and inserting x before c preserves the file's line count,
  ;; but a positional merge would silently resolve the conflict at c.
  (let ((result (ende-merge-file (ende-test--merge-file "a\nb\nc\nd\n")
                                 (ende-test--merge-file "b\nx\nc\nd\n")
                                 (ende-test--merge-file "a\nb\ny\nd\n"))))
    (should (plist-get result :conflict))
    (should-not (plist-member result :value))))

(ert-deftest ende-test/merge-file-overlap-excerpts-ignore-marker-like-input ()
  (skip-unless (executable-find "git"))
  (let* ((markers "<<<<<<< current\nours\n||||||| base\nold\n=======\nnew\n>>>>>>> proposed\n")
         (line (make-string 2000 ?é))
         (suffix (make-string 2000 ?x))
         (base (ende-test--merge-file (concat "start\n" markers line "before" suffix)))
         (ours (ende-test--merge-file (concat "changed\n" markers line "here" suffix)))
         (theirs (ende-test--merge-file (concat "start\n" markers line "there" suffix)))
         (result (ende-merge-file base ours theirs)))
    (should (plist-get result :conflict))
    (should-not (plist-member result :value))
    (dolist (item '((:base . "before") (:current . "here") (:proposed . "there")))
      (let ((excerpt (plist-get result (car item))))
        (should (<= (length excerpt) 320))
        (should (string-search (concat "é" (cdr item)) excerpt))
        (should-not (string-search "<<<<<<<" excerpt))))))

(ert-deftest ende-test/merge-file-divergent-insertions-conflict ()
  (skip-unless (executable-find "git"))
  (let ((result (ende-merge-file (ende-test--merge-file "a\nb\n")
                                 (ende-test--merge-file "a\nx\nb\n")
                                 (ende-test--merge-file "a\ny\nb\n"))))
    (should (plist-get result :conflict))
    (should (equal "" (plist-get result :base)))
    (should (equal "x\n" (plist-get result :current)))
    (should (equal "y\n" (plist-get result :proposed)))))

(ert-deftest ende-test/merge-file-process-errors-and-cleanup ()
  (let ((base (ende-test--merge-file "a\nb\n"))
        (ours (ende-test--merge-file "A\nb\n"))
        (theirs (ende-test--merge-file "a\nB\n"))
        (process-environment '("GIT_DIR=/untrusted" "GIT_CONFIG_COUNT=invalid")))
    (let ((exec-path nil))
      (should (string-search "unavailable"
                             (plist-get (ende-merge-file base ours theirs) :conflict))))
    (dolist (status '(1 255 "killed"))
      (let (directory isolated)
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_program _input _dest _display &rest _args)
                     (setq directory default-directory
                           isolated (and (equal (getenv "GIT_DIR") ".git")
                                         (not (getenv "GIT_CONFIG_COUNT"))
                                         (file-regular-p "current")))
                     (insert "partial data")
                     status)))
          (let ((result (ende-merge-file base ours theirs)))
            (should (plist-get result :conflict))
            (should-not (plist-member result :value))
            (should-not (string-search "partial" (prin1-to-string result)))
            (should isolated)
            (should-not (file-exists-p directory))))))))

(provide 'ende-merge-test)

;;; ende-merge-test.el ends here
