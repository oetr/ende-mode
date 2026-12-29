;;; ende-snapshot-test.el --- Snapshot storage tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-snapshot)

(ert-deftest ende-test/snapshot-storage-and-deltas ()
  (let* ((base (make-temp-file "ende-store-" t))
         (root (expand-file-name "workspace" base)) (store (expand-file-name "store" base))
         (file (expand-file-name "ä.txt" root)))
    (unwind-protect
        (progn
          (make-directory root) (make-directory store)
          (ende-file-write-new file (unibyte-string 0 255) 'no-conversion #o750)
          (let* ((table (ende-snapshot-index store root (list file)))
                 (id (ende-snapshot-record root store table))
                 (copy (ende-snapshot-table store id)))
            (should (equal (ende-snapshot-baseline root) (cons store id)))
            (should (equal id (ende-snapshot-tree store copy)))
            (should-not (ende-snapshot-delta table copy))
            (delete-file file)
            (should (equal (ende-snapshot-value store (gethash "ä.txt" copy))
                           (cons #o750 (unibyte-string 0 255))))
            (remhash "ä.txt" copy)
            (let ((diff (ende-snapshot-delta table copy)))
              (should (equal (caar diff) "ä.txt"))
              (should-not (ende-snapshot-merge store table diff 512))
              (should (= (hash-table-count table) 0))))
          (make-symbolic-link store file)
          (should-error (ende-snapshot-capture store root "ä.txt"))
          (should-error (ende-snapshot-load store "cs" "../baseline")))
      (delete-directory base t))))

(ert-deftest ende-test/snapshot-divergent-edits ()
  (let ((store (make-temp-file "ende-store-" t)) (table (make-hash-table :test #'equal)))
    (unwind-protect
        (cl-flet ((ref (text) (ende-snapshot--freeze store (cons #o644 text))))
          (let ((base (ref "a\nb\nc\n")))
            (puthash "f" (ref "a\nb\nC\n") table)
            (should-not (ende-snapshot-merge store table (list (list "f" base (ref "A\nb\nc\n"))) 512))
            (should (equal (cdr (ende-snapshot-value store (gethash "f" table))) "A\nb\nC\n"))
            (should (equal (plist-get (car (ende-snapshot-merge store table (list (list "f" base nil)) 512)) :path) "f"))))
      (delete-directory store t))))

(provide 'ende-snapshot-test)
;;; ende-snapshot-test.el ends here
