;;; ende-archive-test.el --- Native archive checks -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-archive)

(ert-deftest ende-archive/lossless-shifted-binary-and-corruption ()
  (let* ((db (ende-archive-open nil nil t))
         (data (mapconcat (lambda (n) (secure-hash 'sha256 (number-to-string n)))
                          (number-sequence 1 8000) ""))
         (shifted (concat "prefix" data)))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA trusted_schema=OFF")
          (ende-archive-create-storage db)
          (with-sqlite-transaction db
            (dolist (bytes (list "" (unibyte-string 0 128 255 0) data shifted data))
              (let* ((hash (secure-hash 'sha256 bytes))
                     (actual (sqlite-select db "SELECT ende_store(CAST(? AS BLOB))" (vector bytes))))
                (should (equal actual (list (list hash))))
                (should (equal (sqlite-select db "SELECT bytes FROM blobs WHERE hash=?" (vector hash))
                               (list (list bytes)))))))
          (should (equal (sqlite-select db "SELECT count(*) FROM blobs") '((4))))
          (should (< (caar (sqlite-select db "SELECT sum(length(data)) FROM chunks")) (length data)))
          (should (> (caar (sqlite-select db "SELECT count(*) FROM parts a JOIN parts b ON a.chunk=b.chunk AND a.blob<b.blob")) 10))
          (sqlite-execute db "DELETE FROM parts WHERE ordinal=2")
          ;; sqlite-select can return a prefix on a stepping error.
          (should-error (sqlite-execute db "SELECT sum(length(bytes)) FROM blobs") :type 'sqlite-error))
      (sqlite-close db))))

(ert-deftest ende-archive/decoder-only-on-explicit-connections ()
  (dolist (native '(t nil))
    (let ((db (if native (ende-archive-open) (sqlite-open))))
      (unwind-protect
          (should (equal (sqlite-select db "SELECT name FROM pragma_function_list WHERE name LIKE 'ende_%'")
                         (and native '(("ende_unpack")))))
        (sqlite-close db)))))

(provide 'ende-archive-test)
;;; ende-archive-test.el ends here
