;;; ende-archive.el --- Optional native activity archive -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Ordinary Ende use and reading v1 archives require no native helper.
;;; Code:

(require 'sqlite)
(require 'url-util)

(defconst ende-archive-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(declare-function ende-archive--sqlite-open "ext:ende-archive" (file readonly writer))

(defun ende-archive-open (&optional file readonly writer)
  "Open a SQLite connection with the Ende v2 blob decoder.
FILE and READONLY are as in `sqlite-open'.  WRITER additionally enables
storing blobs for trusted, explicit transactions."
  (unless (fboundp 'ende-archive--sqlite-open)
    (let ((module (expand-file-name "ende-archive-codec.so" ende-archive-directory)))
      (unless (and (fboundp 'module-load) (file-readable-p module))
        (user-error "Ende archive v2 needs module support and make archive"))
      (module-load module)))
  (ende-archive--sqlite-open file readonly writer))

(defun ende-archive-create-storage (db)
  "Create the v2 payload tables and logical blobs view in DB."
  (sqlite-execute-batch db (with-temp-buffer
                             (insert-file-contents (expand-file-name "ende-archive-storage.sql" ende-archive-directory))
                             (buffer-string))))

(defun ende-archive-attach (db file)
  "Attach local absolute FILE read-only to DB as archive.
Emacs 30's `sqlite-open' has no read-only argument and expands filenames.
ATTACH accepts a parameterized SQLite URI and honors live committed WAL."
  (let* ((path (if (string-prefix-p "/" file) file (concat "/" file)))
         (uri (concat "file://" (mapconcat #'url-hexify-string (split-string path "/") "/") "?mode=ro&cache=private")))
    (sqlite-execute db "ATTACH DATABASE ? AS archive" (vector uri))))

(provide 'ende-archive)
;;; ende-archive.el ends here
