;;; ende-archive.el --- Optional native activity archive -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Ordinary Ende use needs no native helper.  Load the module only for
;; compressed archives and caller-written activity SQL.
;;; Code:

(require 'sqlite)
(require 'url-util)

(defconst ende-archive-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(declare-function ende-archive--sqlite-open "ext:ende-archive" (file readonly writer))

(defun ende-archive-module-file ()
  "Return the absolute name of this checkout's native archive module."
  (expand-file-name "ende-archive-codec.so" ende-archive-directory))

(defun ende-archive-load-module (entry)
  "Load the native archive module if needed and require its ENTRY point."
  (unless (fboundp entry)
    (let ((module (ende-archive-module-file)))
      (unless (and (fboundp 'module-load) (file-readable-p module))
        (user-error "Ende archive needs module support and make archive"))
      (module-load module)
      (unless (fboundp entry)
        (user-error "Missing %s; rebuild the Ende module with make archive" entry)))))

(defun ende-archive-open (&optional file readonly writer)
  "Open a SQLite connection with the Ende v2 blob decoder.
FILE and READONLY are as in `sqlite-open'.  WRITER additionally enables
storing blobs for trusted, explicit transactions."
  (ende-archive-load-module 'ende-archive--sqlite-open)
  (ende-archive--sqlite-open file readonly writer))

(defun ende-archive-create-storage (db)
  "Create the v2 payload tables and logical blobs view in DB."
  (sqlite-execute-batch db (with-temp-buffer
                             (insert-file-contents (expand-file-name "ende-archive-storage.sql" ende-archive-directory))
                             (buffer-string))))

(defun ende-archive-readonly-uri (file)
  "Return a read-only SQLite URI for local absolute FILE, honoring live WAL."
  (let ((path (if (string-prefix-p "/" file) file (concat "/" file))))
    (concat "file://" (mapconcat #'url-hexify-string (split-string path "/") "/") "?mode=ro&cache=private")))

(defun ende-archive-attach (db file)
  "Attach local absolute FILE read-only to DB as archive.
Emacs 30's `sqlite-open' has no read-only argument and expands filenames.
ATTACH accepts a parameterized SQLite URI and honors live committed WAL."
  (sqlite-execute db "ATTACH DATABASE ? AS archive" (vector (ende-archive-readonly-uri file))))

(provide 'ende-archive)
;;; ende-archive.el ends here
