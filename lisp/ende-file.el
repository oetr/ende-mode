;;; ende-file.el --- Atomic file publication -*- lexical-binding: t; -*-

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

;; Atomic file publication for Ende.

;;; Code:

(require 'seq)

(defun ende-file-tmpfs-p (directory)
  "Return non-nil if canonical local DIRECTORY is on a verified tmpfs.
Use the innermost mount, including overmounts of subdirectories."
  (let ((default-directory "/") (path (file-name-as-directory directory))
        (depth 0) tmpfs)
    (when (file-readable-p "/proc/self/mountinfo")
      (with-temp-buffer
        (insert-file-contents-literally "/proc/self/mountinfo")
        (dolist (line (split-string (buffer-string) "\n" t))
          (let* ((fields (split-string line " " t))
                 (mount (file-name-as-directory
                         (replace-regexp-in-string
                          "\\\\[0-7]\\{3\\}" (lambda (s) (string (string-to-number (substring s 1) 8)))
                          (nth 4 fields) t t))))
            (when (and (>= (length mount) depth) (string-prefix-p mount path))
              ;; Ambiguous stacked mounts cannot establish the backing store.
              (setq tmpfs (and (> (length mount) depth)
                               (equal (cadr (member "-" (nthcdr 6 fields))) "tmpfs"))
                    depth (length mount)))))))
    tmpfs))

(defun ende-file-ram-directory ()
  "Return writable tmpfs for private request files, never disk storage.
Prefer the configured local temporary directory.  Swap is OS policy."
  (let ((default-directory "/"))
    (or (seq-some (lambda (dir)
                    (when (and (stringp dir) (file-name-absolute-p dir) (not (file-remote-p dir)))
                      (let ((path (file-truename dir)))
                        (and (file-accessible-directory-p path) (file-writable-p path)
                             (ende-file-tmpfs-p path) (file-name-as-directory path)))))
                  (list temporary-file-directory "/dev/shm"))
        (user-error "Ende request files require writable tmpfs in temporary-file-directory or /dev/shm"))))

(defun ende-file-ram-temp (prefix &optional suffix)
  "Make a private request file with basename PREFIX and optional SUFFIX."
  (let ((temporary-file-directory (ende-file-ram-directory)))
    (make-temp-file prefix nil suffix)))

(defun ende-file-sqlite-files (filename)
  "Return FILENAME and its SQLite auxiliary filenames."
  (mapcar (lambda (suffix) (concat filename suffix)) '("" "-wal" "-shm" "-journal")))

(defun ende-file--set-modes (file modes &optional check-only)
  "Ensure FILE has MODES without following a symbolic link.
With CHECK-ONLY, never change permissions to enforce them."
  (unless (equal (file-modes file 'nofollow) modes)
    (unless check-only (set-file-modes file modes 'nofollow))
    (unless (or (memq system-type '(windows-nt ms-dos))
                (= (logand (file-modes file 'nofollow) #o7777) modes))
      (if check-only (user-error "Check private storage permissions on %s (expected %o)" file modes)
        (error "Cannot enforce private storage permissions on %s" file)))))

(defun ende-file-protect-sqlite (filename &optional create check-only)
  "Validate and protect local FILENAME and its SQLite sidecars.
CREATE permits making missing directories.  Only the dedicated default
Ende directory has its existing permissions changed.  CHECK-ONLY validates
the same files and permissions without creating directories or changing modes."
  (when (file-remote-p filename)
    (user-error "Private SQLite storage requires a local database: %s" filename))
  (let ((directory (file-name-directory filename)))
    (when (and create (not check-only)) (make-directory directory t))
    (when (and (equal directory (expand-file-name "ende/" user-emacs-directory))
               (file-directory-p directory))
      (ende-file--set-modes directory #o700 check-only)))
  (dolist (file (ende-file-sqlite-files filename))
    (when (file-symlink-p file)
      (error "Refusing symbolic link for SQLite file: %s" file))
    (when-let* ((attributes (file-attributes file 'integer)))
      (when (or (file-attribute-type attributes)
                (> (file-attribute-link-number attributes) 1))
        (error "Refusing non-regular or linked SQLite file: %s" file))
      (when (and check-only
                 (not (and (file-regular-p file)
                           (or (memq system-type '(windows-nt ms-dos))
                               (= (file-attribute-user-id attributes) (user-uid))))))
        (user-error "Expected a private, user-owned SQLite file: %s" file))
      (ende-file--set-modes file #o600 check-only))))

(defun ende-file-publish-new (path writer &optional directory)
  "Have WRITER fill a private staging file, then publish it at new PATH.
Stage beside PATH or in a private DIRECTORY on the same filesystem.
Never replace a racing creator.  Return WRITER's result after publication."
  (let ((stage (make-temp-file
                (expand-file-name ".ende-stage-" (or directory (file-name-directory path))))))
    (unwind-protect
        (prog1 (funcall writer stage) (add-name-to-file stage path))
      (ignore-errors (delete-file stage)))))

(defun ende-file-write-new (path content &optional coding-system mode)
  "Publish complete CONTENT at new PATH without replacing an existing file.
Write with CODING-SYSTEM and permissions MODE when given."
  (ende-file-publish-new
   path (lambda (stage)
          (let ((coding-system-for-write (or coding-system 'utf-8-unix)))
            (write-region content nil stage nil 'silent))
          (set-file-modes stage (or mode (logand #o666 (default-file-modes))))
          path)))

(provide 'ende-file)

;;; ende-file.el ends here
