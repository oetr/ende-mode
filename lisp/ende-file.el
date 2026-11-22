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

(defun ende-file-sqlite-files (filename)
  "Return FILENAME and its SQLite auxiliary filenames."
  (mapcar (lambda (suffix) (concat filename suffix)) '("" "-wal" "-shm" "-journal")))

(defun ende-file-check-private-directory (directory boundary)
  "Validate existing components from BOUNDARY through DIRECTORY, inclusive.
Both names must be absolute local paths.  Do not follow links below the
boundary, create directories, or repair unsafe permissions."
  (let ((dir (directory-file-name (expand-file-name directory)))
        (base (directory-file-name (expand-file-name boundary))))
    (unless (string-prefix-p (file-name-as-directory base) (file-name-as-directory dir)
                             (file-name-case-insensitive-p base))
      (user-error "Keep private storage inside %s; relocate unsafe storage" base))
    (while dir
      (when-let* ((attrs (file-attributes dir 'integer)))
        (unless (and (eq t (file-attribute-type attrs))
                     (or (memq system-type '(ms-dos windows-nt))
                         (and (equal (file-attribute-user-id attrs) (user-uid))
                              (= (file-modes dir) #o700))))
          (user-error "Expected a user-owned private directory (0700) at %s; relocate unsafe storage" dir)))
      (setq dir (when (> (length dir) (length base))
                  (directory-file-name (file-name-directory dir)))))))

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

(defun ende-file-publish-new (path writer)
  "Have WRITER fill a private staging file, then publish it at new PATH.
Never replace a racing creator.  Return WRITER's result after publication."
  (let ((stage (make-temp-file
                (expand-file-name ".ende-stage-" (file-name-directory path)))))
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
