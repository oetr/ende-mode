;;; ende-snapshot.el --- Immutable sandbox inputs and deltas -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; A family store is private to Ende, never mounted into a container.  Trees
;; map relative names to (MODE . DIGEST); deltas retain both sides of each
;; edit.  Only small IDs and summaries have to cross the worker protocol.

;;; Code:

(require 'cl-lib)
(require 'ende-file)
(require 'ende-merge)
(require 'ende-sandbox)

(defun ende-snapshot--put (file bytes mode)
  "Publish immutable BYTES with MODE at FILE, sharing identical content."
  (unless (file-exists-p file)
    (condition-case nil
        (ende-file-write-new file bytes 'no-conversion mode)
      (file-already-exists nil))))

(defun ende-snapshot-save (store kind value)
  "Freeze VALUE under KIND in STORE and return its content ID."
  (let* ((bytes (encode-coding-string (ende-worker--print value t) 'utf-8-unix))
         (id (concat kind "-" (secure-hash 'sha256 bytes))))
    (ende-snapshot--put (expand-file-name id store) bytes #o600)
    id))

(defun ende-snapshot-load (store kind id)
  "Read only Ende-generated records of KIND in STORE, never workspace data."
  (let ((case-fold-search nil))
    (unless (and (stringp id)
                 (string-match-p (concat "\\`" kind "-[a-f0-9]\\{64\\}\\'") id))
      (error "Invalid %s ID" kind)))
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents (expand-file-name id store)))
    (read (current-buffer))))

(defun ende-snapshot-blob (store ref)
  "Return the private file corresponding to REF in STORE."
  (expand-file-name (format "%03o-%s" (car ref) (cdr ref)) store))

(defun ende-snapshot--freeze (store value)
  "Intern (MODE . BYTES) VALUE or absence in STORE."
  (when value
    (let ((ref (cons (car value) (secure-hash 'sha256 (cdr value)))))
      (ende-snapshot--put (ende-snapshot-blob store ref) (cdr value) (car ref))
      ref)))

(defun ende-snapshot--bytes (file)
  "Read plain FILE literally."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun ende-snapshot-value (store ref)
  "Return the (MODE . BYTES) at REF in STORE or nil for absence."
  (when ref
    (let ((bytes (ende-snapshot--bytes (ende-snapshot-blob store ref))))
      (unless (equal (cdr ref) (secure-hash 'sha256 bytes))
        (error "Snapshot contents changed"))
      (cons (car ref) bytes))))

(defun ende-snapshot--identity (attrs)
  "Return content and metadata identity from ATTRS, excluding access time."
  (when attrs
    (list (file-attribute-file-identifier attrs) (file-attribute-size attrs)
          (file-attribute-modification-time attrs) (file-attribute-status-change-time attrs)
          (file-attribute-modes attrs))))

(defun ende-snapshot-capture (store directory relative &optional limit)
  "Freeze RELATIVE from DIRECTORY into STORE, rejecting links and races.
Return nil for absence.  LIMIT, if given, bounds file size in bytes."
  (let* ((path (ende-sandbox--workspace-target
                (ende-sandbox--create :workspace directory) relative))
         (attrs (file-attributes path)))
    (when attrs
      (unless (and (not (file-attribute-type attrs)) (file-regular-p path)
                   (or (not limit) (<= (file-attribute-size attrs) limit)))
        (error "Expected a regular file within the size limit: %s" relative))
      (let ((mode (file-modes path 'nofollow)) (bytes (ende-snapshot--bytes path)))
        (unless (and (<= 0 mode #o777) (= (length bytes) (file-attribute-size attrs))
                     (equal (ende-snapshot--identity attrs)
                            (ende-snapshot--identity (file-attributes path))))
          (error "Changed or unsupported file: %s" relative))
        (ende-snapshot--freeze store (cons mode bytes))))))

(defun ende-snapshot-index (store root files)
  "Capture authorized FILES under ROOT into STORE as a path table."
  (let ((tree (make-hash-table :test #'equal)))
    (dolist (file files tree)
      (let* ((path (file-relative-name file root))
             (ref (ende-snapshot-capture store root path)))
        (unless ref (error "Source disappeared: %s" path))
        (puthash path ref tree)))))

(defun ende-snapshot-tree (store table)
  "Freeze TABLE in STORE independently of filesystem enumeration order."
  (ende-snapshot-save store "snapshot"
                      (mapcar (lambda (path) (cons path (gethash path table)))
                              (sort (hash-table-keys table) #'string<))))

(defun ende-snapshot-table (store tree)
  "Return a mutable copy of TREE in STORE."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry (ende-snapshot-load store "snapshot" tree) table)
      (puthash (car entry) (cdr entry) table))))

(defun ende-snapshot-materialize (store table workspace)
  "Prepare a private WORKSPACE from STORE and TABLE."
  (let (entries)
    (maphash (lambda (path ref)
               (ende-sandbox--workspace-target (ende-sandbox--create :workspace workspace) path)
               (push (list path (ende-snapshot-blob store ref) (car ref)) entries))
             table)
    (ende-sandbox-materialize workspace entries)))

(defun ende-snapshot--baseline-file (workspace)
  "Return the private baseline pointer outside WORKSPACE."
  (expand-file-name "baseline" (file-name-directory (directory-file-name workspace))))

(defun ende-snapshot-baseline (workspace)
  "Read (STORE . TREE) for collaborative WORKSPACE, else nil."
  (let ((file (ende-snapshot--baseline-file workspace)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents-literally file)
        (read (current-buffer))))))

(defun ende-snapshot-record (workspace store table)
  "Remember the current host TABLE in STORE as WORKSPACE's baseline."
  (let ((id (ende-snapshot-tree store table)))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region (ende-worker--print (cons store id) t) nil
                    (ende-snapshot--baseline-file workspace) nil 'silent))
    id))

(defun ende-snapshot-set (table path ref)
  "Record REF at PATH in TABLE, including deletion."
  (if ref (puthash path ref table) (remhash path table)))

(defun ende-snapshot-prepare (store root files workspace)
  "Start WORKSPACE from authorized FILES under ROOT frozen into STORE."
  (let ((table (ende-snapshot-index store root files)))
    (ende-snapshot-materialize store table workspace)
    (ende-snapshot-record workspace store table)))

(defun ende-snapshot-delta (before after)
  "Return the ordered list of (PATH OLD NEW) differences from BEFORE to AFTER."
  (cl-loop for path in (sort (delete-dups (append (hash-table-keys before)
                                                   (hash-table-keys after))) #'string<)
           for old = (gethash path before) for new = (gethash path after)
           unless (equal old new) collect (list path old new)))

(defun ende-snapshot-merge (store table delta limit)
  "Merge DELTA into private TABLE, returning any conflicts instead of markers.
Only divergent files require reading bytes from STORE, bounded by LIMIT.
The caller discards TABLE on conflict."
  (let (conflicts)
    (pcase-dolist (`(,path ,old ,new) delta)
      (let ((here (gethash path table)))
        (cond
         ((or (equal here new) (equal old new)))
         ((equal old here) (ende-snapshot-set table path new))
         ((cl-some (lambda (ref)
                     (and ref (> (file-attribute-size (file-attributes (ende-snapshot-blob store ref))) limit)))
                   (list old here new))
          (push (list :path path :conflict "merge size limit") conflicts))
         (t
          (let ((result (apply #'ende-merge-file
                               (mapcar (lambda (ref) (ende-snapshot-value store ref))
                                       (list old here new)))))
            (if (plist-get result :conflict)
                (push (append (list :path path) result) conflicts)
              (ende-snapshot-set table path (ende-snapshot--freeze store (plist-get result :value)))))))))
    (nreverse conflicts)))

(provide 'ende-snapshot)

;;; ende-snapshot.el ends here
