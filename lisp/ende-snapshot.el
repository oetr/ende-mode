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

(defun ende-snapshot-summary (delta)
  "Describe DELTA without sending any file contents through the protocol."
  (let (added modified deleted)
    (pcase-dolist (`(,path ,old ,new) delta)
      (cond ((null old) (push path added))
            ((null new) (push path deleted))
            (t (push path modified))))
    (list :added (vconcat (nreverse added)) :modified (vconcat (nreverse modified))
          :deleted (vconcat (nreverse deleted)))))

(defun ende-snapshot-publish (store base workspace paths limit)
  "Publish immutable changes from BASE for WORKSPACE PATHS in STORE.
Reject changed files larger than LIMIT."
  (let ((table (ende-snapshot-table store base)) delta)
    (dolist (path paths)
      (let ((old (gethash path table))
            (new (ende-snapshot-capture store workspace path limit)))
        (unless (equal old new) (push (list path old new) delta))))
    (setq delta (nreverse delta))
    (append (list :changeset (ende-snapshot-save store "cs" (cons base delta)) :base base)
            (ende-snapshot-summary delta))))

(defun ende-snapshot-refresh-plan (store base workspace root paths)
  "Compare ROOT and WORKSPACE to BASE in STORE for authorized PATHS.
Do not advance the baseline on conflict: the local version still derives
from the previous input, including when that input was absent."
  (let ((table (ende-snapshot-table store base)) changes conflicts)
    (dolist (path paths)
      (let ((old (gethash path table)) (host (ende-snapshot-capture store root path)))
        (unless (equal old host)
          (let ((here (ende-snapshot-capture store workspace path)))
            (cond
             ((equal here host) (ende-snapshot-set table path host))
             ((equal here old)
              (push (list path here host) changes)
              (ende-snapshot-set table path host))
             (t (push (list :path path :conflict "host and workspace both changed") conflicts)))))))
    (list :baseline table :changes (nreverse changes)
          :conflicts (vconcat (nreverse conflicts)))))

(defun ende-snapshot-apply (store workspace plan)
  "Apply a validated PLAN from STORE to the exclusively held WORKSPACE.
An I/O error here must retire the workspace, never resume a partial edit."
  (let ((sandbox (ende-sandbox--create :workspace workspace))
        (changes (plist-get plan :changes)) (table (plist-get plan :baseline)))
    (pcase-dolist (`(,path ,_ ,new) changes)
      (if new
          (ende-sandbox-sync-file sandbox (ende-snapshot-blob store new) path)
        (ende-sandbox-delete-file sandbox path)))
    (append (when table (list :base (ende-snapshot-record workspace store table)))
            (ende-snapshot-summary changes)
            (list :conflicts (plist-get plan :conflicts)))))

(defun ende-snapshot-changesets (store ids allowed &optional compatible-only)
  "Load IDS from STORE, checking ALLOWED for every touched path.
Only implicit COMPATIBLE-ONLY selection skips a publication outside scope."
  (let (sets)
    (dolist (id ids (nreverse sets))
      (let ((delta (cdr (ende-snapshot-load store "cs" id))))
        (cond ((cl-every (lambda (item) (funcall allowed (car item))) delta)
               (push (cons id delta) sets))
              ((not compatible-only) (error "Changeset is outside the authorized paths")))))))

(defun ende-snapshot-compose (store table sets limit)
  "Fold SETS into TABLE in selection order, using STORE and merge LIMIT.
Return a conflict vector.  A conflicted table must never be materialized."
  (let (conflicts)
    (dolist (set sets)
      (dolist (conflict (ende-snapshot-merge store table (cdr set) limit))
        (push (append (list :changeset (car set)) conflict) conflicts)))
    ;; Two individually valid publications can add both a file and its child.
    (dolist (path (sort (hash-table-keys table) #'string<))
      (let ((parent path))
        (while (setq parent (file-name-directory (directory-file-name parent)))
          (when (gethash (directory-file-name parent) table)
            (push (list :path path :conflict "parent is a file") conflicts)))))
    (vconcat (nreverse conflicts))))

(defun ende-snapshot-merge-plan (store workspace sets limit)
  "Plan an all-or-nothing merge of SETS into WORKSPACE using STORE and LIMIT."
  (let ((before (make-hash-table :test #'equal)))
    (dolist (set sets)
      (dolist (entry (cdr set))
        (let ((path (car entry)))
          (ende-snapshot-set before path (ende-snapshot-capture store workspace path)))))
    (let* ((after (copy-hash-table before))
           (conflicts (ende-snapshot-compose store after sets limit)))
      (list :conflicts conflicts
            :changes (when (zerop (length conflicts)) (ende-snapshot-delta before after))))))

(defun ende-snapshot-local (store base workspace allowed)
  "Freeze authorized local changes from BASE in WORKSPACE without publishing.
Only ALLOWED paths may enter the private delta in STORE."
  (let* ((original (ende-snapshot-table store base)) (local (copy-hash-table original))
         (paths (hash-table-keys original))
         (prefix (file-name-as-directory workspace)))
    (dolist (file (directory-files-recursively workspace "" nil
                                              (lambda (dir)
                                                (not (ende-project--excluded-p
                                                      (substring dir (length prefix)))))))
      (push (substring file (length prefix)) paths))
    (dolist (path (delete-dups paths))
      (when (funcall allowed path)
        (ende-snapshot-set local path (ende-snapshot-capture store workspace path))))
    (ende-snapshot-save store "local" (ende-snapshot-delta original local))))

(defun ende-snapshot-candidate (store workspace host sets local limit)
  "Compose SETS and optional LOCAL delta over HOST into temporary WORKSPACE.
Freeze both sides of the test in STORE before any command runs.  LIMIT
bounds divergent merges."
  (let* ((table (copy-hash-table host))
         (inputs (if local (cons (cons "local" (ende-snapshot-load store "local" local)) sets) sets))
         (conflicts (ende-snapshot-compose store table inputs limit)))
    (if (> (length conflicts) 0)
        (list :conflicts conflicts)
      (let ((base (ende-snapshot-tree store host)) (tree (ende-snapshot-tree store table)))
        (ende-snapshot-materialize store table workspace)
        (append (list :base base :tree tree :changesets (vconcat (mapcar #'car sets)))
                (ende-snapshot-summary (ende-snapshot-delta host table)))))))

(provide 'ende-snapshot)

;;; ende-snapshot.el ends here
