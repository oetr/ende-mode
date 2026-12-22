;;; ende-memory.el --- Incremental working memory for Ende -*- lexical-binding: t; -*-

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

;; Replay accepted updates and observed source revisions from the selected
;; conversation.  Only paths used by facts need guards across a fence.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-content)
(require 'ende-tools)
(require 'ende-org)

(defconst ende-memory-target-tokens 1000
  "Advisory token target for a serialized working memory snapshot.")

(defun ende-memory--text (value field)
  "Check that VALUE is nonblank text for FIELD and return a plain copy."
  (unless (and (stringp value) (not (string-blank-p value)))
    (error "Memory %s must be a nonblank string" field))
  (substring-no-properties value))

(defun ende-memory--fields (object allowed context)
  "Check OBJECT against ALLOWED and return its field names for CONTEXT."
  (ende-tools--assert-properties object allowed context)
  (let ((names (mapcar #'ende-tools--property-name (ende-tools--object-keys object))))
    (unless (= (length names) (length (delete-dups names)))
      (error "%s has duplicate properties" context))
    names))

(defun ende-memory--fact (item)
  "Return a validated fact for one set ITEM."
  (let ((fields (ende-memory--fields item '("key" "value" "path" "source_version") "Memory fact")))
    (append (list :key (ende-memory--text (ende-tools--argument item "key") "key")
                  :value (ende-memory--text (ende-tools--argument item "value") "value"))
            (when (or (member "path" fields) (member "source_version" fields))
              (list :path (ende-memory--text (ende-tools--argument item "path") "path")
                    :source_version (ende-memory--text (ende-tools--argument item "source_version")
                                                       "source_version"))))))

(defun ende-memory-observe (state path version)
  "Return STATE updated for an observation of PATH at opaque VERSION.
A nil VERSION invalidates verification until a fresh observation.  Never
modify STATE, which may be nil for an empty memory."
  (let* ((path (ende-memory--text path "path"))
         (version (and version (ende-memory--text version "source_version")))
         (revisions (plist-get state :revisions))
         (bound (assoc path revisions))
         (observed (plist-get state :observed)))
    (cond
     ;; Unbound observations shadow earlier ones without copying a read log.
     ((not bound)
      (plist-put (copy-sequence state) :observed (cons (cons path version) observed)))
     ((equal (cdr bound) version) state)
     (t
      (list :facts (cl-remove path (plist-get state :facts)
                              :key (lambda (fact) (plist-get fact :path)) :test #'equal)
            :revisions (cons (cons path version) (remq bound revisions))
            :observed observed)))))

(defun ende-memory--merge (state sets removes)
  "Apply SETS and REMOVES to STATE, returning (NEW-STATE . REMOVED-COUNT)."
  (let ((observed (plist-get state :observed))
        (revisions (plist-get state :revisions))
        (operations (make-hash-table :test #'equal))
        (removed 0) additions kept)
    (seq-doseq (item sets)
      (let* ((fact (ende-memory--fact item))
             (key (plist-get fact :key))
             (path (plist-get fact :path)))
        (when (gethash key operations) (error "Repeated memory key: %s" key))
        (puthash key 'set operations)
        (when path
          (let* ((version (plist-get fact :source_version))
                 (bound (assoc path revisions))
                 (known (or bound (assoc path observed))))
            (when (and known (not (equal version (cdr known))))
              (error "Stale memory verification for %s; check the current source_version" path))
            (unless bound (push (cons path version) revisions))))
        (push fact additions)))
    (seq-doseq (key removes)
      (ende-memory--text key "remove key")
      (when (gethash key operations) (error "Repeated memory key: %s" key))
      (puthash key 'remove operations))
    (dolist (fact (plist-get state :facts))
      (pcase (gethash (plist-get fact :key) operations)
        ('remove (cl-incf removed))
        ('set nil)
        (_ (push fact kept))))
    (cons (list :facts (nconc (nreverse kept) (nreverse additions))
                :revisions revisions :observed observed)
          removed)))

(defun ende-memory-encode (state)
  "Return STATE as single-line JSON text for a context fence."
  (let* ((facts (plist-get state :facts))
         (active (mapcar (lambda (fact) (plist-get fact :path)) facts))
         ;; A changed path still needs its guard after its last fact is gone.
         (guards (cl-loop for (path . version) in (plist-get state :revisions)
                          unless (member path active) collect (vector path (or version :null)))))
    (ende-org--json-display-text (list :facts (vconcat facts) :revisions (vconcat guards)))))

(defun ende-memory-decode (text)
  "Validate editable fence JSON TEXT and return its working memory state."
  (let* ((object (json-parse-string text))
         (facts (ende-tools--argument object "facts"))
         (guards (ende-tools--argument object "revisions"))
         revisions)
    (ende-tools--assert-properties object '("facts" "revisions") "Memory snapshot")
    (unless (and (vectorp facts) (vectorp guards))
      (error "Memory snapshot requires facts and revisions arrays"))
    (seq-doseq (pair guards)
      (unless (and (vectorp pair) (= 2 (length pair))) (error "Invalid memory revision"))
      (let ((path (ende-memory--text (aref pair 0) "path"))
            (version (aref pair 1)))
        (when (assoc path revisions) (error "Repeated memory revision for %s" path))
        (push (cons path (unless (eq version :null) (ende-memory--text version "source_version")))
              revisions)))
    (car (ende-memory--merge (list :revisions (nreverse revisions)) facts []))))

(defun ende-memory--apply (state args)
  "Validate ARGS and merge into STATE without generating an acknowledgment."
  (let* ((fields (ende-memory--fields args '("set" "remove") "updated_memory"))
         (sets (if (member "set" fields) (ende-tools--argument args "set") []))
         (removes (if (member "remove" fields) (ende-tools--argument args "remove") [])))
    (unless (and (vectorp sets) (vectorp removes) (> (+ (length sets) (length removes)) 0))
      (error "updated_memory expects set or remove arrays with at least one operation"))
    (ende-memory--merge state sets removes)))

(defun ende-memory-update (state args)
  "Atomically apply ARGS to STATE and return (NEW-STATE . ACK-PLIST).
STATE may be nil.  ARGS supplies a set array of keyed facts, a remove
array of keys, or both.  Signal on malformed or stale updates.  The token
estimate is advisory and never causes eviction."
  (pcase-let* ((`(,next . ,removed) (ende-memory--apply state args))
               (tokens (ceiling (string-bytes (ende-memory-encode next)) 4)))
    (cons next (list :updated (length (ende-tools--argument args "set")) :removed removed
                     :estimated_tokens tokens :target_tokens ende-memory-target-tokens
                     :consolidation_recommended
                     (ende-tools--json-boolean-value (>= (* 10 tokens) (* 9 ende-memory-target-tokens)))))))

(defconst ende-memory--reads '("read_file" "file_info" "list_project_files" "search_project"))
(defconst ende-memory--writes '("create_file" "edit_file" "delete_file" "apply_patch" "copy_from_sandbox"))

(defun ende-memory--result (state call content)
  "Fold a paired CALL and its result CONTENT into STATE."
  (let* ((name (plist-get call :name))
         (write (member name ende-memory--writes))
         (envelope (and (or write (member name ende-memory--reads) (equal name "updated_memory"))
                        (stringp content) (ignore-errors (json-parse-string content))))
         (result (and (hash-table-p envelope) (eq t (gethash "ok" envelope))
                      (equal name (gethash "tool" envelope)) (gethash "result" envelope))))
    (when (hash-table-p result)
      (if (equal name "updated_memory")
          (setq state (car (ende-memory--apply state (json-parse-string (plist-get call :arguments)))))
        (seq-doseq (file (gethash "files" result (vector result)))
          (when-let* (((hash-table-p file)) (path (gethash "path" file))
                      (version (or write (gethash "source_version" file))))
            (setq state (ende-memory-observe state path (unless write version)))))))
    state))

(defun ende-memory-replay (messages)
  "Reconstruct working memory from selected native MESSAGES, without I/O."
  (let ((match (ende-content-tool-matcher t)) state)
    (dolist (message messages state)
      (when-let* ((call (funcall match message)))
        (setq state (ende-memory--result state call (ende-content-body message)))))))

(defvar ende-memory--messages nil
  "Selected work messages up to the update being dispatched, including prior results.")

(defun ende-memory--tool (arguments _root)
  "Validate ARGUMENTS in the current work turn and acknowledge the delta.
The paired call and success result themselves commit the update."
  (unless (and ende-tools--execution-owner ende-memory--messages
               (memq 'updated_memory (plist-get ende-tools--access-config :active-tools)))
    (error "updated_memory requires an opted-in work turn"))
  (cdr (ende-memory-update (ende-memory-replay ende-memory--messages) arguments)))

(ende-tool-register
 'updated_memory
 (concat "Maintain concise working memory during work. Batch changed facts with ordinary calls. "
         "Keep decisions, corrections, constraints, open issues and searchable evidence clues. "
         "Set replaces by stable key; remove obsolete keys. Include both path and source_version "
         "for revision-specific verification. Use at least one operation, once per key. "
         "Consolidate when recommended (~1000 tokens); nothing is evicted for size.")
 `((:type . "object")
   (:properties . ((:set . ((:type . "array")
                           (:items . ,(ende-tools--schema-choice
                                       '((:key . ((:type . "string") (:minLength . 1)))
                                         (:value . ((:type . "string") (:minLength . 1)))
                                         (:path . ((:type . "string") (:minLength . 1)))
                                         (:source_version . ((:type . "string") (:minLength . 1))))
                                       '((:key :value) (:key :value :path :source_version))))))
                   (:remove . ((:type . "array") (:items . ((:type . "string") (:minLength . 1)))))))
   (:additionalProperties . :json-false))
 #'ende-memory--tool '(:resource-kind none :requires-root nil))

(provide 'ende-memory)

;;; ende-memory.el ends here
