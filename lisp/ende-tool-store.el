;;; ende-tool-store.el --- SQLite archive for tool payloads -*- lexical-binding: t; -*-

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

;; Immutable exact payloads referenced by generated chat tool sections.

;;; Code:

(require 'cl-lib)
(require 'ende-content)
(require 'ende-file)
(require 'ende-queue)
(require 'json)
(require 'org)
(require 'seq)
(require 'sqlite)
(require 'subr-x)

(defconst ende-tool-store--default-file
  (expand-file-name "ende/tool-payloads.sqlite3" user-emacs-directory))

(defcustom ende-tool-store-file ende-tool-store--default-file
  "SQLite database holding exact tool request and result payloads.
Swarm checkpoints and worker histories use a project-local database
unless this option or the document's ENDE_TOOL_STORE_FILE overrides it."
  :type 'file
  :group 'ende)

(defconst ende-tool-store--schema-version 1)
(defvar ende-tool-store--next-id 0)
(defvar ende-tool-store--replay nil
  "Dynamically owned replay database scope: (FILENAME OPENED DATABASE).")

(defvar-local ende-tool-store--local-file nil
  "Absolute tool store filename configured by the current Org document.")

(defun ende-tool-store--initialize-buffer ()
  "Initialize the current Org document's tool store setting."
  (when (derived-mode-p 'org-mode)
    (add-hook 'org-mode-hook #'ende-tool-store--initialize-buffer nil t))
  (setq ende-tool-store--local-file (ende-tool-store-document-file)))

(defun ende-tool-store-document-file ()
  "Read the current Org document's declared store without changing the buffer."
  (when (derived-mode-p 'org-mode)
    (let (values)
      (org-with-wide-buffer
       (goto-char (point-min))
       (let ((case-fold-search t))
         (while (re-search-forward (org-make-options-regexp '("ENDE_TOOL_STORE_FILE")) nil t)
           (let ((element (org-element-at-point)))
             (when (eq (org-element-type element) 'keyword)
               (push (org-element-property :value element) values))))))
      (when (cdr values) (user-error "Duplicate ENDE_TOOL_STORE_FILE declarations"))
      (when values
        (let ((value (string-trim (car values))))
          (when (string-empty-p value) (user-error "ENDE_TOOL_STORE_FILE must not be empty"))
          (unless (or buffer-file-name (file-name-absolute-p value))
            (user-error "Relative ENDE_TOOL_STORE_FILE requires an Org file"))
          (let ((filename (expand-file-name value (and buffer-file-name (file-name-directory buffer-file-name)))))
            (when (or (string-match-p "[\0\r\n]" filename) (directory-name-p filename) (file-directory-p filename))
              (user-error "ENDE_TOOL_STORE_FILE must name a file"))
            filename))))))

(put 'ende-tool-store--initialize-buffer 'permanent-local-hook t)

(defun ende-tool-store--filename ()
  "Return the current buffer's absolute tool-store filename."
  (or ende-tool-store--local-file
      (expand-file-name ende-tool-store-file)))

(defun ende-tool-store--check-sqlite ()
  "Signal an actionable error if this Emacs cannot use SQLite."
  (unless (and (fboundp 'sqlite-available-p) (sqlite-available-p))
    (user-error
     "Tool payload storage requires an Emacs build with SQLite support")))

(defun ende-tool-store--check-version (database filename &optional create)
  "Return DATABASE's schema version at FILENAME, allowing zero only when CREATE."
  (let ((version (caar (sqlite-select database "PRAGMA user_version"))))
    (unless (or (= version ende-tool-store--schema-version)
                (and create (zerop version)))
      (error "Unsupported tool payload database schema version %s in %s; use a fresh database by changing `ende-tool-store-file'"
             version filename))
    version))

(defun ende-tool-store--initialize (database filename)
  "Initialize writable DATABASE at FILENAME."
  (when (zerop (ende-tool-store--check-version database filename t))
    (sqlite-execute
     database
     (concat "CREATE TABLE tool_payloads ("
             "execution_id TEXT NOT NULL, "
             "kind TEXT NOT NULL CHECK (kind IN ('request', 'result')), "
             "payload TEXT NOT NULL, "
             "PRIMARY KEY (execution_id, kind))"))
    (sqlite-execute
     database (format "PRAGMA user_version = %d" ende-tool-store--schema-version)))
  (sqlite-execute database "DROP TABLE IF EXISTS assistant_protocol")
  (sqlite-execute database
                  "CREATE TABLE IF NOT EXISTS protocol_items (id TEXT PRIMARY KEY, provider TEXT NOT NULL, kind TEXT NOT NULL, payload TEXT NOT NULL)")
  (sqlite-execute database
                  "CREATE TABLE IF NOT EXISTS chat_turns (request TEXT PRIMARY KEY, question TEXT NOT NULL, frontier INTEGER NOT NULL)")
  (sqlite-execute database
                  "CREATE TABLE IF NOT EXISTS tool_headers (execution_id TEXT PRIMARY KEY, header TEXT NOT NULL)")
  (sqlite-execute database
                  "CREATE TABLE IF NOT EXISTS evidence_numbers (number INTEGER PRIMARY KEY, execution_id TEXT UNIQUE NOT NULL)")
  (sqlite-execute database
                  (concat "CREATE TABLE IF NOT EXISTS tool_captures (execution_id TEXT NOT NULL, name TEXT NOT NULL, "
                          "payload TEXT NOT NULL, PRIMARY KEY(execution_id, name))"))
  (sqlite-execute database
                  (concat "CREATE TABLE IF NOT EXISTS chat_events (request TEXT NOT NULL, seq INTEGER NOT NULL, "
                          "kind TEXT NOT NULL, payload TEXT NOT NULL, digest TEXT NOT NULL, PRIMARY KEY(request, seq))")))

(defun ende-tool-store--open (filename create)
  "Open FILENAME for queries.  CREATE allows writing and initializing it."
  (ende-tool-store--check-sqlite)
  (ende-file-protect-sqlite filename create)
  (let ((exists (file-exists-p filename)))
    (when (or exists create)
      (let ((database
             (condition-case error-data
               (sqlite-open filename)
               (error
                (error "Cannot open tool payload database %s: %s. Check the file or set `ende-tool-store-file' to a fresh database"
                       filename (error-message-string error-data))))))
        (condition-case error-data
            (progn
              (if create
                  (ende-tool-store--initialize database filename)
                (sqlite-execute database "PRAGMA query_only = ON")
                (ende-tool-store--check-version database filename))
              database)
          ((error quit)
           (sqlite-close database)
           (if (eq (car error-data) 'quit)
               (signal (car error-data) (cdr error-data))
             (error "Cannot initialize or validate tool payload database %s: %s. Check the file or set `ende-tool-store-file' to a fresh database"
                    filename (error-message-string error-data)))))))))

(defun ende-tool-store-call-with-replay (function &optional filename)
  "Call FUNCTION with one lazy replay connection to FILENAME or the chat store."
  (let ((filename (expand-file-name (or filename (ende-tool-store--filename)))))
    (if (equal filename (car ende-tool-store--replay))
        (funcall function)
      (let ((ende-tool-store--replay (list filename nil nil)))
        (with-file-modes #o700
          (unwind-protect
              (funcall function)
            (when-let* ((database (nth 2 ende-tool-store--replay)))
              (unwind-protect
                  (sqlite-close database)
                (ende-file-protect-sqlite filename)))))))))

(defun ende-tool-store--call-with-database (create function &optional filename)
  "Call FUNCTION with database FILENAME, creating it when CREATE.
FILENAME defaults to the current buffer's effective store."
  ;; SQLite can create sidecars during SQL execution and connection closing.
  (with-file-modes #o700
    (let* ((filename (expand-file-name (or filename (ende-tool-store--filename))))
           (replay (and (not create)
                        (equal filename (car ende-tool-store--replay))
                        ende-tool-store--replay))
           (database
            (if replay
                (progn
                  (unless (nth 1 replay)
                    (setf (nth 2 replay) (ende-tool-store--open filename nil)
                          (nth 1 replay) t))
                  (nth 2 replay))
              (ende-tool-store--open filename create))))
      (when database
        (unwind-protect
            (condition-case error-data
                (funcall function database)
              (error
               (error "Tool payload database %s failed: %s. Check the file or set `ende-tool-store-file' to a fresh database"
                      filename (error-message-string error-data))))
          (unless replay
            (unwind-protect
                (sqlite-close database)
              (ende-file-protect-sqlite filename))))))))

(defun ende-tool-store--event-digest (request question seq kind payload)
  "Fingerprint the identity and content of one immutable chat event."
  (secure-hash 'sha256 (encode-coding-string (json-serialize (vector request question seq kind payload)) 'utf-8)))

(defun ende-tool-store--turn-frontier (db request question)
  "Return the committed event count for REQUEST belonging to QUESTION in DB."
  (pcase (car (sqlite-select db "SELECT question, frontier FROM chat_turns WHERE request = ?" (vector request)))
    (`(,owner ,frontier)
     (unless (and (equal owner question) (natnump frontier)) (error "Mismatched chat archive: %s" request))
     frontier)
    (_ (error "Missing chat archive: %s" request))))

(defun ende-tool-store-append-events (request question after events &optional filename)
  "Commit ordered (KIND PAYLOAD) string pairs for REQUEST and QUESTION.
AFTER is the number of preceding events.  An identical retry is harmless;
a conflict or a gap rejects the whole batch.  Return the new batch end."
  (unless (and (stringp request) (not (string-empty-p request)) (stringp question) (not (string-empty-p question))
               (natnump after) (consp events))
    (error "Invalid chat archive batch"))
  (ende-tool-store--call-with-database
   t (lambda (db)
       (with-sqlite-transaction db
         (sqlite-execute db "INSERT OR IGNORE INTO chat_turns VALUES (?, ?, 0)" (vector request question))
         (let ((frontier (ende-tool-store--turn-frontier db request question)) (seq after))
           (when (> after frontier) (error "Gap in chat archive %s" request))
           (pcase-dolist (`(,kind ,payload) events)
             (unless (and (stringp kind) (stringp payload)) (error "Invalid chat archive event"))
             (cl-incf seq)
             (let ((digest (ende-tool-store--event-digest request question seq kind payload)))
               (if (> seq frontier)
                   (sqlite-execute db "INSERT INTO chat_events VALUES (?, ?, ?, ?, ?)"
                                   (vector request seq kind payload digest))
                 (unless (equal (car (sqlite-select db "SELECT kind, payload, digest FROM chat_events WHERE request = ? AND seq = ?"
                                                    (vector request seq)))
                                (list kind payload digest))
                   (error "Conflicting chat archive event %s/%d" request seq)))))
           (when (> seq frontier)
             (sqlite-execute db "UPDATE chat_turns SET frontier = ? WHERE request = ?" (vector seq request)))
           seq))) filename))

(defun ende-tool-store-read-events (request question end &optional filename)
  "Read and verify REQUEST's ordered (KIND PAYLOAD) events through END.
END is a durable witness to the expected prefix, not a hint.  Missing or
damaged history is an error; a missing database is never created on replay."
  (unless (and (integerp end) (> end 0)) (error "Invalid chat archive frontier: %S" end))
  (or (ende-tool-store--call-with-database
       nil (lambda (db)
             (when (< (ende-tool-store--turn-frontier db request question) end)
               (error "Truncated chat archive %s" request))
             (let ((seq 0) events)
               (pcase-dolist (`(,index ,kind ,payload ,digest)
                              (sqlite-select db "SELECT seq, kind, payload, digest FROM chat_events WHERE request = ? AND seq <= ? ORDER BY seq"
                                             (vector request end)))
                 (unless (and (= index (cl-incf seq))
                              (equal digest (ende-tool-store--event-digest request question seq kind payload)))
                   (error "Corrupt chat archive event %s/%d" request index))
                 (push (list kind payload) events))
               (unless (= seq end) (error "Missing chat archive events for %s" request))
               (nreverse events))) filename)
      (error "Missing chat archive: %s" request)))

(defun ende-tool-store-archive-events (request question end)
  "Return just the logical Work keys and fence anchors through END.
REQUEST and QUESTION identify the archived turn.  These headers establish
positions, never authority to access an event."
  (ende-tool-store--call-with-database
   nil (lambda (db)
         (sqlite-select db (concat "SELECT json_extract(payload,'$.history'),json_extract(payload,'$.fence') "
                                   "FROM chat_events JOIN chat_turns USING(request) WHERE request=? AND question=? AND seq<=? "
                                   "AND (json_array_length(payload,'$.history') OR "
                                   "(kind='context-fence' AND NOT coalesce(json_extract(payload,'$.beforeTask'),0))) ORDER BY seq")
                        (vector request question end)))))

(defun ende-tool-store--evidence-id (db execution-id)
  "Return the decimal ID registered for EXECUTION-ID in DB, or signal an error."
  (or (caar (sqlite-select db "SELECT CAST(number AS TEXT) FROM evidence_numbers WHERE execution_id=?" (vector execution-id)))
      (error "Missing registered evidence ID for execution %s" execution-id)))

(defun ende-tool-store-reserve-private-id (filename)
  "Reserve an evidence ID in FILENAME without archiving a private call."
  (ende-tool-store--call-with-database
   t (lambda (db)
       ;; The empty key is not an execution ID.  Move just this high-water mark.
       (sqlite-execute db (concat "INSERT OR REPLACE INTO evidence_numbers(number, execution_id) "
                                 "SELECT COALESCE(MAX(number), 0) + 1, '' FROM evidence_numbers"))
       (number-to-string (caar (sqlite-select db "SELECT last_insert_rowid()")))) filename))

(defun ende-tool-store-put (execution-id kind payload &optional filename header)
  "Store immutable JSON PAYLOAD for EXECUTION-ID and KIND in FILENAME.
Optional HEADER constructs a small result index in the same transaction.
For requests, return the evidence ID allocated at registration."
  (unless (and (stringp execution-id) (not (string-empty-p execution-id))
               (member kind '(request result))
               (stringp payload))
    (error "Invalid tool payload record"))
  (let ((kind (symbol-name kind)))
    (ende-tool-store--call-with-database
     t
     (lambda (database)
       (with-sqlite-transaction database
         (if (zerop (sqlite-execute database "INSERT OR IGNORE INTO tool_payloads (execution_id, kind, payload) VALUES (?, ?, ?)"
                                    (vector execution-id kind payload)))
             (unless (sqlite-select database "SELECT 1 FROM tool_payloads WHERE execution_id=? AND kind=? AND payload=?"
                                    (vector execution-id kind payload))
               (error "Conflicting immutable tool payload for execution %s (%s)" execution-id kind))
           (when (equal kind "request")
             (sqlite-execute database "INSERT INTO evidence_numbers(execution_id) VALUES (?)" (vector execution-id))))
         (when-let* ((header) (value (funcall header database)) (encoded (json-serialize value :null-object nil)))
           (sqlite-execute database "INSERT OR IGNORE INTO tool_headers VALUES (?, ?)"
                           (vector execution-id encoded))
           (when (and (plist-get value :evidence)
                      (not (sqlite-select database "SELECT 1 FROM tool_headers WHERE execution_id=? AND header=?"
                                          (vector execution-id encoded))))
             (error "Conflicting immutable evidence header for execution %s" execution-id)))
         (when (equal kind "request") (ende-tool-store--evidence-id database execution-id))))
     filename)))

(defun ende-tool-store-get (execution-id kind &optional filename)
  "Return EXECUTION-ID's KIND payload from FILENAME, or nil if absent."
  (unless (and (stringp execution-id) (member kind '(request result)))
    (error "Invalid tool payload identity"))
  (ende-tool-store--call-with-database
   nil (lambda (database)
         (caar (sqlite-select database
                              "SELECT payload FROM tool_payloads WHERE execution_id = ? AND kind = ?"
                              (vector execution-id (symbol-name kind)))))
   filename))

(defun ende-tool-store--encode-payload (&rest fields)
  "Encode string-keyed FIELDS as the existing durable JSON representation."
  (let ((object (make-hash-table :test #'equal)))
    (while fields
      (puthash (pop fields) (pop fields) object))
    (decode-coding-string (json-serialize object :null-object nil) 'utf-8-unix)))

(defun ende-tool-store--validate-call-item
    (provider-call-id name arguments provider item)
  "Validate optional provider ITEM against its normalized call fields."
  (when (or provider item)
    (unless (and (equal provider "openai-responses")
                 (hash-table-p item)
                 (equal (gethash "type" item) "function_call")
                 (equal (gethash "call_id" item) provider-call-id)
                 (equal (gethash "name" item) name)
                 (equal (gethash "arguments" item) arguments))
      (error "Provider tool call item disagrees with its normalized call"))))

(defun ende-tool-store--pack-result (content)
  "Return exact text or a self-contained JSON media record for CONTENT."
  (if (stringp content) content
    (let* ((part (or (ende-content-tool-media content) (error "Malformed tool result content")))
           (name (plist-get part :name)) (media (plist-get part :media-type)) (data (plist-get part :data))
           (type (pcase (plist-get part :type)
                   (:image (ende-artifact-raster-part name media data) "image")
                   (:audio (ende-artifact-audio-part name media data) "audio"))))
      `((type . ,type) (name . ,name) (media_type . ,media) (data . ,(base64-encode-string data t))))))

(defun ende-tool-store--unpack-result (content)
  "Restore tool result CONTENT without resolving any file references."
  (if (stringp content) content
    (pcase-let* ((`(,limit . ,constructor)
                  (pcase (and (hash-table-p content) (gethash "type" content))
                    ("image" (cons ende-artifact-snapshot-byte-limit #'ende-artifact-raster-part))
                    ("audio" (cons ende-audio-input-byte-limit #'ende-artifact-audio-part))
                    (_ (error "Malformed stored tool result"))))
                 (data (gethash "data" content)))
      (unless (and (stringp data) (<= (length data) (* 4 (ceiling limit 3))))
        (error "Missing or oversized stored media data"))
      (list (funcall constructor (gethash "name" content) (gethash "media_type" content)
                     (base64-decode-string data))))))

(defun ende-tool-store--decode-payload (payload execution-id kind)
  "Decode and validate PAYLOAD for EXECUTION-ID and KIND."
  (let* ((record
          (condition-case error-data
              (json-parse-string payload :object-type 'hash-table
                                 :null-object nil :false-object :false)
            (error
             (error "Malformed stored %s payload for execution %s: %s"
                    kind execution-id (error-message-string error-data)))))
         (fields (if (eq kind 'request)
                     '("provider_call_id" "tool_name" "arguments")
                   '("provider_call_id"))))
    (unless (and (hash-table-p record)
                 (cl-every (lambda (field) (stringp (gethash field record)))
                           fields)
                 (not (string-empty-p (gethash "provider_call_id" record)))
                 (or (eq kind 'result)
                     (not (string-empty-p (gethash "tool_name" record)))))
      (error "Malformed stored %s payload for execution %s"
             kind execution-id))
    (if (eq kind 'request)
        (ende-tool-store--validate-call-item
         (gethash "provider_call_id" record) (gethash "tool_name" record)
         (gethash "arguments" record) (gethash "protocol_provider" record)
         (gethash "protocol_item" record))
      (puthash "content" (ende-tool-store--unpack-result (gethash "content" record)) record))
    record))

(defun ende-tool-store-create-execution
    (provider-call-id name arguments &optional filename protocol-provider protocol-item)
  "Store a new request execution in FILENAME and return its semantic value.
Retain optional PROTOCOL-ITEM and its PROTOCOL-PROVIDER for exact replay."
  (unless (and (stringp provider-call-id) (not (string-empty-p provider-call-id))
               (stringp name) (not (string-empty-p name))
               (stringp arguments))
    (error "Malformed provider tool call"))
  (ende-tool-store--validate-call-item
   provider-call-id name arguments protocol-provider protocol-item)
  (let* ((execution-id (ende-tool-store--new-execution-id))
         (payload (apply #'ende-tool-store--encode-payload
                         (append (list "provider_call_id" provider-call-id "tool_name" name "arguments" arguments)
                                 (when protocol-item (list "protocol_provider" protocol-provider "protocol_item" protocol-item))))))
    (list :execution-id execution-id :evidence-id (ende-tool-store-put execution-id 'request payload filename)
          :provider-call-id provider-call-id
          :name name
          :arguments arguments
          :protocol-provider protocol-provider
          :protocol-item protocol-item
          :request-present-p t
          :result-present-p nil
          :content nil)))

(defconst ende-tool-store-sample-chars 48)

(defun ende-tool-store-samples (size reader)
  "Read first, middle and last samples from SIZE characters using READER.
READER accepts zero-based start and character count."
  (let ((n (min size ende-tool-store-sample-chars)))
    (vconcat (cl-loop for at in (delete-dups (list 0 (/ (- size n) 2) (- size n)))
                      when (> n 0) collect (list :start at :text (funcall reader at n))))))

(defun ende-tool-store--store-evidence (db id evidence)
  "Store ID's explicit capture bodies, returning a body-free EVIDENCE header."
  (let ((number (ende-tool-store--evidence-id db id)) (captured (plist-get evidence :capture)) streams)
    (pcase-dolist (`(,name ,text ,clipped) captured)
      (let ((payload (ende-tool-store--encode-payload "content" text)))
        (sqlite-execute db "INSERT OR IGNORE INTO tool_captures VALUES (?, ?, ?)" (vector id name payload))
        (unless (sqlite-select db "SELECT 1 FROM tool_captures WHERE execution_id=? AND name=? AND payload=?"
                               (vector id name payload))
          (error "Conflicting immutable evidence stream %s for execution %s" name id)))
      (push (list :name name :length (length text) :clipped clipped) streams))
    (append (list :id number :completed (plist-get evidence :completed) :elapsed (plist-get evidence :elapsed)
                  :description (plist-get evidence :description))
            (when-let* ((metadata (plist-get evidence :metadata))) (list :metadata metadata))
            (when captured (list :streams (vconcat (nreverse streams)))))))

(defun ende-tool-store-store-result
    (execution-id provider-call-id content &optional filename publications owner time status evidence outcome)
  "Store CONTENT for EXECUTION-ID and PROVIDER-CALL-ID in FILENAME.
PUBLICATIONS, request OWNER, completion TIME and STATUS are host metadata.
Optional EVIDENCE supplies :completed, :elapsed and :description, optional
source or command :metadata and, for explicit captures only, :capture
streams of the form (NAME TEXT CLIPPED).
For history calls, index only the body-free OUTCOME, not replay samples."
  (unless (and (stringp execution-id) (not (string-empty-p execution-id))
               (stringp provider-call-id) (not (string-empty-p provider-call-id)))
    (error "Malformed tool result for execution %s" execution-id))
  (ende-tool-store-put
   execution-id 'result
   (apply #'ende-tool-store--encode-payload
          "provider_call_id" provider-call-id "content" (ende-tool-store--pack-result content)
          (when publications (list "artifacts" publications)))
   filename
   (lambda (db)
     (let ((row (car (sqlite-select
                      db (concat "SELECT json_extract(payload,'$.tool_name'),length(json_extract(replace(payload,'\\u0000','\\u0001'),'$.arguments')) "
                                 "FROM tool_payloads WHERE execution_id=? AND kind='request' AND json_extract(payload,'$.provider_call_id')=?")
                      (vector execution-id provider-call-id)))))
       (when (and evidence (not (and row (stringp content) (stringp owner) (not (string-empty-p owner))
                                     (numberp (plist-get evidence :completed)) (stringp (plist-get evidence :elapsed))
                                     (stringp (plist-get evidence :description)))))
         (error "Incomplete evidence for execution %s" execution-id))
       (when row
         (append (list :tool (car row) :arguments_chars (cadr row)
                       :owner owner :time (or time (when evidence (format-time-string "%FT%TZ" (plist-get evidence :completed) t))
                                              (ende-transcript-utc-now))
                       :status (symbol-name (or status (ende-transcript-result-status content))))
                 (cond (outcome (list :outcome outcome))
                       ((stringp content)
                        (list :result_chars (length content)
                              :samples (ende-tool-store-samples (length content) (lambda (i n) (substring content i (+ i n))))))
                       (t (ende-content-tool-media-header content)))
                 (when evidence (list :evidence (ende-tool-store--store-evidence db execution-id evidence)))))))))

(defun ende-tool-store--text-window (db id kind path start count &optional owner tool capture)
  "Read a bounded JSON text window from DB at ID, KIND and PATH.
With OWNER and TOOL, require their completion header at read time.  For a
CAPTURE, KIND names a separately retained stream instead of a replay payload.
START and COUNT measure decoded characters.  SQLite string operations stop at
NUL.  Where the raw JSON contains a possible NUL escape, compare two safe
substitutions: a changed control character was NUL, a changed digit was the
last zero of a literal backslash-u0000.  No complete field leaves SQLite."
  (pcase (car (sqlite-select
               db (concat "SELECT substr(json_extract(replace(payload,'\\u0000','\\u0001'),?1),?2,?3),"
                          "CASE WHEN instr(payload,'\\u0000') THEN substr(json_extract(replace(payload,'\\u0000','\\u0002'),?1),?2,?3) END "
                          (if capture "FROM tool_captures WHERE execution_id=?4 AND name=?5 "
                            "FROM tool_payloads WHERE execution_id=?4 AND kind=?5 ")
                          "AND json_type(payload,?1)='text' "
                          (when owner (concat "AND EXISTS (SELECT 1 FROM tool_headers WHERE execution_id=?4 "
                                              "AND json_extract(header,'$.owner')=?6 AND json_extract(header,'$.tool')=?7)")))
               (vconcat (vector path (1+ start) count id kind) (when owner (vector owner tool)))))
    (`(,text ,other)
     (when other
       (dotimes (i (length text))
         (unless (= (aref text i) (aref other i)) (aset text i (if (= (aref text i) 1) 0 ?0)))))
     text)))

(defun ende-tool-store-history-window (id field start count &optional filename)
  "Read COUNT characters at START in ID's text FIELD in FILENAME.
The caller must select ID first.  Never unpack native items or media data."
  (pcase-let ((`(,kind ,path) (pcase-exhaustive field
                                ("arguments" '("request" "$.arguments")) ("result" '("result" "$.content")))))
    (ende-tool-store--call-with-database
     nil (lambda (db) (ende-tool-store--text-window db id kind path start count)) filename)))

(defun ende-tool-store-history-header (id &optional filename)
  "Read the indexed completion header for selected ID from FILENAME, if any."
  (ende-tool-store--call-with-database
   nil (lambda (db)
         (when-let* ((header (caar (sqlite-select db (concat "SELECT json_set(json_remove(header,'$.evidence'),"
                                                             "'$.subject',json_extract(header,'$.evidence.description')) "
                                                             "FROM tool_headers WHERE execution_id=?") (vector id)))))
           (json-parse-string header :object-type 'plist :null-object nil))) filename))

(defun ende-tool-store--evidence-reader (id owner tool filename streams captured)
  "Return a window reader restricted to selected ID's named STREAMS."
  (lambda (name start count)
    (when-let* ((stream (seq-find (lambda (s) (equal (plist-get s :name) name)) streams))
                ((natnump start)) ((natnump count)) ((<= (+ start count) (plist-get stream :length))))
      (ende-tool-store--call-with-database
       nil (lambda (db)
             (ende-tool-store--text-window db id (if captured name "result") "$.content" start count owner tool captured))
       filename))))

(defun ende-tool-store-evidence-fields (id owner tool number filename)
  "Project source and command fields from a selected result in FILENAME.
Recheck ID, OWNER, TOOL and evidence NUMBER.  Neither the result body nor
any capture stream leaves SQLite.  Non-JSON results have no recoverable fields."
  (ende-tool-store--call-with-database
   nil (lambda (db)
         (pcase (car (sqlite-select
                      db (concat "WITH observation(wire) AS (SELECT json_extract(payload,'$.content') "
                                 "FROM tool_payloads JOIN tool_headers USING(execution_id) "
                                 "WHERE execution_id=? AND kind='result' AND json_extract(header,'$.owner')=? "
                                 "AND json_extract(header,'$.tool')=? AND json_extract(header,'$.evidence.id')=?) "
                                 "SELECT json_extract(wire,'$.ok','$.tool','$.result.source_kind','$.result.source_version',"
                                 "'$.result.path','$.result.buffer_id','$.result.exit_code','$.result.evidence.id'), "
                                 "CASE WHEN json_extract(wire,'$.result.stderr')<>'' THEN instr(wire,'\"stderr\":')-1 END "
                                 "FROM observation WHERE json_valid(wire)")
                      (vector id owner tool number)))
           (`(,json ,offset)
            (pcase (json-parse-string json :null-object nil)
              (`[t ,(pred (equal tool)) ,kind ,version ,path ,buffer ,code ,receipt]
               (list :source_kind kind :source_version version :path path :buffer_id buffer
                     :exit_code code :receipt receipt :stderr_start offset)))))) filename))

(defun ende-tool-store-selected-evidence (id owner tool filename)
  "Return the frozen observation for already-selected ID, OWNER and TOOL.
FILENAME is the pinned chat store.  Return nil if no numbered header matches.
:streams contains only names, character lengths and clipping flags.  The
:read function accepts a stream name, zero-based start and character count."
  (unless (and (stringp filename) (file-name-absolute-p filename) (stringp owner) (not (string-empty-p owner)) (stringp tool))
    (error "Expected a pinned evidence store, request owner and tool"))
  (ende-tool-store--call-with-database
   nil (lambda (db)
         (when (sqlite-select db "SELECT 1 FROM sqlite_schema WHERE name='tool_headers' AND type='table'")
           (pcase (car (sqlite-select db (concat "SELECT json_extract(header,'$.evidence'), json_extract(header,'$.result_chars'), "
                                                 "json_extract(header,'$.status') "
                                                 "FROM tool_headers WHERE execution_id=? AND json_extract(header,'$.owner')=? "
                                                 "AND json_extract(header,'$.tool')=?") (vector id owner tool)))
             (`(,(and (pred stringp) encoded) ,(and (pred natnump) length) ,status)
              (let* ((evidence (json-parse-string encoded :object-type 'plist :null-object nil))
                     (number (plist-get evidence :id))
                     (captured (plist-get evidence :streams))
                     (streams (or captured (vector (list :name "result" :length length :clipped nil)))))
                (when (and (stringp number) (string-match-p "\\`[1-9][0-9]*\\'" number))
                  (append (plist-put evidence :streams streams)
                          (list :status status :result_chars length
                                :read (ende-tool-store--evidence-reader id owner tool filename streams captured))))))))) filename))

(defun ende-tool-store-load-execution (execution-id &optional filename)
  "Load and validate EXECUTION-ID from FILENAME as a semantic execution plist.

Request and result records are optional.  Their presence is explicit in the
returned plist, and provider call IDs are checked when both records exist."
  (unless (and (stringp execution-id) (not (string-empty-p execution-id)))
    (error "Invalid tool execution identity"))
  (let* ((payloads
          (ende-tool-store-call-with-replay
           (lambda () (list (ende-tool-store-get execution-id 'request filename)
                            (ende-tool-store-get execution-id 'result filename)))
           filename))
         (request-payload (car payloads))
         (result-payload (cadr payloads))
         (request (and request-payload
                       (ende-tool-store--decode-payload
                        request-payload execution-id 'request)))
         (result (and result-payload
                      (ende-tool-store--decode-payload
                       result-payload execution-id 'result)))
         (request-call-id (and request (gethash "provider_call_id" request)))
         (result-call-id (and result (gethash "provider_call_id" result))))
    (when (and request result (not (equal request-call-id result-call-id)))
      (error "Malformed tool history: provider call IDs disagree for execution %s"
             execution-id))
    (list :execution-id execution-id
          :provider-call-id (or request-call-id result-call-id)
          :name (and request (gethash "tool_name" request))
          :arguments (and request (gethash "arguments" request))
          :protocol-provider (and request (gethash "protocol_provider" request))
          :protocol-item (and request (gethash "protocol_item" request))
          :request-present-p (and request t)
          :result-present-p (and result t)
          :content (and result (gethash "content" result)))))

(defun ende-tool-store-save-opaque (provider kind item &optional filename)
  "Store provider ITEM as an opaque protocol item and return its identity."
  (unless (and (member provider '("openai-responses" "anthropic-messages"))
               (stringp kind) (not (string-empty-p kind))
               (not (string-match-p "[[:cntrl:]]" kind))
               (hash-table-p item))
    (error "Invalid opaque protocol item"))
  (ende-tool-store--save-protocol-item provider kind item filename))

(defun ende-tool-store--save-protocol-item (provider kind item &optional filename)
  "Store validated protocol ITEM owned by PROVIDER with KIND in FILENAME."
  (let ((id (ende-tool-store--new-execution-id))
        (payload (decode-coding-string (json-serialize item) 'utf-8-unix)))
    (ende-tool-store--call-with-database
     t
     (lambda (database)
       (sqlite-execute
        database
        "INSERT INTO protocol_items (id, provider, kind, payload) VALUES (?, ?, ?, ?)"
        (vector id provider kind payload)))
     filename)
    id))

(defun ende-tool-store--load-protocol-item (id &optional filename)
  "Load protocol ID's owner, kind and JSON object from FILENAME.
Return nil if the database or item is missing."
  (unless (and (stringp id) (not (string-empty-p id)))
    (error "Invalid protocol item identity"))
  (let ((record
         (ende-tool-store--call-with-database
          nil
          (lambda (database)
            (car (sqlite-select
                  database
                  "SELECT provider, kind, payload FROM protocol_items WHERE id = ?"
                  (vector id))))
          filename)))
    (when record
      (let ((stored-provider (nth 0 record))
            (stored-kind (nth 1 record))
            (payload (nth 2 record)))
        (let ((item
               (condition-case error-data
                   (json-parse-string payload :object-type 'hash-table
                                      :array-type 'array
                                      :null-object nil :false-object json-false)
                 (error
                  (error "Malformed protocol item %s: %s"
                         id (error-message-string error-data))))))
          (unless (hash-table-p item)
            (error "Malformed protocol item %s" id))
          (list :provider stored-provider :kind stored-kind :item item))))))

(defun ende-tool-store-load-opaque (id &optional provider kind filename)
  "Load opaque ID from FILENAME, checking optional PROVIDER and KIND.
Host-owned records are never provider opaque items.  Return nil if absent."
  (when-let* ((record (ende-tool-store--load-protocol-item id filename)))
    (unless (and (member (plist-get record :provider)
                         '("openai-responses" "anthropic-messages"))
                 (or (null provider) (equal provider (plist-get record :provider)))
                 (or (null kind) (equal kind (plist-get record :kind))))
      (error "Opaque protocol item metadata does not match item %s" id))
    (plist-get record :item)))

(defun ende-tool-store-save-reasoning (request-id response-id text filename)
  "Store DeepSeek's exact TEXT for REQUEST-ID and RESPONSE-ID in FILENAME."
  (unless (and (stringp request-id) (not (string-empty-p request-id))
               (stringp response-id) (not (string-empty-p response-id)) (stringp text))
    (error "Invalid native reasoning record"))
  (ende-tool-store--save-protocol-item
   "deepseek" "reasoning_content"
   (list :request_id request-id :response_id response-id :reasoning_content text) filename))

(defun ende-tool-store-load-reasoning (id request-id response-id filename)
  "Read reasoning ID in FILENAME if its owner, REQUEST-ID and RESPONSE-ID match."
  (when-let* ((record (ende-tool-store--load-protocol-item id filename))
              ((equal (plist-get record :provider) "deepseek"))
              ((equal (plist-get record :kind) "reasoning_content"))
              (item (plist-get record :item))
              ((and (stringp request-id) (equal request-id (gethash "request_id" item))))
              ((and (stringp response-id) (equal response-id (gethash "response_id" item))))
              (text (gethash "reasoning_content" item)) ((stringp text)))
    text))

(defun ende-tool-store--validate-host-text (item request-id question-id)
  "Validate a host text ITEM against REQUEST-ID and QUESTION-ID."
  (unless (and (hash-table-p item) (= (hash-table-count item) 3)
               (cl-every (lambda (id)
                           (and (stringp id) (not (string-empty-p id))
                                (not (string-match-p "[[:cntrl:]]" id))))
                         (list request-id question-id))
               (equal (gethash "request_id" item) request-id)
               (equal (gethash "question_id" item) question-id)
               (stringp (gethash "text" item)))
    (error "Malformed or mismatched host text record"))
  item)

(defun ende-tool-store--save-host-text (kind request-id question-id text filename)
  "Store immutable host TEXT of KIND for REQUEST-ID and QUESTION-ID in FILENAME."
  (let ((item (make-hash-table :test #'equal)))
    (puthash "request_id" request-id item)
    (puthash "question_id" question-id item)
    (puthash "text" text item)
    (ende-tool-store--validate-host-text item request-id question-id)
    (ende-tool-store--save-protocol-item "ende" kind item filename)))

(defun ende-tool-store-save-capabilities (request-id question-id text &optional filename)
  "Store exact capability TEXT for REQUEST-ID and QUESTION-ID in FILENAME."
  (ende-tool-store--save-host-text "capabilities" request-id question-id text filename))

(defun ende-tool-store-save-skills (request-id question-id text &optional filename)
  "Store exact skill TEXT for REQUEST-ID and QUESTION-ID in FILENAME."
  (ende-tool-store--save-host-text "skills" request-id question-id text filename))

(defun ende-tool-store-load-host-text (kind id request-id question-id &optional filename)
  "Read KIND's exact text for ID, REQUEST-ID and QUESTION-ID in FILENAME.
Missing, mismatched or corrupt host records are replay errors."
  (let ((record (ende-tool-store--load-protocol-item id filename)))
    (unless (and record (member kind '("capabilities" "skills"))
                 (equal (plist-get record :provider) "ende") (equal (plist-get record :kind) kind))
      (error "Missing or mismatched host %s item %s" kind id))
    (gethash "text" (ende-tool-store--validate-host-text
                     (plist-get record :item) request-id question-id))))

(defun ende-tool-store-load-capabilities (id request-id question-id &optional filename)
  "Read exact capability text for ID, REQUEST-ID and QUESTION-ID in FILENAME."
  (ende-tool-store-load-host-text "capabilities" id request-id question-id filename))

(defun ende-tool-store--footprint ()
  "Return the configured filename and existing database files with sizes."
  (let* ((filename (ende-tool-store--filename))
         (files (cl-remove-if-not
                 #'file-exists-p
                 (ende-file-sqlite-files filename))))
    (list filename
          (mapcar (lambda (file)
                    (cons file (file-attribute-size (file-attributes file))))
                  files))))

;;;###autoload
(defun ende-tool-store-size ()
  "Report the tool payload database's on-disk footprint, including sidecars."
  (interactive)
  (pcase-let* ((`(,filename ,files) (ende-tool-store--footprint)))
    (if (not (file-exists-p filename))
        (let ((sidecars
               (cl-remove-if (lambda (entry) (equal (car entry) filename))
                             files)))
          (message "Tool payload database does not exist: %s%s"
                   filename
                   (if sidecars
                       (concat "; sidecars: "
                               (mapconcat
                                (lambda (entry)
                                  (format "%s (%s bytes)"
                                          (car entry) (cdr entry)))
                                sidecars ", "))
                     ""))
          nil)
      (let ((bytes (apply #'+ (mapcar #'cdr files))))
        (message "Tool payload database %s: %s across %s"
                 filename bytes
                 (mapconcat (lambda (entry)
                              (format "%s (%s bytes)" (car entry) (cdr entry)))
                            files ", "))
        bytes))))

(defun ende-tool-store--job-file (job)
  "Return live root JOB's pinned store or its expected chat destination.
Refuse an unknown chat destination rather than risk purging an active store."
  (when (memq (ende-job-type job) '(chat chat-compact agent))
    (or (plist-get (ende-job-instruction job) :tool-store-file)
        (unless (eq (ende-job-type job) 'agent)
          (let ((target (ende-job-target job)))
            (unless (ende-target-live-p target)
              (user-error "Cannot determine tool payload database for active Ende job %s"
                          (ende-job-id job)))
            (with-current-buffer (ende-target-buffer target)
              (ende-tool-store--filename)))))))

;;;###autoload
(defun ende-tool-store-purge ()
  "Confirm and delete the current buffer's tool database and SQLite sidecars."
  (interactive)
  (let ((filename (ende-tool-store--filename)))
    (when (yes-or-no-p
           (format "Permanently purge tool payload database %s and its SQLite auxiliary files? "
                   filename))
      (when (cl-some
             (lambda (job)
               (cl-loop for file in (list (ende-tool-store--job-file job)
                                          (when-let* ((state (ende-job-swarm job))) (gethash :store-file state)))
                        thereis (and file (or (equal filename file) (file-equal-p filename file)))))
             (ende-job-family-roots))
        (user-error "An active Ende job is using tool payload database %s" filename))
      (ende-file-protect-sqlite filename)
      (let ((exists (file-exists-p filename))
            removed)
        (dolist (file (ende-file-sqlite-files filename))
          (when (file-exists-p file)
            (delete-file file)
            (setq removed t)))
        (if exists
            (message "Purged tool payload database and SQLite auxiliary files: %s"
                     filename)
          (message "Tool payload database does not exist: %s%s"
                   filename (if removed "; removed SQLite auxiliary files" "")))))))

(defun ende-tool-store--new-execution-id ()
  "Return a fresh Ende-generated ID, unique across local Emacs processes."
  (format "ende-%s-%s"
          (emacs-pid)
          (secure-hash
           'sha256
           (format "%s:%s:%s:%s:%s:%s"
                   (system-name) (emacs-pid) (current-time) (random)
                   (cl-incf ende-tool-store--next-id)
                   (make-temp-name "ende-tool-")))))

(provide 'ende-tool-store)

;;; ende-tool-store.el ends here
