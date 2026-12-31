;;; ende-analytics.el --- Rebuildable activity analysis -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Batch-only projection.  The archive is attached read-only; the analytics
;; file contains measurements and references, never prompt or reply bodies.
;;; Code:

(require 'ende-recorder)
(require 'ende-archive-query)
(require 'ende-compact)

(defconst ende-analytics--application-id #x454e4441) ; ENDA
(defconst ende-analytics--version 1)

(defun ende-analytics--scan (db label sql count function)
  "Stream SQL rows from DB to FUNCTION; verify COUNT and report LABEL."
  (message "Ende analytics: %s (%d)..." label count)
  (let ((rows (sqlite-select db sql nil 'set)) (n 0) (last (float-time)))
    (unwind-protect
        (while-let ((row (sqlite-next rows)))
          (funcall function row)
          (cl-incf n)
          (when (> (- (float-time) last) 5)
            (message "Ende analytics: %s %d/%d" label n count)
            (setq last (float-time))))
      (sqlite-finalize rows))
    (unless (= n count) (error "Incomplete analytics scan: %s %d/%d" label n count))))

(defun ende-analytics--plist (bytes)
  "Read only recorder-printed plist data from BYTES, never evaluate it.
Unprintable provider objects leave the corresponding measurements unknown."
  (when (and (stringp bytes) (string-prefix-p "(:" bytes))
    (let ((read-circle nil) (read-symbol-shorthands nil))
      (condition-case nil (read (decode-coding-string bytes 'utf-8-unix)) (error nil)))))

(defun ende-analytics--label (value)
  "Keep scalar labels only, not arbitrary objects."
  (cond ((stringp value) value) ((and value (symbolp value)) (symbol-name value))))

(defun ende-analytics--profiles (db)
  "Decode each distinct settings blob once and measure accepted responses in DB."
  (pcase-dolist (`(,id ,hash) (sqlite-select db "SELECT id,settings FROM configurations"))
    (let* ((bytes (caar (sqlite-select db "SELECT bytes FROM archive.blobs WHERE hash=?" (vector hash))))
           (profile (ende-analytics--plist bytes)))
      (sqlite-execute db "UPDATE configurations SET model=?,service=?,api=?,transport=?,effort=? WHERE id=?"
                      (append (mapcar (lambda (k) (ende-analytics--label (plist-get profile k)))
                                      '(:model :service :api :transport :reasoning-effort)) (list id)))
      (seq-doseq (schema (plist-get profile :tool-definitions))
        (when-let* (((listp schema)) (function (alist-get :function schema)) ((listp function))
                    (name (alist-get :name function)) ((stringp name)))
          (sqlite-execute db "INSERT OR IGNORE INTO schemas VALUES(?,?)" (vector id name))))))
  (ende-analytics--scan
   db "accepted responses"
   "SELECT a.rowid,c.api,(SELECT bytes FROM archive.blobs WHERE hash=a.result)
      FROM archive.attempts a JOIN requests q ON q.id=(SELECT rowid FROM archive.requests WHERE id=a.request)
      LEFT JOIN configurations c ON c.id=q.config WHERE a.result IS NOT NULL"
   (caar (sqlite-select db "SELECT count(*) FROM archive.attempts WHERE result IS NOT NULL"))
   (pcase-lambda (`(,attempt ,api ,bytes))
     (let* ((value (ende-analytics--plist bytes)) (usage (plist-get value :usage))
            (counts (ende--usage-token-counts usage)) (messages (equal api "anthropic-messages")))
       (when usage
         (sqlite-execute db "INSERT INTO usage VALUES(?,?,?,?,?,?,?)"
                         (vector attempt (ende-analytics--label (plist-get value :model))
                                 (ende-analytics--label (plist-get value :provider))
                                 (if messages (ende-compact-input-tokens usage 'anthropic-messages) (plist-get counts :input))
                                 (plist-get counts :output)
                                 (if messages (ende--usage-number usage :cache_read_input_tokens) (plist-get counts :cached))
                                 (plist-get counts :cache-write))))))))

(defun ende-analytics--json (bytes)
  "Decode UTF-8 JSON BYTES, leaving non-JSON observations unknown."
  (when bytes
    (condition-case nil (ende-protocol-json-read-string (decode-coding-string bytes 'utf-8-unix))
      (json-error nil))))

(defun ende-analytics--category (text)
  "Classify a recorded failure by stable diagnostics, never store TEXT."
  (let ((case-fold-search t) (text (if (stringp text) text "")))
    (cond ((string-match-p "anchor was not found\\|anchor matches\\|patch hunk" text) "edit_context")
          ((string-match-p "not authorized\\|not allowed\\|permission denied" text) "permission")
          ((string-match-p "unknown tool\\|not enabled\\|unavailable tool" text) "unavailable")
          ((string-match-p "expected_version\\|version changed\\|stale\\|expected_digest" text) "stale_input")
          ((string-match-p "byte limit\\|too large" text) "size_limit")
          ((string-match-p "no such file\\|file does not exist" text) "missing_file")
          ((string-match-p "timed out\\|timeout" text) "timeout")
          ((string-match-p "rate limit\\|HTTP 429" text) "rate_limit")
          (t "other"))))

(defun ende-analytics--files (db call name args result)
  "Index paths and observed ranges for CALL of NAME with ARGS and RESULT in DB."
  (cl-flet ((record (entry fallback)
              (when-let* ((path (or (ende-protocol-json-get "path" entry) fallback)) ((stringp path)))
                (sqlite-execute db "INSERT INTO file_access VALUES(?,?,?,?,?,?,?)"
                                (append (list call path (or (ende-analytics--label (ende-protocol-json-get "operation" entry)) name)
                                              (ende-analytics--label (ende-protocol-json-get "source_version" entry)))
                                        (mapcar (lambda (key)
                                                  (let ((n (ende-protocol-json-get key entry))) (and (natnump n) n)))
                                                '("start_line" "char_offset" "end_line")))))))
    (cond ((member name '("read_file" "file_info" "edit_file" "create_file" "delete_file" "copy_from_sandbox"))
           (record result (ende-protocol-json-get (if (equal name "copy_from_sandbox") "destination" "path") args)))
          ((member name '("apply_patch" "accept_changes"))
           (when-let* ((files (ende-protocol-json-get "files" result)) ((vectorp files)))
             (seq-doseq (entry files) (record entry nil)))))))

(defun ende-analytics--boolean (value)
  "Map a JSON boolean VALUE to a nullable SQL integer."
  (pcase value ('t 1) (:false 0)))

(defun ende-analytics--tools (db version)
  "Measure each execution once in DB for archive VERSION."
  (sqlite-execute db (if (= version 1)
                         "CREATE TEMP VIEW argument_keys AS SELECT hash,hash AS id FROM archive.blobs"
                       "CREATE TEMP VIEW argument_keys AS SELECT hash,id FROM archive.manifests"))
  (ende-analytics--scan
   db "tool executions"
   "SELECT t.rowid,t.id,a.rowid,q.agent,t.name,t.started,t.finished,t.status,k.id,
           (SELECT bytes FROM archive.blobs WHERE hash=t.arguments),
           (SELECT bytes FROM archive.blobs WHERE hash=t.result),
           (SELECT bytes FROM archive.blobs WHERE hash=t.error)
      FROM archive.tools t JOIN archive.attempts a ON a.id=t.attempt
      JOIN attempts x ON x.id=a.rowid JOIN requests q ON q.id=x.request JOIN argument_keys k ON k.hash=t.arguments"
   (caar (sqlite-select db "SELECT count(*) FROM archive.tools"))
   (pcase-lambda (`(,id ,execution ,attempt ,agent ,name ,start ,end ,status ,key ,args ,bytes ,error-bytes))
     (let* ((reply (ende-analytics--json bytes)) (result (ende-protocol-json-get "result" reply))
            (ok (ende-analytics--boolean (ende-protocol-json-get "ok" reply)))
            (command (member name '("run_host_command" "run_sandbox_command")))
            (code (and command (ende-protocol-json-get "exit_code" result)))
            (exit (and (integerp code) code))
            (operation (and command (if exit (if (zerop exit) 1 0)
                                      (ende-analytics--boolean (ende-protocol-json-get "process_ok" result)))))
            (truncated (cl-loop for key in '("truncated" "stdout_truncated" "stderr_truncated")
                                for flag = (ende-analytics--boolean (ende-protocol-json-get key result))
                                when flag collect flag))
            (source (cond ((equal status "failed") "tool") ((eq ok 0) "reply") ((eq operation 0) "process"))))
       (sqlite-execute db "INSERT INTO tool_calls VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
                       (vector id execution attempt agent name start end status key (length args) (and bytes (length bytes))
                               ok exit operation (and truncated (apply #'max truncated))))
       (ende-analytics--files db id name (ende-analytics--json args) result)
       (when source
         (sqlite-execute db "INSERT INTO errors VALUES(?,?,?,?)"
                         (vector attempt id source
                                 (if (equal source "process") "command_failed"
                                   (ende-analytics--category (or (ende-protocol-json-get "error" reply) error-bytes)))))))))
  (ende-analytics--scan
   db "failed provider attempts"
   "SELECT a.rowid,(SELECT bytes FROM archive.blobs WHERE hash=a.error) FROM archive.attempts a WHERE a.status='failed'"
   (caar (sqlite-select db "SELECT count(*) FROM attempts WHERE status='failed'"))
   (pcase-lambda (`(,attempt ,reason))
     (sqlite-execute db "INSERT INTO errors VALUES(?,NULL,'provider',?)"
                     (vector attempt (ende-analytics--category reason))))))

(defun ende-analytics--outputs (bytes api pending)
  "Return unambiguous text results in sent BYTES for API and PENDING IDs."
  (let ((body (ende-analytics--json bytes)) (outputs (make-hash-table :test #'equal)))
    (when (hash-table-p body)
      (condition-case nil
          (ende-protocol-map-tool-results
           body (intern-soft api)
           (lambda (id content)
             (when (gethash id pending)
               (puthash id (if (or (gethash id outputs) (not (stringp content))) :unknown content) outputs)))
           (lambda (value) (and (vectorp value) value)))
        (wrong-type-argument (clrhash outputs))))
    outputs))

(defun ende-analytics--delivery (db)
  "Find first proven local sends in DB, not preparation or remote acceptance.
Keep at most one agent's pending IDs and one decoded send in memory."
  (let ((pending (make-hash-table :test #'equal)) current)
    (ende-analytics--scan
     db "tool result sends"
     "SELECT agent,ordinal,attempt,seq,sent,api,payload FROM wires ORDER BY agent,seq"
     (caar (sqlite-select db "SELECT count(*) FROM wires"))
     (pcase-lambda (`(,agent ,ordinal ,attempt ,seq ,sent ,api ,payload))
       (unless (eq current agent)
         (setq current agent)
         (clrhash pending)
         (dolist (row (sqlite-select db "SELECT provider_id,call,ordinal,finished,result FROM candidates WHERE agent=?"
                                     (vector agent)))
           (puthash (car row) (cdr row) pending)))
       (unless (hash-table-empty-p pending)
         (let ((bytes (caar (sqlite-select db "SELECT bytes FROM archive.blobs WHERE hash=?" (vector payload)))))
           (maphash
            (lambda (id content)
              (pcase-let ((`(,call ,source ,finished ,hash) (gethash id pending)))
                (when (and (> ordinal source) (>= sent finished) (stringp content)
                           (equal hash (secure-hash 'sha256 (encode-coding-string content 'utf-8-unix))))
                  (sqlite-execute db "INSERT INTO deliveries VALUES(?,?,?,?)" (vector call attempt seq sent))
                  (remhash id pending))))
            (ende-analytics--outputs bytes api pending))))))))

(defun ende-analytics--project (db file)
  "Project one snapshot of FILE into the private main schema of DB."
  (let ((version (caar (sqlite-select db "PRAGMA archive.user_version"))))
    (message "Ende analytics: grouping runs, requests and transport attempts...")
    (sqlite-execute db (format "PRAGMA main.application_id=%d" ende-analytics--application-id))
    (sqlite-execute db (format "PRAGMA main.user_version=%d" ende-analytics--version))
    (sqlite-execute db (if (= version 3)
                           "CREATE TEMP VIEW context AS SELECT * FROM archive.run_context"
                         "CREATE TEMP TABLE context(run TEXT PRIMARY KEY, conversation, question, org_request, role, project)"))
    (sqlite-execute-batch db (with-temp-buffer
                               (insert-file-contents (expand-file-name "ende-analytics.sql" ende-archive-directory))
                               (buffer-string)))
    (sqlite-execute db "INSERT INTO origin VALUES(?,?,?)" (vector file version (float-time)))
    (unless (equal (sqlite-select db "SELECT count(*) FROM agents WHERE task IS NULL") '((0)))
      (error "Unresolved agent ancestry in activity archive"))
    (when (= version 3)
      (sqlite-execute db "INSERT INTO interventions
                            SELECT g.seq,r.rowid,g.after_ordinal,g.time,m.size FROM archive.guidance g
                              JOIN archive.runs r ON r.id=g.run JOIN archive.manifests m ON m.hash=g.payload"))
    (ende-analytics--profiles db)
    (ende-analytics--tools db version)
    (ende-analytics--delivery db)
    (unless (equal (sqlite-select db "PRAGMA main.quick_check") '(("ok")))
      (error "Invalid analytics database"))))

(defun ende-analytics--target (path file)
  "Require a new PATH or our closed analytics output for FILE."
  (ende-file-protect-sqlite path nil t)
  (when (cl-some #'file-exists-p (cdr (ende-file-sqlite-files path)))
    (user-error "Close the analytics database and check its sidecars: %s" path))
  (when (file-exists-p path)
    (let ((db (sqlite-open)))
      (unwind-protect
          (progn
            (sqlite-execute db "PRAGMA trusted_schema=OFF")
            (ende-archive-attach db path)
            (unless (and (equal (sqlite-select db "PRAGMA archive.application_id") (list (list ende-analytics--application-id)))
                         (equal (sqlite-select db "SELECT archive FROM archive.origin") (list (list file))))
              (user-error "Refusing to replace unrelated file: %s" path)))
        (sqlite-close db)))
    (let ((attrs (file-attributes path)))
      (list (file-attribute-inode-number attrs) (file-attribute-modification-time attrs)))))

(defun ende-analytics--file (file)
  "Return the analytics path for absolute archive FILE."
  (concat file ".analytics.sqlite3"))

(defun ende-analytics-rebuild (file &optional directory)
  "Build FILE.analytics.sqlite3 from one read-only snapshot of archive FILE.
Stage beside FILE or in a private DIRECTORY on the same filesystem.
A failed build leaves the last published database intact.  Return its path."
  (unless noninteractive (user-error "Build activity analytics in batch Emacs"))
  (setq file (ende-recorder-checked-file file))
  (let* ((path (ende-analytics--file file))
         (previous (ende-analytics--target path file))
         (build (lambda (stage)
                  (ende-recorder-read-snapshot file (lambda (db) (ende-analytics--project db file)) stage))))
    (with-file-modes #o700
      (if (not previous) (ende-file-publish-new path build directory)
        (let ((stage (make-temp-file (expand-file-name ".ende-analytics-" (or directory (file-name-directory path))))))
          (unwind-protect
              (progn
                (funcall build stage)
                (unless (equal previous (ende-analytics--target path file))
                  (error "Analytics output changed during rebuild"))
                (rename-file stage path t))
            (when (file-exists-p stage) (delete-file stage))))))
    path))

(defun ende-analytics-query (file sql params refresh-directory)
  "Run SQL with bound PARAMS on archive FILE and its latest analytics.
If given, stage a rebuild in REFRESH-DIRECTORY before querying.  Otherwise
an absent projection leaves the live archive available on its own."
  (let ((path (if refresh-directory (ende-analytics-rebuild file refresh-directory)
                (ende-analytics--file (expand-file-name file)))))
    (ende-file-protect-sqlite path nil t)
    (json-parse-string
     (ende-archive-query file sql params
                         (when (file-exists-p path)
                           (list :file path :application_id ende-analytics--application-id
                                 :version ende-analytics--version)))
     :object-type 'plist :null-object nil)))

(defun ende-analytics-batch ()
  "Rebuild local analytics for the explicit ARCHIVE supplied to make."
  (let ((file (getenv "ARCHIVE")))
    (unless (and file (not (string-empty-p file))) (user-error "Set ARCHIVE to a private local Ende archive"))
    (message "Ende analytics: published %s" (ende-analytics-rebuild file))))

(provide 'ende-analytics)
;;; ende-analytics.el ends here
