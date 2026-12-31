;;; ende-archive-migrate.el --- Offline activity archive conversion -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Run in a separate batch Emacs with all recorder clients stopped.  Only
;; the explicit switch step publishes at the original name, retaining v1.
;;; Code:

(require 'ende-recorder)

(defconst ende-archive-migrate--tables
  '(("runs") ("requests") ("attempts") ("submissions") ("tools") ("events")
    ("messages" "request" "direction" "ordinal") ("attachments" "request" "message" "part"))
  "Tables with their WITHOUT ROWID keys, if any.")

(defun ende-archive-migrate--scalar (db sql &optional params)
  "Require exactly one scalar result from SQL on DB with PARAMS.
In particular, never accept an empty result on a SQLite stepping error."
  (pcase (sqlite-select db sql params)
    (`((,value)) value)
    (_ (error "Archive migration query failed: %s" sql))))

(defun ende-archive-migrate--closed (file &optional version)
  "Require a private, checkpointed FILE, optionally an archive at VERSION."
  (ende-file-protect-sqlite file nil t)
  (when version
    (ende-recorder--check-header file (list version))
    ;; Killing the guard can leave an empty WAL and shared memory.  Let
    ;; SQLite clean up on last close; never unlink or replay a source WAL.
    (let ((wal (file-attributes (concat file "-wal"))))
      (when (and wal (zerop (file-attribute-size wal))
                 (not (file-exists-p (concat file "-journal"))))
        (let ((db (sqlite-open file)))
          (unwind-protect
              (progn
                (sqlite-execute db "PRAGMA trusted_schema=OFF")
                (ende-archive-migrate--scalar db "PRAGMA user_version"))
            (sqlite-close db))))))
  (when (cl-some #'file-exists-p (cdr (ende-file-sqlite-files file)))
    (user-error "Close and checkpoint %s first; never discard SQLite sidecars" file)))

(defun ende-archive-migrate--identity (file)
  "Identify a closed FILE across interrupted batch invocations."
  (let ((a (file-attributes file 'integer)))
    (list (file-attribute-device-number a) (file-attribute-inode-number a)
          (file-attribute-size a) (file-attribute-modification-time a))))

(defun ende-archive-migrate--check (db schema version)
  "Check the identity, integrity and relationships of SCHEMA in DB at VERSION."
  (let ((label (if (= version 1) "source" "target")) (start (float-time)))
    (message "Ende archive: checking %s SQLite integrity (no ETA)..." label)
    (unless (and (= (ende-archive-migrate--scalar db (format "PRAGMA %s.application_id" schema))
                    ende-recorder--application-id)
                 (= (ende-archive-migrate--scalar db (format "PRAGMA %s.user_version" schema)) version)
                 (equal (sqlite-select db (format "PRAGMA %s.integrity_check" schema)) '(("ok"))))
      (error "Invalid Ende archive: %s" schema))
    (message "Ende archive: checking %s foreign keys (no ETA)..." label)
    (unless (zerop (ende-archive-migrate--scalar db "SELECT count(*) FROM pragma_foreign_key_check(NULL,?)"
                                                (vector schema)))
      (error "Invalid Ende archive foreign keys: %s" schema))
    (message "Ende archive: %s checks passed (%s)" label (ende-format-offset (- (float-time) start)))))

(defun ende-archive-migrate--counts (db)
  "Count the locked source rows on DB once for both progress and verification."
  (message "Ende archive: counting source rows (no ETA)...")
  (mapcar (lambda (table)
            (cons table (ende-archive-migrate--scalar db (format "SELECT count(*) FROM archive.%s" table))))
          (cons "blobs" (mapcar #'car ende-archive-migrate--tables))))

(defun ende-archive-migrate--report (label total done new elapsed)
  "Report DONE of TOTAL for LABEL, at NEW rows per ELAPSED seconds."
  (let ((rate (and (> new 0) (> elapsed 0) (/ (float new) elapsed)))
        ;; Don't round the last unfinished page up to 100%.
        (percent (if (zerop total) "empty" (format "%.1f%%" (/ (floor (* 1000 done) total) 10.0)))))
    (message "Ende archive: %s: %d/%d (%s), elapsed %s, %s"
             label done total percent (ende-format-offset elapsed)
             (cond ((= done total) "done")
                   ((not rate) "phase ETA pending")
                   (t (format "%.1f rows/s, phase ETA %s" rate
                              (ende-format-offset (ceiling (/ (- total done) rate)))))))))

(defun ende-archive-migrate--progress (label total initial)
  "Report INITIAL of TOTAL rows in LABEL and return a cumulative progress function.
Estimate time for this phase only, excluding work from previous invocations."
  (let* ((start (float-time)) (last start))
    (ende-archive-migrate--report label total initial 0 0)
    (lambda (done)
      (let ((now (float-time)))
        (when (or (= done total) (>= (- now last) 5))
          (setq last now)
          (ende-archive-migrate--report label total done (- done initial) (- now start)))))))

(defun ende-archive-migrate--stage (file fingerprint)
  "Publish private staging FILE bound to source FINGERPRINT."
  (ende-archive-migrate--closed file)
  (ende-file-publish-new
   file (lambda (path)
          (ende-recorder--initialize path 2)
          (let ((db (sqlite-open path)))
            (unwind-protect
                (with-sqlite-transaction db
                  ;; A partial copy is neither readable nor writable as v2.
                  (sqlite-execute db "PRAGMA user_version=0")
                  (sqlite-execute db "CREATE TABLE migration(source TEXT NOT NULL)")
                  (sqlite-execute db "INSERT INTO migration VALUES(?)" (vector fingerprint)))
              (sqlite-close db)))
          (ende-archive-migrate--closed path))))

(defun ende-archive-migrate--import (db)
  "Import the next hash range in an open transaction on DB."
  (ende-archive-migrate--scalar db "SELECT ende_import(coalesce((SELECT max(hash) FROM manifests),''))"))

(defun ende-archive-migrate--page (db)
  "Commit the next hash range in DB, returning its row count."
  (with-sqlite-transaction db (ende-archive-migrate--import db)))

(defun ende-archive-migrate--columns (db table)
  "Return the validated ordered column names for TABLE in DB."
  (let* ((query (format "PRAGMA %%s.table_info(%s)" table))
         (info (sqlite-select db (format query "main")))
         (names (mapcar #'cadr info)))
    (unless (and names (equal info (sqlite-select db (format query "archive")))
                 (cl-every (lambda (name) (string-match-p "\\`[a-z_]+\\'" name)) names))
      (error "Unexpected archive schema: %s" table))
    names))

(defun ende-archive-migrate--copy-table (db table keys total)
  "Copy TOTAL rows of TABLE in DB, preserving KEYS and every implicit rowid."
  (let* ((columns (ende-archive-migrate--columns db table))
         (done (ende-archive-migrate--scalar db (format "SELECT count(*) FROM main.%s" table)))
         (report (ende-archive-migrate--progress (concat "copy " table) total done))
         (fields (string-join (if (or keys (equal table "events")) columns (cons "rowid" columns)) ","))
         (order (or keys '("rowid"))) (key (string-join order ","))
         (last-key (format "SELECT %s FROM main.%s ORDER BY %s DESC LIMIT 1"
                           key table (string-join order " DESC,")))
         (after (format "WHERE (%s)>(%s)" key (string-join (make-list (length order) "?") ",")))
         (insert (format "INSERT INTO main.%s(%s) SELECT %s FROM archive.%s %%s ORDER BY %s LIMIT 16384"
                         table fields fields table key))
         last n)
    (while (progn
             (setq last (car (sqlite-select db last-key))
                   n (with-sqlite-transaction db
                       (sqlite-execute db (format insert (if last after "")) (vconcat last))
                       (ende-archive-migrate--scalar db "SELECT changes()")))
             (when (> n 0) (funcall report (cl-incf done n)))
             (= n 16384)))))

(defun ende-archive-migrate--copy (db fingerprint)
  "Resume the copy into DB for FINGERPRINT and return source row counts."
  (unless (equal (ende-archive-migrate--scalar db "SELECT source FROM migration") fingerprint)
    (error "Source changed since migration started; preserve and inspect the partial file"))
  ;; Runs can refer back to tools.  Check all relationships before sealing.
  (sqlite-execute db "PRAGMA foreign_keys=OFF")
  (let* ((counts (ende-archive-migrate--counts db))
         (done (ende-archive-migrate--scalar db "SELECT count(*) FROM manifests"))
         (report (ende-archive-migrate--progress "copy payloads" (cdr (assoc "blobs" counts)) done)) n)
    (while (> (setq n (ende-archive-migrate--page db)) 0)
      (funcall report (cl-incf done n)))
    (pcase-dolist (`(,table . ,keys) ende-archive-migrate--tables)
      (ende-archive-migrate--copy-table db table keys (cdr (assoc table counts))))
    counts))

(defun ende-archive-migrate--compare (db table count match)
  "Require both target and MATCH counts for TABLE in DB to equal source COUNT."
  (unless (= count (ende-archive-migrate--scalar db (format "SELECT count(*) FROM main.%s" table))
             (ende-archive-migrate--scalar
              db (format "SELECT count(*) FROM archive.%s a JOIN main.%s b ON %s" table table match)))
    (error "Ende archive verification failed for %s" table))
  (message "Ende archive: verified %d %s" count table))

(defun ende-archive-migrate--verify (db version counts)
  "Compare every logical row in DB using source COUNTS before sealing VERSION."
  (ende-archive-migrate--check db "main" version)
  ;; Reading b.bytes checks length and SHA-256; IS compares the original
  ;; binary bytes too.  A failed decoder cannot produce the aggregate row.
  (ende-archive-migrate--compare db "blobs" (cdr (assoc "blobs" counts)) "a.hash=b.hash AND a.bytes IS b.bytes")
  (pcase-dolist (`(,table . ,keys) ende-archive-migrate--tables)
    (let ((columns (ende-archive-migrate--columns db table)))
      (ende-archive-migrate--compare
       db table (cdr (assoc table counts))
       (mapconcat (lambda (name)
                    (format "a.%s IS b.%s AND typeof(a.%s)=typeof(b.%s)" name name name name))
                  (if keys columns (cons "rowid" columns)) " AND ")))))

(defun ende-archive-migrate--convert (source target fingerprint switch)
  "Copy SOURCE or recheck TARGET before SWITCH, guarding FINGERPRINT."
  (unless (file-exists-p target)
    (if switch (user-error "Prepare the verified .v2 archive before switching")
      (ende-archive-migrate--stage target fingerprint)))
  (ende-file-protect-sqlite target nil t)
  (ende-recorder--check-header target (if switch '(2) '(0 2)))
  (let ((db (ende-archive-open target nil (not switch))))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA trusted_schema=OFF")
          (sqlite-execute db "PRAGMA main.locking_mode=EXCLUSIVE")
          (ende-archive-attach db source)
          (let ((version (ende-archive-migrate--scalar db "PRAGMA main.user_version")))
            (unless (and (= (ende-archive-migrate--scalar db "PRAGMA main.application_id") ende-recorder--application-id)
                         (or (= version 2) (and (not switch) (zerop version))))
              (error "Not an Ende migration target"))
            (let ((counts (if (zerop version) (ende-archive-migrate--copy db fingerprint)
                            (ende-archive-migrate--counts db))))
              (ende-archive-migrate--verify db version counts))
            (when (zerop version)
              (with-sqlite-transaction db
                (sqlite-execute db "DROP TABLE migration")
                (sqlite-execute db "PRAGMA main.user_version=2")))))
      (sqlite-close db))))

(defun ende-archive-migrate--source (file)
  "Validate the offline batch context and return absolute v1 FILE."
  (when (or (not noninteractive) ende-dev-recording-enabled ende-recorder--pending)
    (user-error "Run offline in a fresh batch Emacs with all recorders stopped"))
  (setq file (expand-file-name file))
  (ende-archive-migrate--closed file 1)
  file)

(defconst ende-archive-migrate--roles
  '(("logical requests" ("attempts" "logical"))
    ("additional prepared bodies" ("attempts" "prepared"))
    ("attachments" ("attachments" "payload"))
    ("tool I/O" ("tools" "arguments" "result" "error"))
    ("messages and replies" ("messages" "payload" "content") ("attempts" "result"))
    ("settings and errors" ("requests" "settings") ("attempts" "error")))
  "First reference class wins for payloads shared across multiple roles.
The remainder covers event-only and unreferenced blobs; no need to build
an index of every received streaming fragment.")

(defun ende-archive-migrate--breakdown (db total)
  "Attribute TOTAL unique v1 payload bytes on DB, never counting a hash twice."
  (sqlite-execute db "CREATE TEMP TABLE roles(hash TEXT PRIMARY KEY, role TEXT NOT NULL) WITHOUT ROWID")
  (let ((rest total) breakdown)
    (pcase-dolist (`(,role . ,sources) ende-archive-migrate--roles)
      (pcase-dolist (`(,table . ,columns) sources)
        (dolist (column columns)
          (sqlite-execute db (format "INSERT OR IGNORE INTO temp.roles
                                       SELECT %s,? FROM archive.%s WHERE %s IS NOT NULL" column table column)
                          (vector role))))
      ;; Drive the lookup by the smaller hash set, not the whole archive.
      (let ((bytes (ende-archive-migrate--scalar
                    db "SELECT coalesce(sum(length(b.bytes)),0) FROM temp.roles r
                         CROSS JOIN archive.blobs b ON b.hash=r.hash WHERE r.role=?" (vector role))))
        (push (cons role bytes) breakdown)
        (cl-decf rest bytes)))
    (nreverse (cons (cons "events or unreferenced" rest) breakdown))))

(defconst ende-archive-migrate--sample-limit (* 128 1024 1024))

(defun ende-archive-migrate--sequences (db)
  "Group unique request bodies on DB into windows of up to 16 requests.
A retry, or identical logical and prepared bodies, must not inflate reuse.
Leave packed small blobs, singletons and oversized windows in
the general population, not the related-request projection."
  (sqlite-execute
   db "CREATE TEMP TABLE series AS
       WITH bodies AS (
         SELECT request,logical AS hash FROM archive.attempts WHERE logical IS NOT NULL
         UNION ALL SELECT request,prepared FROM archive.attempts WHERE prepared IS NOT NULL),
       first_use AS (
         SELECT hash,min(q.rowid) AS id FROM bodies JOIN archive.requests q ON q.id=request GROUP BY hash),
       ordered AS (
         SELECT f.hash,q.run,q.ordinal,length(b.bytes) AS n,
                (dense_rank() OVER (PARTITION BY q.run ORDER BY q.ordinal)-1)/16 AS block
           FROM first_use f JOIN archive.requests q ON q.rowid=f.id
           CROSS JOIN archive.blobs b ON b.hash=f.hash WHERE length(b.bytes)>=2048),
       windows AS (
         SELECT run,block FROM ordered GROUP BY run,block
          HAVING min(ordinal)<max(ordinal) AND sum(n)<=?)
       SELECT * FROM ordered JOIN windows USING(run,block)" (vector ende-archive-migrate--sample-limit))
  (sqlite-execute db "CREATE UNIQUE INDEX temp.series_hash ON series(hash)")
  (sqlite-execute db "CREATE INDEX temp.series_window ON series(run,block)"))

(defun ende-archive-migrate--related (db)
  "Encode whole request windows in isolation on DB and measure chunk reuse."
  (ende-archive-migrate--sequences db)
  ;; Roll back the sample before the hash importer uses max(hash) as its cursor.
  (sqlite-execute db "SAVEPOINT related")
  (let ((sample 0) (rows 0) (requests 0) (windows 0))
    ;; Scatter windows by hash but keep the bodies *within* each one together.
    (pcase-dolist (`(,run ,block ,n ,count ,turns)
                   (sqlite-select db "SELECT run,block,sum(n),count(*),count(DISTINCT ordinal)
                                        FROM temp.series GROUP BY run,block ORDER BY min(hash) LIMIT 16"))
      (when (<= (+ sample n) ende-archive-migrate--sample-limit)
        (unless (= count (ende-archive-migrate--scalar
                          db "SELECT sum(ende_store(b.bytes)=s.hash) FROM temp.series s
                               CROSS JOIN archive.blobs b ON b.hash=s.hash WHERE s.run=? AND s.block=?"
                          (vector run block)))
          (error "Invalid request body in archive sample"))
        (cl-incf windows) (cl-incf requests turns) (cl-incf rows count) (cl-incf sample n)))
    (prog1
        (when (> sample 0)
          (let ((data (ende-archive-migrate--scalar db "SELECT sum(length(data)) FROM chunks"))
                ;; Count a chunk once per distinct body, not once per part.
                (separate (ende-archive-migrate--scalar
                           db "SELECT sum(length(data)) FROM (SELECT DISTINCT blob,chunk FROM parts)
                                JOIN chunks ON id=chunk")))
            (list :windows windows :requests requests :rows rows :sample sample :data data :shared (- separate data)
                  :population (ende-archive-migrate--scalar db "SELECT sum(n) FROM temp.series"))))
      (sqlite-execute db "ROLLBACK TO related")
      (sqlite-execute db "RELEASE related"))))

(defun ende-archive-migrate--projection (db related bytes sample stored)
  "Weight RELATED and hash sample chunk costs by their actual v1 BYTES.
Use the hash sample's page overhead (STORED less chunk data) for both.
Keep the hash estimate if SAMPLE is complete or lacks other payloads."
  (when (and related (< sample bytes))
    (let* ((other (- bytes (plist-get related :population)))
           (sample-other (ende-archive-migrate--scalar
                          db "SELECT coalesce(sum(size),0) FROM manifests m
                               WHERE NOT EXISTS (SELECT 1 FROM temp.series s WHERE s.hash=m.hash)")))
      (when (or (zerop other) (> sample-other 0))
        (let ((data (ende-archive-migrate--scalar db "SELECT sum(length(data)) FROM chunks"))
              (other-data (ende-archive-migrate--scalar
                           db "SELECT coalesce(sum(length(data)),0) FROM chunks WHERE id IN
                                (SELECT p.chunk FROM parts p JOIN manifests m ON m.id=p.blob
                                  WHERE NOT EXISTS (SELECT 1 FROM temp.series s WHERE s.hash=m.hash))")))
          (ceiling (+ (* (- stored data) (/ (float bytes) sample))
                      (* other-data (/ (float other) (max 1 sample-other)))
                      (* (plist-get related :data) (/ (float (plist-get related :population))
                                                     (plist-get related :sample))))))))))

(defun ende-archive-migrate--estimate (db)
  "Measure v1 payloads and sample the real importer in memory on DB."
  (pcase-let* ((`((,count ,bytes ,small ,large ,largest))
                (sqlite-select db "SELECT count(*),coalesce(sum(n),0),count(*) FILTER(WHERE n<2048),
                                   count(*) FILTER(WHERE n>=1048576),coalesce(max(n),0)
                                   FROM (SELECT length(bytes) n FROM archive.blobs)"))
               (breakdown (ende-archive-migrate--breakdown db bytes))
               (related (ende-archive-migrate--related db))
               (start (float-time))
               ;; Hash order spreads the sample across the recording history.
               ;; Stop early if a large payload takes us past the byte target.
               (sample 0)
               (rows (cl-loop repeat 8 while (< sample ende-archive-migrate--sample-limit)
                              for n = (ende-archive-migrate--import db) while (> n 0)
                              do (setq sample (ende-archive-migrate--scalar db "SELECT sum(size) FROM manifests"))
                              sum n))
               (elapsed (- (float-time) start))
               (stored (* (ende-archive-migrate--scalar db "PRAGMA main.page_size")
                          (ende-archive-migrate--scalar db "PRAGMA main.page_count")))
               (scale (if (zerop sample) 1.0 (/ (float bytes) sample)))
               (baseline (ceiling (* stored scale))))
    (when (and (> bytes 0) (zerop sample)) (error "No representative payloads in archive sample"))
    (list :count count :bytes bytes :small small :large large :largest largest :breakdown breakdown
          :rows rows :sample sample :stored stored :related related :hash-estimate baseline
          :estimated-bytes (or (ende-archive-migrate--projection db related bytes sample stored) baseline)
          :seconds (* elapsed scale))))

(defun ende-archive-inspect (file)
  "Check closed v1 FILE and estimate migration costs without staging a copy.
Measure up to eight hash-ordered pages plus up to 16 related request
windows.  Encoding time uses the hash sample and excludes disk writes,
relational copies and verification.  Allow extra room for the WAL."
  (setq file (ende-archive-migrate--source file))
  (let ((db (ende-archive-open nil nil t))
        (size (file-attribute-size (file-attributes file)))
        (free (nth 2 (file-system-info file))) report)
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA trusted_schema=OFF")
          (ende-archive-create-storage db)
          (ende-archive-attach db file)
          (with-sqlite-transaction db
            (ende-archive-migrate--check db "archive" 1)
            (setq report (ende-archive-migrate--estimate db))))
      (sqlite-close db))
    (ende-archive-migrate--closed file 1)
    (let* ((bytes (plist-get report :bytes))
           ;; Keep the original non-payload space, including page slack.
           (estimate (+ (- size bytes) (plist-get report :estimated-bytes))))
      (message "Ende v1: %d bytes; %d unique payloads (%d bytes): %d below 2 KiB, %d at least 1 MiB, largest %d"
               size (plist-get report :count) bytes (plist-get report :small)
               (plist-get report :large) (plist-get report :largest))
      (message "Unique payload bytes by first matching role (shared hashes counted once):")
      (pcase-dolist (`(,role . ,n) (plist-get report :breakdown))
        (message "  %s: %d bytes (%.1f%%)" role n (/ (* 100.0 n) (max 1 bytes))))
      (message "Hash sample: %d payloads, %d bytes to %d bytes including v2 payload indexes"
               (plist-get report :rows) (plist-get report :sample) (plist-get report :stored))
      (when-let* ((related (plist-get report :related)))
        (message "Related sample: %d windows, %d requests, %d distinct bodies, %d of %d eligible bytes"
                 (plist-get related :windows) (plist-get related :requests) (plist-get related :rows)
                 (plist-get related :sample) (plist-get related :population))
        (message "  %d chunk bytes; sharing across bodies saved %d bytes before indexes"
                 (plist-get related :data) (plist-get related :shared))
        (message "Hash-only v2 estimate: %d bytes; %s"
                 (+ (- size bytes) (plist-get report :hash-estimate))
                 (if (= (plist-get report :estimated-bytes) (plist-get report :hash-estimate))
                     "keeping hash estimate" "weighting related and other payloads separately")))
      (message "Rough v2 estimate: %d extra bytes (%+.1f%% vs v1); %s available. Allow extra space for WAL."
               estimate (* 100.0 (/ (float (- estimate size)) size))
               (if free (format "%d bytes" free) "unknown"))
      (message "Estimated encoding: %.1f s, excluding disk writes, metadata and verification"
               (plist-get report :seconds))
      report)))

(defun ende-archive-migrate (file &optional switch)
  "Convert closed v1 FILE to FILE.v2; resume FILE.v2.part after interruption.
With SWITCH, reverify FILE.v2, keep FILE.v1 as backup and replace FILE.
Stop all recording clients before either step.  Use only in batch Emacs."
  (setq file (ende-archive-migrate--source file))
  (let* ((ready (concat file ".v2")) (backup (concat file ".v1"))
         (target (if switch ready (concat ready ".part")))
         (new (if switch backup ready)))
    (ende-archive-migrate--closed new)
    (when (file-exists-p new) (user-error "Refusing to overwrite %s" new))
    (when (and switch (file-exists-p target)) (ende-archive-migrate--closed target 2))
    (with-file-modes #o700
      (let* ((identity (ende-archive-migrate--identity file))
             (guard (sqlite-open file)))
        (unwind-protect
            (progn
              (sqlite-execute guard "PRAGMA trusted_schema=OFF")
              (sqlite-execute guard "BEGIN IMMEDIATE")
              (ende-archive-migrate--check guard "main" 1)
              (unless (equal (sort (mapcar #'car (sqlite-select guard "SELECT name FROM sqlite_schema WHERE type='table'"))
                                   #'string-lessp)
                             (sort (cons "blobs" (mapcar #'car ende-archive-migrate--tables)) #'string-lessp))
                (error "Unexpected v1 archive tables"))
              (ende-archive-migrate--convert file target (prin1-to-string identity) switch))
          (sqlite-close guard))
        (dolist (path (list file target new)) (ende-archive-migrate--closed path))
        (unless (equal identity (ende-archive-migrate--identity file))
          (error "Source changed during migration"))
        (if (not switch) (rename-file target ready)
          ;; The backup link also prevents new Ende writers opening v1 in
          ;; the interval before the atomic same-directory replacement.
          (add-name-to-file file backup)
          (condition-case err (rename-file target file t)
            (file-error
             (when (file-equal-p file backup) (delete-file backup))
             (signal (car err) (cdr err)))))
        (message "Ende archive: %s at %s (%d bytes)" (if switch "switched" "verified")
                 (if switch file ready) (file-attribute-size (file-attributes (if switch file ready))))))))

(defun ende-archive-migrate-batch ()
  "Inspect, migrate or switch the archive named by the Makefile's ARCHIVE variable."
  (let ((file (getenv "ARCHIVE")))
    (when (or (not file) (string-empty-p file)) (user-error "Set ARCHIVE to a closed local v1 file"))
    (pcase (pop command-line-args-left)
      ("inspect" (ende-archive-inspect file))
      ("migrate" (ende-archive-migrate file))
      ("switch" (ende-archive-migrate file t))
      (_ (user-error "Expected inspect, migrate or switch")))))

(provide 'ende-archive-migrate)
;;; ende-archive-migrate.el ends here
