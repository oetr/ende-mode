;;; ende-recorder.el --- Write-only live activity archive -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; One archive across projects.  No archive data participates in prompt replay.
;;; Code:

(require 'cl-lib)
(require 'bindat)
(require 'sqlite)
(require 'ende-core)
(require 'ende-content)
(require 'ende-file)
(require 'ende-archive)
(require 'ende-worker)

(defcustom ende-dev-recording-enabled nil
  "Non-nil means record live Ende activity in `ende-dev-database-file'.
This developer archive includes prompts, replies, guidance, tool payloads
and attachments across projects.  New archives need `make archive'; existing
archives retain their format.  Blocked writes accumulate in memory until
they can be committed.  Turning recording off stops further writes; it does
not delete existing data, and an in-flight run may be incomplete."
  :type 'boolean :risky t :group 'ende)

(defcustom ende-dev-database-file (expand-file-name "ende/activity.sqlite3" user-emacs-directory)
  "Private local SQLite archive of live Ende activity, including payloads.
Recording requires `ende-dev-recording-enabled'.  The opt-in `query_dev_db'
tool can read existing data even while recording is off.  Relative paths
are resolved against `user-emacs-directory', never the current project."
  :type 'file :group 'ende)

(defconst ende-recorder--application-id #x454e4445) ; ENDE
(defconst ende-recorder--version 3)
(defvar ende-recorder--new-version nil
  "Format for a new file.  The isolated Elisp-only evaluation harness uses v1.")
;; Reload the default without overriding a dynamically bound fixture format.
(set-default-toplevel-value 'ende-recorder--new-version ende-recorder--version)
(defvar ende-recorder--transaction-version nil
  "Archive format while executing a transaction or constructing a FIFO packet.")

(defconst ende-recorder--schema
  '("CREATE TABLE runs (id TEXT PRIMARY KEY, job INTEGER, kind TEXT, source TEXT, directory TEXT,
                        parent_call TEXT REFERENCES tools, started REAL NOT NULL, finished REAL, status TEXT)"
    "CREATE TABLE requests (id TEXT PRIMARY KEY, run TEXT NOT NULL REFERENCES runs, ordinal INTEGER NOT NULL,
                            phase TEXT, settings TEXT REFERENCES blobs, started REAL NOT NULL, finished REAL,
                            UNIQUE(run,ordinal))"
    "CREATE TABLE submissions (id TEXT PRIMARY KEY, started REAL NOT NULL)"
    "CREATE TABLE attempts (id TEXT PRIMARY KEY, request TEXT NOT NULL REFERENCES requests, ordinal INTEGER NOT NULL,
                            logical TEXT REFERENCES blobs, prepared TEXT REFERENCES blobs, submission TEXT REFERENCES submissions, routing_id TEXT,
                            started REAL NOT NULL, finished REAL, status TEXT, result TEXT REFERENCES blobs,
                            error TEXT REFERENCES blobs, UNIQUE(request,ordinal), UNIQUE(submission,routing_id))"
    "CREATE TABLE tools (id TEXT PRIMARY KEY, attempt TEXT NOT NULL REFERENCES attempts, provider_id TEXT,
                         name TEXT, arguments TEXT NOT NULL REFERENCES blobs, result TEXT REFERENCES blobs,
                         error TEXT REFERENCES blobs, started REAL NOT NULL, finished REAL, status TEXT)"
    "CREATE TABLE events (seq INTEGER PRIMARY KEY, attempt TEXT REFERENCES attempts, submission TEXT REFERENCES submissions,
                          tool TEXT REFERENCES tools, kind TEXT NOT NULL, time REAL NOT NULL, payload TEXT REFERENCES blobs,
                          CHECK ((attempt IS NOT NULL)+(submission IS NOT NULL)+(tool IS NOT NULL)=1))"
    "CREATE TABLE attachments (request TEXT NOT NULL REFERENCES requests, message INTEGER NOT NULL, part INTEGER NOT NULL,
                               path TEXT, media TEXT, payload TEXT NOT NULL REFERENCES blobs,
                               PRIMARY KEY(request,message,part)) WITHOUT ROWID"))

(defconst ende-recorder--legacy-messages
  "CREATE TABLE messages (request TEXT NOT NULL REFERENCES requests, direction TEXT NOT NULL,
                          ordinal INTEGER NOT NULL, role TEXT, payload TEXT NOT NULL REFERENCES blobs, content TEXT REFERENCES blobs,
                          PRIMARY KEY(request,direction,ordinal)) WITHOUT ROWID")

(defvar ende-recorder--prefix (secure-hash 'sha256 (format "%S:%s:%s" (current-time) (emacs-pid) (random))))
(defvar ende-recorder--counter 0)
(defun ende-recorder--id () (format "%s-%d" ende-recorder--prefix (cl-incf ende-recorder--counter)))

(cl-defstruct (ende-recorder-run (:constructor ende-recorder--run))
  (id (ende-recorder--id)) (file (expand-file-name ende-dev-database-file user-emacs-directory))
  (requests 0) failed)

(cl-defstruct (ende-recorder-turn (:constructor ende-recorder--turn))
  run (id (ende-recorder--id)) (attempt (ende-recorder--id)) (number 1) direct settled)

(defun ende-recorder--initialize (file &optional version)
  "Create a complete archive of VERSION in private staging FILE."
  (let* ((version (or version ende-recorder--new-version))
         (db (if (= version 1) (sqlite-open file) (ende-archive-open file))))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA journal_mode=WAL")
          (with-sqlite-transaction db
            (if (= version 1)
                (sqlite-execute db "CREATE TABLE blobs (hash TEXT PRIMARY KEY NOT NULL, bytes BLOB NOT NULL) WITHOUT ROWID")
              (ende-archive-create-storage db))
            (dolist (sql (if (= version 3) ende-recorder--schema
                           (cons ende-recorder--legacy-messages ende-recorder--schema)))
              (sqlite-execute db (if (= version 1) sql
                                   (string-replace "REFERENCES blobs" "REFERENCES manifests(hash)" sql))))
            (when (= version 3)
              (sqlite-execute db "CREATE TABLE run_context (run TEXT PRIMARY KEY REFERENCES runs, conversation TEXT,
                                  question TEXT, org_request TEXT, role TEXT, project TEXT) WITHOUT ROWID")
              (sqlite-execute-batch db (with-temp-buffer
                                         (insert-file-contents (expand-file-name "ende-archive-messages.sql" ende-archive-directory))
                                         (buffer-string))))
            (sqlite-execute db (format "PRAGMA application_id=%d" ende-recorder--application-id))
            (sqlite-execute db (format "PRAGMA user_version=%d" version))))
      (sqlite-close db))))

(defun ende-recorder--check-header (file &optional versions)
  "Check FILE against supported VERSIONS before SQLite can create a sidecar."
  (let ((header (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file nil 0 72)
                  (buffer-string))))
    (unless (and (= (length header) 72) (string-prefix-p "SQLite format 3\0" header)
                 (= (bindat-unpack (bindat-type uint 32) header 68) ende-recorder--application-id)
                 (memq (bindat-unpack (bindat-type uint 32) header 60) (or versions '(1 2 3))))
      (error "Not a supported Ende activity archive: %s" file))
    (bindat-unpack (bindat-type uint 32) header 60)))

(defun ende-recorder-checked-file (file)
  "Check private archive FILE without writes and return its absolute name."
  (unless (and (stringp file) (not (file-remote-p file)) (file-regular-p file))
    (user-error "No local Ende activity archive at %s (recording is optional)" file))
  (setq file (expand-file-name file))
  (ende-file-protect-sqlite file nil t)
  (ende-recorder--check-header file)
  file)

(defun ende-recorder-open-reader (file &optional attach)
  "Open a decoder-aware connection for FILE, or one for ATTACH.
For a later read-only attachment of FILE, pass t for an in-memory main
schema or the path to a private staging database for derived data."
  (let ((main (cond ((eq attach t) nil) (attach) (t file))))
    (if (= (ende-recorder--check-header file) 1)
        (if attach (sqlite-open main) (sqlite-open file t))
      (ende-archive-open main (not attach)))))

(defun ende-recorder-read-snapshot (file function &optional stage)
  "Call FUNCTION on one read-only snapshot of private archive FILE.
The archive is attached as archive.  When supplied, STAGE is the private
output file for the main schema, committed only on success."
  (setq file (ende-recorder-checked-file file))
  (let ((db (ende-recorder-open-reader file (or stage t))))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA trusted_schema=OFF")
          (ende-archive-attach db file)
          (sqlite-execute db "BEGIN")
          (unless (and (= (caar (sqlite-select db "PRAGMA archive.application_id")) ende-recorder--application-id)
                       (= (caar (sqlite-select db "PRAGMA archive.user_version")) (ende-recorder--check-header file)))
            (error "Not a supported Ende activity archive"))
          (prog1 (funcall function db)
            (when stage (sqlite-execute db "COMMIT"))))
      (sqlite-close db))))

(define-error 'ende-recorder-commit-uncertain "Activity archive commit outcome unknown")

(defun ende-recorder--ensure (file)
  "Validate or privately publish FILE and return its format version."
  (with-file-modes #o700
    (when (file-remote-p file) (error "Ende activity archive must be local"))
    (unless (file-exists-p file)
      (ende-file-protect-sqlite file nil t)
      (when (cl-some #'file-exists-p (cdr (ende-file-sqlite-files file)))
        (error "Orphaned SQLite sidecars at %s" file))
      (make-directory (file-name-directory file) t)
      (condition-case nil (ende-file-publish-new file #'ende-recorder--initialize)
        (file-already-exists nil)))
    (ende-file-protect-sqlite file nil t)
    (ende-recorder--check-header file)))

(defun ende-recorder--transaction (file function)
  "Call FUNCTION in one immediate, non-waiting transaction on FILE."
  (with-file-modes #o700
    (let* ((ende-recorder--transaction-version (ende-recorder--ensure file))
           (db (if (= ende-recorder--transaction-version 1) (sqlite-open file)
                 (ende-archive-open file nil t))))
      (unwind-protect
          (progn
            (sqlite-execute db "PRAGMA busy_timeout=0")
            (sqlite-execute db "PRAGMA trusted_schema=OFF")
            (sqlite-execute db "PRAGMA foreign_keys=ON")
            (sqlite-execute db "BEGIN IMMEDIATE")
            (unless (and (= (caar (sqlite-select db "PRAGMA application_id")) ende-recorder--application-id)
                         (= (caar (sqlite-select db "PRAGMA user_version")) ende-recorder--transaction-version))
              (error "Activity archive changed identity or version"))
            (funcall function db)
            (condition-case err
                (sqlite-execute db "COMMIT")
              ((error quit)
               ;; Only a confirmed rollback makes this batch safe to replay.
               (unless (ignore-errors (sqlite-execute db "ROLLBACK"))
                 (signal 'ende-recorder-commit-uncertain nil))
               (signal (car err) (cdr err)))))
        ;; Cleanup must not make a committed batch look retryable.
        (ignore-errors (sqlite-close db))))))

(defun ende-recorder--blob (db bytes)
  "Return the content address of BYTES in DB, deferred for worker packets."
  (cond ((eq db :packet) (cons :blob bytes))
        ((memq ende-recorder--transaction-version '(2 3))
         (or (caar (sqlite-select db "SELECT ende_store(CAST(? AS BLOB))" (vector bytes)))
             (error "Archive blob write failed")))
        (t (let ((hash (secure-hash 'sha256 bytes)))
             (sqlite-execute db "INSERT OR IGNORE INTO blobs VALUES (?,CAST(? AS BLOB))" (vector hash bytes))
             hash))))

(defvar ende-recorder--pending nil)
(defvar ende-recorder--tail nil)
(defvar ende-recorder--timer nil "Resume timer after yielding or encountering a lock.")
(defvar ende-recorder--receive-timer nil "Batch timer that a lifecycle write can preempt.")
(defvar ende-recorder--draining nil)
(defvar ende-recorder--watchdog nil)
(defconst ende-recorder--large-queue 1000)

(cl-defstruct (ende-recorder--stats (:constructor ende-recorder--stats) (:conc-name ende-recorder--s-))
  (count 0) last-commit locked-since backoff retry-at
  (state 'healthy) cause incident-since (recovered 0) last-recovery
  blocked-since warned-count escalated
  (check-at 0) large-since sampled-at (sampled-count 0) (growth 0.0))

(defvar ende-recorder--stats (ende-recorder--stats))

(defun ende-recorder--field (bytes)
  "Append a length-delimited BYTES field to the current unibyte packet."
  (when (> (length bytes) #x7fffffff) (error "Archive field too large"))
  (insert (bindat-pack (bindat-type uint 32) (length bytes)) bytes))

(defun ende-recorder--execute (db sql values)
  "Execute SQL with VALUES in DB, or append it to the native batch."
  (if (not (eq db :packet)) (sqlite-execute db sql values)
    (ende-recorder--field sql)
    (seq-doseq (value values)
      (cond ((null value) (insert ?N))
            ((numberp value) (insert (if (integerp value) ?I ?F))
             (ende-recorder--field (number-to-string value)))
            ((stringp value) (insert ?T) (ende-recorder--field (ende-recorder--text value)))
            ((eq (car-safe value) :delta) (insert ?D) (ende-recorder--field (cdr value)))
            ((eq (car-safe value) :blob)
             (insert ?B)
             (ende-recorder--field (if (multibyte-string-p (cdr value))
                                       (ende-recorder--text (cdr value)) (cdr value))))
            (t (error "Invalid archive binding"))))))

(defvar ende-recorder--worker nil)
(defvar ende-recorder--in-flight nil "Number of FIFO entries awaiting one commit reply.")
(defvar ende-recorder--single nil "Retry a rolled-back batch one entry at a time.")
(defvar ende-recorder--logical 0)
(defvar ende-recorder--stored 0)

(defun ende-recorder--stop-worker ()
  "Retire the current worker without disposing of queued writes."
  (when ende-recorder--worker
    ;; EOF lets SQLite checkpoint and close an idle connection normally.
    (condition-case nil
        (process-send-eof ende-recorder--worker)
      (error (ignore-errors (delete-process ende-recorder--worker))))
    (setq ende-recorder--worker nil)))

(defun ende-recorder--worker (file)
  "Return the persistent native writer for local FILE."
  (unless (and ende-recorder--worker (process-live-p ende-recorder--worker)
               (equal file (process-get ende-recorder--worker :file))
               (eq ende-recorder--transaction-version (process-get ende-recorder--worker :version)))
    (ende-recorder--stop-worker)
    (let ((default-directory ende-archive-directory)
          (program (expand-file-name "ende-archive-worker" ende-archive-directory)))
      (setq ende-recorder--worker
            (make-process :name "ende-archive"
                          :command (list program file (number-to-string ende-recorder--transaction-version))
                          :connection-type 'pipe :coding 'binary :noquery t
                          :filter (lambda (process text)
                                    (process-put process :reply (concat (process-get process :reply) text)))
                          :sentinel #'ignore))
      (process-put ende-recorder--worker :file file)
      (process-put ende-recorder--worker :version ende-recorder--transaction-version)))
  ende-recorder--worker)

(defun ende-recorder--send (file until)
  "Submit a bounded FIFO prefix for FILE, stopping at UNTIL if given."
  (let ((worker (ende-recorder--worker file)) (size 0))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert "\0\0\0\0")
      (cl-loop for (owners write _time _receive native) in ende-recorder--pending
               repeat (if ende-recorder--single 1 128)
               while (and native (< (buffer-size) (* 4 1024 1024))
                          (or (zerop size) (not until) (< (float-time) until))
                          (equal file (ende-recorder-run-file (car owners)))
                          (ende-recorder--writable-run owners))
               do (funcall write :packet) (cl-incf size))
      (goto-char (point-min))
      (delete-char 4)
      (when (> (buffer-size) #xffffffff) (error "Archive batch too large"))
      (insert (bindat-pack (bindat-type uint 32) (buffer-size)))
      (process-put worker :reply nil)
      (setq ende-recorder--in-flight size)
      (condition-case nil
          (ende-worker-send worker (buffer-substring-no-properties (point-min) (point-max)))
        (error (signal 'ende-recorder-commit-uncertain nil))))))

(defun ende-recorder--ack (exiting)
  "Poll for one commit reply, waiting only when EXITING."
  (let ((worker ende-recorder--worker) (size ende-recorder--in-flight)
        (deadline (and exiting (+ (float-time) 30))))
    (while (and deadline (process-live-p worker) (< (float-time) deadline)
                (not (string-suffix-p "\n" (or (process-get worker :reply) ""))))
      (accept-process-output worker 0.02 nil 1))
    (let ((reply (or (process-get worker :reply) "")))
      (cond
       ((string-match "\\`ok \\([0-9]+\\) \\([0-9]+\\)\n\\'" reply)
        (cl-incf ende-recorder--logical (string-to-number (match-string 1 reply)))
        (cl-incf ende-recorder--stored (string-to-number (match-string 2 reply)))
        (setq ende-recorder--in-flight nil ende-recorder--single nil)
        (ende-recorder--committed size))
       ((equal reply "locked\n")
        (setq ende-recorder--in-flight nil)
        (signal 'sqlite-locked-error nil))
       ((equal reply "error\n")
        (setq ende-recorder--in-flight nil ende-recorder--single t)
        (when (= size 1) (signal 'sqlite-error nil)))
       ((or exiting (not (process-live-p worker)) (string-search "\n" reply))
        (signal 'ende-recorder-commit-uncertain nil))))))

(defun ende-recorder--oldest-time () (nth 2 (car ende-recorder--pending)))

(defun ende-recorder-health ()
  "Return a snapshot of the recorder, without opening the archive.
Times are Unix seconds and ages are in seconds.  Counts are individual
writes, including those sharing a transaction.  Growth is the net change
in pending writes per second over the last watchdog interval."
  (let ((s ende-recorder--stats) (oldest (ende-recorder--oldest-time)))
    (list :state (if ende-dev-recording-enabled (ende-recorder--s-state s) 'off)
          :cause (ende-recorder--s-cause s)
          :pending (ende-recorder--s-count s)
          :logical-bytes ende-recorder--logical :stored-bytes ende-recorder--stored
          :oldest-age (and oldest (max 0 (- (float-time) oldest)))
          :last-commit (ende-recorder--s-last-commit s)
          :growth (ende-recorder--s-growth s)
          :locked-since (ende-recorder--s-locked-since s)
          :blocked-since (ende-recorder--s-blocked-since s)
          :retry-at (ende-recorder--s-retry-at s)
          :recovered (ende-recorder--s-recovered s)
          :last-recovery (copy-sequence (ende-recorder--s-last-recovery s)))))

(defun ende-recorder-cause-label (cause)
  "Describe CAUSE without including payloads from error data."
  (pcase cause
    ('backlog "Sustained backlog")
    ('missing-timer "Missing drain timer")
    ('no-progress "No commit progress")
    ('sqlite-locked "SQLite locked")
    ('sqlite-error "SQLite write failed")
    ('file-error "Archive file unavailable")
    ('commit-uncertain "Commit outcome unknown; retry unsafe")
    (_ "Archive write failed")))

(defun ende-recorder--incident (s state cause now)
  "Track a change to STATE with CAUSE at NOW in S and announce it once."
  (setf (ende-recorder--s-cause s) cause)
  (unless (eq (ende-recorder--s-state s) state)
    (unless (ende-recorder--s-incident-since s)
      (setf (ende-recorder--s-incident-since s) now))
    (setf (ende-recorder--s-state s) state
          (ende-recorder--s-blocked-since s) (and (eq state 'blocked) now)
          (ende-recorder--s-warned-count s) nil
          (ende-recorder--s-escalated s) nil)
    (message (if (eq state 'blocked)
                 "Ende recorder: BLOCKED (%s); buffering in memory. Keep Emacs running; see M-x ende-queue-open."
               "Ende recorder: recovering (%s).")
             (ende-recorder-cause-label cause))))

(defun ende-recorder--warn-if-blocked (s now)
  "Warn on sustained blockage in S at NOW and escalate once if it grows."
  (when-let* ((since (ende-recorder--s-blocked-since s)))
    (let* ((age (- now since)) (count (ende-recorder--s-count s))
           (warned (ende-recorder--s-warned-count s))
           (level (cond ((and (not warned) (>= age 60))
                         (setf (ende-recorder--s-warned-count s) count) :warning)
                        ((and warned (not (ende-recorder--s-escalated s)) (>= age 300) (> count warned))
                         (setf (ende-recorder--s-escalated s) t) :error))))
      (when level
        (display-warning
         'ende (format "Recorder blocked for %d min (%s); %d write%s buffered in memory%s. Keep Emacs running; see M-x ende-queue-open."
                       (floor age 60) (ende-recorder-cause-label (ende-recorder--s-cause s)) count
                       (if (= count 1) "" "s") (if warned " and growing" ""))
         level)))))

(defun ende-recorder--locked (s now)
  "Back off from the first actual lock in S, returning the delay from NOW."
  (let ((since (or (ende-recorder--s-locked-since s) now))
        (delay (min 5 (* 2 (or (ende-recorder--s-backoff s) 0.025)))))
    (setf (ende-recorder--s-locked-since s) since
          (ende-recorder--s-backoff s) delay
          (ende-recorder--s-retry-at s) (+ now delay))
    (when (or (eq (ende-recorder--s-state s) 'blocked) (>= (- now since) 10))
      (ende-recorder--incident s 'blocked 'sqlite-locked now))
    delay))

(defun ende-recorder--clear-lock (s)
  "End any continuous SQLite lock in S."
  (setf (ende-recorder--s-locked-since s) nil
        (ende-recorder--s-backoff s) nil
        (ende-recorder--s-retry-at s) nil))

(defun ende-recorder--stop-watchdog ()
  "Stop watching when there is no more work or Emacs is exiting."
  (when ende-recorder--watchdog
    (cancel-timer ende-recorder--watchdog)
    (setq ende-recorder--watchdog nil)))

(defun ende-recorder--idle (s)
  "Finish the current backlog in S and retain session history."
  (ende-recorder--stop-watchdog)
  (setq ende-recorder--tail nil)
  (let ((count (ende-recorder--s-recovered s)) summary)
    (when (and ende-dev-recording-enabled (eq (ende-recorder--s-state s) 'recovering) (> count 0))
      (let ((now (float-time)))
        (setq summary (list :time now :duration (max 0 (- now (ende-recorder--s-incident-since s)))
                            :committed count :cause (ende-recorder--s-cause s)))))
    (setq ende-recorder--stats
          (ende-recorder--stats :last-commit (ende-recorder--s-last-commit s)
                                :last-recovery (or summary (ende-recorder--s-last-recovery s))))
    (when summary
      (message "Ende recorder: recovered; committed %d write%s." count (if (= count 1) "" "s")))))

(cl-defstruct (ende-recorder--input (:constructor ende-recorder--input)) stream rows start body)

(defvar ende-recorder--inputs (make-hash-table :test #'eq :weakness 'key)
  "Latest frozen input for each active recorder run.")

(defun ende-recorder--failed (run err)
  "Mark RUN incomplete once and report ERR outside the provider callbacks."
  (unless (ende-recorder-run-failed run)
    (remhash run ende-recorder--inputs)
    (setf (ende-recorder-run-failed run) t)
    (display-warning 'ende (format "Activity recording incomplete (%s): %s"
                                   (ende-recorder-run-file run) (error-message-string err)) :error)))

(defun ende-recorder--writable-run (runs)
  "Return a writable owner in RUNS, or retire them if recording is off."
  (if ende-dev-recording-enabled
      (cl-find-if-not #'ende-recorder-run-failed runs)
    (dolist (run runs)
      (remhash run ende-recorder--inputs)
      (setf (ende-recorder-run-failed run) t))))

(defun ende-recorder--dequeue (s size)
  "Remove SIZE entries from the FIFO and update S."
  (setq ende-recorder--pending (nthcdr size ende-recorder--pending))
  (ende-recorder--clear-lock s)
  (when (<= (cl-decf (ende-recorder--s-count s) size) ende-recorder--large-queue)
    (setf (ende-recorder--s-large-since s) nil)
    (when (eq (ende-recorder--s-state s) 'lagging)
      (setf (ende-recorder--s-state s) 'healthy (ende-recorder--s-cause s) nil))))

(defun ende-recorder--commit (run until)
  "Submit the FIFO head for RUN, bounding batch preparation by UNTIL."
  (let* ((file (ende-recorder-run-file run))
         ;; Pre-reload closures only accept a real SQLite connection.
         (ende-recorder--transaction-version (and (nth 4 (car ende-recorder--pending)) (ende-recorder--ensure file))))
    (if (memq ende-recorder--transaction-version '(2 3))
        (ende-recorder--send file until)
      (let ((size 1))
        (pcase-let ((`(,owners ,write ,_ ,receive . ,_) (car ende-recorder--pending)))
          (ende-recorder--transaction
           file (lambda (db)
                  (funcall write db)
                  (when receive
                    (cl-loop for (runs function _ queued-receive) in (cdr ende-recorder--pending)
                             repeat 63
                             while (and queued-receive (equal runs owners)
                                        (or (null until) (< (float-time) until)))
                             do (funcall function db) (cl-incf size))))))
        (ende-recorder--committed size)))))

(defun ende-recorder--committed (size)
  "Retire SIZE writes after a confirmed commit."
  (let ((s ende-recorder--stats))
    (ende-recorder--dequeue s size)
    (setf (ende-recorder--s-last-commit s) (float-time))
    (when (eq (ende-recorder--s-state s) 'blocked)
      (ende-recorder--incident s 'recovering (ende-recorder--s-cause s) (float-time)))
    (when (eq (ende-recorder--s-state s) 'recovering)
      (cl-incf (ende-recorder--s-recovered s) size))))

(defun ende-recorder--cancel-drains ()
  "Cancel both scheduled ways into the same FIFO drain."
  (when ende-recorder--receive-timer (cancel-timer ende-recorder--receive-timer))
  (when ende-recorder--timer (cancel-timer ende-recorder--timer))
  (setq ende-recorder--receive-timer nil ende-recorder--timer nil))

(defun ende-recorder--drain (&optional exiting)
  "Commit ordered records in short slices, yielding on SQLite contention.
When EXITING, flush all available records without waiting for locks."
  (unless ende-recorder--draining
    (ende-recorder--cancel-drains)
    (let ((ende-recorder--draining t) (s ende-recorder--stats)
          (until (unless exiting (+ (float-time) 0.005))) delay)
      (while (and ende-recorder--pending (not delay)
                  (not (and ende-dev-recording-enabled (eq (ende-recorder--s-cause s) 'commit-uncertain))))
        (condition-case err
            (let ((inhibit-quit t))
              (if ende-recorder--in-flight (ende-recorder--ack exiting)
                (if-let* ((run (ende-recorder--writable-run (caar ende-recorder--pending))))
                    (ende-recorder--commit run until)
                  (ende-recorder--dequeue s 1)))
              (when (and ende-recorder--in-flight (not exiting)) (setq delay 0.01)))
          (sqlite-locked-error (setq delay (ende-recorder--locked s (float-time))))
          (error
           (when (eq (car err) 'ende-recorder-commit-uncertain)
             (setq ende-recorder--in-flight nil)
             (ende-recorder--stop-worker))
           (ende-recorder--clear-lock s)
           (ende-recorder--incident s 'blocked
                                    (pcase (car err)
                                      ('ende-recorder-commit-uncertain 'commit-uncertain)
                                      ('sqlite-error 'sqlite-error)
                                      ('file-error 'file-error)
                                      (_ 'write-error))
                                    (float-time))
           (setq delay 'blocked)))
        (when (and (not delay) until (> (float-time) until)) (setq delay 0.005)))
      (cond ((null ende-recorder--pending) (ende-recorder--idle s))
            ((and (numberp delay) (not exiting))
             (setq ende-recorder--timer (run-at-time delay nil #'ende-recorder--drain)))))))

(defun ende-recorder-retry-now ()
  "Try pending activity writes now, without waiting for a retry timer."
  (interactive)
  (unless ende-dev-recording-enabled (user-error "Activity recording is off"))
  (unless ende-recorder--pending (user-error "No pending activity writes"))
  (when (eq (ende-recorder--s-cause ende-recorder--stats) 'commit-uncertain)
    (user-error "Commit outcome unknown; retry could duplicate activity"))
  (ende-recorder--drain))

(defun ende-recorder--check-progress (s now)
  "Sample outstanding writes in S at NOW and repair a stalled drain."
  (let* ((oldest (ende-recorder--oldest-time))
         (progress (max oldest (or (ende-recorder--s-last-commit s) oldest)))
         (elapsed (- now (or (ende-recorder--s-sampled-at s) oldest)))
         (locked (ende-recorder--s-locked-since s))
         (retry (ende-recorder--s-retry-at s))
         (large (ende-recorder--s-large-since s))
         (orphan (and (>= (- now progress) 2) (or (null retry) (>= now retry))
                      (not (memq ende-recorder--timer timer-list))
                      (not (memq ende-recorder--receive-timer timer-list)))))
    (when (> elapsed 0)
      (setf (ende-recorder--s-growth s) (/ (- (ende-recorder--s-count s) (ende-recorder--s-sampled-count s)) elapsed)
            (ende-recorder--s-sampled-at s) now
            (ende-recorder--s-sampled-count s) (ende-recorder--s-count s)))
    (when (and locked (>= (- now locked) 10))
      (ende-recorder--incident s 'blocked 'sqlite-locked now))
    (cond
     ;; A non-lock failure needs intervention, not another automatic replay.
     ((and (eq (ende-recorder--s-state s) 'blocked) (not locked)))
     ((or orphan (>= (- now (or retry progress)) 10))
      (unless (eq (ende-recorder--s-state s) 'blocked)
        (ende-recorder--incident s 'recovering (if orphan 'missing-timer 'no-progress) now))
      (ende-recorder--cancel-drains)
      (setq ende-recorder--timer (run-at-time 0 nil #'ende-recorder--drain)))
     ((and large (>= (- now large) 10) (eq (ende-recorder--s-state s) 'healthy))
      (setf (ende-recorder--s-state s) 'lagging (ende-recorder--s-cause s) 'backlog)))
    (ende-recorder--warn-if-blocked s now)))

(defun ende-recorder--watch ()
  "Watch the FIFO on the main thread, independently of dashboard visibility."
  (when (and (eq (current-thread) main-thread) (not ende-recorder--draining))
    (cond ((null ende-recorder--pending) (ende-recorder--stop-watchdog))
          ((not ende-dev-recording-enabled) (ende-recorder--drain))
          (t (ende-recorder--check-progress ende-recorder--stats (float-time))))))

(defun ende-recorder--ensure-watchdog ()
  "Watch pending writes, including those already queued at reload."
  (when (and ende-recorder--pending (eq (current-thread) main-thread)
             (not (memq ende-recorder--watchdog timer-list)))
    (setq ende-recorder--watchdog (run-with-timer 1 1 #'ende-recorder--watch))))

(defun ende-recorder--shutdown ()
  "Flush outstanding activity before normal Emacs exit."
  (unwind-protect
      (when (and ende-recorder--pending (not ende-recorder--draining))
        (ende-recorder--drain t))
    (ende-recorder--stop-watchdog)
    (let ((worker ende-recorder--worker) (until (+ (float-time) 1)))
      (ende-recorder--stop-worker)
      ;; Do not race a subsequent reader against SQLite's last-close lock.
      (while (and worker (process-live-p worker) (< (float-time) until))
        (accept-process-output worker 0.02 nil 1)))))

(add-hook 'kill-emacs-hook #'ende-recorder--shutdown)
(ende-recorder--ensure-watchdog)

(defun ende-recorder--write (owners function &optional receive)
  "Queue atomic FUNCTION for OWNERS, a run or co-submitted runs in one file.
Defer RECEIVE chunks until the first chunk's timer or the next other write."
  (let ((runs (if (ende-recorder-run-p owners) (list owners) owners)))
    (when (ende-recorder--writable-run runs)
      (let* ((now (float-time)) (s ende-recorder--stats) (cell (list (list runs function now receive t))))
        (if ende-recorder--pending (setcdr ende-recorder--tail cell) (setq ende-recorder--pending cell))
        (setq ende-recorder--tail cell)
        (when (= (cl-incf (ende-recorder--s-count s)) (1+ ende-recorder--large-queue))
          (setf (ende-recorder--s-large-since s) now))
        (when (>= now (ende-recorder--s-check-at s))
          (setf (ende-recorder--s-check-at s) (+ now 1))
          (funcall (ende-worker-main-callback #'ende-recorder--ensure-watchdog))))
      (funcall (ende-worker-main-callback #'ende-recorder--schedule) receive))))

(defun ende-recorder--schedule (receive)
  "Schedule the next drain, briefly coalescing a burst of RECEIVE writes."
  (unless (or ende-recorder--timer ende-recorder--draining
              (eq (ende-recorder--s-state ende-recorder--stats) 'blocked))
    (cond ((not receive) (ende-recorder--drain))
          ((not ende-recorder--receive-timer)
           (setq ende-recorder--receive-timer (run-at-time 0.1 nil #'ende-recorder--drain))))))

(defun ende-recorder-start-run (job kind source directory &optional parent-call instruction)
  "Record JOB of KIND in SOURCE and DIRECTORY, linked to PARENT-CALL.
Retain only Org identifiers and agent role from INSTRUCTION, never job state."
  (when ende-dev-recording-enabled
    (let ((run (if parent-call (ende-recorder--run :file (ende-recorder-run-file (car parent-call)))
                 (ende-recorder--run)))
          (now (float-time))
          (conversation (plist-get instruction :conversation-id))
          (question (plist-get instruction :question-id))
          (request (plist-get instruction :request-id))
          (role (plist-get instruction :role)))
      (ende-recorder--write
       run (lambda (db)
             (ende-recorder--execute db "INSERT INTO runs(id,job,kind,source,directory,parent_call,started) VALUES(?,?,?,?,?,?,?)"
                                     (vector (ende-recorder-run-id run) job (symbol-name kind) source directory (cdr parent-call) now))
             (when (and (eq ende-recorder--transaction-version 3) (or conversation question request role))
               (ende-recorder--execute db "INSERT INTO run_context(run,conversation,question,org_request,role) VALUES(?,?,?,?,?)"
                                       (vector (ende-recorder-run-id run) conversation question request
                                               (and role (format "%s" role)))))))
      run)))

(defun ende-recorder-project (run root)
  "Record the resolved policy ROOT for RUN without doing project discovery."
  (when (and run root)
    (ende-recorder--write
     run (lambda (db)
           (when (eq ende-recorder--transaction-version 3)
             (ende-recorder--execute db "UPDATE run_context SET project=? WHERE run=?"
                                     (vector root (ende-recorder-run-id run))))))))

(defun ende-recorder-finish-run (run status)
  "Close RUN with scheduler STATUS, unless recording is incomplete."
  (remhash run ende-recorder--inputs)
  (let ((now (float-time)))
    (ende-recorder--write
     run (lambda (db) (ende-recorder--execute db "UPDATE runs SET status=?,finished=? WHERE id=?"
                                      (vector status now (ende-recorder-run-id run)))))))

(defun ende-recorder--text (text) (encode-coding-string text 'utf-8-unix))

(defun ende-recorder-guidance (run texts)
  "Record new user guidance TEXTS consumed by RUN, not synthetic repairs or replay."
  (when (and run texts)
    (let ((now (float-time)) (after (ende-recorder-run-requests run))
          (items (mapcar #'ende-recorder--text texts)))
      (ende-recorder--write
       run (lambda (db)
             (when (eq ende-recorder--transaction-version 3)
               (dolist (item items)
                 (ende-recorder--execute db "INSERT INTO guidance(run,after_ordinal,time,payload) VALUES(?,?,?,?)"
                                         (vector (ende-recorder-run-id run) after now (ende-recorder--blob db item))))))))))

(defun ende-recorder--attachments (db request attachments)
  (pcase-dolist (`(,index ,part ,path ,media ,bytes) attachments)
    (ende-recorder--execute db "INSERT OR IGNORE INTO attachments VALUES (?,?,?,?,?,?)"
                    (vector request index part path media (ende-recorder--blob db bytes)))))

(defun ende-recorder--body-blocks (bytes)
  "Return (BLOCK-SIZE . DIGESTS) for complete blocks of BYTES.
At 32 bytes per 64 KiB, even the largest native field needs under
one MiB of prefix data.  Always send the partial last block literally."
  (let* ((size (* 64 1024)) (count (/ (length bytes) size))
         (digests (make-string (* count 32) 0)))
    (dotimes (i count)
      (store-substring digests (* i 32) (secure-hash 'sha256 bytes (* i size) (* (1+ i) size) t)))
    (cons size digests)))

(defun ende-recorder--body-prefix (old current bytes)
  "Return a reusable prefix length for BYTES with OLD and CURRENT indexes."
  (if (stringp old)
      (* 4096 (/ (ende-protocol-common-byte-prefix old bytes) 4096))
    (let ((blocks (if (stringp current) (ende-recorder--body-blocks bytes) current)))
      (if (= (car old) (car blocks))
          (* (car blocks) (/ (ende-protocol-common-byte-prefix (cdr old) (cdr blocks)) 32))
        0))))

(defun ende-recorder--body-delta (run bytes)
  "Freeze (PREFIX . HEADER) for BYTES against RUN's last complete request.
Keep bytes up to one MiB and only block digests for larger requests.
Round down to 4 KiB boundaries or complete blocks so tiny appends don't
accumulate a new chunk reference on every turn.  The archive still
addresses whole bodies."
  (when-let* ((input (gethash run ende-recorder--inputs)))
    (let* ((old (ende-recorder--input-body input))
           (body (and (not (multibyte-string-p bytes)) (<= 4096 (length bytes) #x7fffffff)
                      (cons (if (<= (length bytes) (* 1024 1024)) bytes (ende-recorder--body-blocks bytes))
                            (secure-hash 'sha256 bytes)))))
      (setf (ende-recorder--input-body input) body)
      (when (and body old)
        (let ((prefix (ende-recorder--body-prefix (car old) (car body) bytes)))
          (when (> prefix 0)
            (cons prefix (concat (bindat-pack (bindat-type uint 32) prefix) (cdr old) (cdr body)))))))))

(defun ende-recorder-prepared (turn wire logical attachments)
  "Record immutable WIRE and LOGICAL bytes and original ATTACHMENTS for TURN."
  (let* ((id (ende-recorder-turn-id turn)) (attempt (ende-recorder-turn-attempt turn))
         (run (ende-recorder-turn-run turn))
         ;; On a continuation socket the logical request, not the small wire
         ;; envelope, contains the history.  Never change the actual send.
         (bytes (or logical wire))
         (delta (ende-recorder--body-delta run bytes)))
    (ende-recorder--write
     run (lambda (db)
           ;; The FIFO needs the original bytes for fallback writes.  Don't
           ;; also retain a copy of the tail, which can itself contain media.
           (let ((full (if (and delta (eq db :packet) (eq ende-recorder--transaction-version 3))
                           (cons :delta (concat (cdr delta) (substring bytes (car delta))))
                         (ende-recorder--blob db bytes))))
             (ende-recorder--execute db "UPDATE attempts SET prepared=?1,logical=coalesce(?2,?1) WHERE id=?3"
                                     (vector (if logical (ende-recorder--blob db wire) full)
                                             (and logical full) attempt)))
           (ende-recorder--attachments db id attachments)))))

(cl-defstruct ende-recorder-submission id owners)

(defun ende-recorder-submit (wire members)
  "Link MEMBERS (TURN ROUTING-ID ATTACHMENTS) to one physical WIRE submission."
  (let ((id (ende-recorder--id)) (now (float-time)) writers)
    ;; Normally one path.  Changing the preference with jobs in flight must
    ;; neither change provider grouping nor link rows across SQLite files.
    (dolist (group (seq-group-by (lambda (m) (ende-recorder-run-file (ende-recorder-turn-run (car m)))) members))
      (let* ((batch (cdr group)) (runs (mapcar (lambda (m) (ende-recorder-turn-run (car m))) batch)))
        (push runs writers)
        (ende-recorder--write
         runs (lambda (db)
                (ende-recorder--execute db "INSERT INTO submissions VALUES(?,?)" (vector id now))
                (ende-recorder--execute db "INSERT INTO events(submission,kind,time,payload) VALUES(?,'send',?,?)"
                                (vector id now (ende-recorder--blob db wire)))
                (pcase-dolist (`(,turn ,route ,attachments) batch)
                  (unless (ende-recorder-run-failed (ende-recorder-turn-run turn))
                    (ende-recorder--execute db "UPDATE attempts SET submission=?,routing_id=? WHERE id=?"
                                    (vector id route (ende-recorder-turn-attempt turn)))
                    (ende-recorder--attachments db (ende-recorder-turn-id turn) attachments)))))))
    (make-ende-recorder-submission :id id :owners writers)))

(defun ende-recorder-delivered (turn)
  "Record local transport acceptance of TURN's prepared application bytes."
  (when turn
    (let ((id (ende-recorder-turn-attempt turn)) (now (float-time)))
      (ende-recorder--write
       (ende-recorder-turn-run turn)
       (lambda (db) (ende-recorder--execute db "INSERT INTO events(attempt,kind,time,payload)
                                  SELECT id,'send',?,prepared FROM attempts WHERE id=?" (vector now id)))))))

(defun ende-recorder-received (source text)
  "Record TEXT from a turn or submission SOURCE once per archive as UTF-8."
  (when source
    (let* ((batch (ende-recorder-submission-p source))
           (attempt (unless batch (ende-recorder-turn-attempt source)))
           (submission (and batch (ende-recorder-submission-id source)))
           (now (float-time)) (bytes (ende-recorder--text text))
           (write (lambda (db)
                    (ende-recorder--execute db "INSERT INTO events(attempt,submission,kind,time,payload) VALUES(?,?,'receive',?,?)"
                                    (vector attempt submission now (ende-recorder--blob db bytes))))))
      (if batch
          (dolist (runs (ende-recorder-submission-owners source)) (ende-recorder--write runs write t))
        (ende-recorder--write (ende-recorder-turn-run source) write t)))))

(defun ende-recorder--snapshot (object)
  "Freeze complete Lisp OBJECT, including native items and dotted tool keys."
  (ende-recorder--text (ende-worker--print object)))

(defun ende-recorder-start-tool (turn provider-id name arguments)
  "Return a distinct execution for TURN, preserving exact provider ARGUMENTS."
  (when turn
    (let ((run (ende-recorder-turn-run turn)) (attempt (ende-recorder-turn-attempt turn))
          (id (ende-recorder--id)) (now (float-time)) (bytes (ende-recorder--text arguments)))
      (ende-recorder--write
       run (lambda (db)
             (ende-recorder--execute db "INSERT INTO tools(id,attempt,provider_id,name,arguments,started) VALUES(?,?,?,?,?,?)"
                             (vector id attempt provider-id name (ende-recorder--blob db bytes) now))))
      (cons run id))))

(defun ende-recorder-tool-progress (execution title status)
  "Record public activity TITLE and STATUS from EXECUTION."
  (when execution
    (let ((now (float-time)))
      (ende-recorder--write
       (car execution) (lambda (db)
                         (ende-recorder--execute db "INSERT INTO events(tool,kind,time,payload) VALUES(?,'progress',?,?)"
                                         (vector (cdr execution) now
                                                 (ende-recorder--blob db (ende-recorder--snapshot (list title status))))))))))

(defun ende-recorder-finish-tool (execution content failure &optional web-metrics)
  "Record exact CONTENT and FAILURE for EXECUTION, with separate WEB-METRICS."
  (when execution
    (let ((now (float-time)) (bytes (if (stringp content) (ende-recorder--text content)
                                      (ende-recorder--snapshot content)))
          (metrics (and web-metrics (ende-recorder--text (json-serialize web-metrics))))
          (error-bytes (and failure (ende-recorder--text failure))))
      (ende-recorder--write
       (car execution)
       (lambda (db)
         (ende-recorder--execute db "UPDATE tools SET finished=?,status=?,result=?,error=? WHERE id=? AND finished IS NULL"
                         (vector now (if failure "failed" "succeeded") (ende-recorder--blob db bytes)
                                 (and error-bytes (ende-recorder--blob db error-bytes)) (cdr execution)))
         (when metrics
           (ende-recorder--execute db "INSERT INTO events(tool,kind,time,payload) VALUES(?,'web_metrics',?,?)"
                           (vector (cdr execution) now (ende-recorder--blob db metrics)))))))))

(defun ende-recorder-retry (turn reason)
  "Retire TURN's failed attempt and open its next one for REASON."
  (when (and turn (not (ende-recorder-turn-settled turn)))
    (let* ((run (ende-recorder-turn-run turn)) (request (ende-recorder-turn-id turn))
           (old (ende-recorder-turn-attempt turn)) (new (ende-recorder--id))
           (number (cl-incf (ende-recorder-turn-number turn))) (now (float-time)))
      (setf (ende-recorder-turn-attempt turn) new)
      (ende-recorder--write
       run (lambda (db)
             (ende-recorder--execute db "UPDATE attempts SET finished=?,status='failed',error=? WHERE id=?"
                             (vector now (ende-recorder--blob db (ende-recorder--snapshot reason)) old))
             (ende-recorder--execute db "INSERT INTO attempts(id,request,ordinal,started) VALUES(?,?,?,?)"
                             (vector new request number now)))))))

(defun ende-recorder--settings (profile)
  ;; Select model controls, not transport configuration: the latter may hold
  ;; arbitrary headers, authenticator objects and credential selectors.
  (cl-loop for key in '(:name :service :api :image-api :transport :model :controls :temperature :thinking
                        :reasoning-effort :parameters :chat-system-layout :context-window :max-output-tokens
                        :output-tokens :tool-definitions :image-input :audio-input :request-timeout)
           when (plist-member profile key) append (list key (plist-get profile key))))

(defun ende-recorder--plain-message (message)
  "Detach plain text MESSAGE for exact comparison without printing it again.
Native objects and property values can be mutable; compare their snapshots
instead.  A shallow copy of the message or its strings would not suffice."
  (let ((copy (cond ((stringp (car-safe message))
                     (cons (substring-no-properties (car message)) (substring-no-properties (cdr message))))
                    ((and (proper-list-p message) (cl-every (lambda (x) (or (stringp x) (keywordp x))) message))
                     (mapcar (lambda (x) (if (stringp x) (substring-no-properties x) x)) message)))))
    (and copy (equal-including-properties copy message) copy)))

(defun ende-recorder--freeze-row (message previous)
  "Reuse PREVIOUS only for an exact match; otherwise freeze MESSAGE."
  (if (and (nth 3 previous) (equal-including-properties (nth 3 previous) message)) previous
    (let* ((content (ende-content-body message))
           (plain (and (stringp content) (ende-recorder--plain-message message)))
           ;; The detached message already owns the text; encode it only if
           ;; this row is actually written, avoiding another retained copy.
           (row (list (substring-no-properties (ende-content-role message)) (ende-recorder--snapshot message)
                      (and (not plain) (stringp content) (ende-recorder--text content)) plain)))
      (if (equal previous row) previous row))))

(defun ende-recorder--freeze-input (run id messages cache)
  "Snapshot MESSAGES for request ID, sharing exact prefixes under RUN if CACHE.
Freeze the plan at enqueue time: FIFO order fixes the predecessor even when
uncommitted, and a rollback must resend the same suffix, not advance it."
  (let* ((base (and cache (gethash run ende-recorder--inputs)))
         (prior (and base (ende-recorder--input-rows base)))
         (rows (make-vector (length messages) nil))
         (start (if (<= (length prior) (length rows)) (length prior) 0)))
    (cl-loop for message in messages for i from 0
             for previous = (and (< i (length prior)) (aref prior i))
             for row = (ende-recorder--freeze-row message previous)
             do (when (and (< i start) (not (eq row previous))) (setq start 0))
             (aset rows i row))
    (let ((input (ende-recorder--input :stream (if (zerop start) id (ende-recorder--input-stream base))
                                       :rows rows :start start :body (and base (ende-recorder--input-body base)))))
      (when base (setf (ende-recorder--input-body base) nil))
      (if cache (puthash run input ende-recorder--inputs) (remhash run ende-recorder--inputs))
      input)))

(defun ende-recorder--message-range (db request direction stream last)
  "Expose STREAM through ordinal LAST for REQUEST and DIRECTION in DB."
  (ende-recorder--execute db "INSERT INTO message_ranges VALUES(?,?,?,?)
                              ON CONFLICT(request,direction) DO UPDATE SET last=max(last,excluded.last)"
                          (vector request direction stream last)))

(defun ende-recorder--message (db request direction ordinal role snapshot content &optional stream)
  "Record one message.  Callers supplying STREAM bound the range separately."
  (let ((payload (ende-recorder--blob db snapshot))
        (ranges (eq ende-recorder--transaction-version 3)))
    (ende-recorder--execute db (if ranges "INSERT INTO message_rows VALUES (?,?,?,?,?,?)"
                                 "INSERT INTO messages VALUES (?,?,?,?,?,?)")
                            (vector (or stream request) direction ordinal role payload
                                    (and content (ende-recorder--blob db content))))
    (when (and ranges (not stream))
      (ende-recorder--message-range db request direction request ordinal))
    payload))

(defun ende-recorder--write-input (db request input)
  "Bind REQUEST to INPUT in DB, writing only the suffix on v3."
  (let* ((rows (ende-recorder--input-rows input))
         (stream (and (eq ende-recorder--transaction-version 3) (ende-recorder--input-stream input))))
    (cl-loop for i from (if stream (ende-recorder--input-start input) 0) below (length rows)
             for (role snapshot content plain) = (aref rows i)
             do (ende-recorder--message db request "input" i role snapshot
                                        (if plain (ende-recorder--text (ende-content-body plain)) content) stream))
    (when (and stream (> (length rows) 0))
      (ende-recorder--message-range db request "input" stream (1- (length rows))))))

(defun ende-recorder--begin (run messages profile direct)
  (let* ((turn (ende-recorder--turn :run run :direct direct))
         (id (ende-recorder-turn-id turn)) (attempt (ende-recorder-turn-attempt turn))
         (order (cl-incf (ende-recorder-run-requests run))) (now (float-time)))
    (condition-case err
        (let* ((phase (symbol-name (or (plist-get profile :request-phase) 'work)))
               (settings (ende-recorder--snapshot (ende-recorder--settings profile)))
               (input (ende-recorder--freeze-input run id messages
                                                   (and (not direct) (not (equal phase "compact"))
                                                        (not (ende-recorder-run-failed run))))))
          (ende-recorder--write
           run (lambda (db)
                 (ende-recorder--execute db "INSERT INTO requests(id,run,ordinal,phase,settings,started) VALUES(?,?,?,?,?,?)"
                                 (vector id (ende-recorder-run-id run) order phase (ende-recorder--blob db settings) now))
                 (ende-recorder--write-input db id input)
                 (ende-recorder--execute db "INSERT INTO attempts(id,request,ordinal,started) VALUES(?,?,1,?)"
                                 (vector attempt id now)))))
      (error (ende-recorder--failed run err)))
    turn))

(defun ende-recorder-settle (turn success value)
  "Settle TURN once; only a SUCCESS adds the accepted assistant VALUE."
  (when (and turn (not (ende-recorder-turn-settled turn)))
    (setf (ende-recorder-turn-settled turn) t)
    (let ((run (ende-recorder-turn-run turn)) (now (float-time))
          (id (ende-recorder-turn-id turn)) (attempt (ende-recorder-turn-attempt turn))
          (status (if success "succeeded" "failed")))
      (condition-case err
          (let* ((snapshot (ende-recorder--snapshot value))
                 (content (and success (if (stringp value) value (plist-get value :content))))
                 (text (and (stringp content) (ende-recorder--text content))))
            (ende-recorder--write
             run (lambda (db)
                   (let ((result (and success (ende-recorder--message db id "output" 0 "assistant" snapshot text)))
                         (failure (unless success (ende-recorder--blob db snapshot))))
                     (ende-recorder--execute db "UPDATE attempts SET finished=?,status=?,result=?,error=? WHERE id=?"
                                     (vector now status result failure attempt)))
                   (ende-recorder--execute db "UPDATE requests SET finished=? WHERE id=?" (vector now id))))
            (when (ende-recorder-turn-direct turn) (ende-recorder-finish-run run status)))
        (error (ende-recorder--failed run err))))))

(defun ende-recorder-callbacks (messages callbacks profile &optional run)
  "Attach a capture to CALLBACKS for MESSAGES and PROFILE under RUN, if enabled."
  (cond
   ;; A transport handoff must preserve the original decision, including nil.
   ((plist-member callbacks :recording) callbacks)
   ((not ende-dev-recording-enabled) (cons :recording (cons nil callbacks)))
   (t
    (let* ((turn (ende-recorder--begin (or run (ende-recorder-start-run (plist-get profile :job-id) 'inference
                                                                        buffer-file-name default-directory))
                                      messages profile (not run)))
           (done (plist-get callbacks :on-done)) (fail (plist-get callbacks :on-error)))
      (append (list :recording turn
                    :on-done (lambda (value) (ende-recorder-settle turn t value) (when done (funcall done value)))
                    :on-error (lambda (value) (ende-recorder-settle turn nil value) (when fail (funcall fail value))))
              callbacks)))))

(provide 'ende-recorder)
;;; ende-recorder.el ends here
