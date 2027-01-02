;;; ende-recorder-test.el --- Live archive tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Inspect the independent SQLite representation, not a recorder read API.
;;; Code:

(require 'ert)
(require 'warnings)
(require 'ende-test-storage)
(require 'ende-recorder)
(require 'ende-lock-test-helpers)
(require 'ende-test-wait)
(require 'ende-chat-test-helpers)
(require 'ende-test-http)
(require 'ende-responses-ws-test-helpers)
(require 'ende-artifact-test)

(ert-deftest ende-recorder/off-by-default ()
  (ende-test--reset)
  (should-not ende-dev-recording-enabled)
  (should (eq (plist-get (ende-recorder-health) :state) 'off))
  (let* ((dir (make-temp-file "ende-no-archive-" t))
         (ende-dev-database-file (expand-file-name "dev/archive.sqlite" dir))
         (ende-tool-store-file (expand-file-name "tools.sqlite" dir))
         (callbacks (list :on-done #'ignore))
         (ende-llm-function (ende-test--fake-llm '((:content "" :tool-calls ((:id "lookup" :name "unknown" :arguments "{}")))
                                                   "reply without recording"))))
    (unwind-protect
        (progn
          (let ((direct (ende-recorder-callbacks '(("user" . "direct")) callbacks nil)))
            (should-not (plist-get direct :recording))
            (should (eq (plist-get direct :on-done) (plist-get callbacks :on-done))))
          (should-error (ende--invoke-model (ende--make-job :type 'chat) (lambda (&rest _) (user-error "model error"))
                                            nil nil nil) :type 'user-error)
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir) buffer-file-name (expand-file-name "chat.org" dir))
            (org-mode) (insert "* Question\nAsk.\n") (goto-char (point-min))
            (let ((job (ende-ask)))
              (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
              (should (eq (ende-job-state job) 'completed))
              (should-not (ende-job-recording job))
              (should (string-search "reply without recording" (buffer-string)))))
          (should (file-regular-p ende-tool-store-file))
          (should-not (file-exists-p (file-name-directory ende-dev-database-file))))
      (delete-directory dir t))))

(ert-deftest ende-recorder/burst-commits-in-order-without-waiting-for-settlement ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run nil 'inference nil nil))
           (turn (ende-recorder--begin run nil nil nil))
           (chunks (cl-loop for i below 140 collect (format "chunk %d λ" i)))
           (transaction (symbol-function 'ende-recorder--send))
           (writes 0))
      (ende-recorder-test--await)
      (cl-letf (((symbol-function 'ende-recorder--send)
                 (lambda (file until) (cl-incf writes) (funcall transaction file until))))
        (dolist (chunk chunks) (ende-recorder-received turn chunk))
        (should (zerop writes))
        (let ((health (ende-recorder-health)))
          (should (eq (plist-get health :state) 'healthy))
          (should (= (plist-get health :pending) (length chunks)))
          (should (>= (plist-get health :oldest-age) 0))
          (should (numberp (plist-get health :last-commit)))
          (should-not (string-search "chunk" (prin1-to-string health))))
        (ende-test--wait-for (lambda () (not ende-recorder--pending)))
        (should (zerop (plist-get (ende-recorder-health) :pending)))
        (should-not (plist-get (ende-recorder-health) :oldest-age))
        (should (< writes (length chunks))))
      (should (equal (mapcar #'car (ende-recorder-test--rows
                                    "SELECT CAST(bytes AS TEXT) FROM events JOIN blobs ON hash=payload ORDER BY seq"))
                     chunks)))))

(ert-deftest ende-recorder/worker-preserves-mixed-runs-and-recovers-after-rollback ()
  (ende-recorder-test--with-archive
    (let* ((a (ende-recorder--begin (ende-recorder-start-run 1 'chat nil nil) nil nil nil))
           (b (ende-recorder--begin (ende-recorder-start-run 2 'chat nil nil) nil nil nil))
           (worker ende-recorder--worker)
           (wire (concat (unibyte-string 0 128 255) (make-string 300000 ?a))))
      (ende-recorder-test--await)
      (let ((before (plist-get (ende-recorder-health) :logical-bytes)))
        (ende-recorder-prepared a wire nil nil)
        (should ende-recorder--in-flight)
        (ende-recorder-delivered a)
        (ende-recorder-test--await)
        (should (= (+ before (length wire)) (plist-get (ende-recorder-health) :logical-bytes))))
      (should (equal (ende-recorder-test--rows
                      "SELECT bytes,logical=prepared FROM events JOIN attempts ON attempt=id JOIN blobs ON payload=hash")
                     (list (list wire 1))))
      (should (< (plist-get (ende-recorder-health) :stored-bytes) 10000))
      (ende-recorder--transaction
       ende-dev-database-file (lambda (db)
                                (sqlite-execute db "CREATE TRIGGER stop BEFORE INSERT ON events WHEN (SELECT count(*) FROM events)>1 BEGIN SELECT raise(ABORT,'stop'); END")))
      (ende-recorder-received a "first")
      (ende-recorder-received b "second")
      (ende-recorder--drain)
      (should (= ende-recorder--in-flight 2))
      (ende-test--wait-for (lambda () (eq (plist-get (ende-recorder-health) :state) 'blocked)))
      (should (= 1 (plist-get (ende-recorder-health) :pending)))
      (ende-recorder--transaction ende-dev-database-file (lambda (db) (sqlite-execute db "DROP TRIGGER stop")))
      (ende-recorder-retry-now)
      (should (equal (ende-recorder-test--rows
                      "SELECT job,bytes FROM events e JOIN attempts a ON a.id=e.attempt JOIN requests r ON r.id=a.request
                       JOIN runs ON runs.id=r.run JOIN blobs ON hash=e.payload WHERE e.kind='receive' ORDER BY seq")
                     '((1 "first") (2 "second"))))
      (should (eq worker ende-recorder--worker)))))

(ert-deftest ende-recorder/request-byte-deltas-preserve-wire-logical-and-retries ()
  (dolist (version '(2 3))
    (ende-recorder-test--with-archive
      (let* ((ende-recorder--new-version version)
             (run (ende-recorder-start-run 1 'chat nil nil))
             (prefix (concat (unibyte-string 0 128 255) (make-string 65533 ?a)))
             (first (concat prefix "old")) (second (concat prefix (make-string 12000 ?z)))
             (changed (concat (substring second 0 70001) (unibyte-string 128 255 0)))
             (send (symbol-function 'ende-worker-send)) (traffic 0))
        (ende-recorder-prepared (ende-recorder--begin run nil nil nil) first nil nil)
        (ende-recorder-test--await)
        (cl-letf (((symbol-function 'ende-worker-send)
                   (lambda (process packet &optional eof)
                     (cl-incf traffic (length packet)) (funcall send process packet eof))))
          (let* ((ende-recorder--draining t) (turn (ende-recorder--begin run nil nil nil)))
            (ende-recorder-prepared turn "socket" second nil)
            (ende-recorder-retry turn "retry")
            (ende-recorder-prepared turn second nil nil)
            (ende-recorder-prepared (ende-recorder--begin run nil nil nil) changed nil nil)
            (ende-recorder-prepared (ende-recorder--begin run nil nil nil) prefix nil nil)
            (ende-recorder-finish-run run "completed"))
          (ende-recorder--drain)
          (ende-recorder-test--await))
        (when (= version 3) (should (< 0 traffic (length prefix))))
        (should (equal (ende-recorder-test--rows
                        "SELECT w.bytes,l.bytes FROM attempts a JOIN blobs w ON a.prepared=w.hash
                           JOIN blobs l ON a.logical=l.hash ORDER BY a.rowid")
                       (list (list first first) (list "socket" second) (list second second)
                             (list changed changed) (list prefix prefix))))
        (should-not (ende-recorder-test--rows "PRAGMA foreign_key_check"))))))

(ert-deftest ende-recorder/large-logical-requests-share-only-unchanged-prefixes ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'chat nil nil))
           (media (concat (unibyte-string 0 128 255) (make-string (* 2 1024 1024) ?a)))
           (first (concat media "first")) (next (concat media "next"))
           (edit (copy-sequence next)) (reset (copy-sequence next))
           (send (symbol-function 'ende-worker-send)) (traffic 0))
      (aset edit (+ (* 1024 1024) 37) ?b)
      (aset reset 0 ?x)
      (ende-recorder-prepared (ende-recorder--begin run nil nil nil) "initial" first nil)
      (ende-recorder-test--await)
      (cl-letf (((symbol-function 'ende-worker-send)
                 (lambda (process packet &optional eof)
                   (cl-incf traffic (length packet)) (funcall send process packet eof))))
        (let ((ende-recorder--draining t))
          (ende-recorder-prepared (ende-recorder--begin run nil nil nil) "socket" next nil)
          (ende-recorder-prepared (ende-recorder--begin run nil nil nil) edit nil nil)
          (ende-recorder-prepared (ende-recorder--begin run nil nil nil) reset nil nil)
          (ende-recorder-finish-run run "completed"))
        (ende-recorder--drain)
        (ende-recorder-test--await))
      ;; One full reset and roughly half the edited request, not three bodies.
      (should (< (length reset) traffic (* 2 (length media))))
      (should (equal (ende-recorder-test--rows
                      "SELECT w.bytes,l.bytes FROM attempts a JOIN blobs w ON a.prepared=w.hash
                         JOIN blobs l ON a.logical=l.hash ORDER BY a.rowid")
                     (list (list "initial" first) (list "socket" next) (list edit edit) (list reset reset)))))))

(ert-deftest ende-recorder/queued-input-prefixes-survive-rollback-and-native-edits ()
  (ende-recorder-test--with-archive
    (let* ((a (ende-recorder-start-run 1 'chat nil nil))
           (b (ende-recorder-start-run 2 'agent nil nil))
           (item (list :id "old"))
           (first (cons (copy-sequence "user") (copy-sequence "aλ")))
           (prefix (list first (list :role "assistant" :content "same" :protocol-items (list 'openai-responses item))))
           (extended (append prefix '((:role "tool" :content ((:type :text :text "tail")))))))
      (ende-recorder-test--await)
      (ende-recorder--transaction
       ende-dev-database-file
       (lambda (db)
         (sqlite-execute db "CREATE TRIGGER stop BEFORE INSERT ON attempts
                             WHEN (SELECT ordinal FROM requests WHERE id=NEW.request)=2
                             BEGIN SELECT raise(ABORT,'stop'); END")))
      (let ((ende-recorder--draining t))
        (ende-recorder--begin a prefix nil nil)
        (ende-recorder--begin b (list first) nil nil)
        (ende-recorder--begin a (copy-tree extended) nil nil)
        (setf (plist-get item :id) "new")
        (ende-recorder--begin a extended nil nil)
        (ende-recorder-finish-run a "completed")
        (aset (car first) 0 ?x)
        (aset (cdr first) 0 ?x))
      (ende-recorder--commit a nil)
      (should (= 5 ende-recorder--in-flight))
      (ende-recorder--drain)
      (ende-recorder-test--await)
      (should (eq (plist-get (ende-recorder-health) :cause) 'sqlite-error))
      (should (equal (ende-recorder-test--rows "SELECT count(*) FROM message_rows") '((3))))
      (ende-recorder--transaction ende-dev-database-file (lambda (db) (sqlite-execute db "DROP TRIGGER stop")))
      (ende-recorder-retry-now)
      (ende-test--wait-for (lambda () (not ende-recorder--pending)))
      (let ((user '(0 "user" "aλ" "(\"user\" . \"aλ\")\n"))
            (old '(1 "assistant" "same" "(:role \"assistant\" :content \"same\" :protocol-items (openai-responses (:id \"old\")))\n"))
            (new '(1 "assistant" "same" "(:role \"assistant\" :content \"same\" :protocol-items (openai-responses (:id \"new\")))\n"))
            (tail '(2 "tool" nil "(:role \"tool\" :content ((:type :text :text \"tail\")))\n")))
        (should (equal (ende-recorder-test--rows
                        "SELECT job,q.ordinal,m.ordinal,role,CAST(c.bytes AS TEXT),CAST(p.bytes AS TEXT)
                           FROM messages m JOIN requests q ON q.id=m.request JOIN runs ON runs.id=q.run
                           JOIN blobs p ON p.hash=m.payload LEFT JOIN blobs c ON c.hash=m.content
                          WHERE m.direction='input' ORDER BY job,q.ordinal,m.ordinal")
                       `((1 1 ,@user) (1 1 ,@old) (1 2 ,@user) (1 2 ,@old) (1 2 ,@tail)
                         (1 3 ,@user) (1 3 ,@new) (1 3 ,@tail) (2 1 ,@user)))))
      (should (equal (ende-recorder-test--rows "SELECT count(*),count(DISTINCT stream) FROM message_rows") '((7 3))))
      (should-not (ende-recorder-test--rows "PRAGMA foreign_key_check")))))

(ert-deftest ende-recorder/frozen-text-is-reused-until-its-value-or-properties-change ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'agent nil nil))
           (text (copy-sequence "λabc")) (id (copy-sequence "a"))
           (message (list :role "tool" :tool-call-id id :content text))
           (print (symbol-function 'ende-recorder--snapshot)) (printed 0))
      (cl-letf (((symbol-function 'ende-recorder--snapshot)
                 (lambda (value) (when (eq value message) (cl-incf printed)) (funcall print value))))
        (let ((ende-recorder--draining t))
          (ende-recorder--begin run (list message) nil nil)
          (ende-recorder--begin run (list message) nil nil)
          (should (= printed 1))
          (aset id 0 ?b)
          (ende-recorder--begin run (list message) nil nil)
          (aset text 1 ?x)
          (ende-recorder--begin run (list message) nil nil)
          (put-text-property 0 1 'face 'bold text)
          (ende-recorder--begin run (list message) nil nil)
          (aset text 1 ?y)))
      (ende-recorder--drain)
      (should (equal (ende-recorder-test--rows
                      "SELECT q.ordinal,CAST(c.bytes AS TEXT),instr(p.bytes,'bold')>0,instr(p.bytes,'\"b\"')>0
                         FROM messages m JOIN requests q ON m.request=q.id JOIN blobs c ON c.hash=m.content
                         JOIN blobs p ON p.hash=m.payload ORDER BY q.ordinal")
                     '((1 "λabc" 0 0) (2 "λabc" 0 0) (3 "λabc" 0 1) (4 "λxbc" 0 1) (5 "λxbc" 1 1)))))))

(ert-deftest ende-recorder/append-sends-only-the-suffix-and-compaction-resets-the-stream ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run 1 'chat nil nil))
           (prefix (list (cons "user" (make-string 4096 ?a))))
           (extended (append prefix '(("tool" . "tail")))))
      (ende-recorder--begin run prefix nil nil)
      (ende-recorder-test--await)
      (let ((before (plist-get (ende-recorder-health) :logical-bytes)))
        (ende-recorder--begin run extended nil nil)
        (ende-recorder-test--await)
        (should (< 0 (- (plist-get (ende-recorder-health) :logical-bytes) before) 4096)))
      (ende-recorder--begin run extended nil nil)
      (ende-recorder--begin run prefix nil nil)
      (ende-recorder--begin run extended '(:request-phase compact) nil)
      (ende-recorder--begin run extended nil nil)
      (should (equal (ende-recorder-test--rows "SELECT count(*),count(DISTINCT stream) FROM message_rows") '((7 4))))
      (should (equal (ende-recorder-test--rows "SELECT count(*) FROM messages") '((10)))))))

(ert-deftest ende-recorder/lost-resume-recovers-on-main-without-further-writes ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run nil 'inference nil nil))
           (turn (ende-recorder--begin run nil nil nil))
           (chunks (cl-loop for i below 200 collect (format "item %d" i)))
           (transaction (symbol-function 'ende-recorder--send))
           (ende-queue-ui--buffer nil) thread)
      (ende-recorder-test--await)
      (dolist (chunk chunks) (ende-recorder-received turn chunk))
      ;; Force a slice boundary, then lose the timer but not its handle.
      (ende-recorder--drain)
      (should ende-recorder--in-flight)
      (let ((pending (plist-get (ende-recorder-health) :pending))
            (watchdog ende-recorder--watchdog))
        (should (= pending 200))
        (should (memq watchdog timer-list))
        (cancel-timer ende-recorder--timer)
        (should-not (memq ende-recorder--timer timer-list))
        (should-not ende-recorder--receive-timer)
        (cl-letf (((symbol-function 'ende-recorder--send)
                   (lambda (file fn)
                     (unless thread
                       (setq thread (current-thread))
                       (ende-recorder-received turn "appended during recovery"))
                     (funcall transaction file fn))))
          (ende-test--wait-for (lambda () (not ende-recorder--pending))
                               :timeout 6 :description "watchdog recovery through the final commit"))
        (should (eq thread main-thread))
        (should-not (memq watchdog timer-list))
        (should-not (or ende-recorder--watchdog ende-recorder--timer ende-recorder--tail))
        (let ((summary (plist-get (ende-recorder-health) :last-recovery)))
          (should (eq (plist-get summary :cause) 'missing-timer))
          (should (= (plist-get summary :committed) (1+ pending)))
          (should (>= (plist-get summary :duration) 0))
          (should (numberp (plist-get summary :time)))))
      (should (equal (mapcar #'car (ende-recorder-test--rows
                                    "SELECT CAST(bytes AS TEXT) FROM events JOIN blobs ON hash=payload ORDER BY seq"))
                     (append chunks '("appended during recovery")))))))

(ert-deftest ende-recorder/distinguishes-bursts-lag-and-stalled-progress ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run nil 'inference nil nil))
           (turn (ende-recorder--begin run nil nil nil))
           (start (- (float-time) 11)))
      (ende-recorder-test--await)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) start)))
        (dotimes (_ 1001) (ende-recorder-received turn "chunk")))
      (ende-recorder--check-progress ende-recorder--stats (+ start 9))
      (should (eq (plist-get (ende-recorder-health) :state) 'healthy))
      (cancel-timer ende-recorder--watchdog)
      (ende-recorder-received turn "tail")
      (should (memq ende-recorder--watchdog timer-list))
      (ende-recorder--commit run 0)
      (ende-recorder--ack t)
      (ende-recorder--watch)
      (should (eq (plist-get (ende-recorder-health) :state) 'lagging))
      (let ((timer ende-recorder--receive-timer))
        (should (memq timer timer-list))
        (ende-recorder--check-progress ende-recorder--stats (+ (float-time) 11))
        (should-not (memq timer timer-list))
        (should (eq (plist-get (ende-recorder-health) :cause) 'no-progress)))
      (ende-test--wait-for (lambda () (not ende-recorder--pending)))
      (should (equal (ende-recorder-test--rows "SELECT count(*) FROM events") '((1002)))))))

(ert-deftest ende-recorder/disabling-stops-in-flight-writes ()
  (ende-recorder-test--with-archive
    (let* (result
           (callbacks (ende-recorder-callbacks '(("user" . "record this"))
                                               (list :on-done (lambda (value) (setq result value))) nil))
           (turn (plist-get callbacks :recording)))
      (ende-recorder-test--await)
      (ende-recorder-received turn "queued")
      (should ende-recorder--pending)
      (let ((ende-dev-recording-enabled nil))
        (ende-recorder--drain)
        (should-not ende-recorder--pending)
        (should-not ende-recorder--watchdog)
        (should (zerop (plist-get (ende-recorder-health) :pending)))
        (funcall (plist-get callbacks :on-done) "don't record this"))
      (should (equal result "don't record this"))
      (should-not (ende-recorder-test--rows "SELECT seq FROM events"))
      (should (equal (ende-recorder-test--rows "SELECT direction FROM messages") '(("input")))))))

(ert-deftest ende-recorder/lock-duration-is-independent-of-queue-age ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run nil 'inference nil nil))
           (turn (ende-recorder--begin run nil nil nil))
           (db (sqlite-open ende-dev-database-file)))
      (unwind-protect
          (progn
            (ende-recorder-test--await)
            (sqlite-execute db "BEGIN IMMEDIATE")
            (ende-recorder-received turn "old")
            (setf (nth 2 (car ende-recorder--pending)) (- (float-time) 3600))
            (let ((start (float-time)))
              (ende-recorder--drain)
              (ende-recorder-test--await)
              (let ((health (ende-recorder-health)))
                (should (eq (plist-get health :state) 'healthy))
                (should (>= (plist-get health :locked-since) start))
                (should (> (plist-get health :retry-at) start))))
            (ende-recorder-received turn "new")
            (should (= (plist-get (ende-recorder-health) :pending) 2))
            (let ((retry ende-recorder--timer))
              (ende-recorder--check-progress ende-recorder--stats
                                             (+ 10 (plist-get (ende-recorder-health) :locked-since)))
              (should (eq (plist-get (ende-recorder-health) :state) 'blocked))
              (should (memq retry timer-list)))
            (should-not (ende-recorder-run-failed run)))
        (sqlite-close db))
      (ende-test--wait-for (lambda () (not ende-recorder--pending)))
      (should-not (plist-get (ende-recorder-health) :locked-since))
      (should-not (plist-get (ende-recorder-health) :retry-at))
      (should (equal (ende-recorder-test--rows
                      "SELECT CAST(bytes AS TEXT) FROM events JOIN blobs ON hash=payload ORDER BY seq")
                     '(("old") ("new")))))))

(ert-deftest ende-recorder/unknown-commit-is-not-replayed ()
  (ende-recorder-test--with-archive
    (let* ((run (ende-recorder-start-run nil 'inference nil nil))
           (turn (ende-recorder--begin run nil nil nil))
           (worker ende-recorder--worker))
      (ende-recorder-test--await)
      (set-process-filter worker (lambda (process _reply) (process-put process :reply "uncertain\n")))
      (ende-recorder-received turn "committed")
      (ende-recorder--drain)
      (ende-recorder-test--await)
      (should (eq (plist-get (ende-recorder-health) :cause) 'commit-uncertain))
      (ende-recorder-received turn "later")
      (should-error (ende-recorder-retry-now) :type 'user-error)
      (ende-recorder--shutdown)
      (should-not ende-recorder--watchdog)
      (should (= (plist-get (ende-recorder-health) :pending) 2))
      (should (equal (ende-recorder-test--rows "SELECT count(*) FROM events") '((1)))))))

(ert-deftest ende-recorder/blocked-warnings-escalate-on-growth-only-once ()
  (ende-recorder-test--with-archive
    (let ((ende-queue-ui--buffer nil) (attempts 0) messages warnings)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (when (and format (string-prefix-p "Ende recorder:" format))
                     (push (apply #'format format args) messages))))
                ((symbol-function 'display-warning)
                 (lambda (_ text level &rest _) (push (list level text) warnings))))
        (cl-letf (((symbol-function 'ende-recorder--ensure)
                   (lambda (&rest _) (cl-incf attempts) (error "private failure data"))))
          (let* ((run (ende-recorder-start-run nil 'inference nil nil))
                 (turn (ende-recorder--begin run nil nil nil))
                 (since (plist-get (ende-recorder-health) :blocked-since)))
            (cl-flet ((tick (seconds) (ende-recorder--check-progress ende-recorder--stats (+ since seconds))))
              (tick 59)
              (should-not warnings)
              (tick 60)
              (should (equal (mapcar #'car warnings) '(:warning)))
              (ende-recorder-retry-now)
              (tick 300)
              (should (= (length warnings) 1))
              (dotimes (_ 20) (ende-recorder-received turn "more"))
              (tick 301)
              (should (= (plist-get (ende-recorder-health) :growth) 20))
              (ende-recorder-start-run nil 'another nil nil)
              (tick 400)
              (should (equal (mapcar #'car warnings) '(:error :warning)))
              (should (= (length messages) 1))
              (should-not (string-search "private" (prin1-to-string (list warnings messages))))
              (should (= attempts 2)))))
        (ende-recorder-retry-now)
        (ende-test--wait-for (lambda () (not ende-recorder--pending)))
        (should (= (length messages) 3))
        (should (string-match-p "23 writes" (car messages)))
        (should (equal (ende-recorder-test--rows "SELECT count(*) FROM runs") '((2))))
        (should (equal (ende-recorder-test--rows "SELECT count(*) FROM events") '((20))))))))

(ert-deftest ende-recorder/private-content-addressed-archive ()
  (ende-recorder-test--with-archive
    (let ((bytes (unibyte-string 0 128 255 65)))
      (ende-recorder--transaction
       ende-dev-database-file
       (lambda (db)
         (dotimes (_ 2) (ende-recorder--blob db bytes))
         (dolist (file (seq-filter #'file-exists-p (ende-file-sqlite-files ende-dev-database-file)))
           (should (= (file-modes file) #o600)))
         (should (file-exists-p (concat ende-dev-database-file "-wal")))))
      (should (equal (ende-recorder-test--rows "SELECT hash,hex(bytes),typeof(bytes) FROM blobs")
                     (list (list (secure-hash 'sha256 bytes) "0080FF41" "blob"))))
      (should (equal (ende-recorder-test--rows "PRAGMA user_version") '((3)))))))

(ert-deftest ende-recorder/reject-before-mutation ()
  (dolist (kind '(symlink sidecar foreign newer))
    (ende-recorder-test--with-archive
      (let* ((target (expand-file-name "original" dir))
             (file (if (eq kind 'symlink) target ende-dev-database-file))
             (bytes (lambda () (with-temp-buffer (set-buffer-multibyte nil)
                                                 (insert-file-contents-literally file) (buffer-string)))))
        (if (eq kind 'foreign)
            (let ((db (sqlite-open file)))
              (sqlite-execute db "CREATE TABLE unrelated(note TEXT)") (sqlite-close db)
              (set-file-modes file #o600))
          (ende-recorder--transaction file #'ignore))
        (pcase kind
          ('symlink (make-symbolic-link target ende-dev-database-file))
          ('sidecar (make-symbolic-link target (concat file "-wal")))
          ('newer (let ((db (sqlite-open file))) (sqlite-execute db "PRAGMA user_version=4") (sqlite-close db))))
        (let ((before (funcall bytes)) (mode (file-modes file)) (names (directory-files dir)))
          (should-error (ende-recorder--transaction ende-dev-database-file (lambda (_) (ert-fail "writer ran"))))
          (should (equal before (funcall bytes)))
          (should (equal mode (file-modes file)))
          (should (equal names (directory-files dir))))))))

(ert-deftest ende-recorder/writers-recover-after-kill ()
  :tags '(integration)
  (ende-recorder-test--with-archive
    (let (child)
      (unwind-protect
          (progn
            (setq child
                  (ende-lock-test--start
                   `(progn
                      (add-to-list 'load-path ,(file-name-directory (locate-library "ende-recorder")))
                      (setq ende-dev-database-file ,ende-dev-database-file ende-dev-recording-enabled t)
                      (require 'ende-recorder)
                      (let* ((run (ende-recorder-start-run nil 'writer nil nil))
                             (turn (ende-recorder--begin run nil nil nil)))
                        (ende-recorder-prepared turn "offered" nil nil)
                        (ende-recorder-delivered turn)
                        (ende-recorder-received turn "committed child event")
                        (ende-recorder--shutdown)
                        (ende-recorder--transaction
                         ende-dev-database-file
                         (lambda (db)
                           (sqlite-execute db "INSERT INTO events(attempt,kind,time,payload) VALUES(?,'receive',?,?)"
                                           (vector (ende-recorder-turn-attempt turn) (float-time)
                                                   (ende-recorder--blob db "uncommitted")))
                           (message "transaction open") (sleep-for 60)))))))
            (ende-lock-test--await child "transaction open")
            (ende-responses-ws-test--with-server
              (let (progress reply failure)
                (ende-llm-default '(("user" . "Stream through contention"))
                                  (list :on-event (lambda (event) (when (equal (plist-get event :text) "streaming") (setq progress t)))
                                        :on-done (lambda (value) (setq reply value)) :on-error (lambda (err) (setq failure err)))
                                  (ende-responses-ws-test--profile 1))
                (ende-test--wait-for (lambda () (or wires failure)))
                (should-not failure)
                (dolist (frame '("{\"type\":\"response.created\",\"response\":{\"id\":\"locked\"}}"
                                 "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"id\":\"m\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[]}}"
                                 "{\"type\":\"response.output_text.delta\",\"output_index\":0,\"item_id\":\"m\",\"delta\":\"streaming\"}"))
                  (ende-responses-ws-test--event (car sockets) frame))
                (ende-test--wait-for (lambda () (or progress failure)))
                (should-not failure)
                (should (and (process-live-p child) ende-recorder--timer))
                (ende-responses-ws-test--event
                 (car sockets) "{\"type\":\"response.completed\",\"response\":{\"id\":\"locked\",\"output\":[{\"id\":\"m\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"streaming\"}]}]}}")
                (ende-test--wait-for (lambda () (or reply failure)))
                (should (equal (plist-get reply :content) "streaming"))))
            (should (equal (ende-recorder-test--rows "SELECT count(*) FROM events") '((2))))
            (signal-process child 'SIGKILL)
            (ende-test--wait-for (lambda () (not ende-recorder--pending)))
            (should (equal (ende-recorder-test--rows
                            "SELECT r.kind,r.status,e.kind,count(*) FROM events e JOIN attempts a ON a.id=e.attempt
                             JOIN requests q ON a.request=q.id JOIN runs r ON r.id=q.run GROUP BY r.kind,e.kind ORDER BY r.kind,e.kind")
                           '(("inference" "succeeded" "receive" 4) ("inference" "succeeded" "send" 1)
                             ("writer" nil "receive" 1) ("writer" nil "send" 1))))
            (should-not (ende-recorder-test--rows "SELECT hash FROM blobs WHERE CAST(bytes AS TEXT)='uncommitted'"))
            (should (equal (ende-recorder-test--rows "PRAGMA integrity_check") '(("ok"))))
            (should-not (ende-recorder-test--rows "PRAGMA foreign_key_check")))
        (ende-lock-test--stop child)))))

(ert-deftest ende-recorder/one-archive-across-projects-and-org-stores ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((ende-llm-function
           (ende-test--fake-llm (cl-loop for name in '("first" "second" "loose") append
                                         (list '(:content "" :tool-calls ((:id "lookup" :name "unknown" :arguments "{}"))) name)))))
      (dolist (name '("first" "second" "loose"))
        (let ((root (expand-file-name name dir)))
          (make-directory root)
          (unless (equal name "loose") (should (zerop (call-process "git" nil nil nil "init" "-q" root))))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory root) buffer-file-name (expand-file-name "chat.org" root))
            (insert "#+ENDE_TOOL_STORE_FILE: " name "-tools.sqlite\n* Chat\n** Question\n" name "?\n")
            (org-mode)
            (ende-mode 1)
            (ende-test--chat-goto "** Question")
            (should (equal (ende-tool-store--filename) (expand-file-name (concat name "-tools.sqlite") root)))
            (let ((job (ende-ask)))
              (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed))
                                   :description (format "chat in %s" name)))
            (should (file-regular-p (ende-tool-store--filename))))))
      (should (equal (ende-recorder-test--rows
                      "SELECT runs.source,runs.status,CAST(bytes AS TEXT) FROM runs JOIN requests ON run=runs.id
                       JOIN messages ON messages.request=requests.id JOIN blobs ON hash=content
                       WHERE direction='output' AND length(bytes)>0 ORDER BY runs.rowid")
                     (mapcar (lambda (s) (list (expand-file-name (concat s "/chat.org") dir) "completed" s))
                             '("first" "second" "loose")))))))

(ert-deftest ende-recorder/internal-phases-and-non-chat-work-remain-distinct ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((ende-test--title-prelude t)
          (ende-llm-function
           (ende-test--fake-llm '((:content "Title-only prose" :tool-calls
                                   ((:id "title" :name "generate_title" :arguments "{\"title\":\"A title\"}")))
                                  "Chat answer" "Summary" "Insertion"))))
      (cl-flet ((complete (job)
                  (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                  (should (eq (ende-job-state job) 'completed))))
        (with-temp-buffer
          (org-mode) (insert "* Conversation\nEarlier information.\n** Question\nWhat happened?\n** Compact\nKeep decisions.\n")
          (ende-test--chat-goto "** Question") (complete (ende-ask))
          (ende-test--chat-goto "** Compact") (complete (ende-compact)))
        (with-temp-buffer
          (insert "Plain document.\n")
          (complete (ende-enqueue (ende-test--dashboard-request (ende-provider-profile 'local))))
          (should (string-search "Insertion" (buffer-string)))))
      (should (equal (ende-recorder-test--rows
                      "SELECT kind,phase,CAST(bytes AS TEXT) FROM runs JOIN requests r ON run=runs.id
                       JOIN messages ON request=r.id JOIN blobs ON hash=content WHERE direction='output' ORDER BY r.rowid")
                     '(("chat" "title" "Title-only prose") ("chat" "work" "Chat answer")
                       ("chat-compact" "compact" "Summary") ("insert" "work" "Insertion"))))
      (should (equal (ende-recorder-test--rows
                      "SELECT count(*),count(DISTINCT conversation),count(DISTINCT question),count(DISTINCT org_request)
                         FROM run_context") '((2 1 2 2))))
      (should-not (ende-recorder-test--rows
                   "SELECT request FROM messages JOIN requests r ON request=r.id JOIN blobs ON hash=payload
                    WHERE direction='input' AND r.phase='work' AND instr(bytes,'Title-only prose')")))))

(ert-deftest ende-recorder/write-failure-buffers-the-same-run-without-blocking-chat ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    ;; Inject inside a synchronous transaction on a not-yet-migrated file.
    (let ((ende-recorder--new-version 1)
          (write (symbol-function 'ende-recorder--message)) (failures 0)
          (ende-llm-function (ende-test--fake-llm '("accepted"))))
      (cl-letf (((symbol-function 'ende-recorder--message)
                 (lambda (db id direction &rest rest)
                   (if (equal direction "output")
                       (progn (cl-incf failures) (error "injected record failure"))
                     (apply write db id direction rest)))))
        (with-temp-buffer
          (org-mode) (insert "* Question\nAsk.\n") (goto-char (point-min))
          (should (eq (ende-job-state (ende-ask)) 'completed))
          (should (search-forward "accepted" nil t))))
      (should (= failures 1))
      (let ((health (ende-recorder-health)))
        (should (eq (plist-get health :state) 'blocked))
        (should (= (plist-get health :pending) 2))
        (should-not (string-search "injected" (prin1-to-string health))))
      (should (equal (ende-recorder-test--rows "SELECT finished,status FROM attempts") '((nil nil))))
      (should (equal (ende-recorder-test--rows "SELECT finished,status FROM runs") '((nil nil))))
      (ende-recorder-retry-now)
      (ende-test--wait-for (lambda () (not ende-recorder--pending)))
      (let ((health (ende-recorder-health)))
        (should (eq (plist-get health :state) 'healthy))
        (should (= (plist-get (plist-get health :last-recovery) :committed) 2)))
      (should (equal (ende-recorder-test--rows "SELECT status FROM attempts") '(("succeeded"))))
      (should (equal (ende-recorder-test--rows "SELECT status FROM runs") '(("completed")))))))

(defun ende-recorder-test--call (messages profile)
  "Run the actual provider and return (RESULT . ERROR)."
  (let ((ende-provider-discovery-enabled nil) outcome)
    (ende-llm-default messages
                      (list :on-done (lambda (value) (setq outcome (cons value nil)))
                            :on-error (lambda (value) (setq outcome (cons nil value))))
                      profile)
    (ende-test--wait-for (lambda () outcome))))

(ert-deftest ende-recorder/tool-executions-belong-to-their-originating-attempt ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((ende-llm-function (ende-test--fake-llm nil t))
          (ende-custom-providers (ende-test--custom-profile 'local :max-concurrency 2 :parallel t))
          (args "{ \"title\": \"Inspecting λ\", \"status\": \"Private child detail\" }")
          (spawn (lambda (id) (list :id id :name "spawn_agent" :arguments
                                    (json-encode `((title . ,id) (task . ,(concat "Task " id))))))))
      (with-temp-buffer
        (org-mode)
        (insert (ende-test--chat-config-block '((tools spawn_agent) (agent-config worker) (spawn-agent-config worker)))
                "* Question\nDelegate twice.\n")
        (ende-test--chat-goto "* Question")
        (let ((job (ende-ask)))
          (cl-labels ((request (owner n)
                        (ende-test--wait-for
                         (lambda () (nth n (cl-remove-if-not
                                            (lambda (c) (eql (plist-get (plist-get c :options) :job-id) (ende-job-id owner)))
                                            ende-test--calls)))))
                      (answer (owner n value) (ende-test--callback (request owner n) :on-done value)))
            (answer job 0 (list :tool-calls (mapcar spawn '("A" "B"))))
            (pcase-let ((`(,a ,b) (ende-job-children job)))
              (should (equal (mapcar #'ende-job-title (list a b)) '("A" "B")))
              (answer b 0 (list :tool-calls
                                (list (list :id "x" :name "about_thinking" :arguments args)
                                      (list :id "y" :name "about_thinking" :arguments args)
                                      '(:id "z" :name "unavailable" :arguments "{}"))))
              (let* ((follow (request b 1))
                     (contents (cl-loop for m in (plist-get follow :messages) when (equal (plist-get m :role) "tool")
                                        collect (plist-get m :content))))
                (should (equal (length contents) 3))
                (should (equal (car contents) (cadr contents)))
                (ende-test--callback follow :on-done '(:content "B answer"))
                (answer a 0 '(:content "A answer"))
                (let* ((follow (request job 1))
                       (parent-input (plist-get follow :messages)))
                  (should-not (string-search "Private child detail" (prin1-to-string parent-input)))
                  (should (equal (cl-loop for m in parent-input when (equal (plist-get m :role) "tool") collect (plist-get m :tool-call-id))
                                 '("A" "B")))
                  (ende-test--callback follow :on-done '(:content "Parent answer")))
                (should (eq (ende-job-state job) 'completed))
                (should (equal (ende-recorder-test--rows
                                "SELECT provider_id,r.job,c.role FROM runs r JOIN tools t ON r.parent_call=t.id
                                  JOIN run_context c ON c.run=r.id ORDER BY t.finished")
                               (list (list "B" (ende-job-id b) "worker") (list "A" (ende-job-id a) "worker"))))
                (should (equal (ende-recorder-test--rows
                                "SELECT r.job,q.ordinal,t.provider_id,t.status,t.finished>=t.started,CAST(o.bytes AS TEXT)
                                 FROM tools t JOIN attempts a ON t.attempt=a.id JOIN requests q ON q.id=a.request
                                 JOIN runs r ON r.id=q.run JOIN blobs o ON o.hash=t.result WHERE r.job=? ORDER BY t.rowid"
                                (vector (ende-job-id b)))
                               (cl-mapcar (lambda (id status text) (list (ende-job-id b) 1 id status 1 text))
                                          '("x" "y" "z") '("succeeded" "succeeded" "failed") contents)))
                (should (equal (ende-recorder-test--rows
                                "SELECT count(DISTINCT id),count(DISTINCT result),b.bytes,length(b.bytes) FROM tools
                                 JOIN blobs b ON hash=arguments WHERE name='about_thinking' GROUP BY arguments")
                               (list (list 2 1 (encode-coding-string args 'utf-8-unix) (string-bytes args)))))
                (should (equal (caar (ende-recorder-test--rows "SELECT CAST(bytes AS TEXT) FROM tools JOIN blobs ON hash=error"))
                               (gethash "error" (json-parse-string (nth 2 contents)))))
                (should (equal (mapcar (lambda (row) (read (car row)))
                                       (ende-recorder-test--rows
                                        "SELECT CAST(bytes AS TEXT) FROM events JOIN blobs ON hash=payload WHERE kind='progress' ORDER BY seq"))
                               (make-list 2 '("Inspecting λ" "Private child detail"))))))))))))

(ert-deftest ende-recorder/child-startup-spawn-resumes-into-its-first-real-request ()
  (ende-test--reset)
  (ende-recorder-test--with-archive
    (let ((ende-llm-function
           (ende-test--fake-llm
            (list (list :tool-calls (list (list :id "delegate" :name "spawn_agent" :arguments
                                                (json-encode '(:title "Review" :task "Review it." :startup_calls
                                                               [(:name "spawn_agent" :arguments (:title "Check" :task "Check it."))])))))
                  "Fresh from checker." "Review finished." "Done.") t)))
      (with-temp-buffer
        (org-mode)
        (insert (ende-test--chat-config-block '((tools spawn_agent) (spawn-agent-config reviewer)
                                                (agent-config reviewer (tools spawn_agent) (spawn-agent-config checker))
                                                (agent-config checker)))
                "* Question\nDelegate.\n")
        (ende-test--chat-goto "* Question")
        (let ((root (ende-ask)))
          (ende-test--complete-call (ende-test--wait-for (lambda () (car ende-test--calls))))
          (let* ((request (ende-test--wait-for (lambda () (nth 1 ende-test--calls))))
                 (child (car (ende-job-children root))) (checker (car (ende-job-children child))))
            (should (eq (ende-job-state child) 'suspended))
            (should (zerop (ende-transcript-round (ende-job-transcript child))))
            (should (= (plist-get (plist-get request :options) :job-id) (ende-job-id checker)))
            (ende-test--complete-call request)
            (dolist (i '(2 3))
              (ende-test--complete-call (ende-test--wait-for (lambda () (nth i ende-test--calls)))))
            (should (eq (ende-job-state root) 'completed))
            (should (= (ende-job-tool-call-count child) 1))
            (should (equal (ende-recorder-test--rows
                            "SELECT r.job,q.ordinal,m.role FROM runs r JOIN requests q ON q.run=r.id
                             JOIN messages m ON m.request=q.id JOIN blobs b ON b.hash=m.content
                             WHERE m.direction='input' AND instr(b.bytes,'Fresh from checker.')")
                           (list (list (ende-job-id child) 1 "user"))))
            (should (equal (ende-recorder-test--rows
                            "SELECT r.job,t.provider_id FROM tools t JOIN attempts a ON a.id=t.attempt
                             JOIN requests q ON q.id=a.request JOIN runs r ON r.id=q.run WHERE t.name='spawn_agent'")
                           (list (list (ende-job-id root) "delegate"))))))))))

(ert-deftest ende-recorder/loopback-http-application-bytes ()
  :tags '(integration)
  (ende-recorder-test--with-archive
    (let* ((body (encode-coding-string
                  (concat "data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"native λ\"}}]}\r\n\r\n"
                          "data: {\"choices\":[{\"delta\":{\"content\":\"<think>display</think>résultat\"}}]}\r\n\r\n"
                          "data: {\"choices\":[{\"delta\":{\"images\":[{\"image_url\":{\"url\":\"data:image/png;base64,"
                          (base64-encode-string ende-artifact-test-png t) "\"}}]}}]}\r\n\r\n"
                          "data: {\"choices\":[],\"usage\":{\"completion_tokens\":7}}\r\n\r\ndata: [DONE]\r\n\r\n")
                  'utf-8-unix))
           (server (ende-test--web-http-server
                    (list (cons "/chat" (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                                "Set-Cookie: session=not-archived-cookie\r\n"
                                                (format "Content-Length: %d\r\n\r\n" (length body)) body)))
                    nil nil t))
           (profile (list :name 'fixture :api 'openai-chat-completions :auth-method 'none
                          :model "vision" :image-input t :temperature 0.2
                          :url (format "http://127.0.0.1:%s/chat" (plist-get server :port))
                          :controls '((:temperature :path ("temperature")))
                          :request-headers '("X-Test: not-archived-header")))
           (path (expand-file-name "original.png" dir))
           (coding-system-for-write 'no-conversion)
           (_ (write-region ende-artifact-test-png nil path nil 'silent))
           (source (ende-artifact-file-part path 1))
           (messages '(("system" . "Unicode λ") ("user" . "Cookie: application payload")))
           (image-messages (append messages (list (list :role "user" :content (list source))))))
      (unwind-protect
          (progn
            (dolist (input (list messages image-messages))
              (let* ((outcome (ende-recorder-test--call input profile))
                     (result (car outcome)))
                (should-not (cdr outcome))
                (should (equal (plist-get result :content) "résultat"))
                (should (equal (plist-get result :reasoning-content) "native λ"))
                (should (string-search "display" (plist-get result :thinking)))
                (should (= (plist-get result :tokens) 7))
                (should (equal (plist-get (car (last (plist-get result :output-parts))) :bytes) ende-artifact-test-png))
                (let* ((request (cdr (car (last (funcall (plist-get server :requests))))))
                       (split (string-search "\r\n\r\n" request)) (wire (substring request (+ split 4)))
                       (attempt (caar (ende-recorder-test--rows "SELECT id FROM attempts ORDER BY rowid DESC LIMIT 1")))
                       (values (vector attempt))
                       (chunks (ende-recorder-test--rows
                                "SELECT kind,bytes FROM events JOIN blobs ON hash=payload WHERE attempt=? ORDER BY seq" values))
                       (settings (read (caar (ende-recorder-test--rows
                                              "SELECT bytes FROM attempts a JOIN requests r ON r.id=a.request
                                               JOIN blobs ON hash=settings WHERE a.id=?" values)))))
                  (should (string-search "not-archived-header" (substring request 0 split)))
                  (should (string-search "Cookie: application payload" wire))
                  (should (equal (car chunks) (list "send" wire)))
                  (should (equal (mapconcat #'cadr (cdr chunks) "") body))
                  (should (equal (plist-get settings :model) "vision"))
                  (should (equal (plist-get settings :temperature) 0.2))
                  (should (ende-protocol-json-equal-p
                           (mapcar (lambda (row) (read (decode-coding-string (car row) 'utf-8-unix)))
                                         (ende-recorder-test--rows
                                          "SELECT bytes FROM attempts a JOIN messages m ON m.request=a.request
                                           JOIN blobs ON hash=m.payload WHERE a.id=? ORDER BY m.direction,m.ordinal" values))
                                 (append input (list result)))))))
            (delete-file path)
            (should (cdr (ende-recorder-test--call image-messages profile)))
            (should (= (length (funcall (plist-get server :requests))) 2))
            (should (equal (ende-recorder-test--rows
                            "SELECT status,prepared IS NULL,finished>=started,
                              (SELECT count(*) FROM events WHERE attempt=a.id AND kind='send') FROM attempts a ORDER BY rowid")
                           '(("succeeded" 0 1 1) ("succeeded" 0 1 1) ("failed" 1 1 0))))
            (should (equal (ende-recorder-test--rows
                            "SELECT message,part,media,bytes FROM attachments JOIN blobs ON hash=payload")
                           (list (list 2 0 "image/png" ende-artifact-test-png))))
            (should-not (ende-recorder-test--rows
                         "SELECT hash FROM blobs WHERE instr(bytes, 'not-archived-cookie') OR instr(bytes,'not-archived-header')")))
        (funcall (plist-get server :stop))))))

(provide 'ende-recorder-test)
;;; ende-recorder-test.el ends here
