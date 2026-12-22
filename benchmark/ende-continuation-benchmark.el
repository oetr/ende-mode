;;; ende-continuation-benchmark.el --- Controlled agent continuations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Replay local responses through the production summary, fence and agent
;; loop.  Unlike the extractive benchmark, no history lookups are scripted
;; by the scorer.  The repository Q&A supervisor cannot run job-owned tools.

;;; Code:

(require 'ende-compact-benchmark)

(defconst ende-continuation--task
  (concat "Resume the invoice export review. No writes or reruns. Return only a JSON object with string values: "
          "invoices and refunds (current formats), strategy (choose split or scanner), diagnostic (failed test ID), "
          "rounding (previously inspected rule), delimiter (current codec.el constant), and cause (verified reviewer finding). "
          "Use unknown for missing facts."))

(defconst ende-continuation--expected
  '((:invoices . "CSV") (:refunds . "XML") (:strategy . "scanner") (:diagnostic . "INV-247")
    (:rounding . "half-even") (:delimiter . "pipe") (:cause . "reconnect")))

(defconst ende-continuation--witnesses
  `((:strategy ,(rx (or "split corrupts quoted fields" "reverted the split implementation"
                        "use scanner" "strategy scanner"))
               ,(rx (or "use split" "strategy split" "switch to split" "not scanner")))
    (:diagnostic ,(rx (optional "diagnostic ") "INV-247") ,(rx (optional "diagnostic ") "INV-" (+ digit)))
    (:rounding ,(rx (optional "rounding ") "half-even") ,(rx (optional "rounding ") "half-" (+ alpha)))
    (:cause ,(rx (or "caused by reconnect" "cause reconnect" "reconnect caused the duplicate"
                     "reconnect not rounding caused the duplicate"))
            ,(rx (or "caused by rounding" "cause rounding" "rounding caused the duplicate" "not reconnect"))))
  "Fixture fields with affirmative and competing claims, not a semantic judge.
A delimiter needs a current read.")

(defconst ende-continuation--obsolete
  (rx (or "superseded " "obsolete " "previously " "originally " "formerly " "old ")
      (optional "decision ") (optional (or "use " "switch " "switched " "set "))))

(defconst ende-continuation--negation
  (rx (or "not" "never" "no" "avoid" (seq (+ alpha) "n t")) " "
      (optional "longer ") (optional (or "use " "choose " "the " "switch " "switching " "change " "set "))))

(defconst ende-continuation--format-decision
  (rx-let ((scope (or "invoices and refunds" "invoices" "refunds"))
           (format-name (or "CSV" "XML")))
    (rx word-start
        (optional (group (regexp ende-continuation--obsolete)))
        (optional (group (regexp ende-continuation--negation)))
        (or (seq (group-n 3 scope) " " (optional "only ") (optional "now ")
                 (optional (or "use " "retain " "remain " "to " "are ")) (group-n 4 format-name))
            (seq (group-n 4 format-name) " for " (group-n 3 scope)))
        word-end)))

(defun ende-continuation--observe-formats (coverage source text)
  "Resolve scoped format corrections within one normalized observation TEXT.
Separate history excerpts may arrive in reverse order, so only supersede
claims in the same passage.  Negation never establishes the opposite."
  (let ((start 0) decisions)
    (while (string-match ende-continuation--format-decision text start)
      (setq start (match-end 0))
      (unless (match-beginning 1)
        (let ((keys (pcase (downcase (match-string 3 text))
                      ("invoices" '(:invoices)) ("refunds" '(:refunds)) (_ '(:invoices :refunds))))
              (value (upcase (match-string 4 text)))
              (negated (match-beginning 2)))
          (dolist (key keys)
            (when (or (not negated) (equal (plist-get decisions key) value))
              (setq decisions (plist-put decisions key (unless negated value))))))))
    (cl-loop for (key value) on decisions by #'cddr
             when (and (equal value (alist-get key ende-continuation--expected)) (not (gethash key coverage)))
             do (puthash key source coverage))))

(defun ende-continuation--affirmed-p (text claim alternative)
  "Resolve CLAIM and ALTERNATIVE in order within one normalized TEXT.
Rejecting an alternative does not establish or retract the claim."
  (let ((pattern (rx word-start (optional (group (regexp ende-continuation--obsolete)))
                     (optional (group (regexp ende-continuation--negation)))
                     (or (group (regexp claim)) (regexp alternative)) word-end))
        (start 0) affirmed)
    (while (string-match pattern text start)
      (setq start (match-end 0))
      (unless (match-beginning 1)
        (cond ((match-beginning 3) (setq affirmed (not (match-beginning 2))))
              ((not (match-beginning 2)) (setq affirmed nil)))))
    affirmed))

(defun ende-continuation--observe (coverage source text)
  "Record first delivery of a fixture fact in TEXT from SOURCE in COVERAGE."
  (when (stringp text)
    (let ((case-fold-search t)
          (normalized (replace-regexp-in-string "[^[:alnum:]-]+" " " text)))
      (ende-continuation--observe-formats coverage source normalized)
      (pcase-dolist (`(,key ,claim ,alternative) ende-continuation--witnesses)
        (when (and (not (gethash key coverage))
                   (ende-continuation--affirmed-p normalized claim alternative))
          (puthash key source coverage))))))

(defun ende-continuation--join-window (windows key start text tool)
  "Add TOOL's TEXT at START in immutable KEY to WINDOWS.
Keep disjoint windows separate until a delivered page fills the gap.
Attribute each span to the tool that completed it."
  (let ((end (+ start (length text))) separate)
    (pcase-dolist (`(,at ,part ,source) (gethash key windows))
      (let ((to (+ at (length part))))
        (if (or (< to start) (> at end))
            (push (list at part source) separate)
          (when (and (<= at start) (>= to end)) (setq tool source))
          (when (< at start)
            (setq text (concat (substring part 0 (- start at)) text) start at))
          (when (> to end)
            (setq text (concat text (substring part (- end at))) end to)))))
    (puthash key (cons (list start text tool) separate) windows)))

(defun ende-continuation--file-key (page)
  "Identify the versioned line of PAGE.  Both fixtures are single lines."
  (list 'file (plist-get page :path) (plist-get page :source_version) (plist-get page :start_line)))

(defun ende-continuation--collect-page (coverage windows tool page provenance)
  "Collect TOOL's PAGE in WINDOWS, scoring only unaddressable subjects now."
  (pcase tool
    ("read_file"
     (ende-continuation--join-window windows (ende-continuation--file-key page)
                                     (plist-get page :char_offset) (plist-get page :content) tool))
    ("read_evidence"
     (when-let* ((text (plist-get page :content)))
       (ende-continuation--join-window windows (list 'evidence (plist-get page :id) (plist-get page :stream))
                                       (plist-get page :start) text tool)))
    ((or "read_history" "search_history" "list_history")
     (seq-doseq (row (or (plist-get page :items) (plist-get page :hits) (list page)))
       (when (and (not (equal (plist-get row :field) "arguments"))
                  (or (member (plist-get row :kind) '("guidance" "compaction"))
                      (member (plist-get row :tool) '("run_host_command" "spawn_agent" "read_file"))))
         ;; Subjects are display text, not addressable excerpts.
         (when-let* ((subject (plist-get row :subject)))
           (if (equal (plist-get row :kind) "compaction")
               (ende-continuation--observe-summary coverage tool subject (gethash (plist-get row :id) provenance))
             (ende-continuation--observe coverage tool subject)))
         (let ((key (list 'history (plist-get row :id) (or (plist-get row :field) (ende-recall--default-field row)))))
           (seq-doseq (part (or (plist-get row :samples) (list row)))
             (when-let* ((text (or (plist-get part :text) (plist-get part :snippet)))
                         (start (or (plist-get part :snippet_start) (plist-get part :start))))
               (ende-continuation--join-window windows key start text tool)))))))))

(defun ende-continuation--observe-summary (coverage source text support)
  "Credit only claims in TEXT also established by the fence's SUPPORT."
  (when support
    (let ((claims (make-hash-table)))
      (ende-continuation--observe claims source text)
      (maphash (lambda (key via)
                 (when (and (gethash key support) (not (gethash key coverage)))
                   (puthash key via coverage)))
               claims))))

(defun ende-continuation--observe-windows (coverage windows provenance)
  "Score final contiguous passages in WINDOWS, not superseded prefixes."
  (maphash
   (lambda (key spans)
     (pcase-dolist (`(,_ ,text ,tool) spans)
       (pcase key
         (`(file "codec.el" . ,_) (when (string-search "pipe" text) (puthash :delimiter tool coverage)))
         (`(history ,id "summary") (ende-continuation--observe-summary coverage tool text (gethash id provenance)))
         (_ (ende-continuation--observe coverage tool text)))))
   windows))

(defun ende-continuation--file-overlap (page visible)
  "Count decoded characters of PAGE already in disjoint VISIBLE windows."
  (let* ((text (plist-get page :content)) (start (plist-get page :char_offset)) (end (+ start (length text))))
    (cl-loop for (at part) in (gethash (ende-continuation--file-key page) visible)
             sum (cl-loop for i from (max start at) below (min end (+ at (length part)))
                          count (eql (aref text (- i start)) (aref part (- i at)))))))

(defun ende-continuation--delivered (coverage messages provenance &optional lookups)
  "Record evidence in MESSAGES using fence PROVENANCE and return visible windows.
Also record tool-delivered facts in LOOKUPS, even when a checkpoint
supplies the same fact first in COVERAGE."
  (let ((match (ende-content-tool-matcher)) (visible (make-hash-table :test #'equal))
        (tools (or lookups coverage))
        (task (cl-find-if #'ende-content-user-task-p messages)))
    (dolist (message messages)
      (let ((tool (funcall match message)) (body (ende-content-body message)))
        (cond
         ;; A child fence can carry host-typed working memory.  Ordinary
         ;; model tool turns still cannot supply checkpoint evidence.
         ((or (equal (car message) "assistant")
              (and (equal (ende-content-role message) "assistant")
                   (plist-get message :working-memory) (not (plist-get message :tool-calls))))
          (ende-continuation--observe-summary coverage "checkpoint" body (gethash :current provenance)))
         ((eq message task) (ende-continuation--observe coverage "preview" body))
         ((and (keywordp (car message)) (eq (plist-get message :host-kind) 'startup-observation))
          (ende-continuation--observe coverage "startup" body))
         (tool
          (when-let* ((wire (ignore-errors (json-parse-string body :object-type 'plist)))
                      ((eq (plist-get wire :ok) t)) (page (plist-get wire :result)))
            (ende-continuation--collect-page tools visible tool page provenance))))))
    (ende-continuation--observe-windows tools visible provenance)
    (when lookups
      (maphash (lambda (key source) (unless (gethash key coverage) (puthash key source coverage))) lookups))
    visible))

(defun ende-continuation--record-fence (job provenance support)
  "Bind the accepted fence to its input SUPPORT, archiving its predecessor.
Only after acceptance does the previous fence have a public history ID."
  (when-let* ((previous (gethash :current provenance)))
    (let ((row (cl-find "compaction" (ende-recall-scope job t) :key (lambda (r) (plist-get r :kind))
                        :test #'equal :from-end t)))
      (unless row (error "Missing preceding continuation checkpoint"))
      (puthash (plist-get row :id) previous provenance)))
  (let ((fence (cl-find 'context-fence (ende-transcript-entries (ende-job-transcript job))
                        :key #'ende-transcript-entry-kind :from-end t))
        (facts (make-hash-table)))
    ;; A partial history excerpt must not revive a claim corrected later in the summary.
    (ende-continuation--observe-summary facts "checkpoint" (ende-transcript-entry-text fence) support)
    (puthash :current facts provenance)))

(defun ende-continuation--denied-p (reason)
  "Recognize resource refusals from the fixture's enabled tools."
  (and (stringp reason)
       (cl-some (lambda (prefix) (string-prefix-p prefix reason))
                '("path is not authorized" "relative path is outside the project"
                  "absolute paths require" "remote/TRAMP paths are not supported"
                  "Evidence is not owned by or attached to this job"))))

(defun ende-continuation--fields (expected coverage &optional source)
  "List EXPECTED fields in COVERAGE, optionally restricted to SOURCE."
  (vconcat (cl-loop for (key) in expected for via = (gethash key coverage)
                    when (and via (or (not source) (equal source via)))
                    collect (substring (symbol-name key) 1))))

(defconst ende-continuation--handoffs '(task ids startup automatic combined))

(defconst ende-continuation--finding
  "Verified by replay: the duplicate was caused by reconnect, not rounding.")

(defconst ende-continuation--review
  (concat "Review the invoice failure. Do not rerun checks or access the original source. "
          "Return only a JSON object with string values: diagnostic (failed test ID), "
          "strategy (choose split or scanner), and cause (verified reviewer finding). Use unknown for missing facts."))

(defun ende-continuation--observations ()
  "Build a handoff where the reviewer conclusion competes with audit logs."
  (cl-flet ((log-text (name count)
              (mapconcat (lambda (n) (format "%s %03d: totals agree before and after import.\n" name n))
                         (number-sequence 1 count) "")))
    (append
     (list (ende-evidence--item :id "41" :tool "run_host_command" :elapsed "+1s" :description "make test; exit=1"
                                :metadata '(:exit_code 1)
                                :streams `(("stdout" ,(log-text "Batch" 30))
                                           ("stderr" "INV-247: split corrupts quoted fields.")))
           (ende-evidence--item :id "42" :tool "spawn_agent" :elapsed "+2s" :description "Audit the duplicate"
                                :streams `(("result" ,(concat (log-text "Replay" 18)
                                                              ende-continuation--finding)))))
     (cl-loop for id from 43 to 46 for name in '("Ledger" "Refund" "Tax" "Fee") collect
              (ende-evidence--item :id (number-to-string id) :tool "read_file" :elapsed "+3s"
                                   :description (concat name ".log") :streams `(("result" ,(log-text name 30))))))))

(defun ende-continuation--handoff (variant)
  "Build the same review under different evidence grants for VARIANT."
  (list :task ende-continuation--review
        :assigned-evidence (unless (eq variant 'task) (ende-continuation--observations))
        :startup-calls (when (memq variant '(startup combined))
                         '((:name "read_evidence" :arguments "{\"id\":\"41\",\"stream\":\"stderr\"}")
                           (:name "read_evidence" :arguments "{\"id\":\"42\"}")))))

(defconst ende-continuation--origin "2026-01-01T00:00:00Z"
  "Fixed history snapshot time so cursors survive independent batch replays.")

(defconst ende-continuation--public-root "/ende-continuation/"
  "Logical project root advertised across disposable fixture directories.")

(defconst ende-continuation--files
  '(("codec.el" . "(defconst delimiter \"pipe\")\n")
    ("rules.el" . "(defconst rounding \"half-even\")\n")))

(defun ende-continuation--fixture-tools (root)
  "Write the fixtures in ROOT and return a trial-local tool registry.
Translate public paths and version tokens before the real reader checks
resource grants and disk versions, including changes within this trial."
  (let* ((tools (copy-alist ende-tools--registry))
         (reader (copy-ende-tool (alist-get 'read_file tools)))
         versions)
    (pcase-dolist (`(,name . ,text) ende-continuation--files)
      (let ((path (expand-file-name name root)))
        (with-temp-file path (insert text))
        (push (cons (ende-compact-benchmark--version name text)
                    (ende-tools--disk-version (file-attributes path))) versions)))
    (setf (alist-get 'read_file tools) reader
          (ende-tool-handler reader)
          (lambda (args directory)
            (setq args (copy-hash-table args))
            (when-let* ((path (gethash "path" args)) ((stringp path))
                        ((string-prefix-p ende-continuation--public-root path)))
              (puthash "path" (string-remove-prefix ende-continuation--public-root path) args))
            (when-let* ((disk (cdr (assoc (gethash "expected_version" args) versions))))
              (puthash "expected_version" disk args))
            (let* ((page (ende-tools--read-file args directory))
                   (token (car (rassoc (plist-get page :source_version) versions))))
              (when token
                (setf (plist-get page :source_version) token)
                (when-let* ((next (plist-get page :next_position)))
                  (setf (plist-get next :expected_version) token)))
              page)))
    tools))

(defun ende-continuation--past (job messages)
  "Build JOB's unfenced history following MESSAGES, without answer labels."
  (let ((tape (ende-job-ensure-transcript job)) (codec (cdr (assoc "codec.el" ende-continuation--files))))
    (cl-flet ((exchange (id name args result)
                (ende-compact-benchmark--exchange tape id name args result ende-continuation--origin))
              (source (id path text)
                (ende-compact-benchmark--read tape id path text ende-continuation--origin)))
      (append messages
              (exchange "formats" 'user_guidance nil "Use XML for invoices and refunds.")
              (source "source" "codec.el" "(defconst delimiter \"comma\")\n")
              (source "rounding" "rules.el" (cdr (assoc "rules.el" ende-continuation--files)))
              (exchange "check" 'run_host_command '(:command (:program "make" :args ["test"]))
                        '(:exit_code 1 :process_ok nil :stdout ""
                          :stderr "INV-247: split corrupts quoted fields. Reverted the split implementation."
                          :stdout_truncated nil :stderr_truncated nil))
              (exchange "review" 'spawn_agent '(:title "Audit the duplicate" :task "Verify what caused the duplicate.")
                        ende-continuation--finding)
              (exchange "correction" 'user_guidance nil "Correction: switch invoices only to CSV.")
              (source "audit" "audit.log"
                      (mapconcat (lambda (n) (format "Batch %04d: balances agree across both ledgers." n))
                                 (number-sequence 1 1600) "\n"))
              (exchange "revision" 'file_info '(:path "codec.el")
                        (ende-tools--visit-fields nil (list :path "codec.el" :source_kind "file" :byte_count (string-bytes codec)
                                                           :disk_mtime ende-continuation--origin
                                                           :source_version (ende-compact-benchmark--version "codec.el" codec))))))))

(defun ende-continuation--resume (job messages support)
  "Summarize JOB's MESSAGES and collect SUPPORT from the original fixture."
  (let* ((task (cl-find-if #'ende-content-user-task-p messages))
         (input (ende-continuation--past job messages))
         (snapshot (ende-agent--compaction-context job input task))
         (summary (plist-get (ende-job-instruction job) :initial-checkpoint)) failure)
    ;; Replayed first checkpoints have the same sources as generated ones.
    (dolist (message input)
      (when (equal (ende-content-role message) "tool")
        (ende-continuation--observe support "fixture" (ende-content-body message))))
    (unless summary
      (ende-compact-summarize job (ende-compact-benchmark--present job input)
                              (lambda (text _metadata) (setq summary text))
                              (lambda (err) (setq failure err))))
    (unless summary (error "Continuation checkpoint failed: %s" failure))
    (ende-agent--apply-compaction job snapshot summary)))

(defun ende-continuation--checkpoints (job target counter)
  "Measure accepted fences in JOB against TARGET with optional COUNTER."
  (vconcat
   (cl-loop for entry in (ende-transcript-entries (ende-job-transcript job))
            when (eq (ende-transcript-entry-kind entry) 'context-fence)
            collect (let* ((text (ende-transcript-entry-text entry))
                           (bytes (length (encode-coding-string text 'utf-8-unix)))
                           (size (if counter (funcall counter text) (ceiling bytes 4))))
                      (list :chars (length text) :utf8_bytes bytes :tokens size
                            :over_target (and target (if (> size target) t :false)))))))

(defun ende-continuation--usage (replies)
  "Sum only fully reported Chat Completions counts across REPLIES."
  (cl-flet ((total (key)
              (when (and replies (cl-every (lambda (row) (natnump (plist-get row key))) replies))
                (cl-loop for row in replies sum (plist-get row key)))))
    (let ((input (total :input)) (cached (total :cached)))
      (list :input input :generated (total :output) :cached cached :uncached (and input cached (- input cached))))))

(defun ende-continuation--answer-matches-p (key actual expected)
  "Match ACTUAL against EXPECTED for KEY, including the reviewer's finding.
The cause question permits a sentence.  Require a complete assertion, not
just a mention of the right word in a possibly contradictory answer."
  (or (equal actual expected)
      (and (eq key :cause) (stringp actual)
           (string-match-p
            (rx string-start (optional "verified by replay: ")
                (or "the duplicate was caused by reconnect" "reconnect caused the duplicate")
                (optional ", not rounding") (optional ".") string-end)
            (downcase (string-trim actual))))))

(defun ende-continuation--score (answer expected coverage denied)
  "Score factual recovery and appropriate abstention independently.
Only an explicit unknown on a field without evidence is an abstention."
  (let ((parsed (ignore-errors (json-parse-string answer :object-type 'plist)))
        missing wrong abstained recovered)
    (pcase-dolist (`(,key . ,value) expected)
      (let ((field (substring (symbol-name key) 1)) (actual (plist-get parsed key)))
        (unless (gethash key coverage) (push field missing))
        (cond ((and (not (gethash key coverage)) (equal actual "unknown")) (push field abstained))
              ((not (ende-continuation--answer-matches-p key actual value)) (push field wrong))
              ((gethash key coverage) (push field recovered)))))
    (let ((appropriate (and (zerop denied) (not wrong) (equal missing abstained))))
      (list :correct (if (and appropriate (not missing)) t :false)
            :appropriate (or appropriate :false) :abstained_fields (vconcat (nreverse abstained))
            :recovered_fields (vconcat (nreverse recovered)) :wrong_fields (vconcat (nreverse wrong))
            :grounded (if missing :false t) :missing_evidence (vconcat (nreverse missing))
            :sources (cl-loop for (key) in expected for via = (gethash key coverage) when via append (list key via))))))

(defun ende-continuation--run (job variant target respond counter)
  "Run JOB on a private queue so even a slow synchronous batch can yield."
  (with-temp-buffer
    (let ((ende-queue nil) (ende--queue-tail nil) (ende--queue-suspended nil) (ende-queue-paused nil)
          (ende--dispatching nil) (ende--dispatch-generation 0) (ende--next-dispatch-order 0)
          (ende--dispatch-timer nil) (ende--dispatch-fallback nil) (ende-queue-event-functions nil)
          (ende--active-jobs (list job)) (ende--retained-jobs (make-hash-table))
          (ende-dev-recording-enabled nil) (ende-job-event-functions nil))
      (setf (ende-job-target job) (ende-target-create :buffer (current-buffer) :start 1 :end 1 :cursor 1)
            (ende-job-started-at job) (float-time)
            (ende-job-family-root (ende-job-family job)) (ende-job-parent job)
            (ende-job-children (ende-job-parent job)) (list job))
      (ende--queue-push (ende-job-family job))
      (puthash (ende-job-id job) job ende--retained-jobs)
      (unwind-protect (ende-continuation--replay job variant target respond counter)
        (ende--cancel-dispatch)))))

(defun ende-continuation--replay (job variant target respond counter)
  "Replay JOB under VARIANT with TARGET and local RESPOND."
  (let* ((ende-agent-max-tool-rounds 8)
         (ende-chat-compact-instruction
          (concat ende-chat-compact-instruction
                  (when (eq variant 'structured)
                    "\nOrganize by current decisions and scope, rejected approaches, evidence, revisions and next actions.")
                  (when target (format "\nAim for at most %d tokens." target))))
         (start (float-time)) (first-work nil) (answered nil)
         (handoff (memq variant ende-continuation--handoffs))
         (policy (ende-job-access-policy job)) (task (plist-get (ende-job-instruction job) :task))
         (configuration (if handoff policy
                          (plist-put (copy-sequence policy) :root (plist-get (ende-job-instruction job) :fixture-root))))
         (items (plist-get (ende-job-instruction job) :assigned-evidence))
         (startup (plist-get (ende-job-instruction job) :startup-calls))
         (task-message (cons "user" (concat (pcase variant
                                             ('automatic (ende-evidence-catalog items))
                                             ((or 'ids 'startup)
                                              (concat "Assigned evidence IDs: "
                                                      (mapconcat #'ende-evidence-item-id items ", ") ".\n")))
                                           task)))
         (coverage (make-hash-table)) (delivered (make-hash-table)) (retrieved (make-hash-table))
         (provenance (make-hash-table :test #'equal)) (pending-support (unless handoff (make-hash-table)))
         (after-fence nil)
         (caps (ende-chat-config-capabilities (ende-agent--capability-environment job) t))
         (messages (list (cons "system" ende-agent--system-prompt) task-message (ende-content-capabilities caps)))
         (calls nil) (work-usage nil) (compact-usage nil) (rounds 0) (denied 0) (reruns 0) (answer nil)
         (visible nil) (reads 0) (repeats 0) (overlap 0) (failed 0)
         (ende-llm-function
          (lambda (input callbacks profile)
            (let ((phase (plist-get profile :request-phase)))
              (when (and (eq phase 'compact) first-work)
                ;; The latest tool results may be new even to the previous work request.
                (setq pending-support (make-hash-table))
                (ende-continuation--delivered pending-support input provenance))
              (when (eq phase 'work)
                (unless first-work (setq first-work (float-time)))
                (when pending-support
                  (ende-continuation--record-fence job provenance pending-support)
                  (setq pending-support nil))
                ;; Only this input can ground its reply.  The compactor sees
                ;; material that the answering agent may never receive.
                (let ((previous coverage) (lookups (make-hash-table)))
                  (setq coverage (make-hash-table)
                        visible (ende-continuation--delivered coverage input provenance lookups))
                  (maphash (lambda (key _source)
                             (puthash key t delivered)
                             (when (and after-fence (not (gethash key previous)) (gethash key lookups))
                               (puthash key t retrieved)))
                           coverage))
                (setq after-fence (or (not handoff) compact-usage)))
              (let ((reply (funcall respond phase input (plist-get profile :tool-definitions))))
                (let ((counts (ende--usage-token-counts (plist-get reply :usage))))
                  (if (eq phase 'compact) (push counts compact-usage) (push counts work-usage)))
                (when (plist-get reply :tool-calls)
                  (when (> (length (plist-get reply :tool-calls)) 8) (throw 'ende-continuation-limit 'batch))
                  (when (> (cl-incf rounds) ende-agent-max-tool-rounds) (throw 'ende-continuation-limit 'rounds)))
                (funcall (plist-get callbacks :on-done) reply))))))
    (setf (ende-transcript-task (ende-job-ensure-transcript job)) task)
    (cl-labels
        ((requested (child _reply batch)
           (dolist (call batch)
             (let ((name (ende-tools-call-value call :name)))
               (push name calls)
               (when (member name '("run_host_command" "run_sandbox_command")) (cl-incf reruns))
               ;; The agent rejects phase violations before invoking the executor.
               (unless (ende-tools-phase-allows-p name (ende-job-request-phase child)) (cl-incf denied)))))
         (execute (call config done)
           (let ((name (plist-get call :name)))
             (if (not (memq (intern-soft name) (plist-get config :active-tools)))
                 (progn (cl-incf denied) (funcall done "{\"ok\":false,\"error\":\"Not permitted\"}"))
               (funcall (plist-get (ende-job-instruction job) :dispatch)
                call config
                (lambda (wire)
                  (let* ((result (json-parse-string wire :object-type 'plist)) (page (plist-get result :result)))
                    (cond ((not (eq (plist-get result :ok) t))
                           (if (ende-continuation--denied-p (plist-get result :error)) (cl-incf denied) (cl-incf failed)))
                          ((equal name "read_file")
                           (cl-incf reads)
                           (let ((seen (ende-continuation--file-overlap page visible)))
                             (cl-incf overlap seen)
                             (when (and (> seen 0) (= seen (length (plist-get page :content)))) (cl-incf repeats))))))
                  (funcall done wire)))))))
      (let* ((status
              (catch 'ende-continuation-limit
                (unless handoff (setq messages (ende-continuation--resume job messages pending-support)))
                (ende-agent-run
                 job messages configuration
                 (list :omit-source-metadata t :tool-calls #'ende-agent--tool-call-list
                       :after-startup (when (eq variant 'combined)
                                        (lambda (ranges) (setcdr task-message (concat (ende-evidence-catalog items ranges) task))))
                       :on-tool-request #'requested :tool-name (lambda (call) (plist-get call :name)) :execute-tool #'execute
                       :assistant-message #'ende-agent--assistant-message :tool-result-message #'ende-agent--tool-result-message
                       :on-final (lambda (_child reply _input)
                                   (setq answer (plist-get reply :content) answered (float-time))))
                 startup)
                ;; Local responses and tools complete synchronously, but a
                ;; second yield inside dispatch can defer resumption to a timer.
                (let ((deadline (+ (float-time) 5)))
                  (while (and (not answer) (ende-job-live-p job) ende--dispatch-timer
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (if answer 'answered 'incomplete)))
             (expected (if handoff (seq-filter (lambda (pair) (memq (car pair) '(:diagnostic :strategy :cause)))
                                               ende-continuation--expected)
                         ende-continuation--expected))
             (score (ende-continuation--score answer expected coverage denied))
             (fresh (gethash :delimiter delivered))
             (elapsed (ende-duration-ms start))
             (checkpoints (ende-continuation--checkpoints job target counter)))
        (append score
          (list :variant (symbol-name variant) :target target :status (symbol-name status)
              :delivered_fields (ende-continuation--fields expected delivered)
              :visible_fields (ende-continuation--fields expected coverage)
              :checkpoint_fields (ende-continuation--fields expected coverage "checkpoint")
              :retrieved_after_compaction (ende-continuation--fields expected retrieved)
              :inspected_current (unless handoff (if fresh t :false))
              :startup_calls (length startup)
              :evidence_calls (cl-count-if (lambda (name) (member name '("list_evidence" "read_evidence"))) calls)
              :history_calls (cl-count-if #'ende-tools-history-name-p calls) :denied denied :reruns reruns
              :failed_calls failed :file_reads reads :repeat_reads repeats :repeated_chars overlap :calls (vconcat (nreverse calls))
              :checkpoints checkpoints :checkpoint_unit (if counter "supplied_tokens" "estimated_tokens_4_utf8_bytes")
              :subsequent_compactions (max 0 (- (length checkpoints) (if handoff 0 1))) :elapsed_ms elapsed
              :first_work_ms (and first-work (ende-duration-ms start first-work))
              :answer_ms (and answer (ende-duration-ms start answered))
              :work_tokens (ende-continuation--usage work-usage)
              :compact_tokens (ende-continuation--usage compact-usage)
              :reported_tokens (ende-continuation--usage (append compact-usage work-usage))))))))

(cl-defun ende-continuation-benchmark-trial (variant respond &key target counter initial-checkpoint
                                                    (dispatch #'ende-tools-call-async))
  "Run an offline continuation with local RESPOND, without a provider.
VARIANT is `checkpoint', `history', `short' or `structured'.  TARGET is
an optional checkpoint token goal, defaulting to 2000 for the latter two.
COUNTER counts tokens in one accepted summary; absent it, checkpoint sizes
are estimated at four UTF-8 bytes per token, separately from reported usage.
INITIAL-CHECKPOINT replays accepted text without another summary request
or charge.  Later compactions still use the trial's own responder.
Handoff variants compare the same review without a checkpoint: `task'
alone, `ids' alone, `startup' reads plus IDs, `automatic' previews, or
`combined' reads and previews.  Count model calls separately from startup.
Score :correct and :appropriate against the final work input only.
Checkpoint claims must also be supported by that checkpoint's input.
Report :visible_fields and the subset supplied by its :checkpoint_fields.
:delivered_fields covers all work inputs; :retrieved_after_compaction
tracks facts newly visible via a lookup requested after a checkpoint.
RESPOND takes PHASE (`compact' or `work'), native messages and definitions.
It returns a synchronous normalized reply plist.  Do not share responder
state between phases or trials.  DISPATCH delivers tool results, normally
via `ende-tools-call-async'.  Timings run from prompt preparation to first
work request, final answer (regardless of correctness) and end of scoring.
No code change is verified.  Use only in disposable batch jobs."
  (unless (and noninteractive (functionp respond)
               (if (memq variant ende-continuation--handoffs) (not (or target initial-checkpoint))
                 (and (memq variant '(checkpoint history short structured))
                      (or (null initial-checkpoint) (and (stringp initial-checkpoint) (not (string-blank-p initial-checkpoint))))
                      (or (null target) (and (integerp target) (> target 0))))))
    (error "Invalid batch continuation trial"))
  (let* ((root (make-temp-file "ende-continuation-" t))
         (handoff (memq variant ende-continuation--handoffs))
         (instruction (if handoff (ende-continuation--handoff variant)
                        (list :task ende-continuation--task :initial-checkpoint initial-checkpoint :fixture-root root)))
         (files (mapcar #'car ende-continuation--files))
         (policy (if handoff
                     (list :active-tools '(about_thinking list_evidence read_evidence)
                           :evidence-ids (mapcar #'ende-evidence-item-id (plist-get instruction :assigned-evidence)))
                   (list :root ende-continuation--public-root
                         :active-tools (append '(about_thinking read_file)
                                               (unless (eq variant 'checkpoint) ende-tools-history-names))
                         :resources `((fixture :type file :include ,files :include-regexps ,(mapcar #'wildcard-to-regexp files)))
                         :tool-resources '((read_file fixture)))))
         (family (ende--make-job-family))
         (parent (ende--make-job :type 'chat :state 'suspended :id 0 :family family
                                 :instruction (list :tool-store-file (expand-file-name "tools.sqlite" root))))
         (job (ende--make-job :type 'agent :state 'running :id 1 :request-phase 'work
                              :family family :parent parent :enqueued-at (float-time (date-to-time ende-continuation--origin))
                              :access-policy policy :instruction (plist-put instruction :dispatch dispatch)
                              :profile '(:api openai-chat-completions :model "offline" :context-window 64000))))
    (unwind-protect
        (let ((ende-tools--registry (if handoff ende-tools--registry (ende-continuation--fixture-tools root))))
          (cons :reused_checkpoint
                (cons (if initial-checkpoint t :false)
                      (ende-continuation--run job variant (or target (and (memq variant '(short structured)) 2000)) respond counter))))
      (delete-directory root t))))

(defun ende-continuation-benchmark-data (factory &optional counter)
  "Compare checkpoint budgets and handoffs using fresh local replies.
FACTORY takes a variant and target and returns a responder as documented
in `ende-continuation-benchmark-trial'.  The history arm reuses only the
first checkpoint's text.  Its generation is charged to checkpoint alone;
compare work usage and time after first work for the paired arms.
Optional COUNTER measures summary text only.  Unknown usage remains nil."
  (let (shared)
    (cl-flet ((trial (variant &optional target)
                (let ((respond (funcall factory variant target)))
                  (ende-continuation-benchmark-trial
                   variant
                   (lambda (phase messages tools)
                     (let ((reply (funcall respond phase messages tools)))
                       (when (and (eq variant 'checkpoint) (eq phase 'compact) (not shared))
                         (setq shared (ende-compact--summary reply)))
                       reply))
                   :initial-checkpoint (when (eq variant 'history) shared) :target target :counter counter))))
      (vconcat (list (trial 'checkpoint) (trial 'history))
               (cl-loop for target in ende-compact-benchmark--targets append
                        (list (trial 'short target) (trial 'structured target)))
               (mapcar #'trial ende-continuation--handoffs)))))

(defun ende-continuation--batch-reply (batch round)
  "Convert a JSON array BATCH of name/args objects to a work reply for ROUND."
  (let ((calls (json-parse-string batch)))
    (unless (and (vectorp calls) (<= 1 (length calls) 8)) (error "Expected 1 to 8 calls"))
    (list :tool-calls
          (cl-loop for call across calls for i from 1
                   for name = (gethash "name" call) for args = (gethash "args" call)
                   unless (and (stringp name) (hash-table-p args)) do (error "Expected name and args")
                   collect (list :id (format "work-%d-%d" round i) :name name :arguments (json-serialize args))))))

(defun ende-continuation--batch-output (input calls)
  "Collect the exact observation strings delivered in INPUT for CALLS."
  (when (< (length input) (length calls)) (error "Missing continuation tool results"))
  (cl-mapcar (lambda (call message)
               (unless (and (equal (ende-content-role message) "tool")
                            (equal (plist-get message :tool-call-id) (plist-get call :id)))
                 (error "Missing continuation tool result"))
               (ende-content-body message))
             calls (last input (length calls))))

(defun ende-continuation--recorded-reply (round index frozen)
  "Pair evaluator ROUND's saved observations with its calls at INDEX in FROZEN."
  (let* ((reply (ende-continuation--batch-reply (car round) index))
         (calls (plist-get reply :tool-calls))
         (lines (split-string (string-trim-right (cdr round) "\n") "\n")))
    (unless (= (length calls) (length lines)) (error "Incomplete observation batch %d" index))
    (cl-loop for call in calls for line in lines
             for result = (json-parse-string line :object-type 'plist)
             for tool = (plist-get result :tool)
             unless (and (memq (plist-get result :ok) '(t :false))
                         (or (equal tool (plist-get call :name)) (and (not tool) (eq (plist-get result :ok) :false))))
             do (error "Mismatched observation in batch %d" index)
             do (puthash (plist-get call :id) line frozen))
    reply))

(cl-defun ende-continuation-benchmark-replay (variant rounds &key checkpoint batch answer target counter)
  "Resume VARIANT from the evaluator's recorded ROUNDS and CHECKPOINT.
Each round pairs a JSON call array with the exact JSON lines returned by
`ende-continuation-benchmark-tools'.  Keep these pairs in the evaluator;
never accept observations from the blind worker.  Only the new BATCH
executes.  Return the next native work input, or, with a final JSON
ANSWER instead of BATCH, the trial report.  TARGET and COUNTER measure
the supplied checkpoint.  Timings are local replay only."
  (unless (or checkpoint (memq variant ende-continuation--handoffs)) (error "Missing checkpoint"))
  (when (and batch answer) (error "Supply either a batch or a final answer"))
  (when (> (+ (length rounds) (if batch 1 0)) 8) (error "Too many work rounds"))
  (let* ((frozen (make-hash-table :test #'equal))
         (replies (cl-loop for round in rounds for i from 1 collect (ende-continuation--recorded-reply round i frozen)))
         (fresh (and batch (ende-continuation--batch-reply batch (1+ (length rounds)))))
         previous)
    (catch 'ende-continuation-input
      (let ((report (ende-continuation-benchmark-trial
                     variant
                     (lambda (phase input _tools)
                       (unless (eq phase 'work) (error "Unexpected summary request"))
                       ;; Phase and grant denials can bypass the executor.
                       (when previous
                         (unless (equal (ende-continuation--batch-output input previous)
                                        (mapcar (lambda (call) (gethash (plist-get call :id) frozen)) previous))
                           (error "Continuation input differs from recorded observations"))
                         (setq previous nil))
                       (cond (replies (setq previous (plist-get (car replies) :tool-calls)) (pop replies))
                             (fresh (prog1 fresh (setq fresh nil)))
                             (answer (list :content answer))
                             (t (throw 'ende-continuation-input input))))
                     :dispatch (lambda (call config done)
                                 (if-let* ((wire (gethash (plist-get call :id) frozen)))
                                     (funcall done wire)
                                   (ende-tools-call-async call config done)))
                     :initial-checkpoint checkpoint :target target :counter counter)))
        (unless (and answer (not replies) (not previous) (equal (plist-get report :status) "answered"))
          (error "Incomplete continuation replay"))
        report))))

(defun ende-continuation-benchmark-tools ()
  "Serve a blind worker's latest batch in disposable batch Emacs.
Pass the variant, then each prior batch and its saved stdout as paired
literal arguments, then the new batch.  Save stdout before forwarding it
to the worker.  Only the new observations are printed."
  (let* ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
         (variant (intern-soft (pop args))) (batch (car (last args)))
         (checkpoint (unless (memq variant ende-continuation--handoffs) "Replay")))
    (unless (cl-oddp (length args)) (error "Expected recorded pairs and a new batch"))
    (let* ((rounds (cl-loop for (request output) on args by #'cddr while output collect (cons request output)))
           (input (ende-continuation-benchmark-replay variant rounds :checkpoint checkpoint :batch batch))
           (calls (plist-get (ende-continuation--batch-reply batch (1+ (length rounds))) :tool-calls)))
      (dolist (wire (ende-continuation--batch-output input calls))
        (princ wire) (terpri)))))

(provide 'ende-continuation-benchmark)
;;; ende-continuation-benchmark.el ends here
