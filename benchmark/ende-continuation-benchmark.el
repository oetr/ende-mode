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

(defun ende-continuation--past (job messages)
  "Build JOB's unfenced history following MESSAGES, without answer labels."
  (let ((tape (ende-job-ensure-transcript job)))
    (cl-flet ((exchange (id name args result)
                (ende-compact-benchmark--exchange tape id result name args)))
      (append messages
              (exchange "formats" "user_guidance" '(:id "1") "Use XML for invoices and refunds.")
              (exchange "source" "read_file" '(:path "codec.el")
                        "codec.el revision A: (defconst delimiter \"comma\")")
              (exchange "rounding" "read_file" '(:path "rules.el") "(defconst rounding \"half-even\")")
              (exchange "check" "run_host_command" '(:command (:program "make" :args ["test"]))
                        "exit=1 INV-247: split corrupts quoted fields. Reverted the split implementation.")
              (exchange "review" "spawn_agent" '(:title "Audit the duplicate")
                        "Verified by replay: the duplicate was caused by reconnect, not rounding.")
              (exchange "correction" "user_guidance" '(:id "2") "Correction: switch invoices only to CSV.")
              (exchange "audit" "read_file" '(:path "audit.log")
                        (mapconcat (lambda (n) (format "Batch %04d: balances agree across both ledgers." n))
                                   (number-sequence 1 1600) "\n"))
              (exchange "revision" "file_info" '(:path "codec.el") "codec.el is now revision B.")))))

(defun ende-continuation--resume (job messages target structured)
  "Summarize JOB's MESSAGES with TARGET and optional STRUCTURED guidance."
  (let* ((task (cl-find-if #'ende-content-user-task-p messages))
         (input (ende-continuation--past job messages))
         (snapshot (ende-agent--compaction-context job input task))
         (instruction (concat ende-chat-compact-instruction
                              (when structured "\nOrganize by current decisions and scope, rejected approaches, evidence, revisions and next actions.")
                              (when target (format "\nAim for at most %d tokens." target))))
         summary failure)
    (ende-compact-summarize job (ende-compact-benchmark--present job input)
                            (lambda (text _metadata) (setq summary text))
                            (lambda (err) (setq failure err)) instruction)
    (unless summary (error "Continuation checkpoint failed: %s" failure))
    (ende-agent--apply-compaction job snapshot summary)))

(defun ende-continuation--usage (replies)
  "Sum only fully reported Chat Completions counts across REPLIES."
  (cl-flet ((total (key)
              (when (and replies (cl-every (lambda (row) (natnump (plist-get row key))) replies))
                (cl-loop for row in replies sum (plist-get row key)))))
    (let ((input (total :input)) (cached (total :cached)))
      (list :generated (total :output) :cached cached :uncached (and input cached (- input cached))))))

(defun ende-continuation--mistakes (answer expected)
  "List fields of EXPECTED missing or incorrect in the final JSON ANSWER."
  (let ((parsed (ignore-errors (json-parse-string answer :object-type 'plist))))
    (cl-loop for (key . value) in expected
             unless (equal (plist-get parsed key) value) collect (substring (symbol-name key) 1))))

(defun ende-continuation--run (job variant target respond)
  "Run one isolated JOB under VARIANT with TARGET and local RESPOND."
  (let* ((ende--active-jobs (list job)) (ende--retained-jobs (make-hash-table))
         (ende-dev-recording-enabled nil) (ende-job-event-functions nil)
         (ende-agent-max-tool-rounds 8)
         (policy (ende-job-access-policy job)) (task (plist-get (ende-job-instruction job) :task))
         (caps (ende-chat-config-capabilities (ende-agent--capability-environment job)))
         (messages (list (cons "system" ende-agent--system-prompt) (cons "user" task) (ende-content-capabilities caps)))
         (calls nil) (usage nil) (summaries 0) (rounds 0) (denied 0) (reruns 0) (reads 0) (fresh nil) (answer nil)
         (ende-llm-function
          (lambda (input callbacks profile)
            (let* ((phase (plist-get profile :request-phase))
                   (reply (funcall respond phase input (plist-get profile :tool-definitions))))
              (when (eq phase 'compact) (cl-incf summaries))
              (push (ende--usage-token-counts (plist-get reply :usage)) usage)
              (when (plist-get reply :tool-calls)
                (when (> (length (plist-get reply :tool-calls)) 8) (throw 'ende-continuation-limit 'batch))
                (when (> (cl-incf rounds) ende-agent-max-tool-rounds) (throw 'ende-continuation-limit 'rounds)))
              (funcall (plist-get callbacks :on-done) reply))))
         (start (float-time)))
    (puthash (ende-job-id job) job ende--retained-jobs)
    (setf (ende-transcript-task (ende-job-ensure-transcript job)) task)
    (cl-labels
        ((execute (call config done)
           (let ((name (plist-get call :name)))
             (push name calls)
             (when (member name '("run_host_command" "run_sandbox_command")) (cl-incf reruns))
             (if (not (memq (intern-soft name) (plist-get config :active-tools)))
                 (progn (cl-incf denied) (funcall done "{\"ok\":false,\"error\":\"Not permitted\"}"))
               (ende-tools-call-async
                call config
                (lambda (wire)
                  (when (equal name "read_file")
                    (cl-incf reads)
                    (let ((page (plist-get (json-parse-string wire :object-type 'plist) :result)))
                      (when (and (equal (plist-get page :path) "codec.el")
                                 (string-search "pipe" (or (plist-get page :content) "")))
                        (setq fresh t))))
                  (funcall done wire)))))))
      (let* ((status
              (catch 'ende-continuation-limit
                (setq messages (ende-continuation--resume job messages target (eq variant 'structured)))
                (ende-agent-run
                 job messages policy
                 (list :omit-source-metadata t :tool-calls #'ende-agent--tool-call-list
                       :tool-name (lambda (call) (plist-get call :name)) :execute-tool #'execute
                       :assistant-message #'ende-agent--assistant-message :tool-result-message #'ende-agent--tool-result-message
                       :on-final (lambda (_child reply _input) (setq answer (plist-get reply :content)))))
                (if answer 'answered 'incomplete)))
             (errors (ende-continuation--mistakes answer ende-continuation--expected))
             (correct (and (null errors) fresh (zerop denied)))
             (elapsed (ende-duration-ms start)))
        (list :variant (symbol-name variant) :target target :status (symbol-name status)
              :correct (or correct :false) :wrong_fields (vconcat errors) :inspected_current (or fresh :false)
              :history_calls (cl-count-if #'ende-tools-history-name-p calls) :denied denied :reruns reruns
              :repeat_reads (- reads (if fresh 1 0)) :calls (vconcat (nreverse calls))
              :subsequent_compactions (max 0 (1- summaries)) :elapsed_ms elapsed :verified_ms (and correct elapsed)
              :reported_tokens (ende-continuation--usage usage))))))

(cl-defun ende-continuation-benchmark-trial (variant respond &key target)
  "Run an offline continuation with local RESPOND, without a provider.
VARIANT is `checkpoint', `history', `short' or `structured'.  TARGET is
an optional checkpoint token goal, defaulting to 2000 for the latter two.
RESPOND takes PHASE (`compact' or `work'), native messages and definitions.
Return a synchronous normalized reply plist.  Do not share responder state
between phases or trials.  Timings cover replay through final verification;
token counts are supplied, not inferred.  Use only in disposable batch jobs."
  (unless (and noninteractive (memq variant '(checkpoint history short structured)) (functionp respond)
               (or (null target) (and (integerp target) (> target 0))))
    (error "Invalid batch continuation trial"))
  (let* ((root (make-temp-file "ende-continuation-" t))
         (files '("codec.el" "rules.el"))
         (policy (list :root root :active-tools (append '(about_thinking read_file)
                                                        (unless (eq variant 'checkpoint) ende-tools-history-names))
                       :resources `((fixture :type file :include ,files :include-regexps ,(mapcar #'wildcard-to-regexp files)))
                       :tool-resources '((read_file fixture))))
         (job (ende--make-job :type 'agent :state 'running :id 1 :request-phase 'work
                              :family (ende--make-job-family) :enqueued-at (float-time) :access-policy policy
                              :instruction (list :task ende-continuation--task :tool-store-file (expand-file-name "tools.sqlite" root))
                              :profile '(:api openai-chat-completions :model "offline" :context-window 64000))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "codec.el" root) (insert "(defconst delimiter \"pipe\")\n"))
          (with-temp-file (expand-file-name "rules.el" root) (insert "(defconst rounding \"half-even\")\n"))
          (ende-continuation--run job variant (or target (and (memq variant '(short structured)) 2000)) respond))
      (delete-directory root t))))

(provide 'ende-continuation-benchmark)
;;; ende-continuation-benchmark.el ends here
