;;; ende-compact-benchmark.el --- Offline checkpoint replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; emacs -Q --batch -L lisp -L benchmark -l ende-compact-benchmark -f ende-compact-benchmark-run
;;
;; Exercise the summary request, agent fence, next input and history lookup,
;; substituting a deterministic extractive writer for the model.  Each round
;; sees only its predecessor's actual continuation and new work.  The current
;; instruction has no explicit target; even that row is NOT a model sample.

;;; Code:

(require 'ende-agent)
(require 'ende-dedup-batch)

(defconst ende-compact-benchmark--rounds 14)
(defconst ende-compact-benchmark--targets '(2000 4000 8000 16000))

(defconst ende-compact-benchmark--updates
  '((1 "[goal export] Migrate hourly invoices."
       "[constraint storage] Keep sources read-only."
       "[decision format] Emit XML."
       "[verified codec.el a1] 71 checks passed."
       "[question timezone] Which timezone?"
       "[clue retry] invoice-retry-244")
    (4 "[correction format] Replace the old export format for invoices only."
       "[decision format] Emit CSV.")
    (7 "[change codec.el b2] Replaced the delimiter scanner."
       "[resolved timezone] Use UTC."
       "[decision timezone] Use UTC."
       "[clue rounding] invoice-round-531")
    (9 "[verified codec.el b2] 83 checks passed.")
    (11 "[verified codec.el a1] 71 checks passed. (delayed result)")
    (13 "[question rollout] Who approves release?"))
  "New, already labelled work notes; the late verification is out of date.")

(defun ende-compact-benchmark--memory-events (round)
  "Translate only ROUND's new labels into (FILE-OBSERVATIONS . TOOL-ARGS).
A change observes a new source version.  A verification merely asserts
one; even delayed assertions are submitted, without consulting the probes."
  (let (observations sets removes)
    (dolist (line (cdr (assq round ende-compact-benchmark--updates)))
      (pcase-let ((`(,kind ,key . ,version) (split-string (substring line 1 (string-search "]" line)))))
        (if (equal kind "resolved")
            (push (concat "question." key) removes)
          (when (equal kind "change")
            (push (list :path key :source_kind "file" :source_version (car version)) observations))
          (push (append (list :key (concat kind "." key) :value line)
                        (when (equal kind "verified") (list :path key :source_version (car version))))
                sets))))
    (cons (nreverse observations)
          (append (when sets (list :set (vconcat (nreverse sets))))
                  (when removes (list :remove (vconcat (nreverse removes))))))))

(defconst ende-compact-benchmark--probes
  '((1 nil "hourly invoices") (1 nil "sources read-only") (1 4 "Emit XML")
    (1 7 "codec.el a1] 71 checks passed") (1 7 "Which timezone?")
    (1 nil "invoice-retry-244" "duplicate after reconnect")
    (4 nil "for invoices only") (4 nil "Emit CSV")
    (7 nil "delimiter scanner") (7 nil "Use UTC")
    (7 nil "invoice-round-531" "half-even on refunds")
    (9 nil "codec.el b2] 83 checks passed") (13 nil "Who approves release?"))
  "Probes: first round, first stale round, literal, optional original evidence.")

(defun ende-compact-benchmark--exchange (tape id tool arguments value &optional time)
  "Record ID's TOOL, ARGUMENTS and VALUE at TIME in TAPE and return messages.
Only host-injected guidance uses plain text rather than a tool envelope."
  (let* ((call (list :name (symbol-name tool) :id id :execution-id id :arguments (json-serialize arguments)))
         (calls (list call))
         (response (unless (eq tool 'user_guidance) (ende-tool--success-result tool value)))
         (result (if response (ende-tools--json-encode-tool-result response) value)))
    (ende-transcript-begin-response tape)
    (ende-transcript-accept tape nil calls (list :continuation-calls calls))
    (when-let* (response (observe (ende-evidence-observer (ende-transcript-tool-call-entry tape call) arguments)))
      (funcall observe response))
    (ende-transcript-tool-result tape call result time)
    (list (list :role "assistant" :content "" :tool-calls calls)
          (list :role "tool" :tool-call-id id :content result))))

(defun ende-compact-benchmark--version (path text)
  "Return a stable fixture version for PATH containing TEXT."
  (secure-hash ende-tools--disk-version-hash (concat path "\0" text)))

(defun ende-compact-benchmark--read (tape id path text &optional time record)
  "Record paged reads of PATH's TEXT under ID in TAPE at TIME.
Optional RECORD receives a page's ID, arguments and result to batch it."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((metadata (ende-tools--visit-fields nil (list :path path :source_kind "file"
                                                        :source_version (ende-compact-benchmark--version path text))))
          (line 1) (offset 0) position)
      (cl-loop for i from 1
               for args = (append (list :path path :line_count 200) position)
               for page = (ende-tools--read-at-point 'read_file metadata line offset 200 (length text))
               for call-id = (format "%s-%d" id i)
               append (if record (funcall record call-id args page)
                        (ende-compact-benchmark--exchange tape call-id 'read_file args page time))
               while (setq position (plist-get page :next_position))
               do (forward-char (length (plist-get page :content)))
               (setq line (plist-get position :start_line) offset (plist-get position :char_offset))))))

(defun ende-compact-benchmark--memory-batch (job prefix events usage counter)
  "Record EVENTS alongside a fixture read for JOB following PREFIX.
Only the fixture reads are canned.  Dispatch updated_memory normally and
charge even failed updates to USAGE with COUNTER."
  (lambda (id args page)
    (let* ((tape (ende-job-ensure-transcript job))
           (delta (json-serialize (cdr events)))
           (reads (cons (list id "read_file" args page)
                        (cl-loop for file in (car events) for i from 1
                                 collect (list (format "%s-stat-%d" id i) "file_info"
                                               (list :path (plist-get file :path)) file))))
           (calls (append (cl-loop for (key name arguments) in reads
                                   collect (list :id key :name name :arguments (json-serialize arguments)))
                          (list (list :id (concat id "-memory") :name "updated_memory" :arguments delta))))
           (policy (ende-job-access-policy job))
           (ende-tools--execution-owner (ende-job-id job)))
      (ende-transcript-begin-response tape)
      (let* ((turn (ende-agent--assistant-tool-turn "" calls nil))
             (stored (mapcar (lambda (c) (cons :execution-id (cons (plist-get c :id) c))) calls))
             (messages (list turn)))
        (ende-transcript-accept tape nil stored (list :continuation-calls (plist-get turn :tool-calls)))
        (pcase-dolist (`(,_ ,name ,arguments ,value) reads)
          (let* ((call (pop stored)) (result (ende-tool--success-result (intern name) value))
                 (observe (ende-evidence-observer (ende-transcript-tool-call-entry tape call) arguments)))
            (funcall observe result)
            (push (ende-agent--tool-result-message job call (ende-tools--json-encode-tool-result result)) messages)))
        (let ((ende-memory--messages (append prefix (reverse messages))) result)
          (ende-tools-call-async (car stored) policy (lambda (text) (setq result text)))
          (cl-incf (plist-get usage :calls))
          (cl-incf (plist-get usage :arguments) (funcall counter delta))
          (cl-incf (plist-get usage :results) (funcall counter result))
          (unless (eq t (gethash "ok" (json-parse-string result)))
            (cl-incf (plist-get usage :rejected)))
          (push (ende-agent--tool-result-message job (car stored) result) messages))
        (nreverse messages)))))

(defun ende-compact-benchmark--work (tape round)
  "Generate ROUND's work input suffix, recording original evidence in TAPE."
  (let ((notes (cdr (assq round ende-compact-benchmark--updates)))
        (log (pcase round
               (1 "invoice-retry-244: duplicate after reconnect")
               (7 "invoice-round-531: half-even on refunds")
               (_ "No warnings"))))
    (append
     (when notes (list (cons "user" (string-join notes "\n"))))
     (list (cons "assistant"
                 (string-join
                  (cl-loop for case from 1 to 60 collect
                           (format (concat "[trace] audit-%02d-%02d: invoice batch %d matched the original values"
                                           " and the stored row count after reimport.")
                                   round case (+ (* round 100) case))) "\n")))
     (ende-compact-benchmark--read tape (format "audit-%d" round) (format "audit-%d.log" round) log))))

(defun ende-compact-benchmark--estimate (text)
  "Estimate TEXT's token count at four UTF-8 bytes per token."
  (ceiling (string-bytes text) 4))

(defun ende-compact-benchmark--organize (lines)
  "Fold labelled LINES into (CURRENT-STATE . TRACE-NOTES) in observation order.
Only a change establishes a new source revision.  A late verification must
not roll it back.  The previous checkpoint is the only persistent input."
  (let (state revisions traces)
    (dolist (line lines)
      (if (string-prefix-p "[trace]" line) (push line traces)
        (cl-destructuring-bind (kind key &optional version)
            (split-string (substring line 1 (string-search "]" line)))
          (let ((current (alist-get key revisions nil nil #'equal)))
            (when (and (equal kind "change") (not (equal version current)))
              (setf (alist-get key revisions nil nil #'equal) version
                    (alist-get (cons "verified" key) state nil t #'equal) nil))
            (cond
             ((equal kind "resolved")
              (setf (alist-get (cons "question" key) state nil t #'equal) nil))
             ((or (not (equal kind "verified")) (not current) (equal current version))
              (setf (alist-get (cons kind key) state nil nil #'equal) line)))))))
    (cons (mapcar #'cdr (nreverse state)) (nreverse traces))))

(defun ende-compact-benchmark--write (request target counter structured)
  "Fit the newest whole notes in REQUEST to TARGET with COUNTER.
If STRUCTURED, reserve space for all current state before adding detail."
  (let* ((lines (cl-loop for message in request
                         when (member (ende-content-role message) '("user" "assistant"))
                         append (cl-loop for line in (split-string (ende-content-body message) "\n" t)
                                         when (string-prefix-p "[" line) collect line)))
         (sections (and structured (ende-compact-benchmark--organize lines)))
         (state (car sections))
         (detail (cond ((not structured) lines) (target (cdr sections))))
         (n (length detail)))
    (or (ende-tools--fit-window
         (if state 0 1) n (lambda (k) (string-join (append state (nthcdr (- n k) detail)) "\n"))
         (lambda (text) (or (not target) (<= (funcall counter text) target))))
        (error "Checkpoint target too small for %s" (if state "current state" "one note")))))

(defun ende-compact-benchmark--instruction (target structured)
  "Request TARGET and optionally STRUCTURED state in the trailing control only."
  (when (or target structured)
    (concat ende-chat-compact-instruction
            (when structured
              (concat "\n\nCarry forward the labelled task state, replacing superseded decisions and closing"
                      " resolved questions. Keep verification only for the current source revision."
                      (if target " Use spare space for recent audit details." " Omit the audit trace.")))
            (when target (format "\n\nAim for at most %d tokens." target)))))

(defun ende-compact-benchmark--retrieve (rows clue proof)
  "Find CLUE in original tool results in ROWS and read the matching PROOF."
  (let ((args (list :query clue :field "result" :max_results 1)) hit (more t))
    (while (and more (not hit))
      (let ((page (ende-recall-search rows args)))
        (when (> (plist-get page :returned_count) 0) (setq hit (aref (plist-get page :hits) 0)))
        (setq more (plist-get page :next_cursor))
        (when more (setq args (plist-put args :cursor more)))))
    (when hit
      (let ((page (ende-recall-read rows (list :id (plist-get hit :id) :start (plist-get hit :start)))))
        (string-search proof (plist-get page :text))))))

(defun ende-compact-benchmark--score (scores round text rows)
  "Count literal probes in the resumed TEXT at ROUND and test recall over ROWS."
  (pcase-dolist (`(,start ,end ,literal . ,evidence) ende-compact-benchmark--probes)
    (when (>= round start)
      (let ((found (string-search literal text)))
        (if (and end (>= round end))
            (progn (cl-incf (plist-get scores :retired))
                   (when found (cl-incf (plist-get scores :stale))))
          (cl-incf (plist-get scores :active))
          (when found (cl-incf (plist-get scores :kept)))
          (when evidence
            (cl-incf (plist-get scores :lookup_probes))
            (when (and found (ende-compact-benchmark--retrieve rows literal (car evidence)))
              (cl-incf (plist-get scores :retrieved))))))))
  (cl-loop for i from 1 to round do
           (cl-incf (plist-get scores :detail_probes))
           (when (string-search (format "audit-%02d-30" i) text)
             (cl-incf (plist-get scores :details)))))

(defun ende-compact-benchmark--wire (messages profile)
  "Encode Chat Completions MESSAGES separately from PROFILE's settings."
  (let ((body (ende-llm--request-body messages profile)))
    (cons (json-encode (assq-delete-all :messages (copy-sequence body)))
          (mapcar #'json-encode (alist-get :messages body)))))

(defun ende-compact-benchmark--charge (usage previous current counter &optional require-prefix)
  "Charge CURRENT to USAGE assuming exact prefix reuse from PREVIOUS.
If REQUIRE-PREFIX, fail unless all previous rows and settings were preserved."
  (let ((shared (if (equal (car previous) (car current))
                    (or (cl-mismatch (cdr previous) (cdr current) :test #'equal) (length (cdr previous)))
                  0)))
    (when (and require-prefix (< shared (length (cdr previous)))) (error "Work prefix or settings changed"))
    (cl-loop for row in (cdr current) for i from 0 do
             (cl-incf (plist-get usage (if (< i shared) :cached :uncached)) (funcall counter row)))))

(defun ende-compact-benchmark--present (job messages)
  (ende-agent--work-capabilities job messages (ende-agent--set-tool-definitions job (ende-job-access-policy job))))

(defun ende-compact-benchmark--summarize (job input instruction respond round)
  "Return wire request, accepted checkpoint and generated text for ROUND using RESPOND."
  (let* (wire summary generated failure
         (ende-llm-function
          (lambda (request callbacks profile)
            (setq wire (ende-compact-benchmark--wire request profile))
            (let ((reply (funcall respond round request)))
              (setq generated (if (stringp reply) reply (ende--result-content reply)))
              (funcall (plist-get callbacks :on-done) reply)))))
    (ende-compact-summarize job (ende-compact-benchmark--present job input)
                            (lambda (text _metadata) (setq summary text))
                            (lambda (err) (setq failure err)) instruction)
    (unless summary (error "Offline compaction %d failed: %s" round (ende-error-display-message failure)))
    (list wire summary generated)))

(defun ende-compact-benchmark--checkpoint (round _request)
  "Produce brief progress for ROUND without supplying any probed facts."
  (format (concat "* Goal\nUpdate the reporting pipeline.\n* State\nAudit batch %d is complete.\n"
                  "* Progress\nChecked reimport counts. Review the next batch before release.") round))

(cl-defun ende-compact-benchmark-trial (target &key structured hybrid respond (counter #'ende-compact-benchmark--estimate))
  "Replay one checkpoint TARGET, nil for the current untargeted instruction.
With STRUCTURED, keep state first and add trace details up to TARGET;
nil TARGET then means state alone.  The state is part of the charged output.
HYBRID instead batches runtime updates with reads and charges only generated
prose and final corrections as summary output, not the copied snapshot.
Optional local RESPOND takes a one-based round and full native request,
returning a saved summary string or normalized provider reply.  Score the
accepted text, never clipping an overrun.  COUNTER counts one string."
  (let* ((job (ende--make-job :type 'agent :state 'running :id 1 :request-phase 'work
                              :family (ende--make-job-family) :enqueued-at (float-time)
                              :access-policy (list :active-tools (append '(read_file search_history read_history)
                                                                        (when hybrid '(file_info updated_memory))))
                              :profile '(:api openai-chat-completions :model "offline")))
         (ende--active-jobs (list job)) (ende-job-event-functions nil) (ende-dev-recording-enabled nil)
         (tape (ende-job-ensure-transcript job)) (task '("user" . "Update the reporting pipeline."))
         (caps (ende-chat-config-capabilities (ende-agent--capability-environment job)))
         (messages (list (cons "system" ende-agent--system-prompt) task (ende-content-capabilities caps)))
         (instruction (ende-compact-benchmark--instruction target structured))
         (writer (or respond (and hybrid #'ende-compact-benchmark--checkpoint)
                     (lambda (_round request)
                       (ende-compact-benchmark--write request target counter structured))))
         (updates (list :calls 0 :rejected 0 :arguments 0 :results 0 :copied 0 :peak_memory 0))
         (compact (list :cached 0 :uncached 0)) (resume (list :cached 0 :uncached 0))
         (score (list :active 0 :kept 0 :retired 0 :stale 0 :lookup_probes 0 :retrieved 0 :detail_probes 0 :details 0))
         (output 0) (bytes 0) (peak 0) (over 0))
    (cl-loop for round from 1 to ende-compact-benchmark--rounds
             for work = (append messages (ende-compact-benchmark--work tape round))
             for presented = (ende-compact-benchmark--present job work)
             for before = (ende-compact-benchmark--wire presented (ende-job-profile job))
             for events = (and hybrid (ende-compact-benchmark--memory-events round))
             for latest = (ende-compact-benchmark--read
                           tape (format "latest-%d" round) (format "latest-%d.log" round) "Ready" nil
                           (when (cdr events) (ende-compact-benchmark--memory-batch job work events updates counter)))
             for input = (append work latest)
             for snapshot = (ende-agent--compaction-context job input task)
             for (wire summary generated) = (ende-compact-benchmark--summarize job input instruction writer round)
             for size = (funcall counter generated) do
             (ende-compact-benchmark--charge compact before wire counter t)
             (cl-incf output size) (cl-incf bytes (string-bytes generated))
             (setq peak (max peak size)) (when (and target (> size target)) (cl-incf over))
             (setq messages (ende-agent--apply-compaction job snapshot summary))
             (let* ((next (ende-compact-benchmark--present job messages))
                    (checkpoint (cl-find "assistant" next :key #'ende-content-role :test #'equal)))
               (when hybrid
                 (let ((copied (funcall counter (plist-get checkpoint :working-memory))))
                   (cl-incf (plist-get updates :copied) copied)
                   (setf (plist-get updates :peak_memory) (max copied (plist-get updates :peak_memory)))))
               (ende-compact-benchmark--charge resume wire (ende-compact-benchmark--wire next (ende-job-profile job)) counter)
               (ende-compact-benchmark--score score round (ende-content-body checkpoint) (ende-recall-scope job t))))
    (list :target target :writer (cond (respond "supplied") (hybrid "scripted") (t "extractive"))
          :layout (cond (hybrid "hybrid") ((not structured) "recent") (target "state_first") (t "state_only"))
          :prefix_checks ende-compact-benchmark--rounds
          :compact_input compact :resume_input resume :visible_output output :output_bytes bytes
          :updates (and hybrid updates) :generated_total (+ output (plist-get updates :arguments))
          :peak peak :over_target over :literals score)))

(defun ende-compact-benchmark-data (&optional encoding)
  "Replay the synthetic work for each target, optionally with local ENCODING."
  (ende-dedup-batch--with-counter
   encoding
   (lambda (counter)
     (list :rounds ende-compact-benchmark--rounds :unit (or encoding "estimated_tokens_4_utf8_bytes")
           :fixture "Labelled updates, literal probes; surviving clues tested against original tool results"
           :input "Encoded message rows only; assumes exact whole-row prefix reuse, not provider cache hits"
           :output (concat "Generated checkpoint and update arguments separately; copied JSON is input only. "
                           "No call framing, provider usage, fees, latency or continuation quality measured")
           :trials (vconcat
                    (cl-loop for structured in '(nil t) append
                             (cl-loop for target in (cons nil ende-compact-benchmark--targets)
                                      collect (ende-compact-benchmark-trial
                                               target :structured structured
                                               :counter (or counter #'ende-compact-benchmark--estimate))))
                    (list (ende-compact-benchmark-trial nil :hybrid t
                                                        :counter (or counter #'ende-compact-benchmark--estimate))))))))

(defun ende-compact-benchmark-run ()
  "Print offline JSON.  Optionally set DEDUP_TOKENIZER for cached tiktoken ranks."
  (princ (json-serialize (ende-compact-benchmark-data (ende-dedup-batch--option "DEDUP_TOKENIZER")) :null-object nil))
  (terpri))

(provide 'ende-compact-benchmark)
;;; ende-compact-benchmark.el ends here
