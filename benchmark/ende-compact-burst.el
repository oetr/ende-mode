;;; ende-compact-burst.el --- Offline agent compaction bursts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; emacs -Q --batch -L lisp -L benchmark --eval '(setq load-prefer-newer t)' \
;;   -l ende-compact-burst -f ende-compact-burst-run
;; Use --eval '(ende-compact-burst-run 10)' instead of -f for a smoke run.
;; Start measuring with every child awaiting work results.  The offline
;; provider builds Chat Completions rows locally; no transport or model.
;; Queue age runs from the common burst to provider entry.  Measure jobs/s
;; through the last job, and editor delays through the final UI refresh.

;;; Code:

(require 'ende-compact-benchmark)
(require 'ende-queue-ui)

(defconst ende-compact-burst--profile
  '(:name offline :api openai-chat-completions :model "offline" :auth-method none
    :url "https://offline.invalid/v1/chat/completions"))

(defun ende-compact-burst--long-p (job)
  "Return non-nil for every fifth child JOB."
  (zerop (% (car (ende-job-schedule-path job)) 5)))

(defun ende-compact-burst--wait (pending)
  "Run timers while PENDING is true, failing on timeout."
  (let ((deadline (+ (float-time) 60)))
    (while (funcall pending)
      (when (> (float-time) deadline) (error "Compaction burst timed out"))
      (accept-process-output nil 0.001))))

(defun ende-compact-burst--start (root count)
  "Start COUNT agents under ROOT with synthetic paged reads in long histories."
  (let ((run (symbol-function 'ende-agent-run))
        (log (mapconcat (lambda (i) (format "[audit-%d] Invoices after reimport: original totals and row count matched." i))
                        (number-sequence 1 4000) "\n"))
        (jobs
         (cl-loop for i from 1 to count collect
                  (ende-job-publish-child
                   root (list 'agent :profile ende-compact-burst--profile :prepare #'ende-agent-private-target
                              :title (format "Audit %d" i) :instruction (list :task (format "Review batch %d." i))
                              :access-policy '(:active-tools (about_thinking read_file search_history read_history)))
                   (ende-job-next-child-path root)))))
    ;; Seed past exchanges before the normal child loop takes its first observation.
    (cl-letf (((symbol-function 'ende-agent-run)
               (lambda (job messages &rest args)
                 (when (ende-compact-burst--long-p job)
                   (setq messages (append messages (ende-compact-benchmark--read
                                                    (ende-job-transcript job) "audit" "audit.log" log))))
                 (apply run job messages args))))
      (ende-job-suspend root (lambda () (ende-job-finish root)))
      (ende-compact-burst--wait (lambda () (ende-queued-jobs))))
    (unless (cl-every #'ende-job-current-p jobs) (error "Not all agents started"))
    jobs))

(defun ende-compact-burst--pending-ui (viewer)
  "Return whether the dashboard or Work VIEWER still needs a refresh."
  (or (buffer-local-value 'ende-queue-ui--refresh-timer ende-queue-ui--buffer)
      (with-current-buffer viewer (or ende-work-buffer--refresh-timer (ende-work-buffer--pending-p)))))

(defun ende-compact-burst--capture (requests messages profile)
  "Keep PROFILE's encoded MESSAGES in REQUESTS as submitted."
  (push (cons (plist-get profile :request-phase) (ende-compact-benchmark--wire messages profile))
        (gethash (plist-get profile :job-id) requests)))

(defun ende-compact-burst--check (jobs requests)
  "Check each of JOBS and its REQUESTS, including exact work prefix reuse."
  (let ((usage (list :cached 0 :uncached 0)))
    (dolist (job jobs)
      (let* ((id (ende-job-id job)) (calls (reverse (gethash id requests)))
             (long (ende-compact-burst--long-p job)) (cancel (eq job (car jobs)))
             (phases (cond (cancel '(work)) (long '(work compact work)) (t '(work work))))
             (entries (ende-transcript-entries (ende-job-transcript job))))
        (unless (and (equal (mapcar #'car calls) phases)
                     (= (cl-count 'context-fence entries :key #'ende-transcript-entry-kind) (if long 1 0))
                     (if cancel (eq (ende-job-state job) 'cancelled)
                       (and (eq (ende-job-state job) 'completed) (equal (ende-job-result job) (format "Done %d" id))
                            (= (ende-job-tool-call-count job) 1) (equal (ende-job-activity-title job) "Checking logs"))))
          (error "Lost or duplicate work for job %d (%s)" id (ende-job-state job)))
        (when long
          (pcase-let ((`(,before ,compact ,resume) (mapcar #'cdr calls))
                      (summary (format "Checkpoint for job %d." id)))
            (ende-compact-benchmark--charge usage before compact #'string-bytes t)
            (unless (and (< (length resume) (length before))
                         (cl-some (lambda (row) (string-search summary row)) (cdr resume)))
              (error "Job %d resumed without its checkpoint" id))))))
    (plist-get usage :cached)))

(defun ende-compact-burst--reply (callbacks long)
  "Send an activity tool call via CALLBACKS with LONG or short input usage."
  (funcall (plist-get callbacks :on-done)
           `(:content "Checking logs." :usage (:prompt_tokens ,(if long 90000 1500))
             :tool-calls ((:id "status" :name "about_thinking"
                           :arguments "{\"title\":\"Checking logs\",\"status\":\"Reviewing the audit.\"}")))))

(defun ende-compact-burst--measure (root jobs viewer initial requests)
  "Release JOBS' INITIAL callbacks, measuring until ROOT and VIEWER settle.
Capture the offline provider REQUESTS for checks outside the timed interval."
  (let* ((edit (current-buffer)) (victim (ende-job-id (car jobs)))
         (gc gc-elapsed) (collections gcs-done) (active 0) (peak 0) (ticks 0) (deltas 0)
         ready streams ages gaps cancellations start last pulse cancel due end rss
         (ende-job-event-functions
          (cons (lambda (_job event) (when (eq (plist-get event :type) :delta) (cl-incf deltas)))
                ende-job-event-functions))
         (ende-llm-function
          (lambda (messages callbacks profile)
            (let ((id (plist-get profile :job-id)) (compact (eq (plist-get profile :request-phase) 'compact))
                  (done (plist-get callbacks :on-done)))
              (when compact
                (push (* 1000 (- (float-time) start)) ages)
                (setq peak (max peak (cl-incf active))))
              (ende-compact-burst--capture requests messages profile)
              (push (lambda ()
                      (when compact (cl-decf active))
                      (funcall done (list :content (format (if compact "Checkpoint for job %d." "Done %d") id))))
                    ready)))))
    (cl-labels ((tick ()
                  (let ((now (float-time)))
                    (push (* 1000 (- now last)) gaps)
                    (setq last now pulse (run-at-time 0.001 nil #'tick))
                    (cl-incf ticks)
                    (with-current-buffer edit (insert "x")))))
      (unwind-protect
          (progn
            (funcall (plist-get (gethash victim initial) :on-start)
                     (lambda () (push (* 1000 (- (float-time) (float-time due))) cancellations)))
            (setq start (float-time) last start
                  due (time-add (current-time) (seconds-to-time 0.005))
                  cancel (run-at-time due nil #'ende-queue-cancel-ids (list victim))
                  pulse (run-at-time 0.001 nil #'tick))
            (dolist (job (cdr jobs))
              (let ((callbacks (gethash (ende-job-id job) initial)))
                (if (ende-compact-burst--long-p job)
                    (ende-compact-burst--reply callbacks t)
                  (funcall (plist-get callbacks :on-event) '(:type :delta :channel :content :text "Checking "))
                  (push callbacks streams))))
            (clrhash initial)
            (while (or ready streams (ende-job-live-p root) (ende-compact-burst--pending-ui viewer))
              (when (> (- (float-time) start) 60) (error "Compaction burst did not drain"))
              (accept-process-output nil 0.005)
              ;; Drain whatever reached the provider, even if admission is limited to one.
              (let ((batch (prog1 ready (setq ready nil))))
                (cl-loop repeat 8 while streams for callbacks = (pop streams) do
                         (funcall (plist-get callbacks :on-event) '(:type :delta :channel :content :text "logs."))
                         (ende-compact-burst--reply callbacks nil))
                (dolist (reply (nreverse batch)) (funcall reply)))
              (when (and (eq (ende-job-state root) 'suspended) (not (ende-job-children root)))
                (ende-job-resume-queued root))
              (when-let* ((kb (alist-get 'rss (process-attributes (emacs-pid))))) (setq rss (max (or rss 0) kb))))
            (setq end (float-time))
            (push (* 1000 (- end last)) gaps))
        (when pulse (cancel-timer pulse))
        (when cancel (cancel-timer cancel))))
    (unless (and (eq (ende-job-state root) 'completed) (not (ende-all-live-jobs)) (zerop active)
                 (ende-job-family-archived-p (ende-job-family root))
                 (= (length cancellations) 1) (= (length ages) (/ (length jobs) 5))
                 (= deltas (* 2 (- (length jobs) (length ages) 1)))
                 (> ticks 0) (= ticks (buffer-size edit))
                 (get-buffer-window viewer 'visible) (get-buffer-window ende-queue-ui--buffer 'visible)
                 (with-current-buffer viewer (save-excursion (goto-char (point-min)) (search-forward "Done " nil t))))
      (error "Incomplete burst, cancellation or display"))
    ;; Account for every missed 1ms deadline, including the final stall, without
    ;; making a repeating timer run an artificial burst of catch-up edits.
    (let ((gc-ms (* 1000 (- gc-elapsed gc))) (gcs (- gcs-done collections))
          (elapsed (- (ende-job-finished-at root) start))
          (delays (sort (cl-loop for gap in gaps append (cl-loop for ms from 1 to gap collect (- gap ms))) #'<)))
      (princ (format (concat "agents=%d completed=%d deltas=%d compact=%d prefix_bytes=%d peak_inflight=%d queue_max_ms=%.3f "
                             "edits=%d delay_p95_ms=%.3f delay_max_ms=%.3f cancel_ms=%.3f gc=%d gc_ms=%.3f "
                             "sampled_rss_kb=%s settle_ms=%.3f jobs_ms=%.3f agents_per_s=%.2f\n")
                     (length jobs) (1- (length jobs)) deltas (length ages) (ende-compact-burst--check jobs requests)
                     peak (apply #'max ages) ticks (nth (1- (ceiling (* 0.95 (length delays)))) delays)
                     (car (last delays)) (car cancellations) gcs gc-ms (or rss "NA")
                     (* 1000 (- end start)) (* 1000 elapsed) (/ (1- (length jobs)) elapsed))))))

(defun ende-compact-burst-run (&optional count)
  "Measure a burst in a clean batch Emacs with COUNT agents (default 200)."
  (setq count (or count 200))
  (unless (and noninteractive (not (or (ende-all-live-jobs) ende--finished-families (process-list)
                                       (buffer-live-p ende-queue-ui--buffer) (buffer-live-p ende-history--buffer-object)))
               (integerp count) (> count 0) (zerop (% count 5)))
    (error "Use a clean batch Emacs and a positive multiple of five agents"))
  (let* ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0)
         (ende-dev-recording-enabled nil) (ende-agent-auto-compact '(:tokens 50000))
         (ende--job-handlers (cons '(insert . ignore) ende--job-handlers))
         (initial (make-hash-table)) (requests (make-hash-table))
         (ende-llm-function
          (lambda (messages callbacks profile)
            (puthash (plist-get profile :job-id) callbacks initial)
            (ende-compact-burst--capture requests messages profile))))
    (save-window-excursion
      (with-temp-buffer
        (unwind-protect
            (let* ((root (ende-enqueue
                          (list 'insert :profile ende-compact-burst--profile :parallel t :max-concurrency count
                                :target (ende-target-create :buffer (current-buffer) :start 1 :end 1
                                                            :cursor 1 :review-policy 'ignore))))
                   (jobs (ende-compact-burst--start root count))
                   (watched (car (last jobs))))
              (ende-queue-open)
              (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id watched))))
              (let ((viewer (ende-queue-ui-visit-agent-work)))
                (select-window (split-window-right))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (ende-compact-burst--wait (lambda () (ende-compact-burst--pending-ui viewer)))
                  (garbage-collect)
                  (ende-compact-burst--measure root jobs viewer initial requests))))
          (when (buffer-live-p ende-queue-ui--buffer) (kill-buffer ende-queue-ui--buffer))
          (ende--cancel-dispatch)
          (let ((ende--queue-suspended t)) (ende-queue-cancel-ids (mapcar #'ende-job-id (ende-all-live-jobs))))
          (dolist (family ende--finished-families) (ende-queue-evict-family family))
          (when (buffer-live-p ende-history--buffer-object) (kill-buffer ende-history--buffer-object)))))))

(provide 'ende-compact-burst)
;;; ende-compact-burst.el ends here
