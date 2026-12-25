;;; ende-work-buffer-benchmark.el --- Dashboard Work latency -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; emacs -Q --batch -L lisp -L benchmark --eval '(setq load-prefer-newer t)' \
;;   -l ende-work-buffer-benchmark -f ende-work-buffer-benchmark-run
;; Both times include the initial refresh delay.  First progress means a
;; timer has returned with a transcript entry visible in the Org buffer.
;; Compare runs with the same compiled libraries and matching output hashes.

;;; Code:

(require 'ende-queue-ui)

(defvar ende-work-buffer-benchmark-samples 5
  "Timed cold/reopen pairs per case after one discarded warm-up pair.")

(defun ende-work-buffer-benchmark--fixture (rounds payload)
  "Use PAYLOAD as stdout for ROUNDS calls, or one reply when ROUNDS is nil."
  (let* ((job (ende--make-job :id 1 :type 'agent :state 'completed
                              :instruction '(:task "Inspect the results." :request-id "work")))
         (transcript (ende-job-ensure-transcript job))
         (metadata '(:metadata (:model "fixture" :input-tokens 1024 :output-tokens 128)))
         (time "2026-01-01T00:00:00Z")
         (result (and rounds (ende-org--json-display-text
                              (list :ok t :result (list :exit_code 0 :process_ok t :stdout payload))))))
    (dotimes (index (or rounds 1))
      (ende-transcript-begin-response transcript)
      (if (not rounds)
          (ende-transcript-accept transcript (list :content payload) nil metadata t)
        (let* ((id (format "suite-%d" index))
               (call (list :id id :execution-id id :name "run_host_command"
                           :arguments (ende-org--json-display-text
                                       (list :command (list :program "check" :args (vector id)) :cwd ".")))))
          (ende-transcript-accept transcript (list :content (concat "Checking " id)) (list call) metadata)
          (ende-transcript-tool-result transcript call result time))))
    (dolist (entry (ende-transcript-entries transcript))
      (when (eq (ende-transcript-entry-kind entry) 'text)
        (setf (plist-get (ende-transcript-entry-data entry) :completed-at) time)))
    (ende-transcript-finish transcript 'completed)
    job))

(defun ende-work-buffer-benchmark--check (job stdout)
  "Check JOB's headings, replies and escaped STDOUT and return the text digest."
  (let ((entries (ende-transcript-entries (ende-job-transcript job)))
        (case-fold-search nil))
    (unless (equal (org-map-entries (lambda () (get-text-property (point) 'ende-work-buffer-entry)))
                   entries)
      (error "Missing, extra or out-of-order Work headings"))
    (goto-char (point-min))
    (search-forward (ende-transcript-task (ende-job-transcript job)))
    (dolist (entry entries)
      (when-let* ((body (pcase (ende-transcript-entry-kind entry)
                          ('text (ende-transcript-entry-content entry))
                          ('tool-result stdout))))
        (unless (and (search-forward body nil t)
                     (eq entry (get-text-property (1- (point)) 'ende-work-buffer-entry)))
          (error "Incomplete Work payload for entry %s" (ende-transcript-entry-id entry)))))
    (secure-hash 'sha256 (current-buffer))))

(defun ende-work-buffer-benchmark--visit (job stdout)
  "Time a dashboard visit through the last refresh of JOB, then check STDOUT."
  (save-window-excursion
    (garbage-collect)
    (let ((refresh (symbol-function 'ende-work-buffer--refresh))
          (refreshes 0) (ticks 0) (gap 0.0) (gc gc-elapsed)
          start last first finish timer viewer)
      (unwind-protect
          (cl-letf (((symbol-function 'ende-queue-ui--current-job) (lambda (&optional _live) job))
                    ((symbol-function 'ende-work-buffer--refresh)
                     (lambda (buffer)
                       (funcall refresh buffer)
                       (when (and (eq buffer viewer) (buffer-live-p buffer))
                         (cl-incf refreshes)
                         (with-current-buffer buffer
                           (let ((now (float-time)))
                             (when (and (not first) (text-property-not-all
                                                     (point-min) (point-max) 'ende-work-buffer-entry nil))
                               (setq first now))
                             (unless (or ende-work-buffer--refresh-timer (ende-work-buffer--pending-p))
                               (setq finish now))))))))
            (setq start (float-time) last start
                  timer (run-at-time 0.001 0.001
                                     (lambda ()
                                       (unless finish
                                         (let ((now (float-time)))
                                           (setq gap (max gap (- now last)) last now)
                                           (cl-incf ticks)))))
                  viewer (ende-queue-ui-visit-agent-work))
            (while (and (not finish) (buffer-live-p viewer) (< (- (float-time) start) 30))
              (accept-process-output nil 0.001))
            (unless (and first finish (> ticks 0) (eq viewer (ende-job-work-buffer job))
                         (get-buffer-window viewer 'visible))
              (error "Work did not settle: %d refreshes, %d ticks" refreshes ticks))
            (list (format "first_ms=%.3f load_ms=%.3f gap_ms=%.3f refreshes=%d ticks=%d gc_ms=%.3f"
                          (* 1000 (- first start)) (* 1000 (- finish start))
                          (* 1000 (max gap (- finish last))) refreshes ticks (* 1000 (- gc-elapsed gc)))
                  (with-current-buffer viewer (ende-work-buffer-benchmark--check job stdout))))
        (when timer (cancel-timer timer))
        (when (buffer-live-p (ende-job-work-buffer job)) (kill-buffer (ende-job-work-buffer job)))))))

(defun ende-work-buffer-benchmark--measure (name rounds payload)
  "Print raw NAME observations for ROUNDS calls or a single reply with PAYLOAD."
  (let ((stdout (and rounds (org-escape-code-in-string payload))) digest)
    (dotimes (sample (1+ ende-work-buffer-benchmark-samples))
      (let ((job (ende-work-buffer-benchmark--fixture rounds payload)))
        (dolist (mode '(cold reopen))
          (pcase-let ((`(,row ,hash) (ende-work-buffer-benchmark--visit job stdout)))
            (unless digest
              (setq digest hash)
              (princ (format "case=%s rounds=%d entries=%d payload_bytes=%d sha256=%s\n"
                             name (or rounds 1) (length (ende-transcript-entries (ende-job-transcript job)))
                             (string-bytes payload) digest)))
            (unless (equal hash digest) (error "Work text changed for %s %s" name mode))
            (when (> sample 0)
              (princ (format "raw case=%s mode=%s sample=%d %s\n" name mode sample row)))))))))

(defun ende-work-buffer-benchmark-run ()
  "Measure dashboard Work latency and worst heartbeat gaps in a clean batch Emacs."
  (unless (and noninteractive (not (or (ende-all-live-jobs) (process-list)))
               (integerp ende-work-buffer-benchmark-samples) (> ende-work-buffer-benchmark-samples 0))
    (error "Use a clean batch Emacs and a positive sample count"))
  (let ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0))
    (princ (format "Emacs %s Org %s viewer=%s samples=%d GC=16MiB heartbeat=1ms\n"
                   emacs-version (org-version) (symbol-file 'ende-work-buffer--refresh)
                   ende-work-buffer-benchmark-samples))
    (ende-work-buffer-benchmark--measure
     'rounds 160 (concat "* Tests λ\n#+end_example\n  ,#+begin_src text\n"
                         (apply #'concat (make-list 128 (concat "pass " (make-string 90 ?.) "\n")))
                         "Tests passed."))
    (ende-work-buffer-benchmark--measure
     'single nil (concat "Report: " (make-string (* 1024 1024) ?x) " End of report."))))

(provide 'ende-work-buffer-benchmark)
;;; ende-work-buffer-benchmark.el ends here
