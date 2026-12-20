;;; ende-dedup-benchmark.el --- Replay recorded prompts for repeat savings -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Compare the same completed work requests, not executions, provider
;; attempts, or wire deltas.  The unit is a sum over string message bodies;
;; this deliberately excludes framing, schemas, attachments and native items.

;;; Code:

(require 'ende-activity-plot)
(require 'ende-dedup-view)

(cl-defstruct (ende-dedup-benchmark--counts (:constructor ende-dedup-benchmark--counts)
                                          (:conc-name ende-dedup-benchmark--c-))
  (saved 0) (copies 0) (replacements 0) groups)

(cl-defstruct (ende-dedup-benchmark--trial (:constructor ende-dedup-benchmark--trial (name))
                                         (:conc-name ende-dedup-benchmark--t-))
  name view current (total (ende-dedup-benchmark--counts))
  samples (run-net 0) runs (peak 0) (runtime 0.0))

(defun ende-dedup-benchmark--record (counts kind saved replacements copies)
  (cl-incf (ende-dedup-benchmark--c-saved counts) saved)
  (cl-incf (ende-dedup-benchmark--c-replacements counts) replacements)
  (cl-incf (ende-dedup-benchmark--c-copies counts) copies)
  (cl-incf (alist-get kind (ende-dedup-benchmark--c-groups counts) 0 nil #'equal) saved))

(defun ende-dedup-benchmark--reset (trial instruction-cost)
  "Discard all targets on a prefix change.  Never retroactively add a header."
  (let ((name (ende-dedup-benchmark--t-name trial)) (counts (ende-dedup-benchmark--counts)))
    (unless (eq name 'baseline)
      (ende-dedup-benchmark--record counts "instructions" (- instruction-cost) 0 0))
    (setf (ende-dedup-benchmark--t-current trial) counts
          (ende-dedup-benchmark--t-view trial) (ende-dedup-view-create name))))

(defun ende-dedup-benchmark--score (trials input text ordinal original counter)
  "Price the full projected message, sharing identical counts across TRIALS."
  (let (priced)
    (dolist (trial trials)
      (let* ((start (float-time))
             (result (ende-dedup-view-project (ende-dedup-benchmark--t-view trial) input text ordinal)))
        (cl-incf (ende-dedup-benchmark--t-runtime trial) (- (float-time) start))
        (when result
          (let* ((body (car result)) (copies (cdr result))
                 (size (or (cdr (assoc body priced))
                           (let ((n (funcall counter body))) (push (cons body n) priced) n))))
            (ende-dedup-benchmark--record (ende-dedup-benchmark--t-current trial)
                                          (ende-dedup-input-kind input) (- original size)
                                          (if (> copies 0) 1 0) copies)))))))

(defun ende-dedup-benchmark--observe (trial original)
  "Charge the entire current prefix once, including all retained results."
  (let* ((now (ende-dedup-benchmark--t-current trial)) (total (ende-dedup-benchmark--t-total trial))
         (saved (ende-dedup-benchmark--c-saved now)))
    (push saved (ende-dedup-benchmark--t-samples trial))
    (cl-incf (ende-dedup-benchmark--t-run-net trial) saved)
    (setf (ende-dedup-benchmark--t-peak trial) (max (- original saved) (ende-dedup-benchmark--t-peak trial)))
    (cl-incf (ende-dedup-benchmark--c-saved total) saved)
    (cl-incf (ende-dedup-benchmark--c-copies total) (ende-dedup-benchmark--c-copies now))
    (cl-incf (ende-dedup-benchmark--c-replacements total) (ende-dedup-benchmark--c-replacements now))
    (pcase-dolist (`(,key . ,n) (ende-dedup-benchmark--c-groups now))
      (cl-incf (alist-get key (ende-dedup-benchmark--c-groups total) 0 nil #'equal) n))))

(defun ende-dedup-benchmark--finish-run (trials)
  (dolist (trial trials)
    (push (ende-dedup-benchmark--t-run-net trial) (ende-dedup-benchmark--t-runs trial))
    (setf (ende-dedup-benchmark--t-run-net trial) 0)))

(defun ende-dedup-benchmark--distribution (samples)
  "Summarize signed net SAMPLES, including zero and negative observations."
  (let* ((data (sort (vconcat samples) #'<)) (n (length data)))
    (cl-flet ((percentile (p) (aref data (1- (ceiling (* n p) 100)))))
      (list :benefited (cl-count-if #'cl-plusp data) :regressed (cl-count-if #'cl-minusp data)
            :p50 (percentile 50) :p90 (percentile 90) :p95 (percentile 95) :p99 (percentile 99)
            :max (aref data (1- n))))))

(defun ende-dedup-benchmark--results (trials original)
  (let ((previous 0))
    (vconcat
     (cl-loop for trial in trials
              for name = (ende-dedup-benchmark--t-name trial)
              for counts = (ende-dedup-benchmark--t-total trial)
              for saved = (ende-dedup-benchmark--c-saved counts)
              collect
              (prog1
                  (list :variant (symbol-name name) :projected (- original saved) :saved saved
                        :net_percent (when (> original 0) (/ (* 100.0 saved) original))
                        :vs_previous (- saved previous) :peak (ende-dedup-benchmark--t-peak trial)
                        :replacements (ende-dedup-benchmark--c-replacements counts)
                        :copies (ende-dedup-benchmark--c-copies counts)
                        :net_by_kind (vconcat (cl-loop for (k . n) in (ende-dedup-benchmark--c-groups counts)
                                                      collect (vector k n)))
                        :per_request (ende-dedup-benchmark--distribution (ende-dedup-benchmark--t-samples trial))
                        :per_run (ende-dedup-benchmark--distribution (ende-dedup-benchmark--t-runs trial))
                        :projection_ms (round (* 1000 (ende-dedup-benchmark--t-runtime trial))))
                (setq previous saved))))))

(defun ende-dedup-benchmark--body (db hash)
  "Decode the recorded UTF-8 bytes, not a printed Lisp snapshot."
  (let ((bytes (caar (sqlite-select db "SELECT bytes FROM archive.blobs WHERE hash=?" (vector hash)))))
    (unless (stringp bytes) (error "Missing message content in activity archive"))
    (decode-coding-string bytes 'utf-8-unix)))

(defun ende-dedup-benchmark--replay (db bounds counter)
  "Replay one snapshot of DB within BOUNDS using COUNTER on each string body."
  (let* ((requests (sqlite-select
                    db "SELECT q.run,q.id,q.finished FROM archive.requests q
                         JOIN archive.runs r ON r.id=q.run
                        WHERE q.phase='work' AND r.kind IN ('chat','agent')
                          AND (?1 IS NULL OR q.started>=?1) AND (?2 IS NULL OR q.started<?2)
                          AND (?3 IS NULL OR r.directory=?3) ORDER BY q.run,q.ordinal" bounds))
         (trials (mapcar #'ende-dedup-benchmark--trial ende-dedup-view-variants))
         (instruction-cost (funcall counter ende-dedup-view-instruction))
         (until (aref bounds 1)) (fingerprint "") (runs 0) (included 0) (reused 0)
         (original 0) (strings 0) (nontext 0) (eligible 0)
         (size 0) (missing 0) (targets 0) previous last-run)
    (pcase-dolist (`(,run ,request ,finished) requests)
      (when (and (numberp finished) (or (not until) (< finished until)))
        (unless (equal run last-run)
          (when last-run (ende-dedup-benchmark--finish-run trials))
          (setq last-run run previous nil)
          (cl-incf runs))
        (let* ((rows (sqlite-select db "SELECT ordinal,role,payload,content FROM archive.messages
                                         WHERE request=? AND direction='input' ORDER BY ordinal" (vector request)))
               (append-only (and previous (equal previous (take (length previous) rows))))
               (suffix (if append-only (nthcdr (length previous) rows) rows)))
          (unless rows (error "Completed work request lacks recorded input"))
          (if append-only (cl-incf reused)
            (setq size 0 missing 0 targets 0)
            (dolist (trial trials) (ende-dedup-benchmark--reset trial instruction-cost)))
          (pcase-dolist (`(,ordinal ,role ,payload ,hash) suffix)
            (if (not hash) (cl-incf missing)
              (let* ((text (ende-dedup-benchmark--body db hash))
                     (cost (funcall counter text))
                     (input (ende-dedup-view-input role text payload)))
                (cl-incf size cost)
                (when input
                  (cl-incf targets)
                  (ende-dedup-benchmark--score trials input text ordinal cost counter)))))
          (setq previous rows
                fingerprint (secure-hash 'sha256 (concat fingerprint run ":" request ":" (mapconcat #'caddr rows ""))))
          (cl-incf included)
          (cl-incf original size)
          (cl-incf nontext missing)
          (cl-incf strings (- (length rows) missing))
          (cl-incf eligible targets)
          (dolist (trial trials) (ende-dedup-benchmark--observe trial size)))))
    (unless last-run (user-error "No completed chat or agent work requests in range"))
    (ende-dedup-benchmark--finish-run trials)
    (list :requests included :runs runs :excluded_unfinished (- (length requests) included)
          :prefix_reuses reused :string_messages strings :non_string_messages nontext
          :eligible_messages eligible :cohort_sha256 fingerprint :original original
          :variants (ende-dedup-benchmark--results trials original))))

(defun ende-dedup-benchmark-data (file &optional from until directory counter tokenizer)
  "Compare repeated string content in the private v1 activity archive FILE.
Optional UTC epoch bounds select starts in [FROM, UNTIL), completed before
UNTIL.  DIRECTORY matches the originating directory exactly.  Use UTF-8
bytes unless both a local string token COUNTER and TOKENIZER name are given.
This never reads historical Lisp as code or issues provider requests."
  (unless (or (not (or from until)) (and (integerp from) (integerp until) (< from until)))
    (user-error "Expected integer UTC epoch seconds FROM < UNTIL"))
  (unless (or (not (or counter tokenizer)) (and (functionp counter) (stringp tokenizer)))
    (user-error "Supply both token counter and tokenizer name"))
  (let ((gc-cons-threshold (max gc-cons-threshold (* 32 1024 1024))))
    (append (list :version 1 :scope "work_string_messages" :from from :until until
                  :directory_filtered (if directory t :false) :unit (if counter "tokens" "utf8_bytes")
                  :tokenizer tokenizer :minimum_chars ende-dedup-match--minimum :minimum_savings_percent 50)
            (ende-activity-plot--read
             file (lambda (db) (ende-dedup-benchmark--replay db (vector from until directory)
                                                             (or counter #'string-bytes)))))))

(provide 'ende-dedup-benchmark)
;;; ende-dedup-benchmark.el ends here
