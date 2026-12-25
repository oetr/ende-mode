;;; ende-worker-benchmark.el --- Standby cost and editor latency -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Run from the same directory with the same set of compiled libraries:
;; emacs -Q --batch -L lisp -L benchmark --eval '(setq load-prefer-newer t)' \
;;   -l ende-worker-benchmark -f ende-worker-benchmark-run
;; Isolate the two sides of the handshake, then time real child processes.
;; The validation probe supplies stdin locally; only the round trips include
;; pipe traffic, child startup (cold) or standby replenishment (ready).

;;; Code:

(require 'ende-search-benchmark)

(defvar ende-worker-benchmark-samples 11
  "Timed samples per case after one discarded warm-up.")

(defun ende-worker-benchmark--measure (name sample)
  "Print median counters and raw times for calls to SAMPLE under NAME."
  (funcall sample)
  (let ((rows (cl-loop repeat ende-worker-benchmark-samples
                       do (garbage-collect) collect (funcall sample))))
    (princ (symbol-name name))
    (cl-loop for (field _) on (car rows) by #'cddr do
             (princ (format " %s=%.3f" (substring (symbol-name field) 1)
                            (plist-get (ende-search-benchmark--summary rows field) :median)))
             (when (memq field '(:ms :gap_ms))
               (princ (format " [%s]" (mapconcat (lambda (row) (format "%.3f" (plist-get row field))) rows ",")))))
    (terpri)))

(defun ende-worker-benchmark--snapshot ()
  "Measure the editor's directory scan and startup line, per launch."
  (let* ((rounds 20) (before (memory-use-counts)) (start (float-time)) line)
    (dotimes (_ rounds)
      (setq line (ende-worker--print (ende-worker--source-signature) t)))
    (let ((ms (* 1000 (- (float-time) start))) (after (memory-use-counts)))
      (unless (equal (read line) (ende-worker--source-signature))
        (error "Startup snapshot changed or did not round-trip"))
      (list :ms (/ ms rounds) :bytes (string-bytes line)
            :string_chars (/ (- (nth 4 after) (nth 4 before)) (float rounds))))))

(defun ende-worker-benchmark--validate (file stale)
  "Time the real check after :ready, optionally removing the first FILE when STALE."
  (with-temp-file file)
  (let ((default-directory ende-worker--directory)
        (load-history (cons (list file) load-history))
        (sources (ende-worker--print (ende-worker--source-signature) t))
        start before)
    (with-temp-buffer
      (let ((standard-output (current-buffer)))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt)
                     (if (zerop (buffer-size)) sources
                       (unless (equal (buffer-string) ":ready\n") (error "Bad handshake"))
                       (when stale (delete-file file))
                       (setq before (memory-use-counts) start (float-time))
                       ":validate"))))
          (let* ((fresh (ende-worker--preload 'ende-tools))
                 (ms (* 1000 (- (float-time) start))) (after (memory-use-counts)))
            (when (if stale fresh (not fresh)) (error "Wrong freshness decision"))
            (list :ms ms :conses (- (car after) (car before)))))))))

(defun ende-worker-benchmark--round-trip (payload ready)
  "Echo PAYLOAD through a cold or READY worker while an editor timer runs."
  (when ready (ende-search-benchmark--ready))
  (let* ((pid (and ready (process-id (ende-worker--worker-process ende-worker--standby))))
         (main (current-thread)) (calls 0) (ticks 0) (gap 0.0)
         (start (float-time)) (last start) dispatched finish reply failure thread cancel
         (timer (run-at-time 0.001 0.001
                             (lambda ()
                               (when (and (not finish) (eq main (current-thread)))
                                 (let ((now (float-time)))
                                   (setq gap (max gap (- now last)) last now)
                                   (cl-incf ticks)))))))
    (unwind-protect
        (progn
          (setq cancel
                (funcall (if ready #'ende-worker-run-prewarmed #'ende-worker-run)
                         'ende-tools 'eval (list (list 'list '(emacs-pid) payload)) nil
                         (lambda (value error)
                           (cl-incf calls)
                           (setq finish (float-time) reply value failure error thread (current-thread))))
                dispatched (float-time))
          (while (and (not finish) (< (- (float-time) start) 10))
            (accept-process-output nil 0.001)))
      (cancel-timer timer)
      (when cancel (funcall cancel)))
    (unless (and (= calls 1) (eq main thread) (not failure) (equal (cadr reply) payload)
                 (/= (car reply) (emacs-pid)) (or (not ready) (= pid (car reply))))
      (error "Invalid worker round trip: %s" failure))
    (list :ms (* 1000 (- finish start)) :dispatch_ms (* 1000 (- dispatched start))
          :ticks ticks :gap_ms (* 1000 (max gap (- finish last))))))

(defun ende-worker-benchmark-run ()
  "Report startup, validation, and callback time including worst heartbeat gaps."
  (let ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0)
        (payload (make-string 131072 ?x))
        (file (make-temp-file "ende-worker-benchmark-" nil ".el")))
    (unwind-protect
        (progn
          (princ (format "Emacs %s worker=%s samples=%d GC=16MiB heartbeat=1ms echo=%dB\n"
                         emacs-version (symbol-file 'ende-worker-run) ende-worker-benchmark-samples
                         (string-bytes payload)))
          (let ((sources (length (cdr (ende-worker--source-signature))))
                (paths (length (ende-worker--dependency-signature)))
                (with-fixture (let ((load-history (cons (list file) load-history)))
                                (length (ende-worker--dependency-signature)))))
            (princ (format "directory_chars=%d sources=%d dependency_paths=%d (+%d for fixture)\n"
                           (length ende-worker--directory) sources paths (- with-fixture paths))))
          (ende-worker-benchmark--measure 'snapshot #'ende-worker-benchmark--snapshot)
          (ende-worker-benchmark--measure 'fresh (lambda () (ende-worker-benchmark--validate file nil)))
          (ende-worker-benchmark--measure 'stale-first (lambda () (ende-worker-benchmark--validate file t)))
          (ende-worker-benchmark--measure 'cold (lambda () (ende-worker-benchmark--round-trip payload nil)))
          (ende-worker-benchmark--measure 'ready (lambda () (ende-worker-benchmark--round-trip payload t))))
      (ende-worker-shutdown)
      (when (file-exists-p file) (delete-file file)))))

(provide 'ende-worker-benchmark)
;;; ende-worker-benchmark.el ends here
