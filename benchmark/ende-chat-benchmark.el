;;; ende-chat-benchmark.el --- Reproducible chat benchmarks -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L lisp -L benchmark -l ende-chat-benchmark \
;;     -f ende-chat-benchmark-run
;; `ende-chat-benchmark-startup-run' measures the title and optional compaction
;; handoffs through the first work call, including event-loop latency.
;; The benchmark uses fresh Org buffers for each mutating operation.  Parser
;; counts distinguish the target transcript from response-sized temporary
;; buffers, and timing is informational rather than a test threshold.

;;; Code:

(require 'ende)

(defconst ende-chat-benchmark--profile
  '(:name local :model "benchmark-model" :parallel t :max-concurrency 2
    :api openai-chat-completions :auth-method none
    :url "http://127.0.0.1:8080/v1/chat/completions")
  "Profile used by the synthetic completion benchmark.")

(defun ende-chat-benchmark--conversation-section (index)
  "Return a synthetic user/assistant exchange numbered INDEX."
  (let ((question-id (format "benchmark-question-%d" index)))
    (concat
     (format "** User turn %d\n" index)
     ":PROPERTIES:\n"
     ":ENDE_ROLE: user\n"
     (format ":ENDE_CHAT_ID: %s\n" question-id)
     ":END:\n"
     (format "Ordinary prose with /emphasis/, [[https://example.test][a link]], \\alpha, and $x^2$. Turn %d.\n"
             index)
     (format "*** Nested detail %d\nNested section text.\n" index)
     "#+begin_src emacs-lisp\n"
     ",** Apparent heading inside source\n"
     ":PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n"
     "(message \"source stays opaque\")\n"
     "#+end_src\n"
     "#+begin_example\n"
     ",*** Apparent heading inside example\n"
     "#+end_example\n"
     (format "** Assistant turn %d\n" index)
     ":PROPERTIES:\n"
     ":ENDE_ROLE: assistant\n"
     (format ":BENCHMARK_CUSTOM: value-%d\n" index)
     ":END:\n"
     (format "A response with *strong text* and \"quoted\" prose. Turn %d.\n" index)
     ":NOTES:\nA drawer that is not Ende metadata.\n:END:\n")))

(defun ende-chat-benchmark--tool-round (job index)
  "Record one tool round numbered INDEX in JOB and start the next response."
  (let ((call (ende-chat--prepare-tool-call
                (list :id (format "benchmark-call-%d" index)
                      :name "read_file"
                      :arguments (format "{\"path\":\"src/%d.el\"}" index))))
        (work '(:content "Inspecting a source file.")))
    (ende-chat--record-response job work (list call) (list :normalized work))
    (ende-chat--record-tool-result job call "Source contents for the benchmark.")
    (ende-transcript-begin-response (ende-job-transcript job))))

(defun ende-chat-benchmark--tool-section (index)
  "Return one generated tool-protocol sequence numbered INDEX."
  (let* ((question-id (format "benchmark-tool-question-%d" index))
         (request-id (format "benchmark-tool-request-%d" index))
         (job (ende--make-job
               :type 'chat :profile ende-chat-benchmark--profile
               :instruction (list :response-level 2 :question-id question-id
                                  :request-id request-id
                                  :tool-store-file (ende-tool-store--filename))))
         (reply '(:content "The source check is complete.")))
    (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
      (ende-chat-benchmark--tool-round job index)
      (ende-chat--record-response job reply nil (list :normalized reply) t))
    (replace-regexp-in-string
     ":ENDE_CHAT_STATE: pending\n" "" (ende-chat--render-transcript job))))

(defun ende-chat-benchmark--transcript (section-count)
  "Return an expanded Org transcript with SECTION-COUNT exchanges."
  (concat
   "#+ENDE_CHAT_STORAGE: expanded\n* Synthetic conversation\nRoot context.\n"
   (mapconcat
    (lambda (index)
      (concat (ende-chat-benchmark--conversation-section index)
              (when (= (% index 20) 0)
                (ende-chat-benchmark--tool-section index))))
    (number-sequence 1 section-count)
    "")
   "** Benchmark completion question\n"
   ":PROPERTIES:\n:ENDE_ROLE: user\n:ENDE_CHAT_ID: benchmark-final-question\n:END:\n"
   "Please provide a concise answer.\n"))

(defun ende-chat-benchmark--measure (label buffer function)
  "Measure FUNCTION as LABEL in target BUFFER and print parse/GC details."
  (garbage-collect)
  (let ((whole-target-parses 0)
        (scoped-target-parses 0)
        (other-parses 0)
        (parse-function (symbol-function 'org-element-parse-buffer))
        (gc-count-before gcs-done)
        (gc-time-before gc-elapsed)
        (started (current-time)))
    (cl-letf (((symbol-function 'org-element-parse-buffer)
               (lambda (&rest arguments)
                 (if (eq (current-buffer) buffer)
                     (if (and (= (point-min) 1)
                              (= (point-max) (1+ (buffer-size))))
                         (cl-incf whole-target-parses)
                       (cl-incf scoped-target-parses))
                   (cl-incf other-parses))
                 (apply parse-function arguments))))
      (funcall function))
    (princ
     (format "%s: elapsed=%.3fs gc-count=%d gc-time=%.3fs whole-target-parses=%d scoped-target-parses=%d other-buffer-parses=%d\n"
             label
             (float-time (time-since started))
             (- gcs-done gc-count-before)
             (- gc-elapsed gc-time-before)
             whole-target-parses scoped-target-parses other-parses))))

(defun ende-chat-benchmark--call-isolated (function)
  "Call FUNCTION with a fresh Org buffer and private job/storage state."
  (let ((directory (make-temp-file "ende-chat-benchmark-" t)))
    (unwind-protect
        (let* ((user-emacs-directory (file-name-as-directory directory))
               (default-directory user-emacs-directory)
               (ende-tool-store-file (expand-file-name "tools.sqlite3" directory))
               (ende-dev-database-file (expand-file-name "activity.sqlite3" directory))
               (ende-recorder--pending nil) (ende-recorder--tail nil)
               (ende-recorder--stats (ende-recorder--stats)) (ende-recorder--watchdog nil)
               (ende-recorder--timer nil) (ende-recorder--receive-timer nil) (ende-recorder--draining nil)
               (ende-tool-store--next-id ende-tool-store--next-id)
               (ende-chat--next-id ende-chat--next-id)
               (ende-queue nil) (ende--queue-tail nil)
               (ende--active-jobs nil) (ende--finished-families nil)
               (ende--retained-jobs (make-hash-table :test #'eql))
               (ende--settled-families nil) (ende--settlement-depth 0)
               (ende--next-job-id ende--next-job-id)
               (ende--next-dispatch-order ende--next-dispatch-order)
               (ende--next-fence-id ende--next-fence-id)
               (ende-queue-paused nil) (ende--queue-suspended nil)
               (ende--dispatching nil) (ende--aborting nil)
               (ende--dispatch-timer nil)
               (ende--dispatch-generation ende--dispatch-generation)
               (ende-ui--managed-overlays nil) (ende-ui--spinning-overlays nil)
               (ende-ui--spinner-timer nil) (ende-ui--spinner-index 0)
               (ende-queue-ui--buffer nil)
               (ende-queue-ui--marked-ids (make-hash-table :test #'eql))
               (ende-queue-ui--folds (make-hash-table :test #'eql))
               (ende-history--entries (make-hash-table :test #'eq))
               (ende-history--buffer-object nil)
               (ende-history-buffer-name
                (generate-new-buffer-name " *ende-benchmark-history*"))
               (ende-responses-ws--connections (make-hash-table :test #'equal))
               (ende-sandbox--by-owner (make-hash-table :test #'eql))
               (ende-sandbox--retired nil)
               (ende-agent--project-caches (make-hash-table :test #'eq))
               ;; Defer existing timer callbacks until this synchronous scope ends.
               (timer-list nil) (timer-idle-list nil))
          (with-temp-buffer
            (unwind-protect
                (progn
                  (org-mode)
                  (ende-tool-store--call-with-database t #'ignore)
                  (funcall function (current-buffer)))
              (unwind-protect
                  (let ((ende--queue-suspended t))
                    (ende-queue-cancel-ids
                     (mapcar #'ende-job-id (ende-all-live-jobs)))
                    (dolist (family (copy-sequence ende--finished-families))
                      (ende-queue-evict-family family)))
                (ende-ui-clear-all)
                (when (buffer-live-p ende-history--buffer-object)
                  (kill-buffer ende-history--buffer-object))
                (dolist (timer (append timer-list timer-idle-list))
                  (cancel-timer timer))))))
      (delete-directory directory t))))

(defun ende-chat-benchmark--with-transcript (section-count function)
  "Call FUNCTION in a fresh Org buffer containing SECTION-COUNT exchanges."
  (ende-chat-benchmark--call-isolated
   (lambda (buffer)
     (insert (ende-chat-benchmark--transcript section-count))
     (funcall function buffer))))

(defun ende-chat-benchmark--run-sample (section-count operation)
  "Run one fresh SECTION-COUNT sample for OPERATION."
  (pcase operation
    ('document
     (ende-chat-benchmark--with-transcript
      section-count
      (lambda (buffer)
        (ende-chat-benchmark--measure
         "document build" buffer #'ende-chat--build-document))))
    ('drawers
     (ende-chat-benchmark--with-transcript
      section-count
      (lambda (buffer)
        (ende-chat-benchmark--measure
         "full drawer hide" buffer #'ende-chat--hide-control-drawers))))
    ((or 'completion 'completion-with-reasoning)
     (let* ((ende-chat-benchmark--callbacks nil)
            (title-pending t)
            (ende-llm-function
             (lambda (_messages callbacks _profile)
               (if title-pending
                   (progn
                     (setq title-pending nil)
                     (funcall
                      (plist-get callbacks :on-done)
                      '(:tool-calls
                        ((:id "benchmark-title" :name "generate_title"
                          :arguments "{\"title\":\"Benchmark completion\"}")))))
                 (setq ende-chat-benchmark--callbacks callbacks)))))
       (ende-chat-benchmark--with-transcript
        section-count
        (lambda (buffer)
          (with-current-buffer buffer
            (goto-char (point-min))
            (search-forward "** Benchmark completion question\n")
            (org-back-to-heading t)
            (let* ((job (ende-ask ende-chat-benchmark--profile))
                   (result
                    (if (eq operation 'completion-with-reasoning)
                        '(:content "Benchmark answer with /emphasis/ and [[https://example.test][a link]]."
				   :thinking "Benchmark reasoning with *emphasis*.")
                      '(:content "Benchmark answer with /emphasis/ and [[https://example.test][a link]].")))
                   (callback (plist-get ende-chat-benchmark--callbacks :on-done)))
              (unless callback
                (error "Benchmark LLM callback was not captured"))
              (ende-chat-benchmark--measure
               (if (eq operation 'completion-with-reasoning)
                   "completion with reasoning"
                 "completion without reasoning")
               buffer
               (lambda () (funcall callback result)))
              (unless (eq (ende-job-state job) 'completed)
                (error "Benchmark response did not complete: %s"
                       (ende-job-state job)))))))))))

;;;###autoload
(defun ende-chat-benchmark-run (&optional section-count samples)
  "Benchmark chat document building and persistence on a synthetic transcript.
SECTION-COUNT defaults to 200 user/assistant exchanges; SAMPLES defaults to 3.
Mutating drawer and completion samples always use fresh buffers."
  (interactive)
  (let ((section-count (or section-count 200))
        (samples (or samples 3)))
    (unless (and (integerp section-count) (> section-count 0)
                 (integerp samples) (> samples 0))
      (error "SECTION-COUNT and SAMPLES must be positive integers"))
    (princ (format "Org %s; %d exchanges; %d samples\n"
                   (org-version) section-count samples))
    (dolist (operation '(document drawers completion completion-with-reasoning))
      (dotimes (_ samples)
        (ende-chat-benchmark--run-sample section-count operation)))))

(defconst ende-chat-benchmark-startup-scenarios
  '(plain deep unrelated-roots folded-hidden context-fence tool-heavy)
  "Org constellations supported by `ende-chat-benchmark-startup-run'.")

(defconst ende-chat-benchmark-startup-variants '(named blank compact-named compact-blank)
  "Title and compaction conditions supported by the startup benchmark.")

(defvar ende-chat-benchmark--idle-wait-limit 500
  "Maximum consecutive 10 ms event-loop waits without benchmark progress.")

(defun ende-chat-benchmark--prior-work (profile)
  "Complete the preceding question on PROFILE with mock provider usage."
  (let* ((ende-auto-compact (list :tokens most-positive-fixnum))
         (ende-llm-function
          (lambda (_messages callbacks options)
            (funcall (plist-get callbacks :on-done)
                     (pcase-exhaustive (plist-get options :request-phase)
                       ('title '(:tool-calls ((:id "earlier" :name "generate_title"
                                               :arguments "{\"title\":\"Earlier exchange\"}"))))
                       ('work '(:content "Earlier answer." :usage (:prompt_tokens 7000)))))))
         (job (ende-ask profile)))
    (unless (and (ende-chat-benchmark--wait (lambda () (ende-job-terminal-p job)))
                 (eq (ende-job-state job) 'completed))
      (error "Startup fixture's prior work did not complete: %S" (ende-job-error job)))))

(defun ende-chat-benchmark--startup-fixture (size scenario variant profile)
  "Insert SIZE historical exchanges for SCENARIO and select the final question.
VARIANT chooses the title and whether to complete a prior request on PROFILE."
  (when (eq scenario 'tool-heavy)
    (insert "#+ENDE_CHAT_STORAGE: expanded\n"))
  (unless (eq scenario 'unrelated-roots)
    (insert "* Synthetic conversation\nRoot context.\n"))
  (dotimes (offset size)
    (let* ((index (1+ offset))
           (section (ende-chat-benchmark--conversation-section index)))
      (pcase scenario
        ('deep
         (setq section
               (replace-regexp-in-string
                "^\\*+" (lambda (stars)
                            (concat (make-string (min offset 7) ?*) stars))
                section)))
        ('unrelated-roots
         (insert (format "* Unrelated root %d\nUNRELATED_HISTORY\n" index)))
        ('folded-hidden
         (when (zerop (% index 2))
           (setq section
                 (replace-regexp-in-string
                  ":PROPERTIES:\n"
                  ":PROPERTIES:\n:ENDE_VISIBILITY: hidden\n" section t t)))))
      (insert section)
      (when (eq scenario 'tool-heavy)
        (insert (ende-chat-benchmark--tool-section index)))))
  (pcase scenario
    ('unrelated-roots (insert "* Synthetic conversation\nRoot context.\n"))
    ('context-fence
     (insert "** Summary\n:PROPERTIES:\n:ENDE_ROLE: assistant\n"
             ":ENDE_CHAT_CONTEXT_FENCE: t\n:END:\nFENCE_SUMMARY\n")))
  (let ((stars (make-string (if (eq scenario 'deep) (+ 2 (min size 7)) 2) ?*)))
    (when (memq variant '(compact-named compact-blank))
      (insert stars " Earlier exchange\n" (make-string 30000 ?h) "\n")
      (org-back-to-heading t)
      (ende-chat-benchmark--prior-work profile)
      (goto-char (point-max)))
    (insert stars " " (if (memq variant '(blank compact-blank)) "" "Benchmark startup question")))
  (insert "\n:PROPERTIES:\n:ENDE_ROLE: user\n:END:\n"
          "BENCHMARK_STARTUP_QUESTION: Please provide a concise answer.\n")
  (org-fold-show-all)
  (when (eq scenario 'folded-hidden)
    (ende-chat--hide-control-drawers)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*\\* \\(User\\|Assistant\\) turn" nil t)
        (org-fold-hide-subtree))))
  (goto-char (point-max))
  (org-back-to-heading t)
  (let ((headings 0) (roots 0) (depth 0))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\(\\*+\\) " nil t)
        (let ((level (length (match-string 1))))
          (cl-incf headings)
          (when (= level 1) (cl-incf roots))
          (setq depth (max depth level)))))
    (list :bytes (string-bytes (buffer-string)) :headings headings
          :roots roots :max-level depth
          :folded-subtrees (if (eq scenario 'folded-hidden) (* 2 size) 0)
          :hidden-subtrees (if (eq scenario 'folded-hidden) (* 2 (/ size 2)) 0)
          :fences (if (eq scenario 'context-fence) 1 0)
          :tool-pairs (if (eq scenario 'tool-heavy) size 0)
          :db-bytes (file-attribute-size
                     (file-attributes (ende-tool-store--filename))))))

(defun ende-chat-benchmark--wait (done &optional progress)
  "Pump timers until DONE returns a value or the idle wait limit is reached.
When PROGRESS changes identity, start the idle count again.  Time spent
inside synchronous callbacks does not count toward the limit."
  (let ((remaining ende-chat-benchmark--idle-wait-limit)
        (previous (and progress (funcall progress)))
        result)
    (while (and (not (setq result (funcall done))) (> remaining 0))
      (accept-process-output nil 0.01)
      (let ((next (and progress (funcall progress))))
        (if (eq previous next) (cl-decf remaining)
          (setq previous next remaining ende-chat-benchmark--idle-wait-limit))))
    result))

(defun ende-chat-benchmark--timings (operations function)
  "Time OPERATIONS invoked by FUNCTION, including nested calls.
Report total seconds per operation and the worst lateness of a 10 ms timer."
  (let ((interval 0.01) (maximum 0.0) deadline timer sampled advice timings)
    (cl-labels ((arm ()
                  (setq deadline (+ (float-time) interval)
                        timer (run-at-time interval nil #'tick)))
                (tick ()
                  (setq maximum (max maximum (- (float-time) deadline)) sampled t)
                  (arm)))
      (unwind-protect
          (progn
            (dolist (entry operations)
              (let* ((total (list (car entry) 0 0.0))
                     (wrapper (lambda (original &rest args)
                                (let ((start (float-time)))
                                  (unwind-protect (apply original args)
                                    (cl-incf (nth 1 total))
                                    (cl-incf (nth 2 total) (- (float-time) start)))))))
                (push total timings)
                (advice-add (cdr entry) :around wrapper)
                (push (cons (cdr entry) wrapper) advice)))
            (arm)
            (let ((result (funcall function)))
              (setq sampled nil)
              (unless (ende-chat-benchmark--wait (lambda () sampled))
                (error "Benchmark latency timer did not run"))
              (append result (list :timer-lateness maximum :timings (nreverse timings)))))
        (when timer (cancel-timer timer))
        (dolist (entry advice) (advice-remove (car entry) (cdr entry)))))))

(defun ende-chat-benchmark--measure-startup (size scenario variant)
  "Measure SIZE, SCENARIO and VARIANT in an Emacs with no other jobs."
  (ende-chat-benchmark--call-isolated
   (lambda (_buffer)
     (let* ((compact (memq variant '(compact-named compact-blank)))
            (ende-auto-compact (list :tokens (if compact 6000 most-positive-fixnum)))
            (profile (plist-put (copy-sequence ende-chat-benchmark--profile)
                                :context-window most-positive-fixnum))
            (ende-chat-context-policy 'root-prefix)
            (ende-chat-include-reasoning nil)
            (ende-max-request-chars nil)
            (fixture (ende-chat-benchmark--startup-fixture size scenario variant profile))
            started gc-count-before gc-time-before job phases elapsed)
       (garbage-collect)
       (ende-chat-benchmark--timings
        '((submit . ende-ask)
          (title . ende-chat--set-question-generated-title)
          (refresh . ende-chat--refresh-work-context)
          (gate . ende-compact-before-send)
          (snapshot . ende-chat-compaction-context)
          (projection . ende-chat--context-projection)
          (record . ende-recorder--begin))
        (lambda ()
          (let ((ende-llm-function
                 (lambda (messages callbacks options)
                   (let ((phase (plist-get options :request-phase)))
                     (push (cons phase (- (float-time) started)) phases)
                     (pcase phase
                       ('title
                        (unless (and (= (length messages) 3)
                                     (string-match-p "BENCHMARK_STARTUP_QUESTION" (cdar messages))
                                     (not (string-match-p "User turn [0-9]+\\|UNRELATED_HISTORY\\|FENCE_SUMMARY"
                                                          (cdar messages)))
                                     (equal (cadr messages) (cons "system" ende-agent--title-control))
                                     (ende-content-capabilities-p (car (last messages))))
                          (error "Unexpected startup title input"))
                        (run-at-time
                         0 nil (plist-get callbacks :on-done)
                         '(:tool-calls ((:id "title" :name "generate_title"
                                             :arguments "{\"title\":\"Benchmark task\"}")))))
                       ('compact
                        (run-at-time 0 nil (plist-get callbacks :on-done)
                                     '(:content "Benchmark summary.")))
                       ('work (setq elapsed (cdar phases))))))))
            (setq started (float-time) gc-count-before gcs-done gc-time-before gc-elapsed)
            (setq job (ende-ask profile))
            (unless (ende-chat-benchmark--wait
                     (lambda () (or elapsed (not (ende-job-live-p job))))
                     (lambda () phases))
              (error "Startup %s/%s/%d stalled waiting for a callback (job %d, state %S, phase %S, dispatches %S, error %S)"
                     scenario variant size (ende-job-id job) (ende-job-state job) (ende-job-request-phase job)
                     (mapcar #'car (reverse phases)) (ende-job-error job)))
            (setq phases (nreverse phases))
            (unless (and elapsed (ende-job-title-generated-p job)
                         (equal (mapcar #'car phases)
                                (if compact '(title compact work) '(title work))))
              (error "Startup %s/%s/%d stopped in %S: %S"
                     scenario variant size phases (ende-job-error job)))
            (list :fixture fixture :elapsed elapsed :gc-count (- gcs-done gc-count-before)
                  :gc-seconds (- gc-elapsed gc-time-before)
                  :dispatches (length phases) :phases phases))))))))

(defun ende-chat-benchmark--startup-sample (size scenario &optional variant)
  "Measure startup through the first work call for SIZE, SCENARIO and VARIANT.
Use a private Emacs when other jobs or processes may deliver callbacks."
  (if (not (or (ende-all-live-jobs) (process-list)))
      (ende-chat-benchmark--measure-startup size scenario variant)
    ;; Reaping a child may run its final filter even when waiting on a
    ;; different process.  Its callback must see the real job registry.
    (let* ((directory (file-name-as-directory (make-temp-file "ende-startup-sample-" t)))
           (default-directory directory)
           (result (expand-file-name "result.el" directory)))
      (unwind-protect
          (with-temp-buffer
            (let ((status
                   (call-process
                    (expand-file-name invocation-name invocation-directory) nil t nil
                    "--init-directory" directory "-Q" "--batch"
                    "-L" (file-name-directory (symbol-file 'org-mode 'defun))
                    "-L" (file-name-directory (symbol-file 'ende-mode 'defun))
                    "-L" (file-name-directory (symbol-file 'ende-chat-benchmark--measure-startup 'defun))
                    "--eval" "(setq load-prefer-newer t)" "-l" "ende-chat-benchmark"
                    "--eval" (prin1-to-string
                              `(with-temp-file ,result
                                 (prin1 (apply #'ende-chat-benchmark--measure-startup ',(list size scenario variant))
                                        (current-buffer)))))))
              (unless (equal status 0)
                (error "Startup benchmark exited with %s: %s" status (string-trim (buffer-string)))))
            (erase-buffer)
            (insert-file-contents result)
            (goto-char (point-min))
            (read (current-buffer)))
        (delete-directory directory t)))))

(defun ende-chat-benchmark--timing-summary (samples)
  "Return elapsed min/median/max and total GC for SAMPLES."
  (let* ((times (sort (mapcar (lambda (sample) (plist-get sample :elapsed))
                            samples) #'<))
         (count (length times))
         (middle (/ count 2)))
    (list :min (car times)
          :median (if (cl-oddp count) (nth middle times)
                    (/ (+ (nth (1- middle) times) (nth middle times)) 2.0))
          :max (car (last times))
          :gc-count (cl-loop for sample in samples sum (plist-get sample :gc-count))
          :gc-seconds (cl-loop for sample in samples sum (plist-get sample :gc-seconds)))))

;;;###autoload
(defun ende-chat-benchmark-startup-run (&optional sizes samples scenarios variants)
  "Benchmark `ende-ask' through its first ordinary work dispatch.
SIZES defaults to (10 100) historical exchanges and SAMPLES to 3.
SCENARIOS selects from `ende-chat-benchmark-startup-scenarios'.
VARIANTS defaults to `ende-chat-benchmark-startup-variants'.
Named and blank tasks start without prior usage.  Compact variants complete
an untimed work request with mock input usage above the threshold, then time
the following question.  Mock title and summary responses arrive via
timers.  Normal job hooks and private SQLite recording run in every case.
Sessions with existing jobs or processes run each sample in a private Emacs.
Return phase entry times, inclusive operation counts/times, GC and timer
lateness in seconds.  Fixture construction and explicit GC precede timing."
  (interactive)
  (let ((sizes (or sizes '(10 100)))
        (samples (or samples 3))
        (scenarios (or scenarios ende-chat-benchmark-startup-scenarios))
        (variants (or variants ende-chat-benchmark-startup-variants))
        cases)
    (unless (and (consp sizes) (proper-list-p sizes)
                 (cl-every (lambda (size) (and (integerp size) (> size 0))) sizes)
                 (integerp samples) (> samples 0)
                 (consp scenarios) (proper-list-p scenarios)
                 (cl-subsetp scenarios ende-chat-benchmark-startup-scenarios)
                 (consp variants) (proper-list-p variants)
                 (cl-subsetp variants ende-chat-benchmark-startup-variants))
      (error "Expected positive sizes/samples and supported scenarios/variants"))
    (princ (format "Startup: Emacs %s; Org %s; %d samples; seconds to first work dispatch\n"
                   emacs-version (org-version) samples))
    (dolist (size sizes)
      (dolist (scenario scenarios)
        (dolist (variant variants)
          (let (raw fixture)
            (dotimes (index samples)
              (let ((sample (ende-chat-benchmark--startup-sample size scenario variant)))
                (setq fixture (plist-get sample :fixture))
                (cl-remf sample :fixture)
                (push sample raw)
                (princ (format "raw size=%d scenario=%s variant=%s sample=%d fixture=%S %S\n"
                               size scenario variant (1+ index) fixture sample))))
            (setq raw (nreverse raw))
            (let ((summary (ende-chat-benchmark--timing-summary raw)))
              (push (list :size size :scenario scenario :variant variant :fixture fixture
                          :samples raw :summary summary) cases)
              (princ (format "summary size=%d scenario=%s variant=%s %S\n"
                             size scenario variant summary)))))))
    (list :emacs-version emacs-version :org-version (org-version)
          :cases (nreverse cases))))

(defun ende-chat-benchmark--archive-fixture (rounds)
  "Insert a pending turn with ROUNDS archived tool exchanges and two fences."
  (let ((job (ende--make-job
              :id 1 :type 'chat :state 'running :profile ende-chat-benchmark--profile
              :instruction (list :response-level 2 :question-id "task" :request-id "request"
                                 :reply-only t :tool-store-file (ende-tool-store--filename)))))
    (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
      (dotimes (index rounds)
        (ende-chat-benchmark--tool-round job index)
        (when (memq (1+ index) (list (/ rounds 3) (/ (* 2 rounds) 3)))
          (ende-transcript-append (ende-job-transcript job) 'context-fence "Summary." nil 'complete))))
    (insert "** Task\n:PROPERTIES:\n:ENDE_CHAT_ID: task\n:END:\nInspect the files.\n"
            (ende-chat--public-transcript job)
            (ende-chat--work-text 2 "task" "request"))
    job))

(defun ende-chat-benchmark--stream (job work project)
  "Run PROJECT between streaming edits with JOB's WORK viewer visible or hidden."
  (save-window-excursion
    (with-temp-buffer
      (delete-other-windows)
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((pane (and (eq work 'visible) (split-window-below)))
             (transcript (ende-job-transcript job)) (start (float-time))
             (viewer (ende-work-buffer-open job)) opened result)
        (unwind-protect
            (progn
              (when pane
                (set-window-buffer pane viewer)
                (ende-work-buffer--refresh viewer))
              (setq opened (- (float-time) start))
              (dotimes (index 12)
                (ende-transcript-event transcript '(:type :delta :channel :content :text "text "))
                (ende-transcript-event transcript '(:type :reasoning-summary :item "plan" :text "thought "))
                (insert "edit\n")
                (when (= index 5) (setq result (funcall project)))
                (accept-process-output nil 0.01))
              (unless (and (eq (current-buffer) (window-buffer)) (eq viewer (ende-job-work-buffer job)))
                (error "Stream interrupted the editor or lost the viewer")))
          (setq start (float-time))
          (when (buffer-live-p viewer) (kill-buffer viewer)))
        (append result (list :open-seconds opened :close-seconds (- (float-time) start)))))))

(defun ende-chat-benchmark--project (doc at groups)
  "Count headings and standard property reads while expanding GROUPS at AT in DOC."
  (let ((build (symbol-function 'ende-chat--build-document-from-tree))
        (properties (symbol-function 'org-entry-properties))
        (reads 0) (headings 0))
    (cl-letf (((symbol-function 'ende-chat--build-document-from-tree)
               (lambda (tree)
                 (let ((parsed (funcall build tree)))
                   (cl-incf headings (length (ende-chat--document-headlines parsed)))
                   parsed)))
              ((symbol-function 'org-entry-properties)
               (lambda (&rest args)
                 (when (eq (cadr args) 'standard) (cl-incf reads))
                 (apply properties args))))
      (ende-chat--expanded-projection
       doc nil at
       (lambda (_projected target)
         (unless (equal (org-element-property :raw-value target) (org-element-property :raw-value at))
           (error "Projection changed destination")))
       groups))
    (list :headings headings :property-reads reads)))

(defun ende-chat-benchmark--projection-sample (size rounds &optional work)
  "Measure a projection with SIZE unrelated roots, ROUNDS tools and optional WORK."
  (ende-chat-benchmark--call-isolated
   (lambda (buffer)
     (insert "* Conversation\n")
     (when (zerop rounds) (insert "** Current\n"))
     (let* ((job (when (> rounds 0) (ende-chat-benchmark--archive-fixture rounds)))
            (groups (when job (ende-chat--archive-groups
                               "request" "task" (plist-get (ende-job-instruction job) :archive-count))))
            (position (save-excursion (org-back-to-heading t) (point))))
       (dotimes (index size) (insert (format "* Unrelated %d\n" index)))
       (goto-char position)
       (let* ((doc (ende-chat--conversation-document)) (at (ende-chat--headline-at-point doc))
              (project (lambda () (with-current-buffer buffer (ende-chat-benchmark--project doc at groups)))))
         (garbage-collect)
         (ende-chat-benchmark--timings
          '((projection . ende-chat--expanded-projection) (render . ende-work-buffer--render-pending))
          (lambda ()
            (let* ((started (float-time)) (count gcs-done) (gc gc-elapsed)
                   (result (if work (ende-chat-benchmark--stream job work project) (funcall project))))
              (append result (list :elapsed (- (float-time) started) :gc-count (- gcs-done count)
                                   :gc-seconds (- gc-elapsed gc)))))))))))

(defun ende-chat-benchmark-projection-run (&optional sizes rounds samples work)
  "Benchmark private projections in a clean batch Emacs.
SIZES defaults to (0 100 1000 5000) unrelated roots.  ROUNDS is zero for
the two-heading control or at least three for an archived tool transcript.
With tools, WORK can be `visible' or `hidden' to include streaming while
editing a separate buffer.  Opening includes the first render when visible.
Report SAMPLES measurements (default five) after a warm-up, in seconds."
  (let ((rounds (or rounds 0)) (samples (or samples 5)))
    (unless (and noninteractive (not (or (ende-all-live-jobs) (process-list))))
      (error "Use a clean batch Emacs for the projection benchmark"))
    (unless (and (integerp rounds) (or (and (zerop rounds) (not work)) (>= rounds 3))
                 (memq work '(nil visible hidden))
                 (integerp samples) (> samples 0) (cl-every #'natnump sizes))
      (error "Expected nonnegative sizes and positive samples; Work requires at least three rounds"))
    (cl-loop for size in (or sizes '(0 100 1000 5000)) collect
             (progn
               (ende-chat-benchmark--projection-sample size rounds work)
               (let* ((raw (cl-loop repeat samples collect (ende-chat-benchmark--projection-sample size rounds work)))
                      (summary (ende-chat-benchmark--timing-summary raw)))
                 (princ (format "roots=%d rounds=%d work=%s %S samples=%S\n" size rounds work summary raw))
                 (list :size size :rounds rounds :work work :summary summary :samples raw))))))

(provide 'ende-chat-benchmark)

;;; ende-chat-benchmark.el ends here
