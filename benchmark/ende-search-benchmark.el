;;; ende-search-benchmark.el --- Standalone project search benchmark -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'ende-tools)

(defvar ende-search-benchmark-sizes '(100 1000 10000)
  "Numbers of text blocks per fixture.")
(defvar ende-search-benchmark-samples 5
  "Uninstrumented samples per workload, layer and cache state.")
(defvar ende-search-benchmark-instrument nil
  "Also collect separate, untimed direct-call counters.")
(defvar ende-search-benchmark-timeout 30
  "Maximum seconds to wait for worker readiness or each callback.")
(defvar ende-search-benchmark--counters nil)

(defconst ende-search-benchmark--block
  (concat "préface\nα needle\nbridge\nomega\n" (make-string 1000 ?x) "\n"))

(defun ende-search-benchmark--fixture (root size large)
  "Write deterministic ROOT fixture of SIZE blocks; group blocks when LARGE.
Return an independent in-memory manifest of paths and block counts."
  (make-directory (expand-file-name "data" root))
  (let ((remaining size) (index 0) manifest)
    (while (> remaining 0)
      (let* ((blocks (min remaining (if large 100 1)))
             (path (format "data/%06d.txt" index))
             (last (= blocks remaining)))
        (with-temp-file (expand-file-name path root)
          (set-buffer-file-coding-system 'utf-8-unix)
          (dotimes (_ blocks) (insert ende-search-benchmark--block))
          (when last (insert "rare-final\n")))
        (push (list path blocks last) manifest)
        (cl-incf index)
        (cl-decf remaining blocks)))
    (dotimes (index (max 1 (/ size 10)))
      (dolist (pattern '("data/hidden%06d.txt" "denied%06d.bin" "excluded/secret%06d.txt"))
        (let ((path (expand-file-name (format pattern index) root)))
          (make-directory (file-name-directory path) t)
          (with-temp-file path (insert "SENTINEL needle rare-final\n")))))
    (nreverse manifest)))

(defun ende-search-benchmark--configuration (root)
  "Return a resolved-style, restricted file policy for ROOT."
  (list :root root :active-tools '(search_project)
        :tool-resources '((search_project project) (list_project_files project))
        :resources '((project :type file :include-regexps ("\\.txt\\'")
                              :exclude-regexps ("hidden[^/]*\\.txt\\'")))))

(defun ende-search-benchmark--workloads ()
  "Return the bounded representative matrix."
  '((exact ("query" . "needle") ("glob" . "data/000000.txt"))
    (narrow ("query" . "needle") ("glob" . "data/000000*.txt"))
    (absent ("query" . "SENTINEL"))
    (rare ("query" . "rare-final"))
    (dense ("query" . "needle") ("max_results" . 3))
    (multi ("patterns" . ["needle" "omega"]) ("glob" . "data/000000.txt"))
    (multiline ("regexp" . "needle\nbridge") ("glob" . "data/000000.txt"))
    (context ("query" . "needle") ("glob" . "data/000000.txt")
             ("context_before" . 1) ("context_after" . 1))
    (byte-cap ("query" . "needle") ("context_before" . 1) ("context_after" . 1))))

(defun ende-search-benchmark--oracle (manifest workload)
  "Project expected results from MANIFEST and WORKLOAD, without searching."
  (let ((kind (car workload)) (count 0) files)
    (dolist (entry manifest)
      (pcase-let ((`(,path ,blocks ,last) entry))
        (when (or (memq kind '(absent rare dense byte-cap))
                  (equal path "data/000000.txt"))
          (let (matches)
            (dotimes (block blocks)
              (when (and (not (memq kind '(absent rare)))
                         (or (not (memq kind '(dense byte-cap)))
                             (< count (if (eq kind 'dense) 3 1))))
                (push (append (list :line (+ 2 (* block 5)) :char_offset 2 :match "α needle")
                              (when (memq kind '(context byte-cap))
                                (list :context "préface\nα needle\nbridge"))) matches)
                (cl-incf count)
                (when (eq kind 'multi)
                  (push (list :line (+ 4 (* block 5)) :char_offset 0 :match "omega") matches))))
            (when (and last (eq kind 'rare))
              (push (list :line (1+ (* blocks 5)) :char_offset 0 :match "rare-final") matches))
            (when matches (push (list :path path :matches (nreverse matches)) files))))))
    (list :files (nreverse files)
          :truncated (if (or (and (eq kind 'byte-cap)
                                  (> (apply #'+ (mapcar #'cadr manifest)) 1))
                             (and (eq kind 'dense)
                                  (>= (apply #'+ (mapcar #'cadr manifest)) 3)))
                         t :json-false))))

(defun ende-search-benchmark--decode (string)
  "Decode JSON STRING consistently across benchmark layers."
  (json-parse-string string :object-type 'plist :array-type 'list
                     :false-object :json-false :null-object nil))

(defun ende-search-benchmark--validate (value expected)
  "Fail closed unless VALUE's complete semantic projection equals EXPECTED."
  (let ((projection
         (list :files
               (mapcar (lambda (file)
                         (unless (stringp (plist-get file :source_version))
                           (error "Search benchmark missing captured source version"))
                         (list :path (plist-get file :path)
                               :matches (plist-get file :matches)))
                       (plist-get value :files))
               :truncated (plist-get value :truncated))))
    (unless (equal projection expected)
      (error "Search benchmark validation failed: expected %S, got %S" expected projection))
    (when (> (ende-tools--browse-response-bytes 'search_project value) ende-tools-max-browse-output-bytes)
      (error "Search benchmark exceeded its output byte limit"))
    (unless (natnump (plist-get value :files_inspected))
      (error "Search benchmark invalid inspection count"))))

(defun ende-search-benchmark--ready ()
  "Wait outside timing for the runtime's ready project standby, or fail."
  (ende-worker-prewarm)
  (let ((deadline (+ (float-time) ende-search-benchmark-timeout)))
    (while (and ende-worker--standby
                (eq (ende-worker--worker-phase ende-worker--standby) 'starting)
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (unless (and ende-worker--standby
                 (eq (ende-worker--worker-phase ende-worker--standby) 'ready)
                 (process-live-p (ende-worker--worker-process ende-worker--standby)))
      (error "Search benchmark worker readiness failed or timed out"))))

(defun ende-search-benchmark--invoke (layer arguments root configuration cache)
  "Invoke LAYER with ARGUMENTS under CONFIGURATION and shared CACHE."
  (let* ((ende-tools--access-config configuration)
         (ende-tools--access-tool 'search_project)
         (ende-tools--project-cache cache)
         (ende-tools--project-cache-delta nil)
         (ende-tools--project-cache-room
          (- ende-project-cache-limit (hash-table-count (ende-project-cache-allowed cache))))
         (ende-tools--commit-project-cache
          (lambda (key delta)
            (ende-project-cache-context cache key)
            (ende-project-cache-merge cache delta))))
    (if (eq layer 'direct)
        (let ((ende-tools--project-context
               (or ende-tools--project-context
                   (ende-tools--prepare-project-context arguments root))))
          (ende-project-cache-context cache (plist-get ende-tools--project-context :key))
          (ende-tools--search-project arguments root))
      (let* ((done nil) result cancel
             (deadline (+ (float-time) ende-search-benchmark-timeout))
             (ende-tools--register-cancellation-function
              (lambda (function) (setq cancel function)))
             (dispatch
              (lambda ()
                (ende-tools-call-async
                 (list :id "benchmark" :name "search_project" :arguments (json-encode arguments))
                 configuration (lambda (json) (setq result json done t))))))
        (unwind-protect
            (progn
              (if (eq layer 'worker-json)
                  (cl-letf (((symbol-function 'ende-worker-run-prewarmed)
                             (symbol-function 'ende-worker-run)))
                    (funcall dispatch))
                (funcall dispatch))
              (while (and (not done) (< (float-time) deadline))
                (accept-process-output nil 0.01))
              (unless done (error "Search benchmark worker timed out"))
              result)
          (when cancel (funcall cancel)))))))

(defun ende-search-benchmark--result (raw layer)
  "Decode RAW from LAYER outside the measurement window."
  (if (eq layer 'direct)
      (ende-search-benchmark--decode (ende-tools--json-encode-tool-result raw))
    (let ((reply (ende-search-benchmark--decode raw)))
      (unless (eq (plist-get reply :ok) t)
        (error "Search benchmark worker failed: %S" reply))
      (plist-get reply :result))))

(defun ende-search-benchmark--count (name original &rest arguments)
  "Count NAME and forward ARGUMENTS to ORIGINAL in a separate diagnostic run."
  (let ((result (apply original arguments)))
    (cl-incf (alist-get name ende-search-benchmark--counters 0))
    (when (eq name 'insert-file-contents)
      (cl-incf (alist-get 'read-bytes ende-search-benchmark--counters 0)
               (string-bytes (buffer-string))))
    result))

(defun ende-search-benchmark--instrument (function)
  "Call FUNCTION with temporary direct-only filesystem counters."
  (let (wrappers (ende-search-benchmark--counters
                  '((file-truename . 0) (file-symlink-p . 0) (file-attributes . 0)
                    (insert-file-contents . 0) (read-bytes . 0)
                    (ende-tools--matching-path-scopes . 0))))
    (setq ende-search-benchmark--counters (copy-tree ende-search-benchmark--counters))
    (unwind-protect
        (progn
          (dolist (name '(file-truename file-symlink-p file-attributes insert-file-contents
                         ende-tools--matching-path-scopes))
            (let ((wrapper (apply-partially #'ende-search-benchmark--count name)))
              (push (cons name wrapper) wrappers)
              (advice-add name :around wrapper)))
          (funcall function)
          (mapcar (lambda (entry) (cons (symbol-name (car entry)) (cdr entry)))
                  ende-search-benchmark--counters))
      (dolist (entry wrappers) (advice-remove (car entry) (cdr entry))))))

(defun ende-search-benchmark--summary (samples field)
  "Return median and nearest-rank p95 for FIELD in SAMPLES."
  (let* ((values (sort (mapcar (lambda (sample) (plist-get sample field)) samples) #'<))
         (n (length values)))
    (list :median (if (cl-oddp n) (nth (/ n 2) values)
                    (/ (+ (nth (1- (/ n 2)) values) (nth (/ n 2) values)) 2.0))
          :p95 (nth (1- (ceiling (* 0.95 n))) values))))

(defun ende-search-benchmark--sample (layer arguments root configuration cache)
  "Return (RAW . METRICS) for LAYER with ARGUMENTS, ROOT, CONFIGURATION and CACHE.
Require a validated dispatch for `worker-json-ready'.  Use `worker-json-auto'
to measure consecutive calls without waiting for standby replenishment."
  (let* ((before (ende-worker-standby-stats))
         (entries (hash-table-count (ende-project-cache-allowed cache)))
         (lag 0.0) (interval 0.002) (next (+ (float-time) interval))
         (timer (run-at-time interval interval
                             (lambda ()
                               (let ((now (float-time)))
                                 (setq lag (max lag (- now next)) next (+ now interval))))))
         raw sample)
    (unwind-protect
        (let ((gc-before gcs-done) (gc-time-before gc-elapsed) (start (float-time)))
          (setq raw (ende-search-benchmark--invoke layer arguments root configuration cache))
          (let ((ended (float-time)))
            ;; A synchronous call can block every tick, including the last one.
            (setq sample (list :wall (- ended start)
                               :gc_count (- gcs-done gc-before)
                               :gc_seconds (- gc-elapsed gc-time-before)
                               :cache_entries_before entries
                               :parent_timer_max_lag (max lag (- ended next))))))
      (cancel-timer timer))
    (let ((counts (cl-loop for (key value) on (ende-worker-standby-stats) by #'cddr
                           append (list key (- value (plist-get before key))))))
      (when (eq layer 'worker-json-ready)
        (when (> (plist-get counts :rejected) 0)
          (error "Search benchmark ready worker validation failed"))
        (unless (and (= 1 (plist-get counts :consumed)) (zerop (plist-get counts :missed)))
          (error "Search benchmark ready worker checkout missed")))
      (cons raw (plist-put sample :standby counts)))))

(defun ende-search-benchmark--case (root configuration manifest workload layer state)
  "Measure one WORKLOAD, LAYER and cache STATE in ROOT."
  (unwind-protect
      (progn
        (ende-worker-shutdown)
        (let* ((arguments (if (assoc "max_results" (cdr workload)) (cdr workload)
                             (append (cdr workload) '(("max_results" . 20000)))))
               (expected (ende-search-benchmark--oracle manifest workload))
               (cache (ende-project-cache-create))
               ;; One versioned contextual hit uses 356 bytes; two use 443.
               (ende-tools-max-browse-output-bytes (if (eq (car workload) 'byte-cap) 360 10000000))
               (ende-tools--access-config configuration)
               (ende-tools--access-tool 'search_project)
               (ende-tools--project-context
                (when (eq layer 'direct) (ende-tools--prepare-project-context arguments root)))
               samples counters prewarmed-entries)
          (when (eq state 'prewarmed)
            (when (eq layer 'worker-json-ready) (ende-search-benchmark--ready))
            (ende-search-benchmark--validate
             (ende-search-benchmark--result
              (car (ende-search-benchmark--sample layer arguments root configuration cache)) layer) expected))
          (setq prewarmed-entries (hash-table-count (ende-project-cache-allowed cache)))
          (dotimes (_ ende-search-benchmark-samples)
            (when (eq state 'fresh) (setq cache (ende-project-cache-create)))
            (garbage-collect)
            (when (eq layer 'worker-json-ready) (ende-search-benchmark--ready))
            (pcase-let ((`(,raw . ,sample)
                         (ende-search-benchmark--sample layer arguments root configuration cache)))
              (let* ((result (ende-search-benchmark--result raw layer))
                     (encoded (json-encode result)))
                (ende-search-benchmark--validate result expected)
                (setq sample
                      (append sample
                              (list :result_bytes (string-bytes encoded)
                                    :files_inspected (plist-get result :files_inspected)
                                    :matching_lines
                                    (cl-loop for file in (plist-get result :files)
                                             sum (length (plist-get file :matches)))))))
              (push sample samples)))
          (when (and ende-search-benchmark-instrument (eq layer 'direct))
            (when (eq state 'fresh) (setq cache (ende-project-cache-create)))
            (setq counters
                  (ende-search-benchmark--instrument
                   (lambda ()
                     (ende-search-benchmark--validate
                      (ende-search-benchmark--result
                       (ende-search-benchmark--invoke layer arguments root configuration cache) layer)
                      expected)))))
          (list :workload (symbol-name (car workload)) :arguments arguments
                :output_byte_limit ende-tools-max-browse-output-bytes
                :layer (symbol-name layer) :cache (symbol-name state)
                :prewarmed_entries prewarmed-entries
                :samples (vconcat (reverse samples))
                :wall (ende-search-benchmark--summary samples :wall)
                :gc_count (ende-search-benchmark--summary samples :gc_count)
                :gc_seconds (ende-search-benchmark--summary samples :gc_seconds)
                :parent_timer_max_lag (ende-search-benchmark--summary samples :parent_timer_max_lag)
                :instrumentation counters)))
    (ende-worker-shutdown)))

;;;###autoload
(defun ende-search-benchmark-run ()
  "Return a validated JSON-serializable search benchmark report.
In batch mode also print JSON.  Configure `ende-search-benchmark-sizes',
`ende-search-benchmark-samples' and `ende-search-benchmark-instrument' before
calling.  Fresh refers to policy cache, never to a cold operating-system cache.
Worker-json is cold; worker-json-ready excludes readiness waits and
requires a validated standby dispatch."
  (interactive)
  (ende-worker-shutdown)
  (unless (and (consp ende-search-benchmark-sizes)
               (cl-every (lambda (n) (and (integerp n) (> n 0))) ende-search-benchmark-sizes)
               (integerp ende-search-benchmark-samples) (> ende-search-benchmark-samples 0)
               (numberp ende-search-benchmark-timeout) (> ende-search-benchmark-timeout 0))
    (error "Search benchmark sizes and samples must be positive integers"))
  (let ((gc-cons-threshold 800000)
        (gc-cons-percentage 0.1)
        (case-fold-search nil)
        (ende-project-excluded-path-patterns '("\\`excluded/"))
        (ende-tools-max-search-files 1000000)
        (ende-tools-max-search-results 20000)
        (ende-tools-max-search-context-lines 20)
        fixtures)
    (dolist (size ende-search-benchmark-sizes)
      (dolist (large '(nil t))
        (let ((root (file-name-as-directory (make-temp-file "ende-search-benchmark-" t))))
          (unwind-protect
              (let* ((manifest (ende-search-benchmark--fixture root size large))
                     (configuration (ende-search-benchmark--configuration root)) cases)
                (dolist (workload (ende-search-benchmark--workloads))
                  (dolist (layer '(direct worker-json worker-json-ready))
                    (dolist (state '(fresh prewarmed))
                      (push (ende-search-benchmark--case root configuration manifest workload layer state) cases))))
                (push (list :blocks size :layout (if large "fewer-large" "many-small")
                            :blocks_per_file (if large 100 1)
                            :disallowed_files (* 3 (max 1 (/ size 10)))
                            :allowed_files (length manifest)
                            :allowed_bytes (+ (* size (string-bytes ende-search-benchmark--block))
                                              (string-bytes "rare-final\n"))
                            :cases (vconcat (nreverse cases))) fixtures))
            (ende-worker-shutdown)
            (delete-directory root t)))))
    (let ((report
           (list :environment
                 (list :emacs emacs-version :system system-configuration
                       :system_type (symbol-name system-type) :ende (or (bound-and-true-p ende-version) "unknown")
                       :tools_library (locate-library "ende-tools")
                       :tools_sha256 (with-temp-buffer
                                       (insert-file-contents-literally (locate-library "ende-tools"))
                                       (secure-hash 'sha256 (current-buffer)))
                       :benchmark_compiled (byte-code-function-p (symbol-function 'ende-search-benchmark-run))
                       :native_compilation (if (and (fboundp 'native-comp-available-p)
                                                   (native-comp-available-p)) t :json-false))
                 :settings (list :sizes (vconcat ende-search-benchmark-sizes)
                                 :samples ende-search-benchmark-samples :case_fold :json-false
                                 :parent_gc_threshold gc-cons-threshold
                                 :parent_gc_percentage gc-cons-percentage
                                 :max_search_files ende-tools-max-search-files
                                 :max_results ende-tools-max-search-results
                                 :context_limit ende-tools-max-search-context-lines
                                 :cache_limit ende-project-cache-limit
                                 :policy "include .txt; deny hidden*.txt; exclude excluded/"
                                 :os_cache "uncontrolled, fixtures recently written; fresh means policy cache only"
                                 :gc_scope "parent process only; worker GC excluded"
                                 :timing (concat "direct: prepared policy; worker-json: cold dispatch through JSON callback; "
                                                 "worker-json-ready: validated hit from checkout through JSON callback, "
                                                 "including async replenishment; readiness waits untimed")
                                 :timer "all layers, 2ms repeating parent timer including final gap"
                                 :standby "session counter deltas during each invocation, excluding readiness waits"
                                 :units "wall, gc_seconds, parent_timer_max_lag: seconds"
                                 :instrumentation "separate direct-only run; read-bytes counts decoded buffer bytes"
                                 :worker_timeout ende-search-benchmark-timeout)
                 :fixtures (vconcat (nreverse fixtures)))))
      (when noninteractive (princ (concat (json-encode report) "\n")))
      report)))

(provide 'ende-search-benchmark)
;;; ende-search-benchmark.el ends here
