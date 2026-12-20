;;; ende-mcp-benchmark.el --- Offline MCP workloads -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Run `make benchmark-mcp'.  Time decoded tools/list pages and wire input
;; separately, not network, curl or server latency.  No catalog is needed.
;; Run queued turns immediately here; `ende-mcp-latency' uses real timers.
;; For the pre-queue baseline, copy both benchmark modules to the benchmark/
;; directory of a clean checkout, then run `make check' and the two batch
;; Emacs invocations from the current benchmark-mcp rule in that checkout.

;;; Code:

(require 'cl-lib)
(require 'ende-mcp)

(defvar ende-mcp-benchmark-samples 7
  "Number of timed batches per workload, excluding warm-up.")

(defun ende-mcp-benchmark--median (values)
  (let* ((sorted (sort values #'<)) (n (length sorted)))
    (/ (+ (nth (/ n 2) sorted) (nth (/ (1- n) 2) sorted)) 2.0)))

(defun ende-mcp-benchmark--measure (name count operation)
  "Run COUNT repetitions of OPERATION per sample of NAME, including GC."
  (let ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0)
        times gcs conses chars)
    (funcall operation)
    (dotimes (_ ende-mcp-benchmark-samples)
      (garbage-collect)
      (let ((before (memory-use-counts)) (gc gcs-done) (start (current-time)))
        (dotimes (_ count) (funcall operation))
        (push (* 1000 (float-time (time-since start))) times)
        (push (- gcs-done gc) gcs)
        (let ((after (memory-use-counts)))
          (push (- (car after) (car before)) conses)
          (push (- (nth 4 after) (nth 4 before)) chars))))
    (princ (format "%s count=%d median_ms=%.3f gc=%.0f conses=%.0f string_chars=%.0f ms=[%s]\n"
                   name count (ende-mcp-benchmark--median (copy-sequence times))
                   (ende-mcp-benchmark--median gcs) (ende-mcp-benchmark--median conses)
                   (ende-mcp-benchmark--median chars)
                   (mapconcat (lambda (ms) (format "%.3f" ms)) (nreverse times) ",")))))

(defun ende-mcp-benchmark--catalog (size wildcard rounds)
  "Discover SIZE tools in reverse order, then filter the published tools.
With WILDCARD exclude every fourth name.  Time ROUNDS full discoveries."
  (let* ((kind (if wildcard "wild" "named"))
         (names (cl-loop for i below size collect (format "tool%04d" i)))
         (grants (cl-loop for name in names
                          collect (list (ende-chat-config--mcp-alias 'docs name) 'docs name "binding")))
         (excluded (and wildcard (cl-loop for name in names by #'cddddr collect name)))
         (expected (cl-loop for grant in grants unless (member (caddr grant) excluded) collect (car grant)))
         (selection (if wildcard (list (list (ende-chat-config--mcp-alias 'docs "*") 'docs "*" "binding" excluded))
                      grants))
         (client (ende-mcp--client :name 'docs :grants selection))
         (clients (list client)) (policy (list :mcp-tools (copy-tree selection)))
         (pages (vconcat
                 (cl-loop for group in (seq-partition (reverse names) 128) for i from 1
                          for specs = (cl-loop for name in group collect
                                               (list :name name :inputSchema '(:type "object")))
                          for page = (ende-protocol-json-read-string
                                      (json-serialize (list :tools (vconcat specs))))
                          when (< (* i 128) size) do (puthash "nextCursor" (number-to-string i) page)
                          collect page))))
    (cl-letf (((symbol-function 'ende-mcp--exchange)
               (lambda (_client _method params reply)
                 (funcall reply (aref pages (if params (string-to-number (plist-get params :cursor)) 0)) nil))))
      (ende-mcp-benchmark--measure
       (format "discover-%s-%d" kind size) rounds
       (lambda ()
         (let (done)
           (ende-mcp--discover client (lambda (failure) (setq done (or failure t))))
           (unless (and (eq done t) (equal (mapcar #'car (ende-mcp-client-tools client)) expected))
             (error "Incomplete discovery: %S" done))))))
    (ende-mcp-benchmark--measure
     (format "filter-%s-%d" kind size) (* 8 rounds)
     (lambda ()
       (unless (equal (mapcar #'car (ende-mcp-tools clients policy)) expected)
         (error "Wrong filtered tools"))))))

(defun ende-mcp-benchmark--drain (stream)
  "Run STREAM's scheduled turns without waiting for the editor clock."
  (while-let ((timer (ende-stream-session-drain-timer stream)))
    (cancel-timer timer)
    (apply (timer--function timer) (timer--args timer))))

(defmacro ende-mcp-benchmark--with-curl (headers &rest body)
  "Run BODY with a process-free curl fixture returning HEADERS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'ende-curl-start-request) #'ignore)
             ((symbol-function 'ende-curl--final-response-headers) (lambda (&rest _) ,headers))
             ((symbol-function 'set-process-coding-system) #'ignore)
             ((symbol-function 'ende-worker-send) #'ignore)
             ((symbol-function 'process-status) (lambda (_) 'exit))
             ((symbol-function 'process-exit-status) (lambda (_) 0)))
     ,@body))

(defun ende-mcp-benchmark--wire (kind size split count)
  "Deliver COUNT responses of KIND with SIZE text characters, in SPLIT chunks."
  (let* ((text (make-string size ?x))
         (json (json-serialize (list :jsonrpc "2.0" :id 1 :result (list :text text))))
         (wire (pcase kind ('stdio (concat json "\n")) ('sse (concat "data: " json "\r\n\r\n")) (_ json)))
         (chunks (if split (seq-partition wire 4096) (list wire)))
         (name (format "%s-%dB-%dchunks" kind (string-bytes wire) (length chunks)))
         (headers (list 200 (if (eq kind 'sse) "text/event-stream" "application/json; charset=utf-8")))
         (client (ende-mcp--client :process 'wire :input (ende-stream-text-create)))
         result)
    ;; Exercise start, mode selection, filter, sentinel and settlement without
    ;; creating a process.  The fake curl always exits successfully.
    (ende-mcp-benchmark--with-curl headers
      (ende-mcp-benchmark--measure
       name count
       (lambda ()
         (setq result nil)
         (if (eq kind 'stdio)
             (progn
               (setf (ende-mcp-client-pending client) 1 (ende-mcp-client-received client) 0
                     (ende-mcp-client-callback client) (lambda (value _failure) (setq result value)))
               (dolist (chunk chunks) (ende-mcp--stdio-input client 'wire chunk))
               ;; Older revisions dispatched synchronously in both filters.
               (when (fboundp 'ende-mcp-client-stdio-stream)
                 (ende-mcp-benchmark--drain (ende-mcp-client-stdio-stream client))))
           (let ((request (ende-mcp-http-start
                           "https://example.invalid/mcp" :id 1 :body "{}" :timeout 30 :limit 1048576
                           :on-end (lambda (_request message _failure)
                                     (setq result (ende-protocol-json-get "result" message))))))
             (dolist (chunk chunks) (ende-mcp-http--input request nil chunk))
             (ende-mcp-http--sentinel request nil "finished")
             (when (fboundp 'ende-mcp-http-stream)
               (when-let* ((stream (ende-mcp-http-stream request)))
                 (ende-mcp-benchmark--drain stream)))))
         (unless (equal text (ende-protocol-json-get "text" result))
           (error "Incorrect delivery in %s" name)))))))

(defun ende-mcp-benchmark-run ()
  "Report batch medians, allocation counters and every elapsed sample."
  (princ (format "Emacs %s mcp=%s http=%s samples=%d GC=16MiB\n"
                 emacs-version (symbol-file 'ende-mcp-tools) (symbol-file 'ende-mcp-http-start)
                 ende-mcp-benchmark-samples))
  (ende-mcp-benchmark--catalog 16 nil 128)
  (ende-mcp-benchmark--catalog 1024 nil 4)
  (ende-mcp-benchmark--catalog 1024 t 4)
  (dolist (kind '(stdio json sse))
    (ende-mcp-benchmark--wire kind 65536 nil 128)
    (ende-mcp-benchmark--wire kind 65536 t 128)))

(provide 'ende-mcp-benchmark)
;;; ende-mcp-benchmark.el ends here
