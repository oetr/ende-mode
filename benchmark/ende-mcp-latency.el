;;; ende-mcp-latency.el --- MCP editor heartbeat probe -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Offline, with real Emacs timers.  Unlike the throughput benchmark, measure
;; wall time including intentional yields.  Count the initial and final gaps
;; even if no heartbeat can run before the delivery callback.

;;; Code:

(require 'ende-mcp-benchmark)

(defun ende-mcp-latency--measure (name start)
  "Time START through its completion callback, reporting gaps for NAME."
  (let ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0)
        totals dispatches gaps ticks)
    (dotimes (sample (1+ ende-mcp-benchmark-samples))
      (garbage-collect)
      (let* ((gap 0.0) (beats 0) (begin (float-time)) (last begin) finish dispatched
             (timer (run-at-time 0.001 0.001
                                 (lambda ()
                                   (unless finish
                                     (let ((now (float-time)))
                                       (setq gap (max gap (- now last)) last now)
                                       (cl-incf beats)))))))
        (unwind-protect
            (progn
              (funcall start (lambda () (setq finish (float-time))))
              (setq dispatched (float-time))
              (while (and (not finish) (< (- (float-time) begin) 10))
                (accept-process-output nil 0.001))
              (unless finish (error "No completion in %s" name))
              (when (> sample 0)
                (push beats ticks)
                (push (* 1000 (- dispatched begin)) dispatches)
                (push (* 1000 (- finish begin)) totals)
                (push (* 1000 (max gap (- finish last))) gaps)))
          (cancel-timer timer))))
    (princ (format "%s dispatch_ms=%.3f elapsed_ms=%.3f ticks=%.0f median_max_gap_ms=%.3f max_gaps_ms=[%s]\n"
                   name (ende-mcp-benchmark--median dispatches) (ende-mcp-benchmark--median totals)
                   (ende-mcp-benchmark--median ticks) (ende-mcp-benchmark--median (copy-sequence gaps))
                   (mapconcat (lambda (ms) (format "%.3f" ms)) (nreverse gaps) ",")))))

(defun ende-mcp-latency-run ()
  "Measure editor heartbeat gaps during tool discovery and notification bursts."
  (princ (format "Emacs %s samples=%d heartbeat=1ms GC=16MiB\n" emacs-version ende-mcp-benchmark-samples))
  (let* ((specs (cl-loop for i below 4096 collect (list :name (format "tool%d" i) :inputSchema '(:type "object"))))
         (page (ende-protocol-json-read-string (json-serialize (list :tools (vconcat specs)))))
         (client (ende-mcp--client :grants '((wild docs "*" "binding")))))
    (cl-letf (((symbol-function 'ende-mcp--exchange)
               (lambda (_client _method _params reply) (funcall reply page nil))))
      (ende-mcp-latency--measure
       'discover-4096
       (lambda (done)
         (ende-mcp--discover client (lambda (failure)
                                      (unless (and (not failure) (= (length (ende-mcp-client-tools client)) 4096))
                                        (error "Incomplete catalog"))
                                      (funcall done)))))))
  (let* ((notification "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}")
         (reply "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}")
         (stdio (concat (apply #'concat (make-list 8192 (concat notification "\n"))) reply "\n"))
         (sse (concat (apply #'concat (make-list 8192 (concat "data: " notification "\n\n"))) "data: " reply "\n\n")))
    (ende-mcp-latency--measure
     'stdio-8192
     (lambda (done)
       (let ((client (ende-mcp--client :process 'wire :input (ende-stream-text-create) :pending 1
                                       :callback (lambda (result _failure) (when (hash-table-p result) (funcall done))))))
         (ende-mcp--stdio-input client 'wire stdio))))
    (ende-mcp-benchmark--with-curl '(200 "text/event-stream")
      (ende-mcp-latency--measure
       'sse-8192
       (lambda (done)
         (let* ((count 0)
                (request (ende-mcp-http-start
                          "https://example.invalid/mcp" :id 1 :body "{}" :timeout 30 :limit 1048576
                          :on-message (lambda (_) (cl-incf count))
                          :on-end (lambda (_request message _failure)
                                    (when (and message (= count 8192)) (funcall done))))))
           (ende-mcp-http--input request nil sse)))))))

(provide 'ende-mcp-latency)
;;; ende-mcp-latency.el ends here
