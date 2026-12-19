;;; ende-websocket-benchmark.el --- Offline WebSocket workloads -*- lexical-binding: t; -*-

;; Run in a fresh batch Emacs after compiling the transport and this file:
;; emacs -Q --batch -L lisp -L benchmark -l ende-websocket-benchmark \
;;   -f ende-websocket-benchmark-run
;; Use the same harness on both revisions.  This measures transport work,
;; including scheduling and client masking, not time waiting for the network.

(require 'cl-lib)
(require 'ende-websocket)

(defvar ende-websocket-benchmark-samples 7
  "Number of timed samples per workload, excluding a warm-up batch.")

(defun ende-websocket-benchmark--median (values)
  (let* ((sorted (sort (copy-sequence values) #'<))
         (mid (/ (length sorted) 2)))
    (/ (+ (nth mid sorted) (nth (/ (1- (length sorted)) 2) sorted)) 2.0)))

(defun ende-websocket-benchmark--measure (name count size rounds batch)
  "Measure ROUNDS of BATCH delivering COUNT messages of SIZE bytes each."
  (let ((gc-cons-threshold (* 16 1024 1024)) (gc-cons-percentage 0.0)
        times gcs conses chars)
    (funcall batch t)
    (dotimes (_ ende-websocket-benchmark-samples)
      (garbage-collect)
      (let ((before (memory-use-counts)) (gc gcs-done) (start (current-time)))
        (dotimes (_ rounds) (funcall batch nil))
        (push (* 1000 (float-time (time-since start))) times)
        (push (- gcs-done gc) gcs)
        (let ((after (memory-use-counts)))
          (push (- (car after) (car before)) conses)
          (push (- (nth 4 after) (nth 4 before)) chars))))
    (princ (format "%s messages=%d bytes/message=%d median_ms=%.3f gc=%.0f conses=%.0f string_chars=%.0f ms=[%s]\n"
                   name (* count rounds) size (ende-websocket-benchmark--median times)
                   (ende-websocket-benchmark--median gcs)
                   (ende-websocket-benchmark--median conses)
                   (ende-websocket-benchmark--median chars)
                   (mapconcat (lambda (ms) (format "%.3f" ms)) (nreverse times) ",")))))

(defun ende-websocket-benchmark--drain (socket)
  "Run SOCKET's scheduled work synchronously, without event loop latency."
  (while (ende-websocket--connection-work-timer socket)
    (cancel-timer (ende-websocket--connection-work-timer socket))
    (setf (ende-websocket--connection-work-timer socket) nil)
    (ende-websocket--run socket)))

(defun ende-websocket-benchmark--client (function)
  "Give FUNCTION a connected client and its binary process for one workload."
  (let ((socket (ende-websocket--new 'client (ende-websocket--limits nil) nil))
        (process (make-pipe-process :name "ws-benchmark" :noquery t :coding 'binary)))
    (unwind-protect
        (progn
          (ende-websocket--cancel-deadline socket 'handshake)
          (setf (ende-websocket--connection-state socket) 'open
                (ende-websocket--connection-process socket) process)
          (set-process-plist process (list 'ende-websocket--connection socket
                                           'ende-websocket--generation 0))
          (funcall function socket process))
      (ende-websocket-abort socket)
      (ende-websocket-benchmark--drain socket))))

(defun ende-websocket-benchmark--receive (name count rounds type payload &optional fragmented)
  "Pass prebuilt server frames through the filter, parser and message callback."
  (let* ((text (eq type 'text))
         (bytes (if text (encode-coding-string payload 'utf-8-unix) payload))
         ;; Split inside both the first three-byte and four-byte scalars.
         (frame (if fragmented
                    (concat (ende-websocket--wire 1 nil (substring bytes 0 2) 'server)
                            (ende-websocket--wire 0 nil (substring bytes 2 6) 'server)
                            (ende-websocket--wire 0 t (substring bytes 6) 'server))
                  (ende-websocket--wire (if text 1 2) t bytes 'server)))
         (wire (apply #'concat (make-list count frame)))
         (seen 0))
    (ende-websocket-benchmark--client
     (lambda (socket process)
       (setf (ende-websocket--connection-callbacks socket)
             (list :on-message (lambda (_ kind message)
                                 (unless (and (eq kind type) (equal message payload))
                                   (error "Wrong message in %s" name))
                                 (cl-incf seen))))
       (ende-websocket-benchmark--measure
        name count (length bytes) rounds
        (lambda (_warmup)
          (setq seen 0)
          (ende-websocket--filter process wire)
          (ende-websocket-benchmark--drain socket)
          (unless (and (= seen count) (eq (ende-websocket-state socket) 'open)
                       (not (ende-websocket-receive-pending-p socket)))
            (error "Incomplete delivery in %s" name))))))))

(defun ende-websocket-benchmark--send (name count rounds send payload)
  "Count single-frame writes, checking wire data during warm-up."
  (let* ((bytes (if (eq send #'ende-websocket-send-text)
                    (encode-coding-string payload 'utf-8-unix) payload))
         (opcode (if (eq send #'ende-websocket-send-binary) 2 1))
         (wire-size (+ (length bytes) (if (< (length bytes) 126) 6 8)))
         (seen 0) verify)
    (ende-websocket-benchmark--client
     (lambda (socket _process)
       (cl-letf (((symbol-function 'process-send-string)
                  (lambda (_ wire)
                    (unless (= (length wire) wire-size) (error "Wrong size in %s" name))
                    (when verify
                      (let* ((header (ende-websocket--frame-header wire 'server (length bytes)))
                             (frame (cdr header)))
                        (unless (and (ende-websocket--frame-final frame)
                                     (= (ende-websocket--frame-opcode frame) opcode)
                                     (= (ende-websocket--frame-length frame) (length bytes))
                                     (equal bytes (ende-websocket--mask
                                                   (substring wire (car header))
                                                   (ende-websocket--frame-mask frame) 0)))
                          (error "Wrong frame in %s" name))))
                    (cl-incf seen))))
         (ende-websocket-benchmark--measure
          name count (length bytes) rounds
          (lambda (warmup)
            (setq seen 0 verify warmup)
            (dotimes (_ count) (funcall send socket payload))
            (ende-websocket-benchmark--drain socket)
            (unless (and (= seen count) (eq (ende-websocket-state socket) 'open)
                         (zerop (ende-websocket--connection-output-items socket)))
              (error "Incomplete writes in %s" name)))))))))

(defun ende-websocket-benchmark-run ()
  "Print raw elapsed times and median per-sample counters for fixed workloads."
  (princ (format "Emacs %s transport=%s samples=%d GC=16MiB\n"
                 emacs-version (symbol-file 'ende-websocket-send-text)
                 ende-websocket-benchmark-samples))
  (let ((unicode (apply #'concat (make-list 1024 "café→😀"))))
    (ende-websocket-benchmark--receive
     'rx-deltas 64 128 'text "{\"type\":\"response.output_text.delta\",\"delta\":\"hello\"}")
    (ende-websocket-benchmark--receive 'rx-fragments 64 32 'text "a€😀z" t)
    (ende-websocket-benchmark--receive 'rx-binary 1 24 'binary (make-string 1048576 42))
    (ende-websocket-benchmark--receive 'rx-unicode 1 128 'text unicode)
    (ende-websocket-benchmark--send 'tx-ascii 1 128 #'ende-websocket-send-text
                                    (make-string 16384 ?a))
    (ende-websocket-benchmark--send 'tx-unicode 1 128 #'ende-websocket-send-text unicode)
    (ende-websocket-benchmark--send 'tx-utf8 1 128 #'ende-websocket-send-text-bytes
                                    (encode-coding-string unicode 'utf-8-unix))
    (ende-websocket-benchmark--send 'tx-audio 64 64 #'ende-websocket-send-binary
                                    (make-string 640 42))))

(provide 'ende-websocket-benchmark)
;;; ende-websocket-benchmark.el ends here
