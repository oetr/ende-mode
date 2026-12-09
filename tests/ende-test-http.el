;;; ende-test-http.el --- Local HTTP fixture -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(defun ende-test--web-send-chunks (connection chunks add-timer)
  (if (null chunks)
      (when (process-live-p connection)
        (process-send-eof connection))
    (funcall
     add-timer
     (run-at-time
      0.02 nil
      (lambda ()
        (when (process-live-p connection)
          (process-send-string connection (car chunks))
          (ende-test--web-send-chunks connection (cdr chunks) add-timer)))))))

(defun ende-test--web-request-complete-p (request)
  "Check that REQUEST contains headers and the advertised entity bytes."
  (when-let* ((end (string-search "\r\n\r\n" request)))
    (let ((headers (substring request 0 end)) (case-fold-search t))
      (or (not (string-match "\r\nContent-Length: *\\([0-9]+\\)" headers))
          (>= (string-bytes (substring request (+ end 4)))
              (string-to-number (match-string 1 headers)))))))

(defun ende-test--web-http-server (routes &optional host family binary)
  "Return a local HTTP server fixture for ROUTES on HOST and FAMILY.
When BINARY is non-nil, transfer raw bytes in both directions.  Capture
complete requests in arrival order as (PATH . REQUEST).  A function as
the route response receives the connection and the complete request."
  (let (requests clients timers server)
    (setq server
          (make-network-process
           :name "ende-test-web-server" :server t :host (or host "127.0.0.1") :service 0
           :family (or family 'ipv4) :noquery t
           :log
           (lambda (_server client message)
             (when (and (processp client) (string-prefix-p "accept " message))
               (push client clients)
               (when binary (set-process-coding-system client 'binary 'binary))
               (set-process-filter
                client
                (lambda (connection chunk)
                  (let ((request (concat (process-get connection :request) chunk)))
                    (process-put connection :request request)
                    (when (and (not (process-get connection :replied))
                               (ende-test--web-request-complete-p request))
                      (process-put connection :replied t)
                      (let* ((path (and (string-match "\\`[^ ]+ +\\([^ ]+\\)" request)
                                        (match-string 1 request)))
                             (response (cdr (assoc path routes))))
                        (push (cons path request) requests)
                        (cond
                         ((functionp response) (funcall response connection request))
                         ((eq response :hold) nil)
                         ((eq (car-safe response) :chunks)
                          (ende-test--web-send-chunks connection (cdr response)
                                                      (lambda (timer) (push timer timers))))
                         (t
                          (process-send-string
                           connection (or (if (eq (car-safe response) :partial) (cadr response) response)
                                          "HTTP/1.1 404 Not Found\r\nContent-Type: text/plain\r\nContent-Length: 9\r\n\r\nnot found"))
                          (process-send-eof connection))))))))))))
    (list :server server :port (process-contact server :service)
          :requests (lambda () (nreverse (copy-sequence requests)))
          :stop (lambda ()
                  (mapc #'cancel-timer timers)
                  (dolist (client clients) (when (process-live-p client) (delete-process client)))
                  (when (process-live-p server) (delete-process server))))))

(provide 'ende-test-http)
;;; ende-test-http.el ends here
