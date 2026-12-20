;;; ende-web-benchmark.el --- Loopback document retrieval workloads -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Measure complete serialized tool results and real loopback requests, not
;; provider time.  Each task starts with a fresh job cache.  Use batch Emacs
;; with lisp, tests and benchmark on the load path.

;;; Code:

(require 'cl-lib)
(require 'ende-tools)
(require 'ende-test-http)

(declare-function ende-test--web-policy "ende-web-fetch-test" (pattern))
(declare-function ende-test--web-response "ende-web-fetch-test" (status headers body))
(declare-function ende-test--web-await "ende-web-fetch-test" (start &optional timeout))

(defun ende-web-benchmark--run (task documents exercise)
  "Serve DOCUMENTS and give EXERCISE a tool dispatcher and TASK's entry URL."
  (let* ((routes (cl-loop for (path mime body) in documents
                          collect (cons path (ende-test--web-response
                                              "200 OK" (concat "Content-Type: " mime "\r\n") body))))
         (server (ende-test--web-http-server routes))
         (base (format "http://127.0.0.1:%d" (plist-get server :port)))
         (ende-web-current-cache (ende-web-cache-create))
         (bytes 0) (calls 0))
    (unwind-protect
        (let ((policy (ende-test--web-policy (concat base "/**"))) (start (float-time)))
          (cl-labels ((browse (&rest args)
                        (let* ((call (list :id (number-to-string (cl-incf calls)) :name "web_fetch"
                                           :arguments (json-serialize args)))
                               (text (car (ende-test--web-await
                                           (lambda (done)
                                             (ende-tools-call-async call policy (lambda (s) (funcall done s nil))))
                                           15)))
                               (response (json-parse-string text :object-type 'plist)))
                          (unless (eq t (plist-get response :ok)) (error "%s: %s" task text))
                          (cl-incf bytes (string-bytes text))
                          (plist-get response :result))))
            (unless (funcall exercise #'browse (concat base (caar documents)))
              (error "%s: missing or incorrect answer" task))
            (let ((elapsed (- (float-time) start)) (requests (funcall (plist-get server :requests))))
              (unless (equal (mapcar #'car requests) (mapcar #'car documents))
                (error "%s: unexpected HTTP requests" task))
              (princ (format "%s ok body_B=%d returned_B=%d requests=%d calls=%d elapsed_ms=%.1f\n"
                             task (cl-loop for doc in documents sum (string-bytes (nth 2 doc)))
                             bytes (length requests) calls (* 1000 elapsed))))))
      (funcall (plist-get server :stop)))))

(defun ende-web-benchmark-run ()
  "Check six web research tasks using only local HTTP fixtures."
  (unless (and noninteractive (libxml-available-p)) (error "Requires batch Emacs with libxml"))
  (require 'ende-web-fetch-test)
  (cl-labels ((find-one (task mime source options answer &optional columns)
                (ende-web-benchmark--run
                 task (list (list "/doc" mime source))
                 (lambda (browse url)
                   (let* ((reply (apply browse :url url options))
                          (match (aref (plist-get reply :matches) 0)))
                     (and (string-search answer (plist-get match :content))
                          (equal columns (plist-get match :columns))))))))
    (find-one 'large-head "text/html"
              (concat "<head><style>" (make-string 200000 ?x) "</style></head>"
                      "<h1>Overview</h1><p>Defaults</p><h2>Connection Timeout</h2><p>Set timeout to 30 s.</p>")
              '(:action "search" :query "connection timeout") "Set timeout to 30 s.")
    (find-one 'table "text/html"
              (concat "<table><tr><th>Name</th><th>Default</th></tr>"
                      (mapconcat (lambda (i) (format "<tr><td>option_%d</td><td>%d</td></tr>" i (* 2 i)))
                                 (number-sequence 1 5000) "") "</table>")
              '(:query "option_4891" :extract "row") "option_4891 | 9782" "Name | Default")
    (find-one 'source "text/plain"
              (concat (apply #'concat (make-list 30000 "// unrelated source\n")) "int activate(void) { return 7; }\n")
              '(:query "activate" :extract "line") "int activate(void) { return 7; }")
    (find-one 'one-line-json "application/json"
              (concat "{\"padding\":\"" (make-string 900000 ?x) "\",\"region\":\"north\"}")
              '(:query "\"region\"") "\"region\":\"north\"")
    (find-one 'code "text/html" "<p>Call connect.</p><pre><code>if ready:\n    connect(30)</code></pre>"
              '(:query "connect" :extract "code") "if ready:\n    connect(30)"))
  (ende-web-benchmark--run
   'navigation '(("/docs" "text/html" "<a href='guide'>Guide</a>")
                 ("/guide" "text/html" "<a href='old'>Archive</a> <a href='api'>API</a>")
                 ("/api" "text/html" "<h1>API</h1><p>Retries: 3</p>"))
   (lambda (browse url)
     (cl-labels ((follow (links)
                   (funcall browse :ref (plist-get links :ref) :action "follow"
                            :link (plist-get (aref (plist-get links :items) 0) :link))))
       (let* ((guide (follow (funcall browse :url url :action "links")))
              (api (follow (funcall browse :ref (plist-get guide :ref) :action "links" :query "API")))
              (last (funcall browse :ref (plist-get api :ref) :query "Retries")))
         (equal "Retries: 3" (plist-get (aref (plist-get last :matches) 0) :content)))))))

(provide 'ende-web-benchmark)
;;; ende-web-benchmark.el ends here
