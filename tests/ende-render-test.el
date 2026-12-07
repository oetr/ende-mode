;;; ende-render-test.el --- General renderer contracts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ende-render)

(ert-deftest ende-render-recognition-and-purity ()
  (let* ((raw "{\"title\":\"Result\",\"text\":\"real\\nnewline; literal \\\\n\"}")
         (before (copy-sequence raw))
         (reply (ende-render-reply raw)))
    (should (equal (plist-get reply :body) "real\nnewline; literal \\n"))
    (should (equal-including-properties raw before))
    (dolist (content (list "prose" "{\"title\":" (concat raw " trailing")
                          "{\"title\":\"T\",\"text\":\"B\",\"extra\":false}"))
      (should-not (ende-render-reply content))))
  (let* ((text (copy-sequence "new\nline"))
         (arguments (list :path "a.el" :content text))
         (snapshot (copy-tree arguments))
         (body (plist-get (ende-render-tool-request "create_file" arguments) :body)))
    (should (get-text-property 0 'ende-render-face body))
    (should-not (text-properties-at 0 text))
    (aset body 0 ?!)
    (should (equal arguments snapshot)))
  (let ((parser (symbol-function 'ende-protocol-json-read-string)) (calls 0))
    (cl-letf (((symbol-function 'ende-protocol-json-read-string)
               (lambda (text) (cl-incf calls) (funcall parser text))))
      (let ((body (plist-get (ende-render-tool-response
                             "unknown" "{\"ok\":true,\"result\":\"{}\"}") :body)))
        (should (equal body "{}"))
        (should (= calls 1))))))

(ert-deftest ende-render-outcomes-and-fallbacks ()
  (let* ((presentation (ende-render-tool-response
                        "run_host_command"
                        "{\"ok\":true,\"result\":{\"process_ok\":false,\"exit_code\":9,\"stderr\":\"diagnostic\"}}"))
         (summary (plist-get presentation :summary)))
    (should (eq (plist-get presentation :state) 'error))
    (should (string-search "failed" summary))
    (should (string-search "diagnostic" (plist-get presentation :body))))
  (dolist (case '(((:value nil) "null") ((:value :false) "false")
                 ((:value 0) "0") ((:value "") "\"\"") ((:value []) "[]")))
    (should (string-search (cadr case) (ende-render-readable (car case)))))
  (dolist (case '(((:unexpected "kept") neutral)
                 ((:ok t :result (:unexpected "kept")) success)
                 ((:ok :false :error "kept") error)))
    (let ((presentation (ende-render-tool-response "unknown" (car case))))
      (should (eq (plist-get presentation :state) (cadr case)))
      (should (string-search "kept" (plist-get presentation :body)))))
  (cl-letf (((symbol-function 'ende-render--request)
             (lambda (&rest _) (error "formatter failed"))))
    (let ((presentation (ende-render-tool-request "unknown" "{\"message\":\"kept\"}")))
      (should (string-search "kept" (plist-get presentation :body)))
      (should (eq (plist-get presentation :state) 'neutral))))
  (should (equal (ende-render-readable "{incomplete") "{incomplete")))

(ert-deftest ende-render-distinguishes-character-fragments-from-whole-lines ()
  (let* ((result (ende-render-tool-response
                  "read_file" '(:ok t :result (:path "big.txt" :start_line 80 :end_line 80
                                               :char_offset 90000 :content "\t😀" :truncated t
                                               :partial_start t :partial_end t
                                               :next_position (:start_line 80 :char_offset 90002)))))
         (summary (plist-get result :summary)))
    (should (string-search "partial line 80" summary))
    (should (string-search "[90000,90002)" summary))
    (should (string-search "Next Position:" (plist-get result :body))))
  (let ((whole (ende-render-tool-response
                "read_buffer" '(:ok t :result (:buffer_id "b" :start_line 3 :end_line 4
                                               :content "a\nb\n" :truncated t)))))
    (should (string-search "lines 3–4" (plist-get whole :summary)))
    (should-not (string-search "partial" (plist-get whole :summary))))
  (let ((body (plist-get (ende-render-tool-response
                          "search_project" '(:ok t :result (:files [(:path "big.txt" :matches
                            [(:line 3 :char_offset 60 :match "found" :partial_line t :snippet_offset 58
                              :context_truncated t)])]))) :body)))
    (should (string-search "3:60 (partial line from offset 58)" body))
    (should (string-search "Context omitted" body))))

(ert-deftest ende-render-capture-receipt-identifies-the-frozen-streams ()
  (let* ((result (ende-render-tool-response
                  "run_host_command" '(:ok t :result (:exit_code 7 :process_ok :false
                                                      :evidence (:id "e7.1" :label "Build" :streams
                                                                    [(:name "stdout" :length 90 :clipped t)
                                                                     (:name "stderr" :length 12 :clipped :false)])))))
         (body (plist-get result :body)))
    (should (eq (plist-get result :state) 'error))
    (should (string-search "e7.1" (plist-get result :summary)))
    (should (string-search "exit 7" (plist-get result :summary)))
    (should (string-search "stdout: 90 characters (clipped)" body))
    (should (string-search "stderr: 12 characters (complete)" body)))
  (let ((buffer (ende-render-tool-response
                 "read_buffer" '(:ok t :result (:evidence (:id "e7.2" :label "Draft" :streams
                                                              [(:name "content" :length 70 :clipped :false)]))))))
    (should (eq (plist-get buffer :state) 'success))
    (should (string-search "e7.2" (plist-get buffer :summary)))
    (should (string-search "content: 70 characters (complete)" (plist-get buffer :body)))))

(ert-deftest ende-render-stored-search-locations-distinguish-display-columns ()
  (let* ((stored "{\"ok\":true,\"result\":{\"files\":[{\"path\":\"old.txt\",\"matches\":[{\"line\":1,\"char_offset\":0,\"column\":8,\"match\":\"new\"},{\"line\":2,\"column\":12,\"match\":\"old\"},{\"line\":3,\"match\":\"unknown\"}]}]}}")
         (body (plist-get (ende-render-tool-response "search_project" stored) :body)))
    (should (string-search "1:0  new" body))
    (should (string-search "2 (display column 12)  old" body))
    (should (string-search "3  unknown" body))
    (should-not (string-search ":nil" body))))

(provide 'ende-render-test)
;;; ende-render-test.el ends here
