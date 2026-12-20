;;; ende-dedup-view-test.el --- Check offline dedup representations -*- lexical-binding: t; -*-

(require 'ert)
(require 'ende-dedup-view)

(defun ende-dedup-view-test--send (view body ordinal)
  (let* ((text (decode-coding-string (json-serialize body) 'utf-8-unix))
         (input (ende-dedup-view-input "tool" text nil)))
    (when input (ende-dedup-view-project view input text ordinal))))

(ert-deftest ende-dedup-view-only-host-skills-and-successful-eligible-tools ()
  (let* ((text (concat "[Ende project skills for this request only]\n" (make-string 700 ?x)))
         (input (ende-dedup-view-input "user" text
                                      (secure-hash 'sha256 (ende-recorder--snapshot (ende-content-skills text)))))
         (view (ende-dedup-view-create 'skills)))
    (should-not (ende-dedup-view-input "user" text "ordinary-user-snapshot"))
    (should-not (ende-dedup-view-input "tool" text nil))
    (should-not (ende-dedup-view-project (ende-dedup-view-create 'exact) input text 0))
    (should (equal (ende-dedup-view-project view input text 0) (cons (concat "[M1] " text) 0)))
    (should (= (cdr (ende-dedup-view-project view input text 5)) 1))
    (dolist (body (list (list :ok t :tool "read_evidence" :result (list :content text))
                        (list :ok :false :tool "read_file" :result (list :content text))))
      (should-not (ende-dedup-view-test--send view body 1)))))

(ert-deftest ende-dedup-view-skills-only-reuses-complete-same-path-reads ()
  (let ((view (ende-dedup-view-create 'skills)) (text (make-string 1600 ?s)))
    (cl-flet ((send (n path more)
                (ende-dedup-view-test--send
                 view (list :ok t :tool "read_file" :result
                            (list :path path :start_line 1 :char_offset 0 :truncated more :content text)) n)))
      (should-not (send 0 ".agents/skills/a/SKILL.md" t))
      (should-not (send 1 "notes/SKILL.md" :false))
      (should (zerop (cdr (send 2 ".agents/skills/a/SKILL.md" :false))))
      (should (zerop (cdr (send 3 ".agents/skills/b/SKILL.md" :false))))
      (should (string-search "M3.content" (car (send 4 ".agents/skills/a/SKILL.md" :false)))))))

(ert-deftest ende-dedup-view-preserves-fresh-metadata-and-direct-literal-targets ()
  (let* ((view (ende-dedup-view-create 'general))
         (text (concat "\\\"\n" (make-string 1000 ?λ)))
         (read (list :ok t :tool "read_buffer" :result (list :buffer_id "a" :content text)))
         (body (list :ok t :tool "run_host_command" :result
                     (list :stdout (concat text "!") :stderr "fresh" :exit_code 4 :stdout_truncated :false))))
    (should (zerop (cdr (ende-dedup-view-test--send view read 1))))
    (let* ((message (car (ende-dedup-view-test--send view body 4)))
           (result (gethash "result" (json-parse-string (substring message 5))))
           (parts (gethash "parts" (gethash "stdout" result))))
      (should (equal (gethash "copy" (aref parts 0)) "M2.content"))
      (should (= (gethash "length" (aref parts 0)) 1003))
      (should (equal (aref parts 1) "!"))
      (should (equal (gethash "stderr" result) "fresh"))
      (should (= (gethash "exit_code" result) 4))
      (should (eq (gethash "stdout_truncated" result) :false)))
    (should (string-search "M2.content" (car (ende-dedup-view-test--send view body 5))))
    (should-error (ende-dedup-view--check view text '((:copy "M5.stdout" :start 0 :length 1003))))))

(ert-deftest ende-dedup-view-charges-envelope-before-accepting-a-match ()
  (let* ((view (ende-dedup-view-create 'exact)) (text (make-string 600 ?x))
         (body (list :ok t :tool "web_fetch" :result (list :content text :title (make-string 900 ?y)))))
    (ende-dedup-view-test--send view body 0)
    (let ((projected (ende-dedup-view-test--send view body 1)))
      (should (zerop (cdr projected)))
      (should (string-search text (car projected))))))

(provide 'ende-dedup-view-test)
;;; ende-dedup-view-test.el ends here
