;;; ende-eval-judge-test.el --- Offline repository Q&A grading checks -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

(require 'ert-x)
(add-to-list 'load-path (expand-file-name "../benchmark" (file-name-directory (or load-file-name buffer-file-name))))
(require 'ende-eval-judge)
(require 'ende-eval-pilot)

(defconst ende-eval-judge-test--path "lisp/relay.el")
(defconst ende-eval-judge-test--other "tests/relay-test.el")
(defconst ende-eval-judge-test--answer "Silence stops the relay; otherwise it runs to completion (`lisp/relay.el:2–3`).")
(defconst ende-eval-judge-test--task
  '((id . "relay") (family . "controls") (prompt . "Does silence stop the relay? lisp/relay.el:2-3")
    (facts . [((id . "conditional-stop") (claim . "Stop if quiet, otherwise finish.")
               (proofs . [[((path . "lisp/relay.el") (start . 2) (end . 2) (start_char . 2) (end_char . 24))
                           ((path . "lisp/relay.el") (start . 3) (end . 3))]
                          [((path . "tests/relay-test.el") (start . 1) (end . 1))]]))])))

(defun ende-eval-judge-test--write (root path text)
  (let ((file (expand-file-name path root)) (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t)
    (write-region text nil file nil 'silent)))

(defmacro ende-eval-judge-test--fixture (&rest body)
  (declare (indent 0) (debug t))
  `(ert-with-temp-directory root
     (ende-eval-judge-test--write root ende-eval-judge-test--path "status\nλ stop if quiet; else go\nfinish\na witness\n")
     (ende-eval-judge-test--write root ende-eval-judge-test--other "expect stop if quiet and finish otherwise")
     ,@body))

(defun ende-eval-judge-test--tool (id name reply &optional args)
  `((type . "tool") (id . ,id) (name . ,name) (args . ,args) (reply . ,reply)))

(defun ende-eval-judge-test--request (at &rest tools)
  (copy-tree
   `((type . "request") (attempted . t) (started . ,(- at 0.25)) (sent_at . ,at) (delivery_known . t)
     (usage . ((input . :null) (output . :null)))
     (delivered . ,(vconcat (cl-loop for tool in tools collect
                                     `((id . ,(alist-get 'id tool))
                                       (sha256 . ,(secure-hash 'sha256 (encode-coding-string (alist-get 'reply tool) 'utf-8-unix)))))))) t))

(defun ende-eval-judge-test--trace (answer &rest events)
  (copy-tree `((status . "answered") (started . 1) (finished . 20) (answer . ,answer)
               (events . ,(vconcat (cons (ende-eval-judge-test--request 2) events)))) t))

(defun ende-eval-judge-test--citation (from to &optional path)
  `((path . ,(or path ende-eval-judge-test--path)) (start . ,from) (end . ,to)))

(defun ende-eval-judge-test--review (&rest citations)
  (copy-tree `((contradiction . :false)
               (facts . [((id . "conditional-stop") (correct . t) (entailed . t) (citations . ,(vconcat citations)))])) t))

(defun ende-eval-judge-test--read (id line offset content)
  (ende-eval-judge-test--tool
   id "read_file"
   (json-serialize `((ok . t) (tool . "read_file")
                     (result . ((path . ,ende-eval-judge-test--path) (source_kind . "file") (start_line . ,line)
                                (char_offset . ,offset) (end_line . ,line) (partial_end . t) (truncated . t) (content . ,content)))))
   `((path . ,ende-eval-judge-test--path) (start_line . ,line) (char_offset . ,offset))))

(defun ende-eval-judge-test--search (hit before after)
  (ende-eval-judge-test--tool
   "search" "search_project"
   (json-serialize `((ok . t) (tool . "search_project")
                     (result . ((files . [((path . ,ende-eval-judge-test--path) (source_kind . "file") (matches . [,hit]))])))))
   `((selector . ((query . "i"))) (context_before . ,before) (context_after . ,after))))

(defun ende-eval-judge-test--grade (root trace &optional review)
  (ende-eval-judge-trial ende-eval-judge-test--task trace root review))

(defun ende-eval-judge-test--fact (grade) (aref (alist-get 'facts grade) 0))

(ert-deftest ende-eval-judge-blinded-semantics-not-keywords ()
  (ende-eval-judge-test--fixture
    (let* ((tool (ende-eval-judge-test--tool "r" "line_read" "lisp/relay.el:2:λ stop if quiet; else go\nlisp/relay.el:3:finish\n"))
           (trace (ende-eval-judge-test--trace ende-eval-judge-test--answer tool (ende-eval-judge-test--request 7 tool)))
           (review (ende-eval-judge-test--review (ende-eval-judge-test--citation 2 3)))
           (pending (ende-eval-judge-test--grade root trace)))
      (should (equal (alist-get 'status pending) "pending-review"))
      (should (= (alist-get 'first_evidence_at pending) 7))
      (should (= (alist-get 'sufficient_at pending) 7))
      (setf (alist-get 'started trace) :null)
      (let ((graded (ende-eval-judge-test--grade root trace review)))
        (should (equal (alist-get 'status graded) "grounded-pass"))
        (should (= (alist-get 'first_evidence_at graded) 7)))
      (let ((template (ende-eval-judge-review-template ende-eval-judge-test--task)))
        (setf (alist-get 'contradiction template) :false)
        (should (eq (alist-get 'contradiction (ende-eval-judge-review-template ende-eval-judge-test--task)) :null)))
      (let ((blank (ende-eval-judge-test--grade root trace (ende-eval-judge-review-template ende-eval-judge-test--task))))
        (should (equal (alist-get 'status blank) "pending-review"))
        (should (equal (alist-get 'diagnosis blank) "invalid-review"))
        (should (= (alist-get 'sufficient_at blank) 7)))
      ;; Same citations, all the right keywords, opposite meaning.
      (setf (alist-get 'answer trace) "It does NOT stop if quiet; it never goes on to finish. lisp/relay.el:2-3"
            (alist-get 'contradiction review) t)
      (should (equal (alist-get 'diagnosis (ende-eval-judge-test--grade root trace review)) "contradiction"))
      (setf (alist-get 'contradiction review) :false)
      (dolist (field '(correct entailed))
        (setf (alist-get field (aref (alist-get 'facts review) 0)) :false)
        (should (equal (alist-get 'status (ende-eval-judge-test--grade root trace review)) "grounded-fail"))
        (setf (alist-get field (aref (alist-get 'facts review) 0)) t)))))

(ert-deftest ende-eval-judge-citations-must-be-in-answer-bounded-delivered-and-sufficient ()
  (ende-eval-judge-test--fixture
    (let* ((tool (ende-eval-judge-test--tool "r" "rg" "lisp/relay.el:2:λ stop if quiet; else go\nlisp/relay.el:3:finish\n"))
           (review (ende-eval-judge-test--review (ende-eval-judge-test--citation 2 3)))
           (trace (ende-eval-judge-test--trace "" tool (ende-eval-judge-test--request 9 tool))))
      (dolist (answer '("Right behavior, no citations." "other/lisp/relay.el:2-3" "lisp/relay.el:2-30" "lisp/relay.el:2-3-5"))
        (setf (alist-get 'answer trace) answer)
        (should (equal (alist-get 'diagnosis (ende-eval-judge-test--grade root trace review)) "citation-not-in-answer")))
      (dolist (case '(("Tests prove it: tests/relay-test.el:1." "tests/relay-test.el" 1 1 "citation-without-evidence")
                      ("See lisp/relay.el:2." "lisp/relay.el" 2 2 "insufficient-cited-evidence")
                      ("See lisp/relay.el:2-20." "lisp/relay.el" 2 20 "invalid-citation")))
        (pcase-let ((`(,answer ,path ,lo ,hi ,reason) case))
          (setf (alist-get 'answer trace) answer)
          (let ((result (ende-eval-judge-test--grade root trace (ende-eval-judge-test--review (ende-eval-judge-test--citation lo hi path)))))
            (should (equal (alist-get 'status result) "grounded-fail"))
            (should (equal (alist-get 'diagnosis result) reason))
            (should (= (alist-get 'sufficient_at result) 9)))))
      (setf (alist-get 'answer trace) "On this condition [lisp/relay.el:2], it finishes (lisp/relay.el:3).")
      (should (equal (alist-get 'status (ende-eval-judge-test--grade
                                         root trace (ende-eval-judge-test--review (ende-eval-judge-test--citation 2 2)
                                                                                  (ende-eval-judge-test--citation 3 3))))
                     "grounded-pass")))))

(ert-deftest ende-eval-judge-unions-verified-character-offsets-at-send-not-tool-time ()
  (ende-eval-judge-test--fixture
    (let* ((prefix (ende-eval-judge-test--read "a" 2 0 "λ stop if quie"))
           (finish (ende-eval-judge-test--read "b" 3 0 "finish\n"))
           (suffix (ende-eval-judge-test--read "c" 2 14 "t; else go"))
           (sent (ende-eval-judge-test--request 5 finish prefix))
           (trace (ende-eval-judge-test--trace ende-eval-judge-test--answer finish prefix sent suffix))
           (review (ende-eval-judge-test--review (ende-eval-judge-test--citation 2 3)))
           (partial (ende-eval-judge-test--grade root trace review)))
      (should (equal (alist-get 'status partial) "grounded-fail"))
      (should (equal (alist-get 'coverage (ende-eval-judge-test--fact partial)) "partial"))
      (should (= (alist-get 'first_evidence_at partial) 5))
      (should (eq (alist-get 'sufficient_at partial) :null))
      (dolist (bad (list (ende-eval-judge-test--read "d" 2 15 "t; else go") ; UTF-8 byte offset, not a character position
                         (ende-eval-judge-test--read "d" 2 15 "; else go") ; exact, but leaves one missing character
                         (ende-eval-judge-test--read "d" 2 14 "t; ELSE go")))
        (let ((broken (ende-eval-judge-test--trace ende-eval-judge-test--answer finish prefix sent bad
                                                   (ende-eval-judge-test--request 11 bad))))
          (should (eq (alist-get 'sufficient_at (ende-eval-judge-test--grade root broken review)) :null))))
      ;; Retransmitting the same id in a later request is ordinary conversation history.
      (setf (alist-get 'events trace) (vconcat (alist-get 'events trace) (vector (ende-eval-judge-test--request 11 prefix suffix finish))))
      (let ((result (ende-eval-judge-test--grade root trace review)))
        (should (equal (alist-get 'status result) "grounded-pass"))
        (should (= (alist-get 'first_evidence_at result) 5))
        (should (= (alist-get 'sufficient_at (ende-eval-judge-test--fact result)) 11))))))

(ert-deftest ende-eval-judge-alternatives-and-all-facts-have-distinct-times ()
  (ende-eval-judge-test--fixture
    (let* ((a (ende-eval-judge-test--tool "test" "bash" "tests/relay-test.el:1:expect stop if quiet and finish otherwise\n"))
           (b (ende-eval-judge-test--read "source" 4 0 "a witness"))
           (task (copy-tree ende-eval-judge-test--task t))
           (review (ende-eval-judge-test--review (ende-eval-judge-test--citation 1 1 ende-eval-judge-test--other)))
           (trace (ende-eval-judge-test--trace "Affirmed by tests/relay-test.el:1 and lisp/relay.el:4."
                                               a (ende-eval-judge-test--request 5 a) b (ende-eval-judge-test--request 14 b))))
      (setf (alist-get 'facts task)
            (vconcat (alist-get 'facts task) [((id . "witness") (claim . "A witness exists.")
                                              (proofs . [[((path . "lisp/relay.el") (start . 4) (end . 4))]]))])
            (alist-get 'facts review)
            (vconcat (alist-get 'facts review) [((id . "witness") (correct . t) (entailed . t)
                                                (citations . [((path . "lisp/relay.el") (start . 4) (end . 4))]))]))
      (let ((grade (ende-eval-judge-trial task trace root review)))
        (should (equal (alist-get 'status grade) "grounded-pass"))
        (should (= (alist-get 'sufficient_at (ende-eval-judge-test--fact grade)) 5))
        (should (= (alist-get 'sufficient_at (aref (alist-get 'facts grade) 1)) 14))
        (should (= (alist-get 'first_evidence_at grade) 5))
        (should (= (alist-get 'sufficient_at grade) 14)))
      (aset (alist-get 'facts review) 1 (aref (alist-get 'facts review) 0))
      (should (equal (alist-get 'diagnosis (ende-eval-judge-trial task trace root review)) "invalid-review")))))

(ert-deftest ende-eval-judge-native-search-checks-context-and-snippet-position ()
  (ende-eval-judge-test--fixture
    (let* ((hit '((line . 3) (char_offset . 1) (match . "finish")))
           (context "λ stop if quiet; else go\nfinish\na witness"))
      (dolist (case (list (list (append hit `((context . ,context))) 8)
                          (list (append hit `((context_truncated . t))) :null)
                          (list (append hit `((context . ,context) (context_truncated . t))) :null)
                          (list (append hit '((context . "λ stop if quiet; else go\nfinish\nDIFFERENT"))) :null)))
        (let* ((search (ende-eval-judge-test--search (car case) 1 1))
               (grade (ende-eval-judge-test--grade root (ende-eval-judge-test--trace ende-eval-judge-test--answer search
                                                                                    (ende-eval-judge-test--request 8 search)))))
          (should (equal (alist-get 'sufficient_at grade) (cadr case)))
          (should (= (alist-get 'first_evidence_at grade) 8))))
      (let ((b (ende-eval-judge-test--read "finish" 3 0 "finish")))
        (dolist (case '((2 "stop if quiet; else go" 8) (10 "stop if quiet; else go" :null) (2 "stop if quiet" :null)))
          (let* ((s (ende-eval-judge-test--search `((line . 2) (char_offset . 10) (partial_line . t)
                                                     (snippet_offset . ,(car case)) (match . ,(cadr case))) 0 :null))
                 (grade (ende-eval-judge-test--grade root (ende-eval-judge-test--trace ende-eval-judge-test--answer b s
                                                                                      (ende-eval-judge-test--request 8 b s)))))
            (should (equal (alist-get 'sufficient_at grade) (nth 2 case)))))))))

(ert-deftest ende-eval-judge-never-infers-delivery-from-arguments-prompt-or-tool-completion ()
  (ende-eval-judge-test--fixture
    (let* ((text "tests/relay-test.el:1:expect stop if quiet and finish otherwise\n")
           (tool (ende-eval-judge-test--tool "r" "bash" text)) (bad (ende-eval-judge-test--tool "x" "bash" "" `((command . ,text))))
           (unknown (ende-eval-judge-test--request 11)))
      (setf (alist-get 'delivery_known unknown) :false (alist-get 'sent_at unknown) :null)
      (dolist (trace (list (ende-eval-judge-test--trace text) (ende-eval-judge-test--trace text tool unknown)
                           (ende-eval-judge-test--trace text bad (ende-eval-judge-test--request 7 bad))))
        (let ((result (ende-eval-judge-test--grade root trace)))
          (should (equal (alist-get 'status result) "pending-review"))
          (should (eq (alist-get 'first_evidence_at result) :null))
          (should (eq (alist-get 'sufficient_at result) :null)))))))

(ert-deftest ende-eval-judge-rejects-corrupt-deliveries-and-impossible-timelines ()
  (ende-eval-judge-test--fixture
    (let* ((tool (ende-eval-judge-test--tool "r" "bash" "tests/relay-test.el:1:expect stop if quiet and finish otherwise\n"))
           (good (ende-eval-judge-test--request 6 tool)) (answer ende-eval-judge-test--answer))
      (dolist (case (list (list (list good tool) "delivery-mismatch") (list (list tool good tool) "duplicate-tool-id")
                          (list (list tool (ende-eval-judge-test--request 6 tool tool)) "duplicate-delivery-id")
                          (list (list tool good (ende-eval-judge-test--request 4 tool)) "invalid-timeline")
                          (list (list tool (ende-eval-judge-test--request 25 tool)) "invalid-timeline")
                          (list (list tool `((attempted . :false) ,@(assq-delete-all 'attempted (copy-tree good t)))) "invalid-delivery")
                          (list (list tool `((sent_at . 4) ,@(assq-delete-all 'sent_at (copy-tree good t)))) "invalid-timeline")
                          (list (list tool good (ende-eval-judge-test--request 8 (ende-eval-judge-test--tool "r" "bash" "different")))
                                "delivery-mismatch")))
        (let ((result (ende-eval-judge-test--grade root (apply #'ende-eval-judge-test--trace answer (car case)))))
          (should (equal (alist-get 'status result) "incomplete"))
          (should (equal (alist-get 'diagnosis result) (cadr case)))
          (should (equal (alist-get 'coverage (ende-eval-judge-test--fact result)) "unknown"))
          (should (eq (alist-get 'first_evidence_at result) :null)))))))

(ert-deftest ende-eval-judge-requires-exact-terminated-and-escaped-records ()
  (ert-with-temp-directory root
    (let* ((path "lisp/a%25:\n.el") (encoded "lisp/a%2525%3A%0A.el") (text "λ: the condition")
           (row (format "%s:1:%s\n" encoded text))
           (task `((facts . [((id . "x") (proofs . [[((path . ,path) (start . 1) (end . 1))]]))]))))
      (ende-eval-judge-test--write root path text)
      (dolist (name '("bash" "rg" "line_read"))
        (dolist (reply (list row (string-trim-right row "\n") (replace-regexp-in-string "3A" "3a" row t t)
                             (format "%s:1:%s\n" path text) (format "../%s:1:%s\n" encoded text)
                             (format "%s:1:λ: the\n" encoded) (concat "1: " text "\n") (concat text "\n")))
          (let* ((tool (ende-eval-judge-test--tool "r" name reply `((command . ,row))))
                 (trace (ende-eval-judge-test--trace "An answer." tool (ende-eval-judge-test--request 8 tool)))
                 (grade (ende-eval-judge-trial task trace root)))
            (should (equal (alist-get 'status grade) "pending-review"))
            (should (equal (alist-get 'sufficient_at grade) (if (equal reply row) 8 :null)))
            (when (and (equal name "bash") (equal reply (concat text "\n")))
              (should (equal (alist-get 'coverage (ende-eval-judge-test--fact grade)) "unknown")))))))))

(ert-deftest ende-eval-judge-never-opens-traversals-or-symlink-paths ()
  (ert-with-temp-directory tmp
    (let ((root (expand-file-name "src" tmp)) (outside (expand-file-name "out/answer.el" tmp)))
      (make-directory root)
      (ende-eval-judge-test--write tmp "out/answer.el" "secret text")
      (make-symbolic-link outside (expand-file-name "leaf.el" root))
      (make-symbolic-link (expand-file-name "out" tmp) (expand-file-name "dir" root))
      (cl-letf (((symbol-function 'ende-browse-insert-file) (lambda (&rest _) (ert-fail "Opened outside export"))))
        (dolist (path (list "leaf.el" "dir/answer.el" "../out/answer.el" outside "/ssh:elsewhere:/answer.el"))
          (let* ((task `((facts . [((id . "x") (proofs . [[((path . ,path) (start . 1) (end . 1))]]))])))
                 (grade (ende-eval-judge-trial task (ende-eval-judge-test--trace "An answer.") root)))
            (should (equal (alist-get 'diagnosis grade) "invalid-source"))
            (should (equal (alist-get 'status grade) "incomplete"))))))))

(ert-deftest ende-eval-judge-keeps-incomplete-and-excluded-apart-from-semantic-failures ()
  (ende-eval-judge-test--fixture
    (let* ((tool (ende-eval-judge-test--tool "r" "rg" "tests/relay-test.el:1:expect stop if quiet and finish otherwise\n"))
           (trace (ende-eval-judge-test--trace :null tool (ende-eval-judge-test--request 6 tool))))
      (setf (alist-get 'status trace) "incomplete")
      (let ((grade (ende-eval-judge-test--grade root trace)))
        (should (equal (alist-get 'status grade) "incomplete"))
        (should (= (alist-get 'sufficient_at grade) 6)))
      (setf (alist-get 'status trace) "excluded-profile" (alist-get 'started trace) :null (alist-get 'events trace) [])
      (let ((grade (ende-eval-judge-test--grade root trace)))
        (should (equal (alist-get 'status grade) "excluded-profile"))
        (should (eq (alist-get 'first_evidence_at grade) :null)))
      (should (equal (alist-get 'diagnosis (ende-eval-judge-test--grade root nil)) "missing-trace"))
      (dolist (trace (list '((status . "grounded-pass")) '((status . "answered"))
                           '((status . "answered") (started . 2) (finished . 3) (answer . "yes") (events . []))))
        (should (equal (alist-get 'status (ende-eval-judge-test--grade root trace)) "incomplete"))))))

(ert-deftest ende-eval-judge-pilot-is-pinned-and-paraphrase-shares-the-same-key ()
  (let* ((tasks (ende-eval-pilot-for-revision "c589b16a679008fb4418d0d39e70032c3dfa8840")) (one (aref tasks 0)) (two (aref tasks 1)))
    (should-error (ende-eval-pilot-for-revision "HEAD"))
    (should (= (length tasks) 5))
    (should (equal (alist-get 'facts one) (alist-get 'facts two)))
    (should (equal (alist-get 'family one) (alist-get 'family two)))
    (should-not (equal (alist-get 'prompt one) (alist-get 'prompt two)))
    (should (equal (json-parse-string (json-serialize tasks) :object-type 'alist) tasks))))

(provide 'ende-eval-judge-test)
;;; ende-eval-judge-test.el ends here
