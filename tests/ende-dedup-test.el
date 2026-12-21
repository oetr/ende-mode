;;; ende-dedup-test.el --- Provider observation references -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-test-helpers)
(require 'ende-dedup)

(defun ende-dedup-test--round (id tool result)
  (list (list :role "assistant" :content "" :tool-calls
              (list (list :id id :name tool :arguments "{}")))
        (list :role "tool" :tool-call-id id :content
              (ende-tools--json-encode-tool-result (list :ok t :tool tool :result result)))))

(defun ende-dedup-test--result (message)
  (gethash "result" (json-parse-string (plist-get message :content))))

(ert-deftest ende-dedup-references-only-earlier-visible-literals ()
  (let* ((text (concat "λ\n\"" (make-string 1200 ?x)))
         (first (ende-dedup-test--round "c" "read_buffer" (list :buffer_id "b" :content text)))
         (guidance (list '(:role "assistant" :tool-calls ((:id "c" :name "user_guidance"))) (cadr first)))
         (command (ende-dedup-test--round "run" "run_host_command"
                                          (list :exit_code 4 :stdout text :stderr "fresh" :stdout_truncated nil)))
         (history (ende-dedup-test--round "read" "read_history" (list :text text :next_start 1203)))
         (messages (append guidance first command history))
         (original (copy-tree messages)) (projected (ende-dedup-messages messages))
         (fresh (ende-dedup-test--result (nth 5 projected)))
         (last (ende-dedup-test--result (car (last projected)))))
    (should (equal messages original))
    (should (equal (take 4 projected) (append guidance first)))
    (should (equal (gethash "exit_code" fresh) 4))
    (should (equal (gethash "stderr" fresh) "fresh"))
    (should (eq (gethash "stdout_truncated" fresh) :false))
    (should (= (gethash "next_start" last) 1203))
    (dolist (field (list (gethash "stdout" fresh) (gethash "text" last)))
      (let ((ref (gethash "same_as" field)))
        (should (equal (gethash "tool_call_id" ref) "c"))
        (should (= (gethash "occurrence" ref) 2))
        (should (equal (gethash "result_field" ref) "content"))))
    (should (eq (ende-dedup-messages command) command))))

(ert-deftest ende-dedup-split-native-batches-match-only-within-one-turn ()
  (let* ((text (make-string 1200 ?x))
         (a (ende-dedup-test--round "a" "read_file" (list :path "a" :content text)))
         (b (ende-dedup-test--round "b" "read_file" (list :path "b" :content text)))
         (split (list (car a) '(:role "assistant" :protocol-opaque t) (car b) (cadr a) (cadr b)))
         (joined (list '(:role "assistant" :tool-calls ((:id "a" :name "read_file")
                                                       (:id "b" :name "read_file"))) (cadr a) (cadr b)))
         (last-result (car (last (ende-dedup-messages joined)))))
    (should (string-search "same_as" (plist-get last-result :content)))
    (should (equal (car (last (ende-dedup-messages split))) last-result))
    (dolist (boundary (list (list (car a)) (list '("user" . "New task"))
                            (list '(:role "tool" :tool-call-id "other" :content "done"))))
      (let ((messages (append (list (car a)) boundary (list (car b) (cadr a) (cadr b)))))
        (should (eq (ende-dedup-messages messages) messages))))))

(ert-deftest ende-dedup-recipes-reconstruct-overlap-with-current-metadata ()
  (let* ((common (concat (make-string 1024 ?λ) "\n")) (old (concat "α\n" common))
         (new (concat common "tail")))
    (cl-flet ((read-page (id version line content)
                (ende-dedup-test--round id "read_file"
                                        (list :path "a.el" :source_version version :start_line line
                                              :char_offset 0 :content content :truncated t :next_position '(:start_line 4)))))
      (let* ((first (read-page "one" "v" 1 old))
             (messages (append first (read-page "two" "v" 2 new)))
             (result (ende-dedup-test--result (car (last (ende-dedup-messages messages)))))
             (parts (gethash "parts" (gethash "content" result)))
             (copy (aref parts 0)) (start (gethash "start" copy)))
        (should (equal (gethash "tool_call_id" (gethash "copy" copy)) "one"))
        (should (equal new (concat (substring old start (+ start (gethash "length" copy))) (aref parts 1))))
        (should (equal (gethash "start_line" (gethash "next_position" result)) 4))
        (should (equal (gethash "source_version" result) "v"))
        (dolist (later (list (read-page "two" "v2" 2 new)
                             (read-page "two" "v" 2 (concat "!" new))
                             (read-page "two" "v" 2 (concat common (make-string 4000 ?y)))))
          (let ((pair (append first later))) (should (eq (ende-dedup-messages pair) pair))))))))

(ert-deftest ende-dedup-ignores-noncanonical-and-unsuccessful-results ()
  (let* ((text (make-string 1200 ?x))
         (read (ende-dedup-test--round "r" "read_file" (list :path "a" :content text)))
         (body (plist-get (cadr read) :content))
         (other (list :role "assistant" :tool-calls '((:id "r" :name "read_buffer")))))
    (dolist (prefix (list (list (cons "user" body)) (cdr read) (list other (cadr read))
                          (list (car read) (list :role "tool" :tool-call-id "r" :content (substring body 0 -3)))
                          (list (car read) (list :role "tool" :tool-call-id "r" :content
                                                (replace-regexp-in-string "true" "false" body)))
                          (list (car read) '(:role "tool" :tool-call-id "r" :content ((:type :image :data "a"))))))
      (let ((messages (append prefix read))) (should (eq messages (ende-dedup-messages messages)))))))

(ert-deftest ende-dedup-complete-skills-require-the-same-path-and-version ()
  (let ((text (make-string 1800 ?s)))
    (cl-flet ((skill (id path version)
                (ende-dedup-test--round id "read_file"
                                        (list :path path :start_line 1 :char_offset 0 :source_kind "file"
                                              :source_version version :truncated nil :content text))))
      (dolist (path '(".agents/skills/a/SKILL.md" "/project/.agents/skills/a/SKILL.md"))
        (let* ((page (ende-dedup-test--round "part" "read_file" (list :path path :start_line 2 :char_offset 0
                                                                      :source_version "1" :truncated nil :content text)))
               (prefix (append (skill "a" "notes" "1") page (skill "b" path "1")
                               (skill "c" path "2") (skill "d" ".agents/skills/b/SKILL.md" "1")))
               (messages (append prefix (skill "e" path "1")))
               (projected (ende-dedup-messages messages))
               (result (ende-dedup-test--result (car (last projected)))))
          (should (equal prefix (butlast projected 2)))
          (should (equal (gethash "tool_call_id" (gethash "same_as" (gethash "content" result))) "b")))))))

(ert-deftest ende-dedup-keeps-literals-with-automatic-truncation ()
  (let* ((ende-dedup-enabled t)
         (result (list :path "a" :content (make-string 1200 ?x)))
         (messages (append (ende-dedup-test--round "one" "read_file" result)
                           (ende-dedup-test--round "two" "read_file" result))))
    (cl-flet ((encode (parameters)
                (car (ende-request--encode #'ende-responses--request-body messages
                                           (list :api 'openai-responses :model "test" :parameters parameters)
                                           nil nil))))
      (dolist (parameters '((:truncation "auto") ("truncation" "auto")))
        (let ((body (json-parse-string (encode parameters) :array-type 'list)))
          (should (equal (gethash "truncation" body) "auto"))
          (should (equal (gethash "output" (car (last (gethash "input" body))))
                         (plist-get (car (last messages)) :content)))))
      (should (string-search "same_as" (encode '(:truncation "disabled")))))))

(ert-deftest ende-dedup-worker-prepares-and-replays-the-inline-bytes ()
  :tags '(integration)
  (let* ((ende-dedup-enabled t)
         (text (make-string 2800 ?λ))
         (round (ende-dedup-test--round "one" "read_file" (list :path "a" :content text)))
         (messages (append round (ende-dedup-test--round "two" "read_buffer" (list :buffer_id "b" :content text))
                           (list (cons "user" (make-string ende-request--worker-threshold ?x)))))
         (profile '(:model "test" :api openai-responses :job-id 7 :output-tokens 256))
         (finalization '(ende-controls--set-path ("type") "response.create"))
         (expected (plist-get (car (ende-request--encode #'ende-responses--request-body messages profile
                                                         nil nil finalization)) :data))
         (session (ende-transport-session-create nil #'ert-fail))
         (deliveries 0) prepared replay files)
    (should (string-search "same_as" expected))
    (unwind-protect
        (cl-letf (((symbol-function 'ende-dedup-messages)
                   (lambda (_) (ert-fail "Large projection ran on the main thread"))))
          (ende-request-prepare session 'ende-codex #'ende-responses--request-body messages profile nil
                                (lambda (data _body _record) (cl-incf deliveries) (setq prepared data)) finalization)
          (should-not prepared)
          (ende-test--wait-for (lambda () prepared))
          (setq ende-dedup-enabled nil)
          (ende-request-reprepare session 'ende-codex (plist-get prepared :retained) profile nil
                                  (lambda (data _body _record) (cl-incf deliveries) (setq replay data)) finalization)
          (ende-test--wait-for (lambda () replay))
          (setq files (list (plist-get prepared :full-file)))
          (dolist (data (list prepared replay))
            (push (plist-get data :file) files)
            (should (equal expected (ende-artifact--read-bytes (car files))))))
      (ende-transport-session-cleanup session))
    (should (= deliveries 2))
    (dolist (file files) (should-not (file-exists-p file)))))

(provide 'ende-dedup-test)
;;; ende-dedup-test.el ends here
