;;; ende-injection-test.el --- Explicit file request tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-chat-test-helpers)

(defun ende-injection-test--plan ()
  "Build the file request plan for the selected conversation at point."
  (let* ((doc (ende-chat--conversation-document))
         (question (ende-chat--headline-at-point doc)))
    (ende-chat--injection-plan doc (lambda () (ende-chat--serialize doc question)))))

(ert-deftest ende-injection-selected-keywords-preserve-order ()
  (with-temp-buffer
    (org-mode)
    (insert "#+ENDE_INJECT_FILES: \"global.org\"\n"
            "* Unrelated\n#+ENDE_INJECT_FILES: malformed \"\n"
            "* Topic\nBefore\n#+ende_inject_files: \"sample input.txt\" \"notes.org\"\n\nAfter\n"
            "** Answer\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n#+ENDE_INJECT_FILES: assistant\n"
            "** Follow up\nLast question\n#+ENDE_INJECT_FILES: notes.org\nThe end\n")
    (let* ((plan (cl-letf (((symbol-function 'ende-artifact--read-bytes) #'ert-fail))
                   (ende-injection-test--plan)))
           (requests (ende-injection-requests plan)))
      (should (equal (mapcar (lambda (slot) (plist-get slot :file)) requests)
                     '("global.org" "sample input.txt" "notes.org" "notes.org")))
      (should-not (plist-get (car requests) :owner))
      (let ((slot (cadr requests)))
        (goto-char (plist-get slot :owner))
        (should (looking-at-p (regexp-quote "* Topic")))
        (goto-char (plist-get slot :position))
        (should (looking-at-p (regexp-quote "#+ende_inject_files:"))))
      (should (equal (ende-injection-render
                      plan (lambda (slot) (list :type :text :text (format "<%s>" (plist-get slot :file)))))
                     '(("user" . "<global.org>* Topic\nBefore\n<sample input.txt><notes.org>\nAfter\n")
                       ("assistant" . "** Answer\n#+ENDE_INJECT_FILES: assistant\n")
                       ("user" . "** Follow up\nLast question\n<notes.org>The end\n")))))))

(ert-deftest ende-injection-fence-preamble-and-literal-exclusions ()
  (with-temp-buffer
    (org-mode)
    (insert "#+ENDE_INJECT_FILES: preamble\n* Root\n#+ENDE_INJECT_FILES: before\n"
            "** Fence\n:PROPERTIES:\n:ENDE_CHAT_CONTEXT_FENCE: t\n:ENDE_ROLE: assistant\n:END:\nSummary\n"
            "** Hidden\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n#+ENDE_INJECT_FILES: hidden\n"
            "** User\n#+begin_example\n#+ENDE_INJECT_FILES: example\n#+end_example\n"
            "#+begin_src org\n#+ENDE_INJECT_FILES: src\n#+end_src\n"
            "#+begin_quote\n#+ENDE_INJECT_FILES: quote\n#+end_quote\n"
            "#+begin_ende\n#+ENDE_INJECT_FILES: config\n#+end_ende\n"
            "#+RESULTS:\n#+ENDE_INJECT_FILES: result\n"
            "#+ENDE_INJECT_FILES: \"literal*.txt\" \"$(echo nothing)\"\n"
            "#+begin_example\n*** Unfinished literal\n#+ENDE_INJECT_FILES: unfinished\n")
    (ende-test--chat-goto "** User")
    (let* ((plan (ende-injection-test--plan))
           (files (mapcar (lambda (slot) (plist-get slot :file)) (ende-injection-requests plan)))
           (messages (ende-injection-render plan (lambda (slot) (list :type :text :text (plist-get slot :file))))))
      (should (equal files '("preamble" "literal*.txt" "$(echo nothing)")))
      (should (equal (car messages) '("assistant" . "** Fence\nSummary\n")))
      (should (string-prefix-p "preamble** User\n" (ende-content-body (cadr messages))))
      (should (string-match-p (regexp-quote "#+ENDE_INJECT_FILES: quote\n") (ende-content-body (cadr messages)))))))

(ert-deftest ende-injection-decisions-follow-live-asking-ancestry ()
  (with-temp-buffer
    (org-mode)
    (insert "* Root\n** Same\n#+ENDE_INJECT_FILES: /note\n*** Child\n** Same\nAsk here\n")
    (let* ((doc (ende-chat--build-document))
           (headings (ende-chat--document-headlines doc))
           (scopes (mapcar (lambda (h) (ende-injection-scope (org-element-begin h))) headings))
           (root (nth 0 scopes)) (first (nth 1 scopes)) (child (nth 2 scopes)) (second (nth 3 scopes))
           (plan (ende-injection-test--plan)) (requests (ende-injection-requests plan))
           (original (buffer-string)))
      (should (equal '("/note") (mapcar (lambda (r) (plist-get r :file)) requests)))
      (ende-injection-set (current-buffer) "/note" "/note" 'skip)
      (ende-injection-set root "/note" "/note" 'include)
      (ende-injection-set first "/note" "/note" 'ask)
      (should (eq (ende-injection-choice child "/note" "/note") 'ask))
      (should (eq (ende-injection-row-choice (car (ende-injection-rows second requests))) 'include))
      (ende-injection-set second "/note" "/note" 'skip)
      (should (eq (ende-injection-choice first "/note" "/note") 'ask))
      (should (eq (ende-injection-choice root "/note" "/note") 'include))
      (should (eq (ende-injection-choice (current-buffer) "/note" "/note") 'skip))
      (should (eq (ende-injection-choice root "/note" "/redirected") 'ask))
      (should (equal (buffer-string) original))
      (goto-char (point-min))
      (insert "A preamble\n")
      (should (eq (ende-injection-choice second "/note" "/note") 'skip))
      (goto-char (overlay-start first))
      (beginning-of-line)
      (delete-region (point) (line-beginning-position 2))
      (insert "** Same\n")
      (should-error (ende-injection-source first) :type 'user-error)
      (should (eq (ende-injection-choice child "/note" "/note") 'include)))))

(ert-deftest ende-injection-buffer-permissions-never-persist ()
  (ende-test--with-project (dir)
    (let ((file (expand-file-name "chat.org" dir)))
      (with-temp-file file (insert "* Same\n"))
      (let ((first (find-file-noselect file)))
        (with-current-buffer first
          (ende-injection-set (ende-injection-scope 1) "note" "/note" 'include)
          (should-not (buffer-modified-p)))
        (with-temp-buffer
          (org-mode) (setq buffer-file-name file) (insert "* Same\n")
          (should (eq (ende-injection-choice (ende-injection-scope 1) "note" "/note") 'ask)))
        (kill-buffer first))
      (with-current-buffer (find-file-noselect file)
        (should (eq (ende-injection-choice (ende-injection-scope 1) "note" "/note") 'ask))))))

(ert-deftest ende-injection-deduplicate-after-permission ()
  (ende-test--with-project (dir)
    (let ((file (expand-file-name "a" dir)))
      (with-temp-file file (insert "#+ENDE_INJECT_FILES: never\n[[file:secret]]"))
      (with-temp-buffer
        (org-mode) (setq buffer-file-name (expand-file-name "chat.org" dir))
        (insert "#+ENDE_INJECT_FILES: a\n* Task\nBefore\n#+ENDE_INJECT_FILES: " file
                "\nAfter\n#+ENDE_INJECT_FILES: ./a\nEnd\n")
        (let* ((scope (ende-injection-scope (org-element-begin (org-element-lineage
                                                               (org-element-at-point) '(headline) t))))
               (plan (ende-injection-test--plan)))
          (ende-injection-set scope "a" file 'skip)
          (ende-injection-set scope file file 'include)
          (ende-injection-set scope "./a" file 'include)
          (should (equal (ende-injection-materialize plan (ende-injection-rows scope (ende-injection-requests plan)) nil)
                         '(("user" . "* Task\nBefore\n\nAttached file contents:\n#+ENDE_INJECT_FILES: never\n[[file:secret]]\nAfter\nEnd\n")))))))))

(defun ende-injection-test--key (key)
  "Invoke the manager's actual binding for KEY."
  (call-interactively (key-binding (kbd key))))

(defun ende-injection-test--cells ()
  "Return the three checkbox values on the current row."
  (let ((begin (line-beginning-position)))
    (mapcar (lambda (offset) (buffer-substring-no-properties (+ begin offset) (+ begin offset 3))) '(0 14 25))))

(ert-deftest ende-injection-manager-stages-effective-choices-for-fixed-scope ()
  (save-window-excursion
    (with-temp-buffer
      (org-mode)
      (insert "#+ENDE_INJECT_FILES: /preamble\n* Root\n#+ENDE_INJECT_FILES: /root\n"
              "** Other\n#+ENDE_INJECT_FILES: /other\n** Question\nAsk\n#+ENDE_INJECT_FILES: /root\n")
      (let ((origin (current-buffer)) scope)
        (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail)
                  ((symbol-function 'ende-llm-default) #'ert-fail))
          (goto-char (point-min))
          (with-current-buffer (ende-manage-file-injections-at-point)
            (should buffer-read-only)
            (should (equal (mapcar #'ende-injection-row-file ende-injection--rows) '("/preamble")))
            (ende-injection-test--key "i")
            (ende-injection-test--key "RET"))
          (with-current-buffer origin (ende-test--chat-goto "** Question") (setq scope (ende-injection-scope (point))))
          (with-current-buffer (with-current-buffer origin (ende-manage-file-injections-at-point))
            (should (equal (mapcar #'ende-injection-row-file ende-injection--rows) '("/preamble" "/root" "/other")))
            (should (equal (ende-injection-test--cells) '("[X]" "[ ]" "[ ]")))
            (with-current-buffer origin (ende-test--chat-goto "** Other"))
            (ende-injection-test--key "a")
            (ende-injection-test--key "a")
            (should (equal (ende-injection-test--cells) '("[ ]" "[ ]" "[X]")))
            (ende-injection-test--key "n")
            (ende-injection-test--key "s")
            (ende-injection-test--key "n")
            (ende-injection-test--key "p")
            (should (equal (ende-injection-row-file (ende-injection--row)) "/root"))
            (should (equal (ende-injection-test--cells) '("[ ]" "[X]" "[ ]")))
            (ende-injection-test--key "RET"))
          (should (eq (ende-injection-choice scope "/preamble" "/preamble") 'ask))
          (should (eq (ende-injection-choice origin "/preamble" "/preamble") 'include))
          (should (eq (ende-injection-choice scope "/root" "/root") 'skip))
          (with-current-buffer origin
            (should (eq (ende-injection-choice (ende-injection-scope (point)) "/root" "/root") 'ask))
            (ende-test--chat-goto "** Question"))
          (dolist (key '("q" "C-g"))
            (with-current-buffer (with-current-buffer origin (ende-manage-file-injections-at-point))
              (ende-injection-test--key "i")
              (ende-injection-test--key key))
            (should (eq (ende-injection-choice scope "/preamble" "/preamble") 'ask))))))))

(provide 'ende-injection-test)
;;; ende-injection-test.el ends here
