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

(provide 'ende-injection-test)
;;; ende-injection-test.el ends here
