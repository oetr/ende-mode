;;; ende-injection-test.el --- Explicit file request tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: lisp, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Test explicit file requests from Org discovery through provider dispatch.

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
            "#+BEGIN: generated\n#+ENDE_INJECT_FILES: dynamic\n*** Looks authored\n"
            "#+ENDE_INJECT_FILES: still-generated\n#+END:\n"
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

(ert-deftest ende-injection-block-state-precedes-selected-root ()
  (with-temp-buffer
    (org-mode)
    (insert "#+ENDE_INJECT_FILES: global\n#+begin_example\n* Looks like a chat\n"
            "#+ENDE_INJECT_FILES: in-example\n#+end_example\n#+ENDE_INJECT_FILES: authored\n")
    (should (equal (mapcar (lambda (slot) (plist-get slot :file))
                           (ende-injection-requests (ende-injection-test--plan)))
                   '("global" "authored")))))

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
      (goto-char (overlay-start first))
      (org-edit-headline "Renamed")
      (should (eq (ende-injection-choice child "/note" "/note") 'ask))
      (goto-char (point-min))
      (insert "A preamble\n")
      (should (eq (ende-injection-choice second "/note" "/note") 'skip))
      (goto-char (overlay-start first))
      (beginning-of-line)
      (delete-region (point) (line-beginning-position 2))
      (insert "** Same\n")
      (should-error (ende-injection-source first) :type 'user-error)
      (should (eq (ende-injection-choice child "/note" "/note") 'include))
      (forward-line -1)
      (should (eq (ende-injection-choice (ende-injection-scope (point)) "/note" "/note") 'include)))))

(ert-deftest ende-injection-buffer-permissions-never-persist ()
  (ende-test--with-project (dir)
    (let ((file (expand-file-name "chat.org" dir)))
      (with-temp-file file (insert "* Same\n"))
      (let ((first (find-file-noselect file)))
        (with-current-buffer first
          (ende-injection-set first "document" "/doc" 'include)
          (ende-injection-set (ende-injection-scope 1) "note" "/note" 'include)
          (let ((clone (clone-indirect-buffer nil nil)))
            (unwind-protect
                (with-current-buffer clone
                  (should (eq (ende-injection-choice clone "document" "/doc") 'ask))
                  (let ((scope (ende-injection-scope 1)))
                    (should (eq (ende-injection-choice scope "note" "/note") 'ask))
                    (ende-injection-set scope "note" "/note" 'skip)))
              (kill-buffer clone)))
          (should (eq (ende-injection-choice (ende-injection-scope 1) "note" "/note") 'include))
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
      (setq buffer-file-name (expand-file-name "Roadmap.org"))
      (insert "#+ENDE_INJECT_FILES: /preamble\n* Root\n#+ENDE_INJECT_FILES: /root\n"
              "** Other\n#+ENDE_INJECT_FILES: /other\n** Question\nAsk\n#+ENDE_INJECT_FILES: /root\n")
      (let ((origin (current-buffer)) scope)
        (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail)
                  ((symbol-function 'ende-llm-default) #'ert-fail))
          (goto-char (point-min))
          (with-current-buffer (ende-manage-file-injections-at-point)
            (should buffer-read-only)
            (should (string-search "Roadmap.org (document)" (buffer-string)))
            (should (equal (mapcar #'ende-injection-row-file ende-injection--rows) '("/preamble")))
            (ende-injection-test--key "i")
            (ende-injection-test--key "RET"))
          (with-current-buffer origin (ende-test--chat-goto "** Question") (setq scope (ende-injection-scope (point))))
          (with-current-buffer (with-current-buffer origin (ende-manage-file-injections-at-point))
            (should (string-search "Roadmap.org › Root › Question (subtree)" (buffer-string)))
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

(defmacro ende-injection-test--with-chat (&rest body)
  "Run BODY with a fresh queue in a disposable Org file's directory DIR."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (progn
         (ende-test--reset)
         (save-window-excursion
           (ende-test--with-project (dir)
             (with-temp-buffer
               (org-mode) (setq buffer-file-name (expand-file-name "chat.org" dir))
               ,@body))))
     (ende-abort-queue)
     (ende-test--reset)))

(defun ende-injection-test--review ()
  "Return the only open manager, failing on missing or duplicate prompts."
  (let ((buffers (cl-remove-if-not (lambda (b) (eq (buffer-local-value 'major-mode b) 'ende-injection-mode))
                                   (buffer-list))))
    (should (= 1 (length buffers))) (car buffers)))

(ert-deftest ende-injection-results-drawer-cannot-reuse-document-include ()
  (ende-injection-test--with-chat
    (let ((file (expand-file-name "notes" dir))
          (ende-llm-function (ende-test--fake-llm '("Done"))))
      (with-temp-file file (insert "Drawer must not attach this fixture"))
      (ende-injection-set (current-buffer) "notes" file 'include)
      (insert "* Root\n#+RESULTS:\n:results:\n** Generated heading\n#+ENDE_INJECT_FILES: notes\n:end:\n"
              "** Real question\nPlease continue\n")
      (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail))
        (should (eq (ende-job-state (ende-ask)) 'completed)))
      (let ((input (ende-test--chat-context-text (plist-get (car ende-test--calls) :messages))))
        (should (string-search "Please continue" input))
        (should-not (string-search "Drawer must not attach" input))))))

(ert-deftest ende-injection-relative-path-in-clone-uses-file-not-consent-of-base ()
  (ende-injection-test--with-chat
    (let ((file (expand-file-name "notes" dir)) (base (current-buffer))
          (ende-llm-function (ende-test--fake-llm '("Done"))))
      (with-temp-file file (insert "Clone-only fixture"))
      (insert "* Task\n#+ENDE_INJECT_FILES: notes\nQuestion\n")
      (ende-injection-set base "notes" file 'skip)
      (let ((clone (clone-indirect-buffer nil nil)))
        (unwind-protect
            (with-current-buffer clone
              (should-not buffer-file-name)
              (setq default-directory temporary-file-directory)
              (let ((job (ende-ask)))
                (with-current-buffer (ende-injection-test--review)
                  (let ((row (ende-injection--row)))
                    (should (equal (ende-injection-row-target row) file))
                    (should (eq (ende-injection-row-choice row) 'ask)))
                  (ende-injection-test--key "i") (ende-injection-test--key "RET"))
                (should (eq (ende-job-state job) 'completed))
                (should (string-search "Clone-only fixture" (ende-test--user-message (plist-get (car ende-test--calls) :messages))))))
          (kill-buffer clone)))
      (should (eq (ende-injection-choice (ende-injection-scope 1) "notes" file) 'skip))
      (with-temp-buffer
        (org-mode) (setq default-directory dir)
        (insert "* Task\n#+ENDE_INJECT_FILES: notes\n")
        (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail))
          (let ((job (ende-ask)))
            (with-current-buffer (ende-injection-test--review)
              (should-not (ende-injection-row-target (ende-injection--row)))
              (ende-injection-test--key "i") (ende-injection-test--key "RET"))
            (should (eq (ende-job-state job) 'failed))
            (should (= 1 (length ende-test--calls)))))))))

(ert-deftest ende-injection-preamble-continues-after-literal-heading ()
  (ende-injection-test--with-chat
    (let ((source (current-buffer)) (file (expand-file-name "notes" dir))
          (ende-llm-function (ende-test--fake-llm '("Done"))))
      (with-temp-file file (insert "Preamble fixture"))
      (insert "#+begin_example\n* Not a task\n#+ENDE_INJECT_FILES: literal\n#+end_example\n"
              "#+ENDE_INJECT_FILES: notes\n* Real task\nQuestion\n")
      (goto-char (point-min)) (search-forward "FILES: notes")
      (with-current-buffer (ende-manage-file-injections-at-point)
        (should (string-suffix-p "(document)" ende-injection--label))
        (should (equal (mapcar #'ende-injection-row-file ende-injection--rows) '("notes")))
        (ende-injection-test--key "i") (ende-injection-test--key "RET"))
      (with-current-buffer source
        (ende-test--chat-goto "* Real task")
        (should (eq (ende-job-state (ende-ask)) 'completed)))
      (let ((input (ende-test--user-message (plist-get (car ende-test--calls) :messages))))
        (should (string-prefix-p "\nAttached file contents:\nPreamble fixture\nSource metadata:" input))
        (should (string-search "Question" input))))))

(ert-deftest ende-injection-manage-rechecks-the-source-before-applying ()
  (ende-injection-test--with-chat
    (insert "* Task\n#+ENDE_INJECT_FILES: /notes\n")
    (let* ((source (current-buffer)) (scope (ende-injection-scope 1))
           (manager (ende-manage-file-injections-at-point)))
      (with-current-buffer manager (ende-injection-test--key "i"))
      (with-current-buffer source (goto-char 1) (forward-line) (delete-region (point) (point-max)))
      (with-current-buffer manager
        (should (string-match-p "review again" (error-message-string
                                               (should-error (ende-injection-test--key "RET") :type 'user-error)))))
      (should (eq (ende-injection-choice scope "/notes" "/notes") 'ask)))))

(ert-deftest ende-injection-send-accepts-new-placement-not-new-permissions ()
  (ende-injection-test--with-chat
    (let* ((source (current-buffer)) (file (expand-file-name "notes.org" dir))
           (ende-llm-function (ende-test--fake-llm '("Done"))))
      (with-temp-file file (insert "Private notes"))
      (insert "* Root\nFirst retained turn\n#+ENDE_INJECT_FILES: missing notes.org\n"
              "** Answer\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\nA reply\n** Task\nPlease continue\n")
      (let* ((task (ende-injection-scope (progn (ende-test--chat-goto "** Task") (point))))
             (job (ende-ask)))
        (with-current-buffer (ende-injection-test--review)
          (dolist (key '("s" "n" "i")) (ende-injection-test--key key))
          (with-current-buffer source
            (goto-char 1) (search-forward "missing notes.org") (replace-match "missing missing" t t)
            (goto-char 1) (insert "#+ENDE_INJECT_FILES: notes.org\n"))
          (ende-injection-test--key "RET"))
        (should (eq (ende-job-state job) 'completed))
        (let ((body (ende-content-body (cl-find-if #'ende-content-user-task-p
                                                   (plist-get (car ende-test--calls) :messages)))))
          (should (string-prefix-p "\nAttached file contents:\nPrivate notes\nSource metadata:" body))
          (should (string-search "First retained turn" body)))
        (should (eq (ende-injection-choice task "notes.org" file) 'include))
        (should (eq (ende-injection-choice task "missing" (expand-file-name "missing" dir)) 'skip))
        (should (eq (ende-injection-choice source "notes.org" file) 'ask))))))

(ert-deftest ende-injection-completed-reply-previews-but-cannot-edit-task-permissions ()
  (ende-injection-test--with-chat
    (let ((file (expand-file-name "notes" dir)) (source (current-buffer))
          (ende-llm-function (ende-test--fake-llm '("Completed answer"))))
      (with-temp-file file (insert "Task-only material"))
      (insert "* Root\n** Task\n#+ENDE_INJECT_FILES: notes\nAsk\n")
      (ende-test--chat-goto "** Task")
      (let ((task (ende-injection-scope (point))))
        (ende-injection-set task "notes" file 'include)
        (should (eq (ende-job-state (ende-ask)) 'completed))
        (should-not (ende-all-live-jobs))
        (ende-test--chat-goto "** Agent: Reply")
        (unwind-protect
            (with-current-buffer (ende-inspect-context-at-point)
              (should (string-search "Task-only material" (buffer-string))))
          (kill-buffer "*ende context*"))
        (with-current-buffer source
          (let ((failure (should-error (ende-manage-file-injections-at-point) :type 'user-error)))
            (should (string-search "Cannot ask from agent output" (error-message-string failure)))))
        (should (eq (ende-injection-choice task "notes" file) 'include))))))

(ert-deftest ende-injection-send-refreshes-and-deduplicates-retained-turns ()
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "a file.txt" dir))
           (disk "#+ENDE_INJECT_FILES: secret\n[[file:secret]]")
           (ende-llm-function (ende-test--fake-llm '("First answer" "Second answer"))))
      (with-temp-file file (insert disk))
      (insert "#+ENDE_INJECT_FILES: \"a file.txt\"\n* Task\nBefore\n#+ENDE_INJECT_FILES: \"" file
              "\" missing unread\nAfter\n")
      (let ((job (ende-ask)))
        (should-not ende-test--calls)
        (with-current-buffer (ende-injection-test--review)
          (should (string-search "RET: Send included files" (buffer-string)))
          (dolist (key '("i" "n" "i" "n" "s" "RET")) (ende-injection-test--key key)))
        (should (eq (ende-job-state job) 'completed))
        (let* ((messages (plist-get (car ende-test--calls) :messages)) (body (ende-test--user-message messages)))
          (should (string-prefix-p (concat "\nAttached file contents:\n" disk "\nSource metadata:\n") body))
          (should (string-suffix-p "* Task\nBefore\nAfter\n\n" body))
          (should-not (string-search disk (ende-content-body (car messages))))))
      (with-temp-file file (insert "Changed on disk"))
      (goto-char (point-max))
      (insert "\n** Follow up\n#+ENDE_INJECT_FILES: \"a file.txt\"\nNext\n")
      (let ((job (ende-ask)))
        (with-current-buffer (ende-injection-test--review)
          (should (equal (mapcar #'ende-injection-row-choice ende-injection--rows) '(include include skip ask)))
          (ende-injection-test--key "RET"))
        (should (eq (ende-job-state job) 'completed))
        (should (= (length ende-test--calls) 2))
        (let* ((messages (plist-get (cadr ende-test--calls) :messages))
               (text (mapconcat (lambda (m) (ende-content-readable (ende-content-body m))) messages "\n")))
          (should (= 1 (ende-test--count-matches "Attached file contents:" text)))
          (should (string-search "Changed on disk\nSource metadata:" text))
          (should-not (string-search disk text)))))))

(ert-deftest ende-injection-cancel-and-invalid-include-never-start-title ()
  (ende-injection-test--with-chat
    (insert "* Task\n#+ENDE_INJECT_FILES: missing\nQuestion\n")
    (let ((ende-test--title-prelude t) (ende-llm-function (ende-test--fake-llm nil)))
      (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail))
        (should (equal (ende-chat-context-at-point) '(("user" . "* Task\nQuestion\n"))))
        (let ((job (ende-ask)))
          (with-current-buffer (ende-injection-test--review)
            (ende-injection-test--key "i") (ende-injection-test--key "C-g"))
          (should (eq (ende-job-state job) 'cancelled))))
      (ende-test--chat-goto "* Task")
      (let ((job (ende-ask)))
        (with-current-buffer (ende-injection-test--review)
          (should (eq (ende-injection-row-choice (ende-injection--row)) 'ask))
          (ende-injection-test--key "i") (ende-injection-test--key "RET"))
        (should (eq (ende-job-state job) 'failed))
        (should-not ende-test--calls)))))

(ert-deftest ende-injection-review-checks-queued-and-edited-directives ()
  (ende-injection-test--with-chat
    (insert "* Task\n#+ENDE_INJECT_FILES: old\n")
    (let* ((ende-llm-function (ende-test--fake-llm nil))
           (job (let ((ende--queue-suspended t)) (ende-ask))))
      (should (eq (ende-job-state job) 'queued))
      (goto-char (point-min)) (search-forward "FILES: old") (replace-match "FILES: queued" t t)
      (ende-process-next)
      (let ((manager (ende-injection-test--review)))
        (with-current-buffer manager
          (should (equal (mapcar #'ende-injection-row-file ende-injection--rows) '("queued")))
          (ende-injection-test--key "i"))
        (goto-char (point-min)) (search-forward "FILES: queued") (replace-match "FILES: different" t t)
        (with-current-buffer manager (ende-injection-test--key "RET")))
      (should (eq (ende-job-state job) 'failed))
      (should-not ende-test--calls))))

(ert-deftest ende-injection-reply-only-review-cannot-switch-the-jobs-archive ()
  (ende-injection-test--with-chat
    (let ((original (expand-file-name "original.sqlite" dir)) (other (expand-file-name "other.sqlite" dir))
          (ende-llm-function (ende-test--fake-llm '("Not sent"))))
      (setq-local ende-tool-store--local-file original)
      (insert "#+ENDE_CHAT_STORAGE: reply-only\n* Task\n#+ENDE_INJECT_FILES: notes\nQuestion\n")
      (let ((job (ende-ask)))
        (setq-local ende-tool-store--local-file other)
        (with-current-buffer (ende-injection-test--review) (ende-injection-test--key "s") (ende-injection-test--key "RET"))
        (should (eq (ende-job-state job) 'failed))
        (should (equal (plist-get (ende-job-instruction job) :tool-store-file) original))
        (should-not ende-test--calls)
        (should-not (file-exists-p other))
        (should-not (string-search "Agent: Work" (buffer-string)))))))

(ert-deftest ende-injection-review-binds-resolved-symlink-target ()
  (ende-injection-test--with-chat
    (let* ((a (expand-file-name "a" dir)) (b (expand-file-name "b" dir))
           (link (expand-file-name "link" dir)) (ende-llm-function (ende-test--fake-llm nil)))
      (with-temp-file a (insert "Originally allowed")) (with-temp-file b (insert "Not yet allowed"))
      (make-symbolic-link a link)
      (insert "* Topic\n#+ENDE_INJECT_FILES: link\n")
      (ende-injection-set (ende-injection-scope 1) "link" a 'include)
      (make-symbolic-link b link t)
      (let ((job (ende-ask)))
        (with-current-buffer (ende-injection-test--review)
          (should (eq (ende-injection-row-choice (ende-injection--row)) 'ask))
          (should (equal (ende-injection-row-target (ende-injection--row)) b))
          (ende-injection-test--key "i")
          (make-symbolic-link a link t)
          (ende-injection-test--key "RET"))
        (should (eq (ende-job-state job) 'failed))
        (should-not ende-test--calls)))))

(ert-deftest ende-injection-worker-validates-before-title ()
  :tags '(integration)
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "binary.txt" dir)) (ende-test--title-prelude t)
           (ende-llm-function #'ende-llm-default) calls)
      (with-temp-file file (insert "Not text" (string 0)))
      (insert "* Task\n#+ENDE_INJECT_FILES: binary.txt\n")
      (ende-injection-set (ende-injection-scope 1) "binary.txt" file 'include)
      (cl-letf (((symbol-function 'ende-llm-default) (lambda (&rest args) (push args calls))))
        (let ((job (ende-ask)))
          (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
          (should (eq (ende-job-state job) 'failed))
          (should-not calls))))))

(ert-deftest ende-injection-first-work-check-does-not-adopt-an-already-revoked-input ()
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "note" dir))
           (scope (progn (insert "* Task\n#+ENDE_INJECT_FILES: note\nQuestion\n") (ende-injection-scope 1)))
           (ende-llm-function (ende-test--fake-llm '("Done")))
           (ende-job-event-functions
            (cons (lambda (_job event)
                    (when (eq (plist-get event :type) :tool-call-count)
                      (ende-injection-set scope "note" file 'skip))) ende-job-event-functions)))
      (with-temp-file file (insert "Allowed only at admission"))
      (ende-injection-set scope "note" file 'include)
      (should (eq (ende-job-state (ende-ask)) 'completed))
      (should-not (string-search "Allowed only at admission" (prin1-to-string (plist-get (car ende-test--calls) :messages)))))))

(ert-deftest ende-injection-first-work-omits-declaration-removed-before-first-refresh ()
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "note" dir)) (source (current-buffer))
           (ende-test--title-prelude t)
           (ende-llm-function (ende-test--fake-llm
                               '((:tool-calls ((:id "t" :name "generate_title" :arguments "{\"title\":\"Title\"}"))) "Done")))
           (ende-job-event-functions
            (cons (lambda (_job event)
                    (when (and (eq (plist-get event :type) :tool-call-count) (= 0 (plist-get event :count)))
                      (with-current-buffer source
                        (goto-char 1) (search-forward "#+ENDE_INJECT_FILES: note\n") (replace-match "" t t))))
                  ende-job-event-functions)))
      (with-temp-file file (insert "Removed before work"))
      (insert "* Task\n#+ENDE_INJECT_FILES: note\nQuestion\n")
      (ende-injection-set (ende-injection-scope 1) "note" file 'include)
      (should (eq (ende-job-state (ende-ask)) 'completed))
      (should (= 2 (length ende-test--calls)))
      (dolist (call ende-test--calls)
        (should (string-search "Question" (ende-test--user-message (plist-get call :messages))))
        (should-not (string-search "Removed before work" (prin1-to-string (plist-get call :messages))))))))

(ert-deftest ende-injection-rechecks-admissions-between-title-and-work ()
  (dolist (policy '(nil (:tokens 1000000)))
    (ende-injection-test--with-chat
      (let* ((source (current-buffer)) (ende-auto-compact policy) (ende-test--title-prelude t)
             (file (expand-file-name "note" dir)) (link (expand-file-name "link" dir))
             (other (expand-file-name "other" dir))
             (ende-llm-function (ende-test--fake-llm
                                 '((:tool-calls ((:id "t" :name "generate_title"
                                                  :arguments "{\"title\":\"A title\"}"))) "Done") t)))
        (with-temp-file file (insert "Previously approved"))
        (with-temp-file other (insert "Redirected target"))
        (make-symbolic-link file link)
        (insert "* Named task\nQuestion\n#+ENDE_INJECT_FILES: note link\n")
        (let ((job (ende-ask)))
          (with-current-buffer (ende-injection-test--review)
            (dolist (key '("i" "n" "i" "RET")) (ende-injection-test--key key)))
          (should (= (length ende-test--calls) 1))
          (make-symbolic-link other link t)
          (let ((tick (buffer-chars-modified-tick)))
            (goto-char 1)
            (with-current-buffer (ende-manage-file-injections-at-point)
              (ende-injection-test--key "s")
              (ende-injection-test--key "n")
              (should (equal (ende-injection-test--cells) '("[ ]" "[ ]" "[X]")))
              (ende-injection-test--key "i")
              (ende-injection-test--key "RET"))
            (should (= tick (with-current-buffer source (buffer-chars-modified-tick)))))
          (cl-letf (((symbol-function 'ende-artifact-file-part) #'ert-fail))
            (ende-test--complete-call (car ende-test--calls))
            (should (= (length ende-test--calls) 2))
            (let ((work (ende-test--user-message (plist-get (cadr ende-test--calls) :messages))))
              (should (string-search "Question" work))
              (should-not (string-search "Attached file contents:" work)))
            (ende-test--complete-call (cadr ende-test--calls)))
          (should (eq (ende-job-state job) 'completed)))))))

(ert-deftest ende-injection-deferred-validation-checks-selection-not-buffer-tick ()
  :tags '(integration)
  (dolist (edit '(unrelated selection))
    (ende-injection-test--with-chat
      (let* ((file (expand-file-name "notes" dir)) (ende-llm-function #'ende-llm-default)
             (ende-test--title-prelude t)
             (fake (ende-test--fake-llm
                    '((:tool-calls ((:id "t" :name "generate_title" :arguments "{\"title\":\"Title\"}"))) "Done"))))
        (with-temp-file file (insert "Deferred history fixture"))
        (insert "* Other\nOutside\n* Root\n#+ENDE_INJECT_FILES: notes\n** Task\nQuestion\n")
        (org-back-to-heading t)
        (ende-injection-set (ende-injection-scope (point)) "notes" file 'include)
        (cl-letf (((symbol-function 'ende-llm-default) fake))
          (let ((job (ende-ask)))
            (should-not ende-test--calls)
            (if (eq edit 'unrelated) (progn (goto-char 1) (forward-line) (insert "Outside edit\n"))
              (setq-local ende-chat-context-policy 'current-section-only))
            (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
            (if (eq edit 'selection)
                (progn (should (eq (ende-job-state job) 'failed)) (should-not ende-test--calls))
              (should (eq (ende-job-state job) 'completed))
              (let ((work (ende-content-resolve-messages (plist-get (cadr ende-test--calls) :messages))))
                (should (string-search "Deferred history fixture" (ende-test--chat-context-text work)))))))))))

(ert-deftest ende-injection-worker-valid-send-and-private-title ()
  :tags '(integration)
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "private.txt" dir)) (ende-test--title-prelude t)
           (ende-llm-function #'ende-llm-default)
           (fake (ende-test--fake-llm '((:tool-calls ((:id "t" :name "generate_title"
                                                           :arguments "{\"title\":\"A title\"}"))) "Done"))))
      (with-temp-file file (insert "Private file payload"))
      (insert "* \nBefore\n#+ENDE_INJECT_FILES: private.txt\nAfter\n")
      (ende-injection-set (ende-injection-scope 1) "private.txt" file 'include)
      (cl-letf (((symbol-function 'ende-llm-default) fake))
        (let ((job (ende-ask)))
          (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
          (should (eq (ende-job-state job) 'completed))
          (should (= 2 (length ende-test--calls)))
          (should (equal (ende-test--user-message (plist-get (car ende-test--calls) :messages))
                         "* \nBefore\nAfter\n\n"))
          (should (string-search "* A title" (buffer-string)))
          (should (eq (ende-injection-choice (ende-injection-scope 1) "private.txt" file) 'include))
          (let* ((work (plist-get (cadr ende-test--calls) :messages))
                 (resolved (ende-content-resolve-messages work)))
            (should-not (eq resolved work))
            (should (string-suffix-p "Before\n\nAttached file contents:\nPrivate file payload\nAfter\n\n"
                                     (ende-content-body (cl-find-if #'ende-content-user-task-p resolved))))))))))

(ert-deftest ende-injection-compaction-rechecks-consent-before-deferred-submission ()
  (dolist (change '(revoked removed))
    (ende-injection-test--with-chat
      (let ((file (expand-file-name "notes" dir)) (ende-llm-function (ende-test--fake-llm nil t)))
        (with-temp-file file (insert "Private material"))
        (insert "#+ENDE_INJECT_FILES: notes\n* Root\nHistory\n** Summarize\nKeep facts\n")
        (ende-injection-set (current-buffer) "notes" file 'include)
        (let* ((job (ende-compact)) (call (car ende-test--calls)))
          (should (string-search "Private material" (ende-test--user-message (plist-get call :messages))))
          (goto-char (point-min))
          (pcase change
            ('revoked (with-current-buffer (ende-manage-file-injections-at-point)
                        (ende-injection-test--key "s") (ende-injection-test--key "RET")))
            ('removed (search-forward "#+ENDE_INJECT_FILES: notes\n") (replace-match "" t t)))
          (let ((failure (should-error (ende-test--callback call :check-input) :type 'user-error)))
            (ende-test--callback call :on-error failure)
            (should (eq (ende-job-error job) failure))
            (should (eq (ende-job-state job) 'failed))
            (should (= 1 (length ende-test--calls)))))))))

(ert-deftest ende-injection-compaction-reuses-only-permitted-user-files ()
  (ende-injection-test--with-chat
    (let* ((file (expand-file-name "context" dir))
           (ende-auto-compact '(:tokens 1000000))
           (ende-llm-function (ende-test--fake-llm '("Done") t)))
      (with-temp-file file (insert "File before metadata"))
      (insert "#+ENDE_INJECT_FILES: context\n* Root\nHistory\n** Task\nQuestion\n")
      (ende-injection-set (current-buffer) "context" file 'include)
      (let* ((job (ende-ask)) (messages (plist-get (car ende-test--calls) :messages))
             (snapshot (ende-chat-compaction-context job messages)))
        (should (ende-chat--context-equal-p messages (plist-get snapshot :messages)))
        (dolist (context (list messages (plist-get snapshot :retained)
                               (ende-chat-apply-compaction job snapshot "Summary")))
          (let ((body (ende-test--user-message context)))
            (should (string-prefix-p "\nAttached file contents:\nFile before metadata\nSource metadata:" body))
            (should (= 1 (ende-test--count-matches "File before metadata" (prin1-to-string context))))))
        (ende-test--chat-goto "** Task") (forward-line 1)
        (org-end-of-meta-data t)
        (insert "#+ENDE_INJECT_FILES: new-unreviewed\n")
        (let ((read (symbol-function 'ende-artifact-file-part)))
          (cl-letf (((symbol-function 'ende-artifact-file-part)
                     (lambda (target &rest args) (should (equal target file)) (apply read target args))))
            (should-not (string-search "new-unreviewed" (prin1-to-string (ende-chat-refresh-context job messages))))))
        (ende-test--complete-call (car ende-test--calls))
        (should (eq (ende-job-state job) 'completed))))))

(provide 'ende-injection-test)
;;; ende-injection-test.el ends here
