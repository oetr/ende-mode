;;; ende-chat-actions-test.el --- Chat action tests -*- lexical-binding: t; -*-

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

;; Coverage for ask and compact actions and asynchronous lifecycle.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'cl-lib)
(require 'ende-chat-test-helpers)



(defun ende-test--chat-response-count ()
  "Return the number of generated Agent: Reply headlines in the buffer."
  (cl-count-if
   (lambda (headline)
     (string= (org-element-property :raw-value headline) "Agent: Reply"))
   (org-element-map (org-element-parse-buffer) 'headline #'identity)))



(defun ende-test--chat-response-has-separator-p (headline)
  "Return non-nil when HEADLINE has a blank line before it."
  (save-excursion
    (goto-char (org-element-property :begin headline))
    (forward-line -1)
    (looking-at-p "^[[:space:]]*$")))

(ert-deftest ende-test/chat-failed-enqueue-preserves-source ()
  (ende-test--reset)
  (dolist (compact '(nil t))
    (with-temp-buffer
      (org-mode)
      (insert "* Root\n** Question\nAsk this.\n")
      (ende-test--chat-goto "** Question")
      (let* ((before (buffer-string))
             (document (ende-chat--build-document))
             (question (ende-chat--headline-at-point document)))
        (cl-letf (((symbol-function 'ende-enqueue)
                   (lambda (&rest _) (error "Enqueue failed"))))
          (should-error (ende-chat--enqueue document question nil compact)))
        (should (equal before (buffer-string)))
        (should-not (ende-all-live-jobs))))))

(ert-deftest ende-test/chat-title-tool-preserves-user-title-edited-in-flight ()
  (ende-test--reset)
  (let ((ende-test--title-prelude t)
        (ende-llm-function
         (ende-test--fake-llm
          '((:tool-calls ((:id "title" :name "generate_title"
                          :arguments "{\"title\":\"Generated title\"}"))) "Answer") t)))
    (ende-test--with-buffer
     "* Chat\n** \nRequest body.\n"
     (org-mode)
     (ende-test--chat-goto "** ")
     (let ((job (ende-ask)))
       (ende-test--chat-goto "** ")
       (ende-chat--set-headline-title
        (ende-chat--headline-at-point (ende-chat--build-document))
        "My own title")
       (ende-test--complete-call (car ende-test--calls))
       (ende-test--complete-call (cadr ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (should (string-match-p "^\\*\\* My own title$" (buffer-string)))
       (should-not
        (string-match-p "ENDE_CHAT_GENERATED_TITLE" (buffer-string)))))))



(ert-deftest ende-test/chat-generated-title-requires-an-unambiguous-user-question ()
  (dolist (case '(inherited-assistant duplicate))
    (ende-test--reset)
    (let ((ende-test--title-prelude t)
          (ende-llm-function (ende-test--fake-llm nil t)))
      (ende-test--with-buffer "* Root\n** \nRequest body.\n"
       (org-mode)
       (ende-test--chat-goto "** ")
       (let* ((job (ende-ask))
              (instruction (ende-job-instruction job))
              (id (plist-get instruction :question-id)))
         (pcase case
           ('inherited-assistant
            (goto-char (point-min))
            (org-entry-put nil "ENDE_ROLE" "assistant")
            (ende-test--chat-goto "** ")
            (org-entry-delete nil "ENDE_ROLE"))
           ('duplicate
            (goto-char (point-max))
            (insert "* Copy\n:PROPERTIES:\n:ENDE_CHAT_ID: " id "\n:END:\n")))
         (ende-ignore-errors (plist-get instruction :generated-title-function) "Generated")
         (should-not (string-search "Generated" (buffer-string))))))))

(ert-deftest ende-test/chat-title-handoff-preserves-edited-work-input ()
  (dolist (case '(todo before-title during-title))
    (ende-test--reset)
    (let* ((ende-test--title-prelude t)
           (ende-auto-compact '(:tokens 1000000))
           (title (if (eq case 'todo) "TODO Review the parser" "Review the parser"))
           (ende-llm-function
            (ende-test--fake-llm
             (list (list :tool-calls (list (list :id "title" :name "generate_title"
                                                 :arguments (json-encode (list :title title)))))) t)))
      (ende-test--with-buffer "* Root\n** \nOriginal question.\n"
       (org-mode)
       (ende-test--chat-goto "** ")
       (let ((job (ende-ask)))
         (cl-labels ((edit ()
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "Original question.")
                         (insert " New evidence."))))
           (when (eq case 'before-title) (edit))
           (let ((org-property-changed-functions
                  (when (eq case 'during-title)
                    (list (lambda (key _value)
                            (when (equal key ende-chat-generated-title-property) (edit)))))))
             (ende-test--complete-call (car ende-test--calls))))
         (ende-test--wait-for (lambda () (cadr ende-test--calls)))
         (let ((input (ende-test--chat-context-text (plist-get (cadr ende-test--calls) :messages))))
           (should (string-match-p (if (eq case 'todo) "\\*\\* TODO " "Original question. New evidence.") input))
           (should-not (string-search "Review the parser" input)))
         (ende-queue-cancel-ids (list (ende-job-id job))))))))

(defun ende-test--chat-measured-turn (profile tokens)
  "Complete the question at point on PROFILE with TOKENS of reported work input."
  (let* ((ende-test--title-prelude nil)
         (ende-auto-compact (list :tokens most-positive-fixnum))
         (ende-llm-function
          (lambda (_messages callbacks options)
            (should (eq (plist-get options :request-phase) 'work))
            (funcall (plist-get callbacks :on-done)
                     (list :content "Earlier answer" :usage (list :prompt_tokens tokens)))))
         (job (ende-ask profile)))
    (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
    (should (eq (ende-job-state job) 'completed))))

(ert-deftest ende-test/chat-compaction-keeps-custom-todo-on-generated-task ()
  (dolist (configuration '(file buffer))
    (ert-info ((symbol-name configuration))
      (ende-test--reset)
      (let* ((ende-test--title-prelude t)
             (ende-auto-compact '(:tokens 6000))
             (profile (ende-test--request-profile '(:name remote :model "fixture" :context-window 60000)))
             (keyword (if (eq configuration 'file) "WAITING" "CHECK"))
             (title (concat keyword " Review :perf:"))
             (ende-llm-function
              (ende-test--fake-llm
               (list (list :tool-calls (list (list :id "title" :name "generate_title"
                                                   :arguments (json-encode (list :title title)))))
                     "Retained history" "Final answer") t)))
        (ende-test--with-buffer
         (concat (when (eq configuration 'file) "#+TODO: WAITING | DONE\n")
                 "* Root\n" (make-string 30000 ?h) "\n")
         (if (eq configuration 'buffer)
             (let ((org-todo-keywords '((sequence "CHECK" "|" "FIN")))) (org-mode))
           (org-mode))
         (ende-test--chat-goto "* Root")
         (ende-test--chat-measured-turn profile 7000)
         (goto-char (point-max))
         (insert "** \nOriginal task\n")
         (org-back-to-heading t)
         (let ((job (ende-ask profile)))
           (ende-test--complete-call (ende-test--wait-for (lambda () (car ende-test--calls))))
           (let ((summary (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
             (should (eq (plist-get (plist-get summary :options) :request-phase) 'compact))
             (ende-test--complete-call summary))
           (should-not (ende-job-error job))
           (let ((work (ende-test--wait-for (lambda () (nth 2 ende-test--calls)))))
             (should (eq (plist-get (plist-get work :options) :request-phase) 'work))
             (let ((text (ende-test--chat-context-text (plist-get work :messages))))
               (should (string-search (concat "** " keyword " :perf:\nOriginal task") text))
               (should (string-search "Retained history" text)))
             (ende-test--complete-call work))
           (should (eq (ende-job-state job) 'completed))))))))

(ert-deftest ende-test/direct-chat-request-uses-buffer-selection ()
  (ende-test--reset)
  (let ((ende-builtin-provider-settings '((openrouter :models ("chat-model"))))
        (ende-model-selection-scope 'buffer)
        (ende-model-selection--last-used nil)
        (ende-model-selection--buffer-selections
         (make-hash-table :test #'equal))
        (ende-model-selection--shared-control-preferences
         (make-hash-table :test #'equal))
        (ende-model-selection--buffer-control-preferences
         (make-hash-table :test #'equal))
        (ende-llm-function (ende-test--fake-llm '("Reply"))))
    (unwind-protect
        (ende-test--with-buffer "* Root\n** Question\nAsk\n"
				(org-mode)
				(ende-test--chat-goto "** Question")
				(ende-model-selection-save
				 '(:provider openrouter :model "chat-model"))
				(let ((job (ende-ask)))
				  (should (eq (plist-get (ende-job-profile job) :name) 'openrouter))
				  (should (equal (plist-get (ende-job-profile job) :model)
						 "chat-model"))))
      (ende-test--reset))))

(ert-deftest ende-test/chat-records-opaque-protocol-items-without-tools ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-opaque-" t))
         (item (ende-protocol-json-read-string
                "{\"type\":\"reasoning\",\"encrypted_content\":\"private\",\"summary\":[]}"))
         (answer-item
          (ende-protocol-json-read-string
           "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Answer\"}]}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :content "Answer"
                       :protocol-items (list 'openai-responses item answer-item))))))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n* Chat\n** Question\nAsk.\n** Follow-up\nContinue.\n"
         (org-mode)
         (setq buffer-file-name (expand-file-name "chat.org" directory))
         (setq-local ende-tool-store--local-file
                     (expand-file-name "payloads.sqlite3" directory))
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (request-id (plist-get (ende-job-instruction job) :request-id))
                (document (ende-chat--build-document))
                (work (car (ende-chat--request-work-sections document request-id)))
                (opaque (cl-find-if
                         (lambda (headline)
                           (ende-chat--opaque-reference-p document headline))
                         (ende-chat--document-headlines document))))
           (should (eq (ende-job-state job) 'completed))
           (should (eq (ende-chat--parent document opaque) work))
           (save-excursion
             (goto-char (org-element-property :begin opaque))
             (should (org-invisible-p (line-beginning-position))))
           (ende-test--chat-goto "** Follow-up")
           (should
            (cl-some (lambda (message)
                       (and (listp message)
                            (not (stringp (car-safe message)))
                            (plist-get message :protocol-opaque)))
                     (ende-chat-context-at-point)))))
      (delete-directory directory t)
      (ende-test--reset))))

;;;; Org-backed chat

(ert-deftest ende-test/chat-transcript-is-independent-of-disposable-work-viewer ()
  (ende-test--reset)
  (let* ((call '(:id "viewer-call" :name "about_thinking"
                     :arguments "{\"title\":\"Checking\",\"status\":\"Recorded work\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Final answer") t))
         viewer)
    (unwind-protect
        (ende-test--with-buffer
         "* Root\n** Question\nAsk\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (before (buffer-string)))
           (ende-test--complete-call (car ende-test--calls))
           (should (ende-job-transcript job))
           (should-not (ende-job-work-buffer job))
           (let ((rendered (ende-chat--render-transcript job))
                 (model (prin1-to-string (ende-job-transcript job)))
                 visible)
             (should (string-match-p "ENDE_TOOL_KIND: result" rendered))
             (setq viewer (ende-work-buffer-open job))
             (save-window-excursion
               (set-window-buffer (selected-window) viewer)
               (ende-work-buffer--refresh viewer))
             (setq visible (with-current-buffer viewer (buffer-string)))
             (with-current-buffer viewer
               (should buffer-read-only)
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert "Corrupted viewer, not canonical history.")))
             (should (equal rendered (ende-chat--render-transcript job)))
             (should (equal model (prin1-to-string (ende-job-transcript job))))
             (kill-buffer viewer)
             (should-not (ende-job-work-buffer job))
             (should (eq (ende-job-state job) 'running))
             (setq viewer (ende-work-buffer-open job))
             (save-window-excursion
               (set-window-buffer (selected-window) viewer)
               (ende-work-buffer--refresh viewer))
             (should (equal visible (with-current-buffer viewer (buffer-string))))
             (kill-buffer viewer))
           (should (equal before (buffer-string)))
           (setq viewer (ende-work-buffer-open job))
           (let (warning)
             (cl-letf (((symbol-function 'ende-work-buffer--entry)
                        (lambda (&rest _) (error "Display failed")))
                       ((symbol-function 'display-warning)
                        (lambda (&rest _) (setq warning t))))
               (ende-test--complete-call (nth 1 ende-test--calls))
               (should-not warning)
               (save-window-excursion
                 (set-window-buffer (selected-window) viewer)
                 (ende-work-buffer--refresh viewer)))
             (should warning)
             (should-not (buffer-live-p viewer)))
           (should (eq (ende-job-state job) 'completed))
           (should-not (ende-job-work-buffer job))
           (should (string-match-p "Final answer" (buffer-string)))
           (ende-test--chat-goto "** Agent: Reply")
           (save-window-excursion
             (setq viewer (ende-inspect-reply-at-point))
             (with-current-buffer viewer
               (should (string-match-p "Recorded work" (buffer-string)))
               (should-not (string-match-p "Corrupted viewer" (buffer-string)))))))
      (when (buffer-live-p viewer) (kill-buffer viewer)))))

(ert-deftest ende-test/chat-completion-reduces-whole-transcript-parsing ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     "* Root\n** Question\nAsk\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (target (current-buffer))
            (whole-transcript-parses 0)
            (scoped-target-parses 0)
            (other-buffer-parses 0)
            (parse-buffer (symbol-function 'org-element-parse-buffer)))
       (cl-letf (((symbol-function 'org-element-parse-buffer)
                  (lambda (&rest arguments)
                    (if (eq (current-buffer) target)
                        (if (and (= (point-min) 1)
                                 (= (point-max) (1+ (buffer-size))))
                            (cl-incf whole-transcript-parses)
                          (cl-incf scoped-target-parses))
                      (cl-incf other-buffer-parses))
                    (apply parse-buffer arguments))))
         (ende-test--complete-call (car ende-test--calls)))
       (should (eq (ende-job-state job) 'completed))
       (should (= whole-transcript-parses 0))
       (should (> scoped-target-parses 0))
       (should (> other-buffer-parses 0))))))

(ert-deftest ende-test/chat-enqueue-avoids-whole-transcript-parsing ()
  (ende-test--reset)
  (let ((ende--queue-suspended t))
    (ende-test--with-buffer
     (concat "* Root\n"
             "** Question\nAsk\n"
             "** Existing agent section\n"
             ":PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n"
             "Keep this drawer.\n"
             "* Unrelated\nDo not parse this history.\n")
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((target (current-buffer))
            (whole-transcript-parses 0)
            (scoped-target-parses 0)
            (parse-buffer (symbol-function 'org-element-parse-buffer)))
       (cl-letf (((symbol-function 'org-element-parse-buffer)
                  (lambda (&rest arguments)
                    (when (eq (current-buffer) target)
                      (if (and (= (point-min) 1)
                               (= (point-max) (1+ (buffer-size))))
                          (cl-incf whole-transcript-parses)
                        (cl-incf scoped-target-parses)))
                    (apply parse-buffer arguments))))
         (ende-ask))
       (should (= whole-transcript-parses 0))
       (should (> scoped-target-parses 0))))))

(ert-deftest ende-test/chat-ask-revalidates-scoped-source-and-configuration ()
  (ende-test--reset)
  (let ((ende--queue-suspended t)
        (ende-llm-function (ende-test--fake-llm '(:stall) t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              `((root ,temporary-file-directory) (tools project_info)
                (resource files :type file (include "*.el"))
                (resource internet :type url (include "https://example.com/*"))
                (set-tool-resources search_project read_file :resources files)
                (set-tool-resources web_fetch :resources internet)))
             "* Unrelated\n:PROPERTIES:\n:ENDE_ROLE: assistant\n"
             ":ENDE_VISIBILITY: hidden\n:END:\n"
             (ende-test--chat-config-block
              '((tools run_host_command) (restrict-host-commands :unrestricted)))
             "* Active\n"
             (ende-test--chat-config-block '((tools list_project_files)))
             "** Old\nDiscarded history.\n"
             "** Fence\n:PROPERTIES:\n:ENDE_CHAT_CONTEXT_FENCE: t\n:END:\n"
             "Retained summary.\n"
             "** Reasoning\n:PROPERTIES:\n:ENDE_VISIBILITY: reasoning\n:END:\n"
             "Ancestor thought.\n*** Question\n"
             (ende-test--chat-config-block '((tools file_info)))
             "Original question.\n* Other\nUnrelated history.\n")
     (org-mode)
     (ende-test--chat-goto "*** Question")
     (let* ((source (current-buffer))
            (parse (symbol-function 'org-element-parse-buffer))
            (body-parses 0)
            (question-position (copy-marker (point) t))
            job)
       (cl-letf (((symbol-function 'org-element-parse-buffer)
                  (lambda (&rest arguments)
                    (when (and (eq source (current-buffer))
                               (not (eq (car arguments) 'headline))
                               (< (point-min) question-position)
                               (> (point-max) question-position))
                      (cl-incf body-parses))
                    (apply parse arguments))))
         (setq job (ende-ask)))
       (set-marker question-position nil)
       (should (= body-parses 0))
       (dolist (edit '(("project_info" . "search_project")
                       ("list_project_files" . "read_file")
                       ("file_info" . "web_fetch")
                       ("Original question." . "Edited question.")))
         (goto-char (point-min))
         (search-forward (car edit))
         (replace-match (cdr edit) t t))
       (setq ende--queue-suspended nil)
       (ende-process-next)
       (should (eq (ende-job-state job) 'running))
       (let ((tools (plist-get (ende-job-access-policy job) :active-tools))
             (context (ende-test--chat-context-text (cdar ende-test--prompts))))
         (dolist (tool '(search_project read_file web_fetch))
           (should (memq tool tools)))
         (dolist (tool '(project_info list_project_files file_info run_host_command))
           (should-not (memq tool tools)))
         (dolist (text '("Edited question." "Retained summary." "Ancestor thought."))
           (should (string-match-p (regexp-quote text) context)))
         (should-not (string-match-p "Discarded history\\|Unrelated history\\|Original question" context)))
       (ende-abort-queue)))))

(ert-deftest ende-test/chat-completion-survives-unrelated-edit ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     "* Root\n** Question\nAsk\n* Notes\nKeep this note.\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (instruction (ende-job-instruction job))
            (target (current-buffer))
            (whole-transcript-parses 0)
            (parse-buffer (symbol-function 'org-element-parse-buffer)))
       (goto-char (point-max))
       (insert "Added while the request was running.\n")
       (cl-letf (((symbol-function 'org-element-parse-buffer)
                  (lambda (&rest arguments)
                    (when (and (eq (current-buffer) target)
                               (= (point-min) 1)
                               (= (point-max) (1+ (buffer-size))))
                      (cl-incf whole-transcript-parses))
                    (apply parse-buffer arguments))))
         (ende-test--complete-call (car ende-test--calls)))
       (should (eq (ende-job-state job) 'completed))
       (should (= whole-transcript-parses 0))
       (should (string-match-p
                "Keep this note.\nAdded while the request was running."
                (buffer-string)))
       (let* ((document (ende-chat--build-document))
              (reply
               (cl-find-if
                (lambda (headline)
                  (and (equal (org-element-property :raw-value headline)
                              "Agent: Reply")
                       (equal (ende-chat--property document headline :request-id)
                              (plist-get instruction :request-id))))
                (ende-chat--document-headlines document))))
         (should reply)
         (should (equal (ende-chat--property document reply :reply-to)
                        (plist-get instruction :question-id)))
         (should (string-match-p
                  "Answer"
                  (buffer-substring-no-properties
                   (org-element-property :begin reply)
                   (org-element-property :end reply)))))))))

(ert-deftest ende-test/chat-question-marker-survives-top-level-insertion ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     (concat "* Question\nAsk this.\n** Child fence\n:PROPERTIES:\n"
             ":ENDE_ROLE: assistant\n:ENDE_CHAT_CONTEXT_FENCE: t\n:END:\nOld summary.\n")
     (org-mode)
     (ende-test--chat-goto "* Question")
     (let* ((job (ende-ask))
            (input (plist-get (car ende-test--calls) :messages))
            (instruction (ende-job-instruction job))
            (question-id (plist-get instruction :question-id))
            (request-id (plist-get instruction :request-id)))
       (should (equal (ende-test--chat-context-headings (cdr input)) '("Question")))
       (goto-char (point-min))
       (insert "* Inserted section\nDo not modify this.\n\n")
       (ende-test--chat-goto "** Agent: Reply")
       (dolist (ende-chat-context-policy '(root-prefix current-section-only))
         (let ((preview (ende-chat--preview-messages (ende-chat--build-document))))
           (should (equal (ende-chat--context-with-metadata job (cdr preview)) (cdr input))))
         (should (equal (ende-chat-refresh-context job input) input)))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (let* ((document (ende-chat--build-document))
              (question (ende-chat--find-by-property
                         document ende-chat-id-property question-id))
              (reply
               (cl-find-if
                (lambda (headline)
                  (and (equal (org-element-property :raw-value headline)
                              "Agent: Reply")
                       (equal (ende-chat--property document headline :request-id)
                              request-id)
                       (null (ende-chat--work-ancestor document headline))))
                (ende-chat--document-headlines document)))
              (inserted (cl-find-if
                         (lambda (headline)
                           (equal (org-element-property :raw-value headline)
                                  "Inserted section"))
                         (ende-chat--document-headlines document))))
         (should question)
         (should reply)
         (should inserted)
         (should (equal (ende-chat--property document reply :reply-to)
                        question-id))
         (should (string-match-p "Do not modify this."
                                 (ende-chat--section-text document inserted)))
         (should (equal (org-element-property :raw-value question)
                        "Question")))))))

(ert-deftest ende-test/chat-question-marker-falls-back-to-durable-id-after-move ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     "* Root\n** Other\nKeep this section.\n** Question\nAsk this.\n** Next\nKeep this untouched.\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (instruction (ende-job-instruction job))
            (question-id (plist-get instruction :question-id))
            (request-id (plist-get instruction :request-id)))
       (let* ((document (ende-chat--build-document))
              (question (ende-chat--find-by-property
                         document ende-chat-id-property question-id))
              (begin (org-element-property :begin question))
              (end (save-excursion
                     (goto-char begin)
                     (org-end-of-subtree t t)
                     (point)))
              (subtree (delete-and-extract-region begin end)))
         (goto-char (point-min))
         (re-search-forward "^\\*\\* Other[ \t]*$")
         (beginning-of-line)
         (insert subtree))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (let* ((document (ende-chat--build-document))
              (question (ende-chat--find-by-property
                         document ende-chat-id-property question-id))
              (reply
               (cl-find-if
                (lambda (headline)
                  (and (equal (org-element-property :raw-value headline)
                              "Agent: Reply")
                       (equal (ende-chat--property document headline :request-id)
                              request-id)
                       (null (ende-chat--work-ancestor document headline))))
                (ende-chat--document-headlines document))))
         (should question)
         (should reply)
         (should (equal (ende-chat--property document reply :reply-to)
                        question-id))
         (should (string-match-p "Keep this section." (buffer-string)))
         (should (string-match-p "Keep this untouched." (buffer-string)))
         (should
          (< (org-element-property :begin question)
             (org-element-property :begin reply))))))))

(ert-deftest ende-test/chat-compaction-survives-unrelated-edit ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Summary") t)))
    (ende-test--with-buffer
     "* Topic\nOriginal history.\n** Instructions\nKeep decisions.\n** Next\nContinue.\n* Notes\nPreserve this note.\n"
     (org-mode)
     (ende-test--chat-goto "** Instructions")
     (let* ((job (ende-compact))
            (request-id (plist-get (ende-job-instruction job) :request-id)))
       (ende-test--chat-goto "* Notes")
       (org-end-of-meta-data t)
       (insert "Added while compaction was running.\n")
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (should (string-match-p "Added while compaction was running"
                               (buffer-string)))
       (let* ((document (ende-chat--build-document))
              (fence (ende-chat--find-by-property
                      document ende-chat-request-id-property request-id)))
         (should (ende-chat--context-fence-p document fence))
         (should (string-match-p "Summary"
                                 (buffer-substring-no-properties
                                  (org-element-property :begin fence)
                                  (org-element-property :end fence)))))))))

(ert-deftest ende-test/chat-completion-restores-a-plain-edited-title ()
  (dolist (case '(direct blank displaced archived expanded))
    (ert-info ((format "Reply placement: %s" case))
      (ende-test--reset)
      (let ((ende-llm-function (ende-test--fake-llm '("Generated answer") t)))
        (ende-test--with-buffer
         (concat (when (eq case 'expanded) "#+ENDE_CHAT_STORAGE: expanded\n")
                 "* Root\n** Question\nAsk\n** Next\nKeep these notes.\n")
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (marker (ende-target-cursor-marker (ende-job-target job))))
           (when (memq case '(archived expanded))
             (ende-chat--record-response job '(:content "Original work") nil)
             (ende-chat--insert-context-fence job "Prior summary")
             (ende-transcript-begin-response (ende-job-transcript job)))
           (goto-char marker)
           (org-edit-headline (if (eq case 'blank) "" "gent: Reply"))
           (when (eq case 'displaced)
             (goto-char marker)
             (insert "** Notes\nPreserve these.\n** More notes\nPreserve these too.\n"))
           (ende-test--complete-call (car ende-test--calls))
           (should (eq (ende-job-state job) 'completed))
           (should (equal (ende-queue-ui--job-status job) "Done (ok)"))
           (should-not (plist-get (ende-job-instruction job) :recovery-file))
           (should (= (ende-test--count-matches "Generated answer" (buffer-string)) 1))
           (should-not (string-search "** gent: Reply" (buffer-string)))
           (when (memq case '(archived expanded))
             (should (= (ende-test--count-matches "Prior summary" (buffer-string)) 1)))
           (when (eq case 'displaced)
             (should (string-search "** More notes\nPreserve these too.\n** Agent: Reply" (buffer-string))))
           (should (string-search "** Next\nKeep these notes." (buffer-string)))))))))

(ert-deftest ende-test/chat-unsafe-destination-retains-the-completed-answer ()
  (ende-test--with-project (root)
    (let ((user-emacs-directory root))
      (dolist (mutation '(role invalid-role visibility state parent level delete reply-to request-id
                          body child metadata tags planning duplicate-pending duplicate-question
                          missing-question changed-question-role frontier))
        (ert-info ((format "Reply mutation: %s" mutation))
          (ende-test--reset)
          (let ((ende-llm-function (ende-test--fake-llm '("Generated answer") t)) warnings)
            (ende-test--with-buffer
             "* Topic\n** Question\nKeep these instructions.\n** Next\nContinue.\n"
             (org-mode)
             (ende-test--chat-goto "** Question")
             (let* ((job (ende-ask))
                    (question (plist-get (ende-job-instruction job) :question-id))
                    (pending (cadr (ende-chat--resolve-request-destination job)))
                    (begin (org-element-begin pending)) (end (org-element-end pending)))
               (goto-char begin)
               (pcase mutation
                 ('role (org-entry-put nil ende-chat-role-property "user"))
                 ('invalid-role (org-entry-put nil ende-chat-role-property "unknown"))
                 ('visibility (org-entry-put nil ende-chat-visibility-property "normal"))
                 ('state (org-entry-put nil ende-chat-state-property "failed"))
                 ('parent (org-demote-subtree))
                 ('level (org-promote-subtree))
                 ('delete (delete-region begin end))
                 ('reply-to (org-entry-put nil ende-chat-reply-to-property "other"))
                 ('request-id (org-entry-put nil ende-chat-request-id-property "other"))
                 ('frontier (org-entry-put nil ende-chat-materialized-through-property "999"))
                 ('body (goto-char end) (insert "My own reply.\n"))
                 ('child (goto-char end) (insert "*** My child\n"))
                 ('metadata (org-entry-put nil "PERSONAL" "handwritten"))
                 ('tags (org-edit-headline "gent: Reply :personal:"))
                 ('planning (forward-line) (insert "SCHEDULED: <2026-01-05 Mon>\n"))
                 ('duplicate-pending (goto-char (point-max))
                                     (insert "* Other\n" (buffer-substring-no-properties begin end)))
                 ('duplicate-question (goto-char (point-max))
                                      (insert "* Copy\n:PROPERTIES:\n:ENDE_CHAT_ID: " question "\n:END:\n"))
                 ('changed-question-role (ende-test--chat-goto "** Question")
                                         (org-entry-put nil ende-chat-role-property "assistant"))
                 ('missing-question (ende-test--chat-goto "** Question")
                                    (org-entry-delete nil ende-chat-id-property)))
               (let ((before (buffer-string)))
                 (cl-letf (((symbol-function 'display-warning)
                            (lambda (_type text &rest _) (push text warnings))))
                   (ende-test--complete-call (car ende-test--calls)))
                 (should (eq (ende-job-state job) 'completed))
                 (should-not (ende-job-error job))
                 (should (equal (plist-get (ende-job-result job) :content) "Generated answer"))
                 (should (equal before (buffer-string)))
                 (should (equal (ende-queue-ui--job-status job) "Ready for recovery"))
                 (should (length= warnings 1))
                 (should (string-search "M-x ende-chat-recover-work" (car warnings)))
                 (let ((file (plist-get (ende-job-instruction job) :recovery-file)) viewer)
                   (should (string-search (file-name-nondirectory file) (car warnings)))
                   (unwind-protect
                       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) file))
                                 ((symbol-function 'display-buffer) (lambda (buffer &rest _) (setq viewer buffer))))
                         (ende-chat-recover-work)
                         (should (equal before (buffer-string)))
                         (should (file-exists-p file))
                         (should (buffer-live-p viewer))
                         (with-current-buffer viewer
                           (should buffer-read-only)
                           (should (string-search "Generated answer" (buffer-string)))))
                     (when (buffer-live-p viewer) (kill-buffer viewer)))))))))))))

(ert-deftest ende-test/chat-damaged-reply-keeps-delegation-but-grants-no-history ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let ((user-emacs-directory root) (ende-auto-compact '(:tokens 10000))
          (ende-llm-function (ende-test--fake-llm nil t)))
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block
                `((root ,root) (tools spawn_agent list_history read_history)
                  (agent-config reviewer) (spawn-agent-config reviewer)))
               "* Topic\n** Prior\n")
       (org-mode)
       (ende-test--stored-tool-history (list (cons '(:id "one" :name "read_file" :arguments "{}") "Earlier text")))
       (insert "** Task\nDelegate a review.\n")
       (ende-test--chat-goto "** Task")
       (let* ((job (ende-ask)) (prior (car (ende-chat-prior-evidence job)))
              (id (ende-evidence-register job '(("output" "Frozen before spawn."))))
              (args (json-encode (list :title "Check" :task "Review this." :evidence_ids (vector id)))))
         (should prior)
         (goto-char (point-max))
         (insert "Private note in reply\n")
         (should-error (ende-evidence-resolve job (list (ende-evidence-item-id prior))))
         (ende-test--callback (car ende-test--calls) :on-done
                              (list :tool-calls (list (list :id "delegate" :name "spawn_agent" :arguments args))))
         (let ((child (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
           (should (string-search "Frozen before spawn." (ende-test--user-message (plist-get child :messages))))
           (ende-test--callback child :on-done '(:content "Reviewed")))
         (let* ((next (ende-test--wait-for (lambda () (nth 2 ende-test--calls))))
                (text (ende-test--chat-context-text (plist-get next :messages))))
           (should (string-search "Reviewed" text))
           (should-not (string-search "Private note" text))
           (cl-letf (((symbol-function 'display-warning) #'ignore))
             (ende-test--callback next :on-done '(:content "Finished"))))
         (should (eq (ende-job-state job) 'completed))
         (should (equal (ende-queue-ui--job-status job) "Ready for recovery"))
         (should (string-search "Private note in reply" (buffer-string)))
         (should-not (string-search "Finished" (buffer-string))))))))

(ert-deftest ende-test/chat-compaction-rejects-invalid-destinations ()
  (dolist (mutation '(role visibility state parent level delete))
    (ert-info ((format "Compaction destination mutation: %s" mutation))
      (ende-test--reset)
      (let ((ende-llm-function (ende-test--fake-llm '("Generated summary") t)))
        (ende-test--with-buffer
         "* Topic\n** Question\nKeep these instructions.\n** Next\nContinue.\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-compact)) (placeholder (cadr (ende-chat--resolve-request-destination job))))
           (goto-char (org-element-begin placeholder))
           (pcase mutation
             ('role (org-entry-put nil ende-chat-role-property "user"))
             ('visibility (org-entry-put nil ende-chat-visibility-property "normal"))
             ('state (org-entry-put nil ende-chat-state-property "failed"))
             ('parent (org-demote-subtree))
             ('level (org-promote-subtree))
             ('delete (delete-region (org-element-begin placeholder) (org-element-end placeholder))))
           (ende-test--complete-call (car ende-test--calls))
           (should (eq (ende-job-state job) 'failed))
           (should-not (string-match-p "Generated summary" (buffer-string)))
           (should (string-match-p "Keep these instructions" (buffer-string)))))))))

(ert-deftest ende-test/concurrent-chat-and-compaction-stay-in-their-buffers ()
  (ende-test--reset)
  (let ((ende-custom-providers (ende-test--custom-profile 'local :parallel t :max-concurrency 2))
        (ende-llm-function
         (ende-test--fake-llm '("Compaction-only summary" "Chat-only answer") t))
        (chat-buffer (generate-new-buffer " *ende-chat-live-location*"))
        (compact-buffer (generate-new-buffer " *ende-compact-live-location*")))
    (unwind-protect
        (let (chat-job compact-job)
          (with-current-buffer compact-buffer
            (org-mode)
            (insert "* Topic\nEarlier history.\n** Instructions\nRetain decisions.\n")
            (ende-test--chat-goto "** Instructions")
            (setq compact-job (ende-compact)))
          (with-current-buffer chat-buffer
            (org-mode)
            (insert "* Topic\n** Question\nAnswer this.\n")
            (ende-test--chat-goto "** Question")
            (setq chat-job (ende-ask)))
          (should (eq (ende-job-state compact-job) 'running))
          (should (eq (ende-job-state chat-job) 'running))
          (ende-test--complete-call (nth 1 ende-test--calls))
          (ende-test--complete-call (nth 0 ende-test--calls))
          (should (eq (ende-job-state compact-job) 'completed))
          (should (eq (ende-job-state chat-job) 'completed))
          (with-current-buffer compact-buffer
            (should (string-match-p "Compaction-only summary" (buffer-string)))
            (should-not (string-match-p "Chat-only answer" (buffer-string))))
          (with-current-buffer chat-buffer
            (should (string-match-p "Chat-only answer" (buffer-string)))
            (should-not (string-match-p "Compaction-only summary"
                                        (buffer-string)))))
      (ende-test--reset)
      (when (buffer-live-p chat-buffer) (kill-buffer chat-buffer))
      (when (buffer-live-p compact-buffer) (kill-buffer compact-buffer)))))

(ert-deftest ende-test/chat-unrelated-edits-during-async-tool-round-are-safe ()
  (ende-test--reset)
  (let* ((call '(:id "deferred-call" :name "about_thinking"
                     :arguments "{\"title\":\"Checking\",\"status\":\"Waiting\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Answer after the tool") t))
         deferred-tool-completion)
    (ende-test--with-buffer
     "#+ENDE_CHAT_STORAGE: expanded\n* Topic\n** Question\nInspect.\n** Notes\nPreserve this note.\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (request-id (plist-get (ende-job-instruction job) :request-id)))
       (cl-letf (((symbol-function 'ende-tools-call-async)
                  (lambda (_call _configuration callback)
                    (setq deferred-tool-completion callback))))
         (ende-test--complete-call (car ende-test--calls))
         (should (eq (ende-job-state job) 'running))
         (should (functionp deferred-tool-completion))
         (ende-test--chat-goto "** Notes")
         (org-end-of-meta-data t)
         (insert "Added during the asynchronous tool round.\n")
         (funcall deferred-tool-completion "{\\\"ok\\\":true}")
         (let ((rendered (ende-chat--render-transcript job)))
           (should rendered)
           (should (string-match-p "Agent: Work" rendered))
           (should (string-match-p "about_thinking" rendered))
           (should (string-match-p "ENDE_TOOL_KIND: result" rendered))
           (should (string-match-p "Agent: Reply" (buffer-string)))
           (should-not (string-match-p "Agent: Work" (buffer-string)))
           (should-not (string-match-p "ENDE_TOOL_KIND" (buffer-string)))))
       (should (= (length ende-test--calls) 2))
       (ende-test--complete-call (nth 1 ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (should (string-match-p "Added during the asynchronous tool round"
                               (buffer-string)))
       (let* ((document (ende-chat--build-document))
              (work (car (ende-chat--request-work-sections document request-id)))
              (children (ende-chat--children document work))
              (call-node (cl-find-if
                          (lambda (node)
                            (ende-chat--tool-call-protocol-p document node))
                          children))
              (result-node (cl-find-if
                            (lambda (node)
                              (ende-chat--tool-result-protocol-p document node))
                            children))
              (reply (cl-find-if
                      (lambda (node)
                        (and (equal (org-element-property :raw-value node)
                                    "Agent: Reply")
                             (equal (ende-chat--property document node :request-id)
                                    request-id)
                             (null (ende-chat--work-ancestor document node))))
                      (ende-chat--document-headlines document)))
              (call-pos (org-element-property :begin call-node))
              (result-pos (org-element-property :begin result-node))
              (reply-pos (org-element-property :begin reply)))
         (should work)
         (should call-node)
         (should result-node)
         (should reply)
         (should (< call-pos result-pos reply-pos))
         (should (eq (ende-chat--parent document call-node) work))
         (should (eq (ende-chat--parent document result-node) work)))))))

(ert-deftest ende-test/chat-recursively-delegates-with-chat-owned-results ()
  (ende-test--reset)
  (let* ((private "Check the worker-only invariant.")
         (spawn-call (lambda (id task)
                       (list :id id :name "spawn_agent"
                             :arguments (json-encode `((title . ,id) (task . ,task))))))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls
                       (list (funcall spawn-call "root-child" "child task")))
                 (list :tool-calls
                       (list (funcall spawn-call "child-grandchild"
                                      "grandchild task")))
                 "Grandchild final only."
                 "Child final only."
                 "Root final answer.") t))
         root child grandchild)
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              `((tools about_thinking spawn_agent)
                (agent-config worker
                              (purpose "Inspect delegated changes.")
                              (system-prompt ,private)
                              (tools about_thinking spawn_agent)
                              (spawn-agent-config checker))
                (agent-config checker (purpose "Check evidence."))
                (agent-config accountant (purpose "Audit private accounts."))
                (spawn-agent-config worker)))
             "* Conversation\n** Question\nRoot confidential context.\n")
     (org-mode)
     (ende-test--chat-goto "** Question")
     (setq root (ende-ask))
     (should (= (length ende-test--calls) 1))
     (ende-test--complete-call (nth 0 ende-test--calls))
     (setq child (car (ende-job-children root)))
     (should (eq (ende-job-state root) 'suspended))
     (ende-test--wait-for (lambda () (= (length ende-test--calls) 2))
                          :description "child request dispatched")
     (let* ((messages (plist-get (nth 1 ende-test--calls) :messages))
            (handoff (ende-content-body (cl-find "user" messages :key #'ende-content-role :test #'equal)))
            (snapshot (ende-content-body
                       (cl-find-if #'ende-content-capabilities-p
                                   (plist-get (car ende-test--calls) :messages)))))
       (dolist (text '("worker" "Inspect delegated changes." "child task"))
         (should (string-search text handoff)))
       (should (string-search "Inspect delegated changes." snapshot))
       (should (string-search "Audit private accounts." snapshot))
       (should-not (string-search "Audit private accounts." (ende-test--chat-context-text messages))))
     (should-not (string-match-p
                  "Root confidential context"
                  (ende-test--chat-context-text
                   (plist-get (nth 1 ende-test--calls) :messages))))
     (ende-test--complete-call (nth 1 ende-test--calls))
     (setq grandchild (car (ende-job-children child)))
     (should (eq (ende-job-state child) 'suspended))
     (ende-test--wait-for (lambda () (= (length ende-test--calls) 3))
                          :description "grandchild request dispatched")
     (let* ((messages (plist-get (nth 2 ende-test--calls) :messages))
            (handoff (ende-content-body (cl-find "user" messages :key #'ende-content-role :test #'equal))))
       (should (equal (car messages) (cons "system" ende-agent--system-prompt)))
       (dolist (text '("checker" "Check evidence." "grandchild task"))
         (should (string-search text handoff))))
     (ende-test--complete-call (nth 2 ende-test--calls))
     (should (equal (ende-job-result grandchild) "Grandchild final only."))
     (ende-test--wait-for (lambda () (= (length ende-test--calls) 4))
                          :description "child continuation dispatched")
     (ende-test--complete-call (nth 3 ende-test--calls))
     (should (equal (ende-job-result child) "Child final only."))
     (ende-test--wait-for (lambda () (= (length ende-test--calls) 5))
                          :description "root continuation dispatched")
     (cl-loop for call in ende-test--calls
              for role in '(root worker checker worker root)
              for messages = (plist-get call :messages)
              do (when (eq role 'worker)
                   (should (equal (car messages) (cons "system" (concat ende-agent--system-prompt "\n\n" private))))
                   (setq messages (cdr messages)))
                 (should-not (string-search private (ende-test--chat-context-text messages))))
     (ende-test--complete-call (nth 4 ende-test--calls))
     (should (equal (plist-get (ende-job-result root) :content)
                    "Root final answer."))
     (should (eq (ende-job-state root) 'completed))
     (should (eq (ende-job-state child) 'completed))
     (should (eq (ende-job-state grandchild) 'completed))
     (should (string-match-p "Root final answer" (buffer-string)))
     (should-not (string-match-p "Grandchild final only" (buffer-string)))
     (should-not (ende-queue-family-markers)))))

(ert-deftest ende-test/chat-batches-sibling-agents-and-stores-results-in-call-order ()
  (dolist (parallel '(nil t))
    (ende-test--reset)
    (let* ((spawn-call (lambda (id task role)
                         (list :id id :name "spawn_agent"
                               :arguments (json-encode `((title . ,id) (task . ,task) (role . ,role))))))
           (first-call (funcall spawn-call "sibling-a" "task A" "worker"))
           (second-call (funcall spawn-call "sibling-b" "task B" "reviewer"))
           (ende-llm-function
            (ende-test--fake-llm
             (list (list :tool-calls (list first-call second-call))
                   "Sibling A final."
                   "Sibling B final."
                   "Root batch answer.") t))
           (profile (list :name 'remote :model "fixture" :parallel parallel
                          :max-concurrency 2))
           root children)
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block
                '((tools about_thinking spawn_agent)
                  (resource docs :type url (include "https://docs.example.test/**"))
                  (agent-config worker (tools web_fetch) (set-tool-resources web_fetch :resources docs))
                  (agent-config reviewer)
                  (spawn-agent-config reviewer worker)))
               "* Conversation\n** Question\nDelegate both checks.\n")
       (org-mode)
       (ende-test--chat-goto "** Question")
       (setq root (ende-ask (ende-test--request-profile profile)))
       (ende-test--complete-call (nth 0 ende-test--calls))
       (setq children (copy-sequence (ende-job-children root)))
       (should (equal (mapcar (lambda (job) (plist-get (ende-job-instruction job) :role)) children)
                      '(worker reviewer)))
       (let ((worker (ende-job-access-policy (car children)))
             (reviewer (ende-job-access-policy (cadr children))))
         (should (equal (plist-get worker :tool-resources) '((web_fetch docs))))
         (should (equal (plist-get reviewer :active-tools) (ende-test--work-tools)))
         (should-not (plist-get reviewer :tool-resources)))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) (if parallel 3 2)))
                            :description "initial sibling requests dispatched")
       (should (equal (mapcar #'ende-job-state children)
                      (if parallel '(running running) '(running queued))))
       (should (equal (mapcar #'ende-job-schedule-path children) '((1) (2))))
       (should (eq (ende-job-state root) 'suspended))
       (ende-test--complete-call (nth (if parallel 2 1) ende-test--calls))
       (should (eq (ende-job-state root) 'suspended))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 3))
                            :description "both sibling requests dispatched")
       (ende-test--complete-call (nth (if parallel 1 2) ende-test--calls))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 4))
                            :description "batch result continuation dispatched")
       (let* ((messages (ende-test--chat-protocol-messages
                         (plist-get (nth 3 ende-test--calls) :messages)))
              (results (cl-remove-if-not
                        (lambda (message)
                          (equal (plist-get message :role) "tool"))
                        messages)))
         (should (equal (mapcar (lambda (message)
                                  (plist-get message :tool-call-id))
                                results)
                        '("sibling-a" "sibling-b")))
         (should (string-match-p "Sibling A final"
                                 (plist-get (car results) :content)))
         (should (string-match-p "Sibling B final"
                                 (plist-get (cadr results) :content))))
       (ende-test--complete-call (nth 3 ende-test--calls))
       (should (eq (ende-job-state root) 'completed))
       (should (string-match-p "Root batch answer" (buffer-string)))
       (should-not (string-match-p "Sibling A final" (buffer-string)))
       (should-not (string-match-p "Sibling B final" (buffer-string)))))))

(ert-deftest ende-test/chat-delegates-only-the-selected-frozen-evidence-to-each-reviewer ()
  (ende-test--reset)
  (let* ((dir (make-temp-file "ende-evidence-" t))
         (source (expand-file-name "report.txt" dir))
         (visible "雪  [redacted]\tunique observation")
         (ende-agent-auto-compact '(:tokens 100))
         (ende-llm-function (ende-test--fake-llm nil t)))
    (unwind-protect
        (progn
          (with-temp-file source (insert visible "\nNEVER OBSERVED\n"))
          (ende-test--with-buffer
           (concat (ende-test--chat-config-block
                    `((root ,dir) (tools read_file spawn_agent)
                      (resource reports (include "*.txt")) (set-tool-resources read_file :resources reports)
                      (agent-config reviewer) (spawn-agent-config reviewer)))
                   "* Question\nDelegate a review.\n")
           (org-mode)
           (ende-test--chat-goto "* Question")
           (let ((root (ende-ask (ende-test--request-profile '(:name remote :model "fixture" :parallel nil))))
                 seen selected other selected-row other-row handoff)
             (cl-labels
                 ((request (i) (ende-test--wait-for (lambda () (nth i ende-test--calls))))
                  (messages (i) (plist-get (request i) :messages))
                  (reply (i response)
                    (let ((request (request i)))
                      (setf (plist-get request :response) response)
                      (ende-test--complete-call request)))
                  (tool (id name args) (list :id id :name name :arguments (json-encode args)))
                  (spawn (task ids)
                    (tool task "spawn_agent" (list :title task :task task :evidence_ids (vconcat ids))))
                  (row-line (row)
                    (mapconcat (lambda (field) (plist-get row field)) '(:elapsed :id :tool :description) " "))
                  (handoff-rows (text task)
                    (should (string-suffix-p task text))
                    (seq-filter (lambda (line) (string-prefix-p "+" line)) (split-string text "\n")))
                  (wire (i id)
                    (plist-get (cl-find id (ende-test--chat-protocol-messages (messages i))
                                        :key (lambda (m) (plist-get m :tool-call-id)) :test #'equal) :content))
                  (decoded (i id) (json-parse-string (wire i id) :object-type 'plist :array-type 'list)))
               (reply 0 (list :tool-calls
                              (list (tool "inspect" "read_file" '(:path "report.txt" :line_count 1))
                                    (tool "prefix" "read_file" '(:path "report.txt" :char_count 1))
                                    (tool "progress" "about_thinking" '(:title "Review" :status "Ready")))))
               (setq seen (wire 1 "inspect"))
               (should (string-search "unique observation" seen))
               (should-not (string-search "NEVER OBSERVED" seen))
               (delete-file source)
               (reply 1 '(:tool-calls ((:id "list" :name "list_evidence" :arguments "{\"max_results\":1}")
                                       (:id "rest" :name "list_evidence" :arguments "{}"))))
               (let* ((first (plist-get (decoded 2 "list") :result)) (rest (plist-get (decoded 2 "rest") :result))
                      (items (plist-get rest :items)))
                 (should (= (plist-get first :total) 2)) (should (plist-get first :next_cursor))
                 (should (equal (plist-get first :items) (list (car items)))) (should-not (plist-get rest :next_cursor))
                 (should (equal (mapcar (lambda (row) (plist-get row :tool)) items) '("read_file" "read_file")))
                 (should (equal (plist-get (car items) :description) "report.txt:1[:1]; continues"))
                 (should (equal (plist-get (cadr items) :description) "report.txt:1; continues"))
                 (should-not (string-search "unique observation" (wire 2 "rest")))
                 (setq selected-row (cadr items) selected (plist-get selected-row :id) other-row (car items) other (plist-get other-row :id))
                 (should-not (equal selected other)))
               (let ((foreign (ende-evidence-register (ende--make-job :id 42) '(("output" "Another job's result")))))
                 (reply 2 (list :tool-calls (list (spawn "Invalid" (list selected foreign))
                                                  (spawn "Duplicate" (list other other))))))
               (should-not (ende-job-children root))
               (should (zerop (ende-job-next-child-index root)))
               (dolist (id '("Invalid" "Duplicate")) (should (eq (plist-get (decoded 3 id) :ok) :false)))
               (reply 3 (list :tool-calls (list (spawn "Review A" (list selected))
                                                (spawn "Review B" (list selected other)))))
               (setq handoff (ende-test--user-message (messages 4)))
               (should (equal (handoff-rows handoff "Review A") (list (row-line selected-row))))
               (should (string-search "unique observation" handoff))
               (should-not (string-search "NEVER OBSERVED" handoff))
               (let* ((caps (ende-content-body (cl-find-if #'ende-content-capabilities-p (messages 4))))
                      (self (cdr (assq 'self (cdr (read caps))))))
                 (should-not (cl-set-exclusive-or (cdr (assq 'tools self)) (ende-test--work-tools)))
                 (should (equal (cdr (assq 'evidence-ids self)) (list selected))))
               (reply 4 (list :usage '(:prompt_tokens 101) :tool-calls
                              (list (tool "read" "read_evidence" (list :id selected))
                                    (tool "guess" "read_evidence" (list :id other))
                                    (tool "source" "read_file" '(:path "report.txt")))))
               (should (eq (plist-get (plist-get (request 5) :options) :request-phase) 'compact))
               (let* ((caps (cl-find-if #'ende-content-capabilities-p (messages 5) :from-end t))
                      (self (cdr (assq 'self (cdr (read (ende-content-body caps)))))))
                 (should (equal (assq 'tools self) '(tools))))
               (reply 5 "Checkpoint.")
               (should (equal (ende-test--user-message (messages 6)) handoff))
               (should (equal (plist-get (plist-get (decoded 6 "read") :result) :content) seen))
               (dolist (id '("guess" "source")) (should (eq (plist-get (decoded 6 id) :ok) :false)))
               (reply 6 "Review A done.")
               (let ((second (ende-test--user-message (messages 7))))
                 (should (equal (handoff-rows second "Review B") (mapcar #'row-line (list selected-row other-row))))
                 (should (string-search "unique observation" second))
                 (should-not (string-search "NEVER OBSERVED" second)))
               (reply 7 (list :tool-calls (list (tool "verify" "read_evidence" (list :id selected)))))
               (should (equal (plist-get (plist-get (decoded 8 "verify") :result) :content) seen))
               (reply 8 "Review B done.")
               (reply 9 (list :tool-calls (list (tool "reviews" "list_evidence" '(:tool "spawn_agent")))))
               (let* ((result (plist-get (decoded 10 "reviews") :result)) (rows (plist-get result :items)))
                 (should (= (plist-get result :total) 6)) (should (= (length rows) 4))
                 (dolist (task '("Invalid; failed" "Duplicate; failed" "Review A" "Review B"))
                   (should (cl-find task rows :test #'equal :key (lambda (row) (plist-get row :description)))))
                 (should-not (string-search "Review A done." (wire 10 "reviews"))))
               (reply 10 "Reviewed.")
               (should (eq (ende-job-state root) 'completed))))))
      (delete-directory dir t))))

(ert-deftest ende-test/child-startup-observations-precede-and-do-not-replace-the-task ()
  (ende-test--reset)
  (ende-test--with-project (dir)
    (with-temp-file (expand-file-name "report.txt" dir) (insert "Seen by the child alone."))
    (let ((ende-agent-auto-compact '(:tokens 10)) (ende-llm-function (ende-test--fake-llm nil t)))
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block
                `((root ,dir) (tools spawn_agent create_file) (resource reports (include "*.txt"))
                  (set-tool-resources create_file :resources reports) (spawn-agent-config reader)
                  (agent-config reader (root ,dir) (tools read_file) (set-tool-resources read_file :resources reports))))
               "* Question\nDelegate a review.\n")
       (org-mode)
       (ende-test--chat-goto "* Question")
       (let* ((root (ende-ask)) (id (ende-evidence-register root '(("output" "Frozen before spawn."))))
              (more (ende-evidence-register root '(("output" "Prefix HIT suffix")))) child handoff)
         (cl-labels ((turn (i) (ende-test--wait-for (lambda () (nth i ende-test--calls))))
                     (input (i) (plist-get (turn i) :messages))
                     (answer (i response) (ende-test--callback (turn i) :on-done response)))
           (answer 0 (list :tool-calls
                           (list (list :id "delegate" :name "spawn_agent" :arguments
                                       (json-encode
                                        (list :title "Review" :task "Review the observations." :evidence_ids (vector id more)
                                              :startup_calls (vector '(:name "read_file" :arguments (:path "report.txt"))
                                                                     '(:name "create_file" :arguments (:path "forbidden.txt" :content "no"))
                                                                     (list :name "read_evidence" :arguments (list :id id))
                                                                     (list :name "read_evidence" :arguments (list :id more :query "miss"))
                                                                     (list :name "read_evidence" :arguments (list :id more :query (make-string 5000 ?x)))
                                                                     (list :name "read_evidence" :arguments (list :id more :query "HIT" :count 3)))))))))
           (setq child (car (ende-job-children root)))
           (let* ((messages (input 1)) (task (cl-find-if #'ende-content-user-task-p messages))
                  (observations (cl-remove-if-not (lambda (m) (eq (plist-get m :host-kind) 'startup-observation)) messages))
                  (results (cl-remove-if-not (lambda (e) (eq (ende-transcript-entry-kind e) 'tool-result))
                                             (ende-transcript-entries (ende-job-transcript child)))))
             (setq handoff (ende-content-body task))
             (should (string-match-p (concat "^\\+[^ ]+ " (regexp-quote id) " capture$") handoff))
             (should (string-search "Review the observations." handoff))
             (should-not (cl-intersection (mapcar #'ende-content-role messages) '("assistant" "tool") :test #'equal))
             (should (equal (mapcar #'ende-content-role observations) (make-list 6 "user")))
             (should (equal (mapcar #'ende-transcript-entry-status results) '(succeeded failed succeeded succeeded failed succeeded)))
             (should (equal (mapcar (lambda (e) (plist-get (plist-get (ende-transcript-entry-data e) :call) :name)) results)
                            '("read_file" "create_file" "read_evidence" "read_evidence" "read_evidence" "read_evidence")))
             (cl-mapc (lambda (obs entry)
                        (should (memq task (cdr (memq obs messages))))
                        (should (string-search (ende-transcript-entry-content entry) (ende-content-body obs)))
                        (should (zerop (ende-transcript-entry-round entry)))
                        (should-not (ende-transcript-entry-response-id entry)))
                      observations results)
             (should (string-search "Seen by the child alone." (ende-content-body (car observations))))
             (should (string-search "not active" (ende-content-body (cadr observations))))
             (should (string-search "Frozen before spawn." (ende-content-body (nth 2 observations))))
             (should-not (string-search "Frozen before spawn." handoff))
             (should (string-search "content=\"Prefix \" start=10 content=\" suffix\"" handoff))
             (should-not (string-search "HIT" handoff))
             (should (equal handoff (ende-content-body (cl-find-if #'ende-content-user-task-p
                                                                   (ende-transcript-initial-messages (ende-job-transcript child))))))
             (should-not (file-exists-p (expand-file-name "forbidden.txt" dir)))
             (should (= (ende-job-tool-call-count root) 1))
             (should (= (ende-job-tool-call-count child) 6)))
           (answer 1 '(:usage (:prompt_tokens 11) :tool-calls ((:id "p" :name "about_thinking"
                                                                :arguments "{\"title\":\"Review\",\"status\":\"Ready\"}"))))
           (should (eq (plist-get (plist-get (turn 2) :options) :request-phase) 'compact))
           (answer 2 '(:content "Checkpoint."))
           (should (equal (ende-content-body (cl-find-if #'ende-content-user-task-p (input 3))) handoff))
           (should-not (string-search "Seen by the child alone." (ende-test--chat-context-text (input 3))))
           (answer 3 '(:content "Review finished."))
           (should (= (ende-job-tool-call-count child) 7))
           (let ((parent (ende-test--chat-context-text (input 4))))
             (should (string-search "Review finished." parent))
             (should-not (string-search "Seen by the child alone." parent))
             (should-not (string-search "Frozen before spawn." parent)))
           (answer 4 '(:content "Done."))
           (should (eq (ende-job-state root) 'completed))))))))

(ert-deftest ende-test/chat-dispatches-each-spawned-role-with-its-inference-settings ()
  (ende-test--reset)
  (let* ((controls '((:reasoning-effort :path ("reasoning" "effort"))))
         (ende-providers '(local remote))
         (ende-custom-providers
          (append (ende-test--custom-profile
                   'local :models '("lead-model" "draft-model")
                   :controls controls :reasoning-effort "low")
                  (ende-test--custom-profile
                   'remote :base-url "https://remote.test/v1"
                   :models '("remote-default" "audit-model") :controls controls)))
         (ende-llm-function
          (ende-test--fake-llm
           '((:tool-calls
              ((:id "draft" :name "spawn_agent"
                    :arguments "{\"title\":\"Draft\",\"task\":\"Outline the proposal.\",\"role\":\"writer\"}")
               (:id "audit" :name "spawn_agent"
                    :arguments "{\"title\":\"Audit\",\"task\":\"Check the figures.\",\"role\":\"reviewer\"}")))
             "Child answer." "Child answer." "Both done.") t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools spawn_agent) (spawn-agent-config reviewer writer)
                (agent-config writer (model "draft-model" :reasoning-effort "medium"))
                (agent-config reviewer (provider remote) (model "audit-model" :reasoning-effort "high"))))
             "* Question\nDelegate both tasks.\n")
     (org-mode)
     (ende-test--chat-goto "* Question")
     (let ((root (ende-ask (ende-provider-profile-for-model 'local "lead-model"))))
       (ende-test--complete-call (car ende-test--calls))
       (should (= (length (ende-job-children root)) 2))
       (dolist (index '(1 2 3))
         (ende-test--complete-call (ende-test--wait-for (lambda () (nth index ende-test--calls)))))
       (should (eq (ende-job-state root) 'completed))
       (should (= (length ende-test--calls) 4))
       ;; Identify the backend call by its user task, not by sibling run order.
       (cl-flet ((settings-for (task)
                   (let* ((call (cl-find-if
                                 (lambda (call)
                                   (string-search task (ende-test--user-message (plist-get call :messages))))
                                 ende-test--calls))
                          (options (plist-get call :options)))
                     (should call)
                     (list (plist-get options :name) (plist-get options :model)
                           (plist-get options :reasoning-effort)))))
         (should (equal (settings-for "Delegate both tasks.") '(local "lead-model" "low")))
         (should (equal (settings-for "Outline the proposal.") '(local "draft-model" "medium")))
         (should (equal (settings-for "Check the figures.") '(remote "audit-model" "high"))))))))

(ert-deftest ende-test/chat-spawns-distinct-model-choices-under-one-role ()
  (ende-test--reset)
  (let* ((ende-providers '(local openai-codex))
         (ende-builtin-provider-settings '((openai-codex :models ("audit-model"))))
         (ende-custom-providers
          (ende-test--custom-profile
           'local :base-url "https://local.test/v1" :auth-method 'auth-source
           :models '("lead-model" "draft-model")
           :model-settings '(("draft-model" :reasoning-effort "medium"))
           :controls '((:reasoning-effort :path ("reasoning" "effort")))))
         (ende-llm-function
          (ende-test--fake-llm
           '((:tool-calls
              ((:id "draft" :name "spawn_agent"
                :arguments "{\"title\":\"Draft\",\"task\":\"Outline it.\",\"role\":\"worker\",\"model\":\"draft-model\"}")
               (:id "audit" :name "spawn_agent"
                :arguments "{\"title\":\"Audit\",\"task\":\"Check it.\",\"model\":\"audit-model\"}")))
             "Child answer." "Child answer." "Both done.") t))
         (secret "AUTH-SOURCE-CANARY")
         (original '(:account default :auth-method codex-oauth :registration-id "REGISTRATION-CANARY"))
         (registration original))
    (cl-letf (((symbol-function 'ende-credentials--resolve) (lambda (_) (cons "fixture" secret)))
              ((symbol-function 'ende-codex-auth-lookup) (lambda (&rest _) registration)))
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block
                '((tools spawn_agent) (spawn-agent-config worker)
                  (agent-config worker
                   (root ".") (tools spawn_agent run_host_command web_fetch)
                   (resource docs :type url (include "https://example.test/**"))
                   (set-tool-resources web_fetch :resources docs)
                   (restrict-host-commands "git") (spawn-agent-config helper)
                   (system-prompt "ROLE-CANARY")
                   (models ("draft-model" :purpose "Simple tasks")
                           ("audit-model" :provider openai-codex :purpose "Complex tasks" :reasoning-effort "max")))
                  (agent-config helper) (agent-config catalog)))
               "* Question\nDelegate both tasks.\n")
       (org-mode)
       (ende-test--chat-goto "* Question")
       (let ((root (ende-ask (ende-provider-profile-for-model 'local "lead-model"))))
         (let* ((messages (plist-get (car ende-test--calls) :messages))
                (snapshot (ende-content-body (cl-find-if #'ende-content-capabilities-p messages))))
           (should (equal snapshot (ende-chat-config-capabilities (ende-agent--capability-environment root))))
           (should-not (string-search "CANARY" snapshot)))
         ;; Change credentials and remove live settings before either spawn executes.
         (setq secret "replacement"
               registration (plist-put (copy-sequence original) :registration-id "replacement"))
         (let ((ende-custom-providers nil) (ende-builtin-provider-settings nil))
           (ende-test--complete-call (car ende-test--calls))
           (should (= (length (ende-job-children root)) 2))
           (dolist (index '(1 2 3))
             (ende-test--complete-call (ende-test--wait-for (lambda () (nth index ende-test--calls))))))
         (should (eq (ende-job-state root) 'completed))
         (should (= (length ende-test--calls) 4))
         (let (grants models)
           (dolist (call (seq-take (cdr ende-test--calls) 2))
             (let* ((profile (plist-get call :options))
                    (messages (plist-get call :messages))
                    (snapshot (ende-content-body (cl-find-if #'ende-content-capabilities-p messages)))
                    (data (cdr (read snapshot)))
                    (self (alist-get 'self data)))
               (should-not (string-search "CANARY" snapshot))
               (should (string-search "ROLE-CANARY" (cdr (assoc "system" messages))))
               (should (equal (mapcar #'car (alist-get 'agents data)) '(helper)))
               (should-not (assq 'models self))
               (should (string-search "Role: worker" (ende-test--user-message messages)))
               (push (assq-delete-all 'purpose (assq-delete-all 'model (assq-delete-all 'provider self))) grants)
               (push (plist-get profile :model) models)
               (pcase (plist-get profile :model)
                 ("draft-model"
                  (should (eq (plist-get profile :name) 'local))
                  (should (equal (ende-provider-active-reasoning-effort profile) "medium"))
                  (should (string-search "Purpose: Simple tasks" (ende-test--user-message messages)))
                  (should-error (ende-credentials-secret profile)))
                 ("audit-model"
                  (should (eq (plist-get profile :name) 'openai-codex))
                  (should (equal (ende-provider-active-reasoning-effort profile) "max"))
                  (should (string-search "Purpose: Complex tasks" (ende-test--user-message messages)))
                  (should-not (ende-codex--check-binding profile original))
                  (should-error (ende-codex--check-binding profile registration)))
                 (_ (ert-fail "Unexpected child model")))))
           (should (equal (sort models #'string<) '("audit-model" "draft-model")))
           (should (equal (car grants) (cadr grants)))
           (should (assq 'host-commands (car grants)))
           (should (assq 'spawn-agent-config (car grants)))
           (should (cdr (assq 'grants (car grants))))))))))

(ert-deftest ende-test/chat-validates-spawn-model-selection-before-publication ()
  (ende-test--reset)
  (let* ((cases '("\"role\":\"worker\""
                  "\"role\":\"worker\",\"model\":\"spare\""
                  "\"role\":\"catalog\",\"model\":\"test-model\""
                  "\"model\":\"test-model\""
                  "\"role\":\"legacy\",\"model\":\"spare\""
                  "\"role\":\"worker\",\"model\":null"
                  "\"role\":\"worker\",\"model\":\" \""
                  "\"role\":\"worker\",\"model\":3"
                  "\"role\":\"worker\",\"model\":\"test-model\",\"provider\":\"local\""
                  "\"role\":\"worker\",\"model\":\"test-model\",\"reasoning-effort\":\"max\""))
         (calls (cl-loop for extra in cases for n from 0
                         collect (list :id (format "invalid-%d" n) :name "spawn_agent"
                                       :arguments (concat "{\"title\":\"Check\",\"task\":\"Check it\"," extra "}"))))
         (ende-custom-providers (ende-test--custom-profile 'local :models '("test-model" "second" "spare")))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls calls)
                 '(:tool-calls ((:id "sole" :name "spawn_agent"
                                 :arguments "{\"title\":\"Try again\",\"task\":\"Check it\",\"role\":\"single\"}")))
                 "Child answer." "Done.") t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools spawn_agent) (spawn-agent-config worker single legacy)
                (agent-config worker (models ("test-model") ("second")))
                (agent-config single (models ("spare")))
                (agent-config legacy (model "test-model"))
                (agent-config catalog (models ("test-model")))))
             "* Question\nCheck permissions.\n")
     (org-mode)
     (ende-test--chat-goto "* Question")
     (let ((root (ende-ask)))
       (ende-test--complete-call (car ende-test--calls))
       (should-not (ende-job-children root))
       (should (zerop (ende-job-next-child-index root)))
       (let* ((retry (ende-test--wait-for (lambda () (cadr ende-test--calls))))
              (results (cl-remove-if-not (lambda (message) (equal (plist-get message :role) "tool"))
                                         (ende-test--chat-protocol-messages (plist-get retry :messages)))))
         (should (equal (mapcar (lambda (result) (plist-get result :tool-call-id)) results)
                        (mapcar (lambda (call) (plist-get call :id)) calls)))
         (dolist (result results)
           (should (eq (gethash "ok" (ende-protocol-json-read-string (plist-get result :content))) :false)))
         (ende-test--complete-call retry))
       (should (= (length (ende-job-children root)) 1))
       (should (equal (plist-get (ende-job-profile (car (ende-job-children root))) :model) "spare"))
       (dolist (index '(2 3))
         (ende-test--complete-call (ende-test--wait-for (lambda () (nth index ende-test--calls)))))
       (should (eq (ende-job-state root) 'completed))))))

(ert-deftest ende-test/chat-rejects-unauthorized-spawns-before-publishing-any-child ()
  (ende-test--reset)
  (let* ((roles '(nil "unknown" "catalog-only" "transitive" "" 42))
         (calls (cl-loop for role in roles for index from 1
                         collect (list :id (format "invalid-%d" index) :name "spawn_agent"
                                       :arguments (json-encode `((title . "Check") (task . "Check it")
                                                                 ,@(when role `((role . ,role))))))))
         (ende-llm-function (ende-test--fake-llm (list (list :tool-calls calls) "No child ran.") t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools spawn_agent) (spawn-agent-config worker reviewer)
                (agent-config worker (tools spawn_agent) (spawn-agent-config transitive))
                (agent-config reviewer) (agent-config transitive) (agent-config catalog-only)))
             "* Question\nCheck permissions.\n")
     (org-mode)
     (ende-test--chat-goto "* Question")
     (let ((root (ende-ask)))
       (ende-test--complete-call (car ende-test--calls))
       (should-not (ende-job-children root))
       (should (zerop (ende-job-next-child-index root)))
       (let ((results (cl-remove-if-not (lambda (message) (equal (plist-get message :role) "tool"))
                                        (ende-test--chat-protocol-messages
                                         (plist-get (cadr ende-test--calls) :messages)))))
         (should (equal (mapcar (lambda (result) (plist-get result :tool-call-id)) results)
                        (mapcar (lambda (call) (plist-get call :id)) calls)))
         (dolist (result results)
           (let ((data (ende-protocol-json-read-string (plist-get result :content))))
             (should (eq (gethash "ok" data) :false))
             (should (gethash "error" data)))))
       (ende-test--complete-call (cadr ende-test--calls))
       (should (eq (ende-job-state root) 'completed))))))

(ert-deftest ende-test/chat-rejects-null-spawn-role-but-defaults-an-omitted-role ()
  (ende-test--reset)
  (let ((ende-llm-function
         (ende-test--fake-llm
          '((:tool-calls ((:id "null-role" :name "spawn_agent"
                           :arguments "{\"title\":\"Check\",\"task\":\"Check it.\",\"role\":null}")))
            (:tool-calls ((:id "omitted-role" :name "spawn_agent"
                           :arguments "{\"title\":\"Check\",\"task\":\"Check it.\"}")))
            "Checked." "Done.") t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools spawn_agent) (spawn-agent-config worker) (agent-config worker)))
             "* Question\nDelegate a check.\n")
     (org-mode)
     (ende-test--chat-goto "* Question")
     (let ((root (ende-ask)))
       (ende-test--complete-call (car ende-test--calls))
       (should-not (ende-job-children root))
       (should (zerop (ende-job-next-child-index root)))
       ;; The only new request carries the rejection back to the parent.
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 2)))
       (let* ((retry (cadr ende-test--calls))
              (result (cl-find "tool" (plist-get retry :messages) :key #'ende-content-role :test #'equal)))
         (should (equal (plist-get result :tool-call-id) "null-role"))
         (let ((data (ende-protocol-json-read-string (plist-get result :content))))
           (should (eq (gethash "ok" data) :false))
           (should (gethash "error" data)))
         (ende-test--complete-call retry))
       (let ((child (car (ende-job-children root))))
         (should child)
         (should (eq (plist-get (ende-job-instruction child) :role) 'worker))
         (ende-test--wait-for (lambda () (= (length ende-test--calls) 3)))
         (ende-test--complete-call (nth 2 ende-test--calls))
         (should (equal (ende-job-result child) "Checked.")))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 4)))
       (ende-test--complete-call (nth 3 ende-test--calls))
       (should (eq (ende-job-state root) 'completed))))))

(defun ende-test--mixed-spawn-chat (check)
  "Run CHECK with the parent, original calls, correction and child requests.
Two provider slots allow one child to run during correction, not both."
  (ende-test--reset)
  (let* ((calls (list (list :id "A" :name "spawn_agent"
                            :arguments (json-encode (list :title (make-string 41 ?x) :task "First")))
                      '(:id "B" :name "spawn_agent"
                        :arguments "{\"title\":\"Second\",\"task\":\"Check 界\",\"role\":\"typo\"}")
                      '(:id "C" :name "spawn_agent"
                        :arguments "{\"title\":\"Third\",\"task\":\"Last\"}")))
         (ende-llm-function (ende-test--fake-llm (list (list :tool-calls calls)) t)))
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools spawn_agent) (spawn-agent-config worker) (agent-config worker)))
             "* Conversation\n** Question\nDelegate.\n")
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let ((root (ende-ask (ende-test--request-profile
                            '(:name remote :model "fixture" :parallel t :max-concurrency 2)))))
       (ende-test--complete-call (car ende-test--calls))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 3)))
       (should (equal (mapcar #'ende-job-state (ende-job-children root)) '(running queued)))
       (should (eq (ende-job-state root) 'running))
       (let* ((pending (cdr ende-test--calls))
              (repair (cl-find 'spawn-correction pending
                               :key (lambda (item) (plist-get (plist-get item :options) :request-phase)))))
         (should repair)
         (funcall check root calls repair (car (remq repair pending))))))))

(ert-deftest ende-test/chat-spawn-correction-overlaps-and-replays-original-batch ()
  (ende-test--mixed-spawn-chat
   (lambda (root calls repair child)
     (let* ((first (car ende-test--calls))
            (input (plist-get first :messages))
            (request (plist-get repair :messages))
            (tail (nthcdr (length input) request))
            (reply '(:content "[{\"slot\":2,\"changes\":{\"role\":\"worker\"}}]")))
       (should (equal input (seq-take request (length input))))
       (should (equal (json-encode (plist-get (plist-get first :options) :tool-definitions))
                      (json-encode (plist-get (plist-get repair :options) :tool-definitions))))
       (should (equal (car (last tail)) (ende-content-capabilities
                                         (ende-chat-config-capabilities '(:access-policy (:active-tools nil))))))
       (should-not (cl-some (lambda (item) (plist-get item :tool-calls)) tail))
       (dolist (text '("Check 界" "typo" "not allowed" "\"A\"" "\"C\"" "Third"))
         (should (string-search text (ende-content-body (car tail)))))
       (with-temp-buffer
         (ende-test--callback repair :on-event '(:type :delta :channel :content :text "PRIVATE"))
         (ende-test--callback repair :on-done reply)
         (ende-test--callback repair :on-done reply))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 4)))
       (should (eq (ende-job-state root) 'suspended))
       (should (equal (mapcar #'ende-job-state (ende-job-children root)) '(running running queued)))
       (should (= (ende-job-tool-call-count root) 3))
       ;; C frees a slot for B; A is still running throughout B's execution.
       (ende-test--callback (nth 3 ende-test--calls) :on-done '(:content "third result"))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 5)))
       (should (equal (mapcar #'ende-job-state (ende-job-children root)) '(running running)))
       (should (string-search "Check 界" (ende-test--user-message (plist-get (nth 4 ende-test--calls) :messages))))
       (ende-test--callback (nth 4 ende-test--calls) :on-done '(:content "second result"))
       (should (eq (ende-job-state root) 'suspended))
       (ende-test--callback child :on-done '(:content "first result"))
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 6)))
       (let* ((continuation (nth 5 ende-test--calls))
              (messages (plist-get continuation :messages))
              (batch (nthcdr (length input) messages))
              (outputs (cdr batch)))
         (should (equal input (seq-take messages (length input))))
         (should (equal (plist-get (car batch) :tool-calls) calls))
         (should (equal (mapcar (lambda (item) (plist-get item :tool-call-id)) outputs) '("A" "B" "C")))
         (should (equal (mapcar (lambda (item) (gethash "result" (json-parse-string (plist-get item :content)))) outputs)
                        '("first result" "second result" "third result")))
         (ende-test--callback continuation :on-done '(:content "Done"))
         (should (eq (ende-job-state root) 'completed))
         (should-not (string-search "PRIVATE" (buffer-string)))
         (goto-char (point-max))
         (insert "\n** Follow up\nContinue\n")
         (should (equal batch (cl-remove-if-not (lambda (item) (or (plist-get item :tool-calls)
                                                                   (plist-get item :tool-call-id)))
                                                  (ende-chat-context-at-point)))))))))

(ert-deftest ende-test/chat-spawn-correction-falls-back-after-siblings-settle ()
  (dolist (reply '(:error "[]" "not JSON"
                   "[{\"slot\":1,\"changes\":{\"role\":\"worker\"}}]"
                   "[{\"slot\":2,\"changes\":{\"role\":\"denied\"}}]"
                   "[{\"slot\":2,\"changes\":{\"role\":\"worker\",\"task\":\"other\"}}]"
                   (:content "[{\"slot\":2,\"changes\":{\"role\":\"worker\"}}]"
                    :tool-calls ((:id "extra" :name "spawn_agent" :arguments "{}")))))
    (ende-test--mixed-spawn-chat
     (lambda (root _calls repair child)
       (ende-test--callback child :on-error "child failed after publication")
       (ende-test--wait-for (lambda () (= (length ende-test--calls) 4)))
       (ende-test--callback (nth 3 ende-test--calls) :on-done '(:content "third"))
       (should-not (ende-job-children root))
       (should (= (length ende-test--calls) 4))
       (ende-test--complete-call (plist-put (copy-sequence repair) :response reply))
       (ende-test--callback repair :on-done '(:content "[{\"slot\":2,\"changes\":{\"role\":\"worker\"}}]"))
       (should (= (length ende-test--calls) 5))
       (should (= (ende-job-next-child-index root) 2))
       (let* ((next (nth 4 ende-test--calls)) (outputs (last (plist-get next :messages) 3)))
         (should (string-search "child failed after publication" (plist-get (car outputs) :content)))
         (should (string-search "typo" (gethash "error" (json-parse-string (plist-get (cadr outputs) :content)))))
         (ende-test--callback next :on-done '(:content "Done"))
         (should (eq (ende-job-state root) 'completed)))))))

(ert-deftest ende-test/chat-spawn-correction-cancellation-invalidates-late-reply ()
  (ende-test--mixed-spawn-chat
   (lambda (root _calls repair child)
     (let ((children (copy-sequence (ende-job-children root))) (cancelled 0))
       (ende-test--callback repair :on-start (lambda () (cl-incf cancelled)))
       (ende-queue-cancel-ids (list (ende-job-id root)))
       (ende-test--callback repair :on-done '(:content "[{\"slot\":2,\"changes\":{\"role\":\"worker\"}}]"))
       (ende-test--callback child :on-done '(:content "late child"))
       (should (= cancelled 1))
       (should (equal (mapcar #'ende-job-state (cons root children)) '(cancelled cancelled cancelled)))
       (should-not (ende-job-active-spawn-batch root))
       (should-not (ende-running-jobs))
       (should-not (ende-queued-jobs))
       (should-not (ende-queue-family-markers))
       (should (= (length ende-test--calls) 3))))))

(ert-deftest ende-test/chat-cancelling-suspended-batch-invalidates-late-children ()
  (ende-test--reset)
  (let* ((spawn-call (lambda (id task)
                       (list :id id :name "spawn_agent"
                             :arguments (json-encode `((title . ,id) (task . ,task))))))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls
                       (list (funcall spawn-call "cancel-a" "task A")
                             (funcall spawn-call "cancel-b" "task B")))
                 :stall :stall) t))
         (profile '(:name remote :model "fixture" :parallel t
			  :max-concurrency 2))
         (late-count 0)
         root children child-buffers)
    (ende-test--with-buffer
     (concat (ende-test--chat-config-block
              '((tools about_thinking spawn_agent)
                (agent-config worker (tools about_thinking))
                (spawn-agent-config worker)))
             "* Conversation\n** Question\nDelegate and await.\n")
     (org-mode)
     (ende-test--chat-goto "** Question")
     (setq root (ende-ask (ende-test--request-profile profile)))
     (ende-test--complete-call (nth 0 ende-test--calls))
     (ende-test--wait-for (lambda () (= (length ende-test--calls) 3)))
     (setq children (copy-sequence (ende-job-children root))
           child-buffers (mapcar #'ende-job-owned-buffer children))
     (should (eq (ende-job-state root) 'suspended))
     (should (equal (mapcar #'ende-job-state children) '(running running)))
     (should (= (length ende-test--calls) 3))
     (ende-queue-cancel-ids (list (ende-job-id root)))
     (should (eq (ende-job-state root) 'cancelled))
     (should (equal (mapcar #'ende-job-state children)
                    '(cancelled cancelled)))
     (should-not (ende-running-jobs))
     (should-not (ende-queued-jobs))
     (should-not (ende-queue-family-markers))
     (should-not (cl-some #'buffer-live-p child-buffers))
     (should-not (cl-some #'ende-job-work-buffer children))
     (dolist (call (cdr ende-test--calls))
       (ende-test--callback call :on-done '(:content "late child answer"))
       (cl-incf late-count))
     (should (= late-count 2))
     (should (= (length ende-test--calls) 3))
     (should-not (string-match-p "late child answer" (buffer-string))))))

(ert-deftest ende-test/chat-intermediate-tool-round-ignores-stale-destination-marker ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-transcript-rounds-" t))
         (user-emacs-directory directory)
         (first '(:id "round-one" :name "about_thinking"
                      :arguments "{\"title\":\"First\",\"status\":\"Done\"}"))
         (second '(:id "round-two" :name "about_thinking"
                       :arguments "{\"title\":\"Second\",\"status\":\"Done\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list first))
                 (list :tool-calls (list second))
                 "Finished after both rounds") t)))
    (unwind-protect
        (ende-test--with-buffer
         "* Root\n** Question\nInvestigate.\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let ((job (ende-ask)))
           (ende-test--complete-call (nth 0 ende-test--calls))
           (should (= (length ende-test--calls) 2))
           ;; Insert at the original destination marker.  It now names this
           ;; unrelated heading while the pending request remains intact below.
           (goto-char (ende-target-cursor-marker (ende-job-target job)))
           (insert "** Notes\nInserted ahead of the pending request.\n\n")
           (ende-test--complete-call (nth 1 ende-test--calls))
           (should (eq (ende-job-state job) 'running))
           (should (= (length ende-test--calls) 3))
           (should (string-match-p "Second"
                                   (ende-chat--render-transcript job)))
           (should-not (string-match-p "Agent: Work" (buffer-string)))
           (should-not (string-match-p "ENDE_TOOL_KIND" (buffer-string)))
           (ende-job-fail job "test cleanup")
           (should (eq (ende-job-state job) 'failed))))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-failure-materializes-by-durable-request-id ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-transcript-failure-id-" t))
         (user-emacs-directory directory)
         (call '(:id "durable-failure-call" :name "about_thinking"
                     :arguments "{\"title\":\"Recorded\",\"status\":\"Done\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Unused final") t)))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n** Orphan before any root\n* Root\n** Question\nAsk\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (request-id (plist-get (ende-job-instruction job) :request-id)))
           (ende-test--complete-call (car ende-test--calls))
           (set-marker (ende-target-cursor-marker (ende-job-target job))
                       (point-min) (current-buffer))
           (ende--handle-llm-event
            job '(:type :reasoning-summary :item "failure"
			:text "Failure context"))
           (ende-job-fail job "Injected\0after the tool round")
           (should (eq (ende-job-state job) 'failed))
           (should (string-match-p "Agent: Work" (buffer-string)))
           (should (string-search "Injected\\000after the tool round" (buffer-string)))
           (let* ((document (ende-chat--build-document))
                  (reply (ende-chat--request-state-headline
                          document request-id "failed"))
                  (work (car (ende-chat--request-work-sections document request-id))))
             (should reply)
             (let ((summary
                    (cl-find-if
                     (lambda (headline)
                       (and (equal (ende-chat--property document headline :visibility)
                                   "reasoning_summary")
                            (equal (org-element-property :raw-value headline)
                                   "Agent: Failure context")))
                     (ende-chat--children document work))))
               (should summary)
               (should (equal (org-element-property :raw-value summary)
                              "Agent: Failure context"))
               (should (string-blank-p
                        (ende-chat--protocol-body-string document summary))))
             (should (equal (ende-chat--property document reply :reply-to)
                            (plist-get (ende-job-instruction job)
                                       :question-id))))))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-failed-materialization-retains-current-recovery ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-transcript-retain-" t))
         (user-emacs-directory directory)
         (call '(:id "retained-work-call" :name "about_thinking"
                     :arguments "{\"title\":\"Durable\",\"status\":\"Done\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Unused final") t)))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nAsk\n* Other\nKeep this section.\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (request-id (plist-get (ende-job-instruction job) :request-id)))
           (ende-test--complete-call (car ende-test--calls))
           (let* ((file (plist-get (ende-job-instruction job) :recovery-file))
                  (document (ende-chat--build-document))
                  (pending (ende-chat--request-state-headline
                            document request-id "pending")))
             (delete-region (org-element-property :begin pending)
                            (org-element-property :end pending))
             (let ((before (buffer-string)))
               (ende-job-fail job "Destination was removed")
               (should (eq (ende-job-state job) 'failed))
               (should (equal before (buffer-string)))
               (should (string-match-p "Keep this section" (buffer-string)))
               (should (file-exists-p file))
               (let ((recovery (ende-chat--read-recovery-file file)))
                 (should (string-match-p "Agent: Work" (cadr recovery)))
                 (should (string-match-p "Durable"
                                         (cadr recovery))))))))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-reasoning-summaries-follow-tool-rounds ()
  (ende-test--reset)
  (let* ((call '(:id "summary-call" :name "about_thinking"
                     :arguments "{\"title\":\"Looking\",\"status\":\"Around\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Answer") t))
         tool-completion)
    (ende-test--with-buffer
     "#+ENDE_CHAT_STORAGE: expanded\n* Chat\n** Question\nAsk\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (chat-buffer (current-buffer)))
       (cl-letf (((symbol-function 'ende-tools-call-async)
                  (lambda (_call _configuration callback)
                    (setq tool-completion callback))))
         (with-temp-buffer
           (insert "ambient callback buffer")
           (ende--handle-llm-event
            job '(:type :reasoning-summary :item "before" :text "Before "))
           (should (string-match-p "Agent: Before"
                                   (ende-chat--render-transcript job)))
           (ende--handle-llm-event
            job '(:type :reasoning-summary :item "before" :text "tools"))
           (should (string-match-p "Agent: Before tools"
                                   (ende-chat--render-transcript job)))
           (should (equal (buffer-string) "ambient callback buffer")))
         (with-current-buffer chat-buffer
           (should-not (string-match-p "Agent: Before tools"
                                       (buffer-string))))
         (ende-test--complete-call (car ende-test--calls))
         (funcall tool-completion "{}")
         (should-not (ende-job-work-buffer job))
         (with-temp-buffer
           (insert "ambient callback buffer")
           (ende--handle-llm-event
            job '(:type :reasoning-summary :item "after" :text "After "))
           (should (equal (buffer-string) "ambient callback buffer")))
         (with-current-buffer chat-buffer
           (should-not (string-match-p "Agent: After "
                                       (buffer-string))))
         (ende--handle-llm-event
          job '(:type :reasoning-summary :item "after" :text "After tools"
                      :replace t))
         (let ((rendered (ende-chat--render-transcript job)))
           (should (string-match-p "Agent: After tools" rendered))
           (should (= 1 (ende-test--count-matches "Agent: After" rendered))))
         (ende-test--complete-call (nth 1 ende-test--calls)))
       (should (eq (ende-job-state job) 'completed))
       (let* ((document (ende-chat--build-document))
              (headlines (ende-chat--document-headlines document))
              (work (cl-find-if
                     (lambda (headline)
                       (equal (org-element-property :raw-value headline)
                              "Agent: Work"))
                     headlines))
              (reply (cl-find-if
                      (lambda (headline)
                        (and (equal (org-element-property :raw-value headline)
                                    "Agent: Reply")
                             (null (ende-chat--work-ancestor document headline))))
                      headlines)))
         (should work)
         (should reply)
         (should (= 1 (cl-count-if
                       (lambda (headline)
                         (equal (org-element-property :raw-value headline)
                                "Agent: Work"))
                       headlines)))
         (should (equal (mapcar
                         (lambda (headline)
                           (org-element-property :raw-value headline))
                         (cl-remove-if-not
                          (lambda (headline)
                            (member (org-element-property :raw-value headline)
                                    '("Agent: Before tools" "Agent: After tools")))
                          (ende-chat--children document work)))
                        '("Agent: Before tools" "Agent: After tools")))
         (cl-flet ((title (headline)
                     (org-element-property :raw-value headline)))
           (let ((titles (mapcar #'title headlines)))
             (should (< (cl-position "Agent: Work" titles :test #'equal)
                        (cl-position "Agent: Reply" titles :test #'equal))))
           (let ((summaries
                  (cl-remove-if-not
                   (lambda (headline)
                     (equal (ende-chat--property document headline :visibility)
                            "reasoning_summary"))
                   headlines)))
             (should (equal (mapcar #'title summaries)
                            '("Agent: Before tools" "Agent: After tools")))
             (should (equal (mapcar #'title
                                    (cl-remove-if-not
                                     (lambda (headline)
                                       (memq headline
                                             (ende-chat--children document work)))
                                     summaries))
                            '("Agent: Before tools" "Agent: After tools")))
             (should (equal (ende-chat--protocol-body-string document reply) "Answer"))
             (dolist (summary summaries)
               (should (eq (ende-chat--parent document summary)
                           work))
               (should (string-blank-p
                        (ende-chat--protocol-body-string document summary)))
               (should-not (ende-chat--property document summary :id))
               (should (equal (ende-chat--property document summary :role)
                              "assistant")))
             (with-current-buffer chat-buffer
               (goto-char (org-element-property :begin work))
               (org-fold-show-all)
               (org-fold-hide-subtree)
               (goto-char (org-element-property :begin (car summaries)))
               (should (invisible-p (line-beginning-position)))))))))))

(ert-deftest ende-test/chat-summary-only-ordinary-reply-uses-work ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     "#+ENDE_CHAT_STORAGE: expanded\n* Chat\n** Question\nAsk\n** Followup\nFollow up\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (request-id (plist-get (ende-job-instruction job) :request-id)))
       (ende--handle-llm-event
        job '(:type :reasoning-summary :item "ordinary" :text "Ordinary plan"))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))
       (ende-test--chat-goto "** Followup")
       (let* ((document (ende-chat--build-document))
              (work (car (ende-chat--request-work-sections document request-id)))
              (reply (cl-find-if
                      (lambda (headline)
                        (and (equal (org-element-property :raw-value headline)
                                    "Agent: Reply")
                             (equal (ende-chat--property document headline
                                                         :request-id)
                                    request-id)))
                      (ende-chat--document-headlines document)))
              (summary (car (ende-chat--children document work)))
              (context (ende-test--chat-context-text
                        (ende-chat--serialize
                         document (ende-chat--headline-at-point document)))))
         (should work)
         (should reply)
         (should (eq (ende-chat--parent document reply)
                     (ende-chat--parent document work)))
         (should (eq (ende-chat--parent document summary) work))
         (should (string-match-p "Answer" context))
         (should-not (string-match-p "Ordinary plan" context)))))))

(ert-deftest ende-test/chat-reasoning-summaries-never-enter-context ()
  (ende-test--reset)
  (ende-test--with-buffer
   (concat "* Chat\n"
           "** Agent: Work :ignore:noexport:\n"
           ":PROPERTIES:\n"
           ":ENDE_CHAT_WORK: t\n"
           ":ENDE_CHAT_REQUEST_ID: fixture-request\n"
           ":ENDE_CHAT_REPLY_TO: fixture-question\n"
           ":END:\n\n"
           "*** Agent: **Unremarkable title**\n"
           ":PROPERTIES:\n"
           ":ENDE_ROLE: assistant\n"
           ":ENDE_VISIBILITY: reasoning_summary\n"
           ":END:\n\n"
           "** Agent: Reply\n"
           ":PROPERTIES:\n"
           ":ENDE_ROLE: assistant\n"
           ":ENDE_CHAT_REQUEST_ID: fixture-request\n"
           ":ENDE_CHAT_REPLY_TO: fixture-question\n"
           ":END:\n"
           "Done.\n"
           "** Question\nAsk.\n")
   (org-mode)
   (ende-test--chat-goto "** Question")
   (let* ((document (ende-chat--build-document))
          (reply (cl-find-if
                  (lambda (headline)
                    (equal (org-element-property :raw-value headline)
                           "Agent: Reply"))
                  (ende-chat--document-headlines document)))
          (work (car (ende-chat--request-work-sections document "fixture-request")))
          (summary (car (ende-chat--children document work))))
     (should (eq (ende-chat--parent document summary) work))
     (should (string-match-p "Done"
                             (ende-chat--protocol-body-string document reply))))
   (dolist (include '(nil t))
     (let* ((ende-chat-include-reasoning include)
            (document (ende-chat--build-document))
            (question (ende-chat--headline-at-point document))
            (text (ende-test--chat-context-text
                   (ende-chat--serialize document question))))
       (should (string-match-p "Done" text))
       (should-not (string-match-p "Unremarkable title" text))))))

(ert-deftest ende-test/chat-transcript-commit-failure-rolls-back-and-retains-recovery ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-commit-failure-" t))
         (user-emacs-directory directory)
         (call '(:id "commit-failure-call" :name "about_thinking"
                     :arguments "{\"title\":\"Retained work\",\"status\":\"Done\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call))
                 "Final answer") t)))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** \nAsk\n"
         (org-mode)
         (ende-test--chat-goto "** ")
         (let* ((job (ende-ask))
                (request-id (plist-get (ende-job-instruction job) :request-id))
                (before (buffer-string)))
           (ende-test--complete-call (car ende-test--calls))
           ;; Fail after insertion so the atomic commit must restore the source.
           (cl-letf* ((reply (ende-test--wait-for (lambda () (cadr ende-test--calls))))
                      ((symbol-function 'ende-chat--fold-transcript-sections)
                       (lambda (&rest _) (error "Injected transcript commit failure"))))
             (ende-test--complete-call reply))
           (should (eq (ende-job-state job) 'failed))
           (should (string-match-p "Injected transcript commit failure"
                                   (ende-error-display-message (ende-job-error job))))
           (should (equal before (buffer-string)))
           (let* ((document (ende-chat--build-document))
                  (pending (ende-chat--request-state-headline
                            document request-id "pending"))
                  (file (plist-get (ende-job-instruction job) :recovery-file))
                  (recovery (ende-chat--read-recovery-file file)))
             (should pending)
             (should (file-exists-p file))
             (should (string-match-p "Retained work" (cadr recovery)))
             (should (string-match-p "Final answer" (cadr recovery))))))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-failure-after-tool-work-keeps-recorded-transcript ()
  (ende-test--reset)
  (let* ((call '(:id "failed-call" :name "about_thinking"
                     :arguments "{\"title\":\"Working\",\"status\":\"Done\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) :error) t)))
    (ende-test--with-buffer
     "* Root\n** Question\nAsk\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (request-id (plist-get (ende-job-instruction job) :request-id)))
       (ende-test--complete-call (car ende-test--calls))
       (should (= (length ende-test--calls) 2))
       (ende-test--complete-call (nth 1 ende-test--calls))
       (should (eq (ende-job-state job) 'failed))
       (should-not (string-match-p "Agent: Work" (buffer-string)))
       (should (string-match-p "Agent: Reply" (buffer-string)))
       (should (string-match-p "mock failure" (buffer-string)))
       (should (ende-job-transcript job))
       (should-not (ende-job-work-buffer job))
       (let* ((document (ende-chat--build-document))
              (reply (ende-chat--request-state-headline
                      document request-id "failed")))
         (should reply)
         (should-not (ende-chat--property document reply :visibility)))
       (goto-char (point-max))
       (insert "\n** Follow up\nContinue\n")
       (let ((context (ende-chat-context-at-point)))
         (should (cl-find "failed-call" context :key (lambda (message) (plist-get message :tool-call-id)) :test #'equal))
         (should (string-match-p "mock failure" (ende-test--chat-context-text context))))))))

(ert-deftest ende-test/chat-checkpoint-matches-results-by-call-identity ()
  (let* ((transcript (ende-transcript-create))
         (job (ende--make-job :type 'chat :transcript transcript))
         (call '(:id "reused" :name "read_file" :arguments "{}"))
         (repeat (copy-sequence call)))
    (ende-transcript-accept transcript nil (list call))
    (ende-transcript-tool-result transcript call "First")
    (let ((prefix (copy-sequence (ende-transcript-entries transcript))))
      (ende-transcript-begin-response transcript)
      (ende-transcript-accept transcript nil (list repeat))
      (should (equal prefix (ende-chat--completed-entries job t)))
      (should-error (ende-chat--completed-entries job))
      (ende-transcript-tool-result transcript repeat "Second")
      (should (eq (ende-transcript-entries transcript) (ende-chat--completed-entries job))))))

(ert-deftest ende-test/chat-tool-boundaries-update-private-recovery-snapshot ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-recovery-test-" t))
         (user-emacs-directory directory)
         (call '(:id "snapshot-call" :name "about_thinking"
                     :arguments "{\"title\":\"Checkpoint\",\"status\":\"Test\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "Final snapshot answer") t)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nAsk\n")
          (ende-test--chat-goto "** Question")
          (let* ((job (ende-ask))
                 (request-id (plist-get (ende-job-instruction job) :request-id))
                 deferred-tool-completion)
            (cl-letf (((symbol-function 'ende-tools-call-async)
                       (lambda (_call _configuration callback)
                         (setq deferred-tool-completion callback))))
              (ende-test--complete-call (car ende-test--calls))
              (let* ((file (plist-get (ende-job-instruction job) :recovery-file))
                     (first (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string))))
                (should (file-exists-p file))
                (should (equal (file-modes file) #o600))
                (should (string-match-p request-id first))
                (should (string-match-p "Agent: Work" first))
                (should-not (string-match-p "ENDE_TOOL_KIND: result" first))
                (funcall deferred-tool-completion "{\\\"ok\\\":true}")
                (let ((latest (with-temp-buffer
                                (insert-file-contents file)
                                (buffer-string))))
                  (should (string-match-p "ENDE_TOOL_KIND: result" latest))
                  (should (not (equal first latest)))))
              (should (= (length ende-test--calls) 2))
              (ende-test--complete-call (nth 1 ende-test--calls))
              (should (eq (ende-job-state job) 'completed))
              (should-not (file-exists-p
                           (expand-file-name
                            (concat request-id ".org")
                            (expand-file-name "ende/chat-recovery/"
                                              user-emacs-directory))))
              (should (ende-job-transcript job))
              (should-not (ende-job-work-buffer job)))))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-unsafe-recovery-only-opens-inspection-buffer ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-recovery-unsafe-" t))
         (user-emacs-directory directory)
         (recovery-directory (expand-file-name "ende/chat-recovery/" directory))
         (file nil))
    (unwind-protect
        (progn
          (make-directory recovery-directory t)
          (setq file (expand-file-name "stale-request.org" recovery-directory))
          (with-temp-file file
            (insert "# ENDE_CHAT_RECOVERY: "
                    (prin1-to-string
                     '(:request-id "stale-request"
				   :question-id "old-question"
				   :source-buffer "*other-chat*"))
                    "\n** Agent: Work\nRecovered transcript.\n"))
          (ende-test--with-buffer
           "* Other\n** Question\nKeep this pending.\n"
           (org-mode)
           (ende-test--chat-goto "** Question")
           (let* ((document (ende-chat--build-document))
                  (question (ende-chat--headline-at-point document))
                  (job (ende-chat--enqueue document question nil))
                  (before (buffer-string))
                  (inspection-buffer nil))
             (cl-letf (((symbol-function 'completing-read)
                        (lambda (&rest _) file))
                       ((symbol-function 'display-buffer)
                        (lambda (buffer &rest _)
                          (setq inspection-buffer buffer))))
               (ende-chat-recover-work))
             (should (equal before (buffer-string)))
             (should (buffer-live-p inspection-buffer))
             (with-current-buffer inspection-buffer
               (should (string-match-p "Recovered transcript" (buffer-string)))
               (should buffer-read-only))
             (should (eq (ende-job-state job) 'running))
             (ende-job-fail job "test cleanup"))))
      (delete-directory directory t))))

(defun ende-test--chat-should-fold-work (work)
  "Check that WORK's outline and its generated drawers are independently folded."
  (save-excursion
    (goto-char (org-element-begin work))
    (should (org-fold-folded-p (line-end-position) 'outline))
    (let ((drawers (org-element-map work 'property-drawer #'identity)))
      (should (cdr drawers))
      (dolist (drawer drawers)
        (goto-char (org-element-begin drawer))
        (should (org-fold-folded-p (line-end-position) 'drawer))))))

(defun ende-test--chat-check-frontier-folds (works)
  "Check that new WORKS fold without hiding reopened Work or handwritten notes."
  (save-excursion
    (goto-char (org-element-begin (car works)))
    (should-not (org-fold-folded-p (line-end-position) 'outline))
    (forward-line 1)
    (should-not (org-fold-folded-p (line-end-position) 'drawer))
    (goto-char (point-min))
    (search-forward ":PERSONAL: handwritten")
    (should-not (invisible-p (match-beginning 0))))
  (ende-test--chat-should-fold-work (car (last works))))

(ert-deftest ende-test/chat-fence-frontier-preserves-edits-through-settlement ()
  (dolist (outcome '(final failure recovery))
    (dolist (delete-all '(nil t))
      (ende-test--reset)
      (let* ((directory (make-temp-file "ende-chat-fence-" t))
             (user-emacs-directory directory)
             (store (expand-file-name "payloads.sqlite3" directory))
             (ende-llm-function (ende-test--fake-llm '("Final answer") t)))
        (unwind-protect
            (ende-test--with-buffer
             (concat "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nCurrent task\n** Follow-up\nContinue\n"
                     "** Agent: Work\n:PROPERTIES:\n:ENDE_ROLE: user\n"
                     ":PERSONAL: handwritten\n:END:\nMy own notes\n")
             (org-mode)
             (setq-local ende-tool-store--local-file store)
             (ende-test--chat-goto "** Agent: Work")
             (forward-line 1)
             (org-fold-hide-drawer-toggle 'off)
             (ende-test--chat-goto "** Question")
             (let* ((job (ende-ask))
                    (request-id (plist-get (ende-job-instruction job) :request-id)))
               (ende-test--wait-for (lambda () ende-test--calls))
               (ende-chat--record-response job '(:content "Original first work") nil)
               (ende-chat--insert-context-fence job "First summary")
               (ende-test--chat-goto "** Agent: Work")
               (org-fold-show-subtree)
               (forward-line 1)
               (org-fold-hide-drawer-toggle 'off)
               (ende-transcript-begin-response (ende-job-transcript job))
               (ende-chat--record-response job '(:content "Original second work") nil)
               (ende-chat--insert-context-fence job "Second summary")
               (let* ((document (ende-chat--build-document))
                      (works (ende-chat--request-work-sections document request-id))
                      (ids (mapcar (lambda (work) (ende-chat--property document work :id)) works)))
                 (should (= (length works) 2))
                 (ende-test--chat-check-frontier-folds works)
                 (should (= (length (delete-dups ids)) 2)))
               ;; Both summaries remain in the inspection snapshot after deletion.
               (let* ((file (plist-get (ende-job-instruction job) :recovery-file))
                      (snapshot (ende-chat--read-recovery-file file)))
                 (should (string-match-p "First summary" (cadr snapshot)))
                 (should (string-match-p "Second summary" (cadr snapshot))))
               (let* ((document (ende-chat--build-document))
                      (fences (cl-remove-if-not
                               (lambda (section) (ende-chat--context-fence-p document section))
                               (ende-chat--document-headlines document))))
                 (dolist (fence (if delete-all (reverse fences) (last fences)))
                   (delete-region (org-element-property :begin fence)
                                  (org-element-property :end fence))))
               (unless delete-all
                 (goto-char (point-min))
                 (search-forward "First summary")
                 (replace-match "Edited summary" t t))
               (goto-char (point-min))
               (search-forward "Original second work")
               (replace-match "Edited second work" t t)
               (let* ((document (ende-chat--build-document))
                      (works (ende-chat--request-work-sections document request-id))
                      (originals (mapcar (lambda (work)
                                           (buffer-substring-no-properties
                                            (org-element-property :begin work)
                                            (org-element-property :end work))) works)))
                 (ende-test--chat-goto "** Follow-up")
                 (let ((context (prin1-to-string (ende-chat-context-at-point))))
                   (should (string-match-p "Edited second work" context))
                   (should-not (string-match-p "Second summary" context))
                   (should (eq (and (string-match-p "Original first work" context) t) delete-all)))
                 (ende-transcript-begin-response (ende-job-transcript job))
                 (if (eq outcome 'final)
                     (progn
                       (ende-test--complete-call (car ende-test--calls))
                       (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed)))
                       (ende-test--chat-goto "** Agent: Reply")
                       (search-forward "Final answer")
                       (should-not (invisible-p (match-beginning 0))))
                   (ende-chat--record-response job '(:content "Unmaterialized suffix") nil)
                   (if (eq outcome 'failure)
                       (ende-job-fail job "Test failure")
                     (let* ((snapshot (ende-chat--read-recovery-file
                                       (plist-get (ende-job-instruction job) :recovery-file)))
                            (source (buffer-string)))
                       ;; Recovery uses only the document's frontier in a fresh buffer.
                       (with-temp-buffer
                         (org-mode)
                         (setq-local ende-tool-store--local-file store)
                         (insert source)
                         (should (ende-chat--recover-into-buffer
                                  (current-buffer) (car snapshot) (cadr snapshot)))
                         (ende-test--chat-check-frontier-folds
                          (ende-chat--request-work-sections (ende-chat--build-document) request-id))
                         (setq source (buffer-string)))
                       (erase-buffer)
                       (insert source))))
                 (let* ((document (ende-chat--build-document))
                        (works (ende-chat--request-work-sections document request-id)))
                   (should (= (length works) 3))
                   (unless (eq outcome 'recovery)
                     (ende-test--chat-check-frontier-folds works))
                   (should (equal originals
                                  (mapcar (lambda (work)
                                            (buffer-substring-no-properties
                                             (org-element-property :begin work)
                                             (org-element-property :end work)))
                                          (butlast works))))
                   (ende-chat--validate-generated-work-section document (car works)))
                 (should-not (string-match-p "Second summary" (buffer-string)))
                 (should (eq (and (string-match-p "Edited summary" (buffer-string)) t)
                             (not delete-all)))
                 (ende-test--chat-goto "** Follow-up")
                 (let ((context (ende-chat-context-at-point))
                       (source (buffer-string)))
                   (with-temp-buffer
                     (org-mode)
                     (setq-local ende-tool-store--local-file store)
                     (insert source)
                     (ende-test--chat-goto "** Follow-up")
                     (should (equal context (ende-chat-context-at-point))))))))
          (ende-test--reset)
          (delete-directory directory t))))))

(ert-deftest ende-test/chat-projection-releases-borrowed-file-before-disposal ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "chat.org" root))
           (on-disk "* Root\n** Question\nAsk\n")
           (user-emacs-directory root)
           (ende-llm-function (ende-test--fake-llm '("Done") t)))
      (with-temp-file file (insert on-disk))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "Unsaved detail\n")
        (ende-test--chat-goto "** Question")
        (let ((job (ende-ask))
              (directory default-directory)
              (kill (symbol-function 'kill-buffer)))
          (dolist (exit '(normal error quit))
            (let ((before (buffer-string)) projection (file-at-kill :not-killed))
              (cl-letf (((symbol-function 'kill-buffer)
                         (lambda (&optional buffer)
                           (when (and projection (eq projection (get-buffer (or buffer (current-buffer)))))
                             (setq file-at-kill (buffer-file-name projection)))
                           (funcall kill buffer))))
                (should
                 (eq exit (condition-case nil
                              (ende-chat--context-projection
                               job (lambda (_document _pending)
                                     (setq projection (current-buffer))
                                     (should (equal buffer-file-name file))
                                     (should (equal default-directory directory))
                                     (should (string-search "Unsaved detail" (buffer-string)))
                                     (pcase exit
                                       ('error (user-error "Test projection failure"))
                                       ('quit (signal 'quit nil))
                                       (_ 'normal))) t)
                            (user-error 'error) (quit 'quit)))))
              (should-not file-at-kill)
              (should-not (buffer-live-p projection))
              (should (equal buffer-file-name file))
              (should (buffer-modified-p))
              (should (equal before (buffer-string)))))
          (should (equal on-disk (with-temp-buffer (insert-file-contents file) (buffer-string))))
          (ende-test--complete-call (car ende-test--calls))
          (should (eq (ende-job-state job) 'completed)))))))

(ert-deftest ende-test/chat-reask-projects-selected-history-at-the-destination ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((user-emacs-directory root)
           (override (ende-test--chat-config-block `((root ,root))))
           (ende-tool-store-file (expand-file-name "payloads.sqlite3" root))
           (ende-llm-function (ende-test--fake-llm '("First answer" "Superseded answer" "Done") t)))
      (with-temp-buffer
        (org-mode)
        (insert "* Conversation\n** First\nFirst task\n** Second\n" override "Second task\n"
                "*** Detail\nSelected detail\n*** Independent\n:PROPERTIES:\n:ENDE_ROLE: user\n:END:\n")
        (dolist (heading '("** First" "** Second"))
          (ende-test--chat-goto heading)
          (let ((job (ende-ask)))
            (ende-test--complete-call (car (last ende-test--calls)))
            (should (eq (ende-job-state job) 'completed))))
        (ende-test--chat-goto "** Second")
        (search-forward override)
        (replace-match "" t t)
        (let* ((job (ende-ask))
               (input (plist-get (car (last ende-test--calls)) :messages))
               (snapshot (ende-chat-compaction-context job input))
               (context (ende-test--chat-context-text (cdr (plist-get snapshot :messages)))))
          (should (ende-chat--context-equal-p input (plist-get snapshot :messages)))
          (should (string-search "Selected detail" context))
          (should-not (string-match-p "Independent\\|Superseded answer" context))
          (should (equal (cl-find-if #'ende-content-capabilities-p input :from-end t)
                         (cl-find-if #'ende-content-capabilities-p
                                     (ende-chat-apply-compaction job snapshot "New summary"))))
          (goto-char (org-element-property :begin (cadr (ende-chat--resolve-request-destination job 'snapshot))))
          (forward-line -1)
          (insert "** Manual fence\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:ENDE_CHAT_CONTEXT_FENCE: t\n:END:\n"
                  "Use only this summary.\n** Added note\nKeep this too.\n")
          (dolist (ende-chat-context-policy '(root-prefix current-section-only))
            (should (equal (ende-test--chat-context-headings (cdr (ende-chat-refresh-context job input)))
                           '("Manual fence" "Added note"))))
          (ende-test--complete-call (car (last ende-test--calls)))
          (should (eq (ende-job-state job) 'completed)))))))

(ert-deftest ende-test/chat-compaction-retains-sources-and-complete-native-batch ()
  (dolist (case '((nil root-prefix) (nil root-prefix nil fallback) (nil root-prefix nil reordered)
                  (t root-prefix) (t current-section-only)
                  (nil root-prefix t) (t root-prefix t)
                  (nil current-section-only t) (t current-section-only t)))
    (ende-test--reset)
    (let* ((intact (car case))
           (reordered (eq (nth 3 case) 'reordered))
           (ende-chat-context-policy (cadr case))
           (reasoning (nth 2 case))
           (ende-chat-include-reasoning nil)
           (ende-auto-compact '(:tokens 1000000))
           (ende-test--title-prelude t)
           (directory (make-temp-file "ende-chat-context-" t))
           (user-emacs-directory directory)
           (store (expand-file-name "payloads.sqlite3" directory))
           (ende-llm-function
            (ende-test--fake-llm
             '((:tool-calls ((:id "title" :name "generate_title"
                             :arguments "{\"title\":\"Generated title\"}"))) "Final answer") t)))
      (unwind-protect
          (ende-test--with-buffer
           (concat "#+ENDE_CHAT_STORAGE: expanded\n* Root\nOld context\n"
                   (when reasoning
                     (concat "** Reasoning\n:PROPERTIES:\n:ENDE_ROLE: assistant\n"
                             ":ENDE_VISIBILITY: reasoning\n:END:\nAncestor guidance\n"
                             "*** Sibling\nUnselected thought\n"))
                   (if reasoning "*** \n" "** \n")
                   "The complete original task\n"
                   (if reasoning "**** Reference\n" "*** Reference\n")
                   "Selected detail\n"
                   (if reasoning "*** Later\n" "** Later\n") "Next\n")
           (org-mode)
           (setq-local ende-tool-store--local-file store)
           (goto-char (point-min))
           (re-search-forward (if reasoning "^\\*\\*\\* $" "^\\*\\* $"))
           (let* ((job (ende-ask))
                  (items (mapcar #'ende-protocol-json-read-string
                                 '("{\"type\":\"reasoning\",\"encrypted_content\":\"signed-opaque\",\"summary\":[]}"
                                   "{\"type\":\"function_call\",\"id\":\"fc1\",\"call_id\":\"one\",\"name\":\"read_file\",\"arguments\":\"{ }\",\"extra\":[null,false]}"
                                   "{\"type\":\"function_call\",\"id\":\"fc2\",\"call_id\":\"two\",\"name\":\"read_file\",\"arguments\":\"{}\"}")))
                  (protocol (cons 'openai-responses items))
                  (calls (ende-chat--prepare-tool-calls
                          (mapcar (lambda (item)
                                    (list :id (gethash "call_id" item) :name "read_file"
                                          :arguments (gethash "arguments" item)))
                                  (cdr items))
                          store protocol))
                  (ids-in-call-order (cl-map 'vector (lambda (call) (plist-get call :execution-id)) calls)))
             (ende-test--wait-for (lambda () ende-test--calls))
             (ende-test--complete-call (car ende-test--calls))
             (ende-test--wait-for (lambda () (= (length ende-test--calls) 2)))
             (should (string-match-p "ENDE_CHAT_GENERATED_TITLE: t" (buffer-string)))
             (let ((initial (prin1-to-string (plist-get (cadr ende-test--calls) :messages))))
               (should (string-match-p "The complete original task" initial))
               (should (string-match-p "Selected detail" initial))
               (should (eq (and (string-match-p "Ancestor guidance" initial) t) reasoning))
               (should-not (string-match-p "Unselected thought" initial)))
             (ende-chat--record-response job '(:content "Earlier work not retained") nil)
             (ende-transcript-begin-response (ende-job-transcript job))
             (ende-chat--record-response job (list :content "" :protocol-items protocol) calls)
             (dolist (call calls)
               (ende-chat--record-tool-result job call (concat "result-" (plist-get call :id))))
             (when (or intact (nth 3 case))
               (let ((progress (ende-chat--prepare-tool-call
                                '(:id "status" :name "about_thinking" :arguments "{}") store nil)))
                 (ende-transcript-begin-response (ende-job-transcript job))
                 (ende-chat--record-response job '(:content "") (list progress))
                 (ende-chat--record-tool-result job progress "Display updated")))
             (let* ((input (plist-get (cadr ende-test--calls) :messages))
                    (before (buffer-string))
                    (snapshot (ende-chat-compaction-context
                               job (append input '(("user" . "Repair prompt, not the task")))))
                    (candidate (ende-chat-compaction-messages snapshot "Useful summary")))
               (should (equal before (buffer-string)))
               (should (= (cl-count-if #'ende-content-capabilities-p candidate) 1))
               (should (equal (car candidate) (car input)))
               (with-temp-buffer
                 (insert (prin1-to-string candidate))
                 (goto-char (point-min))
                 (should (= (count-matches "Source metadata:") 1)))
               (should (= (cl-count-if (lambda (m) (equal (ende-content-role m) "user")) candidate) 1))
               (should (string-match-p "The complete original task" (prin1-to-string candidate)))
               (should (string-match-p "Selected detail" (prin1-to-string candidate)))
               (should (eq (and (string-match-p "Ancestor guidance" (prin1-to-string candidate)) t) reasoning))
               (should-not (string-match-p "Repair prompt\\|Earlier work" (prin1-to-string candidate)))
               (should (equal (last candidate 2) (last (plist-get snapshot :recent) 2)))
               (should (= (cl-count-if (lambda (m) (equal (ende-content-role m) "tool"))
                                      (plist-get snapshot :recent)) 2))
               (should (equal (json-encode (vconcat (cl-remove-if-not
                                                    #'hash-table-p
                                                    (ende-codex--request-messages (plist-get snapshot :recent)))))
                              (json-encode (ende-protocol-json-for-request (vconcat items)))))
               (should (equal candidate (ende-chat-apply-compaction job snapshot "Useful summary")))
               (ende-test--with-work-viewer job
                 (search-forward "Agent: Context Fence")
                 (should-not (org-entry-get nil "ENDE_MODEL"))
                 (search-forward "Useful summary")
                 (should-not (org-invisible-p)))
               (cl-letf (((symbol-function 'ende-chat--context-projection)
                          (lambda (&rest _) (ert-fail "Unchanged context was reparsed"))))
                 (should (eq candidate (ende-chat-refresh-context job candidate))))
               (let ((source (buffer-string))
                     (request-id (plist-get (ende-job-instruction job) :request-id)))
                 (when intact
                   (ende-test--with-buffer source
                     (org-mode)
                     (setq-local ende-tool-store--local-file store)
                     (let* ((pos (org-find-property ende-chat-context-fence-property "t"))
                            (sources (json-parse-string (org-entry-get pos ende-chat-context-sources-property)
                                                        :object-type 'plist)))
                       (should (equal (plist-get sources :executions) ids-in-call-order))
                       (org-entry-put pos ende-chat-context-sources-property
                                      (json-encode (plist-put sources :executions (reverse ids-in-call-order))))
                       (let ((document (ende-chat--build-document)))
                         (goto-char pos)
                         (let ((fence (ende-chat--headline-at-point document)))
                           (cl-letf (((symbol-function 'ende-tool-store-load-execution)
                                      (lambda (&rest _) (ert-fail "Read a tool payload before checking fence IDs"))))
                             (should (string-search "Retained tool execution identities changed"
                                                    (error-message-string
                                                     (should-error (ende-chat--retained-fence-messages document fence)))))))))))
                 (with-temp-buffer
                   (org-mode)
                   (setq-local ende-tool-store--local-file store)
                   (insert source)
                   (let* ((document (ende-chat--build-document))
                          (pending (ende-chat--request-state-headline document request-id "pending")))
                     (should (ende-chat--context-equal-p
                              candidate (cons (car input) (ende-chat--pending-context job document pending))))
                     (goto-char (point-max))
                     (insert "* Duplicate source\n:PROPERTIES:\n:ENDE_CHAT_ID: "
                             (plist-get (ende-job-instruction job) :question-id) "\n:END:\n")
                     (setq document (ende-chat--build-document)
                           pending (ende-chat--request-state-headline document request-id "pending"))
                     (should-error (ende-chat--pending-context job document pending)))))
               (goto-char (point-min))
               (search-forward "Useful summary")
               (replace-match "Edited summary" t t)
               (should (string-match-p "Edited summary" (prin1-to-string (ende-chat-refresh-context job candidate))))
               (when reordered
                 (let* ((document (ende-chat--build-document))
                        (pair (cl-remove-if-not
                               (lambda (node) (equal (aref ids-in-call-order 0)
                                                     (ende-chat--property document node :tool-execution-id)))
                               (ende-chat--document-headlines document)))
                        (result (cadr pair)))
                   (goto-char (org-element-begin (car pair)))
                   (insert (delete-and-extract-region (org-element-begin result) (org-element-end result))))
                 (should (string-search "Incomplete retained tool batch"
                                        (error-message-string (should-error (ende-chat-refresh-context job candidate))))))
               (let* ((document (ende-chat--build-document))
                      (fence (cl-find-if (lambda (node) (ende-chat--context-fence-p document node))
                                         (ende-chat--document-headlines document))))
                 (delete-region (org-element-property :begin fence) (org-element-property :end fence)))
               (ende-transcript-begin-response (ende-job-transcript job))
               (ende-chat--record-response job '(:content "Uncommitted suffix") nil)
               (unless (or intact reordered)
                 (let* ((document (ende-chat--build-document))
                        (result (cl-find-if (lambda (node) (ende-chat--tool-result-protocol-p document node))
                                            (ende-chat--document-headlines document))))
                   (delete-region (org-element-property :begin result) (org-element-property :end result))))
               (let* ((restored (ende-chat-refresh-context job candidate))
                      (next (ende-chat-compaction-context job restored)))
                 (should (equal (cl-loop for m in (plist-get next :recent)
                                         when (equal (ende-content-role m) "tool") collect (plist-get m :tool-call-id))
                                (cond (intact '("one" "two")) ((nth 3 case) '("status")))))
                 (should (string-match-p "Earlier work not retained" (prin1-to-string restored)))
                 (should (string-match-p "Uncommitted suffix" (prin1-to-string restored)))
                 (should (string-match-p "The complete original task" (prin1-to-string restored)))
                 (should (eq (and (string-match-p "Ancestor guidance" (prin1-to-string restored)) t) reasoning))
                 (should-not (string-match-p "Unselected thought" (prin1-to-string restored)))
                 (should-not (string-match-p "Useful summary\\|Edited summary" (prin1-to-string restored)))
                 (should (ende-chat-apply-compaction job next "Regenerated summary")))
               (ende-transcript-begin-response (ende-job-transcript job))
               (ende-test--complete-call (cadr ende-test--calls))
               (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed)))
               (should-not (string-match-p "Useful summary\\|Edited summary" (buffer-string))))))
        (ende-test--reset)
        (delete-directory directory t)))))

(ert-deftest ende-test/chat-auto-compaction-retains-only-the-submitted-root-task ()
  (ende-test--reset)
  (dolist (ende-chat-context-policy '(root-prefix current-section-only))
    (let ((ende-auto-compact '(:tokens 1000))
          (ende-llm-function
           (ende-test--fake-llm
            '((:usage (:prompt_tokens 1001) :tool-calls
               ((:id "work" :name "about_thinking" :arguments "{\"title\":\"Reading\",\"status\":\"Checking\"}")))
              "Summary" "Done") t)))
      (unwind-protect
          (ende-test--with-buffer "* Review\nReview only.\n** Details\nCheck the migration.\n"
            (org-mode)
            (goto-char (point-min))
            (let ((job (ende-ask (ende-test--request-profile '(:name remote :model "fixture")))))
              (dotimes (index 3)
                (let ((call (ende-test--wait-for (lambda () (nth index ende-test--calls)))))
                  (should (eq (plist-get (plist-get call :options) :request-phase) (nth index '(work compact work))))
                  (when (zerop index)
                    (goto-char (point-max))
                    (insert "** Draft\nImplement the migration.\n"))
                  (ende-test--complete-call call)))
              (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
              (should (eq (ende-job-state job) 'completed))
              (ende-test--chat-goto "** Agent: Reply")
              (dolist (messages (list (plist-get (nth 2 ende-test--calls) :messages) (ende-chat-context-at-point)))
                (should (string-search "Review only.\n** Details\nCheck the migration." (ende-test--user-message messages)))
                (should-not (string-search "Implement the migration." (ende-test--chat-context-text messages))))))
        (ende-test--reset)))))

(ert-deftest ende-test/chat-pending-title-does-not-interrupt-work-or-compaction ()
  (dolist (storage '(reply-only expanded))
    (ende-test--reset)
    (ende-test--with-project (root)
      (let ((user-emacs-directory root)
            (ende-auto-compact '(:tokens 1000))
            (ende-llm-function
             (ende-test--fake-llm '((:usage (:prompt_tokens 1200) :tool-calls
                                     ((:id "one" :name "about_thinking" :arguments "{}")))
                                    "Earlier facts" "Finished") t)))
        (ende-test--with-buffer
         (concat (format "#+ENDE_CHAT_STORAGE: %s\n" storage)
                 (ende-test--chat-config-block '((tools list_history read_history)))
                 "* Topic\nSome history\n** Task\nKeep working\n")
         (org-mode)
         (ende-test--chat-goto "** Task")
         (let* ((job (ende-ask)) (marker (ende-target-cursor-marker (ende-job-target job)))
                (work (car ende-test--calls)) (input (plist-get work :messages)))
           (goto-char marker)
           (org-edit-headline "gent: Reply")
           (ende-test--complete-call work)
           (let ((summary (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
             (should (eq (plist-get (plist-get summary :options) :request-phase) 'compact))
             (should (equal input (seq-take (plist-get summary :messages) (length input))))
             (goto-char marker)
             (org-edit-headline "gent: Repl")
             (ende-test--complete-call summary))
           (let ((next (ende-test--wait-for (lambda () (nth 2 ende-test--calls)))))
             (should (eq (plist-get (plist-get next :options) :request-phase) 'work))
             (should (string-search "Earlier facts" (ende-test--chat-context-text (plist-get next :messages))))
             (should (ende-chat-history job t))
             (should (string-search "** gent: Repl\n" (buffer-string)))
             (ende-test--complete-call next))
           (should (eq (ende-job-state job) 'completed))
           (should (length= ende-test--calls 3))
           (should (= (ende-test--count-matches (regexp-quote "** Agent: Reply") (buffer-string)) 1))
           (should (= (ende-test--count-matches "Finished" (buffer-string)) 1))))))))

(ert-deftest ende-test/chat-missing-reply-skips-only-the-automatic-fence ()
  (dolist (timing '(before during))
    (ert-info ((symbol-name timing))
      (ende-test--reset)
      (ende-test--with-project (root)
        (let ((user-emacs-directory root) (ende-auto-compact '(:tokens 1000))
              (ende-llm-function (ende-test--fake-llm nil t)))
          (ende-test--with-buffer
           (concat (ende-test--chat-config-block '((tools list_history read_history)))
                   "* Topic\nEarlier context\n** Task\nKeep working\n")
           (org-mode)
           (ende-test--chat-goto "** Task")
           (let* ((job (ende-ask)) (work (car ende-test--calls))
                  (marker (ende-target-cursor-marker (ende-job-target job)))
                  (during (eq timing 'during)))
             (unless during (delete-region marker (point-max)))
             (ende-test--callback work :on-done
                                  '(:usage (:prompt_tokens 1200) :tool-calls
                                    ((:id "one" :name "about_thinking" :arguments "{}"))))
             (when during
               (let ((summary (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
                 (should (eq (plist-get (plist-get summary :options) :request-phase) 'compact))
                 (should (plist-get (ende-job-instruction job) :history-prefetch))
                 (delete-region marker (point-max))
                 (ende-test--callback summary :on-done '(:content "Uncommitted summary"))))
             (let* ((next (ende-test--wait-for (lambda () (nth (if during 2 1) ende-test--calls))))
                    (input (plist-get next :messages)) (prefix (plist-get work :messages)))
               (should (eq (plist-get (plist-get next :options) :request-phase) 'work))
               (should (equal prefix (seq-take input (length prefix))))
               (should (equal "one" (plist-get (car (last input)) :tool-call-id)))
               (should-not (plist-get (ende-job-instruction job) :history-prefetch))
               (should-not (ende-chat-history job t))
               (cl-letf (((symbol-function 'display-warning) #'ignore))
                 (ende-test--callback next :on-done '(:content "Finished"))))
             (should (length= ende-test--calls (if during 3 2)))
             (should (eq (ende-job-state job) 'completed))
             (should (equal (ende-queue-ui--job-status job) "Ready for recovery"))
             (let ((file (plist-get (ende-job-instruction job) :recovery-file)))
               (should (string-search "Finished" (cadr (ende-chat--read-recovery-file file)))))
             (should-not (string-search "Uncommitted summary" (buffer-string))))))))))

(ert-deftest ende-test/chat-auto-compaction-lifecycle ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-auto-context-" t))
         (user-emacs-directory directory)
         (ende-auto-compact '(:tokens 10000))
         (ende-agent-auto-compact nil)
         (ende-test--title-prelude t)
         (ende-chat-max-tool-rounds 1)
         (rejected (concat (make-string 12000 ?r)
                           "\n<svg xmlns=\"http://www.w3.org/2000/svg\"><script/></svg>\n"))
         (ende-llm-function
          (ende-test--fake-llm
           (list '(:content "Title attempt" :usage (:prompt_tokens 999999))
                 "Title retry"
                 '(:reported-model "worker" :duration-ms 120 :usage (:prompt_tokens 10001) :tool-calls
                   ((:id "one" :name "about_thinking" :arguments "{}")
                    (:id "two" :name "about_thinking" :arguments "{}")))
                 '(:content "Tool summary" :reported-model "summarizer" :thinking "private-thinking"
                   :protocol-items (openai-responses (:type "reasoning" :encrypted_content "private-protocol")))
                 (list :content rejected :usage '(:prompt_tokens 10002))
                 "Repair summary"
                 '(:content "Final answer" :reported-model "resumed" :usage (:prompt_tokens 500) :duration-ms 170)) t)))
    (unwind-protect
        (ende-test--with-buffer
         (concat (ende-test--chat-config-block '((tools list_history read_history)))
                 "* Root\nOld history " (make-string 30000 ?h)
                 "\n** Question\nOriginal task\n")
         (org-mode)
         (setq buffer-file-name (expand-file-name "chat.org" directory))
         (ende-test--chat-goto "** Question")
         (cl-letf (((symbol-function 'ende-tools-call-async)
                    (lambda (_call _configuration done) (funcall done (make-string 18000 ?t)))))
           (let ((job (ende-ask (ende-test--request-profile
                                 '(:name remote :model "fixture" :context-window 60000)))))
             (dotimes (index 7)
               (ende-test--wait-for (lambda () (> (length ende-test--calls) index)))
               (let* ((call (nth index ende-test--calls))
                      (input (plist-get call :messages))
                      (options (plist-get call :options))
                      (names (ende-test--tool-definition-names (plist-get options :tool-definitions)))
                      (current (memq (cl-find-if #'ende-content-capabilities-p input :from-end t) input))
                      (snapshot (ende-content-body (car current)))
                      (resume (ende-compact-resume-instruction '(list_history read_history)))
                      (fenced (>= index 4))
                      (enabled (memq index '(4 6)))
                      (ende-tools--execution-owner (ende-job-id job))
                      (ende-tools--request-phase (plist-get options :request-phase))
                      (listed (ende-test--tool-call 'list_history nil nil (ende-job-access-policy job))))
                 (if (eq ende-tools--request-phase 'title)
                     (should (equal names '("generate_title")))
                   (should (member "about_thinking" names)))
                 (should-not (member "search_history" names))
                 (should-not (string-search "search_history" snapshot))
                 (dolist (name '("list_history" "read_history"))
                   (should (eq (not (member name names)) (not fenced)))
                   (should (eq (not (string-search name snapshot)) (not enabled))))
                 (should (eq (not (cl-find resume current :key #'ende-content-body :test #'equal)) (not enabled)))
                 (should (eq (not (plist-get listed :ok)) (not enabled)))
                 (when enabled
                   (let* ((items (plist-get (plist-get listed :result) :items))
                          (read (ende-test--tool-call 'read_history (list :id (plist-get (aref items 0) :id)) nil)))
                     (should (equal (mapcar (lambda (item) (plist-get item :kind)) items)
                                    (if (= index 4) '("user") '("compaction" "user"))))
                     (if (= index 4)
                         (should (string-search "Old history" (plist-get (plist-get read :result) :text)))
                       (should (equal (plist-get (plist-get read :result) :text) "Tool summary")))))
                 (pcase index
                   (0 (should (= (length input) 3))
                      (should-not (string-match-p "Old history" (prin1-to-string input))))
                   (2 (should (string-match-p "Old history" (prin1-to-string input)))
                      (ende-test--callback call :on-event
                                           '(:type :reasoning-summary :item "plan" :text "Work plan")))
                   (3
                    (ende-test--callback call :on-event '(:type :duration :duration-ms 250))
                    (ende-test--callback call :on-event
                                         '(:type :usage :usage (:prompt_tokens 15000 :completion_tokens 50
                                                                :prompt_tokens_details (:cached_tokens 0))))
                    (let ((work (plist-get (nth 2 ende-test--calls) :messages)))
                      (should (equal (seq-take input (length work)) work))
                      (should (equal (mapcar #'ende-content-role (nthcdr (length work) (butlast input 2)))
                                     '("assistant" "tool" "tool")))))
                   (4
                    (should (string-search "Tool summary" (buffer-string)))
                    (should-not (string-search "private-" (prin1-to-string input)))
                    (should-not (string-search "Old history" (prin1-to-string input)))
                    (should (equal (mapcar #'ende-content-body (last input 2)) (make-list 2 (make-string 18000 ?t)))))
                   (5
                    (let ((previous (plist-get (nth 4 ende-test--calls) :messages)))
                      (should (equal (seq-take input (length previous)) previous)))
                    (should (string-match-p "Ende rejected an artifact" (prin1-to-string input)))
                    (should (string-match-p "Rejected response" (prin1-to-string input)))
                    (should (string-match-p "Original task" (prin1-to-string input))))))
               (ende-test--complete-call (nth index ende-test--calls)))
             (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed)))
             (should (equal (mapcar (lambda (call) (plist-get (plist-get call :options) :request-phase))
                                   ende-test--calls)
                            '(title title work compact work compact work)))
             (should (= (ende-transcript-round (ende-job-transcript job)) 3))
             (should (= (cl-count 'context-fence (ende-transcript-entries (ende-job-transcript job))
                                 :key #'ende-transcript-entry-kind) 2))
             (ende-test--with-work-viewer job
               (should (equal (ende-test--work-call-rows)
                              '(("Agent: Provider call" "worker" "10001" nil nil "120")
                                ("Agent: Provider call" "summarizer" "15000" "50" "0" "250")
                                ("Agent: Context Fence" "summarizer" "15000" "50" "0" nil)
                                ("Agent: Provider call" "fixture" "10002" nil nil nil)
                                ("Agent: Provider call" "fixture" nil nil nil nil)
                                ("Agent: Context Fence" "fixture" nil nil nil nil)
                                ("Agent: Provider call" "resumed" "500" nil nil "170"))))
               (search-forward "Work plan")
               (should (equal (org-entry-get nil "ENDE_MODEL") "worker"))
               (should (= (ende-test--count-matches "Tool summary" (buffer-string)) 1))
               (should-not (string-search "private-" (buffer-string))))
             (should-not (string-search "private-" (buffer-string)))
             (pcase-dolist (`(,tokens ,duration) '(("10001" "250") ("10002" nil)))
               (let ((fence (should (org-find-property ende-chat-context-tokens-before-property tokens))))
                 (should (equal (org-entry-get fence ende-org-duration-property) duration))))
             (should (string-match-p "Old history" (buffer-string)))
             (should (string-match-p "Final answer" (buffer-string))))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-history-prefetch-follows-compaction-and-reader-lifetimes ()
  (dolist (scenario '(ready failed cancelled aborted))
    (ert-info ((symbol-name scenario))
      (ende-test--reset)
      (let* ((ende-auto-compact '(:tokens 1000))
             (ende-llm-function
              (ende-test--fake-llm
               '((:usage (:prompt_tokens 1001) :tool-calls
                  ((:id "work" :name "about_thinking" :arguments "{\"title\":\"Reading\",\"status\":\"Checking\"}")))
                 "Summary" "Done") t))
             (run (symbol-function 'ende-chat--run-history-worker))
             (starts 0) (stops 0) ready fail cancel results)
        (ende-test--with-buffer (concat (ende-test--chat-config-block '((tools read_history)))
                                        "* Topic\nEarlier note\n** Task\nInspect\n")
          (org-mode)
          (ende-test--chat-goto "** Task")
          (cl-letf (((symbol-function 'ende-chat--run-history-worker)
                     (lambda (job pos count callback register &optional preview)
                       (cl-incf starts)
                       (if (or (not preview) (eq scenario 'ready))
                           (funcall run job pos count
                                    (lambda (value error) (funcall callback value error) (setq ready t)) register preview)
                         ;; Hold the preview until a tool adopts it or the job stops.
                         (setq fail (lambda () (funcall register nil) (funcall callback nil "Preview failed")))
                         (funcall register (lambda () (cl-incf stops) (funcall fail)))))))
            (let* ((job (ende-ask (ende-test--request-profile '(:name remote :model "fixture"))))
                   (ende-tools--execution-owner (ende-job-id job)))
              (ende-test--complete-call (ende-test--wait-for (lambda () (car ende-test--calls))))
              (let ((summary (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
                (should (eq (plist-get (plist-get summary :options) :request-phase) 'compact))
                (should (= starts 1))
                (when (eq scenario 'ready) (ende-test--wait-for (lambda () ready)))
                (should-not (ende-chat-history job))
                (if (eq scenario 'aborted)
                    (progn (ende-abort-queue) (should (= stops 1)) (should-not (ende-chat-history job)))
                  (ende-test--complete-call summary)
                  (let ((work (ende-test--wait-for (lambda () (nth 2 ende-test--calls))))
                        (ende-tools--register-cancellation-function (lambda (fn) (setq cancel fn))))
                    (ende-tool-call-async 'read_history '(:id "1") nil nil (lambda (value) (push value results)))
                    (unless (eq scenario 'ready)
                      (should (functionp cancel)) (should-not results)
                      (if (eq scenario 'cancelled) (funcall cancel) (with-temp-buffer (funcall fail))))
                    (ende-test--wait-for (lambda () results))
                    (should-not cancel) (should (length= results 1))
                    (should (= starts (if (eq scenario 'failed) 2 1)))
                    (if (eq scenario 'cancelled)
                        (progn (should (= stops 1)) (should-not (plist-get (car results) :ok)))
                      (should (equal (plist-get (plist-get (car results) :result) :text) "* Topic\nEarlier note\n")))
                    (ende-test--complete-call work)
                    (should (eq (ende-job-state job) 'completed))))))))))))

(ert-deftest ende-test/chat-auto-compaction-after-response-restart ()
  (ende-test--reset)
  (let ((ende-auto-compact '(:percent 80 :fallback-tokens 10000))
        (profile (ende-test--request-profile '(:name remote :model "unknown-capacity")))
        (ende-llm-function (ende-test--fake-llm '(:stall "Retry summary" "Final answer"))))
    (ende-test--with-buffer "* Root\nEarlier context\n** Task\nKeep working\n"
      (org-mode)
      (ende-test--chat-goto "** Task")
      (let* ((job (ende-ask profile))
             (work (car ende-test--calls)))
        (dolist (event '((:type :delta :channel :content :text "discarded-draft")
                         (:type :item :kind tool-call :key (tool-call . 0)
                          :call (:id "discarded-call" :name "about_thinking")
                          :arguments-delta "{\"title\":\"Checking\",\"status\":\"discarded-progress\"}")
                         (:type :response-restarted :text "Retrying")))
          (ende-test--callback work :on-event event))
        (ende-test--callback
         work :on-done
         '(:content "" :usage (:prompt_tokens 10001) :tool-calls
           ((:key (tool-call . 0) :id "accepted-call" :name "about_thinking"
             :arguments "{\"title\":\"Checking\",\"status\":\"Accepted progress\"}"))))
        (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
        (should (= (ende-job-tool-call-count job) 1))
        (should (equal (ende-job-activity-status job) "Accepted progress"))
        (should-not (ende-job-error job))
        (should (eq (ende-job-state job) 'completed))
        (should (equal (mapcar (lambda (call) (plist-get (plist-get call :options) :request-phase))
                               ende-test--calls)
                       '(work compact work)))
        (let* ((continued (plist-get (nth 2 ende-test--calls) :messages))
               (result (cl-find "tool" continued :key #'ende-content-role :test #'equal))
               (first (cl-find 'response (ende-transcript-entries (ende-job-transcript job))
                               :key #'ende-transcript-entry-kind)))
          (should (eq (ende-transcript-entry-status first) 'interrupted))
          (should (equal (plist-get result :tool-call-id) "accepted-call"))
          (should (string-search "Retry summary" (ende-test--chat-context-text continued))))
        (dolist (call (cdr ende-test--calls))
          (should-not (string-search "discarded-" (ende-test--chat-context-text (plist-get call :messages)))))
        (should-not (string-search "discarded-" (buffer-string)))
        (should (string-search "Final answer" (buffer-string)))
        (goto-char (should (org-find-property ende-chat-context-fence-property "t")))
        (should (equal (org-entry-get nil ende-chat-context-tokens-before-property) "10001"))
        (org-narrow-to-subtree)
        (should (string-search "Retry summary" (buffer-string)))))))

(ert-deftest ende-test/chat-interrupted-compaction-retains-recoverable-work ()
  (ende-test--reset)
  (let* ((user-emacs-directory (make-temp-file "ende-compact-recovery-" t))
         (ende-auto-compact '(:tokens 50000))
         (profile (ende-test--request-profile '(:name remote :model "fixture" :context-window 60000)))
         (ende-test--title-prelude t)
         (ende-llm-function
          (ende-test--fake-llm
           '((:tool-calls ((:id "title" :name "generate_title" :arguments "{\"title\":\"Task\"}")))
             (:usage (:prompt_tokens 51000) :tool-calls
              ((:id "work" :name "about_thinking" :arguments "{\"title\":\"Reading\",\"status\":\"Checking\"}")))
             "Retained summary") t)))
    (unwind-protect
        (ende-test--with-buffer
         (concat "* Topic\n" (make-string 30000 ?h) "\n** Question\nOriginal task\n")
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((source (current-buffer))
                (job (ende-ask profile))
                (id (plist-get (ende-job-instruction job) :request-id))
                (checkpoint (symbol-function 'ende-chat--checkpoint-transcript)))
           (ende-test--complete-call (car ende-test--calls))
           (let ((work (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
             (should (eq (plist-get (plist-get work :options) :request-phase) 'work))
             (ende-test--complete-call work))
           (let ((summary (ende-test--wait-for (lambda () (nth 2 ende-test--calls)))))
             (should (eq (plist-get (plist-get summary :options) :request-phase) 'compact))
             (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript)
                        (lambda (current)
                          (funcall checkpoint current)
                          (when (eq (ende-transcript-entry-kind
                                     (car (ende-transcript-tail (ende-job-transcript current)))) 'context-fence)
                            (with-current-buffer source
                              (goto-char (point-max))
                              (insert "My pending reply note\n"))
                            (signal 'quit nil)))))
               (ende-test--complete-call summary)))
           (should (eq (ende-job-state job) 'failed))
           (should (equal (ende-job-error job) '(quit)))
           (should (= (length ende-test--calls) 3))
           (should (ende-chat--request-state-headline (ende-chat--build-document) id "pending"))
           (let ((file (plist-get (ende-job-instruction job) :recovery-file)))
             (pcase-let ((`(,metadata ,transcript) (ende-chat--read-recovery-file file)))
               (should (equal (plist-get metadata :request-id) id))
               (should (string-match-p "Retained summary" transcript)))
             (goto-char (point-max))
             (search-backward "My pending reply note\n")
             (delete-region (point) (point-max))
             (ende-chat--recover-one-file file)
             (should-not (file-exists-p file))
             (should (ende-chat--request-state-headline (ende-chat--build-document) id "failed"))
             (should (= (ende-test--count-matches "Retained summary" (buffer-string)) 1)))))
      (ende-test--reset)
      (delete-directory user-emacs-directory t))))

(ert-deftest ende-test/chat-failed-auto-compaction-after-tool-yield-does-not-resume ()
  (ende-test--reset)
  (let ((ende-auto-compact '(:tokens 6000))
        (profile (ende-test--request-profile '(:name remote :model "fixture" :context-window 100000)))
        (ende-llm-function
         (ende-test--fake-llm '((:usage (:prompt_tokens 8000) :tool-calls
                                ((:id "one" :name "about_thinking" :arguments "{}"))) :error) t)))
    (ende-test--with-buffer (concat "* Root\n" (make-string 18000 ?h) "\n** Task\nKeep working\n")
      (org-mode)
      (ende-test--chat-goto "** Task")
      (let* ((job (ende-ask profile)) (generation (ende-job-execution-generation job)) (clock (float-time)))
        (should (eq (plist-get (plist-get (car ende-test--calls) :options) :request-phase) 'work))
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) clock))
                  ((symbol-function 'ende-tools-call-async)
                   (lambda (_call _config done) (cl-incf clock 0.065) (funcall done "Small result"))))
          (ende-test--complete-call (car ende-test--calls)))
        ;; Initial dispatch may itself have used its turn.  In that case the
        ;; tool continuation runs on the scheduler's already pending timer.
        (let ((next (ende-test--wait-for (lambda () (cadr ende-test--calls))
                                         :description "compaction after tool yield")))
          (should (> (ende-job-execution-generation job) generation))
          (should (eq (plist-get (plist-get next :options) :request-phase) 'compact))
          (should (equal (ende-content-body (car (last (plist-get next :messages) 3))) "Small result"))
          (ende-test--complete-call next))
        (should (eq (ende-job-state job) 'failed))
        (should (eq (ende-error-kind (ende-job-error job)) 'mock))
        (should (= (length ende-test--calls) 2))
        (should-not (org-find-property ende-chat-context-fence-property "t"))))))

(defun ende-test--rebuilt-tool-phase (backend edit)
  "Return the next phase after EDIT to a measured BACKEND conversation."
  (ende-test--reset)
  (let* ((api (if (eq backend 'deepseek) 'openai-chat-completions backend))
         (profile (ende-test--request-profile
                   (list :name 'remote :model "fixture" :api api :output-tokens 1000
                         :reasoning-history-field (when (eq backend 'deepseek) 'reasoning_content))))
         (usage (list (if (eq api 'openai-chat-completions) :prompt_tokens :input_tokens) 20950))
         (ende-tools--registry (list (assq 'about_thinking ende-tools--registry)))
         (ende-auto-compact '(:tokens 20000))
         (ende-llm-function
          (ende-test--fake-llm
           `(,(ende-test--native-tool-result backend)
             (:usage ,usage :tool-calls ((:id "two" :name "about_thinking" :arguments "{}")))
             "Facts so far" "Done") t)))
    (ende-test--with-buffer
        (concat (when (and (eq edit 'reasoning) (eq backend 'deepseek))
                  "#+ENDE_CHAT_STORAGE: expanded\n")
                "* Root\nEarlier facts\n** Task\nKeep working\n* Other root\n")
      (org-mode)
      (ende-test--chat-goto "** Task")
      (cl-letf (((symbol-function 'ende-tools-call-async)
                 (lambda (_call _config done) (funcall done (make-string 300 ?r)))))
        (let* ((job (ende-ask profile)) (index 0)
               (next (lambda () (prog1 (ende-test--wait-for (lambda () (nth index ende-test--calls)))
                                  (cl-incf index)))))
          (ende-test--complete-call (funcall next))
          (let ((measured (funcall next)))
            (should (eq (plist-get (plist-get measured :options) :request-phase) 'work))
            (pcase edit
              ('unrelated (goto-char (point-max)) (insert "Other note\n"))
              ('authored (goto-char (point-min)) (search-forward "Earlier facts") (replace-match "Changed facts"))
              ('reasoning
               (if (eq backend 'deepseek)
                   (progn (ende-chat--materialize-work job)
                          (goto-char (point-min)) (search-forward ende-chat-reasoning-id-property)
                          (org-entry-delete nil ende-chat-reasoning-id-property))
                 (setq-local ende-chat-replay-opaque-reasoning nil))))
            (ende-test--complete-call measured))
          (let* ((call (funcall next)) (phase (plist-get (plist-get call :options) :request-phase)))
            (ende-test--complete-call call)
            (when (eq phase 'compact) (ende-test--complete-call (funcall next)))
            (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
            (should (eq (ende-job-state job) 'completed))
            phase))))))

(ert-deftest ende-test/chat-rebuilt-tool-history-preserves-usage-unless-input-changed ()
  (dolist (backend '(openai-chat-completions deepseek openai-responses anthropic-messages))
    (ert-info ((symbol-name backend))
      (should (eq (ende-test--rebuilt-tool-phase backend 'unrelated) 'compact))
      (should (eq (ende-test--rebuilt-tool-phase backend (if (eq backend 'openai-chat-completions) 'authored 'reasoning))
                  'work)))))

(ert-deftest ende-test/chat-followup-compacts-only-matching-measured-input ()
  (dolist (case '(matching matching-expanded edited missing-usage))
    (ende-test--reset)
    (let* ((profile (ende-test--request-profile '(:model "fixture" :context-window 200000)))
           (ende-tools--registry (list (assq 'about_thinking ende-tools--registry)))
           (ende-auto-compact nil)
           (ende-llm-function
            (ende-test--fake-llm
             '((:content "First answer" :usage (:prompt_tokens 59613 :prompt_tokens_details (:cached_tokens 57344)))
               "Second answer" "Done"))))
      (ende-test--with-buffer (concat (when (eq case 'matching-expanded) "#+ENDE_CHAT_STORAGE: expanded\n")
                                      "* Root\nOriginal text\n" (make-string 210000 ?x) "\n")
        (org-mode)
        (ende-test--chat-goto "* Root")
        (let ((job (ende-ask profile)))
          (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
          (should (eq (ende-job-state job) 'completed)))
        (when (eq case 'edited)
          (goto-char (point-min))
          (search-forward "Original text")
          (replace-match "Revised text"))
        (when (eq case 'missing-usage)
          (goto-char (point-max))
          (insert "\n** Intermediate turn\nQuestion without a usage report\n")
          (org-back-to-heading t)
          (let ((job (ende-ask profile)))
            (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
            (should (eq (ende-job-state job) 'completed))))
        (goto-char (point-max))
        (insert "\n** Follow up\nContinue\n")
        (ende-test--chat-goto "** Follow up")
        (let* ((ende-auto-compact '(:tokens 59000))
               (job (ende-ask profile)))
          (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
          (should (eq (ende-job-state job) 'completed))
          (when (memq case '(matching matching-expanded))
            (should (org-find-property ende-chat-context-fence-property "t"))
            (should (= (ende-test--count-matches "Agent: Provider call" (buffer-string))
                       (if (eq case 'matching-expanded) 2 0))))
          (should (equal (mapcar (lambda (call) (plist-get (plist-get call :options) :request-phase))
                                 ende-test--calls)
                         (pcase case
                           ((or 'matching 'matching-expanded) '(work compact work)) ('edited '(work work))
                           ('missing-usage '(work work work))))))))))

(ert-deftest ende-test/chat-live-context-skips-unrelated-edits-not-active-or-ambiguous-ones ()
  (ende-test--reset)
  (let ((ende-auto-compact '(:tokens 1000000))
        (ende-llm-function (ende-test--fake-llm nil t)))
    (ende-test--with-buffer
        (concat "#+ENDE_CHAT_STORAGE: expanded\n* Earlier\n:PROPERTIES:\n:ENDE_CHAT_ID: other\n:END:\nFirst body\n"
                "* Topic\n** Task\nOriginal question\n* Later\n")
      (org-mode)
      (ende-test--chat-goto "** Task")
      (let* ((job (ende-ask)) (input (plist-get (car ende-test--calls) :messages)))
        (goto-char (point-min)) (search-forward "First body") (insert " updated")
        (goto-char (point-max)) (insert "Another note\n")
        (save-restriction
          (narrow-to-region (line-beginning-position 0) (point-max))
          (let ((start (point-min)))
            (should (eq input (ende-chat--refresh-work-context job input)))
            (should (= (point-min) start))))
        (goto-char (point-min)) (search-forward "Original question")
        (let ((inhibit-modification-hooks t)) (replace-match "Reworded question" t t))
        (let ((updated (ende-chat--refresh-work-context job input)))
          (should (string-search "Reworded question" (ende-test--chat-context-text (cdr updated))))
          (ende-test--chat-goto "* Later") (forward-line)
          (insert ":PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:ende_visibility+: normal\n:END:\n")
          (should (string-search "Invalid ENDE_VISIBILITY on headline: Later"
                                 (error-message-string (should-error (ende-chat-refresh-context job updated)))))
          (org-entry-delete nil "ENDE_VISIBILITY+"))
        (ende-queue-cancel-ids (list (ende-job-id job)))))))

(ert-deftest ende-test/chat-compaction-reuses-only-matching-org-input ()
  (ende-test--reset)
  (let ((ende-auto-compact '(:tokens 1000000))
        (ende-llm-function (ende-test--fake-llm nil t)))
    (ende-test--with-buffer "* Root\n** CHECK Review\n:PROPERTIES:\n:ENDE_CHAT_GENERATED_TITLE: t\n:END:\nOriginal task\n"
     (org-mode)
     (ende-test--chat-goto "** CHECK Review")
     (let* ((job (ende-ask))
            (input (plist-get (car ende-test--calls) :messages))
            (source (buffer-substring-no-properties (point-min) (point-max)))
            (tick (buffer-chars-modified-tick))
            (parse (symbol-function 'org-element-parse-buffer))
            (snapshot
             (cl-letf (((symbol-function 'org-element-parse-buffer)
                        (lambda (&rest args)
                          (when (and (eq (car args) 'element)
                                     (equal source (buffer-substring-no-properties (point-min) (point-max))))
                            (ert-fail "Reparsed the unchanged conversation"))
                          (apply parse args))))
               (ende-chat-compaction-context job input))))
       ;; Only the presentation title is omitted.  A newly recognized TODO
       ;; keyword changes the task sent to the model without any source edit.
       (let ((org-todo-keywords '((sequence "CHECK" "|" "FIN")))) (org-set-regexps-and-options))
       (should (= tick (buffer-chars-modified-tick)))
       (should (string-search "** CHECK " (ende-test--chat-context-text (cdr (ende-chat-refresh-context job input)))))
       (should (string-match-p "compaction sources changed"
                               (error-message-string (should-error (ende-chat-apply-compaction job snapshot "Stale")))))
       (should (equal source (buffer-substring-no-properties (point-min) (point-max))))
       (ende-queue-cancel-ids (list (ende-job-id job)))))))

(ert-deftest ende-test/chat-compaction-rejects-duplicate-identities-in-another-root ()
  (dolist (duplicate '(:question-id :request-id))
    (ende-test--reset)
    (let ((ende-llm-function (ende-test--fake-llm nil t)))
      (ende-test--with-buffer "* Topic\n** Question\nOriginal task\n* Unrelated\n"
       (org-mode)
       (ende-test--chat-goto "** Question")
       (let* ((job (ende-ask))
              (input (plist-get (car ende-test--calls) :messages))
              (snapshot (ende-chat-compaction-context job input))
              (id (plist-get (ende-job-instruction job) duplicate)))
         (ende-test--chat-goto "* Unrelated")
         (org-entry-put nil (if (eq duplicate :request-id) "ENDE_CHAT_REQUEST_ID" "ENDE_CHAT_ID") id)
         (let ((before (buffer-string)))
           (should-error (ende-chat-apply-compaction job snapshot "Summary"))
           (should (equal before (buffer-string)))))))))

(ert-deftest ende-test/chat-compaction-rejects-stale-input-not-unrelated-edits ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-stale-context-" t))
         (user-emacs-directory directory)
         (ende-llm-function (ende-test--fake-llm '("Final answer") t)))
    (unwind-protect
        (ende-test--with-buffer
         "* Root\n** Question\nOriginal task\n* Unrelated\nUnrelated text\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let ((job (ende-ask)))
           (ende-test--wait-for (lambda () ende-test--calls))
           (let* ((input (plist-get (car ende-test--calls) :messages))
                  (snapshot (ende-chat-compaction-context job input)))
             (goto-char (point-min))
             (search-forward "Original task")
             (replace-match "Changed task" t t)
             (let ((before (buffer-string)))
               (should-error (ende-chat-apply-compaction job snapshot "Stale"))
               (should (equal before (buffer-string))))
             (setq snapshot (ende-chat-compaction-context job input))
             (cl-incf (ende-job-execution-generation job))
             (should-error (ende-chat-apply-compaction job snapshot "Old generation"))
             (setq snapshot (ende-chat-compaction-context job input))
             (goto-char (point-max))
             (insert "Unrelated edit\n")
             (should (plist-get snapshot :before-task))
             (should (ende-chat-apply-compaction job snapshot "Current summary"))
             (let* ((document (ende-chat--build-document))
                    (question (ende-chat--find-by-property
                               document ende-chat-id-property
                               (plist-get (ende-job-instruction job) :question-id)))
                    (fence (cl-find-if (lambda (node) (ende-chat--context-fence-p document node))
                                       (ende-chat--document-headlines document))))
               (should (< (org-element-property :begin fence) (org-element-property :begin question))))
             (setq snapshot (ende-chat-compaction-context job input))
             (ende-job-fail job "Cancelled test")
             (should-error (ende-chat-apply-compaction job snapshot "After cancellation")))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-fence-undo-keeps-original-work-and-frontier ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-fence-undo-" t))
         (user-emacs-directory directory)
         (ende-llm-function (ende-test--fake-llm '("Final answer") t)))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nTask\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let ((job (ende-ask)))
           (ende-test--wait-for (lambda () ende-test--calls))
           (ende-chat--record-response job '(:content "Original work") nil)
           (buffer-enable-undo)
           (setq buffer-undo-list nil)
           (ende-chat--insert-context-fence job "Undo this summary")
           (let* ((document (ende-chat--build-document))
                  (id (plist-get (ende-job-instruction job) :request-id))
                  (works (ende-chat--request-work-sections document id)))
             (should (= (length works) 1))
             (ende-test--chat-should-fold-work (car works)))
           (undo-boundary)
           (undo 1)
           (should (string-match-p "Original work" (buffer-string)))
           (should-not (string-match-p "Undo this summary" (buffer-string)))
           (ende-transcript-begin-response (ende-job-transcript job))
           (ende-test--complete-call (car ende-test--calls))
           (ende-test--wait-for (lambda () (eq (ende-job-state job) 'completed)))
           (should (string-match-p "Original work" (buffer-string)))
           (should-not (string-match-p "Undo this summary" (buffer-string)))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-safe-recovery-materializes-matching-request ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-recovery-safe-" t))
         (user-emacs-directory directory)
         (file nil))
    (unwind-protect
        (ende-test--with-buffer
         "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nAsk\n"
         (org-mode)
         (ende-test--chat-goto "** Question")
         (let* ((job (ende-ask))
                (request-id (plist-get (ende-job-instruction job) :request-id)))
           (ende-chat--record-response job '(:content "Recovered turn") nil)
           (ende-transcript-record-context-fence (ende-job-transcript job) "Recovered fence")
           (ende-transcript-begin-response (ende-job-transcript job))
           (ende-chat--record-response job '(:content "After the fence") nil)
           (setq file (plist-get (ende-job-instruction job) :recovery-file))
           (cl-letf (((symbol-function 'completing-read)
                      (lambda (&rest _) file)))
             (ende-chat-recover-work))
           (should (eq (ende-job-state job) 'running))
           (should (string-match-p "Recovered turn" (buffer-string)))
           (should-not (file-exists-p file))
           (let* ((document (ende-chat--build-document))
                  (works (ende-chat--request-work-sections document request-id))
                  (reply (ende-chat--request-state-headline
                          document request-id "failed")))
             (should reply)
             (should (= (length works) 2))
             (mapc #'ende-test--chat-should-fold-work works))
           (ende-job-fail job "test cleanup")))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-recovery-opens-an-unvisited-source-file ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-recovery-unopened-" t))
         (user-emacs-directory directory)
         (source-file (expand-file-name "conversation.org" directory))
         (recovery-directory
          (expand-file-name "ende/chat-recovery/" directory))
         (request-id "unopened-request")
         (question-id "unopened-question")
         (recovery-file
          (expand-file-name (concat request-id ".org") recovery-directory))
         (source-buffer nil)
         (job (ende--make-job
               :type 'chat
               :instruction (list :response-level 2 :question-id question-id
                                  :request-id request-id)))
         (result '(:content "Recovered after restart"))
         (transcript
          (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
            (ende-chat--record-response job result nil (list :normalized result))
            (ende-chat--render-transcript job))))
    (unwind-protect
        (progn
          (make-directory recovery-directory t)
          (with-temp-file source-file
            (insert "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\n:PROPERTIES:\n"
                    ":ENDE_ROLE: user\n"
                    (ende-chat--response-property
                     ende-chat-id-property question-id)
                    ":END:\nAsk\n\n"
                    (ende-chat--placeholder-text 2 question-id request-id)))
          (with-temp-file recovery-file
            (insert "# ENDE_CHAT_RECOVERY: "
                    (prin1-to-string
                     (list :request-id request-id :question-id question-id
                           :source-file source-file))
                    "\n" transcript))
          (should-not (find-buffer-visiting source-file))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) recovery-file)))
            (ende-chat-recover-work))
          (setq source-buffer (find-buffer-visiting source-file))
          (should (buffer-live-p source-buffer))
          (with-current-buffer source-buffer
            (let* ((document (ende-chat--build-document))
                   (reply (ende-chat--request-state-headline
                           document request-id "failed")))
              (should reply)
              (should (string-match-p "Recovered after restart"
                                      (buffer-string)))
              (should (buffer-modified-p))))
          (should-not (file-exists-p recovery-file)))
      (when (buffer-live-p source-buffer)
        (kill-buffer source-buffer))
      (delete-directory directory t))))


(ert-deftest ende-test/chat-persistence-failure-restores-the-pending-slot ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
    (ende-test--with-buffer
     "* Root\n** Question\nAsk\n"
     (org-mode)
     (ende-test--chat-goto "** Question")
     (let* ((job (ende-ask))
            (instruction (ende-job-instruction job))
            (target-marker (ende-target-cursor-marker (ende-job-target job)))
            (position (marker-position target-marker))
            (before (buffer-string))
            (response (ende-chat--assistant-text
                       2 (plist-get instruction :question-id)
                       (plist-get instruction :request-id) ""
                       '(:content "Generated answer"))))
       (cl-letf (((symbol-function 'ende-chat--hide-control-drawers-in-tree)
                  (lambda (&rest _arguments)
                    (error "Injected drawer-folding failure"))))
         (should (equal (error-message-string (should-error (ende-chat--commit-transcript job response)))
                        "Injected drawer-folding failure")))
       (should (equal before (buffer-string)))
       (should (= position (marker-position target-marker)))
       (should (ende-chat--resolve-request-destination job))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'completed))))))



(ert-deftest ende-test/chat-request-markers-are-released-on-settlement ()
  (dolist (outcome '(completed failed cancelled))
    (ende-test--reset)
    (let ((ende-llm-function (ende-test--fake-llm '("Answer") t)))
      (ende-test--with-buffer
       "* Root\n** Question\nAsk\n"
       (org-mode)
       (ende-test--chat-goto "** Question")
       (let* ((job (ende-ask))
              (question-marker
               (plist-get (ende-job-instruction job) :question-marker)))
         (should (eq (marker-buffer question-marker) (current-buffer)))
         (pcase outcome
           ('completed (ende-test--complete-call (car ende-test--calls)))
           ('failed (ende-job-fail job "Injected failure"))
           ('cancelled (ende-abort-queue)))
         (should (eq (ende-job-state job) outcome))
         (should-not (marker-buffer question-marker))
         (should-not (plist-get (ende-job-instruction job)
				:question-marker)))))))



(ert-deftest ende-test/chat-compaction-preserves-instructions-and-org-layout ()
  (dolist (level '(2 4))
    (dolist (input '(("" "")
                     ("" "Keep the decisions.")
                     ("My summary" "")
                     ("My summary" "Keep the decisions.")
                     ("" "" "A note added during generation.")))
      (ende-test--reset)
      (let* ((title (nth 0 input))
             (body (nth 1 input))
             (late-note (nth 2 input))
             (ende-chat-compact-instruction "Keep the essentials.")
             (ende-auto-compact nil)
             (ende-agent-auto-compact nil)
             (ende-llm-function
              (ende-test--fake-llm
               '((:content "* Facts\nSummary" :reported-model "compact-model"
			   :thinking "Plan"
                   :usage (:input_tokens 17 :output_tokens 9
                           :input_tokens_details (:cached_tokens 4)))) t)))
        (ende-test--with-buffer "* Topic\nEarlier conversation\n"
				(org-mode)
				(goto-char (point-max))
				(cl-loop for depth from 2 below level
					 do (insert (make-string depth ?*) " Ancestor\n"))
				(let ((start (point)))
				  (insert (make-string level ?*) " " title "\n" body "\n"
					  (make-string level ?*) " Next\nContinue\n")
				  (goto-char start)
				  (let* ((job (ende-compact (ende-test--request-profile
                                                          '(:name local :model "requested-model" :context-window 128))))
					 (question-id (plist-get (ende-job-instruction job) :question-id))
					 (call (car ende-test--calls))
					 (messages (plist-get call :messages)))
				    (should (eq (ende-job-state job) 'running))
				    (should (string-match-p
					     (regexp-quote (if (string-empty-p body)
							       ende-chat-compact-instruction body))
					     (ende-content-body (car (last messages 2)))))
				    (should-not (string-match-p "ENDE_CHAT_TITLE" (cdar messages)))
				    (when (and (not (string-empty-p title))
					       (string-empty-p body))
				      (should-not (string-match-p (regexp-quote title)
								  (ende-content-body (car (last messages 2))))))
				    (when late-note
				      (org-end-of-meta-data t)
				      (insert late-note "\n"))
				    (ende-test--complete-call call)
				    (should (eq (ende-job-state job) 'completed))
				    (let* ((document (ende-chat--build-document))
					   (question (ende-chat--find-by-property
						      document ende-chat-id-property question-id))
					   (fence (ende-chat--find-by-property
						   document ende-chat-request-id-property
						   (plist-get (ende-job-instruction job) :request-id)))
					   (reasoning (ende-chat--find-by-property
						       document ende-chat-reasoning-for-property
						       (plist-get (ende-job-instruction job)
								  :request-id))))
				      (should (ende-chat--context-fence-p document fence))
                                      (should-not (ende-test--chat-headline-property
                                                   fence ende-chat-context-tokens-before-property))
				      (should (= (org-element-property :level fence) level))
				      (should (equal (org-element-property :raw-value fence)
						     "Agent: Context Fence"))
				      (should (eq (ende-chat--parent document reasoning) fence))
				      (should (= (org-element-property :level reasoning) (1+ level)))
				      (should-not (ende-chat--context-fence-p document reasoning))
                                      (dolist (section (list fence reasoning))
                                        (dolist (field `((,ende-chat-model-property . "compact-model")
                                                         (,ende-chat-input-tokens-property . "17")
                                                         (,ende-chat-output-tokens-property . "9")
                                                         (,ende-chat-cached-tokens-property . "4")))
                                          (should (equal (ende-test--chat-headline-property
                                                          section (car field))
                                                         (cdr field)))))
				      (if (and (string-empty-p title) (string-empty-p body)
					       (not late-note))
					  (should-not question)
					(should question)
					(should (equal (org-element-property :raw-value question)
						       (if (string-empty-p title)
							   "User: Context Fence Instructions" title)))
					(should (equal (ende-chat--property document question :visibility)
						       "hidden"))
					(should (= (org-element-property :end question)
						   (org-element-property :begin fence)))
					(should (string-match-p (regexp-quote (or late-note body))
								(buffer-string))))
				      (should-not (string-match-p "Ignore this title" (buffer-string)))
				      (should (cl-every #'ende-test--chat-control-drawer-hidden-p
							(ende-test--chat-control-drawers))))
				    (ende-test--chat-goto (concat (make-string level ?*) " Next"))
				    (let ((ende-chat-include-reasoning nil))
				      (should
				       (equal (ende-test--chat-context-headings
					       (ende-chat-context-at-point))
					      '("Agent: Context Fence" "Facts" "Next")))))))))))



(ert-deftest ende-test/chat-compaction-rejects-an-edited-destination ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Summary") t)))
    (ende-test--with-buffer
     "* Topic\nHistory\n** Instructions\nKeep decisions\n** Next\nContinue\n"
     (org-mode)
     (ende-test--chat-goto "** Instructions")
     (let ((job (ende-compact)))
       (pcase-let ((`(,_document ,destination)
                    (ende-chat--resolve-request-destination job)))
         (goto-char (org-element-property :begin destination))
         (org-edit-headline "Moved context fence"))
       (ende-test--complete-call (car ende-test--calls))
       (should (eq (ende-job-state job) 'failed))
       (should (string-match-p "Moved context fence" (buffer-string)))
       (should-not (string-match-p "Summary" (buffer-string)))
       (should (string-match-p "destination was edited or moved"
                               (buffer-string)))))))


(ert-deftest ende-test/chat-compaction-and-asks-share-live-context ()
  (ende-test--reset)
  (let ((ende-custom-providers (ende-test--custom-profile 'local :parallel t :max-concurrency 2))
        (ende-llm-function
         (ende-test--fake-llm
          '("First summary" "New answer" "Second summary" "Final answer"
            "Third summary") t)))
    (ende-test--with-buffer
     (concat "* Topic\nOriginal history\n"
	     "** First compaction\nKeep decisions\n"
	     "** Follow up\nNew question\n"
	     "** Second compaction\nKeep commands\n"
	     "** Final question\nContinue\n")
     (org-mode)
     (ende-test--chat-goto "** First compaction")
     (let ((first (ende-compact)))
       (ende-test--chat-goto "** Follow up")
       (let ((ask (ende-ask)))
         (should (eq (ende-job-state ask) 'queued))
         (ende-test--complete-call (nth 0 ende-test--calls))
         (should (eq (ende-job-state first) 'completed))
         (ende-test--wait-for (lambda () (>= (length ende-test--calls) 2)))
         (should (eq (ende-job-state ask) 'running))
         (let ((prompt (ende-test--chat-context-text
                        (plist-get (nth 1 ende-test--calls) :messages))))
           (should (string-match-p "First summary" prompt))
           (should-not (string-match-p "Original history" prompt))
           (should-not (string-match-p "Keep decisions" prompt)))
         (ende-test--chat-goto "** Second compaction")
         (let ((second (ende-compact)))
           (should (eq (ende-job-state second) 'queued))
           (ende-test--chat-goto "** Follow up")
           (org-end-of-meta-data t)
           (insert "Latest detail\n")
           (ende-test--complete-call (nth 1 ende-test--calls))
           (ende-test--wait-for (lambda () (>= (length ende-test--calls) 3)))
           (should (eq (ende-job-state second) 'running))
           (let ((prompt (ende-test--chat-context-text
                          (plist-get (nth 2 ende-test--calls) :messages))))
             (dolist (text '("First summary" "New answer" "Latest detail"
                             "Keep commands"))
	       (should (string-match-p text prompt)))
             (should-not (string-match-p "Original history" prompt)))
           (ende-test--chat-goto "** Final question")
           (let ((final (ende-ask)))
             (should (eq (ende-job-state final) 'queued))
             (ende-test--complete-call (nth 2 ende-test--calls))
             (ende-test--wait-for (lambda () (>= (length ende-test--calls) 4)))
             (let ((prompt (ende-test--chat-context-text
                            (plist-get (nth 3 ende-test--calls) :messages))))
	       (should (string-match-p "Second summary" prompt))
	       (dolist (text '("First summary" "New answer" "Latest detail"
			       "Keep commands" "Original history"))
                 (should-not (string-match-p text prompt))))
             (ende-test--complete-call (nth 3 ende-test--calls))
             (should (eq (ende-job-state final) 'completed)))
           ;; Compacting an existing fence summarizes its result, not its
           ;; archived instructions or the conversation after it.
           (let* ((document (ende-chat--build-document))
                  (fence (ende-chat--find-by-property
                          document ende-chat-request-id-property
                          (plist-get (ende-job-instruction second) :request-id))))
             (goto-char (org-element-property :begin fence))
             (let ((third (ende-compact)))
               (ende-test--wait-for (lambda () (>= (length ende-test--calls) 5)))
	       (should
                (equal (ende-test--chat-context-headings
                        (butlast (cdr (plist-get (nth 4 ende-test--calls)
                                                 :messages)) 2))
		       '("Agent: Context Fence")))
	       (ende-test--complete-call (nth 4 ende-test--calls))
	       (should (eq (ende-job-state third) 'completed)))))))
     ;; A fresh buffer reconstructs the same context using only durable Org.
     (let ((text (buffer-string)))
       (with-temp-buffer
         (org-mode)
         (insert text)
         (ende-test--chat-goto "** Final question")
         (let* ((messages (ende-chat-context-at-point))
                (context (ende-test--chat-context-text messages)))
           (should (equal (ende-test--chat-context-headings messages)
                          '("Agent: Context Fence" "Final question")))
           (should (string-match-p "Third summary" context))
           (should-not (string-match-p "Second summary" context))))))))



(ert-deftest ende-test/chat-compaction-failures-leave-history-usable ()
  (dolist (outcome '(:error :empty :incomplete :tools :cancelled :deleted))
    (ende-test--reset)
    (let ((ende-llm-function
           (ende-test--fake-llm
            (list (pcase outcome
                    (:error :error)
                    (:empty "")
                    (:incomplete '(:content "Partial summary" :finish-reason "length"))
                    (:tools '(:content "Unsafe summary" :tool-calls ((:name "about_thinking"))))
                    (_ "Summary"))) t)))
      (ende-test--with-buffer
       "* Topic\nOriginal history\n** Instructions\nKeep decisions\n** Next\nAsk\n"
       (org-mode)
       (ende-test--chat-goto "** Instructions")
       (let ((job (ende-compact)))
         (pcase outcome
           (:cancelled (ende-abort-queue))
           (:deleted
            (pcase-let ((`(,_document ,headline) (ende-chat--resolve-request-destination job)))
              (delete-region (org-element-property :begin headline)
                             (org-element-property :end headline)))))
         (ende-test--complete-call (car ende-test--calls))
         (should (eq (ende-job-state job)
                     (if (eq outcome :cancelled) 'cancelled 'failed)))
         (should (string-match-p "Keep decisions" (buffer-string)))
         (let ((document (ende-chat--build-document)))
           (should-not
            (cl-some (lambda (headline)
		       (ende-chat--context-fence-p document headline))
                     (ende-chat--document-headlines document))))
         (ende-test--chat-goto "** Next")
         (let* ((messages (ende-chat-context-at-point))
                (context (ende-test--chat-context-text messages)))
           (should (equal (ende-test--chat-context-headings messages)
                          '("Topic" "Next")))
           (should (string-match-p "Original history" context))
           (should-not (string-match-p "Keep decisions" context))))))))



(ert-deftest ende-test/chat-compaction-supports-queued-repeats ()
  (dolist (body '("" "Keep the decisions"))
    (ende-test--reset)
    (let ((ende-llm-function
           (ende-test--fake-llm '("First summary" "Second summary") t)))
      (ende-test--with-buffer
       (concat "* Topic\nOriginal history\n** \n" body "\n** Next\nContinue\n")
       (org-mode)
       (ende-test--chat-goto "** ")
       (let ((first (ende-compact))
             (second (ende-compact)))
         (should (eq (ende-job-state second) 'queued))
         (ende-test--complete-call (nth 0 ende-test--calls))
         (should (eq (ende-job-state first) 'completed))
         ;; The bounded scheduler can yield after starting the first job.
         (ende-test--wait-for (lambda () (not (eq (ende-job-state second) 'queued))))
         (should (eq (ende-job-state second) 'running))
         (let ((context (ende-test--chat-context-text
                         (plist-get (nth 1 ende-test--calls) :messages))))
           (should (string-match-p "First summary" context))
           (should-not (string-match-p "Original history" context)))
         (ende-test--complete-call (nth 1 ende-test--calls))
         (should (eq (ende-job-state second) 'completed))
         (ende-test--chat-goto "** Next")
         (let* ((messages (ende-chat-context-at-point))
                (context (ende-test--chat-context-text messages)))
           (should (equal (ende-test--chat-context-headings messages)
                          '("Agent: Context Fence" "Next")))
           (should (string-match-p "Second summary" context))
           (should-not (string-match-p "First summary" context)))
         (if (string-empty-p body)
             (should-not (string-match-p "^\\*\\* *$" (buffer-string)))
           (should (string-match-p body (buffer-string)))))))))



(ert-deftest ende-test/chat-ask-marks-question-and-retries-without-sent-state ()
  (ende-test--reset)
  (let ((ende-llm-function
         (ende-test--fake-llm
          '((:content "First answer" :thinking "First plan")
            (:content "Second answer" :thinking "Second plan")))))
    (ende-test--with-buffer "#+ENDE_CHAT_STORAGE: expanded\n* Root\n** Question\nAsk again\n"
			    (org-mode)
			    (ende-test--chat-goto "** Question")
                            (let ((first (ende-ask)) (second (ende-ask)))
                              (ende-test--wait-for
                               (lambda () (and (ende-job-terminal-p first)
                                               (ende-job-terminal-p second))) :timeout 2))
			    (should (= (ende-test--chat-response-count) 2))
			    (should (= (length (ende-test--chat-reasoning-headlines)) 2))
			    (should (equal (org-entry-get nil ende-chat-role-property)
					   "user"))
			    (should (< (string-match-p "First answer" (buffer-string))
				       (string-match-p "Second answer" (buffer-string))))
			    (let* ((document (ende-chat--build-document))
				   (headlines (ende-chat--document-headlines document))
				   (reasoning
				    (cl-remove-if-not
				     (lambda (headline)
				       (string= (org-element-property :raw-value headline)
						"Agent: Reasoning"))
				     headlines))
				   (replies
				    (cl-remove-if-not
				     (lambda (headline)
				       (string= (org-element-property :raw-value headline)
						"Agent: Reply"))
				     headlines)))
			      (should (< (org-element-property :begin (nth 0 reasoning))
					 (org-element-property :begin (nth 0 replies))))
			      (should (< (org-element-property :begin (nth 0 replies))
					 (org-element-property :begin (nth 1 reasoning))))
			      (should (< (org-element-property :begin (nth 1 reasoning))
					 (org-element-property :begin (nth 1 replies))))
			      (dolist (pair (cl-mapcar #'cons reasoning replies))
				(let ((request-id
				       (ende-chat--property document (cdr pair) :request-id)))
				  (should (equal (ende-chat--property document (car pair)
								      :reasoning-for)
						 request-id))
				  (should (equal
                                           (cl-remove-if-not
                                            (lambda (reply)
                                              (equal (ende-chat--property
                                                      document reply :request-id)
                                                     request-id))
                                            replies)
                                           (list (cdr pair)))))))
			    (should-not (cl-some #'ende-review-overlay-p
						 (overlays-in (point-min) (point-max)))))))



(ert-deftest ende-test/chat-failure-keeps-question-and-reserves-slot ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(:error))))
    (ende-test--with-buffer "* Root\n** Question\nOriginal text\n"
      (org-mode)
      (ende-test--chat-goto "** Question")
      (let ((job (ende-ask)))
        (should (eq (ende-job-state job) 'failed)))
      (should (string-match-p "Original text" (buffer-string)))
      (should (string-match-p ":ENDE_CHAT_STATE: failed" (buffer-string)))
      (should-not (string-match-p ":ENDE_VISIBILITY: hidden" (buffer-string)))
      (goto-char (point-max))
      (insert "\n** Follow up\nContinue\n")
      (should (string-match-p "mock failure"
                              (ende-test--chat-context-text
                               (ende-chat-context-at-point)))))))



(ert-deftest ende-test/chat-queued-context-is-built-at-dispatch-and-hides-placeholders ()
  (ende-test--reset)
  (let ((ende-custom-providers (ende-test--custom-profile 'local :parallel t :max-concurrency 2))
        (ende-llm-function (ende-test--fake-llm '("First" "Second") t)))
    (ende-test--with-buffer "* Root\n** Question\nAsk\n"
			    (org-mode)
			    (ende-test--chat-goto "** Question")
			    (let ((point-before (copy-marker (point))))
			      (setq ende--queue-suspended t)
			      (let ((first (ende-ask))
				    (second (ende-ask)))
				(should (= (point) point-before))
				(let ((drawers (ende-test--chat-control-drawers)))
				  (should (= (length drawers) 4))
				  (should (cl-every #'ende-test--chat-control-drawer-hidden-p
						    drawers)))
				(let ((headlines (ende-test--chat-response-headlines)))
				  (should (= (length headlines) 2))
				  (should (cl-every #'ende-test--chat-response-has-separator-p
						    headlines))
				  (dolist (job (list first second))
				    (should
				     (cl-some
				      (lambda (headline)
					(= (overlay-start (ende-job-overlay job))
					   (1- (org-element-property :begin headline))))
				      headlines))))
				(setq ende--queue-suspended nil)
				(ende-process-next)
				(should (= (length ende-test--calls) 2))
				(dolist (messages ende-test--prompts)
				  (let ((users (mapcar #'cdr
						       (cl-remove-if-not
							(lambda (message)
							  (equal (car message) "user"))
							messages))))
				    (should (cl-every
					     (lambda (text)
					       (and (not (string-match-p "ENDE_CHAT_STATE" text))
						    (not (string-match-p "Agent: Reply" text))))
					     users))))
				(ende-test--complete-call (nth 1 ende-test--calls))
				(should (eq (ende-job-state second) 'completed))
				(should (eq (ende-job-state first) 'running))
				(should (string-match-p "Second" (buffer-string)))
				(should (cl-every #'ende-test--chat-control-drawer-hidden-p
						  (ende-test--chat-control-drawers)))
				(should (string-match-p "ENDE_CHAT_STATE: pending" (buffer-string)))
				(ende-test--complete-call (nth 0 ende-test--calls))
				(should (eq (ende-job-state first) 'completed))
				(should (< (string-match-p "First" (buffer-string))
					   (string-match-p "Second" (buffer-string))))
				(should (cl-every #'ende-test--chat-control-drawer-hidden-p
						  (ende-test--chat-control-drawers)))
				(should (cl-every #'ende-test--chat-response-has-separator-p
						  (ende-test--chat-response-headlines))))))))



(ert-deftest ende-test/chat-preserves-point-through-async-lifecycle ()
  (dolist (response '("Answer" :error))
    (ende-test--reset)
    (let ((ende-llm-function (ende-test--fake-llm (list response) t)))
      (ende-test--with-buffer
       "* Root\n** Question\nAsk\n** Work\nKeep editing\n"
       (org-mode)
       (ende-test--chat-goto "** Question")
       (let ((question-point (copy-marker (point))))
         (setq ende--queue-suspended t)
         (let ((job (ende-ask)))
           (should (= (point) question-point))
           (setq ende--queue-suspended nil)
           (ende-process-next)
           (goto-char (point-min))
           (search-forward "Keep editing")
           (let ((line (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
                 (column (current-column)))
             (ende-test--complete-call (car ende-test--calls))
             (should (equal line
                            (buffer-substring-no-properties
                             (line-beginning-position)
                             (line-end-position))))
             (should (= column (current-column)))
             (should (eq (ende-job-state job)
                         (if (eq response :error) 'failed 'completed))))))))))



(ert-deftest ende-test/chat-ask-promotes-the-selected-headline-to-user ()
  (dolist (local-role '(nil "assistant"))
    (ende-test--reset)
    (let ((ende-llm-function (ende-test--fake-llm '("Answer"))))
      (ende-test--with-buffer
       (concat "* Root\n"
	       "** Agent: Reply\n"
	       ":PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n"
	       "Prior assistant answer.\n"
	       "*** Follow-up\n"
	       (if local-role
                   (format ":PROPERTIES:\n:ENDE_ROLE: %s\n:END:\n"
                           local-role)
                 "")
	       "Question from this node.\n")
       (org-mode)
       (ende-test--chat-goto "*** Follow-up")
       (let* ((job (ende-ask))
              (document (ende-chat--build-document))
              (question
	       (ende-chat--find-by-property
                document ende-chat-id-property
                (plist-get (ende-job-instruction job) :question-id)))
              (parent (ende-chat--parent document question))
              (messages (plist-get (car ende-test--calls) :messages))
              (assistant-text
	       (mapconcat
                (lambda (message)
                  (if (equal (car message) "assistant")
                      (cdr message)
                    ""))
                messages "\n"))
              (final-message (cl-find "user" (reverse messages) :key #'ende-content-role :test #'equal)))
         (should (eq (ende-job-state job) 'completed))
         (should (equal (ende-chat--property document question :role)
                        "user"))
         (should (equal (ende-chat--property document parent :role)
                        "assistant"))
         (should-not (ende-chat--property document question :visibility))
         (should (string-match-p "Prior assistant answer" assistant-text))
         (should-not (string-match-p "Question from this node" assistant-text))
         (should (equal (car final-message) "user"))
         (should (string-match-p "Question from this node"
                                 (cdr final-message))))))))



(ert-deftest ende-test/chat-generated-ownership-protects-submission ()
  (ende-test--reset)
  (let ((ende-llm-function
         (ende-test--fake-llm '("Answer"))))
    (with-temp-buffer
      (org-mode)
      (let ((job (ende--make-job
                  :type 'chat
                  :instruction '(:response-level 2 :question-id "original-question"
                                 :request-id "original-request")))
            (work '(:content "Working.\n**** Work detail\nGenerated detail."))
            (reply '(:content "Answer.\n*** Reply detail\nGenerated detail.")))
        (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
          (ende-chat--record-response job work nil (list :normalized work))
          (ende-transcript-begin-response (ende-job-transcript job))
          (ende-chat--record-response job reply nil (list :normalized reply) t))
        (insert "* Root\n** Original question\nAsk.\n"
                (ende-chat--render-transcript job)
                "** \nA new question.\n"))
      (ende-test--chat-goto "** Agent: Work")
      (org-entry-delete nil ende-chat-state-property)
      (ende-test--chat-goto "*** Reply detail")
      (org-entry-put nil ende-chat-role-property "user")
      (dolist (heading '("** Agent: Work" "*** Agent: Reply"
                         "**** Work detail" "** Agent: Reply"
                         "*** Reply detail"))
        (ende-test--chat-goto heading)
        (set-buffer-modified-p nil)
        (let ((before (buffer-string))
              (next-id ende-chat--next-id))
          (let ((failure (should-error (ende-ask) :type 'user-error)))
            (should (string-match-p "same heading level (2)"
                                    (error-message-string failure))))
          (should (equal before (buffer-string)))
          (should-not (buffer-modified-p))
          (should (= next-id ende-chat--next-id))
          (should-not ende-queue)
          (should-not (ende-running-jobs))
          (should-not ende-test--calls)))
      (ende-test--chat-goto "** Agent: Reply")
      (org-edit-headline "Renamed output")
      (let ((before (buffer-string)))
        (should-error (ende-ask) :type 'user-error)
        (should (equal before (buffer-string))))
      (org-edit-headline "Agent: Reply")
      (ende-test--chat-goto "** ")
      (let ((job (ende-ask)))
        (should (eq (ende-job-state job) 'completed))
        (should (= (length ende-test--calls) 1)))
      (goto-char (point-max))
      (insert "** Queued question\nMoved before dispatch.\n")
      (ende-test--chat-goto "** Queued question")
      (let* ((ende--queue-suspended t)
             (job (ende-ask)))
        (org-demote-subtree)
        (let ((ende--queue-suspended nil))
          (ende-process-next)
          (ende-test--wait-for (lambda () (not (ende-job-live-p job)))))
        (should (eq (ende-job-state job) 'failed))
        (should (= (length ende-test--calls) 1))))))

(ert-deftest ende-test/chat-ask-rejects-hidden-nodes-and-reasoning-roots ()
  (dolist (property
           '(":ENDE_VISIBILITY: hidden"
             ":ENDE_VISIBILITY: reasoning"))
    (ende-test--reset)
    (ende-test--with-buffer
     (format "* Root\n** Question\n:PROPERTIES:\n%s\n:END:\nAsk\n"
	     property)
     (org-mode)
     (ende-test--chat-goto "** Question")
     (should-error (ende-ask) :type 'user-error))))

(provide 'ende-chat-actions-test)

;;; ende-chat-actions-test.el ends here
