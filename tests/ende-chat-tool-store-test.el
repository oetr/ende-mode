;;; ende-chat-tool-store-test.el --- External chat tool history tests -*- lexical-binding: t; -*-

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

;; Tests for external chat tool history.

;;; Code:

(require 'ert)
(require 'org-colview)
(require 'ende)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)

(ert-deftest ende-test/evidence-selects-only-numbered-headers ()
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "chat.sqlite" root))
           (id (plist-get (ende-tool-store-create-execution "call" "read_file" "{}" file) :execution-id)))
      (ende-tool-store-store-result id "call" "frozen" file nil "turn" nil nil
                                   '(:completed 1 :elapsed "+1s" :description "file"))
      (cl-flet ((item () (ende-evidence-stored-item id "turn" "read_file" file)))
        (should (equal (ende-evidence-item-id (item)) "1"))
        (dolist (patch '("{\"evidence\":{\"id\":null}}" "{\"evidence\":{\"id\":\"e-obsolete\"}}"))
          (ende-tool-store--call-with-database
           t (lambda (db)
               (sqlite-execute db "UPDATE tool_headers SET header=json_patch(header,?) WHERE execution_id=?"
                               (vector patch id))) file)
          (should-not (item)))))))

(ert-deftest ende-test/evidence-advertises-exact-streams-and-corrects-invalid-selections ()
  (ende-test--with-capture-job (owner)
    (let* ((body "{\"stdout\":\"雪\"}")
           (call (ende-agent--startup-call owner '(:name "run_host_command" :arguments "{}")))
           (plain (plist-get call :evidence-id)))
      (ende-agent--startup-observation owner call body)
      (let* ((capture (ende-evidence-register owner '(("stdout" "ok" t) ("stderr" ""))))
             (items (plist-get (ende-evidence--list-tool nil nil) :items))
             (handoff (ende-evidence-catalog (ende-evidence-resolve owner (list plain capture))))
             (wrong (ende-tool-call 'read_evidence (list :id plain :stream "stdout")))
             (missing (ende-tool-call 'read_evidence (list :id capture))))
        (should (equal (plist-get (aref items 1) :streams) (vector (list :name "result" :length (length body) :clipped nil))))
        (should-not (string-search "雪" (json-encode items)))
        (should (string-search "stream=result" handoff))
        (should (string-match-p "stream=stdout .*clipped" handoff))
        (should (string-search "stream=stderr" handoff))
        (should-not (plist-get wrong :ok))
        (should (string-search "result" (plist-get wrong :error)))
        (should (equal (plist-get (ende-evidence--read-tool (list :id plain) nil) :content) body))
        (should-not (plist-get missing :ok))
        (dolist (name '("stdout" "stderr")) (should (string-search name (plist-get missing :error))))))))

(ert-deftest ende-test/evidence-handoff-reads-only-bounded-unscheduled-windows ()
  (let* ((body (concat "雪\nTask: not a task\0" (make-string 5000 ?x)))
         (reads nil)
         (item (ende-evidence--item
                :id "1" :tool "build" :elapsed "+1s" :description ""
                :streams (list '("log" 100000 t) (list "out" (length body) nil) '("err" 4 nil))
                :read (lambda (name start count)
                        (push (list name start count) reads)
                        (substring body start (+ start count)))))
         (startup '((:name "read_evidence" :arguments "{\"id\":\"1\",\"stream\":\"err\"}")))
         (handoff (ende-evidence-catalog (list item) startup)))
    (should (equal reads '(("out" 0 1024))))
    (should (string-search "stream=log length=100000 clipped" handoff))
    (should (string-search "stream=err length=4" handoff))
    (should-not (string-match-p "^Task:" handoff))
    (should (string-match "next_start=\\([0-9]+\\) content=\\(.*\\)$" handoff))
    (let ((next (string-to-number (match-string 1 handoff)))
          (prefix (json-parse-string (match-string 2 handoff))))
      (should (equal prefix (substring body 0 next)))
      (should (= next 1024)))))

(ert-deftest ende-test/evidence-browses-granted-stored-streams-in-bounded-windows ()
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "events.sqlite" root)) (name "read_buffer")
           (id (plist-get (ende-tool-store-create-execution "read" name "{}" file) :execution-id))
           (body (concat "12345雪\0needle" (make-string 5000 ?雪)))
           (evidence (list :completed 2.0 :elapsed "+1s" :description "buffer:1" :capture (list (list "out" body t))))
           (window (symbol-function 'ende-tool-store--text-window)) reads)
      (ende-tool-store-store-result id "read" "receipt" file nil "turn" nil nil evidence)
      (ende-test--with-capture-job (reader)
        (cl-letf (((symbol-function 'ende-tool-store--text-window)
                   (lambda (db id kind path start count &rest selection)
                     (push count reads)
                     (apply window db id kind path start count selection))))
          (let* ((item (ende-evidence-stored-item id "turn" name file)) (public (ende-evidence-item-id item))
                 (search '(:scope "attached" :query "needle" :search_in "streams"))
                 (ende-tools--scan-chars 5) (ende-tools-max-browse-output-bytes 450))
            (should-error (ende-evidence--read-tool (list :id public) nil))
            (setf (plist-get (ende-job-instruction reader) :assigned-evidence) (list item))
            (let ((rows (plist-get (ende-evidence--list-tool '(:scope "attached") nil) :items)))
              (should (equal (plist-get (aref rows 0) :id) public))
              (should-not reads))
            (let* ((miss (ende-evidence--list-tool search nil)) (resume (plist-get miss :next_cursor))
                   (row (aref (plist-get (ende-evidence--list-tool (append search (list :cursor resume)) nil) :items) 0)))
              (should (equal (plist-get miss :items) [])) (should resume)
              (should (equal (plist-get row :match) '(:stream "out" :offset 7)))
              (should (<= (apply #'max reads) 10)))
            (let ((excerpt (ende-evidence--read-tool (list :id public :start 5 :count 200) nil)))
              (should (equal (plist-get excerpt :content) (substring body 5 (plist-get excerpt :next_start))))
              (should (string-prefix-p "雪\0needle" (plist-get excerpt :content)))
              (should (< (plist-get excerpt :next_start) 205))
              (should (<= (ende-tools--browse-response-bytes 'read_evidence excerpt) 450))
              (should (<= (apply #'max reads) 200)))))))))

(ert-deftest ende-test/evidence-numbers-private-calls-in-the-pinned-family-store ()
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "family.sqlite" root)) (ende-tool-store-file (expand-file-name "other.sqlite" root))
           (chat (ende--make-job :type 'chat :instruction (list :tool-store-file file))) (family (ende--make-job-family :root chat))
           (stored (plist-get (ende-tool-store-create-execution "read" "read_file" "{}" file) :execution-id)))
      (ende-tool-store-store-result stored "read" "shared" file nil "turn" nil nil '(:completed 1 :elapsed "+1s" :description "file"))
      (let ((grant (list (ende-evidence-stored-item stored "turn" "read_file" file))))
        (ende-test--with-capture-job (first)
          (setf (ende-job-family first) family (plist-get (ende-job-instruction first) :assigned-evidence) grant)
          (let ((call (car (ende-agent--prepare-calls first '((:id "private" :name "read_file" :arguments "{}")) nil))))
            (ende-agent--tool-result-message first call "first only"))
          (ende-test--with-capture-job (second 54)
            (setf (ende-job-family second) family (plist-get (ende-job-instruction second) :assigned-evidence) grant)
            (let ((call (ende-agent--startup-call second '(:name "read_file" :arguments "{}"))))
              (ende-agent--startup-observation second call "second only"))
            (cl-letf (((symbol-function 'ende-tool-store--initialize) (lambda (&rest _) (ert-fail "Read allocated a number"))))
              (should (equal (mapcar #'ende-evidence-item-id (ende-evidence-owned-items first)) '("2")))
              (should (equal (mapcar #'ende-evidence-item-id (ende-evidence-owned-items second)) '("3")))
              (should (equal (plist-get (ende-evidence--read-tool '(:id "1") nil) :content) "shared"))
              (should (equal (plist-get (ende-evidence--read-tool '(:id "3") nil) :content) "second only"))
              (should-error (ende-evidence--read-tool '(:id "2") nil))
              (should-error (ende-evidence-resolve second '("1")))
              (should (equal (plist-get (ende-test--read-capture first "2") :content) "first only"))))))
      (should (equal (plist-get (ende-tool-store-create-execution "another" "read_file" "{}" file) :evidence-id) "4"))
      (should-not (file-exists-p ende-tool-store-file))
      (ende-tool-store--call-with-database
       nil (lambda (db)
             (should (equal (sqlite-select db "SELECT execution_id FROM tool_headers") (list (list stored))))
             (should (equal (sqlite-select db "SELECT COUNT(*) FROM tool_payloads") '((3))))
             (should-not (sqlite-select db "SELECT 1 FROM tool_captures LIMIT 1"))) file))))

(ert-deftest ende-test/evidence-protects-an-active-agent-store-from-purge ()
  (ende-test--with-project (root)
    (let ((ende-tool-store-file (expand-file-name "private.sqlite" root)) (ende-queue nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (ende-test--with-capture-job (child)
          (setf (ende-job-family child) (ende--make-job-family :root (ende--make-job :type 'agent :state 'suspended)))
          (should (equal (ende-evidence-register child '(("out" "private"))) "1"))
          (should-error (ende-tool-store-purge) :type 'user-error)
          (should (equal (ende-evidence-register child '(("out" "next"))) "2")))
        (let ((ende--active-jobs nil)) (ende-tool-store-purge))
        (should-not (file-exists-p ende-tool-store-file))))))

(ert-deftest ende-test/chat-freezes-never-listed-results-and-captures-at-completion ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "chat.sqlite" root)) (source (expand-file-name "report.txt" root))
           (user-emacs-directory root) (ende-tool-store-file file) (ende-llm-function (ende-test--fake-llm nil t)))
      (with-temp-file source (insert "雪 seen, not all captured\n"))
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block `((root ,root) (tools read_file run_host_command)
                                               (resource reports (include "*.txt")) (set-tool-resources read_file :resources reports)
                                               (restrict-host-commands "cat"))) "* Question\nInspect the report.\n")
       (org-mode) (ende-test--chat-goto "* Question")
       (let* ((job (ende-ask)) (owner (plist-get (ende-job-instruction job) :request-id)))
         (cl-flet ((call (id name args) (list :id id :name name :arguments (json-encode args))))
           (ende-test--callback
            (car ende-test--calls) :on-done
            (list :tool-calls (list (call "plain" "read_file" '(:path "report.txt"))
                                    (call "capture" "run_host_command" '(:command (:program "cat" :args ["report.txt"])
                                                                          :destination (:type "evidence" :label "Report" :max_chars 6)))
                                    (call "missing" "read_file" '(:path "missing.txt"))
                                    (call "progress" "about_thinking" '(:title "Progress" :status "Ready"))
                                    (call "lookup" "read_history" '(:id "not selected"))))))
         (let* ((next (ende-test--wait-for (lambda () (cadr ende-test--calls))))
                (messages (ende-test--chat-protocol-messages (plist-get next :messages)))
                (results (cl-remove-if-not (lambda (e) (eq (ende-transcript-entry-kind e) 'tool-result))
                                           (ende-transcript-entries (ende-job-transcript job))))
                (calls (mapcar (lambda (e) (plist-get (ende-transcript-entry-data e) :call)) results)))
           (delete-file source)
           (cl-labels ((stored (call) (ende-evidence-stored-item (plist-get call :execution-id) owner (plist-get call :name) file))
                       (wire (id) (plist-get (cl-find id messages :key (lambda (m) (plist-get m :tool-call-id)) :test #'equal) :content)))
             ;; Open only by selected executions, before asking for the job's live catalog.
             (let* ((items (delq nil (mapcar #'stored calls))) (capture (cadr items))
                    (receipt (plist-get (plist-get (json-parse-string (wire "capture") :object-type 'plist) :result) :evidence))
                    (headers (cl-loop for item in items for i from 0 collect (ende-evidence--header item i))))
               (should (= (length items) 3)) (should (equal (mapcar #'ende-evidence-item-tool items) '("read_file" "run_host_command" "read_file")))
               (should (equal (mapcar #'ende-evidence-item-id items) '("1" "2" "3")))
               (should (equal (ende-evidence-item-id capture) (plist-get receipt :id)))
               (should (string-suffix-p "Report" (ende-evidence-item-description capture)))
               (should (equal (ende-evidence-item-description (car items)) "report.txt:1"))
               (let ((version (plist-get (plist-get (json-parse-string (wire "plain") :object-type 'plist) :result) :source_version)))
                 (should (stringp version))
                 (should (equal (plist-get (car headers) :source_version) version))
                 (should (string-search (format "source_kind=file source_version=\"%s\"" version) (ende-evidence-catalog items))))
               (should (equal (plist-get (cadr headers) :exit_code) 0))
               (should-not (plist-member (caddr headers) :source_version))
               (should (equal (ende-evidence-item-description (caddr items)) "missing.txt; failed"))
               (should-not (string-search "雪 seen" (wire "capture")))
               (should (equal headers (cl-loop for item in (ende-evidence-owned-items job) for i from 0 collect (ende-evidence--header item i))))
               (ende-test--with-capture-job (reader)
                 (setf (plist-get (ende-job-instruction reader) :assigned-evidence) items)
                 (dolist (pair (list (list (car items) "plain") (list (caddr items) "missing")))
                   (should (equal (plist-get (ende-evidence--read-tool (list :id (ende-evidence-item-id (car pair))) nil) :content)
                                  (wire (cadr pair)))))
                 (let ((page (ende-evidence--read-tool (list :id (plist-get receipt :id) :stream "stdout") nil)))
                   (should (equal (plist-get page :content) "雪 seen")) (should (plist-get page :clipped)))))
             (ende-test--callback next :on-done '(:content "Finished.")) (should (eq (ende-job-state job) 'completed)))))))))

(ert-deftest ende-test/chat-reopens-and-delegates-only-selected-frozen-evidence ()
  (dolist (storage '(expanded reply-only))
    (ende-test--reset)
    (ende-test--with-project (root)
      (let* ((user-emacs-directory root) (chat (expand-file-name "chat.org" root)) (source (expand-file-name "report.txt" root))
             (ende-llm-function (ende-test--fake-llm nil t)) id receipt)
        (with-temp-file source (insert "雪 seen, not all captured\n"))
        (with-temp-file chat
          (insert (format "#+ENDE_CHAT_STORAGE: %s\n#+ENDE_TOOL_STORE_FILE: turns.sqlite\n" storage)
                  (ende-test--chat-config-block `((root ,root) (tools run_host_command spawn_agent) (restrict-host-commands "cat")
                                                  (agent-config reviewer) (spawn-agent-config reviewer)))
                  "* Conversation\n** Observe\nInspect the report.\n"))
        (cl-labels ((turn (i) (ende-test--wait-for (lambda () (nth i ende-test--calls))))
                    (answer (i response) (ende-test--callback (turn i) :on-done response))
                    (call (name args) (list :tool-calls (list (list :id "x" :name name :arguments (json-encode args)))))
                    (invoke (job tool args)
                      (let* ((ende-tools--execution-owner (ende-job-id job)) (reply (ende-tool-call tool args nil (ende-job-access-policy job))))
                        (or (plist-get reply :result) (ert-fail reply)))))
          (with-current-buffer (find-file-noselect chat)
            (ende-mode 1) (ende-test--chat-goto "** Observe")
            (let ((job (ende-ask)))
              (answer 0 (call "run_host_command" '(:command (:program "cat" :args ["report.txt"])
                                                   :destination (:type "evidence" :label "Report" :max_chars 6))))
              (let* ((result (cl-find "tool" (plist-get (turn 1) :messages) :key #'ende-content-role :test #'equal))
                     (wire (json-parse-string (ende-content-body result) :object-type 'plist)))
                (setq receipt (ende-content-body result) id (plist-get (plist-get (plist-get wire :result) :evidence) :id))
                (should (equal id "1")))
              (answer 1 '(:content "Finished.")) (should (eq (ende-job-state job) 'completed))
              (ende-queue-evict-family (ende-job-family job)))
            (goto-char (point-max)) (insert "** Follow-up\nReview the frozen report.\n") (save-buffer) (kill-buffer (current-buffer)))
          (delete-file source)
          (with-current-buffer (find-file-noselect chat)
            (ende-mode 1) (ende-test--chat-goto "** Follow-up")
            (let ((parent (ende-ask)) (args (list :id id :stream "stdout")))
              (should (equal (ende-content-body (cl-find "tool" (plist-get (turn 2) :messages) :key #'ende-content-role :test #'equal)) receipt))
              (let ((page (cl-letf (((symbol-function 'ende-tool-store-load-execution) (lambda (&rest _) (ert-fail "Listing loaded a payload"))))
                            (invoke parent 'list_evidence nil))))
                (should (= (plist-get page :total) 1)) (should (equal (plist-get (aref (plist-get page :items) 0) :id) id)))
              (should (equal (plist-get (invoke parent 'read_evidence args) :content) "雪 seen"))
              (let ((ende-chat-context-policy 'current-section-only))
                (should (equal (invoke parent 'list_evidence nil) '(:total 0 :items [])))
                (should-error (ende-evidence-resolve parent (list id))))
              (answer 2 (call "spawn_agent" (list :title "Review" :task "Check the report." :evidence_ids (vector id))))
              (should (string-search "雪 seen" (ende-test--chat-context-text (plist-get (turn 3) :messages))))
              (let* ((child (car (ende-job-children parent))) (excerpt (invoke child 'read_evidence args)))
                (should (equal (plist-get excerpt :content) "雪 seen")) (should (plist-get excerpt :clipped))
                (let ((page (invoke child 'list_evidence '(:scope "attached"))))
                  (should (= (plist-get page :total) 1)) (should (equal (plist-get (aref (plist-get page :items) 0) :id) id)))
                (should (= (plist-get (invoke child 'list_evidence nil) :total) 0))
                (should-error (ende-evidence-resolve child (list id))))
              (answer 3 '(:content "Checked.")) (turn 4)
              (let ((page (invoke parent 'list_evidence nil)))
                (should (= (plist-get page :total) 2))
                (should (equal (mapcar (lambda (item) (plist-get item :tool)) (plist-get page :items)) '("spawn_agent" "run_host_command"))))
              (answer 4 '(:content "Done.")) (should (eq (ende-job-state parent) 'completed)))))))))

(ert-deftest ende-test/tool-store-chat-events-are-ordered-atomic-and-immutable ()
  (ende-test--with-project (root)
    (let ((file (expand-file-name "events.sqlite" root))
          (initial '(("response" "λ") ("result" "content"))))
      (should-error (ende-tool-store-read-events "r" "q" 1 file))
      (should-not (file-exists-p file))
      (should (= 2 (ende-tool-store-append-events "r" "q" 0 initial file)))
      (should (= 2 (ende-tool-store-append-events "r" "q" 0 initial file)))
      (should-error (ende-tool-store-append-events "r" "other" 2 initial file))
      (should-error (ende-tool-store-append-events "r" "q" 3 initial file))
      (should-error (ende-tool-store-append-events "r" "q" 1 initial file))
      (should-error (ende-tool-store-append-events "r" "q" 2 '(("response" "ok") ("result" nil)) file))
      (should-error (ende-tool-store-read-events "r" "q" 3 file))
      (should (equal initial (ende-tool-store-read-events "r" "q" 2 file)))
      (should (= 3 (ende-tool-store-append-events "r" "q" 2 '(("response" "done")) file)))
      (ende-tool-store--call-with-database
       t (lambda (db) (sqlite-execute db "UPDATE chat_events SET payload = 'wrong' WHERE seq = 2")) file)
      (should-error (ende-tool-store-read-events "r" "q" 3 file)))))

(ert-deftest ende-test/chat-archive-replays-only-selected-edited-turns-in-outline-order ()
  (ende-test--with-project (root)
    (with-temp-buffer
      (org-mode)
      (setq-local ende-tool-store--local-file (expand-file-name "events.sqlite" root))
      (insert "* Topic\n** Task\n:PROPERTIES:\n:ENDE_CHAT_ID: q\n:END:\n")
      (dolist (request '("second" "first" "hidden"))
        (let* ((reply (ende-chat--assistant-text 2 "q" request ":ENDE_CHAT_RESPONSE_ID: 1\n"
                                                 (list :content (concat "original " request))))
               (opaque (ende-protocol-json-read-string "{\"type\":\"reasoning\",\"encrypted_content\":\"opaque\"}"))
               (item (ende-tool-store-save-opaque "openai-responses" "opaque-reasoning" opaque))
               (work (concat "*** Agent: Reply reference\n:PROPERTIES:\n:ENDE_CHAT_REPLY_REFERENCE: t\n"
                             ":ENDE_CHAT_RESPONSE_ID: 1\n:ENDE_CHAT_REQUEST_ID: " request "\n:END:\n\n"
                             (ende-chat--opaque-protocol-text
                              3 request (list :provider "openai-responses" :kind "opaque-reasoning" :item-id item)
                              ":ENDE_CHAT_RESPONSE_ID: 1\n"))))
          (unless (equal request "hidden")
            (ende-tool-store-append-events request "q" 0
                                           (list (list "response" (json-serialize (list :level 2 :index 1 :work work :reply reply))))))
          (insert (ende-chat--annotate-transcript-section
                   (string-replace "original" "edited" reply)
                   (concat ":ENDE_CHAT_ARCHIVE: 1\n" (when (equal request "hidden") ":ENDE_VISIBILITY: hidden\n"))))))
      (insert "** Follow-up\n")
      (ende-test--chat-goto "** Follow-up")
      (let ((before (buffer-string)) (events (ende-chat-context-at-point)))
        (should (equal (cl-loop for message in events when (equal (ende-content-role message) "assistant")
                                collect (if (plist-get message :protocol-opaque) 'opaque (ende-content-body message)))
                       '("edited second" opaque "edited first" opaque)))
        (should (equal before (buffer-string))))
      (goto-char (point-min)) (search-forward ":ENDE_VISIBILITY: hidden") (replace-match ":ENDE_VISIBILITY: normal")
      (ende-test--chat-goto "** Follow-up")
      (should-error (ende-chat-context-at-point)))))

(ert-deftest ende-test/chat-archive-completed-reply-rejects-a-shortened-witness ()
  (ende-test--with-project (root)
    (with-temp-buffer
      (org-mode) (setq-local ende-tool-store--local-file (expand-file-name "events.sqlite" root))
      (let ((reply (ende-chat--assistant-text 2 "q" "r" nil '(:content "Original final"))))
        (ende-tool-store-append-events "r" "q" 0
                                       (list '("progress" "{\"index\":1,\"level\":2}")
                                             (list "response" (json-serialize (list :index 2 :level 2 :reply reply)))))
        (insert "* Task\n" (ende-chat--archive-reply reply 1 nil) "** Next\nContinue\n")
        (ende-test--chat-goto "** Next")
        (should (string-match-p "does not reach the final reply" (error-message-string (should-error (ende-chat-context-at-point)))))
        (ende-test--chat-goto "** Agent: Reply")
        (should (string-match-p "does not reach the final reply" (error-message-string (should-error (ende-inspect-reply-at-point)))))))))

(ert-deftest ende-test/chat-archive-refuses-to-replay-unknown-events ()
  (ende-test--with-project (root)
    (with-temp-buffer
      (org-mode)
      (setq-local ende-tool-store--local-file (expand-file-name "events.sqlite" root))
      (let ((reply (ende-chat--assistant-text 2 "q" "r" nil '(:content "Original final"))))
        (ende-tool-store-append-events "r" "q" 0
                                       (list '("unknown" "{\"index\":1,\"level\":2}")
                                             (list "response" (json-serialize (list :index 2 :level 2 :reply reply)))))
        (insert "* Task\n" (ende-chat--archive-reply reply 2 nil) "** Next\nContinue\n")
        (ende-test--chat-goto "** Next")
        (should (string-match-p "Unsupported chat archive event.*unknown" (error-message-string (should-error (ende-chat-context-at-point)))))))))

(ert-deftest ende-test/chat-archive-checkpoints-append-only-new-batches-and-recover ()
  (ende-test--with-project (root)
    (let ((user-emacs-directory root))
      (with-temp-buffer
        (org-mode)
        (let* ((file (expand-file-name "events.sqlite" root))
               (job (ende--make-job :type 'chat :target (ende-target-create :buffer (current-buffer) :review-policy 'ignore)
                                    :instruction (list :request-id "r" :question-id "q" :response-level 2
                                                       :tool-store-file file :reply-only t)))
               (put (symbol-function 'ende-tool-store-append-events)) writes)
          (setq-local ende-tool-store--local-file file)
          (insert "* Task\n:PROPERTIES:\n:ENDE_CHAT_ID: q\n:END:\n" (ende-chat--placeholder-text 2 "q" "r" nil))
          (cl-letf (((symbol-function 'ende-chat--render-transcript) (lambda (&rest _) (ert-fail "Whole transcript rendered")))
                    ((symbol-function 'ende-tool-store-append-events)
                     (lambda (request question after rows filename)
                       (push (cons after (mapcar #'car rows)) writes)
                       (funcall put request question after rows filename))))
            (ende-transcript-record-capabilities job "Initial capabilities")
            (ende-chat--checkpoint-transcript job)
            (let ((call (ende-chat--prepare-tool-call '(:id "one" :name "read_file" :arguments "{}") file)))
              (ende-chat--record-response job '(:content "Checking") (list call))
              (ende-chat--record-tool-result job call "Exact result"))
            (ende-chat--checkpoint-transcript job)
            (let* ((pointer (ende-chat--recovery-file job))
                   (partial (ende-chat--read-recovery-file pointer)))
              (should (equal (cadr partial) ""))
              (should (= (plist-get (car partial) :archive-count) 3))
              (ende-transcript-begin-response (ende-job-transcript job))
              (ende-chat--record-response job '(:content "Réponse\0finale ✓") nil nil t)
              (should (equal (nreverse writes) '((0 "capabilities") (1 "response") (2 "tool-result") (3 "response"))))
              (with-temp-buffer (insert-file-contents pointer) (should (= (count-lines (point-min) (point-max)) 1)))
              (pcase-let ((`(,metadata ,output ,groups) (ende-chat--read-recovery-file pointer)))
                (should (string-search "Réponse\0finale ✓" (plist-get (car (last groups)) :reply)))
                (should (equal output (ende-chat--public-transcript job)))
                (should (ende-chat--recover-into-buffer (current-buffer) metadata output))
                (should (equal (mapcar (lambda (node) (org-element-property :raw-value node))
                                       (ende-chat--document-headlines (ende-chat--build-document))) '("Task" "Agent: Reply")))
                (should (string-search "Réponse\\000finale ✓" (buffer-string)))))))))))

(ert-deftest ende-test/chat-archive-recovery-inspects-a-partial-turn-without-modifying-its-source ()
  (ende-test--with-project (root)
    (let ((user-emacs-directory root) (file (expand-file-name "original.sqlite" root))
          (viewer "*ende-chat-recovery:orphan*") (source "* Original task\n"))
      (with-temp-buffer
        (org-mode) (insert source)
        (let* ((job (ende--make-job :type 'chat :target (ende-target-create :buffer (current-buffer) :review-policy 'ignore)
                                    :instruction (list :request-id "orphan" :question-id "q" :response-level 2
                                                       :reply-only t :tool-store-file file)))
               (call (ende-chat--prepare-tool-call '(:id "one" :name "read_file" :arguments "{}") file)))
          (ende-chat--record-response job '(:content "Before interruption") (list call))
          (ende-chat--record-tool-result job call "Recovered result")
          (let ((pointer (ende-chat--recovery-file job)))
            (unwind-protect
                (save-window-excursion
                  (ende-chat--recover-one-file pointer)
                  (should (file-exists-p pointer))
                  (should (equal source (buffer-string)))
                  (with-current-buffer viewer
                    (should buffer-read-only)
                    (should (search-forward "Before interruption"))
                    (search-forward (concat ":" ende-chat-tool-kind-property ": result"))
                    (call-interactively (key-binding (kbd "r")))
                    (with-current-buffer "*ende tool payload*"
                      (should (string-search "Recovered result" (buffer-string))))))
              (when (get-buffer viewer) (kill-buffer viewer)))
            (with-temp-file pointer
              (insert "# ENDE_CHAT_RECOVERY: (:reply-only t :request-id \"orphan\" :question-id \"q\" :archive-count 2)\n"))
            (should (string-match-p "invalid local tool store" (error-message-string (should-error (ende-chat--recover-one-file pointer)))))
            (should (file-exists-p pointer))))))))

(ert-deftest ende-test/chat-inspect-reply-at-point-opens-original-answer-and-local-tool-result ()
  (ende-test--with-project (root)
    (let ((file (expand-file-name "inspect.sqlite" root)) roadmap viewer)
      (with-temp-buffer
        (org-mode)
        (setq-local ende-tool-store--local-file file)
        (let* ((call (ende-chat--prepare-tool-call '(:id "one" :name "read_file" :arguments "{}") file))
               (reply (ende-chat--assistant-text 2 "q" "r" nil '(:content "Original final")))
               (work (concat (ende-chat--tool-text 'call 3 "r" call ":ENDE_CACHED_TOKENS: 192\n")
                             (ende-chat--tool-text 'result 3 "r" call))))
          (ende-tool-store-store-result (plist-get call :execution-id) "one" "Exact original result" file)
          (ende-tool-store-append-events "r" "q" 0
                                         (list (list "response" (json-serialize (list :index 1 :level 2 :work work :reply reply)))))
          (setq roadmap (concat "* Task\n" (ende-chat--archive-reply (string-replace "Original" "Edited" reply) 1 nil)))))
      (unwind-protect
          (with-temp-buffer
            (org-mode) (setq-local ende-tool-store--local-file file)
            (insert roadmap) (ende-test--chat-goto "** Agent: Reply")
            (save-window-excursion
              (setq viewer (call-interactively #'ende-inspect-reply-at-point))
              (with-current-buffer viewer
                (should buffer-read-only)
                (should (string-search "Original final" (buffer-string)))
                (should-not (string-search "Edited final" (buffer-string)))
                (should (equal (cdar (org-collect-keywords '("COLUMNS")))
                               (list ende-org-columns-format)))
                (should-not org-columns-overlays)
                (let* (cached-values
                       (org-columns-modify-value-for-display-function
                        (lambda (title value)
                          (when (equal title "Cached") (push value cached-values))
                          nil)))
                  (org-columns)
                  (org-columns-quit)
                  (should (member "192" cached-values)))
                (search-forward (concat ":" ende-chat-tool-kind-property ": result"))
                (call-interactively (key-binding (kbd "r")))
                (with-current-buffer "*ende tool payload*"
                  (should (string-search "Exact original result" (buffer-string))))))
            (should (equal (buffer-string) roadmap)))
        (when (buffer-live-p viewer) (kill-buffer viewer))))))

(ert-deftest ende-test/chat-storage-rejects-invalid-or-repeated-declarations ()
  (dolist (declaration '("unknown" "expanded\n#+ENDE_CHAT_STORAGE: reply-only"))
    (with-temp-buffer
      (org-mode)
      (insert "#+ENDE_CHAT_STORAGE: " declaration "\n* Question\nAsk\n")
      (ende-test--chat-goto "* Question")
      (let ((source (buffer-string)))
        (should (string-match-p "ENDE_CHAT_STORAGE" (error-message-string (should-error (ende-ask) :type 'user-error))))
        (should (equal (buffer-string) source))))))

(ert-deftest ende-test/chat-default-tool-count-does-not-grow-the-roadmap ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let ((user-emacs-directory root))
      (dolist (n '(1 100))
        (let* ((ids (mapcar #'number-to-string (number-sequence 1 n)))
               (calls (mapcar (lambda (id)
                                (list :id id :name "about_thinking"
                                      :arguments "{\"title\":\"Checking\",\"status\":\"Reading\"}")) ids))
               (ende-llm-function (ende-test--fake-llm
                                   (list (list :tool-calls calls) "My final reply" "First follow-up" "Second follow-up"))))
          (with-temp-buffer
            (org-mode)
            (insert "* Topic\n** Task\nOriginal question\n")
            (cl-flet ((ask (heading)
                        (ende-test--chat-goto heading)
                        (let ((job (ende-ask)))
                          (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                          (should (eq (ende-job-state job) 'completed))
                          (plist-get (car (last ende-test--calls)) :messages))))
              (ask "** Task")
              (should (equal (mapcar (lambda (h) (org-element-property :raw-value h))
                                     (ende-chat--document-headlines (ende-chat--build-document))) '("Topic" "Task" "Agent: Reply")))
              (goto-char (point-max)) (insert "** Follow-up\nContinue\n")
              (let* ((before (ask "** Follow-up"))
                     (index (cl-position "My final reply" before :key #'ende-content-body :test #'equal)))
                (should index)
                (goto-char (point-min)) (search-forward "My final reply") (replace-match "My edited reply")
                (let* ((input (ask "** Follow-up"))
                       (results (cl-remove-if-not (lambda (m) (equal (ende-content-role m) "tool")) input)))
                  (should (equal (seq-take input index) (seq-take before index)))
                  (should (equal (ende-content-body (nth index input)) "My edited reply"))
                  (should (equal (mapcar (lambda (m) (plist-get m :tool-call-id)) results) ids))
                  (dolist (result results)
                    (should (eq t (gethash "accepted" (gethash "result" (json-parse-string (ende-content-body result)))))))
                  (should (= (cl-count-if #'ende-content-capabilities-p input) 1))
                  (should (= (cl-count "My edited reply" input :key #'ende-content-body :test #'equal) 1))
                  (should-not (cl-find "My final reply" input :key #'ende-content-body :test #'equal))))))))))
  (ende-test--reset))

(defun ende-test--chat-evidence-ids (job)
  "List the owned IDs of a small conversation JOB through its public tool."
  (let* ((ende-tools--execution-owner (ende-job-id job)) (reply (ende-tool-call 'list_evidence nil nil (ende-job-access-policy job)))
         (page (plist-get reply :result)))
    (should (plist-get reply :ok)) (should-not (plist-get page :next_cursor))
    (mapcar (lambda (item) (plist-get item :id)) (plist-get page :items))))

(ert-deftest ende-test/chat-evidence-rechecks-visible-pairs-and-their-stored-owner ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let ((user-emacs-directory root) (ende-tool-store-file (expand-file-name "events.sqlite" root))
          (ende-llm-function (ende-test--fake-llm '("Done.") t)))
      (with-temp-buffer
        (org-mode) (insert "#+ENDE_CHAT_STORAGE: expanded\n* Topic\n** Prior\n")
        (ende-test--stored-tool-history (list (cons '(:id "one" :name "read_file" :arguments "{}") "Selected text")))
        (insert "** Next\nContinue\n") (ende-test--chat-goto "** Next")
        (let* ((job (ende-ask)) (sent (ende-test--wait-for (lambda () (car ende-test--calls))))
               (ids (ende-test--chat-evidence-ids job))
               (foreign (ende-chat--prepare-tool-call '(:id "two" :name "read_file" :arguments "{}")))
               (key (plist-get foreign :execution-id)))
          (should (length= ids 1))
          (ende-chat--store-tool-result foreign "Foreign text" "another-request" nil 'succeeded
                                        '(:completed 1.0 :elapsed "+1s" :description "foreign"))
          (let ((call (org-find-property ende-chat-tool-kind-property "call")))
            (org-entry-put call ende-chat-visibility-property "hidden")
            (should-not (ende-test--chat-evidence-ids job)) (should-error (ende-evidence-resolve job ids))
            (org-entry-delete call ende-chat-visibility-property)
            (should (equal (ende-test--chat-evidence-ids job) ids))
            (org-entry-put call ende-chat-tool-execution-id-property key))
          ;; A result alone, then a pair naming another request's real observation.
          (should-not (ende-test--chat-evidence-ids job))
          (org-entry-put (org-find-property ende-chat-tool-kind-property "result") ende-chat-tool-execution-id-property key)
          (should-not (ende-test--chat-evidence-ids job))
          (ende-test--complete-call sent) (should (eq (ende-job-state job) 'completed)))))))

(ert-deftest ende-test/chat-projection-rejects-invalid-metadata-outside-the-root ()
  (dolist (line '(":ENDE_ROLE: unknown" ":ENDE_VISIBILITY: hidden\n:ENDE_VISIBILITY+: normal"))
    (with-temp-buffer
      (org-mode)
      (insert "* Other\n:PROPERTIES:\n" line "\n:END:\n* Topic\n** Task\n")
      (ende-test--chat-goto "** Task")
      (let* ((doc (ende-chat--conversation-document)) (at (ende-chat--headline-at-point doc))
             (failure (should-error (ende-chat--expanded-projection doc nil at #'ignore))))
        (should (string-match-p "Invalid ENDE_.* on headline: Other" (error-message-string failure)))))))

(defun ende-test--snapshot-with-folded-reply (job input)
  "Snapshot JOB's INPUT while reading the folded reply in its source window."
  (save-window-excursion
    (save-excursion
      (let ((window (selected-window)) (source (current-buffer)))
        (set-window-buffer window source)
        (ende-test--chat-goto "** Agent: Reply")
        (org-fold-hide-subtree)
        (set-window-start window (point))
        (let ((start (point)) (body (save-excursion (forward-line) (point)))
              (tick (buffer-chars-modified-tick)))
          (should (org-invisible-p body))
          (prog1 (ende-chat-compaction-context job input)
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) source))
            (should (= (point) (window-start window) start))
            (should (org-invisible-p body))
            (should (= (buffer-chars-modified-tick) tick))))))))

(ert-deftest ende-test/chat-reply-only-fences-retain-an-archived-batch-after-reopen ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let ((user-emacs-directory root)
          (ende-llm-function (ende-test--fake-llm '("Final" "Next") t)))
      (with-temp-buffer
        (org-mode)
        (insert "#+ENDE_CHAT_STORAGE: reply-only\n* Topic\nHistory\n** Task\nInspect\n")
        (ende-test--chat-goto "** Task")
        (let* ((job (ende-ask)) (request (ende-test--wait-for (lambda () (car ende-test--calls))))
               (call (ende-chat--prepare-tool-call '(:id "one" :name "read_file" :arguments "{}"))) ids)
          (should-not (ende-chat-history job))
          (let ((earlier (ende-chat--prepare-tool-call '(:id "prior" :name "read_file" :arguments "{}"))))
            (ende-chat--record-response job '(:content "") (list earlier))
            (ende-chat--record-tool-result job earlier "Exact result")
            (ende-transcript-begin-response (ende-job-transcript job)))
          (ende-chat--record-response job '(:content "Private intermediate") (list call))
          (ende-chat--record-tool-result job call "Exact result")
          (setq ids (ende-test--chat-evidence-ids job)) (should (length= ids 2))
          (cl-letf (((symbol-function 'ende-tool-store-load-execution) (lambda (&rest _) nil)))
            (should (string-match-p "Missing archived tool execution"
                                    (error-message-string (should-error (ende-chat-compaction-context job (plist-get request :messages)))))))
          (let ((ende-tool-store--local-file (expand-file-name "different.sqlite" root)))
            (should (string-match-p "archive no longer matches"
                                    (error-message-string (should-error (ende-chat-compaction-context job (plist-get request :messages))))))
            (should-not (file-exists-p ende-tool-store--local-file)))
          (let* ((snapshot (ende-chat-compaction-context job (plist-get request :messages)))
                 (candidate (ende-chat-apply-compaction job snapshot "First\0summary")))
            (should (string-search "First\\000summary" (buffer-string)))
            (should-not (string-search "Agent: Work" (buffer-string)))
            (should (equal (ende-content-body (car (last candidate))) "Exact result"))
            (should (ende-chat-history job))
            (should (equal (ende-test--chat-evidence-ids job) ids))
            (let ((entries (ende-chat-history job t)))
              (should (equal (mapcar (lambda (item) (plist-get item :id)) entries) '("1" "3")))
              (should (equal (plist-get (ende-recall-read entries '(:id "3")) :text) "Exact result"))
              (should (length= (plist-get (ende-recall-search entries '(:query "Exact result")) :hits) 1))
              (dolist (active '("2" "5" "6")) (should-error (ende-recall-read entries (list :id active)))))
            (ende-transcript-begin-response (ende-job-transcript job))
            (ende-test--complete-call request)
            (should (eq (ende-job-state job) 'completed))
            (let ((roadmap (buffer-string)))
              (with-temp-buffer
                (org-mode) (insert roadmap "** Next\nContinue\n* Another topic\nUnrelated.\n")
                (ende-test--chat-goto "** Next")
                (let* ((next (ende-ask)) (sent (ende-test--wait-for (lambda () (cadr ende-test--calls))))
                       (input (plist-get sent :messages)) (again (ende-test--snapshot-with-folded-reply next input)))
                  (should (= (cl-count "Exact result" input :key #'ende-content-body :test #'equal) 1))
                  (should (= (cl-count-if #'ende-content-capabilities-p input) 1))
                  (should (equal (ende-content-body (car (last (plist-get again :recent)))) "Exact result"))
                  ;; This Work ID is absent from the source Org until the private expansion.
                  (let ((work (plist-get (plist-get again :sources) :work)))
                    (should (stringp work))
                    (setq input (ende-chat-refresh-context next input))
                    (ende-test--chat-goto "* Another topic")
                    (org-entry-put nil ende-chat-id-property work)
                    (should (string-search (concat "Missing, ambiguous or out-of-scope context source: " work)
                                           (error-message-string (should-error (ende-chat-refresh-context next input)))))
                    (should (string-search (concat "Missing, ambiguous or out-of-scope context source: " work)
                                           (error-message-string (should-error (ende-chat-compaction-context next input)))))
                    (org-entry-delete nil ende-chat-id-property))
                  (should (ende-chat-apply-compaction next again "Next summary"))
                  (should (equal (ende-test--chat-evidence-ids next) ids))
                  (let ((rows (ende-chat-history next t)))
                    (should (equal (mapcar (lambda (e) (plist-get e :id)) rows) '("1" "2" "3" "6" "7")))
                    (should (equal (plist-get (ende-recall-read rows '(:id "6")) :text) "First\\000summary"))
                    (should (equal (plist-get (ende-recall-read rows '(:id "7")) :text) "Final")))
                  (ende-test--complete-call sent)
                  (should (eq (ende-job-state next) 'completed))
                  (should-not (string-search "Agent: Work" (buffer-string)))))))))))
  (ende-test--reset))

(ert-deftest ende-test/chat-history-second-fence-recalls-outcomes-not-copied-guidance ()
  (dolist (storage '(expanded reply-only))
    (ende-test--reset)
    (ende-test--with-project (root)
      (let* ((user-emacs-directory root) (ende-tool-store-file (expand-file-name "events.sqlite" root))
             (ende-auto-compact nil)
             (ende-llm-function
              (ende-test--fake-llm
               '((:tool-calls ((:id "work" :name "read_file" :arguments "{}"))) "Original answer" "First checkpoint"
                 (:tool-calls ((:id "find" :name "search_history" :arguments "{\"query\":\"correction\"}")
                               (:id "miss" :name "search_history" :arguments "{\"query\":\"absent\"}")
                               (:id "users" :name "list_history" :arguments "{\"kind\":\"user\",\"max_results\":1}")
                               (:id "read" :name "read_history" :arguments "{\"id\":\"4\",\"start\":12,\"count\":7}")))
                 "Recovered" "Second checkpoint" "Done") t))
             roadmap evidence)
        (cl-labels ((sent (n) (ende-test--wait-for (lambda () (nth n ende-test--calls))))
                    (section (name)
                      (goto-char (point-max)) (insert "** " name "\nContinue.\n") (ende-test--chat-goto (concat "** " name)))
                    (compact (n)
                      (let ((job (ende-compact))) (ende-test--complete-call (sent n)) (should (eq (ende-job-state job) 'completed))))
                    (results (messages)
                      (cl-loop for m in messages when (equal (ende-content-role m) "tool") collect (ende-content-body m))))
          (with-temp-buffer
            (org-mode)
            (insert (format "#+ENDE_CHAT_STORAGE: %s\n" storage)
                    (ende-test--chat-config-block '((tools list_history search_history read_history)))
                    "* Topic\n** Task\nAllow correction.\n")
            (ende-test--chat-goto "** Task")
            (let ((job (ende-ask)))
              (ende-queue-add-guidance job "correction: Keep λ.")
              (ende-test--complete-call (sent 0))
              (ende-test--complete-call (sent 1))
              (should (eq (ende-job-state job) 'completed)))
            (section "Summarize") (compact 2)
            (section "Recover")
            (let ((job (ende-ask)))
              (setq evidence (ende-test--chat-evidence-ids job))
              (should (length= evidence 1))
              (ende-test--complete-call (sent 3))
              (let ((wire (results (plist-get (sent 4) :messages))))
                (should (length= wire 4))
                (should (string-search "Keep λ." (car wire)))
                (should (string-search "Keep λ." (nth 3 wire)))
                (should (string-search "next_cursor" (nth 2 wire)))
                (ende-test--complete-call (sent 4))
                (should (eq (ende-job-state job) 'completed))
                (section "Again")
                (should (equal wire (results (ende-chat-context-at-point))))))
            (compact 5)
            (setq roadmap (buffer-string)))
          (with-temp-buffer
            (org-mode) (insert roadmap) (section "Next")
            (let* ((job (ende-ask)) (last (sent 6)))
              (cl-labels ((rows () (ende-chat-history job t))
                          (items (tool) (plist-get (ende-recall-list (rows) (list :tool tool :order "top")) :items))
                          (read-call (tool index field)
                            (let ((id (plist-get (aref (items tool) index) :id)))
                              (plist-get (ende-recall-read (rows) (list :id id :field field)) :text)))
                          (outcome (tool &optional index)
                            (json-parse-string (read-call tool (or index 0) "result") :object-type 'plist)))
                (should (equal (ende-test--chat-evidence-ids job) evidence))
                (should (equal (outcome "search_history") '(:page_size 2 :more :false :ids ["4" "2"])))
                (should (equal (outcome "search_history" 1) '(:page_size 0 :more :false :ids [])))
                (should (equal (outcome "list_history") '(:page_size 1 :more t :ids ["2"])))
                (should (equal (outcome "read_history") '(:id "4" :field "text" :start 12 :end 19)))
                (let ((hits (plist-get (ende-recall-search (rows) '(:query "Keep λ.")) :hits)))
                  (should (equal (mapcar (lambda (h) (plist-get h :id)) hits) '("4"))))
                (dolist (name '("search_history" "list_history" "read_history"))
                  (should-not (string-match-p "Keep λ\\|next_cursor" (prin1-to-string (items name)))))
                (let ((hits (plist-get (ende-recall-search (rows) '(:query "correction" :tool "search_history")) :hits)))
                  (should (length= hits 1)) (should (equal (plist-get (aref hits 0) :field) "arguments")))
                (let ((hits (plist-get (ende-recall-search (rows) '(:query "page_size" :tool "search_history")) :hits)))
                  (should (equal (mapcar (lambda (h) (plist-get h :field)) hits) '("result" "result"))))
                (goto-char (point-min)) (search-forward "Allow correction.") (replace-match "Edited request." t t)
                (ende-test--chat-goto "** Task") (beginning-of-line)
                (insert "** Inserted\n:PROPERTIES:\n:ENDE_CHAT_ID: new\n:END:\n")
                (should (equal (plist-get (outcome "search_history") :ids) ["5" "3"]))
                (should (equal (plist-get (ende-recall-read (rows) '(:id "3" :start 8 :count 15)) :text) "Edited request."))
                (should (equal (plist-get (outcome "read_history") :id) "5"))
                (should (equal (read-call "read_history" 0 "arguments") "{\"id\":\"4\",\"start\":12,\"count\":7}"))
                (ende-test--chat-goto "** Task") (org-entry-put nil ende-chat-visibility-property "hidden")
                (should (equal (outcome "search_history") '(:page_size 2 :more :false :ids ["5"])))
                (should (equal (outcome "list_history") '(:page_size 1 :more t :ids [])))
                (ende-test--chat-goto (if (eq storage 'expanded) "** Agent: Work" "** Agent: Reply"))
                (org-entry-put nil ende-chat-visibility-property "hidden")
                (should (equal (outcome "read_history") '(:available :false)))
                (should (equal (plist-get (outcome "search_history") :ids) [])))
              (ende-test--complete-call last)
              (should (eq (ende-job-state job) 'completed))))))))
  (ende-test--reset))

(ert-deftest ende-test/chat-history-manual-fence-reopen-and-revoke ()
  (dolist (storage '(expanded reply-only))
    (ende-test--reset)
    (ende-test--with-project (root)
      (let* ((user-emacs-directory root) (ende-tool-store-file (expand-file-name "events.sqlite" root))
             (ende-auto-compact nil) (ende-chat-include-reasoning t)
             (ende-llm-function
              (ende-test--fake-llm
               '((:tool-calls ((:id "failed" :name "read_file" :arguments "{\"path\":\"only-selected-path\"}")
                               (:id "progress" :name "about_thinking" :arguments "{}")))
                 "Original answer" (:content "Facts\0retained" :thinking "Private provider\0reasoning") "Latest checkpoint"
                 (:tool-calls ((:id "new" :name "about_thinking" :arguments "{}"))) "Done" "Separate answer") t))
             roadmap (failed "3") (progress "4") outside evidence)
        (with-temp-buffer
          (org-mode) (insert "* Other document\n** Task\nInspect elsewhere.\n")
          (setq outside (plist-get (car (ende-test--stored-tool-history
                                         (list (cons '(:id "elsewhere" :name "read_file" :arguments "{}") "unrelated result"))))
                                  :execution-id)))
        (with-temp-buffer
          (org-mode)
          (insert (format "#+ENDE_CHAT_STORAGE: %s\n" storage))
          (insert (ende-test--chat-config-block '((tools list_history search_history read_history)))
                  "* Topic\n** Task\nInspect\n*** Notes\nUse δ.\n*** Secret\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\nNot shown.\n")
          (ende-test--chat-goto "** Task")
          (let ((job (cl-letf (((symbol-function 'ende-transcript-utc-now) (lambda () "2026-01-01T00:00:00Z"))) (ende-ask))))
            (let ((call (ende-test--wait-for (lambda () (car ende-test--calls)))))
              (ende-queue-add-guidance job "Preserve λ.\nMore.")
              (ende-test--complete-call call))
            (let ((next (ende-test--wait-for (lambda () (cadr ende-test--calls)))))
              (setq evidence (ende-test--chat-evidence-ids job)) (should (length= evidence 1))
              (cl-letf (((symbol-function 'ende-transcript-utc-now) (lambda () "2026-01-01T00:12:45Z")))
                (ende-test--complete-call next)))
            (should (eq (ende-job-state job) 'completed)))
          (goto-char (point-max)) (insert "** Summarize\nKeep facts.\n") (ende-test--chat-goto "** Summarize")
          (let ((job (ende-compact)))
            (ende-test--complete-call (ende-test--wait-for (lambda () (nth 2 ende-test--calls))))
            (should (eq (ende-job-state job) 'completed)))
          (goto-char (point-max)) (insert "** Again\nCarry on.\n") (ende-test--chat-goto "** Again")
          (let ((job (ende-compact)))
            (ende-test--complete-call (ende-test--wait-for (lambda () (nth 3 ende-test--calls))))
            (should (eq (ende-job-state job) 'completed)))
          (setq roadmap (buffer-string))
          (should (string-search "Private provider\\000reasoning" roadmap)))
        (with-temp-buffer
          (org-mode) (insert roadmap "** Next\nContinue\n") (ende-test--chat-goto "** Next")
          (let* ((job (ende-ask))
                 (sent (ende-test--wait-for (lambda () (or (nth 4 ende-test--calls)
                                                         (when (ende-job-terminal-p job) (ert-fail (ende-job-error job)))))))
                 (latest (save-excursion (goto-char (point-max)) (search-backward "Latest checkpoint")
                                         (org-back-to-heading t) (point-marker)))
                 (ende-tools--execution-owner (ende-job-id job))
                 (names (ende-test--tool-definition-names (plist-get (plist-get sent :options) :tool-definitions)))
                 (snapshot (ende-content-body (cl-find-if #'ende-content-capabilities-p (plist-get sent :messages) :from-end t)))
                 (list-page (lambda (&rest args)
                              (let ((response (ende-tool-call 'list_history args)))
                                (or (plist-get response :result) (ert-fail response)))))
                 (read-id (lambda (id) (ende-tool-call 'read_history (list :id id))))
                 (page (cl-letf (((symbol-function 'ende-tool-store-load-execution)
                                  (lambda (&rest _) (ert-fail "Listing replayed a payload")))
                                 ((symbol-function 'ende-chat--history-summary)
                                  (lambda (&rest _) (ert-fail "Listing copied a persisted summary"))))
                         (funcall list-page :max_results 1)))
                 (fence (plist-get (aref (plist-get page :items) 0) :id)) (cursor (plist-get page :next_cursor)))
            (dolist (name '("list_history" "search_history" "read_history"))
              (should (member name names)) (should (string-search name snapshot)))
            (should (= (plist-get page :visible_count) 6))
            ;; Topic, Task, two invocations, guidance, reply, hidden instructions, fence.
            (should (equal fence "8"))
            (should-not (plist-get (funcall read-id "10") :ok))
            (should (equal (plist-get (plist-get (ende-tool-call 'search_history '(:query "Latest checkpoint")) :result) :hits) []))
            (should (equal (plist-get (plist-get (funcall read-id "2") :result) :text) "** Task\nInspect\n*** Notes\nUse δ.\n"))
            (should (equal (plist-get (plist-get (funcall read-id "5") :result) :text) "Preserve λ.\nMore."))
            (should (equal (plist-get (plist-get (funcall read-id "6") :result) :text) "Original answer"))
            (should (equal (plist-get (plist-get (funcall read-id "2") :result) :elapsed) "+0s"))
            (should (equal (plist-get (plist-get (funcall read-id "6") :result) :elapsed) "+12m45s"))
            (should (equal (mapcar (lambda (item) (plist-get item :kind)) (plist-get (funcall list-page :order "top") :items))
                           '("user" "user" "tool" "guidance" "assistant" "compaction")))
            (should (equal (plist-get (plist-get (ende-tool-call 'read_history '(:id "5" :field "text" :start 9 :count 3)) :result) :text) "λ.\n"))
            (should-not (plist-get (ende-tool-call 'read_history '(:id "5" :field "result")) :ok))
            (goto-char (point-min)) (search-forward "Original answer") (replace-match "Edited answer")
            (goto-char (point-min)) (search-forward "Inspect") (replace-match "Edited question" t t)
            (should (equal (plist-get (plist-get (funcall read-id "6") :result) :text) "Edited answer"))
            (should (equal (plist-get (plist-get (funcall read-id "2") :result) :text) "** Task\nEdited question\n*** Notes\nUse δ.\n"))
            (let ((hits (plist-get (plist-get (ende-tool-call 'search_history '(:query "Edited")) :result) :hits)))
              (should (equal (mapcar (lambda (item) (plist-get item :id)) hits) '("6" "2"))))
            (should (equal (ende-test--chat-evidence-ids job) evidence))
            (should (equal (plist-get (plist-get (funcall read-id fence) :result) :text) "Facts\\000retained"))
            (should (equal (plist-get (aref (plist-get (funcall list-page :status "failed") :items) 0) :id) failed))
            (should-not (plist-get (funcall read-id progress) :ok))
            (let ((buffer-undo-list nil))
              (ende-test--chat-goto "** Summarize")
              (org-entry-delete nil ende-chat-visibility-property)
              (should-not (plist-get (funcall read-id "7") :ok))
              (undo-boundary) (undo-only 1))
            (let ((buffer-undo-list nil))
              (ende-test--chat-goto "** Task")
              (org-entry-put nil ende-chat-visibility-property "hidden")
              (should-not (plist-get (funcall read-id "2") :ok))
              (should (equal (plist-get (plist-get (funcall read-id "6") :result) :elapsed) "+12m45s"))
              (undo-boundary) (undo-only 1))
            (let ((buffer-undo-list nil))
              (goto-char (point-min)) (search-forward "** Agent: Reply")
              (org-entry-put nil ende-chat-visibility-property "hidden")
              (should-not (plist-get (funcall read-id "6") :ok))
              (should (equal (plist-get (plist-get (funcall read-id fence) :result) :text) "Facts\\000retained"))
              (undo-boundary) (undo-only 1))
            (should (ende-tool-store-history-header outside))
            (should-not (plist-get (funcall read-id outside) :ok))
            (should (length= (plist-get (plist-get (ende-tool-call 'search_history '(:query "only-selected-path")) :result) :hits) 1))
            (should (equal (plist-get (plist-get (ende-tool-call 'search_history '(:query "Private provider")) :result) :hits) []))
            (let* ((position latest)
                   (witness (org-entry-get position ende-chat-history-item-property)))
              (org-entry-put position ende-chat-history-item-property "not-a-committed-witness")
              (should-not (ende-recall-scope job)) (should-not (plist-get (funcall read-id failed) :ok))
              (should-error (ende-evidence-resolve job evidence))
              (org-entry-delete position ende-chat-history-item-property)
              (should-not (ende-recall-scope job)) (should-not (plist-get (funcall read-id failed) :ok))
              (org-entry-put position ende-chat-history-item-property witness))
            (goto-char (point-min)) (search-forward "Facts\\000retained") (replace-match "Edited facts")
            (should (equal (plist-get (plist-get (funcall read-id fence) :result) :text) "Edited facts"))
            (should-not (plist-get (ende-tool-call 'list_history (list :cursor cursor)) :ok))
            (let ((ende-chat-context-policy 'current-section-only))
              (should-not (plist-get (funcall read-id failed) :ok)))
            (let ((buffer-undo-list nil))
              (goto-char latest)
              (org-entry-put nil ende-chat-visibility-property "hidden")
              (should-not (plist-get (funcall read-id failed) :ok))
              (should-not (plist-get (ende-tool-call 'read_evidence (list :id (car evidence))) :ok))
              (undo-boundary) (undo-only 1)
              (should (plist-get (funcall read-id failed) :ok))
              (should (equal (ende-test--chat-evidence-ids job) evidence)))
            (goto-char latest)
            (org-entry-put nil ende-chat-visibility-property "hidden")
            (ende-test--complete-call sent)
            (let* ((next (ende-test--wait-for (lambda () (nth 5 ende-test--calls))))
                   (defs (ende-test--tool-definition-names (plist-get (plist-get next :options) :tool-definitions)))
                   (caps (cl-remove-if-not #'ende-content-capabilities-p (plist-get next :messages))))
              (should-not (member "list_history" defs)) (should caps)
              (should-not (cl-some (lambda (cap) (string-search "list_history" (ende-content-body cap))) caps))
              (ende-test--complete-call next) (should (eq (ende-job-state job) 'completed)))))
        (with-temp-buffer
          (org-mode) (insert roadmap "* Separate root\n** Independent task\nContinue\n") (ende-test--chat-goto "** Independent task")
          (let* ((job (ende-ask)) (sent (ende-test--wait-for (lambda () (nth 6 ende-test--calls))))
                 (ende-tools--execution-owner (ende-job-id job))
                 (defs (ende-test--tool-definition-names (plist-get (plist-get sent :options) :tool-definitions)))
                 (snapshot (cl-find-if #'ende-content-capabilities-p (plist-get sent :messages) :from-end t)))
            (should (memq 'read_history (plist-get (ende-job-access-policy job) :active-tools)))
            (should-not (member "read_history" defs)) (should-not (string-search "read_history" (ende-content-body snapshot)))
            (should-not (plist-get (ende-tool-call 'read_history (list :id failed)) :ok))
            (should-not (ende-test--chat-evidence-ids job)) (should-error (ende-evidence-resolve job evidence))
            (ende-test--complete-call sent) (should (eq (ende-job-state job) 'completed)))))))
  (ende-test--reset))

(ert-deftest ende-test/chat-capabilities-follow-context-and-policy-changes ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-capabilities-" t))
         (user-emacs-directory directory)
         (ende-llm-function
          (ende-test--fake-llm
           '((:tool-calls
              ((:id "progress" :name "about_thinking" :arguments "{\"title\":\"Checking\",\"status\":\"Inspecting\"}")))
             "Done" "Done" "Done" "Done" "Done" "Summary"))))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert (ende-test--chat-config-block `((root ,directory))) "* Topic\n")
          (pcase-dolist (`(,name ,forms ,policy ,snapshot-count ,entry-count)
                        '(("Initial" nil root-prefix 1 1)
                          ("Unchanged" nil root-prefix 1 0)
                          ("Changed" ((tools run_host_command)) root-prefix 2 1)
                          ("Restored" nil root-prefix 3 1)
                          ("Isolated" nil current-section-only 1 1)))
            (ert-info (name)
              (goto-char (point-max))
              (insert "** " name "\n" (ende-test--chat-config-block forms) "Ask.\n")
              (ende-test--chat-goto (concat "** " name))
              (let* ((ende-chat-context-policy policy)
                     (preview (ende-chat--preview-messages (ende-chat--build-document)))
                     (job (ende-ask)))
                (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                (should (eq (ende-job-state job) 'completed))
                (should (= (cl-count 'capabilities (ende-transcript-entries (ende-job-transcript job))
                                     :key #'ende-transcript-entry-kind)
                           entry-count))
                (let ((snapshots (cl-remove-if-not
                                  #'ende-content-capabilities-p
                                  (plist-get (car (last ende-test--calls)) :messages))))
                  (should (= (length snapshots) snapshot-count))
                  (should (equal snapshots (cl-remove-if-not #'ende-content-capabilities-p preview)))))))
          (goto-char (point-max))
          (insert "** Summarize\nKeep facts.\n")
          (ende-test--chat-goto "** Summarize")
          (let ((job (ende-compact)))
            (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
            (should (eq (ende-job-state job) 'completed))
            (should-not (and (ende-job-transcript job)
                             (cl-find 'capabilities (ende-transcript-entries (ende-job-transcript job))
                                      :key #'ende-transcript-entry-kind))))
          (let* ((messages (plist-get (car (last ende-test--calls)) :messages))
                 (snapshots (cl-remove-if-not #'ende-content-capabilities-p messages)))
            (should (> (length snapshots) 1))
            (should (equal (car (last messages))
                           (ende-content-capabilities
                            (ende-chat-config-capabilities '(:access-policy (:active-tools nil))))))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-capability-storage-and-checkpoint-fail-before-dispatch ()
  (dolist (failing-function '(ende-tool-store-save-capabilities ende-chat--checkpoint-transcript))
    (ende-test--reset)
    (let ((ende-llm-function (ende-test--fake-llm '("Must not dispatch"))))
      (with-temp-buffer
        (org-mode)
        (insert "* Topic\n** Question\nAsk.\n")
        (ende-test--chat-goto "** Question")
        (cl-letf (((symbol-function failing-function)
                   (lambda (&rest _) (error "Capability persistence failed"))))
          (let ((job (ende-ask)))
            (should (eq (ende-job-state job) 'failed))
            (should-not ende-test--calls))))))
  (ende-test--reset))

(ert-deftest ende-test/chat-capabilities-checkpoint-and-replay-are-exact ()
  (let* ((directory (make-temp-file "ende-chat-capabilities-" t))
         (user-emacs-directory directory)
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory))
         (text "(capabilities\n (tools \"read_file\"))\nExact snapshot λ\n")
         (job (ende--make-job :type 'chat
                              :target (ende-target-create :buffer (current-buffer) :start (point-min)
                                                          :end (point-max) :review-policy 'ignore)
                              :instruction (list :request-id "r" :question-id "q" :response-level 2
                                                 :tool-store-file ende-tool-store-file))))
    (unwind-protect
        (let* ((entry (ende-transcript-record-capabilities job text))
               (id (plist-get (ende-transcript-entry-data entry) :item-id))
               (rendered (ende-chat--render-transcript job)))
          (cl-letf (((symbol-function 'ende-tool-store--save-protocol-item)
                     (lambda (&rest _) (ert-fail "Rendering must not store")))
                    ((symbol-function 'ende-chat-config-capabilities)
                     (lambda (&rest _) (ert-fail "Replay must not regenerate"))))
            (ende-chat--checkpoint-transcript job)
            (should (equal rendered (cadr (ende-chat--read-recovery-file
                                          (plist-get (ende-job-instruction job) :recovery-file)))))
            (should-not (string-match-p "Exact snapshot" rendered))
            (cl-labels
                ((replay (source)
                   (with-temp-buffer
                     (org-mode)
                     (insert "* Question\n:PROPERTIES:\n:ENDE_CHAT_ID: q\n:END:\n" source)
                     (let* ((document (ende-chat--build-document))
                            (work (car (ende-chat--request-work-sections document "r"))))
                       (ende-chat--validate-generated-work-section document work)
                       (ende-chat--protocol-work-messages document work)))))
              (should (equal (replay rendered) (list (ende-content-capabilities text))))
              (dolist (edit '(("ENDE_PROTOCOL_PROVIDER: ende" . "ENDE_PROTOCOL_PROVIDER: openai-responses")
                              ("ENDE_PROTOCOL_ITEM_KIND: capabilities" . "ENDE_PROTOCOL_ITEM_KIND: opaque-reasoning")
                              ("ENDE_CHAT_REPLY_TO: q" . "ENDE_CHAT_REPLY_TO: other")
                              ("Agent: Capabilities" . "Agent: Opaque")
                              ("ENDE_PROTOCOL_ITEM_ID:" . "ENDE_ROLE: system\n:ENDE_PROTOCOL_ITEM_ID:")))
                (should-error (replay (string-replace (car edit) (cdr edit) rendered))))
              (should-error (replay (concat rendered "Injected body\n")))
              (should-error
               (replay (string-replace "*** Agent: Capabilities"
                                       "*** Earlier child\n*** Agent: Capabilities" rendered)))
              (ende-tool-store--call-with-database
               t (lambda (database)
                   (sqlite-execute database "DELETE FROM protocol_items WHERE id = ?" (vector id))))
              (should-error (replay rendered)))))
      (delete-directory directory t))))

(defun ende-test--tool-headlines (document kind)
  "Return tool references of KIND in DOCUMENT order."
  (cl-remove-if-not
   (if (eq kind 'call)
       (lambda (headline) (ende-chat--tool-call-protocol-p document headline))
     (lambda (headline) (ende-chat--tool-result-protocol-p document headline)))
   (ende-chat--document-headlines document)))

(defun ende-test--message-property-p (message property)
  "Return non-nil when plist MESSAGE has PROPERTY."
  (and (not (stringp (car-safe message)))
       (plist-member message property)))

(defun ende-test--stored-tool-messages (messages)
  "Return assistant tool-call messages from serialized MESSAGES."
  (cl-remove-if-not
   (lambda (message)
     (and (equal (plist-get message :role) "assistant")
          (ende-test--message-property-p message :tool-calls)))
   messages))

(ert-deftest ende-test/chat-editable-history-preserves-roles-and-tool-turns ()
  (dolist (final-role '(nil "user"))
    (ende-test--reset)
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "* Topic\n** Question\nLook up a source.\n")
          (ende-test--stored-tool-history
           (list (cons '(:id "history-call" :name "read_file"
                         :arguments "{\"path\":\"source.el\"}")
                       "HISTORY_RESULT"))
           (ende-chat--normalize-response
            (concat "Checking the source.\n"
                    "* User note\nUser-owned reference.\n"
                    "* Private note\nHidden generated detail.\n"
                    "* Resumed assistant\nAssistant continuation.\n"
                    "#+begin_src org\n* Literal heading\n"
                    "#+ENDE_ARTIFACT: literal-not-an-artifact\n")
            3 t))
          (ende-test--chat-goto "**** User note")
          (org-entry-put nil ende-chat-role-property "user")
          (goto-char (point-min))
          (search-forward "User-owned reference.")
          (end-of-line)
          (insert "\n#+begin_example\n,* User-authored escape\n#+end_example")
          (ende-test--chat-goto "**** Private note")
          (org-entry-put nil ende-chat-visibility-property "hidden")
          (ende-test--chat-goto "** Agent: Reply")
          (if final-role
              (progn
                (org-entry-put nil ende-chat-role-property final-role)
                (forward-line 1)
                (search-forward "Final stored answer.")
                (replace-match "User correction retaining request metadata."))
            (org-cut-subtree))
          (goto-char (point-max))
          (insert "** User follow-up\n:PROPERTIES:\n:ENDE_ROLE: user\n:END:\n"
                  "User follow-up text.\n"
                  "** Later question\nWhat next?\n")
          (ende-test--chat-goto "** Later question")
          (set-buffer-modified-p nil)
          (let* ((before (buffer-string))
                 (messages (ende-chat-context-at-point))
                 (roles (mapcar #'ende-content-role messages))
                 (text (ende-chat--render-context messages))
                 (turn (car (ende-test--stored-tool-messages messages)))
                 (user (cl-find-if
                        (lambda (message)
                          (string-match-p "User-owned reference"
                                          (ende-content-readable
                                           (ende-content-body message))))
                        messages)))
            (should (equal roles
                           (append '("user" "assistant" "user" "assistant" "tool")
                                   (if final-role '("user" "user" "user")
                                     '("user" "user")))))
            (should (equal (ende-content-role user) "user"))
            (should (string-match-p "\\*\\*\\*\\* User note"
                                    (ende-content-body user)))
            (should (string-match-p ",\\* User-authored escape"
                                    (ende-content-body user)))
            (should (string-match-p "\\* Resumed assistant"
                                    (plist-get turn :content)))
            (should (string-match-p "\n\\* Literal heading"
                                    (plist-get turn :content)))
            (should (string-match-p "literal-not-an-artifact"
                                    (plist-get turn :content)))
            (should-not (string-match-p "end_src" (plist-get turn :content)))
            (should (equal (plist-get (car (plist-get turn :tool-calls)) :id)
                           "history-call"))
            (should (equal (plist-get (nth 4 messages) :tool-call-id)
                           "history-call"))
            (should (equal (plist-get (nth 4 messages) :content)
                           "HISTORY_RESULT"))
            (should-not (string-match-p "Hidden generated detail" text))
            (when final-role
              (should (equal (ende-content-role (nth 5 messages)) "user"))
              (should (string-match-p "User correction"
                                      (ende-content-body (nth 5 messages)))))
            (should (equal before (buffer-string)))
            (should-not (buffer-modified-p))))
      (ende-test--reset))))

(ert-deftest ende-test/tool-store-org-setting-initializes-and-refreshes ()
  (let* ((directory (make-temp-file "ende-tool-store-org-" t))
         (ende-tool-store-file (expand-file-name "global.sqlite3" directory)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (setq buffer-file-name (expand-file-name "chat.org" directory))
          (setq default-directory temporary-file-directory)
          (insert "* Conversation\n** Settings elsewhere\n"
                  "#+begin_src text\n#+ENDE_TOOL_STORE_FILE: ignored.sqlite3\n#+end_src\n"
                  "#+begin_example\n#+ENDE_TOOL_STORE_FILE: ignored-too.sqlite3\n#+end_example\n")
          (ende-mode 1)
          (should-not ende-tool-store--local-file)
          (should (equal (ende-tool-store--filename) ende-tool-store-file))
          (goto-char (point-max))
          (insert "#+ENDE_TOOL_STORE_FILE: selected.sqlite3\n")
          (ende-mode 1)
          (should (equal (ende-tool-store--filename)
                         (expand-file-name "selected.sqlite3" directory)))
          (goto-char (point-max))
          (forward-line -1)
          (delete-region (point) (point-max))
          (insert "#+ENDE_TOOL_STORE_FILE: refreshed.sqlite3\n")
          (forward-line -1)
          (org-ctrl-c-ctrl-c)
          (should (equal (ende-tool-store--filename)
                         (expand-file-name "refreshed.sqlite3" directory)))
          (should (= (cl-count #'ende-tool-store--initialize-buffer org-mode-hook) 1))
          (ende-mode -1)
          (should-not (memq #'ende-tool-store--initialize-buffer org-mode-hook))
          (should-not (local-variable-p 'ende-tool-store--local-file))
          (org-mode)
          (should-not ende-tool-store--local-file)
          (ende-mode 1)
          (should (equal (ende-tool-store--filename)
                         (expand-file-name "refreshed.sqlite3" directory)))
          (dotimes (_ 2) (ende-reload))
          (should ende-mode)
          (should (= (cl-count #'ende-tool-store--initialize-buffer org-mode-hook) 1))
          (should (equal (ende-tool-store--filename)
                         (expand-file-name "refreshed.sqlite3" directory)))
          (ende-mode -1)
          (should-not (memq #'ende-tool-store--initialize-buffer org-mode-hook))
          (should-not (local-variable-p 'ende-tool-store--local-file))
          (ende-mode 1)
          (should (= (cl-count #'ende-tool-store--initialize-buffer org-mode-hook) 1))
          (should (equal (ende-tool-store--filename)
                         (expand-file-name "refreshed.sqlite3" directory)))
          (goto-char (point-max))
          (let ((start (point)))
            (insert "#+ENDE_TOOL_STORE_FILE: duplicate.sqlite3\n")
            (should-error (ende-tool-store--initialize-buffer) :type 'user-error)
            (delete-region start (point-max)))
          (forward-line -1)
          (delete-region (point) (point-max))
          (insert "#+ENDE_TOOL_STORE_FILE:\n")
          (should-error (ende-tool-store--initialize-buffer) :type 'user-error)
          (forward-line -1)
          (delete-region (point) (point-max))
          (insert "#+ENDE_TOOL_STORE_FILE: relative.sqlite3\n")
          (setq buffer-file-name nil)
          (should-error (ende-tool-store--initialize-buffer) :type 'user-error))
      (delete-directory directory t))))

(ert-deftest ende-test/chat-inspection-observes-sections-without-submitting ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Should not be called"))))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (org-mode)
            (insert "Document preamble.\n* Topic\n** Question\nOriginal question.\n")
            (ende-test--stored-tool-history
             (list (cons '(:id "inspect-call" :name "read_file" :arguments "{}")
                         "INSPECT_RESULT"))
             '(:content "Checking.\n**** Work detail\nWork reference."))
            (goto-char (point-max))
            (insert "*** Reply reference\nAssistant reference.\n"
                    "*** User correction\n:PROPERTIES:\n:ENDE_ROLE: user\n:END:\n"
                    "Independent correction.\n"
                    "*** Private\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n"
                    "INSPECT_PRIVATE\n"
                    "** Follow-up\nSelected user body.\n"
                    "*** Reference\nSelected user reference.\n"
                    "*** Independent turn\n:PROPERTIES:\n:ENDE_ROLE: user\n:END:\n"
                    "INSPECT_LATER_CHILD\n"
                    "** Later question\nINSPECT_LATER_SIBLING\n"
                    (ende-chat--assistant-text
                     2 "later-question" "later-request" ""
                     '(:content "INSPECT_LATER_REPLY")))
            (dolist (heading '(nil "** Agent: Work" "**** Work detail"
                               "** Agent: Reply" "*** User correction"
                               "** Follow-up"))
              (if heading (ende-test--chat-goto heading)
                (goto-char (point-min)))
              (set-buffer-modified-p (equal heading "** Agent: Work"))
              (let* ((source (current-buffer))
                     (before (buffer-string))
                     (modified (buffer-modified-p))
                     (cursor (point))
                     (queue (copy-sequence ende-queue))
                     (next-id ende-chat--next-id)
                     (messages (ende-chat-context-at-point))
                     (text (ende-chat--render-context messages))
                     (preview (ende-chat--preview-messages (ende-chat--build-document)))
                     (work (member heading '("** Agent: Work" "**** Work detail"))))
                (if (null heading)
                    (should-not messages)
                  (should (string-match-p "INSPECT_RESULT" text))
                  (should (equal (mapcar #'ende-content-role messages)
                                 (append '("user" "assistant" "tool")
                                         (unless work '("assistant" "user"))
                                         (when (equal heading "** Follow-up")
                                           '("user")))))
                  (if work
                      (should-not (string-match-p "Final stored answer" text))
                    (should (string-match-p "Final stored answer" text)))
                  (if (equal heading "** Follow-up")
                      (progn
                        (should (string-match-p "Selected user body" text))
                        (should (string-match-p "Selected user reference" text)))
                    (should-not (string-match-p "Selected user body" text))
                    (should-error (ende-ask) :type 'user-error)))
                (should-not (string-match-p "INSPECT_PRIVATE\\|INSPECT_LATER" text))
                (save-current-buffer
                  (ende-inspect-context-at-point))
                (with-current-buffer "*ende context*"
                  (should buffer-read-only)
                  (should (derived-mode-p 'special-mode))
                  (should (equal (buffer-string)
                                 (ende-chat--render-context preview))))
                (with-current-buffer source
                  (should (equal before (buffer-string)))
                  (should (eq modified (buffer-modified-p)))
                  (should (= cursor (point))))
                (should (= next-id ende-chat--next-id))
                (should (equal queue ende-queue))
                (should-not (ende-running-jobs))
                (should-not ende-test--calls)))))
      (when (get-buffer "*ende context*")
        (kill-buffer "*ende context*"))
      (ende-test--reset))))

(ert-deftest ende-test/chat-inspect-context-renders-persisted-tool-history ()
  (ende-test--reset)
  (unwind-protect
      (with-temp-buffer
        (org-mode)
        (insert "* Topic\n"
                "** Earlier user\nEarlier user context.\n"
                "** Earlier assistant\n"
                ":PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n"
                "Earlier assistant context.\n"
                "** Question\nCurrent inspection question.\n")
        (ende-test--stored-tool-history
         (list (cons '(:id "provider-inspect-call" :name "read_file"
                       :arguments "{\"path\":\"ende-stream.el\",\"start_line\":12,\"line_count\":3}")
                     "{\"ok\":true,\"content\":\"INSPECTED_TOOL_RESULT\"}")))
        (goto-char (point-max))
        (insert "** Follow-up\nFollow-up question.\n")
        (ende-test--chat-goto "** Follow-up")
        (let ((source (current-buffer))
              (source-text (buffer-string))
              (queued-before (length ende-queue))
              (conversation
               (ende-chat--render-context (ende-chat-context-at-point))))
          (ende-inspect-context-at-point)
          (with-current-buffer "*ende context*"
            (let ((text (buffer-string)))
              (should (derived-mode-p 'special-mode))
              (should buffer-read-only)
              (should (string-match-p (regexp-quote conversation) text))
              (should (string-match-p (regexp-quote "(capabilities (self") text))
              (should (string-match-p
                       (regexp-quote "Answer the user's requests using the supplied role-tagged conversation.")
                       text))
              (let ((positions
                     (mapcar (lambda (phrase)
                               (string-match (regexp-quote phrase) conversation))
                             '("Tool call: read_file" "TOOL RESULT"
                               "INSPECTED_TOOL_RESULT" "Final stored answer"))))
                (should (and (cl-every #'numberp positions)
                             (cl-every #'< positions (cdr positions)))))))
          (should (= queued-before (length ende-queue)))
          (should (equal source-text
                         (with-current-buffer source (buffer-string))))))
    (when (get-buffer "*ende context*")
      (kill-buffer "*ende context*"))
    (ende-test--reset)))


(ert-deftest ende-test/chat-parallel-tool-history-keeps-payloads-out-of-org ()
  (ende-test--reset)
  (unwind-protect
      (let* ((raw-a "{ \"path\" : \"alpha.el\", \"proof\" : \"RAW_ARGS_ALPHA\" }")
             (raw-b (json-encode
                     `((path . ,(concat "beta/" (make-string 240 ?b)))
                       (proof . "RAW_ARGS_BETA"))))
             (result-a "{\"body\":\"RAW_RESULT_ALPHA\",\"line\":1}")
             (result-b "{\"body\":\"RAW_RESULT_BETA\",\"line\":2}")
             (specs
              (list (cons (list :id "provider-A" :name "read_file"
                                :arguments raw-a)
                          result-a)
                    (cons (list :id "provider-B" :name "read_file"
                                :arguments raw-b)
                          result-b))))
        (with-temp-buffer
          (org-mode)
          (insert "* Topic\n** Question\nInspect both files.\n")
          (ende-test--stored-tool-history specs)
          (insert "** Follow-up\nWhat did they contain?\n")
          (let* ((document (ende-chat--build-document))
                 (calls (ende-test--tool-headlines document 'call))
                 (results (ende-test--tool-headlines document 'result))
                 (first-id (ende-chat--property
                            document (car calls) :tool-execution-id))
                 (second-id (ende-chat--property
                             document (cadr calls) :tool-execution-id))
                 (result-a
                  (cl-find-if
                   (lambda (headline)
                     (equal (ende-chat--property
                             document headline :tool-execution-id)
                            first-id))
                   results))
                 (result-b
                  (cl-find-if
                   (lambda (headline)
                     (equal (ende-chat--property
                             document headline :tool-execution-id)
                            second-id))
                   results))
                 (result-b-end
                  (copy-marker (org-element-property :end result-b)))
                 (result-a-text
                  (buffer-substring-no-properties
                   (org-element-property :begin result-a)
                   (org-element-property :end result-a))))
            (delete-region (org-element-property :begin result-a)
                           (org-element-property :end result-a))
            (goto-char result-b-end)
            (insert result-a-text)
            (set-marker result-b-end nil))
          (let* ((org-text (buffer-string))
                   (document (ende-chat--build-document))
                   (call-headlines (ende-test--tool-headlines document 'call))
                   (result-headlines (ende-test--tool-headlines document 'result))
                   (execution-ids
                    (mapcar (lambda (headline)
                              (ende-chat--property
                               document headline :tool-execution-id))
                            call-headlines)))
              (should (= (length call-headlines) 2))
              (should (= (length result-headlines) 2))
              (should (= (length (delete-dups (copy-sequence execution-ids))) 2))
              (should (string-match-p "path=\\\"alpha.el\\\"" org-text))
              (should (string-match-p "path=" org-text))
              (should-not (string-match-p (regexp-quote raw-a) org-text))
              (should-not (string-match-p (regexp-quote raw-b) org-text))
              (should-not (string-match-p (regexp-quote result-a) org-text))
              (should-not (string-match-p (regexp-quote result-b) org-text))
              (should-not (string-match-p "ENDE_TOOL_CALL_ID" org-text))
              (dolist (headline call-headlines)
                (should (<= (string-width
                             (org-element-property :raw-value headline)) 180)))
              (ende-test--chat-goto "** Follow-up")
              (let* ((messages (ende-chat-context-at-point))
                     (assistant (car (ende-test--stored-tool-messages messages)))
                     (tool-results
                      (cl-remove-if-not
                       (lambda (message)
                         (equal (plist-get message :role) "tool"))
                       messages))
                     (stored-calls (plist-get assistant :tool-calls)))
                (should (= (length (ende-test--stored-tool-messages messages)) 1))
                (should (equal (plist-get assistant :content)
                               "Checking both sources."))
                (should (equal (mapcar (lambda (call) (plist-get call :id))
                                       stored-calls)
                               '("provider-A" "provider-B")))
                (should (equal (mapcar (lambda (call)
                                        (plist-get call :arguments))
                                      stored-calls)
                               (mapcar (lambda (entry)
                                         (plist-get (car entry) :arguments))
                                       specs)))
                (should (equal (mapcar (lambda (message)
                                          (plist-get message :tool-call-id))
                                        tool-results)
                                '("provider-B" "provider-A")))
                (should (equal (mapcar (lambda (message)
                                          (plist-get message :content))
                                        tool-results)
                                (list result-b result-a)))
              (should (equal (cdr (car (last messages)))
                             "** Follow-up\nWhat did they contain?\n"))))))
    (ende-test--reset)))

(ert-deftest ende-test/chat-org-edits-control-complete-tool-exchanges ()
  (ende-test--reset)
  (unwind-protect
      (with-temp-buffer
        (org-mode)
        (insert "* Topic\n** Question\nInspect both files.\n")
        (let* ((raw-a "{\"path\":\"a.el\"}")
               (raw-b "{\"path\":\"b.el\"}")
               (calls
                (ende-test--stored-tool-history
                 (list (cons (list :id "provider-A" :name "read_file"
                                   :arguments raw-a)
                             "RESULT_A")
                       (cons (list :id "provider-B" :name "read_file"
                                   :arguments raw-b)
                             "RESULT_B"))))
               (original-records
                (mapcar (lambda (call)
                          (let ((id (ende-tools-call-value call :execution-id)))
                            (cons (ende-tool-store-get id 'request)
                                  (ende-tool-store-get id 'result))))
                        calls)))
          (insert "** Follow-up\nContinue.\n")
          (buffer-enable-undo)
          (let* ((document (ende-chat--build-document))
                 (call-a
                  (cl-find-if
                   (lambda (headline)
                     (equal (ende-chat--property
                             document headline :tool-execution-id)
                            (ende-tools-call-value (car calls) :execution-id)))
                   (ende-test--tool-headlines document 'call))))
            (goto-char (org-element-property :begin call-a))
            (org-edit-headline "--> read_file: user-edited summary")
            (ende-test--chat-goto "** Follow-up")
            (let* ((messages (ende-chat-context-at-point))
                   (calls-in-history
                    (cl-loop for message in (ende-test--stored-tool-messages messages)
                             append (plist-get message :tool-calls))))
              (should (equal (mapcar (lambda (call)
                                      (plist-get call :arguments))
                                    calls-in-history)
                             (list raw-a raw-b)))))
          (let* ((document (ende-chat--build-document))
                 (result-a
                  (cl-find-if
                   (lambda (headline)
                     (equal (ende-chat--property
                             document headline :tool-execution-id)
                            (ende-tools-call-value (car calls) :execution-id)))
                   (ende-test--tool-headlines document 'result))))
            (undo-boundary)
            (delete-region (org-element-property :begin result-a)
                           (org-element-property :end result-a))
            (undo-boundary)
            (ende-test--chat-goto "** Follow-up")
            (let* ((messages (ende-chat-context-at-point))
                   (calls-in-history
                    (cl-loop for message in (ende-test--stored-tool-messages messages)
                             append (plist-get message :tool-calls))))
              (should (equal (mapcar (lambda (call) (plist-get call :id))
                                     calls-in-history)
                             '("provider-B")))
              (should (equal (mapcar (lambda (message)
                                       (plist-get message :content))
                                     (cl-remove-if-not
                                      (lambda (message)
                                        (equal (plist-get message :role) "tool"))
                                      messages))
                             '("RESULT_B"))))
            (undo)
            (ende-test--chat-goto "** Follow-up")
            (let ((messages (ende-chat-context-at-point)))
              (should (= (length (cl-loop for message in
                                           (ende-test--stored-tool-messages messages)
                                           append (plist-get message :tool-calls)))
                         2)))
            (let* ((document (ende-chat--build-document))
                   (call-b
                    (cl-find-if
                     (lambda (headline)
                       (equal (ende-chat--property
                               document headline :tool-execution-id)
                              (ende-tools-call-value (cadr calls) :execution-id)))
                     (ende-test--tool-headlines document 'call)))
                   (result-b
                    (cl-find-if
                     (lambda (headline)
                       (equal (ende-chat--property
                               document headline :tool-execution-id)
                              (ende-tools-call-value (cadr calls) :execution-id)))
                     (ende-test--tool-headlines document 'result)))
                   (call-copy (buffer-substring-no-properties
                               (org-element-property :begin call-b)
                               (org-element-property :end call-b)))
                   (result-copy (buffer-substring-no-properties
                                 (org-element-property :begin result-b)
                                 (org-element-property :end result-b)))
                   (final
                    (cl-find-if
                     (lambda (headline)
                       (and (ende-chat--assistant-protocol-p document headline)
                            (null (ende-chat--work-ancestor document headline))))
                     (ende-chat--document-headlines document))))
              (goto-char (org-element-property :begin final))
              (insert call-copy result-copy))
            (ende-test--chat-goto "** Follow-up")
            (let ((messages (ende-chat-context-at-point)))
              (should (= (length (cl-loop for message in
                                           (ende-test--stored-tool-messages messages)
                                           append (plist-get message :tool-calls)))
                         3)))
            (let* ((document (ende-chat--build-document))
                   (copied-call
                    (car (last (ende-test--tool-headlines document 'call)))))
              (undo-boundary)
              (delete-region (org-element-property :begin copied-call)
                             (org-element-property :end copied-call))
              (undo-boundary)
              (ende-test--chat-goto "** Follow-up")
              (let ((messages (ende-chat-context-at-point)))
                (should (= (length (cl-loop for message in
                                             (ende-test--stored-tool-messages messages)
                                             append (plist-get message :tool-calls)))
                           2)))
              (undo)
              (ende-test--chat-goto "** Follow-up")
              (let ((messages (ende-chat-context-at-point)))
                (should (= (length (cl-loop for message in
                                             (ende-test--stored-tool-messages messages)
                                             append (plist-get message :tool-calls)))
                           3)))
              (should (equal original-records
                             (mapcar
                              (lambda (call)
                                (let ((id (ende-tools-call-value
                                           call :execution-id)))
                                  (cons (ende-tool-store-get id 'request)
                                        (ende-tool-store-get id 'result))))
                               calls)))))))
    (ende-test--reset)))

(ert-deftest ende-test/chat-tool-pairing-stops-at-assistant-turn-boundaries ()
  (ende-test--reset)
  (unwind-protect
      (with-temp-buffer
        (org-mode)
        (insert "* Topic\n** Question\nInspect these files.\n")
        (let* ((question-id "question-boundaries")
               (request-id "request-boundaries")
               (call-a (ende-chat--prepare-tool-call
                        '(:id "provider-A" :name "read_file"
                          :arguments "{\"path\":\"a.el\"}")))
               (call-b (ende-chat--prepare-tool-call
                        '(:id "provider-B" :name "read_file"
                          :arguments "{\"path\":\"b.el\"}")))
               (call-a-text (ende-chat--tool-text 'call 3 request-id call-a)))
          (ende-chat--store-tool-result call-a "RESULT_A")
          (ende-chat--store-tool-result call-b "RESULT_B")
          (insert (ende-chat--work-text 2 question-id request-id)
                  (ende-chat--assistant-text
                   3 question-id request-id ""
                   '(:content "First turn prose"))
                  call-a-text
                  call-a-text
                  (ende-chat--tool-text 'result 3 request-id call-a)
                  (ende-chat--assistant-text
                   3 question-id request-id ""
                   '(:content "Second turn prose"))
                  (ende-chat--tool-text 'call 3 request-id call-b)
                  (ende-chat--tool-text 'result 3 request-id call-b)
                  (ende-chat--assistant-text
                   2 question-id request-id "" '(:content "Final answer.")))
          (save-excursion
            (goto-char (point-min))
            (re-search-forward "^\\*\\* Agent: Work")
            (org-back-to-heading t)
            (org-entry-delete nil ende-chat-state-property))
          (insert "** Follow-up\nContinue from complete history.\n")
          (let* ((document (ende-chat--build-document))
                 (result-a
                  (cl-find-if
                   (lambda (headline)
                     (equal (ende-chat--property
                             document headline :tool-execution-id)
                            (ende-tools-call-value call-a :execution-id)))
                   (ende-test--tool-headlines document 'result)))
                 (result-a-copy
                  (buffer-substring-no-properties
                   (org-element-property :begin result-a)
                   (org-element-property :end result-a))))
            (delete-region (org-element-property :begin result-a)
                           (org-element-property :end result-a))
            (let* ((updated (ende-chat--build-document))
                   (call-b
                    (cl-find-if
                     (lambda (headline)
                       (equal (ende-chat--property
                               updated headline :tool-execution-id)
                              (ende-tools-call-value call-b :execution-id)))
                     (ende-test--tool-headlines updated 'call))))
              (goto-char (org-element-property :end call-b))
              (insert result-a-copy)))
          (ende-test--chat-goto "** Follow-up")
          (let* ((messages (ende-chat-context-at-point))
                 (tool-turns (ende-test--stored-tool-messages messages))
                 (tool-results
                  (cl-remove-if-not
                   (lambda (message)
                     (equal (plist-get message :role) "tool"))
                   messages))
                 (first-prose
                  (cl-find-if
                   (lambda (message)
                     (and (equal (ende-content-role message) "assistant")
                          (string-match-p
                           "First turn prose"
                           (ende-content-readable
                            (ende-content-body message)))))
                   messages)))
            (should first-prose)
            (should (= (length tool-turns) 1))
            (should (equal (plist-get (car tool-turns) :content)
                           "Second turn prose"))
            (should (equal (mapcar (lambda (call)
                                    (plist-get call :id))
                                  (plist-get (car tool-turns) :tool-calls))
                           '("provider-B")))
            (should (equal (mapcar (lambda (message)
                                    (plist-get message :content))
                                  tool-results)
                           '("RESULT_B"))))))
    (ende-test--reset)))

(ert-deftest ende-test/chat-omits-only-executions-with-missing-payloads ()
  (ende-test--reset)
  (unwind-protect
      (let (notices)
        (with-temp-buffer
          (org-mode)
          (insert "* Topic\n** Question\nInspect both files.\n")
          (let* ((calls
                  (ende-test--stored-tool-history
                   (list (cons '(:id "provider-A" :name "read_file"
                                 :arguments "{\"path\":\"a.el\"}")
                               "RESULT_A")
                         (cons '(:id "provider-B" :name "read_file"
                                 :arguments "{\"path\":\"b.el\"}")
                               "RESULT_B"))))
                 (database (sqlite-open ende-tool-store-file))
                 (missing-id (ende-tools-call-value (car calls) :execution-id)))
            (unwind-protect
                (sqlite-execute
                 database
                 "DELETE FROM tool_payloads WHERE execution_id = ? AND kind = 'result'"
                 (vector missing-id))
              (sqlite-close database)))
          (insert "** Follow-up\nContinue from available history.\n")
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest arguments)
                       (let ((text (apply #'format format-string arguments)))
                          (when (string-match-p "Some protocol payloads are unavailable" text)
                            (setq notices (cons text notices)))
                          text))))
            (ende-test--chat-goto "** Follow-up")
            (let* ((messages (ende-chat-context-at-point))
                   (assistant (car (ende-test--stored-tool-messages messages)))
                   (calls (plist-get assistant :tool-calls))
                   (results
                    (cl-remove-if-not
                     (lambda (message)
                       (equal (plist-get message :role) "tool"))
                     messages)))
              (should (equal (mapcar (lambda (call) (plist-get call :id)) calls)
                             '("provider-B")))
              (should (equal (mapcar (lambda (message)
                                       (plist-get message :tool-call-id))
                                     results)
                             '("provider-B")))
              (should (equal (mapcar (lambda (message)
                                       (plist-get message :content))
                                     results)
                             '("RESULT_B")))
                (should (= (length notices) 1))))))
    (ende-test--reset)))

(ert-deftest ende-test/chat-omits-empty-tool-only-turns-after-reference-deletion ()
  (ende-test--reset)
  (unwind-protect
      (with-temp-buffer
        (org-mode)
        (insert "* Topic\n** Question\nRun the lookup.\n")
        (let* ((question-id "question-empty-turn")
               (request-id "request-empty-turn")
               (call (ende-chat--prepare-tool-call
                      '(:id "provider-empty" :name "read_file"
                        :arguments "{\"path\":\"empty.el\"}"))))
          (ende-chat--store-tool-result call "EMPTY_RESULT")
          (insert (ende-chat--work-text 2 question-id request-id)
                  (ende-chat--tool-text 'call 3 request-id call)
                  (ende-chat--tool-text 'result 3 request-id call)
                  (ende-chat--assistant-text
                   2 question-id request-id "" '(:content "Final answer.")))
          (save-excursion
            (goto-char (point-min))
            (re-search-forward "^\\*\\* Agent: Work")
            (org-back-to-heading t)
            (org-entry-delete nil ende-chat-state-property))
          (insert "** Follow-up\nContinue.\n")
          (let* ((document (ende-chat--build-document))
                 (call-ref (car (ende-test--tool-headlines document 'call)))
                 (result-ref (car (ende-test--tool-headlines document 'result))))
            (delete-region (org-element-property :begin result-ref)
                           (org-element-property :end result-ref))
            (delete-region (org-element-property :begin call-ref)
                           (org-element-property :end call-ref)))
          (ende-test--chat-goto "** Follow-up")
          (let* ((messages (ende-chat-context-at-point))
                 (text (ende-test--chat-context-text messages)))
            (should-not (ende-test--chat-protocol-messages messages))
            (should (string-match-p "Final answer" text))
            (should (string-match-p "Continue" text)))))
    (ende-test--reset)))

(ert-deftest ende-test/chat-expired-tool-history-is-omitted-once-and-never-replayed ()
  (ende-test--reset)
  (unwind-protect
      (let (calls-to-tools notices replayed)
        (with-temp-buffer
          (org-mode)
          (insert "* Topic\n** Question\nCheck these records.\n")
          (setq calls-to-tools
                (ende-test--stored-tool-history
                 (list (cons '(:id "provider-A" :name "read_file"
                               :arguments "{\"path\":\"a.el\"}")
                             "RESULT_A")
                       (cons '(:id "provider-B" :name "read_file"
                               :arguments "{\"path\":\"b.el\"}")
                             "RESULT_B"))))
          (insert "** Follow-up\nUse the surviving prose.\n")
          (let ((file (expand-file-name ende-tool-store-file)))
            (delete-file file)
            (dolist (suffix '("-wal" "-shm" "-journal"))
              (when (file-exists-p (concat file suffix))
                (delete-file (concat file suffix))))
             (cl-letf (((symbol-function 'message)
                       (lambda (format-string &rest arguments)
                         (let ((text (apply #'format format-string arguments)))
                           (when (string-match-p "Some protocol payloads are unavailable" text)
                             (push text notices))
                            text)))
                       ((symbol-function 'ende-tools-call-async)
                        (lambda (&rest _arguments)
                          (setq replayed t)
                          (error "expired tool replayed"))))
              (ende-test--chat-goto "** Follow-up")
              (let* ((messages (ende-chat-context-at-point))
                     (text (prin1-to-string messages)))
                (should-not (ende-test--chat-protocol-messages messages))
                (should (string-match-p "Checking both sources" text))
                (should (string-match-p "Final stored answer" text))
                (should (string-match-p "Use the surviving prose" text))
                (should (= (length notices) 1))
                (should-not replayed))
              (should-not (file-exists-p file))
              (let* ((new-call
                      (ende-chat--prepare-tool-call
                       '(:id "provider-A" :name "read_file"
                         :arguments "{\"path\":\"new.el\"}")))
                     (new-id (ende-tools-call-value new-call :execution-id)))
                (should (file-exists-p file))
                (should-not (member new-id
                                   (mapcar (lambda (call)
                                             (ende-tools-call-value
                                              call :execution-id))
                                           calls-to-tools)))
                (goto-char (point-max))
                (insert "\n" (ende-chat--tool-text 'call
                               3 "request-new" new-call))
                (goto-char (point-min))
                (search-forward
                 (concat ende-chat-tool-execution-id-property ": " new-id))
                (org-back-to-heading t)
                (ende-chat-inspect-tool-at-point)
                (with-current-buffer "*ende tool payload*"
                  (should buffer-read-only)
                  (should (string-match-p "Provider call ID: provider-A"
                                          (buffer-string)))
                   (should (string-match-p "new.el" (buffer-string)))))))))
    (ende-test--reset)))

(defun ende-test--register-store-boundary-tool (handler)
  "Register a rootless side-effecting tool using HANDLER."
  (ende-tool-register 'ende_test_payload_boundary "Store boundary test tool"
                      ende-tools--empty-object-schema handler
                      '(:resource-kind none :requires-root nil)))

(ert-deftest ende-test/chat-switching-stores-preserves-context-and-freezes-async-storage ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-chat-store-switch-" t))
         (selected (expand-file-name "selected.sqlite3" directory))
         (ende-tools--registry (copy-sequence ende-tools--registry))
         (ende-llm-function
          (ende-test--fake-llm
           '((:tool-calls ((:id "new-call" :name "ende_test_payload_boundary"
                           :arguments "{}"))) "Continued answer") t))
         pending notices)
    (ende-tool-register
     'ende_test_payload_boundary "Async store test" ende-tools--empty-object-schema
     (lambda (_arguments _root callback) (setq pending callback))
     '(:resource-kind none :requires-root nil :async t))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (setq buffer-file-name (expand-file-name "chat.org" directory))
          (insert "#+ENDE_CHAT_STORAGE: expanded\n"
                  (ende-test--chat-config-block '((tools ende_test_payload_boundary)))
                  "* Topic\n** Question\nOriginal question.\n")
          (let ((old-calls
                 (ende-test--stored-tool-history
                  (list (cons '(:id "old-A" :name "read_file" :arguments "{}") "A")
                        (cons '(:id "old-B" :name "read_file" :arguments "{}") "B")))))
            (insert "** Follow-up\nContinue from the prose.\n")
            (save-excursion
              (goto-char (point-min))
              (insert "#+ENDE_TOOL_STORE_FILE: selected.sqlite3\n"))
            (ende-mode 1)
            (ende-test--chat-goto "** Follow-up")
            (cl-letf (((symbol-function 'message)
                       (lambda (format-string &rest arguments)
                         (let ((text (apply #'format format-string arguments)))
                           (when (equal text "Some protocol payloads are unavailable; omitting affected history")
                             (push text notices))
                           text))))
              (let* ((messages (ende-chat-context-at-point))
                     (text (prin1-to-string messages)))
                (should-not (ende-test--chat-protocol-messages messages))
                (dolist (prose '("Original question" "Checking both sources"
                                 "Final stored answer" "Continue from the prose"))
                  (should (string-match-p prose text)))
                (should (= (length notices) 1)))
              (setq notices nil)
              (let ((job (ende-ask)))
                (should (= (length notices) 1))
                (should (equal (plist-get (ende-job-instruction job) :tool-store-file)
                               selected))
                (with-temp-buffer
                  (ende-test--complete-call (car ende-test--calls)))
                (should pending)
                (setq ende-tool-store--local-file nil)
                (ende-queue-add-guidance job "Keep going.")
                (with-temp-buffer (funcall pending '(:ok t) nil))
                (ende-test--complete-call (nth 1 ende-test--calls))
                (should (eq (ende-job-state job) 'completed))
                (let* ((document (ende-chat--build-document))
                       (references (ende-test--tool-headlines document 'call))
                       (new-references (nthcdr (length old-calls) references)))
                  (should (= (length new-references) 2))
                  (dolist (reference new-references)
                    (let* ((id (ende-chat--property
                                document reference :tool-execution-id))
                           (execution (ende-tool-store-load-execution id selected)))
                      (should (plist-get execution :request-present-p))
                      (should (plist-get execution :result-present-p))
                      (should-not (ende-tool-store-get id 'request)))))))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-tool-store-failures-respect-execution-order ()
  (dolist (failure-kind '(request result))
    (ende-test--reset)
    (let* ((ende-tools--registry (copy-sequence ende-tools--registry))
           (effects 0)
           (call '(:id "provider-boundary" :name "ende_test_payload_boundary"
                   :arguments "{\"marker\":\"BOUNDARY_ARGS\"}"))
           (ende-llm-function
            (ende-test--fake-llm
             (list (list :tool-calls (list call)) "Must never be replayed") t))
           (original-put (symbol-function 'ende-tool-store-put)))
      (ende-test--register-store-boundary-tool
       (lambda (_arguments _root)
         (setq effects (1+ effects))
         "TOOL_SIDE_EFFECT_DONE"))
      (unwind-protect
          (with-temp-buffer
            (org-mode)
            (insert "#+ENDE_CHAT_STORAGE: expanded\n"
                    (ende-test--chat-config-block '((tools ende_test_payload_boundary)))
                    "* Topic\n** Question\nRun the test tool.\n")
            (ende-test--chat-goto "** Question")
            (let ((job (ende-ask)))
              (cl-letf (((symbol-function 'ende-tool-store-put)
                         (lambda (execution-id kind payload &rest options)
                           (if (eq kind failure-kind)
                               (error "%s-store-failed" kind)
                             (apply original-put execution-id kind payload options)))))
                (ende-test--complete-call (car ende-test--calls)))
              (should (eq (ende-job-state job) 'failed))
              (should (string-match-p
                       (format "%s-store-failed" failure-kind)
                       (ende-error-display-message (ende-job-error job))))
              (should (= (length ende-test--calls) 1))
              (let* ((document (ende-chat--build-document))
                     (tool-calls (ende-test--tool-headlines document 'call))
                     (tool-results (ende-test--tool-headlines document 'result)))
                (if (eq failure-kind 'request)
                    (progn
                      (should (= effects 0))
                      (should-not tool-calls)
                      (should-not tool-results))
                  (should (= effects 1))
                  (should (= (length tool-calls) 1))
                  (should-not tool-results)
                  (let ((execution-id
                         (ende-chat--property
                          document (car tool-calls) :tool-execution-id)))
                    (should (ende-tool-store-get execution-id 'request))
                    (should-not (ende-tool-store-get execution-id 'result)))))))
        (ende-test--reset)))))

(ert-deftest ende-test/tool-store-purge-confirms-selected-store-and-refuses-live-jobs ()
  (ende-test--reset)
  (let* ((directory (make-temp-file "ende-tool-store-purge-" t))
         (selected (expand-file-name "selected.sqlite3" directory))
         (other (expand-file-name "other.sqlite3" directory))
         (ende-tool-store-file other)
         (ende-llm-function (ende-test--fake-llm '("Done") t)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (setq buffer-file-name (expand-file-name "chat.org" directory))
          (ende-tool-store-put "other" 'request "other payload")
          (insert "#+ENDE_TOOL_STORE_FILE: selected.sqlite3\n"
                  "* Question\nProceed.\n")
          (ende-mode 1)
          (ende-tool-store-put "selected" 'request "selected payload")
          (ende-test--chat-goto "* Question")
          (ende-queue-pause)
          (let ((job (ende-ask)))
            (should (eq (ende-job-state job) 'queued))
            (should-not (plist-get (ende-job-instruction job) :tool-store-file))
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (prompt)
                         (should (string-match-p (regexp-quote selected) prompt))
                         t)))
              (should-error (ende-tool-store-purge) :type 'user-error)
              (should (file-exists-p selected)))
            (with-temp-buffer
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                (ende-tool-store-purge))
              (should-not (file-exists-p other))
              (should (file-exists-p selected))
              (ende-tool-store-put "other" 'request "other payload"))
            (ende-queue-resume)
            (should (eq (ende-job-state job) 'running))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
              (should-error (ende-tool-store-purge) :type 'user-error))
            (ende-test--complete-call (car ende-test--calls))
            (should (eq (ende-job-state job) 'completed)))
          (dolist (file (cdr (ende-file-sqlite-files selected)))
            (with-temp-file file (insert "sidecar")))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
            (ende-tool-store-purge)
            (should (file-exists-p selected)))
          (let ((text (buffer-string)))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
              (ende-tool-store-purge)
              (dolist (file (ende-file-sqlite-files selected))
                (should-not (file-exists-p file)))
              (should (equal (buffer-string) text))
              (should (equal (ende-tool-store-get "other" 'request other)
                             "other payload"))
              (should (string-match-p "does not exist"
                                      (ende-tool-store-purge))))))
      (ende-test--reset)
      (delete-directory directory t))))

(ert-deftest ende-test/chat-reexecutions-get-fresh-tool-execution-ids ()
  (ende-test--reset)
  (let* ((ende-tools--registry (copy-sequence ende-tools--registry))
         (effects 0)
         (call '(:id "provider-reused" :name "ende_test_payload_boundary"
                 :arguments "{\"marker\":\"same call\"}"))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :tool-calls (list call)) "First answer"
                 (list :tool-calls (list call)) "Second answer") t)))
    (ende-test--register-store-boundary-tool
     (lambda (_arguments _root)
       (setq effects (1+ effects))
       (format "result-%d" effects)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "#+ENDE_CHAT_STORAGE: expanded\n"
                  (ende-test--chat-config-block '((tools ende_test_payload_boundary)))
                  "* Topic\n** First\nRun the tool.\n"
                  "** Second\nRun it again.\n")
          (ende-test--chat-goto "** First")
          (let ((job (ende-ask)))
            (ende-test--complete-call (nth 0 ende-test--calls))
            (ende-test--complete-call (nth 1 ende-test--calls))
            (should (eq (ende-job-state job) 'completed)))
          (ende-test--chat-goto "** Second")
          (let ((job (ende-ask)))
            (ende-test--complete-call (nth 2 ende-test--calls))
            (ende-test--complete-call (nth 3 ende-test--calls))
            (should (eq (ende-job-state job) 'completed)))
          (let* ((document (ende-chat--build-document))
                 (references (ende-test--tool-headlines document 'call))
                 (execution-ids
                  (mapcar (lambda (headline)
                            (ende-chat--property
                             document headline :tool-execution-id))
                          references)))
            (should (= effects 2))
            (should (= (length execution-ids) 2))
            (should-not (equal (car execution-ids) (cadr execution-ids)))
            (should-not (string-match-p "provider-reused" (buffer-string)))
            (dolist (execution-id execution-ids)
              (let ((record (json-parse-string
                             (ende-tool-store-get execution-id 'request)
                             :object-type 'hash-table)))
                (should (equal (gethash "provider_call_id" record)
                               "provider-reused")))))
          (should (cl-some (lambda (message)
                             (ende-test--message-property-p message :tool-calls))
                           (ende-test--chat-protocol-messages
                            (plist-get (nth 2 ende-test--calls) :messages)))))
      (ende-test--reset))))

(defun ende-test--check-work-segment-lifecycle (request-id)
  "Split REQUEST-ID's two tool rounds and check reversible fenced replay."
  (let* ((file (ende-tool-store--filename))
         (document (ende-chat--build-document))
         (work (car (ende-chat--request-work-sections document request-id)))
         (question-id (ende-chat--property document work :reply-to))
         (second-call (nth 2 (ende-test--tool-headlines document 'call)))
         (response-id (ende-chat--property document second-call :response-id))
         (second-response
          (cl-find response-id (ende-chat--children document work)
                   :key (lambda (node) (ende-chat--property document node :response-id))
                   :test #'equal))
         (fence "** Agent: Context Fence\n:PROPERTIES:\n:ENDE_CHAT_CONTEXT_FENCE: t\n:ENDE_ROLE: assistant\n:END:\n\nSummary.\n\n"))
    (cl-labels
        ((context ()
           (ende-test--chat-goto "** Follow-up")
           (ende-chat-context-at-point))
         (wire (messages) (json-encode (vconcat (ende-codex--request-messages messages))))
         (validate ()
           (let* ((doc (ende-chat--build-document))
                  (segments (ende-chat--request-work-sections doc request-id)))
             (should (= (length segments) 2))
             (dolist (segment segments)
               (ende-chat--validate-generated-work-section doc segment))
             (should (equal (mapcar (lambda (segment) (ende-chat--property doc segment :id))
                                   segments)
                            '("segment-1" "segment-2")))))
         (reload-context ()
           (let ((source (buffer-string))
                 (expected (wire (context))))
             (with-temp-buffer
               (org-mode)
               (setq-local ende-tool-store--local-file file)
               (insert source)
               (validate)
               (should (equal (wire (context)) expected))))))
      (let ((original (wire (context))))
        (goto-char (org-element-property :begin second-response))
        (insert (ende-chat--work-text 2 question-id request-id))
        (setq document (ende-chat--build-document))
        (cl-loop for segment in (reverse (ende-chat--request-work-sections document request-id))
                 for id in '("segment-2" "segment-1")
                 do (goto-char (org-element-property :begin segment))
                 (org-entry-delete nil ende-chat-state-property)
                 (org-entry-put nil ende-chat-id-property id))
        (validate)
        (should (equal (wire (context)) original))
        (setq document (ende-chat--build-document))
        (let* ((segments (ende-chat--request-work-sections document request-id))
               (second (cadr segments))
               (events (ende-chat--protocol-work-messages document second))
               (last-turn (car (last (ende-test--stored-tool-messages events))))
               (last-call (car (last (plist-get last-turn :tool-calls))))
               (last-result (cl-find "tool" events :key #'ende-content-role :test #'equal :from-end t)))
          (should (equal (plist-get last-call :id) "call_4"))
          (should (equal (plist-get last-result :tool-call-id) (plist-get last-call :id)))
          (should (equal (gethash "result" (json-parse-string (plist-get last-result :content)))
                         "result-4"))
          (ende-test--chat-goto "** Agent: Reply")
          (should (eq (ende-chat--generated-section-owner
                       document (ende-chat--headline-at-point document))
                      second))
          (goto-char (org-element-property :begin second))
          (insert fence)
          ;; The fence selects only the second, independently closed multicall round.
          (should (equal (wire (cdr (butlast (context)))) (wire events))))
        (reload-context)
        (ende-test--chat-goto "** Agent: Context Fence")
        (delete-region (point) (+ (point) (length fence)))
        (validate)
        (should (equal (wire (context)) original))
        (reload-context)
        ;; A fence after Work excludes its reference, not the editable final reply.
        (ende-test--chat-goto "** Agent: Reply")
        (insert fence)
        (should (equal (cdr (butlast (context))) '(("assistant" . "Final answer."))))
        (ende-test--chat-goto "** Agent: Reply")
        (should (equal (cdr (ende-chat-context-at-point)) '(("assistant" . "Final answer."))))
        (reload-context)
        (ende-test--chat-goto "** Agent: Context Fence")
        (delete-region (point) (+ (point) (length fence)))
        (let ((source (buffer-string)))
          (dolist (mutation '(missing-id duplicate-id question-id request-id parent level
                              child duplicate-segment duplicate-reply duplicate-reference))
            (with-temp-buffer
              (org-mode)
              (insert source)
              (let* ((doc (ende-chat--build-document))
                     (second (cadr (ende-chat--request-work-sections doc request-id))))
                (goto-char (org-element-property :begin second))
                (pcase mutation
                  ('missing-id (org-entry-delete nil ende-chat-id-property))
                  ('duplicate-id (org-entry-put nil ende-chat-id-property "segment-1"))
                  ('question-id (org-entry-put nil ende-chat-reply-to-property "other"))
                  ('request-id (org-entry-put nil ende-chat-request-id-property "other"))
                  ('parent (insert "* Other root\n"))
                  ('level (org-demote-subtree))
                  ('child (goto-char (org-element-property :end second))
                          (insert "*** Unexpected\n"))
                  ((or 'duplicate-segment 'duplicate-reply 'duplicate-reference)
                   (let ((node
                          (pcase mutation
                            ('duplicate-segment second)
                            ('duplicate-reply
                             (ende-test--chat-goto "** Agent: Reply")
                             (ende-chat--headline-at-point doc))
                            ('duplicate-reference
                             (cl-find-if (lambda (child) (ende-chat--property doc child :reply-reference))
                                         (ende-chat--children doc second))))))
                     (goto-char (org-element-property :begin node))
                     (insert (buffer-substring-no-properties
                              (point) (org-element-property :end node)))))))
              (let ((doc (ende-chat--build-document)))
                (should-error
                 (ende-chat--validate-generated-work-section
                  doc (car (ende-chat--request-work-sections doc request-id))))))))))))

(ert-deftest ende-test/chat-roundtrips-provider-calls-between-turns ()
  (ende-test--reset)
  (let* ((ende-tools--registry (copy-sequence ende-tools--registry))
         (items
          (cl-loop for n from 1 to 4
                   collect
                   (ende-protocol-json-read-string
                    (json-encode
                     `((type . "function_call") (id . ,(format "fc_%d" n))
                       (call_id . ,(format "call_%d" n))
                       (namespace . "ende") (status . "completed")
                       (name . "ende_test_payload_boundary")
                       (extra . [nil ,json-false])
                       (arguments . ,(if (= n 1) "{ }" "{\n}")))))))
         (reasoning (ende-protocol-json-read-string
                     "{\"type\":\"reasoning\",\"encrypted_content\":\"exact-ciphertext\",\"summary\":[]}"))
         (text (ende-protocol-json-read-string
                "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Checking both.\"}]}"))
         (final-text (ende-protocol-json-read-string
                      "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Final answer.\"}]}"))
         (calls (mapcar (lambda (item)
                          (list :id (gethash "call_id" item)
                                :name (gethash "name" item)
                                :arguments (gethash "arguments" item)))
                        items))
         (ende-llm-function
          (ende-test--fake-llm
           (list (list :content "Checking both." :tool-calls (cl-subseq calls 0 2)
                       :protocol-items (cons 'openai-responses
                                             (append (list reasoning text) (cl-subseq items 0 2))))
                 (list :content "Checking both." :tool-calls (nthcdr 2 calls)
                       :protocol-items (cons 'openai-responses
                                             (append (list reasoning text) (nthcdr 2 items))))
                 (list :content "Final answer."
                       :protocol-items (list 'openai-responses final-text reasoning))) t))
         (effects 0))
    (ende-test--register-store-boundary-tool
     (lambda (_arguments _root) (format "result-%d" (cl-incf effects))))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "#+ENDE_CHAT_STORAGE: expanded\n"
                  (ende-test--chat-config-block '((tools ende_test_payload_boundary)))
                  "* Topic\n** Question\nInspect both.\n")
          (ende-test--chat-goto "** Question")
          (let ((job (ende-ask)))
            (ende-test--complete-call (car ende-test--calls))
            (ende-test--complete-call (cadr ende-test--calls))
            (ende-test--complete-call (nth 2 ende-test--calls))
            (should (eq (ende-job-state job) 'completed)))
          (let ((live (ende-codex--request-messages
                       (plist-get (nth 2 ende-test--calls) :messages)))
                prefixes)
            (dolist (replay '(t nil))
              (let ((ende-chat-replay-opaque-reasoning replay))
                (ende-test--chat-goto "** Agent: Reply")
                (push (json-encode (vconcat (ende-codex--request-messages
                                            (ende-chat-context-at-point))))
                      prefixes)))
            (setq prefixes (nreverse prefixes))
            (goto-char (point-max))
            (insert "** Follow-up\nWhat next?\n")
            (dolist (replay '(t nil))
              (ende-test--chat-goto "** Follow-up")
              (let* ((ende-chat-replay-opaque-reasoning replay)
                     (input
                      (let ((open (symbol-function 'ende-tool-store--open))
                            (opens 0))
                        (cl-letf (((symbol-function 'ende-tool-store--open)
                                   (lambda (&rest arguments)
                                     (cl-incf opens)
                                     (apply open arguments))))
                          (prog1 (ende-codex--request-messages (ende-chat-context-at-point))
                            (should (= opens 1))))))
                     (restored (cl-remove-if-not #'hash-table-p input))
                     (wire (ende-protocol-json-read-string (json-encode (vconcat restored)))))
                (should (equal (json-encode (vconcat (butlast input))) (pop prefixes)))
                (should (equal (json-serialize wire :null-object nil)
                               (json-serialize (vconcat (append (when replay (list reasoning))
                                                                (cl-subseq items 0 2)
                                                                (when replay (list reasoning))
                                                                (nthcdr 2 items)
                                                                (when replay (list reasoning))))
                                               :null-object nil)))
                (should (equal
                         (cl-remove-if-not (lambda (item) (alist-get :type item))
                                           (cl-remove-if #'hash-table-p input))
                         (cl-remove-if-not (lambda (item) (alist-get :type item))
                                           (cl-remove-if #'hash-table-p live))))
                (should (cl-some
                         (lambda (item)
                           (and (not (hash-table-p item))
                                (equal (alist-get :content item)
                                       '(((:type . "output_text") (:text . "Checking both."))))))
                         input)))))
          (let* ((document (ende-chat--build-document))
                 (work (cl-find-if (lambda (node) (ende-chat--work-section-p document node))
                                   (ende-chat--document-headlines document))))
            (ende-test--check-work-segment-lifecycle
             (ende-chat--property document work :request-id))))
      (ende-test--reset))))

(ert-deftest ende-test/chat-reopens-native-assistant-history ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "chat.org" root))
           (ende-builtin-provider-settings '((deepseek :models ("deepseek-flash"))))
           (profile (ende-provider-profile 'deepseek))
           (call-reasoning " Call λ.\nDo not normalize. ")
           (final-reasoning " Final λ.\nA different response. ")
           (call '(:id "step" :name "about_thinking"
                   :arguments "{\"title\":\"Checking\",\"status\":\"Inspecting\"}"))
           (ende-llm-function
            (ende-test--fake-llm
             (list (list :reasoning-content call-reasoning :tool-calls (list call))
                   (list :reasoning-content final-reasoning :thinking "Display only"
                         :content "Done."))))
           live messages)
      (unwind-protect
          (progn
            (with-current-buffer (find-file-noselect file)
              (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n* Topic\n** Question\nInspect.\n")
              (ende-mode 1)
              (ende-test--chat-goto "** Question")
              (let ((job (ende-ask profile)))
                (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                (should (eq (ende-job-state job) 'completed)))
              (let ((continuation (cadr ende-test--calls)))
                (setq profile (plist-get continuation :options)
                      live (last (ende-llm--request-messages
                                  (plist-get continuation :messages) profile) 2)))
              (goto-char (point-max))
              (insert "** Follow-up\nWhat next?\n")
              (save-buffer)
              (kill-buffer))
            (with-current-buffer (find-file-noselect file)
              (ende-mode 1)
              (ende-test--chat-goto "** Follow-up")
              (setq messages (ende-chat-context-at-point))
              (dolist (native (list call-reasoning final-reasoning))
                (should-not (string-search native (buffer-string)))))
            (let ((tail (last (ende-llm--request-messages messages profile) 4)))
              (should (equal (cl-subseq tail 0 2) live))
              (should (equal (mapcar (lambda (row) (alist-get :reasoning_content row)) tail)
                             (list call-reasoning nil final-reasoning nil))))
            (should-not (cl-some (lambda (row) (assq :reasoning_content row))
                                 (ende-llm--request-messages
                                  messages '(:tool-definitions (lookup))))))
        (ende-test--reset)))))

(ert-deftest ende-test/chat-rebuilds-mixed-protocol-events-from-org ()
  (let* ((directory (make-temp-file "ende-chat-events-" t))
         (file (expand-file-name "payloads.sqlite3" directory)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (setq buffer-file-name (expand-file-name "chat.org" directory))
          (setq-local ende-tool-store--local-file file)
          (insert "* Topic\n** Question\nInspect the records.\n")
          (let* ((question-id "question-events")
                 (request-id "request-events")
                 (job (ende--make-job
                       :type 'chat
                       :target (ende-target-create :buffer (current-buffer)
                                                   :review-policy 'ignore)
                       :instruction (list :response-level 2 :question-id question-id
                                          :request-id request-id :tool-store-file file)))
                 (before (ende-protocol-json-read-string
                          "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Before.\"}]}"))
                 (reasoning (ende-protocol-json-read-string
                             "{\"type\":\"reasoning\",\"encrypted_content\":\"reasoning-secret\",\"summary\":[]}"))
                 (after (ende-protocol-json-read-string
                         "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"After.\"}]}"))
                 (function-call (ende-protocol-json-read-string
                                 "{\"type\":\"function_call\",\"call_id\":\"provider-call\",\"name\":\"read_file\",\"arguments\":\"{}\"}"))
                 (thinking (ende-protocol-json-read-string
                            "{\"type\":\"thinking\",\"thinking\":\"private-thinking\",\"signature\":\"signed-value\"}"))
                 (protocol-items (cons 'openai-responses (list after function-call)))
                 (call (ende-chat--prepare-tool-call
                        '(:id "provider-call" :name "read_file" :arguments "{}")
                        file protocol-items)))
            (cl-letf (((symbol-function 'ende-chat--checkpoint-transcript) #'ignore))
              (ende-chat--record-response
               job (list :content "Before."
                         :protocol-items (cons 'openai-responses (list before reasoning)))
               nil)
              (ende-transcript-begin-response (ende-job-transcript job))
              (ende-chat--record-response
               job (list :content ""
                         :protocol-items (cons 'anthropic-messages (list thinking)))
               nil)
              (ende-transcript-begin-response (ende-job-transcript job))
              (ende-chat--record-response
               job (list :content "After." :protocol-items protocol-items) (list call))
              (ende-chat--record-tool-result job call "TOOL_RESULT")
              (ende-transcript-begin-response (ende-job-transcript job))
              (ende-chat--record-response job '(:content "Final answer.") nil nil t))
            (insert (ende-chat--render-transcript job)
                    "** Follow-up\nContinue.\n")
            (save-excursion
              (ende-test--chat-goto "** Agent: Reply")
              (org-entry-put nil ende-chat-protocol-history-property "stale-snapshot-id"))
            (save-excursion
              (goto-char (point-min))
              (re-search-forward "^\\*\\* Agent: Work")
              (org-back-to-heading t)
              (org-entry-delete nil ende-chat-state-property))
            (let* ((document (ende-chat--build-document))
                   (work (car (ende-chat--request-work-sections document request-id)))
                   (call-headlines (ende-test--tool-headlines document 'call))
                   (result-headlines (ende-test--tool-headlines document 'result))
                   (execution
                    (ende-tool-store-load-execution
                     (ende-chat--property
                      document (car call-headlines) :tool-execution-id)))
                   (events (ende-chat--protocol-work-messages document work))
                   (opaque (cl-remove-if-not
                            (lambda (message)
                              (ende-test--message-property-p message :protocol-opaque))
                            events))
                   (request (append events (list '("assistant" . "Final answer."))))
                   (responses (ende-codex--request-messages request))
                   (messages-body
                    (ende-messages--request-body
                     request '(:model "test" :output-tokens 100)))
                   (blocks (alist-get :content (car (alist-get :messages messages-body)))))
              (should (= (length call-headlines) 1))
              (should (= (length result-headlines) 1))
              (should (plist-get execution :request-present-p))
              (should (plist-get execution :result-present-p))
              (should (equal (ende-llm--request-body request nil)
                             (ende-llm--request-body
                              (seq-remove (lambda (item) (memq item opaque)) request) nil)))
              (should (equal (mapcar (lambda (message)
                                       (cond
                                        ((ende-test--message-property-p message :protocol-opaque) 'opaque)
                                        ((ende-test--message-property-p message :tool-calls) 'tool-call)
                                        ((equal (ende-content-role message) "tool") 'tool-result)
                                        (t 'text)))
                                     events)
                             '(text opaque opaque tool-call tool-result)))
              (should (equal (gethash "encrypted_content"
                                      (plist-get (car opaque) :protocol-opaque))
                             "reasoning-secret"))
              (should (equal (mapcar (lambda (item)
                                       (if (hash-table-p item)
                                           (gethash "type" item)
                                         (alist-get :type item)))
                                     responses)
                             '(nil "reasoning" nil "function_call"
                               "function_call_output" nil)))
              (should (equal (ende-protocol-json-get "encrypted_content"
                                                     (nth 1 responses))
                             "reasoning-secret"))
              (should (equal (mapcar (lambda (block)
                                       (if (hash-table-p block)
                                           (gethash "type" block)
                                         (alist-get :type block)))
                                     blocks)
                             '("text" "thinking" "text" "tool_use")))
              (should (equal (ende-protocol-json-get "signature" (nth 1 blocks))
                             "signed-value"))
              (let ((result-block
                     (car (alist-get :content
                                     (nth 1 (alist-get :messages messages-body))))))
                (should (equal (if (hash-table-p result-block)
                                   (gethash "type" result-block)
                                 (alist-get :type result-block))
                               "tool_result")))
              (should-not (string-match-p "reasoning-secret" (buffer-string)))
              (should-not (string-match-p "private-thinking" (buffer-string))))
            (goto-char (point-min))
            (search-forward "Before.")
            (replace-match "Edited before.")
            (let* ((document (ende-chat--build-document))
                   (response-item
                    (cl-find "openai-responses"
                             (ende-chat--document-headlines document)
                             :key (lambda (headline)
                                    (ende-chat--property document headline
                                                         :protocol-provider))
                             :test #'equal))
                   (following-item
                    (cl-find "anthropic-messages" (ende-chat--document-headlines document)
                             :key (lambda (headline) (ende-chat--property document headline :protocol-provider))
                             :test #'equal))
                   (siblings (ende-chat--children document (ende-chat--parent document response-item))))
              (goto-char (org-element-property :begin response-item))
              (org-back-to-heading t)
              ;; Org 9.7.11 can retain stale subtree endpoints after the edit
              ;; above, inserting the moved heading inside a property drawer.
              ;; Isolate this replay test from that Org cache bug.
              (org-element-cache-reset)
              (org-move-subtree-down (- (cl-position following-item siblings) (cl-position response-item siblings))))
            (let* ((document (ende-chat--build-document))
                   (opaque (cl-remove-if-not
                            (lambda (headline)
                              (ende-chat--opaque-reference-p document headline))
                            (ende-chat--document-headlines document)))
                   (providers (mapcar (lambda (headline)
                                        (ende-chat--property document headline
                                                             :protocol-provider))
                                      opaque)))
              (should (equal providers
                             '("anthropic-messages" "openai-responses")))
              (let* ((work (car (ende-chat--request-work-sections document request-id)))
                     (events (ende-chat--protocol-work-messages document work))
                     (opaque-messages
                      (cl-remove-if-not
                       (lambda (message)
                         (ende-test--message-property-p message :protocol-opaque))
                       events)))
                (should (equal (mapcar (lambda (message)
                                        (plist-get message :protocol-provider))
                                      opaque-messages)
                               providers))
                (should (equal (gethash "signature"
                                        (plist-get (car opaque-messages) :protocol-opaque))
                               "signed-value"))
                (should (equal (gethash "encrypted_content"
                                        (plist-get (cadr opaque-messages) :protocol-opaque))
                               "reasoning-secret")))
              (let ((anthropic-item (car opaque)))
                (delete-region (org-element-property :begin anthropic-item)
                               (org-element-property :end anthropic-item))))
            (let* ((document (ende-chat--build-document))
                   (work (car (ende-chat--request-work-sections document request-id)))
                   (ende-chat-replay-opaque-reasoning nil)
                   (events (ende-chat--protocol-work-messages document work)))
              (should-not (cl-some (lambda (message)
                                     (ende-test--message-property-p message :protocol-opaque))
                                   events))
              (should (cl-some (lambda (message)
                                 (ende-test--message-property-p message :tool-calls))
                               events))
              (should (cl-some (lambda (message)
                                 (equal (plist-get message :role) "tool"))
                               events)))
            (ende-test--chat-goto "** Follow-up")
            (let ((history (ende-chat-context-at-point)))
              (should (string-match-p "Final answer."
                                      (ende-test--chat-context-text history)))
              (should-not (string-match-p "stale-snapshot-id"
                                          (prin1-to-string history))))))
      (delete-directory directory t))))

(provide 'ende-chat-tool-store-test)

;;; ende-chat-tool-store-test.el ends here
