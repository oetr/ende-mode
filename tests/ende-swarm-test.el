;;; ende-swarm-test.el --- Swarm chat continuations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)

(defun ende-swarm-test--call (name args)
  "Make a provider request for NAME with ARGS."
  (list :id (concat "call-" name) :name name :arguments (json-encode args)))

(defun ende-swarm-test--reply (call &rest tools)
  "Complete CALL with TOOLS or an early final."
  (ende-test--callback call :on-done (list :content (if tools "" "Early answer") :tool-calls tools)))

(defun ende-swarm-test--request (index)
  "Await and return fake provider request INDEX."
  (ende-test--wait-for (lambda () (nth index ende-test--calls)) :timeout 3)
  (nth index ende-test--calls))

(defun ende-swarm-test--results (call)
  "Return tool outputs in CALL."
  (cl-loop for message in (plist-get call :messages)
           when (equal (ende-content-role message) "tool") collect (plist-get message :content)))

(defmacro ende-swarm-test--chat (slots &rest body)
  "Run BODY in a real swarm chat with SLOTS and a pending background worker."
  (declare (indent 1) (debug t))
  `(progn
     (ende-test--reset)
     (let ((ende-llm-function (ende-test--fake-llm nil t)))
       (ende-test--with-buffer
        (concat (ende-test--chat-config-block
                 '((tools spawn_agent) (spawn-agent-config worker) (agent-config worker)))
                "* Conversation\n** Question\nDelegate.\n")
        (org-mode)
        (ende-test--chat-goto "** Question")
        (let* ((main (ende-ask (ende-test--request-profile
                                (list :name 'remote :model "fixture" :swarm t
                                      :parallel t :max-concurrency ,slots))))
               (initial (ende-swarm-test--request 0)))
          (unwind-protect
              (progn
                (ende-swarm-test--reply
                 initial (ende-swarm-test--call "spawn_agent" '(:title "Inspector" :task "Check" :mode "background")))
                (ende-swarm-test--request (min ,slots 2))
                (let* ((next (cl-find-if #'ende-swarm-test--results (cdr ende-test--calls)))
                       (child (car (ende-job-children main))))
                  (should (ende-job-current-p main))
                  (should child)
                  (should (= (ende-job-id child)
                             (gethash "agent_id" (gethash "result" (json-parse-string (car (ende-swarm-test--results next)))))))
                  ,@body))
            ;; Finish checkpoint writes before reset deletes the test store.
            (when (ende-job-live-p main) (ende-queue-cancel-ids (list (ende-job-id main))))
            (ende-test--reset)))))))

(ert-deftest ende-swarm-wait-releases-only-slot-and-preserves-prefix ()
  (ende-swarm-test--chat 1
    (should (eq (ende-job-state child) 'queued))
    (ende-swarm-test--reply next (ende-swarm-test--call "wait_agents" '(:until "any")))
    (let ((work (ende-swarm-test--request 2)))
      (should (eq (ende-job-state main) 'suspended))
      (should (ende-job-current-p child))
      (with-temp-buffer
        (ende-test--callback work :on-done '(:content "Private report"))
        (ende-test--callback work :on-done '(:content "Duplicate"))))
    (let* ((resumed (ende-swarm-test--request 3)) (before (plist-get next :messages))
           (outputs (ende-swarm-test--results resumed)))
      (should (ende-job-current-p main))
      (should (equal before (seq-take (plist-get resumed :messages) (length before))))
      (should (equal (json-encode (plist-get (plist-get initial :options) :tool-definitions))
                     (json-encode (plist-get (plist-get resumed :options) :tool-definitions))))
      (should (= (length outputs) 3))
      (should (eq t (gethash "ok" (json-parse-string (nth 1 outputs)))))
      (should (string-match-p "E1 .*completed" (nth 2 outputs)))
      (should-not (string-search "Private report" (nth 2 outputs)))
      (ende-swarm-test--reply resumed (ende-swarm-test--call "agent_result" (list :agent_id (ende-job-id child))))
      (let ((read (ende-swarm-test--request 4)))
        (should (string-search "Private report" (car (last (ende-swarm-test--results read)))))
        (ende-test--callback read :on-done '(:content "Done"))
        (should (eq 'completed (ende-job-state main)))
        (should (= (length ende-test--calls) 5))))))

(ert-deftest ende-swarm-delivers-completions-after-compaction ()
  (let ((ende-auto-compact '(:tokens 10000)))
    (ende-swarm-test--chat 3
      (let ((first (car (remq next (cdr ende-test--calls)))))
        (ende-test--callback
         next :on-done
         (list :usage '(:prompt_tokens 10001) :tool-calls
               (list (ende-swarm-test--call "swarm_board" '(:action "init" :goal "Check" :criteria ["Correct"]
                                                             :tasks [(:id "T" :title "Test")]))
                     (ende-swarm-test--call "spawn_agent" '(:mode "background" :task_id "T" :title "Test" :task "Test")))))
        (ende-swarm-test--request 4)
        (let* ((calls (nthcdr 3 ende-test--calls))
               (compact (cl-find-if (lambda (item) (eq (plist-get (plist-get item :options) :request-phase) 'compact))
                                    calls))
               (second (car (remq compact calls)))
               (tester (cadr (ende-job-children main))))
          (should compact)
          (should (ende-job-current-p tester))
          (with-temp-buffer
            (ende-test--callback second :on-done '(:content "Test report"))
            (ende-test--callback first :on-done '(:content "Inspection report")))
          (should-not (ende-job-children main))
          (should (length= ende-test--calls 5))
          (ende-test--callback compact :on-done '(:content "Both assignments started."))
          (let* ((resume (ende-swarm-test--request 5))
                 (events (car (last (ende-swarm-test--results resume)))))
            (dolist (job (list tester child))
              (should (= 1 (cl-count (format "#%d completed" (ende-job-id job)) (split-string events "\n")
                                     :test #'string-search))))
            (should (string-search "1 delivered" events))
            (cl-loop for args in '((:action "verify" :task_id "T" :pass t :verification "Checks passed")
                                   (:action "accept" :task_id "T") (:action "complete" :evidence ["Checked"]))
                     for index from 6 do
                     (ende-swarm-test--reply resume (ende-swarm-test--call "swarm_board" args))
                     (setq resume (ende-swarm-test--request index))
                     (should (eq t (gethash "ok" (json-parse-string (car (last (ende-swarm-test--results resume))))))))
            (ende-test--callback resume :on-done '(:content "Done"))
            (should (eq 'completed (ende-job-state main)))
            (should (length= ende-test--calls 9))))))))

(ert-deftest ende-swarm-early-final-waits-for-owned-worker ()
  (ende-swarm-test--chat 2
    (let ((work (car (remq next (cdr ende-test--calls)))))
      (should (ende-job-current-p child))
      (ende-swarm-test--reply next)
      (should (eq 'suspended (ende-job-state main)))
      (ende-test--callback work :on-done '(:content "Delivered"))
      (let ((resumed (ende-swarm-test--request 3)))
        (should (string-search "completed" (car (last (ende-swarm-test--results resumed)))))
        (ende-test--callback resumed :on-done '(:content "Integrated"))
        (should (eq 'completed (ende-job-state main)))))))

(ert-deftest ende-swarm-cancel-suspended-owner-ignores-late-delivery ()
  (ende-swarm-test--chat 1
    (ende-swarm-test--reply next (ende-swarm-test--call "wait_agents" '(:until "all")))
    (let ((work (ende-swarm-test--request 2)))
      (should (eq 'suspended (ende-job-state main)))
      (ende-queue-cancel-ids (list (ende-job-id main)))
      (ende-test--callback work :on-done '(:content "Late"))
      (should (eq 'cancelled (ende-job-state main)))
      (should (eq 'cancelled (ende-job-state child)))
      (should-not (ende-job-resume-function main))
      (should (= (length ende-test--calls) 3)))))

(ert-deftest ende-swarm-message-interrupts-wait-and-foreign-handles-fail ()
  (ende-swarm-test--chat 2
    (let ((work (car (remq next (cdr ende-test--calls)))))
      (ende-swarm-test--reply next (ende-swarm-test--call "wait_agents" '(:until "all")))
      (should (eq 'suspended (ende-job-state main)))
      (ende-swarm-test--reply work (ende-swarm-test--call "send_agent_message" '(:message "Need a decision")))
      (ende-swarm-test--request 4)
      (let ((resume (cl-find-if (lambda (item) (string-search "Need a decision" (or (car (last (ende-swarm-test--results item))) "")))
                                (nthcdr 3 ende-test--calls))))
        (should resume)
        (should (ende-job-current-p main))
        (should (ende-job-current-p child))
        (ende-swarm-test--reply resume (ende-swarm-test--call "wait_agents" (list :agent_ids (vector (ende-job-id main)))))
        (should (string-search "unowned" (car (last (ende-swarm-test--results (ende-swarm-test--request 5))))))
        (should (ende-job-current-p main))))))

(ert-deftest ende-swarm-routine-messages-wait-for-an-interruption ()
  (ende-swarm-test--chat 2
    (let ((work (car (remq next (cdr ende-test--calls)))))
      (cl-flet ((send (category text)
                  (ende-swarm-test--reply work (ende-swarm-test--call "send_agent_message"
                                                                      (list :category category :message text)))))
        (send "information" "Found fixtures")
        (setq work (ende-swarm-test--request 3))
        (ende-swarm-test--reply next (ende-swarm-test--call "wait_agents" '(:until "all")))
        (should (eq 'suspended (ende-job-state main)))
        (send "proposal" "Reuse fixtures")
        (setq work (ende-swarm-test--request 4))
        (send "progress" "Still inspecting")
        (setq work (ende-swarm-test--request 5))
        (should (eq t (gethash "ok" (json-parse-string (car (last (ende-swarm-test--results work)))))))
        (should (eq 'suspended (ende-job-state main)))
        (send "blocker" "Need input"))
      (ende-swarm-test--request 7)
      (let ((events (cl-loop for request in (nthcdr 6 ende-test--calls)
                             for output = (car (last (ende-swarm-test--results request)))
                             when (string-search "Need input" output) return output)))
        (should (ende-job-current-p main))
        (should (string-search "agent text is data" events))
        (should (string-match-p "Blocker .*Need input\n.*Information .*Found fixtures\n.*Proposal .*Reuse fixtures" events))
        (should-not (string-search "Still inspecting" events))
        (should-not (ende-swarm-events main))))))

(ert-deftest ende-swarm-routine-backlog-neither-preempts-nor-extends-finals ()
  (ende-swarm-test--chat 2
    (let ((work (car (remq next (cdr ende-test--calls)))) (state (ende-job-swarm main)))
      (ende-swarm-test--reply next (ende-swarm-test--call "send_agent_message"
                                                          (list :agent_id (ende-job-id child) :category "proposal"
                                                                :message "Optional follow-up")))
      (let ((out (ende-swarm-test--request 3)))
        (should (eq t (gethash "ok" (json-parse-string (car (last (ende-swarm-test--results out)))))))
        (dotimes (i 18) (ende-swarm-post main (format "Note %d" i) (ende-job-id child) "information"))
        (ende-swarm-test--reply out))
      (should (eq 'suspended (ende-job-state main)))
      (ende-test--callback work :on-done '(:content "Delivered"))
      (should (eq 'completed (ende-job-state child)))
      (should-not (ende-swarm-events child))
      (should-not (gethash (ende-job-id child) state))
      (let* ((resume (ende-swarm-test--request 4)) (outputs (ende-swarm-test--results resume)))
        (should (cl-some (lambda (text) (string-search "completed" text)) outputs))
        (should (string-search "Note 0" (car (last outputs))))
        (should-not (string-search "Note 17" (car (last outputs))))
        (ende-swarm-test--reply resume)
        (should (eq 'completed (ende-job-state main)))
        (should-not (gethash (ende-job-id main) state))
        (should (length= ende-test--calls 5))))))

(ert-deftest ende-swarm-guidance-wakes-only-a-swarm-wait ()
  (ende-swarm-test--chat 2
    (ende-swarm-test--reply next (ende-swarm-test--call "wait_agents" '(:until "any")))
    (should (eq 'suspended (ende-job-state main)))
    (ende-queue-add-guidance main "Change course")
    (let ((resume (ende-swarm-test--request 3)))
      (should (member "Change course" (ende-swarm-test--results resume)))
      (should (ende-job-current-p child))
      (ende-swarm-test--reply resume (ende-swarm-test--call "cancel_agent" (list :agent_id (ende-job-id child))))
      (let ((delivery (ende-swarm-test--request 4)))
        (should (eq 'cancelled (ende-job-state child)))
        (should (string-match-p "E1 .*cancelled" (car (last (ende-swarm-test--results delivery)))))
        (ende-test--callback delivery :on-done '(:content "Stopped"))
        (should (eq (ende-job-state main) 'completed))))))

(ert-deftest ende-swarm-skip-during-publication-delivers-once-and-releases-writer ()
  (ende-swarm-test--chat 2
    (let* (interrupted
           (ende-job-event-functions
            (cons (lambda (job event)
                    (when (and (eq (ende-job-parent job) main) (eq (plist-get event :type) :queued))
                      (setq interrupted job)
                      (ende-job-skip job "Publication interrupted")))
                  ende-job-event-functions)))
      (cl-letf (((symbol-function 'ende-tools-swarm-changesets)
                 (lambda (_parent _policy ids) (append ids nil))))
        (ende-swarm-test--reply next (ende-swarm-test--call "spawn_agent"
                                                           '(:mode "background" :title "Check" :task "Skip me"
                                                             :changesets ["published"]))))
      (let ((results (ende-swarm-test--results (ende-swarm-test--request 3))))
        (should (eq (ende-job-state interrupted) 'skipped))
        (should (equal (plist-get (gethash :candidate (ende-job-swarm main)) :status) "skipped"))
        (should-not (gethash (ende-job-transcript interrupted) ende-swarm-store--writers))
        (should (equal (ende-job-children main) (list child)))
        (should (length= results 3))
        (should (string-search (format "E1 #%d skipped" (ende-job-id interrupted)) (nth 2 results)))
        (should-not (string-search "E2" (nth 2 results)))
        (should (ende-job-current-p main))))))

(ert-deftest ende-swarm-job-persists-worker-and-interrupted-board ()
  (ende-swarm-test--chat 2
    (let* ((state (ende-job-swarm main)) (project (gethash :project state))
           (work (car (remq next (cdr ende-test--calls))))
           (run (car (ende-swarm-store-runs project))))
      (should (equal (plist-get run :run-id) (plist-get (ende-job-instruction main) :request-id)))
      (should (equal (plist-get run :store-file) (ende-tool-store--filename)))
      (should (equal (plist-get (car (ende-swarm-store-agents run)) :agent) (ende-job-id child)))
      (ende-swarm-test--reply
       next (ende-swarm-test--call "swarm_board"
                                   '(:action "init" :goal "Check" :criteria ["Correct"]
                                     :tasks [(:id "T" :title "Test")]))
       (ende-swarm-test--call "spawn_agent"
                              '(:title "Test" :task "Test it" :task_id "T" :mode "background")))
      (ende-swarm-test--request 3)
      (let ((board (json-parse-string (plist-get (car (ende-swarm-store-runs project)) :board))))
        (should (equal "running" (gethash "state" (aref (gethash "tasks" board) 0)))))
      (with-temp-buffer (ende-test--callback work :on-done '(:content "Stored answer")))
      (ende-queue-cancel-ids (list (ende-job-id main)))
      (should-not (gethash (ende-job-transcript child) ende-swarm-store--writers))
      (should (equal "cancelled" (plist-get (car (ende-swarm-store-runs project)) :status)))
      (let ((items (plist-get (ende-swarm-store-history run (ende-job-id child)) :entries)))
        (should (equal "Check" (plist-get (aref items 0) :text)))
        (should (cl-find "Stored answer" items :key (lambda (row) (plist-get row :text)) :test #'equal))))))

(defmacro ende-swarm-test--resume (allowed &rest body)
  "Start a fresh swarm from disk with ALLOWED host command rule and run BODY."
  (declare (indent 1) (debug t))
  `(progn
     (ende-test--reset)
     (let* ((ende-llm-function (ende-test--fake-llm nil t))
            (profile (ende-test--request-profile '(:name remote :model "fixture")))
            (root (file-name-as-directory (file-truename temporary-file-directory)))
            (sha (make-string 40 ?a)) command complete cancelled)
       (with-temp-buffer
         (let* ((job (ende--make-job :id 50 :type 'chat :title "Before restart" :access-policy (list :root root)))
                (board (json-encode `(:version 1 :goal "Check" :criteria ["Tested"]
                                      :tasks [(:id "T" :title "Test" :state "committed" :attempt 1
                                                :verification "Passed" :commit ,sha)]))))
           (setf (ende-job-family job)
                 (ende--make-job-family :root job :origin (current-buffer) :swarm (make-hash-table)
                                        :request-id "old" :question-id "q"))
           (ende-swarm-store-start job)
           (let ((worker (ende--make-job :id 51 :type 'agent :parent job :family (ende-job-family job)
                                         :instruction '(:role worker :task "Earlier check"))))
             (ende-swarm-store-record
              worker (ende-transcript-tool-result (ende-job-ensure-transcript worker) '(:name "inspect") "Saved result")
              'replace))
           (ende-swarm-store-checkpoint job board sha "running")))
       (ende-test--with-buffer
        (concat (ende-test--chat-config-block
                 `((root ,root) (tools spawn_agent run_host_command) (restrict-host-commands ,,allowed)
                   (spawn-agent-config worker) (agent-config worker)))
                "* Conversation\n** Resume\nContinue from the checkpoint.\n")
        (org-mode)
        (ende-test--chat-goto "** Resume")
        (cl-letf (((symbol-function 'completing-read) (lambda (_ choices &rest _) (caar choices)))
                  ((symbol-function 'ende-tools--run-host-command-process)
                   (lambda (argv cwd timeout callback register &rest _)
                     (setq command (list argv cwd timeout) complete callback)
                     (funcall register (lambda () (setq cancelled t))))))
          (let ((main (ende-swarm-resume profile)))
            (unwind-protect
                (progn
                  (should-not cancelled)
                  (if (member ,allowed '("git" :project-git))
                      (progn
                        (should (equal command (list '("git" "rev-parse" "HEAD") root 10)))
                        (should (functionp complete)))
                    (should-not command))
                  ,@body)
              (when (ende-job-live-p main) (ende-queue-cancel-ids (list (ende-job-id main))))
              (ende-test--reset))))))))

(ert-deftest ende-swarm-resume-reconciles-before-first-request ()
  (dolist (matches '(t nil))
    (ende-swarm-test--resume :project-git
      (should-not ende-test--calls)
      (should-error (ende-swarm-check-recovery (plist-get (ende-job-instruction main) :swarm-recovery)) :type 'user-error)
      (with-temp-buffer
        (funcall complete (list :exit_code 0 :stdout (concat (if matches sha (make-string 40 ?b)) "\n")) nil)
        (funcall complete nil "duplicate"))
      (let ((request (ende-swarm-test--request 0)))
        (should (length= ende-test--calls 1))
        (should (string-search "swarm_board" (car (ende-swarm-test--results request))))
        (ende-swarm-test--reply request (ende-swarm-test--call "swarm_board" '(:action "list")))
        (let* ((out (car (last (ende-swarm-test--results (ende-swarm-test--request 1)))))
               (board (gethash "result" (json-parse-string out))) (task (aref (gethash "tasks" board) 0)))
          (should (equal (gethash "state" task) (if matches "committed" "pending")))
          (should (equal (gethash "commit" task) (and matches sha))))
        (let ((runs (ende-swarm-store-runs root)))
          (should (length= runs 2))
          (should (equal (plist-get (cadr runs) :run-id) "old"))
          (should (equal (plist-get (car runs) :head) (and matches sha))))))))

(ert-deftest ende-swarm-resume-denied-git-reopens-without-launching ()
  (ende-swarm-test--resume "make"
    (ende-swarm-test--request 0)
    (should (ende-swarm-board-check main "T"))))

(ert-deftest ende-swarm-resume-cancel-ignores-late-checkpoint ()
  (ende-swarm-test--resume "git"
    (ende-queue-cancel-ids (list (ende-job-id main)))
    (should cancelled)
    (with-temp-buffer (funcall complete (list :exit_code 0 :stdout sha) nil))
    (should (eq 'cancelled (ende-job-state main)))
    (should-not (ende-swarm-board-export main))
    (should-not ende-test--calls)))

(ert-deftest ende-swarm-resume-pages-selected-workers-only-on-request ()
  (ende-swarm-test--resume "make"
    (let* ((first (ende-swarm-test--request 0))
           (schemas (json-encode (plist-get (plist-get first :options) :tool-definitions))))
      (should (string-search "swarm_history" schemas))
      (should-not (string-search "Saved result" (prin1-to-string (plist-get first :messages))))
      (should-not (memq 'swarm_history (plist-get (ende-swarm-policy main '(:active-tools (spawn_agent)
                                                                           :spawn-roles (worker)) t) :active-tools)))
      (cl-labels ((read-page (index args)
                    (ende-swarm-test--reply (ende-swarm-test--request index) (ende-swarm-test--call "swarm_history" args))
                    (let ((next (ende-swarm-test--request (1+ index))))
                      (should (equal schemas (json-encode (plist-get (plist-get next :options) :tool-definitions))))
                      (json-parse-string (car (last (ende-swarm-test--results next)))))))
        (let* ((workers (gethash "agents" (gethash "result" (read-page 0 '(:after 1)))))
               (id (gethash "agent" (aref workers 0)))
               (part (gethash "result" (read-page 1 (list :agent_id id :count 3))))
               (rest (gethash "result" (read-page 2 (list :agent_id id :entry (gethash "next_entry" part)
                                                         :offset (gethash "next_offset" part))))))
          (should (= id 51))
          (should (equal "Ear" (gethash "text" (aref (gethash "entries" part) 0))))
          (should (equal '("lier check" "Saved result")
                         (mapcar (lambda (entry) (gethash "text" entry)) (gethash "entries" rest))))
          (should (eq :false (gethash "ok" (read-page 3 '(:agent_id 51 :run "another"))))))))))

(provide 'ende-swarm-test)
;;; ende-swarm-test.el ends here
