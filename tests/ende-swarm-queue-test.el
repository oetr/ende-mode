;;; ende-swarm-queue-test.el --- Swarm resource scheduling -*- lexical-binding: t; -*-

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

;; Exercise real publication, suspension and settlement without model requests.

;;; Code:

(require 'ert)
(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)

(defmacro ende-swarm-queue-test--with-jobs (&rest body)
  "Run BODY with handlers that hold their slots until explicitly released."
  (declare (indent 0) (debug body))
  `(let ((ende--job-handlers '((chat . ignore) (agent . ignore))))
     (ende-test--reset)
     (unwind-protect (with-temp-buffer ,@body)
       (ende-test--reset))))

(defun ende-swarm-queue-test--idle ()
  "Wait for any yielded scheduler turn, not for running jobs to finish."
  (ende-test--wait-for (lambda () (not ende--dispatch-timer)) :timeout 2
                       :description "swarm dispatch to become idle"))

(defun ende-swarm-queue-test--root (provider &optional limit ordinary)
  "Start a chat on PROVIDER, serial unless given LIMIT, swarming unless ORDINARY."
  (let ((profile (list :name provider :model "test" :swarm (not ordinary)
                       :parallel (and limit t) :max-concurrency (or limit 1))))
    (prog1 (ende-enqueue (cons 'chat (cdr (ende-test--dashboard-request profile))))
      (ende-swarm-queue-test--idle))))

(defun ende-swarm-queue-test--child (parent role &optional settlement)
  "Publish a ROLE assignment for PARENT with optional SETTLEMENT callback."
  (prog1
      (ende-job-publish-child
       parent (list 'agent :profile (ende-job-profile parent)
                    :instruction (list :role role :task "Work")
                    :prepare #'ende-agent-private-target
                    :delegated-settlement settlement)
       (ende-job-next-child-path parent))
    (ende-process-next)
    (ende-swarm-queue-test--idle)))

(ert-deftest ende-swarm-queue-workers-use-runtime-provider-concurrency ()
  (ende-swarm-queue-test--with-jobs
    (ende-provider-set-runtime-setting 'a :max-concurrency 6)
    (let* ((root (ende-swarm-queue-test--root 'a 2))
           (workers (cl-loop repeat 7 collect (ende-swarm-queue-test--child root 'worker))))
      (should (ende-job-current-p root))
      (should (equal (mapcar #'ende-job-state workers)
                     '(running running running running running queued queued)))
      (ende-job-suspend root #'ignore)
      (ende-swarm-queue-test--idle)
      (should (eq (ende-job-state root) 'suspended))
      (should (equal (mapcar #'ende-job-state workers)
                     '(running running running running running running queued)))
      (should (equal (plist-get (ende-job-explanation (car (last workers))) :blockers)
                     (list (list :kind 'provider :jobs (ende-running-jobs)))))
      (ende-job-finish (car workers))
      (ende-swarm-queue-test--idle)
      (should (cl-every #'ende-job-current-p (cdr workers))))))

(ert-deftest ende-swarm-queue-roles-share-slots-within-each-provider ()
  (ende-swarm-queue-test--with-jobs
    (let* ((a (ende-swarm-queue-test--root 'a 2))
           (gpu (ende-swarm-queue-test--child a 'gpu-tester))
           (ordinary (ende-swarm-queue-test--root 'a 2 t))
           (b (ende-swarm-queue-test--root 'b 3))
           (first (ende-swarm-queue-test--child b 'gpu-tester))
           (second (ende-swarm-queue-test--child b 'gpu-tester))
           (sound (ende-swarm-queue-test--child b 'sound)))
      (should (cl-every #'ende-job-current-p (list a gpu b first second)))
      (should (equal (ende-queued-jobs) (list ordinary sound)))
      (ende-queue-cancel-ids (list (ende-job-id a)))
      (should (eq (ende-job-state gpu) 'cancelled))
      (should (ende-job-current-p ordinary))
      (should (eq (ende-job-state sound) 'queued))
      (ende-job-finish first)
      (should (ende-job-current-p sound)))))

(ert-deftest ende-swarm-queue-serial-nested-waits-release-provider-slot ()
  (ende-swarm-queue-test--with-jobs
    (let* ((root (ende-swarm-queue-test--root 'a))
           (child (ende-swarm-queue-test--child
                   root 'worker (lambda (_) (ende-job-resume-queued root))))
           resumed)
      (should (ende-job-current-p root))
      (should (eq (ende-job-state child) 'queued))
      (ende-job-suspend root (lambda () (push 'root resumed) (ende-job-finish root)))
      (should (ende-job-current-p child))
      (let ((nested (ende-swarm-queue-test--child
                     child 'worker (lambda (_) (ende-job-resume-queued child)))))
        (should (eq (ende-job-state nested) 'queued))
        (ende-job-suspend child (lambda () (push 'child resumed) (ende-job-finish child)))
        (should (equal (ende-running-jobs) (list nested)))
        (ende-job-finish nested)
        (ende-test--wait-for (lambda () (not (ende-all-live-jobs))) :timeout 2)
        (should (equal resumed '(root child)))
        (should (equal (mapcar #'ende-job-state (list root child nested))
                       '(completed completed completed)))))))

(ert-deftest ende-swarm-queue-older-waiter-precedes-fresh-work-in-earlier-family ()
  (ende-swarm-queue-test--with-jobs
    (let* ((a (ende-swarm-queue-test--root 'a 3))
           (b (ende-swarm-queue-test--root 'a 3))
           (running (ende-swarm-queue-test--child a 'worker))
           (older (ende-swarm-queue-test--child b 'worker))
           (fence (ende-fence-all))
           (later (ende-swarm-queue-test--root 'a 3))
           (fresh (ende-swarm-queue-test--child a 'worker))
           resumed)
      (should (equal (ende-queued-jobs) (list fresh older later)))
      (ende-job-suspend running (lambda () (setq resumed t)))
      (ende-swarm-queue-test--idle)
      (should (ende-job-current-p older))
      (ende-job-resume-queued running)
      (ende-job-finish older)
      (ende-swarm-queue-test--idle)
      (should (ende-job-current-p fresh))
      (should (eq (ende-job-state running) 'queued))
      (should (eq (plist-get (car (plist-get (ende-job-explanation later) :blockers)) :fence)
                  fence))
      (ende-queue-cancel-ids (mapcar #'ende-job-id (list a b)))
      (should-not resumed)
      (should (eq (ende-job-state running) 'cancelled))
      (should (equal (ende-running-jobs) (list later))))))

(ert-deftest ende-swarm-queue-compaction-waits-for-provider-without-polling ()
  (ende-swarm-queue-test--with-jobs
    (let* ((ende-agent-compaction-limit 1)
           (root (ende-swarm-queue-test--root 'a 3))
           (busy (ende-swarm-queue-test--child root 'worker))
           (waiting (ende-swarm-queue-test--child root 'sound))
           (other (ende-swarm-queue-test--child root 'sound))
           starts)
      (should (eq (ende-job-state other) 'queued))
      (ende-job-start-compaction busy #'ignore)
      (ende-job-start-compaction waiting (lambda () (push (current-thread) starts)))
      (ende-swarm-queue-test--idle)
      (should (ende-job-current-p other))
      (ende-job-finish-compaction busy #'ignore)
      (ende-swarm-queue-test--idle)
      (should-not ende--compactions)
      (should (eq (ende-job-state waiting) 'suspended))
      (should-not starts)
      (ende-job-finish busy)
      (ende-test--wait-for (lambda () starts) :timeout 2)
      (should (equal starts (list main-thread)))
      (should (ende-job-current-p waiting))
      (ende-job-finish waiting)
      (should-not ende--compactions)
      (should-not ende--compaction-waiters))))

(defun ende-swarm-queue-test--tool (job name &rest fields)
  "Dispatch NAME with FIELDS as JOB and raise any tool error."
  (let* ((ende-tools--execution-owner (ende-job-id job))
         (args (if fields (json-parse-string (json-encode fields)) (make-hash-table)))
         (reply (ende-test--tool-call name args nil (ende-job-access-policy job))))
    (unless (plist-get reply :ok) (error "%s" (plist-get reply :error)))
    (plist-get reply :result)))

(ert-deftest ende-swarm-routine-pages-yield-to-urgent-events-and-open-goals ()
  (ende-swarm-queue-test--with-jobs
    (let* ((main (ende-swarm-queue-test--root 'a 2))
           (child (ende-swarm-queue-test--child main 'worker)))
      (setf (ende-job-request-phase main) 'work
            (ende-job-access-policy main) (ende-swarm-policy main '(:active-tools (spawn_agent) :spawn-roles (worker)))
            (ende-job-access-policy child) (ende-swarm-policy main nil t))
      (ende-swarm-queue-test--tool main 'swarm_board :action "init" :goal "Check" :criteria ["Correct"]
                                    :tasks [(:id "T" :title "Test")])
      (let ((board (ende-swarm-board-export main)))
        (dotimes (i 17)
          (ende-swarm-queue-test--tool child 'send_agent_message :category "proposal" :message (format "Review %d" i)))
        (should (equal board (ende-swarm-board-export main)))
        (should (string-search (ende-swarm-board-pending main) (ende-swarm-events main t))))
      (dolist (category '("question" "decision"))
        (ende-swarm-queue-test--tool child 'send_agent_message :category category :message category))
      (cl-flet ((page () (cl-loop for line in (split-string (ende-swarm-events main) "\n")
                                  when (string-match "^E[0-9]+ [^:]+: \\(.*\\)$" line) collect (match-string 1 line))))
        (should (equal (page) (append '("question" "decision") (cl-loop for i below 14 collect (format "Review %d" i)))))
        (should (equal (page) '("Review 14" "Review 15" "Review 16"))))
      (should-not (ende-swarm-events main))
      (should-not (ende-swarm-events child)))))

(ert-deftest ende-swarm-message-contacts-follow-the-senders-role-filter ()
  (ende-swarm-queue-test--with-jobs
    (org-mode)
    (insert (ende-test--chat-config-block
             '((tools spawn_agent) (spawn-agent-config qa quiet worker)
               (agent-config qa (swarm reviewer (message (siblings worker))))
               (agent-config quiet (swarm worker (message none))) (agent-config worker))))
    (let* ((env (ende-chat--environment (ende-chat--build-document) nil))
           (main (ende-swarm-queue-test--root 'a 4))
           (family (ende-job-family main)))
      (setf (ende-job-access-policy main) (ende-swarm-policy main (plist-get env :access-policy))
            (ende-job-family-registry family) (ende-agent-freeze-registry family (plist-get env :registry)))
      (let* ((qa (ende-agent--make-child main "Inspect" "Review" "qa"))
             (quiet (ende-agent--make-child main "Plan" "Plan" "quiet"))
             (worker (ende-agent--make-child main "Fix" "Private task" "worker"))
             (id (ende-job-id worker)))
        (ende-process-next)
        (ende-swarm-queue-test--idle)
        (should (equal (ende-swarm-queue-test--tool qa 'list_agents) '(:agents [])))
        (should (equal (ende-swarm-queue-test--tool qa 'list_agents :scope "contacts")
                       `(:agents [(:agent_id ,id :role "worker" :title "Fix")])))
        (should (equal (ende-swarm-queue-test--tool qa 'list_agents :scope "contacts" :after id) '(:agents [])))
        (should-error (ende-swarm-queue-test--tool qa 'send_agent_message :category "progress" :message "No parent grant"))
        (should-error (ende-swarm-queue-test--tool qa 'send_agent_message :agent_id id :category "other" :message "Bad"))
        (should-error (ende-swarm-queue-test--tool qa 'send_agent_message :agent_id (ende-job-id quiet) :message "Guessed"))
        (should-not (member "send_agent_message"
                            (ende-test--tool-definition-names (ende-tool-definitions (ende-job-access-policy quiet)))))
        ;; Even a broader dispatch policy cannot override the actual owner's denial.
        (let ((ende-tools--execution-owner (ende-job-id quiet)))
          (should-not (plist-get (ende-tool-call 'send_agent_message (json-parse-string "{\"message\":\"No\"}")
                                                 nil (ende-job-access-policy worker)) :ok)))
        (should-not (gethash :recent (ende-job-swarm main)))
        (ende-swarm-queue-test--tool qa 'send_agent_message :agent_id id :message "Check input")
        (should (string-search "Check input" (ende-swarm-events worker)))
        (dolist (job (list main qa quiet worker)) (should-not (ende-swarm-events job)))
        (ende-job-finish worker)
        (should (equal (ende-swarm-queue-test--tool qa 'list_agents :scope "contacts") '(:agents [])))
        (should-error (ende-swarm-queue-test--tool qa 'send_agent_message :agent_id id :message "Too late"))))))

(ert-deftest ende-swarm-message-scopes-do-not-extend-management-or-cross-families ()
  (ende-swarm-queue-test--with-jobs
    (let* ((main (ende-swarm-queue-test--root 'a 4))
           (child (ende-swarm-queue-test--child main 'worker))
           (nested (ende-swarm-queue-test--child child 'worker))
           (other (ende-swarm-queue-test--child main 'helper))
           (foreign (ende-swarm-queue-test--root 'b))
           (id (ende-job-id nested)))
      (setf (ende-job-access-policy main)
            (ende-swarm-policy main '(:active-tools (spawn_agent) :spawn-roles (worker helper)
                                      :swarm-policy (main (message (subtree worker)))))
            (ende-job-access-policy nested) (ende-swarm-policy child '(:swarm-policy (worker (message root))) t)
            (ende-job-access-policy other) (ende-swarm-policy main '(:swarm-policy (worker (message all))) t))
      (should (equal (mapcar (lambda (item) (plist-get item :agent_id))
                             (plist-get (ende-swarm-queue-test--tool main 'list_agents) :agents))
                     (list (ende-job-id child) (ende-job-id other))))
      (dolist (target (list child nested))
        (ende-swarm-queue-test--tool main 'send_agent_message :agent_id (ende-job-id target) :message "Work")
        (should (string-search "Work" (ende-swarm-events target))))
      (should-error (ende-swarm-queue-test--tool main 'send_agent_message :agent_id (ende-job-id other) :message "No"))
      (should-error (ende-swarm-queue-test--tool nested 'send_agent_message :message "Not root"))
      (ende-swarm-queue-test--tool nested 'send_agent_message :agent_id (ende-job-id main) :message "Feedback")
      (should (string-search "Feedback" (ende-swarm-events main)))
      (ende-swarm-queue-test--tool other 'send_agent_message :agent_id id :message "Across branches")
      (should (string-search "Across branches" (ende-swarm-events nested)))
      (dolist (target (list other foreign))
        (should-error (ende-swarm-queue-test--tool other 'send_agent_message :agent_id (ende-job-id target) :message "No")))
      (should-error (ende-swarm-queue-test--tool main 'wait_agents :agent_ids (vector id)))
      (should-error (ende-swarm-queue-test--tool main 'cancel_agent :agent_id id))
      (should (ende-job-current-p nested))
      (ende-job-finish nested)
      (should-error (ende-swarm-queue-test--tool main 'agent_result :agent_id id)))))

(provide 'ende-swarm-queue-test)

;;; ende-swarm-queue-test.el ends here
