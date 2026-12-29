;;; ende-swarm-board-test.el --- Swarm board contracts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Exercise the board through tool dispatch and real queue settlement.

;;; Code:

(require 'ende-test-helpers)
(require 'ende-swarm)

(defun ende-swarm-board-test--call (action &rest fields)
  "Dispatch ACTION and FIELDS as JSON.  Raise an error on tool failure."
  (let* ((args (json-parse-string (json-encode (append (list :action action) fields))))
         (job (ende-queue-live-job-by-id ende-tools--execution-owner))
         (reply (ende-tool-call 'swarm_board args nil (ende-job-access-policy job))))
    (unless (plist-get reply :ok) (error "%s" (plist-get reply :error)))
    (plist-get reply :result)))

(defun ende-swarm-board-test--task (id)
  "Read task ID as seen by Main."
  (aref (plist-get (ende-swarm-board-test--call "list" :task_id id) :tasks) 0))

(defun ende-swarm-board-test--spawn (main id)
  "Exercise publication and settlement of MAIN's assignment ID."
  (ende-swarm-board-check main id)
  (let ((child (ende-job-publish-child
                main (list 'agent :profile (ende-job-profile main) :instruction (list :role 'worker :task id)
                           :prepare #'ende-agent-private-target
                           :delegated-settlement (lambda (job) (ende-swarm-board-settle main id job)))
                (ende-job-next-child-path main))))
    (ende-swarm-board-assign main id child)
    (ende-process-next)
    (should (ende-job-current-p child))
    child))

(defmacro ende-swarm-board-test--with-main (&rest body)
  "Run BODY in a live swarm Main tool context."
  (declare (indent 0) (debug body))
  `(let ((ende--job-handlers '((chat . ignore) (agent . ignore))))
     (ende-test--reset)
     (unwind-protect
         (with-temp-buffer
           (let* ((profile '(:name local :model "test" :swarm t :parallel t :max-concurrency 4))
                  (main (ende-enqueue (cons 'chat (cdr (ende-test--dashboard-request profile)))))
                  (ende-tools--execution-owner (ende-job-id main)))
             (setf (ende-job-request-phase main) 'work
                   (ende-job-access-policy main)
                   (ende-swarm-policy main '(:active-tools (spawn_agent) :spawn-roles (worker))))
             ,@body))
       (ende-test--reset))))

(ert-deftest ende-swarm-board-plan-validates-before-publication ()
  (ende-swarm-board-test--with-main
    (should-not (ende-swarm-board-pending main))
    (ende-swarm-board-test--call "init" :goal "Check a change" :criteria ["Tests pass"]
                                 :tasks [(:id "run" :title "Test" :deps ["fix"])
                                         (:id "fix" :title "Fix" :write_paths ["a"])
                                         (:id "later" :title "Revise" :write_paths ["a"])])
    (let ((before (ende-swarm-board-test--call "list")))
      (dolist (bad '([(:id "fix" :title "cycle" :deps ["run"])]
                     [(:id "new" :title "first") (:id "fix" :title "missing" :deps ["absent"])]
                     [(:id "new" :title "unsafe" :write_paths ["../out"])]
                     [(:id "fix" :title "fake" :state "accepted")]
                     [(:id "fix" :title "first") (:id "fix" :title "second")]))
        (should-error (ende-swarm-board-test--call "update" :tasks bad)))
      (should (ende-swarm-board-check main "fix"))
      (should-error (ende-swarm-board-check main "run"))
      (should (equal (ende-swarm-board-test--call "list") before)))
    (let ((child (ende-swarm-board-test--spawn main "fix")))
      (should-error (ende-swarm-board-check main "later"))
      (let ((ende-tools--execution-owner (ende-job-id child)))
        (setf (ende-job-request-phase child) 'work)
        (should-not (ende-swarm-board-pending child))
        (should-error (ende-swarm-board-test--call "list")))
      (should-error (ende-swarm-board-test--call "cancel" :task_id "fix" :reason "Still needed"))
      (should-error (ende-swarm-board-test--call "supersede" :task_id "fix" :replacement "run" :reason "Cycle"))
      (should (ende-job-current-p child))
      (ende-swarm-board-test--call "supersede" :task_id "fix" :replacement "later" :reason "Revised scope")
      (should (eq (ende-job-state child) 'cancelled))
      (should (equal (plist-get (ende-swarm-board-test--task "fix") :state) "superseded"))
      (should (equal (plist-get (ende-swarm-board-test--task "run") :waiting_for) "later"))
      (should (ende-swarm-board-check main "later")))))

(ert-deftest ende-swarm-board-delivery-needs-verification-and-acceptance ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board-test--call "init" :goal "Choose" :criteria ["Compared" "Recommended"]
                                 :tasks [(:id "review" :title "Review")])
    (let ((child (ende-swarm-board-test--spawn main "review")))
      (ende-job-finish child "Done")
      (should (equal (plist-get (ende-swarm-board-test--task "review") :state) "delivered"))
      (should-error (ende-swarm-board-test--call "accept" :task_id "review"))
      (ende-swarm-board-test--call "verify" :task_id "review" :pass t :verification "Compared findings")
      (should-error (ende-swarm-board-test--call "complete" :evidence ["Comparison" "Choice"]))
      (ende-swarm-board-test--call "accept" :task_id "review")
      (should-error (ende-swarm-board-test--call "complete" :evidence ["Only one"]))
      (should (ende-swarm-board-pending main))
      (ende-swarm-board-test--call "complete" :evidence ["Comparison" "Choice"])
      (should-not (ende-swarm-board-pending main))
      (should (equal (plist-get (ende-swarm-board-test--call "list") :state) "completed")))))

(ert-deftest ende-swarm-board-retries-do-not-reset-or-consume-other-tasks ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board-test--call "init" :goal "Run" :criteria ["Proven"]
                                 :tasks [(:id "x" :title "Run") (:id "y" :title "Report" :deps ["x"])])
    (should-error (ende-swarm-board-test--call "block" :reason "Not stranded"))
    (let ((first (ende-swarm-board-test--spawn main "x")))
      (ende-job-fail first (ende-error-create :message "Failed" :kind 'test))
      (ende-swarm-board-test--call "update" :tasks [(:id "x" :title "Retry")])
      (let ((second (ende-swarm-board-test--spawn main "x")))
        (ende-swarm-board-settle main "x" first)
        (should (equal (plist-get (ende-swarm-board-test--task "x") :state) "running"))
        (ende-job-finish second "Unverified")
        (ende-swarm-board-test--call "verify" :task_id "x" :pass :json-false :verification "Incorrect"))
      (ende-queue-cancel-ids (list (ende-job-id (ende-swarm-board-test--spawn main "x"))))
      (let ((task (ende-swarm-board-test--task "x")))
        (should (equal (plist-get task :state) "blocked"))
        (should (= (plist-get task :attempt) 3)))
      (should-error (ende-swarm-board-check main "x"))
      (should-error (ende-swarm-board-test--call "update" :tasks [(:id "x" :title "Again")]))
      (should (ende-swarm-board-pending main))
      (ende-swarm-board-test--call "block" :reason "Need a working fixture to proceed")
      (should-not (ende-swarm-board-pending main)))))

(ert-deftest ende-swarm-board-verification-tracks-the-promoted-revision ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board-test--call "init" :goal "Integrate" :criteria ["Tested"]
                                 :tasks [(:id "x" :title "Implement" :write_paths ["a"])])
    (let ((child (ende-swarm-board-test--spawn main "x"))
          (candidate (list :status "verified" :tester (ende-job-id main) :snapshot "snap" :changesets ["cs-a"])))
      (ende-transcript-tool-result (ende-job-ensure-transcript child) '(:name "publish_changes")
                                   "{\"ok\":true,\"result\":{\"changeset\":\"cs-a\"}}")
      (ende-job-finish child "Ready")
      (should (equal (plist-get (ende-swarm-board-test--task "x") :changesets) ["cs-a"]))
      (puthash :candidate candidate (ende-job-swarm main))
      (cl-flet ((verify (id)
                  (ende-swarm-board-test--call "verify" :task_id "x" :pass t :verification "Tests passed" :snapshot id)))
        (should-error (verify "stale"))
        (verify "snap")
        (should-error (ende-swarm-board-test--call "accept" :task_id "x"))
        (setf (plist-get candidate :status) "accepted" (plist-get candidate :snapshot) "new")
        (should-error (ende-swarm-board-test--call "accept" :task_id "x"))
        (verify "new")
        (ende-swarm-board-test--call "accept" :task_id "x")
        (should (equal (plist-get (ende-swarm-board-test--task "x") :state) "accepted"))))))

(defun ende-swarm-board-test--observe-head (main head)
  "Record an inline Git HEAD observation on MAIN."
  (ende-transcript-tool-result
   (ende-job-ensure-transcript main)
   '(:name "run_host_command" :arguments "{\"command\":{\"program\":\"git\",\"args\":[\"rev-parse\",\"HEAD\"]}}")
   (json-encode (list :ok t :result (list :exit_code 0 :stdout (concat head "\n"))))))

(ert-deftest ende-swarm-board-git-gate-needs-a-fresh-main-observation ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board-test--call "init" :goal "Commit" :criteria ["Tested"] :require_commits t
                                 :tasks [(:id "x" :title "Implement" :write_paths ["a"])])
    (let ((sha (make-string 40 ?a)))
      (ende-job-finish (ende-swarm-board-test--spawn main "x") "Done")
      (ende-swarm-board-test--call "verify" :task_id "x" :pass t :verification "Tests passed")
      (ende-swarm-board-test--observe-head main sha)
      (ende-swarm-board-test--call "accept" :task_id "x")
      (should-error (ende-swarm-board-test--call "complete" :evidence ["Checked"]))
      (should-error (ende-swarm-board-test--call "commit" :task_id "x" :commit sha))
      (ende-swarm-board-test--observe-head main sha)
      (should-error (ende-swarm-board-test--call "commit" :task_id "x" :commit (make-string 40 ?b)))
      (ende-swarm-board-test--call "commit" :task_id "x" :commit sha)
      (ende-swarm-board-test--call "complete" :evidence ["Checked"])
      (should-not (ende-swarm-board-pending main)))))

(ert-deftest ende-swarm-board-list-pages-do-not-reset-stalls-or-change-tool-schemas ()
  (ende-swarm-board-test--with-main
    (let ((schemas (lambda () (json-encode (ende-tool-definitions (ende-job-access-policy main) nil 'openai-responses)))))
      (let ((before (funcall schemas)))
        (ende-swarm-board-test--call "init" :goal "Lots" :criteria ["All"]
                                     :tasks (vconcat (cl-loop for i below 12 collect
                                                              (list :id (number-to-string i) :title "Test"))))
        (should-not (ende-swarm-board-stalled-p main))
        (let* ((page (ende-swarm-board-test--call "list")) (next (plist-get page :next_index))
               (rest (ende-swarm-board-test--call "list" :start_index next)))
          (should (= (length (plist-get page :tasks)) next))
          (should (= 12 (+ next (length (plist-get rest :tasks)))))
          (should-not (plist-get rest :next_index)))
        (should-not (ende-swarm-board-stalled-p main))
        (should (ende-swarm-board-stalled-p main))
        (ende-swarm-board-test--call "cancel" :task_id "1" :reason "Duplicate")
        (should-not (ende-swarm-board-stalled-p main))
        (should (string-match-p "swarm_board" before))
        (should (equal before (funcall schemas)))))))

(ert-deftest ende-swarm-board-restores-only-proven-work-without-live-handles ()
  (let ((sha (make-string 40 ?f)) json)
    (ende-swarm-board-test--with-main
      (should-not (ende-swarm-board-export main))
      (ende-swarm-board-test--call "init" :goal "Check ✓" :criteria ["Tested"] :require_commits t
                                   :tasks [(:id "x" :title "First" :write_paths ["a"])
                                           (:id "y" :title "Second" :deps ["x"])
                                           (:id "z" :title "Third")])
      (ende-job-finish (ende-swarm-board-test--spawn main "x") "Done")
      (ende-swarm-board-test--call "verify" :task_id "x" :pass t :verification "Tests passed")
      (ende-swarm-board-test--call "accept" :task_id "x")
      (ende-swarm-board-test--observe-head main sha)
      (ende-swarm-board-test--call "commit" :task_id "x" :commit sha)
      (let ((child (ende-swarm-board-test--spawn main "y")))
        (ende-transcript-tool-result (ende-job-ensure-transcript child) '(:name "publish_changes")
                                     "{\"ok\":true,\"result\":{\"changeset\":\"cs-private\"}}")
        (ende-job-finish child "Ready"))
      (puthash :candidate '(:status "accepted" :snapshot "snap-private" :changesets ["cs-private"]) (ende-job-swarm main))
      (ende-swarm-board-test--call "verify" :task_id "y" :pass t :verification "Passed" :snapshot "snap-private")
      (ende-swarm-board-test--call "accept" :task_id "y")
      (ende-swarm-board-test--spawn main "z")
      (setq json (ende-swarm-board-export main))
      (should-not (string-match-p "private\\|\"owner\"\\|\"since\"" json)))
    (ende-swarm-board-test--with-main
      (let ((invalid (json-parse-string json)))
        (puthash "deps" ["y"] (aref (gethash "tasks" invalid) 0))
        (should-error (ende-swarm-board-restore main (json-serialize invalid) t))
        (should-not (ende-swarm-board-export main)))
      (ende-swarm-board-restore main json t)
      (should (equal (plist-get (ende-swarm-board-test--call "list") :goal) "Check ✓"))
      (should (equal (plist-get (ende-swarm-board-test--task "x") :commit) sha))
      (should (ende-swarm-board-pending main))
      (dolist (id '("y" "z"))
        (should (ende-swarm-board-check main id))
        (should (= (plist-get (ende-swarm-board-test--task id) :attempt) 1)))
      (should-error (ende-swarm-board-restore main json t)))
    (ende-swarm-board-test--with-main
      (ende-swarm-board-restore main json nil)
      (should (ende-swarm-board-check main "x"))
      (should-not (plist-get (ende-swarm-board-test--task "x") :commit))
      (should-error (ende-swarm-board-check main "y")))))

(provide 'ende-swarm-board-test)
;;; ende-swarm-board-test.el ends here
