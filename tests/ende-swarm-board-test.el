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

(defun ende-swarm-board-test--child (parent role task &optional settle)
  "Publish TASK to PARENT's ROLE with optional SETTLE callback."
  (ende-job-publish-child
   parent (list 'agent :profile (ende-job-profile parent) :instruction (list :role role :task task)
                :prepare #'ende-agent-private-target :delegated-settlement settle)
   (ende-job-next-child-path parent)))

(defun ende-swarm-board-test--spawn (main id &optional role)
  "Exercise publication and settlement of MAIN's assignment ID to ROLE."
  (ende-swarm-board-check main id)
  (let ((child (ende-swarm-board-test--child main (or role 'worker) id
                                             (lambda (job) (ende-swarm-board-settle main id job)))))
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

(ert-deftest ende-swarm-board-plan-keeps-sibling-obligations-and-stable-parents ()
  (let* ((plan (ende-swarm-board--plan nil [(:id "work" :title "Work" :parent_id "team")
                                            (:id "team" :title "Ship" :criteria ["Tested"])]))
         (board (ende-swarm-board--plan plan [(:id "test" :title "Test" :deps ["fix"])
                                              (:id "fix" :title "Fix")
                                              (:id "other" :title "Check" :parent_id "team")] "work"))
         (children (ende-swarm-board--children (plist-get board :tasks))))
    (should (equal (mapcar (lambda (task) (plist-get task :id)) (ende-swarm-board--descendants children "team"))
                   '("work" "test" "fix" "other")))
    (dolist (bad '([(:id "x" :title "Missing" :parent_id "absent")]
                   [(:id "x" :title "Cycle" :parent_id "y") (:id "y" :title "Cycle" :parent_id "x")]
                   [(:id "x" :title "Other team" :parent_id "team" :deps ["fix"])]
                   [(:id "x" :title "No criteria" :criteria [])]
                   [(:id "x" :title "Repeated" :criteria ["ok" "ok"])]
                   [(:id "work" :title "Move")]
                   [(:id "work" :title "Promote" :parent_id "team" :criteria ["Tested"])]
                   [(:id "team" :title "Demote")]))
      (should-error (ende-swarm-board--plan board bad)))
    (should (equal (plist-get (ende-swarm-board--task board "work") :parent_id) "team"))))

(ert-deftest ende-swarm-board-retirement-precedes-nested-settlement ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board--publish
     main (ende-swarm-board--plan (ende-swarm-board--goal '(:goal "Ship" :criteria ["Tested"]))
                                  [(:id "team" :title "Work") (:id "next" :title "Alternative")
                                   (:id "check" :title "Check" :deps ["team"])
                                   (:id "work" :title "Implement" :parent_id "team")
                                   (:id "later" :title "Review" :parent_id "work")]))
    (let* ((lead (ende-swarm-board-test--spawn main "team")) observed
           (worker (ende-swarm-board-test--child lead 'worker "Work"
                                                   (lambda (_) (setq observed (ende-swarm-board--board main)))))
           (initial (ende-swarm-board--board main)))
      (ende-process-next)
      (should (ende-job-current-p worker))
      (ende-swarm-board--replace main initial (ende-swarm-board--task initial "work")
                                 (list :state "running" :attempt 1 :owner (ende-job-id worker)))
      (let* ((board (ende-swarm-board--board main)) (task (ende-swarm-board--task board "team")))
        (should-error (ende-swarm-board--retire main board task "supersede" '(:replacement "work" :reason "Move")))
        (should (eq board (ende-swarm-board--board main)))
        (should (ende-job-live-p worker))
        (ende-swarm-board--retire main board task "supersede" '(:replacement "next" :reason "Revise")))
      (should (eq (ende-job-state lead) 'cancelled))
      (should (eq (ende-job-state worker) 'cancelled))
      (should (eq observed (ende-swarm-board--board main)))
      (should (equal (plist-get (ende-swarm-board--task observed "check") :deps) ["next"]))
      (dolist (id '("team" "work" "later"))
        (let ((task (ende-swarm-board--task observed id)))
          (should (equal (plist-get task :state) (if (equal id "team") "superseded" "cancelled")))
          (should-not (plist-get task :owner))))
      (should-error (ende-swarm-board--plan observed [(:id "new" :title "Revive")] "work")))))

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

(defun ende-swarm-board-test--ids (page)
  "Return the task IDs in PAGE in display order."
  (mapcar (lambda (row) (plist-get row :id)) (plist-get page :tasks)))

(ert-deftest ende-swarm-board-list-filters-before-counting-and-paging ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board--publish
     main (ende-swarm-board--plan
           (ende-swarm-board--goal '(:goal "Private goal" :criteria ["Private criteria"]))
           (vconcat [(:id "team" :title "Ship" :criteria ["Tested"])
                     (:id "private" :title "Private branch") (:id "nested" :title "Test" :parent_id "0")]
                    (cl-loop for i below 9 collect (list :id (number-to-string i) :title "Work" :parent_id "team")))))
    (let ((page (ende-swarm-board-test--call "list")))
      (should (equal (ende-swarm-board-test--ids page) '("team" "private")))
      (should (= (plist-get page :total) 2))
      (should (= (plist-get (plist-get (aref (plist-get page :tasks) 0) :progress) :total) 9))
      (should (equal (plist-get (ende-swarm-board-test--task "nested") :parent_id) "0")))
    (let* ((child (ende-swarm-board-test--spawn main "team" 'team))
           (ende-tools--execution-owner (ende-job-id child)))
      (setf (ende-job-request-phase child) 'work
            (ende-job-access-policy child) (ende-swarm-policy main nil t))
      (let ((page (ende-swarm-board-test--call "list")))
        (should (equal (ende-swarm-board-test--ids page) '("team")))
        (should-not (plist-get (aref (plist-get page :tasks) 0) :progress))
        (should (equal (plist-get (aref (plist-get page :tasks) 0) :criteria) ["Tested"])))
      (should-error (ende-swarm-board-test--call "list" :task_id "0"))
      (setf (ende-job-access-policy child) (ende-swarm-policy main '(:swarm-policy (lead)) t))
      (let* ((page (ende-swarm-board-test--call "list"))
             (rest (ende-swarm-board-test--call "list" :start_index (plist-get page :next_index))))
        (should (equal (plist-get page :total) 11))
        (should (equal (append (ende-swarm-board-test--ids page) (ende-swarm-board-test--ids rest))
                       '("team" "nested" "0" "1" "2" "3" "4" "5" "6" "7" "8")))
        (should-not (plist-get rest :next_index))
        (should-not (string-match-p "[Pp]rivate" (json-encode page))))
      (should (equal (ende-swarm-board-test--ids (ende-swarm-board-test--call "list" :parent_id "0")) '("nested")))
      (should-error (ende-swarm-board-test--call "list" :parent_id "0" :task_id "nested"))
      (should-error (ende-swarm-board-test--call "list" :task_id "private"))
      (should-error (ende-swarm-board-test--call "list" :parent_id "private"))
      (should-error (ende-swarm-board-test--call "cancel" :task_id "0" :reason "No")))))

(ert-deftest ende-swarm-board-review-is-limited-to-the-actual-parents-assignments ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board--publish
     main (ende-swarm-board--plan (ende-swarm-board--goal '(:goal "Root" :criteria ["Checked"]))
                                  [(:id "team" :title "Ship") (:id "other" :title "Elsewhere")
                                   (:id "todo" :title "Not assigned" :parent_id "team")
                                   (:id "work" :title "Test" :parent_id "team")]))
    (ende-job-finish (ende-swarm-board-test--spawn main "other" 'writer) "Done")
    (let* ((lead (ende-swarm-board-test--spawn main "team"))
           (worker (ende-swarm-board-test--child lead 'writer "Write"))
           (qa (ende-swarm-board-test--child lead 'qa "Review"))
           (board (ende-swarm-board--board main)) (ende-tools--execution-owner (ende-job-id qa)))
      (ende-process-next)
      (should (ende-job-current-p qa))
      (ende-job-finish worker "Done")
      (ende-swarm-board--replace main board (ende-swarm-board--task board "work")
                                 (list :state "delivered" :attempt 1 :owner (ende-job-id worker)))
      (let ((ende-tools--execution-owner (ende-job-id lead)))
        (setf (ende-job-request-phase lead) 'work
              (ende-job-access-policy lead)
              (ende-swarm-policy main '(:swarm-policy (lead (read self (subtree writer)))) t))
        (let ((page (ende-swarm-board-test--call "list")))
          (should (equal (ende-swarm-board-test--ids page) '("team" "work")))
          (should (= (plist-get (plist-get (aref (plist-get page :tasks) 0) :progress) :total) 1))))
      (setf (ende-job-request-phase qa) 'work)
      (cl-labels ((page (swarm)
                    (setf (ende-job-access-policy qa) (ende-swarm-policy lead (list :swarm-policy swarm) t))
                    (ende-swarm-board-test--call "list")))
        (should-not (ende-swarm-board-test--ids (page '(lead))))
        (let ((review (page '(reviewer))))
          (should (equal (ende-swarm-board-test--ids review) '("work")))
          (should-not (plist-get (aref (plist-get review :tasks) 0) :parent_id))
          (should-error (ende-swarm-board-test--call "list" :parent_id "team")))
        (should-not (ende-swarm-board-test--ids (page '(reviewer (read (siblings worker))))))
        (should (equal (ende-swarm-board-test--ids (page '(reviewer (read (siblings writer))))) '("work")))
        (should (equal (ende-swarm-board-test--ids (page '(worker (read parent)))) '("team")))
        (should (equal (plist-get (page '(worker (read root))) :goal) "Root"))
        (should (equal (ende-swarm-board-test--ids (page '(worker (read all)))) '("team" "other" "todo" "work")))))))

(ert-deftest ende-swarm-board-rechecks-the-live-policy-not-the-dispatch-policy ()
  (ende-swarm-board-test--with-main
    (ende-swarm-board-test--call "init" :goal "Private goal" :criteria ["Private criteria"]
                                 :tasks [(:id "private" :title "Prepare")
                                         (:id "work" :title "Build" :deps ["private"])])
    (ende-job-finish (ende-swarm-board-test--spawn main "private" 'planner) "Done")
    (ende-swarm-board-test--call "verify" :task_id "private" :pass t :verification "Ready")
    (ende-swarm-board-test--call "accept" :task_id "private")
    (let* ((worker (ende-swarm-board-test--spawn main "work"))
           (full (ende-job-access-policy main)) (spawn '(:active-tools (spawn_agent) :spawn-roles (worker)))
           (args (json-parse-string "{\"action\":\"list\"}")))
      (cl-labels ((dispatch () (ende-tool-call 'swarm_board args nil full))
                  (fields (policy) (alist-get :properties (ende-agent--spawn-parameters policy 'openai-responses))))
        (setf (ende-job-access-policy main)
              (ende-swarm-policy main (append spawn '(:swarm-policy (main (read (children worker)))))))
        (let ((page (plist-get (dispatch) :result)))
          (should (equal (ende-swarm-board-test--ids page) '("work")))
          (should (= (plist-get page :total) 1))
          (should-not (string-match-p "[Pp]rivate" (json-encode page)))
          (should-not (string-search (gethash :summary (ende-job-swarm main)) (ende-swarm-board-pending main))))
        (setf (ende-job-access-policy main) (ende-swarm-policy main (append spawn '(:swarm-policy (main (read))))))
        (should-not (plist-get (dispatch) :ok))
        (setf (ende-job-access-policy main) (ende-swarm-policy main nil))
        (should-not (plist-get (dispatch) :ok))
        (setf (ende-job-access-policy main) full)
        (let ((ende-tools--execution-owner (ende-job-id worker)))
          (setf (ende-job-request-phase worker) 'work
                (ende-job-access-policy worker) (ende-swarm-policy main '(:swarm-policy (worker (read))) t))
          (should-not (memq 'swarm_board (plist-get (ende-job-access-policy worker) :swarm-tools)))
          (should-not (plist-get (dispatch) :ok))
          (setf (ende-job-access-policy worker) (ende-swarm-policy main spawn t))
          (should (alist-get :task_id (fields full)))
          (should-not (alist-get :task_id (fields (ende-job-access-policy worker))))
          (should (equal (ende-swarm-board-test--ids (plist-get (dispatch) :result)) '("work")))
          (setf (ende-job-request-phase worker) 'compact)
          (should-not (plist-get (dispatch) :ok))
          (setf (ende-job-request-phase worker) 'work)
          (ende-job-finish worker "Done")
          (should-not (plist-get (dispatch) :ok)))))))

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

(ert-deftest ende-swarm-board-recovery-follows-top-level-commit-proof ()
  (let ((sha (make-string 40 ?a)) json)
    (ende-swarm-board-test--with-main
      (ende-swarm-board--publish
       main `(:state "active" :goal "Ship" :criteria ["Tested"] :require_commits t
              :tasks [(:id "leaf" :title "Fix" :parent_id "part" :attempt 3 :state "accepted" :verification "Fixed"
                       :write_paths ["a"] :owner 42 :snapshot "private" :changesets ["private"])
                      (:id "part" :title "Build" :criteria ["Built"] :parent_id "team" :attempt 2
                       :state "accepted" :verification "Built")
                      (:id "team" :title "Team" :attempt 1 :state "committed" :commit ,sha :verification "Passed")
                      (:id "other" :title "Other" :attempt 1 :state "running")
                      (:id "claim" :title "Nested" :parent_id "other" :attempt 1 :state "committed"
                       :commit ,sha :verification "Not enough")]))
      (setq json (ende-swarm-board-export main))
      (should-not (string-match-p "private\\|owner" json)))
    (dolist (same '(t nil))
      (ende-swarm-board-test--with-main
        (ende-swarm-board-restore main json same)
        (let* ((board (ende-swarm-board--board main)) (children (ende-swarm-board--children (plist-get board :tasks)))
               (part (ende-swarm-board--task board "part")) (leaf (ende-swarm-board--task board "leaf")))
          (should (equal (plist-get part :criteria) ["Built"]))
          (should (equal (plist-get part :parent_id) "team"))
          (should (equal (plist-get part :state) (if same "accepted" "pending")))
          (should (= (plist-get part :attempt) 2))
          (should (equal (plist-get leaf :state) (if same "accepted" "blocked")))
          (should (= (plist-get leaf :attempt) 3))
          (should (= (plist-get (ende-swarm-board--progress board (gethash "part" children)) :resolved) (if same 1 0)))
          (should (equal (plist-get (ende-swarm-board--task board "claim") :state) "pending"))
          (should-not (plist-get (ende-swarm-board--task board "claim") :commit)))))))

(provide 'ende-swarm-board-test)
;;; ende-swarm-board-test.el ends here
