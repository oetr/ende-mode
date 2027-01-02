;;; ende-swarm-board.el --- Goal and task state for swarms -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Main owns the goal; assigned agents may plan within their branches.
;; Only publication and settlement can bind an attempt or deliver its result.

;;; Code:

(require 'cl-lib)
(require 'ende-queue)
(require 'ende-tools)
(require 'ende-chat-config)
(require 'ende-swarm-store)

(defconst ende-swarm-board--max-attempts 3 "First assignment plus two retries.")
(defconst ende-swarm-board--removed '("cancelled" "superseded"))

(defun ende-swarm-board--root (job)
  "Return the swarm state only for its root chat JOB."
  (and (ende-job-swarm job) (eq job (ende-job-family-root (ende-job-family job)))
       (eq (ende-job-type job) 'chat) (ende-job-swarm job)))

(defun ende-swarm-board--board (job)
  "Return JOB's family board if initialized."
  (when-let* ((swarm (ende-job-swarm job))) (gethash :board swarm)))

(defun ende-swarm-board--enabled-p (job)
  "Return non-nil if JOB may currently issue board requests."
  (let ((policy (and job (ende-job-access-policy job))))
    (and (ende-job-swarm job) (ende-job-current-p job) (eq (ende-job-request-phase job) 'work)
         (eq ende-tools--request-phase 'work) (memq 'swarm_board (plist-get policy :swarm-tools))
         (memq 'swarm_board (plist-get policy :active-tools)))))

(defun ende-swarm-board--active (job)
  "Require an active board for JOB."
  (let ((board (ende-swarm-board--board job)))
    (unless board (error "Initialize swarm_board before assigning tasks"))
    (unless (equal (plist-get board :state) "active") (error "Swarm goal is closed"))
    board))

(defun ende-swarm-board--id (id)
  "Check stable task ID."
  (let ((case-fold-search nil))
    (unless (and (stringp id) (string-match-p "\\`[A-Za-z0-9_-]\\{1,32\\}\\'" id))
      (error "Expected a task ID of 1-32 letters, digits, underscores or hyphens")))
  id)

(defun ende-swarm-board--strings (args key count width &optional required)
  "Read up to COUNT distinct strings of WIDTH from ARGS at KEY.
Require a nonempty array when REQUIRED."
  (let ((items (or (ende-tools--argument args key) [])))
    (unless (and (vectorp items) (<= (if required 1 0) (length items) count)
                 (cl-every (lambda (item)
                             (and (stringp item) (not (string-blank-p item)) (<= (length item) width)
                                  (not (string-match-p "[[:cntrl:]]" item)))) items)
                 (= (length items) (length (delete-dups (append items nil)))))
      (error "Invalid %s: expected %d-%d distinct strings, up to %d characters each" key (if required 1 0) count width))
    (vconcat (mapcar #'substring-no-properties items))))

(defun ende-swarm-board--goal (args)
  "Validate goal and acceptance criteria in ARGS."
  (let ((commits (ende-tools--argument args "require_commits")))
    (unless (memq commits '(nil t :false :json-false)) (error "require_commits must be boolean"))
    (list :state "active" :goal (ende-tools--activity-text args "goal" 512 t)
          :criteria (ende-swarm-board--strings args "criteria" 8 160 t)
          :require_commits (if (eq commits t) t :json-false))))

(defun ende-swarm-board--spec (item &optional default-parent)
  "Return validated planning fields from ITEM, under DEFAULT-PARENT if omitted."
  (let* ((keys (mapcar #'ende-tools--property-name (ende-tools--object-keys item)))
         (parent (if (member "parent_id" keys) (ende-swarm-board--id (ende-tools--argument item "parent_id"))
                   default-parent))
         (deps (ende-swarm-board--strings item "deps" 32 32))
         (paths (ende-swarm-board--strings item "write_paths" 16 256)))
    (mapc #'ende-swarm-board--id deps)
    (mapc #'ende-tools--strict-relative-path paths)
    (append (list :id (ende-swarm-board--id (ende-tools--argument item "id"))
                  :title (ende-tools--activity-text item "title" 120 t) :deps deps :write_paths paths)
            (when parent (list :parent_id parent))
            (when (member "criteria" keys) (list :criteria (ende-swarm-board--strings item "criteria" 8 160 t))))))

(defun ende-swarm-board--index (tasks &optional positions)
  "Index TASKS by unique ID, storing vector offsets instead of rows if POSITIONS."
  (let ((index (make-hash-table :test #'equal)))
    (cl-loop for task across tasks for i from 0 for id = (plist-get task :id) do
             (when (gethash id index) (error "Duplicate task: %s" id))
             (puthash id (if positions i task) index))
    index))

(defun ende-swarm-board--children (tasks)
  "Index TASKS in board order by parent ID, with nil for top-level rows."
  (let ((children (make-hash-table :test #'equal)))
    (cl-loop for i downfrom (1- (length tasks)) to 0 for task = (aref tasks i) do
             (push task (gethash (plist-get task :parent_id) children)))
    children))

(defun ende-swarm-board--descendants (children id)
  "Return the descendants of ID in preorder from validated CHILDREN."
  (let ((todo (gethash id children)) rows)
    (while todo
      (let ((task (pop todo)))
        (push task rows)
        (setq todo (append (gethash (plist-get task :id) children) todo))))
    (nreverse rows)))

(defun ende-swarm-board--task (board id &optional index)
  "Look up ID on BOARD or signal an error, using INDEX if supplied."
  (ende-swarm-board--id id)
  (or (if index (gethash id index)
        (cl-find id (plist-get board :tasks) :test #'equal :key (lambda (task) (plist-get task :id))))
      (error "Unknown task: %s" id)))

(defun ende-swarm-board--assignment (job board)
  "Return JOB's current assignment on its family BOARD, if any."
  (seq-find (lambda (task) (and (eql (plist-get task :owner) (ende-job-id job))
                                (equal (plist-get task :state) "running")))
            (plist-get board :tasks)))

(defun ende-swarm-board--scopes (job operation)
  "Return JOB's actual grants for OPERATION."
  (alist-get operation (plist-get (ende-job-access-policy job) :swarm-permissions)))

(defun ende-swarm-board--owner (job task)
  "Resolve TASK's retained owner only within JOB's family."
  (when-let* ((handle (plist-get task :owner)) (agent (ende-queue-retained-job-by-id handle))
              ((eq (ende-job-family agent) (ende-job-family job))))
    agent))

(defun ende-swarm-board--scope-filter (job board operation)
  "Return a predicate granting JOB's OPERATION on BOARD rows.
Pass nil instead of a row to check access to the root goal."
  (let* ((grants (ende-swarm-board--scopes job operation))
         (root (ende-job-family-root (ende-job-family job)))
         (parent (ende-job-parent job))
         ;; Even `all' cannot move planning outside an agent's own assignment.
         (scopes (if (and parent (memq operation '(goals tasks)) (memq 'all grants)) '(subtree) grants))
         (own (and parent (ende-swarm-board--assignment job board)))
         (id (plist-get own :id))
         (above (and parent (not (eq parent root)) (ende-swarm-board--assignment parent board)))
         (below (make-hash-table :test #'eq)))
    (when (and id (or (memq 'subtree scopes) (assq 'subtree scopes)))
      (let ((children (ende-swarm-board--children (plist-get board :tasks))))
        (dolist (task (ende-swarm-board--descendants children id)) (puthash task t below))))
    (lambda (task)
      (let* ((owner (ende-swarm-board--owner job task))
             (relation
              (cond
               ((not task) (cond ((eq job root) 'self) ((eq parent root) 'parent) (t 'root)))
               ((eq task own) 'self)
               ((and (or id (eq job root)) (equal (plist-get task :parent_id) id)) 'children)
               ((or (eq job root) (gethash task below)) 'subtree)
               ((eq task above) 'parent)
               ;; Shared task parent IDs alone do not prove a sibling assignment.
               ((and owner (not (eq owner job)) (eq (ende-job-parent owner) parent)
                     (or above (eq parent root)) (equal (plist-get task :parent_id) (plist-get above :id))) 'siblings)
               (t 'other))))
        (or (and (not task) (memq 'root scopes))
            (ende-swarm-scope-matches-p scopes relation (and owner (plist-get (ende-job-instruction owner) :role))))))))

(defun ende-swarm-board--parent-id (job board)
  "Return JOB's assignment ID on BOARD, or nil only for Main."
  (unless (ende-swarm-board--root job)
    (or (plist-get (ende-swarm-board--assignment job board) :id)
        (error "Planning requires a current assignment"))))

(defun ende-swarm-board--edit-check (job board)
  "Return a function requiring JOB's planning permission for a BOARD row."
  (let ((tasks (ende-swarm-board--scope-filter job board 'tasks))
        (goals (ende-swarm-board--scope-filter job board 'goals)))
    (lambda (task)
      (unless (funcall (if (plist-get task :criteria) goals tasks) task)
        (error "Not permitted to plan this task or goal")))))

(defun ende-swarm-board--validate (tasks)
  "Reject invalid hierarchies, sibling links and cycles in TASKS.
Count parents as prerequisites so both kinds of chain use one worklist."
  (let ((index (ende-swarm-board--index tasks)) (counts (make-hash-table :test #'equal))
        (dependents (make-hash-table :test #'equal)) ready)
    (cl-loop for task across tasks for id = (plist-get task :id) for parent = (plist-get task :parent_id)
             for deps = (plist-get task :deps) for replacement = (plist-get task :replacement)
             for needs = (append deps (and parent (list parent))) do
             (dolist (peer (append deps (and replacement (list replacement))))
               (unless (and (gethash peer index) (not (equal id peer))
                            (equal parent (plist-get (gethash peer index) :parent_id)))
                 (error "%s needs a distinct sibling task, not %s" id peer)))
             (puthash id (length needs) counts)
             (unless needs (push id ready))
             (dolist (dep needs)
               (unless (gethash dep index) (error "%s needs missing parent %s" id dep))
               (when (and (member (plist-get (gethash dep index) :state) ende-swarm-board--removed)
                          (not (member (plist-get task :state) ende-swarm-board--removed)))
                 (error "%s still needs %s; update dependencies or supersede it" id dep))
               (push id (gethash dep dependents))))
    (while ready
      (let ((id (pop ready)))
        (remhash id counts)
        (dolist (next (gethash id dependents))
          (when (zerop (cl-decf (gethash next counts))) (push next ready)))))
    (unless (zerop (hash-table-count counts)) (error "Task parent or dependency cycle")))
  tasks)

(defun ende-swarm-board--plan (board items &optional default-parent)
  "Apply planning ITEMS to BOARD atomically, defaulting to DEFAULT-PARENT."
  (unless (and (vectorp items) (<= 1 (length items) 32)) (error "Provide 1-32 tasks per call"))
  (let* ((tasks (copy-sequence (or (plist-get board :tasks) [])))
         (positions (ende-swarm-board--index tasks t)) seen added)
    (cl-loop for item across items do
             (ende-tools--assert-properties item '("id" "title" "deps" "write_paths" "parent_id" "criteria") "task")
             (let* ((spec (ende-swarm-board--spec item default-parent)) (id (plist-get spec :id))
                    (pos (gethash id positions))
                    (old (and pos (aref tasks pos))) (attempt (or (plist-get old :attempt) 0))
                    (task (append spec (list :attempt attempt :state "pending"))))
               (when (member id seen) (error "Duplicate task: %s" id))
               (push id seen)
               (cond ((not old) (push task added))
                     ((or (not (equal (plist-get old :parent_id) (plist-get task :parent_id)))
                          (not (eq (null (plist-get old :criteria)) (null (plist-get task :criteria)))))
                      (error "Cannot change parent or goal kind of %s" id))
                     ((and (member (plist-get old :state) '("pending" "failed" "blocked"))
                           (< attempt ende-swarm-board--max-attempts)) (aset tasks pos task))
                     (t (error "Task %s cannot be replanned" id)))))
    (plist-put (copy-sequence board) :tasks (ende-swarm-board--validate (vconcat tasks (nreverse added))))))

(defun ende-swarm-board--done-p (board task)
  "Whether TASK is resolved on BOARD."
  (let ((state (plist-get task :state)))
    (or (member state ende-swarm-board--removed) (equal state "committed")
        (and (equal state "accepted")
             (or (plist-get task :parent_id) (not (eq (plist-get board :require_commits) t))
                 (and (length= (plist-get task :write_paths) 0) (not (plist-get task :child-writes))))))))

(defun ende-swarm-board--progress (board tasks)
  "Count outcomes for TASKS on BOARD, e.g. one parent's direct children."
  (let ((resolved 0) (running 0) (delivered 0) (blocked 0))
    (seq-doseq (task tasks)
      (when (ende-swarm-board--done-p board task) (cl-incf resolved))
      (pcase (plist-get task :state)
        ("running" (cl-incf running)) ("delivered" (cl-incf delivered)) ("blocked" (cl-incf blocked))))
    (list :total (length tasks) :resolved resolved :running running :delivered delivered :blocked blocked)))

(defun ende-swarm-board--publish (job board)
  "Install BOARD for JOB and refresh its bounded dashboard summary."
  (let ((swarm (ende-job-swarm job)) (stats (ende-swarm-board--progress board (plist-get board :tasks))))
    (unless (equal board (gethash :board swarm)) (puthash :board-stalls 0 swarm))
    (puthash :board board swarm)
    (puthash :summary (format "Swarm %s: %d/%d resolved, %d running, %d delivered, %d blocked"
                              (plist-get board :state) (plist-get stats :resolved) (plist-get stats :total)
                              (plist-get stats :running) (plist-get stats :delivered) (plist-get stats :blocked)) swarm)
    (ende-swarm-board-checkpoint (ende-job-family-root (ende-job-family job)) "running")))

(defun ende-swarm-board--update (job board items)
  "Validate JOB's planning ITEMS against the resulting BOARD before publishing."
  (let* ((next (ende-swarm-board--plan board items (ende-swarm-board--parent-id job board)))
         (index (ende-swarm-board--index (plist-get next :tasks)))
         (check (ende-swarm-board--edit-check job next)))
    (cl-loop for item across items for task = (gethash (ende-tools--argument item "id") index) do
             (funcall check task)
             (while (setq task (gethash (plist-get task :parent_id) index))
               (unless (member (plist-get task :state) '("pending" "running" "failed" "blocked"))
                 (error "Cannot plan beneath delivered or resolved work"))))
    (ende-swarm-board--publish job next)))

(defun ende-swarm-board--delivery (tasks task)
  "Combine TASK's own publications with accepted child selections from TASKS."
  (let* ((children (cl-loop for child across tasks
                            when (and (equal (plist-get child :parent_id) (plist-get task :id))
                                      (equal (plist-get child :state) "accepted")) collect child))
         (inherited (seq-mapcat (lambda (child) (plist-get child :changesets)) children))
         (sets (delete-dups (append (plist-get task :published) inherited)))
         (writes (or (consp inherited)
                     (cl-loop for child in children thereis (or (length> (plist-get child :write_paths) 0)
                                                               (plist-get child :child-writes))))))
    (ende-plist-merge task (list :changesets (vconcat sets) :child-writes writes))))

(defun ende-swarm-board--replace (job board task fields)
  "Publish TASK with updated FIELDS on JOB's BOARD."
  (let ((tasks (copy-sequence (plist-get board :tasks))) (next (ende-plist-merge task fields)))
    (pcase (plist-get next :state)
      ("running" (dolist (key '(:snapshot :slot :published :child-writes)) (cl-remf next key)))
      ("delivered" (setq next (ende-swarm-board--delivery tasks next))))
    (aset tasks (cl-position task tasks :test #'eq) next)
    ;; A lead can deliver before its children are accepted.  Publish both rows together.
    (when-let* (((equal (plist-get next :state) "accepted")) (id (plist-get next :parent_id))
                (parent (ende-swarm-board--task board id)) ((equal (plist-get parent :state) "delivered")))
      (aset tasks (cl-position parent tasks :test #'eq) (ende-swarm-board--delivery tasks parent)))
    (ende-swarm-board--publish job (plist-put (copy-sequence board) :tasks tasks))))

(defun ende-swarm-board--waiting (board task &optional index)
  "Return TASK's first unfinished dependency ID on BOARD, using optional INDEX."
  (seq-find (lambda (id) (not (ende-swarm-board--done-p board (ende-swarm-board--task board id index))))
            (plist-get task :deps)))

(defun ende-swarm-board-check (job task-id)
  "Validate a prospective assignment of TASK-ID by JOB, without mutation."
  (unless (and (ende-swarm-board--enabled-p job) (plist-get (ende-job-access-policy job) :swarm-assign-tasks)
               (ende-chat-config-spawn-roles (ende-job-access-policy job)))
    (error "Swarm task assignment is not enabled"))
  (let* ((board (ende-swarm-board--active job)) (task (ende-swarm-board--task board task-id))
         (parent (ende-swarm-board--parent-id job board))
         (full (memq 'all (ende-swarm-board--scopes job 'read)))
         (ancestors (cl-loop for owner = job then (ende-job-parent owner) while owner collect (ende-job-id owner))))
    (unless (equal parent (plist-get task :parent_id)) (error "Assign only direct child tasks"))
    (funcall (ende-swarm-board--edit-check job board) task)
    (unless (and (member (plist-get task :state) '("pending" "failed"))
                 (< (plist-get task :attempt) ende-swarm-board--max-attempts))
      (error "Task %s is %s, not assignable" task-id (plist-get task :state)))
    (when-let* ((dep (ende-swarm-board--waiting board task)))
      (error "Task %s awaits %s" task-id (if full dep "a dependency")))
    (cl-loop for other across (plist-get board :tasks)
             when (and (equal (plist-get other :state) "running") (not (member (plist-get other :owner) ancestors))
                       (seq-some (lambda (path) (seq-contains-p (plist-get other :write_paths) path))
                                 (plist-get task :write_paths)))
             do (error "Write path already assigned to %s" (if full (plist-get other :id) "another task")))
    t))

(defun ende-swarm-board-assign (job task-id child)
  "Bind a published CHILD to JOB's TASK-ID and charge one attempt."
  (ende-swarm-board-check job task-id)
  (let* ((board (ende-swarm-board--board job)) (task (ende-swarm-board--task board task-id)))
    (unless (and (eq (ende-job-parent child) job) (eq (ende-job-family child) (ende-job-family job))
                 (eq (ende-queue-retained-job-by-id (ende-job-id child)) child)
                 (memq (plist-get (ende-job-instruction child) :role)
                       (ende-chat-config-spawn-roles (ende-job-access-policy job)))
                 (not (ende-swarm-board--assignment child board)))
      (error "Expected an unassigned child in an allowed role"))
    (ende-swarm-board--replace job board task
                               (list :state "running" :attempt (1+ (plist-get task :attempt))
                                     :owner (ende-job-id child) :reason "" :verification "" :changesets []))))

(defun ende-swarm-board--results (job tool &optional since)
  "Return successful TOOL result and call pairs from JOB after entry SINCE."
  (when-let* ((transcript (ende-job-transcript job)))
    (cl-loop for entry in (ende-transcript-entries transcript)
             when (and (eq (ende-transcript-entry-kind entry) 'tool-result)
                       (> (ende-transcript-entry-id entry) (or since 0))
                       (eq (ende-transcript-entry-status entry) 'succeeded))
             append (let ((call (plist-get (ende-transcript-entry-data entry) :call)))
                      (when (equal (plist-get call :name) tool)
                        (when-let* ((reply (ignore-errors (json-parse-string (ende-transcript-entry-text entry))))
                                    ((and (hash-table-p reply) (eq (gethash "ok" reply) t)))
                                    (value (gethash "result" reply)) ((hash-table-p value)))
                          (list (cons value call))))))))

(defun ende-swarm-board--failure (task reason)
  "Return fields for a failed TASK, blocking exhausted attempts with REASON."
  (list :state (if (< (plist-get task :attempt) ende-swarm-board--max-attempts) "failed" "blocked")
        :reason reason))

(defun ende-swarm-board-settle (job task-id child)
  "Record one terminal CHILD outcome for the current attempt at JOB's TASK-ID."
  (when-let* ((board (ende-swarm-board--board job)) (task (ende-swarm-board--task board task-id))
              ((eq job (ende-job-parent child))) ((ende-job-terminal-p child))
              ((equal (plist-get task :state) "running")) ((eql (plist-get task :owner) (ende-job-id child))))
    (ende-swarm-board--replace
     job board task
     (if (eq (ende-job-state child) 'completed)
         (list :state "delivered"
               :published (or (plist-get (ende-job-instruction child) :changesets)
                              (cl-loop for (result) in (ende-swarm-board--results child "publish_changes")
                                       for id = (gethash "changeset" result) when (stringp id) collect id)))
       (ende-swarm-board--failure task (format "Agent %s; retry or revise the assignment" (ende-job-state child)))))))

(defun ende-swarm-board--review-check (job board task operation)
  "Require JOB's OPERATION grant on BOARD for another agent's TASK."
  (unless (and (not (eql (plist-get task :owner) (ende-job-id job)))
               (funcall (ende-swarm-board--scope-filter job board operation) task)
               (or (eq operation 'verify) (plist-get task :parent_id) (ende-swarm-board--root job)))
    (error "Not permitted to %s this task" operation)))

(defun ende-swarm-board--receipt (slot snapshot ids &optional tester)
  "Require SLOT's current verification of IDS at SNAPSHOT.
An assigned TESTER may record a pass while running, but acceptance must
wait for completion.  A promoted Main receipt remains valid."
  (let ((candidate (ende-tools-swarm-candidate slot)))
    (unless (and (stringp snapshot) (equal snapshot (plist-get candidate :snapshot))
                 (not (memq (ende-job-state slot) '(failed cancelled skipped)))
                 (if tester
                     (and (eql (plist-get candidate :tester) (ende-job-id tester))
                          (equal (plist-get candidate :status) "verified"))
                   (or (ende-tools-swarm-verified slot snapshot)
                       (and (ende-swarm-board--root slot) (equal (plist-get candidate :status) "accepted"))))
                 (seq-every-p (lambda (id) (seq-contains-p (plist-get candidate :changesets) id)) ids))
      (error "Provide the current verified snapshot testing these changesets"))))

(defun ende-swarm-board--verify (job board task args)
  "Record JOB's verification of delivered TASK on BOARD from ARGS."
  (ende-swarm-board--review-check job board task 'verify)
  (unless (member (plist-get task :state) '("delivered" "verified")) (error "Verify only delivered tasks"))
  (let* ((pass (ende-tools--argument args "pass")) (verification (ende-tools--activity-text args "verification" 320 t))
         (published (plist-get task :published)) (snapshot (ende-tools--argument args "snapshot"))
         (slot (ende-tools--candidate-owner job)) (current (plist-get task :changesets))
         (ids (if (ende-tools--argument args "changesets")
                  (ende-swarm-board--strings args "changesets" 50 80 t) current)))
    (unless (memq pass '(t :false :json-false)) (error "Specify pass true or false"))
    (unless (seq-every-p (lambda (id) (or (seq-contains-p published id) (seq-contains-p current id))) ids)
      (error "Select changesets published by this attempt"))
    (when (eq pass t)
      (when (and published (not (seq-some (lambda (id) (seq-contains-p published id)) ids)))
        (error "Select at least one publication from this attempt"))
      (dolist (child (ende-swarm-board--descendants (ende-swarm-board--children (plist-get board :tasks))
                                                   (plist-get task :id)))
        (unless (ende-swarm-board--done-p board child) (error "Resolve child tasks before passing the parent"))
        (unless (seq-every-p (lambda (id) (seq-contains-p ids id)) (plist-get child :changesets))
          (error "Include all accepted child changesets")))
      (when (or snapshot (length> ids 0))
        (ende-swarm-board--receipt slot snapshot ids (unless (eq slot job) job))))
    (ende-swarm-board--replace job board task
                               (append (list :verification verification)
                                       (if (eq pass t)
                                           (append (list :state "verified" :changesets ids)
                                                   (when snapshot (list :snapshot snapshot :slot (ende-job-id slot))))
                                         (ende-swarm-board--failure task verification))))))

(defun ende-swarm-board--accept (job board task)
  "Accept verified TASK on JOB's BOARD after any required promotion."
  (ende-swarm-board--review-check job board task 'accept)
  (unless (equal (plist-get task :state) "verified") (error "Accept only verified tasks"))
  (when-let* ((snapshot (plist-get task :snapshot)))
    (let ((slot (ende-queue-retained-job-by-id (plist-get task :slot))))
      (unless (and slot (eq (ende-job-family slot) (ende-job-family job))) (error "Missing verification receipt"))
      (ende-swarm-board--receipt slot snapshot (plist-get task :changesets))
      (unless (or (plist-get task :parent_id)
                  (and (eq slot job) (equal (plist-get (ende-tools-swarm-candidate job) :status) "accepted")))
        (error "Use accept_changes on Main's verified snapshot first; reverify if superseded"))))
  (let ((since (if-let* ((tr (ende-job-transcript job))) (ende-transcript-next-id tr) 0)))
    (ende-swarm-board--replace job board task (list :state "accepted" :since since))))

(defun ende-swarm-board--commit-id (args)
  "Read a full Git commit ID from ARGS."
  (let ((id (ende-tools--required-string args "commit")) (case-fold-search nil))
    (unless (and (memq (length id) '(40 64)) (string-match-p "\\`[a-f0-9]+\\'" id))
      (error "Provide the full lowercase Git commit ID"))
    id))

(defun ende-swarm-board--commit (job board task args)
  "Record Main's observed Git HEAD for accepted TASK on JOB's BOARD from ARGS."
  (unless (and (not (plist-get task :parent_id)) (equal (plist-get task :state) "accepted"))
    (error "Commit only accepted top-level tasks"))
  (let ((commit (ende-swarm-board--commit-id args)) head)
    (pcase-dolist (`(,result . ,call) (ende-swarm-board--results job "run_host_command" (plist-get task :since)))
      (let* ((args (json-parse-string (plist-get call :arguments))) (command (gethash "command" args)))
        (when (and (equal (gethash "cwd" args ".") ".") (equal (gethash "program" command) "git")
                   (equal (gethash "args" command) ["rev-parse" "HEAD"]))
          (setq head (and (eql (gethash "exit_code" result) 0) (string-trim (gethash "stdout" result "")))))))
    (unless (equal head commit)
      (error "Confirm commit with inline git rev-parse HEAD on Main at project root after acceptance"))
    (puthash :head head (ende-job-swarm job))
    (ende-swarm-board--replace job board task (list :state "committed" :commit commit))))

(defconst ende-swarm-board--durable-fields
  '(:id :title :parent_id :criteria :deps :write_paths :attempt :state :verification :reason :replacement :commit)
  "Portable task metadata.  Job, transcript and sandbox identities are run-local.")

(defun ende-swarm-board--portable (task)
  "Copy TASK without run-local state."
  (cl-loop for key in ende-swarm-board--durable-fields
           for value = (plist-get task key) when value append (list key value)))

(defun ende-swarm-board--retire (job board task action args)
  "Retire TASK and its branch on JOB's BOARD per ACTION and ARGS."
  (when (ende-swarm-board--done-p board task) (error "Cannot retire a resolved task"))
  (let* ((id (plist-get task :id)) (reason (ende-tools--activity-text args "reason" 320 t))
         (replacement (and (equal action "supersede") (ende-tools--required-string args "replacement")))
         (tasks (copy-sequence (plist-get board :tasks))) (positions (ende-swarm-board--index tasks t))
         (children (ende-swarm-board--children tasks)) (check (ende-swarm-board--edit-check job board)) owners)
    (dolist (item (cons task (ende-swarm-board--descendants children id)))
      (unless (member (plist-get item :state) ende-swarm-board--removed)
        (funcall check item)
        (when (equal (plist-get item :state) "running") (push (plist-get item :owner) owners))
        (aset tasks (gethash (plist-get item :id) positions)
              (ende-plist-merge (ende-swarm-board--portable item)
                                (if (and (eq item task) replacement)
                                    (list :state "superseded" :reason reason :replacement replacement)
                                  (list :state "cancelled" :reason reason))))))
    (when replacement
      (let ((target (ende-swarm-board--task board replacement)))
        (funcall check target)
        (when (member (plist-get target :state) ende-swarm-board--removed)
          (error "Select a non-retired replacement")))
      (cl-loop for item across tasks for pos from 0 for deps = (plist-get item :deps)
               when (seq-contains-p deps id) do
               (funcall check item)
               (let ((revised (cl-substitute replacement id (append deps nil) :test #'equal)))
                 (aset tasks pos (plist-put (copy-sequence item) :deps (vconcat (delete-dups revised)))))))
    ;; Cancellation can synchronously re-enter settlement.
    (ende-swarm-board--publish job (plist-put (copy-sequence board) :tasks (ende-swarm-board--validate tasks)))
    (when owners (ende-queue-cancel-ids owners))))

(defun ende-swarm-board--block (job board task args)
  "Record a blocker from ARGS on TASK or explicitly stop JOB's BOARD."
  (let ((reason (ende-tools--activity-text args "reason" 320 t)))
    (if task
        (progn
          (funcall (ende-swarm-board--edit-check job board) task)
          (when (or (ende-swarm-board--done-p board task) (equal (plist-get task :state) "running"))
            (error "Cannot block running or resolved work"))
          (ende-swarm-board--replace job board task (list :state "blocked" :reason reason)))
      (let ((index (ende-swarm-board--index (plist-get board :tasks))))
        (when (cl-some (lambda (item)
                         (not (or (ende-swarm-board--done-p board item) (equal (plist-get item :state) "blocked")
                                  (ende-swarm-board--waiting board item index)))) (plist-get board :tasks))
          (error "Resolve or explicitly block actionable tasks first")))
      (ende-swarm-board--publish job (ende-plist-merge board (list :state "blocked" :reason reason))))))

(defun ende-swarm-board--complete (job board args)
  "Close JOB's BOARD with evidence for each acceptance criterion from ARGS."
  (let ((evidence (ende-swarm-board--strings args "evidence" 8 160 t)) (tasks (plist-get board :tasks)))
    (unless (and (cl-every (lambda (task) (ende-swarm-board--done-p board task)) tasks)
                 (cl-some (lambda (task) (member (plist-get task :state) '("accepted" "committed"))) tasks))
      (error "Resolve all obligations and accept work before completion"))
    (unless (= (length evidence) (length (plist-get board :criteria)))
      (error "Supply evidence for each criterion in order"))
    (ende-swarm-board--publish job (ende-plist-merge board (list :state "completed" :evidence evidence)))))

(defun ende-swarm-board--summary (job)
  "Return the family-wide summary only if JOB may see the whole board."
  (when (memq 'all (ende-swarm-board--scopes job 'read)) (gethash :summary (ende-job-swarm job))))

(defun ende-swarm-board-pending (job)
  "Return compact guidance only when JOB is Main with an unfinished board."
  (when (and (ende-swarm-board--root job) (equal (plist-get (ende-swarm-board--board job) :state) "active"))
    (concat (or (ende-swarm-board--summary job) "Swarm work remains")
            (when (ende-swarm-board--scopes job 'read) ". Use swarm_board list")
            ". Continue actionable work; complete with evidence or explicitly block with reason.")))

(defun ende-swarm-board-stalled-p (job)
  "Count one premature final by JOB; report three without board progress."
  (when (ende-swarm-board-pending job)
    (>= (cl-incf (gethash :board-stalls (ende-job-swarm job) 0)) 3)))

(defun ende-swarm-board-export (job)
  "Return JOB's family board as checkpoint JSON, or nil before initialization."
  (when-let* ((swarm (ende-job-swarm job)) (board (gethash :board swarm)))
    (let ((tasks (vconcat (mapcar #'ende-swarm-board--portable (plist-get board :tasks)))))
      (ende-tools--browse-json (ende-plist-merge board (list :version 1 :tasks tasks))))))

(defun ende-swarm-board-checkpoint (job status)
  "Save JOB's portable board and last confirmed Git HEAD with STATUS."
  (when-let* ((swarm (ende-swarm-board--root job)) ((gethash :store-file swarm)))
    (condition-case err
        (ende-swarm-store-checkpoint job (ende-swarm-board-export job) (gethash :head swarm) status)
      (error (display-warning 'ende (format "Swarm checkpoint failed: %s" (error-message-string err)))))))

(defun ende-swarm-board--checkpoint-task (item)
  "Read ITEM's portable task fields before reconciling its branch."
  (let ((spec (ende-swarm-board--spec item))
        (attempt (ende-tools--bounded-integer item "attempt" nil ende-swarm-board--max-attempts 0))
        (state (ende-tools--required-string item "state")))
    (append spec (list :attempt attempt :state state)
            (cond
             ((member state ende-swarm-board--removed)
              (append (list :reason (ende-tools--activity-text item "reason" 320 t))
                      (when (equal state "superseded")
                        (list :replacement (ende-swarm-board--id (ende-tools--argument item "replacement"))))))
             ((member state '("running" "delivered" "failed" "verified" "accepted" "committed"))
              (when (zerop attempt) (error "Task state requires an assignment")))
             ((not (member state '("pending" "blocked"))) (error "Invalid task state in swarm checkpoint"))))))

(defun ende-swarm-board--committed (board)
  "Return the set of rows covered by complete top-level commits on BOARD."
  (let ((children (ende-swarm-board--children (plist-get board :tasks))) (covered (make-hash-table :test #'eq)))
    (dolist (root (gethash nil children))
      (when (equal (plist-get root :state) "committed")
        (let ((rows (ende-swarm-board--descendants children (plist-get root :id))))
          (when (cl-every (lambda (task) (ende-swarm-board--done-p board task)) rows)
            (dolist (task (cons root rows)) (puthash task t covered))))))
    covered))

(defun ende-swarm-board--restore-task (task item proven)
  "Restore TASK from ITEM, preserving only work PROVEN by a top-level commit."
  (let ((attempt (plist-get task :attempt)))
    (cond
     ((member (plist-get task :state) ende-swarm-board--removed) task)
     (proven
      (ende-plist-merge task (append (list :verification (ende-tools--activity-text item "verification" 320 t))
                                     (if (plist-get task :parent_id) '(:state "accepted")
                                       (list :commit (ende-swarm-board--commit-id item))))))
     ((>= attempt ende-swarm-board--max-attempts)
      (ende-plist-merge
       task '(:state "blocked" :reason "Interrupted with no attempts left; supersede or report the blocker")))
     ((zerop attempt) (plist-put task :state "pending"))
     (t (ende-plist-merge task '(:state "pending" :reason "Reassign and verify against the current project"))))))

(defun ende-swarm-board-restore (job json same-head-p)
  "Reopen JSON on fresh swarm Main JOB for a new assessment of the goal.
SAME-HEAD-P means the host confirmed the checkpoint's Git HEAD.  No live
assignment or previous candidate can satisfy a new run's obligations."
  (let ((swarm (ende-swarm-board--root job)))
    (unless (and swarm (not (gethash :board swarm)) (not (gethash :candidate swarm)) (not (ende-job-children job)))
      (error "Restore requires a fresh swarm Main"))
    (let* ((saved (json-parse-string json)) (items (gethash "tasks" saved)))
      (unless (and (eql (gethash "version" saved) 1) (vectorp items) (length> items 0))
        (error "Invalid swarm checkpoint"))
      (let* ((tasks (vconcat (mapcar #'ende-swarm-board--checkpoint-task items)))
             (board (plist-put (ende-swarm-board--goal saved) :tasks (ende-swarm-board--validate tasks)))
             (covered (and same-head-p (ende-swarm-board--committed board))))
        (cl-loop for task across tasks for item across items for pos from 0 do
                 (aset tasks pos (ende-swarm-board--restore-task task item (and covered (gethash task covered)))))
        (ende-swarm-board--publish job board)))))

(defun ende-swarm-board--row (board task index visible children)
  "Render TASK on BOARD with full INDEX but only VISIBLE links and CHILDREN."
  (let ((row (copy-sequence task)) (sets (plist-get task :changesets)))
    (dolist (key '(:since :slot :published :child-writes)) (cl-remf row key))
    (when (length> sets 50)
      (setf (plist-get row :total_changesets) (length sets) (plist-get row :changesets) (seq-take sets 50)))
    (dolist (key '(:parent_id :replacement))
      (unless (gethash (plist-get row key) visible) (cl-remf row key)))
    (setf (plist-get row :deps) (vconcat (seq-filter (lambda (id) (gethash id visible)) (plist-get task :deps))))
    (when-let* ((dep (ende-swarm-board--waiting board task index)))
      (if (gethash dep visible) (setf (plist-get row :waiting_for) dep) (setf (plist-get row :waiting) t)))
    (when-let* ((subtasks (gethash (plist-get task :id) children)))
      (setf (plist-get row :progress) (ende-swarm-board--progress board subtasks)))
    row))

(defun ende-swarm-board--page (job board args readable)
  "Page JOB's BOARD per ARGS, selecting only rows allowed by READABLE."
  (let* ((id (ende-tools--argument args "task_id")) (parent (ende-tools--argument args "parent_id"))
         (all (or (plist-get board :tasks) [])) (rows (vconcat (seq-filter readable all)))
         (visible (ende-swarm-board--index rows)) (children (ende-swarm-board--children rows))
         (selected (cond ((and id parent) (error "Use task_id or parent_id, not both"))
                         (id (list (ende-swarm-board--task board id visible)))
                         (parent (ende-swarm-board--task board parent visible) (gethash parent children))
                         ((ende-swarm-board--root job) (gethash nil children))
                         (t rows)))
         (total (length selected)) (start (ende-tools--bounded-integer args "start_index" 0 total 0))
         (index (if (= (length rows) (length all)) visible (ende-swarm-board--index all)))
         (tasks (mapcar (lambda (task) (ende-swarm-board--row board task index visible children))
                        (seq-subseq selected start (min total (+ start 8)))))
         (header (and (funcall readable nil) (copy-sequence board))))
    (cl-remf header :tasks)
    (cl-labels ((build (n)
                  (append header (list :total total :tasks (vconcat (seq-take tasks n)))
                          (when (< (+ start n) total) (list :next_index (+ start n))))))
      (or (ende-tools--fit-window (min 1 (length tasks)) (length tasks) #'build
                                  (lambda (result) (<= (ende-tools--browse-response-bytes 'swarm_board result) 32768)))
          (error "Task too large to list")))))

(defconst ende-swarm-board--actions
  '(("list" "task_id" "parent_id" "start_index") ("init" "goal" "criteria" "require_commits" "tasks") ("update" "tasks")
    ("verify" "task_id" "pass" "verification" "changesets" "snapshot") ("accept" "task_id") ("commit" "task_id" "commit")
    ("cancel" "task_id" "reason") ("supersede" "task_id" "reason" "replacement") ("block" "task_id" "reason")
    ("complete" "evidence")))

(defun ende-swarm-board--tool (args _root)
  "Execute the live caller's swarm board request in ARGS."
  (let* ((job (ende-queue-live-job-by-id ende-tools--execution-owner)) (swarm (ende-job-swarm job))
         (action (ende-tools--required-string args "action")) (op (assoc action ende-swarm-board--actions))
         (id (ende-tools--argument args "task_id")))
    (unless (ende-swarm-board--enabled-p job)
      (error "swarm_board requires an enabled, live swarm caller in its work phase"))
    (unless op (error "Unknown swarm_board action"))
    (ende-tools--assert-properties args (cons "action" (cdr op)) "swarm_board")
    (unless (cond ((equal action "list") (ende-swarm-board--scopes job 'read))
                  ((or (member action '("init" "complete")) (and (equal action "block") (not id)))
                   (and (ende-swarm-board--root job) (memq 'all (ende-swarm-board--scopes job 'goals))))
                  ((equal action "commit") (ende-swarm-board--root job))
                  (t t))
      (error "Not permitted to %s on this swarm board" action))
    (if (equal action "list")
        (let* ((board (gethash :board swarm)) (readable (ende-swarm-board--scope-filter job board 'read)))
          (if (and (not board) (funcall readable nil)) '(:state "uninitialized")
            (ende-swarm-board--page job board args readable)))
      (if (equal action "init")
          (progn
            (when (gethash :board swarm) (error "Swarm goal already initialized"))
            (ende-swarm-board--update job (ende-swarm-board--goal args) (ende-tools--argument args "tasks")))
        (let* ((board (ende-swarm-board--active job))
               (task (when (or id (and (member "task_id" op) (not (equal action "block"))))
                       (ende-swarm-board--task board id))))
          (pcase action
            ("update" (ende-swarm-board--update job board (ende-tools--argument args "tasks")))
            ("verify" (ende-swarm-board--verify job board task args))
            ("accept" (ende-swarm-board--accept job board task))
            ("commit" (ende-swarm-board--commit job board task args))
            ((or "cancel" "supersede") (ende-swarm-board--retire job board task action args))
            ("block" (ende-swarm-board--block job board task args))
            ("complete" (ende-swarm-board--complete job board args)))))
      (list :summary (or (ende-swarm-board--summary job) "Swarm board updated")))))

(let* ((id '((:type . "string") (:pattern . "^[A-Za-z0-9_-]{1,32}$")))
       (text '((:type . "string") (:minLength . 1) (:maxLength . 320)))
       (criteria '((:type . "array") (:minItems . 1) (:maxItems . 8)
                   (:items . ((:type . "string") (:minLength . 1) (:maxLength . 160)))))
       (task `((:type . "object") (:required . ["id" "title"]) (:additionalProperties . :json-false)
               (:properties . ((:id . ,id) (:title . ((:type . "string") (:minLength . 1) (:maxLength . 120)))
                               (:parent_id . ,id) (:criteria . ,criteria)
                               (:deps . ((:type . "array") (:maxItems . 32) (:items . ,id)))
                               (:write_paths . ((:type . "array") (:maxItems . 16)
                                                (:items . ((:type . "string") (:minLength . 1) (:maxLength . 256)))
                                                (:description . "Literal project-relative file names, not grants."))))))))
  (ende-tool-register
   'swarm_board
   (concat "list visible tasks (Main defaults to top level), one task_id or direct children of parent_id. "
           "Resume at start_index=next_index. Progress counts visible children; waiting signals a hidden blocker. "
           "Main only: init once with goal, criteria, tasks (Git commits for write tasks if require_commits). "
           "update adds tasks or replaces pending/failed/blocked specs, keeping attempts. "
           "parent_id defaults to your assignment (top level for Main); criteria defines a subgoal. deps name siblings. "
           "Spawn direct children by task_id after dependencies resolve; two retries. "
           "Within your scopes, verify others' deliveries with pass and verification after resolving children. "
           "Use your current verified snapshot for published work. Optional changesets must keep all accepted child IDs "
           "and at least one own publication if any. Assigned testers must finish before accept. "
           "Nested acceptance is local. Only Main may accept top-level work, after accept_changes "
           "on Main's verified snapshot for changes. Only Main may commit a top-level branch with the full Git ID "
           "confirmed by inline git rev-parse HEAD after acceptance. "
           "cancel, supersede with a sibling, or block by task_id and reason. "
           "Main only: block without task_id when stranded; complete needs evidence per criterion in order.")
   `((:type . "object")
     (:properties . ((:action . ((:type . "string") (:enum . ,(vconcat (mapcar #'car ende-swarm-board--actions)))))
                     (:goal . ((:type . "string") (:minLength . 1) (:maxLength . 512)))
                     (:criteria . ,criteria) (:require_commits . ((:type . "boolean")))
                     (:tasks . ((:type . "array") (:minItems . 1) (:maxItems . 32) (:items . ,task)))
                     (:task_id . ,id) (:parent_id . ,id) (:start_index . ((:type . "integer") (:minimum . 0)))
                     (:pass . ((:type . "boolean"))) (:verification . ,text) (:snapshot . ,text)
                     (:changesets . ((:type . "array") (:minItems . 1) (:maxItems . 50)
                                     (:items . ((:type . "string") (:minLength . 1) (:maxLength . 80)))))
                     (:commit . ((:type . "string") (:pattern . "^[a-f0-9]{40}([a-f0-9]{24})?$")))
                     (:reason . ,text) (:replacement . ,id) (:evidence . ,criteria)))
     (:required . ["action"]) (:additionalProperties . :json-false))
   #'ende-swarm-board--tool '(:resource-kind none :requires-root nil)))

(provide 'ende-swarm-board)
;;; ende-swarm-board.el ends here
