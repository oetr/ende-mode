;;; ende-swarm-store.el --- Swarm checkpoints and worker history -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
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

;; Project-scoped run metadata and readable worker transcripts.  These
;; records are for reconstruction, not replay of provider requests.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'ende-project)
(require 'ende-queue)
(require 'ende-tool-store)
(require 'seq)
(require 'subr-x)

(defun ende-swarm-store--filename (project)
  "Return the current document's swarm database for canonical PROJECT."
  (or ende-tool-store--local-file
      (unless (local-variable-p 'ende-tool-store--local-file)
        (ende-tool-store-document-file))
      (if (or (local-variable-p 'ende-tool-store-file)
              (not (equal ende-tool-store-file ende-tool-store--default-file)))
          (ende-tool-store--filename)
        (when (file-symlink-p (expand-file-name ".ende" project))
          (user-error "Refusing symbolic link for swarm directory under %s" project))
        (expand-file-name ".ende/tool-payloads.sqlite3" project))))

(defun ende-swarm-store--initialize (db)
  "Add swarm tables to the tool store DB without changing chat replay."
  (sqlite-execute db (concat "CREATE TABLE IF NOT EXISTS swarm_runs ("
                             "project TEXT NOT NULL, run TEXT NOT NULL, question TEXT, source TEXT, line INTEGER, "
                             "title TEXT, started REAL NOT NULL, updated REAL NOT NULL, status TEXT NOT NULL, "
                             "board TEXT, head TEXT, PRIMARY KEY(project, run))"))
  (sqlite-execute db "CREATE INDEX IF NOT EXISTS swarm_recent ON swarm_runs(project, updated, run)")
  (sqlite-execute db (concat "CREATE TABLE IF NOT EXISTS swarm_history ("
                             "project TEXT NOT NULL, run TEXT NOT NULL, agent INTEGER NOT NULL, entry INTEGER NOT NULL, "
                             "kind TEXT NOT NULL, status TEXT, tool TEXT, call_id TEXT, body TEXT NOT NULL, chars INTEGER NOT NULL, "
                             "parent INTEGER, role TEXT, title TEXT, PRIMARY KEY(project, run, agent, entry))"))
  (sqlite-execute db "CREATE INDEX IF NOT EXISTS swarm_workers ON swarm_history(project, run, agent) WHERE entry = 0"))

(defun ende-swarm-store-checkpoint (job board-json head status)
  "Commit JOB's latest BOARD-JSON, Git HEAD and STATUS to its frozen store."
  (when-let* ((state (ende-job-swarm job)) (file (gethash :store-file state)))
    (let* ((family (ende-job-family job)) (root (ende-job-family-root family))
           (values (vector (gethash :project state) (gethash :run-id state)
                           (or (ende-job-family-question-id family) (plist-get (ende-job-instruction root) :question-id))
                           (ende-job-family-source-file family) (ende-job-family-source-line family)
                           (ende-job-title root) (or (ende-job-started-at root) (ende-job-enqueued-at root))
                           (float-time) status board-json head)))
      (ende-tool-store--call-with-database
       t (lambda (db)
           (sqlite-execute db (concat "INSERT INTO swarm_runs VALUES (?,?,?,?,?,?,?,?,?,?,?) "
                                      "ON CONFLICT(project, run) DO UPDATE SET title=excluded.title, "
                                      "updated=excluded.updated, status=excluded.status, board=excluded.board, head=excluded.head")
                           values)) file))))

(defun ende-swarm-store-project (policy)
  "Return the canonical project of the current chat under POLICY."
  (ende-project-normalize-root (or (plist-get policy :root) default-directory)))

(defun ende-swarm-store-start (job)
  "Pin the root JOB's project, request identity and store before dispatch."
  (when-let* ((state (ende-job-swarm job)) (family (ende-job-family job))
              ((eq job (ende-job-family-root family))) ((not (gethash :store-file state))))
    (with-current-buffer (ende-job-family-origin family)
      (let* ((project (ende-swarm-store-project (ende-job-access-policy job)))
             (file (ende-swarm-store--filename project))
             (recovery (plist-get (ende-job-instruction job) :swarm-recovery))
             (run (or (ende-job-family-request-id family) (plist-get (ende-job-instruction job) :request-id))))
        (unless (and (stringp run) (not (string-empty-p run))) (error "Missing swarm request ID"))
        (when (and recovery (not (and (equal project (plist-get recovery :project))
                                      (equal file (plist-get recovery :store-file))
                                      (not (equal run (plist-get recovery :run-id))))))
          (user-error "Swarm recovery target changed; select the checkpoint again"))
        (ende-tool-store--call-with-database t #'ende-swarm-store--initialize file)
        (puthash :project project state)
        (puthash :run-id run state)
        (puthash :store-file file state)
        (puthash :stored-agents (make-hash-table :test #'eql) state)
        (ende-swarm-store-checkpoint job nil nil "running")))))

(defun ende-swarm-store--insert (db key id kind body &optional status call agent)
  "Write one readable event to DB under KEY, ID and KIND.
BODY and STATUS describe the event, CALL supplies tool attribution, and
AGENT supplies metadata only on the initial task."
  ;; SQLite's substr stops at NUL.  Let SQLite count characters too:
  ;; startup arguments can arrive as UTF-8 byte strings.
  (let ((text (ende-escape-nuls (or body ""))))
    (sqlite-execute
     db "INSERT OR REPLACE INTO swarm_history VALUES (?,?,?,?,?,?,?,?,?,length(?9),?,?,?)"
     (append key (list id kind (and status (symbol-name status)) (plist-get call :name)
                       (or (plist-get call :execution-id) (plist-get call :id)) text
                       (when-let* ((parent (and agent (ende-job-parent agent)))) (ende-job-id parent))
                       (when-let* ((role (and agent (plist-get (ende-job-instruction agent) :role)))) (symbol-name role))
                       (and agent (ende-job-title agent)))))))

(defun ende-swarm-store--write-entry (db key entry)
  "Write a finalized worker ENTRY to DB under KEY, omitting opaque data."
  (let ((kind (ende-transcript-entry-kind entry))
        (call (plist-get (ende-transcript-entry-data entry) :call)))
    (ende-swarm-store--insert
     db key (ende-transcript-entry-id entry)
     (cond ((eq kind 'text) "assistant")
           ((and (eq kind 'tool-result) (equal (plist-get call :name) "user_guidance")) "user")
           (t (symbol-name kind)))
     (if (eq kind 'tool-call) (ende-transcript-entry-arguments entry) (ende-transcript-entry-content entry))
     (ende-transcript-entry-status entry) call)))

(defun ende-swarm-store-record (job entry change)
  "Record JOB's completed worker ENTRY on a transcript CHANGE.
Use the acceptance boundary, not the stream of mutable response facets."
  (when-let* ((state (ende-job-swarm job)) (file (gethash :store-file state))
              ((eq (ende-job-type job) 'agent)) ((not (eq change 'append)))
              (status (ende-transcript-entry-status entry)) ((not (memq status '(streaming interrupted))))
              (kind (ende-transcript-entry-kind entry))
              ((or (memq kind '(capabilities response tool-result context-fence status user))
                   (and (memq kind '(tool-call text)) (not (ende-transcript-entry-response-id entry))))))
    (let* ((agents (gethash :stored-agents state)) (id (ende-job-id job))
           (key (list (gethash :project state) (gethash :run-id state) id)))
      (ende-tool-store--call-with-database
       t (lambda (db)
           (with-sqlite-transaction db
             (unless (gethash id agents)
               (ende-swarm-store--insert db key 0 "user" (plist-get (ende-job-instruction job) :task) nil nil job))
             (pcase kind
               ('capabilities nil)
               ('response
                (dolist (item (plist-get (ende-transcript-entry-data entry) :items))
                  (when (memq (ende-transcript-entry-kind item) '(text tool-call))
                    (ende-swarm-store--write-entry db key item))))
               (_ (ende-swarm-store--write-entry db key entry))))) file)
      (puthash id t agents))))

(defvar ende-swarm-store--writers (make-hash-table :test #'eq)
  "Live worker transcripts mapped to the job that owns their frozen store.")

(defun ende-swarm-store--change (transcript entry change)
  "Persist accepted changes to ENTRY under TRANSCRIPT's owner on CHANGE."
  (when-let* (((not (eq change 'append))) (job (gethash transcript ende-swarm-store--writers)))
    (ende-swarm-store-record job entry change)))

(defun ende-swarm-store--job-event (job event)
  "Track a worker JOB from publication through its terminal EVENT."
  (pcase (plist-get event :type)
    (:queued
     (when-let* (((ende-job-parent job)) (state (ende-job-swarm job)) (file (gethash :store-file state))
                 (id (ende-job-id job)) (task (plist-get (ende-job-instruction job) :task)))
       ;; An earlier :queued observer can already have emitted :settled.
       (when (ende-job-live-p job)
         (puthash (ende-job-ensure-transcript job) job ende-swarm-store--writers))
       ;; An assignment can be interrupted before its first provider request.
       (ende-tool-store--call-with-database
        t (lambda (db)
            (ende-swarm-store--insert db (list (gethash :project state) (gethash :run-id state) id)
                                      0 "user" task nil nil job)) file)
       (puthash id t (gethash :stored-agents state))))
    (:settled (remhash (ende-job-transcript job) ende-swarm-store--writers))))

(add-hook 'ende-transcript-change-functions #'ende-swarm-store--change)
(add-hook 'ende-job-event-functions #'ende-swarm-store--job-event)

(defconst ende-swarm-store--page-size 32)

(defun ende-swarm-store-runs (root &optional before)
  "Return a page of swarm runs for ROOT in the current document's store.
Newest checkpoints come first.  Pass the last run as BEFORE to continue."
  (let* ((project (ende-project-normalize-root root)) (file (ende-swarm-store--filename project)))
    (ende-tool-store--call-with-database
     nil (lambda (db)
           (when (sqlite-select db "SELECT 1 FROM sqlite_master WHERE type='table' AND name='swarm_runs'")
             (cl-loop for (id question source line title started updated status board head) in
                      (sqlite-select
                       db (concat "SELECT run, question, source, line, title, started, updated, status, board, head "
                                  "FROM swarm_runs WHERE project=? " (when before "AND (updated,run)<(?,?) ")
                                  "ORDER BY updated DESC, run DESC LIMIT ?")
                       (append (list project) (when before (list (plist-get before :updated) (plist-get before :run-id)))
                               (list ende-swarm-store--page-size)))
                      collect (list :project project :store-file file :run-id id :question-id question
                                    :source-file source :source-line line :title title :started started :updated updated
                                    :status status :board board :head head)))) file)))

(defun ende-swarm-store--select (run sql &rest parameters)
  "Query the frozen RUN's project and ID using SQL and PARAMETERS."
  (ende-tool-store--call-with-database
   nil (lambda (db)
         (sqlite-select db sql (append (list (plist-get run :project) (plist-get run :run-id)) parameters)))
   (plist-get run :store-file)))

(defun ende-swarm-store-agents (run &optional after)
  "Return a page of agents for RUN, after numeric agent ID AFTER if given.
RUN is a record from `ende-swarm-store-runs'."
  (cl-loop for (agent parent role title) in
           (ende-swarm-store--select
            run (concat "SELECT agent, parent, role, title FROM swarm_history WHERE project=? AND run=? "
                        "AND entry=0 AND agent>? ORDER BY agent LIMIT ?")
            (or after 0) ende-swarm-store--page-size)
           collect (list :agent agent :parent parent :role role :title title)))

(defun ende-swarm-store-history (run agent &optional entry offset count)
  "Read AGENT's history from RUN starting at ENTRY and character OFFSET.
RUN is a record from `ende-swarm-store-runs'.  Read at most COUNT text
characters (default 4096, maximum 8192) and 16 entries.  Return a plist
with an :entries vector and, if more, :next-entry and :next-offset."
  (let* ((entry (or entry 0)) (offset (or offset 0)) (left (or count 4096)) entries next)
    (unless (and (natnump agent) (natnump entry) (natnump offset) (integerp left) (<= 1 left 8192))
      (user-error "Invalid swarm history range"))
    (let ((rows (ende-swarm-store--select
                 run (concat "SELECT entry, kind, status, tool, call_id, chars, "
                             "substr(body,CASE entry WHEN ?3 THEN ?4 ELSE 1 END,?5) "
                             "FROM swarm_history WHERE project=?1 AND run=?2 AND agent=?6 AND entry>=?3 ORDER BY entry LIMIT 17")
                 entry (1+ offset) left agent)))
      (while (and rows (> left 0) (< (length entries) 16))
        (pcase-let* ((`(,id ,kind ,status ,tool ,call ,chars ,body) (pop rows))
                     (start (if (= id entry) offset 0)) (size (min left (length body))))
          (when (> start chars) (user-error "Offset beyond swarm history entry"))
          (unless (= size (min left (- chars start))) (error "Damaged swarm history entry %s" id))
          (push (list :entry id :kind kind :status status :tool tool :call-id call
                      :chars chars :offset start :text (substring body 0 size)) entries)
          (cl-decf left size)
          (when (< (+ start size) chars)
            (setq next (list :next-entry id :next-offset (+ start size))))))
      (append (list :entries (vconcat (nreverse entries)))
              (or next (when rows (list :next-entry (caar rows) :next-offset 0)))))))

(defun ende-swarm-store--choose (prompt page label)
  "Read a record with PROMPT, asking PAGE for more and LABEL for captions."
  (let ((rows (funcall page nil)) chosen)
    (while (not chosen)
      (unless rows (user-error "No matching swarm history"))
      (let* ((choices (mapcar (lambda (row) (cons (funcall label row) row)) rows))
             (more (when (length= rows ende-swarm-store--page-size) (funcall page (car (last rows)))))
             (answer (completing-read prompt (append choices (when more '("More…"))) nil t)))
        (setq chosen (cdr (assoc answer choices)) rows more)))
    chosen))

(defun ende-swarm-store--show-page (run agent &optional entry offset)
  "Append AGENT's history from RUN at point, from ENTRY and OFFSET."
  (let* ((page (ende-swarm-store-history run agent entry offset 8192))
         (inhibit-read-only t))
    (save-excursion
      (delete-region (point) (point-max))
      (seq-doseq (row (plist-get page :entries))
        (when (zerop (plist-get row :offset))
          (let ((header (list (plist-get row :kind) (plist-get row :tool)
                              (plist-get row :call-id) (plist-get row :status))))
            (insert "\n" (propertize (string-join (delq nil header) " · ") 'face 'bold) "\n")))
        (insert (plist-get row :text)))
      (when-let* ((next (plist-get page :next-entry)) (start (plist-get page :next-offset)))
        (insert "\n")
        (insert-text-button "Read more…" 'follow-link t
                            'action (lambda (button)
                                      (goto-char (1- (button-start button)))
                                      (ende-swarm-store--show-page run agent next start)))))))

(defun ende-swarm-store-read-run (root prompt)
  "Choose one run for project ROOT with PROMPT in the current document."
  (ende-swarm-store--choose
   prompt (lambda (before) (ende-swarm-store-runs root before))
   (lambda (row)
     (format "%s  %s  %s  %s  %s" (format-time-string "%F %T" (plist-get row :updated))
             (plist-get row :status) (or (plist-get row :title) "")
             (or (plist-get row :source-file) "") (plist-get row :run-id)))))

;;;###autoload
(defun ende-swarm-history (root)
  "Browse a worker's saved history for project ROOT, including past sessions.
Run in the originating document when it configures its own tool store."
  (interactive "DSwarm project root: ")
  (let* ((run (ende-swarm-store-read-run root "Swarm run: "))
         (worker (ende-swarm-store--choose
                  "Worker: " (lambda (after) (ende-swarm-store-agents run (plist-get after :agent)))
                  (lambda (row) (format "#%d  %s  %s" (plist-get row :agent) (or (plist-get row :role) "")
                                        (or (plist-get row :title) "")))))
         (agent (plist-get worker :agent))
         (buffer (generate-new-buffer (format "*ende swarm #%d*" agent))))
    (with-current-buffer buffer
      (insert (format "Swarm %s · #%d %s\n" (plist-get run :run-id) agent (or (plist-get worker :title) "")))
      (ende-swarm-store--show-page run agent)
      (goto-char (point-min))
      (special-mode))
    (pop-to-buffer buffer)))

(provide 'ende-swarm-store)
;;; ende-swarm-store.el ends here
