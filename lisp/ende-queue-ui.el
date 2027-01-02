;;; ende-queue-ui.el --- Global task tree dashboard -*- lexical-binding: t; -*-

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

;; Global task tree dashboard for Ende.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'ende-queue)
(require 'ende-queue-source)
(require 'ende-swarm-board)
(require 'ende-compact)
(require 'ende-recorder)
(require 'ende-render)
(require 'ende-ui)
(require 'ende-speech)
(require 'ende-work-buffer)
(require 'ende-debug-ui)

(defface ende-queue-ui-heading-face
  '((t :inherit font-lock-keyword-face))
  "Face for dashboard headings." :group 'ende)

(defface ende-queue-ui-mark-face
  '((t :inherit font-lock-warning-face))
  "Face for marked live jobs." :group 'ende)

(defconst ende-queue-ui-buffer-name "*ende-queue*")
(defconst ende-queue-ui-swarm-buffer-name "*ende-swarm*")
(defconst ende-queue-ui--status-width 20
  "Fixed display width for scheduler statuses and tool names.")
(defconst ende-queue-ui--swarm-headings '(swarm tasks messages)
  "Foldable headings whose commands act on the swarm root.")
(defvar ende-queue-ui--buffer nil)
(defvar ende-queue-ui--swarm-buffer nil)
(defvar-local ende-queue-ui--owned-buffer nil)
(defvar-local ende-queue-ui--owned-swarm nil)
(defvar ende-queue-ui--marked-ids (make-hash-table :test #'eql))
(defvar ende-queue-ui--folds (make-hash-table :test #'eql)
  "Explicit folding choices keyed by stable job ID: expanded or collapsed.")
(defvar ende-queue-ui--swarm-sections (make-hash-table :test #'equal)
  "Swarm folds keyed by job ID for descendants or (SECTION ROOT-ID) for details.")
(defvar-local ende-queue-ui--refresh-timer nil)
(defvar-local ende-queue-ui--clock-timer nil)
(defvar-local ende-queue-ui--rendering nil)

(defun ende-queue-ui--live-jobs ()
  "Return live scheduler jobs for actionable commands."
  (ende-all-live-jobs))

(defun ende-queue-ui--buffers ()
  "Return the live dashboards."
  (cl-remove-if-not #'buffer-live-p (list ende-queue-ui--buffer ende-queue-ui--swarm-buffer)))

(defun ende-queue-ui--queue-event (event)
  "Forget evicted IDs and coalesce a refresh for EVENT."
  (when (eq (plist-get event :type) :evicted)
    (dolist (id (plist-get event :ids))
      (remhash id ende-queue-ui--marked-ids)
      (remhash id ende-queue-ui--folds)
      (remhash id ende-queue-ui--swarm-sections)
      (dolist (section ende-queue-ui--swarm-headings)
        (remhash (list section id) ende-queue-ui--swarm-sections))))
  (ende-queue-ui--schedule-refresh))

(defun ende-queue-ui--job-event (job event)
  "Coalesce a refresh for a relevant lifecycle EVENT."
  (when (eq (plist-get event :type) :settled)
    (remhash (ende-job-id job) ende-queue-ui--marked-ids))
  (unless (eq (plist-get event :type) :delta)
    (ende-queue-ui--schedule-refresh job)))

(defun ende-queue-ui--schedule-refresh (&optional job)
  "Coalesce refreshes of dashboards tracking JOB, or all if omitted."
  (dolist (buffer (ende-queue-ui--buffers))
    (when (or (not job) (eq buffer ende-queue-ui--buffer) (ende-job-swarm job))
      (with-current-buffer buffer (ende-queue-ui--request-refresh)))))

(defun ende-queue-ui--request-refresh ()
  "Schedule one refresh of this dashboard without retaining any jobs."
  (unless (or ende-queue-ui--rendering (timerp ende-queue-ui--refresh-timer))
    (setq ende-queue-ui--refresh-timer
          (run-at-time 0.08 nil #'ende-queue-ui--refresh-callback (current-buffer)))))

(defun ende-queue-ui--refresh-callback (buffer)
  "Refresh visible dashboard BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ende-queue-ui--refresh-timer nil)
      (when (get-buffer-window buffer t) (ende-queue-ui--render)))))

(defun ende-queue-ui--clock (buffer)
  "Refresh visible BUFFER's elapsed times once per second."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (get-buffer-window buffer t)
          (ende-queue-ui--render)
        (when (timerp ende-queue-ui--clock-timer)
          (cancel-timer ende-queue-ui--clock-timer)
          (setq ende-queue-ui--clock-timer nil))))))

(defun ende-queue-ui--start-clock ()
  "Start the visible-dashboard clock once."
  (unless (timerp ende-queue-ui--clock-timer)
    (setq ende-queue-ui--clock-timer
          (run-with-timer 1 1 #'ende-queue-ui--clock (current-buffer)))))

(defun ende-queue-ui--window-buffer-changed (frame)
  "Restart refreshes when the dashboard becomes visible on FRAME."
  (dolist (buffer (ende-queue-ui--buffers))
    (when (get-buffer-window buffer frame)
      (with-current-buffer buffer
        (ende-queue-ui--start-clock)
        (ende-queue-ui--request-refresh)))))

(add-hook 'ende-job-event-functions #'ende-queue-ui--job-event)
(add-hook 'ende-queue-event-functions #'ende-queue-ui--queue-event)
(add-hook 'window-buffer-change-functions #'ende-queue-ui--window-buffer-changed)

(defun ende-queue-ui--cleanup ()
  "Cancel dashboard timers, leaving family retention untouched."
  (dolist (timer (list ende-queue-ui--refresh-timer ende-queue-ui--clock-timer))
    (when (timerp timer) (cancel-timer timer)))
  (setq ende-queue-ui--refresh-timer nil ende-queue-ui--clock-timer nil)
  (when (eq ende-queue-ui--buffer (current-buffer))
    (setq ende-queue-ui--buffer nil))
  (when (eq ende-queue-ui--swarm-buffer (current-buffer))
    (setq ende-queue-ui--swarm-buffer nil)))

(defun ende-queue-ui--line (text &optional id face section)
  "Insert TEXT with optional navigable job ID, FACE and stable SECTION key."
  (let ((start (point)))
    (insert text)
    (when id (put-text-property start (point) 'ende-queue-ui-job-id id))
    (when face (add-face-text-property start (point) face t))
    (insert "\n")
    (when section (put-text-property start (point) 'ende-queue-ui-section section))))

(defun ende-queue-ui--duration (seconds)
  "Format nonnegative elapsed SECONDS compactly, including seconds."
  (let* ((seconds (max 0 (floor seconds)))
         (minutes (/ seconds 60)) (hours (/ minutes 60)))
    (cond ((> hours 0) (format "%dh%02dm%02ds" hours (% minutes 60) (% seconds 60)))
          ((> minutes 0) (format "%dm%02ds" minutes (% seconds 60)))
          (t (format "%ds" seconds)))))

(defun ende-queue-ui--recorder (now)
  "Insert recorder health as of NOW above the job rows when enabled."
  (let* ((health (ende-recorder-health))
         (state (plist-get health :state))
         (cause (plist-get health :cause))
         (pending (plist-get health :pending))
         (last (if-let* ((time (plist-get health :last-commit)))
                   (concat (ende-queue-ui--duration (- now time)) " ago")
                 "never")))
    (unless (eq state 'off)
      (if (eq state 'healthy)
          (progn
            (ende-queue-ui--line
             (format "Recorder: HEALTHY  %d pending  last commit %s" pending last) nil 'ende-render-success-face)
            (when-let* ((summary (plist-get health :last-recovery)))
              (ende-queue-ui--line
               (format "  Last recovery at %s: %d committed in %s"
                       (format-time-string "%H:%M:%S" (plist-get summary :time))
                       (plist-get summary :committed)
                       (ende-queue-ui--duration (plist-get summary :duration))))))
        (pcase state
          ('lagging (ende-queue-ui--line "Recorder: LAGGING" nil 'ende-render-warning-face))
          ('recovering (ende-queue-ui--line "Recorder: RECOVERING" nil 'ende-queue-ui-heading-face))
          ('blocked (ende-queue-ui--line "Recorder: BLOCKED — BUFFERING IN MEMORY  Keep Emacs running"
                                        nil 'ende-render-error-face)))
        (ende-queue-ui--line
         (concat "  " (ende-recorder-cause-label cause)
                 (when-let* ((since (plist-get health :locked-since)))
                   (concat (unless (eq cause 'sqlite-locked) "  SQLite locked")
                           " for " (ende-queue-ui--duration (- now since))))
                 (when-let* ((retry (plist-get health :retry-at)))
                   (format "  next retry in %.1fs" (max 0 (- retry now))))
                 (unless (eq cause 'commit-uncertain) "  r: retry now")))
        (ende-queue-ui--line
         (concat (format "  %d pending (%+.1f/s)" pending (plist-get health :growth))
                 (unless (eq state 'lagging) (format "  %d committed" (plist-get health :recovered)))))
        (ende-queue-ui--line
         (format "  oldest %s  last commit %s" (ende-queue-ui--duration (plist-get health :oldest-age)) last)))
      (when (> (or (plist-get health :logical-bytes) 0) 0)
        (ende-queue-ui--line
         (format "  Session payloads: %s logical, %s new chunk data"
                 (file-size-human-readable (plist-get health :logical-bytes))
                 (file-size-human-readable (plist-get health :stored-bytes)))))
      (insert "\n"))))

(defun ende-queue-ui--policy (job)
  "Return JOB's effective family policy label."
  (if (plist-get (ende--family-scheduling-policy
                 (ende-job-family-root (ende-job-family job))) :parallel)
      "parallel" "sequential"))

(defun ende-queue-ui--recovery-p (job)
  "Whether JOB completed with a checkpoint instead of an inserted reply."
  (and (eq (ende-job-type job) 'chat) (eq (ende-job-state job) 'completed)
       (plist-get (ende-job-instruction job) :recovery-current)
       (not (plist-get (ende-job-instruction job) :transcript-materialized))))

(defun ende-queue-ui--job-status (job)
  "Return scheduler or execution status, never an activity title."
  (pcase (ende-job-state job)
    ('queued "Queued") ('suspended "Waiting")
    ('completed (if (ende-queue-ui--recovery-p job) "Ready for recovery" "Done (ok)"))
    ('failed "Done (error)")
    ('cancelled "Cancelled") ('skipped "Skipped")
    (_ (or (ende-job-status job) "Thinking"))))

(defun ende-queue-ui--status-face (job)
  "Return a theme face for JOB's state."
  (pcase (ende-job-state job)
    ('completed (if (ende-queue-ui--recovery-p job) 'ende-render-warning-face 'font-lock-string-face))
    ('failed 'ende-render-error-face)
    ((or 'cancelled 'skipped) 'ende-render-warning-face)
    ('running 'font-lock-function-name-face)
    (_ 'font-lock-constant-face)))

(defun ende-queue-ui--swarm-metrics (job end)
  "Return JOB's latest reported input, cached percentage and idle time as of END."
  (let* ((usage (ende-job-last-usage job))
         (api (plist-get (ende-job-profile job) :api))
         (messages (eq api 'anthropic-messages))
         (counts (unless messages (ende--usage-token-counts usage)))
         (input (if messages (ende-compact-input-tokens usage api) (plist-get counts :input)))
         (cached (if messages (ende--usage-number usage :cache_read_input_tokens)
                   (plist-get counts :cached)))
         (times (gethash :last-response (ende-job-swarm job)))
         (last (and (hash-table-p times) (gethash (ende-job-id job) times))))
    (list (or (ende-ui--format-count input) "–")
          (if (and input (> input 0) cached (<= 0 cached input))
              (format "%.1f%%" (/ (* cached 100.0) input))
            "–")
          (if last (ende-queue-ui--duration (- end last)) "–"))))

(defun ende-queue-ui--cells (job now &optional swarm)
  "Return JOB's dashboard cells at NOW, using SWARM metrics if requested."
  (let* ((family (ende-job-family job))
         (id (number-to-string (ende-job-id job)))
         (status (ende-queue-ui--job-status job))
         (end (or (ende-job-finished-at job) now))
         (elapsed (ende-queue-ui--duration
                   (- end (or (ende-job-started-at job) (ende-job-enqueued-at job) now)))))
    (if swarm
        (let ((role (if (ende-job-parent job)
                        (concat (make-string (* 2 (length (ende-job-schedule-path job))) ?\s)
                                (or (ende-ui--display-label (plist-get (ende-job-instruction job) :role)) "agent"))
                      (propertize "Main" 'face 'bold))))
          (append (list role id elapsed (propertize status 'face (ende-queue-ui--status-face job)))
                  (ende-queue-ui--swarm-metrics job end)))
      (list (if (ende-job-parent job) "" (or (ende-job-family-origin-name family) ""))
            id (ende-queue-ui--policy job) status
            (if-let* ((input (plist-get (ende--usage-token-counts (ende-job-last-usage job)) :input)))
                (ende-ui--format-count (max 0 input))
              "–")
            elapsed))))

(defun ende-queue-ui--fit (text width &optional right)
  "Fit TEXT in display WIDTH, padding on the left when RIGHT is non-nil."
  (let* ((text (truncate-string-to-width text width nil nil "…"))
         (padding (make-string (max 0 (- width (string-width text))) ?\s)))
    (if right (concat padding text) (concat text padding))))

(defun ende-queue-ui--columns-text (cells widths swarm)
  "Align CELLS with display WIDTHS for the global or SWARM dashboard."
  (let ((index -1))
    (concat (when swarm "  ")
            (mapconcat (lambda (cell)
                         (cl-incf index)
                         (ende-queue-ui--fit cell (nth index widths)
                                             (or (= index 1) (and swarm (= index 2)) (>= index 4))))
                       cells "  "))))

(defun ende-queue-ui--fold-table ()
  "Return this dashboard's independent folding choices."
  (if (derived-mode-p 'ende-swarm-ui-mode) ende-queue-ui--swarm-sections ende-queue-ui--folds))

(defun ende-queue-ui--expanded-p (job &optional section)
  "Return the folding choice for JOB's descendants or its named SECTION."
  (let ((id (ende-job-id job)))
    (eq (gethash (if section (list section id) id) (ende-queue-ui--fold-table)
                 (cond ((memq section '(tasks messages)) 'collapsed)
                       ((and (not section) (derived-mode-p 'ende-swarm-ui-mode)) 'expanded)
                       ((ende-job-family-archived-p (ende-job-family job)) 'collapsed)
                       (t 'expanded)))
        'expanded)))

(defun ende-queue-ui--entry-key-at (position)
  "Return the stable job key at POSITION."
  (when-let* ((id (get-text-property position 'ende-queue-ui-job-id)))
    (cons 'job id)))

(defun ende-queue-ui--entry-positions ()
  "Return visible job row positions."
  (save-excursion
    (goto-char (point-min))
    (let (positions)
      (while (< (point) (point-max))
        (when (get-text-property (point) 'ende-queue-ui-job-id) (push (point) positions))
        (forward-line 1))
      (nreverse positions))))

(defun ende-queue-ui--position-for-key (key &optional positions)
  "Resolve stable KEY to its visible row, reusing POSITIONS if supplied."
  (cl-find-if (lambda (position) (equal key (ende-queue-ui--entry-key-at position)))
              (or positions (ende-queue-ui--entry-positions))))

(defun ende-queue-ui--remember-position (positions)
  "Save the current job or section, job index in POSITIONS and column."
  (let* ((line (line-beginning-position))
         (section (or (get-text-property line 'ende-queue-ui-section)
                      ;; An empty buffer should open on the first job, not at the end.
                      (and (eobp) (not (bobp)) (derived-mode-p 'ende-swarm-ui-mode) '(end)))))
    (list (if (cadr section) (cons 'job (cadr section)) (ende-queue-ui--entry-key-at line))
          (or (cl-position line positions) 0)
          (current-column) section)))

(defun ende-queue-ui--section-position (section)
  "Return the position of SECTION without making it a job navigation stop."
  (if (eq (car section) 'end) (point-max)
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward 'ende-queue-ui-section section t)))
        (prop-match-beginning match)))))

(defun ende-queue-ui--restore-position (saved positions)
  "Restore the SAVED row and column using the visible job POSITIONS.
If the job is hidden or gone, use a visible ancestor or the old row index."
  (pcase-let* ((`(,key ,index ,column ,section) saved)
               (position (or (and section (ende-queue-ui--section-position section))
                             (and key positions (ende-queue-ui--position-for-key key positions))))
               (job (and key (ende-queue-retained-job-by-id (cdr key)))))
    (while (and positions (not position) job (ende-job-parent job))
      (setq job (ende-job-parent job)
            position (ende-queue-ui--position-for-key (cons 'job (ende-job-id job)) positions)))
    (goto-char (or position (nth index positions) (car (last positions)) (point-min)))
    (when (or position (and key positions)) (move-to-column column))))

(defun ende-queue-ui--remember-window (window positions)
  "Save WINDOW's location among POSITIONS, its row on screen and horizontal scroll."
  (save-excursion
    (goto-char (window-point window))
    (let ((line (line-beginning-position)))
      (list window (ende-queue-ui--remember-position positions)
            (count-lines (min line (window-start window)) line)
            (window-hscroll window)))))

(defun ende-queue-ui--restore-window (saved positions)
  "Restore SAVED window state using the new visible job POSITIONS."
  (pcase-let ((`(,window ,position ,row ,hscroll) saved))
    (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
      (save-excursion
        (ende-queue-ui--restore-position position positions)
        (set-window-point window (point))
        (if (or (car position) (nth 3 position)) (forward-line (- row)) (goto-char (point-min)))
        (set-window-start window (point) t)
        (set-window-hscroll window hscroll)))))

(defun ende-queue-ui--swarm-before-p (a b)
  "Order swarm siblings A and B live first, then newest first."
  (if (eq (ende-job-live-p a) (ende-job-live-p b))
      (> (ende-job-id a) (ende-job-id b))
    (ende-job-live-p a)))

(defun ende-queue-ui--roots (families swarm)
  "Return roots in FAMILIES in global or SWARM display order."
  (let ((roots (cl-loop for family in families
                        ;; `ende-reload' retains completed families that may lack this slot.
                        when (or (not swarm) (ignore-error args-out-of-range (ende-job-family-swarm family)))
                        collect (ende-job-family-root family))))
    (if swarm (sort roots #'ende-queue-ui--swarm-before-p) roots)))

(defun ende-queue-ui--title (job &optional goal)
  "Return JOB's title or GOAL as a single line, never previewing its prompt."
  (let ((text (or goal (ende-job-title job) "")))
    (if (string-blank-p text) "tbd."
      (replace-regexp-in-string "[[:cntrl:]]" " " (substring-no-properties text)))))

(defun ende-queue-ui--swarm-heading (root expanded)
  "Insert ROOT's heading, standing in for its job row unless EXPANDED."
  (let* ((id (ende-job-id root))
         (state (ende-job-swarm root))
         (goal (plist-get (gethash :board state) :goal))
         (origin (ende-ui--display-label (ende-job-family-origin-name (ende-job-family root)))))
    (ende-queue-ui--line
     (concat (propertize (format "Swarm #%d" id) 'face 'ende-queue-ui-heading-face)
             (cond ((ende-job-terminal-p root)
                    (let ((result (pcase (ende-job-state root)
                                    ('completed (if (ende-queue-ui--recovery-p root) "ready for recovery" "ok"))
                                    ('failed "error") (other other))))
                      (propertize (format " (%s)" result) 'face (ende-queue-ui--status-face root))))
                   ((gethash :paused state) (propertize " (PAUSED)" 'face 'ende-render-warning-face)))
             (when origin (propertize (concat "  " origin) 'face 'font-lock-function-name-face))
             "  " (propertize (ende-queue-ui--title root goal) 'face 'italic))
     (unless expanded id) nil (list 'swarm id))))

(defun ende-queue-ui--swarm-event (id event)
  "Insert EVENT for swarm ID with one indented sentence per line."
  (let* ((text (substring-no-properties event))
         (header (and (string-match "\\`E[0-9]+\\(?: [^:.?!\n]+:\\)?" text)
                      (match-string 0 text)))
         (body (substring text (length header)))
         (sentence-end-double-space nil)
         (lines (replace-regexp-in-string
                 (sentence-end) (lambda (end) (concat (string-trim-right end) "\n")) body t t)))
    (when header
      (ende-queue-ui--line (concat "    " header) nil 'font-lock-function-name-face
                           (list 'event id header 0)))
    (cl-loop for line in (split-string lines "\n" t "[ \t\r]+") for number from 1 do
             (ende-queue-ui--line
              (propertize (concat "      " (replace-regexp-in-string "[[:cntrl:]]" " " line))
                          'wrap-prefix "      ")
              nil nil (list 'event id header number)))))

(defun ende-queue-ui--swarm-task-tree (id board)
  "Insert swarm ID's BOARD in preorder with each parent's direct child progress."
  (let ((children (ende-swarm-board--children (plist-get board :tasks)))
        (depths (make-hash-table :test #'equal))
        (indent-limit 8))
    (dolist (task (ende-swarm-board--descendants children nil))
      (let* ((task-id (plist-get task :id))
             (depth (1+ (gethash (plist-get task :parent_id) depths -1))))
        (puthash task-id depth depths)
        (ende-queue-ui--line
         (concat (make-string (+ 4 (* 2 (min depth indent-limit))) ?\s)
                 (when (> depth indent-limit) (format "…[%d] " depth))
                 (propertize task-id 'face 'font-lock-function-name-face)
                 " [" (plist-get task :state) "] " (plist-get task :title)
                 (when-let* ((subtasks (gethash task-id children))
                             (stats (ende-swarm-board--progress board subtasks)))
                   (format " (%d/%d resolved)" (plist-get stats :resolved) (plist-get stats :total))))
         nil nil (list 'task id task-id))))))

(defun ende-queue-ui--swarm-tasks (root)
  "Insert ROOT's progress and, when expanded, its board tasks."
  (let* ((id (ende-job-id root))
         (state (ende-job-swarm root))
         (expanded (ende-queue-ui--expanded-p root 'tasks))
         (board (gethash :board state))
         (summary (or (gethash :summary state) "–"))
         (integration (gethash :integration state)))
    (ende-queue-ui--line
     (concat (propertize (if expanded "  ▼ Tasks: " "  ▶ Tasks: ") 'face 'ende-queue-ui-heading-face)
             (replace-regexp-in-string "\\`Swarm [[:alpha:]]+: " "" summary)
             (when integration
               (concat ", " (propertize "Integration: " 'face 'ende-queue-ui-heading-face)
                       (propertize integration 'face
                                   (pcase (plist-get (gethash :candidate state) :status)
                                     ((or "accepted" "verified") 'font-lock-string-face)
                                     ((or "failed" "rejected" "conflict") 'ende-render-error-face)
                                     ((or "cancelled" "skipped" "untested") 'ende-render-warning-face)
                                     (_ 'font-lock-constant-face))))))
     nil nil (list 'tasks id))
    (when expanded
      (if (length> (plist-get board :tasks) 0)
          (ende-queue-ui--swarm-task-tree id board)
        (ende-queue-ui--line "    No tasks yet." nil 'ende-render-subdued-face (list 'task id))))))

(defun ende-queue-ui--swarm-messages (root)
  "Insert ROOT's message count and, when expanded, its full event history."
  (let ((id (ende-job-id root))
        (expanded (ende-queue-ui--expanded-p root 'messages))
        (events (gethash :recent (ende-job-swarm root))))
    (ende-queue-ui--line
     (concat (propertize (if expanded "  ▼ Messages: " "  ▶ Messages: ") 'face 'ende-queue-ui-heading-face)
             (ende-ui--format-count (length events)))
     nil nil (list 'messages id))
    (when expanded
      (if events
          (dolist (event events) (ende-queue-ui--swarm-event id event))
        (ende-queue-ui--line "    No messages yet." nil 'ende-render-subdued-face (list 'event id))))))

(defun ende-queue-ui--header (swarm now)
  "Insert the global or SWARM dashboard header at NOW."
  (if swarm
      (progn
        (ende-queue-ui--line
         (concat "Swarms" (when ende-queue-paused "  QUEUE PAUSED")
                 "  P/R: pause/resume new assignments  q: quit  ?: help")
         nil 'ende-queue-ui-heading-face '(title))
        (ende-queue-ui--line "w: work  i: guidance  v/V: voice guidance  k/K: cancel job/swarm"
                             nil nil '(controls)))
    (ende-queue-ui--line
     (format "Queue [Jobs]  %s  %s  q: quit  ?: help"
             (if ende-queue-paused "PAUSED" "ACTIVE")
             (if ende-queue-paused "R: resume" "P: pause")) nil 'ende-queue-ui-heading-face)
    (ende-queue-ui--line
     "c: policy  w: work  i: guidance  v/V: voice guidance  k/K: cancel selected/all"))
  (ende-queue-ui--line "" nil nil (and swarm '(before-active)))
  (unless swarm (ende-queue-ui--recorder now)))

(defun ende-queue-ui--render ()
  "Render this tree, keeping each reader on the same row and column."
  (interactive)
  (unless ende-queue-ui--rendering
    (let* ((ende-queue-ui--rendering t)
           (old-positions (ende-queue-ui--entry-positions))
           (saved-point (ende-queue-ui--remember-position old-positions))
           (windows (mapcar (lambda (window)
                              (ende-queue-ui--remember-window window old-positions))
                            (get-buffer-window-list (current-buffer) nil t)))
           (swarm (derived-mode-p 'ende-swarm-ui-mode))
           (active (ende-queue-ui--roots (ende-queue-family-markers) swarm))
           (finished (ende-queue-ui--roots ende--finished-families swarm))
           (roots (append active finished))
           (children (make-hash-table :test #'eql))
           (cells (make-hash-table :test #'eql))
           (headers (if swarm '("Role" "ID" "Elapsed" "Status" "Input" "Cache" "Idle")
                      '("Origin" "ID" "Policy" "Status" "Context" "Elapsed")))
           (widths (mapcar #'string-width headers))
           (now (float-time)))
      (maphash (lambda (id _value)
                 (unless (ende-queue-live-job-by-id id)
                   (remhash id ende-queue-ui--marked-ids))) ende-queue-ui--marked-ids)
      (dolist (root roots)
        (let* ((family (ende-job-family root)) (buffer (ende-job-family-origin family)))
          (when (buffer-live-p buffer)
            (setf (ende-job-family-origin-name family) (buffer-name buffer)))
          (when (or (not swarm) (ende-queue-ui--expanded-p root 'swarm))
            (dolist (job (ende-job-family-members family))
              (let ((values (ende-queue-ui--cells job now swarm)))
                (puthash (ende-job-id job) values cells)
                (setq widths (cl-mapcar #'max widths (mapcar #'string-width values))))
              (when-let* ((parent (ende-job-parent job)))
                (push job (gethash (ende-job-id parent) children)))))))
      (setf (nth 3 widths) ende-queue-ui--status-width)
      (let ((before (if swarm #'ende-queue-ui--swarm-before-p
                      (lambda (a b)
                        (ende--schedule-path-before-p (ende-job-schedule-path a) (ende-job-schedule-path b))))))
        (maphash (lambda (id jobs) (puthash id (sort jobs before) children)) children))
      (let ((inhibit-read-only t)
            (columns (concat (ende-queue-ui--columns-text headers widths swarm) "  Task")))
        (erase-buffer)
        (ende-queue-ui--header swarm now)
        (unless swarm (ende-queue-ui--line columns))
        (cl-labels
            ((tree (job prefix branch)
               (let* ((id (ende-job-id job)) (descendants (gethash id children))
                      (expanded (ende-queue-ui--expanded-p job))
                      (triangle (cond (descendants (if expanded "▼ " "▶ "))
                                      ((string-empty-p branch) "  ")
                                      (t ""))))
                 (ende-queue-ui--line
                  (concat (ende-queue-ui--columns-text (gethash id cells) widths swarm)
                          "  " prefix branch triangle
                          (ende-queue-ui--title job))
                  id (and (not swarm) (gethash id ende-queue-ui--marked-ids) 'ende-queue-ui-mark-face))
                 (when expanded
                   (let ((remaining descendants))
                     (dolist (child descendants)
                       (setq remaining (cdr remaining))
                       (tree child (concat prefix (pcase branch ("├─ " "│  ") ("└─ " "   ") (_ "")))
                             (if remaining "├─ " "└─ "))))))))
          (dolist (section (list (cons "Active" active) (cons "Finished" finished)))
            (when (and swarm (equal (car section) "Finished"))
              (ende-queue-ui--line "" nil nil '(before-finished)))
            (ende-queue-ui--line (format "%s (%d)" (car section) (length (cdr section)))
                                 nil 'ende-queue-ui-heading-face (and swarm (list (car section))))
            (dolist (root (cdr section))
              (let ((expanded (gethash (ende-job-id root) cells)))
                (when swarm (ende-queue-ui--swarm-heading root expanded))
                (when expanded
                  (when swarm
                    (ende-queue-ui--swarm-tasks root)
                    (ende-queue-ui--swarm-messages root)
                    (ende-queue-ui--line columns nil 'font-lock-type-face
                                         (list 'columns (ende-job-id root))))
                  (tree root "" "")))))))
      (let ((positions (ende-queue-ui--entry-positions)))
        (ende-queue-ui--restore-position saved-point positions)
        (dolist (state windows)
          (ende-queue-ui--restore-window state positions))))))

(defun ende-queue-ui--current-job (&optional live)
  "Resolve the current row through the retained index, requiring live if LIVE."
  (let* ((line (line-beginning-position))
         (section (get-text-property line 'ende-queue-ui-section))
         (id (or (get-text-property line 'ende-queue-ui-job-id)
                 (and (memq (car section) ende-queue-ui--swarm-headings) (cadr section))))
         (job (and id (if live (ende-queue-live-job-by-id id)
                        (ende-queue-retained-job-by-id id)))))
    (or job (user-error (if live "Select an eligible live job" "No retained job at point")))))

(defun ende-queue-ui--selected-jobs ()
  "Resolve marked live IDs, or select the current live job."
  (if (= (hash-table-count ende-queue-ui--marked-ids) 0)
      (list (ende-queue-ui--current-job t))
    (mapcar (lambda (id) (or (ende-queue-live-job-by-id id)
                             (user-error "Marked jobs changed; refresh first")))
            (hash-table-keys ende-queue-ui--marked-ids))))

(defun ende-queue-ui-confirm-cancellation (ids &optional prompt)
  "Confirm cancellation of IDS and their live descendants using PROMPT.
By default, ask about the number of selected jobs."
  (let ((count (length ids)))
    (when (yes-or-no-p (or prompt (format "Cancel %d selected job%s? " count
                                         (if (= count 1) "" "s"))))
      (ende-queue-cancel-ids ids))))

(defun ende-queue-ui-cancel ()
  "Cancel the selected jobs and descendants after confirmation.
Only the global dashboard uses marks; the swarm view acts on the current row."
  (interactive)
  (ende-queue-ui-confirm-cancellation
   (if (and (not (derived-mode-p 'ende-swarm-ui-mode))
            (> (hash-table-count ende-queue-ui--marked-ids) 0))
       (hash-table-keys ende-queue-ui--marked-ids)
     (list (ende-job-id (ende-queue-ui--current-job))))))

(defun ende-queue-ui--swarm-root ()
  "Return the live swarm root for the current row."
  (let ((root (ende-job-family-root (ende-job-family (ende-queue-ui--current-job)))))
    (unless (and (ende-job-live-p root) (ende-job-swarm root))
      (user-error "Select a job in an active swarm"))
    root))

(defun ende-queue-ui-cancel-swarm ()
  "Cancel this swarm's root and all descendants after confirmation."
  (interactive)
  (let ((id (ende-job-id (ende-queue-ui--swarm-root))))
    (ende-queue-ui-confirm-cancellation (list id) (format "Cancel swarm #%d and all descendants? " id))))

(defun ende-queue-ui-pause-swarm ()
  "Pause new assignments for the selected swarm without stopping live jobs."
  (interactive)
  (puthash :paused t (ende-job-swarm (ende-queue-ui--swarm-root)))
  (ende-queue-ui--render))

(defun ende-queue-ui-resume-swarm ()
  "Allow new assignments again for the selected swarm."
  (interactive)
  (puthash :paused nil (ende-job-swarm (ende-queue-ui--swarm-root)))
  (ende-queue-ui--render))

(defun ende-queue-ui-cancel-all ()
  "Cancel all live work without clearing retained history."
  (interactive)
  (ende-queue-ui-confirm-cancellation
   (mapcar #'ende-job-id (ende-queue-ui--live-jobs))))

(defun ende-queue-ui-change-policy ()
  "Change only queued, never-started, unfrozen top-level family policies."
  (interactive)
  (let ((ids (mapcar #'ende-job-id (ende-queue-ui--selected-jobs))))
    (ende-queue-change-policy ids (intern (completing-read "Policy: "
                                                         '("parallel" "sequential") nil t)))))

(defun ende-queue-ui-guide-job (job &optional voice)
  "Read and queue guidance for JOB, using the speech editor if VOICE."
  (unless (ende-job-can-accept-guidance-p job)
    (user-error "Selected job cannot accept guidance"))
  (if voice
      (ende-speech-start-talking (apply-partially #'ende-queue-add-guidance job)
                                 (format "Guidance for job %d" (ende-job-id job)))
    (ende-queue-add-guidance job (read-string "User guidance: "))))

(defun ende-queue-ui-inject-guidance ()
  "Queue user guidance for the selected live chat or agent."
  (interactive)
  (ende-queue-ui-guide-job (ende-queue-ui--current-job t)))

(defun ende-queue-ui-voice-guidance ()
  "Dictate and edit guidance for the live chat or agent at point."
  (interactive)
  (ende-queue-ui-guide-job (ende-queue-ui--current-job t) t))

(defun ende-queue-ui-move-up ()
  "Move an eligible queued root earlier under existing scheduler semantics."
  (interactive) (ende-queue-move (ende-job-id (ende-queue-ui--current-job t)) -1))
(defun ende-queue-ui-move-down ()
  "Move an eligible queued root later under existing scheduler semantics."
  (interactive) (ende-queue-move (ende-job-id (ende-queue-ui--current-job t)) 1))

(defun ende-queue-ui-mark ()
  "Mark an eligible live job by ID."
  (interactive)
  (puthash (ende-job-id (ende-queue-ui--current-job t)) t ende-queue-ui--marked-ids)
  (ende-queue-ui--render))
(defun ende-queue-ui-unmark ()
  "Unmark the selected job ID."
  (interactive)
  (remhash (ende-job-id (ende-queue-ui--current-job)) ende-queue-ui--marked-ids)
  (ende-queue-ui--render))

(defun ende-queue-ui-toggle-entry ()
  "Toggle a swarm, its Tasks or Messages section, or a job's descendants."
  (interactive)
  (let ((job (ende-queue-ui--current-job))
        (section (get-text-property (line-beginning-position) 'ende-queue-ui-section)))
    (when (or section (cl-some (lambda (member) (eq (ende-job-parent member) job))
                               (ende-job-family-members (ende-job-family job))))
      (puthash (or section (ende-job-id job))
               (if (ende-queue-ui--expanded-p job (car section)) 'collapsed 'expanded)
               (ende-queue-ui--fold-table))
      (ende-queue-ui--render))))

(defun ende-queue-ui-visit-source ()
  "Visit the originating source of the selected retained job."
  (interactive) (ende-queue-visit-source (ende-queue-ui--current-job)))
(defun ende-queue-ui-visit-agent-work ()
  "Open or recreate the selected retained job's disposable Work viewer."
  (interactive)
  (let ((buffer (ende-work-buffer-open (ende-queue-ui--current-job))))
    (pop-to-buffer buffer)
    (with-current-buffer buffer (ende-work-buffer--schedule-refresh))
    buffer))

(defun ende-queue-ui-diagnostics ()
  "Open local metadata diagnostics for the selected retained job."
  (interactive)
  (ende-debug-open (ende-job-id (ende-queue-ui--current-job))))

(defun ende-queue-ui-next-entry (&optional direction)
  "Move DIRECTION through visible job rows."
  (let* ((positions (ende-queue-ui--entry-positions))
         (current (line-beginning-position))
         (position (if (> (or direction 1) 0)
                       (cl-find-if (lambda (p) (> p current)) positions)
                     (cl-find-if (lambda (p) (< p current)) positions :from-end t))))
    (if position (goto-char position) (user-error "No more visible jobs"))))
(defun ende-queue-ui-next-job ()
  "Select the next visible job." (interactive) (ende-queue-ui-next-entry 1))
(defun ende-queue-ui-previous-job ()
  "Select the previous visible job." (interactive) (ende-queue-ui-next-entry -1))

(defun ende-queue-ui-retry-recorder ()
  "Retry pending recorder writes now and refresh the dashboard."
  (interactive)
  (ende-recorder-retry-now)
  (ende-queue-ui--render))

(defun ende-queue-ui-help ()
  "Show available dashboard commands."
  (interactive)
  (let ((swarm (derived-mode-p 'ende-swarm-ui-mode)))
    (with-help-window "*ende-queue help*"
      (princ (format "TAB Fold descendants   n/p Next/previous %s   j/RET Visit source\n"
                     (if swarm "line" "job")))
      (princ "w Inspect work   d Diagnostics   i Type guidance   v/V Voice guidance\n")
      (if swarm
          (progn
            (princ "TAB on Swarm, Tasks or Messages: toggle that section.\n")
            (princ "P/R Pause/resume new assignments for this swarm\nk Cancel job and descendants   K Cancel entire swarm\n")
            (princ "Input: last reported tokens.  Cache: percentage of input served from cache.\n")
            (princ "Idle: time since last response.  –: unavailable.\n"))
        (princ "P/R Pause/resume queue   c Change eligible queued policy\nk/K Cancel selected/all live work   m/u Mark/unmark live jobs\nM-<up/down> Reorder queued roots   r Retry recorder writes now\n"))
      (princ "g Refresh   q Quit\n"))))

(defun ende-queue-ui-quit ()
  "Quit without cancelling jobs or clearing retained history."
  (interactive) (quit-window))

(defun ende-queue-ui--keymap (bindings)
  "Build a dashboard map with shared commands and view-specific BINDINGS."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist (entry (append '(("TAB" . ende-queue-ui-toggle-entry) ("q" . ende-queue-ui-quit)
                             ("j" . ende-queue-ui-visit-source) ("RET" . ende-queue-ui-visit-source)
                             ("w" . ende-queue-ui-visit-agent-work) ("i" . ende-queue-ui-inject-guidance)
                             ("v" . ende-queue-ui-voice-guidance) ("V" . ende-queue-ui-voice-guidance)
                             ("d" . ende-queue-ui-diagnostics) ("k" . ende-queue-ui-cancel)
                             ("g" . ende-queue-ui--render) ("?" . ende-queue-ui-help))
                           bindings))
      (define-key map (kbd (car entry)) (cdr entry)))
    map))

(defvar ende-queue-ui-mode-map)
(setq ende-queue-ui-mode-map
      (ende-queue-ui--keymap
       '(("n" . ende-queue-ui-next-job) ("p" . ende-queue-ui-previous-job)
         ("P" . ende-queue-pause) ("R" . ende-queue-resume)
         ("r" . ende-queue-ui-retry-recorder) ("K" . ende-queue-ui-cancel-all)
         ("c" . ende-queue-ui-change-policy) ("m" . ende-queue-ui-mark) ("u" . ende-queue-ui-unmark)
         ("M-<up>" . ende-queue-ui-move-up) ("M-<down>" . ende-queue-ui-move-down))))

(defvar ende-swarm-ui-mode-map)
(setq ende-swarm-ui-mode-map
      (ende-queue-ui--keymap
       '(("n" . next-line) ("p" . previous-line)
         ("P" . ende-queue-ui-pause-swarm) ("R" . ende-queue-ui-resume-swarm)
         ("K" . ende-queue-ui-cancel-swarm))))

(defun ende-queue-ui--setup ()
  "Configure this dashboard and attach timer cleanup."
  (if (derived-mode-p 'ende-swarm-ui-mode)
      (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t wrap-prefix "    ")
    (setq-local truncate-lines t))
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'ende-queue-ui--cleanup nil t))

(define-derived-mode ende-queue-ui-mode special-mode "ende-queue"
  "Inspect active and retained task families in one global tree.
Use i to type guidance or v/V to dictate and edit it for the job at point.
Use ? to list dashboard commands."
  (setq ende-queue-ui--buffer (current-buffer))
  (ende-queue-ui--setup))

(define-derived-mode ende-swarm-ui-mode special-mode "ende-swarm"
  "Inspect active and retained swarm families.
Use TAB on Swarm, Tasks, Messages or a job to toggle details.
Use P/R to pause or resume new assignments in the swarm at point.
Use ? to list dashboard commands."
  (setq ende-queue-ui--swarm-buffer (current-buffer))
  (ende-queue-ui--setup))

(dolist (buffer (ende-queue-ui--buffers))
  (with-current-buffer buffer
    (ende-queue-ui--setup)
    (use-local-map (if (derived-mode-p 'ende-swarm-ui-mode) ende-swarm-ui-mode-map ende-queue-ui-mode-map))
    (ende-queue-ui--request-refresh)))

(defun ende-queue-ui--open (current name owner mode)
  "Open dashboard CURRENT with NAME, ownership marker OWNER and MODE."
  (let ((buffer (ende-owned-buffer current name owner mode)))
    (with-current-buffer buffer
      (unless (derived-mode-p mode) (funcall mode))
      (ende-queue-ui--render)
      (ende-queue-ui--start-clock))
    (pop-to-buffer buffer)
    buffer))

;;;###autoload
(defun ende-queue-open ()
  "Open the global task dashboard."
  (interactive)
  (ende-queue-ui--open ende-queue-ui--buffer ende-queue-ui-buffer-name
                       'ende-queue-ui--owned-buffer #'ende-queue-ui-mode))

;;;###autoload
(defun ende-swarm-open ()
  "Open the swarm-only task dashboard."
  (interactive)
  (ende-queue-ui--open ende-queue-ui--swarm-buffer ende-queue-ui-swarm-buffer-name
                       'ende-queue-ui--owned-swarm #'ende-swarm-ui-mode))

(defun ende-queue-ui-return-from-work (job)
  "Return to Swarms for JOB if its swarm is active or the view is visible.
Otherwise return to the global queue."
  (if (and (ignore-error args-out-of-range (ende-job-swarm job))
           (or (ende-job-live-p (ende-job-family-root (ende-job-family job)))
               (and (buffer-live-p ende-queue-ui--swarm-buffer)
                    (get-buffer-window ende-queue-ui--swarm-buffer t))))
      (ende-swarm-open)
    (ende-queue-open)))

(provide 'ende-queue-ui)
;;; ende-queue-ui.el ends here
