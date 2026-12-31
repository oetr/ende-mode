;;; ende-queue-dashboard-test.el --- Unified tree integration -*- lexical-binding: t; -*-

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

;; Integration tests for the unified queue dashboard tree.

;;; Code:

(require 'ende-chat-test-helpers)
(require 'ende-queue-ui)
(require 'ende-test-storage)

(defun ende-test--dashboard-reset ()
  "Clear retained test state and dashboard state."
  (ende-test--reset)
  (when (buffer-live-p ende-queue-ui--buffer) (kill-buffer ende-queue-ui--buffer))
  (clrhash ende-queue-ui--folds)
  (clrhash ende-queue-ui--marked-ids))

(defun ende-test--dashboard-child (parent title)
  "Publish a fixture child of PARENT with TITLE."
  (ende-job-publish-child
   parent (list 'agent :profile ende-test--dashboard-profile
                :instruction (list :task title) :prepare #'ende-agent-private-target)
   (ende-job-next-child-path parent)))

(defmacro ende-test--with-dashboard-source (&rest body)
  "Run BODY in a temporary job source with queue processing suspended."
  (declare (indent 0) (debug body))
  `(save-window-excursion
     (ende-test--dashboard-reset)
     (delete-other-windows)
     (let ((ende--queue-suspended t))
       (unwind-protect
           (with-temp-buffer ,@body)
         (ende-test--dashboard-reset)))))

(ert-deftest ende-test/dashboard-keeps-job-column-on-ticks-and-reopen ()
  (ende-test--with-dashboard-source
    (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))
    (let ((source (current-buffer))
          (job (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))))
      (setf (ende-job-title job) "源")
      (let ((dashboard (ende-queue-open)))
        (ende-queue-ui-next-job)
        (move-end-of-line nil)
        (let ((column (current-column)))
          (dotimes (_ 2)
            (ende-queue-ui--clock dashboard)
            (should (eq (ende-queue-ui--current-job) job))
            (should (= (current-column) column)))
          (switch-to-buffer source)
          (should-not (get-buffer-window dashboard t))
          (setf (ende-job-title job) "abc")
          (ende-queue-open)
          (should (eq (ende-queue-ui--current-job) job))
          (should (= (current-column) column))
          (should (looking-at "c$"))
          (setf (ende-job-title job) "a")
          (ende-queue-ui--clock dashboard)
          (should (eq (ende-queue-ui--current-job) job))
          (should (eolp))
          (should (< (current-column) column)))))))

(ert-deftest ende-test/dashboard-keeps-worker-while-work-is-selected ()
  (ende-test--with-dashboard-source
    (let ((root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))))
      (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
      (let* ((worker (ende-test--dashboard-child root "Worker"))
             (dashboard (ende-queue-open))
             (reader (selected-window)))
        (ende-queue-ui-next-job)
        (move-end-of-line nil)
        (let* ((column (current-column))
               (work (call-interactively (key-binding (kbd "w"))))
               (work-window (selected-window)))
          (should (eq work (ende-job-work-buffer worker)))
          (should (eq (window-buffer reader) dashboard))
          (setf (ende-job-title worker) "Updated worker")
          (ende-queue-ui--refresh-callback dashboard)
          (should (eq (selected-window) work-window))
          (should (eq (current-buffer) work))
          (select-window reader)
          (should (string-search "Updated worker" (buffer-string)))
          (should (eq (ende-queue-ui--current-job) worker))
          (should (= (current-column) column)))))))

(ert-deftest ende-test/dashboard-keeps-each-window-on-its-job-after-reordering ()
  (ende-test--with-dashboard-source
    (let* ((first (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
           (second (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
           (dashboard (ende-queue-open))
           (upper (selected-window))
           (lower (split-window-below)))
      (move-to-column 21)
      (set-window-start upper (line-beginning-position 0))
      (set-window-hscroll upper 3)
      (with-selected-window lower
        (ende-queue-ui-next-job)
        (move-to-column 32)
        (set-window-start lower (line-beginning-position -2))
        (set-window-hscroll lower 8))
      (ende-queue-ui-move-down)
      (ende-queue-ui--clock dashboard)
      (should (eq (selected-window) upper))
      (should (< (window-point lower) (window-point upper)))
      (cl-flet ((view (window)
                  (with-selected-window window
                    (list (ende-job-id (ende-queue-ui--current-job)) (current-column)
                          (- (line-number-at-pos) (line-number-at-pos (window-start)))
                          (window-hscroll)))))
        (should (equal (view upper) (list (ende-job-id first) 21 1 3)))
        (should (equal (view lower) (list (ende-job-id second) 32 3 8)))))))

(ert-deftest ende-test/dashboard-recorder-retry-preserves-selection-and-folds ()
  (save-window-excursion
    (ende-test--dashboard-reset)
    (unwind-protect
        (ende-recorder-test--with-archive
          (let ((ende-dev-recording-enabled nil) (ende--queue-suspended t))
            (with-temp-buffer
              (let ((root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                    (other (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))))
                (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
                (ende-test--dashboard-child root "Folded child")
                (with-current-buffer (ende-queue-open)
                  (should-not (string-search "Recorder:" (buffer-string)))
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id root))))
                  (ende-queue-ui-toggle-entry)
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id other))))
                  (setq ende-dev-recording-enabled t)
                  (ende-queue-ui--clock (current-buffer))
                  (should (string-search "HEALTHY  0 pending" (buffer-string)))
                  (cl-letf (((symbol-function 'ende-recorder--ensure)
                             (lambda (&rest _) (error "PRIVATE_WRITE"))))
                    (ende-recorder-start-run nil 'inference nil nil))
                  (ende-queue-ui--clock (current-buffer))
                  (should (string-search "BLOCKED — BUFFERING IN MEMORY" (buffer-string)))
                  (should (string-search "Keep Emacs running" (buffer-string)))
                  (should (string-search "r: retry now" (buffer-string)))
                  (should-not (string-search "PRIVATE_WRITE" (buffer-string)))
                  (should (eq (key-binding (kbd "R")) #'ende-queue-resume))
                  (should (eq (ende-queue-ui--current-job) other))
                  (call-interactively (key-binding (kbd "r")))
                  (should (equal (ende-recorder-test--rows "SELECT count(*) FROM runs") '((1))))
                  (ende-queue-ui--clock (current-buffer))
                  (should (string-search "Last recovery at" (buffer-string)))
                  (should (eq (ende-queue-ui--current-job) other))
                  (should (= (length (ende-queue-ui--entry-positions)) 2))
                  (should-not (ende-queue-ui--expanded-p root)))))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-recorder-incident-details ()
  (dolist (state '(lagging recovering blocked))
    (let ((snapshot (list :state state :cause (pcase state ('lagging 'backlog) ('recovering 'no-progress)
                                                    ('blocked 'sqlite-locked))
                          :pending 1500 :growth 2.5 :recovered 24 :oldest-age 130 :last-commit 495
                          :locked-since (and (eq state 'blocked) 480) :retry-at (and (eq state 'blocked) 503))))
      (cl-letf (((symbol-function 'ende-recorder-health) (lambda () snapshot)))
        (with-temp-buffer
          (ende-queue-ui--recorder 500)
          (should (get-text-property (point-min) 'face))
          (should (string-search (upcase (symbol-name state)) (buffer-string)))
          (should (string-search "1500 pending (+2.5/s)" (buffer-string)))
          (should (string-search "oldest 2m10s" (buffer-string)))
          (should (string-search "last commit 5s ago" (buffer-string)))
          (when (eq state 'recovering) (should (string-search "24 committed" (buffer-string))))
          (when (eq state 'blocked)
            (should (string-search "SQLite locked for 20s" (buffer-string)))
            (should (string-search "next retry in 3.0s" (buffer-string)))))))))

(ert-deftest ende-test/dashboard-renders-both-sections-and-descendant-folds ()
  (ende-test--dashboard-reset)
  (let ((ende--queue-suspended t) (ende--job-handlers '((insert . ignore)))
        (ende--next-job-id 98)
        root child grandchild finished dashboard)
    (unwind-protect
        (with-temp-buffer
          (rename-buffer "源 source")
          (insert "user source")
          (setq root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
          (let ((ende--queue-suspended nil)) (ende-process-next))
          (setq child (ende-test--dashboard-child root "Child task")
                grandchild (progn
                             (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
                             (ende-test--dashboard-child child "Grandchild task"))
                finished (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
          (ende--job-settle finished 'completed "done")
          (setf (ende-job-title root) "Active root"
                (ende-job-title child) "Child task"
                (ende-job-title grandchild) "Grandchild task"
                (ende-job-title finished) "Finished root"
                (ende-job-last-usage child) '(:input_tokens 0)
                (ende-job-last-usage grandchild) '(:input_tokens 100200 :output_tokens 9000)
                (ende-job-enqueued-at root) 10
                (ende-job-started-at root) 20
                (ende-job-enqueued-at finished) 10
                (ende-job-started-at finished) 20
                (ende-job-finished-at finished) 68)
          (should (equal (mapcar (lambda (job) (nth 4 (ende-queue-ui--cells job 256)))
                                (list root child grandchild))
                         '("–" "0" "100,200")))
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 256)))
            (setq dashboard (ende-queue-open))
            (with-current-buffer dashboard
              (let ((text (buffer-string)))
                (should (string-match-p "Active (1)" text))
                (should (string-match-p "Finished (1)" text))
                (should (string-match-p "100,200" text))
                (should (string-match-p "3m56s" text))
                (should (string-match-p "48s" text))
                (should (string-match-p "└─ ▼ Child task" text))
                (should (string-match-p "   └─ Grandchild task" text))
                (should-not (string-match-p "Provider:\\|Activity:\\|Model:" text)))
              (goto-char (point-min))
              (re-search-forward "^Origin +ID\\b")
              (should (looking-at " +Policy\\b"))
              (let ((id-column (current-column))
                    (positions (ende-queue-ui--entry-positions)) widths)
                (dolist (position positions)
                  (goto-char position)
                  (let ((id (number-to-string (ende-job-id (ende-queue-ui--current-job)))))
                    (move-to-column (- id-column (length id)))
                    (should (looking-at (concat (regexp-quote id) "  "))))
                  (search-forward (ende-job-title (ende-queue-ui--current-job)))
                  (push (- (current-column)
                           (string-width (ende-job-title (ende-queue-ui--current-job)))) widths))
                (should (= (nth 0 widths) (nth 3 widths))))
              (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id child))))
              (ende-queue-ui-toggle-entry)
              (should-not (ende-queue-ui--position-for-key (cons 'job (ende-job-id grandchild))))
              (should (= (length (ende-queue-ui--entry-positions)) 3))
              (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id finished))))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                (ende-queue-ui-cancel))
              (should (eq (ende-job-state finished) 'completed))
              (dolist (command '(ende-queue-ui-mark ende-queue-ui-inject-guidance
                                 ende-queue-ui-voice-guidance ende-queue-ui-move-up))
                (should-error (funcall command) :type 'user-error))
              (should truncate-lines)
              (should-not (get-text-property (point) 'ende-queue-ui-owner)))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-guidance-and-cancellation-follow-selection ()
  (save-window-excursion
    (ende-test--dashboard-reset)
    (let ((ende-llm-function (ende-test--fake-llm '(:stall) t)))
      (unwind-protect
          (with-temp-buffer
            (org-mode)
            (insert "* First\nQuestion\n* Second\nQuestion\n")
            (ende-test--chat-goto "* First")
            (let ((first (ende-ask ende-test--dashboard-profile)))
              (ende-test--chat-goto "* Second")
              (let* ((second (ende-ask ende-test--dashboard-profile))
                     (child (ende-test--dashboard-child first "Child"))
                     (dashboard (ende-queue-open)))
                (with-current-buffer dashboard
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id first))))
                  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Check ownership")))
                    (ende-queue-ui-inject-guidance))
                  (should (equal (ende-job-pending-guidance first) '("Check ownership")))
                  (should-not (ende-job-pending-guidance child))
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id child))))
                  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Guide the child")))
                    (ende-queue-ui-inject-guidance))
                  (should (equal (ende-job-pending-guidance child) '("Guide the child")))
                  (should (equal (ende-job-pending-guidance first) '("Check ownership")))
                  (should-not (ende-job-pending-guidance second))
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id first))))
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                    (ende-queue-ui-cancel))
                  (should (eq (ende-job-state first) 'cancelled))
                  (should-not (memq first (ende-running-jobs)))
                  (should (ende-job-live-p second))
                  (ende-queue-ui--render)
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id first))))
                  (should (eq (ende-queue-ui--current-job) first))
                  (should (string-match-p "Finished (1)" (buffer-string)))))))
        (ende-test--dashboard-reset)))))

(ert-deftest ende-test/work-guidance-and-cancellation-ignore-dashboard-selection ()
  (ende-test--with-dashboard-source
    (let ((root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))))
      (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
      (let* ((worker (ende-test--dashboard-child root "Worker"))
             (child (ende-test--dashboard-child worker "Child"))
             (other (ende-test--dashboard-child root "Other"))
             (dashboard (ende-queue-open)))
        (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id other))))
        (ende-queue-ui-mark)
        (let ((work (pop-to-buffer (ende-work-buffer-open worker))))
          (dolist (key '("i" "I"))
            (cl-letf (((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (should (equal prompt "User guidance: ")) key)))
              (call-interactively (key-binding (kbd key)))))
          (should (equal (ende-job-pending-guidance worker) '("i" "I")))
          (should-not (ende-job-pending-guidance other))
          (dolist (key '("k" "K"))
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (prompt)
                         (should (string-search (format "job %d" (ende-job-id worker)) prompt))
                         (equal key "K"))))
              (call-interactively (key-binding (kbd key))))
            (dolist (job (list worker child))
              (should (eq (ende-job-state job) (if (equal key "K") 'cancelled 'queued))))
            (should (ende-job-live-p other))
            (should (ende-job-live-p root))
            (should (eq (current-buffer) work))
            (should buffer-read-only))
          (call-interactively (key-binding (kbd "q")))
          (should (eq (current-buffer) dashboard)))))))

(ert-deftest ende-test/work-voice-guidance-discards-or-sends-the-edited-transcript ()
  (ende-test--with-dashboard-source
    (let* ((job (ende-enqueue (list 'agent :profile ende-test--dashboard-profile
                                    :instruction '(:task "Worker") :prepare #'ende-agent-private-target)))
           (work (switch-to-buffer (ende-work-buffer-open job)))
           (ende-speech-mode 'realtime)
           (ende-speech--active-session nil))
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "/mock/parec"))
                ((symbol-function 'ende-speech--connect-realtime) #'ignore)
                ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
        (unwind-protect
            (progn
              (call-interactively (key-binding (kbd "v")))
              (should (get-buffer-window work))
              (should (string-search (format "job %d" (ende-job-id job)) (ende-speech--header-line)))
              (insert "Discard this")
              (call-interactively (key-binding (kbd "C-c C-k")))
              (should (eq (current-buffer) work))
              (should (ende-job-live-p job))
              (should-not (ende-job-pending-guidance job))
              (call-interactively (key-binding (kbd "V")))
              (ende-speech--handle-delta ende-speech--active-session "Spoken")
              (insert " and typed\n")
              (let ((kill-ring '("pasted"))) (yank))
              (call-interactively (key-binding (kbd "C-c C-c")))
              (should (equal (ende-job-pending-guidance job) '("Spoken and typed\npasted")))
              (should-not ende-speech--active-session)
              (should (eq (current-buffer) work))
              (should buffer-read-only))
          (when ende-speech--active-session
            (kill-buffer (ende-speech--session-buffer ende-speech--active-session))))))))

(ert-deftest ende-test/dashboard-cancellation-counts-selection-and-cancels-descendants ()
  (dolist (multiple '(nil t))
    (ende-test--dashboard-reset)
    (let ((ende--queue-suspended t))
      (unwind-protect
          (with-temp-buffer
            (let* ((root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                   (other (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                   children)
              (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
              (dotimes (_ 5) (push (ende-test--dashboard-child root "Child") children))
              (with-current-buffer (ende-queue-open)
                (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id root))))
                (when multiple
                  (dolist (job (list root other))
                    (puthash (ende-job-id job) t ende-queue-ui--marked-ids)))
                (cl-letf (((symbol-function 'yes-or-no-p)
                           (lambda (prompt)
                             (should (equal prompt (if multiple "Cancel 2 selected jobs? "
                                                     "Cancel 1 selected job? ")))
                             t)))
                  (ende-queue-ui-cancel)))
              (dolist (job (cons root children))
                (should (eq (ende-job-state job) 'cancelled)))
              (should (eq (ende-job-state other) (if multiple 'cancelled 'queued)))))
        (ende-test--dashboard-reset)))))

(ert-deftest ende-test/dashboard-cancellation-rechecks-live-selection ()
  (dolist (states '((completed) (completed queued) (running) (suspended)))
    (ende-test--dashboard-reset)
    (let ((ende--queue-suspended t)
          (ende--job-handlers '((insert . ignore))))
      (unwind-protect
          (with-temp-buffer
            (let ((jobs (mapcar (lambda (_)
                                  (ende-enqueue (ende-test--dashboard-request
                                                 ende-test--dashboard-profile))) states)))
              (dolist (job jobs) (puthash (ende-job-id job) t ende-queue-ui--marked-ids))
              (puthash -1 t ende-queue-ui--marked-ids)
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (_prompt)
                           (cl-mapc (lambda (job state)
                                      (pcase state
                                        ('completed (ende--job-settle job 'completed "done"))
                                        ((or 'running 'suspended)
                                         (let ((ende--queue-suspended nil)) (ende-process-next))
                                         (when (eq state 'suspended) (ende-job-suspend job #'ignore)))))
                                    jobs states)
                           t)))
                (ende-queue-ui-cancel))
              (cl-mapc (lambda (job state)
                         (should (eq (ende-job-state job)
                                     (if (eq state 'completed) 'completed 'cancelled))))
                       jobs states)))
        (ende-test--dashboard-reset)))))

(ert-deftest ende-test/dashboard-cancel-all-keeps-confirmed-scope ()
  (ende-test--dashboard-reset)
  (let ((ende--queue-suspended t))
    (unwind-protect
        (with-temp-buffer
          (let ((first (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                (second (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
                later)
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (prompt)
                         (should (equal prompt "Cancel 2 selected jobs? "))
                         (ende--job-settle first 'completed "done")
                         (setq later (ende-enqueue
                                      (ende-test--dashboard-request ende-test--dashboard-profile)))
                         t)))
              (ende-queue-ui-cancel-all))
            (should (eq (ende-job-state first) 'completed))
            (should (eq (ende-job-state second) 'cancelled))
            (should (ende-job-live-p later))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-elapsed-resets-only-on-first-start ()
  (ende-test--dashboard-reset)
  (let ((ende--queue-suspended t)
        (ende--job-handlers '((insert . ignore)))
        (clock 10))
    (unwind-protect
        (with-temp-buffer
          (insert "Elapsed time source")
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) clock)))
            (let ((job (ende-enqueue
                        (ende-test--dashboard-request ende-test--dashboard-profile))))
              (cl-labels ((elapsed () (nth 5 (ende-queue-ui--cells job clock))))
                (setq clock 50)
                (should (eq (ende-job-state job) 'queued))
                (should (equal (elapsed) "40s"))
                (setq clock 70)
                (let ((ende--queue-suspended nil)) (ende-process-next))
                (should (eq (ende-job-state job) 'running))
                (should (equal (elapsed) "0s"))
                (setq clock 90)
                (should (equal (elapsed) "20s"))
                (setq clock 100)
                (ende-job-suspend job #'ignore)
                (should (eq (ende-job-state job) 'suspended))
                (should (equal (elapsed) "30s"))
                (setq clock 110)
                (ende-job-resume-queued job)
                (should (eq (ende-job-state job) 'queued))
                (should (equal (elapsed) "40s"))
                (setq clock 130)
                (let ((ende--queue-suspended nil)) (ende-process-next))
                (should (eq (ende-job-state job) 'running))
                (should (equal (elapsed) "1m00s"))
                (setq clock 150)
                (ende-job-finish job "done")
                (should (eq (ende-job-state job) 'completed))
                (setq clock 200)
                (should (equal (elapsed) "1m20s"))))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-tool-status-keeps-following-columns-fixed ()
  (ende-test--dashboard-reset)
  (let ((ende--job-handlers '((insert . ignore))) dashboard)
    (unwind-protect
        (with-temp-buffer
          (insert "Status alignment source")
          (let ((job (ende-enqueue
                      (ende-test--dashboard-request ende-test--dashboard-profile)))
                positions)
            (setf (ende-job-title job) "Stable task")
            (setq dashboard (ende-queue-open))
            (dolist (status '("Thinking" "read_file" "list_project_buffers"
                              "a_tool_name_longer_than_twenty_columns" "Done (ok)"))
              (ende--handle-llm-event job (list :type :status :status status))
              (with-current-buffer dashboard
                (ende-queue-ui--render)
                (goto-char (point-min))
                (search-forward "Status")
                (let* ((start (- (current-column) (length "Status")))
                       (expected (if (> (string-width status) 20)
                                     "a_tool_name_longer_…" status)))
                  (search-forward "Context")
                  (push (current-column) positions)
                  (goto-char (ende-queue-ui--position-for-key
                              (cons 'job (ende-job-id job))))
                  (move-to-column start)
                  (should (looking-at (regexp-quote expected)))
                  (forward-char (length expected))
                  (should (looking-at " +–"))
                  (search-forward "Stable task")
                  (push (current-column) positions))))
            (let ((task-column (pop positions))
                  (context-column (pop positions)))
              (while positions
                (should (= task-column (pop positions)))
                (should (= context-column (pop positions)))))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-job-titles-never-preview-prompts ()
  (ende-test--dashboard-reset)
  (let ((ende--queue-suspended t)
        (title (concat "Inspect child " (make-string 80 ?x)))
        root child dashboard)
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "* \n#+begin_ende\n(clear-tools)\n#+end_ende\nPRIVATE_USER_INPUT\n"
                  "* Named question\nPRIVATE_NAMED_INPUT\n")
          (ende-test--chat-goto "* ")
          (setq root (ende-ask ende-test--dashboard-profile))
          (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
          (setq child
                (ende-job-publish-child
                 root (list 'agent :profile ende-test--dashboard-profile
                            :title title
                            :instruction '(:task "PRIVATE_CHILD_INPUT")
                            :prepare #'ende-agent-private-target)
                 (ende-job-next-child-path root)))
          (ende-test--chat-goto "* Named question")
          (should (equal (ende-job-title (ende-ask ende-test--dashboard-profile))
                         "Named question"))
          (should (equal (ende-job-title root) "tbd."))
          (should (equal (ende-job-title child) title))
          (puthash (ende-job-id root) 'expanded ende-queue-ui--folds)
          (setq dashboard (ende-queue-open))
          (dotimes (pass 2)
            (when (= pass 1)
              (ende--job-settle child 'completed "done")
              (ende--job-settle root 'completed "done"))
            (with-current-buffer dashboard
              (ende-queue-ui--render)
              (let ((text (buffer-string)))
                (should (string-match-p (regexp-quote (concat "└─ " title)) text))
                (should (string-match-p "Named question" text))
                (should-not (string-match-p "PRIVATE_\\|begin_ende" text))))))
      (ende-test--dashboard-reset))))

(ert-deftest ende-test/dashboard-owns-its-buffer-without-taking-over-names ()
  (save-window-excursion
    (ende-test--dashboard-reset)
    (let ((unrelated (get-buffer-create ende-queue-ui-buffer-name)) dashboard timers)
      (unwind-protect
          (progn
            (with-current-buffer unrelated
              (text-mode)
              (insert "Unrelated contents"))
            (setq dashboard (ende-queue-open))
            (should-not (eq dashboard unrelated))
            (should (eq (ende-queue-open) dashboard))
            (with-current-buffer unrelated
              (should (eq major-mode 'text-mode))
              (should (equal (buffer-string) "Unrelated contents")))
            (with-current-buffer dashboard
              (should ende-queue-ui--owned-buffer)
              (ende-queue-ui--schedule-refresh)
              (setq timers (list ende-queue-ui--refresh-timer ende-queue-ui--clock-timer))
              (should (cl-every #'timerp timers)))
            (kill-buffer dashboard)
            (should-not ende-queue-ui--buffer)
            (dolist (timer timers)
              (should-not (memq timer timer-list)))
            (should (buffer-live-p unrelated)))
        (ende-test--dashboard-reset)
        (kill-buffer unrelated)))))

(ert-deftest ende-test/dashboard-retained-work-and-hooks-survive-two-reloads ()
  (save-window-excursion
    (ende-test--dashboard-reset)
    (let ((ende--queue-suspended t) root child work other-work execution
          transcript other-transcript dashboard source)
      (unwind-protect
          (with-temp-buffer
            (setq source (current-buffer))
            (insert "never erase this source")
            (setq root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
            (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
            (setq child (ende-test--dashboard-child root "Retained work")
                  execution (ende-job-owned-buffer child)
                  transcript (ende-job-ensure-transcript child))
            (let ((call '(:id "activity" :name "about_thinking"
                             :arguments "{\"title\":\"Checking\",\"status\":\"Reading\"}")))
              (ende-transcript-accept
               transcript '(:content "{\"title\":\"Outcome\",\"text\":\"Retained reply\"}")
               (list call))
              (ende-transcript-tool-result transcript call "{\"ok\":true,\"result\":{\"accepted\":true}}"))
            (should-not (ende-job-work-buffer child))
            (setq work (ende-work-buffer-open child))
            (set-window-buffer (selected-window) work)
            (dotimes (_ 2)
              (with-current-buffer work
                (when (timerp ende-work-buffer--refresh-timer)
                  (cancel-timer ende-work-buffer--refresh-timer)))
              (ende-work-buffer--refresh work))
            (ende--job-settle root 'cancelled)
            (should-not (buffer-live-p execution))
            (should-not (ende-job-target child))
            (should (buffer-live-p work))
            (setq dashboard (ende-queue-open))
            (setq other-work (ende-work-buffer-open root)
                  other-transcript (ende-job-transcript root))
            (set-window-buffer (selected-window) other-work)
            (with-current-buffer other-work (ende-work-buffer--schedule-refresh))
            (set-window-buffer (selected-window) work)
            (with-current-buffer work (ende-work-buffer--schedule-refresh))
            (dotimes (pass 2)
              (with-current-buffer work (call-interactively (key-binding (kbd "s"))))
              (let ((old-work work)
                    (old-other-work other-work)
                    (stream (buffer-local-value 'ende-work-buffer--stream-buffer work))
                    (generation ende-render-generation)
                    (timer (buffer-local-value 'ende-work-buffer--refresh-timer work))
                    (other-timer (buffer-local-value 'ende-work-buffer--refresh-timer other-work)))
                (should (buffer-live-p stream))
                (should (timerp timer))
                (should (memq timer timer-list))
                (should (timerp other-timer))
                (should (memq other-timer timer-list))
                (define-key ende-work-buffer-mode-map (kbd "s") nil)
                (ende-reload)
                (should-not (buffer-live-p old-work))
                (should-not (buffer-live-p old-other-work))
                (should-not (buffer-live-p stream))
                (should-not (eq generation ende-render-generation))
                (should-not (memq timer timer-list))
                (should-not (memq other-timer timer-list))
                (should-not (ende-job-work-buffer child))
                (should-not (ende-job-work-buffer root))
                (should-not (gethash transcript ende-work-buffer--viewers))
                (should-not (gethash other-transcript ende-work-buffer--viewers))
                (should (eq transcript (ende-job-transcript child)))
                (should (eq other-transcript (ende-job-transcript root)))
                (should (eq child (ende-queue-retained-job-by-id (ende-job-id child))))
                (should (eq root (ende-queue-retained-job-by-id (ende-job-id root))))
                (should (eq (ende-queue-open) dashboard))
                (with-current-buffer dashboard
                  (ende-queue-ui--render)
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id root))))
                  (unless (ende-queue-ui--expanded-p root) (ende-queue-ui-toggle-entry))
                  (goto-char (ende-queue-ui--position-for-key (cons 'job (ende-job-id child))))
                  (should (eq (key-binding (kbd "w")) #'ende-queue-ui-visit-agent-work))
                  (setq work (call-interactively (key-binding (kbd "w")))))
                (should-not (eq work old-work))
                (should (eq (window-buffer (selected-window)) work))
                (should (eq work (ende-job-work-buffer child)))
                (with-current-buffer work
                  (should (eq (key-binding (kbd "s")) #'ende-work-buffer-toggle-stream))
                  (should buffer-read-only)
                  (should (timerp ende-work-buffer--refresh-timer))
                  (cancel-timer ende-work-buffer--refresh-timer)
                  (should (= (cl-count #'ende-work-buffer--window-change
                                      window-buffer-change-functions) 1)))
                (dotimes (_ 2)
                  (with-current-buffer work
                    (when (timerp ende-work-buffer--refresh-timer)
                      (cancel-timer ende-work-buffer--refresh-timer)))
                  (ende-work-buffer--refresh work))
                (with-current-buffer work
                  (should (string-match-p "Retained work" (buffer-string)))
                  (should (string-search "about_thinking --> Activity accepted" (buffer-string)))
                  (should (string-search "Outcome\n\nRetained reply" (buffer-string)))
                  (maphash (lambda (_id cached)
                             (should (eq (caar cached) ende-render-generation)))
                           ende-work-buffer--render-cache))
                (with-current-buffer dashboard
                  (should (eq (key-binding (kbd "i")) #'ende-queue-ui-inject-guidance))
                  (should (eq (key-binding (kbd "v")) #'ende-queue-ui-voice-guidance))
                  (should (eq (key-binding (kbd "d")) #'ende-queue-ui-diagnostics)))
                (dolist (observer '(ende-chat--release-recovery ende-chat--job-event
                                     ende-queue-ui--job-event))
                  (should (= (cl-count observer ende-job-event-functions) 1)))
                (dolist (observer '(ende-agent--work-event ende-chat--dispose-staging-buffer))
                  (should-not (memq observer ende-job-event-functions)))
                (should (= (cl-count #'ende-queue-ui--queue-event ende-queue-event-functions) 1))
                (should (= (cl-count #'ende-work-buffer--transcript-change
                                    ende-transcript-change-functions) 1))
                (should (buffer-live-p source))
                (with-current-buffer source (should (equal (buffer-string) "never erase this source")))
                ;; Leave visible and hidden viewers with real pending timers.
                (ende-transcript-append transcript 'progress (format "Reload %d" (1+ pass))
                                        '(:title "Retained activity"))
                (setq other-work (ende-work-buffer-open root))
                (should-not (eq other-work old-other-work))
                (set-window-buffer (selected-window) other-work)
                (with-current-buffer other-work (ende-work-buffer--schedule-refresh))
                (set-window-buffer (selected-window) work)))
            (with-current-buffer work (call-interactively (key-binding (kbd "s"))))
            (let ((stream (buffer-local-value 'ende-work-buffer--stream-buffer work)))
              (kill-buffer work)
              (should-not (buffer-live-p stream)))
            (should-not (ende-job-work-buffer child))
            (should (eq transcript (ende-job-transcript child)))
            (should (eq child (ende-queue-retained-job-by-id (ende-job-id child))))
            (with-current-buffer dashboard
              (let ((recreated (ende-queue-ui-visit-agent-work)))
                (should (buffer-live-p recreated))
                (should-not (eq recreated work))
                (should (eq recreated (ende-job-work-buffer child)))
                (should (buffer-local-value 'buffer-read-only recreated))
                (with-current-buffer recreated
                  (should (timerp ende-work-buffer--refresh-timer))
                  (cancel-timer ende-work-buffer--refresh-timer))
                (ende-work-buffer--refresh recreated)
                (should (string-match-p "Retained work" (with-current-buffer recreated (buffer-string))))))
            (let ((files (ende-reload--files
                          (file-name-directory (locate-library "ende.el")))))
              (should (member "ende-queue-source.el" files))
              (should (< (cl-position "ende-render.el" files :test #'equal)
                         (cl-position "ende-work-buffer.el" files :test #'equal)))))
        (ende-test--dashboard-reset)))))

(ert-deftest ende-test/dashboard-forgets-evicted-ids-even-while-hidden ()
  (save-window-excursion
    (ende-test--dashboard-reset)
    (let ((ende--queue-suspended t) (ende-queue-finished-limit 0)
          root child work execution dashboard terminal-events)
      (unwind-protect
          (with-temp-buffer
            (insert "source stays alive")
            (setq root (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
            (setf (ende-job-family-policy-frozen-p (ende-job-family root)) t)
            (setq child (ende-test--dashboard-child root "Child")
                  execution (ende-job-owned-buffer child)
                  work (ende-work-buffer-open child)
                  dashboard (ende-queue-open))
            (ende-job-ensure-transcript root)
            (puthash (ende-job-id root) 'expanded ende-queue-ui--folds)
            (puthash (ende-job-id child) t ende-queue-ui--marked-ids)
            (with-current-buffer dashboard
              (ende-queue-ui--render)
              (set-window-buffer (selected-window) (get-buffer-create " *hidden-dashboard*")))
            (let ((ende-job-event-functions
                   (cons (lambda (_job event)
                           (when (eq (plist-get event :type) :settled)
                             (should (buffer-live-p work))
                             (push t terminal-events))) ende-job-event-functions)))
              (ende--job-settle root 'cancelled))
            (should (= (length terminal-events) 2))
            (should-not (buffer-live-p work))
            (should-not (buffer-live-p execution))
            (should-not (ende-job-transcript root))
            (should-not (ende-job-transcript child))
            (should-not (gethash (ende-job-id root) ende-queue-ui--folds))
            (should-not (gethash (ende-job-id child) ende-queue-ui--marked-ids))
            (with-current-buffer dashboard
              (should-error (ende-queue-ui--current-job) :type 'user-error)))
        (ende-test--dashboard-reset)
        (when-let* ((hidden (get-buffer " *hidden-dashboard*"))) (kill-buffer hidden))))))

(provide 'ende-queue-dashboard-test)

;;; ende-queue-dashboard-test.el ends here
