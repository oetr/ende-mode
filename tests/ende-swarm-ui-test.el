;;; ende-swarm-ui-test.el --- Swarm dashboard tests -*- lexical-binding: t; -*-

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

;; Exercise the swarm and global dashboards side by side.

;;; Code:

(require 'ende-chat-test-helpers)
(require 'ende-queue-ui)

(defun ende-test--swarm-child (root title)
  "Publish a tester with TITLE in ROOT's swarm."
  (ende-job-publish-child
   root (list 'agent :profile '(:name alternate :auth-method none :model "test"
                                :api anthropic-messages :url "https://remote.test/v1/messages")
              :title title :prepare #'ende-agent-private-target
              :instruction '(:role tester :task "PRIVATE_TASK"))
   (ende-job-next-child-path root)))

(cl-defmacro ende-test--with-swarm-dashboard ((root child) &body body)
  "Run BODY with a suspended queue and a swarm containing ROOT and CHILD."
  (declare (indent 1) (debug ((symbolp symbolp) body)))
  `(save-window-excursion
     (ende-test--reset)
     (delete-other-windows)
     (unwind-protect
         (with-temp-buffer
           (org-mode)
           (insert "* Project goal\nPRIVATE_PROMPT\n")
           (goto-char (point-min))
           (let* ((ende--queue-suspended t)
                  (,root (ende-ask (append ende-test--dashboard-profile '(:swarm t))))
                  (,child (progn
                            (setf (ende-job-family-policy-frozen-p (ende-job-family ,root)) t)
                            (ende-test--swarm-child ,root "Check fixtures"))))
             ,@body))
       (dolist (buffer (list ende-queue-ui--buffer ende-queue-ui--swarm-buffer))
         (when (buffer-live-p buffer) (kill-buffer buffer)))
       (ende-test--reset))))

(ert-deftest ende-test/swarm-dashboard-controls-only-the-selected-family ()
  (ende-test--with-swarm-dashboard (root child)
    (let* ((ordinary (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
           (queue (ende-queue-open)))
      (should (= (length (ende-queue-ui--entry-positions)) 3))
      (ende-queue-ui-toggle-entry)
      (ende-queue-ui-next-job)
      (should (eq ordinary (ende-queue-ui--current-job)))
      (ende-queue-ui-mark)
      (let ((swarm (ende-swarm-open)))
        (should-not (eq swarm queue))
        (should (= (length (ende-queue-ui--entry-positions)) 2))
        (should (eq root (ende-queue-ui--current-job)))
        (ende-queue-ui-next-job)
        (should (eq child (ende-queue-ui--current-job)))
        (call-interactively (key-binding (kbd "P")))
        (should (gethash :paused (ende-job-swarm root)))
        (should-not ende-queue-paused)
        (should (string-search "PAUSED" (buffer-string)))
        (call-interactively (key-binding (kbd "R")))
        (should-not (gethash :paused (ende-job-swarm root)))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Check scope")))
          (call-interactively (key-binding (kbd "i"))))
        (should (equal (ende-job-pending-guidance child) '("Check scope")))
        (save-window-excursion
          (should (eq (call-interactively (key-binding (kbd "w"))) (ende-job-work-buffer child))))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (call-interactively (key-binding (kbd "k")))
          (should (eq 'cancelled (ende-job-state child)))
          (should (ende-job-live-p root))
          (call-interactively (key-binding (kbd "K"))))
        (should (eq 'cancelled (ende-job-state root)))
        (should (ende-job-live-p ordinary))
        (ende-queue-ui--render)
        (should (string-search "Finished (1)" (buffer-string)))
        (should-error (call-interactively (key-binding (kbd "P"))) :type 'user-error)
        (should (eq queue (ende-queue-open)))
        (should (eq ordinary (ende-queue-ui--current-job)))
        (should (gethash (ende-job-id ordinary) ende-queue-ui--marked-ids))))))

(ert-deftest ende-test/swarm-dashboard-work-returns-to-active-or-visible-swarm ()
  (ende-test--with-swarm-dashboard (root child)
    (let ((swarm (ende-swarm-open)))
      (ende-queue-ui-next-job)
      (call-interactively (key-binding (kbd "w")))
      (should (eq (current-buffer) (ende-job-work-buffer child)))
      (kill-buffer swarm)
      (ende-queue-cancel-ids (list (ende-job-id child)))
      (should (ende-job-live-p root))
      (call-interactively (key-binding (kbd "q")))
      (should (eq (current-buffer) ende-queue-ui--swarm-buffer))
      (should-not (buffer-live-p ende-queue-ui--buffer))
      (setq swarm (current-buffer))
      (call-interactively (key-binding (kbd "w")))
      (should (get-buffer-window swarm))
      (ende-queue-cancel-ids (list (ende-job-id root)))
      (call-interactively (key-binding (kbd "q")))
      (should (eq (current-buffer) swarm))
      (should-not (buffer-live-p ende-queue-ui--buffer)))))

(ert-deftest ende-test/swarm-dashboard-orders-live-then-newest-and-aligns-times ()
  (ende-test--with-swarm-dashboard (root child)
    (let ((done (ende-test--swarm-child root "Done"))
          (latest (ende-test--swarm-child root "Newest live"))
          (cancelled (ende-test--swarm-child root "Cancelled")))
      (ende--job-settle done 'completed "done")
      (ende-queue-cancel-ids (list (ende-job-id cancelled)))
      (setf (ende-job-enqueued-at root) 0 (ende-job-enqueued-at child) 3655)
      (ende-swarm-open)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 3662)))
        (ende-queue-ui--render))
      (should (equal (mapcar (lambda (pos) (goto-char pos) (ende-queue-ui--current-job))
                             (ende-queue-ui--entry-positions))
                     (list root latest child cancelled done)))
      (goto-char (point-min))
      (re-search-forward "^  Role +ID +Elapsed")
      (let ((end (current-column)))
        (should (get-text-property (1- (point)) 'face))
        (re-search-forward "^  Main +[0-9]+ +1h01m02s")
        (should (= (current-column) end))
        (re-search-forward "^    tester +[0-9]+ +7s")
        (should (= (current-column) end))))))

(ert-deftest ende-test/swarm-dashboard-folds-whole-finished-families ()
  (ende-test--with-swarm-dashboard (root child)
    (let ((goal (concat (make-string 210 ?x) " full goal")))
      (rename-buffer "swarm-source.org" t)
      (puthash :board (list :goal goal) (ende-job-swarm root))
      (ende-swarm-post root "Message from #2: Retained note.")
      (ende-swarm-open)
      (should-not truncate-lines)
      (should (string-search (format "Swarm #%d  swarm-source.org  %s" (ende-job-id root) goal)
                             (buffer-string)))
      (ende-queue-ui-next-job)
      (should (eq (ende-queue-ui--current-job) child))
      (ende--job-settle child 'completed "done")
      (ende--job-settle root 'completed "done")
      (ende-queue-ui--clock (current-buffer))
      (should (eq (ende-queue-ui--current-job) root))
      (should (string-search (format "\n\nFinished (1)\nSwarm #%d (ok)  swarm-source.org  %s"
                                     (ende-job-id root) goal) (buffer-string)))
      (should-not (string-search "Elapsed" (buffer-string)))
      (search-forward "full goal")
      (should (eq (get-text-property (1- (point)) 'face) 'italic))
      (call-interactively (key-binding (kbd "TAB")))
      (should (string-search "Check fixtures" (buffer-string)))
      (ende-queue-ui--clock (current-buffer))
      (should (looking-back "full goal" (line-beginning-position)))
      (should-not (string-search "Retained note." (buffer-string)))
      (search-forward "Tasks:")
      (call-interactively (key-binding (kbd "TAB")))
      (should (string-search "Retained note." (buffer-string)))
      (search-backward "full goal")
      (call-interactively (key-binding (kbd "TAB")))
      (should-not (string-search "Elapsed" (buffer-string))))))

(ert-deftest ende-test/swarm-dashboard-tasks-show-full-events-without-consuming-mail ()
  (ende-test--with-swarm-dashboard (root child)
    (let* ((body (concat (make-string 220 ?a) " at 3.14. Next sentence!\nLast line"))
           (first (format "Message from #%d: %s" (ende-job-id child) body)))
      (ende-swarm-post root first)
      (should (string-search first (ende-swarm-events root)))
      (dotimes (i 8) (ende-swarm-post child (format "Message from #1: Note %d." i)))
      (ende-swarm-post root "#2 completed: Check fixtures. Retrieve with agent_result.")
      (ende-swarm-open)
      (should-not (string-search "Next sentence" (buffer-string)))
      (search-backward "Tasks:")
      (call-interactively (key-binding (kbd "TAB")))
      (should (looking-at "Tasks:"))
      (search-forward "    E10 #2 completed:\n      Check fixtures.\n      Retrieve with agent_result.")
      (dotimes (i 8) (search-forward (format "      Note %d." (- 7 i))))
      (search-forward (format "    E1 Message from #%d:\n      %s at 3.14.\n      Next sentence!\n      Last line"
                              (ende-job-id child) (make-string 220 ?a)))
      (should (string-search "E10 #2 completed: Check fixtures. Retrieve with agent_result."
                             (ende-swarm-events root)))
      (should-not (ende-swarm-events root))
      (ende-swarm-post root "Another update.")
      (ende-queue-ui--clock (current-buffer))
      (should (looking-back "Last line" (line-beginning-position)))
      (should (string-search "Another update." (buffer-string)))
      (search-backward "Tasks:")
      (call-interactively (key-binding (kbd "TAB")))
      (should-not (string-search "Last line" (buffer-string)))
      (should (string-search "Check fixtures" (buffer-string))))))

(ert-deftest ende-test/swarm-dashboard-navigates-lines-across-refreshes ()
  (ende-test--with-swarm-dashboard (root child)
    (ende-swarm-post root "Message from #2: First sentence. Second sentence.")
    (let ((swarm (ende-swarm-open))
          (line-move-visual nil))
      (search-backward "Tasks:")
      (call-interactively (key-binding (kbd "TAB")))
      (search-forward "  Main")
      (call-interactively (key-binding (kbd "C-p")))
      (ende-swarm-post child "Another update.")
      (ende-queue-ui--clock swarm)
      (should (looking-back "  Role" (line-beginning-position)))
      (should-error (ende-queue-ui--current-job) :type 'user-error)
      (call-interactively (key-binding (kbd "p")))
      (should (looking-at "Second sentence"))
      (should-error (ende-queue-ui--current-job) :type 'user-error)
      (call-interactively (key-binding (kbd "n")))
      (should (looking-back "  Role" (line-beginning-position)))
      (call-interactively (key-binding (kbd "C-n")))
      (should (eq (ende-queue-ui--current-job) root))
      (search-forward "Finished")
      (ende-swarm-post root "One more update.")
      (ende-queue-ui--clock swarm)
      (should (looking-back "Finished" (line-beginning-position))))))

(ert-deftest ende-test/swarm-dashboard-coalesces-updates-and-displays-reported-usage ()
  (ende-test--with-swarm-dashboard (root child)
    (let* ((state (ende-job-swarm root))
           (queue (ende-queue-open))
           (swarm (ende-swarm-open)))
      (delete-other-windows)
      (set-window-buffer (split-window-below) queue)
      (ende-queue-ui-next-job)
      (dolist (buffer (list queue swarm))
        (with-current-buffer buffer (cancel-timer ende-queue-ui--clock-timer)))
      (puthash :board '(:goal "Improve coverage") state)
      (puthash :summary "Swarm active: 1/2 resolved, 1 running, 0 delivered, 0 blocked" state)
      (puthash :integration "v3 passed" state)
      (ende-job-emit-event root '(:type :usage :usage (:prompt_tokens 4000 :prompt_tokens_details (:cached_tokens 3000))))
      (let ((timer ende-queue-ui--refresh-timer))
        (should (timerp timer))
        (ende-job-emit-event child '(:type :usage :usage (:input_tokens 10 :cache_read_input_tokens 80
                                                         :cache_creation_input_tokens 10)))
        (should (eq timer ende-queue-ui--refresh-timer)))
      (ende-test--wait-for
       (lambda () (and (string-search "75.0%" (buffer-string))
                       (with-current-buffer queue (string-search "4,000" (buffer-string)))))
       :timeout 2 :description "both dashboard refresh callbacks")
      (should (eq child (ende-queue-ui--current-job)))
      (should-not ende-queue-ui--refresh-timer)
      (let ((text (buffer-string)))
        (should (string-match-p "Input +Cache +Idle +Task" text))
        (should (string-match-p "Main .*4,000 +75\\.0%" text))
        (should (string-match-p "tester .*100 +80\\.0% .*Check fixtures" text))
        (should-not (string-search "PRIVATE_" text))
        (should (string-search "Improve coverage" text))
        (should (string-search "Tasks: 1/2 resolved, 1 running, 0 delivered, 0 blocked, Integration: v3 passed" text)))
      (let ((times (make-hash-table :test #'eql)))
        (puthash (ende-job-id child) 100 times)
        (puthash :last-response times state))
      (ende-job-emit-event root '(:type :usage :usage (:prompt_tokens 0)))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 165)))
        (ende-queue-ui--render))
      (should (string-match-p "tester .*80\\.0% +1m05s" (buffer-string)))
      (should (string-match-p "Main .*0 +– +–" (buffer-string)))
      (let ((timer ende-queue-ui--refresh-timer))
        (should (timerp timer))
        (kill-buffer swarm)
        (should-not (memq timer timer-list))
        (should (buffer-live-p queue))))))

(provide 'ende-swarm-ui-test)
;;; ende-swarm-ui-test.el ends here
