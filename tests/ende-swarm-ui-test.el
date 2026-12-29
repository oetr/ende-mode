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
                            (ende-job-publish-child
                             ,root (list 'agent :profile ende-test--dashboard-profile
                                         :title "Check fixtures" :prepare #'ende-agent-private-target
                                         :instruction '(:role tester :task "PRIVATE_TASK"))
                             (ende-job-next-child-path ,root)))))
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

(provide 'ende-swarm-ui-test)
;;; ende-swarm-ui-test.el ends here
