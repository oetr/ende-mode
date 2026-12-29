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

(ert-deftest ende-swarm-queue-role-wait-does-not-hold-a-provider ()
  (ende-swarm-queue-test--with-jobs
    (let* ((a (ende-swarm-queue-test--root 'a 2))
           (gpu (ende-swarm-queue-test--child a 'gpu-tester))
           (b (ende-swarm-queue-test--root 'b 3))
           (waiting (ende-swarm-queue-test--child b 'gpu-tester))
           (sound (ende-swarm-queue-test--child b 'sound))
           (ordinary (ende-swarm-queue-test--root 'c 2 t))
           (legacy (ende-swarm-queue-test--child ordinary 'gpu-tester)))
      (should (cl-every #'ende-job-current-p (list a gpu b sound legacy)))
      (should (eq (ende-job-state waiting) 'queued))
      (should (equal (plist-get (ende-job-explanation waiting) :blockers)
                     (list (list :kind 'role :role 'gpu-tester :limit 1 :jobs (list gpu)))))
      (ende-queue-cancel-ids (list (ende-job-id a)))
      (should (eq (ende-job-state gpu) 'cancelled))
      (should (ende-job-current-p waiting))
      (let ((worker (ende-swarm-queue-test--child b 'worker)))
        (should (eq (plist-get (car (plist-get (ende-job-explanation worker) :blockers)) :kind)
                    'provider))
        (ende-job-finish waiting)
        (should (ende-job-current-p worker))))))

(ert-deftest ende-swarm-queue-serial-nested-waits-release-both-slots ()
  (ende-swarm-queue-test--with-jobs
    (let* ((ende-swarm-role-limits '((worker . 1)))
           (root (ende-swarm-queue-test--root 'a))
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
    (let* ((ende-swarm-role-limits '((worker . 1)))
           (a (ende-swarm-queue-test--root 'a 5))
           (b (ende-swarm-queue-test--root 'a 5))
           (running (ende-swarm-queue-test--child a 'worker))
           (older (ende-swarm-queue-test--child b 'worker))
           (fence (ende-fence-all))
           (later (ende-swarm-queue-test--root 'a 5))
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

(ert-deftest ende-swarm-queue-compaction-waits-for-role-without-polling ()
  (ende-swarm-queue-test--with-jobs
    (let* ((ende-agent-compaction-limit 1)
           (ende-swarm-role-limits '((worker . 1)))
           (root (ende-swarm-queue-test--root 'a 4))
           (busy (ende-swarm-queue-test--child root 'sound))
           (waiting (ende-swarm-queue-test--child root 'worker))
           (other (ende-swarm-queue-test--child root 'worker))
           starts)
      (ende-job-start-compaction busy #'ignore)
      (ende-job-start-compaction waiting (lambda () (push (current-thread) starts)))
      (ende-swarm-queue-test--idle)
      (should (ende-job-current-p other))
      (ende-job-finish busy)
      (should (eq (ende-job-state waiting) 'suspended))
      (should-not ende--dispatch-timer)
      (ende-job-finish other)
      (ende-test--wait-for (lambda () starts) :timeout 2)
      (should (equal starts (list main-thread)))
      (should (ende-job-current-p waiting))
      (ende-job-finish waiting)
      (should-not ende--compactions)
      (should-not ende--compaction-waiters))))

(provide 'ende-swarm-queue-test)

;;; ende-swarm-queue-test.el ends here
