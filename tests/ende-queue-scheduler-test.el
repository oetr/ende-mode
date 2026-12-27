;;; ende-queue-scheduler-test.el --- Scheduler control behavior -*- lexical-binding: t; -*-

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

;; Deterministic coverage for queue mutations and scheduler readiness.

;;; Code:

(require 'ert)
(require 'ende-test-helpers)

(ert-deftest ende-test/yielded-scheduler-revalidates-before-continuing ()
  (ende-test--reset)
  (let* ((ende-queue-paused t)
         (started nil)
         (ende--job-handlers
          (list (cons 'insert (lambda (job)
                                (setq started (append started (list job)))
                                (ende-job-finish job))))))
    (unwind-protect
        (with-temp-buffer
          (dotimes (_ 40)
            (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile)))
          (ende-queue-resume)
          (let* ((timer ende--dispatch-timer)
                 (count (length started))
                 (waiting (ende-queued-jobs))
                 (cancelled (car waiting))
                 (moved (nth 2 waiting)))
            (should (timerp timer))
            (ende-process-next)
            (should (eq timer ende--dispatch-timer))
            (should (= count (length started)))
            (ende-queue-pause)
            (ende-queue-cancel-ids (list (ende-job-id cancelled)))
            (ende-queue-move (ende-job-id moved) -1)
            (ende-test--wait-for (lambda () (not ende--dispatch-timer)))
            (should (= count (length started)))
            (let ((ende--queue-suspended t))
              (ende-queue-resume)
              (should (= count (length started))))
            (ende-process-next)
            (should (eq (nth count started) moved))
            (should-not (memq cancelled started))
            (let ((generation ende--dispatch-generation)
                  (fallback ende--dispatch-fallback))
              (should (memq fallback timer-list))
              (ende-test--reset)
              (should-not ende--dispatch-timer)
              (should-not (memq fallback timer-list))
              (let ((fresh (let ((ende--queue-suspended t))
                             (ende-enqueue (ende-test--dashboard-request
                                            ende-test--dashboard-profile)))))
                (ende--continue-dispatch generation)
                (should (eq (ende-job-state fresh) 'queued))))))
      (ende-test--reset))))

(ert-deftest ende-test/yielded-scheduler-recovers-with-and-without-new-work ()
  (ende-test--reset)
  (let* ((ende-queue-paused t)
         started threads
         (ende--job-handlers
          (list (cons 'insert (lambda (job)
                                (push job started)
                                (cl-pushnew (current-thread) threads)
                                (ende-job-finish job))))))
    (unwind-protect
        (with-temp-buffer
          (cl-flet ((enqueue ()
                      (ende-enqueue (ende-test--dashboard-request ende-test--dashboard-profile))))
            (let ((jobs (cl-loop repeat 40 collect (enqueue))))
              (ende-queue-resume)
              (let ((generation ende--dispatch-generation)
                    (next (car (ende-queued-jobs))))
                (should (memq ende--dispatch-timer timer-list))
                (cancel-timer ende--dispatch-timer)
                (setq jobs (nconc jobs (list (enqueue))))
                (should (eq (ende-job-state next) 'completed))
                (should (eq (ende-job-state (car (last jobs))) 'queued))
                ;; Lose the replacement too.  A late callback from the first
                ;; turn must not consume the new turn's continuation.
                (let ((timer ende--dispatch-timer) (count (length started)))
                  (should (memq timer timer-list))
                  (cancel-timer timer)
                  (ende--continue-dispatch generation)
                  (should (eq timer ende--dispatch-timer))
                  (should (= count (length started)))))
              (ende-test--wait-for (lambda () (not (or ende--dispatch-timer (ende-queued-jobs))))
                                   :timeout 3 :description "automatic scheduler recovery")
              (should (equal (nreverse started) jobs))
              (should (equal threads (list main-thread))))))
      (ende-test--reset))))

(ert-deftest ende-test/queue-readiness-is-pure-and-respects-provider-order ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm nil t)))
    (ende-test--with-buffer "base"
			    (ende-queue-pause)
			    (let* ((first (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   (second (ende-enqueue
					    (ende-test--dashboard-request
					     ende-test--dashboard-profile)))
				   (entries (ende-queue-entries))
				   (explanation-one (ende-job-explanation first))
				   (explanation-two (ende-job-explanation second)))
			      (should (plist-get explanation-one :ready))
			      (should-not (plist-get explanation-two :ready))
			      (should (eq (plist-get (car (plist-get explanation-two :blockers)) :kind)
					  'behind))
			      (should (eq (ende-job-id
					   (plist-get (car (plist-get explanation-two :blockers)) :job))
					  (ende-job-id first)))
			      (ende-queue-status)
			      (should (equal entries (ende-queue-entries)))
			      (should-not ende--active-jobs)
			      (should (= (length ende-test--calls) 0))))))

(ert-deftest ende-test/queued-targeted-cancel-does-not-start-neighbor ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm nil t)))
    (ende-test--with-buffer "base"
			    (ende-queue-pause)
			    (let* ((cancelled (ende-enqueue
					       (ende-test--dashboard-request
						ende-test--dashboard-profile)))
				   (remaining (ende-enqueue
					       (ende-test--dashboard-request
						ende-test--dashboard-profile))))
			      (ende-queue-cancel-ids (list (ende-job-id cancelled)))
			      (should (eq (ende-job-state cancelled) 'cancelled))
			      (should (eq (ende-job-state remaining) 'queued))
			      (should (equal (ende-queued-jobs) (list remaining)))
			      (should (= (length ende-test--calls) 0))))))

(ert-deftest ende-test/targeted-batch-cancel-invalidates-before-callbacks ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(" A" " B" " C") t)))
    (ende-test--with-buffer "base"
			    (let* ((first (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   (second (ende-enqueue
					    (ende-test--dashboard-request
					     ende-test--dashboard-profile)))
				   (third (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   callback-call-count)
			      (ende-job-cancellation-set
			       first
			       (lambda ()
				 (ende-job-finish second "late sibling completion")
				 (ende-job-finish third "late unrelated completion")
				 (ende-process-next)
				 (setq callback-call-count (length ende-test--calls))))
			      (ende-queue-cancel-ids (list (ende-job-id first) (ende-job-id second)))
			      (should (eq (ende-job-state first) 'cancelled))
			      (should (eq (ende-job-state second) 'cancelled))
			      (should (eq (ende-job-state third) 'running))
			      (should (= callback-call-count 1))
			      (should (= (length ende-test--calls) 2))
			      (should (equal ende--source-buffer-jobs (list third)))
			      (ende-test--complete-call (car ende-test--calls))
			      (should (eq (ende-job-state third) 'running))
			      (ende-test--complete-call (nth 1 ende-test--calls))
			      (should (eq (ende-job-state third) 'completed))))))

(ert-deftest ende-test/fences-follow-queue-position-across-multiple-moves ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm nil t)))
    (ende-test--with-buffer "base"
			    (ende-queue-pause)
			    (let* ((first (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   (second (ende-enqueue
					    (ende-test--dashboard-request
					     ende-test--dashboard-profile)))
				   (fence-one (ende-fence-all))
				   (third (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   (fence-two (ende-fence-all)))
			      (should (eq (car (ende-queue-entries)) first))
			      (should (eq (nth 2 (ende-queue-entries)) fence-one))
			      (should (memq third (ende-queue-fence-jobs fence-two)))
			      ;; Moving across F1 makes THIRD a predecessor of F1, then moving back
			      ;; removes that membership without changing either job's stable ID.
			      (ende-queue-move (ende-job-id third) -1)
			      (should (eq (nth 2 (ende-queue-entries)) third))
			      (should (memq third (ende-queue-fence-jobs fence-one)))
			      (ende-queue-move (ende-job-id third) 1)
			      (should-not (memq third (ende-queue-fence-jobs fence-one)))
			      (should (memq third (ende-queue-fence-jobs fence-two)))
			      (should (eq (plist-get (car (plist-get
							   (ende-job-explanation third) :blockers))
						     :fence)
					  fence-one))
			      (ende-queue-move (ende-job-id third) 1)
			      (should (equal (plist-get (ende-job-explanation third) :blockers)
					     (list (list :kind 'fence :fence fence-one)
						   (list :kind 'fence :fence fence-two)
						   (list :kind 'behind :job first))))
			      (should (equal (mapcar #'ende-job-id
						     (ende-queue-fence-unfinished-predecessors fence-one))
					     (list (ende-job-id first) (ende-job-id second))))))))

(ert-deftest ende-test/reordered-inserts-advance-older-queued-anchor ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(" B" " A") t)))
    (ende-test--with-buffer "base"
			    (ende-queue-pause)
			    (let* ((first (ende-enqueue
					   (ende-test--dashboard-request
					    ende-test--dashboard-profile)))
				   (second (ende-enqueue
					    (ende-test--dashboard-request
					     ende-test--dashboard-profile))))
			      (ende-queue-move (ende-job-id second) -1)
			      (ende-queue-resume)
			      (should (eq (ende-job-state second) 'running))
			      (ende-test--complete-call (car ende-test--calls))
			      (should (eq (ende-job-state first) 'running))
			      (ende-test--complete-call (nth 1 ende-test--calls))
			      (should (equal (buffer-string) "base B A"))))))

(ert-deftest ende-test/moving-before-global-fence-starts-and-remains-predecessor ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(" A" " C" " D") t))
        (local-profile '(:name local :model "local" :max-concurrency 2
                               :parallel t)))
    (ende-test--with-buffer "base"
			    (let* ((active (ende-enqueue
					    (ende-test--dashboard-request
					     ende-test--dashboard-profile)))
				   (fence (ende-fence-all))
				   (moved (ende-enqueue
					   (ende-test--dashboard-request local-profile)))
				   (blocked nil))
			      (should (eq (ende-job-state active) 'running))
			      (should (eq (ende-job-state moved) 'queued))
			      (ende-queue-move (ende-job-id moved) -1)
			      (should (eq (ende-job-state moved) 'running))
			      (should (memq moved (ende-queue-fence-jobs fence)))
			      (setq blocked
				    (ende-enqueue
				     (ende-test--dashboard-request ende-test--dashboard-profile)))
			      (should (eq (ende-job-state blocked) 'queued))
			      (ende-test--complete-call (nth 1 ende-test--calls))
			      (should (memq fence (ende-queue-fences)))
			      (should (eq (ende-job-state blocked) 'queued))
			      (ende-test--complete-call (car ende-test--calls))
			      (should-not (memq fence (ende-queue-fences)))
			      (should (eq (ende-job-state blocked) 'running))))))

(ert-deftest ende-test/provider-fence-is-scoped-and-policy-is-job-local ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(" R" " L" " Q") t))
        (local-profile '(:name local :model "local" :max-concurrency 2
                               :parallel t))
        (default-profile '(:name remote :model "remote" :max-concurrency 2
				 :parallel nil)))
    (ende-test--with-buffer "base"
			    (let* ((remote (ende-enqueue
					    (ende-test--dashboard-request default-profile)))
				   (fence (ende-fence-provider 'remote))
				   (remote-waiter (ende-enqueue
						   (ende-test--dashboard-request default-profile)))
				   (local (ende-enqueue
					   (ende-test--dashboard-request local-profile))))
			      (should (eq (ende-job-state remote) 'running))
			      (should (eq (ende-job-state remote-waiter) 'queued))
			      (should (eq (ende-job-state local) 'running))
			      (should (eq (plist-get (car (plist-get
							   (ende-job-explanation remote-waiter)
							   :blockers)) :fence)
					  fence))
			      (should (eq (plist-get (ende-job-explanation local) :ready) t))
			      (should (plist-get (ende-job-explanation remote-waiter) :blockers))))))

(ert-deftest ende-test/policy-batches-respect-fences-and-queued-only-rule ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '(" A" " B" " C") t))
        (profile '(:name remote :model "remote" :max-concurrency 2
			 :parallel nil)))
    (ende-test--with-buffer "base"
			    (ende-queue-pause)
			    (let* ((first (ende-enqueue (ende-test--dashboard-request profile)))
				   (second (ende-enqueue (ende-test--dashboard-request profile)))
				   (fence (ende-fence-all))
				   (third (ende-enqueue (ende-test--dashboard-request profile))))
			      (ende-queue-change-policy (list (ende-job-id first)) 'parallel)
			      (should (eq (plist-get (ende-job-profile first) :parallel) t))
			      (should-not (plist-get profile :parallel))
			      (should (eq (plist-get (ende-job-profile second) :parallel) nil))
			      (ende-queue-change-policy (list (ende-job-id third)) 'parallel)
			      (should (eq (plist-get (car (plist-get
							   (ende-job-explanation third) :blockers))
						     :fence)
					  fence))
			      (should (= (length ende-test--calls) 0))
			      (ende-queue-resume)
			      (should (eq (ende-job-state first) 'running))
			      (should-error (ende-queue-change-policy
					     (list (ende-job-id first)) 'sequential)
					    :type 'user-error)
			      (should-error (ende-queue-change-policy
					     (list (ende-job-id first) (ende-job-id second)) 'parallel)
					    :type 'user-error)
			      (should-not (plist-get (ende-job-profile second) :parallel))
			      (should (eq (ende-job-state third) 'queued))))))

(provide 'ende-queue-scheduler-test)

;;; ende-queue-scheduler-test.el ends here
