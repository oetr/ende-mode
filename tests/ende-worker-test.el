;;; ende-worker-test.el --- Worker lifecycle tests -*- lexical-binding: t; -*-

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

;; Tests for worker lifecycles.

;;; Code:

(require 'ert)
(require 'bytecomp)
(require 'ende-worker)
(require 'ende-test-wait)
(require 'ende-test-storage)
(require 'ende-recorder)

(ert-deftest ende-worker/round-trip-keeps-the-event-loop-free ()
  :tags '(integration)
  (dolist (enabled '(nil t))
    (let* ((ende-dev-recording-enabled enabled)
           (load-path (cons "/tmp/ende-parent-only-load-path" load-path))
           tick done value failure cancel
           (timer (run-at-time 0 nil (lambda () (setq tick t)))))
      (unwind-protect
          (progn
            (setq cancel
                  (ende-worker-run
                   'cl-lib 'eval
                   '((progn (sleep-for 0.05)
                            (list (emacs-pid) (and (bound-and-true-p ende-dev-recording-enabled) ende-dev-database-file)
                                  case-fold-search "λ\nquoted \"text\"" (member "/tmp/ende-parent-only-load-path" load-path))))
                   '((case-fold-search . nil))
                   (lambda (result error) (setq value result failure error done t))))
            (should-not done)
            (ende-test--wait-for (lambda () done) :description "worker result callback")
            (should tick)
            (should-not failure)
            (should-not (= (car value) (emacs-pid)))
            (should (equal (cdr value) (list (and enabled ende-dev-database-file) nil "λ\nquoted \"text\"" nil))))
        (when cancel (funcall cancel))
        (cancel-timer timer)))))

(ert-deftest ende-worker/writer-leaves-pending-input-for-the-editor ()
  :tags '(integration)
  (let ((send (symbol-function 'process-send-string)) (main (current-thread))
        writing cancel reply interrupted)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (process text)
                     (unless (eq main (current-thread))
                       (setq writing t)
                       (ende-test--wait-for (lambda () quit-flag) :timeout 3))
                     (funcall send process text))))
          (setq cancel (ende-worker-run 'cl-lib 'identity '("sent") nil
                                        (lambda (value error) (setq reply (list value error)))))
          (ende-test--wait-for (lambda () writing) :description "worker pipe write")
          ;; Simulate input while the editor defers its interrupt until the reply.
          (setq interrupted
                (while-no-input
                  (let ((inhibit-quit t))
                    (setq quit-flag throw-on-input)
                    (ende-test--wait-for (lambda () reply)))
                  nil))
          (should (equal reply '("sent" nil)))
          (should interrupted))
      (when cancel (funcall cancel)))))

(ert-deftest ende-worker/writer-wait-leaves-due-timers-for-the-editor ()
  :tags '(integration)
  (let* (fired
         (timer (run-at-time 0 nil (lambda () (setq fired (current-thread)))))
         (writer (ende-worker-start-writer (lambda () (accept-process-output nil 0.01))
                                           "test-waiting-writer"))
         (end (+ (float-time) 3)))
    (unwind-protect
        (progn
          ;; Yield without pumping events on main until the writer has had its turn.
          (while (and (thread-live-p writer) (< (float-time) end)) (thread-yield))
          (should-not (thread-live-p writer))
          (ende-test--wait-for (lambda () fired) :timeout 3 :description "editor timer")
          (should (eq fired main-thread)))
      (cancel-timer timer))))

(ert-deftest ende-worker/nested-sentinel-delivers-timers-on-main-while-writing ()
  :tags '(integration)
  ;; Force the ordering that normally depends on two subprocesses racing:
  ;; Emacs dispatches a sentinel from inside a still-blocked pipe write.
  (let ((main (current-thread)) (drain (symbol-function 'ende-worker--drain-pipe))
        (send (symbol-function 'process-send-string))
        writer calls fired released cancel timer)
    (unwind-protect
        (cl-letf (((symbol-function 'ende-worker--drain-pipe)
                   (lambda (process queue)
                     (setq writer (current-thread))
                     (funcall drain process queue)))
                  ((symbol-function 'process-send-string)
                   (lambda (process text)
                     (if (not (eq writer (current-thread))) (funcall send process text)
                       (let ((sentinel (process-sentinel process))
                             (end (+ (float-time) 5)))
                         (set-process-sentinel process #'ignore)
                         (delete-process process)
                         (funcall sentinel process "killed\n")
                         (while (and (not released) (< (float-time) end)) (sleep-for 0.01)))))))
          (setq cancel (ende-worker-run
                        'cl-lib 'ignore nil nil
                        (lambda (_value failure)
                          (push (list (current-thread) failure) calls)
                          (setq timer (run-at-time 0 nil (lambda () (setq fired (current-thread))))))))
          (ende-test--wait-for (lambda () fired) :timeout 3 :description "nested completion timer")
          (should (thread-live-p writer))
          (should-not (eq main writer))
          (should (eq main fired))
          (funcall cancel)
          (should (= (length calls) 1))
          (should (eq (caar calls) main))
          (should (stringp (cadar calls))))
      (setq released t)
      (when cancel (funcall cancel))
      (when timer (cancel-timer timer))
      (when writer (ende-test--wait-for (lambda () (not (thread-live-p writer))))))))

(ert-deftest ende-worker/nested-writer-delivers-after-parent-exits ()
  :tags '(integration)
  (let (parent child calls timer fired)
    (cl-labels
        ((resume (source)
           (push (list source (current-thread)) calls)
           (setq timer (run-at-time 0 nil (lambda () (setq fired (current-thread))))))
         (write-child ()
           ;; Post only once the parent's private timer list is gone.
           (ende-test--wait-for (lambda () (and parent (not (thread-live-p parent)))) :timeout 3)
           (funcall (ende-worker-main-callback #'resume) (current-thread)))
         (write-parent ()
           (setq child (ende-worker-start-writer #'write-child "test-child-writer"))))
      (unwind-protect
          (progn
            (setq parent (ende-worker-start-writer #'write-parent "test-parent-writer"))
            (ende-test--wait-for (lambda () (and child (not (thread-live-p child))))
                                 :timeout 3 :description "nested writer exit")
            (should-not (eq parent main-thread))
            (should-not (memq child (list parent main-thread)))
            (ende-test--wait-for (lambda () fired) :timeout 3 :description "nested writer continuation")
            (should (equal calls (list (list child main-thread))))
            (should (eq fired main-thread)))
        (when timer (cancel-timer timer))))))

(ert-deftest ende-worker/errors-and-cancellation-settle-once ()
  :tags '(integration)
  (dolist (cancel-p '(nil t))
    (let ((done nil)
          (calls 0)
          (failure nil)
          (cancel nil)
          (registered nil))
      (unwind-protect
          (progn
            (setq cancel
                  (ende-worker-run
                   'cl-lib (if cancel-p 'sleep-for 'error)
                   (if cancel-p '(60) '("worker error")) nil
                   (lambda (_value error)
                     (setq failure error done t calls (1+ calls)))
                   (lambda (function) (setq registered function))))
            (should (functionp registered))
            (when cancel-p (funcall registered))
            (ende-test--wait-for (lambda () done)
                                 :description "worker result callback")
            (should (stringp failure))
            (should-not registered)
            (funcall cancel)
            (accept-process-output nil 0.05)
            (should (= calls 1)))
        (when cancel (funcall cancel))))))

(ert-deftest ende-worker/reports-exit-and-pipe-failures-without-payloads ()
  :tags '(integration)
  (dolist (case '(exit pipe))
    (let ((send (symbol-function 'ende-worker-send)) failure cancel calls)
      (unwind-protect
          (cl-letf (((symbol-function 'ende-worker-send)
                     (lambda (process text eof)
                       ;; Fail inside the real writer, not during dispatch.
                       (funcall send process (if (eq case 'pipe) (list text) text) eof))))
            (setq cancel (ende-worker-run
                          'cl-lib 'eval '((progn (message "private payload") (kill-emacs 17))) nil
                          (lambda (_result error)
                            (push (current-thread) calls)
                            (setq failure error))))
            (ende-test--wait-for (lambda () failure))
            (funcall cancel)
            (should (equal calls (list main-thread)))
            (should (string-search (if (eq case 'pipe) "write to worker pipe" "status 17") failure))
            (should-not (string-search "private payload" failure)))
        (when cancel (funcall cancel))))))

(ert-deftest ende-worker/project-loading-keeps-dependencies-small ()
  :tags '(integration)
  (let (done value failure)
    (ende-worker-run
     'ende-tools 'eval
     '((mapcar #'featurep '(ende-tools ende-queue ende-provider ende-ui))) nil
     (lambda (result error) (setq value result failure error done t)))
    (ende-test--wait-for (lambda () done) :description "lean project worker")
    (should-not failure)
    (should (equal value '(t nil nil nil)))))

(defmacro ende-worker-test--with-standby (&rest body)
  "Run BODY with an isolated standby lifecycle."
  (declare (indent 0) (debug t))
  `(progn
     (ende-worker-shutdown)
     (let ((ende-worker--standby nil)
           (ende-worker--generation 0))
       (unwind-protect (progn ,@body)
         (ende-worker-shutdown)))))

(defmacro ende-worker-test--with-project (setup &rest body)
  "Run BODY in a temporary worker directory with SETUP in its ende-tools.el."
  (declare (indent 1) (debug (form body)))
  `(let* ((worker-source (expand-file-name "ende-worker.el" ende-worker--directory))
          (fixture-root (make-temp-file "ende-worker-project-" t))
          (default-directory (file-name-as-directory fixture-root))
          (ende-worker--directory default-directory))
     (unwind-protect
         (progn
           (copy-file worker-source "ende-worker.el")
           (with-temp-file "ende-tools.el"
             (prin1 ,setup (current-buffer))
             (insert "\n(provide 'ende-tools)\n"))
           (ende-worker-test--with-standby ,@body))
       (delete-directory fixture-root t))))

(defun ende-worker-test--ready ()
  "Return a ready standby after a bounded wait."
  (ende-worker-prewarm)
  (ende-test--wait-for
   (lambda () (and ende-worker--standby
                   (eq (ende-worker--worker-phase ende-worker--standby) 'ready)))
   :description "project worker readiness")
  ende-worker--standby)

(defun ende-worker-test--call (runner form &optional bindings)
  "Return RUNNER's evaluation of FORM with BINDINGS in a project worker."
  (let (done value failure cancel)
    (unwind-protect
        (progn
          (setq cancel
                (funcall runner 'ende-tools 'eval (list form) bindings
                         (lambda (result error)
                           (setq done t value result failure error))))
          (ende-test--wait-for (lambda () done) :description "project worker result")
          (should-not failure)
          value)
      (when cancel (funcall cancel)))))

(ert-deftest ende-worker/standby-is-ready-only-single-use-and-never-generic ()
  :tags '(integration)
  (ende-worker-test--with-standby
    (let* ((worker (ende-worker-test--ready))
           (process (ende-worker--worker-process worker))
           (pid (process-id process))
           (output (ende-worker--worker-output worker))
           (stderr (ende-worker--worker-stderr worker))
           (timer (ende-worker--worker-timer worker)))
      (should-not (process-buffer stderr))
      (dotimes (_ 2) (ende-worker-prewarm))
      (should (eq worker ende-worker--standby))
      (should-not (= pid (ende-worker-test--call #'ende-worker-run '(emacs-pid))))
      (let (done cold-pid)
        (ende-worker-run-prewarmed
         'cl-lib 'emacs-pid nil nil
         (lambda (value error) (should-not error) (setq cold-pid value done t)))
        (ende-test--wait-for (lambda () done) :description "incompatible cold worker")
        (should-not (= pid cold-pid)))
      (should (eq worker ende-worker--standby))
      (should
       (equal (ende-worker-test--call
               #'ende-worker-run-prewarmed
               '(list (emacs-pid) (boundp 'ende-worker-test-secret) case-fold-search
                      (mapcar #'featurep '(ende-tools ende-queue ende-provider ende-ui)))
               '((ende-worker-test-secret . "request data") (case-fold-search . nil)))
              (list pid t nil '(t nil nil nil))))
      (should-not (process-live-p process))
      (should-not (buffer-live-p output))
      (should-not (process-live-p stderr))
      (should-not (memq timer timer-list))
      (let* ((replacement (ende-worker-test--ready))
             (next-pid (process-id (ende-worker--worker-process replacement))))
        (should-not (= pid next-pid))
        (should
         (equal (ende-worker-test--call
                 #'ende-worker-run-prewarmed
                 '(list (emacs-pid) (boundp 'ende-worker-test-secret) case-fold-search))
                (list next-pid nil t)))))))

(ert-deftest ende-worker/standby-stats-count-dispatch-not-checkout ()
  :tags '(integration)
  (ende-worker-test--with-project nil
    (let ((before (ende-worker-standby-stats)))
      (ende-worker-test--call #'ende-worker-run '(emacs-pid))
      (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid))
      (ende-worker-test--ready)
      (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid))
      (ende-worker-test--ready)
      (with-temp-file "changed.el")
      (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid))
      (let ((after (ende-worker-standby-stats)))
        (pcase-dolist (`(,key ,count) '((:created 3) (:consumed 1) (:missed 1)
                                        (:rejected 1) (:stale 1) (:expired 0)))
          (should (= (- (plist-get after key) (plist-get before key)) count)))))))

(ert-deftest ende-worker/readiness-requires-one-complete-handshake ()
  (pcase-dolist (`(,line ,ending ,expected)
                 '((":rea" "dy\n" ready)
                   (":ready" "\njunk" finished)
                   (":ready" " \n" finished)
                   (":" "fresh\n" finished)))
    (ende-worker-test--with-standby
      (let* ((process (make-pipe-process :name "test-standby" :buffer nil :noquery t))
             (worker (ende-worker--create :phase 'starting :process process
                                          :output (generate-new-buffer " *test-standby*" t))))
        (setq ende-worker--standby worker)
        (ende-worker--ready-filter worker process line)
        (should (eq (ende-worker--worker-phase worker) 'starting))
        (ende-worker--ready-filter worker process ending)
        (should (eq (ende-worker--worker-phase worker) expected))))))

(ert-deftest ende-worker/prelaunch-snapshot-includes-the-worker-itself ()
  :tags '(integration)
  (ende-worker-test--with-project nil
    (let ((start (symbol-function 'ende-worker--start)))
      (cl-letf (((symbol-function 'ende-worker--start)
                 (lambda (worker &optional preload)
                   (write-region "\n;; Changed before launch.\n" nil "ende-worker.el" t 'silent)
                   (funcall start worker preload))))
        (ende-worker-test--ready))
      (let ((process (ende-worker--worker-process ende-worker--standby)))
        (should-not (= (process-id process)
                       (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid))))
        (should-not (process-live-p process))))))

(ert-deftest ende-worker/unloaded-local-files-and-link-targets-invalidate-standby ()
  :tags '(integration)
  (ende-worker-test--with-project nil
    (with-temp-file "target" (insert ";; original"))
    (make-symbolic-link "target" "unloaded.el")
    (let* ((default-directory temporary-file-directory)
           (ende-worker--directory (directory-file-name ende-worker--directory))
           (worker (ende-worker-test--ready))
           (pid (process-id (ende-worker--worker-process worker))))
      (should (= pid (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid)))))
    (dolist (change '(membership target))
      (let* ((worker (ende-worker-test--ready))
             (process (ende-worker--worker-process worker))
             (pid (process-id process)))
        (pcase change
          ('membership (with-temp-file "new.elc"))
          ('target (with-temp-file "target" (insert ";; changed target"))))
        (should-not (= pid (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid))))
        (should-not (process-live-p process))))))

(ert-deftest ende-worker/child-validates-before-request-while-editor-timers-run ()
  :tags '(integration)
  (dolist (stop '(nil t))
    (ende-worker-test--with-project
        '(advice-add 'ende-worker--source-signature :before
                     (lambda ()
                       (write-region "waiting" nil "checking" nil 'silent)
                       (let ((deadline (+ (float-time) 5)))
                         (while (and (not (file-exists-p "release")) (< (float-time) deadline))
                           (sleep-for 0.01))
                         (unless (file-exists-p "release") (error "Validation not released")))))
      (let* ((worker (ende-worker-test--ready))
             (process (ende-worker--worker-process worker))
             (pid (process-id process))
             (send (symbol-function 'ende-worker-send))
             (bindings (list (cons 'ende-worker-test-setting 'original)))
             (main (current-thread)) sent cancel timer tick replies)
        (unwind-protect
            (cl-letf (((symbol-function 'ende-worker-send)
                       (lambda (target text &optional eof)
                         (when (eq target process) (push text sent))
                         (funcall send target text eof))))
              (setq cancel
                    (let ((ende-dev-recording-enabled t))
                      (ende-worker-run-prewarmed
                       'ende-tools 'eval
                       '((list (emacs-pid) ende-worker-test-setting ende-dev-recording-enabled))
                       bindings (lambda (value error) (push (list value error (current-thread)) replies)))))
              (setcdr (car bindings) 'changed)
              (ende-worker-shutdown)
              (ende-test--wait-for (lambda () (file-exists-p "checking"))
                                   :timeout 3 :description "child checking sources")
              (setq timer (run-at-time 0 nil (lambda () (setq tick (current-thread)))))
              (ende-test--wait-for (lambda () tick) :timeout 1 :description "editor timer during check")
              (should (eq main tick))
              (should (process-live-p process))
              (should (eq (ende-worker--worker-phase worker) 'validating))
              (should (equal sent '(":validate\n")))
              (should-not replies)
              (if stop (funcall cancel) (write-region "go" nil "release" nil 'silent))
              (ende-test--wait-for (lambda () replies) :description "validation completion")
              (funcall cancel)
              (should (equal replies (list (if stop (list nil "worker cancelled" main)
                                             (list (list pid 'original t) nil main)))))
              (should-not (process-live-p process))
              (should-not (ende-worker--worker-timer worker))
              (should-not ende-worker--standby))
          (when timer (cancel-timer timer))
          (when cancel (funcall cancel)))))))

(ert-deftest ende-worker/validation-failures-share-one-cancellable-cold-attempt ()
  :tags '(integration)
  (dolist (failure '(malformed pipe exit timeout))
    (ende-worker-test--with-project nil
      (let* ((worker (ende-worker-test--ready))
             (process (ende-worker--worker-process worker))
             (output (ende-worker--worker-output worker))
             (stderr (ende-worker--worker-stderr worker))
             (sentinel (process-sentinel process))
             (send (symbol-function 'ende-worker-send))
             (start (symbol-function 'ende-worker--start))
             (ende-worker--validation-timeout (if (eq failure 'timeout) 0.03 5))
             sent cold cancel registrations replies questions)
        (unwind-protect
            (cl-letf (((symbol-function 'ende-worker--start)
                       (lambda (state &optional preload)
                         (funcall start state preload)
                         (unless preload (push (ende-worker--worker-process state) cold))))
                      ((symbol-function 'ende-worker-send)
                       (lambda (target text &optional eof)
                         (if (not (eq process target)) (funcall send target text eof)
                           (push text sent)
                           (pcase failure
                             ('malformed
                              (funcall (process-filter target) target ":fre")
                              (funcall (process-filter target) target "sh\njunk"))
                             ('pipe (funcall send target (list text)))
                             ('exit (delete-process target))
                             ('timeout nil))))))
              (setq cancel
                    (ende-worker-run-prewarmed
                     'ende-tools 'eval
                     '((list (emacs-pid) (funcall (ende-worker-filename-decider t) "/file"))) nil
                     (lambda (value error) (push (list value error) replies))
                     (lambda (function) (push function registrations))
                     (lambda (path)
                       (push path questions)
                       ;; A deferred exit from the rejected standby is now too late.
                       (funcall sentinel process "late exit\n")
                       (when (eq failure 'timeout) (funcall cancel))
                       '(utf-8 . clean))))
              (ende-test--wait-for (lambda () replies) :timeout 3 :description "cold attempt")
              (funcall cancel)
              (should (equal sent '(":validate\n")))
              (should (equal questions '("/file")))
              (should (equal registrations (list nil cancel)))
              (should (= (length cold) 1))
              (should (equal replies (if (eq failure 'timeout)
                                         '((nil "worker cancelled"))
                                       (list (list (list (process-id (car cold)) '(utf-8 . clean)) nil)))))
              (should-not (process-live-p process))
              (should-not (process-live-p stderr))
              (should-not (buffer-live-p output))
              (should-not (process-live-p (car cold)))
              (should-not (ende-worker--worker-timer worker)))
          (when cancel (funcall cancel)))))))

(ert-deftest ende-worker/no-cold-retry-after-request-execution ()
  :tags '(integration)
  (ende-worker-test--with-project nil
    (let* ((worker (ende-worker-test--ready))
           (pid (process-id (ende-worker--worker-process worker)))
           replies cancel)
      (unwind-protect
          (progn
            (setq cancel
                  (ende-worker-run-prewarmed
                   'ende-tools 'eval
                   '((progn (write-region (format "%d\n" (emacs-pid)) nil "executions" t 'silent)
                            (kill-emacs 17))) nil
                   (lambda (value error) (push (list value error) replies))))
            (ende-test--wait-for (lambda () replies) :description "exit after dispatch")
            (should (equal replies '((nil "Worker exited with status 17"))))
            (with-temp-buffer
              (insert-file-contents "executions")
              (should (equal (buffer-string) (format "%d\n" pid)))))
        (when cancel (funcall cancel))))))

(ert-deftest ende-worker/starting-standby-falls-back-without-waiting ()
  :tags '(integration)
  (ende-worker-test--with-standby
    (cl-letf (((symbol-function 'ende-worker--ready-filter) #'ignore))
      (ende-worker-prewarm)
      (let* ((worker ende-worker--standby)
             (pid (process-id (ende-worker--worker-process worker)))
             (cancel nil)
             (done nil)
             (value nil))
        (unwind-protect
            (progn
              (setq cancel
                    (ende-worker-run-prewarmed
                     'ende-tools 'emacs-pid nil nil
                     (lambda (result error) (should-not error) (setq done t value result))))
              (should (eq (ende-worker--worker-phase worker) 'starting))
              (should-not done)
              (ende-test--wait-for (lambda () done) :description "immediate cold fallback")
              (should-not (= value pid))
              (should (eq worker ende-worker--standby))
              (should (eq (ende-worker--worker-phase worker) 'starting)))
          (when cancel (funcall cancel)))))))

(ert-deftest ende-worker/filename-questions-are-single-use-and-cancellable ()
  :tags '(integration)
  (dolist (warm '(nil t))
    (dolist (stop '(nil t))
      (ende-worker-test--with-standby
        (let* ((standby (when warm (ende-worker-test--ready)))
               (pid (and standby (process-id (ende-worker--worker-process standby))))
               (calls 0) questions cancel reply)
          (ende-worker-run-prewarmed
           'ende-tools 'eval '((let ((decide (ende-worker-filename-decider)))
                                 (list (emacs-pid) (funcall decide "/one\n\"漢")
                                       (funcall decide "/one\n\"漢") (funcall decide "/two")))) nil
           (lambda (value error) (cl-incf calls) (setq reply (list value error)))
           (lambda (function) (setq cancel function))
           (lambda (path) (push path questions)
             (when stop (funcall cancel))
             (if (equal path "/two") :handled '(utf-8 . modified))))
          (ende-test--wait-for (lambda () reply) :description "worker filename queries")
          (should (= calls 1)) (should-not cancel)
          (if stop
              (progn (should (equal questions '("/one\n\"漢"))) (should (equal reply '(nil "worker cancelled"))))
            (should-not (cadr reply))
            (should (equal (nreverse questions) '("/one\n\"漢" "/two")))
            (should (equal (cdar reply) '((utf-8 . modified) (utf-8 . modified) :handled)))
            (when warm (should (= pid (caar reply))))))))))

(ert-deftest ende-worker/immediate-registration-cancels-before-dispatch-once ()
  :tags '(integration)
  (dolist (warm '(nil t))
    (ende-worker-test--with-standby
      (let* ((worker (when warm (ende-worker-test--ready)))
             (assigned (when worker (ende-worker--worker-process worker)))
             (start (symbol-function 'ende-worker--start))
             (delete (symbol-function 'delete-process))
             (send (symbol-function 'process-send-string))
             (deletions 0) (sends 0) events cancel)
        (cl-letf (((symbol-function 'ende-worker--start)
                   (lambda (state &optional preload)
                     (funcall start state preload)
                     (unless preload
                       (setq assigned (ende-worker--worker-process state)))))
                  ((symbol-function 'delete-process)
                   (lambda (process)
                     (when (eq process assigned) (cl-incf deletions))
                     (funcall delete process)))
                  ((symbol-function 'process-send-string)
                   (lambda (process text)
                     (when (eq process assigned) (cl-incf sends))
                     (funcall send process text))))
          (setq cancel
                (funcall (if warm #'ende-worker-run-prewarmed #'ende-worker-run)
                         'ende-tools 'sleep-for '(60) nil
                         (lambda (value error) (push (list value error) events))
                         (lambda (function)
                           (push (if function 'register 'unregister) events)
                           (when function (funcall function)))))
          (funcall cancel)
          (accept-process-output nil 0.05)
          (should (equal (nreverse events) '(register unregister (nil "worker cancelled"))))
          (should (= deletions 1))
          (should (zerop sends))
          (should-not (process-live-p assigned)))))))

(ert-deftest ende-worker/dispatch-failure-undoes-only-attempted-registration ()
  :tags '(integration)
  (dolist (started '(nil t))
    (let ((start (symbol-function 'ende-worker--start)) events)
      (cl-letf (((symbol-function 'ende-worker--start)
                 (if started start (lambda (_) (error "startup failure")))))
        (ende-worker-run 'cl-lib 'ignore nil nil
                         (lambda (_value error) (push error events))
                         (lambda (cancel)
                           (if cancel (error "registration failure") (push 'unregister events)))))
      (should (equal (nreverse events) (if started '(unregister "registration failure")
                                         '("startup failure")))))))

(ert-deftest ende-worker/standby-deadlines-and-startup-failure-do-not-restart ()
  :tags '(integration)
  (ende-worker-test--with-standby
    (dolist (starting '(t nil))
      (let ((expired (plist-get (ende-worker-standby-stats) :expired))
            (ende-worker--startup-timeout (if starting 0.02 10))
            (ende-worker--idle-timeout 0.02)
            (filter (symbol-function 'ende-worker--ready-filter)))
        (cl-letf (((symbol-function 'ende-worker--ready-filter)
                   (if starting #'ignore filter)))
          (ende-worker-prewarm)
          (let ((worker ende-worker--standby))
            (ende-test--wait-for (lambda () (null ende-worker--standby))
                                 :description "standby deadline cleanup")
            (should (= (plist-get (ende-worker-standby-stats) :expired)
                       (+ expired (if starting 0 1))))
            (should (eq (ende-worker--worker-phase worker) 'finished))
            (should-not (ende-worker--worker-timer worker))
            (should-not (process-live-p (ende-worker--worker-process worker)))
            (should-not (buffer-live-p (ende-worker--worker-output worker)))
            (should-not (process-live-p (ende-worker--worker-stderr worker)))
            (accept-process-output nil 0.05)
            (should-not ende-worker--standby)))))
    (let ((attempts 0) output stderr)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest options)
                   (cl-incf attempts)
                   (setq output (plist-get options :buffer)
                         stderr (plist-get options :stderr))
                   (error "startup failure"))))
        (ende-worker-prewarm)
        (accept-process-output nil 0.05)
        (should (= attempts 1))
        (should-not ende-worker--standby)
        (should-not (buffer-live-p output))
        (should (processp stderr))
        (should-not (process-live-p stderr))))))

(ert-deftest ende-worker/dependency-source-and-bytecode-changes-force-fresh-code ()
  :tags '(integration)
  (ende-worker-test--with-standby
    (let* ((source (expand-file-name "ende-worker.el" ende-worker--directory))
           (directory (make-temp-file "ende-worker-libraries-" t))
           (ende-worker--directory directory)
           (dependency (make-temp-file "ende-worker-dependency-" nil ".el"))
           (linked-dependency (expand-file-name "lib/dependency.el" directory)))
      (unwind-protect
          (cl-flet ((write-version (version)
                      (with-temp-file dependency
                        (insert ";;; -*- lexical-binding: t; -*-\n"
                                (format "(defconst ende-worker-test-version '%S)\n" version)
                                "(provide 'ende-worker-test-dependency)\n")))
                    (assert-replacement (process expected-version)
                      (let ((value (ende-worker-test--call
                                    #'ende-worker-run-prewarmed
                                    '(list (emacs-pid) ende-worker-test-version))))
                        (should-not (= (car value) (process-id process)))
                        (should (eq (cadr value) expected-version)))
                      (should-not (process-live-p process))))
            (copy-file source (expand-file-name "ende-worker.el" directory))
            ;; Outside the local source glob, only loaded dependencies catch these changes.
            (make-directory (file-name-directory linked-dependency))
            (make-symbolic-link dependency linked-dependency)
            (with-temp-file (expand-file-name "ende-tools.el" directory)
              (insert (format "(require 'ende-worker-test-dependency %S)\n(provide 'ende-tools)\n"
                              (file-name-sans-extension linked-dependency))))
            (write-version 'old)
            ;; A previously absent alternative must be tracked too.
            (let* ((worker (ende-worker-test--ready))
                   (pid (process-id (ende-worker--worker-process worker))))
              (byte-compile-file dependency)
              (make-symbolic-link (byte-compile-dest-file dependency)
                                  (byte-compile-dest-file linked-dependency))
              (should-not (= pid (ende-worker-test--call #'ende-worker-run-prewarmed '(emacs-pid)))))
            (let* ((worker (ende-worker-test--ready))
                   (process (ende-worker--worker-process worker)))
              (write-version 'source)
              (set-file-times dependency (time-add (current-time) 10))
              (assert-replacement process 'source))
            (let* ((worker (ende-worker-test--ready))
                   (process (ende-worker--worker-process worker)))
              (write-version 'bytecode)
              (byte-compile-file dependency)
              (write-version 'source)
              (set-file-times dependency (time-subtract (current-time) 10))
              (assert-replacement process 'bytecode)))
        (ende-worker-shutdown)
        (delete-file dependency)
        (delete-file (byte-compile-dest-file dependency))
        (delete-directory directory t)))))

(ert-deftest ende-worker/shutdown-abort-and-reload-invalidate-without-replenishment ()
  :tags '(integration)
  (require 'ende)
  (ende-worker-test--with-standby
    (let ((cancel nil) (done nil))
      (unwind-protect
          (progn
            (setq cancel
                  (ende-worker-run-prewarmed
                   'ende-tools 'eval '((progn (sleep-for 0.05) t)) nil
                   (lambda (value error) (should-not error) (setq done value))))
            (ende-worker-shutdown)
            (ende-test--wait-for (lambda () done) :description "request after shutdown")
            (should-not ende-worker--standby))
        (when cancel (funcall cancel))))
    (dolist (action (list #'ende-abort-queue #'ende-reload))
      (let* ((worker (ende-worker-test--ready))
             (process (ende-worker--worker-process worker))
             (output (ende-worker--worker-output worker))
             (stderr (ende-worker--worker-stderr worker))
             (timer (ende-worker--worker-timer worker)))
        (funcall action)
        (should-not ende-worker--standby)
        (should-not (process-live-p process))
        (should-not (buffer-live-p output))
        (should-not (process-live-p stderr))
        (should-not (memq timer timer-list))))
    (should (= 1 (cl-count #'ende-worker-shutdown ende-queue-abort-functions)))
    (should (= 1 (cl-count #'ende-worker-shutdown kill-emacs-hook)))))

(provide 'ende-worker-test)

;;; ende-worker-test.el ends here
