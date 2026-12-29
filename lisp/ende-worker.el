;;; ende-worker.el --- Cancellable batch Emacs workers -*- lexical-binding: t; -*-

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

;; Cancellable batch Emacs workers for Ende.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst ende-worker--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst ende-worker--startup-timeout 10
  "Seconds allowed for a standby's readiness handshake.")

(defconst ende-worker--idle-timeout 60
  "Seconds a ready standby may wait for its only request.")

(defconst ende-worker--validation-timeout 10
  "Seconds to wait for a claimed standby before falling back to a cold worker.")

(cl-defstruct (ende-worker--worker (:constructor ende-worker--create))
  process output stderr timer phase frame request
  callback register-cancellation filename-decider)

(defvar ende-worker--standby nil
  "The sole starting or ready project worker, never an assigned worker.")

(defvar ende-worker--standby-stats
  (list :created 0 :consumed 0 :expired 0 :missed 0 :rejected 0 :stale 0))

(defun ende-worker-standby-stats ()
  "Return a snapshot of this Emacs session's project standby counters.
:created counts launches, :consumed validated dispatches, and :expired
idle timeouts.  Eligible requests that found no ready worker count as
:missed.  Validation failures count as :rejected, of which :stale counts
explicit freshness mismatches.  Forced cold workers are not misses."
  (copy-sequence ende-worker--standby-stats))

(defvar ende-dev-database-file)
(defvar ende-dev-recording-enabled)

(defvar ende-worker--generation 0
  "Shutdown generation preventing old requests from replenishing a standby.")

(defvar ende-worker--writer-events nil
  "On a writer, a shared cell holding callbacks for the editor thread.")

(defun ende-worker-main-callback (callback)
  "Wrap CALLBACK to defer calls from writers to the editor thread.
Even for processes owned by the main thread, `process-send-string' can
dispatch unrelated sentinels while waiting for pipe space.  Scheduling a
timer there would put it on the writer's temporary timer list."
  (lambda (&rest arguments)
    (if ende-worker--writer-events
        (push (cons callback arguments) (car ende-worker--writer-events))
      (apply callback arguments))))

(defun ende-worker--collect-events (writer events)
  "Deliver EVENTS on the editor thread, even while WRITER is blocked."
  ;; Check liveness before taking the final batch.  No permanent polling,
  ;; and an error in one sentinel must not strand the other completions.
  (when (thread-live-p writer)
    (run-at-time 0.02 nil #'ende-worker--collect-events writer events))
  (dolist (event (nreverse (prog1 (car events) (setcar events nil))))
    (apply #'run-at-time 0 nil event)))

(defun ende-worker-start-writer (function name)
  "Run FUNCTION on a thread called NAME and return that thread.
Isolate editor timers even during blocked or nested writes.  FUNCTION must
handle its own errors and use `ende-worker-main-callback' for editor work."
  (let* ((events (list nil))
         (writer (make-thread (lambda ()
                                ;; A blocked send can run timers and consume the shared quit flag.
                                (let ((inhibit-quit t)
                                      (timer-list nil) (timer-idle-list nil)
                                      (ende-worker--writer-events events))
                                  (funcall function)))
                              name)))
    (when (fboundp 'thread-set-buffer-disposition)
      (thread-set-buffer-disposition writer 'silently))
    ;; A sentinel can start this writer inside another write.  Its first
    ;; poll must not disappear with the outer writer's temporary timers.
    (funcall (ende-worker-main-callback #'ende-worker--collect-events) writer events)
    writer))

(defun ende-worker--drain-pipe (process queue)
  "Write QUEUE to PROCESS in order, reporting failures via its sentinel."
  (condition-case failure
      (while queue
        (if (eq (car queue) :eof)
            (process-send-eof process)
          (process-send-string process (car queue)))
        (setq queue (cdr queue)))
    ((error quit)
     (when (process-live-p process)
       ;; The condition data can include the entire string being sent.
       (process-put process :ende-write-error (car failure))
       (funcall (ende-worker-main-callback #'delete-process) process))))
  (process-put process :ende-write-tail nil))

(defun ende-worker-send (process text &optional eof)
  "Queue TEXT for PROCESS in order, optionally followed by EOF.
Only one writer waits for pipe space.  The process sentinel handles failure."
  (let ((tail (process-get process :ende-write-tail))
        (queue (if eof (list text :eof) (list text))))
    (process-put process :ende-write-tail (last queue))
    (if tail (setcdr tail queue)
      (ende-worker-start-writer (lambda () (ende-worker--drain-pipe process queue))
                                "ende-pipe-writer")
      nil)))

(defun ende-worker--print (value &optional ascii-only)
  "Serialize VALUE as one complete line, independent of caller printer settings.
With ASCII-ONLY, escape non-ASCII filename characters for the batch terminal."
  (concat (prin1-to-string value nil `(t (escape-newlines . t) (escape-control-characters . t)
                                         (escape-multibyte . ,ascii-only) (escape-nonascii . ,ascii-only)))
          "\n"))

(defvar ende-worker--filename-channel nil
  "Non-nil in a batch worker whose host accepts filename questions.")

(defun ende-worker--check-filename-decision (decision)
  "Validate and return a coding DECISION, optionally paired with visit state."
  (let ((coding (if (consp decision) (car decision) decision)))
    (unless (and coding (symbolp coding) (or (not (consp decision)) (memq (cdr decision) '(nil clean modified))))
      (error "Invalid host filename decision")))
  decision)

(defun ende-worker-filename-decider (&optional require-visits)
  "Return a worker-side function asking the host about a canonical filename.
With REQUIRE-VISITS, require a (CODING . VISIT-STATE) answer from the host.
Keep only the last answer: discovery and the guarded read usually check the
same path, but a newly resolved target must receive its own decision."
  (unless ende-worker--filename-channel
    (error "Reload Ende to supply caller filename decisions to the search worker"))
  (let (previous decision)
    (lambda (path)
      (unless (equal previous path)
        ;; A question is ? followed by one quoted string, never a host form.
        ;; Escape non-ASCII too, independently of the batch Emacs's locale.
        (princ (concat "?" (ende-worker--print (substring-no-properties path) t)))
        (setq decision (ende-worker--check-filename-decision (read (read-string ""))))
        (when (and require-visits (not (consp decision)))
          (error "Reload Ende to supply visiting state with caller filename decisions"))
        (setq previous path))
      decision)))

(defun ende-worker--signature-entry (file attributes &optional directory)
  "Snapshot FILE from ATTRIBUTES, following links and ignoring access times.
With DIRECTORY, FILE is a literal basename in that directory."
  (let* ((link (file-attribute-type attributes))
         (target (and (stringp link)
                      (file-truename (if directory (file-name-concat directory file) file))))
         (resolved (if target (file-attributes target 'integer) attributes)))
    (list file link target (file-attribute-size resolved)
          (file-attribute-modification-time resolved)
          (file-attribute-status-change-time resolved)
          (file-attribute-inode-number resolved)
          (file-attribute-device-number resolved))))

(defun ende-worker--source-signature ()
  "Snapshot local sources, bytecode, and directory membership."
  (let* ((directory (file-name-as-directory ende-worker--directory))
         (files (directory-files-and-attributes directory nil "\\.elc?\\'" nil 'integer)))
    (cons directory
          (cl-loop for (file . attributes) in files
                   collect (ende-worker--signature-entry file attributes directory)))))

(defun ende-worker--dependency-entry (file)
  "Snapshot an absolute dependency FILE, keeping absent alternatives by name."
  ;; Even for absolute names, Emacs checks `default-directory' for file
  ;; name handlers.  Keep that check cheap without disabling handlers.
  (let* ((default-directory "/")
         (attributes (file-attributes file 'integer)))
    (if attributes (ende-worker--signature-entry file attributes) (list file))))

(defun ende-worker--dependency-signature ()
  "Snapshot loaded libraries and their source/bytecode alternatives."
  (mapcar
   #'ende-worker--dependency-entry
   (delete-dups
    (cl-loop for (file . _) in load-history
             when (and (stringp file) (file-name-absolute-p file))
             nconc
             (if (string-match "\\.el\\(?:c\\|\\.gz\\)?\\'" file)
                 (let ((base (substring file 0 (match-beginning 0))))
                   (mapcar (lambda (suffix) (concat base suffix))
                           '(".el" ".elc" ".el.gz")))
               (list file))))))

(defun ende-worker--preload (library)
  "Load LIBRARY in the child and check freshness when the host claims it."
  ;; Only the host can snapshot ende-worker.el before the child loads it.
  (let ((sources (read (read-string ""))))
    (require library)
    (let ((dependencies (ende-worker--dependency-signature)))
      (princ ":ready\n")
      (and (equal (read-string "") ":validate")
           (equal sources (ende-worker--source-signature))
           (cl-loop for entry in dependencies
                    always (equal entry (ende-worker--dependency-entry (car entry))))))))

(defun ende-worker--main (&optional preload)
  "Execute one request from standard input after optionally loading PRELOAD."
  (let ((result
         (condition-case caught
             (let ((load-prefer-newer t))
               (if (and preload (not (ende-worker--preload preload)))
                   :stale
                 (when preload (princ ":fresh\n"))
                 (pcase-let ((`(,library ,function ,arguments ,bindings)
                              (read (read-string ""))))
                   (require library)
                   (list :value
                         (cl-progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                           (apply function arguments))))))
           ((error quit) (list :error (error-message-string caught))))))
    (princ (ende-worker--print result))))

(defun ende-worker--set-timeout (worker seconds &optional action)
  "After SECONDS, call ACTION on WORKER, defaulting to `ende-worker--finish'.
Cancel the previous timeout even if SECONDS is nil."
  (when-let* ((timer (ende-worker--worker-timer worker)))
    (cancel-timer timer))
  (setf (ende-worker--worker-timer worker)
        (when seconds (run-at-time seconds nil (or action #'ende-worker--finish) worker))))

(defun ende-worker--dispose-process (worker)
  "Release WORKER's process resources, not its request or cancellation."
  (ende-worker--set-timeout worker nil)
  (setf (ende-worker--worker-frame worker) nil)
  (dolist (process (list (ende-worker--worker-process worker)
                         (ende-worker--worker-stderr worker)))
    (when (process-live-p process) (delete-process process)))
  (let ((output (ende-worker--worker-output worker)))
    (when (buffer-live-p output) (kill-buffer output))))

(defun ende-worker--finish (worker &optional value error)
  "Dispose of WORKER and deliver VALUE or ERROR at most once."
  (unless (eq (ende-worker--worker-phase worker) 'finished)
    (let ((callback (ende-worker--worker-callback worker))
          (register (ende-worker--worker-register-cancellation worker)))
      (setf (ende-worker--worker-phase worker) 'finished
            (ende-worker--worker-request worker) nil
            (ende-worker--worker-callback worker) nil
            (ende-worker--worker-filename-decider worker) nil
            (ende-worker--worker-register-cancellation worker) nil)
      (when (eq worker ende-worker--standby)
        (setq ende-worker--standby nil))
      (ende-worker--dispose-process worker)
      (when register (ignore-errors (funcall register nil)))
      (when callback (funcall callback value error)))))

(defun ende-worker--result (worker process)
  "Read WORKER's reply after PROCESS exits."
  (condition-case caught
      (if (zerop (process-exit-status process))
          (with-current-buffer (ende-worker--worker-output worker)
            (goto-char (point-min))
            (let ((value (read (current-buffer))))
              (unless (or (plist-member value :value) (plist-member value :error))
                (error "invalid worker result"))
              value))
        ;; A backtrace on stderr may contain the request itself.
        (let ((write-error (process-get process :ende-write-error)))
          (list :error
                (cond ((eq write-error 'quit) "Quit")
                      (write-error (format "Could not write to worker pipe (%s)" write-error))
                      ((eq (process-status process) 'signal)
                       (format "Worker terminated by signal %d" (process-exit-status process)))
                      (t (format "Worker exited with status %d" (process-exit-status process)))))))
    (error (list :error (error-message-string caught)))))

(defun ende-worker--process-callback (worker handler)
  "Bind WORKER to process HANDLER and defer calls from writer threads."
  (ende-worker-main-callback (apply-partially handler worker)))

;; An assigned worker can retain a two-argument caller across `ende-reload'.
(defun ende-worker--sentinel (worker process &optional _event)
  "Handle PROCESS exit unless WORKER has already replaced it."
  (when (and (eq process (ende-worker--worker-process worker))
             (memq (process-status process) '(exit signal)))
    (pcase (ende-worker--worker-phase worker)
      ((or 'starting 'ready) (ende-worker--finish worker))
      ('validating (ende-worker--fallback worker))
      ('running
       (let ((reply (ende-worker--result worker process)))
         (ende-worker--finish worker (plist-get reply :value) (plist-get reply :error)))))))

(defun ende-worker--filename-filter (worker process text)
  "Append TEXT for the sentinel, answering filename questions from WORKER.
The worker waits for each answer on PROCESS before emitting its next frame."
  (when (eq (ende-worker--worker-phase worker) 'running)
    (condition-case caught
        (with-current-buffer (ende-worker--worker-output worker)
          (goto-char (point-max))
          (insert text)
          ;; The final (:value ...) or (:error ...) stays in the output buffer.
          (when (and (eq (char-after (point-min)) ??) (eq (char-before) ?\n))
            (goto-char (1+ (point-min)))
            (unless (eq (char-after) ?\") (error "Invalid worker filename question"))
            (let ((path (read (current-buffer))))
              (unless (= (point) (1- (point-max))) (error "Invalid worker filename question"))
              (erase-buffer)
              (let ((decision (ende-worker--check-filename-decision (funcall (ende-worker--worker-filename-decider worker) path))))
                (when (eq (ende-worker--worker-phase worker) 'running)
                  (process-send-string process (ende-worker--print decision)))))))
      ((error quit) (ende-worker--finish worker nil (error-message-string caught))))))

(defun ende-worker--accept-frame (worker text &rest expected)
  "Match TEXT against WORKER's EXPECTED control lines, keeping only a prefix.
Return the matching line, `invalid', or nil if more input is needed."
  (let ((frame (concat (ende-worker--worker-frame worker) text)))
    (cond ((member frame expected) (setf (ende-worker--worker-frame worker) nil) frame)
          ((cl-some (lambda (line) (string-prefix-p frame line)) expected)
           (setf (ende-worker--worker-frame worker) frame) nil)
          (t 'invalid))))

(defun ende-worker--expire (worker)
  "Dispose of WORKER if it is still the idle standby."
  (when (and (eq worker ende-worker--standby) (eq (ende-worker--worker-phase worker) 'ready))
    (cl-incf (plist-get ende-worker--standby-stats :expired))
    (ende-worker--finish worker)))

(defun ende-worker--ready-filter (worker process text)
  "Accept only a complete readiness handshake from WORKER's PROCESS in TEXT."
  (when (eq process (ende-worker--worker-process worker))
    (pcase (ende-worker--worker-phase worker)
      ('starting
       (pcase (ende-worker--accept-frame worker text ":ready\n")
         (":ready\n"
          (setf (ende-worker--worker-phase worker) 'ready)
          (ende-worker--set-timeout worker ende-worker--idle-timeout #'ende-worker--expire))
         ('invalid (ende-worker--finish worker))))
      ('ready (ende-worker--finish worker)))))

(defun ende-worker--start (worker &optional preload)
  "Start WORKER, optionally preloading project code before accepting input."
  (let ((default-directory ende-worker--directory))
    (setf (ende-worker--worker-output worker) (generate-new-buffer " *ende-worker*" t)
          (ende-worker--worker-stderr worker)
          (make-pipe-process :name "ende-worker-stderr" :buffer nil
                             :filter #'ignore :sentinel #'ignore :noquery t)
          (ende-worker--worker-process worker)
          (make-process
           :name "ende-worker" :buffer (ende-worker--worker-output worker)
           :stderr (ende-worker--worker-stderr worker)
           :connection-type 'pipe :coding 'utf-8-unix :noquery t
           :command (list (expand-file-name invocation-name invocation-directory)
                          "-Q" "--batch" "-L" ende-worker--directory
                          "-l" (expand-file-name "ende-worker.el" ende-worker--directory)
                          "--eval" (if preload
                                       "(ende-worker--main 'ende-tools)"
                                     "(ende-worker--main)"))
           :filter (when preload
                     (ende-worker--process-callback worker #'ende-worker--ready-filter))
           :sentinel (ende-worker--process-callback worker #'ende-worker--sentinel)))))

(defun ende-worker-shutdown ()
  "Invalidate prewarming and dispose of the sole unassigned project worker.
Assigned workers remain owned by their requests' cancellation lifecycles."
  (cl-incf ende-worker--generation)
  (when ende-worker--standby
    (ende-worker--finish ende-worker--standby)))

(add-hook 'kill-emacs-hook #'ende-worker-shutdown)

(defun ende-worker-prewarm ()
  "Start at most one single-use project standby, without any request data.
Startup failure or expiry never schedules a replacement."
  (unless ende-worker--standby
    (let ((worker (ende-worker--create :phase 'starting)))
      (setq ende-worker--standby worker)
      (condition-case nil
          (let ((sources (ende-worker--source-signature)))
            (ende-worker--set-timeout worker ende-worker--startup-timeout)
            (ende-worker--start worker t)
            (cl-incf (plist-get ende-worker--standby-stats :created))
            (ende-worker-send (ende-worker--worker-process worker) (ende-worker--print sources t)))
        ((error quit) (ende-worker--finish worker))))))

(defun ende-worker--checkout ()
  "Detach a ready, live standby for validation, or return nil immediately."
  (when-let* ((worker ende-worker--standby))
    (if (process-live-p (ende-worker--worker-process worker))
        (when (eq (ende-worker--worker-phase worker) 'ready)
          (setq ende-worker--standby nil)
          (ende-worker--set-timeout worker nil)
          worker)
      (ende-worker--finish worker)
      nil)))

(defun ende-worker--dispatch (worker)
  "Commit WORKER to its only request.  Never retry once a write can start."
  (let ((process (ende-worker--worker-process worker))
        (decider (ende-worker--worker-filename-decider worker))
        (request (ende-worker--worker-request worker)))
    (ende-worker--set-timeout worker nil)
    (setf (ende-worker--worker-phase worker) 'running
          (ende-worker--worker-request worker) nil)
    (condition-case nil
        (if (not (process-live-p process))
            (ende-worker--finish worker nil "Worker exited before dispatch")
          (set-process-filter
           process (when decider (ende-worker--process-callback worker #'ende-worker--filename-filter)))
          (ende-worker-send process request (not decider)))
      ((error quit) (ende-worker--finish worker nil "Could not write to worker pipe")))))

(defun ende-worker--fallback (worker)
  "Replace WORKER's unvalidated process without changing request ownership."
  (when (eq (ende-worker--worker-phase worker) 'validating)
    (cl-incf (plist-get ende-worker--standby-stats :rejected))
    ;; Deleting the process can invoke its sentinel immediately.
    (setf (ende-worker--worker-phase worker) 'preparing)
    (ende-worker--dispose-process worker)
    (unless (eq (ende-worker--worker-phase worker) 'finished)
      (condition-case caught
          (progn
            (ende-worker--start worker)
            (ende-worker--dispatch worker))
        ((error quit) (ende-worker--finish worker nil (error-message-string caught)))))))

(defun ende-worker--validation-filter (worker process text)
  "Send the request only on an exact freshness reply in TEXT from PROCESS."
  (when (and (eq process (ende-worker--worker-process worker))
             (eq (ende-worker--worker-phase worker) 'validating))
    (pcase (ende-worker--accept-frame worker text ":fresh\n" ":stale\n")
      (":fresh\n"
       (if (and (process-live-p process) (not (process-get process :ende-write-error)))
           (progn
             (cl-incf (plist-get ende-worker--standby-stats :consumed))
             (ende-worker--dispatch worker))
         (ende-worker--fallback worker)))
      (":stale\n"
       (cl-incf (plist-get ende-worker--standby-stats :stale))
       (ende-worker--fallback worker))
      ('invalid (ende-worker--fallback worker)))))

(defun ende-worker--validate (worker)
  "Ask WORKER's standby to validate itself before dispatch."
  (let ((process (ende-worker--worker-process worker)))
    (setf (ende-worker--worker-phase worker) 'validating)
    (condition-case nil
        (if (not (process-live-p process))
            (ende-worker--fallback worker)
          (ende-worker--set-timeout worker ende-worker--validation-timeout #'ende-worker--fallback)
          (set-process-filter process (ende-worker--process-callback worker #'ende-worker--validation-filter))
          (ende-worker-send process ":validate\n"))
      (error (ende-worker--fallback worker)))))

(defun ende-worker--run
    (library function arguments bindings callback register-cancellation &optional worker filename-decider)
  "Dispatch one request to WORKER, or a new cold worker, using shared cleanup."
  (let* ((warm worker)
         (worker (or worker (ende-worker--create)))
         (cancel (lambda () (ende-worker--finish worker nil "worker cancelled"))))
    (setf (ende-worker--worker-phase worker) 'preparing
          (ende-worker--worker-callback worker) callback
          (ende-worker--worker-filename-decider worker) filename-decider)
    (condition-case caught
        (progn
          (unless warm (ende-worker--start worker))
          (when register-cancellation
            (setf (ende-worker--worker-register-cancellation worker) register-cancellation)
            (funcall register-cancellation cancel))
          (unless (eq (ende-worker--worker-phase worker) 'finished)
            (when (bound-and-true-p ende-dev-recording-enabled)
              (push '(ende-dev-recording-enabled . t) bindings)
              (when (boundp 'ende-dev-database-file)
                (push (cons 'ende-dev-database-file (expand-file-name ende-dev-database-file
                                                                     user-emacs-directory)) bindings)))
            (when filename-decider (push '(ende-worker--filename-channel . t) bindings))
            (setf (ende-worker--worker-request worker)
                  (ende-worker--print (list library function arguments bindings)))
            (if warm (ende-worker--validate worker) (ende-worker--dispatch worker))))
      ((error quit) (ende-worker--finish worker nil (error-message-string caught))))
    cancel))

(defun ende-worker-run
    (library function arguments bindings callback &optional register-cancellation filename-decider)
  "Call FUNCTION with ARGUMENTS and BINDINGS in a clean Emacs loading LIBRARY.
Always start a cold, single-use process.  CALLBACK receives a value and an
error.  REGISTER-CANCELLATION receives the cancellation function on startup
and nil when the worker finishes.  Optional FILENAME-DECIDER maps a filename
to a coding symbol or :handled, optionally paired with visiting state (nil,
clean or modified).  The function itself is never sent to the worker."
  (ende-worker--run library function arguments bindings callback register-cancellation nil filename-decider))

(defun ende-worker-run-prewarmed
    (library function arguments bindings callback &optional register-cancellation filename-decider)
  "Like `ende-worker-run', using a ready single-use project standby if possible.
Only LIBRARY `ende-tools' is eligible; all other libraries stay cold.
A claimed standby validates its code asynchronously before receiving the
request.  On validation failure, run the request in a cold worker instead."
  (if (not (eq library 'ende-tools))
      (ende-worker-run library function arguments bindings callback register-cancellation filename-decider)
    (let ((generation ende-worker--generation)
          (worker (ende-worker--checkout)))
      (unless worker (cl-incf (plist-get ende-worker--standby-stats :missed)))
      (prog1
          (ende-worker--run
           library function arguments bindings
           (lambda (value error)
             (when (and (not worker) (= generation ende-worker--generation))
               (ende-worker-prewarm))
             (funcall callback value error))
           register-cancellation worker filename-decider)
        (when (and worker (= generation ende-worker--generation))
          (ende-worker-prewarm))))))

(provide 'ende-worker)
;;; ende-worker.el ends here
