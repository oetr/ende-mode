;;; ende-swarm-candidate-test.el --- Swarm integration receipts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Exercise the collaboration workers and promotion path in a shared family.

;;; Code:

(require 'ende-sandbox-test)

(defmacro ende-swarm-candidate-test--with-project (&rest body)
  "Run BODY with a developer workspace and helpers to publish, assign and accept."
  (declare (indent 0) (debug body))
  `(let* ((root (make-temp-file "ende-swarm-candidate-" t))
          (host (expand-file-name "src/value" root))
          (config (ende-test--collaboration-config root 'publish_changes 'accept_changes))
          (ende--retained-jobs (make-hash-table :test #'eql))
          (owner (cl-incf ende-test--sandbox-owner))
          (developer (cl-incf ende-test--sandbox-owner))
          (parent (ende--make-job :id owner :state 'running))
          (family (ende--make-job-family :root parent :swarm (make-hash-table :test #'eq)))
          (owners (list developer owner)))
     (setf (ende-job-family parent) family)
     (puthash owner parent ende--retained-jobs)
     (puthash developer (ende--make-job :id developer :state 'running :family family) ende--retained-jobs)
     (unwind-protect
         (progn
           (make-directory (file-name-directory host))
           (with-temp-file host (insert "original"))
           (let ((work (ende-test--collaboration-start developer root config)))
             (cl-labels
                 ((publish (text)
                    (with-temp-file (expand-file-name "src/value" work) (insert text))
                    (let ((reply (ende-test--sandbox-call 'publish_changes '(:paths ["src/value"])
                                                          root config developer)))
                      (should (plist-get reply :ok))
                      (plist-get (plist-get reply :result) :changeset)))
                  (assign (id)
                    (let* ((ids (ende-tools-swarm-changesets parent config (vector id)))
                           (number (cl-incf ende-test--sandbox-owner))
                           (tester (ende--make-job :id number :family family :state 'running :parent parent
                                                  :instruction (list :changesets ids))))
                      (push number owners)
                      (puthash number tester ende--retained-jobs)
                      (ende-job-emit-event tester '(:type :queued))
                      tester))
                  (promotion (receipt)
                    (list :snapshot (plist-get receipt :snapshot) :expected_base (plist-get receipt :base)))
                  (accept (receipt)
                    (ende-test--sandbox-call 'accept_changes (promotion receipt) root config owner)))
               ,@body)))
       (mapc #'ende-test--sandbox-cleanup-owner owners)
       (delete-directory root t))))

(ert-deftest ende-swarm-candidate-promotes-only-assigned-input ()
  :tags '(integration)
  (let ((image (or (ende-test--sandbox-image) (ert-skip "Need a local rootless Podman image"))))
    (ende-swarm-candidate-test--with-project
      (setf (plist-get config :podman-image) image)
      (should-error (assign "unpublished"))
      (let* ((id (publish "chosen")) (tester (assign id)) (number (ende-job-id tester))
             (late (publish "later")))
        (dolist (args (list (list :command "true" :changesets (vector late))
                            '(:command "true" :include_local_changes t)))
          (should-not (plist-get (ende-test--sandbox-call 'run_sandbox_command args root config number) :ok)))
        (let ((result (ende-test--sandbox-run
                       '(:command "cat src/value; echo generated > src/value" :changesets "published")
                       root config number)))
          (should (equal (plist-get result :stdout) "chosen"))
          (should (equal (plist-get result :changesets) (vector id)))
          (should-not (plist-get (accept result) :ok))
          (setf (ende-job-state tester) 'completed)
          (let ((receipt (ende-tools-swarm-delivery tester)))
            (should (equal (plist-get receipt :status) "verified"))
            (should (equal (promotion receipt) (promotion result)))
            (should-not (plist-get (accept (plist-put (copy-sequence receipt) :base "wrong")) :ok))
            (should (plist-get (accept receipt) :ok))
            (should (equal (ende-snapshot--bytes host) "chosen"))
            (should (equal (ende-snapshot--bytes (expand-file-name "src/value" work)) "later"))
            (should (equal (plist-get (ende-tools-swarm-delivery tester) :status) "accepted"))))))))

(ert-deftest ende-swarm-candidate-rechecks-version-after-validation ()
  (ende-swarm-candidate-test--with-project
    (let* ((id (publish "verified")) (first (assign id)) (second nil)
           (run-worker (symbol-function 'ende-worker-run-prewarmed))
           reply release)
      (cl-letf (((symbol-function 'ende-sandbox-create)
                 (lambda (number directory _image _args temporary)
                   (should temporary)
                   (let ((sandbox (ende-test--sandbox-fixture number directory nil)))
                     (remhash number ende-sandbox--by-owner)
                     (push sandbox ende-sandbox--temporary) sandbox)))
                ((symbol-function 'ende-sandbox--ensure-container)
                 (lambda (_sandbox _command _cwd _timeout done)
                   (funcall done (ende-sandbox--result 0 "" "" nil nil) nil))))
        (let ((result (ende-test--sandbox-run '(:command "true") root config (ende-job-id first))))
          (setf (ende-job-state first) 'completed)
          (cl-letf (((symbol-function 'ende-worker-run-prewarmed)
                     (lambda (library function args bindings done register)
                       (should (eq function 'ende-tools--promotion-delta))
                       (funcall run-worker library function args bindings
                                (lambda (delta failure)
                                  (setq release (lambda () (funcall done delta failure)))) register))))
            (let ((ende-tools--execution-owner owner))
              (ende-tool-call-async 'accept_changes (promotion result) root config
                                    (lambda (value) (push value reply))))
            (ende-test--wait-for (lambda () release) :timeout 10))
          (should-not reply)
          (setq second (assign id))
          (funcall release)
          (should (= (length reply) 1))
          (should (string-match-p "superseded" (plist-get (car reply) :error)))
          (should-not (gethash (ende-project-normalize-root root) ende-tools--mutation-locks))
          (let ((next (ende-test--sandbox-run (list :command "true" :changesets (vector id))
                                              root config (ende-job-id second))))
            (should (> (plist-get next :version) (plist-get result :version)))
            (should-not (equal (plist-get result :snapshot) (plist-get next :snapshot)))
            (setf (ende-job-state second) 'cancelled)
            (ende-job-emit-event second '(:type :settled :state cancelled))
            (should (equal (plist-get (ende-tools-swarm-delivery second) :status) "cancelled"))
            (should-not (plist-get (accept next) :ok))
            (should (equal (ende-snapshot--bytes host) "original"))))))))

(provide 'ende-swarm-candidate-test)

;;; ende-swarm-candidate-test.el ends here
