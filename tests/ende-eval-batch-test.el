;;; ende-eval-batch-test.el --- Offline operator boundary checks -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-eval-batch)

(ert-deftest ende-eval-batch-preview-uses-the-requested-config-and-only-public-tasks ()
  (let* ((config (ende-eval-plan-config)) (file (make-temp-file "ende eval '$-" nil ".json"))
         (process-environment (list (concat "EVAL_CONFIG=" file)))
         (pins `((runner_revision . ,(alist-get 'runner_revision config)) (source_revision . ,ende-eval-pilot-source-revision)
                 (harness_revision . ,(make-string 40 ?a))))
         (schedule (symbol-function 'ende-eval-plan-schedule))
         (deny (lambda (&rest _) (ert-fail "Preview attempted runtime or session preparation"))))
    (unwind-protect
        (progn
          (setf (alist-get 'repetitions config) 1 (alist-get 'active_workflows config) ["bash"]
                (alist-get 'profiles config) (vector (aref (alist-get 'profiles config) 1)))
          (write-region (json-serialize config) nil file nil 'silent)
          (cl-letf (((symbol-function 'ende-eval-plan-revisions) (lambda (_root plan) (should (equal plan config)) pins))
                    ((symbol-function 'ende-eval-plan-schedule)
                     (lambda (plan public)
                       (mapc (lambda (task) (ende-eval-plan--object task 'public '(id family prompt))) public)
                       (funcall schedule plan public)))
                    ((symbol-function 'ende-eval-box-open) deny) ((symbol-function 'ende-eval-box-build) deny)
                    ((symbol-function 'ende-eval-session-create) deny) ((symbol-function 'ende-eval-run--keys) deny))
            (should (equal (ende-eval-batch--dispatch '("config")) config))
            (let* ((preview (ende-eval-batch--dispatch '("plan"))) (rows (alist-get 'schedule preview)))
              (ende-eval-plan--object preview 'preview '(revisions trial_count schedule))
              (should (equal (alist-get 'revisions preview) pins))
              (should (= (length rows) (alist-get 'trial_count preview) (length ende-eval-pilot-tasks)))
              (cl-loop for row across rows for task across ende-eval-pilot-tasks do
                       (ende-eval-plan--object row 'public '(id block task family profile workflow repeat position))
                       (should (equal (alist-get 'task row) (alist-get 'id task)))
                       (should (equal (alist-get 'profile row) "openai-high"))
                       (should (equal (alist-get 'workflow row) "bash"))))))
      (delete-file file))))

(ert-deftest ende-eval-batch-doctor-produces-json-prerequisites-not-an-image-probe ()
  (let ((process-environment nil))
    (cl-letf (((symbol-function 'ende-eval-box-doctor)
               (lambda (ram image)
                 (should (equal ram "/mnt/ramdisk")) (should (equal image "localhost/ende-eval:1"))
                 '((status . error) (code . cgroup) (message . "Not delegated") (manager . systemd))))
              ((symbol-function 'ende-eval-box-open) (lambda (&rest _) (ert-fail "Doctor opened a store"))))
      (should (equal (ende-eval-batch--dispatch '("doctor"))
                     '((status . "error") (code . "cgroup") (message . "Not delegated") (manager . "systemd")))))))

(provide 'ende-eval-batch-test)
;;; ende-eval-batch-test.el ends here
