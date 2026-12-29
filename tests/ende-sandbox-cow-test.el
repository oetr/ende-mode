;;; ende-sandbox-cow-test.el --- Private workspace storage tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Exercise the copy path everywhere and the rootless mount across workers
;; where the host permits it.  No container image is needed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ende-sandbox)
(require 'ende-test-wait)

(cl-defmacro ende-test--cow-fixture ((base workspace blob entries) &body body)
  "Run BODY with BASE, empty WORKSPACE and two ENTRIES sharing one BLOB."
  (declare (indent 1))
  (let ((root (gensym)))
    `(let* ((,root (make-temp-file "ende-cow-" t))
            (,base (expand-file-name "sandbox" ,root))
            (,workspace (expand-file-name "workspace" ,base))
            (,blob (expand-file-name "blob" ,root))
            (,entries (list (list "src/~/a" ,blob #o754) (list "b" ,blob #o754))))
       (unwind-protect
           (progn
             (make-directory ,workspace t)
             (write-region "original" nil ,blob nil 'silent)
             (set-file-modes ,blob #o754)
             ,@body)
         (ende-sandbox--cleanup ,base)
         (delete-file ,blob)
         (delete-directory ,root)))))

(defun ende-test--cow-original (file)
  "Assert FILE remains the original snapshot."
  (should (equal (file-modes file) #o754))
  (should (equal (with-temp-buffer (insert-file-contents-literally file)
                                   (buffer-string))
                 "original")))

(defun ende-test--cow-edit (workspace blob)
  "Edit and delete private files in WORKSPACE without changing BLOB."
  (let ((a (expand-file-name "src/~/a" workspace))
        (b (expand-file-name "b" workspace)))
    (ende-test--cow-original a)
    (should-not (file-equal-p a blob))
    (should-not (file-symlink-p a))
    (write-region "edited" nil a nil 'silent)
    (set-file-modes a #o600)
    (should (equal (with-temp-buffer (insert-file-contents-literally a)
                                     (buffer-string))
                   "edited"))
    (should (= (file-modes a) #o600))
    (ende-test--cow-original b)
    (delete-file b)
    (should-not (file-exists-p b))
    (ende-test--cow-original blob)))

(ert-deftest ende-test/sandbox-cow-private-copy ()
  (ende-test--cow-fixture (base workspace blob entries)
    (cl-letf (((symbol-function 'ende-sandbox--overlay-program) #'ignore))
      (should (eq (ende-sandbox-materialize workspace entries) 'copy)))
    (should-not (file-exists-p (expand-file-name "lower" base)))
    (ende-test--cow-edit workspace blob)))

(ert-deftest ende-test/sandbox-cow-failed-mount-falls-back ()
  (ende-test--cow-fixture (base workspace blob entries)
    (let ((lower (expand-file-name "lower" base)) attempted)
      (cl-letf (((symbol-function 'ende-sandbox--overlay-program) (lambda (&rest _) "mock"))
                ((symbol-function 'ende-sandbox--mounted-p) #'ignore)
                ((symbol-function 'call-process)
                 (lambda (&rest _)
                   (setq attempted t)
                   (should (directory-empty-p workspace))
                   (should (file-equal-p (expand-file-name "src/~/a" lower) blob))
                   1)))
        (should (eq (ende-sandbox-materialize workspace entries) 'copy)))
      (should attempted)
      (should-not (file-exists-p lower))
      (ende-test--cow-edit workspace blob))))

(ert-deftest ende-test/sandbox-cow-cancelled-mount-cleanup-is-retryable ()
  (ende-test--cow-fixture (base workspace blob entries)
    (let (recursed unmount)
      (cl-letf (((symbol-function 'ende-sandbox--overlay-program) (lambda (&rest _) "mock"))
                ((symbol-function 'call-process) (lambda (&rest _) "killed")))
        (should-error (ende-sandbox-materialize workspace entries)))
      (dolist (status '(1 0))
        (cl-letf (((symbol-function 'ende-sandbox--mounted-p) (lambda (_) t))
                  ((symbol-function 'executable-find) #'identity)
                  ((symbol-function 'call-process)
                   (lambda (&rest args) (setq unmount args) status))
                  ((symbol-function 'ende-sandbox--delete-tree)
                   (lambda (_) (setq recursed t))))
          (should-error (ende-sandbox--cleanup base))))
      (should (equal unmount (list "fusermount3" nil nil nil "-u" "--" workspace)))
      (should-not recursed)
      (should (file-directory-p workspace))
      (cl-letf (((symbol-function 'ende-sandbox--mounted-p) #'ignore))
        (ende-sandbox--cleanup base))
      (should-not (file-exists-p base))
      (ende-test--cow-original blob))))

(ert-deftest ende-test/sandbox-cow-rejects-symlink-and-mode-mismatch ()
  (ende-test--cow-fixture (base workspace blob entries)
    (let ((link (expand-file-name "link" base)))
      (make-symbolic-link blob link)
      (cl-letf (((symbol-function 'ende-sandbox--overlay-program) #'ignore))
        (dolist (entry (list (list "a" link #o754) (list "b" blob #o777)
                             (list "../escape" blob #o754)))
          (should-error (ende-sandbox-materialize workspace (list entry))))
        (should (directory-empty-p workspace))
        (make-symbolic-link blob (expand-file-name "b" workspace))
        (should-error (ende-sandbox-materialize workspace entries)))
      (ende-test--cow-original blob))))

(defun ende-test--cow-worker (function &rest arguments)
  "Run storage FUNCTION with ARGUMENTS in a single-use worker."
  (let* ((done nil) (value nil) (failure nil)
         (cancel (ende-worker-run
                  'ende-sandbox function arguments nil
                  (lambda (result err) (setq value result failure err done t)))))
    (unwind-protect
        (progn
          (ende-test--wait-for (lambda () done) :description "sandbox storage worker")
          (should-not failure)
          value)
      (unless done (funcall cancel)))))

(ert-deftest ende-test/sandbox-cow-rootless-overlay-across-workers ()
  :tags '(integration)
  (skip-unless (and (file-directory-p "/dev/shm") (file-writable-p "/dev/shm")))
  (let ((temporary-file-directory "/dev/shm/"))
    (ende-test--cow-fixture (base workspace blob entries)
      (skip-unless (eq (ende-test--cow-worker #'ende-sandbox-materialize workspace entries)
                       'overlay))
      (let* ((peer (make-temp-file "ende-cow-peer-" t))
             (other (expand-file-name "workspace" peer))
             (upper (expand-file-name "upper/src/~/a" base)))
        (unwind-protect
            (progn
              (make-directory other)
              (should (eq (ende-sandbox-materialize other entries) 'overlay))
              (dolist (dir (list base peer))
                (should (file-equal-p (expand-file-name "lower/src/~/a" dir) blob)))
              (should-not (file-exists-p upper))
              (ende-test--cow-edit workspace blob)
              (should (file-exists-p upper))
              (ende-test--cow-worker #'ende-sandbox--cleanup base)
              (should-not (ende-sandbox--mounted-p workspace))
              (should-not (file-exists-p base))
              (ende-test--cow-original (expand-file-name "src/~/a" other))
              (ende-test--cow-original (expand-file-name "b" other))
              ;; An immediate unlink after rename must not reveal the original.
              (let ((sandbox (ende-sandbox--create :workspace other)))
                (ende-sandbox-sync-file sandbox blob "src/~/a")
                (ende-sandbox-delete-file sandbox "src/~/a")
                (should-not (file-exists-p (expand-file-name "src/~/a" other)))))
          (ende-sandbox--cleanup peer))
        (ende-test--cow-original blob)))))

(provide 'ende-sandbox-cow-test)
;;; ende-sandbox-cow-test.el ends here
