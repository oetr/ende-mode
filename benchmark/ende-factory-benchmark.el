;;; ende-factory-benchmark.el --- Measure factory intake and retry -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Batch-only development harness; use the ERT suite's disposable factory,
;; real crash writer and SQLite instrumentation.  Run against either revision:
;; emacs -Q --batch -L REVISION/lisp -L tests -L benchmark \
;;   -l ende-factory-benchmark -f ende-factory-benchmark-run
;; Use the SAME tests/ and benchmark/ from the updated checkout for both.
;; Registration, seeding, crash injection, GC and validation are not timed.
;; Each timed command includes the actual Org submission/receipt display.

;;; Code:

(require 'ende-factory-test)

(defconst ende-factory-benchmark--cases
  '((small       10  1       0       0)
    (headings   100  1       0       0)
    (headings  1000  1       0       0)
    (factories   10  8       0       0)
    (factories   10 32       0       0)
    (archived    10  1 1048576       0)
    (archived    10  1 8388608       0)
    (capture     10  1       0 1048576)
    (combined  1000 32 8388608 1048576)
    (persist     10  1       0       0 persist)
    (persist   1000 32 8388608 1048576 persist)
    (rollback    10  1       0       0 hot)
    (rollback  1000 32 8388608 1048576 hot)))

(defun ende-factory-benchmark--image (directory name bytes)
  "Create a valid SVG of exactly BYTES in DIRECTORY as NAME."
  (let ((head "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"2\" height=\"3\"><rect width=\"2\" height=\"3\"/>")
        (tail "</svg>"))
    (ende-file-write-new (expand-file-name name directory)
                         (concat head (make-string (- bytes (length head) (length tail)) ?\s) tail) 'us-ascii)))

(defun ende-factory-benchmark--sample (case)
  "Measure a fresh submit, retry and known receipt on a new fixture for CASE."
  (pcase-let ((`(,_ ,headings ,registrations ,prior ,new . ,mode) case))
    (ende-test--with-factory
      (let ((make-backup-files nil) (auto-save-default nil)
            (user-emacs-directory (expand-file-name "emacs/" fixture))
            (ende-tool-store-file (expand-file-name "tools.sqlite3" fixture)))
        ;; Distinct registered config and input files, not duplicate rows in
        ;; one source tree.  Each additional factory has its own directory.
        (dotimes (i (1- registrations))
          (let* ((name (format "extra-%d" i)) (tree (expand-file-name name fixture))
                 (cfg (expand-file-name "factory.org" tree)) (input (expand-file-name "requests.org" tree)))
            (make-directory tree) (copy-file config cfg) (copy-file other input)
            (ende-factory-register name cfg (list input))))
        (when (> prior 0)
          (with-current-buffer (find-file-noselect other)
            (goto-char (point-max))
            ;; Grow the archive with individually valid one-MiB attachments,
            ;; without changing the real artifact validator's size limits.
            (cl-loop with remaining = prior for i from 0 while (> remaining 0)
                     for size = (min 1048576 remaining) for name = (format "prior-%d.svg" i)
                     do (ende-factory-benchmark--image dir name size)
                     (insert (format "[[file:./%s]]\n" name)) (cl-decf remaining size))
            (save-buffer)
            (let* ((id (save-current-buffer (ende-factory-submit)))
                   (ticket (ende-factory-store-ticket id)))
              (cl-assert (= prior (cl-loop for row in (plist-get ticket :artifacts) sum (nth 2 row))))
              (kill-buffer (format "*ende factory %s*" id)))))
        (when (> new 0) (ende-factory-benchmark--image dir "new.svg" new))
        (with-temp-file source
          (insert (ende-test--chat-config-block '((factory studio))))
          (dotimes (i (1- headings)) (insert (format "* Unrelated %d\nBody.\n" i)))
          (insert "* Benchmark request\nBody.\n" (if (> new 0) "[[file:./new.svg]]\n" "")))
        (with-current-buffer (find-file-noselect source)
          (goto-char (point-max))
          (cl-flet ((run (function)
                      (pcase (car mode)
                        ('hot (ende-test--factory-crash-writer))
                        ('persist (ende-test--factory-inactive-journal)))
                      (garbage-collect)
                      (ende-test--factory-measure function)))
            (let* ((submit (lambda () (save-current-buffer (ende-factory-submit))))
                   (fresh (run submit)) (retry (run submit)) (id (plist-get fresh :value))
                   (known (run (lambda () (save-current-buffer (ende-factory-open-ticket id)))))
                   (ticket (ende-factory-store-ticket id)))
              (cl-assert (equal id (plist-get retry :value)))
              (cl-assert (equal id (org-entry-get nil ende-org-factory-ticket-property)))
              (cl-assert (equal '("accepted") (mapcar #'car (plist-get ticket :events))))
              (cl-assert (= new (or (nth 2 (car (plist-get ticket :artifacts))) 0)))
              (kill-buffer (format "*ende factory %s*" id))
              (list fresh retry known))))))))

(defun ende-factory-benchmark-run (&optional samples cases)
  "Report median milliseconds and actual SQLite IO over SAMPLES per CASES."
  (let ((samples (or samples 3)) (inhibit-message t))
    ;; Warm common Org/SQLite/receipt code once, not the measured fixtures.
    (ende-factory-benchmark--sample '(warmup 2 1 0 0))
    (princ (format "Emacs %s; SQLite %s; %d independent fixtures per row\n" emacs-version (sqlite-version) samples))
    (princ "(case headings factories prior_B capture_B) command (original_opens copies scratch_opens raw_helpers) median_ms\n")
    (dolist (case (or cases ende-factory-benchmark--cases))
      (let ((runs (cl-loop repeat samples collect (ende-factory-benchmark--sample case))))
        (cl-loop for phase in '(fresh retry known) for index from 0 do
          (let* ((results (mapcar (lambda (run) (nth index run)) runs))
                 (counts (delete-dups (mapcar (lambda (r) (mapcar (lambda (k) (plist-get r k))
                                                                   '(:opens :copies :scratch-opens :helpers))) results)))
                 (times (sort (mapcar (lambda (r) (plist-get r :seconds)) results) #'<))
                 (ms (* 500.0 (+ (nth (/ samples 2) times) (nth (/ (1- samples) 2) times)))))
            (cl-assert (= 1 (length counts)))
            (princ (format "%S %s %S %.2f\n" (seq-take case 5) phase (car counts) ms))))))))

(provide 'ende-factory-benchmark)
;;; ende-factory-benchmark.el ends here
