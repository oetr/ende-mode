;;; ende-compact-benchmark-test.el --- Check offline checkpoint replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-compact-benchmark)
(require 'ende-memory)

(ert-deftest ende-compact-benchmark-replays-keyed-facts-across-serialized-checkpoints ()
  (let* (rejected snapshot
         (trial
          (ende-compact-benchmark-trial
           nil :respond
           (lambda (round _request)
             (pcase-let* ((`(,files . ,args) (ende-compact-benchmark--memory-events round))
                          (state (and snapshot (ende-memory-decode snapshot))))
               (dolist (file files)
                 (setq state (ende-memory-observe state (plist-get file :path) (plist-get file :source_version))))
               (when args
                 (condition-case nil
                     (setq state (car (ende-memory-update state args)))
                   (error (push round rejected))))
               (setq snapshot (ende-memory-encode state))))))
         (score (plist-get trial :literals)))
    (should (equal rejected '(11)))
    (should (= (plist-get trial :prefix_checks) 14))
    (should (= (plist-get score :kept) (plist-get score :active) 111))
    (should (= (plist-get score :retired) 27))
    (should (zerop (plist-get score :stale)))
    (should (= (plist-get score :retrieved) (plist-get score :lookup_probes) 22))))

(ert-deftest ende-compact-benchmark-hybrid-charges-updates-not-copied-state ()
  (let* ((trial (ende-compact-benchmark-trial nil :hybrid t))
         (score (plist-get trial :literals)) (updates (plist-get trial :updates)))
    (should (= (plist-get trial :prefix_checks) 14))
    (should (= (plist-get score :kept) (plist-get score :active) 111))
    (should (= (plist-get score :retired) 27))
    (should (zerop (plist-get score :stale)))
    (should (= (plist-get score :retrieved) (plist-get score :lookup_probes) 22))
    (should (= (plist-get updates :calls) 6))
    (should (= (plist-get updates :rejected) 1))
    (should (< 0 (plist-get updates :peak_memory) 1000))
    (should (< 0 (plist-get trial :visible_output) (plist-get updates :copied)))
    (should (< 0 (plist-get updates :arguments) (plist-get trial :generated_total)))
    (should (= (plist-get trial :generated_total) (+ (plist-get trial :visible_output) (plist-get updates :arguments))))))

(ert-deftest ende-compact-benchmark-charges-only-the-unbroken-prefix ()
  (let ((usage (list :cached 0 :uncached 0))
        (work '("schemas" "AB" "CD" "EF"))
        (changed '("schemas" "AB" "X" "EF")))
    (ende-compact-benchmark--charge usage work changed #'length)
    (should (equal usage '(:cached 2 :uncached 3)))
    (should-error (ende-compact-benchmark--charge usage work changed #'length t))
    (ende-compact-benchmark--charge usage work '("other schemas" "AB" "CD" "EF") #'length)
    (should (equal usage '(:cached 2 :uncached 9)))))

(ert-deftest ende-compact-benchmark-replays-accepted-overruns-and-retrieves-original-results ()
  (let* ((rounds ende-compact-benchmark--rounds)
         (sample (lambda (i) (format "Saved %02d: invoice-retry-244" i)))
         (trial
          (ende-compact-benchmark-trial
           5 :counter #'length
           :respond (lambda (round request)
                      (when (> round 1)
                        (let ((checkpoint (cl-find "assistant" request :key #'ende-content-role :test #'equal)))
                          (should (string-search (funcall sample (1- round)) (ende-content-body checkpoint)))))
                      (list :content (funcall sample round) :finish-reason "stop"))))
         (score (plist-get trial :literals)))
    (should (= (plist-get trial :visible_output) (* rounds (length (funcall sample 1)))))
    (should (= (plist-get trial :over_target) rounds))
    (should (= (plist-get score :kept) rounds))
    (should (= (plist-get score :retrieved) rounds))
    (should (< rounds (plist-get score :lookup_probes)))))

(ert-deftest ende-compact-benchmark-recent-notes-trade-retention-for-size ()
  (let* ((full (ende-compact-benchmark-trial nil))
         (small (ende-compact-benchmark-trial 2000))
         (all (plist-get full :literals)) (recent (plist-get small :literals)))
    (should (> (plist-get full :peak) 16000))
    (should (<= (plist-get small :peak) 2000))
    (should (= (plist-get all :active) (plist-get all :kept)))
    (should (= (plist-get all :retired) (plist-get all :stale)))
    (should (< (plist-get recent :kept) (plist-get all :kept)))
    (should (< (plist-get recent :retrieved) (plist-get all :retrieved)))))

(ert-deftest ende-compact-benchmark-carries-current-state-within-the-budget ()
  (let* ((only (ende-compact-benchmark-trial nil :structured t))
         (small (ende-compact-benchmark-trial 2000 :structured t)))
    (dolist (trial (list only small))
      (let ((score (plist-get trial :literals)))
        (should (= (plist-get score :kept) (plist-get score :active)))
        (should (zerop (plist-get score :stale)))
        (should (= (plist-get score :lookup_probes) (plist-get score :retrieved)))))
    (should (zerop (plist-get (plist-get only :literals) :details)))
    (should (> (plist-get (plist-get small :literals) :details) 0))
    (should (< 0 (plist-get only :visible_output) (plist-get small :visible_output)))
    (should (<= (plist-get small :peak) 2000))))

(provide 'ende-compact-benchmark-test)
;;; ende-compact-benchmark-test.el ends here
