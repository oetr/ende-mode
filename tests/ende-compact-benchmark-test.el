;;; ende-compact-benchmark-test.el --- Check offline checkpoint replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-compact-benchmark)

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
