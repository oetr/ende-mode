;;; ende-eval-pilot.el --- Host-only repository Q&A pilot keys -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only id, family and prompt are public to a trial planner.  Never put
;; this module, a claim, a proof, or a review in the solver's workspace.

;;; Code:

(require 'cl-lib)

(defconst ende-eval-pilot-source-revision "c589b16a679008fb4418d0d39e70032c3dfa8840")

(defconst ende-eval-pilot-tasks
  (let ((speech "lisp/ende-speech.el") (st "tests/ende-speech-test.el")
        (chat "lisp/ende-chat.el") (ct "tests/ende-chat-output-test.el")
        (queue "lisp/ende-queue.el") (ws "lisp/ende-responses-ws.el")
        (codex "lisp/ende-codex.el") (wt "tests/ende-responses-ws-test.el"))
    (cl-flet ((s (path from &optional to) `((path . ,path) (start . ,from) (end . ,(or to from))))
              (fact (id claim &rest alternatives)
                `((id . ,id) (claim . ,claim) (proofs . ,(vconcat alternatives))))
              (task (id family prompt facts)
                `((id . ,id) (family . ,family) (prompt . ,prompt) (facts . ,facts))))
      (let ((dictation
             (vector
              ;; The test observes the stopped recorder *after* accept.  Only the
              ;; implementation establishes the order relative to insertion.
              (fact "stop-before-insert" "Capture stops before insertion is attempted; the microphone is no longer recording."
                    (vector (s speech 622) (s speech 627)))
              (fact "preserved-buffer" "The transcript text survives in the dictation buffer named by the insertion error."
                    (vector (s speech 629 631) (s speech 633 635))
                    (vector (s st 1016 1019) (s speech 634 635))))))
        (vector
         (task "dictation-message" "dictation-recovery"
               "I got the message ‘Insertion failed; transcript preserved in …’ after accepting dictation. Is the microphone still recording, and where can I recover my words?"
               dictation)
         (task "dictation-paraphrase" "dictation-recovery"
               "I finished dictating, but Ende couldn’t put my words back into the original document. Is it still capturing audio, and where did my text go?"
               dictation)
         (task "abort-follow-up" "chat-cancellation"
               "I opened an earlier Work drawer, queued a follow-up, then aborted it before it ran. What happens to the drawer I opened and to the pending reply?"
               (vector
                (fact "earlier-drawer" "The earlier Work drawer stays open; cancellation does not refold it."
                      (vector (s ct 145) (s ct 148 149) (s ct 151))
                      (vector (s ct 140) (s chat 3963 3964)))
                (fact "queued-cancelled" "The queued follow-up job is cancelled before dispatch."
                      (vector (s ct 149 150)))
                (fact "placeholder-failed" "Its pending reply placeholder is retained and marked FAILED."
                      (vector (s ct 149) (s ct 152 153))
                      (vector (s chat 5211 5215) (s chat 3949 3950)))
                (fact "drawer-scope" "Only that heading's property drawer is folded, and only if every literal key is Ende-reserved."
                      (vector (s chat 3963 3964) (s chat 702 704))
                      (vector (s chat 3963 3964) (s chat 709 711) (s chat 713))
                      (vector (s ct 152 156) (s chat 702 704)))))
         (task "resume-immediate-jobs" "queue-fairness"
               "I resume 100 jobs that can finish immediately. When does Ende give Emacs a turn, how does it resume, and can an old wake-up start new jobs after I abort and refill the queue?"
               (vector
                (fact "bounded-turn" "Between jobs, after at least one dispatch, yield at 16 dispatches OR 20 ms elapsed, whichever comes first."
                      (vector (s queue 1289) (s queue 1298 1300) (s queue 1305 1306)))
                (fact "continuation" "A yield schedules a one-shot 10 ms timer that continues queue processing."
                      (vector (s queue 1308 1310) (s queue 1279 1281)))
                (fact "stale-wakeup" "Abort advances the generation and cancels/clears the timer; an old generation cannot dispatch refilled work."
                      (vector (s queue 1517 1520) (s queue 1279 1281)))))
         (task "retry-interrupted-ws" "responses-retry"
               "An existing Responses WebSocket closes with code 1012 after streaming text and half a tool call. Assuming a retry is allowed and succeeds, what input is resent, and which fragments enter the final result?"
               (vector
                (fact "retry-input" "The retry rebuilds the request from full retained logical input, not just a previous-response suffix."
                      (vector (s ws 625 626) (s ws 635 636))
                      (vector (s ws 515 516) (s ws 521 523) (s wt 413) (s wt 426) (s wt 429 430))
                      (vector (s ws 823 824) (s ws 625 626)))
                (fact "partial-separate" "Interrupted output may be reported separately as a partial result."
                      (vector (s codex 1889 1890)))
                (fact "successful-only" "Only the successful attempt contributes final output; neither abandoned text nor the unfinished tool call is included."
                      (vector (s codex 1891 1892) (s codex 1835 1836) (s codex 1839 1840))
                      (vector (s wt 418 420) (s wt 426) (s wt 442 443)))))))))
  "Private pilot-v1 tasks, vetted only at `ende-eval-pilot-source-revision'.
Each fact requires all spans in one proof vector, not all alternatives.")

(defun ende-eval-pilot-for-revision (revision)
  "Return the private pilot tasks only for the exact vetted source REVISION."
  (unless (equal revision ende-eval-pilot-source-revision)
    (error "Unvetted pilot source revision"))
  ende-eval-pilot-tasks)

(provide 'ende-eval-pilot)
;;; ende-eval-pilot.el ends here
