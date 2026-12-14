;;; ende-chat-benchmark-test.el --- Chat benchmark invariants -*- lexical-binding: t; -*-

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

;; Startup benchmark smoke test.

;;; Code:

(require 'ert)
(require 'ende-test-helpers)
(require 'ende-chat-benchmark)

(ert-deftest ende-chat-benchmark-reports-a-missing-title-continuation ()
  (let ((ende-test--title-prelude t)
        (ende-chat-benchmark--idle-wait-limit 3))
    (cl-letf (((symbol-function 'ende-agent--handle-title)
               (lambda (job &rest _)
                 ;; End the fixture even if the benchmark loses its idle limit.
                 (run-at-time 1 nil #'ende-queue-cancel-ids (list (ende-job-id job))))))
      (let ((message (error-message-string
                      (should-error (ende-chat-benchmark--measure-startup 2 'plain 'blank)))))
        (should (string-match-p "stalled waiting for a callback" message))
        (should (string-match-p "job [0-9]+, state running, phase title" message))))))

(ert-deftest ende-chat-benchmark-preserves-other-process-responses ()
  (dolist (command '(("cat") ("sh" "-c" "sleep .03 && printf 'Original work completed\n'")))
    (ende-chat-benchmark--call-isolated
     (lambda (_buffer)
       (insert "* Existing job\nKeep this response.\n")
       (goto-char (point-min))
       (let* (done received current
              (ende-llm-function (lambda (_messages callbacks _options)
                                   (setq done (plist-get callbacks :on-done))))
              (job (let ((ende-test--title-prelude nil)) (ende-ask ende-chat-benchmark--profile)))
              (process (make-process :name "ende-benchmark-pending-work" :command command
                                     :connection-type 'pipe :noquery t
                                     :filter (lambda (_process text)
                                               (setq received t current (ende-job-current-p job))
                                               (funcall done (list :content text))))))
         (unwind-protect
             (progn
               (when (equal command '("cat")) (process-send-string process "Original work completed\n"))
               (let ((ende-test--title-prelude t))
                 (ende-chat-benchmark--startup-sample 2 'plain 'compact-blank))
               (ende-test--wait-for (lambda () received))
               (should current)
               (should (eq (ende-job-state job) 'completed))
               (should (string-match-p "Original work completed" (buffer-string))))
           (delete-process process)))))))

(ert-deftest ende-chat-benchmark-startup-invariants ()
  (let ((ende-test--title-prelude t))
    (ende-chat-benchmark--call-isolated
     (lambda (_buffer)
       (insert "* Existing job\nLeave this running.\n")
       (goto-char (point-min))
       (let* ((ende-llm-function #'ignore)
              (job (ende-ask ende-chat-benchmark--profile))
              (report (let ((standard-output #'ignore))
                        (ende-chat-benchmark-startup-run '(2) 1 '(plain))))
              (cases (plist-get report :cases)))
         (should (ende-job-current-p job))
         (should (equal (mapcar (lambda (case) (plist-get case :variant)) cases)
                        ende-chat-benchmark-startup-variants))
         (dolist (case cases)
           (let ((sample (car (plist-get case :samples))))
             (should (equal (mapcar #'car (plist-get sample :phases))
                            (if (memq (plist-get case :variant) '(compact-named compact-blank))
                                '(title compact work)
                              '(title work))))
             (when (eq (plist-get case :variant) 'blank)
               (should (zerop (nth 1 (assq 'projection (plist-get sample :timings))))))
             (should (>= (plist-get sample :timer-lateness) 0))
             (should (>= (plist-get sample :elapsed) 0)))))))))

(ert-deftest ende-chat-benchmark-projection-skips-unrelated-roots ()
  (dolist (rounds '(0 3))
    (let ((alone (ende-chat-benchmark--projection-sample 0 rounds))
          (shared (ende-chat-benchmark--projection-sample 7 rounds)))
      (should (>= (plist-get alone :headings) 2))
      (dolist (key '(:headings :property-reads))
        (should (= (plist-get alone key) (plist-get shared key)))))))

(ert-deftest ende-chat-benchmark-stream-uses-the-requested-view ()
  (let ((editor (window-buffer)) (windows (window-list)))
    (dolist (work '(hidden visible))
      (let* ((sample (ende-chat-benchmark--projection-sample 7 3 work))
             (timings (plist-get sample :timings)))
        (should (= (cadr (assq 'projection timings)) 1))
        (should (eq (> (cadr (assq 'render timings)) 0) (eq work 'visible)))
        (should (eq (window-buffer) editor))
        (should (equal (window-list) windows))))))

(provide 'ende-chat-benchmark-test)

;;; ende-chat-benchmark-test.el ends here
