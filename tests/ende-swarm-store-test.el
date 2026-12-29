;;; ende-swarm-store-test.el --- Swarm archive tests -*- lexical-binding: t; -*-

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

;; Tests for project-local swarm checkpoints and worker history.

;;; Code:

(require 'ert)
(require 'ende-swarm-store)

(defmacro ende-swarm-store-test--with-project (&rest body)
  (declare (indent 0) (debug t))
  `(let ((directory (make-temp-file "ende-swarm-" t))
         (ende-tool-store-file ende-tool-store--default-file))
     (unwind-protect
         (with-temp-buffer
           (setq default-directory (file-name-as-directory directory)
                 buffer-file-name (expand-file-name "chat.org" directory))
           ,@body)
       (delete-directory directory t))))

(defun ende-swarm-store-test--start (id &optional root)
  (let ((job (ende--make-job :id 1 :type 'chat :title "Plan" :state 'running
                             :access-policy (list :root root)
                             :instruction (list :tool-store-file (ende-tool-store--filename)))))
    (setf (ende-job-family job)
          (ende--make-job-family :root job :origin (current-buffer) :swarm (make-hash-table)
                                 :source-file buffer-file-name :source-line 7 :request-id id :question-id "q"))
    (ende-swarm-store-start job)
    job))

(ert-deftest ende-test/swarm-store-default-is-project-local-and-frozen ()
  (ende-swarm-store-test--with-project
    (let* ((root (expand-file-name "project")) (file (expand-file-name ".ende/tool-payloads.sqlite3" root)))
      (make-directory root)
      (should-not (ende-swarm-store-runs root))
      (should-not (file-exists-p file))
      (let* ((job (ende-swarm-store-test--start "request" root)) (ende--active-jobs (list job)))
        (should (equal (gethash :store-file (ende-job-swarm job)) file))
        (should (= (file-modes file) #o600))
        (should (equal (ende-tool-store--filename) ende-tool-store--default-file))
        (let ((ende-tool-store-file file))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (should-error (ende-tool-store-purge) :type 'user-error)))
        (ende-swarm-store-test--start "other" root)
        (with-temp-buffer
          (setq-local ende-tool-store-file (expand-file-name "unrelated.sqlite"))
          (ende-swarm-store-checkpoint job "{\"goal\":\"λ\"}" "ab12" "cancelled")
          (should-not (file-exists-p ende-tool-store-file)))
        (let* ((runs (ende-swarm-store-runs root)) (latest (car runs)))
          (should (equal (mapcar (lambda (row) (plist-get row :run-id)) runs) '("request" "other")))
          (should (equal (ende-swarm-store-runs root latest) (cdr runs)))
          (should (equal (mapcar (lambda (k) (plist-get latest k))
                                 '(:question-id :source-file :source-line :board :head :status))
                         (list "q" buffer-file-name 7 "{\"goal\":\"λ\"}" "ab12" "cancelled"))))))))

(ert-deftest ende-test/swarm-store-shared-document-keeps-project-and-chat-boundaries ()
  (ende-swarm-store-test--with-project
    (let ((ende-tool-store-file (expand-file-name "configured.sqlite"))
          (other (expand-file-name "other")) (shared (expand-file-name "shared.sqlite")))
      (make-directory other)
      (org-mode)
      (insert "#+ENDE_TOOL_STORE_FILE: shared.sqlite\n")
      (ende-tool-store--initialize-buffer)
      (ende-tool-store-append-events "r" "q" 0 '(("response" "chat body")))
      (should-not (ende-swarm-store-runs directory))
      (ende-swarm-store-checkpoint (ende-swarm-store-test--start "r") nil "a" "completed")
      (ende-swarm-store-checkpoint (ende-swarm-store-test--start "r" other) nil "b" "failed")
      (should (equal (plist-get (car (ende-swarm-store-runs directory)) :head) "a"))
      (should (equal (plist-get (car (ende-swarm-store-runs other)) :head) "b"))
      (should (equal (ende-tool-store-read-events "r" "q" 1) '(("response" "chat body"))))
      (should-not (file-exists-p ende-tool-store-file))
      (with-temp-buffer
        (let ((ende-tool-store-file shared))
          (should (equal (plist-get (car (ende-swarm-store-runs directory)) :head) "a")))))))

(ert-deftest ende-test/swarm-store-archives-only-finalized-readable-worker-history ()
  (ende-swarm-store-test--with-project
    (let* ((job (ende-swarm-store-test--start "run"))
           (child (ende--make-job :type 'agent :parent job :family (ende-job-family job) :id 2 :title "Inspect"
                                  :instruction '(:role worker :task "Check" :token "secret")))
           (transcript (ende-job-ensure-transcript child))
           (ende-transcript-change-functions
            (list (lambda (_tape entry change) (ende-swarm-store-record child entry change))))
           (run (car (ende-swarm-store-runs directory)))
           (call (list :name "inspect" :arguments (json-serialize '(:x "λ")) :execution-id "2:7" :id "provider-call")))
      (ende-transcript-append transcript 'capabilities "private policy" nil 'complete)
      (ende-transcript-begin-response transcript)
      (dotimes (_ 20) (ende-transcript-event transcript '(:type :delta :channel :content :text "draft")))
      (should (length= (plist-get (ende-swarm-store-history run 2) :entries) 1))
      (ende-transcript-accept transcript '(:content "Ready" :thinking "private") (list call))
      (ende-transcript-tool-result transcript call "λ😺\0yes")
      (ende-transcript-tool-result transcript '(:name "user_guidance" :id "guide") "Focus")
      (ende-transcript-begin-response transcript)
      (ende-transcript-accept transcript '(:content "Done") nil nil t)
      (ende-transcript-finish transcript 'completed)
      (setf (ende-job-transcript child) nil (ende-job-family-swarm (ende-job-family job)) nil)
      (let* ((agent (car (ende-swarm-store-agents run)))
             (page (ende-swarm-store-history run 2))
             (events (plist-get page :entries)))
        (should-not (plist-get page :next-entry))
        (should (equal (mapcar (lambda (key) (plist-get agent key)) '(:agent :role :parent)) '(2 "worker" 1)))
        (should (equal (mapcar (lambda (row) (list (plist-get row :kind) (plist-get row :text))) events)
                       '(("user" "Check") ("assistant" "Ready") ("tool-call" "{\"x\":\"λ\"}")
                         ("tool-result" "λ😺\\000yes") ("user" "Focus") ("assistant" "Done") ("status" ""))))
        (dolist (i '(2 3))
          (should (equal (plist-get (aref events i) :tool) "inspect"))
          (should (equal (plist-get (aref events i) :call-id) "2:7")))
        (should (equal (plist-get (aref events 6) :status) "completed"))
        (should (length= (plist-get (ende-swarm-store-history run 3) :entries) 0))))))

(ert-deftest ende-test/swarm-store-pages-reassemble-large-results-after-reopening ()
  (ende-swarm-store-test--with-project
    (let* ((job (ende-swarm-store-test--start "run"))
           (child (ende--make-job :type 'agent :parent job :family (ende-job-family job) :id 2
                                  :instruction '(:role worker :task "Read it")))
           (text (concat (make-string 8200 ?λ) "end"))
           (entry (ende-transcript-tool-result (ende-job-ensure-transcript child) '(:name "read_file") text)))
      (ende-swarm-store-record child entry 'replace)
      (with-temp-buffer
        (let* ((run (car (ende-swarm-store-runs directory)))
               (page (ende-swarm-store-history run 2 0 0 10))
               (part (aref (plist-get page :entries) 1)))
          (should (equal (plist-get part :text) "λλλ"))
          (should (equal (plist-get page :next-entry) (plist-get part :entry)))
          (should (= (plist-get page :next-offset) 3))
          (should-error (ende-swarm-store-history run 2 0 0 -1) :type 'user-error))
        (cl-letf (((symbol-function 'completing-read) (lambda (_prompt choices &rest _) (caar choices)))
                  ((symbol-function 'pop-to-buffer) #'identity))
          (let ((viewer (ende-swarm-history directory)))
            (unwind-protect
                (with-current-buffer viewer
                  (should buffer-read-only)
                  (should-not (search-forward "end" nil t))
                  (button-activate (next-button (point-min)))
                  (goto-char (point-min))
                  (should (search-forward text nil t))
                  (should-not (next-button (point-min))))
              (kill-buffer viewer))))))))

(provide 'ende-swarm-store-test)
;;; ende-swarm-store-test.el ends here
