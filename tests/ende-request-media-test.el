;;; ende-request-media-test.el --- Captured media worker inputs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Check what crosses the worker pipe, what reaches the provider, and when
;; private media files disappear.

;;; Code:

(require 'ende-test-helpers)
(require 'ende-request)
(require 'ende-openrouter-batch)

(defun ende-request-media-test--audio ()
  "Return a captured MP3 with a payload larger than a small worker frame."
  (ende-artifact-audio-part "same.mp3" "audio/mpeg"
                            (concat (unibyte-string #xff #xfb #x90 0) (make-string 65536 0))))

(defun ende-request-media-test--files ()
  "Return active media paths."
  (mapcar (lambda (entry) (plist-get (ende-request-retained-source entry) :file)) ende-request--media-files))

(ert-deftest ende-request-media-check-and-prepare-reuse-exact-captures ()
  :tags '(integration)
  (skip-unless (ignore-errors (ende-file-ram-directory)))
  (ende-test--with-capture-job (job)
    (let* ((ende-request--media-files nil)
           (profile (list :job-id (ende-job-id job) :model "fixture" :api 'openai-responses
                          :service 'openai-codex :codex-session-id "cache-key"))
           (file (make-temp-file "ende-source-" nil ".txt" "deferred text"))
           (audio (ende-request-media-test--audio))
           (image (ende-artifact-raster-part
                   "/not/a/source.png" "image/png"
                   (base64-decode-string
                    "iVBORw0KGgoAAAANSUhEUgAAAAIAAAADCAIAAAA2iEnWAAAAFElEQVQI12NkYPjPwMDAxMDAgKAAEkIBBbnAb5QAAAAASUVORK5CYII=")))
           (call (ende-transcript-startup-call (ende-job-transcript job) (ende-job-id job)
                                               '(:name "view_image" :arguments "{}")))
           (messages (list (ende-agent--startup-observation job call (list image))
                           (list "user" (ende-artifact-file-part file 0) audio)))
           (original (copy-tree messages))
           (expected (ende-codex--request-body (ende-request-resolve-messages messages) profile))
           (print-frame (symbol-function 'ende-worker--print))
           frames wire failure
           (life (ende-transport-session-create nil (lambda (err) (setq failure err)))))
      (unwind-protect
          (cl-letf (((symbol-function 'ende-worker--print)
                     (lambda (value &optional ascii)
                       (let ((frame (funcall print-frame value ascii)))
                         (when (eq (car-safe value) 'ende-request) (push frame frames))
                         frame))))
            (setf (ende-job-instruction job) '(:injection-included t) (ende-job-profile job) profile)
            (ende-chat--with-checked-files
             job messages
             (lambda ()
               (ende-request-prepare
                life 'ende-codex #'ende-codex--request-body messages profile nil
                (lambda (data _body _record) (setq wire (ende-artifact--read-bytes (plist-get data :file)))))))
            (ende-test--wait-for (lambda () (or wire failure (ende-job-terminal-p job))))
            (should-not failure)
            (should (equal wire (encode-coding-string (json-encode expected) 'utf-8)))
            (should (equal (alist-get :prompt_cache_key expected) "cache-key"))
            (should (equal messages original))
            (should (= (length frames) 2))
            (let ((files (ende-request-media-test--files)))
              (should (= (length files) 2))
              (dolist (path files)
                (should (= (file-modes path) #o600))
                (dolist (frame frames)
                  (should (< (string-bytes frame) 4096))
                  (should (string-search path frame))))
              (ende-job-emit-event job '(:type :settled :state completed))
              (dolist (path files) (should-not (file-exists-p path)))))
        (ende--invoke-cancellation (ende-job-cancel-function job))
        (ende-transport-session-cleanup life)
        (ende-request--clear-media)
        (delete-file file)))))

(ert-deftest ende-request-media-batch-uses-request-lifetime-not-first-job ()
  :tags '(integration)
  (skip-unless (ignore-errors (ende-file-ram-directory)))
  (ende-test--with-capture-job (job)
    (let* ((ende-request--media-files nil)
           (profile (list :job-id (ende-job-id job) :model "batch" :batch-endpoint "/chat/completions"))
           (messages (list (list "user" (ende-request-media-test--audio))))
           (members (list (list :custom-id "one" :messages messages)
                          (list :custom-id "two" :messages messages)))
           (expected (ende-openrouter-batch--body members profile))
           wire failure
           (life (ende-transport-session-create nil (lambda (err) (setq failure err)))))
      (unwind-protect
          (progn
            (ende-request-prepare
             life 'ende-openrouter-batch #'ende-openrouter-batch--body members profile nil
             (lambda (data _body _record) (setq wire (ende-artifact--read-bytes (plist-get data :file)))) nil t)
            (let ((files (ende-request-media-test--files)))
              (should (= 2 (length (delete-dups files))))
              (ende-test--wait-for (lambda () (or wire failure)))
              (should-not failure)
              (should (equal wire (encode-coding-string (json-encode expected) 'utf-8)))
              (dolist (path files) (should-not (file-exists-p path)))))
        (ende-transport-session-cleanup life)
        (ende-request--clear-media)))))

(ert-deftest ende-request-media-shares-only-within-job-until-last-worker-stops ()
  (skip-unless (ignore-errors (ende-file-ram-directory)))
  (ende-test--with-capture-job (job)
    (let ((ende-request--media-files nil)
          (other (ende--make-job :id 43 :state 'running))
          lives stopped)
      (puthash 43 other ende--retained-jobs)
      (unwind-protect
          (cl-letf (((symbol-function 'ende-worker-run)
                     (lambda (_library _function _args _bindings _finish &optional register)
                       ;; A silent stop still has to protect the current reader during cancellation.
                       (let ((file (car (ende-request-media-test--files))))
                         (funcall register (lambda () (push (file-exists-p file) stopped)))))))
            (dolist (owner (list job job other))
              (let ((life (ende-transport-session-create nil #'ert-fail)))
                (push life lives)
                (ende-request-prepare life 'ende-llm #'ende-llm--request-body
                                      (list (list "user" (ende-request-media-test--audio)))
                                      (list :job-id (ende-job-id owner)) nil #'ert-fail)))
            (pcase-let ((`(,second ,first) (ende-request-media-test--files)))
              (should-not (equal first second))
              (ende-job-emit-event job '(:type :settled :state cancelled))
              (ende-transport-session-settle (nth 1 lives) 'failure (ende-error-create :kind 'cancelled))
              (should (file-exists-p first))
              (ende-transport-session-settle (nth 2 lives) 'failure (ende-error-create :kind 'cancelled))
              (should-not (file-exists-p first))
              (ende-transport-session-settle (car lives) 'failure (ende-error-create :kind 'cancelled))
              (should (equal stopped '(t t t)))
              (should (file-exists-p second))
              (let ((ende--active-jobs nil) (ende-queue nil)) (ende-abort-queue))
              (should-not (file-exists-p second))))
        (mapc #'ende-transport-session-cleanup lives)
        (ende-request--clear-media)))))

(ert-deftest ende-request-media-falls-back-to-inline-without-ram-or-budget ()
  (let ((messages (list (list "user" (ende-request-media-test--audio))))
        (ende-request--media-files nil))
    (cl-letf (((symbol-function 'ende-file-ram-directory) (lambda () nil)))
      (should (equal (ende-request--worker-input messages nil) (list messages nil nil))))
    (let ((ende-request--media-byte-limit 1))
      (should (equal (ende-request--worker-input messages nil) (list messages nil nil))))
    (should-not ende-request--media-files)))

(ert-deftest ende-request-media-incremental-replay-outlives-predecessor ()
  :tags '(integration)
  (let* ((profile '(:api openai-responses :model "music-λ" :codex-session-id "stable-key"
                                :parameters (:custom (:input [] :items [nil :json-false "雪"]))))
         (prefix (list '("user" . "λ") (list "user" (ende-request-media-test--audio))))
         (output (ende-protocol-json-read-string "[{\"type\":\"function_call\",\"call_id\":\"ear\",\"name\":\"listen_audio\"}]"))
         (next (append prefix (list (list :role "assistant" :protocol-items (cons 'openai-responses (append output nil)))
                                    '(:role "tool" :tool-call-id "ear" :content "result"))))
         (complete (ende-codex--request-body next profile))
         (first (ende-transport-session-create nil #'ert-fail))
         failure delivered captures files
         (second (ende-transport-session-create
                  (list :capture-prepared (lambda (wire logical _entries) (push (cons wire logical) captures))
                        :capture-failed #'ert-fail)
                  (lambda (err) (setq failure err))))
         (receive (lambda (data _body _record) (push data delivered)))
         (finalize '(ende-responses-ws-finalize nil)))
    (unwind-protect
        (progn
          (ende-request-prepare first 'ende-codex #'ende-codex--request-body prefix profile nil receive finalize)
          (ende-test--wait-for (lambda () delivered))
          (let* ((baseline (plist-get (car delivered) :retained))
                 (source (ende-request-retained-source baseline))
                 (snapshot (list :response-id "first" :source source :output output)))
            (push (plist-get source :full-file) files)
            (ende-request-prepare second 'ende-codex #'ende-codex--request-body next profile nil receive
                                  (append finalize (list snapshot)) t nil baseline)
            (should (= (length delivered) 1))
            ;; Lose the socket while its successor is still being prepared.
            (ende-transport-session-cleanup first)
            (should (file-exists-p (car files)))
            (ende-test--wait-for (lambda () (or failure (cdr delivered))))
            (should-not failure)
            (push (plist-get (car delivered) :full-file) files)
            (should (< (file-attribute-size (file-attributes (car files))) 4096))
            (let ((wire (ende-protocol-json-read-string (caar captures))))
              (should (equal (gethash "prompt_cache_key" wire) "stable-key"))
              (should (equal (gethash "previous_response_id" wire) "first"))
              (should (= 1 (length (gethash "input" wire))))))
          (ende-request-reprepare second 'ende-codex (plist-get (car delivered) :retained) profile nil receive finalize)
          (ende-test--wait-for (lambda () (or failure (cddr delivered))))
          (should-not failure)
          (should (= (length captures) 2))
          (dolist (capture captures)
            (should (equal (cdr capture) (encode-coding-string (json-encode complete) 'utf-8-unix))))
          (should (equal (caar captures)
                         (encode-coding-string (json-encode (ende-responses-ws-finalize complete nil)) 'utf-8))))
      (ende-transport-session-cleanup first)
      (ende-transport-session-cleanup second))
    (dolist (file files) (should-not (file-exists-p file)))))

(provide 'ende-request-media-test)
;;; ende-request-media-test.el ends here
