;;; ende-protocol-test.el --- Protocol parser tests -*- lexical-binding: t; -*-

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

;; Coverage for incremental protocol and reasoning parsers.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'cl-lib)
(require 'json)
(require 'ende-protocol)

;;;; Incremental reasoning parser

(defun ende-test--reasoning-callbacks (thinking content)
  "Return callbacks appending thinking and content into two symbols."
  (list :on-delta
        (lambda (type text)
          (if (eq type :thinking)
              (set thinking (concat (symbol-value thinking) text))
            (set content (concat (symbol-value content) text))))
        :on-status #'ignore))



(ert-deftest ende-test/tool-protocols-preserve-calls-and-results ()
  (let* ((definition
          (cl-find-if
           (lambda (candidate)
             (equal (alist-get :name (alist-get :function candidate))
                    "read_file"))
           (ende-tool-definitions)))
         (profile (list :model "model" :tool-definitions (list definition)))
         (call '(:id "call-1" :name "read_file"
                     :arguments "{\"path\":\"main.el\"}"))
         (messages (list (cons "user" "read a file")
                         (list :role "assistant" :content nil
                               :tool-calls (list call))
                         (list :role "tool" :tool-call-id "call-1"
                               :content "{\"ok\":true}")))
         (chat-body (ende-llm--request-body messages profile))
         (responses-body (ende-codex--request-body messages profile)))
    (should (equal (alist-get :tool_choice chat-body) "auto"))
    (should (equal (alist-get :tool_choice responses-body) "auto"))
    (let* ((assistant (nth 1 (alist-get :messages chat-body)))
           (tool-call (car (alist-get :tool_calls assistant))))
      (should (equal (alist-get :id tool-call) "call-1"))
      (should (equal (alist-get :name (alist-get :function tool-call))
                     "read_file")))
    (should (equal (alist-get :type (nth 1 (alist-get :input responses-body)))
                   "function_call"))
    (should (equal (alist-get :type (nth 2 (alist-get :input responses-body)))
                   "function_call_output"))
    (let ((session (ende-llm--make-session
                    :tool-calls (make-hash-table :test #'eql))))
      (ende-llm--collect-tool-calls
       session
       (vector (json-parse-string
                "{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"read_\",\"arguments\":\"{\\\"path\\\":\"}}"
                :object-type 'hash-table)))
      (ende-llm--collect-tool-calls
       session
       (vector (json-parse-string
                "{\"index\":0,\"function\":{\"name\":\"file\",\"arguments\":\"\\\"main.el\\\"}\"}}"
                :object-type 'hash-table)))
      (should (equal (car (ende-llm--result session)) :content))
      (should (equal (plist-get (car (plist-get (ende-llm--result session)
                                                :tool-calls))
                                :arguments)
                     "{\"path\":\"main.el\"}")))
    (let* ((session (ende-codex--make-session
                     :tool-calls (make-hash-table :test #'eql)))
           (event
            (json-parse-string
             "{\"type\":\"response.completed\",\"response\":{\"output\":[{\"type\":\"function_call\",\"call_id\":\"call-2\",\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"main.el\\\"}\"}]}}"
             :object-type 'hash-table)))
      (ende-codex--handle-event session event)
      (should (equal (plist-get (car (plist-get (ende-codex--result session)
                                                :tool-calls))
                                :id)
                     "call-2")))))



(ert-deftest ende-test/thinking-parser-separation ()
  (let ((thinking-symbol (make-symbol "thinking"))
        (content-symbol (make-symbol "content")))
    (set thinking-symbol "")
    (set content-symbol "")
    (let* ((parser (ende-protocol-make-reasoning))
           (callbacks (ende-test--reasoning-callbacks
                       thinking-symbol content-symbol)))
      (ende-protocol-reasoning-feed
       parser "Intro <think>Plan here" callbacks)
      (ende-protocol-reasoning-feed
       parser "...done</think>Final answer" callbacks)
      (should-not (ende-protocol-reasoning-finish parser callbacks))
      (should (string= (symbol-value thinking-symbol) "Plan here...done"))
      (should (string= (symbol-value content-symbol) "Intro Final answer")))))



(ert-deftest ende-test/thinking-parser-all-delimiter-splits ()
  (dolist (split (number-sequence 0 (length "<think>secret</think>answer")))
    (let ((thinking "") (content "")
          (parser (ende-protocol-make-reasoning)))
      (let ((callbacks
             (list :on-delta
                   (lambda (type text)
                     (if (eq type :thinking)
                         (setq thinking (concat thinking text))
                       (setq content (concat content text)))))))
        (ende-protocol-reasoning-feed
         parser (substring "<think>secret</think>answer" 0 split) callbacks)
        (ende-protocol-reasoning-feed
         parser (substring "<think>secret</think>answer" split) callbacks)
        (should-not (ende-protocol-reasoning-finish parser callbacks))
        (should (string= thinking "secret"))
        (should (string= content "answer"))))))



(ert-deftest ende-test/thinking-parser-unclosed-is-error ()
  (let ((parser (ende-protocol-make-reasoning)))
    (ende-protocol-reasoning-feed parser "<think>secret" (list :on-delta #'ignore))
    (should (ende-error-p
             (ende-protocol-reasoning-finish parser (list :on-delta #'ignore))))))

;;;; SSE parser

(ert-deftest ende-test/stream-text-slices-are-detached-character-ranges ()
  (let ((text (ende-stream-text-create)))
    (ende-stream-text-append text "β")
    (ende-stream-text-append text (propertize "a😀z" 'face 'bold))
    (should (equal-including-properties (ende-stream-text-substring text 2 3)
                                        (propertize "😀" 'face 'bold)))
    (aset (ende-stream-text-substring text 1) 0 ?x)
    (ende-stream-text-append text "!")
    (should (equal (ende-stream-text-substring text 1) "a😀z!"))))

(ert-deftest ende-test/stream-text-transfer-and-reuse ()
  (let ((text (ende-stream-text-create)) (fragment (copy-sequence "123")))
    (ende-stream-text-append text fragment)
    (aset fragment 0 ?4)
    (should (= (ende-stream-text-take-json text) 123))
    (ende-stream-text-append text fragment t)
    (should (eq (car (ende-stream-text-parts text)) fragment))
    (should (= (ende-stream-text-take-json text) 423))
    (should (zerop (ende-stream-text-length text)))
    (should-error (ende-stream-text-take-json text))
    (dolist (value (list "é😀" (make-string 8192 ?x) (concat (make-string 8192 ?é) "😀")))
      (dolist (suffix '("{}" " garbage" " \r\n\t"))
        (ende-stream-text-append text "{\"x\":[false,null,")
        (ende-stream-text-append text (json-serialize value))
        (ende-stream-text-append text (concat "]}" suffix))
        (if (string-blank-p suffix)
            (should (equal (gethash "x" (ende-stream-text-take-json text)) (vector :false nil value)))
          (should-error (ende-stream-text-take-json text)))
        (should (zerop (ende-stream-text-length text)))))))

(ert-deftest ende-test/sse-parser-fragmented-and-done ()
  (let ((parser (ende-protocol-make-sse))
        (events nil))
    (setq events
          (append events
                  (ende-protocol-sse-feed
                   parser "data: {\"choices\":[{\"delta\":{\"content\":\"hi")))
    (setq events
          (append events
                  (ende-protocol-sse-feed
                   parser " there\"}}]}\r\n\r\ndata: [DONE]\r\n\r\n")))
    (should (= (length events) 2))
    (should (eq (plist-get (nth 0 events) :type) :json))
    (should (string= (ende-protocol-json-get
                      "content"
                      (ende-protocol-json-get
                       "delta"
                       (aref (ende-protocol-json-get
                              "choices"
                              (plist-get (nth 0 events) :value))
                             0)))
                     "hi there"))
    (should (eq (plist-get (nth 1 events) :type) :done))
    (should-not (ende-protocol-sse-finish parser)))
  (dolist (size '(1 7 32768))
    (let ((parser (ende-protocol-make-sse))
          (chunk "data: {\"text\":\r\ndata: \"é世界\"}\r\n\r\ndata: [DONE]\r\n\r\n")
          (position 0) events)
      (while (< position (length chunk))
        (let* ((end (min (length chunk) (+ position size)))
               (read (ende-protocol-sse-read parser chunk position end)))
          (should (< position (car read) (1+ end)))
          (setq position (car read))
          (when (cdr read) (push (cdr read) events))))
      (should (equal (mapcar (lambda (event) (plist-get event :type))
                            (reverse events)) '(:json :done)))
      (should (equal (ende-protocol-json-get "text" (plist-get (cadr events) :value))
                     "é世界"))
      (should-not (ende-protocol-sse-finish parser)))))



(ert-deftest ende-test/sse-parser-respects-slice-end-and-exact-done ()
  (let* ((parser (ende-protocol-make-sse))
         (chunk "data: 23\n\ndata:  \t[DONE] \r\n\r\n")
         (case-fold-search t))
    (should (equal (ende-protocol-sse-read parser chunk 0 7) '(7)))
    (should (equal (ende-protocol-sse-read parser chunk 7 (length chunk)) '(10 :type :json :value 23)))
    (should (equal (cdr (ende-protocol-sse-read parser chunk 10 (length chunk))) '(:type :done)))
    (should-not (ende-protocol-sse-finish parser))
    (should-error (ende-protocol-sse-feed (ende-protocol-make-sse) "data: [done]\n\n"))))

(ert-deftest ende-test/sse-parser-rejects-malformed-and-ignores-late-data ()
  (let ((parser (ende-protocol-make-sse)))
    (should-error
     (ende-protocol-sse-feed parser "data: {bad}\n\n"))
    (let ((done-parser (ende-protocol-make-sse)))
      (ende-protocol-sse-feed done-parser "data: [DONE]\n\n")
      (should-not
       (ende-protocol-sse-feed
        done-parser "data: {\"choices\":[]}\n\n")))))



(ert-deftest ende-test/sse-parser-requires-done ()
  (let ((parser (ende-protocol-make-sse)))
    (ende-protocol-sse-feed parser "data: {\"choices\":[]}\n\n")
    (should-error (ende-protocol-sse-finish parser))))



(ert-deftest ende-test/sse-parser-flushes-final-event-without-done ()
  (let ((parser (ende-protocol-make-sse)))
    (should-not
     (ende-protocol-sse-feed parser "data: {\"type\":\"response.completed\"}"))
    (let ((events (ende-protocol-sse-flush parser)))
      (should (= (length events) 1))
      (should (string=
               (ende-protocol-json-get
                "type" (plist-get (car events) :value))
               "response.completed")))
    (should-not (ende-protocol-sse-flush parser))
    (should-error (ende-protocol-sse-finish parser))))



(ert-deftest ende-test/json-parser-does-not-intern-keys-or-accept-garbage ()
  (let ((key (format "ende-untrusted-key-%d" (random most-positive-fixnum))))
    (should-not (intern-soft key))
    (let ((payload (ende-protocol-json-read-string
                    (format "{\"%s\":1}" key))))
      (should (hash-table-p payload))
      (should (= (ende-protocol-json-get key payload) 1))
      (should-not (intern-soft key))))
  (should-error (ende-protocol-json-read-string "{\"ok\":1} garbage")))



(ert-deftest ende-test/sse-parser-enforces-line-and-event-limits ()
  (let ((ende-max-sse-event-bytes 7)
        (parser (ende-protocol-make-sse))
        (chunk "data: 1\r\n\r\n"))
    (should (equal (ende-protocol-sse-read parser chunk 0 8) '(8)))
    (should (= (plist-get (cdr (ende-protocol-sse-read parser chunk 8 (length chunk)))
                         :value) 1)))
  (let ((ende-max-sse-event-bytes 8)
        (parser (ende-protocol-make-sse)))
    (should-error (ende-protocol-sse-feed parser "123456789")))
  (let ((ende-max-sse-event-bytes 8)
        (parser (ende-protocol-make-sse)))
    (should-error
     (ende-protocol-sse-feed
      parser (mapconcat (lambda (_) "data:\n") (number-sequence 1 10) "")))))

(ert-deftest ende-test/json-key-presence-distinguishes-null-from-missing ()
  (let ((object (ende-protocol-json-read-string
                 "{\"null\":null,\"false\":false,\"zero\":0,\"empty\":\"\"}")))
    (should-not (ende-protocol-json-get "null" object))
    (dolist (key '("null" "false" "zero" "empty"))
      (should (ende-protocol-json-has-key-p key object)))
    (should-not (ende-protocol-json-has-key-p "missing" object))
    (puthash "sentinel" (make-symbol "missing") object)
    (should (ende-protocol-json-has-key-p "sentinel" object)))
  (should-not (ende-protocol-json-has-key-p
               "missing" (make-hash-table :test 'equal)))
  (should-not (ende-protocol-json-has-key-p "key" nil))
  (should-not (ende-protocol-json-has-key-p "key" '(("key" . t)))))

(provide 'ende-protocol-test)

;;; ende-protocol-test.el ends here
