;;; ende-tool-store-test.el --- Tool payload store tests -*- lexical-binding: t; -*-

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

;; Tests for the tool payload store.

;;; Code:

(require 'ert)
(require 'sqlite)
(require 'ende-tool-store)

(ert-deftest ende-test/tool-store-capabilities-are-exact-host-records ()
  (let* ((directory (make-temp-file "ende-capabilities-" t))
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory))
         (text "(capabilities\n  (tools \"read_file\"))\nλ exact\n"))
    (unwind-protect
        (let ((id (ende-tool-store-save-capabilities "request" "question" text)))
          (should (equal text (ende-tool-store-load-capabilities id "request" "question")))
          (should-error (ende-tool-store-load-opaque id))
          (should-error (ende-tool-store-save-opaque "ende" "capabilities" (make-hash-table)))
          (should-error (ende-tool-store-load-capabilities id "other" "question"))
          (should-error (ende-tool-store-load-capabilities id "request" "other"))
          (should-error (ende-tool-store-load-capabilities "absent" "request" "question"))
          (dolist (mutation '("UPDATE protocol_items SET provider = 'openai-responses'"
                              "UPDATE protocol_items SET provider = 'ende', kind = 'opaque-reasoning'"
                              "UPDATE protocol_items SET kind = 'capabilities', payload = '{}'"
                              "UPDATE protocol_items SET payload = 'not JSON'"))
            (ende-tool-store--call-with-database
             t (lambda (database) (sqlite-execute database mutation)))
            (should-error (ende-tool-store-load-capabilities id "request" "question"))))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-replay-owns-one-lazy-connection ()
  (let* ((directory (make-temp-file "ende-tool-store-replay-" t))
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory))
         (other (expand-file-name "other.sqlite3" directory)))
    (unwind-protect
        (progn
          (ende-tool-store-put "execution" 'request "exact")
          (ende-tool-store-put "execution" 'request "other" other)
          (dolist (exit '(done error quit))
            (let ((open (symbol-function 'ende-tool-store--open))
                  (close (symbol-function 'sqlite-close))
                  (opens 0) (closes 0) database)
              (cl-letf (((symbol-function 'ende-tool-store--open)
                         (lambda (&rest arguments)
                           (cl-incf opens)
                           (setq database (apply open arguments))))
                        ((symbol-function 'sqlite-close)
                         (lambda (connection)
                           (cl-incf closes)
                           (funcall close connection))))
                (ende-tool-store-call-with-replay #'ignore)
                (should (= opens 0))
                (should
                 (eq (condition-case nil
                         (ende-tool-store-call-with-replay
                          (lambda ()
                            (should (equal (ende-tool-store-get "execution" 'request) "exact"))
                            (should (equal (ende-tool-store-get "execution" 'request other) "other"))
                            (ende-tool-store-call-with-replay
                             (lambda ()
                               (should (equal (ende-tool-store-get "execution" 'request) "exact"))))
                            (unless (eq exit 'done) (signal exit '("Replay stopped")))
                            'done))
                       (error 'error) (quit 'quit))
                     exit))
                (should (= opens 2))
                (should (= closes 2))
                (should-not ende-tool-store--replay)
                (should-error (sqlite-select database "SELECT 1")))))
          (delete-file ende-tool-store-file)
          (ende-tool-store-call-with-replay
           (lambda ()
             (dotimes (_ 2)
               (should-not (ende-tool-store-get "execution" 'request)))))
          (should-not (file-exists-p ende-tool-store-file)))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-reads-never-initialize-or-update ()
  (let ((file (make-temp-file "ende-tool-store-")))
    (unwind-protect
        (progn
          (should-error (ende-tool-store-get "execution" 'request file))
          (should (zerop (file-attribute-size (file-attributes file))))
          (ende-tool-store-put "execution" 'request "exact" file)
          (should-error
           (ende-tool-store--call-with-database
            nil (lambda (database) (sqlite-execute database "DELETE FROM tool_payloads")) file))
          (should (equal (ende-tool-store-get "execution" 'request file) "exact")))
      (delete-file file))))

(ert-deftest ende-test/tool-store-roundtrips-immutable-records-and-switches-files ()
  (let* ((directory (make-temp-file "ende-tool-store-" t))
         (first (expand-file-name "first.sqlite3" directory))
         (second (expand-file-name "nested/second.sqlite3" directory))
         (ende-tool-store-file first)
         (request (concat "{\"arguments\":\"" (make-string 250000 ?x) "\"}"))
         (result "{\"content\":\"exact\\nresult\"}"))
    (unwind-protect
        (progn
          (ende-tool-store-put "execution-1" 'request request)
          (ende-tool-store-put "execution-1" 'result result)
          (ende-tool-store-put "execution-1" 'request request)
          (should (equal (ende-tool-store-get "execution-1" 'request) request))
          (should (equal (ende-tool-store-get "execution-1" 'result) result))
          (should-error (ende-tool-store-put "execution-1" 'request "different"))
          (let ((ende-tool-store-file second))
            (should-not (ende-tool-store-get "execution-1" 'request))
            (ende-tool-store-put "execution-2" 'request "{}")
            (should (equal (ende-tool-store-get "execution-2" 'request) "{}")))
          (should (equal (ende-tool-store-get "execution-1" 'request) request)))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-semantic-executions-preserve-payloads-and-presence ()
  (let* ((directory (make-temp-file "ende-tool-store-semantic-" t))
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory))
         (arguments "{ \"path\" : \"a.el\", \"exact\" : true }")
         (content "{\"ok\":true,\"text\":\"exact result\"}")
         (execution (ende-tool-store-create-execution
                     "provider-call-unchanged" "read_file" arguments))
         (execution-id (plist-get execution :execution-id)))
    (unwind-protect
        (progn
          (should (plist-get execution :request-present-p))
          (should-not (plist-get execution :result-present-p))
          (should (equal (plist-get execution :provider-call-id)
                         "provider-call-unchanged"))
          (should (equal (plist-get execution :arguments) arguments))
          (ende-tool-store-store-result execution-id "provider-call-unchanged"
                                        content)
          (let ((loaded (ende-tool-store-load-execution execution-id)))
            (should (plist-get loaded :request-present-p))
            (should (plist-get loaded :result-present-p))
            (should (equal (plist-get loaded :provider-call-id)
                           "provider-call-unchanged"))
            (should (equal (plist-get loaded :arguments) arguments))
            (should (equal (plist-get loaded :content) content)))
          (let ((result-only-id "result-only"))
            (ende-tool-store-put
             result-only-id 'result
             "{\"provider_call_id\":\"archived-call\",\"content\":\"archived\"}")
            (let ((loaded (ende-tool-store-load-execution result-only-id)))
              (should-not (plist-get loaded :request-present-p))
              (should (plist-get loaded :result-present-p))
              (should (equal (plist-get loaded :provider-call-id)
                             "archived-call"))
              (should (equal (plist-get loaded :content) "archived"))))
          (let ((mismatched-id "mismatched-ids"))
            (ende-tool-store-put
             mismatched-id 'request
             "{\"provider_call_id\":\"request-call\",\"tool_name\":\"read_file\",\"arguments\":\"{}\"}")
            (ende-tool-store-put
             mismatched-id 'result
             "{\"provider_call_id\":\"result-call\",\"content\":\"done\"}")
            (should-error (ende-tool-store-load-execution mismatched-id)))
          (let ((malformed-id "malformed-payload"))
            (ende-tool-store-put
             malformed-id 'result
             "{\"provider_call_id\":\"call\",\"content\":5}")
            (should-error
             (ende-tool-store-load-execution malformed-id))))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-history-headers-and-exact-windows ()
  (let* ((dir (make-temp-file "ende-history-header-" t))
         (ende-tool-store-file (expand-file-name "store" dir))
         (args "{ \"path\" : \"δ.el\" }")
         (body (concat "{\"ok\":false,\"detail\":\"" (make-string 500 ?δ) "\"}"))
         (id (plist-get (ende-tool-store-create-execution "call" "read_file" args) :execution-id)))
    (unwind-protect
        (progn
          (should-not (ende-tool-store-history-header id))
          (ende-tool-store-store-result id "call" body nil nil "turn" "2026-03-01T04:05:06Z")
          (cl-letf (((symbol-function 'ende-tool-store-load-execution) (lambda (&rest _) (ert-fail "replayed a body"))))
            (let ((h (ende-tool-store-history-header id)))
              (should (equal (plist-get h :tool) "read_file"))
              (should (equal (plist-get h :time) "2026-03-01T04:05:06Z"))
              (should (equal (plist-get h :status) "failed"))
              (should (= (plist-get h :result_chars) (length body)))
              (should (= 3 (length (plist-get h :samples))))
              (should (equal (plist-get (aref (plist-get h :samples) 1) :text) (make-string 48 ?δ)))
              (should (equal (ende-tool-store-history-window id "result" 49 4) "δδδδ"))
              (should (equal (ende-tool-store-history-window id "arguments" 0 64) args)))
            (ende-tool-store--call-with-database t (lambda (db) (sqlite-execute db "DELETE FROM tool_headers WHERE execution_id=?" (vector id))))
            (should-not (ende-tool-store-history-header id))))
      (delete-directory dir t))))

(ert-deftest ende-test/tool-store-history-windows-preserve-nul-and-literal-escapes ()
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "events.sqlite" root)) (text "δ\0\1\\u0000\2\\\\u0000tail")
           (id (plist-get (ende-tool-store-create-execution "sample" "test" text file) :execution-id)))
      (ende-tool-store-store-result id "sample" text file)
      (let ((h (ende-tool-store-history-header id file)))
        (should (= (plist-get h :arguments_chars) (length text))) (should (= (plist-get h :result_chars) (length text)))
        (should (equal (plist-get h :subject) text))
        (dolist (field '("arguments" "result"))
          (should (equal (ende-tool-store-history-window id field 1 11 file) (substring text 1 12))))))))

(ert-deftest ende-test/tool-store-pins-immutable-evidence-outside-normal-replay ()
  (ende-test--with-project (root)
    (let* ((file (expand-file-name "one.sqlite" root)) (other (expand-file-name "other.sqlite" root))
           (id (plist-get (ende-tool-store-create-execution "call" "run_host_command" "{}" file) :execution-id))
           (text "雪\0\1\\u0000\2\\\\u0000 retained\n")
           (header '(:completed 1.5 :elapsed "+1s" :description "Build"))
           (snapshot (append header (list :capture (list (list "out" text t) '("err" "" nil))))))
      (cl-flet ((store (evidence) (ende-tool-store-store-result id "call" "small receipt" file nil "turn" nil nil evidence)))
        (store snapshot) (store snapshot)
        (should-error (store (plist-put (copy-sequence snapshot) :description "changed")))
        (should-error (store (append header (list :capture (list (list "out" (upcase text) t) '("err" "" nil)))))))
      (should (equal (plist-get (ende-tool-store-load-execution id file) :content) "small receipt"))
      (should-not (plist-get (ende-tool-store-history-header id file) :evidence))
      (let* ((observation (ende-tool-store-selected-evidence id "turn" "run_host_command" file))
             (read (plist-get observation :read)))
        (should (equal (plist-get observation :description) "Build"))
        (should (equal (append (plist-get observation :streams) nil)
                       (list (list :name "out" :length (length text) :clipped t) '(:name "err" :length 0 :clipped nil))))
        (let ((ende-tool-store-file other))
          (should (equal (funcall read "out" 1 11) (substring text 1 12)))
          (should (equal (funcall read "err" 0 0) ""))
          (should-not (funcall read "result" 0 1)))
        (should-not (ende-tool-store-selected-evidence id "wrong" "run_host_command" file))
        (should-not (ende-tool-store-selected-evidence id "turn" "read_file" file))
        (should-not (ende-tool-store-selected-evidence id "turn" "run_host_command" other))
        (should-not (file-exists-p other))))))

(ert-deftest ende-test/tool-store-recovers-only-verified-legacy-inline-text-without-migration ()
  (ende-test--with-project (root)
    (let ((file (expand-file-name "legacy.sqlite" root)) (content "seen\0雪\n"))
      (cl-labels ((legacy (provider text)
                    (let ((id (plist-get (ende-tool-store-create-execution provider "run_host_command" "{}" file) :execution-id)))
                      (ende-tool-store-store-result id provider text file nil "turn" "2026-03-01T04:05:06Z") id))
                  (read-old (id) (ende-tool-store-selected-evidence id "turn" "run_host_command" file t)))
        (let ((plain (legacy "call" content))
              (receipt (legacy "capture" "{\"ok\":true,\"result\":{\"evidence\":{\"id\":\"e1.1\"}}}"))
              (broken (legacy "bad" "not matched")))
          (ende-tool-store--call-with-database
           t (lambda (db)
               (sqlite-execute db "DROP TABLE tool_captures")
               (sqlite-execute db "UPDATE tool_payloads SET payload=json_set(payload,'$.provider_call_id','other') WHERE execution_id=? AND kind='result'"
                               (vector broken))) file)
          (let ((h (read-old plain)))
            (should (equal (plist-get h :elapsed) ""))
            (should (equal (funcall (plist-get h :read) "result" 4 2) "\0雪")))
          (should-not (read-old receipt)) (should-not (read-old broken))
          (should (equal (plist-get (ende-tool-store-load-execution receipt file) :content)
                         "{\"ok\":true,\"result\":{\"evidence\":{\"id\":\"e1.1\"}}}"))
          (should-not (ende-tool-store--call-with-database
                       nil (lambda (db) (sqlite-select db "SELECT 1 FROM sqlite_schema WHERE name='tool_captures'")) file))
          ;; An even older store has replay payloads but no authenticated owner header.
          (let ((db (sqlite-open file)))
            (unwind-protect (sqlite-execute db "DROP TABLE tool_headers") (sqlite-close db)))
          (should-not (read-old plain))
          (should (equal (plist-get (ende-tool-store-load-execution plain file) :content) content)))))))

(ert-deftest ende-test/tool-store-preserves-provider-call-items ()
  (let* ((directory (make-temp-file "ende-tool-store-call-" t))
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory))
         (arguments "{ \"path\" : \"a.el\" }")
         (item (json-parse-string
                (json-encode
                 `((type . "function_call") (id . "fc_item")
                   (call_id . "call_result") (name . "read_file")
                   (namespace . "ende") (status . "completed")
                   (arguments . ,arguments) (extra . [nil ,json-false])))
                :null-object nil :false-object :false)))
    (unwind-protect
        (let* ((execution (ende-tool-store-create-execution
                           "call_result" "read_file" arguments nil
                           "openai-responses" item))
               (id (plist-get execution :execution-id))
               (loaded (ende-tool-store-load-execution id)))
          (should-not (member id '("fc_item" "call_result")))
          (should (equal (plist-get loaded :protocol-provider) "openai-responses"))
          (should (equal (json-serialize (plist-get loaded :protocol-item) :null-object nil)
                         (json-serialize item :null-object nil)))
          (should-error (ende-tool-store-create-execution
                         "different-call" "read_file" arguments nil
                         "openai-responses" item)))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-rejects-unsupported-schema-version ()
  (let* ((directory (make-temp-file "ende-tool-store-version-" t))
         (file (expand-file-name "store.sqlite3" directory))
         (ende-tool-store-file file)
         (database (sqlite-open file)))
    (unwind-protect
        (progn
          (sqlite-execute database "PRAGMA user_version = 42")
          (sqlite-close database)
          (setq database nil)
          (let ((failure (should-error
                          (ende-tool-store-put "execution" 'request "{}"))))
            (should (string-match-p "use a fresh database"
                                    (error-message-string failure)))))
      (when database (sqlite-close database))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-requires-built-in-sqlite-support ()
  (let* ((directory (make-temp-file "ende-tool-store-unavailable-" t))
         (ende-tool-store-file (expand-file-name "store.sqlite3" directory)))
    (unwind-protect
        (cl-letf (((symbol-function 'sqlite-available-p) (lambda () nil)))
          (let ((failure (should-error
                          (ende-tool-store-put "execution" 'request "{}"))))
            (should (string-match-p "Emacs build with SQLite support"
                                    (error-message-string failure)))
            (should-not (file-exists-p ende-tool-store-file))))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-size-does-not-create-and-counts-sidecars ()
  (let* ((directory (make-temp-file "ende-tool-store-size-" t))
         (file (expand-file-name "store.sqlite3" directory))
         (ende-tool-store-file file))
    (unwind-protect
        (progn
          (should-not (ende-tool-store-size))
          (should-not (file-exists-p file))
          (ende-tool-store-put "execution" 'request "{}")
          (with-temp-file (concat file "-wal") (insert "wal"))
          (with-temp-file (concat file "-shm") (insert "shared"))
          (let* ((footprint (ende-tool-store--footprint))
                 (files (cadr footprint))
                 (reported (ende-tool-store-size)))
            (should (equal (mapcar #'car files)
                           (list file (concat file "-wal")
                                 (concat file "-shm"))))
            (should (= reported (apply #'+ (mapcar #'cdr files)))))
          (with-temp-file (concat file "-journal") (insert "journal"))
          (should (member (concat file "-journal")
                          (mapcar #'car (cadr (ende-tool-store--footprint))))))
      (delete-directory directory t))))

(ert-deftest ende-test/tool-store-keeps-databases-and-live-sidecars-private ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (let* ((directory (make-temp-file "ende-tool-store-private-" t))
         (user-emacs-directory (file-name-as-directory directory)))
    (unwind-protect
        (with-file-modes #o777
          (make-directory (expand-file-name "shared" directory))
          (make-symbolic-link (expand-file-name "shared" directory)
                              (expand-file-name "linked" directory))
          (dolist (relative '("ende/tool-payloads.sqlite3" "shared/custom.sqlite3"
                              "linked/custom.sqlite3"))
            (let* ((ende-tool-store-file (expand-file-name relative directory))
                   (parent (file-name-directory ende-tool-store-file))
                   (dedicated (string-prefix-p "ende/" relative)))
              (make-directory parent t)
              (set-file-modes parent #o755)
              (ende-tool-store-put "private" 'request "exact payload")
              (ende-tool-store--call-with-database
               t
               (lambda (database)
                 (sqlite-execute database "PRAGMA journal_mode = WAL")
                 (sqlite-execute database "UPDATE tool_payloads SET payload = payload")
                 (dolist (file (ende-file-sqlite-files ende-tool-store-file))
                   (when (file-exists-p file)
                     (should (= (logand (file-modes file) #o777) #o600))
                     (set-file-modes file #o666)))
                 (when dedicated (set-file-modes parent #o777))
                 (should (equal (ende-tool-store-get "private" 'request)
                                "exact payload"))
                 (should (= (logand (file-modes parent) #o777)
                            (if dedicated #o700 #o755)))
                 (dolist (file (ende-file-sqlite-files ende-tool-store-file))
                   (when (file-exists-p file)
                     (should (= (logand (file-modes file) #o777) #o600))))))
              (should (= (logand (file-modes ende-tool-store-file) #o777) #o600))
              (delete-file ende-tool-store-file)
              (let ((unrelated (expand-file-name "unrelated" directory)))
                (with-temp-file unrelated (insert "not a database"))
                (set-file-modes unrelated #o644)
                (dolist (file (ende-file-sqlite-files ende-tool-store-file))
                  (dolist (link '(make-symbolic-link add-name-to-file))
                    (funcall link unrelated file)
                    (should-error (ende-tool-store-get "private" 'request))
                    (should (= (logand (file-modes unrelated) #o777) #o644))
                    (delete-file file)))))))
      (delete-directory directory t))))

(provide 'ende-tool-store-test)

;;; ende-tool-store-test.el ends here
