;;; ende-tools-test.el --- Project-tool tests -*- lexical-binding: t; -*-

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

;; Coverage for project files, buffers, and scope enforcement.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'cl-lib)
(require 'json)
(require 'ende-chat-test-helpers)

(defun ende-test--disk-text (path)
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun ende-test--tool-result (name arguments root)
  "Invoke tool NAME and return its successful result in ROOT."
  (let ((call (ende-test--tool-call name arguments root)))
    (should (plist-get call :ok))
    (plist-get call :result)))

(defun ende-test--tool-response (call configuration &optional job)
  "Wait for the JSON response to CALL under CONFIGURATION."
  (let (response)
    (if job
        (ende-agent--execute-tool
         job call configuration #'ende-tools-call-async
         (lambda (value) (setq response value)))
      (ende-tools-call-async
       call configuration (lambda (value) (setq response value))))
    (ende-test--wait-for (lambda () response))
    response))

(defun ende-test--observation-call (job name args)
  "Prepare a transcript call to NAME with ARGS as JOB would for a startup call."
  (ende-agent--startup-call job (list :name name :arguments (json-encode args))))

(ert-deftest ende-test/evidence-pages-owned-text-and-searches-only-frozen-streams ()
  (let* ((transcript (ende-transcript-create))
         (owner (ende--make-job :id 12 :type 'agent :state 'running :request-phase 'work :transcript transcript :enqueued-at 3600.0
                                :access-policy '(:active-tools (spawn_agent list_evidence read_evidence) :spawn-roles (worker))))
         (reader (ende--make-job :id 14 :type 'agent :state 'running :request-phase 'work :access-policy '(:active-tools (read_evidence))))
         (ende--active-jobs (list owner reader)) (ende--retained-jobs (make-hash-table))
         (label (copy-sequence "Build"))
         (out (concat "   雪.*\n" (make-string (- ende-tools--scan-chars 8) ?界) "split.next"))
         id)
    (dolist (job ende--active-jobs) (puthash (ende-job-id job) job ende--retained-jobs))
    (cl-labels ((invoke (job name args)
                  (let* ((ende-tools--execution-owner (ende-job-id job))
                         (call (list :id "x" :name name :arguments (json-encode (or args (make-hash-table)))))
                         (response (ende-test--tool-response call (ende-job-access-policy job))))
                    (should (<= (string-bytes response) ende-tools-max-browse-output-bytes))
                    (json-parse-string response :object-type 'plist :array-type 'list)))
                (page (args) (plist-get (invoke owner "list_evidence" args) :result))
                (excerpt (args) (plist-get (invoke reader "read_evidence" (append (list :id id) args)) :result)))
      (ende-transcript-tool-result transcript (ende-test--observation-call owner "check" nil) "  {\"ok\":false}\n" "1970-01-01T01:00:01Z")
      (ende-agent--tool-result-message owner '(:id "image" :name "view_image")
                                       '((:type :image :media-type "image/png" :name "pic" :width 1 :height 1 :data "ABC")))
      (ende-transcript-append transcript 'tool-call "incomplete" nil 'streaming)
      (ende-transcript-append transcript 'tool-result "pending" '(:call (:name "check") :text-result t) 'streaming)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional time) (if time (time-convert time 'integer) 5400.0))))
        (setq id (ende-evidence-register owner (list (list "stdout" out t) '("stderr" "oops\n")) label)))
      (aset out 0 ?x) (aset label 0 ?x)
      (let* ((first (page '(:max_results 1))) (row (car (plist-get first :items))) (cursor (plist-get first :next_cursor)))
        (should (= (plist-get first :total) 2))
        (should cursor)
        (should (equal row (list :index 1 :id id :tool "Build" :elapsed "+30m" :description ""
                                 :streams (list (list :name "stdout" :length (length out) :clipped t)
                                                '(:name "stderr" :length 5 :clipped :false)))))
        (ende-transcript-record-context-fence transcript "Earlier observations are still eligible.")
        (should (equal first (page '(:max_results 1))))
        (let ((new (ende-evidence-register owner '(("output" "new item")))))
          (let ((ende-tools-max-browse-output-bytes 48))
            (should (eq (plist-get (invoke owner "list_evidence" nil) :ok) :false)))
          (let* ((rest (page (list :cursor cursor))) (older (car (plist-get rest :items))))
            (should (= (plist-get rest :total) 2)) (should-not (plist-get rest :next_cursor))
            (should (= (plist-get older :index) 0))
            (should (equal (plist-get older :description) "failed")) (should (equal (plist-get older :elapsed) "+1s")))
          (let ((slice (page '(:start_index 1 :end_index 3))))
            (should (= (plist-get slice :total) 3))
            (should (equal (mapcar (lambda (r) (plist-get r :id)) (plist-get slice :items)) (list new id))))
          (should (equal (page '(:end_index 1 :tool "Build")) '(:total 3 :items nil)))
          (dolist (changed '((:start_index 1) (:scope "attached") (:tool "Build")))
            (should (eq (plist-get (invoke owner "list_evidence" (cons :cursor (cons cursor changed))) :ok) :false)))))
      (should (equal (plist-get (plist-get (invoke owner "read_evidence" (list :id id :stream "stderr")) :result)
                                :content) "oops\n"))
      (should-error (ende-evidence-resolve reader (list id)))
      ;; Even with the reader in its policy, knowing an ID is not a grant.
      (should (eq (plist-get (invoke reader "read_evidence" (list :id id :stream "stdout")) :ok) :false))
      (setf (plist-get (ende-job-instruction reader) :assigned-evidence) (ende-evidence-resolve owner (list id)))
      (dolist (name '("read_evidence" "list_evidence"))
        (ende-transcript-tool-result (ende-job-ensure-transcript reader) (list :name name) "attached text or metadata"))
      (should-not (ende-evidence-owned-items reader))
      (should-error (ende-evidence-resolve reader (list id)))
      (should (eq (plist-get (invoke reader "read_evidence" (list :id id)) :ok) :false))
      (should (equal (plist-get (excerpt '(:stream "stderr")) :content) "oops\n"))
      (should (equal (plist-get (excerpt '(:stream "stdout" :count 3)) :content) "   "))
      (let* ((ende-tools-max-browse-output-bytes 256)
             (hit (excerpt '(:stream "stdout" :query ".*")))
             (next (plist-get hit :next_start)) (text (plist-get hit :content)))
        (should (eq (plist-get hit :clipped) t))
        (should (eq (plist-get hit :found) t))
        (should (= (plist-get hit :start) 4))
        (should (string-prefix-p ".*\n界" text))
        (should (= next (+ 4 (length text))))
        (should (equal (plist-get (excerpt (list :stream "stdout" :start next :count 2)) :content) "界界"))
        (should (eq (plist-get (excerpt '(:stream "stderr" :query "Oops")) :found) :false)))
      (should (equal (plist-get (excerpt '(:stream "stdout" :query "split")) :content) "split.next"))
      (let* ((miss (excerpt '(:stream "stdout" :query "next")))
             (resume (list :stream "stdout" :start (plist-get miss :next_start) :query "next")))
        (should (eq (plist-get miss :found) :false))
        (should (equal (plist-get (excerpt resume) :content) "next"))))))

(ert-deftest ende-test/evidence-local-reads-and-handoffs-need-no-chat-history ()
  (ende-test--with-capture-job (job)
    (setf (ende-job-type job) 'chat)
    (let ((id (ende-evidence-register job '(("output" "Frozen text")))))
      (cl-letf (((symbol-function 'ende-chat-prior-evidence) (lambda (_) (error "History unavailable"))))
        (should (equal (plist-get (plist-get (ende-tool-call 'read_evidence (list :id id)) :result) :content)
                       "Frozen text"))
        (should (equal (mapcar #'ende-evidence-item-id (ende-evidence-resolve job (list id))) (list id)))
        (should-error (ende-evidence-resolve job (list id "unknown")))))))

(ert-deftest ende-test/evidence-appends-new-results-in-stable-completion-order ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let ((transcript (ende-job-transcript owner))
            (ende-tool-store-file (expand-file-name "events.sqlite" root)))
        (cl-labels ((finish (name time)
                      (ende-transcript-tool-result transcript (ende-test--observation-call owner name nil) "ok" time))
                    (tools () (mapcar #'ende-evidence-item-tool (ende-evidence-owned-items owner))))
          (finish "late" "1970-01-01T00:00:02Z")
          (finish "early-a" "1970-01-01T00:00:01Z")
          (finish "early-b" "1970-01-01T00:00:01Z")
          (should (equal (tools) '("early-a" "early-b" "late")))
          (ende-transcript-record-context-fence transcript "No new observations.")
          (should (equal (tools) '("early-a" "early-b" "late")))
          (finish "next" "1970-01-01T00:00:03Z")
          (ende-evidence-register owner '(("output" "text")) "capture")
          (should (equal (tools) '("early-a" "early-b" "late" "next" "capture"))))))))

(ert-deftest ende-test/evidence-requires-a-work-request-and-the-actual-job-grant ()
  (ende-test--with-capture-job (owner)
    (let ((id (ende-evidence-register owner '(("result" "private"))))
          (policy (ende-job-access-policy owner)))
      (dolist (tool '(list_evidence read_evidence))
        (let ((args (and (eq tool 'read_evidence) (list :id id))))
          (setf (ende-job-request-phase owner) 'work
                (ende-job-access-policy owner) policy)
          (should (plist-get (ende-tool-call tool args) :ok))
          (let ((ende-tools--request-phase 'compact))
            (should-not (plist-get (ende-tool-call tool args) :ok)))
          (setf (ende-job-request-phase owner) 'compact)
          (should-not (plist-get (ende-tool-call tool args) :ok))
          (setf (ende-job-request-phase owner) 'work
                (ende-job-access-policy owner) (list :active-tools (remq tool (plist-get policy :active-tools))))
          (should-not (plist-get (ende-tool-call tool args nil policy) :ok)))))))

(ert-deftest ende-test/evidence-default-page-and-empty-ranges ()
  (ende-test--with-capture-job (owner)
    (dotimes (_ 12) (ende-evidence-register owner '(("result" "done"))))
    (let ((page (ende-evidence--list-tool nil nil)))
      (should (= (plist-get page :total) 12))
      (should (equal (mapcar (lambda (item) (plist-get item :index)) (plist-get page :items))
                     '(11 10 9 8 7 6 5 4 3 2))))
    (dolist (args '((:start_index 7 :end_index 7) (:start_index 20) (:tool "absent")))
      (should (equal (ende-evidence--list-tool args nil) '(:total 12 :items []))))
    (dolist (args '((:start_index 4 :end_index 3) (:end_index -1) (:max_results 33) (:scope "foreign")))
      (should-error (ende-evidence--list-tool args nil)))))

(ert-deftest ende-test/evidence-end-of-stream-distinguishes-empty-reads-from-search-misses ()
  (ende-test--with-capture-job (owner)
    (let* ((id (ende-evidence-register owner '(("output" "雪x" t))))
           (args (list :id id :start 2))
           (header (list :id id :stream "output" :length 2 :clipped t)))
      (should (equal (ende-evidence--read-tool args nil)
                     (append header '(:start 2 :content ""))))
      (should (equal (ende-evidence--read-tool (append args '(:query "x")) nil)
                     (append header '(:found nil)))))))

(ert-deftest ende-test/evidence-search-resumes-inside-streams-and-returns-one-location ()
  (ende-test--with-capture-job (owner)
    (let* ((body (concat (make-string 6 ?雪) "ababa PRIVATE"))
           (id (ende-evidence-register owner (list '("out" "noise") (list "err" body)) "build" "in x.*x"))
           (args '(:query "aba" :search_in "streams"))
           (first (let ((ende-tools--scan-chars 5)) (ende-evidence--list-tool args nil)))
           (cursor (plist-get first :next_cursor)))
      (should (equal (plist-get first :items) [])) (should cursor)
      (let* ((ende-tools--scan-chars 5) (page (ende-evidence--list-tool (append args (list :cursor cursor)) nil))
             (rows (plist-get page :items)) (row (aref rows 0)))
        (should (= (length rows) 1)) (should-not (plist-get page :next_cursor))
        (should (equal (plist-get row :id) id)) (should (equal (plist-get row :match) '(:stream "err" :offset 6)))
        (should-not (string-search "PRIVATE" (json-encode page))))
      (dolist (changed '((:query "aba" :search_in "both") (:query "bab" :search_in "streams")))
        (should-error (ende-evidence--list-tool (append changed (list :cursor cursor)) nil)))
      (should (equal (ende-evidence--list-tool '(:query "aba") nil) '(:total 1 :items [])))
      (dolist (args '((:query ".*") (:query ".*" :search_in "both")))
        (let ((row (aref (plist-get (ende-evidence--list-tool args nil) :items) 0)))
          (should (equal (plist-get row :match) '(:field "description" :offset 4)))))
      (dolist (args (list '(:query "") (list :query (make-string 257 ?a)) '(:query "x" :search_in "unknown")))
        (should-error (ende-evidence--list-tool args nil))))))

(ert-deftest ende-test/evidence-search-bounds-field-visits-even-without-matches ()
  (ende-test--with-capture-job (owner)
    (let ((id (ende-evidence-register owner '(("output" "find")) "wanted")))
      (dotimes (_ 4) (ende-evidence-register owner '(("result" "find")) "other"))
      (let ((args '(:tool "wanted" :query "find" :search_in "both")) (ende-tools--scan-fields 2) cursor rows)
        (dotimes (_ 4)
          (let ((page (ende-evidence--list-tool (append args (and cursor (list :cursor cursor))) nil)))
            (should (equal (plist-get page :items) [])) (should (setq cursor (plist-get page :next_cursor)))))
        (let ((page (ende-evidence--list-tool (append args (list :cursor cursor)) nil)))
          (should (= (plist-get page :total) 5)) (should-not (plist-get page :next_cursor))
          (setq rows (plist-get page :items))
          (should (equal (plist-get (aref rows 0) :id) id))
          (should (equal (plist-get (aref rows 0) :match) '(:stream "output" :offset 0))))))))

(ert-deftest ende-test/evidence-pages-fit-bytes-and-respect-handoff-order ()
  (ende-test--with-capture-job (parent)
    (let* ((a (ende-evidence-register parent '(("result" "a")) "build"))
           (b (ende-evidence-register parent '(("result" "b")) "build" (make-string 300 ?雪)))
           (c (ende-evidence-register parent '(("result" "c")) "build"))
           (grant (ende-evidence-resolve parent (list b a c))))
      (ende-test--with-capture-job (child 54)
        (setf (plist-get (ende-job-instruction child) :assigned-evidence) grant)
        (should (equal (ende-evidence--list-tool nil nil) '(:total 0 :items [])))
        (let* ((args '(:scope "attached" :end_index 2))
               (ende-tools-max-browse-output-bytes 300) (page (ende-evidence--list-tool args nil))
               (rows (plist-get page :items)) (cursor (plist-get page :next_cursor)))
          (should (<= (ende-tools--browse-response-bytes 'list_evidence page) 300))
          (should (= (plist-get page :total) 3)) (should (= (length rows) 1)) (should cursor)
          (should (equal (plist-get (aref rows 0) :id) b))
          (should (string-suffix-p "…" (plist-get (aref rows 0) :description)))
          (let* ((resume (append args (list :cursor cursor))) (last (ende-evidence--list-tool resume nil)))
            (should-not (plist-get last :next_cursor)) (should (= (length (plist-get last :items)) 1))
            (should (equal (plist-get (aref (plist-get last :items) 0) :id) a))
            (setf (plist-get (ende-job-instruction child) :assigned-evidence) (reverse grant))
            (should-error (ende-evidence--list-tool resume nil))))))))

(ert-deftest ende-test/evidence-tight-pages-retain-streams-matches-and-resume-order ()
  (ende-test--with-capture-job (child)
    (let* ((version (make-string 40 ?v))
           (items (list (ende-evidence--item :id "75" :tool "read_file" :elapsed "+1s" :description "file.txt:1"
                                              :metadata (list :source_kind "file" :source_version version)
                                              :streams '(("result" "a needle")))
                        (ende-evidence--item :id "81" :tool "run_host_command" :elapsed "+2s" :description "make"
                                             :streams '(("stdout" "ok") ("stderr" "a needle" t)))
                        (ende-evidence--item :id "92" :tool "read_buffer" :elapsed "+3s" :description "draft"
                                             :metadata (list :source_kind "buffer" :source_version "107" :buffer_id "draft-5"
                                                             :path (make-string 256 ?雪))
                                             :streams '(("content" "a needle")))))
           (args '(:scope "attached" :query "needle" :search_in "streams")) cursor)
      (setf (plist-get (ende-job-instruction child) :assigned-evidence) items)
      (let ((ende-tools-max-browse-output-bytes 300))
        (pcase-dolist (`(,id ,names ,hit) '(("75" ("result") "result") ("81" ("stdout" "stderr") "stderr")
                                             ("92" ("content") "content")))
          (let* ((page (ende-evidence--list-tool (append args (when cursor (list :cursor cursor))) nil))
                 (row (aref (plist-get page :items) 0)) (match (plist-get row :match)))
            (should (<= (ende-tools--browse-response-bytes 'list_evidence page) 300))
            (should (equal (plist-get row :id) id))
            (should (equal (mapcar (lambda (s) (plist-get s :name)) (plist-get row :streams)) names))
            (should (equal match (list :stream hit :offset 2)))
            (when (equal id "92")
              (should-not (plist-member row :path))
              (should (equal (plist-get row :source_kind) "buffer"))
              (should (equal (plist-get row :source_version) "107"))
              (should (equal (plist-get row :buffer_id) "draft-5")))
            (should (equal (plist-get (ende-evidence--read-tool (list :id id :stream hit :start 2) nil) :content) "needle"))
            (setq cursor (plist-get page :next_cursor))))
        (should-not cursor))
      (should (equal (plist-get (aref (plist-get (ende-evidence--list-tool args nil) :items) 0) :source_version) version)))))

(ert-deftest ende-test/evidence-tight-page-prefers-source-path-over-display-fields ()
  (ende-test--with-capture-job (child)
    (let* ((path "client/export/monthly/reconciliation/ledger.txt")
           (item (ende-evidence--item :id "1" :tool "read_buffer" :elapsed "+1s" :description "draft"
                                      :metadata (list :source_kind "buffer" :source_version "107" :buffer_id "draft-5" :path path)
                                      :streams '(("content" "raw text"))))
           (ende-tools-max-browse-output-bytes 300))
      (setf (plist-get (ende-job-instruction child) :assigned-evidence) (list item))
      (let* ((page (ende-evidence--list-tool '(:scope "attached") nil)) (row (aref (plist-get page :items) 0)))
        (should (<= (ende-tools--browse-response-bytes 'list_evidence page) 300))
        (should (equal (plist-get row :path) path))
        (should (equal (plist-get row :source_version) "107"))
        (should (equal (plist-get row :buffer_id) "draft-5"))))))

(ert-deftest ende-test/evidence-tight-pages-prefer-command-outcomes-over-display-fields ()
  (ende-test--with-capture-job (child)
    (let ((raw '(("stdout" "ok") ("stderr" "")))
          (inline '(("result" "{\"exit_code\":2,\"stderr\":\"failed\"}")))
          (failure '(:exit_code 2 :stderr_start 15)))
      (cl-flet ((check (streams metadata keep)
                  (let* ((item (ende-evidence--item :id "1" :tool "run_host_command" :elapsed "+1s" :description "make"
                                                    :metadata metadata :streams streams))
                         (expected (append (list :id "1" :streams (ende-evidence--stream-headers streams)) keep))
                         (ende-tools-max-browse-output-bytes
                          (ende-tools--browse-response-bytes 'list_evidence (list :total 1 :items (vector expected)))))
                    (setf (plist-get (ende-job-instruction child) :assigned-evidence) (list item))
                    (let* ((page (ende-evidence--list-tool '(:scope "attached") nil))
                           (row (aref (plist-get page :items) 0)))
                      (should (<= (ende-tools--browse-response-bytes 'list_evidence page) ende-tools-max-browse-output-bytes))
                      (dolist (key '(:id :streams :exit_code :command_failed :stderr_start))
                        (should (equal (plist-get row key) (plist-get expected key))))))))
        (check raw '(:exit_code 0) '(:exit_code 0))
        (check raw '(:exit_code 7) '(:exit_code 7))
        (check '(("result" "failed")) '(:command_failed t) '(:command_failed t))
        (check inline failure failure)
        (check inline failure '(:exit_code 2))
        (check inline failure nil)))))

(defun ende-test--check-versioned-hit (root path text line offset)
  "Search for TEXT in PATH under ROOT, then follow its LINE and OFFSET on disk."
  (let* ((search (ende-test--tool-result 'search_project (list :glob path :query text) root))
         (file (aref (plist-get search :files) 0))
         (hit (aref (plist-get file :matches) 0))
         (version (plist-get file :source_version)))
    (should (stringp version))
    (should (= (plist-get hit :line) line))
    (should (= (plist-get hit :char_offset) offset))
    (should (equal (plist-get (ende-test--tool-result
                               'read_file (list :path path :start_line line :char_offset offset
                                                :char_count (length text) :expected_version version) root)
                              :content) text))))

(defun ende-test--project-tool-json-records
    (name arguments field _root configuration)
  "Call project tool NAME and return JSON-decoded FIELD records."
  (let* ((call (list :id "call-1" :name name
                     :arguments (json-encode arguments)))
         (response (ende-test--tool-response call configuration))
         (decoded (ende-protocol-json-read-string response)))
    (should (eq (ende-protocol-json-get "ok" decoded) t))
    (ende-protocol-json-get
     field (ende-protocol-json-get "result" decoded))))

(defun ende-test--edit-file-call (path edits root)
  "Call `edit_file' for PATH with anchor EDITS under ROOT."
  (ende-tool-call "edit_file"
                  (list (cons "path" path) (cons "edits" edits))
                  root))

(defun ende-test--create-file-call (path content root)
  "Call `create_file' for PATH with CONTENT under ROOT."
  (ende-tool-call "create_file"
                  (list (cons "path" path) (cons "content" content))
                  root))

(defun ende-test--apply-patch-call (patch root &optional access-config)
  "Call apply_patch with PATCH within ROOT and optional ACCESS-CONFIG."
  (ende-tool-call "apply_patch" (list (cons "patch" patch))
                  root access-config))

(defun ende-test--tool-access-config (root forms)
  "Resolve tool access configuration FORMS with project ROOT."
  (with-temp-buffer
    (org-mode)
    (insert
     (ende-test--chat-config-block (cons `(root ,root) forms))
     "* Conversation\n** Tool access\n")
    (ende-test--chat-config-at (ende-chat--build-document) "Tool access")))

(defun ende-test--host-command-call (arguments configuration)
  "Run host command ARGUMENTS asynchronously and wait for its result."
  (let* ((done nil)
         (result nil)
         (cancel nil)
         (ende-tools--register-cancellation-function
          (lambda (function) (setq cancel function))))
    (unwind-protect
        (progn
          (ende-tool-call-async "run_host_command" arguments nil configuration
                               (lambda (value) (setq result value done t)))
          (ende-test--wait-for (lambda () done) :timeout 15.0
                               :description "host command result")
          result)
      (when cancel (funcall cancel)))))

(ert-deftest ende-test/tool-registry-rebuild-removes-stale-registrations ()
  (let ((ende-tools--registry (copy-sequence ende-tools--registry))
        (tools-file
         (expand-file-name "ende-tools.el"
                           (file-name-directory (locate-library "ende.el")))))
    (ende-tool-register
     'ende_test_stale_registration "Stale test tool"
     ende-tools--empty-object-schema
     (lambda (_arguments _root) nil) '(:resource-kind none))
    (should (ende-tool--find 'ende_test_stale_registration))
    (load tools-file)
    (should-not (ende-tool--find 'ende_test_stale_registration))
    (should-not (ende-tool--find 'run_command))
    (should (ende-tool--find 'run_sandbox_command))
    (let ((definitions (ende-tool-definitions (list :active-tools (mapcar #'car ende-tools--registry))))
          (active-names (ende-tool-active-names nil)))
      (should (= (length definitions) (length ende-tools--registry)))
      (should (member 'about_thinking active-names))
      (should-not (memq 'ende_test_stale_registration active-names))
      (should (member "run_sandbox_command"
                      (mapcar (lambda (definition)
                                (alist-get :name
                                           (alist-get :function definition)))
                              definitions))))))

(ert-deftest ende-test/query-dev-db-requires-explicit-activation ()
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block '((tools query_dev_db))) "* Task\n")
    (let* ((policy (ende-test--chat-config-at (ende-chat--build-document) "Task"))
           (names (lambda (config) (ende-test--tool-definition-names (ende-tool-definitions config)))))
      (should-not (plist-get policy :root))
      (should (member "query_dev_db" (funcall names policy)))
      (dolist (config '(nil (:active-tools nil) (:active-tools (updated_memory))))
        (should-not (member "query_dev_db" (funcall names config)))
        (should (string-match-p "not active" (plist-get (ende-test--tool-call
                                                         'query_dev_db '(:sql "SELECT 1") nil config) :error))))
      (dolist (args '((:sql "SELECT 1" :path "other.sqlite") (:sql "SELECT ?" :params [[1]])
                      (:sql "SELECT 1" :refresh_analytics "false")))
        (should-not (plist-get (ende-test--tool-call 'query_dev_db args nil policy) :ok))))))

(ert-deftest ende-test/query-dev-db-follows-the-module-on-disk ()
  (let* ((built (ende-archive-module-file))
         (ende-archive-directory (make-temp-file "ende-query-module-" t))
         (module (ende-archive-module-file))
         (policy '(:active-tools (spawn_agent query_dev_db) :spawn-roles (reader)))
         (environment (list :access-policy policy :registry '((reader :active-tools (query_dev_db))))))
    (unwind-protect
        (cl-flet ((check (available)
                    (let* ((names (ende-test--tool-definition-names (ende-tool-definitions policy)))
                           (snapshot (cdr (read (ende-chat-config-capabilities environment nil t))))
                           (reader (assq 'reader (cdr (assq 'agents snapshot)))))
                      (should (eq (not (member "query_dev_db" names)) (not available)))
                      (dolist (scope (list (assq 'self snapshot) reader))
                        (should (eq (not (memq 'query_dev_db (cdr (assq 'tools (cdr scope))))) (not available)))))))
          (check nil)
          (copy-file built module)
          (check t)
          ;; A readable but unloadable replacement must invalidate a successful probe.
          (write-region "not a module" nil module nil 'silent)
          (check nil)
          (let ((reply (ende-test--tool-call 'query_dev_db '(:sql "SELECT 1") nil policy)))
            (should-not (plist-get reply :ok))
            (should (string-match-p "make archive" (plist-get reply :error))))
          (copy-file built module t)
          (check t)
          (delete-file module)
          (check nil))
      (delete-directory ende-archive-directory t))))

(ert-deftest ende-test/query-dev-db-live-wal-and-on-demand-refresh ()
  (ende-recorder-test--with-archive
    (ende-recorder--ensure ende-dev-database-file)
    (let* ((writer (sqlite-open ende-dev-database-file))
           (analytics (concat ende-dev-database-file ".analytics.sqlite3"))
           (user-emacs-directory (file-name-as-directory dir))
           (ende-dev-database-file (file-name-nondirectory ende-dev-database-file))
           (ende-dev-recording-enabled nil)
           (counts "SELECT (SELECT count(*) FROM main.runs),count(*) FROM analytics.agents"))
      (cl-flet ((query (args)
                  (let* ((call (list :name "query_dev_db" :id "q" :arguments (json-encode args)))
                         (reply (ende-test--tool-response call '(:active-tools (query_dev_db))))
                         (decoded (json-parse-string reply :object-type 'plist)))
                    (should (eq t (plist-get decoded :ok)))
                    (plist-get (plist-get decoded :result) :rows))))
        (unwind-protect
            (progn
              (sqlite-execute writer "INSERT INTO runs(id,directory,started) VALUES('a','/here/',1)")
              (should (equal (query '(:sql "SELECT id,?,?,?,? FROM main.runs" :params ["λ';" nil :json-false 2.5]))
                             [["a" "λ';" :null 0 2.5]]))
              (should-not (file-exists-p analytics))
              (should (equal (query (list :sql counts :refresh_analytics t)) [[1 1]]))
              (sqlite-execute writer "INSERT INTO runs(id,directory,started) VALUES('b','/elsewhere/',2)")
              (should (equal (query (list :sql counts :refresh_analytics :json-false)) [[2 1]]))
              (should (equal (query (list :sql counts :refresh_analytics t)) [[2 2]])))
          (sqlite-close writer))))))

(ert-deftest ende-test/tool-registration-requires-boolean-mutates-local ()
  (let ((ende-tools--registry nil))
    (cl-flet ((register (&optional options)
                (ende-tool-register 'custom "Custom tool" ende-tools--empty-object-schema
                                    #'ignore options)))
      (should-not (ende-tool-mutates-local (register)))
      (should-not (ende-tool-mutates-local (register '(:mutates-local nil))))
      (let ((valid (register '(:mutates-local t))))
        (should (eq t (ende-tool-mutates-local valid)))
        (should (string-match-p ":mutates-local"
                                (error-message-string
                                 (should-error (register '(:mutates-local :write))))))
        (should (eq (ende-tool--find 'custom) valid))))))

(defun ende-test--public-tool-function (definitions name)
  "Return the JSON-decoded public function named NAME in DEFINITIONS."
  (cl-loop for definition in definitions
           for function = (alist-get :function definition)
           when (equal (alist-get :name function) name)
           return (ende-protocol-json-read-string (json-encode function))))

(defun ende-test--public-tool-schema (definitions name)
  "Return the public generated schema for tool NAME from DEFINITIONS."
  (gethash "parameters" (ende-test--public-tool-function definitions name)))

(ert-deftest ende-test/tool-definitions-follow-name-order-after-reregistration ()
  (dolist (order '((gamma alpha beta) (beta gamma alpha)))
    (let ((ende-tools--registry nil))
      (dolist (name order)
        (ende-tool-register name "Original" ende-tools--empty-object-schema #'ignore))
      (ende-tool-register 'beta "Updated" ende-tools--empty-object-schema #'ignore)
      (let ((definitions (ende-tool-definitions)))
        (should (equal (ende-test--tool-definition-names definitions)
                       '("alpha" "beta" "gamma")))
        (should (equal (gethash "description" (ende-test--public-tool-function definitions "beta"))
                       "Updated"))))))

(ert-deftest ende-test/responses-tool-schemas-preserve-choices ()
  (let* ((ordinary (ende-tool-definitions))
         (original (json-encode ordinary))
         (definitions (ende-tool-definitions nil nil 'openai-responses))
         (profile (list :tool-definitions definitions))
         (tools (alist-get :tools (ende-responses--request-body nil profile))))
    (should (equal tools (alist-get :tools (car (alist-get :tools (ende-codex--request-body nil profile))))))
    (should (cl-every (lambda (tool) (eq (alist-get :strict tool) :json-false)) tools))
    (cl-loop for before in ordinary for after in definitions
             unless (member (alist-get :name (alist-get :function after)) '("edit_file" "search_project" "spawn_agent" "web_fetch"))
             do (should (equal before after)))
    (let* ((schema (ende-test--public-tool-schema definitions "web_fetch"))
           (selector (gethash "selector" (gethash "properties" schema))))
      (should (equal (gethash "required" schema) ["selector"]))
      (should (equal (mapcar (lambda (item) (gethash "required" item)) (gethash "anyOf" selector))
                     '(["url"] ["ref"]))))
    (dolist (variant (list (cons ordinary "object") (cons definitions "string")))
      (let* ((schema (ende-test--public-tool-schema (car variant) "spawn_agent"))
             (startup (gethash "startup_calls" (gethash "properties" schema)))
             (item (gethash "items" startup)))
        (should-not (member "startup_calls" (append (gethash "required" schema) nil)))
        (should (= (gethash "maxItems" startup) 8))
        (should (eq (gethash "additionalProperties" item) :false))
        (should (equal (sort (append (gethash "required" item) nil) #'string<) '("arguments" "name")))
        (should (equal (gethash "type" (gethash "arguments" (gethash "properties" item))) (cdr variant)))))
    (cl-labels
        ((check (schema)
           (dolist (key '("oneOf" "not" "allOf"))
             (should-not (gethash key schema)))
           (when-let* ((properties (gethash "properties" schema)))
             (should (eq (gethash "additionalProperties" schema) :false))
             (should (equal (sort (hash-table-keys properties) #'string<)
                            (sort (append (gethash "required" schema) nil) #'string<)))
             (maphash (lambda (_key value) (check value)) properties))
           (when-let* ((items (gethash "items" schema))) (check items))
           (mapc #'check (gethash "anyOf" schema))))
      (dolist (name '("edit_file" "search_project"))
        (let* ((schema (ende-test--public-tool-schema definitions name))
               (properties (gethash "properties" schema))
               (edit (equal name "edit_file"))
               (choice (if edit (gethash "items" (gethash "edits" properties))
                         (gethash "selector" properties)))
               (selectors (if edit '("occurrence" "all") '("query" "patterns" "regexp")))
               (branches (append (gethash "anyOf" choice) nil))
               (choices (mapcar (lambda (branch)
                                 (cl-intersection selectors (append (gethash "required" branch) nil)
                                                  :test #'equal)) branches)))
          (should (equal (gethash "type" schema) "object"))
          (should-not (gethash "anyOf" schema))
          (check schema)
          (should (= (length choices) 3))
          (dolist (selector selectors) (should (member (list selector) choices)))
          (when edit
            (should (member nil choices))
            (let ((all (cl-find-if (lambda (branch) (gethash "all" (gethash "properties" branch))) branches)))
              (should (equal (gethash "enum" (gethash "all" (gethash "properties" all))) [t])))))))
    (should (equal original (json-encode ordinary)))))

(ert-deftest ende-test/responses-wire-keeps-inline-output-and-first-page-optional ()
  (let* ((profile (list :tool-definitions
                        (ende-tool-definitions '(:active-tools (list_history search_history)) nil 'openai-responses t)))
         (flat (alist-get :tools (ende-responses--request-body nil profile)))
         (namespace (car (alist-get :tools (ende-codex--request-body nil profile)))))
    (dolist (tools (list flat (alist-get :tools namespace)))
      (dolist (case '(("run_host_command" "destination") ("run_sandbox_command" "destination")
                      ("read_buffer" "destination") ("list_history" "anchor" "cursor" "kind" "tool")
                      ("search_history" "cursor" "kind" "tool")))
        (let* ((tool (cl-find (car case) tools :test #'equal :key (lambda (x) (alist-get :name x))))
               (wire (ende-protocol-json-read-string (json-encode tool)))
               (schema (gethash "parameters" wire)))
          ;; Missing, JSON null and false have different meanings to Responses.
          (should (eq (gethash "strict" wire) :false))
          (dolist (key (cdr case))
            (let ((field (gethash key (gethash "properties" schema))))
              (should field)
              (when (member key '("kind" "tool"))
                (let* ((branches (gethash "anyOf" field)) (type (lambda (item) (gethash "type" item)))
                       (array (cl-find "array" branches :key type :test #'equal)))
                  (should (cl-find "string" branches :key type :test #'equal))
                  (should (= (gethash "minItems" array) 1))
                  (should (equal (gethash "type" (gethash "items" array)) "string")))))
            (should-not (member key (append (gethash "required" schema) nil)))))))))

(ert-deftest ende-test/responses-search-executes-without-changing-replay ()
  (ende-test--with-project (root)
    (with-temp-file (expand-file-name "search.txt" root) (insert "needle\n"))
    (let ((configuration (list :root root :active-tools '(search_project)
                               :tool-resources '((search_project project))
                               :resources '((project :type file :include-regexps (".*"))))))
      (dolist (selector '(((query . "needle")) ((patterns . ["needle"])) ((regexp . "needle"))))
        (let* ((arguments (concat " \n" (json-encode `((selector . ,selector) (glob . nil)
                                                        (context_before . 0) (context_after . nil)
                                                        (max_results . nil)))))
               (call (list :id "search" :name "search_project" :arguments arguments))
               (response (ende-protocol-json-read-string (ende-test--tool-response call configuration)))
               (replay (ende-codex--request-messages (list (list :role "assistant" :tool-calls (list call))))))
          (should (eq (gethash "ok" response) t))
          (should (= (length (gethash "files" (gethash "result" response))) 1))
          (should (equal (alist-get :arguments (car replay)) arguments)))))
    (dolist (arguments '((:selector nil)
                         (:selector (:query "a" :regexp "b"))
                         (:selector (:query "a") :query "b")
                         (:selector (:query ""))
                         (:selector (:query "a") :context_before :false)))
      (should-error (ende-tools--search-project (ende-tools--search-arguments arguments) root)))))

(defun ende-test--wait-for-host-command-file (path)
  "Wait for the host command to create PATH."
  (ende-test--wait-for (lambda () (file-exists-p path)) :timeout 8.0
                       :description (format "host command file %s" path)))

(defun ende-test--assert-host-process-stopped (pid)
  "Wait until host process PID is gone or only remains as a zombie."
  (ende-test--wait-for
   (lambda ()
     (let ((attributes (process-attributes pid)))
       (or (null attributes)
           (equal (cdr (assq 'state attributes)) "Z"))))
   :timeout 8.0 :description (format "host process %s stopped" pid)))

(defun ende-test--schema-property (schema name)
  "Return the property named NAME from JSON-decoded SCHEMA."
  (gethash name (gethash "properties" schema)))

(defun ende-test--description-mentions (object &rest phrases)
  "Check each literal in PHRASES against JSON OBJECT's public description."
  (let ((description (gethash "description" object)))
    (dolist (phrase phrases)
      (should (string-match-p (regexp-quote phrase) description)))))

(ert-deftest ende-test/project-tool-definitions-are-unique-and-closed ()
  (let* ((definitions (ende-tool-definitions))
         (names (ende-test--tool-definition-names definitions))
         (wire (json-encode definitions)))
    (should (= (length names) (length (delete-dups (copy-sequence names)))))
    (dolist (required '("about_thinking" "project_info" "list_project_files" "file_info"
                        "read_file" "list_project_buffers" "read_buffer" "search_project"
                        "edit_file" "create_file" "create_directory" "delete_file" "apply_patch" "web_fetch"
                        "run_sandbox_command" "run_host_command" "copy_from_sandbox"))
      (should (member required names)))
    (should-not (member "run_command" names))
    (should-not (ende-tool--find "run_command"))
    (should-not (ende-tool--find "edit_source"))
    (should-not (plist-get (ende-tool-call "edit_source" nil) :ok))
    (should (string-match-p "edit_file" wire))
    (should-not (string-match-p "edit_source" wire))
    (dolist (name names)
      (ert-info (name)
        (let ((schema (ende-test--public-tool-schema definitions name)))
          (should (hash-table-p (gethash "properties" schema)))
          (should (eq (gethash "additionalProperties" schema) :false)))))))

(ert-deftest ende-test/project-tool-definitions-advertise-browse-constraints ()
  (let* ((definitions (ende-tool-definitions))
         (search (ende-test--public-tool-schema definitions "search_project"))
         (file (ende-test--public-tool-schema definitions "read_file"))
         (buffer (ende-test--public-tool-schema definitions "read_buffer")))
    (should (= ende-tools-max-search-context-lines 20))
    (should (= ende-tools-max-browse-output-bytes 16384))
    (pcase-dolist (`(,tool ,field ,bound ,expected)
                   `(("file_info" "path" "minLength" 1)
                     ("list_project_files" "glob" "minLength" 1)
                     ("list_project_files" "max_results" "maximum" ,ende-tools-max-listed-files)
                     ("read_file" "path" "minLength" 1)
                     ("read_file" "line_count" "maximum" ,ende-tools-max-read-lines)
                     ("read_buffer" "buffer_id" "minLength" 1)
                     ("read_buffer" "line_count" "maximum" ,ende-tools-max-read-lines)
                     ("search_project" "query" "minLength" 1)
                     ("search_project" "glob" "minLength" 1)
                     ("search_project" "patterns" "minItems" 1)
                     ("search_project" "context_before" "minimum" 0)
                     ("search_project" "context_after" "minimum" 0)
                     ("search_project" "context_before" "maximum" ,ende-tools-max-search-context-lines)
                     ("search_project" "context_after" "maximum" ,ende-tools-max-search-context-lines)
                     ("search_project" "max_results" "maximum" ,ende-tools-max-search-results)
                     ("web_fetch" "max_chars" "maximum" ,ende-web-fetch-max-output-chars)))
      (ert-info ((format "%s.%s %s" tool field bound))
        (let ((schema (ende-test--public-tool-schema definitions tool)))
          (should (= (gethash bound (ende-test--schema-property schema field)) expected)))))
    (should-not (gethash "required" search))
    (pcase-dolist (`(,field ,phrase) '(("query" "literal") ("patterns" "literal") ("regexp" "Emacs")
                                      ("context_before" "Defaults to 0") ("max_results" "Defaults to 30")))
      (ert-info (field)
        (ende-test--description-mentions (ende-test--schema-property search field) phrase)))
    (should (ende-test--schema-property buffer "destination"))
    (should-not (ende-test--schema-property file "destination"))))

(ert-deftest ende-test/project-tool-definitions-describe-anchor-edits ()
  (let* ((schema (ende-test--public-tool-schema (ende-tool-definitions) "edit_file"))
         (edits (ende-test--schema-property schema "edits"))
         (item (gethash "items" edits))
         (anchor (ende-test--schema-property item "anchor"))
         (position (ende-test--schema-property item "position"))
         (occurrence (ende-test--schema-property item "occurrence"))
         (all (ende-test--schema-property item "all")))
    (should (equal (gethash "required" schema) ["path" "edits"]))
    (should-not (ende-test--schema-property schema "buffer_id"))
    (should-not (ende-test--schema-property schema "base_digest"))
    (ende-test--description-mentions schema "disk contents" "visiting buffer")
    (ende-test--description-mentions edits "same original file" "not sequentially" "not overlap")
    (should (= (gethash "minItems" edits) 1))
    (should (= (gethash "maxItems" edits) ende-tools-max-edits))
    (should (equal (gethash "required" item) ["anchor" "position" "text"]))
    (should (eq (gethash "additionalProperties" item) :false))
    (should (= (gethash "minLength" anchor) 1))
    (should (equal (gethash "enum" position) ["before" "after" "replace"]))
    (should-not (gethash "minLength" (ende-test--schema-property item "text")))
    (should (= (gethash "minimum" occurrence) 1))
    (should (eq (gethash "const" all) t))
    (should (equal (gethash "required" (gethash "not" item)) ["occurrence" "all"]))
    (ende-test--description-mentions anchor "original file contents" "one location")
    (ende-test--description-mentions position "before or after" "replace")
    (ende-test--description-mentions occurrence "particular repeated anchor")
    (ende-test--description-mentions all "every matching occurrence")))

(ert-deftest ende-test/project-tool-definitions-describe-file-mutations ()
  (let* ((definitions (ende-tool-definitions))
         (create (ende-test--public-tool-schema definitions "create_file"))
         (directory (ende-test--public-tool-schema definitions "create_directory"))
         (path (ende-test--schema-property create "path"))
         (content (ende-test--schema-property create "content"))
         (copy (ende-test--public-tool-schema definitions "copy_from_sandbox"))
         (patch (ende-test--schema-property (ende-test--public-tool-schema definitions "apply_patch") "patch")))
    (dolist (name '("edit_file" "create_file" "create_directory" "copy_from_sandbox"))
      (ert-info (name) (should-not (ende-tool-read-only (ende-tool--find name)))))
    (should (equal (gethash "required" directory) ["path"]))
    (should (equal (hash-table-keys (gethash "properties" directory)) '("path")))
    (should (= (gethash "minLength" (ende-test--schema-property directory "path")) 1))
    (should (equal (gethash "required" create) ["path" "content"]))
    (should (= (gethash "minLength" path) 1))
    (should (equal (gethash "type" content) "string"))
    (should-not (gethash "minLength" content))
    (ende-test--description-mentions path "parent directory must already exist")
    (ende-test--description-mentions (ende-test--schema-property copy "source")
                                     "workspace-relative" "existing regular file")
    (ende-test--description-mentions (ende-test--schema-property copy "destination")
                                     "independently authorized" "project-relative" "creates a missing file"
                                     "replaces an existing regular file")
    (should (= (gethash "maxLength" patch) ende-patch-max-chars))
    (ende-test--description-mentions patch "*** Begin Patch" "*** Add File" "*** Update File"
                                     "*** Delete File" "@@" "*** End Patch" "exact update context")))

(ert-deftest ende-test/project-tool-definitions-distinguish-host-and-sandbox-commands ()
  (let* ((definitions (ende-tool-definitions))
         (sandbox (ende-test--public-tool-function definitions "run_sandbox_command"))
         (host (ende-test--public-tool-function definitions "run_host_command"))
         (sandbox-schema (gethash "parameters" sandbox)))
    (pcase-dolist (`(,name . ,kind) '(("run_sandbox_command" . file) ("run_host_command" . none)))
      (ert-info (name)
        (let ((tool (ende-tool--find name)))
          (should (ende-tool-async tool))
          (should (eq (ende-tool-resource-kind tool) kind))
          (should-not (ende-tool-requires-resources tool)))))
    (should (equal (gethash "required" sandbox-schema) ["command"]))
    (should (equal (sort (hash-table-keys (gethash "properties" sandbox-schema)) #'string<)
                   '("changesets" "command" "cwd" "destination" "include_local_changes" "timeout")))
    (should (equal (gethash "type" (ende-test--schema-property sandbox-schema "include_local_changes"))
                   "boolean"))
    (let ((choices (gethash "anyOf" (ende-test--schema-property sandbox-schema "changesets"))))
      (should (equal (gethash "type" (aref choices 0)) "array"))
      (should (equal (gethash "enum" (aref choices 1)) ["published"])))
    (ende-test--description-mentions sandbox "private development workspace" "normal tool" "builds" "tests"
                                     "linters" "repository inspection" "temporary diagnostics"
                                     "dedicated project mutation tools")
    (ende-test--description-mentions host "directly on the host" "bypassing the" "private development workspace"
                                     "only when host execution is specifically required"
                                     "edit_file" "create_file" "create_directory" "delete_file" "apply_patch"
                                     "program is only the executable" "args excludes the executable"
                                     "literal arguments" "no implicit shell" "latest capability snapshot"
                                     "Examples are not permissions")
    (ende-test--description-mentions (ende-test--schema-property sandbox-schema "cwd")
                                     "workspace-relative" "private workspace" "optional" "defaults to")
    (ende-test--description-mentions (ende-test--schema-property (gethash "parameters" host) "cwd")
                                     "local working directory" "relative values" "project root"
                                     "absolute local directories" "optional" "default")))

(ert-deftest ende-test/tool-json-results-normalize-only-boolean-fields ()
  (let* ((root (make-temp-file "ende-tool-json-results-" t))
         (configuration
          (ende-test--tool-access-config
           root '((resource project (include "**"))
                  (tools project_info read_file)
                  (set-tool-resources read_file :resources project))))
         (success
          (ende-protocol-json-read-string
           (ende-test--tool-response
            (list :id "ok" :name "project_info" :arguments "{}")
            configuration)))
         (failure
          (ende-protocol-json-read-string
           (ende-test--tool-response
            (list :id "bad" :name "read_file"
                  :arguments "{\"path\":\"missing\"}")
            configuration))))
    (unwind-protect
        (progn
          (should (eq (ende-protocol-json-get "ok" success) t))
          (should (eq (ende-protocol-json-get "ok" failure) :false))
          (dolist (name '("project_info" "run_host_command"))
            (dolist (arguments '("[]" "null" "{invalid"))
              (let ((result
                     (ende-protocol-json-read-string
                      (ende-test--tool-response
                       (list :id "bad-arguments" :name name :arguments arguments)
                       configuration))))
                (should (eq (ende-protocol-json-get "ok" result) :false))
                (should (string-prefix-p
                         "tool arguments are not a JSON object: "
                         (ende-protocol-json-get "error" result))))))
          (should-not (string-match-p "\\\"ok\\\":null"
                                      (json-encode failure)))
          (let* ((done nil)
                 (async-response nil)
                 (async-config
                  (ende-test--tool-access-config root '((tools run_host_command)))))
            (cl-letf (((symbol-function 'ende-tools--run-host-command-process)
                       (lambda (_command _cwd _timeout callback _register)
                         (funcall callback
                                  (list :exit_code 9 :process_ok nil
                                        :stdout "" :stderr ""
                                        :stdout_truncated :json-false
                                        :stderr_truncated :json-false)
                                  nil))))
              (ende-tools-call-async
               (list :id "async" :name "run_host_command"
                     :arguments "{\"command\":{\"program\":\"sh\",\"args\":[\"-c\",\"exit 9\"]}}")
               async-config
               (lambda (response) (setq async-response response done t))))
            (should done)
            (should (eq (ende-protocol-json-get "ok"
                                               (ende-protocol-json-read-string async-response))
                        t))
            (should (eq (ende-protocol-json-get
                         "process_ok"
                         (ende-protocol-json-get
                          "result" (ende-protocol-json-read-string async-response)))
                        :false)))
          (let* ((internal (ende-tool-call "read_file"
                                           '(("path" . "missing")) root configuration))
                 (encoded (ende-tools--json-encode-tool-result internal)))
            (should (null (plist-get internal :ok)))
            (should (string-match-p "\\\"ok\\\":false" encoded)))
          (let ((nullable
                 (ende-protocol-json-read-string
                  (ende-tools--json-encode-tool-result
                   '(:ok t :visiting_buffer nil
                     :visiting_buffer_modified nil
                     :visiting_buffer_warning nil)))))
            (should (eq (ende-protocol-json-get "ok" nullable) t))
            (should (eq (ende-protocol-json-get "visiting_buffer" nullable)
                        :false))
            (should (null (ende-protocol-json-get
                           "visiting_buffer_modified" nullable)))
            (should (eq (ende-protocol-json-get
                         "visiting_buffer_modified"
                         (ende-protocol-json-read-string
                          (ende-tools--json-encode-tool-result
                           '(:ok t :visiting_buffer t
                             :visiting_buffer_modified nil))))
                        :false))
            (should (eq (ende-protocol-json-get
                         "stdout_truncated"
                         (ende-protocol-json-read-string
                          (ende-tools--json-encode-tool-result
                           '(:ok t :stdout_truncated :json-false))))
                        :false))
            (should (null (ende-protocol-json-get
                           "visiting_buffer_warning" nullable)))))
      (delete-directory root t))))

(ert-deftest ende-test/sandbox-command-result-separates-process-success ()
  (should (plist-get (ende-sandbox--result 0 "" "" nil nil) :process_ok))
  (should-not (plist-get (ende-sandbox--result 7 "" "" nil nil) :process_ok)))

(ert-deftest ende-test/chat-host-command-policy-resolves-with-tool-exclusions ()
  (let ((root (make-temp-file "ende-host-policy-" t))
        (restricted '(:restricted t :open ("git") :fixed nil)))
    (unwind-protect
        (progn
          (let ((before '((tools run_host_command)
                          (restrict-host-commands "git")))
                (after '((restrict-host-commands "git")
                         (tools run_host_command)
                         (tools run_host_command))))
            (should (equal (ende-test--tool-access-config root before)
                           (ende-test--tool-access-config root after))))
          (dolist (forms '(((restrict-host-commands))
                           ((restrict-host-commands :unrestricted "git"))
                           ((restrict-host-commands "git" :unrestricted))
                           ((restrict-host-commands :project-git "git"))
                           ((restrict-host-commands (:fixed-args "/usr/bin/git" "status") :project-git))
                           ((define vcs "git")
                            (restrict-host-commands :project-git (:prefix-args vcs "-C" ".")))
                           ((restrict-host-commands "git")
                            (clear-tools)
                            (restrict-host-commands :unrestricted))
                           ((restrict-host-commands "./git"))
                           ((restrict-host-commands "/ssh:host:/usr/bin/git"))
                           ((restrict-host-commands "git status"))
                           ((restrict-host-commands "."))
                           ((restrict-host-commands
                             (:fixed-args "../git" "status")))
                           ((restrict-host-commands (:prefix-args "git")))
                           ((restrict-host-commands (:fixed "git")))))
            (should-error (ende-test--tool-access-config root forms)))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (group development run_host_command read_file edit_file)
                (resource project (include "**"))
                (set-tool-resources read_file :resources project)
                (set-tool-resources edit_file :resources project)))
             "* Conversation\n** Unconfigured\n*** Default active\n"
             (ende-test--chat-config-block '((tools run_host_command)))
             "** Prepared\n"
             (ende-test--chat-config-block '((restrict-host-commands "git")))
             "*** Parent\n"
             (ende-test--chat-config-block '((tools development)))
             "**** Selectively cleared\n"
             (ende-test--chat-config-block
              '((clear-tools run_host_command read_file)))
             "***** Re-enabled\n"
             (ende-test--chat-config-block '((tools run_host_command)))
             "**** Globally cleared\n"
             (ende-test--chat-config-block '((clear-tools)))
             "***** Restored\n"
             (ende-test--chat-config-block '((tools run_host_command)))
             "*** Explicit unrestricted\n"
             (ende-test--chat-config-block
              '((restrict-host-commands :unrestricted)))
             "**** Unrestricted active\n"
             (ende-test--chat-config-block '((tools run_host_command))))
            (let ((document (ende-chat--build-document)))
              (pcase-dolist
                  (`(,title ,active ,policy)
                   `(("Unconfigured" nil :inactive)
                     ("Default active" t :unrestricted)
                     ("Prepared" nil ,restricted)
                     ("Parent" t ,restricted)
                     ("Selectively cleared" nil ,restricted)
                     ("Re-enabled" t ,restricted)
                     ("Globally cleared" nil ,restricted)
                     ("Restored" t ,restricted)
                     ("Explicit unrestricted" nil :unrestricted)
                     ("Unrestricted active" t :unrestricted)))
                (ert-info ((format "Configuration at %s" title))
                  (let* ((configuration
                          (ende-test--chat-config-at document title))
                         (headline
                          (cl-find-if
                           (lambda (node)
                             (equal (org-element-property :raw-value node) title))
                           (ende-chat--document-headlines document)))
                         (environment
                          (ende-chat-config-resolve-environment
                           (ende-chat--document-tree document)
                           (ende-chat--document-parent document) headline)))
                    (should (eq (not (null (memq 'run_host_command
                                                (plist-get configuration
                                                           :active-tools))))
                                active))
                    (should (equal (plist-get configuration :host-command-policy)
                                   policy))
                    (should (equal (plist-get environment :access-policy)
                                   configuration))
                    (unless active
                      (should-not (string-match-p
                                   "host commands:\\|host-command policy:"
                                   (ende-chat-config-capabilities environment)))
                      (let ((call (ende-test--host-command-call
                                   (ende-protocol-json-read-string
                                    "{\"command\":{\"program\":\"true\",\"args\":[]}}")
                                   configuration)))
                        (should-not (plist-get call :ok))
                        (should (string-match-p "tool is not active"
                                                (plist-get call :error))))))))
              (let ((cleared
                     (ende-test--chat-config-at document "Selectively cleared"))
                    (all-cleared
                     (ende-test--chat-config-at document "Globally cleared")))
                (should-not (memq 'read_file (plist-get cleared :active-tools)))
                (should (memq 'edit_file (plist-get cleared :active-tools)))
                (should (equal (plist-get all-cleared :active-tools)
                               (ende-test--work-tools)))))))
      (delete-directory root t))))

(ert-deftest ende-test/chat-host-command-restrictions-replace-by-block ()
  (let ((root (make-temp-file "ende-host-policy-inherit-" t)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert
           (ende-test--chat-config-block
            `((root ,root)
              (tools run_host_command)
              (restrict-host-commands "git")))
           "* Conversation\n** Parent\n*** Replaced\n"
           (ende-test--chat-config-block
            '((restrict-host-commands "emacs" (:fixed-args "ls"))))
           "*** Reset\n"
           (ende-test--chat-config-block
            '((restrict-host-commands :unrestricted)
              (tools run_host_command))))
          (let* ((document (ende-chat--build-document))
                 (parent (ende-test--chat-config-at document "Parent"))
                 (replaced (ende-test--chat-config-at document "Replaced"))
                 (reset (ende-test--chat-config-at document "Reset")))
            (should (equal (plist-get parent :host-command-policy)
                           '(:restricted t :open ("git") :fixed nil)))
            (should (equal (plist-get replaced :host-command-policy)
                           '(:restricted t :open ("emacs") :fixed (("ls")))))
            (should (eq (plist-get reset :host-command-policy) :unrestricted))))
      (delete-directory root t))))

(ert-deftest ende-test/run-host-command-config-needs-no-podman-or-resources ()
  (let* ((root (make-temp-file "ende-host-command-config-" t))
         (configuration
          (ende-test--tool-access-config root '((tools run_host_command)))))
    (unwind-protect
        (progn
          (should (member 'run_host_command
                          (plist-get configuration :active-tools)))
          (should (equal (plist-get configuration :root)
                         (file-name-as-directory root)))
          (should-not (plist-get configuration :podman-image))
          (should-not (assq 'run_host_command
                            (plist-get configuration :tool-resources))))
      (delete-directory root t))))

(ert-deftest ende-test/host-command-schema-is-stable-across-policies ()
  (ende-test--with-project (root)
    (let* ((schema (ende-test--public-tool-schema
                    (ende-tool-definitions) "run_host_command"))
           (properties (gethash "properties" schema))
           (command (gethash "command" properties)))
      (should (equal (gethash "type" schema) "object"))
      (should (equal (gethash "required" schema) ["command"]))
      (should (eq (gethash "additionalProperties" schema) :false))
      (should (equal
               (let ((json-false :false)) (json-encode command))
               (json-encode
                '(:type "object"
                  :properties (:program (:type "string" :minLength 1)
                               :args (:type "array" :items (:type "string")))
                  :required ["program" "args"] :additionalProperties :json-false))))
      (should (= (gethash "minLength" (gethash "cwd" properties)) 1))
      (should (= (gethash "minimum" (gethash "timeout" properties)) 1))
      (should (= (gethash "maximum" (gethash "timeout" properties)) 3600))
      (dolist (rules '((:unrestricted)
                       (:project-git)
                       ("git")
                       ((:fixed-args "make" "test"))
                       ((:prefix-args "make" "test"))
                       ("git" (:fixed-args "true")
                        (:prefix-args "make" "test"))))
        (let ((configuration
               (ende-test--tool-access-config
                root `((tools run_host_command)
                       (restrict-host-commands ,@rules)))))
          (should (equal
                   (json-encode schema)
                   (json-encode
                    (ende-test--public-tool-schema
                     (ende-tool-definitions configuration) "run_host_command")))))))))

(ert-deftest ende-test/host-command-argv-is-literal-under-all-policies ()
  :tags '(integration)
  (ende-test--with-project (root)
    (let ((literals '("|" ";" "&&" "||" ">" "$(x)" "`x`" "a b" "")))
      (dolist (rules '((:unrestricted) ("printf")))
        (let* ((configuration
                (ende-test--tool-access-config
                 root `((tools run_host_command)
                        (restrict-host-commands ,@rules))))
               (command (make-hash-table :test #'equal)))
          (puthash "program" "printf" command)
          (puthash "args" (vconcat (cons "%s\\n" literals)) command)
          (let ((call (ende-test--host-command-call
                       (list (cons "command" command)) configuration)))
            (should (plist-get call :ok))
            (should (equal (plist-get (plist-get call :result) :stdout)
                           (concat (mapconcat #'identity literals "\n") "\n")))))))))

(ert-deftest ende-test/host-command-absolute-paths-match-exactly ()
  (let* ((root (make-temp-file "ende host " t))
         (program (expand-file-name "printf" root)))
    (unwind-protect
        (progn
          (make-symbolic-link (executable-find "printf") program)
          (dolist (rule (list program
                             (list :fixed-args program "%s" "hello")
                             (list :prefix-args program "%s")))
            (let* ((configuration
                    (ende-test--tool-access-config
                     root `((tools run_host_command)
                            (restrict-host-commands ,rule))))
                   (command (make-hash-table :test #'equal)))
              (puthash "program" program command)
              (puthash "args" ["%s" "hello"] command)
              (let ((call (ende-test--host-command-call
                           (list (cons "command" command)) configuration)))
                (should (plist-get call :ok))
                (should (plist-get (plist-get call :result) :process_ok))
                (should (equal (plist-get (plist-get call :result) :stdout)
                               "hello")))
              (dolist (other (list "printf" (executable-find "printf")))
                (puthash "program" other command)
                (should-not
                 (plist-get
                  (ende-test--host-command-call
                   (list (cons "command" command)) configuration)
                  :ok))))))
      (delete-directory root t))))

(ert-deftest ende-test/host-command-authorization-uses-argv-boundaries ()
  (ende-test--with-project (root)
    (let ((restricted
           (ende-test--tool-access-config
            root '((tools run_host_command)
                   (restrict-host-commands
                    "git" (:fixed-args "true") (:fixed-args "emacs" "--version")
                    (:prefix-args "make" "test"))))))
      (dolist (case '((("git" "status" ";" "a b" "") t)
                      (("true") t)
                      (("true" "extra") nil)
                      (("emacs" "--version") t)
                      (("emacs" "--version" "extra") nil)
                      (("make" "test") t)
                      (("make" "test" "-k") t)
                      (("make") nil)
                      (("make" "testing") nil)
                      (("make" "test -k") nil)
                      (("make" "-k" "test") nil)
                      (("other" "test") nil)))
        (let ((command (make-hash-table :test #'equal))
              (argv (car case))
              (allowed (cadr case))
              started)
          (puthash "program" (car argv) command)
          (puthash "args" (vconcat (cdr argv)) command)
          (cl-letf (((symbol-function 'ende-tools--run-host-command-process)
                     (lambda (actual cwd timeout callback _register)
                       (setq started t)
                       (should (equal actual argv))
                       (should (equal cwd (file-name-as-directory root)))
                       (should (= timeout 300))
                       (funcall callback '(:exit_code 0) nil))))
            (let ((call (ende-test--host-command-call
                         (list (cons "command" command)) restricted)))
              (should (eq (plist-get call :ok) allowed))
              (unless allowed
                (should (string-match-p "not allowed" (plist-get call :error))))))
          (should (eq started allowed)))))))

(ert-deftest ende-test/host-command-project-git-checks-cwd-and-global-options-only ()
  (ende-test--with-project (root)
    (make-directory (expand-file-name "sub" root))
    (let* ((policy (ende-test--tool-access-config
                    root '((tools run_host_command)
                           (restrict-host-commands :project-git (:fixed-args "make" "test")))))
           (directory (plist-get policy :root))
           (snapshot (read (ende-chat-config-capabilities (list :access-policy policy))))
           (commands (alist-get 'host-commands (alist-get 'self (cdr snapshot))))
           (git (assq 'project-git (cdr commands))))
      (should-not (alist-get 'open (cdr commands)))
      (should (equal (cadr git) "git"))
      (should (equal (assq 'cwd (cddr git)) '(cwd root)))
      (should (member "--no-pager" (alist-get 'global-flags (cddr git))))
      (pcase-dolist (`(,cwd ,argv ,expected)
                     `((nil ("git" "rev-parse" "HEAD") ,directory)
                       ("." ("git" "-C" "." "--no-pager" "status" "--short") ,directory)
                       (,root ("git" "--literal-pathspecs" "-C" ,(directory-file-name directory)
                                     "diff" "-C" "--" "--git-dir") ,directory)
                       (nil ("git" "commit" "-C" "HEAD") ,directory)
                       ("sub" ("git" "status") nil)
                       (".." ("git" "-C" "." "status") nil)
                       (nil ("git" "-C" "sub" "status") nil)
                       (nil ("git" "-C" "." "--no-pager" "-C" ".." "status") nil)
                       (nil ("git" "-C") nil)
                       (nil ("git" "--git-dir=../.git" "status") nil)
                       (nil ("git" "--work-tree" ".." "add" "-A") nil)
                       (nil ("git" "--bare" "log") nil)
                       (nil ("git" "-c" "core.worktree=.." "status") nil)
                       (nil ("git" "--config-env=core.worktree=HOME" "status") nil)
                       (nil ("/usr/bin/git" "status") nil)
                       ("sub" ("make" "test") ,(expand-file-name "sub/" directory))
                       (nil ("make" "install") nil)))
        (ert-info ((format "%S in %S" argv cwd))
          (let ((command (make-hash-table :test #'equal)) launch)
            (puthash "program" (car argv) command)
            (puthash "args" (vconcat (cdr argv)) command)
            (cl-letf (((symbol-function 'ende-tools--run-host-command-process)
                       (lambda (actual dir _timeout callback _register)
                         (setq launch (list actual dir))
                         (funcall callback '(:exit_code 0) nil))))
              (let ((call (ende-test--host-command-call
                           `(("command" . ,command) ,@(when cwd `(("cwd" . ,cwd)))) policy)))
                (should (eq (plist-get call :ok) (and expected t)))
                (should (equal launch (and expected (list argv expected))))))))))))

(ert-deftest ende-test/host-command-validates-argv-before-starting ()
  (ende-test--with-project (root)
    (dolist (rules '((:unrestricted) ("true")))
      (let ((configuration
             (ende-test--tool-access-config
              root `((tools run_host_command)
                     (restrict-host-commands ,@rules))))
            started)
        (cl-letf (((symbol-function 'ende-tools--run-host-command-process)
                   (lambda (&rest _)
                     (setq started t)
                     (error "invalid command reached runner"))))
          (dolist (json '("{\"command\":\"true\"}"
                          "{\"command\":[\"true\"]}"
                          "{\"command\":{\"args\":[]}}"
                          "{\"command\":{\"program\":1,\"args\":[]}}"
                          "{\"command\":{\"program\":\"\",\"args\":[]}}"
                          "{\"command\":{\"program\":\"true\"}}"
                          "{\"command\":{\"program\":\"true\",\"args\":\"extra\"}}"
                          "{\"command\":{\"program\":\"true\",\"args\":[1]}}"
                          "{\"command\":{\"program\":\"true\",\"args\":[],\"extra\":1}}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"extra\":1}"
                          "{\"command\":{\"program\":\"true\\u0000\",\"args\":[]}}"
                          "{\"command\":{\"program\":\"true\",\"args\":[\"\\u0000\"]}}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"cwd\":\"\"}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"cwd\":\"missing\"}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"cwd\":\"/ssh:host:/tmp\"}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"cwd\":\"\\u0000\"}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"timeout\":0}"
                          "{\"command\":{\"program\":\"true\",\"args\":[]},\"timeout\":3601}"))
            (should-not
             (plist-get (ende-test--host-command-call
                         (ende-protocol-json-read-string json) configuration)
                        :ok))))
        (should-not started)))))

(ert-deftest ende-test/project-fixture-cleans-up-after-abnormal-exit ()
  (let (owned-root owned-buffer unrelated-buffer unrelated-path)
    (unwind-protect
        (progn
          (should-error
           (ende-test--with-project (root)
             (setq owned-root root
                   unrelated-path (concat root "-unrelated"))
             (with-temp-file unrelated-path (insert "outside"))
             (setq unrelated-buffer (find-file-noselect unrelated-path)
                   owned-buffer (find-file-noselect
                                 (expand-file-name "owned.txt" root)))
             (with-current-buffer unrelated-buffer (insert "changed"))
             (with-current-buffer owned-buffer (insert "unsaved"))
             (error "fixture failure")))
          (should-not (file-exists-p owned-root))
          (should-not (buffer-live-p owned-buffer))
          (should (buffer-live-p unrelated-buffer))
          (should (file-exists-p unrelated-path))
          (with-current-buffer unrelated-buffer
            (should (buffer-modified-p))
            (should (equal (buffer-string) "changedoutside"))))
      (when (buffer-live-p unrelated-buffer)
        (with-current-buffer unrelated-buffer (set-buffer-modified-p nil))
        (kill-buffer unrelated-buffer))
      (when (and unrelated-path (file-exists-p unrelated-path))
        (delete-file unrelated-path)))))

(ert-deftest ende-test/restricted-host-command-policy-is-enforced-by-tool-dispatch ()
  (ende-test--with-project (root)
    (let* ((configuration
          (ende-test--tool-access-config
           root '((tools run_host_command)
                  (restrict-host-commands
                   "printf" (:fixed-args "true")))))
         (arguments (make-hash-table :test #'equal))
         (started nil))
    (puthash "program" "true" arguments)
    (puthash "args" ["extra"] arguments)
    (let ((result nil))
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest _)
                   (setq started t)
                   (error "process must not start"))))
        (ende-tool-call-async
         "run_host_command" `(("command" . ,arguments)) nil configuration
         (lambda (value) (setq result value))))
      (should-not started)
      (should-not (plist-get result :ok))
      (should (string-match-p "not allowed"
                              (plist-get result :error)))))))

(ert-deftest ende-test/async-tool-dispatch-delivers-one-terminal-result ()
  (let ((ende-tools--registry (copy-sequence ende-tools--registry))
        (calls 0))
    (ende-tool-register
     'ende_test_async "Async test" ende-tools--empty-object-schema
     (lambda (_arguments _root callback)
       (funcall callback '(:accepted t) nil)
       (funcall callback nil "late failure")
       (error "failure after completion"))
     '(:resource-kind none :requires-root nil :async t))
    (ende-tool-call-async
     'ende_test_async nil nil nil
     (lambda (value)
       (cl-incf calls)
       (should (plist-get value :ok))))
    (should (= calls 1))))

(ert-deftest ende-test/async-tool-dispatch-keeps-sync-failure-context-and-recovery ()
  (let ((ende-tools--registry nil)
        (policy '(:active-tools (write)))
        (report [(:path "file" :status "restored")])
        replies)
    (ende-tool-register
     'write "Mutation" ende-tools--empty-object-schema
     (lambda (_arguments _root) (signal 'ende-tool-mutation-failure (list "rolled back" report)))
     '(:resource-kind none :requires-root nil :mutates-local t))
    (ende-tool-call-async
     "write" nil nil policy
     (lambda (value) (push (list ende-tools--access-tool ende-tools--access-config value) replies)))
    (should (equal replies `((write ,policy (:ok nil :tool "write" :error "rolled back" :recovery ,report)))))))

(ert-deftest ende-test/restricted-host-process-cancellation-and-timeout-stop-work ()
  :tags '(integration)
  (let* ((root (make-temp-file "ende-host-direct-stop-" t))
         (configuration
          (ende-test--tool-access-config
           root '((tools run_host_command)
                  (restrict-host-commands "sh"))))
         (cancel-file (expand-file-name "restricted-cancel.pid" root))
         (timeout-file (expand-file-name "restricted-timeout.pid" root))
         (process nil)
         (cancel nil)
         (real-make-process (symbol-function 'make-process)))
    (unwind-protect
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest arguments)
                     (setq process (apply real-make-process arguments))))
                  (ende-tools--register-cancellation-function
                   (lambda (function) (setq cancel function))))
          (let* ((command (make-hash-table :test #'equal))
                 (result nil))
            (puthash "program" "sh" command)
            (puthash "args"
                     (vector "-c" (format "sleep 30 & echo $! > %s; wait"
                                           (shell-quote-argument cancel-file)))
                     command)
            (ende-tool-call-async
             "run_host_command" (list (cons "command" command)) nil configuration
             (lambda (value) (setq result value)))
            (ende-test--wait-for (lambda () process) :timeout 5
                                 :description "host process started")
            (should (process-live-p process))
            (should (functionp cancel))
            (ende-test--wait-for-host-command-file cancel-file)
            (let ((pid (string-to-number
                        (with-temp-buffer
                          (insert-file-contents cancel-file)
                          (buffer-string)))))
              (should (process-attributes pid))
              (funcall cancel)
              (should (ende-test--assert-host-process-stopped pid)))
            (should (not (plist-get result :ok))))
          (setq process nil cancel nil)
          (let* ((command (make-hash-table :test #'equal))
                 (done nil)
                 (result nil))
            (puthash "program" "sh" command)
            (puthash "args"
                     (vector "-c" (format "sleep 30 & echo $! > %s; wait"
                                           (shell-quote-argument timeout-file)))
                     command)
            (ende-tool-call-async
             "run_host_command"
             (list (cons "command" command) (cons "timeout" 1)) nil configuration
             (lambda (value) (setq result value done t)))
            (ende-test--wait-for (lambda () done) :timeout 8
                                 :description "host timeout result")
            (should done)
            (should (= (plist-get (plist-get result :result) :exit_code) 124))
            (ende-test--wait-for-host-command-file timeout-file)
            (should (ende-test--assert-host-process-stopped
                     (string-to-number
                      (with-temp-buffer
                        (insert-file-contents timeout-file)
                        (buffer-string)))))))
      (when (and (processp process) (process-live-p process))
        (delete-process process))
      (delete-directory root t))))

(ert-deftest ende-test/run-host-command-uses-host-cwd-and-captures-results ()
  :tags '(integration)
  (let* ((root (make-temp-file "ende-host-command-" t))
         (cwd (expand-file-name "work" root))
         (configuration
          (ende-test--tool-access-config root '((tools run_host_command))))
         (call nil))
    (unwind-protect
        (progn
          (make-directory cwd)
          (setq call
                (ende-test--host-command-call
                 (ende-protocol-json-read-string
                  "{\"command\":{\"program\":\"sh\",\"args\":[\"-c\",\"printf 'out:%s\\\\n' \\\"$PWD\\\"; printf 'err\\\\n' >&2; exit 7\"]},\"cwd\":\"work\"}")
                 configuration))
          (should (plist-get call :ok))
          (let ((result (plist-get call :result)))
            (should (= (plist-get result :exit_code) 7))
            (should-not (plist-get result :process_ok))
            (should (equal (plist-get result :stdout)
                           (format "out:%s\n" cwd)))
            (should (equal (plist-get result :stderr) "err\n"))
            (should (eq (plist-get result :stdout_truncated) :json-false))
            (should (eq (plist-get result :stderr_truncated) :json-false)))
          (setq call
                (ende-test--host-command-call
                 (ende-protocol-json-read-string
                  "{\"command\":{\"program\":\"printf\",\"args\":[\"%070000d\",\"0\"]}}")
                 configuration))
          (should (plist-get call :ok))
          (let ((result (plist-get call :result)))
            (should (= (plist-get result :exit_code) 0))
            (should (plist-get result :process_ok))
            (should (= (length (plist-get result :stdout)) 65536))
            (should (eq (plist-get result :stdout_truncated) t))))
      (delete-directory root t))))

(ert-deftest ende-test/run-host-command-nested-sentinel-resumes-on-main ()
  :tags '(integration)
  (let ((start (symbol-function 'make-process))
        (send (symbol-function 'process-send-string))
        process sentinel writer cancel calls timer fired)
    (unwind-protect
        ;; Route the real exit notification through a pipe write instead of
        ;; racing another subprocess to trigger the sentinel on the writer.
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq sentinel (plist-get args :sentinel)
                           process (apply start (plist-put args :sentinel #'ende-worker-send)))))
                  ((symbol-function 'process-send-string)
                   (lambda (proc text)
                     (if (not (eq proc process)) (funcall send proc text)
                       (setq writer (current-thread))
                       (funcall sentinel proc text)))))
          (ende-tools--run-host-command-process
           '("sh" "-c" "printf out; printf err >&2; exit 7") default-directory 10
           (lambda (value error)
             (push (list (current-thread) error (plist-get value :exit_code)
                         (plist-get value :stdout) (plist-get value :stderr)) calls)
             (setq timer (run-at-time 0 nil (lambda () (setq fired (current-thread))))))
           (lambda (fn) (setq cancel fn)))
          (let ((late-cancel cancel))
            (ende-test--wait-for (lambda () calls) :timeout 3 :description "host completion")
            (should (and writer (not (eq writer main-thread))))
            (should-not cancel)
            (funcall late-cancel)
            (should (equal calls (list (list main-thread nil 7 "out" "err"))))
            (ende-test--wait-for (lambda () fired) :timeout 3 :description "host continuation")
            (should (eq fired main-thread))))
      (when cancel (funcall cancel))
      (when timer (cancel-timer timer)))))

(ert-deftest ende-test/only-leaf-agents-get-inline-only-tool-schemas ()
  (dolist (api '(openai-responses anthropic-messages))
    ;; Build in both directions: one job must not mutate the registry for the next.
    (dolist (case '((agent nil nil) (agent t t) (chat nil t) (agent nil nil)))
      (pcase-let* ((`(,kind ,delegates ,capture) case)
                   (policy (if delegates '(:active-tools (spawn_agent) :spawn-roles (worker))
                             '(:active-tools (run_host_command) :spawn-roles (worker))))
                   (job (ende--make-job :type kind :access-policy policy :profile (list :api api))))
        (ende-agent--set-tool-definitions job policy)
        (let ((definitions (plist-get (ende-job-profile job) :tool-definitions)))
          (dolist (name '("run_host_command" "run_sandbox_command" "read_buffer"))
            (let* ((schema (ende-test--public-tool-schema definitions name))
                   (destination (gethash "destination" (gethash "properties" schema))))
              (should (eq (not (null destination)) capture))
              (should (eq (gethash "additionalProperties" schema) :false))))
          ;; This destination is a required file path, not evidence capture.
          (should (member "destination" (append (gethash "required" (ende-test--public-tool-schema
                                                                      definitions "copy_from_sandbox")) nil))))))))

(ert-deftest ende-test/leaf-agent-runs-commands-inline-but-rejects-evidence-capture ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (leaf)
      (let ((policy (ende-test--tool-access-config root '((tools run_host_command) (restrict-host-commands "sh"))))
            (args '(:command (:program "sh" :args ["-c" "printf x >> runs; cat runs"]))))
        (setf (ende-job-access-policy leaf) policy)
        (cl-flet ((run (id &optional destination)
                    (let* ((request (list :id id :name "run_host_command"
                                          :arguments (json-encode (append args destination))))
                           (call (car (ende-agent--prepare-calls leaf (list request))))
                           (wire (ende-test--tool-response call policy)))
                      (ende-agent--tool-result-message leaf call wire)
                      (json-parse-string wire :object-type 'plist))))
          (should (equal (plist-get (plist-get (run "inline") :result) :stdout) "x"))
          (should-not (plist-get (ende-job-instruction leaf) :evidence-index))
          (let ((reply (run "capture" '(:destination (:type "evidence")))))
            (should-not (plist-get (plist-get reply :result) :evidence))
            (should (eq (plist-get reply :ok) :false))
            (should-not (plist-get (ende-job-instruction leaf) :evidence-index))
            (should (equal (ende-test--disk-text (expand-file-name "runs" root)) "x")))
          (let* ((listing (ende-tool-call 'list_evidence '(:end_index 1) nil policy))
                 (row (aref (plist-get (plist-get listing :result) :items) 0))
                 (read (ende-tool-call 'read_evidence (list :id (plist-get row :id)) nil policy))
                 (record (json-parse-string (plist-get (plist-get read :result) :content) :object-type 'plist)))
            (should (equal (plist-get row :tool) "run_host_command"))
            (should (equal (plist-get (plist-get record :result) :stdout) "x"))))))))

(ert-deftest ende-test/evidence-describes-search-results-and-redacts-command-payloads ()
  (ende-test--with-project (root)
    (with-temp-file (expand-file-name "report.txt" root) (insert "needle\nneedle\n"))
    (ende-test--with-capture-job (owner)
      (let ((config (ende-test--tool-access-config root '((tools search_project run_host_command)
                                                          (resource reports (include "*.txt"))
                                                          (set-tool-resources search_project :resources reports)
                                                          (restrict-host-commands "true")))))
        (cl-flet ((row (name args)
                    (let ((call (ende-test--observation-call owner name args)))
                      (ende-agent--tool-result-message owner call (ende-test--tool-response call config owner))
                      (let ((r (aref (plist-get (ende-evidence--list-tool '(:max_results 1) nil) :items) 0)))
                        (should (equal (plist-get r :tool) name)) (plist-get r :description)))))
          (should (equal "literal=\"needle\"; glob=*.txt; 1 hit; truncated"
                         (row "search_project" '(:selector (:query "needle") :glob "*.txt" :max_results 1))))
          (should (equal "regexp=\"^absent\"; scope=project; 0 hits"
                         (row "search_project" '(:regexp "^absent"))))
          (should (equal "[\"make\",\"check\",\"…\"]; cwd=sub; failed"
                         (row "run_host_command" '(:command (:program "make" :args ["check" "--token" "SECRET"]) :cwd "sub"))))
          (should (equal "shell script; cwd=.; failed"
                         (row "run_sandbox_command" '(:command "echo SECRET | other-command"))))
          (should (plist-get (aref (plist-get (ende-evidence--list-tool nil nil) :items) 0) :command_failed))
          (ende-transcript-record-context-fence (ende-job-transcript owner) "Checkpoint")
          (let ((headers (plist-get (ende-recall-list (ende-recall-scope owner t) '(:order "top")) :items)))
            (should (string-search "1 hit; truncated" (plist-get (aref headers 0) :subject)))
            (should-not (string-search "SECRET" (json-encode headers)))))))))

(ert-deftest ende-test/host-capture-freezes-more-than-an-ordinary-result ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let* ((command '(:program "sh" :args ["-c" "cat out; cat err >&2; exit 7"]))
             (config (ende-test--tool-access-config root '((tools run_host_command) (restrict-host-commands "sh"))))
             (marker "雪 past inline\n") (prefix 70001) (limit (+ prefix (length marker)))
             (args (list :command command))
             (plain (ende-test--observation-call owner "run_host_command" args))
             (capture (ende-test--observation-call owner "run_host_command"
                                                   (append args (list :destination (list :type "evidence" :label "Build" :max_chars limit))))))
        (with-temp-file (expand-file-name "out" root) (insert (make-string prefix ?x) marker "omitted"))
        (with-temp-file (expand-file-name "err" root) (insert "diagnostic\n"))
        (let ((inline (ende-test--tool-response plain config owner)))
          (should (= (length (plist-get (plist-get (json-parse-string inline :object-type 'plist) :result) :stdout)) 65536))
          (ende-agent--tool-result-message owner plain inline))
        (let* ((listing (ende-tool-call 'list_evidence nil nil (ende-job-access-policy owner)))
               (past-row (aref (plist-get (plist-get listing :result) :items) 0))
               (past-id (plist-get past-row :id)) (wire (ende-test--tool-response capture config owner))
               (result (plist-get (json-parse-string wire :object-type 'plist :array-type 'list) :result))
               (evidence (plist-get result :evidence)) (id (plist-get evidence :id))
               (model (ende-agent--tool-result-message owner capture wire))
               (entry (car (last (ende-transcript-entries (ende-job-transcript owner))))))
          (let* ((page (ende-evidence--list-tool nil nil)) (rows (plist-get page :items)) (row (aref rows 0)))
            (should (= (length rows) 2)) (should (equal (aref rows 1) past-row))
            (dolist (r (list past-row row))
              (should (equal (plist-get r :tool) "run_host_command"))
              (should (equal (plist-get r :exit_code) 7))
              (should (string-prefix-p "[\"sh\",\"…\"]; cwd=.; exit=7" (plist-get r :description)))
              (should-not (string-search "cat out" (plist-get r :description))))
            (should (string-suffix-p "clipped=stdout" (plist-get past-row :description)))
            (should (equal (plist-get row :id) id)) (should (string-suffix-p "Build" (plist-get row :description)))
            (should (equal (append (plist-get row :streams) nil)
                           (list (list :name "stdout" :length limit :clipped t) '(:name "stderr" :length 11 :clipped nil)))))
          (should (= (plist-get result :exit_code) 7))
          (should (eq (plist-get result :process_ok) :false))
          (should-not (plist-member result :stdout)) (should-not (plist-member result :stderr))
          (should (equal (plist-get evidence :label) "Build"))
          (should (equal (plist-get evidence :streams)
                         (list (list :name "stdout" :length limit :clipped t) '(:name "stderr" :length 11 :clipped :false))))
          (dolist (text (list wire (plist-get model :content) (ende-transcript-entry-text entry)))
            (should (< (length text) 512))
            (should-not (string-search "past inline" text)) (should-not (string-search "diagnostic" text)))
          (should (equal (plist-get (ende-test--read-capture owner id :stream "stdout" :start prefix) :content) marker))
          (should (equal (plist-get (ende-test--read-capture owner id :stream "stderr") :content) "diagnostic\n"))
          (let ((miss (ende-test--read-capture owner past-id :query "past inline" :start 65000)))
            (should-not (plist-get miss :found)) (should-not (plist-get miss :next_start)))
          (let ((handoff (ende-evidence-catalog (ende-evidence-resolve owner (list past-id)))))
            (should (string-search "stderr_start=" handoff))
            (should-not (string-search "diagnostic" handoff))))
        ;; The serialized command result, not a second capture, remains the single stream.
        (with-temp-file (expand-file-name "out" root) (insert "\"stderr\":\"decoy\"" (make-string 3000 ?x) "failed in parser"))
        (let* ((call (ende-test--observation-call owner "run_host_command" args))
               (wire (ende-test--tool-response call config owner)))
          (ende-agent--tool-result-message owner call wire)
          (let* ((item (car (last (ende-evidence-owned-items owner))))
                 (text (ende-evidence-catalog (list item)))
                 (offset (plist-get (ende-evidence-item-metadata item) :stderr_start)))
            (should (string-prefix-p "\"stderr\"" (substring wire offset)))
            (should (string-search (format "next_start=0 start=%d" (- (length wire) 1024)) text))
            (should (string-search "failed in parser" text))
            (should (string-search "diagnostic" text))
            (should-not (string-search "decoy" text))
            (let* ((startup (list (list (ende-evidence-item-id item) "result" offset (length wire))))
                   (rest (ende-evidence-catalog (list item) startup)))
              (should (string-search (format "next_start=0 start=%d" (- offset 1024)) rest))
              (should (string-search "failed in parser" rest))
              (should-not (string-search "diagnostic" rest)))))))))

(ert-deftest ende-test/host-capture-publishes-only-on-current-completion ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let* ((args (ende-protocol-json-read-string "{\"command\":{\"program\":\"true\",\"args\":[]},\"destination\":{\"type\":\"evidence\"}}"))
             (value '(:exit_code 0 :process_ok t :stdout "x" :stderr ""))
             pending response)
        (cl-letf (((symbol-function 'ende-tools--run-host-command-process)
                   (lambda (_argv _cwd _timeout done _register &optional _limit) (setq pending done))))
          (let ((dest (gethash "destination" args)))
            (dolist (invalid '(0 1048577))
              (puthash "max_chars" invalid dest)
              (ende-tool-call-async 'run_host_command args root nil (lambda (r) (setq response r)))
              (should-not pending) (should-not (plist-get response :ok)))
            (remhash "max_chars" dest))
          (dolist (scenario '(cancelled stale current))
            (setq pending nil response nil)
            (ende-tool-call-async 'run_host_command args root nil (lambda (r) (setq response r)))
            (should pending) (should-not response) (should-not (plist-get (ende-job-instruction owner) :evidence-index))
            (let ((ende-tools--execution-owner nil))
              (pcase scenario
                ('cancelled (funcall pending nil "command cancelled"))
                ('stale (setf (ende-job-execution-generation owner) 1) (funcall pending value nil))
                ('current (funcall pending value nil)))
              (funcall pending value nil))
            (if (eq scenario 'current)
                (should (equal (plist-get (plist-get (plist-get response :result) :evidence) :label) "run_host_command"))
              (should-not (plist-get response :ok))
              (should-not (plist-get (ende-job-instruction owner) :evidence-index)))))))))

(ert-deftest ende-test/run-host-command-cancellation-and-timeout-kill-groups ()
  :tags '(integration)
  (let* ((root (make-temp-file "ende-host-command-stop-" t))
         (configuration
          (ende-test--tool-access-config root '((tools run_host_command))))
         (cancel-file (expand-file-name "cancel.pid" root))
         (timeout-file (expand-file-name "timeout.pid" root))
         (cancel-function nil)
         (timeout-cancel nil))
    (unwind-protect
        (progn
          (let ((done nil)
                (calls 0)
                (call-result nil)
                (command (make-hash-table :test #'equal))
                (ende-tools--register-cancellation-function
                 (lambda (function) (setq cancel-function function))))
            (puthash "program" "sh" command)
            (puthash "args"
                     (vector "-c" (format "sleep 30 & echo $! > %s; wait"
                                          (shell-quote-argument cancel-file)))
                     command)
            (ende-tool-call-async
             "run_host_command"
             (list (cons "command" command))
             nil configuration
             (lambda (value)
               (setq calls (1+ calls) call-result value done t)))
            (ende-test--wait-for-host-command-file cancel-file)
            (let ((pid (string-to-number
                        (with-temp-buffer
                          (insert-file-contents cancel-file)
                          (buffer-string)))))
              (should (> pid 0))
              (should (process-attributes pid))
              (should (functionp cancel-function))
              (funcall cancel-function)
              (should done)
              (should (= calls 1))
              (should-not (plist-get call-result :ok))
              (ende-test--assert-host-process-stopped pid)
              (accept-process-output nil 0.1)
              (should (= calls 1))))
          (let ((done nil)
                (calls 0)
                (call-result nil)
                (command (make-hash-table :test #'equal))
                (ende-tools--register-cancellation-function
                 (lambda (function) (setq timeout-cancel function))))
            (puthash "program" "sh" command)
            (puthash "args"
                     (vector "-c" (format "sleep 30 & echo $! > %s; wait"
                                          (shell-quote-argument timeout-file)))
                     command)
            (ende-tool-call-async
             "run_host_command"
             (list (cons "command" command) (cons "timeout" 1))
             nil configuration
             (lambda (value)
               (setq calls (1+ calls) call-result value done t)))
            (ende-test--wait-for-host-command-file timeout-file)
            (let ((pid (string-to-number
                        (with-temp-buffer
                          (insert-file-contents timeout-file)
                          (buffer-string)))))
              (ende-test--wait-for (lambda () done) :timeout 8.0
                                   :description "host timeout callback")
              (should done)
              (should (= calls 1))
              (should (plist-get call-result :ok))
              (should (= (plist-get (plist-get call-result :result)
                                    :exit_code)
                         124))
              (should (> pid 0))
              (ende-test--assert-host-process-stopped pid)
              (accept-process-output nil 0.1)
              (should (= calls 1)))))
      (when (functionp cancel-function)
        (funcall cancel-function))
      (when (functionp timeout-cancel)
        (funcall timeout-cancel))
      (delete-directory root t))))

(ert-deftest ende-test/project-tools-run-in-the-background-after-reload ()
  :tags '(integration)
  (let* ((root (make-temp-file "ende-background-tools-" t))
         (retained (ende--make-job :state 'completed))
         (cache (ende-agent--project-cache retained)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "source.txt" root) (insert "needle\n"))
          (should (eq cache (gethash retained ende-agent--project-caches)))
          (ende-reload)
          (should-not (gethash retained ende-agent--project-caches))
          (should (ende-job-p retained))
          (dolist (case '(("project_info" nil)
                          ("file_info" (:path "source.txt" :include_content_metadata t))
                          ("search_project" (:query "needle"))))
            (let (done result cancel)
              (let ((ende-tools--register-cancellation-function
                     (lambda (function) (setq cancel function))))
                (unwind-protect
                    (progn
                      (ende-tool-call-async
                       (car case) (cadr case) root nil
                       (lambda (value) (setq result value done t)))
                      (should-not done)
                      (ende-test--wait-for (lambda () done))
                      (should (plist-get result :ok)))
                  (when cancel (funcall cancel)))))))
      (delete-directory root t))))

(ert-deftest ende-test/project-tool-collections-encode-as-json-arrays ()
  (let* ((root (make-temp-file "ende-tools-json-collections-" t))
         (alpha (expand-file-name "alpha.txt" root))
         (beta (expand-file-name "beta.txt" root))
         (buffers nil)
         (empty-arguments (make-hash-table :test 'equal))
         (search-arguments (make-hash-table :test 'equal)))
    (puthash "query" "needle" search-arguments)
    (unwind-protect
        (progn
          (with-temp-file alpha (insert "needle alpha\n"))
          (with-temp-file beta (insert "needle beta\n"))
          (setq buffers (list (find-file-noselect alpha)
                              (find-file-noselect beta)))
          (let ((ende-project-root-directory root))
            (dolist (case (list (list "list_project_files" empty-arguments "files")
                                (list "search_project" search-arguments "files")
                                (list "list_project_buffers" empty-arguments "buffers")))
              (let ((records (ende-test--project-tool-json-records
                              (nth 0 case) (nth 1 case) (nth 2 case)
                              root nil)))
                (should (vectorp records))
                (should (= (length records) 2))
                (should
                 (equal (mapcar (lambda (record)
                                  (ende-protocol-json-get "path" record))
                                (append records nil))
                        '("alpha.txt" "beta.txt")))))))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (set-buffer-modified-p nil)
          (kill-buffer buffer)))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/browse-byte-limit-includes-error-metadata ()
  (dolist (ende-tools-max-browse-output-bytes '(512 64 12))
    (let ((wire (ende-tools--json-encode-tool-result
                 (list :ok nil :tool "read_file" :error (make-string 3000 ?\")))))
      (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
      (should (eq (plist-get (json-parse-string wire :object-type 'plist) :ok) :false)))))

(ert-deftest ende-test/browse-legacy-search-limit-applies-in-worker-and-at-delivery-only-for-search ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root) (ende-tools-max-browse-output-bytes 2048)
          (ende-tools--legacy-search-limit-warned nil) (warnings 0) pending delivered)
      (write-region (apply #'concat (make-list 100 "needle with text\n")) nil
                    (expand-file-name "s.txt" root) nil 'silent)
      (cl-letf (((symbol-function 'display-warning) (lambda (_ message &rest _)
                                                     (should (string-search "limits search only" message))
                                                     (cl-incf warnings))))
        (let ((ende-tools-max-search-output-bytes 512))
          (let* ((wire (ende-test--tool-response '(:id "s" :name "search_project" :arguments "{\"query\":\"needle\"}") nil))
                 (reply (json-parse-string wire :object-type 'plist)) (result (plist-get reply :result)))
            (should (eq (plist-get reply :ok) t)) (should (<= (string-bytes wire) 512))
            (should (= (length (plist-get result :files)) 1)) (should (eq (plist-get result :truncated) t)))
          (let ((wire (ende-test--tool-response '(:id "r" :name "read_file" :arguments "{\"path\":\"s.txt\"}") nil)))
            (should (eq (plist-get (json-parse-string wire :object-type 'plist) :ok) t))
            (should (< 512 (string-bytes wire) 2049)))
          (let ((ende-tools-max-browse-output-bytes 384))
            (should (= (ende-tools--browse-byte-limit "search_project") 384)))
          ;; Delay delivery until *after* the dynamic search setting expires.
          (cl-letf (((symbol-function 'ende-tool-call-async)
                     (lambda (_name _args _root _config cb) (setq pending cb))))
            (ende-tools-call-async '(:id "s" :name "search_project" :arguments "{}") nil
                                   (lambda (wire) (setq delivered wire)))))
        (funcall pending (list :ok t :tool "search_project" :result (list :extra (make-string 700 ?x))))
        (should (<= (string-bytes delivered) 512))
        (should (eq (plist-get (json-parse-string delivered :object-type 'plist) :ok) :false))
        (should (= warnings 1))))))

(ert-deftest ende-test/browse-invalid-legacy-limits-deliver-one-failure-without-dispatch ()
  (require 'wid-edit)
  (let ((legacy (widget-convert (get 'ende-tools-max-search-output-bytes 'custom-type)))
        (shared (widget-convert (get 'ende-tools-max-browse-output-bytes 'custom-type)))
        (ende-tools--legacy-search-limit-warned nil) (warnings 0))
    (should (widget-apply legacy :match nil)) (should-not (widget-apply shared :match nil))
    (dolist (widget (list legacy shared))
      (dolist (n '(12 512)) (should (widget-apply widget :match n)))
      (dolist (n '(10 11 "invalid")) (should-not (widget-apply widget :match n))))
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings)))
              ((symbol-function 'ende-tool-call-async) (lambda (&rest _) (ert-fail "Dispatched impossible response"))))
      (dolist (ende-tools-max-search-output-bytes '(10 11 "invalid"))
        (let ((calls 0) wire)
          (ende-tools-call-async '(:id "floor" :name "search_project" :arguments "{\"query\":\"x\"}") nil
                                 (lambda (value) (cl-incf calls) (setq wire value)))
          (should (= calls 1)) (should (= (string-bytes wire) 12))
          (should (eq (plist-get (json-parse-string wire :object-type 'plist) :ok) :false))
          (should (= (ende-tools--browse-byte-limit "read_file") ende-tools-max-browse-output-bytes))))
      (should (= warnings 1)))))

(ert-deftest ende-test/listings-progress-past-unrepresentable-path-metadata ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root) (ende-tools-max-browse-output-bytes 220))
      (with-temp-file (expand-file-name (make-string 200 ?a) root) (insert "tiny"))
      (let ((file (expand-file-name "large" root)))
        (with-temp-file file (insert (make-string 50000 ?x)))
        (find-file-noselect file))
      (cl-labels ((page (i)
                    (let* ((wire (ende-test--tool-response
                                  (list :id "files" :name "list_project_files"
                                        :arguments (json-encode (list :include_metadata t :start_index i))) nil))
                           (reply (json-parse-string wire :object-type 'plist)))
                      (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
                      (should (eq (plist-get reply :ok) t))
                      (plist-get reply :result))))
        (let* ((first (page 0)) (second (page (plist-get first :next_index)))
               (file (aref (plist-get second :files) 0)))
          (should (= (plist-get first :omitted_index) 0))
          (should (equal (plist-get file :path) "large"))
          (should (= (plist-get file :byte_count) 50000))
          (should (eq (plist-get file :metadata_truncated) t)))))))

(ert-deftest ende-test/browse-listings-page-the-final-annotated-json ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root)
          (ende-tools-max-browse-output-bytes 410)
          (names '("one-\"😀\".txt" "three-\"😀\".txt" "two-\"😀\".txt")))
      (dolist (name names)
        (let ((path (expand-file-name name root)))
          (with-temp-file path (insert "on disk"))
          (with-current-buffer (find-file-noselect path) (insert "unsaved"))))
      (dolist (tool '("list_project_files" "list_project_buffers"))
        (let ((index 0) paths last)
          (while (not last)
            (let* ((json-encoding-pretty-print t)
                   (wire (ende-test--tool-response
                          (list :id "page" :name tool
                                :arguments (json-encode (list :start_index index))) nil))
                   (reply (json-parse-string wire :object-type 'plist))
                   (result (plist-get reply :result)))
              (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
              (should (eq (plist-get reply :ok) t))
              (seq-doseq (record (or (plist-get result :files) (plist-get result :buffers)))
                (push (plist-get record :path) paths)
                (should (eq (or (plist-get record :buffer_modified)
                                (plist-get record :visiting_buffer_modified)) t)))
              (if-let* ((next (plist-get result :next_index)))
                  (progn (should (> next index)) (setq index next))
                (setq last t))))
          (should (> index 0))
          (should (equal (nreverse paths) names)))))))

(ert-deftest ende-test/project-tools-enforce-scope-and-report-file-info ()
  (let* ((root (make-temp-file "ende-tools-project-" t))
         (source (expand-file-name "src/main.el" root))
         (secret (expand-file-name ".env" root))
         (outside (make-temp-file "ende-tools-outside-")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory source) t)
          (with-temp-file source
            (insert "one\ntwo\nthree\n"))
          (with-temp-file secret
            (insert "TOKEN=secret\n"))
          (let ((ende-project-root-directory root))
            (let* ((info (ende-test--tool-result
                          "file_info" '(:path "src/main.el" :include_content_metadata t) root))
                   (files (ende-test--tool-result
                           "list_project_files" nil root)))
              (should (= (plist-get info :line_count) 3))
              (should (= (length (plist-get files :files)) 1))
              (should (string= (plist-get
                                (elt (plist-get files :files) 0) :path)
                               "src/main.el")))
            (let ((failure
                   (ende-tool-call
                    "read_file" '(("path" . "../outside")) root)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "outside the project"
                                      (plist-get failure :error))))))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (file-exists-p outside)
        (delete-file outside)))))

(ert-deftest ende-test/large-files-have-stat-only-listings-and-info ()
  (ende-test--with-project (root)
    (let ((ende-project-max-file-bytes 10))
      (with-temp-file (expand-file-name "large.txt" root) (insert (make-string 20000 ?x)))
      (with-temp-file (expand-file-name "small.txt" root) (insert "tiny"))
      (cl-letf (((symbol-function 'insert-file-contents)
                 (lambda (&rest _) (ert-fail "Stat-only browsing opened file contents")))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _) (ert-fail "Stat-only browsing opened file bytes")))
                ((symbol-function 'ende-worker--run)
                 (lambda (&rest _) (ert-fail "Stat-only browsing dispatched a worker"))))
        (let ((info (ende-test--tool-result 'file_info '(:path "large.txt") root)))
          (should (= (plist-get info :byte_count) 20000))
          (should (stringp (plist-get info :source_version)))
          (let ((print-length 1) (print-level 1))
            (should (equal (plist-get info :source_version)
                           (plist-get (ende-test--tool-result 'file_info '(:path "large.txt") root)
                                      :source_version))))
          (should-not (plist-member info :line_count))
          (should-not (plist-member info :digest)))
        ;; Exact stats are local.  Also exercise the broad listing body
        ;; directly under the same no-content-read guard.
        (should (= (length (plist-get (ende-test--tool-result 'list_project_files '(:glob "large.txt") root)
                                      :files)) 1))
        (dolist (args '(nil (:include_metadata t :glob "*.txt")))
          (should (equal (mapcar (lambda (file) (plist-get file :byte_count))
                                 (plist-get (ende-tools--list-project-files args root) :files)) '(20000 4)))))
      (let ((mutation (ende-test--apply-patch-call
                       "*** Begin Patch\n*** Delete File: large.txt\n*** End Patch\n" root)))
        (should-not (plist-get mutation :ok))
        (should (string-match-p "larger than the tool limit" (plist-get mutation :error)))))))

(ert-deftest ende-test/listing-traversal-is-cancellable-and-never-runs-in-the-caller ()
  (ende-test--with-project (root)
    (write-region "disk" nil (expand-file-name "visible.txt" root) nil 'silent)
    (cl-letf (((symbol-function 'ende-project--map-files) (lambda (&rest _) (ert-fail "Traversed in the caller"))))
      (dolist (glob '("*.missing" "*.txt"))
        (let* (result cancel (calls 0)
               (ende-tools--register-cancellation-function (lambda (fn) (setq cancel fn))))
          (ende-tool-call-async 'list_project_files (list :glob glob) root nil
                                (lambda (reply) (setq result reply) (cl-incf calls)))
          (should (functionp cancel)) (should-not result)
          (when (equal glob "*.missing") (funcall cancel))
          (ende-test--wait-for (lambda () result))
          (should-not cancel) (should (= calls 1))
          (if (equal glob "*.missing")
              (should (string-match-p "cancel" (plist-get result :error)))
            (should (equal (mapcar (lambda (f) (plist-get f :path))
                                   (plist-get (plist-get result :result) :files)) '("visible.txt")))))))))

(ert-deftest ende-test/file-grants-use-standard-filename-matching ()
  (ende-test--with-project (root)
    (let* ((ende-tools--access-config
            (ende-test--tool-access-config
             root '((tools read_file) (resource notes (include "[[:word:]] note.TXT"))
                    (set-tool-resources read_file :resources notes))))
           (case-fold-search t)
           (context (ende-tools--prepare-path-context 'read_file root))
           (allowed (expand-file-name "a note.txt" (upcase root)))
           (other (expand-file-name "a_note.txt" (upcase root))))
      ;; Exercise case-insensitive root containment on any host filesystem.
      (setf (plist-get (car (plist-get context :scopes)) :ignore-case) t)
      (dolist (custom '(nil t))
        (with-temp-buffer
          (when custom
            (set-case-table (make-char-table 'case-table nil))
            (set-syntax-table (copy-syntax-table (standard-syntax-table)))
            (modify-syntax-entry ?a ".")
            (setq-local search-spaces-regexp "_+"))
          (should (ende-tools--matching-path-scopes context allowed t))
          (should-not (ende-tools--matching-path-scopes context other t)))))))

(ert-deftest ende-test/file-tools-read-authorized-external-resources ()
  (let* ((root (make-temp-file "ende-tools-resource-project-" t))
         (external-root (make-temp-file "ende-tools-resource-external-" t))
         (unrelated-root (make-temp-file "ende-tools-resource-unrelated-" t))
         (project-file (expand-file-name "src/main.el" root))
         (external-file (expand-file-name "allowed/config.el" external-root))
         (excluded-file (expand-file-name "allowed/private/secret.el" external-root))
         (outside-include (expand-file-name "other/config.el" external-root))
         (unrelated-file (expand-file-name "secret.txt" unrelated-root)))
    (unwind-protect
        (progn
          (dolist (path (list project-file external-file excluded-file
                              outside-include unrelated-file))
            (make-directory (file-name-directory path) t))
          (with-temp-file project-file (insert "project contents\n"))
          (with-temp-file external-file (insert "external contents\n"))
          (with-temp-file excluded-file (insert "private contents\n"))
          (with-temp-file outside-include (insert "not included\n"))
          (with-temp-file unrelated-file (insert "unrelated\n"))
          (let* ((configuration
                  (ende-test--tool-access-config
                   root
                   `((resource project (include "**"))
                     (resource external :root ,external-root
                               (include "allowed/**")
                               (exclude "allowed/private/**"))
                     (tools read_file file_info list_project_files)
                     (set-tool-resources read_file file_info list_project_files
                                         :resources project external))))
                 (project-read
                  (ende-tool-call 'read_file '(:path "src/main.el")
                                  root configuration))
                 (external-read
                  (ende-tool-call 'read_file (list :path external-file)
                                  root configuration))
                 (excluded-read
                  (ende-tool-call 'read_file (list :path excluded-file)
                                  root configuration))
                 (outside-read
                  (ende-tool-call 'read_file (list :path outside-include)
                                  root configuration))
                 (unrelated-read
                  (ende-tool-call 'read_file (list :path unrelated-file)
                                  root configuration)))
            (should (plist-get project-read :ok))
            (should (equal (plist-get (plist-get project-read :result) :path)
                           "src/main.el"))
            (should (plist-get external-read :ok))
            (let* ((external-result (plist-get external-read :result))
                   (public-path (plist-get external-result :path))
                   (round-trip
                    (ende-test--tool-call 'file_info (list :path public-path)
                                    root configuration)))
              (should (file-name-absolute-p public-path))
              (should (equal public-path (file-truename external-file)))
              (should (equal (plist-get external-result :content)
                             "external contents\n"))
              (should (plist-get round-trip :ok))
              (should (equal (plist-get (plist-get round-trip :result) :path)
                             public-path)))
            (dolist (denied (list excluded-read outside-read unrelated-read))
              (should-not (plist-get denied :ok)))
            (let* ((listed (ende-test--tool-call 'list_project_files nil
                                                 root configuration))
                   (paths (mapcar (lambda (record) (plist-get record :path))
                                  (plist-get (plist-get listed :result) :files))))
              (should (plist-get listed :ok))
              (should (equal paths '("src/main.el")))
              (should-not (member (file-truename external-file) paths))))
          ;; Internal calls without a frozen chat policy remain project-scoped.
          (let ((unscoped
                 (ende-tool-call 'read_file (list :path external-file) root)))
            (should-not (plist-get unscoped :ok))))
      (dolist (directory (list root external-root unrelated-root))
        (when (file-directory-p directory)
          (delete-directory directory t))))))

(ert-deftest ende-test/project-tools-edit-file-enforces-resource-scope ()
  (let* ((root (make-temp-file "ende-tools-edit-scope-" t))
         (allowed (expand-file-name "public.el" root))
         (blocked (expand-file-name "private.el" root)))
    (unwind-protect
        (progn
          (with-temp-file allowed (insert "public source\n"))
          (with-temp-file blocked (insert "private source\n"))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (group writer edit_file)
                (resource public (include "public.el"))
                (tools writer)
                (set-tool-resources writer :resources public)))
             "* Conversation\n** Edit\n")
            (let* ((document (ende-chat--build-document))
                   (configuration
                    (ende-test--chat-config-at document "Edit"))
                   (allowed-call
                    (ende-tool-call
                     'edit_file
                     (list :path "public.el"
                           :edits (list (ende-test--anchor-edit
                                         "source" "replace" "edited")))
                     root configuration))
                   (blocked-call
                    (ende-tool-call
                     'edit_file
                     (list :path "private.el"
                           :edits (list (ende-test--anchor-edit
                                         "source" "replace" "edited")))
                     root configuration))
                   (outside-call
                    (ende-tool-call
                     'edit_file
                     (list :path "../outside.el"
                           :edits (list (ende-test--anchor-edit
                                         "source" "replace" "edited")))
                     root configuration)))
              (should (plist-get allowed-call :ok))
              (should (equal (plist-get (plist-get allowed-call :result)
                                        :source_kind)
                             "file"))
              (should-not (plist-get blocked-call :ok))
              (should (string-match-p "not authorized"
                                      (plist-get blocked-call :error)))
              (should-not (plist-get outside-call :ok))
              (should (string-match-p "outside the project"
                                      (plist-get outside-call :error)))
              (should (equal (with-temp-buffer
                               (insert-file-contents allowed)
                               (buffer-string))
                             "public edited\n"))
              (should (equal (with-temp-buffer
                               (insert-file-contents blocked)
                               (buffer-string))
                             "private source\n")))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/read-buffer-checks-its-own-grant-for-listed-ids ()
  (ende-test--with-project (root)
    (dolist (name '("public.txt" "private.txt"))
      (let ((path (expand-file-name name root)))
        (with-temp-file path (insert "disk contents\n"))
        (with-current-buffer (find-file-noselect path)
          (erase-buffer)
          (insert "unsaved " name "\n"))))
    (let* ((config (ende-test--tool-access-config
                    root '((resource listed (include "*.txt"))
                           (resource readable (include "public.txt"))
                           (tools list_project_buffers read_buffer)
                           (set-tool-resources list_project_buffers :resources listed)
                           (set-tool-resources read_buffer :resources readable))))
           (listing (ende-tool-call 'list_project_buffers nil root config))
           (records (plist-get (plist-get listing :result) :buffers)))
      (should (plist-get listing :ok))
      (cl-flet ((read-listed (path &optional dest)
                  (let* ((record (cl-find path records :test #'equal
                                          :key (lambda (row) (plist-get row :path))))
                         (id (plist-get record :buffer_id)))
                    (should (stringp id))
                    (ende-tool-call 'read_buffer (append (list :buffer_id id :start_line 1) dest) root config))))
        (let ((allowed (read-listed "public.txt"))
              (denied (read-listed "private.txt")))
          (should (plist-get allowed :ok))
          (should (equal (plist-get (plist-get allowed :result) :content) "unsaved public.txt\n"))
          (should-not (plist-get denied :ok))
          (should (string-match-p "not authorized for read_buffer" (plist-get denied :error)))
          (should-not (string-search "unsaved private.txt" (ende-tools--json-encode-tool-result denied))))
        (ende-test--with-capture-job (owner)
          (let* ((dest '(:destination (:type "evidence")))
                 (denied (read-listed "private.txt" dest))
                 (non-file (with-temp-buffer
                             (ende-tool-call 'read_buffer (append (list :buffer_id (ende-project-buffer-id (current-buffer))) dest)
                                             root config)))
                 (disk (ende-tool-call 'read_file (append '(:path "public.txt") dest) root)))
            (dolist (call (list denied non-file disk)) (should-not (plist-get call :ok)))
            (should (string-match-p "not authorized for read_buffer" (plist-get denied :error)))
            (should (string-match-p "not allowed" (plist-get non-file :error)))
            (should (string-match-p "destination" (plist-get disk :error)))
            (should-not (plist-get (ende-job-instruction owner) :evidence-index))))))))

(ert-deftest ende-test/buffer-capture-freezes-the-unsaved-window-not-the-page ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let* ((path (expand-file-name "region.txt" root))
             (config (ende-test--tool-access-config root '((resource doc (include "region.txt")) (tools read_buffer)
                                                           (set-tool-resources read_buffer :resources doc))))
             (prefix 70001) (marker "🪶buffer-tail") (tail (concat marker "�\n")) (size (+ prefix (length tail))))
        (with-temp-file path (insert "on disk\n"))
        (with-current-buffer (find-file-noselect path)
          (erase-buffer) (insert "outside\n\t雪" (make-string prefix ?x) marker (string #xd800) "\nnot selected\n")
          (narrow-to-region 2 6) (goto-char 4)
          (let* ((buffer-id (ende-project-buffer-id (current-buffer)))
                 (version (number-to-string (buffer-chars-modified-tick)))
                 (args (list :buffer_id buffer-id :start_line 2 :char_offset 2 :line_count 1 :expected_version version
                             :destination (list :type "evidence" :label "Draft" :max_chars size)))
                 (call (ende-test--observation-call owner "read_buffer" args))
                 (wire (ende-test--tool-response call config owner))
                 (result (plist-get (json-parse-string wire :object-type 'plist :array-type 'list) :result))
                 (evidence (plist-get result :evidence)) (id (plist-get evidence :id))
                 (model (ende-agent--tool-result-message owner call wire)))
            (let ((rows (plist-get (ende-evidence--list-tool nil nil) :items)))
              (should (= (length rows) 1))
              (should (equal (plist-get (aref rows 0) :description) "region.txt:2[2:]; continues; Draft")))
            (should (equal (plist-get result :buffer_id) buffer-id))
            (should (equal (plist-get result :source_version) version))
            (should (= (plist-get result :start_line) 2)) (should (= (plist-get result :char_offset) 2))
            (should (equal (plist-get evidence :label) "Draft"))
            (should (equal (plist-get evidence :streams) (list (list :name "content" :length size :clipped :false))))
            (should-not (plist-member result :content))
            (dolist (text (list wire (plist-get model :content)
                                (ende-transcript-entry-text (car (last (ende-transcript-entries (ende-job-transcript owner)))))))
              (should (< (string-bytes text) 512)) (should-not (string-search marker text)))
            (should (= (point-min) 2)) (should (= (point-max) 6)) (should (= (point) 4))
            (should (equal (number-to-string (buffer-chars-modified-tick)) version))
            (widen) (erase-buffer) (insert "changed after capture")
            (let ((stale (ende-tool-call 'read_buffer args root config)))
              (should-not (plist-get stale :ok)) (should (string-match-p "Source changed" (plist-get stale :error))))
            (set-buffer-modified-p nil) (kill-buffer (current-buffer))
            (should-not (plist-get (ende-tool-call 'read_buffer args root config) :ok))
            (let* ((item (car (ende-evidence-resolve owner (list id))))
                   (row (ende-evidence--header item 0)))
              (should (equal (plist-get row :buffer_id) buffer-id))
              (should (equal (plist-get row :source_version) version))
              (should (string-search (format "buffer_id=\"%s\"" buffer-id) (ende-evidence-catalog (list item)))))
            (should (equal (plist-get (ende-test--read-capture owner id :start prefix) :content) tail))))))))

(ert-deftest ende-test/evidence-keeps-the-public-path-of-a-closed-buffer ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let* ((name (concat (make-string 125 ?a) " draft 雪.txt"))
             (path (expand-file-name name root)))
        (with-temp-file path (insert "snapshot"))
        (let* ((buffer (find-file-noselect path))
               (args (list :buffer_id (ende-project-buffer-id buffer) :destination '(:type "evidence")))
               (receipt (ende-test--tool-result 'read_buffer args root))
               (id (plist-get (plist-get receipt :evidence) :id)))
          (kill-buffer buffer)
          (delete-file path)
          (let ((row (aref (plist-get (ende-evidence--list-tool nil nil) :items) 0))
                (catalog (ende-evidence-catalog (ende-evidence-resolve owner (list id)))))
            (should-not (string-search name (plist-get row :description)))
            (should (equal (plist-get row :path) name))
            (should (equal (plist-get row :source_version) (plist-get receipt :source_version)))
            (should (string-search (concat " path=" (json-encode name)) catalog))
            (should-not (string-search root catalog))
            (should (equal (plist-get (ende-test--read-capture owner id) :content) "snapshot"))))))))

(ert-deftest ende-test/buffer-capture-bounds-the-selected-text-and-the-receipt-separately ()
  (ende-test--with-project (root)
    (ende-test--with-capture-job (owner)
      (let* ((path (make-temp-file (expand-file-name "window" root) nil ".txt" "abcdef"))
             (id (ende-project-buffer-id (find-file-noselect path)))
             (args (list :buffer_id id :char_offset 1 :destination '(:type "evidence" :max_chars 2))))
        (let ((ende-tools-max-browse-output-bytes 128))
          (should-not (plist-get (ende-tool-call 'read_buffer args root) :ok)))
        (should (equal (plist-get (ende-test--tool-result 'list_evidence nil nil) :items) []))
        (dolist (count '(2 3))
          (let* ((result (ende-test--tool-result 'read_buffer (append args (list :char_count count)) root))
                 (evidence (plist-get result :evidence)) (stream (aref (plist-get evidence :streams) 0)))
            (should (eq (plist-get stream :clipped) (> count 2)))
            (let ((row (aref (plist-get (ende-evidence--list-tool nil nil) :items) 0)))
              (should (string-search ":1[1:3]; continues" (plist-get row :description)))
              (should (equal (plist-get row :source_version) (plist-get result :source_version)))
              (should (string-search (format "source_kind=buffer source_version=\"%s\"" (plist-get result :source_version))
                                     (ende-evidence-catalog (ende-evidence-resolve owner (list (plist-get evidence :id))))))
              (should (eq (plist-get (aref (plist-get row :streams) 0) :clipped) (> count 2))))
            (should (equal (plist-get (ende-test--read-capture owner (plist-get evidence :id)) :content) "bc"))))))))

(ert-deftest ende-test/project-tools-separate-disk-and-buffer-sources ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "main.el" root))
           (buffer nil))
        (progn
          (with-temp-file path
            (insert "DISK_TOKEN from disk\nsecond disk\n"))
          (setq buffer (find-file-noselect path))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "BUFFER_TOKEN unsaved\nsecond buffer\nthird buffer\n")
            (set-buffer-modified-p t))
          (let* ((ende-project-root-directory root)
                 (listed (ende-test--tool-result
                          "list_project_buffers" nil root))
                 (record (elt (plist-get listed :buffers) 0))
                 (buffer-id (plist-get record :buffer_id))
                 (buffer-read
                  (ende-test--tool-result
                   "read_buffer"
                   (list (cons "buffer_id" buffer-id)
                         (cons "start_line" 1)
                         (cons "line_count" 1))
                   root))

                 (file-read
                  (ende-test--tool-result
                   "read_file"
                   '(("path" . "main.el")
                     ("start_line" . 1)
                     ("line_count" . 1))
                   root))
                 (info (ende-test--tool-result
                        "file_info" '(:path "main.el" :include_content_metadata t) root))
                 (files (ende-test--tool-result
                         "list_project_files"
                         '(("include_metadata" . t)) root))
                 (disk-search
                  (ende-test--tool-result
                   "search_project"
                   '(("query" . "DISK_TOKEN")) root))
                 (buffer-search
                  (ende-test--tool-result
                   "search_project"
                   '(("query" . "BUFFER_TOKEN")) root)))
            (should (string= (plist-get buffer-read :source_kind) "buffer"))
            (should (string= (plist-get buffer-read :content)
                             "BUFFER_TOKEN unsaved\n"))
            (should (string= (plist-get buffer-read :path) "main.el"))
            (should (string= (plist-get file-read :source_kind) "file"))
            (should (string= (plist-get file-read :content)
                             "DISK_TOKEN from disk\n"))
            (should (string= (plist-get file-read :source_version)
                             (plist-get info :source_version)))
            (should (= (plist-get info :line_count) 2))
            (should-not (equal
                         (plist-get info :digest)
                         (with-current-buffer buffer
                           (secure-hash 'sha256 (current-buffer)
                                        (point-min) (point-max)))))
            (should (= (plist-get info :byte_count)
                       (string-bytes "DISK_TOKEN from disk\nsecond disk\n")))
            (should (plist-get info :visiting_buffer))
            (should (eq (plist-get info :visiting_buffer_modified) t))
            (should (string= (plist-get
                              (elt (plist-get files :files) 0) :source_kind)
                             "file"))
            (should (string= (plist-get
                              (elt (plist-get files :files) 0) :source_version)
                             (plist-get info :source_version)))
            (should (= (length (plist-get disk-search :files)) 1))
            (should (string= (plist-get
                              (elt (plist-get disk-search :files) 0)
                              :source_kind)
                             "file"))
            (should (= (length (plist-get
                                (elt (plist-get disk-search :files) 0)
                                :matches))
                       1))
            (should (= (length (plist-get buffer-search :files)) 0)))))))

(ert-deftest ende-test/browse-empty-version-reads-current-source ()
  (ende-test--with-project (root)
    (dolist (tool '(read_file read_buffer))
      (let* ((path (make-temp-file (expand-file-name "version-" root)))
             (buffer (when (eq tool 'read_buffer) (find-file-noselect path)))
             (id (if buffer (list :buffer_id (ende-project-buffer-id buffer))
                   (list :path (file-name-nondirectory path))))
             (stale-version " "))
        (dolist (text '("before" "" "after"))
          (if buffer
              (with-current-buffer buffer (erase-buffer) (insert text))
            (write-region text nil path nil 'silent))
          (let* ((fresh (ende-test--tool-result tool id root))
                 (version (plist-get fresh :source_version))
                 (stale (ende-test--tool-call tool (append id (list :expected_version stale-version)) root)))
            (should-not (plist-get stale :ok))
            (should (string-match-p "Source changed" (plist-get stale :error)))
            (should (equal (plist-get fresh :content) text))
            (dolist (guard (list "" version))
              (let ((result (ende-test--tool-result tool (append id (list :expected_version guard)) root)))
                (should (equal (plist-get result :content) text))))
            (setq stale-version version)))))))

(ert-deftest ende-test/browse-excerpts-round-trip-character-positions-and-wire-bytes ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "giant.txt" root))
           (long (concat (apply #'concat (make-list 22500 "\t😀\"\\")) "found!" (make-string 1200 ?x)))
           (text (concat (make-string 79 ?\n) long "\nlast"))
           (ende-project-root-directory root)
           (json-encoding-pretty-print t))
      (with-temp-file path (insert text))
      (let ((buffer (find-file-noselect path)))
        (with-current-buffer buffer (goto-char (point-max)) (insert " unsaved"))
        (dolist (tool '("read_file" "read_buffer"))
          (let* ((disk (equal tool "read_file"))
                 (id (if disk '(:path "giant.txt") (list :buffer_id (ende-project-buffer-id buffer))))
                 (original (if disk text (concat text " unsaved")))
                 position first parts)
            (cl-labels ((read-page (args)
                          (let* ((wire (ende-test--tool-response
                                        (list :id "page" :name tool :arguments (json-encode (append id args))) nil))
                                 (reply (json-parse-string wire :object-type 'plist)))
                            (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
                            (should (eq (plist-get reply :ok) t))
                            (plist-get reply :result))))
              (let ((seek (read-page '(:start_line 80 :char_offset 90000 :char_count 120))))
                (should (equal (plist-get seek :content) (concat "found!" (make-string 114 ?x))))
                (should (plist-get seek :partial_start))
                (should (plist-get seek :partial_end))
                (should (= (plist-get (plist-get seek :next_position) :char_offset) 90120)))
              (should (equal (plist-get (read-page '(:start_line 81)) :content)
                             (if disk "last" "last unsaved")))
              (while (progn
                       (let* ((page (read-page position)) (content (plist-get page :content)))
                         (push content parts)
                         (setq position (plist-get page :next_position))
                         (when position
                           (should (> (length content) 0))
                           (unless first (setq first position))))
                       position))
              (should first)
              (should (equal (apply #'concat (nreverse parts)) original))
              (if disk (with-temp-file path (insert "replaced"))
                (with-current-buffer buffer (insert " changed")))
              (let ((stale (ende-tool-call tool (append id first) root)))
                (should-not (plist-get stale :ok))
                (should (string-match-p "changed" (plist-get stale :error)))))))))))

(ert-deftest ende-test/browse-continuations-ignore-fields-and-preserve-the-live-source ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "field.txt" root)) (text "abcde\t😀\nend"))
      (write-region "disk" nil path nil 'silent)
      (with-current-buffer (find-file-noselect path)
        (erase-buffer) (insert text)
        (put-text-property 3 6 'field 'prompt)
        (narrow-to-region 4 7) (goto-char 5)
        (let ((id (list :buffer_id (ende-project-buffer-id (current-buffer))))
              (tick (buffer-chars-modified-tick)) (page '(:char_count 5)) parts)
          (while page
            (let* ((result (ende-test--tool-result 'read_buffer (append id page) root)))
              (setq page (plist-get result :next_position))
              (unless parts (should (= (plist-get page :char_offset) 5)))
              (push (plist-get result :content) parts)
              (when page (setq page (append page '(:char_count 2))))))
          (should (equal (apply #'concat (nreverse parts)) text))
          (should (= (point-min) 4)) (should (= (point-max) 7)) (should (= (point) 5))
          (should (= tick (buffer-chars-modified-tick))) (should (buffer-modified-p)))))))

(ert-deftest ende-test/browse-malformed-text-is-one-json-scalar-per-source-character ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root) (ende-tools-max-browse-output-bytes 800))
      (cl-labels ((result (name args)
                    (let* ((wire (ende-test--tool-response
                                  (list :id "unicode" :name name :arguments (json-encode args)) nil))
                           (reply (json-parse-string wire :object-type 'plist)))
                      (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
                      (should (eq (plist-get reply :ok) t))
                      (plist-get reply :result)))
                  (read-one (tool id offset)
                    (let* ((page (result tool (append id (list :char_offset offset :char_count 1))))
                           (next (plist-get page :next_position)))
                      (should (equal (plist-get page :content) "�"))
                      (should (= (plist-get next :char_offset) (1+ offset)))
                      next)))
        (dolist (case (list (list "raw.txt" 32768 (concat (make-string 32768 ?a) (unibyte-string #xff ?X ?\n)))
                            (list "surrogate.txt" 0 (unibyte-string #xff #xfe 0 #xdc ?X 0 ?\n 0))))
          (pcase-let ((`(,name ,offset ,bytes) case))
            (let ((coding-system-for-write 'binary))
              (write-region bytes nil (expand-file-name name root) nil 'silent))
            (let* ((id (list :path name)) (next (read-one "read_file" id offset))
                   (group (aref (plist-get (result "search_project" (list :glob name :query "�")) :files) 0))
                   (hit (aref (plist-get group :matches) 0)))
              (should (equal (plist-get (result "read_file" (append id next)) :content) "X\n"))
              (should (= (plist-get hit :char_offset) offset))
              (should (string-search "�" (plist-get hit :match))))))
        (let ((path (expand-file-name "live.txt" root)))
          (write-region "disk" nil path nil 'silent)
          (with-current-buffer (find-file-noselect path)
            (erase-buffer) (insert (string #xdfff (unibyte-char-to-multibyte 255)) "X")
            (let ((id (list :buffer_id (ende-project-buffer-id (current-buffer))))
                  (tick (buffer-chars-modified-tick)))
              (read-one "read_buffer" id 0)
              (should (equal (plist-get (result "read_buffer" (append id (read-one "read_buffer" id 1)))
                                        :content) "X"))
              (should (= tick (buffer-chars-modified-tick))))))))))

(ert-deftest ende-test/browse-terminal-position-is-valid-but-not-beyond-it ()
  (ende-test--with-project (root)
    (dolist (case '(("" 1 0) ("x" 1 1) ("x\n" 2 0)))
      (pcase-let* ((`(,text ,line ,offset) case)
                   (name (format "term%d.txt" (length text))) (path (expand-file-name name root)))
        (write-region text nil path nil 'silent)
        (let ((buffer (find-file-noselect path)))
          (dolist (tool '(read_file read_buffer))
            (let* ((id (if (eq tool 'read_file) (list :path name)
                         (list :buffer_id (ende-project-buffer-id buffer))))
                   (result (ende-test--tool-result tool (append id (list :start_line line
                                                                        :char_offset offset)) root)))
              (should (equal (plist-get result :content) ""))
              (should-not (plist-get result :truncated))
              (should-not (plist-member result :next_position))
              (dolist (beyond (list (list :start_line line :char_offset (1+ offset))
                                    (list :start_line (1+ line))))
                (should-not (plist-get (ende-tool-call tool (append id beyond) root) :ok))))))))))

(ert-deftest ende-test/browse-fits-a-complete-line-when-no-partial-line-fits ()
  (ende-test--with-project (root)
    (let ((ende-tools-max-browse-output-bytes 384) (ende-project-root-directory root))
      (write-region (concat "x\n" (make-string 500 ?y)) nil (expand-file-name "a" root) nil 'silent)
      (let* ((wire (ende-test--tool-response '(:id "p" :name "read_file" :arguments "{\"path\":\"a\"}") nil))
             (reply (json-parse-string wire :object-type 'plist)) (result (plist-get reply :result)))
        (should (eq (plist-get reply :ok) t)) (should (= (string-bytes wire) 377))
        (should (equal (plist-get result :content) "x\n"))
        (should (= (plist-get (plist-get result :next_position) :start_line) 2))))))

(ert-deftest ende-test/browse-fitter-agrees-with-exhaustive-legal-prefix-oracle ()
  (let ((metadata '(:path "a" :source_kind "file" :source_version "v")) (seed 17)
        (fixtures '("" "\n" "ab\nxxx" "\"\\😀\n\n\t")) (alphabet "x\"\\😀\n\n\t\1"))
    (dotimes (i 12)
      (let ((s ""))
        (dotimes (_ (+ 2 i))
          (setq seed (% (+ (* seed 1103515245) 12345) 2147483648)
                s (concat s (string (aref alphabet (% (/ seed 257) (length alphabet)))))))
        (push s fixtures)))
    (dolist (text fixtures)
      (dolist (at-eof (if (string-empty-p text) '(t) '(nil t)))
        (let ((line 9) (offset 8) oracle caps)
          ;; Enumerate the legal public responses without using the fitter,
          ;; its page builder, escaped-width calculations, or a size formula.
          (cl-loop for n from (if (zerop (length text)) 0 1) to (length text) do
                   (let* ((content (substring text 0 n)) (parts (split-string content "\n" nil))
                          (next-line (+ line (cl-count ?\n content)))
                          (next-offset (+ (if (= line next-line) offset 0) (length (car (last parts)))))
                          (more (not (and at-eof (= n (length text)))))
                          (result (append metadata
                                          (list :start_line line :char_offset offset
                                                :end_line (if (or (zerop n) (zerop next-offset))
                                                              (1- next-line) next-line)
                                                :content content :truncated more :partial_start t)
                                          (and more (> next-offset 0) '(:partial_end t))
                                          (and more (list :next_position
                                                          (list :start_line next-line :char_offset next-offset
                                                                :expected_version "v")))))
                          (bytes (ende-tools--browse-response-bytes 'read_file result)))
                     (push (cons bytes result) oracle) (push bytes caps) (push (1- bytes) caps)))
          ;; These boundaries cover every distinct set of fitting prefixes.
          (dolist (ende-tools-max-browse-output-bytes (delete-dups caps))
            (let ((want (cdr (cl-find-if (lambda (item) (<= (car item) ende-tools-max-browse-output-bytes))
                                         oracle))))
              (should (equal (ende-tools--fit-excerpt 'read_file metadata line offset text at-eof)
                             want)))))))))

(ert-deftest ende-test/early-excerpt-of-a-gigabyte-file-reads-only-a-bounded-prefix ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "sparse.txt" root))
           (read (symbol-function 'insert-file-contents))
           (coding-system-for-write 'binary) (end-read 0))
      (write-region "first\n" nil path nil 'silent)
      (write-region "last\n" nil path 1000000000 'silent)
      (cl-letf (((symbol-function 'insert-file-contents)
                 (lambda (file &optional visit beg end replace)
                   (when (equal file path)
                     (should (and beg end (< end 1000000)))
                     (setq end-read (max end end-read)))
                   (funcall read file visit beg end replace))))
        (let ((page (ende-test--tool-result 'read_file '(:path "sparse.txt" :line_count 1) root)))
          (should (equal (plist-get page :content) "first\n"))
          (should (= (plist-get (plist-get page :next_position) :start_line) 2))
          (should (> end-read 0)))))))

(ert-deftest ende-test/disk-windows-preserve-coding-and-newline-boundaries ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "encoded.txt" root)))
      (dolist (coding '(utf-8-dos utf-8-with-signature-mac utf-16le-with-signature-dos
                        utf-16be-with-signature-unix iso-latin-1-dos iso-2022-jp-unix))
        (let* ((unit (pcase coding ('iso-latin-1-dos "é") ('iso-2022-jp-unix "あ") (_ "😀")))
               (line (concat (make-string 32765 ?a) unit "\n"))
               (text (concat line line (make-string 16382 ?x) unit "\n終")))
          (when (eq coding 'iso-latin-1-dos) (setq text (substring text 0 -1)))
          (let ((coding-system-for-write coding)) (write-region text nil path nil 'silent))
          (let ((actual (ende-test--tool-result 'read_file
                                                '(:path "encoded.txt" :start_line 2 :char_offset 32764
                                                  :char_count 8) root)))
            (should (equal (plist-get actual :content) (concat "a" unit "\nxxxxx")))))))))

(ert-deftest ende-test/disk-windows-scan-plain-and-ansi-logs-forward-once ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "scan.log" root))
          (read (symbol-function 'insert-file-contents)) (size 2097166))
      (dolist (deep '(nil t))
        (dolist (leader '("plain" "\e[31m"))
          (let ((total 0) (largest 0))
            (with-temp-file path
              (insert leader)
              (when deep (insert-char ?a (- size 14 (length leader))))
              (insert "\ntarget\nending")
              (insert-char ?b (- size (buffer-size))))
            (cl-letf (((symbol-function 'insert-file-contents)
                       (lambda (file &optional visit beg end replace)
                         (when (equal file path)
                           (should (= beg total))
                           (should (<= (- end beg) 32768))
                           (setq total end largest (max largest (- end beg))))
                         (funcall read file visit beg end replace))))
              (should (equal (plist-get (ende-test--tool-result
                                         'read_file '(:path "scan.log" :start_line 2 :char_count 6) root)
                                        :content) "target"))
              (should (= largest 32768))
              (should (= total (if deep size 32768))))))))))

(ert-deftest ende-test/disk-windows-use-a-continuous-stateful-decoder ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "shifted.txt" root))
          (coding-system-for-write 'iso-2022-jp-unix)
          (run (make-string 50000 ?あ)))
      (write-region (concat run "日本\nend") nil path nil 'silent)
      (dolist (exec-path (list exec-path nil))
        (unless exec-path (should-not (executable-find "cat")))
        (dolist (offset '(0 50000))
          (let ((read (symbol-function 'insert-file-contents)) (end-read 0))
            (cl-letf (((symbol-function 'insert-file-contents)
                       (lambda (file &optional visit beg end replace)
                         (when (equal file path)
                           (should (= beg end-read)) (should (<= (- end beg) 32768)) (setq end-read end))
                         (funcall read file visit beg end replace))))
              (should (equal (plist-get (ende-test--tool-result
                                         'read_file (list :path "shifted.txt" :char_offset offset :char_count 3) root)
                                        :content) (if (= offset 0) "あああ" "日本\n")))
              (should (= end-read (if (= offset 0) 32768 (file-attribute-size (file-attributes path))))))))))))

(ert-deftest ende-test/browse-common-codings-do-not-spawn-a-decoder ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "plain.txt" root)))
      (dolist (coding-system-for-write '(utf-8-unix utf-16le-with-signature-unix))
        (write-region (concat "\e[31mé\e(B\e[m\n" (make-string 40000 ?x)) nil path nil 'silent)
        (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (ert-fail "Spawned a browse decoder"))))
          (should (equal (plist-get (ende-test--tool-result 'read_file '(:path "plain.txt" :line_count 1) root)
                                    :content) "\e[31mé\e(B\e[m\n")))))))

(ert-deftest ende-test/browse-preserves-ansi-ascii-resets-and-search-offsets ()
  (ende-test--with-project (root)
    (let ((first "\e[31mcolored\e(B\e[mX\n"))
      ;; In the long fixture ESC ( ends the 32768-byte coding sample; B
      ;; starts the second block.  Neither reset designates non-ASCII text.
      (dolist (tail (list "" (concat (make-string (- 32766 (length first)) ?.) "\e(Bend")))
        (write-region (concat first tail) nil (expand-file-name "color.log" root) nil 'silent)
        (should (equal (plist-get (ende-test--tool-result 'read_file '(:path "color.log" :line_count 1) root)
                                  :content) first))
        (ende-test--check-versioned-hit root "color.log" "X" 1 18)))))

(ert-deftest ende-test/disk-content-rejects-handlers-before-reading-or-inflating ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "scan.txt.gz" root))
           (extra (expand-file-name "other.host-only" root))
           (read (symbol-function 'insert-file-contents)))
      ;; Not compressed: accidentally opening either fixture as plain text
      ;; would also show up as a spurious search hit.
      (let ((file-name-handler-alist nil))
        (dolist (name (list path extra (expand-file-name "plain.txt" root)))
          (write-region "needle" nil name nil 'silent)))
      (should (eq (find-file-name-handler path 'insert-file-contents) 'jka-compr-handler))
      (with-temp-buffer
        (setq-local file-name-handler-alist (cons '("\\.host-only\\'" . jka-compr-handler) file-name-handler-alist))
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (file &rest args)
                     (should-not (member file (list path extra)))
                     (apply read file args))))
          (dolist (name '("scan.txt.gz" "other.host-only"))
            (dolist (tool '(read_file file_info))
              (cl-letf (((symbol-function 'ende-worker-run) (lambda (&rest _) (ert-fail "Dispatched unsupported read"))))
                (let* ((args (if (eq tool 'file_info) '(:include_content_metadata t) '(:char_count 3)))
                       (reply (ende-test--tool-call tool (cons :path (cons name args)) root)))
                  (should-not (plist-get reply :ok))
                  (should (string-match-p "Unsupported file content handler" (plist-get reply :error)))))))
          (should (= (plist-get (ende-test--tool-result 'file_info '(:path "scan.txt.gz") root) :byte_count) 6))
          (should (= (length (plist-get (ende-test--tool-result 'list_project_files nil root) :files)) 3))
          (dolist (result (list (ende-tools--search-project '(:query "needle") root)
                                (ende-test--tool-result 'search_project '(:query "needle") root)))
            (should (= (plist-get result :files_inspected) 1))
            (should (equal (mapcar (lambda (f) (plist-get f :path)) (plist-get result :files)) '("plain.txt")))))))))

(ert-deftest ende-test/disk-windows-keep-locally-disabled-handlers-disabled ()
  (ende-test--with-project (root)
    (write-region "éX" nil (expand-file-name "plain.txt" root) nil 'silent)
    (let* ((rule '("plain\\.txt\\'" . ende-test--content-handler))
           (file-name-handler-alist (cons rule file-name-handler-alist)))
      (cl-letf (((get 'ende-test--content-handler 'operations) '(insert-file-contents))
                ((symbol-function 'ende-test--content-handler)
                 (lambda (&rest _) (ert-fail "Invoked disabled content handler"))))
        (with-temp-buffer
          (should (eq (find-file-name-handler "plain.txt" 'insert-file-contents) 'ende-test--content-handler))
          (setq-local file-name-handler-alist (remq rule file-name-handler-alist))
          (ende-test--check-versioned-hit root "plain.txt" "X" 1 1)
          (let* ((info (ende-test--tool-result 'file_info '(:path "plain.txt" :include_content_metadata t) root))
                 (digest (plist-get info :digest)))
            (should (= (length digest) 64))
            (should (equal (plist-get (ende-test--tool-result 'delete_file (list :path "plain.txt" :expected_digest digest) root)
                                      :status) "applied"))
            (should-not (file-exists-p (expand-file-name "plain.txt" root)))))))))

(ert-deftest ende-test/mutation-snapshot-rejects-changing-bytes-with-stable-metadata ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "source.bin" root))
          (bytes (unibyte-string 0 128))
          (decode (symbol-function 'ende-tools--decode-file-bytes)))
      (let ((coding-system-for-write 'no-conversion))
        (write-region bytes nil path nil 'silent))
      (cl-letf (((symbol-function 'ende-tools--literal-file-bytes)
                 (lambda (_path) bytes))
                ((symbol-function 'ende-tools--decode-file-bytes)
                 (lambda (original)
                   (prog1 (funcall decode original)
                     (setq bytes (unibyte-string 0 255))))))
        (let ((failure (should-error (ende-tools--capture-file path))))
          (should (string-match-p "source changed" (error-message-string failure))))))))

(ert-deftest ende-test/mutation-snapshots-honor-active-local-content-handlers ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "protected@.txt" root)))
      (write-region "unchanged" nil path nil 'silent)
      (with-temp-buffer
        (set-syntax-table (copy-syntax-table))
        (modify-syntax-entry ?@ "w")
        (setq-local file-name-handler-alist (cons '("/protected\\sw\\.txt\\'" . ende-test--content-handler)
                                                  file-name-handler-alist))
        (cl-letf (((get 'ende-test--content-handler 'operations) '(insert-file-contents))
                  ((symbol-function 'ende-test--content-handler) (lambda (&rest _) (error "Guarded read"))))
          (should (eq (find-file-name-handler path 'insert-file-contents) 'ende-test--content-handler))
          (let ((call (ende-tool-call 'delete_file
                                      (list :path "protected@.txt" :expected_digest (make-string 64 ?0))
                                      root)))
            (should-not (plist-get call :ok))
            (should (string-match-p "Guarded read" (plist-get call :error))))
          (should (file-exists-p path))
          (setq-local inhibit-file-name-operation 'insert-file-contents
                      inhibit-file-name-handlers '(ende-test--content-handler))
          (should (equal (ende-tools--literal-file-bytes path) "unchanged")))))))

(ert-deftest ende-test/disk-text-uses-caller-local-coding-rules ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string #xc3 #xa9 ?X ?\n) nil (expand-file-name "ambiguous.txt" root) nil 'silent))
    (dolist (explicit '(nil t))
      (with-temp-buffer
        (setq-local file-coding-system-alist (list (cons "ambiguous\\.txt\\'" (if explicit 'utf-8 'iso-latin-1))))
        (setq-local coding-system-for-read (and explicit 'iso-latin-1))
        (let* ((search (ende-tools--search-project '(:query "X") root))
               (hit (aref (plist-get (aref (plist-get search :files) 0) :matches) 0)))
          (should (= (plist-get hit :char_offset) 2)))
        (ende-test--check-versioned-hit root "ambiguous.txt" "X" 1 2)))))

(ert-deftest ende-test/browse-workers-match-filenames-with-caller-syntax ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (dolist (name '("plain@.txt" "handled@.txt"))
        (write-region (unibyte-string #xc3 #xa9 ?X) nil (expand-file-name name root) nil 'silent)))
    (dolist (table (list (copy-syntax-table) (standard-syntax-table)))
      (let ((saved (aref table ?@)))
        (unwind-protect
            (with-temp-buffer
              (set-syntax-table table)
              (modify-syntax-entry ?@ "w")
              (setq-local file-coding-system-alist '(("/plain\\sw\\.txt\\'" . iso-latin-1))
                          file-name-handler-alist (cons '("/handled\\sw\\.txt\\'" . jka-compr-handler)
                                                        file-name-handler-alist))
              (ende-test--check-versioned-hit root "plain@.txt" "X" 1 2)
              (should (string-match-p "Unsupported file content handler"
                                      (plist-get (ende-test--tool-call 'read_file '(:path "handled@.txt") root) :error)))
              (let ((result (ende-test--tool-result 'search_project '(:query "X") root)))
                (should (= (plist-get result :files_inspected) 1))
                (should (equal (mapcar (lambda (f) (plist-get f :path)) (plist-get result :files)) '("plain@.txt")))))
          (aset table ?@ saved))))))

(ert-deftest ende-test/browse-workers-ask-in-caller-word-boundary-context ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (dolist (name '("plain漢あ" "handled漢あ"))
        (write-region (unibyte-string #xc3 #xa9 ?X ?\r ?Y ?\n ?Z) nil (expand-file-name name root) nil 'silent)))
    (with-temp-buffer
      (setq-local word-combining-categories nil)
      (let ((codings '(("/plain漢\\bあ\\'" . iso-latin-1-mac)))
            (handlers (cons '("/handled漢\\bあ\\'" . ende-test--content-handler) file-name-handler-alist))
            reply)
        (cl-letf (((get 'ende-test--content-handler 'operations) '(insert-file-contents))
                  ((symbol-function 'ende-test--content-handler) (lambda (&rest _) (ert-fail "Invoked content handler"))))
          ;; The filter runs after the rules unwind and the dispatch buffer is killed.
          (with-temp-buffer
            (setq-local word-combining-categories nil)
            (let ((file-coding-system-alist codings) (file-name-handler-alist handlers))
              (ende-tool-call-async 'search_project '(:query "X") root nil (lambda (value) (setq reply value)))))
          (with-temp-buffer (ende-test--wait-for (lambda () reply)))
          (should (plist-get reply :ok))
          (let* ((file-coding-system-alist codings) (file-name-handler-alist handlers)
                 (result (plist-get reply :result)) (file (aref (plist-get result :files) 0))
                 (hit (aref (plist-get file :matches) 0)) (version (plist-get file :source_version)))
            (should (= (plist-get result :files_inspected) 1)) (should (= (length (plist-get result :files)) 1))
            (should (equal (plist-get file :path) "plain漢あ")) (should (stringp version))
            (should (= (plist-get hit :line) 1)) (should (= (plist-get hit :char_offset) 2))
            (should (equal (plist-get (ende-test--tool-result
                                       'read_file (list :path "plain漢あ" :expected_version version
                                                        :start_line 1 :char_offset (plist-get hit :char_offset)
                                                        :char_count 1) root) :content) "X"))
            (should (= (plist-get (ende-test--tool-result
                                   'file_info '(:path "plain漢あ" :include_content_metadata t) root) :line_count) 3))
            (should (string-match-p "Unsupported file content handler"
                                    (plist-get (ende-test--tool-call
                                                'file_info '(:path "handled漢あ" :include_content_metadata t) root)
                                               :error)))))))))

(ert-deftest ende-test/browse-workers-require-pre-reload-hosts-to-send-decisions-only-for-content ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "plain" root)) (args '(:query "X"))
          ;; Even an ordinary literal regexp depends on the caller's case table.
          (rules '(("/PLAIN\\'" . iso-latin-1))) (priorities (coding-system-priority-list)))
      (write-region "X" nil path nil 'silent)
      (cl-labels ((run (function arguments bindings)
                    (let (reply)
                      (ende-worker-run 'ende-tools function arguments bindings
                                       (lambda (value error) (setq reply (list value error))))
                      (ende-test--wait-for (lambda () reply)) reply))
                  (request (tool arguments)
                    (let ((ende-tools--access-tool tool))
                      (list :context (ende-tools--prepare-project-context arguments root) :arguments arguments :room 0))))
        (dolist (bindings (list ;; 536703b host: no table snapshot or decision channel.
                           (list (cons 'file-coding-system-alist rules) '(ende-browse--host-handlers)
                                 (cons 'ende-browse--worker-priorities priorities) '(coding-system-for-read))
                           ;; Older snapshot protocol: matching was still done in the worker.
                           (list (cons 'ende-browse--worker-rules (list :codings rules :priorities priorities :fold t)))))
          (dolist (reply (list (run #'ende-tools--project-worker
                                    (list #'ende-tools--search-project (request 'search_project args)) bindings)
                               (run #'ende-tools--file-content-metadata
                                    (list path (ende-tools--file-identity (file-attributes path))) bindings)))
            (should-not (car reply)) (should (string-match-p "Reload Ende" (cadr reply)))))
        (pcase-let ((`(,value ,failure) (run #'ende-tools--project-worker
                                             (list #'ende-tools--list-project-files (request 'list_project_files nil)) nil)))
          (should-not failure)
          (should (equal (plist-get (aref (plist-get (plist-get value :result) :files) 0) :path) "plain")))))))

(ert-deftest ende-test/disk-search-and-window-freeze-the-same-coding-and-newlines ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "mixed.log" root)) (coding-system-for-write 'binary))
      (dolist (tail '("" "\e[31mred\e[0m"))
        (dolist (mixed '(nil t))
          (write-region (concat (if mixed "a\rb\nc" "a\rb\rc") (make-string 40000 ?x)
                                "\n" tail) nil path nil 'silent)
          (let* ((result (ende-test--tool-result 'search_project '(:query "c") root))
                 (hit (aref (plist-get (aref (plist-get result :files) 0) :matches) 0))
                 (line (plist-get hit :line)) (offset (plist-get hit :char_offset)))
            (should (= line (if mixed 2 3))) (should (= offset 0))
            (should (equal (plist-get (ende-test--tool-result
                                       'read_file (list :path "mixed.log" :start_line line
                                                        :char_offset offset :char_count 1) root)
                                      :content) "c")))))
      ;; The first block is pure ASCII.  Later UTF-8/ANSI is text, not a
      ;; request to reinterpret earlier blocks.  A trusted filename hint can
      ;; explicitly select a legacy encoding, including in the search worker.
      (dolist (hint '(nil iso-latin-1-unix))
        (let* ((file-coding-system-alist (if hint (cons (cons "mixed\\.log\\'" hint)
                                                       file-coding-system-alist) file-coding-system-alist))
               (word (if hint "é" "😀")) (suffix (concat "\e[31m" word)))
          (write-region (concat (make-string 40000 ?x) "\n"
                                (encode-coding-string suffix (or hint 'utf-8))) nil path nil 'silent)
          (should (equal (plist-get (ende-test--tool-result
                                     'read_file '(:path "mixed.log" :start_line 2) root) :content) suffix))
          (let* ((result (ende-test--tool-result 'search_project (list :query word) root))
                 (hit (aref (plist-get (aref (plist-get result :files) 0) :matches) 0)))
            (should (= (plist-get hit :line) 2))
            (should (= (plist-get hit :char_offset) 5))))))))

(ert-deftest ende-test/disk-windows-carry-a-split-surrogate-and-crlf ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "split.txt" root)))
      (dolist (coding '(utf-8-dos utf-16le-with-signature-dos utf-16be-with-signature-dos))
        (dolist (split '(character newline))
          (let* ((utf8 (eq coding 'utf-8-dos))
                 (n (if utf8 (if (eq split 'newline) 32763 32766)
                      (if (eq split 'newline) 16380 16382)))
                 (coding-system-for-write coding))
            (write-region (concat (make-string n ?a) "😀\nnext") nil path nil 'silent)
            (should (equal (plist-get (ende-test--tool-result
                                       'read_file (list :path "split.txt" :char_offset n) root)
                                      :content) "😀\nnext"))))))))

(ert-deftest ende-test/disk-metadata-rejects-a-changing-capture ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "source.txt" root))
           (run (symbol-function 'ende-worker-run)))
      (with-temp-file path (insert "before\n"))
      (cl-letf (((symbol-function 'ende-worker-run)
                 (lambda (lib fn args bindings cb register)
                   ;; Change the file in the real worker, between the digest
                   ;; and the final identity check.
                   (funcall run lib `(lambda (&rest args)
                                       (advice-add 'ende-tools--snapshot-public-digest :after
                                                   (lambda (&rest _) (write-region "changed contents\n"
                                                                                   nil ,path nil 'silent)))
                                       (apply #',fn args))
                            args bindings cb register))))
        (let ((result (ende-test--tool-call 'file_info '(:path "source.txt" :include_content_metadata t) root)))
          (should-not (plist-get result :ok))
          (should (string-match-p "changed while reading" (plist-get result :error))))))))

(ert-deftest ende-test/browse-workers-share-host-detection-flags ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string 0 #xc3 #xa9 ?X) nil (expand-file-name "nul" root) nil 'silent)
      (write-region "\e$B$\"\e(BX" nil (expand-file-name "iso" root) nil 'silent))
    (with-temp-buffer
      (pcase-dolist (`(,nul ,iso) '((nil t) (t nil)))
        (setq-local inhibit-null-byte-detection nul inhibit-iso-escape-detection iso)
        (ende-test--check-versioned-hit root "nul" "X" 1 (if nul 2 3))
        (ende-test--check-versioned-hit root "iso" "X" 1 (if iso 8 1))))))

(ert-deftest ende-test/browse-workers-share-host-coding-priority-and-delete-digest ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "ambiguous.txt" root)) (ende-project-root-directory root)
          (coding-system-for-write 'utf-8-unix) (priorities (coding-system-priority-list)))
      (let ((coding-system-for-write 'binary))
        (write-region (unibyte-string #xc3 #xa9 ?X ?\n) nil path nil 'silent))
      (cl-labels ((result (name args)
                    (let ((reply (json-parse-string
                                  (ende-test--tool-response
                                   (list :id "coding" :name name :arguments (json-encode args)) nil)
                                  :object-type 'plist)))
                      (should (eq (plist-get reply :ok) t))
                      (plist-get reply :result))))
        (with-coding-priority '(iso-latin-1)
          (let* ((file (aref (plist-get (result "search_project" '(:query "X")) :files) 0))
                 (hit (aref (plist-get file :matches) 0))
                 (page (result "read_file" (list :path "ambiguous.txt" :start_line (plist-get hit :line)
                                                 :char_offset (plist-get hit :char_offset) :char_count 1
                                                 :expected_version (plist-get file :source_version))))
                 (info (result "file_info" '(:path "ambiguous.txt" :include_content_metadata t))))
            (should (= (plist-get hit :char_offset) 2))
            (should (equal (plist-get page :content) "X"))
            (should (equal (plist-get (result "delete_file" (list :path "ambiguous.txt"
                                                                 :expected_digest (plist-get info :digest)))
                                      :status) "applied"))
            (should-not (file-exists-p path))))
        (should (equal priorities (coding-system-priority-list)))))))

(ert-deftest ende-test/browse-workers-preserve-eol-specific-priority-digests ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "mixed" root)) (bytes (unibyte-string #x80 ?\r ?\n ?x ?\n ?z))
          (coding-system-for-write 'utf-8-unix))
      ;; The EOL-specific member need not belong to the first priority category.
      (with-coding-priority '(utf-8 windows-1252-dos)
        (dolist (inhibit-eol-conversion '(nil t))
          (let ((coding-system-for-write 'binary)) (write-region bytes nil path nil 'silent))
          (with-temp-buffer
            ;; Neither a local category shadow nor the caller's write coding
            ;; is the setting used by the deletion guard.
            (setq-local coding-category-charset 'windows-1252-mac coding-system-for-write 'utf-16le)
            (let* ((info (ende-test--tool-result 'file_info '(:path "mixed" :include_content_metadata t) root))
                   (args (list :path "mixed" :expected_digest (plist-get info :digest))))
              (should (equal (plist-get (ende-test--tool-result 'delete_file args root) :status) "applied"))
              (should-not (file-exists-p path)))))))))

(ert-deftest ende-test/browse-workers-decline-only-digests-using-an-unverified-eol ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string #x80 ?\r ?\n ?X ?\n) nil (expand-file-name "mixed" root) nil 'silent))
    (with-coding-priority '(windows-1252-dos)
      ;; Simulate a category absent from the dispatch probes.  The real worker
      ;; still selects it on these file bytes.  Browsing sets EOL separately.
      (let ((priorities (ende-browse--coding-priorities)))
        (setcdr (assq 'windows-1252 priorities) nil)
        (cl-letf (((symbol-function 'ende-browse--coding-priorities) (lambda () priorities)))
          (ende-test--check-versioned-hit root "mixed" "X" 2 0)
          (let ((reply (ende-test--tool-call 'file_info '(:path "mixed" :include_content_metadata t) root)))
            (should-not (plist-get reply :ok))
            (should (string-match-p "Cannot verify host EOL priority for windows-1252" (plist-get reply :error)))))))))

(ert-deftest ende-test/browse-workers-preserve-host-coding-aliases-and-eol ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "alias.txt" root)) (coding-system-for-write 'binary))
      (write-region (unibyte-string #xc3 #xa9 ?X ?\r ?Y ?\n ?Z) nil path nil 'silent)
      (define-coding-system-alias 'ende-test-latin-mac 'iso-latin-1-mac)
      (dolist (explicit '(nil t))
        (let ((coding-system-for-read (and explicit 'ende-test-latin-mac))
              (file-coding-system-alist
               (list (cons "alias\\.txt\\'" (if explicit 'utf-8 '(ende-test-latin-mac . utf-8))))))
          (ende-test--check-versioned-hit root "alias.txt" "X" 1 2)
          (should (= (plist-get (ende-test--tool-result
                                 'file_info '(:path "alias.txt" :include_content_metadata t) root)
                                :line_count) 3))))
      ;; Another single-byte coding is not interchangeable with Latin-1.
      (write-region (unibyte-string #x80) nil path nil 'silent)
      (let ((coding-system-for-read 'windows-1252))
        (ende-test--check-versioned-hit root "alias.txt" "€" 1 0)))))

(ert-deftest ende-test/browse-workers-restore-host-defined-codings-or-decline ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string #xc3 #xa9 ?X ?\r ?Y ?\n ?Z) nil (expand-file-name "custom" root) nil 'silent))
    (define-coding-system 'ende-test-defined-latin "Test charset decoder."
      :coding-type 'charset :mnemonic ?E :charset-list '(iso-8859-1))
    (dolist (explicit '(nil t))
      (let ((coding-system-for-read (and explicit 'ende-test-defined-latin-mac))
            (file-coding-system-alist '(("/custom\\'" . ende-test-defined-latin-mac))))
        (ende-test--check-versioned-hit root "custom" "X" 1 2)
        (should (= (plist-get (ende-test--tool-result 'file_info '(:path "custom" :include_content_metadata t) root)
                              :line_count) 3))))
    (with-coding-priority '(ende-test-defined-latin)
      (ende-test--check-versioned-hit root "custom" "X" 1 2))
    ;; Do not send Lisp conversion hooks.  Only a selected unusable hint
    ;; fails; it must not fall through to the next rule or to autodetection.
    (define-coding-system 'ende-test-nonportable "Test host conversion."
      :coding-type 'charset :mnemonic ?E :charset-list '(iso-8859-1) :post-read-conversion #'identity)
    (let ((file-coding-system-alist '(("/custom\\'" . ende-test-nonportable) ("" . utf-8))))
      (write-region "X" nil (expand-file-name "other" root) nil 'silent)
      (ende-test--check-versioned-hit root "other" "X" 1 0)
      (dolist (call '((search_project :query "X" :glob "custom") (file_info :path "custom" :include_content_metadata t)))
        (let ((reply (ende-test--tool-call (car call) (cdr call) root)))
          (should-not (plist-get reply :ok))
          (should (string-match-p "Unsupported host coding system.*ende-test-nonportable" (plist-get reply :error))))))))

(ert-deftest ende-test/browse-workers-distinguish-independent-eol-names ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string #xc3 #xa9 ?X) nil (expand-file-name "collision" root) nil 'silent))
    (define-coding-system 'ende-test-family "First host base." :coding-type 'utf-8 :mnemonic ?U)
    ;; This is a second base, not the DOS variant made by defining the first.
    (define-coding-system 'ende-test-family-dos "Second host base."
      :coding-type 'charset :mnemonic ?L :charset-list '(iso-8859-1))
    (with-coding-priority '(ende-test-family)
      (let ((coding-system-for-read 'ende-test-family-dos))
        (ende-test--check-versioned-hit root "collision" "X" 1 2)
        ;; The digest really does require the ambiguous priority family.
        (let ((reply (ende-test--tool-call 'file_info '(:path "collision" :include_content_metadata t) root)))
          (should-not (plist-get reply :ok))
          (should (string-match-p "Unsupported host coding system.*ende-test-family" (plist-get reply :error))))))))

(ert-deftest ende-test/browse-decoder-and-version-are-independent-of-printer-settings ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (write-region (unibyte-string #xe9 ?X) nil (expand-file-name "latin" root) nil 'silent))
    (let ((print-circle t) (print-integers-as-characters t) (coding-system-for-read 'iso-latin-1))
      (ende-test--check-versioned-hit root "latin" "X" 1 1))))

(ert-deftest ende-test/browse-workers-verify-even-resident-coding-properties ()
  (let ((coding-system-for-read 'windows-1252))
    ;; Redefine a real builtin in the single-use worker, not the test Emacs.
    ;; The name, base, EOL family and coding type remain identical.
    (dolist (change '((define-coding-system 'windows-1252 "Other map." :coding-type 'charset :mnemonic ?*
                        :charset-list '(iso-8859-1))
                      (define-coding-system 'windows-1252 "Other conversion." :coding-type 'charset :mnemonic ?*
                        :charset-list '(windows-1252) :post-read-conversion #'identity)
                      (define-charset 'windows-1252 "Shadowed charset." :code-space [0 255] :code-offset 4096)))
      (let (reply)
        (ende-worker-run 'ende-browse `(lambda () ,change (ende-browse-require-coding 'windows-1252)) nil
                         (ende-browse-worker-bindings) (lambda (value error) (setq reply (list value error))))
        (ende-test--wait-for (lambda () reply))
        (should-not (car reply)) (should (string-match-p "Unsupported host coding system.*windows-1252" (cadr reply)))))))

(ert-deftest ende-test/browse-workers-check-the-effective-map-of-a-composite-charset ()
  (define-coding-system 'ende-test-cp932 "Host-only composite decoder."
    :coding-type 'charset :mnemonic ?E :charset-list '(cp932))
  (let ((coding-system-for-read 'ende-test-cp932))
    (dolist (changed '(nil t))
      (let (reply)
        (ende-worker-run
         'ende-browse `(lambda ()
                         ;; Change only the component, leaving cp932's plist untouched.
                         ,(when changed '(define-charset 'cp932-2-byte "Other map."
                                           :code-space [64 252 129 252] :map [#x8140 10]))
                         (decode-coding-string (unibyte-string #x81 #x40 ?X)
                                               (ende-browse-require-coding 'ende-test-cp932)))
         nil (ende-browse-worker-bindings) (lambda (value error) (setq reply (list value error))))
        (ende-test--wait-for (lambda () reply))
        (if changed
            (progn (should-not (car reply)) (should (string-match-p "Unsupported host coding system.*ende-test-cp932" (cadr reply))))
          (should (equal reply '("　X" nil))))))))

(ert-deftest ende-test/content-metadata-checks-only-reachable-filename-codings ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary)) (write-region "a\rb\nc" nil (expand-file-name "info" root) nil 'silent))
    (let ((file-coding-system-alist '(("/other\\'" . japanese-cp932) ("/info\\'" . iso-latin-1-mac)))
          (describe (symbol-function 'ende-browse--coding-definition)))
      (cl-letf (((symbol-function 'ende-browse--coding-definition)
                 (lambda (coding cache) (should-not (eq coding 'japanese-cp932)) (funcall describe coding cache))))
        (should (= (plist-get (ende-test--tool-result 'file_info '(:path "info" :include_content_metadata t) root)
                              :line_count) 3))))))

(ert-deftest ende-test/browse-workers-accept-a-stock-aliased-charset ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'koi8-r)) (write-region "ЖX" nil (expand-file-name "legacy" root) nil 'silent))
    ;; The coding names charset `koi8', whose canonical name is `koi8-r'.
    (with-coding-priority '(koi8-r)
      (ende-test--check-versioned-hit root "legacy" "Ж" 1 0))))

(ert-deftest ende-test/browse-workers-check-the-map-retained-by-a-coding ()
  (define-coding-system 'ende-test-retained "Plain charset decoder."
    :coding-type 'charset :mnemonic ?E :charset-list '(iso-8859-1))
  (let ((coding-system-for-read 'ende-test-retained) reply)
    (ende-worker-run
     'ende-browse
     '(lambda ()
        ;; Only the disposable worker temporarily rebinds the standard charset.
        (define-charset 'ende-test-linefeed "Alternate map." :code-space [0 255] :ascii-compatible-p t :map [233 10])
        (define-charset-alias 'ende-test-stock 'iso-8859-1)
        (define-charset-alias 'iso-8859-1 'ende-test-linefeed)
        (define-coding-system 'ende-test-retained "Plain charset decoder."
          :coding-type 'charset :mnemonic ?E :charset-list '(iso-8859-1))
        (define-charset-alias 'iso-8859-1 'ende-test-stock)
        (let ((text (decode-coding-string (unibyte-string #xe9 ?X) 'ende-test-retained))
              (failure (condition-case err (ende-browse-require-coding 'ende-test-retained)
                         (error (error-message-string err)))))
          ;; An equal-plist redefinition must not absorb a still-live alias.
          (define-coding-system-alias 'ende-test-saved 'ende-test-retained)
          (define-coding-system 'ende-test-retained "Plain charset decoder."
            :coding-type 'charset :mnemonic ?E :charset-list '(iso-8859-1))
          (list text failure (ende-browse-canonical-coding 'ende-test-saved))))
     nil (ende-browse-worker-bindings) (lambda (value error) (setq reply (list value error))))
    (ende-test--wait-for (lambda () reply))
    (pcase-let ((`((,text ,failure ,alias) ,error) reply))
      (should-not error) (should (equal text "\nX"))
      (should (string-match-p "Unsupported host coding system.*ende-test-retained" failure))
      (should (eq alias 'ende-test-saved)))))

(ert-deftest ende-test/browse-workers-skip-unused-conversion-priority-for-hint-and-bom ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary) (bytes (unibyte-string #xc3 #xa9 ?X)))
      (write-region bytes nil (expand-file-name "plain" root) nil 'silent)
      (write-region (concat (unibyte-string #xef #xbb #xbf) bytes) nil (expand-file-name "sig" root) nil 'silent))
    (define-coding-system 'ende-test-hook-priority "Host conversion." :coding-type 'charset :mnemonic ?L
      :charset-list '(iso-8859-1) :post-read-conversion #'identity)
    (with-coding-priority '(ende-test-hook-priority)
      (let ((coding-system-for-read 'utf-8))
        (ende-test--check-versioned-hit root "plain" "X" 1 1)
        (should (= (plist-get (ende-test--tool-result 'file_info '(:path "plain") root) :byte_count) 3))
        (let ((reply (ende-test--tool-call 'file_info '(:path "plain" :include_content_metadata t) root)))
          (should-not (plist-get reply :ok))
          (should (string-match-p "Unsupported host coding system.*ende-test-hook-priority" (plist-get reply :error)))))
      (ende-test--check-versioned-hit root "sig" "X" 1 1))))

(ert-deftest ende-test/browse-keeps-a-coding-with-an-undecomposable-eol ()
  (define-coding-system 'ende-test-fixed-base "Auto EOL." :coding-type 'utf-8 :mnemonic ?F)
  (define-coding-system-alias 'ende-test-old-dos 'ende-test-fixed-base-dos)
  (define-coding-system 'ende-test-fixed-base "Fixed EOL." :coding-type 'utf-8 :mnemonic ?F :eol-type 'unix)
  (let ((file-coding-system-alist '(("" . ende-test-old-dos) ("" . iso-latin-1))))
    (should (coding-system-equal (cdar (ende-browse-file-codings)) 'ende-test-old-dos))))

(ert-deftest ende-test/content-metadata-is-cancellable-worker-only-and-counts-browsing-lines ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "mixed.txt" root)) (args '(:path "mixed.txt" :include_content_metadata t)))
      (let ((coding-system-for-write 'binary))
        (write-region (concat (apply #'concat (make-list 40000 "a\r")) "b\rc\nend") nil path nil 'silent))
      (with-current-buffer (find-file-noselect path) (insert "unsaved\n"))
      (let* ((info (cl-letf (((symbol-function 'ende-tools--file-content-metadata)
                              (lambda (&rest _) (ert-fail "Full metadata ran in the caller"))))
                     (ende-test--tool-result 'file_info args root)))
             (count (plist-get info :line_count)))
        (should (= count 40003)) (should (plist-get info :visiting_buffer_modified))
        (should (equal (plist-get (ende-test--tool-result
                                   'read_file (list :path "mixed.txt" :start_line count) root) :content) "end"))
        (should (stringp (plist-get info :digest))) (should-not (plist-member info :content)))
      (dolist (case '(("" 0) ("x" 1) ("x\n" 1)))
        (write-region (car case) nil (expand-file-name "terminal.txt" root) nil 'silent)
        (should (= (plist-get (ende-test--tool-result 'file_info '(:path "terminal.txt" :include_content_metadata t)
                                                      root) :line_count) (cadr case))))
      (let* ((calls 0) result
             (ende-tools--register-cancellation-function (lambda (cancel) (when cancel (funcall cancel)))))
        (ende-tool-call-async 'file_info args root nil (lambda (reply) (setq result reply) (cl-incf calls)))
        (should (= calls 1)) (should-not (plist-get result :ok))
        (should (string-match-p "cancel" (plist-get result :error)))))))

(ert-deftest ende-test/content-metadata-requires-the-file-info-grant-before-dispatch ()
  (ende-test--with-project (root)
    (write-region "private" nil (expand-file-name "can-read.txt" root) nil 'silent)
    (let ((policy (ende-test--tool-access-config
                   root '((tools read_file file_info) (resource readable (include "can-read.txt"))
                          (resource info (include "can-stat.txt")) (set-tool-resources read_file :resources readable)
                          (set-tool-resources file_info :resources info)))))
      (cl-letf (((symbol-function 'ende-worker-run) (lambda (&rest _) (ert-fail "Dispatched denied capture"))))
        (let ((reply (ende-test--tool-call 'file_info '(:path "can-read.txt" :include_content_metadata t) root policy)))
          (should-not (plist-get reply :ok)) (should (string-match-p "not authorized" (plist-get reply :error))))))))

(ert-deftest ende-test/project-resolver-agrees-with-stock ()
  (ende-test--with-project (root)
    (let* ((root (directory-file-name (file-truename root)))
           (default-directory (file-name-as-directory root))
           (directory (concat root "/dir"))
           (path (concat directory "/file")))
      (make-directory directory)
      (with-temp-file path (insert "source\n"))
      (make-symbolic-link "file" (concat directory "/link"))
      (make-symbolic-link "dir" (concat root "/ancestor"))
      (make-symbolic-link "." (concat root "/root-link"))
      (make-symbolic-link "cycle" (concat root "/cycle"))
      (cl-labels ((check (name)
                    (should
                     (equal (condition-case err (file-truename name) (error err))
                            (condition-case err (ende-project--file-truename name)
                              (error err))))))
        (dolist (name (list path (concat root "/missing/leaf")
                            (concat directory "/link") (concat root "/ancestor/file")
                            (concat root "/root-link/dir/file") (concat root "/cycle")
                            "/" root directory (concat directory "/") (concat path "/")
                            (concat root "/ancestor/../dir/file") (concat directory "/./file")
                            (concat root "//dir/file") (concat "/" path) (concat "/:" path)
                            (concat root "/til~de") "dir/file" "~/missing/leaf"))
          (check name))
        (dolist (depth '(98 99 100 101))
          (check (concat "/" (mapconcat #'identity (make-list depth "ende-missing") "/"))))
        (dolist (prefix (list "/" (concat root "/virtual") (concat root "/virtual/")))
          (let ((file-name-handler-alist
                 (cons (cons (concat "\\`" (regexp-quote prefix) "\\'")
                             (lambda (operation &rest _)
                               (error "Resolver ancestor handler: %s, case-fold %s"
                                      operation case-fold-search)))
                       file-name-handler-alist)))
            (check (concat root "/virtual/file"))))
        (let ((handler (make-symbol "ende-test-resolver-handler")))
          (fset handler (lambda (_operation &rest _) directory))
          (put handler 'operations '(file-symlink-p))
          (let ((file-name-handler-alist
                 (cons (cons (concat "\\`" (regexp-quote (concat root "/virtual")) "\\'")
                             handler)
                       file-name-handler-alist))
                (case-fold-search t))
            (check (concat root "/virtual/file"))))))))

(ert-deftest ende-test/project-tools-resolve-freshly-before-discovery-and-read ()
  (ende-test--with-project (root)
    (let* ((root (ende-project-normalize-root root))
           (outside (make-temp-file "ende-resolver-outside-" t))
           (parent (expand-file-name "src" root))
           (path (expand-file-name "file.el" parent))
           (blocked (expand-file-name "file.el" outside))
           (ende-tools--access-tool 'search_project)
           (ende-tools--project-context (ende-tools--prepare-project-context nil root))
           (ende-tools--project-cache (ende-project-cache-create))
           (ende-tools--project-cache-room ende-project-cache-limit))
      (unwind-protect
          (progn
            (with-temp-file blocked (insert "denied\n"))
            (dolist (retarget '(file parent))
              (make-directory parent)
              (with-temp-file path (insert "allowed\n"))
              (should (= 1 (length (plist-get
                                    (ende-tools--search-project '(:query "allowed") root) :files))))
              (should (gethash (cons 'search_project path)
                               (ende-project-cache-allowed ende-tools--project-cache)))
              (let (source opened)
                (ende-tools--map-project-sources
                 ende-tools--project-context (lambda (current) (setq source current) t))
                (should source)
                (if (eq retarget 'file) (delete-file path) (delete-directory parent t))
                (make-symbolic-link (if (eq retarget 'file) blocked outside)
                                    (if (eq retarget 'file) path parent))
                (should (equal (ende-project--file-truename path) (file-truename blocked)))
                (cl-letf (((symbol-function 'insert-file-contents)
                           (lambda (&rest _) (setq opened t) (error "Opened denied source"))))
                  (should-error (ende-tools--with-disk-source source #'ignore))
                  (should (= 0 (length (plist-get
                                        (ende-tools--search-project '(:query "denied") root) :files)))))
                (should-not opened))
              (delete-file (if (eq retarget 'file) path parent))
              (when (eq retarget 'file) (delete-directory parent))))
        (delete-directory outside t)))))

(ert-deftest ende-test/project-tools-cache-policy-but-discover-and-read-current-files ()
  :tags '(integration)
  (ende-test--with-project (root)
    (let* ((first (expand-file-name "first.el" root))
           (second (expand-file-name "second.el" root))
           (link (expand-file-name "link.el" root))
           (outside (make-temp-file "ende-search-outside-" nil ".el" "needle outside\n"))
           (configuration (ende-test--tool-access-config
                           root '((resource project (include "*.el"))
                                  (tools project_info search_project list_project_files)
                                  (set-tool-resources search_project list_project_files
                                                      :resources project))))
           (denied (ende-test--tool-access-config
                    root '((resource other (include "other/**"))
                           (tools search_project)
                           (set-tool-resources search_project :resources other))))
           (job (ende--make-job :state 'running :execution-generation 1))
           (other (ende--make-job :state 'running :execution-generation 1))
           (ende--active-jobs (list job other))
           (ende-agent--project-caches (make-hash-table :test #'eq :weakness 'key)))
      (unwind-protect
          (cl-labels
              ((search-files (owner policy &optional glob)
                 (let* ((arguments (append '(:query "needle" :max_results 20)
                                           (and glob (list :glob glob))))
                        (json (ende-test--tool-response
                               (list :id "search" :name "search_project"
                                     :arguments (json-encode arguments)) policy owner))
                        (decoded (json-parse-string json :object-type 'plist)))
                   (should (eq (plist-get decoded :ok) t))
                   (plist-get decoded :result))))
            (make-symbolic-link "." (expand-file-name "self" root))
            (with-temp-file first (insert "needle first\n"))
            (should (= 1 (length (plist-get (search-files job configuration) :files))))
            (let* ((cache (gethash job ende-agent--project-caches))
                   (allowed (ende-project-cache-allowed cache)))
              (should (= 1 (hash-table-count allowed)))
              (ende-agent--release-project-cache job '(:type :suspended))
              (should (eq cache (gethash job ende-agent--project-caches)))
              (ende-test--tool-response
               '(:id "info" :name "project_info" :arguments "{}") configuration job)
              (should (eq cache (gethash job ende-agent--project-caches)))
              (should (= 1 (hash-table-count allowed)))
              ;; These writes do not go through Ende mutation notifications.
              (with-temp-file second (insert "needle second\n"))
              (with-temp-file first (insert "needle changed\n"))
              (let ((files (plist-get (search-files job configuration) :files)))
                (should (= 2 (length files)))
                (should (equal "needle changed"
                               (plist-get (aref (plist-get (aref files 0) :matches) 0)
                                          :match))))
              (should (= 2 (hash-table-count allowed)))
              (should (= 0 (length (plist-get (search-files job configuration "new.el") :files))))
              (with-temp-file (expand-file-name "new.el" root) (insert "needle new\n"))
              (should (= 1 (length (plist-get (search-files job configuration "new.el") :files))))
              (make-symbolic-link first link)
              (should (= 1 (length (plist-get (search-files job configuration "link.el") :files))))
              (delete-file link)
              (make-symbolic-link outside link)
              (should (= 0 (length (plist-get (search-files job configuration "link.el") :files))))
              (should-not (gethash (cons 'search_project outside) allowed))
              (should (= 0 (length (plist-get (search-files other denied) :files))))
              (should-not (eq cache (gethash other ende-agent--project-caches)))
              (should (= 0 (hash-table-count
                            (ende-project-cache-allowed
                             (gethash other ende-agent--project-caches)))))
              (should (= 0 (length (plist-get (search-files job denied) :files))))
              (should (= 0 (hash-table-count allowed)))
              (search-files job configuration "first.el")
              (dotimes (index ende-project-cache-limit)
                (ende-project-cache-merge
                 cache (list (cons (cons 'list_project_files
                                         (expand-file-name (format "unused/%d" index) root))
                                   'project))))
              (should (= ende-project-cache-limit (hash-table-count allowed)))
              (let ((run (symbol-function 'ende-worker-run-prewarmed)))
                (cl-letf (((symbol-function 'ende-worker-run-prewarmed)
                           (lambda (library function arguments bindings callback &optional register decider)
                             (should (= 1 (length (plist-get (cadr arguments) :memo))))
                             (should (= 0 (plist-get (cadr arguments) :room)))
                             (funcall run library function arguments bindings callback register decider))))
                  (should (= 1 (length (plist-get
                                        (search-files job configuration "first.el") :files))))))
              (should (= 3 (length (plist-get (search-files job configuration) :files))))
              (should (= ende-project-cache-limit (hash-table-count allowed)))))
        (delete-file outside)))))

(ert-deftest ende-test/project-tools-obsolete-workers-cannot-commit-policy-decisions ()
  (ende-test--with-project (root)
    (dolist (change '(generation settled replaced policy))
      (let* ((job (ende--make-job :state 'running :execution-generation 1))
             (ende--active-jobs (list job))
             (ende-agent--project-caches (make-hash-table :test #'eq :weakness 'key))
             pending cache key)
        (cl-letf (((symbol-function 'ende-worker-run-prewarmed)
                   (lambda (_library _function _arguments _bindings callback &optional _register _decider)
                     (setq pending callback))))
          (ende-agent--execute-tool
           job (list :id "stale" :name "search_project"
                     :arguments "{\"query\":\"needle\"}")
           (list :root root :active-tools '(search_project)
                 :tool-resources '((search_project project))
                 :resources '((project :type file :include-regexps (".*"))))
           #'ende-tools-call-async #'ignore))
        (setq cache (gethash job ende-agent--project-caches)
              key (ende-project-cache-context-key cache))
        (pcase change
          ('generation (cl-incf (ende-job-execution-generation job)))
          ('settled (ende-job-emit-event job '(:type :settled)))
          ('replaced (puthash job (ende-project-cache-create) ende-agent--project-caches))
          ('policy (ende-project-cache-context cache "changed-policy")))
        (funcall pending
                 (list :result '(:files [] :files_inspected 0 :truncated nil)
                       :context-key key
                       :cache-delta (list (cons (cons 'search_project
                                                      (expand-file-name "source.el" root))
                                                'project))) nil)
        (should (= 0 (hash-table-count (ende-project-cache-allowed cache))))))))

(ert-deftest ende-test/project-tools-live-metadata-uses-known-local-filenames ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "source.el" root))
           (local (generate-new-buffer " *ende-local-source*" t))
           (remote (generate-new-buffer " *ende-remote-source*" t)))
      (unwind-protect
          (progn
            (with-current-buffer local
              (setq buffer-file-name path buffer-file-truename path)
              (set-buffer-modified-p t))
            (with-current-buffer remote (setq buffer-file-name "/ssh:example:/source.el"))
            (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list remote local)))
                      ((symbol-function 'file-truename)
                       (lambda (&rest _) (ert-fail "metadata resolved a known or remote path"))))
              (let* ((record '(:path "source.el" :visiting_buffer nil
                                     :visiting_buffer_modified nil))
                     (result (list :files (vector record))))
                (ende-tools--project-result (list :tool 'list_project_files :root root) result)
                (should (plist-get record :visiting_buffer))
                (should (plist-get record :visiting_buffer_modified)))
              (should (= 1 (plist-get (ende-tools--project-result
                                       (list :tool 'project_info :root root) '(:buffer_count 0))
                                      :buffer_count))))
            (with-temp-file path (insert "source\n"))
            (let ((truename (symbol-function 'file-truename)))
              (cl-letf (((symbol-function 'buffer-list)
                         (lambda (&rest _) (list remote local)))
                        ((symbol-function 'file-truename)
                         (lambda (name &rest args)
                           (should-not (file-remote-p name))
                           (apply truename name args))))
                (should (equal (ende-project-buffers root) (list local)))
                (should (eq (ende-project-visiting-buffer "source.el" root)
                            local))))
            (cl-letf (((symbol-function 'buffer-list)
                       (lambda (&rest _) (ert-fail "empty result inspected buffers"))))
              (should (equal '(:files [])
                             (ende-tools--project-result
                              (list :tool 'list_project_files :root root) '(:files []))))))
        (dolist (buffer (list local remote))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest ende-test/project-tools-exact-selectors-avoid-enumeration ()
  (ende-test--with-project (root)
    (make-directory (expand-file-name "src" root))
    (with-temp-file (expand-file-name "src/main.el" root) (insert "needle\n"))
    (cl-letf (((symbol-function 'ende-project--map-files)
	       (lambda (&rest _) (ert-fail "exact selection walked the project"))))
      (dolist (selector '("src/main.el" "src/missing.el"))
	(let ((expected (if (equal selector "src/main.el") 1 0)))
	  (should (= expected (length (plist-get
				       (ende-tools--search-project
					(list :glob selector :query "needle") root)
				       :files))))
	  (should (= expected (length (plist-get
				       (ende-tools--list-project-files
					(list :glob selector) root) :files))))))
      (let ((ende-project-excluded-path-patterns '("^src/"))
            (ende-tools--access-config
             (list :tool-resources '((search_project fixed))
                   :resources (list (list 'fixed :type 'file
                                          :root (file-name-as-directory
                                                 (expand-file-name "src" root))
                                          :include-regexps '(".*"))))))
        (should (= 0 (length (plist-get
                              (ende-tools--search-project
                               '(:glob "src/main.el" :query "needle") root) :files))))))))

(ert-deftest ende-test/project-tools-search-supports-literal-queries-and-patterns ()
  (let* ((root (make-temp-file "ende-tools-search-literals-" t))
         (path (expand-file-name "search.txt" root)))
    (unwind-protect
        (progn
          (with-temp-file path
            (insert "foo and bar\nfoo|bar\na.b and x+y\naXb\n"))
          (let* ((ende-project-root-directory root)
                 (literal (ende-tools--search-project
                           '(("query" . "a.b")) root))
                 (either (ende-tools--search-project
                          '(("patterns" . ["foo" "bar"])) root))
                 (metacharacters (ende-tools--search-project
                                  '(("patterns" . ["a.b" "x+y"])) root))
                 (regexp (ende-tools--search-project
                          '(("regexp" . "foo\\|bar")) root)))
            (should (= (length (plist-get
                                (elt (plist-get literal :files) 0)
                                :matches))
                       1))
            (should (string= (plist-get
                              (elt (plist-get
                                    (elt (plist-get literal :files) 0)
                                    :matches) 0)
                              :match)
                             "a.b and x+y"))
            (should (= (cl-loop for file across (plist-get either :files)
                                sum (length (plist-get file :matches)))
                       2))
            (should (= (cl-loop for file across (plist-get metacharacters :files)
                                sum (length (plist-get file :matches)))
                       1))
            (should (string= (plist-get
                              (elt (plist-get
                                    (elt (plist-get metacharacters :files) 0)
                                    :matches) 0)
                              :match)
                             "a.b and x+y"))
            (should (= (cl-loop for file across (plist-get regexp :files)
                                sum (length (plist-get file :matches)))
                       2))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-search-returns-distinct-lines-with-bounded-output ()
  (ende-test--with-project (root)
    (with-temp-file (expand-file-name "source.el" root)
      (insert "  alpha alpha beta\nalpha\nbeta beta\nplain"))
    (cl-labels ((matches (arguments)
                  (plist-get (aref (plist-get (ende-tools--search-project arguments root)
                                              :files) 0) :matches)))
      (let ((records (matches '(:patterns ["alpha" "beta"]))))
        (should (equal '(1 2 3) (mapcar (lambda (record) (plist-get record :line)) records)))
        (should (= 2 (plist-get (aref records 0) :char_offset))))
      (let* ((result (ende-tools--search-project
                      '(:patterns ["alpha" "beta"] :max_results 2) root))
             (records (plist-get (aref (plist-get result :files) 0) :matches)))
        (should (equal '(1 2) (mapcar (lambda (record) (plist-get record :line)) records)))
        (should (plist-get result :truncated)))
      (should (equal '(1 2 3 4)
                     (mapcar (lambda (record) (plist-get record :line))
                             (matches '(:regexp "^")))))
      (should (equal '(4) (mapcar (lambda (record) (plist-get record :line))
                                  (matches '(:regexp "\\'")))))
      (should (equal '(1 2 3)
                     (mapcar (lambda (record) (plist-get record :line))
                             (matches '(:regexp "alpha\nbeta\\|beta")))))
      (should (equal '(2)
                     (mapcar (lambda (record) (plist-get record :line))
                             (matches '(:regexp "^alpha\nbeta\\|beta beta")))))
      (let ((encode (symbol-function 'ende-tools--browse-json-bytes)))
        (cl-letf (((symbol-function 'ende-tools--browse-json-bytes)
                   (lambda (value)
                     (prog1 (funcall encode value) (string-match "x" "x")))))
          (should (= 3 (length (matches '(:patterns ["alpha" "beta"])))))))
      (let* ((ende-tools-max-browse-output-bytes 200)
             (result (ende-tools--search-project '(:regexp "." :context_after 3) root)))
        (should (plist-get result :truncated))
        (should (<= (ende-tools--browse-json-bytes result)
                    ende-tools-max-browse-output-bytes))))))

(ert-deftest ende-test/search-skips-files-with-decoded-nuls ()
  (ende-test--with-project (root)
    (write-region "hit\0" nil (expand-file-name "a.txt" root) nil 'silent)
    (let ((coding-system-for-write 'utf-16le-with-signature-dos))
      (write-region "first\nλ hit" nil (expand-file-name "b.txt" root) nil 'silent))
    (dolist (args '((:query "hit") (:query "hit" :glob "*.txt")))
      (let* ((result (ende-test--tool-result 'search_project args root)) (files (plist-get result :files)))
        (should (= (plist-get result :files_inspected) 2))
        (should-not (plist-get result :truncated))
        (should (= (length files) 1))
        (should (equal (plist-get (aref files 0) :path) "b.txt"))
        (should (equal (plist-get (aref files 0) :matches) [(:line 2 :char_offset 2 :match "λ hit")]))))
    (let ((ende-tools-max-search-files 1))
      (should (equal (ende-test--tool-result 'search_project '(:query "hit") root)
                     '(:files [] :files_inspected 1 :truncated t))))))

(ert-deftest ende-test/search-stops-reading-at-a-late-nul ()
  (ende-test--with-project (root)
    (let ((chunk ende-browse--chunk-bytes) (read (symbol-function 'ende-browse-plain-bytes))
          (clean (symbol-function 'ende-browse-unicode-text)) reads)
      (write-region (concat "hit\n" (make-string chunk ?a) "\0" (make-string chunk ?b))
                    nil (expand-file-name "late.txt" root) nil 'silent)
      (cl-letf (((symbol-function 'ende-browse-plain-bytes)
                 (lambda (path beg end) (push (cons beg end) reads) (funcall read path beg end)))
                ((symbol-function 'ende-browse-unicode-text)
                 (lambda (text) (should-not (string-search "\0" text)) (funcall clean text))))
        (should (equal (ende-tools--search-project '(:query "hit" :max_results 1) root)
                       '(:files [] :files_inspected 1 :truncated nil))))
      (should (equal (nreverse reads) (list (cons 0 chunk) (cons chunk (* 2 chunk))))))))

(ert-deftest ende-test/search-stops-traversal-on-the-limiting-hit ()
  (ende-test--with-project (root)
    (write-region "hit" nil (expand-file-name "a.txt" root) nil 'silent)
    (dotimes (i 200) (write-region "" nil (expand-file-name (format "later-%03d.skip" i) root) nil 'silent))
    (let ((stat (symbol-function 'file-attributes)))
      (dolist (glob '(nil "*.txt" "a.txt"))
        (cl-letf (((symbol-function 'file-attributes)
                   (lambda (path &rest args)
                     (should-not (string-prefix-p "later-" (file-name-nondirectory path)))
                     (apply stat path args))))
          (let ((result (ende-tools--search-project (list :query "hit" :glob glob :max_results 1) root)))
            (should (= (plist-get result :files_inspected) 1))
            (should (equal (plist-get (aref (plist-get result :files) 0) :matches)
                           [(:line 1 :char_offset 0 :match "hit")]))
            (should (eq (plist-get result :truncated) (not (equal glob "a.txt"))))))))))

(ert-deftest ende-test/search-limit-on-the-last-known-entry-is-complete ()
  (dolist (name '("only" "src/nested/only"))
    (ende-test--with-project (root)
      (let ((path (expand-file-name name root)))
        (make-directory (file-name-directory path) t)
        (write-region "hit" nil path nil 'silent))
      (dolist (glob (list nil (concat (file-name-directory name) "*only")))
        (let ((result (ende-test--tool-result 'search_project (list :query "hit" :glob glob :max_results 1) root)))
          (should (= (plist-get result :files_inspected) 1))
          (should (equal (plist-get (aref (plist-get result :files) 0) :matches)
                         [(:line 1 :char_offset 0 :match "hit")]))
          (should-not (plist-get result :truncated)))))))

(ert-deftest ende-test/search-fits-smaller-snippets-without-reencoding-unusable-context ()
  (with-temp-buffer
    (insert-char ?\t 1000) (insert "X") (insert-char ?\t 1000)
    (let ((encode (symbol-function 'ende-tools--browse-json-bytes)) (encodings 0) hit size)
      (cl-letf (((symbol-function 'ende-tools--browse-json-bytes)
                 (lambda (value)
                   (when (plist-member value :context) (cl-incf encodings))
                   (funcall encode value))))
        ;; The context's 2001 characters pass the initial screen, but its
        ;; escaped tabs need more than the entire 3000-byte record budget.
        (pcase-setq `(,hit . ,size) (ende-tools--search-record 1 1 (point-max) 1001 1002 1 0 3000)))
      (should (= encodings 1)) (should (plist-get hit :context_truncated)) (should (plist-get hit :partial_line))
      (should (< 1000 (length (plist-get hit :match)) 2001))
      (should (= 1000 (+ (plist-get hit :snippet_offset) (string-search "X" (plist-get hit :match)))))
      (should (= size (ende-tools--browse-json-bytes hit)))
      (should (<= 2999 size 3000)))))

(ert-deftest ende-test/search-and-read-share-browsing-newlines ()
  (ende-test--with-project (root)
    (let ((coding-system-for-write 'binary))
      (with-temp-file (expand-file-name "mixed.txt" root)
        (insert (apply #'concat (make-list 40000 "a\r")) "b\rc\nend")))
    (let* ((result (ende-tools--search-project '(:query "c") root))
           (hit (aref (plist-get (aref (plist-get result :files) 0) :matches) 0))
           (args (list :path "mixed.txt" :start_line (plist-get hit :line)
                       :char_offset (plist-get hit :char_offset) :char_count 1)))
      (should (equal (plist-get (ende-test--tool-result 'read_file args root) :content) "c")))))

(ert-deftest ende-test/search-skips-impossible-groups-before-content-scans ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root) (content (apply #'concat (make-list 10000 "x\n")))
          (read (symbol-function 'ende-browse-insert-file)))
      (dotimes (i 4) (write-region content nil (expand-file-name (format "long-path-%d" i) root) nil 'silent))
      (write-region "x\n" nil (expand-file-name "z" root) nil 'silent)
      ;; At 293 only the empty EOF hit fits, at 294 the earlier "x" fits.
      ;; Neither fits under any of the long paths, even with truncated=true.
      (dolist (ende-tools-max-browse-output-bytes '(257 292 293 294 295))
        (let ((fits (>= ende-tools-max-browse-output-bytes 293)) (args '(:regexp "x\\|\\'")) opened)
          (cl-letf (((symbol-function 'ende-browse-insert-file)
                     (lambda (path &rest args) (push (file-name-nondirectory path) opened) (apply read path args))))
            (ende-tools--search-project args root))
          (should (equal opened (when fits '("z"))))
          (let* ((wire (ende-test--tool-response (list :id "floor" :name "search_project" :arguments (json-encode args)) nil))
                 (reply (json-parse-string wire :object-type 'plist)) (result (plist-get reply :result))
                 (files (plist-get result :files)))
            (should (eq (plist-get reply :ok) t)) (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
            (should (eq (plist-get result :truncated) t))
            (should (= (plist-get result :files_inspected) (length opened)))
            (should (= (length files) (if fits 1 0)))
            (when fits
              (let ((file (aref files 0)))
                (should (equal (plist-get file :path) "z"))
                (should (equal (plist-get (aref (plist-get file :matches) 0) :match)
                               (if (= ende-tools-max-browse-output-bytes 293) "" "x")))
                (should (equal (plist-get file :source_version)
                               (plist-get (ende-test--tool-result 'file_info '(:path "z") root) :source_version)))))))))))

(ert-deftest ende-test/search-fits-actual-context-at-the-wire-boundary ()
  (ende-test--with-project (root)
    (let ((ende-project-root-directory root) (content (apply #'concat (make-list 10000 "x\n"))))
      (dolist (name '("aa" "ab" "ac" "ad")) (write-region content nil (expand-file-name name root) nil 'silent))
      (dolist (ende-tools-max-browse-output-bytes '(308 309))
        (let* ((wire (ende-test--tool-response '(:id "fit" :name "search_project"
                                                 :arguments "{\"query\":\"x\",\"context_before\":1}") nil))
               (reply (json-parse-string wire :object-type 'plist)) (result (plist-get reply :result))
               (files (plist-get result :files)))
          (should (eq (plist-get reply :ok) t)) (should (eq (plist-get result :truncated) t))
          (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
          (if (= ende-tools-max-browse-output-bytes 308)
              (progn (should (zerop (plist-get result :files_inspected))) (should (= (length files) 0)))
            (should (= (string-bytes wire) 309)) (should (= (plist-get result :files_inspected) 1))
            (should (= (length files) 1))
            (should (equal (plist-get (aref files 0) :matches) [(:line 1 :char_offset 0 :match "x" :context "x")])))))
      ;; A multiline literal can start on an empty line, even at this lower cap.
      (write-region "\nx" nil (expand-file-name "aa" root) nil 'silent)
      (let* ((ende-tools-max-browse-output-bytes 307)
             (result (ende-test--tool-result 'search_project '(:glob "aa" :query "\nx" :context_before 1) root)))
        (should (equal (plist-get (aref (plist-get result :files) 0) :matches)
                       [(:line 1 :char_offset 0 :match "" :context "")]))))))

(ert-deftest ende-test/search-budgets-the-dispatched-host-visiting-flags ()
  (ende-test--with-project (root)
    (let* ((ende-project-root-directory root) (directory (ende-project-normalize-root root))
           (standard (standard-case-table)) (host-table (copy-case-table standard)) (parent (copy-case-table standard)))
      (aset host-table ?A nil)
      (set-char-table-parent host-table parent)
      (aset host-table ?B ?j)
      (with-temp-buffer
        ;; Only the dispatcher keys names this way; the completion runs in another buffer.
        (setq-local file-name-handler-alist
                    (cons (cons (concat (regexp-quote directory) "\\'") 'ende-test--root-case-handler)
                          file-name-handler-alist))
        (cl-letf (((get 'ende-test--root-case-handler 'operations) '(file-name-case-insensitive-p))
                  ((symbol-function 'ende-test--root-case-handler) (lambda (_operation _path) t)))
          ;; Check both the per-file and one-character floors, and a roomier response.
          (pcase-dolist (`(,name ,cap ,fits) '(("AA" 308 t) ("AC" 307 nil) ("Z" 307 t) ("BB" 420 t)))
            (let ((path (expand-file-name name root)) (ende-tools-max-browse-output-bytes cap) wire)
              (write-region "x" nil path nil 'silent)
              (let ((buffer (find-file-noselect path)))
                (with-current-buffer buffer
                  (erase-buffer) (insert "unsaved only")
                  ;; A different spelling equivalent only under the host's fold.
                  (when (equal name "BB") (setq-local buffer-file-truename (expand-file-name "jj" root))))
                (unwind-protect
                    (progn
                      (aset parent ?A ?A)
                      (set-standard-case-table host-table)
                      (ende-tools-call-async
                       (list :id "flags" :name "search_project"
                             :arguments (json-encode (list :query "x" :glob name :context_before 1)))
                       nil (lambda (value) (setq wire value))))
                  (set-standard-case-table standard)
                  (aset parent ?A ?a))
                (with-current-buffer buffer (set-buffer-modified-p nil)))
              (with-temp-buffer (ende-test--wait-for (lambda () wire)))
              (let* ((reply (json-parse-string wire :object-type 'plist)) (result (plist-get reply :result))
                     (files (plist-get result :files)))
                (should (eq (plist-get reply :ok) t))
                (should (= (plist-get result :files_inspected) (if fits 1 0)))
                (should (= (length files) (if fits 1 0)))
                (when fits
                  (when (< cap 420) (should (= (string-bytes wire) cap)))
                  (let ((file (aref files 0)))
                    (should (eq (plist-get file :visiting_buffer) t)) (should (eq (plist-get file :visiting_buffer_modified) t))
                    (should (equal (plist-get file :matches) [(:line 1 :char_offset 0 :match "x" :context "x")]))))))))))))

(ert-deftest ende-test/search-group-floor-is-independent-of-excluded-visits ()
  (ende-test--with-project (root)
    (let ((ende-tools-max-browse-output-bytes 307) (ende-project-excluded-path-patterns '("^hidden$"))
          (path (expand-file-name "hidden" root)))
      (write-region "x" nil path nil 'silent)
      (dolist (dirty '(nil t))
        (with-current-buffer (find-file-noselect path) (set-buffer-modified-p dirty))
        (should (equal (ende-test--tool-result 'search_project '(:query "x" :context_before 1) root)
                       '(:files [] :files_inspected 0 :truncated nil)))))))

(ert-deftest ende-test/search-floors-count-multibyte-literals-and-shorter-case-equivalents ()
  (ende-test--with-project (root)
    (let ((content (apply #'concat (make-list 10000 "😀😀\n")))
          (scan (symbol-function 'ende-tools--map-matching-lines)))
      (dolist (name '("aa" "ab" "ac" "ad")) (write-region content nil (expand-file-name name root) nil 'silent))
      (dolist (selector '((:query "😀😀") (:patterns ["😀😀😀" "😀😀"])))
        (dolist (ende-tools-max-browse-output-bytes '(322 323))
          (let ((args (append selector '(:context_before 1))) (attempts 0))
            (cl-letf (((symbol-function 'ende-tools--map-matching-lines)
                       (lambda (source regexp visit)
                         (funcall scan source regexp (lambda (&rest hit) (cl-incf attempts) (apply visit hit))))))
              (ende-tools--search-project args root))
            (let* ((result (ende-test--tool-result 'search_project args root)) (files (plist-get result :files))
                   (fits (= ende-tools-max-browse-output-bytes 323)))
              (should (= attempts (if fits 1 0))) (should (= (plist-get result :files_inspected) attempts))
              (should (= (length files) attempts))
              (when fits
                (should (= (ende-tools--browse-response-bytes 'search_project result) 323))
                (should (equal (plist-get (aref files 0) :matches)
                               [(:line 1 :char_offset 0 :match "😀😀" :context "😀😀")])))))))
      (write-region "ÅÅ" nil (expand-file-name "aa" root) nil 'silent)
      (let* ((case-fold-search t) (ende-tools-max-browse-output-bytes 315)
             (result (ende-test--tool-result 'search_project '(:glob "aa" :query "ÅÅ" :context_before 1) root)))
        (should (equal (plist-get (aref (plist-get result :files) 0) :matches)
                       [(:line 1 :char_offset 0 :match "ÅÅ" :context "ÅÅ")]))))))

(ert-deftest ende-test/search-skips-impossible-line-budgets-but-allows-later-hits ()
  (ende-test--with-project (root)
    (let ((ende-tools-max-browse-output-bytes 309) (scan (symbol-function 'ende-tools--map-matching-lines))
          (attempts 0))
      (write-region (apply #'concat (make-list 10000 "long x\n")) nil (expand-file-name "aa" root) nil 'silent)
      (write-region "long x\nx" nil (expand-file-name "ab" root) nil 'silent)
      (cl-letf (((symbol-function 'ende-tools--map-matching-lines)
                 (lambda (source regexp visit)
                   (funcall scan source regexp (lambda (&rest args) (cl-incf attempts) (apply visit args))))))
        (let* ((result (ende-tools--search-project '(:query "x" :context_after 1) root))
               (files (plist-get result :files)))
          (should (= (plist-get result :files_inspected) 2))
          (should (< attempts 20)) ; No two-digit line can fit, but the next file restarts at 1.
          (should (= (length files) 1)) (should (equal (plist-get (aref files 0) :path) "ab"))
          (should (equal (plist-get (aref files 0) :matches) [(:line 2 :char_offset 0 :match "x" :context "x")])))))))

(ert-deftest ende-test/worker-search-eof-and-version-follow-through-the-dispatcher ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "hit.txt" root)) (ende-project-root-directory root)
          (ende-tools-max-browse-output-bytes 512))
      (write-region "one\ntwo\n" nil path nil 'silent)
      (cl-labels ((call (name args)
                    (let ((wire (ende-test--tool-response
                                 (list :id "hit" :name name :arguments (json-encode args)) nil)))
                      (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
                      (json-parse-string wire :object-type 'plist)))
                  (group (regexp)
                    (let ((reply (call "search_project" (list :regexp regexp :glob "hit.txt"))))
                      (should (eq (plist-get reply :ok) t))
                      (aref (plist-get (plist-get reply :result) :files) 0))))
        (let* ((eof (group "\\'")) (version (plist-get eof :source_version))
               (hit (aref (plist-get eof :matches) 0))
               (args (list :path "hit.txt" :start_line (plist-get hit :line)
                           :char_offset (plist-get hit :char_offset) :expected_version version))
               (follow (call "read_file" args)))
          (should (stringp version)) (should (= (length (plist-get eof :matches)) 1))
          (should (equal hit '(:line 3 :char_offset 0 :match "")))
          (should (eq (plist-get follow :ok) t)) (should (equal (plist-get (plist-get follow :result) :content) ""))
          (should-not (plist-member (plist-get follow :result) :next_position))
          (with-current-buffer (find-file-noselect path) (insert "unsaved"))
          (let ((all (group "^")))
            (should (eq (plist-get all :visiting_buffer_modified) t))
            (should (equal (plist-get all :source_version) version))
            (should (equal (mapcar (lambda (h) (plist-get h :line)) (plist-get all :matches)) '(1 2 3)))
            (seq-doseq (h (plist-get all :matches)) (should-not (plist-member h :source_version))))
          ;; Replace the same pathname *after* the worker has captured it,
          ;; but before the host annotates and delivers this search result.
          (let ((annotate (symbol-function 'ende-tools--project-result)))
            (cl-letf (((symbol-function 'ende-tools--project-result)
                       (lambda (&rest values)
                         (let ((new (make-temp-file (expand-file-name "new-" root) nil nil "changed\n")))
                           (rename-file new path t))
                         (apply annotate values))))
              (should (equal (plist-get (group "one") :source_version) version))))
          (let ((stale (call "read_file" args)))
            (should (eq (plist-get stale :ok) :false))
            (should (string-match-p "changed" (plist-get stale :error)))))))))

(ert-deftest ende-test/giant-worker-search-hits-land-on-exact-disk-characters ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "large.txt" root))
           (prefix (apply #'concat (make-list 30000 "😀\t\\\"")))
           (ende-project-root-directory root)
           (ende-tools-max-browse-output-bytes 1400))
      (with-temp-file path (insert prefix "needle" prefix "\n" prefix "\n\tneedle later\n"))
      (with-current-buffer (find-file-noselect path) (insert "unsaved"))
      (let* ((wire (ende-test--tool-response '(:id "search" :name "search_project"
                                              :arguments "{\"query\":\"needle\",\"context_before\":1}") nil))
             (reply (json-parse-string wire :object-type 'plist))
             (file (aref (plist-get (plist-get reply :result) :files) 0))
             (hits (plist-get file :matches)) (first (aref hits 0)))
        (should (<= (string-bytes wire) ende-tools-max-browse-output-bytes))
        (should (eq (plist-get file :visiting_buffer_modified) t))
        (should (equal '(1 3) (mapcar (lambda (hit) (plist-get hit :line)) hits)))
        (should (equal '(120000 1) (mapcar (lambda (hit) (plist-get hit :char_offset)) hits)))
        (should (eq (plist-get first :partial_line) t))
        (should (= (+ (plist-get first :snippet_offset) (string-search "needle" (plist-get first :match)))
                   (length prefix)))
        (seq-doseq (hit hits)
          (should (eq (plist-get hit :context_truncated) t))
          (should (equal (plist-get (ende-test--tool-result
                                     'read_file (list :path "large.txt" :start_line (plist-get hit :line)
                                                      :char_offset (plist-get hit :char_offset) :char_count 6) root)
                                    :content) "needle")))))))

(ert-deftest ende-test/project-tools-search-requires-one-valid-search-form ()
  (let* ((root (make-temp-file "ende-tools-search-validation-" t))
         (path (expand-file-name "search.txt" root)))
    (unwind-protect
        (progn
          (with-temp-file path (insert "content\n"))
          (let ((ende-project-root-directory root))
            (dolist (arguments '(nil
                                (("query" . "one") ("regexp" . "one")
                                 ("glob" . "*.txt"))
                                (("query" . ""))
                                (("patterns" . []))
                                (("patterns" . ["ok" ""]))))
              (should-error (ende-tools--search-project arguments root)))
            (let ((none (should-error (ende-tools--search-project nil root)))
                  (multiple (should-error
                             (ende-tools--search-project
                              '(("query" . "one") ("patterns" . ["two"]))
                              root))))
              (should (string-match-p "exactly one" (error-message-string none)))
              (should (string-match-p "exactly one"
                                      (error-message-string multiple))))
            (let ((above (should-error
                          (ende-tools--search-project
                           '(("query" . "needle") ("context_before" . 21))
                           root))))
              (should (string-match-p "integer from 0 to 20"
                                      (error-message-string above))))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-read-search-and-cap-results ()
  (let* ((root (make-temp-file "ende-tools-search-project-" t))
         (first (expand-file-name "first.txt" root))
         (second (expand-file-name "second.txt" root)))
    (unwind-protect
        (progn
          (with-temp-file first
            (insert "needle one\nkeep\nneedle two\n"))
          (with-temp-file second
            (insert "needle three\n"))
          (let* ((ende-project-root-directory root)
                 (read (ende-test--tool-result
                        "read_file"
                        '(("path" . "first.txt")
                          ("start_line" . 2)
                          ("line_count" . 1))
                        root))
                 (search (ende-tools--search-project
                          '(("query" . "needle")
                            ("max_results" . 2)
                            ("context_before" . 1))
                          root)))
            (should (= (plist-get read :start_line) 2))
            (should (string= (plist-get read :content) "keep\n"))
            (should (= (cl-loop for file across (plist-get search :files)
                                sum (length (plist-get file :matches)))
                       2))
            (should (plist-get search :truncated))
            (should (plist-member
                     (elt (plist-get (elt (plist-get search :files) 0)
                                    :matches)
                          0)
                     :context))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-edit-file-writes-disk-and-preserves-buffers ()
  (dolist (state '(no-buffer clean-buffer modified-buffer))
    (ende-test--with-project (root)
      (let ((path (expand-file-name "main.el" root)) buffer)
        (with-temp-file path (insert "hello world\nkeep\n"))
        (unless (eq state 'no-buffer)
          (setq buffer (find-file-noselect path))
          (with-current-buffer buffer
            (when (eq state 'modified-buffer)
              (erase-buffer)
              (insert "unsaved buffer contents\n")
              (set-buffer-modified-p t))
            (goto-char (+ (point-min) 3))
            (narrow-to-region (point-min) (+ (point-min) 8))
            (goto-char (+ (point-min) 2))))
        (let* ((snapshot
                (and buffer
                     (with-current-buffer buffer
                       (list :text (save-restriction
                                     (widen)
                                     (buffer-substring-no-properties (point-min) (point-max)))
                             :modified (buffer-modified-p) :point (point)
                             :minimum (point-min) :maximum (point-max)
                             :undo-list buffer-undo-list))))
               (ende-project-root-directory root)
               (result (ende-test--tool-result
                        "edit_file" (list :path "main.el" :edits
                                          (list (ende-test--anchor-edit "world" "replace" "Emacs")))
                        root)))
          (should (equal (plist-get result :operation) "edit"))
          (should (equal (plist-get result :status) "applied"))
          (should (equal (plist-get result :source_kind) "file"))
          (should (equal (plist-get result :write_target) "disk_file"))
          (should (= (plist-get result :edit_count) 1))
          (should (equal (ende-test--disk-text path) "hello Emacs\nkeep\n"))
          (if buffer
              (with-current-buffer buffer
                (should (equal (save-restriction
                                 (widen)
                                 (buffer-substring-no-properties (point-min) (point-max)))
                               (plist-get snapshot :text)))
                (should (eq (buffer-modified-p) (plist-get snapshot :modified)))
                (should (= (point) (plist-get snapshot :point)))
                (should (= (point-min) (plist-get snapshot :minimum)))
                (should (= (point-max) (plist-get snapshot :maximum)))
                (should (eq buffer-undo-list (plist-get snapshot :undo-list)))
                (should (stringp (plist-get result :visiting_buffer_warning)))
                (should (eq (plist-get result :visiting_buffer_modified) (eq state 'modified-buffer)))
                (should (plist-get result :visiting_buffer))
                (when (eq state 'modified-buffer)
                  (should (string-match-p "saving.*overwrite" (plist-get result :visiting_buffer_warning)))))
            (should-not (get-file-buffer path))
            (should-not (plist-get result :visiting_buffer))
            (should-not (plist-get result :visiting_buffer_warning))))))))

(ert-deftest ende-test/project-tools-edit-file-ignores-and-preserves-reviews ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "main.el" root))
         (buffer nil)
         (review nil))
        (progn
          (with-temp-file path (insert "hello world\n"))
          (setq buffer (find-file-noselect path))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "unsaved buffer contents\n")
            (set-buffer-modified-p t)
            (setq review (ende-review-create-overlay
                          buffer 1 8 "model" "client" "unsaved")))
          (let* ((ende-project-root-directory root)
                 (ende-review-conflict-policy 'block)
                 (overlays-before
                  (with-current-buffer buffer
                    (overlays-in (point-min) (point-max))))
                 (result
                  (ende-test--tool-result
                   "edit_file"
                   (list (cons "path" "main.el")
                         (cons "edits"
                               (list (ende-test--anchor-edit
                                      "world" "replace" "Emacs"))))
                   root)))
            (should (equal (plist-get result :status) "applied"))
            (should (equal (plist-get result :source_kind) "file"))
            (with-current-buffer buffer
              (should (equal overlays-before
                             (overlays-in (point-min) (point-max))))
              (should (ende-review-overlay-p review))
              (should (string= (buffer-string)
                               "unsaved buffer contents\n")))
            (should (string= (ende-test--disk-text path)
                             "hello Emacs\n")))))))

(ert-deftest ende-test/project-tools-edit-file-preserves-encoding-and-line-endings ()
  (let* ((root (make-temp-file "ende-tools-encoding-project-" t))
         (path (expand-file-name "main.txt" root)))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "café\nkeep\n")
            (let ((coding-system-for-write 'utf-8-dos))
              (write-region (point-min) (point-max) path nil nil)))
          (let ((result
                 (ende-test--tool-result
                  "edit_file"
                  (list (cons "path" "main.txt")
                        (cons "edits"
                              (list (ende-test--anchor-edit
                                     "café" "replace" "naïve"))))
                  root)))
            (should (equal (plist-get result :source_kind) "file"))
            (should (equal (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string))
                           "naïve\nkeep\n"))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally path)
              (should (equal (buffer-string)
                             (encode-coding-string
                              "naïve\nkeep\n" 'utf-8-dos))))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-edit-file-detects-a-stale-source-before-writing ()
  (let* ((root (make-temp-file "ende-tools-direct-project-" t))
         (path (expand-file-name "main.el" root))
         (ende-project-root-directory root)
         (original (symbol-function #'ende-tools--apply-change-set-object)))
    (unwind-protect
        (progn
          (with-temp-file path (insert "original\n"))
          (cl-letf (((symbol-function #'ende-tools--apply-change-set-object)
                     (lambda (change-set)
                       (with-temp-file path (insert "changed elsewhere\n"))
                       (funcall original change-set))))
            (let ((failure
                   (ende-test--edit-file-call
                    "main.el"
                    (list (ende-test--anchor-edit
                           "original" "replace" "new"))
                    root)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "source changed"
                                      (plist-get failure :error))))
            (should (equal (ende-test--disk-text path)
                           "changed elsewhere\n"))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-edit-file-rejects-malformed-requests ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "main.txt" root))
          (edits (list (ende-test--anchor-edit "one" "replace" "two")))
          (ende-project-root-directory root))
      (with-temp-file path (insert "one"))
      (cl-flet ((reject (label request)
                  (ert-info (label)
                    (should-not (plist-get (ende-tool-call "edit_file" request root) :ok))
                    (should (equal (ende-test--disk-text path) "one")))))
        (reject "Missing path" (list :edits edits))
        (reject "Empty edits" '(:path "main.txt" :edits nil))
        (reject "Forbidden base_digest"
                (list :path "main.txt" :edits edits :base_digest (secure-hash 'sha256 "one")))
        (reject "Forbidden buffer_id"
                (list :path "main.txt" :edits edits :buffer_id (ende-project-buffer-id (find-file-noselect path))))))))

(ert-deftest ende-test/project-tools-edit-file-leaves-disk-unchanged-on-invalid-batches ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "main.txt" root)) (ende-project-root-directory root))
      (cl-flet ((reject (label original &rest edits)
                  (ert-info (label)
                    (with-temp-file path (insert original))
                    (should-not (plist-get (ende-test--edit-file-call "main.txt" edits root) :ok))
                    (should (equal (ende-test--disk-text path) original)))))
        (reject "Ambiguous anchor" "one one"
                (ende-test--anchor-edit "one" "replace" "two"))
        (reject "Missing anchor" "one"
                (ende-test--anchor-edit "missing" "replace" "two"))
        (reject "Valid first edit, missing second anchor" "one"
                (ende-test--anchor-edit "one" "replace" "two")
                (ende-test--anchor-edit "absent" "after" "!"))
        (reject "Overlapping replacements" "abcdef"
                (ende-test--anchor-edit "abc" "replace" "A")
                (ende-test--anchor-edit "bcd" "replace" "B"))
        (reject "Unknown reason field" "one"
                (ende-test--anchor-edit "one" "replace" "two" '("reason" . "unknown")))
        (reject "Explicit false all" "one"
                (ende-test--anchor-edit "one" "replace" "ONE" '("all" . :false)))
        (reject "Both occurrence and all" "one one"
                (ende-test--anchor-edit "one" "replace" "ONE" '("occurrence" . 1) '("all" . t)))
        (reject "Case mismatch" "Hello"
                (ende-test--anchor-edit "hello" "replace" "bye"))))))

(ert-deftest ende-test/project-tools-edit-file-anchor-positions-and-selection ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "main.txt" root)) (ende-project-root-directory root))
      (cl-flet ((accept (label original expected &rest edits)
                  (ert-info (label)
                    (with-temp-file path (insert original))
                    (should (plist-get (ende-test--edit-file-call "main.txt" edits root) :ok))
                    (should (equal (ende-test--disk-text path) expected)))))
        (accept "Before and after the same anchor" "hello world\n" "hello [world]\n"
                (ende-test--anchor-edit "world" "before" "[")
                (ende-test--anchor-edit "world" "after" "]"))
        (accept "Insertion adjacent to a replacement" "ab" "a!B"
                (ende-test--anchor-edit "a" "after" "!")
                (ende-test--anchor-edit "b" "replace" "B"))
        (accept "Second occurrence only" "one one" "one two"
                (ende-test--anchor-edit "one" "replace" "two" '("occurrence" . 2)))
        (accept "Delete with empty text" "remove this keep" "keep"
                (ende-test--anchor-edit "remove this " "replace" ""))
        (accept "Match later anchors against the original file" "first middle last" "first and last middle end"
                (ende-test--anchor-edit "first" "replace" "first and last")
                (ende-test--anchor-edit "last" "replace" "end")))
      (ert-info ("All occurrences count as separate edits")
        (with-temp-file path (insert "one one"))
        (let ((result (ende-test--tool-result
                       "edit_file" (list :path "main.txt" :edits
                                         (list (ende-test--anchor-edit "one" "replace" "ONE" '("all" . t))))
                       root)))
          (should (= (plist-get result :edit_count) 2))
          (should (= (plist-get result :applied_edits) 2))
          (should (equal (ende-test--disk-text path) "ONE ONE")))))))

(ert-deftest ende-test/project-tools-edit-file-honors-edit-expansion-limits ()
  (let* ((root (make-temp-file "ende-tools-edit-limits-" t))
         (path (expand-file-name "main.txt" root))
         (ende-project-root-directory root))
    (unwind-protect
        (progn
          (with-temp-file path (insert "a b"))
          (let* ((ende-tools-max-edits 1)
                 (too-many
                  (ende-test--edit-file-call
                   "main.txt"
                   (list (ende-test--anchor-edit "a" "replace" "A")
                         (ende-test--anchor-edit "b" "replace" "B"))
                   root)))
            (should-not (plist-get too-many :ok))
            (should (equal (ende-test--disk-text path)
                           "a b")))
          (with-temp-file path (insert "x x"))
          (let* ((ende-max-normalized-edits 1)
                 (expansion
                  (ende-test--edit-file-call
                   "main.txt"
                   (list (ende-test--anchor-edit
                          "x" "replace" "X" '("all" . t)))
                   root)))
            (should-not (plist-get expansion :ok))
            (should (equal (ende-test--disk-text path)
                           "x x"))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-create-directory-recurses-and-preserves-existing-contents ()
  (ende-test--with-project (root)
    (let* ((path "src/generated/data")
           (created (ende-test--tool-result 'create_directory (list :path (concat path "/")) root)))
      (should (equal (plist-get created :operation) "create"))
      (should (equal (plist-get created :source_kind) "directory"))
      (should (equal (plist-get created :status) "applied"))
      (should (equal (plist-get created :path) path))
      (should (file-directory-p (expand-file-name path root)))
      (ende-test--tool-result 'create_file '(:path "src/generated/data/item" :content "keep") root)
      (let ((repeat (ende-test--tool-result 'create_directory (list :path path) root)))
        (should (equal (plist-get repeat :status) "already_exists"))
        (should (equal (ende-test--disk-text (expand-file-name "src/generated/data/item" root)) "keep"))))))

(ert-deftest ende-test/project-tools-create-directory-preflights-every-new-directory ()
  (ende-test--with-project (root)
    (let ((config (ende-test--tool-access-config
                   root '((resource directories (include "src" "src/**" "existing/**")
                                    (exclude "src/blocked"))
                          (resource files (include "**"))
                          (tools create_directory create_file)
                          (set-tool-resources create_directory :resources directories)
                          (set-tool-resources create_file :resources files)))))
      (dolist (path '("src/blocked" "src/blocked/child" "src/credentials/child" "existing/child" "other"))
        (ert-info (path)
          (should-not (plist-get (ende-tool-call 'create_directory (list :path path) root config) :ok))
          (should-not (file-exists-p (expand-file-name (car (split-string path "/")) root)))))
      (make-directory (expand-file-name "existing" root))
      (should-not (plist-get (ende-tool-call 'create_directory '(:path "existing") root config) :ok))
      (should (plist-get (ende-tool-call 'create_directory '(:path "existing/child") root config) :ok))
      (should (file-directory-p (expand-file-name "existing/child" root))))))

(ert-deftest ende-test/project-tools-create-directory-counts-only-missing-directories ()
  (ende-test--with-project (root)
    (let ((ende-tools-max-mutation-operations 2))
      (make-directory (expand-file-name "src" root))
      (should-not (plist-get (ende-tool-call 'create_directory '(:path "src/a/b/c") root) :ok))
      (should-not (file-exists-p (expand-file-name "src/a" root)))
      (ende-test--tool-result 'create_directory '(:path "src/a/b") root)
      (should (file-directory-p (expand-file-name "src/a/b" root))))))

(ert-deftest ende-test/project-tools-create-directory-requires-authorized-absolute-paths ()
  (ende-test--with-project (root)
    (ende-test--with-project (external)
      (let* ((path (expand-file-name "allowed/nested" external))
             (config (ende-test--tool-access-config
                      root `((resource external :root ,external (include "**") (exclude "blocked"))
                             (tools create_directory)
                             (set-tool-resources create_directory :resources external)))))
        (make-symbolic-link external (expand-file-name "escape" root))
        (dolist (denied (list "escape/allowed/nested" (expand-file-name "blocked" external)))
          (should-not (plist-get (ende-tool-call 'create_directory (list :path denied) root config) :ok)))
        (should-not (file-exists-p (expand-file-name "allowed" external)))
        (should-not (file-exists-p (expand-file-name "blocked" external)))
        (let ((call (ende-tool-call 'create_directory (list :path path) root config)))
          (should (plist-get call :ok))
          (should (equal (plist-get (plist-get call :result) :path) path))
          (should (file-directory-p path)))
        ;; A grant inside a resource root does not authorize recreating that root.
        (delete-directory external t)
        (should-not (plist-get (ende-tool-call 'create_directory (list :path path) root config) :ok))
        (should-not (file-exists-p external))))))

(ert-deftest ende-test/project-tools-create-directory-stops-at-replaced-parent ()
  (ende-test--with-project (root)
    (ende-test--with-project (outside)
      (let ((parent (expand-file-name "sub" root))
            (mkdir (symbol-function #'make-directory)))
        (cl-letf (((symbol-function #'make-directory)
                   (lambda (path &optional parents)
                     (funcall mkdir path parents)
                     (when (equal path parent)
                       (delete-directory path)
                       (make-symbolic-link outside path)))))
          (should-not (plist-get (ende-tool-call 'create_directory '(:path "sub/child") root) :ok)))
        (should (file-symlink-p parent))
        (should-not (file-exists-p (expand-file-name "child" outside)))
        (should-not (gethash (ende-project-normalize-root root) ende-tools--mutation-locks))))))

(ert-deftest ende-test/project-tools-create-directory-rejects-invalid-paths-and-conflicts ()
  (ende-test--with-project (root)
    (with-temp-file (expand-file-name "file" root) (insert "intact"))
    (make-symbolic-link "missing" (expand-file-name "link" root))
    (make-symbolic-link root (expand-file-name "alias" root))
    (dolist (path (list "" "./new" "new/../other" "new//child" ".env" "file" "file/sub"
                        "link" "link/sub" "alias/" (expand-file-name "absolute" root)))
      (ert-info (path)
        (should-not (plist-get (ende-tool-call 'create_directory (list :path path) root) :ok))))
    (should-not (plist-get (ende-tool-call 'create_directory '(:path "new" :parents t) root) :ok))
    (should (equal (directory-files root nil directory-files-no-dot-files-regexp) '("alias" "file" "link")))
    (should (equal (ende-test--disk-text (expand-file-name "file" root)) "intact"))))

(ert-deftest ende-test/project-tools-create-file-applies-immediately ()
  (let* ((root (make-temp-file "ende-tools-create-project-" t))
         (directory (expand-file-name "src" root))
         (path (expand-file-name "new.el" directory))
         (ende-project-root-directory root))
    (unwind-protect
        (progn
          (make-directory directory)
          (let ((result
                 (ende-test--tool-result
                  "create_file"
                  '(("path" . "src/new.el")
                    ("content" . ";;; new.el --- sample\n(provide 'new)\n"))
                  root)))
            (should (equal (plist-get result :operation) "create"))
            (should (equal (plist-get result :status) "applied"))
            (should (equal (plist-get result :path) "src/new.el"))
            (should-not (plist-member result :change_set_id))
            (should-not (plist-member result :content))
            (should (equal (ende-test--disk-text path)
                           ";;; new.el --- sample\n(provide 'new)\n")))
          (let* ((result
                  (ende-test--tool-result
                   "create_file"
                   '(("path" . "src/empty.el") ("content" . ""))
                   root))
                 (empty-path (expand-file-name "empty.el" directory)))
            (should (equal (plist-get result :status) "applied"))
            (should (file-exists-p empty-path))
            (should (= (file-attribute-size (file-attributes empty-path)) 0))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-create-file-refuses-existing-target ()
  (let* ((root (make-temp-file "ende-tools-create-direct-" t))
         (existing (expand-file-name "existing.el" root))
         (new (expand-file-name "new.el" root))
         (ende-project-root-directory root))
    (unwind-protect
        (progn
          (with-temp-file existing (insert "original"))
          (let ((failure
                 (ende-test--create-file-call "existing.el" "overwrite" root)))
            (should-not (plist-get failure :ok))
            (should (string-match-p "already exists; use edit_file"
                                    (plist-get failure :error)))
            (should (equal (with-temp-buffer
                             (insert-file-contents existing)
                             (buffer-string))
                           "original")))
          (let ((result (ende-test--tool-result
                         "create_file"
                         '(("path" . "new.el") ("content" . "created\n"))
                         root)))
            (should (equal (plist-get result :operation) "create"))
            (should (equal (plist-get result :status) "applied"))
            (should-not (plist-member result :change_set_id))
            (should (equal (with-temp-buffer
                             (insert-file-contents new)
                             (buffer-string))
                           "created\n"))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-elisp-mutation-rejects-structural-regressions ()
  (let* ((root (make-temp-file "ende-tools-elisp-validation-" t))
         (source (expand-file-name "source.el" root))
         (created (expand-file-name "created.el" root))
         (ende-project-root-directory root))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";; valid source\n(setq value 1)\n"))
          (let ((original (ende-tools--literal-file-bytes source))
                (directory-before (directory-files root nil nil t)))
            (let ((failure
                   (ende-test--edit-file-call
                    "source.el"
                    (list (ende-test--anchor-edit "1" "replace" "("))
                    root)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "Invalid Emacs Lisp"
                                      (plist-get failure :error)))
              (should (string-match-p "Mutation rejected"
                                      (plist-get failure :error)))
              (should (equal (ende-tools--literal-file-bytes source)
                             original))
              (should (equal (directory-files root nil nil t)
                             directory-before)))
            (should
             (plist-get
              (ende-test--edit-file-call
               "source.el"
               (list (ende-test--anchor-edit "1" "replace" "2"))
               root)
              :ok)))
          (let ((failure
                 (ende-test--create-file-call
                  "created.el" "(setq value 1\n" root)))
            (should-not (plist-get failure :ok))
            (should-not (file-exists-p created)))
          (should
           (plist-get
            (ende-test--create-file-call
             "created.el" ";; created\n(setq value 1)\n" root)
            :ok))
          (should (file-exists-p created)))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-elisp-mutation-allows-repair ()
  (let* ((root (make-temp-file "ende-tools-elisp-repair-" t))
         (path (expand-file-name "broken.el" root)))
    (unwind-protect
        (progn
          (with-temp-file path (insert "(setq value 1\n"))
          ;; An intermediate edit may still be structurally invalid.
          (should
           (plist-get
            (ende-test--edit-file-call
             "broken.el"
             (list (ende-test--anchor-edit "1" "replace" "2"))
             root)
            :ok))
          (should
           (plist-get
            (ende-test--edit-file-call
             "broken.el"
             (list (ende-test--anchor-edit "2\n" "replace" "2)\n"))
             root)
            :ok))
          (should (null (ende-tools--elisp-syntax-error
                         (ende-test--disk-text path))))
          (should (equal (ende-test--disk-text path)
                         "(setq value 2)\n")))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/file-tools-mutate-authorized-external-files ()
  (let* ((root (make-temp-file "ende-tools-mutation-project-" t))
         (external-root (make-temp-file "ende-tools-mutation-external-" t))
         (allowed-directory (expand-file-name "allowed" external-root))
         (blocked-directory (expand-file-name "blocked" external-root))
         (path (expand-file-name "allowed/new.txt" external-root))
         (blocked-path (expand-file-name "blocked/no.txt" external-root)))
    (unwind-protect
        (ende-test--with-private-trash
          (make-directory allowed-directory t)
          (make-directory blocked-directory t)
          (let* ((configuration
                  (ende-test--tool-access-config
                   root
                   `((resource external :root ,external-root
                               (include "allowed/**"))
                     (tools read_file file_info edit_file create_file delete_file)
                     (set-tool-resources read_file file_info edit_file create_file
                                         delete_file :resources external))))
                 (created (ende-tool-call
                           'create_file
                           (list :path path :content "first version\n")
                           root configuration)))
            (should (plist-get created :ok))
            (should (equal (plist-get (plist-get created :result) :path)
                           path))
            (let ((read (ende-tool-call 'read_file (list :path path)
                                        root configuration)))
              (should (plist-get read :ok))
              (should (equal (plist-get (plist-get read :result) :content)
                             "first version\n")))
            (let ((edited
                   (ende-tool-call
                    'edit_file
                    (list :path path
                          :edits (list (ende-test--anchor-edit
                                        "first version" "replace" "second version")))
                    root configuration)))
              (should (plist-get edited :ok))
              (should (equal (plist-get (plist-get edited :result) :path)
                             path)))
            (let ((deleted (ende-tool-call 'delete_file (list :path path)
                                           root configuration)))
              (should (plist-get deleted :ok))
              (should (equal (plist-get (plist-get deleted :result) :path)
                             path))
              (should-not (file-exists-p path)))
            (let ((denied (ende-tool-call
                           'create_file
                           (list :path blocked-path :content "not allowed")
                           root configuration)))
              (should-not (plist-get denied :ok))
              (should-not (file-exists-p blocked-path)))))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (file-directory-p external-root)
        (delete-directory external-root t)))))

(ert-deftest ende-test/file-tools-reject-external-symlink-escape ()
  (let* ((root (make-temp-file "ende-tools-symlink-project-" t))
         (external-root (make-temp-file "ende-tools-symlink-external-" t))
         (outside-root (make-temp-file "ende-tools-symlink-outside-" t))
         (allowed-directory (expand-file-name "allowed" external-root))
         (link (expand-file-name "allowed/escape" external-root))
         (outside-file (expand-file-name "secret.txt" outside-root)))
    (unwind-protect
        (progn
          (make-directory allowed-directory t)
          (with-temp-file outside-file (insert "secret\n"))
          (make-symbolic-link outside-root link)
          (let* ((configuration
                  (ende-test--tool-access-config
                   root
                   `((resource external :root ,external-root
                               (include "allowed/**"))
                     (tools read_file)
                     (set-tool-resources read_file :resources external))))
                 (escaped
                  (ende-tool-call
                   'read_file
                   (list :path (expand-file-name "secret.txt" link))
                   root configuration)))
            (should-not (plist-get escaped :ok))
            (should (file-exists-p outside-file))))
      (dolist (directory (list root external-root outside-root))
        (when (file-directory-p directory)
          (delete-directory directory t))))))

(ert-deftest ende-test/project-tools-create-file-is-exclusive-at-write-time ()
  (let* ((root (make-temp-file "ende-tools-create-race-" t))
         (path (expand-file-name "race.el" root))
         (ende-project-root-directory root)
         (original (symbol-function #'ende-tools--write-new-file)))
    (unwind-protect
        (cl-letf (((symbol-function #'ende-tools--write-new-file)
                   (lambda (content target)
                     (with-temp-file target (insert "won the race"))
                     (funcall original content target))))
          (let ((failure
                 (ende-test--create-file-call "race.el" "proposal" root)))
            (should-not (plist-get failure :ok)))
          (should (equal (ende-test--disk-text path)
                         "won the race")))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-create-file-validates-path-and-symlinks ()
  (let* ((root (make-temp-file "ende-tools-create-paths-" t))
         (outside (make-temp-file "ende-tools-create-outside-" t))
         (link (expand-file-name "dangling-link" root))
         (absolute (expand-file-name "absolute-target" root))
         (ende-project-root-directory root))
    (unwind-protect
        (progn
          (make-symbolic-link "missing-target" link)
          (make-symbolic-link outside (expand-file-name "outside-dir" root))
          (dolist (path (list "missing-dir/new.el"
                              "../outside.el"
                              "outside-dir/escaped.el"
                              absolute
                              ".env"
                              "dangling-link"))
            (should-not (plist-get
                         (ende-test--create-file-call path "content" root)
                         :ok)))
          (should (file-symlink-p link))
          (should-not (file-exists-p (expand-file-name "missing-dir" root)))
          (should-not (file-exists-p absolute)))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (file-directory-p outside)
        (delete-directory outside t)))))

(ert-deftest ende-test/project-tools-delete-file-checks-digest-and-buffer-state ()
  (let ((outside (make-temp-file "ende-tools-delete-outside-")))
    (unwind-protect
        (ende-test--with-project (root)
          (let ((path (expand-file-name "src/main.el" root))
                (link (expand-file-name "src/link.el" root)) buffer)
            (make-directory (file-name-directory path))
            (let ((coding-system-for-write 'utf-8-dos))
              (with-temp-file path (insert "disk café\n")))
            (make-symbolic-link outside link)
            (let* ((raw-digest (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally path)
                                 (secure-hash 'sha256 (buffer-string))))
                   ;; Hash the decoded buffer in a different coding than the disk file.
                   (coding-system-for-write 'utf-16)
                   (info (ende-test--tool-result
                          "file_info" '(:path "src/main.el" :include_content_metadata t) root))
                   (public-digest (plist-get info :digest))
                   (ende-project-max-file-bytes 1)
                   (ende-tools-max-prepared-bytes 1))
              (should-not (equal raw-digest public-digest))
              (let ((rejected (ende-tool-call
                               "delete_file" (list :path "src/main.el" :expected_digest raw-digest) root)))
                (should-not (plist-get rejected :ok))
                (should (string-match-p "expected_digest does not match" (plist-get rejected :error))))
              (should (file-exists-p path))
              (should (string-match-p "symlink" (plist-get (ende-tool-call "delete_file" '(:path "src/link.el") root)
                                                           :error)))
              (dolist (bad-path (list "../outside" path "src/../src/main.el" "src/" "src"))
                (should-not (plist-get (ende-tool-call "delete_file" (list :path bad-path) root) :ok)))
              (setq buffer (find-file-noselect path))
              (let ((deleted (ende-tool-call
                              "delete_file" (list :path "src/main.el" :expected_digest public-digest) root)))
                (should (plist-get deleted :ok))
                (let ((result (plist-get deleted :result)))
                  (should (equal (plist-get result :operation) "delete"))
                  (should (equal (plist-get result :status) "applied"))
                  (should (equal (plist-get result :path) "src/main.el"))
                  (should (plist-get result :visiting_buffer))
                  (should (= (plist-get result :visiting_buffer_count) 1))
                  (should (string-match-p "recreate" (plist-get result :visiting_buffer_warning))))
                (should-not (file-exists-p path))
                (should (buffer-live-p buffer))
                (with-current-buffer buffer
                  (should (equal (buffer-string) "disk café\n"))
                  (should-not (buffer-modified-p)))))
            (with-current-buffer buffer
              (erase-buffer)
              (insert "unsaved text\n")
              (set-buffer-modified-p t))
            (with-temp-file path (insert "disk source\n"))
            (let ((failure (ende-tool-call "delete_file" '(("path" . "src/main.el")) root)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "unsaved visiting buffer" (plist-get failure :error)))
              (should (file-exists-p path))
              (with-current-buffer buffer
                (should (equal (buffer-string) "unsaved text\n"))
                (should (buffer-modified-p))))))
      (when (file-exists-p outside)
        (delete-file outside)))))

(ert-deftest ende-test/project-tools-delete-trashes-large-binaries-without-reading ()
  (ende-test--with-project (root)
    (let* ((path (expand-file-name "render.wav" root))
           (trashed (expand-file-name "render.wav" trash-directory))
           (coding-system-for-write 'binary)
           (end (* 32 1024 1024)))
      (write-region "RIFF\0" nil path nil 'silent)
      (write-region "x" nil path end 'silent)
      (cl-letf (((symbol-function 'insert-file-contents)
                 (lambda (&rest _) (ert-fail "Deletion read file contents")))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _) (ert-fail "Deletion read file bytes")))
                ((symbol-function 'ende-tools--write-change-set-recovery)
                 (lambda (&rest _) (ert-fail "Deletion prepared a recovery copy"))))
        (should (plist-get (ende-tool-call 'delete_file '(:path "render.wav") root) :ok)))
      (should-not (file-exists-p path))
      (should (= (file-attribute-size (file-attributes trashed)) (1+ end))))))

(ert-deftest ende-test/project-tools-delete-rechecks-file-identity ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "target" root))
          (replacement (expand-file-name "replacement" root))
          (commit (symbol-function 'ende-tools--commit-change-set)))
      (with-temp-file path (insert "old"))
      (with-temp-file replacement (insert "new"))
      (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                 (lambda (change-set)
                   (rename-file replacement path t)
                   (funcall commit change-set))))
        (let ((failure (ende-tool-call 'delete_file '(:path "target") root)))
          (should-not (plist-get failure :ok))
          (should (string-match-p "source changed" (plist-get failure :error)))))
      (should (equal (ende-test--disk-text path) "new"))
      (should-not (directory-files trash-directory nil directory-files-no-dot-files-regexp)))))

(ert-deftest ende-test/project-tools-delete-preserves-existing-trash-entry ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "discard.txt" root))
          (existing (expand-file-name "discard.txt" trash-directory))
          (delete-by-moving-to-trash nil))
      (with-temp-file existing (insert "already trashed\n"))
      (with-temp-file path (insert "trash me\n"))
      (should (plist-get (ende-tool-call 'delete_file '(:path "discard.txt") root) :ok))
      (should-not (file-exists-p path))
      (should (equal (ende-test--disk-text existing) "already trashed\n"))
      (let* ((entries (directory-files trash-directory t directory-files-no-dot-files-regexp))
             (others (delete existing entries)))
        (should (length= others 1))
        (should (equal (ende-test--disk-text (car others)) "trash me\n"))))))

(ert-deftest ende-test/project-tools-delete-has-no-fallback-on-trash-error ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "discard.txt" root))
          (delete-by-moving-to-trash nil)
          (calls 0))
      (with-temp-file path (insert "keep me\n"))
      (cl-letf (((symbol-function 'move-file-to-trash)
                 (lambda (_path) (cl-incf calls) (error "trash backend failed"))))
        (let ((failure (ende-tool-call 'delete_file '(:path "discard.txt") root)))
          (should-not (plist-get failure :ok))
          (should (string-match-p "trash backend failed" (plist-get failure :error)))
          (should (= calls 1))
          (should (equal (ende-test--disk-text path) "keep me\n")))))))

(ert-deftest ende-test/project-tools-apply-patch-rolls-back-on-trash-error ()
  (ende-test--with-project (root)
    (let ((first (expand-file-name "first.txt" root))
          (second (expand-file-name "second.txt" root))
          (delete-by-moving-to-trash nil)
          (trash (symbol-function 'move-file-to-trash))
          (patch (concat "*** Begin Patch\n"
                         "*** Delete File: first.txt\n"
                         "*** Delete File: second.txt\n"
                         "*** End Patch\n")))
      (with-temp-file first (insert "first\n"))
      (with-temp-file second (insert "second\n"))
      (cl-letf (((symbol-function 'move-file-to-trash)
                 (lambda (path)
                   (if (file-equal-p path second) (error "trash backend failed")
                     (funcall trash path)))))
        (let ((failure (ende-test--apply-patch-call patch root)))
          (should-not (plist-get failure :ok))
          (should (string-match-p "trash backend failed" (plist-get failure :error)))
          (should (equal (mapcar (lambda (entry) (plist-get entry :status))
                                 (plist-get failure :recovery))
                         '("not_applied" "restored")))))
      (should (equal (ende-test--disk-text first) "first\n"))
      (should (equal (ende-test--disk-text second) "second\n")))))

(ert-deftest ende-test/project-tools-apply-patch-commits-mixed-disk-operations ()
  (ende-test--with-project (root)
    (let ((source (expand-file-name "src/main.txt" root))
          (added (expand-file-name "src/new.txt" root))
          (deleted (expand-file-name "tmp/old.txt" root))
          (delete-by-moving-to-trash nil)
          (patch (concat "*** Begin Patch\n"
                         "*** Add File: src/new.txt\n+new text\n"
                         "*** Update File: src/main.txt\n@@\n before\n-old\n+updated\n"
                         "*** Delete File: tmp/old.txt\n"
                         "*** End Patch\n")))
      (make-directory (file-name-directory source) t)
      (make-directory (file-name-directory deleted) t)
      (with-temp-buffer
        (insert "before\nold\n")
        (let ((coding-system-for-write 'utf-8-dos))
          (write-region (point-min) (point-max) source nil 'silent)))
      (set-file-modes source #o640)
      (with-temp-file deleted (insert "discard\n"))
      (let* ((buffer (find-file-noselect source))
             (result (ende-test--apply-patch-call patch root)))
        (should (plist-get result :ok))
        (let ((files (plist-get (plist-get result :result) :files)))
          (should (vectorp files))
          (should (= (length files) 3))
          (should (equal (mapcar (lambda (file) (plist-get file :operation)) files)
                         '("add" "update" "delete")))
          (should (equal (mapcar (lambda (file) (plist-get file :status)) files)
                         '("applied" "applied" "applied")))
          (should (plist-get (aref files 1) :visiting_buffer_warning)))
        (should (equal (ende-test--disk-text added) "new text\n"))
        (should (equal (ende-test--disk-text source) "before\nupdated\n"))
        (should (= (logand (file-modes source) #o777) #o640))
        (should-not (file-exists-p deleted))
        (should (equal (ende-test--disk-text (expand-file-name "old.txt" trash-directory))
                       "discard\n"))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally source)
          (should (equal (buffer-string) (encode-coding-string "before\nupdated\n" 'utf-8-dos))))
        (with-current-buffer buffer
          (should (equal (buffer-string) "before\nold\n"))
          (should-not (buffer-modified-p)))))))

(ert-deftest ende-test/file-tools-waiting-writes-cancel-and-revalidate-across-roots ()
  (let* ((root (make-temp-file "ende-tools-wait-" t))
         (external (make-temp-file "ende-tools-external-" t))
         (path (expand-file-name "target" external))
         (config (ende-test--tool-access-config
                  root `((resource external :root ,external (include "**"))
                         (tools edit_file)
                         (set-tool-resources edit_file :resources external))))
         (reader (ende-tools--reservation-create :shared t))
         cancel replies)
    (unwind-protect
        (progn
          (with-temp-file path (insert "anchor"))
          (ende-tools--reserve-mutation-roots (list (ende-project-normalize-root external)) reader)
          (dolist (name '(cancel first stale))
            (let* ((id name)
                   (ende-tools--register-cancellation-function
                    (and (eq id 'cancel) (lambda (fn) (setq cancel fn)))))
              (ende-tool-call-async
               'edit_file (list :path path :edits (list (ende-test--anchor-edit
                                                        "anchor" "after" (symbol-name id))))
               root config (lambda (reply) (push (cons id reply) replies)))))
          (should-not replies)
          ;; The project queue cannot bypass a writer waiting on the other root.
          (should-not (plist-get (ende-tool-call 'create_file '(:path "file" :content "") root) :ok))
          (ende-tools--release-mutation-roots reader)
          ;; Cancel after admission but before the scheduled commit runs.
          (funcall cancel)
          (should-not cancel)
          (ende-test--wait-for (lambda () (= (length replies) 3)) :timeout 2)
          (should (string-match-p "cancelled" (plist-get (alist-get 'cancel replies) :error)))
          (should (plist-get (alist-get 'first replies) :ok))
          (should (string-match-p "source changed" (plist-get (alist-get 'stale replies) :error)))
          (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string)) "anchorfirst"))
          (dolist (dir (list root external))
            (should-not (gethash (ende-project-normalize-root dir) ende-tools--mutation-locks))))
      (ende-tools--release-mutation-roots reader)
      (delete-directory root t)
      (delete-directory external t))))

(ert-deftest ende-test/file-tools-apply-patch-mixes-project-and-external-targets ()
  (let* ((root (make-temp-file "ende-tools-patch-project-root-" t))
         (external-root (make-temp-file "ende-tools-patch-external-root-" t))
         (project-file (expand-file-name "src/main.txt" root))
         (external-file (expand-file-name "emacs/init.el" external-root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory project-file) t)
          (make-directory (file-name-directory external-file) t)
          (with-temp-file project-file (insert "project before\nold\n"))
          (with-temp-file external-file (insert "external before\nold\n"))
          (let* ((configuration
                  (ende-test--tool-access-config
                   root
                   `((resource project (include "src/**"))
                     (resource dotfiles :root ,external-root
                               (include "emacs/**"))
                     (tools apply_patch)
                     (set-tool-resources apply_patch :resources project dotfiles))))
                 (patch
                  (concat "*** Begin Patch\n"
                          "*** Update File: src/main.txt\n"
                          "@@\n project before\n-old\n+project updated\n"
                          "*** Update File: " external-file "\n"
                          "@@\n external before\n-old\n+external updated\n"
                          "*** End Patch\n"))
                 (result (ende-test--apply-patch-call
                          patch root configuration))
                 (entries (append
                           (plist-get (plist-get result :result) :files)
                           nil)))
            (should (plist-get result :ok))
            (should (equal (mapcar (lambda (entry) (plist-get entry :path))
                                   entries)
                           (list "src/main.txt" external-file)))
            (should (equal (with-temp-buffer
                             (insert-file-contents project-file)
                             (buffer-string))
                           "project before\nproject updated\n"))
            (should (equal (with-temp-buffer
                             (insert-file-contents external-file)
                             (buffer-string))
                           "external before\nexternal updated\n")))
          ;; A project-only patch grant rejects the external operation before
          ;; committing even the authorized project operation in the batch.
          (let* ((project-only
                  (ende-test--tool-access-config
                   root
                   `((resource project (include "src/**"))
                     (tools apply_patch)
                     (set-tool-resources apply_patch :resources project))))
                 (denied-patch
                  (concat "*** Begin Patch\n"
                          "*** Update File: src/main.txt\n"
                          "@@\n project before\n-project updated\n+should stay\n"
                          "*** Update File: " external-file "\n"
                          "@@\n external before\n-external updated\n+should stay\n"
                          "*** End Patch\n"))
                 (denied (ende-test--apply-patch-call
                          denied-patch root project-only)))
            (should-not (plist-get denied :ok))
            (should (equal (with-temp-buffer
                             (insert-file-contents project-file)
                             (buffer-string))
                           "project before\nproject updated\n"))
            (should (equal (with-temp-buffer
                             (insert-file-contents external-file)
                             (buffer-string))
                           "external before\nexternal updated\n"))))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (file-directory-p external-root)
        (delete-directory external-root t)))))

(ert-deftest ende-test/project-tools-apply-patch-preflight-leaves-files-alone ()
  (ende-test--with-project (root)
    (let ((path (expand-file-name "main.txt" root)))
      (with-temp-file path (insert "first\nsecond\n"))
      (let ((buffer (find-file-noselect path)))
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "unsaved\n")
          (set-buffer-modified-p t))
        (let* ((dirty-patch (concat "*** Begin Patch\n"
                                    "*** Add File: new.txt\n+never written\n"
                                    "*** Update File: main.txt\n@@\n first\n-second\n+changed\n"
                                    "*** End Patch\n"))
               (failure (ende-test--apply-patch-call dirty-patch root)))
          (should-not (plist-get failure :ok))
          (should (string-match-p "unsaved visiting buffer" (plist-get failure :error)))
          (should-not (file-exists-p (expand-file-name "new.txt" root)))
          (should (equal (ende-test--disk-text path) "first\nsecond\n"))
          (with-current-buffer buffer
            (should (string-suffix-p "unsaved\n" (buffer-string)))
            (should (buffer-modified-p))
            (set-buffer-modified-p nil))))
      (dolist (patch '("*** Begin Patch\n*** Update File: main.txt\n@@\n -absent\n+bad\n*** End Patch"
                       "*** Begin Patch\n*** Add File: main.txt\n+overwrite\n*** End Patch"))
        (let ((before (ende-test--disk-text path)))
          (should-not (plist-get (ende-test--apply-patch-call patch root) :ok))
          (should (equal (ende-test--disk-text path) before))))
      (with-temp-file path (insert "first\nfirst\n"))
      (let* ((ambiguous (concat "*** Begin Patch\n*** Update File: main.txt\n"
                                "@@\n first\n+insert\n*** End Patch\n"))
             (failure (ende-test--apply-patch-call ambiguous root)))
        (should-not (plist-get failure :ok))
        (should (string-match-p "ambiguous" (plist-get failure :error)))
        (should (equal (ende-test--disk-text path) "first\nfirst\n"))))))

(ert-deftest ende-test/project-tools-apply-patch-validates-elisp-atomically ()
  (let* ((root (make-temp-file "ende-tools-patch-elisp-" t))
         (ordinary (expand-file-name "ordinary.txt" root))
         (source (expand-file-name "source.el" root))
         (invalid-patch
          (concat "*** Begin Patch\n"
                  "*** Update File: ordinary.txt\n"
                  "@@\n before\n-old\n+changed\n"
                  "*** Update File: source.el\n"
                  "@@\n ;; source\n-(setq value 1)\n+(setq value 2\n"
                  "*** End Patch\n"))
         (valid-patch
          (concat "*** Begin Patch\n"
                  "*** Update File: ordinary.txt\n"
                  "@@\n before\n-old\n+changed\n"
                  "*** Update File: source.el\n"
                  "@@\n ;; source\n-(setq value 1)\n+(setq value 2)\n"
                  "*** End Patch\n")))
    (unwind-protect
        (progn
          (with-temp-file ordinary (insert "before\nold\n"))
          (with-temp-file source (insert ";; source\n(setq value 1)\n"))
          (let ((ordinary-before (ende-tools--literal-file-bytes ordinary))
                (source-before (ende-tools--literal-file-bytes source))
                (directory-before (directory-files root nil nil t)))
            (let ((failure (ende-test--apply-patch-call invalid-patch root)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "Invalid Emacs Lisp"
                                      (plist-get failure :error)))
              (should (equal (ende-tools--literal-file-bytes ordinary)
                             ordinary-before))
              (should (equal (ende-tools--literal-file-bytes source)
                             source-before))
              (should (equal (directory-files root nil nil t)
                             directory-before))))
          (should (plist-get
                   (ende-test--apply-patch-call valid-patch root)
                   :ok))
          (should (equal (with-temp-buffer
                           (insert-file-contents ordinary)
                           (buffer-string))
                         "before\nchanged\n"))
          (should (equal (with-temp-buffer
                           (insert-file-contents source)
                           (buffer-string))
                         ";; source\n(setq value 2)\n")))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/patch-preparation-stops-at-budget-and-cleans-failed-staging ()
  (ende-test--with-project (root)
    (let* ((first (expand-file-name "first.txt" root))
           (second (expand-file-name "second.txt" root))
           (patch (concat "*** Begin Patch\n"
                          "*** Update File: first.txt\n@@\n-old\n+new\n"
                          "*** Update File: second.txt\n@@\n-old\n+new\n"
                          "*** End Patch"))
           (read (symbol-function 'ende-tools--literal-file-bytes))
           (modes (symbol-function 'set-file-modes)))
      (dolist (file (list first second)) (with-temp-file file (insert "old\n")))
      (dolist (ende-tools-max-prepared-bytes '(7 11))
        (cl-letf (((symbol-function 'ende-tools--literal-file-bytes)
                   (lambda (path)
                     (should-not (equal path second))
                     (funcall read path))))
          (let ((result (ende-test--apply-patch-call patch root)))
            (should-not (plist-get result :ok))
            (should (string-match-p "prepared-data limit" (plist-get result :error))))))
      (cl-letf (((symbol-function 'set-file-modes)
                 (lambda (path mode &rest args)
                   (if (string-prefix-p ".ende-stage-" (file-name-nondirectory path))
                       (error "injected staging failure")
                     (apply modes path mode args)))))
        (should-not (plist-get (ende-test--apply-patch-call patch root) :ok)))
      (should-not (directory-files root nil "\\`\\.ende-"))
      (should-not (gethash (file-name-as-directory root) ende-tools--mutation-locks))
      (dolist (file (list first second))
        (should (equal (ende-test--disk-text file) "old\n"))))))

(ert-deftest ende-test/project-tools-apply-patch-rolls-back-failed-commit ()
  (let* ((root (make-temp-file "ende-tools-patch-rollback-" t))
         (first (expand-file-name "first.txt" root))
         (second (expand-file-name "second.txt" root))
         (patch (concat "*** Begin Patch\n"
                        "*** Update File: first.txt\n@@\n before\n-old\n+new\n"
                        "*** Update File: second.txt\n@@\n before\n-old\n+new\n"
                        "*** End Patch\n"))
         (commit (symbol-function #'ende-tools--commit-change-set))
         (count 0))
    (unwind-protect
        (progn
          (with-temp-file first (insert "before\nold\n"))
          (with-temp-file second (insert "before\nold\n"))
          (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                     (lambda (change-set)
                       (prog1 (funcall commit change-set)
                         (cl-incf count)
                         (when (= count 1)
                           (error "injected commit failure"))))))
            (let* ((failure (ende-test--apply-patch-call patch root))
                   (report (plist-get failure :recovery)))
              (should-not (plist-get failure :ok))
              (should (string-match-p "injected commit failure"
                                      (plist-get failure :error)))
              (should (vectorp report))
              (should (= (length report) 2))
              (let ((first-report
                     (cl-find-if (lambda (entry)
                                   (equal (plist-get entry :path) "first.txt"))
                                 (append report nil)))
                    (second-report
                     (cl-find-if (lambda (entry)
                                   (equal (plist-get entry :path) "second.txt"))
                                 (append report nil))))
                (should (equal (plist-get first-report :status) "restored"))
                (should (equal (plist-get second-report :status)
                               "not_applied")))
              (should-not (directory-files root nil "\\`\\.ende-"))
              (dolist (path (list first second))
                (should (equal (ende-test--disk-text path)
                               "before\nold\n"))))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest ende-test/project-tools-apply-patch-retains-recovery-on-rollback-read-error ()
  (dolist (fault '(target recovery))
    (ert-info ((format "Failed rollback read: %s" fault))
      (ende-test--with-project (root)
        (let* ((first (expand-file-name "first.txt" root))
               (second (expand-file-name "second.txt" root))
               (patch (concat "*** Begin Patch\n"
                              "*** Update File: first.txt\n@@\n-old\n+new\n"
                              "*** Update File: second.txt\n@@\n-old\n+new\n"
                              "*** End Patch\n"))
               (commit (symbol-function 'ende-tools--commit-change-set))
               (read-bytes (symbol-function 'ende-tools--literal-file-bytes))
               (reason (format "injected %s read failure" fault))
               fail-path)
          (with-temp-file first (insert "first\nold\n"))
          (with-temp-file second (insert "second\nold\n"))
          (let* ((failure
                  (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                             (lambda (change-set)
                               (funcall commit change-set)
                               (when (equal (ende-change-set-path change-set) "second.txt")
                                 (setq fail-path
                                       (if (eq fault 'target)
                                           (ende-change-set-absolute-path change-set)
                                         (ende-change-set-recovery-path change-set)))
                                 (error "injected commit failure"))))
                            ((symbol-function 'ende-tools--literal-file-bytes)
                             (lambda (path)
                               (if (equal path fail-path) (error "%s" reason)
                                 (funcall read-bytes path)))))
                    (ende-test--apply-patch-call patch root)))
                 (report (plist-get failure :recovery))
                 (entry (elt report 0))
                 (backup (plist-get entry :recovery_file)))
            (should-not (plist-get failure :ok))
            (should (string-match-p "injected commit failure" (plist-get failure :error)))
            (should (equal (mapcar (lambda (row) (plist-get row :path)) report)
                           '("second.txt" "first.txt")))
            (should (equal (plist-get entry :status) "recovery_needed"))
            (should (equal (plist-get entry :recovery_error) reason))
            (should (equal (directory-files root nil "\\`\\.ende-") (list backup)))
            (should (equal (funcall read-bytes (expand-file-name backup root)) "second\nold\n"))
            (should (equal (funcall read-bytes second) "second\nnew\n"))
            (should (equal (plist-get (elt report 1) :status) "restored"))
            (should (equal (funcall read-bytes first) "first\nold\n"))))))))

(ert-deftest ende-test/project-tools-apply-patch-retains-unsafe-recovery ()
  (let* ((root (make-temp-file "ende-tools-patch-recovery-" t))
         (path (expand-file-name "source.txt" root))
         (patch (concat "*** Begin Patch\n*** Update File: source.txt\n"
                        "@@\n before\n-old\n+patched\n*** End Patch\n"))
         (commit (symbol-function #'ende-tools--commit-change-set))
         (recovery nil))
    (unwind-protect
        (progn
          (with-temp-file path (insert "before\nold\n"))
          (cl-letf (((symbol-function 'ende-tools--commit-change-set)
                     (lambda (change-set)
                       (prog1 (funcall commit change-set)
                         (with-temp-file path (insert "concurrent edit\n"))
                         (error "fail after concurrent change")))))
            (let* ((failure (ende-test--apply-patch-call patch root))
                   (report (plist-get failure :recovery))
                   (entry (aref report 0)))
              (should-not (plist-get failure :ok))
              (should (equal (plist-get entry :status)
                             "concurrent_change_preserved"))
              (setq recovery (expand-file-name
                              (plist-get entry :recovery_file) root))
              (should (file-exists-p recovery))
              (should (= (logand (file-modes recovery) #o777) #o600))
              (should (equal (with-temp-buffer
                               (insert-file-contents recovery)
                               (buffer-string))
                             "before\nold\n"))
              (should (equal (ende-test--disk-text path)
                             "concurrent edit\n")))))
      (when (and recovery (file-exists-p recovery))
        (delete-file recovery))
      (when (file-directory-p root)
        (delete-directory root t)))))

(provide 'ende-tools-test)

;;; ende-tools-test.el ends here
