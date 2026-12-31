;;; ende-skills-test.el --- Project-local skill tests -*- lexical-binding: t; -*-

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

;; Exercise discovery with resolved Org policies, not synthetic grants.

;;; Code:

(require 'ende-chat-test-helpers)
(require 'ende-skills)

(defun ende-test--write-skill (root directory contents)
  (let ((path (expand-file-name (concat ".agents/skills/" directory "/SKILL.md") root)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert contents))))

(ert-deftest ende-test/skills-require-both-project-listing-and-reading ()
  (ende-test--with-project (root)
    (dolist (dir '("shared" "unlisted" "unreadable"))
      (ende-test--write-skill
       root dir (concat "---\nmetadata:\n  name: nested\n  short-description: Review changes\n"
                        "allowed-tools: [read_file]\ndescription: >-\n  Review\n  changes.\n---\nBody.\n")))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block
               `((root ,root) (tools list_project_files read_file)
                 (resource listed (include "*") (exclude "*/unlisted/*"))
                 (resource readable :root ,root (include "*") (exclude "*/unreadable/*"))
                 (set-tool-resources list_project_files :resources listed)
                 (set-tool-resources read_file :resources readable)))
              "* Default\n* Enabled\n" (ende-test--chat-config-block '((skills t)))
              "** Inherited\n** Off\n" (ende-test--chat-config-block '((skills nil)))
              "** Inactive\n" (ende-test--chat-config-block '((clear-tools read_file)))
              "** Fixed listing\n" (ende-test--chat-config-block
                                    '((set-tool-resources list_project_files :resources readable))))
      (let* ((doc (ende-chat--build-document))
             (enabled (ende-test--chat-config-at doc "Inherited"))
             (entry '(:name "shared" :description "Review changes."
                      :path ".agents/skills/shared/SKILL.md")))
        (should (equal (ende-skills-catalog enabled) (list entry)))
        (should (equal (ende-skills-read entry enabled) "Body.\n"))
        (dolist (scope '("Default" "Off" "Inactive" "Fixed listing"))
          (let ((policy (ende-test--chat-config-at doc scope)))
            (should-not (ende-skills-catalog policy))
            (should-not (ende-skills-read entry policy))))))))

(ert-deftest ende-test/skills-reuse-current-fixed-root-pages-only-without-gaps ()
  (ende-test--with-project (root)
    (ende-test--write-skill root "check" "---\ndescription: Check.\n---\nλ Instructions.\n")
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block
               `((root ,root) (skills t) (tools list_project_files read_file)
                 (resource listed (include "*")) (resource readable :root ,root (include "*"))
                 (set-tool-resources list_project_files :resources listed)
                 (set-tool-resources read_file :resources readable))) "* Check\n")
      (let* ((policy (ende-test--chat-config-at (ende-chat--build-document) "Check"))
             (path ".agents/skills/check/SKILL.md")
             (first (ende-tool-call 'read_file (list :path path :char_count 8) root policy))
             (result (plist-get first :result)) (version (plist-get result :source_version))
             (next (plist-get result :next_position))
             (last (ende-tool-call 'read_file (cons :path (cons path next)) root policy)))
        (should (file-name-absolute-p (plist-get result :path)))
        (should (> (plist-get next :char_offset) 0))
        (cl-labels ((visible (&rest pages)
                      (let ((messages
                             (cl-loop for page in pages append
                                      (list '(:role "assistant" :tool-calls ((:id "r" :name "read_file")))
                                            (list :role "tool" :tool-call-id "r" :content
                                                  (ende-tools--json-encode-tool-result page))))))
                        (string-search version (ende-skills-capture policy "Check" messages)))))
          (should (visible last first))
          (should-not (visible first))
          (should-not (visible last))
          (should-not (visible first (ende-tool-call 'read_file (list :path path :start_line 2 :char_offset 5)
                                                    root policy)))
          (dolist (bad (list (cons :source_version "old") (cons :path (concat "/elsewhere/" path))))
            (let ((other (copy-tree last)))
              (setf (plist-get (plist-get other :result) (car bad)) (cdr bad))
              (should-not (visible first other)))))))))

(ert-deftest ende-test/skills-capture-bounds-catalog-not-explicit-selection ()
  (ende-test--with-project (root)
    (let ((names '("a" "b" "c" "d" "e" "f"))
          (description (make-string 1024 ?界)))
      (dolist (name names)
        (ende-test--write-skill root name (format "---\ndescription: %s\n---\nBody of %s.\n"
                                                  description name)))
      (with-temp-buffer
        (org-mode)
        (insert (ende-test--chat-config-block
                 `((root ,root) (skills t) (tools list_project_files read_file)
                   (resource project (include "*"))
                   (set-tool-resources list_project_files read_file :resources project)))
                "* Question\n")
        (let* ((policy (ende-test--chat-config-at (ende-chat--build-document) "Question"))
               (listing (ende-skills-capture policy "List skills."))
               (lines (seq-filter (lambda (s) (string-prefix-p "- " s)) (split-string listing "\n"))))
          (should (<= (string-bytes listing) ende-skills--catalog-bytes))
          (should (< 0 (length lines) (length names)))
          (cl-mapc (lambda (line name)
                     (should (equal line (format "- %s: %s (.agents/skills/%s/SKILL.md)"
                                                 name description name))))
                   lines names)
          (should (string-search "omitted" listing))
          (should (equal (ende-skills-capture policy "Use $f.")
                         (concat listing "\n\nSelected skill: f (.agents/skills/f/SKILL.md)\nBody of f.\n"))))))))

(ert-deftest ende-test/skills-hints-never-displace-catalog-entries ()
  (dolist (size '(970 960))
    (let* ((catalog (cl-loop for c from ?a to ?p collect
                             (list :name (char-to-string c) :description (make-string size ?x)
                                   :path (format ".agents/skills/%c/SKILL.md" c))))
           (loaded (cl-loop for entry in catalog collect (cons (plist-get entry :path) (make-string 40 ?a))))
           (plain (ende-skills--render-catalog catalog))
           (annotated (ende-skills--render-catalog catalog loaded)))
      (should-not (string-search "omitted" plain))
      (should (<= (string-bytes annotated) ende-skills--catalog-bytes))
      (if (= size 970)
          (should (equal (ende-skills--render-catalog catalog (last loaded)) plain))
        (should (ende-skills--hints annotated)))
      (should (equal (cdr (split-string plain "\n- "))
                     (cdr (split-string (replace-regexp-in-string " source_version=[[:xdigit:]]+" "" annotated)
                                        "\n- ")))))))

(ert-deftest ende-test/skills-reuse-only-visible-complete-current-reads ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((path ".agents/skills/review/SKILL.md")
           (ende-auto-compact '(:tokens 90000))
           (ende-tool-store-file (expand-file-name "payloads.sqlite3" root))
           (ende-llm-function
            (ende-test--fake-llm
             `((:tool-calls ((:id "read" :name "read_file" :arguments ,(json-encode (list :path path)))))
               "First answer" (:tool-calls ((:id "files" :name "list_project_files" :arguments "{}"))) "Next answer") t)))
      (ende-test--write-skill root "review" "---\ndescription: Check.\n---\nOriginal instructions.\n")
      (ende-test--with-buffer
       (concat (ende-test--chat-config-block
                `((root ,root) (skills t) (tools list_project_files read_file)
                  (resource project (include "*"))
                  (set-tool-resources list_project_files read_file :resources project)))
               "* Conversation\n** First\nCheck it.\n** Next\nCheck again.\n** Later\nCheck once more.\n")
       (org-mode)
       (ende-test--chat-goto "** First")
       (let ((job (ende-ask)))
         (ende-test--complete-call (car ende-test--calls))
         (ende-test--complete-call (ende-test--wait-for (lambda () (cadr ende-test--calls))))
         (should (eq (ende-job-state job) 'completed)))
       (ende-test--chat-goto "** Next")
       (cl-labels ((last-catalog (messages)
                     (ende-content-body (cl-find 'skills messages :from-end t
                                                :key (lambda (m) (plist-get m :host-kind)))))
                   (preview () (last-catalog (ende-chat--preview-messages (ende-chat--build-document)))))
         (let* ((input (plist-get (cadr ende-test--calls) :messages))
                (result (json-parse-string (ende-content-body (car (last input)))))
                (version (gethash "source_version" (gethash "result" result)))
                (catalog (preview)))
           (should (string-search version catalog))
           (should-not (string-search "Original instructions." catalog))
           (let ((ende-chat-context-policy 'current-section-only))
             (should-not (string-search version (preview))))
           (cl-labels ((loaded (name)
                         (let ((table (make-hash-table :test #'equal)))
                           (puthash path version table)
                           (ende-skills--loaded
                            `((:role "assistant" :tool-calls ((:id "read" :name ,name)))
                              (:role "assistant" :protocol-opaque t)
                              (:role "assistant" :tool-calls ((:id "other" :name "about_thinking")))
                              (:role "tool" :tool-call-id "read" :content ,(json-serialize result))) table))))
             (should (loaded "read_file"))
             (should-not (loaded "user_guidance"))
             (puthash "truncated" t (gethash "result" result))
             (should-not (loaded "read_file")))
           (let* ((job (ende-ask))
                  (request (ende-test--wait-for (lambda () (nth 2 ende-test--calls)))))
             (should (equal (last-catalog (plist-get request :messages)) catalog))
             (setq-local ende-chat-context-policy 'current-section-only)
             (ende-test--complete-call request)
             (let* ((call (ende-test--wait-for (lambda () (nth 3 ende-test--calls))))
                    (input (plist-get call :messages)))
               (should (equal (last-catalog input) (string-replace (concat " source_version=" version) "" catalog)))
               (should (equal (ende-transcript-entry-content (ende-chat--skills-entry job)) catalog))
               (setq-local ende-chat-context-policy 'root-prefix)
               (should (equal (last-catalog (ende-chat--live-input job input)) catalog))
               (ende-test--complete-call call))
             (should (eq (ende-job-state job) 'completed)))
           (ende-test--write-skill root "review" "---\ndescription: Check.\n---\nChanged.\n")
           (ende-test--chat-goto "** Later")
           (should-not (string-search version (preview)))))))))

(ert-deftest ende-test/skills-fence-retains-only-supported-hints-and-all-selected-text ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let* ((body "Example:\n(.agents/skills/a/SKILL.md) source_version=abc123\n")
           (ende-tool-store-file (expand-file-name "payloads.sqlite3" root))
           (ende-llm-function
            (ende-test--fake-llm
             '((:tool-calls ((:id "a" :name "read_file" :arguments "{\"path\":\".agents/skills/a/SKILL.md\"}")))
               (:tool-calls ((:id "b" :name "read_file" :arguments "{\"path\":\".agents/skills/b/SKILL.md\"}")))
               "First answer" "Next answer") t)))
      (dolist (name '("a" "b" "example"))
        (ende-test--write-skill root name (concat "---\ndescription: Check.\n---\n" body)))
      (ende-test--with-buffer
       (concat "#+ENDE_CHAT_STORAGE: expanded\n"
               (ende-test--chat-config-block
                `((root ,root) (skills t) (tools list_project_files read_file)
                  (resource project (include "*"))
                  (set-tool-resources list_project_files read_file :resources project)))
               "* Conversation\n** First\nCheck it.\n** Next\nUse $example.\n")
       (org-mode)
       (ende-test--chat-goto "** First")
       (let ((job (ende-ask)))
         (dotimes (i 3) (ende-test--complete-call (ende-test--wait-for (lambda () (nth i ende-test--calls)))))
         (should (eq (ende-job-state job) 'completed)))
       (ende-test--chat-goto "** Next")
       (cl-labels ((catalog (messages)
                     (ende-content-body (cl-find 'skills messages :from-end t :key (lambda (m) (plist-get m :host-kind)))))
                   (version (name)
                     (ende-tools--disk-version (file-attributes (expand-file-name (concat ".agents/skills/" name "/SKILL.md") root)))))
         (let* ((job (ende-ask))
                (call (ende-test--wait-for (lambda () (nth 3 ende-test--calls))))
                (input (plist-get call :messages))
                (capture (catalog input)) (a (version "a")) (b (version "b")))
           (should (and (string-search a capture) (string-search b capture) (string-suffix-p body capture)))
           (delete-directory (expand-file-name ".agents/skills" root) t)
           (let* ((snapshot (ende-chat-compaction-context job input))
                  (compacted (ende-chat-apply-compaction job snapshot "Summary"))
                  (expected (string-replace (concat " source_version=" a) "" capture)))
             (should (equal (catalog compacted) expected))
             (should (equal (catalog (ende-chat--live-input job input)) expected))
             ;; Keep the fence's partial catalog, but deselect the remaining read.
             (let* ((pos (org-find-property ende-chat-context-fence-property "t"))
                    (sources (json-parse-string (org-entry-get pos ende-chat-context-sources-property)
                                                :object-type 'plist)))
               (should (equal (plist-get sources :omit-skill-hints) [0]))
               (dolist (key '(:work :response :executions)) (cl-remf sources key))
               (org-entry-put pos ende-chat-context-sources-property (json-encode sources))
               (let ((refreshed (ende-chat-refresh-context job compacted)))
                 (should-not (cl-find "tool" refreshed :key #'ende-content-role :test #'equal))
                 (should (equal (catalog refreshed) (string-replace (concat " source_version=" b) "" expected)))))
             (should (equal (ende-transcript-entry-content (ende-chat--skills-entry job)) capture)))
           (ende-test--complete-call call)
           (should (eq (ende-job-state job) 'completed))))))))

(ert-deftest ende-test/skills-require-authored-org-for-opt-in-and-selection ()
  (with-temp-buffer
    (org-mode)
    (let ((opt-in (ende-test--chat-config-block '((skills t)))))
      (insert "* Use $head_name, not =$literal= or [[file:x][$label]].\n"
              ":PROPERTIES:\n:NOTE: $property\n:END:\n"
              "Please use $one and $two. Repeat $one.\n"
              "Ignore ~$code~, src_text{$src}, call_demo(x=\"$arg\"), and [[file:$path]].\n"
              "Also ignore \\$escaped, $$doubled, word$embedded, and $math$.\n"
              "#+CALL: demo(x=\"literal $call\")\n#+CAPTION: $caption\n"
              "Then *$bold* and $last-name.\n"
              ":DRAWER:\n$drawer\n:END:\n: $fixed\n# $comment\n| $table |\n"
              "#+begin_src org\n* $forged\n#+end_src\n"
              "* COMMENT $hidden\n$ignored\n"
              "* Authored\n#+NAME: settings\n" opt-in
              "#+RESULTS:\nUse $paragraph.\n\n"
              "#+RESULTS: demo\n- $result\n  - $nested\n\nUse $after.\n"
              "* Examples\n#+RESULTS: demo\n" opt-in
              "#+begin_src org\n" opt-in))
    (let ((doc (ende-chat--build-document)))
      (should (plist-get (ende-test--chat-config-at doc "Authored") :skills))
      (should-not (plist-get (ende-test--chat-config-at doc "Examples") :skills)))
    (should (equal (ende-skills--mentions (buffer-string))
                   '("head_name" "one" "two" "bold" "last-name" "after")))))

(provide 'ende-skills-test)

;;; ende-skills-test.el ends here
