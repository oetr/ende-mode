;;; ende-chat-config-test.el --- Chat configuration tests -*- lexical-binding: t; -*-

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

;; Coverage for configuration parsing, inheritance, and permissions.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-test-helpers)
(require 'cl-lib)
(require 'ende-chat-test-helpers)

(defun ende-test--agent-environment (&rest forms)
  "Resolve document-level FORMS in a fresh Org buffer."
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block forms))
    (ende-chat--environment (ende-chat--build-document) nil)))

(defun ende-test--capability-environment ()
  "Return a fresh policy fixture with active and inactive permissions."
  (copy-tree
   '(:access-policy
     (:root "/project/" :provider configured :model "line\nmodel" :spawn-roles nil
      :podman-image "sandbox@sha256:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
      :active-tools (run_sandbox_command web_fetch read_file file_info
                    about_thinking run_host_command)
      :tool-resources ((read_file source) (web_fetch docs)
                       (file_info source) (edit_file unused))
      :resources ((source :type file :root "/project/"
                          :include ("src/**" "*.el")
                          :exclude ("tmp/**" ".ende/**"))
                  (docs :type url :include ("https://example.com/**")
                        :exclude nil :allow-private-addresses nil)
                  (unused :type file :include ("secret/**")))
      :host-command-policy
      (:restricted t :open ("git" "emacs")
       :fixed (("make" "test") ("make" "check"))
       :prefix (("npm" "run") ("cargo" "test")))))))

(ert-deftest ende-test/capability-snapshot-is-canonical-without-mutation ()
  (let* ((environment (ende-test--capability-environment))
         (original (copy-tree environment))
         (equivalent (copy-tree environment))
         (policy (plist-get equivalent :access-policy))
         (commands (plist-get policy :host-command-policy))
         (source (cdr (assq 'source (plist-get policy :resources))))
         (snapshot (ende-chat-config-capabilities environment))
         (self (cdr (assq 'self (cdr (read snapshot))))))
    (dolist (field '(:active-tools :tool-resources :resources))
      (setf (plist-get policy field) (reverse (plist-get policy field))))
    (dolist (field '(:open :fixed :prefix))
      (setf (plist-get commands field) (reverse (plist-get commands field))))
    (setf (plist-get source :root) nil
          (plist-get source :include) '("*.el" "src/**" "*.el")
          (plist-get source :exclude) '(".ende/**" "tmp/**"))
    (let ((print-length 1) (print-level 1) (print-escape-newlines nil))
      (should (equal snapshot (ende-chat-config-capabilities equivalent))))
    (should (equal environment original))
    (should-not (string-match-p "\n" snapshot))
    (should (equal (assq 'grants self)
                   '(grants ((file_info read_file) (source)) ((web_fetch) (docs)))))
    (should (equal (mapcar #'car (cdr (assq 'resources self))) '(docs source)))
    (should (equal (assq 'source (cdr (assq 'resources self)))
                   '(source (type file) (root policy-root)
                            (include "*.el" "src/**") (exclude ".ende/**" "tmp/**"))))
    (should (= (ende-test--count-matches (regexp-quote "/project/") snapshot) 1))
    (should (equal (assq 'host-commands self)
                   '(host-commands allowlist (open "emacs" "git")
                                   (fixed ("make" "check") ("make" "test"))
                                   (prefix ("cargo" "test") ("npm" "run")))))))

(ert-deftest ende-test/capability-snapshot-changes-with-effective-permissions ()
  (let* ((environment (ende-test--capability-environment))
         (snapshot (ende-chat-config-capabilities environment)))
    (dolist (change '((:active-tools (about_thinking))
                      (:tool-resources nil)
                      (:resources ((source :type file :include ("changed/**"))))
                      (:host-command-policy :unrestricted)
                      (:host-command-policy (:restricted t))
                      (:host-command-policy (:restricted t :fixed (("make" "other"))))
                      (:host-command-policy (:restricted t :prefix (("make" "test"))))
                      (:podman-image "another-image")
                      (:provider other) (:model "other") (:root "/other/")))
      (let ((changed (copy-tree environment)))
        (setf (plist-get (plist-get changed :access-policy) (car change))
              (cadr change))
        (should-not (equal snapshot (ende-chat-config-capabilities changed)))))
    (let ((policy (plist-get environment :access-policy)))
      (setf (plist-get policy :tool-resources) nil
            (plist-get policy :host-command-policy) '(:restricted t))
      (let* ((empty (ende-chat-config-capabilities environment))
             (self (cdr (assq 'self (cdr (read empty))))))
        (should (equal (assq 'grants self) '(grants)))
        (should (equal (assq 'host-commands self)
                       '(host-commands allowlist (open) (fixed) (prefix))))
        (setf (plist-get policy :tool-resources) '((read_file)))
        (should-not (equal empty (ende-chat-config-capabilities environment)))))))

(ert-deftest ende-test/capability-snapshot-keeps-reachable-child-scopes-distinct ()
  (let* ((environment (ende-test--capability-environment))
         (policy (plist-get environment :access-policy))
         (worker '(:root "/child/" :active-tools (read_file spawn_agent)
                   :spawn-roles (reviewer) :tool-resources ((read_file source))
                   :resources ((source :type file :include ("child/**")))))
         (reviewer '(:active-tools (spawn_agent) :spawn-roles (worker))))
    (push 'spawn_agent (plist-get policy :active-tools))
    (setf (plist-get policy :spawn-roles) '(worker)
          (plist-get environment :registry)
          (list (cons 'worker (copy-tree worker))
                (cons 'unused (plist-put (copy-tree policy) :purpose "Unused role"))
                (cons 'reviewer reviewer)))
    (let* ((snapshot (ende-chat-config-capabilities environment))
           (data (cdr (read snapshot)))
           (agents (cdr (assq 'agents data))))
      (should (equal (mapcar #'car agents) '(reviewer unused worker)))
      (should (equal (assq 'unused agents) '(unused (purpose "Unused role"))))
      (should (equal (assq 'source (cdr (assq 'resources (cdr (assq 'worker agents)))))
                     '(source (type file) (root policy-root)
                              (include "child/**") (exclude))))
      (should (equal (assq 'source (cdr (assq 'resources (cdr (assq 'self data)))))
                     '(source (type file) (root policy-root)
                              (include "*.el" "src/**") (exclude ".ende/**" "tmp/**"))))
      (setf (plist-get environment :registry)
            (reverse (plist-get environment :registry)))
      (should (equal snapshot (ende-chat-config-capabilities environment))))
    (setf (plist-get (cdr (assq 'worker (plist-get environment :registry)))
                     :active-tools)
          '(read_file))
    (let ((agents (cdr (assq 'agents (cdr (read (ende-chat-config-capabilities environment)))))))
      (should (equal (assq 'reviewer agents) '(reviewer)))
      (should (assq 'tools (cdr (assq 'worker agents)))))
    (setf (plist-get policy :active-tools) '(about_thinking))
    (should (equal (assq 'agents (cdr (read (ende-chat-config-capabilities environment))))
                   '(agents (reviewer) (unused (purpose "Unused role")) (worker))))))

(ert-deftest ende-test/capability-snapshot-excludes-runtime-profiles-and-metadata ()
  (let* ((environment (ende-test--capability-environment))
         (policy (plist-get environment :access-policy)))
    (push 'spawn_agent (plist-get policy :active-tools))
    (setf (plist-get policy :spawn-roles) '(worker)
          (plist-get environment :registry) (list (cons 'worker (copy-tree policy))))
    (let ((snapshot (ende-chat-config-capabilities environment)))
      (dolist (target (list environment policy
                            (cdr (assq 'worker (plist-get environment :registry)))
                            (plist-get policy :host-command-policy)
                            (cdr (assq 'source (plist-get policy :resources)))))
        (setf (plist-get target :inference-profile)
              '(:provider runtime :model "runtime-model" :api-key "secret")
              (plist-get target :metadata) '(:credentials "secret")
              (plist-get target :include-regexps) '("secret")))
      (should (equal snapshot (ende-chat-config-capabilities environment)))
      (should-not (string-match-p "runtime\\|secret" snapshot)))))

(ert-deftest ende-test/chat-config-imports-compose-like-inline-forms ()
  (let* ((root (make-temp-file "ende-config-imports-" t))
         (default-directory (file-name-as-directory root))
         (shared '((root ".")
                   (group inspect read_file)
                   (resource project :root "." (include "*.el"))
                   (tools inspect)
                   (set-tool-resources inspect :resources project)))
         policies)
    (unwind-protect
        (progn
          (make-directory ".ende")
          (with-temp-file ".ende/policy.el"
            (insert (ende-test--chat-config-block shared)))
          (with-temp-file ".ende/base.el"
            (insert "(config \"policy.el\")\n(model \"first\")\n"))
          (with-temp-file ".ende/agents.el"
            (insert "(agent-config worker (config \"policy.el\"))\n"
                    "(model \"second\")\n"))
          (dolist (forms
                   (list (append shared
                                 `((model "first")
                                   (agent-config worker ,@shared)
                                   (model "second")
                                   (clear-tools)))
                         '((clear-tools)
                           (config ".ende/base.el" ".ende/agents.el"))))
            (with-temp-buffer
              (org-mode)
              (insert (ende-test--chat-config-block forms)
                      "* Sibling\n"
                      (ende-test--chat-config-block '((config "absent.el")))
                      "* Question\n")
              (let ((document (ende-chat--build-document)))
                (push (ende-chat-config-resolve-environment
                       (ende-chat--document-tree document)
                       (ende-chat--document-parent document)
                       (car (last (ende-chat--document-headlines document))))
                      policies))))
          (should (equal (car policies) (cadr policies))))
      (delete-directory root t))))

(ert-deftest ende-test/chat-config-string-definitions-match-literal-policy ()
  (ende-test--with-project (root)
    (let ((default-directory (file-name-as-directory root)))
      (make-directory "settings")
      (with-temp-file "settings/entry.el" (insert "(config \"rules.el\")\n"))
      (with-temp-file "settings/names.el" (insert "(define git \"git\")\n"))
      (with-temp-file "settings/rules.el"
        (insert (ende-test--chat-config-block
                 '((root root)
                   (resource source :root root (include source) (exclude private))
                   (tools read_file run_host_command)
                   (set-tool-resources read_file :resources source)
                   (restrict-host-commands
                    (:fixed-args git "-C" root "commit" "-m" message)
                    (:prefix-args git "-C" relative "status"))
                   (define root (path "."))))))
      (let ((named (ende-test--agent-environment
                    '(config "settings/entry.el" "settings/names.el")
                    '(define message "Apply verified Ende change")
                    '(define relative ".")
                    '(define source "*.el") '(define private "private/*")
                    '(define unused "not in policy")))
            (literal (ende-test--agent-environment
                      `(root ,root)
                      `(resource source :root ,root (include "*.el") (exclude "private/*"))
                      '(tools read_file run_host_command)
                      '(set-tool-resources read_file :resources source)
                      `(restrict-host-commands
                        (:fixed-args "git" "-C" ,root "commit" "-m" "Apply verified Ende change")
                        (:prefix-args "git" "-C" "." "status")))))
        (should-error (ende-test--agent-environment
                       '(define entry "settings/names.el") '(config entry)))
        (should-error (ende-test--agent-environment
                       '(config "settings/names.el") '(define git "git")))
        (should (equal named literal))
        (should (equal (ende-chat-config-capabilities named)
                       (ende-chat-config-capabilities literal)))
        (should (equal (json-encode (ende-tool-definitions (plist-get named :access-policy)))
                       (json-encode (ende-tool-definitions (plist-get literal :access-policy)))))))))

(ert-deftest ende-test/chat-config-string-definitions-follow-headings-and-roles ()
  (let ((ende-providers '(local)))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block
               '((define model "base") (define local "high")
                 (root ".") (tools run_host_command)
                 (agent-config observer
                               (models (model :purpose model :provider local :reasoning-effort local)))
                 (agent-config worker
                               (model model :reasoning-effort local)
                               (purpose model) (system-prompt model)
                               (define model "private"))))
              "* Branch\n" (ende-test--chat-config-block '((define model "branch")))
              "** Nested\n" (ende-test--chat-config-block '((model model)))
              "* Sibling\n" (ende-test--chat-config-block '((model model))))
      (let ((doc (ende-chat--build-document)))
        (pcase-dolist (`(,title ,expected) '(("Nested" "branch") ("Sibling" "base")))
          (let* ((env (ende-chat--environment doc (ende-test--chat-headline doc title)))
                 (registry (plist-get env :registry))
                 (worker (alist-get 'worker registry))
                 (choice (car (plist-get (alist-get 'observer registry) :models))))
            (should (equal (plist-get (plist-get env :access-policy) :model) expected))
            (should (equal (plist-get choice :model) expected))
            (should (equal (plist-get choice :purpose) expected))
            (should (eq (plist-get choice :provider) 'local))
            (should (equal (plist-get choice :reasoning-effort) "high"))
            (dolist (field '(:model :purpose :system-prompt))
              (should (equal (plist-get worker field) "private")))
            (should (equal (plist-get worker :reasoning-effort) "high"))
            (should-not (plist-get worker :root))
            (should-not (memq 'run_host_command (plist-get worker :active-tools)))))))))

(ert-deftest ende-test/chat-config-string-definitions-preserve-symbolic-selectors ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/not-an-executable")))
    (let* ((image (concat "fixture@sha256:" (make-string 64 ?a)))
           (env (ende-test--agent-environment
                 '(tools (mcp docs docs remove)) '(clear-tools (mcp docs remove))
                 '(podman-image image) '(podman-args option) '(restrict-host-commands command)
                 '(define docs "lookup") '(define remove "delete")
                 `(define image ,image) '(define option "--env=A=two words")
                 '(define command (path "/usr/bin/make"))))
           (policy (plist-get env :access-policy)))
      (should (equal (mapcar #'car (plist-get policy :mcp-tools)) '(mcp__docs__lookup)))
      (should (equal (plist-get policy :podman-image) image))
      (should (equal (plist-get policy :podman-args) '("--env=A=two words")))
      (should (equal (plist-get (plist-get policy :host-command-policy) :open)
                     '("/usr/bin/make"))))))

(ert-deftest ende-test/chat-config-string-lists-share-options-only-where-used ()
  (let* ((named (ende-test--agent-environment
                 '(podman-args more "--shm-size=1g")
                 '(agent-config worker (podman-args local)
                                (define local (list base opt)))
                 '(agent-config reviewer (podman-args more))
                 '(agent-config idle)
                 '(define more (list base "--env=A=two words"))
                 '(define base (list "--read-only=true" opt))
                 '(define opt "--env=B=1")))
         (literal (ende-test--agent-environment
                   '(podman-args "--read-only=true" "--env=B=1" "--env=A=two words" "--shm-size=1g")
                   '(agent-config worker
                                  (podman-args "--read-only=true" "--env=B=1" "--env=B=1"))
                   '(agent-config reviewer
                                  (podman-args "--read-only=true" "--env=B=1" "--env=A=two words"))
                   '(agent-config idle))))
    (should (equal named literal))
    (should-not (plist-get (alist-get 'idle (plist-get named :registry)) :podman-args))))

(ert-deftest ende-test/chat-config-string-lists-match-literal-policy ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/not-an-executable")))
    (let* ((common '((root ".") (tools read_file run_host_command)
                     (set-tool-resources read_file :resources files)))
           (named (apply #'ende-test--agent-environment
                         '(resource files (include files "README") (exclude private))
                         '(restrict-host-commands
                           (:fixed-args check "two words") (:prefix-args build))
                         '(tools (mcp docs docs)) '(clear-tools (mcp docs removed))
                         '(define files (list "*.el" "*.org"))
                         '(define private (list "private/*" "*.key"))
                         '(define check (list "check" directory)) '(define directory (path "."))
                         '(define build (list "make" "test"))
                         '(define docs (list "lookup" "delete" "write" "read"))
                         '(define removed (list "delete" "write"))
                         common))
           (literal (apply #'ende-test--agent-environment
                           '(resource files (include "*.el" "*.org" "README")
                                      (exclude "private/*" "*.key"))
                           `(restrict-host-commands
                             (:fixed-args "check" ,(expand-file-name ".") "two words")
                             (:prefix-args "make" "test"))
                           '(tools (mcp docs "lookup" "delete" "write" "read"))
                           '(clear-tools (mcp docs "delete" "write"))
                           common)))
      (should (equal named literal))
      (should (equal (ende-chat-config-capabilities named) (ende-chat-config-capabilities literal)))
      (should (equal (json-encode (ende-tool-definitions (plist-get named :access-policy)))
                     (json-encode (ende-tool-definitions (plist-get literal :access-policy))))))))

(ert-deftest ende-test/chat-config-string-lists-respect-scope-and-clear-options ()
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block
             '((define args (list "--env=BASE=1")) (podman-args args)
               (agent-config worker (define args (list "--env=LOCAL=1")) (podman-args args))
               (agent-config reviewer (podman-args args))))
            "* Branch\n" (ende-test--chat-config-block '((define args (list))))
            "** Nested\n" (ende-test--chat-config-block '((podman-args args)))
            "* Sibling\n" (ende-test--chat-config-block '((podman-args args))))
    (let ((doc (ende-chat--build-document)))
      (pcase-dolist (`(,title ,expected) '(("Nested" nil) ("Sibling" ("--env=BASE=1"))))
        (let* ((env (ende-chat--environment doc (ende-test--chat-headline doc title)))
               (registry (plist-get env :registry)))
          (should (equal (plist-get (plist-get env :access-policy) :podman-args) expected))
          (should (equal (plist-get (alist-get 'reviewer registry) :podman-args) expected))
          (should (equal (plist-get (alist-get 'worker registry) :podman-args)
                         '("--env=LOCAL=1"))))))))

(ert-deftest ende-test/chat-config-string-lists-reject-invalid-definitions-and-uses ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/not-an-executable")))
    (dolist (form '((define bad (list missing)) (define bad (list 42))
                    (define bad (list "a" . "b")) (define bad (list (concat "a" "b")))
                    (define command "git") (define alias command)
                    (model command) (restrict-host-commands command)
                    (restrict-host-commands (:fixed-args empty))
                    (restrict-host-commands (:prefix-args command empty))
                    (resource files (include "*") (include empty))
                    (resource files (include "*") (exclude empty))
                    (tools (mcp docs empty)) (podman-args (list "--env=A=1"))
                    (agent-config worker (define bad (list "--entrypoint=sh")) (podman-args bad))))
      (ert-info ((format "Rejected form: %S" form))
        (should-error (ende-test--agent-environment
                       '(define command (list "git")) '(define empty (list)) form))))))

(ert-deftest ende-test/chat-config-string-lists-bound-repeated-expansion ()
  (let ((forms '((define a0 (list "")))))
    (dotimes (index 18)
      (let ((previous (intern (format "a%d" index))))
        (push `(define ,(intern (format "a%d" (1+ index))) (list ,previous ,previous)) forms)))
    (let ((failure (should-error (apply #'ende-test--agent-environment forms))))
      (should (string-match-p "expansion" (error-message-string failure))))))

(ert-deftest ende-test/chat-config-string-definitions-reject-invalid-values-and-uses ()
  (dolist (forms '(((define)) ((define :key "a")) ((define t "a")) ((define nil "a"))
                   ((define key "a" "b")) ((define key (concat "a" "b")))
                   ((define key (path "a" "b"))) ((define key "a") (define other key))
                   ((define key "a") (define other (path key)))
                   ((agent-config worker (define key "a") (define key "b")))
                   ((agent-config worker (define key "a")) (model key))
                   ((define key "../secret") (resource files (include key)))
                   ((define key "./git") (restrict-host-commands (:fixed-args key)))
                   ((define key "--entrypoint=sh") (podman-args key))))
    (ert-info ((format "Rejected forms: %S" forms))
      (should-error (apply #'ende-test--agent-environment forms)))))

(ert-deftest ende-test/chat-config-imports-fail-closed-with-source-context ()
  (let* ((root (make-temp-file "ende-config-import-errors-" t))
         (default-directory (file-name-as-directory root)))
    (unwind-protect
        (progn
          (with-temp-file "entry.el" (insert "(config \"leaf.el\")\n"))
          (dolist (source '("(" "(unknown)" "#.(error \"must not execute\")"
                            "(config)" "(config \"absent.el\")" "(config \".\")"
                            "(config \"/ssh:nowhere:/config.el\")"
                            "(config \"entry.el\")"
                            "(root \".\") (root \".\")"
                            "(tools read_file)"
                            "(define key (path 1))" "(root missing)"
                            "(define unused (list missing))"
                            "(define a (list b)) (define b (list a))"
                            "(define key \"a\") (define key \"b\")"
                            "(agent-config worker (restrict-host-commands (:fixed-args \"git\" missing)))"
                            "(agent-config worker (unknown))"
                            "Content-Type: text/enriched\n\n(model \"x\")\n"
                            "#+begin_ende\n(model \"x\")\n#+end_ende\n(model \"y\")"))
            (ert-info ((format "Imported source: %s" source))
              (with-temp-file "leaf.el" (insert source))
              (with-temp-buffer
                (org-mode)
                (insert (ende-test--chat-config-block '((config "entry.el")))
                        "* Question\n")
                (let* ((document (ende-chat--build-document))
                       (failure
                        (should-error
                         (ende-chat-config-resolve-environment
                          (ende-chat--document-tree document)
                          (ende-chat--document-parent document)
                          (car (ende-chat--document-headlines document))))))
                  (should (string-match-p "leaf\\.el"
                                          (error-message-string failure))))))))
      (delete-directory root t))))

(ert-deftest ende-test/agent-config-rejects-duplicate-same-block-forms ()
  (dolist (forms '(("(agent-config worker (clear-tools))"
                   "(agent-config worker (clear-tools))")
                  ("(spawn-agent-config worker)"
                   "(spawn-agent-config worker)")
                  ("(agent-config worker (restrict-host-commands \"git\")"
                   "(restrict-host-commands :unrestricted))")))
    (with-temp-buffer
      (insert "#+begin_ende\n"
              (car forms) "\n"
              (cadr forms) "\n"
              "#+end_ende\n* Topic\n** Question\n")
      (org-mode)
      (let* ((document (ende-chat--build-document))
             (question (car (last (ende-chat--document-headlines document)))))
        (should-error
         (ende-chat-config-resolve-environment
          (ende-chat--document-tree document)
          (ende-chat--document-parent document) question)
         :type 'error)))))



(ert-deftest ende-test/agent-config-purpose-and-system-prompt-require-one-local-string ()
  (dolist (name '(purpose system-prompt))
    (dolist (form `((,name "Outside")
                    (agent-config worker (,name " \n"))
                    (agent-config worker (,name other))
                    (agent-config worker (,name "One" "Two"))
                    (agent-config worker (,name "One") (,name "Two"))))
      (should-error (ende-test--agent-environment form)))))

(ert-deftest ende-test/agent-config-model-choices-have-one-policy-and-safe-descriptions ()
  (let* ((ende-providers '(local remote))
         (env (ende-test--agent-environment
               '(tools spawn_agent) '(spawn-agent-config worker)
               '(provider remote) '(model "before") '(provider local) '(model "parent")
               '(agent-config worker
                 (tools run_host_command) (root ".") (restrict-host-commands "git")
                 (models ("sol" :provider remote :reasoning-effort "max" :purpose "Complex")
                         ("luna" :purpose "Simple")))
               '(agent-config catalog
                 (models ("b" :reasoning-effort "high") ("a" :purpose "Other") :provider remote))))
         (registry (plist-get env :registry))
         (self (plist-get env :access-policy))
         (agents (cdr (assq 'agents (cdr (read (ende-chat-config-capabilities env)))))))
    (should (eq (plist-get self :provider) 'local))
    (should (equal (plist-get self :model) "parent"))
    (should (equal (assq 'models (alist-get 'worker agents))
                   '(models ("luna" :purpose "Simple")
                            ("sol" :purpose "Complex" :provider remote :reasoning-effort "max"))))
    (should (assq 'host-commands (alist-get 'worker agents)))
    (should (equal (alist-get 'catalog agents) '((models ("a" :purpose "Other") ("b")))))
    (should (equal (mapcar (lambda (choice) (plist-get choice :provider))
                          (plist-get (alist-get 'catalog registry) :models))
                   '(remote remote)))
    (should-not (assq 'catalog (cdr (assq 'agents (cdr (read (ende-chat-config-capabilities env t)))))))))

(ert-deftest ende-test/agent-config-model-choices-reject-invalid-forms ()
  (let ((ende-providers '(local remote)))
    (should-error (ende-test--agent-environment '(models ("a"))))
    (dolist (form '((models) (models :provider local) (models "a") (models (1))
                    (models (" ")) (models ("a" . :purpose)) (models ("a" :purpose))
                    (models ("a" :purpose " ")) (models ("a" :purpose t))
                    (models ("a" :reasoning-effort nil)) (models ("a" :reasoning-effort " "))
                    (models ("a" :purpose "A" :purpose "B"))
                    (models ("a" :provider local :provider remote))
                    (models ("a" :reasoning-effort "high" :reasoning-effort "max"))
                    (models ("a" :unknown "A")) (models ("a" :provider missing))
                    (models ("a" :provider "local")) (models ("a" :provider :local))
                    (models ("a") ("a" :provider local)) (models ("a") :provider)
                    (models ("a") :provider missing) (models ("a") :purpose "A")
                    (models ("a") :provider local :provider remote) (models :provider local ("a"))
                    (models ("a" :provider local) ("b") :provider local)))
      (ert-info ((format "Rejected form: %S" form))
        (should-error (ende-test--agent-environment `(agent-config worker ,form)))))
    (dolist (form '((purpose "Legacy") (provider local) (model "one") (models ("one"))))
      (should-error (ende-test--agent-environment `(agent-config worker ,form (models ("two")))))
      (should-error (ende-test--agent-environment `(agent-config worker (models ("two")) ,form))))))

(ert-deftest ende-test/agent-config-model-choice-conflicts-report-imports ()
  (ende-test--with-project (root)
    (let* ((default-directory (file-name-as-directory root))
           (leaf (expand-file-name "leaf.el")))
      (with-temp-file "entry.el" (insert "(config \"leaf.el\")\n"))
      (dolist (forms '(((models ("a")) (model "b"))
                       ((provider local) (models ("a")))
                       ((models ("a" :unknown "b")))))
        (with-temp-file leaf (insert "; Imported role setting\n" (prin1-to-string (car forms))))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "chat.org"))
          (org-mode)
          (insert (ende-test--chat-config-block
                   `((agent-config worker (config "entry.el") ,@(cdr forms)))))
          (let ((message (error-message-string
                          (should-error (ende-chat--environment (ende-chat--build-document) nil)))))
            (should (string-search (concat leaf ":2") message))
            (should (string-search "entry.el:" message))
            (should (string-search "chat.org:" message))))))))

(ert-deftest ende-test/chat-config-checks-model-id-syntax-without-a-catalog ()
  (let* ((ende-providers nil)
         (manual "org/custom model:v1.2-β")
         (env (ende-test--agent-environment '(model " ") `(agent-config worker (model ,manual)))))
    ;; Only the list-of-choices form requires a nonblank ID.
    (should (equal (plist-get (plist-get env :access-policy) :model) " "))
    (should (equal (plist-get (alist-get 'worker (plist-get env :registry)) :model) manual))
    (dolist (form (list `(model ,(make-string 513 ?z))
                        '(agent-config worker (model "CANARY\u202eID"))
                        '(agent-config worker (models ("one") ("CANARY\u2028ID")))))
      (let ((message (error-message-string (should-error (ende-test--agent-environment form)))))
        (should (string-search "model ID" message))
        (should-not (string-search "CANARY" message))))))

(ert-deftest ende-test/agent-config-allowlists-are-local-sets-not-workflows ()
  (let* ((forms '((tools spawn_agent)
                  (agent-config worker (tools spawn_agent) (spawn-agent-config helper reviewer))
                  (agent-config reviewer (tools spawn_agent) (spawn-agent-config helper))
                  (agent-config helper (tools spawn_agent) (spawn-agent-config worker))
                  (agent-config idle (spawn-agent-config worker))))
         (env (apply #'ende-test--agent-environment '(spawn-agent-config worker reviewer) forms))
         (snapshot (ende-chat-config-capabilities env))
         (self (cdr (assq 'self (cdr (read snapshot)))))
         (reachable (ende-chat-config-reachable-agents (plist-get env :access-policy) (plist-get env :registry))))
    (should (equal (assq 'spawn-agent-config self) '(spawn-agent-config reviewer worker)))
    (should (equal (sort (mapcar #'car reachable) #'string<) '(helper reviewer worker)))
    (should (equal (ende-chat-config-spawn-roles (alist-get 'reviewer reachable)) '(helper)))
    (should-not (ende-chat-config-spawn-roles (alist-get 'idle (plist-get env :registry))))
    (should (equal snapshot (ende-chat-config-capabilities
                             (apply #'ende-test--agent-environment '(spawn-agent-config reviewer worker reviewer) forms))))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block (cons '(spawn-agent-config worker reviewer) forms))
              "* Narrower\n" (ende-test--chat-config-block '((spawn-agent-config helper))))
      (let* ((doc (ende-chat--build-document))
             (local (ende-chat--environment doc (car (ende-chat--document-headlines doc)))))
        (should (equal (ende-chat-config-spawn-roles (plist-get local :access-policy)) '(helper)))))))

(ert-deftest ende-test/agent-config-swarm-presets-are-independent-of-spawning ()
  (let* ((env (ende-test--agent-environment
               '(agent-config manager (tools spawn_agent) (spawn-agent-config qa))
               '(agent-config qa (swarm reviewer))
               '(agent-config planner (swarm lead))
               '(agent-config writer (swarm worker (tasks children)))))
         (roles (plist-get env :registry))
         (planner (alist-get 'planner roles)))
    (should (equal (ende-swarm-permissions (plist-get env :access-policy) nil)
                   '((message children) (read all) (goals all) (tasks all) (verify all) (accept all))))
    (should (equal (ende-swarm-permissions (alist-get 'manager roles) t)
                   '((message parent children) (read self) (goals) (tasks) (verify) (accept))))
    (should (equal (ende-swarm-permissions (alist-get 'qa roles) t)
                   '((message parent children) (read self siblings)
                     (goals) (tasks) (verify siblings) (accept))))
    (should (equal (alist-get 'tasks (ende-swarm-permissions (alist-get 'writer roles) t)) '(children)))
    (should (equal (plist-get planner :active-tools) (ende-test--work-tools)))
    (should-not (plist-get planner :spawn-roles))
    (should-not (plist-get planner :tool-resources))))

(ert-deftest ende-test/agent-config-swarm-overrides-replace-only-their-operation ()
  (let* ((env (ende-test--agent-environment
               '(swarm main (read (children team)))
               '(agent-config team (swarm lead (accept none) (message (siblings writer qa) parent)))
               '(agent-config writer) '(agent-config qa)))
         (team (alist-get 'team (plist-get env :registry)))
         (permissions (ende-swarm-permissions team t))
         (isolated (list :access-policy team)))
    (should (equal (alist-get 'read (ende-swarm-permissions (plist-get env :access-policy) nil))
                   '((children team))))
    (should (equal permissions
                   '((message parent (siblings qa writer)) (read self subtree)
                     (goals subtree) (tasks subtree) (verify subtree) (accept))))
    (should (equal (ende-chat-config-capabilities isolated)
                   (ende-chat-config-capabilities (ende-test--agent-environment))))
    (setf (plist-get (plist-get isolated :access-policy) :swarm-permissions) permissions)
    (let ((self (alist-get 'self (cdr (read (ende-chat-config-capabilities isolated))))))
      (should (equal (alist-get 'swarm self)
                     '((message parent (siblings qa writer)) (read self subtree)
                       (goals subtree) (tasks subtree) (verify subtree)))))))

(ert-deftest ende-test/agent-config-swarm-rejects-invalid-grants-even-inactive ()
  (dolist (form '((swarm) (swarm lead) (swarm main (read (children missing)))
                  (agent-config x (swarm main)) (agent-config x (swarm unknown))
                  (agent-config x (swarm worker) (swarm reviewer))
                  (agent-config x (swarm worker (read none) (read all)))))
    (should-error (ende-test--agent-environment form)))
  (dolist (override '((unknown none) read (read) (read . all) (read bogus)
                      (read none all) (read self self) (read children (children x))
                      (message self) (message (siblings)) (read (parent x))
                      (verify parent) (accept root) (accept self)
                      (goals siblings) (tasks parent) (tasks (children x))
                      (goals (subtree x)) (verify (siblings x x))
                      (read (subtree "x")) (message (children x missing))))
    (should-error (ende-test--agent-environment `(agent-config x (swarm lead ,override)))))
  (should-error (ende-test--agent-environment
                 '(agent-config x (tools spawn_agent) (swarm lead (read (children x)))))))

(ert-deftest ende-test/agent-config-validates-every-role-even-when-inactive ()
  (dolist (selection '((spawn-agent-config) (spawn-agent-config worker nil)
                       (spawn-agent-config worker "reviewer") (spawn-agent-config worker :reviewer)
                       (spawn-agent-config worker missing)))
    (should-error (ende-test--agent-environment '(agent-config worker) selection))
    (should-error (ende-test--agent-environment `(agent-config worker ,selection))))
  (dolist (form '((tools spawn_agent) (agent-config worker (tools spawn_agent)) (agent-config nil)))
    (should-error (ende-test--agent-environment form))))

(ert-deftest ende-test/agent-config-registry-is-isolated-and-symbolic ()
  (let ((root-a (make-temp-file "ende-agent-a-" t))
        (root-b (make-temp-file "ende-agent-b-" t)))
    (unwind-protect
        (with-temp-buffer
          (insert
           (format
            (concat "#+begin_ende\n(root %S)\n"
                    "(tools project_info)\n"
                    "(agent-config worker (root %S) (clear-tools))\n"
                    "(agent-config A (spawn-agent-config B))\n"
                    "(agent-config B (spawn-agent-config A))\n"
                    "(spawn-agent-config worker)\n"
                    "#+end_ende\n* Topic\n** Question\n")
            root-a root-b))
          (org-mode)
          (let* ((document (ende-chat--build-document))
                 (question (car (last (ende-chat--document-headlines document))))
                 (environment
                  (ende-chat-config-resolve-environment
                   (ende-chat--document-tree document)
                   (ende-chat--document-parent document) question))
                 (registry (plist-get environment :registry))
                 (worker (cdr (assq 'worker registry))))
            (should (equal (plist-get (plist-get environment :access-policy) :root)
                           (file-name-as-directory
                            (ende-project-normalize-root root-a))))
            (should (equal (plist-get worker :root)
                           (file-name-as-directory
                            (ende-project-normalize-root root-b))))
            (should (equal (plist-get worker :active-tools) (ende-test--work-tools)))
            (should (equal (plist-get (cdr (assq 'A registry)) :spawn-roles) '(B)))
            (should (equal (plist-get (cdr (assq 'B registry)) :spawn-roles) '(A)))
            (let ((presentation
                   (read (ende-chat-config-capabilities environment))))
              (should (eq (car presentation) 'capabilities))
              (should (equal (assq 'agents (cdr presentation)) '(agents (A) (B) (worker)))))))
      (delete-directory root-a t)
      (delete-directory root-b t))))

(ert-deftest ende-test/agent-config-shares-definitions-not-authority ()
  (let ((root (make-temp-file "ende-agent-definitions-" t))
        (ende-providers '(local remote))
        (ende-custom-providers ende-test--custom-providers))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert
           (ende-test--chat-config-block
            `((root ,root)
              (podman-image ,(concat "fixture@sha256:" (make-string 64 ?a)))
              (provider remote)
              (model "parent-model")
              (group inspect web_fetch)
              (resource docs :type url (include "https://docs.example.com/**"))
              (tools inspect project_info run_host_command spawn_agent)
              (set-tool-resources inspect :resources docs)
              (restrict-host-commands "git")
              (agent-config worker
                            (tools inspect)
                            (set-tool-resources inspect :resources docs))
              (agent-config idle)
              (agent-config prepared (restrict-host-commands "emacs"))
              (agent-config host
                            (root ,root)
                            (restrict-host-commands "emacs")
                            (tools run_host_command))
              (spawn-agent-config worker)))
           "* Topic\n** Question\n")
          (let* ((document (ende-chat--build-document))
                 (question (car (last (ende-chat--document-headlines document))))
                 (environment
                  (ende-chat-config-resolve-environment
                   (ende-chat--document-tree document)
                   (ende-chat--document-parent document) question))
                 (parent (plist-get environment :access-policy))
                 (registry (plist-get environment :registry))
                 (worker (cdr (assq 'worker registry)))
                 (idle (cdr (assq 'idle registry))))
            (dolist (name '(prepared host))
              (let ((policy (cdr (assq name registry))))
                (should (equal (plist-get policy :host-command-policy)
                               '(:restricted t :open ("emacs") :fixed nil)))
                (should (eq (not (null (memq 'run_host_command
                                            (plist-get policy :active-tools))))
                            (eq name 'host)))))
            (should (equal (plist-get parent :root)
                           (ende-project-normalize-root root)))
            (should (equal (plist-get parent :tool-resources)
                           '((web_fetch docs))))
            (should-not (cl-set-exclusive-or (plist-get worker :active-tools)
                                             (ende-test--work-tools '(web_fetch))))
            (should (equal (plist-get worker :tool-resources)
                           '((web_fetch docs))))
            (should (equal (plist-get idle :active-tools) (ende-test--work-tools)))
            (should-not (plist-get idle :tool-resources))
            (dolist (policy (list worker idle))
              (should policy)
              (should (equal (cdr (assq 'inspect (plist-get policy :groups)))
                             '(web_fetch)))
              (should (equal (plist-get
                              (cdr (assq 'docs (plist-get policy :resources)))
                              :include)
                             '("https://docs.example.com/**")))
              (dolist (field '(:root :podman-image :provider :model
                                    :spawn-roles))
                (should-not (plist-get policy field)))
              (should (eq (plist-get policy :host-command-policy) :inactive)))))
      (delete-directory root t))))

(ert-deftest ende-test/agent-config-local-definitions-override-visible-scope ()
  (let ((root (make-temp-file "ende-agent-overrides-" t)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert
           (ende-test--chat-config-block
            `((root ,root)
              (group inspect project_info)
              (resource source (include "doc/**"))
              (agent-config worker
                            (root ,root)
                            (tools inspect)
                            (set-tool-resources inspect :resources source)
                            (group inspect read_file)
                            (resource source (include "src/**")))
              (agent-config observer
                            (root ,root)
                            (tools inspect)
                            (set-tool-resources inspect :resources source))))
           "* Earlier sibling\n"
           (ende-test--chat-config-block
            '((group inspect edit_file)
              (resource source (include "private/**"))
              (group hidden edit_file)
              (resource hidden (include "secret/**"))))
           "* Topic\n"
           (ende-test--chat-config-block
            '((group inspect file_info read_file)
              (resource source (include "**/*.el"))))
           "** Question\n"
           (ende-test--chat-config-block
            '((resource source (include "lib/**")))))
          (let* ((document (ende-chat--build-document))
                 (question (car (last (ende-chat--document-headlines document))))
                 (environment
                  (ende-chat-config-resolve-environment
                   (ende-chat--document-tree document)
                   (ende-chat--document-parent document) question))
                 (parent (plist-get environment :access-policy))
                 (registry (plist-get environment :registry))
                 (worker (cdr (assq 'worker registry)))
                 (observer (cdr (assq 'observer registry))))
            (should-not (cl-set-exclusive-or (plist-get worker :active-tools)
                                             (ende-test--work-tools '(read_file))))
            (should (equal (cdr (assq 'inspect (plist-get worker :groups)))
                           '(read_file)))
            (should (equal (plist-get worker :tool-resources)
                           '((read_file source))))
            (should (equal (plist-get
                            (cdr (assq 'source (plist-get worker :resources)))
                            :include)
                           '("src/**")))
            (should-not (cl-set-exclusive-or
                         (plist-get observer :active-tools)
                         (ende-test--work-tools '(file_info read_file))))
            (should (= (length (plist-get observer :tool-resources)) 2))
            (dolist (tool '(file_info read_file))
              (should (equal (cdr (assq tool (plist-get observer :tool-resources)))
                             '(source))))
            (should-not (plist-get parent :tool-resources))
            (dolist (policy (list parent observer))
              (should-not (cl-set-exclusive-or
                           (cdr (assq 'inspect (plist-get policy :groups)))
                           '(file_info read_file)))
              (should (equal (plist-get
                              (cdr (assq 'source (plist-get policy :resources)))
                              :include)
                             '("lib/**"))))
            (dolist (policy (list parent worker observer))
              (should-not (assq 'hidden (plist-get policy :groups)))
              (should-not (assq 'hidden (plist-get policy :resources))))))
      (delete-directory root t))))

(ert-deftest ende-test/agent-config-freezes-provider-and-model-selection ()
  (let ((ende-providers '(local remote))
        (ende-custom-providers ende-test--custom-providers))
    (with-temp-buffer
      (insert (concat "#+begin_ende\n"
                      "(tools spawn_agent)\n"
                      "(agent-config worker (provider remote) (model \"child-model\"))\n"
                      "(spawn-agent-config worker)\n"
                      "#+end_ende\n* Topic\n** Question\n"))
      (org-mode)
      (let* ((document (ende-chat--build-document))
             (question (car (last (ende-chat--document-headlines document))))
             (environment
              (ende-chat-config-resolve-environment
               (ende-chat--document-tree document)
               (ende-chat--document-parent document) question))
             (worker (cdr (assq 'worker (plist-get environment :registry))))
             (presentation (ende-chat-config-capabilities environment)))
        (should (eq (plist-get worker :provider) 'remote))
        (should (equal (plist-get worker :model) "child-model"))
        (let ((shown (cdr (assq 'worker
                                (cdr (assq 'agents (cdr (read presentation))))))))
          (should (equal (assq 'provider shown) '(provider remote)))
          (should (equal (assq 'model shown) '(model "child-model"))))))))

(ert-deftest ende-test/agent-config-freezes-effort-on-the-resolved-child-model ()
  (let* ((ende-providers '(remote))
         (ende-custom-providers
          (ende-test--custom-profile
           'remote :models '("parent" "child") :reasoning-effort "low"
           :model-settings '(("child" :reasoning-effort "medium"))
           :controls '((:reasoning-effort :path ("reasoning" "effort")
                                          :values (("low" . 1) ("medium" . 2) ("max" . 3))))))
         (template (ende-provider-profile-for-model 'remote "parent"))
         (family (ende--make-job-family :inference-template template))
         (env (ende-test--agent-environment
               '(tools spawn_agent) '(spawn-agent-config worker reviewer)
               '(agent-config worker (provider remote) (model "child" :reasoning-effort "max"))
               '(agent-config reviewer (model "parent" :reasoning-effort "max") (model "child"))
               '(agent-config inherited)))
         (registry (ende-agent-freeze-registry family (plist-get env :registry)))
         (agents (cdr (assq 'agents (cdr (read (ende-chat-config-capabilities env)))))))
    (should (equal (assq 'model (alist-get 'worker agents)) '(model "child" :reasoning-effort "max")))
    (should (equal (assq 'model (alist-get 'reviewer agents)) '(model "child")))
    ;; Changing the live settings after capture cannot change these requests.
    (let ((ende-custom-providers nil))
      (dolist (case '((worker "child" "max" 3) (reviewer "child" "medium" 2) (inherited "parent" "low" 1)))
        (pcase-let* ((`(,role ,model ,effort ,wire) case)
                     (profile (ende-agent-profile-for-policy family (alist-get role registry)))
                     (body (ende-llm--request-body '(("user" . "Check")) profile)))
          (should (equal (alist-get :model body) model))
          (should (equal (plist-get profile :reasoning-effort) effort))
          (should (equal (alist-get :effort (alist-get :reasoning body)) wire)))))
    (should (equal (plist-get template :reasoning-effort) "low"))
    (should (equal (plist-get (ende-provider-profile-for-model 'remote "child") :reasoning-effort) "medium"))))

(ert-deftest ende-test/agent-config-rejects-invalid-or-ineffective-effort ()
  (should-error (ende-test--agent-environment '(model "parent" :reasoning-effort "max")))
  (dolist (options '((:reasoning-effort) (:reasoning-effort nil) (:reasoning-effort 3)
                     (:reasoning-effort " \t") (:other "max") (:reasoning-effort "max" :reasoning-effort "low")))
    (should-error (ende-test--agent-environment `(agent-config worker (model "child" ,@options)))))
  (let ((ende-providers '(deepseek))
        (ende-builtin-provider-settings '((deepseek :models ("deepseek-flash" "unmapped") :thinking on))))
    (dolist (case '(("deepseek-flash" "unsupported") ("deepseek-flash" "none") ("unmapped" "max")))
      (should-error (ende-agent-profile-from-template
                     '(:name deepseek) (list :model (car case) :reasoning-effort (cadr case)))))
    (let ((ende-builtin-provider-settings '((deepseek :models ("deepseek-flash") :thinking off))))
      (should-error (ende-agent-profile-from-template
                     '(:name deepseek) '(:model "deepseek-flash" :reasoning-effort "high"))))))

(ert-deftest ende-test/agent-config-validates-every-model-choice-with-source-context ()
  (ende-test--with-project (root)
    (let* ((default-directory (file-name-as-directory root))
           (family (ende--make-job-family :inference-template (ende-provider-profile 'local)))
           (file (expand-file-name "choices.el")))
      (with-temp-file file
        (insert "; The second choice has no supported effort control.\n"
                "(models (\"test-model\") (\"unmapped\" :provider remote :reasoning-effort \"max\"))\n"))
      (let* ((ende-providers '(local remote))
             (env (ende-test--agent-environment '(agent-config worker (config "choices.el"))))
             (failure (should-error (ende-agent-freeze-registry family (plist-get env :registry))))
             (message (error-message-string failure)))
        (should (string-search "unmapped" message))
        (should (string-search (concat file ":2") message))))))

(ert-deftest ende-test/agent-config-nearer-definition-replaces-and-sibling-is-hidden ()
  (let ((root-a (make-temp-file "ende-agent-a-" t))
        (root-b (make-temp-file "ende-agent-b-" t)))
    (unwind-protect
        (with-temp-buffer
          (insert
           (format
            (concat "#+begin_ende\n(agent-config worker (root %S) (purpose \"Old purpose\"))\n"
                    "#+end_ende\n* Earlier sibling\n"
                    "#+begin_ende\n(agent-config secret (root %S) (purpose \"Private purpose\"))\n"
                    "#+end_ende\n* Current\n"
                    "#+begin_ende\n(spawn-agent-config worker)\n"
                    "#+end_ende\n** Question\n"
                    "#+begin_ende\n(agent-config worker (root %S) (purpose \"Local purpose\"))\n"
                    "#+end_ende\n*** Child\n"
                    "#+begin_ende\n(agent-config idle)\n#+end_ende\n")
            root-a root-b root-b))
          (org-mode)
          (let* ((document (ende-chat--build-document))
                 (child (car (last (ende-chat--document-headlines document))))
                 (environment
                  (ende-chat-config-resolve-environment
                   (ende-chat--document-tree document)
                   (ende-chat--document-parent document) child))
                 (registry (plist-get environment :registry)))
            (should (equal (plist-get (cdr (assq 'worker registry)) :root)
                           (file-name-as-directory
                            (ende-project-normalize-root root-b))))
            (should (assq 'idle registry))
            (let ((shown (ende-chat-config-capabilities environment)))
              (should (string-search "Local purpose" shown))
              (should-not (string-search "Old purpose" shown))
              (should-not (string-search "Private purpose" shown))
              (should-not (string-search "secret" shown)))
            (should (equal
                     (ende-chat-config-resolve
                      (ende-chat--document-tree document)
                      (ende-chat--document-parent document) child)
                     (plist-get environment :access-policy)))
            (should-not (assq 'secret registry))))
      (delete-directory root-a t)
      (delete-directory root-b t))))

(ert-deftest ende-test/agent-config-validation-is-eager-and-isolated ()
  (let ((root (make-temp-file "ende-agent-validation-" t)))
    (unwind-protect
        (with-temp-buffer
          (insert
           (format (concat "#+begin_ende\n(root %S)\n"
                           "(resource project (include \"**\"))\n"
                           "(tools read_file)\n"
                           "(set-tool-resources read_file :resources project)\n"
                           "(agent-config unused (tools read_file))\n"
                           "#+end_ende\n* Topic\n** Question\n")
                   root))
          (org-mode)
          (let* ((document (ende-chat--build-document))
                 (question (car (last (ende-chat--document-headlines document)))))
            (let ((policy
                   (ende-chat-config-resolve
                    (ende-chat--document-tree document)
                    (ende-chat--document-parent document) question)))
              (should (memq 'read_file (plist-get policy :active-tools)))
              (should (equal (plist-get policy :tool-resources)
                             '((read_file project)))))
            (should-error
             (ende-chat-config-resolve-environment
              (ende-chat--document-tree document)
              (ende-chat--document-parent document) question)
             :type 'error)))
      (delete-directory root t))))

(ert-deftest ende-test/agent-config-unknown-selection-is-environment-only ()
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block '((spawn-agent-config missing)))
            "* Question\n")
    (let* ((document (ende-chat--build-document))
           (question (car (ende-chat--document-headlines document)))
           (tree (ende-chat--document-tree document))
           (parents (ende-chat--document-parent document)))
      (should (equal (plist-get (ende-chat-config-resolve tree parents question) :spawn-roles)
                     '(missing)))
      (should-error (ende-chat-config-resolve-environment tree parents question)
                    :type 'error))))

(ert-deftest ende-test/agent-config-policy-only-rejects-invalid-structure ()
  (dolist (form '((agent-config)
                  (agent-config worker malformed)
                  (agent-config worker (agent-config nested))))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block (list form)) "* Question\n")
      (let ((document (ende-chat--build-document)))
        (should-error
         (ende-chat-config-resolve
          (ende-chat--document-tree document)
          (ende-chat--document-parent document)
          (car (ende-chat--document-headlines document)))
         :type 'error)))))

(ert-deftest ende-test/evidence-tools-cannot-be-granted-by-configuration ()
  (dolist (forms '(((tools list_evidence))
                   ((agent-config reader (tools read_evidence)) (spawn-agent-config reader))))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block forms) "* Question\n")
      (let ((document (ende-chat--build-document)))
        (should-error (ende-chat-config-resolve-environment
                       (ende-chat--document-tree document) (ende-chat--document-parent document)
                       (car (ende-chat--document-headlines document))))))))

(ert-deftest ende-test/agent-config-body-matches-ordinary-policy ()
  (let* ((ende-providers '(local remote))
         (ende-custom-providers ende-test--custom-providers)
         (body '((tools inspect)
                 (set-tool-resources inspect :resources docs)
                 (clear-tools)
                 (tools inspect)
                 (clear-tool-resources)
                 (add-tool-resources inspect :resources docs)
                 (provider local)
                 (model "first")
                 (provider remote)
                 (model "final")
                 (restrict-host-commands "git")
                 (group inspect web_fetch)
                 (resource docs :type url
                           (include "https://docs.example.com/**")))))
    (with-temp-buffer
      (org-mode)
      (insert
       (ende-test--chat-config-block '((restrict-host-commands "emacs")))
       "* Question\n"
       (ende-test--chat-config-block
        (append body `((agent-config worker ,@body)
                       (agent-config observer ,@body)))))
      (let* ((document (ende-chat--build-document))
             (question (car (ende-chat--document-headlines document)))
             (policy (ende-chat-config-resolve
                      (ende-chat--document-tree document)
                      (ende-chat--document-parent document) question))
             (environment
              (ende-chat-config-resolve-environment
               (ende-chat--document-tree document)
               (ende-chat--document-parent document) question)))
        (should (equal policy (plist-get environment :access-policy)))
        (dolist (name '(worker observer))
          (should (equal policy (cdr (assq name (plist-get environment :registry))))))
        (should (eq (plist-get policy :provider) 'remote))
        (should (equal (plist-get policy :model) "final"))
        (should (equal (plist-get policy :active-tools) (ende-test--work-tools '(web_fetch))))
        (should (equal (plist-get policy :tool-resources) '((web_fetch docs))))
        (should (equal (plist-get policy :host-command-policy)
                       '(:restricted t :open ("git") :fixed nil)))))))

(ert-deftest ende-test/agent-config-singleton-duplicate-rejected-in-either-body ()
  (let ((body '((restrict-host-commands "git")
                (restrict-host-commands "emacs"))))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block body) "* Question\n")
      (let ((document (ende-chat--build-document)))
        (should-error
         (ende-chat-config-resolve
          (ende-chat--document-tree document)
          (ende-chat--document-parent document)
          (car (ende-chat--document-headlines document)))
         :type 'error)))
    (with-temp-buffer
      (org-mode)
      (insert (ende-test--chat-config-block `((agent-config worker ,@body)))
              "* Question\n")
      (let ((document (ende-chat--build-document)))
        (should-error
         (ende-chat-config-resolve-environment
          (ende-chat--document-tree document)
          (ende-chat--document-parent document)
          (car (ende-chat--document-headlines document)))
         :type 'error)))))

(ert-deftest ende-test/chat-tool-config-resolves-inheritance-and-rejects-code ()
  (let* ((root (make-temp-file "ende-chat-config-" t))
         (child-root (make-temp-file "ende-chat-child-config-" t))
         (configuration
          (format
           (concat
            "#+begin_ende\n(root %S)\n"
            "(group inspect project_info list_project_files file_info read_file "
            "search_project list_project_buffers read_buffer)\n"
            "(group modify edit_file create_file)\n"
            "(resource project (include \"**\") (exclude \"private/**\"))\n"
            "(resource chat (include \"main.el\") (include \"new.el\"))\n"
            "(tools inspect)\n"
            "(set-tool-resources inspect :resources project)\n"
            "#+end_ende\n\n"
            "* Review\n** Edit\n"
            "#+begin_ende\n(root %S)\n"
            "(tools modify)\n"
            "(set-tool-resources modify :resources chat)\n"
            "(set-tool-resources read_file :resources chat)\n"
            "(add-tool-resources read_file :resources project)\n"
            "#+end_ende\n*** Inspect only\n"
            "#+begin_ende\n(clear-tools)\n(tools inspect)\n"
            "(clear-tool-resources)\n"
            "(set-tool-resources inspect :resources project)\n"
            "#+end_ende\n")
           root child-root)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "private" root))
          (make-directory (expand-file-name "private" child-root))
          (with-temp-file (expand-file-name "main.el" child-root)
            (insert "hello"))
          (with-temp-file (expand-file-name "private/secret.txt" child-root)
            (insert "secret"))
          (with-temp-buffer
            (insert configuration)
            (org-mode)
            (let* ((document (ende-chat--build-document))
                   (headlines (ende-chat--document-headlines document))
                   (edit (cl-find-if
                          (lambda (headline)
                            (equal (org-element-property :raw-value headline)
                                   "Edit"))
                          headlines))
                   (inspect-only
                    (cl-find-if
                     (lambda (headline)
                       (equal (org-element-property :raw-value headline)
                              "Inspect only"))
                     headlines))
                   (edit-config
                    (ende-chat-config-resolve
                     (ende-chat--document-tree document)
                     (ende-chat--document-parent document) edit))
                   (inspect-config
                    (ende-chat-config-resolve
                     (ende-chat--document-tree document)
                     (ende-chat--document-parent document) inspect-only)))
              (should (equal (plist-get edit-config :root)
                             (ende-project-normalize-root child-root)))
              (should (memq 'edit_file
                            (plist-get edit-config :active-tools)))
              (should (memq 'create_file
                            (plist-get edit-config :active-tools)))
              (should (equal (cdr (assq 'edit_file
                                        (plist-get edit-config
                                                   :tool-resources)))
                             '(chat)))
              (should (equal (cdr (assq 'create_file
                                        (plist-get edit-config
                                                   :tool-resources)))
                             '(chat)))
              (should (equal (cdr (assq 'read_file
                                        (plist-get edit-config
                                                   :tool-resources)))
                             '(chat project)))
              (should (equal (plist-get inspect-config :active-tools)
                             (ende-test--work-tools '(project_info list_project_files file_info read_file
                                                   search_project list_project_buffers read_buffer))))
              (should (equal (plist-get inspect-config :root)
                             (ende-project-normalize-root child-root)))
              (should-not (memq 'edit_file
                                (plist-get inspect-config :active-tools)))
              (should-not (assq 'edit_file
                                (plist-get inspect-config :tool-resources)))
              (let ((allowed
                     (ende-tool-call
                      "edit_file"
                      (list (cons "path" "main.el")
                            (cons "edits"
                                  (list (ende-test--anchor-edit
                                         "hello" "replace" "updated"))))
                      child-root edit-config)))
                (should (plist-get allowed :ok))
                (should (equal (plist-get (plist-get allowed :result) :status)
                               "applied")))
              (let* ((created
                      (ende-tool-call
                       "create_file"
                       '(("path" . "new.el") ("content" . ""))
                       child-root edit-config))
                     (result (plist-get created :result)))
                (should (plist-get created :ok))
                (should (equal (plist-get result :operation) "create"))
                (should (equal (plist-get result :status) "applied"))
                (should-not (plist-member result :change_set_id))
                (should (= (file-attribute-size
                            (file-attributes
                             (expand-file-name "new.el" child-root)))
                           0)))
              (let ((denied
                     (ende-tool-call
                      "create_file"
                      '(("path" . "private/secret.txt")
                        ("content" . "changed"))
                      child-root edit-config)))
                (should-not (plist-get denied :ok))
                (should (string-match-p "not authorized"
                                        (plist-get denied :error))))))
          (let ((ran nil))
            (should-error
             (ende-chat-config--read-forms "(#.(setq ran t))"))
            (should-not ran))
          (with-temp-buffer
            (insert "#+begin_ende\n(tools read_file)\n#+end_ende\n* Q\n")
            (org-mode)
            (let* ((document (ende-chat--build-document))
                   (question (car (ende-chat--document-headlines document))))
              (should-error
               (ende-chat-config-resolve
                (ende-chat--document-tree document)
                (ende-chat--document-parent document) question))))
          (with-temp-buffer
            (insert
             (format
              (concat "#+begin_ende\n(root %S)\n(group inspect project_info)\n"
                      "(tools inspect)\n#+end_ende\n* A\n** B\n#+begin_ende\n"
                      "(group inspect project_info)\n#+end_ende\n")
              root))
            (org-mode)
            (let* ((document (ende-chat--build-document))
                   (configuration (ende-test--chat-config-at document "B"))
                   (inherited (ende-test--chat-config-at document "A")))
              (should (equal (plist-get configuration :groups)
                             (plist-get inherited :groups)))
              (should (equal (plist-get inherited :active-tools)
                             (ende-test--work-tools '(project_info))))
              (should (equal (plist-get configuration :active-tools)
                             (ende-test--work-tools)))
              (should-not (plist-get configuration :tool-resources)))))
      (delete-directory root t)
      (delete-directory child-root t))))

(ert-deftest ende-test/chat-config-inspector-displays-resolved-policy ()
  (ende-test--with-project (root)
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert
           (ende-test--chat-config-block
            `((root ,root)
              (group development run_host_command)
              (resource project (include "*.el"))
              (tools development)))
           "* Conversation\n** Inspect me\n"
           (ende-test--chat-config-block '((restrict-host-commands "git"))))
          (ende-test--chat-goto "** Inspect me")
          (org-narrow-to-subtree)
          (save-window-excursion
            (let ((print-escape-control-characters nil))
              (ende-inspect-config-at-point))
            (with-current-buffer "*ende config*"
              (should (derived-mode-p 'special-mode))
              (should buffer-read-only)
              (goto-char (point-min))
              (should-not (search-forward "\0" nil t))
              (search-forward "Ordinary chat:")
              (let* ((policy (read (current-buffer)))
                     (project (alist-get 'project (plist-get policy :resources))))
                (should (equal (plist-get project :include-regexps)
                               (list (wildcard-to-regexp "*.el"))))
                (should (memq 'run_host_command (plist-get policy :active-tools)))
                (should (equal (plist-get policy :host-command-policy)
                               '(:restricted t :open ("git") :fixed nil)))))))
      (when (get-buffer "*ende config*")
        (kill-buffer "*ende config*")))))

(ert-deftest ende-test/chat-config-grouped-patterns-match-repeated-rules ()
  (let* ((grouped
          (ende-test--agent-environment
           '(resource notes
                      (include "*.txt" "*.org") (include "*.el")
                      (exclude "Spellbook.org" "music.org" "DONE.org"))
           '(resource docs :type url
                      (include "a.example.com" "b.example.com")
                      (exclude "https://a.example.com/old")
                      (exclude "https://a.example.com/draft" "https://b.example.com/draft"))))
         (repeated
          (ende-test--agent-environment
           '(resource notes
                      (include "*.txt") (include "*.org") (include "*.el")
                      (exclude "Spellbook.org") (exclude "music.org") (exclude "DONE.org"))
           '(resource docs :type url
                      (include "a.example.com") (include "b.example.com")
                      (exclude "https://a.example.com/old")
                      (exclude "https://a.example.com/draft")
                      (exclude "https://b.example.com/draft"))))
         (resources (plist-get (plist-get grouped :access-policy) :resources))
         (notes (alist-get 'notes resources))
         (docs (alist-get 'docs resources)))
    (should (equal grouped repeated))
    (should (ende-tools--resource-allows-p "notes.org" notes))
    (should-not (ende-tools--resource-allows-p "DONE.org" notes))
    (should (ende-tools--url-resource-allows-p
             (ende-url-normalize "https://b.example.com/public") docs))
    (should-not (ende-tools--url-resource-allows-p
                 (ende-url-normalize "https://b.example.com/draft") docs))))

(ert-deftest ende-test/chat-config-grouped-patterns-reject-invalid-rules ()
  (dolist (form '((resource files (include "*.el") (include))
                  (resource files (include "*.el") (exclude))
                  (resource files (include "*.el" . "*.org"))
                  (resource files (include "*.el" "../secret"))
                  (resource files (include "*.el") (exclude "a.el" nil))
                  (resource docs :type url (include "example.com" 42))
                  (resource docs :type url (include "example.com")
                            (exclude "https://example.com/old" "/draft"))
                  (resource docs :type url :allow-private-addresses t
                            (include "example.com" "https://*.example.com/**"))))
    (ert-info ((format "Resource: %S" form))
      (should-error (ende-test--agent-environment form)))))

(ert-deftest ende-test/chat-config-supports-rootless-typed-url-resources ()
  (let ((tool-name 'ende-test-url-policy-probe)
        (ende-test-root (make-temp-file "ende-rootless-url-" t)))
    (unwind-protect
        (progn
          ;; This fixture is deliberately test-only; production web_fetch is
          ;; registered with its implementation in the later transport step.
          (ende-tool-register
           tool-name "Test URL policy access" ende-tools--empty-object-schema
           (lambda (arguments root)
             (list :root root
                   :allowed
                   (ende-tools--url-authorized-p
                    (ende-url-normalize
                     (ende-tools--required-string arguments "url")))))
           '(:resource-kind url :requires-root nil))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((resource docs :type url
                          (include "https://*.example.com/**")
                          (exclude "https://private.example.com/**"))
                (resource exception :type url
                          (include "https://private.example.com/**"))
                (tools ,tool-name)
                (set-tool-resources ,tool-name :resources docs exception)))
             "* Conversation\n** Rootless\nFetch only policy-approved URLs.\n"
             "*** Redefined\n"
             (ende-test--chat-config-block
              '((resource docs :type url
                          (include "https://other.example/**"))))
             "The old docs grant is revoked.\n")
            (let* ((document (ende-chat--build-document))
                   (rootless (ende-test--chat-config-at document "Rootless"))
                   (redefined (ende-test--chat-config-at document "Redefined")))
              (should-not (plist-get rootless :root))
              (should (equal (plist-get rootless :active-tools)
                             (ende-test--work-tools (list tool-name))))
              (should (equal (cdr (assq tool-name
                                        (plist-get rootless :tool-resources)))
                             '(docs exception)))
              (should (equal (cdr (assq tool-name
                                        (plist-get redefined :tool-resources)))
                             '(exception)))
              (let ((default-directory ende-test-root))
                (dolist (case '(("https://a.example.com/a" t)
                                ("https://private.example.com/a" t)
                                ("https://example.com/a" nil)
                                ("https://evil-example.com/a" nil)))
                  (let* ((call (ende-tool-call
                                tool-name (list :url (car case)) nil rootless))
                         (result (plist-get call :result)))
                    (should (plist-get call :ok))
                    (should (eq (plist-get result :allowed) (cadr case)))
                    (should-not (plist-get result :root))))
                (should-not
                 (plist-get
                  (plist-get
                   (ende-tool-call
                    tool-name '(:url "https://a.example.com/")
                    nil redefined)
                   :result)
                  :allowed))
                (should
                 (plist-get
                  (plist-get
                   (ende-tool-call
                    tool-name '(:url "https://private.example.com/")
                    nil redefined)
                   :result)
                  :allowed)))))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              '((resource docs :type url (include "https://example.com/**"))
                (group files read_file)
                (tools files)
                (set-tool-resources files :resources docs)))
             "* Conversation\n** Bad\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document) "Bad")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((resource files (include "**"))
                (tools ,tool-name)
                (set-tool-resources ,tool-name :resources files)))
             "* Conversation\n** Bad\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document) "Bad")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((resource docs :type url :allow-private-addresses t
                          (include "https://*.example.com/**"))))
             "* Conversation\n** Bad\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document) "Bad"))))
      (setq ende-tools--registry
            (assq-delete-all tool-name ende-tools--registry))
      (when (file-directory-p ende-test-root)
        (delete-directory ende-test-root t)))))

(ert-deftest ende-test/chat-config-optional-resource-requirements ()
  (let ((ende-tools--registry (copy-sequence ende-tools--registry))
        (root (make-temp-file "ende-config-optional-resource-" t))
        (tool-name 'ende_test_optional_file_tool))
    (unwind-protect
        (progn
          (ende-tool-register
           tool-name "Optional file-resource test tool"
           ende-tools--empty-object-schema
           (lambda (_arguments _root) '(:ok t))
           '(:resource-kind file :requires-resources nil))
          (should-not
           (ende-tool-requires-resources (ende-tool--find tool-name)))
          (should (ende-tool-requires-resources (ende-tool--find 'read_file)))
          (should (ende-tool-requires-resources (ende-tool--find 'web_fetch)))
          (should-not (ende-tool-requires-resources
                       (ende-tool--find 'run_host_command)))
          (should-error
           (ende-tool-register
            'ende_test_invalid_resource_requirement
            "Invalid resource requirement" ende-tools--empty-object-schema
            (lambda (_arguments _root) '(:ok t))
            '(:resource-kind none :requires-resources t)))
          (dolist (assignment
                   '(nil
                     ((set-tool-resources ende_test_optional_file_tool
                                          :resources project))))
            (with-temp-buffer
              (org-mode)
              (insert
               (ende-test--chat-config-block
                (append `((root ,root)
                          (resource project (include "**"))
                          (tools ende_test_optional_file_tool))
                        assignment))
               "* Conversation\n** Tool access\n")
              (let* ((document (ende-chat--build-document))
                     (configuration
                      (ende-test--chat-config-at document "Tool access"))
                     (call (ende-tool-call
                            tool-name nil root configuration)))
                (should (memq tool-name (plist-get configuration :active-tools)))
                (should (plist-get call :ok)))))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (resource docs :type url
                          (include "https://example.com/**"))
                (tools ende_test_optional_file_tool)
                (set-tool-resources ende_test_optional_file_tool
                                    :resources docs)))
             "* Conversation\n** Tool access\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document)
                                        "Tool access")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (tools read_file)))
             "* Conversation\n** Tool access\n")
            (should-error
             (ende-test--chat-config-at (ende-chat--build-document)
                                        "Tool access"))))
      (delete-directory root t))))


(ert-deftest ende-test/chat-config-file-resources-have-independent-roots ()
  (let* ((project-a (make-temp-file "ende-config-project-a-" t))
         (project-b (make-temp-file "ende-config-project-b-" t))
         (external (make-temp-file "ende-config-external-" t))
         (project-a-file (expand-file-name "source.txt" project-a))
         (project-b-file (expand-file-name "source.txt" project-b))
         (external-file (expand-file-name "allowed/notes.txt" external))
         (missing (expand-file-name "missing" external)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory external-file) t)
          (with-temp-file project-a-file (insert "project A\n"))
          (with-temp-file project-b-file (insert "project B\n"))
          (with-temp-file external-file (insert "external\n"))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,project-a)
                (resource project (include "**"))
                (resource external :root ,external (include "allowed/**"))
                (tools read_file)
                (set-tool-resources read_file :resources project external)))
             "* Conversation\n** Original root\nRead the original root.\n"
             "** Changed root\n"
             (ende-test--chat-config-block `((root ,project-b)))
             "Read the new root and the fixed external root.\n")
            (let* ((document (ende-chat--build-document))
                   (original (ende-test--chat-config-at document "Original root"))
                   (changed (ende-test--chat-config-at document "Changed root"))
                   (project-resource
                    (cdr (assq 'project (plist-get changed :resources))))
                   (external-resource
                    (cdr (assq 'external (plist-get changed :resources)))))
              (should (equal (plist-get original :root)
                             (ende-project-normalize-root project-a)))
              (should (equal (plist-get changed :root)
                             (ende-project-normalize-root project-b)))
              (should-not (plist-get project-resource :root))
              (should (equal (plist-get external-resource :root)
                             (ende-project-normalize-root external)))
              (pcase-dolist (`(,config ,expected) `((,original "project A\n") (,changed "project B\n")))
                (let ((project-read (ende-tool-call 'read_file '(:path "source.txt") nil config))
                      (external-read (ende-tool-call 'read_file (list :path external-file) nil config)))
                  (should (plist-get project-read :ok))
                  (should (equal (plist-get (plist-get project-read :result) :content) expected))
                  (should (plist-get external-read :ok))
                  (should (equal (plist-get (plist-get external-read :result) :path)
                                 (file-truename external-file)))))))
          (dolist (forms
                   (list
                    `((resource bad :type url :root ,external
                                (include "https://example.com/**")))
                    `((resource bad :root ,missing (include "**")))
                    `((resource bad (include "**") :root ,external))
                    '((resource bad (include "../secret")))
                    '((resource bad (include "/absolute/**")))))
            (with-temp-buffer
              (org-mode)
              (insert (ende-test--chat-config-block forms)
                      "* Conversation\n** Invalid\n")
              (should-error
               (ende-test--chat-config-at (ende-chat--build-document) "Invalid")))))
      (let ((failure
             (with-temp-buffer
               (org-mode)
               (insert
                (ende-test--chat-config-block
                 `((resource bad :type url :root ,external
                             (include "https://example.com/**"))))
                "* Conversation\n** Invalid\n")
               (should-error
                (ende-test--chat-config-at
                 (ende-chat--build-document) "Invalid")))))
        (should (string-match-p
                 ":root is only valid for file resources"
                 (error-message-string failure))))
      (dolist (directory (list project-a project-b external))
        (when (file-directory-p directory)
          (delete-directory directory t))))))

(ert-deftest ende-test/chat-patch-uses-only-apply-patch-grants ()
  (let* ((root (make-temp-file "ende-patch-policy-" t))
         (source (expand-file-name "src/main.txt" root))
         (added (expand-file-name "src/new.txt" root))
         (mixed-delete (expand-file-name "tmp/mixed.txt" root))
         (hidden-delete (expand-file-name "tmp/hidden.txt" root))
         (denied-delete (expand-file-name "tmp/denied.txt" root)))
    (unwind-protect
        (ende-test--with-private-trash
          (make-directory (file-name-directory source) t)
          (make-directory (file-name-directory mixed-delete) t)
          (with-temp-file source (insert "before\nold\n"))
          (dolist (path (list mixed-delete hidden-delete denied-delete))
            (with-temp-file path (insert "remove me\n")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (resource source (include "src/**"))
                (resource disposable (include "tmp/**"))
                (resource narrow-delete (include "tmp/direct.txt"))
                (set-tool-resources apply_patch :resources source disposable)))
             "* Conversation\n** Mixed\n"
             (ende-test--chat-config-block '((tools apply_patch)))
             "Apply a fully granted patch.\n"
             "** Hide delete\n"
             (ende-test--chat-config-block
              '((tools apply_patch delete_file)
                (set-tool-resources delete_file :resources narrow-delete)))
             "*** Clear exposure only\n"
             (ende-test--chat-config-block '((clear-tools) (tools apply_patch)))
             "Delete through the patch's retained grant.\n"
             "** Remove delete grant\n"
             (ende-test--chat-config-block
              '((tools apply_patch)
                (clear-tool-resources)
                (set-tool-resources apply_patch :resources source disposable)))
             "A patch grant alone permits patch operations.\n")
            (let* ((document (ende-chat--build-document))
                   (mixed (ende-test--chat-config-at document "Mixed"))
                   (exposed (ende-test--chat-config-at document "Hide delete"))
                   (hidden (ende-test--chat-config-at
                            document "Clear exposure only"))
                   (missing (ende-test--chat-config-at
                             document "Remove delete grant"))
                   (patch
                    (concat "*** Begin Patch\n"
                            "*** Update File: src/main.txt\n@@\n before\n-old\n+new\n"
                            "*** Add File: src/new.txt\n+created\n"
                            "*** Delete File: tmp/mixed.txt\n"
                            "*** End Patch\n")))
              (should (equal (plist-get mixed :active-tools)
                             (ende-test--work-tools '(apply_patch))))
              (should (equal (plist-get exposed :active-tools)
                             (ende-test--work-tools '(apply_patch delete_file))))
              (should (equal (plist-get hidden :active-tools)
                             (ende-test--work-tools '(apply_patch))))
              (let ((result (ende-tool-call
                             'apply_patch (list :patch patch) root mixed)))
                (should (plist-get result :ok))
                (should (file-exists-p added))
                (should-not (file-exists-p mixed-delete)))
              (let ((hidden-patch
                     "*** Begin Patch\n*** Delete File: tmp/hidden.txt\n*** End Patch"))
                (let ((direct (ende-tool-call
                               'delete_file '(:path "tmp/hidden.txt") root exposed))
                      (applied (ende-tool-call
                                'apply_patch (list :patch hidden-patch)
                                root hidden)))
                  (should-not (plist-get direct :ok))
                  (should (string-match-p "not authorized"
                                          (plist-get direct :error)))
                  (should (plist-get applied :ok))
                  (should-not (file-exists-p hidden-delete))))
              (let ((delete-only-patch
                     "*** Begin Patch\n*** Delete File: tmp/denied.txt\n*** End Patch"))
                (let ((applied (ende-tool-call
                                'apply_patch (list :patch delete-only-patch)
                                root missing)))
                  (should (plist-get applied :ok))
                  (should-not (file-exists-p denied-delete)))))))
      (when (file-directory-p root)
        (delete-directory root t)))))



(ert-deftest ende-test/chat-config-definitions-can-remain-unused ()
  (let* ((root (make-temp-file "ende-config-library-" t))
         (cases '(("** No tools" nil)
                  ("** Inspect" (project_info list_project_files read_file))
                  ("*** Clear tools" nil)
                  ("*** Redefine active" nil)
                  ("*** Redefine unused" (project_info list_project_files read_file))
                  ("** Direct tools" (read_file))
                  ("** Direct grants" (read_file))
                  ("** Information" (project_info))
                  ("** Redefine only" nil)))
         (catalog (ende-tool-definitions))
         (catalog-names (ende-test--tool-definition-names catalog))
         (previous-definitions nil))
    (ende-test--reset)
    (unwind-protect
        (let ((ende-llm-function
               (ende-test--fake-llm (make-list (length cases) "Available tools described."))))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (group inspect project_info list_project_files read_file)
                (group modify edit_file create_file)
                (resource project (include "bla.org"))
                (resource unused (include "unused/**"))))
             "* Conversation\n** No tools\nWhich tools are available?\n"
             "** Inspect\n"
             (ende-test--chat-config-block
              '((tools inspect) (set-tool-resources inspect :resources project)))
             "Which tools are available?\n*** Clear tools\n"
             (ende-test--chat-config-block '((clear-tools)))
             "Which tools are available?\n*** Redefine active\n"
             (ende-test--chat-config-block '((group inspect read_file)))
             "Which tools are available?\n*** Redefine unused\n"
             (ende-test--chat-config-block
              '((group modify file_info) (resource unused (include "other/**"))))
             "Which tools are available?\n** Direct tools\n"
             (ende-test--chat-config-block
              '((tools read_file) (set-tool-resources read_file :resources project)))
             "Which tools are available?\n** Direct grants\n"
             (ende-test--chat-config-block
              '((group inspect read_file)
                (tools inspect)
                (set-tool-resources read_file :resources project)))
             "Which tools are available?\n** Information\n"
             (ende-test--chat-config-block '((tools project_info)))
             "Which tools are available?\n** Redefine only\n"
             (ende-test--chat-config-block
              '((group inspect file_info) (resource project (include "other.org"))))
             "Which tools are available?\n")
            (dolist (case cases)
              (ert-info ((car case))
                (ende-test--chat-goto (car case))
                (let ((configuration
                       (ende-test--chat-config-at
                        (ende-chat--build-document)
                        (org-get-heading t t t t))))
                  (should (equal (plist-get configuration :active-tools)
                                 (ende-test--work-tools (cadr case))))
                  (should (assq 'modify (plist-get configuration :groups)))
                  (should (assq 'unused (plist-get configuration :resources)))
                  (when (equal (car case) "** No tools")
                    (let ((denied
                           (ende-tool-call 'read_file nil root configuration)))
                      (should-not (plist-get denied :ok))
                      (should (string-match-p "not active"
                                              (plist-get denied :error)))))
                  (let ((job (ende-ask)))
                    (ende-test--wait-for (lambda () (ende-job-terminal-p job)) :timeout 2)
                    (should (eq (ende-job-state job) 'completed)))
                  (let* ((options (plist-get (car (last ende-test--calls)) :options))
                         (definitions (plist-get options :tool-definitions))
                         (names (ende-test--tool-definition-names definitions)))
                    (should (equal (sort (copy-sequence names) #'string<)
                                   (sort (copy-sequence catalog-names) #'string<)))
                    (should (equal (json-encode definitions) (json-encode catalog)))
                    (when previous-definitions
                      (should (equal (json-encode definitions) (json-encode previous-definitions))))
                    (setq previous-definitions (copy-tree definitions))))))))
      (ende-test--reset)
      (delete-directory root t))))



(ert-deftest ende-test/chat-config-redefinitions-follow-the-org-tree ()
  (let ((root (make-temp-file "ende-config-scopes-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src/private" root) t)
          (dolist (path '("main.el" "src/public.el" "src/private/secret.el"))
            (with-temp-file (expand-file-name path root)
              (insert "source\n")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (group inspect project_info read_file search_project)
                (resource project (include "**") (exclude "src/private/**"))
                (tools inspect)
                (set-tool-resources inspect :resources project)))
             "* Conversation\n** Original\nInspect.\n** Changed\n"
             (ende-test--chat-config-block
              '((tools inspect)
                (set-tool-resources inspect :resources project)
                (resource project (include "src/**") (exclude "src/private/**"))
                (group inspect project_info read_file)))
             "Inspect sources.\n*** Descendant\nContinue.\n"
             "*** Information only\n"
             (ende-test--chat-config-block
              '((group inspect project_info) (tools inspect)))
             "Describe the project.\n** Agent: Reply\n"
             ":PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\nSaved answer.\n"
             "** Next\nContinue.\n* Other conversation\nInspect.\n")
            (let ((document (ende-chat--build-document)))
              ;; Resolve children first to catch shared-state mutation.
              (dolist (case
                       '(("Information only" (project_info) nil)
                         ("Descendant" (project_info read_file) ("src/public.el"))
                         ("Changed" (project_info read_file) ("src/public.el"))
                         ("Next" (project_info read_file search_project)
                          ("main.el" "src/public.el"))
                         ("Original" (project_info read_file search_project)
                          ("main.el" "src/public.el"))
                         ("Other conversation" (project_info read_file search_project)
                          ("main.el" "src/public.el"))))
                (ert-info ((car case))
                  (let* ((configuration
                          (ende-test--chat-config-at document (car case)))
                         (active (cadr case))
                         (allowed (caddr case)))
                    (should (equal (plist-get configuration :active-tools)
                                   (ende-test--work-tools active)))
                    (should (equal (cdr (assq 'inspect
                                              (plist-get configuration :groups)))
                                   active))
                    (should (equal configuration
                                   (ende-test--chat-config-at document (car case))))
                    (should (plist-get
                             (ende-test--tool-call 'project_info nil root configuration)
                             :ok))
                    (dolist (path '("main.el" "src/public.el" "src/private/secret.el"))
                      (let ((result (ende-tool-call 'read_file (list :path path)
                                                    root configuration)))
                        (should (eq (not (null (plist-get result :ok)))
                                    (not (null (member path allowed)))))))))))))
      (delete-directory root t))))



(ert-deftest ende-test/chat-config-group-replacement-preserves-independent-grants ()
  (let ((root (make-temp-file "ende-config-origins-" t)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert
           (ende-test--chat-config-block
            `((root ,root)
              (group changing read_file search_project file_info)
              (group stable read_file list_project_files)
              (resource broad (include "**"))
              (resource safe (include "safe.el"))
              (resource direct (include "direct.el"))
              (resource replacement (include "new.el"))
              (tools changing stable search_project)
              (set-tool-resources changing :resources broad)
              (add-tool-resources stable :resources safe)
              (add-tool-resources search_project :resources direct)
              (add-tool-resources read_file :resources broad)))
           "* Conversation\n** Replace group\n"
           (ende-test--chat-config-block
            '((group changing project_info read_buffer)
              (tools changing)
              (set-tool-resources changing :resources replacement)))
           "Inspect.\n*** Revoke broad\n"
           (ende-test--chat-config-block
            '((resource broad (include "**"))))
           "Inspect safely.\n")
          (let* ((document (ende-chat--build-document))
                 (replacement (ende-test--chat-config-at document "Replace group"))
                 (revoked (ende-test--chat-config-at document "Revoke broad")))
            (dolist (configuration (list replacement revoked))
              (should (equal (plist-get configuration :active-tools)
                             (ende-test--work-tools '(read_file list_project_files search_project
                                                      project_info read_buffer))))
              (let ((assignments (plist-get configuration :tool-resources)))
                (should-not (assq 'file_info assignments))
                (should (equal (cdr (assq 'search_project assignments)) '(direct)))
                (should (equal (cdr (assq 'list_project_files assignments)) '(safe)))
                (should (equal (cdr (assq 'read_buffer assignments)) '(replacement)))))
            (should (equal (cdr (assq 'read_file
                                      (plist-get replacement :tool-resources)))
                           '(safe broad)))
            (should (equal (cdr (assq 'read_file
                                      (plist-get revoked :tool-resources)))
                           '(safe)))
            (should-not (plist-member replacement :grants))
            (should-not (plist-member replacement :active-targets))))
      (delete-directory root t))))



(ert-deftest ende-test/chat-config-resource-replacement-requires-selective-renewal ()
  (let ((root (make-temp-file "ende-config-resources-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "private" root))
          (dolist (path '("public.el" "private/secret.el"))
            (with-temp-file (expand-file-name path root)
              (insert "TOKEN\n")))
          (with-temp-buffer
            (org-mode)
            (insert
             (ende-test--chat-config-block
              `((root ,root)
                (group readers read_file)
                (group metadata file_info)
                (resource project (include "**"))
                (resource retained (include "public.el"))
                (tools readers metadata search_project)
                (set-tool-resources readers metadata search_project :resources project)
                (add-tool-resources readers metadata search_project :resources retained)))
             "* Conversation\n** Revoke\n"
             (ende-test--chat-config-block
              '((resource project (include "private/**"))))
             "Only public access remains.\n*** Renew readers\n"
             (ende-test--chat-config-block
              '((add-tool-resources readers :resources project)
                (resource unused (include "unused/**"))))
             "Read private sources too.\n** Reset access\n"
             (ende-test--chat-config-block
              '((resource project (include "private/**"))
                (clear-tools)
                (tools readers)
                (clear-tool-resources)
                (set-tool-resources readers :resources project)))
             "Only read private sources.\n")
            (let ((document (ende-chat--build-document)))
              (dolist (case '(("Revoke" (retained) (retained) nil)
                              ("Renew readers" (retained project) (retained) t)
                              ("Reset access" (project) nil t)))
                (ert-info ((car case))
                  (let* ((configuration
                          (ende-test--chat-config-at document (car case)))
                         (assignments (plist-get configuration :tool-resources)))
                    (should (equal (cdr (assq 'read_file assignments)) (cadr case)))
                    (dolist (tool '(file_info search_project))
                      (should (equal (cdr (assq tool assignments)) (caddr case))))
                    (should (eq (plist-get
                                 (ende-tool-call 'read_file
                                                 '(:path "private/secret.el")
                                                 root configuration)
                                 :ok)
                                (nth 3 case)))
                    (should-not (plist-get
                                 (ende-test--tool-call 'file_info
                                                 '(:path "private/secret.el")
                                                 root configuration)
                                 :ok))
                    (when (caddr case)
                      (let* ((call (ende-test--tool-call 'search_project '(:query "TOKEN")
                                                         root configuration))
                             (files (plist-get (plist-get call :result) :files)))
                        (should (plist-get call :ok))
                        (should (= (length files) 1))
                        (should (equal (plist-get (aref files 0) :path) "public.el"))
                        (should (= (length (plist-get (aref files 0) :matches)) 1))))))))))
      (delete-directory root t))))



(ert-deftest ende-test/chat-config-rejects-overlapping-resource-sets ()
  (ende-test--with-project (root)
    (let ((default-directory (file-name-as-directory root)))
      (with-temp-file "base.el"
        (insert "(set-tool-resources inspect :resources project docs)\n"))
      (with-temp-buffer
        (org-mode)
        (setq buffer-file-name (expand-file-name "chat.org"))
        (insert (ende-test--chat-config-block
                 '((config "base.el")
                   (set-tool-resources edit_file :resources docs)
                   (set-tool-resources search_project :resources project)
                   (set-tool-resources read_file search_project file_info :resources docs)
                   (group inspect read_file file_info list_project_files)
                   (resource project (include "**"))
                   (resource docs (include "*.org")))))
        (let ((message (error-message-string
                        (should-error (ende-chat--environment (ende-chat--build-document) nil)))))
          (should (string-search
                   (format (concat "set-tool-resources used on a tool multiple times in the same block\n"
                                   "  Tools: read_file, search_project, file_info\n"
                                   "      - set at %s:1 <- %s:2: inspect → project docs\n"
                                   "      - set at %s:4: search_project → project\n"
                                   "      - set at %s:5: read_file search_project file_info → docs")
                           (file-truename "base.el") buffer-file-name buffer-file-name buffer-file-name)
                   message)))))))

(ert-deftest ende-test/agent-config-rejects-set-after-overlapping-add ()
  (let* ((failure (should-error
                   (ende-test--agent-environment
                    '(group first read_file file_info)
                    '(group second file_info search_project)
                    '(resource narrow (include "main.el"))
                    '(resource extra (include "other.el"))
                    '(agent-config worker
                                   (add-tool-resources second :resources extra)
                                   (set-tool-resources first :resources narrow)))))
         (message (error-message-string failure)))
    (should (string-search (concat "set-tool-resources would overwrite resources added earlier in this block\n"
                                   "  Tools: file_info\n")
                           message))
    (should (string-match-p "- add at .*:6: second → extra\n      - set at .*:6: first → narrow" message))
    (should (string-search "in agent-config worker" message))))

(ert-deftest ende-test/chat-config-assignment-operations-remain-ordered ()
  (let ((root (make-temp-file "ende-config-order-" t)))
    (unwind-protect
        (dolist (case
                 '((nil (wide) (wide) (wide))
                   (((set-tool-resources first :resources narrow)
                     (add-tool-resources second :resources extra))
                    (narrow) (narrow extra) (wide extra))
                   (((add-tool-resources second :resources extra)
                     (add-tool-resources first :resources narrow))
                    (wide narrow) (wide extra narrow) (wide extra))
                   (((clear-tool-resources)
                     (set-tool-resources first second :resources narrow))
                    (narrow) (narrow) (narrow))))
          (ert-info ((format "Operations: %S" (car case)))
            (with-temp-buffer
              (org-mode)
              (insert
               (ende-test--chat-config-block
                `((root ,root)
                  (group first read_file file_info)
                  (group second file_info search_project)
                  (resource wide (include "**"))
                  (resource narrow (include "main.el"))
                  (resource extra (include "other.el"))
                  (tools first second)
                  (set-tool-resources first second :resources wide)))
               "* Conversation\n** Operations\n"
               (ende-test--chat-config-block (car case))
               "Inspect.\n*** Replace second\n"
               (ende-test--chat-config-block
                '((group second project_info) (tools second)))
               "Inspect again.\n")
              (let* ((document (ende-chat--build-document))
                     (configuration (ende-test--chat-config-at document "Operations"))
                     (replacement (ende-test--chat-config-at document "Replace second")))
                (cl-mapc (lambda (tool expected)
                           (should (equal (cdr (assq tool (plist-get configuration
                                                                     :tool-resources)))
                                          expected)))
                         '(read_file file_info search_project) (cdr case))
                (should (equal (plist-get replacement :active-tools)
                               (ende-test--work-tools '(read_file file_info project_info))))
                (dolist (tool '(read_file file_info))
                  (should (equal (cdr (assq tool (plist-get replacement :tool-resources)))
                                 (cadr case))))
                (should-not (assq 'search_project
                                  (plist-get replacement :tool-resources)))))))
      (delete-directory root t))))



(ert-deftest ende-test/chat-config-rejects-incomplete-or-ambiguous-permissions ()
  (let ((root (make-temp-file "ende-config-invalid-" t)))
    (unwind-protect
        (dolist
            (case
             '((((group inspect read_file) (tools inspect)) "no assigned resources")
               (((group inspect read_file) (tools read_file)) "no assigned resources")
               (((group inspect read_file) (tools inspect)
                 (set-tool-resources inspect :resources project)
                 (clear-tool-resources)) "no assigned resources")
               (((set-tool-resources inspect :resources project)
                 (set-tool-resources inspect :resources project))
                "set-tool-resources used on a tool multiple times")
               (((resource project (include "**"))) "resource redefinition revoked project")
               (((group inspect project_info) (group inspect read_file)) "defined twice")
               (((resource project (include "**"))
                 (resource project (include "public/**"))) "defined twice")
               (((group read_file project_info)) "conflicts with registered tool")
               (((tools edit_file)) "no assigned resources")))
          (ert-info ((format "Invalid operations: %S" (car case)))
            (ende-test--reset)
            (let ((ende-llm-function (ende-test--fake-llm '("Must not be requested"))))
              (with-temp-buffer
                (org-mode)
                (insert
                 (ende-test--chat-config-block
                  `((root ,root)
                    (group inspect read_file)
                    (resource project (include "**"))
                    (tools inspect)
                    (set-tool-resources inspect :resources project)))
                 "* Question\n"
                 (ende-test--chat-config-block (car case))
                 "Inspect.\n")
                (let ((failure
                       (should-error
                        (ende-test--chat-config-at (ende-chat--build-document) "Question"))))
                  (should (string-match-p (cadr case) (error-message-string failure))))
                (ende-test--chat-goto "* Question")
                (let ((job (ende-ask)))
                  (should (eq (ende-job-state job) 'failed))
                  (should (string-match-p
                           (cadr case)
                           (ende-error-display-message (ende-job-error job)))))
                (should-not ende-test--calls)))))
      (ende-test--reset)
      (delete-directory root t))))



(ert-deftest ende-test/chat-ask-checks-live-model-choices-at-start ()
  (let* ((valid (make-string 512 ?z)) (unsafe (concat valid "z"))
         (ende-providers '(local remote)) ; No static catalog for remote.
         (ende-test--title-prelude t))
    ;; Both breaking and repairing the config while queued take effect.
    (dolist (live (list unsafe valid))
      (ende-test--reset)
      (let ((initial (if (equal live unsafe) valid unsafe))
            (ende--queue-suspended t)
            (ende-llm-function (ende-test--fake-llm '(:stall) t)))
        (ende-test--with-buffer
          (concat (ende-test--chat-config-block
                   `((tools spawn_agent) (spawn-agent-config worker)
                     (agent-config worker (models ("first") (,initial) :provider remote))))
                  "* Question\nCheck.\n")
          (org-mode)
          (ende-test--chat-goto "* Question")
          (let ((job (ende-ask)))
            (should (eq (ende-job-state job) 'queued))
            (ende-test--chat-goto "** Agent: Reply")
            (should (equal (org-entry-get nil ende-chat-state-property) "pending"))
            (goto-char (point-min))
            (search-forward initial)
            (replace-match live t t)
            (setq ende--queue-suspended nil)
            (ende-process-next)
            (if (equal live valid)
                (progn
                  (should (eq (ende-job-state job) 'running))
                  (should (= (length ende-test--calls) 1))
                  (ende-abort-queue))
              (should (eq (ende-job-state job) 'failed))
              (should-not ende-test--calls)
              (should-not (ende-job-children job))
              (when-let* ((transcript (ende-job-transcript job)))
                (should-not (cl-find 'capabilities (ende-transcript-entries transcript)
                                     :key #'ende-transcript-entry-kind)))
              (let ((message (ende-error-display-message (ende-job-error job))))
                (should (string-search "model ID" message))
                (should (string-search "agent-config worker" message))
                (should (string-search (format "%s:4" (buffer-name)) message))
                (should-not (string-search "zzzz" message))))))))))

(ert-deftest ende-test/chat-config-dispatch-uses-live-scopes-and-freezes-tool-access ()
  (let* ((root (make-temp-file "ende-config-dispatch-" t))
         (config-file (expand-file-name "scope.el" root)))
    (ende-test--reset)
    (unwind-protect
        (progn
          (dolist (path '("public.el" "private.el"))
            (with-temp-file (expand-file-name path root)
              (insert path "\n")))
          (with-temp-file config-file
            (insert "(resource project (include \"private.el\"))\n"))
          (let ((ende-llm-function
                 (ende-test--fake-llm
                  (list
                   (list :tool-calls
                         '((:id "public" :name "read_file"
				:arguments "{\"path\":\"public.el\"}")
                           (:id "private" :name "read_file"
				:arguments "{\"path\":\"private.el\"}")))
                   "Scoped answer." "Follow-up answer.")
                  t)))
            (with-temp-buffer
              (org-mode)
              (insert
               (ende-test--chat-config-block
                `((root ,root)
                  (group inspect read_file)
                  (resource project (include "**"))
                  (tools inspect)
                  (set-tool-resources inspect :resources project)))
               "* Conversation\n** Question\n"
               (ende-test--chat-config-block
                `((group inspect read_file) (config ,config-file)))
               "Read the files.\n** Next\nContinue.\n")
              (ende-test--chat-goto "** Question")
              (setq ende--queue-suspended t)
              (let ((job (ende-ask)))
                (should (eq (ende-job-state job) 'queued))
                (search-forward "#+end_ende")
                (beginning-of-line)
                (insert "(tools inspect)\n"
                        "(set-tool-resources inspect :resources project)\n")
                (with-temp-file config-file
                  (insert "(resource project (include \"public.el\"))\n"))
                (setq ende--queue-suspended nil)
                (ende-process-next)
                (should (eq (ende-job-state job) 'running))
                (should (= (length ende-test--calls) 1))
                (with-temp-file config-file
                  (insert "(resource project (include \"private.el\"))\n"))
                (ende-test--complete-call (car ende-test--calls))
                (should (= (length ende-test--calls) 2))
                (let* ((messages (plist-get (cadr ende-test--calls) :messages))
                       (results (cl-remove-if-not
                                 (lambda (message)
                                   (equal (ende-test--chat-message-role message) "tool"))
                                 messages)))
                  (should (= (length results) 2))
                  (cl-mapc
                   (lambda (message allowed)
                     (let ((result (json-parse-string
                                    (plist-get message :content)
                                    :object-type 'plist
                                    :null-object nil :false-object nil)))
                       (should (eq (plist-get result :ok) allowed))
                       (if allowed
                           (should (equal (plist-get (plist-get result :result) :content)
                                          "public.el\n"))
                         (should (string-match-p "not authorized"
                                                 (plist-get result :error))))))
                   results '(t nil)))
                (ende-test--complete-call (cadr ende-test--calls))
                (should (eq (ende-job-state job) 'completed)))
              (ende-test--chat-goto "** Next")
              (let* ((configuration
                      (ende-test--chat-config-at (ende-chat--build-document) "Next"))
                     (job (ende-ask)))
                (dolist (path '("public.el" "private.el"))
                  (should (plist-get
                           (ende-tool-call 'read_file (list :path path) root configuration)
                           :ok)))
                (ende-test--complete-call (nth 2 ende-test--calls))
                (should (eq (ende-job-state job) 'completed))))))
      (ende-test--reset)
      (delete-directory root t))))

(ert-deftest ende-test/chat-skills-are-captured-per-request-and-replayed ()
  (ende-test--reset)
  (ende-test--with-project (root)
    (let ((file (expand-file-name ".agents/skills/review/SKILL.md" root))
          (ende-tool-store-file (expand-file-name "payloads.sqlite3" root))
          (user-emacs-directory root)
          (ende-llm-function
           (ende-test--fake-llm
            '("First answer" (:tool-calls ((:id "read" :name "read_file"
                                            :arguments "{\"path\":\"sample.txt\",\"start_line\":1}")))
              (:content "Second answer" :thinking "Second reasoning") "Follow-up") t)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "---\ndescription: Review changes.\n---\nOriginal instructions.\n"))
      (with-temp-file (expand-file-name "sample.txt" root) (insert "Completed exchange.\n"))
      (with-temp-buffer
        (org-mode)
        (insert "#+ENDE_CHAT_STORAGE: expanded\n"
                (ende-test--chat-config-block
                 `((root ,root) (skills t) (tools list_project_files read_file)
                   (resource project (include "*"))
                   (set-tool-resources list_project_files read_file :resources project)))
                "* Conversation\n** Agent: Skills\nReview my edits.\n** Next\nContinue.\n")
        (cl-labels ((skills (messages)
                      (cl-loop for message in messages when (eq (plist-get message :host-kind) 'skills)
                               collect message))
                    (inspect () (ende-chat--preview-messages (ende-chat--build-document)))
                    (preview () (skills (inspect)))
                    (latest () (car (last ende-test--calls)))
                    (start ()
                      (let ((index (length ende-test--calls)))
                        (prog1 (ende-ask)
                          (ende-test--wait-for (lambda () (nth index ende-test--calls))))))
                    (ask ()
                      (let ((job (start)))
                        (ende-test--complete-call (latest))
                        (should (eq (ende-job-state job) 'completed)))
                      (skills (plist-get (latest) :messages))))
          (ende-test--chat-goto "** Agent: Skills")
          (let ((implicit (car (preview))))
            (should (equal (ende-content-role implicit) "user"))
            (should (string-search "review: Review changes." (ende-content-body implicit)))
            (should-not (string-search "Original instructions." (ende-content-body implicit)))
            (should-not (file-exists-p ende-tool-store-file))
            (should (equal (ask) (list implicit)))
            ;; Re-ask the same question, now selecting the body explicitly.
            (ende-test--chat-goto "** Agent: Skills")
            (search-forward "Review my edits.")
            (insert " Use $review.")
            (let* ((job (start))
                   (explicit (car (skills (plist-get (latest) :messages)))))
              (should (string-search "Original instructions.\n" (ende-content-body explicit)))
              (ende-test--complete-call (latest))
              (ende-test--wait-for (lambda () (= (length ende-test--calls) 3)))
              (ende-test--callback (latest) :on-event '(:type :delta :channel :content :text "Still streaming"))
              (goto-char (org-element-property :begin (cadr (ende-chat--resolve-request-destination job 'snapshot))))
              (let* ((tick (buffer-chars-modified-tick))
                     (live (inspect)))
                (should (equal (skills live) (list explicit)))
                (should (equal (car (last live)) (car (last (plist-get (latest) :messages)))))
                (should (string-search "Completed exchange." (ende-content-body (car (last live)))))
                (should (= tick (buffer-chars-modified-tick))))
              (ende-test--complete-call (latest))
              (should (eq (ende-job-state job) 'completed))
              (with-temp-file file (insert "---\ndescription: Changed.\n---\nReplacement instructions.\n"))
              (ende-test--chat-goto "** Agent: Skills")
              (should (equal (preview) (list explicit)))
              (ende-test--chat-goto "** Next")
              (let ((draft (ende-content-body (car (last (preview))))))
                (should (string-search "review: Changed." draft))
                (should-not (string-search "Replacement instructions." draft)))
              (delete-file file)
              (ende-test--chat-goto "** Agent: Reasoning")
              (dolist (ende-chat-include-reasoning '(nil t))
                (let* ((messages (inspect))
                       (text (ende-test--chat-context-text (cdr messages))))
                  (should (equal (skills messages) (list explicit)))
                  (should-not (string-match-p "First answer\\|Second answer" text))
                  (should (eq (and (string-match-p "Second reasoning" text) t) ende-chat-include-reasoning))))
              (ende-test--chat-goto "** Agent: Reply")
              (should (equal (preview) (list implicit)))
              (ende-test--chat-goto "** Next")
              (re-search-backward "^\\*\\* Agent: Reply")
              (should (equal (preview) (list explicit)))
              (ende-test--chat-goto "** Next")
              (should (equal (preview) (list implicit explicit)))
              (should (equal (ask) (list implicit explicit)))
              (goto-char (point-max))
              (insert "* Other root\n** Copy\n:PROPERTIES:\n:ENDE_CHAT_ID: "
                      (plist-get (ende-job-instruction job) :question-id) "\n:END:\n")
              (should-not (preview)))))))))

(ert-deftest ende-test/chat-capability-preview-excludes-only-operative-config ()
  (ende-test--reset)
  (with-temp-buffer
    (org-mode)
    (insert "#+begin_ende\n(tools about_thinking) ; DOCUMENT_CONFIG\n#+end_ende\n"
            "* Topic\n#+begin_ende\n(tools about_thinking) ; ROOT_CONFIG\n#+end_ende\n"
            "** Question\n#+begin_ende\n(tools about_thinking) ; LOCAL_CONFIG\n#+end_ende\n"
            "Ask.\n#+begin_quote\n#+begin_ende\nQUOTED_EXAMPLE\n#+end_ende\n#+end_quote\n"
            "#+begin_src org\n#+begin_ende\nSOURCE_EXAMPLE\n#+end_ende\n#+end_src\n")
    (ende-test--chat-goto "** Question")
    (let ((before (buffer-string))
          (next-id ende-tool-store--next-id))
      (cl-letf (((symbol-function 'ende-tool-store-save-capabilities)
                 (lambda (&rest _) (ert-fail "Preview must not persist"))))
        (let* ((document (ende-chat--build-document))
               (messages (ende-chat--preview-messages document))
               (snapshot (car (last messages)))
               (text (ende-chat--render-context messages)))
          (should (equal (cdar messages) ende-chat--system))
          (should (ende-content-capabilities-p snapshot))
          (should (= (length (cl-remove-if-not #'ende-content-capabilities-p messages)) 1))
          (should-not (string-match-p "DOCUMENT_CONFIG\\|ROOT_CONFIG\\|LOCAL_CONFIG" text))
          (should (string-match-p "QUOTED_EXAMPLE" text))
          (should (string-match-p "SOURCE_EXAMPLE" text))))
      (should (equal before (buffer-string)))
      (should (= next-id ende-tool-store--next-id))
      (should-not (file-exists-p ende-tool-store-file)))))

(ert-deftest ende-test/chat-system-prompt-excludes-document-config-source ()
  (ende-test--reset)
  (let* ((configuration
          (concat "#+begin_ende\n"
                  "; keep this comment and spacing\n"
                  "(tools   about_thinking) ; preserve this syntax\n"
                  "#+end_ende\n"))
         (ende-llm-function (ende-test--fake-llm '("Done."))))
    (with-temp-buffer
      (org-mode)
      (insert configuration "\n* Conversation\n** Question\nAsk.\n")
      (ende-test--chat-goto "** Question")
      (let* ((job (ende-ask))
             (messages (plist-get (car ende-test--calls) :messages))
             (system (cdr (assoc "system" messages)))
             (first-user
              (cl-find-if (lambda (message) (equal (car message) "user"))
                          messages)))
        (should (eq (ende-job-state job) 'completed))
        (should (equal ende-chat--system system))
        (should-not (string-match-p (regexp-quote configuration) system))
        (should (= (length (cl-remove-if-not #'ende-content-capabilities-p messages)) 1))
        (should (ende-content-capabilities-p (car (last messages))))
        (should first-user)
        (should-not (string-match-p (regexp-quote configuration)
                                    (cdr first-user)))))))

(ert-deftest ende-test/chat-system-prompt-without-document-config-is-unchanged ()
  (ende-test--reset)
  (let ((ende-llm-function (ende-test--fake-llm '("Done."))))
    (with-temp-buffer
      (org-mode)
      (insert "* Conversation\n** Question\nAsk.\n")
      (ende-test--chat-goto "** Question")
      (let* ((job (ende-ask))
             (messages (plist-get (car ende-test--calls) :messages)))
        (should (eq (ende-job-state job) 'completed))
        (let ((system (cdr (assoc "system" messages))))
          (should (equal ende-chat--system system))
          (should (ende-content-capabilities-p (car (last messages))))
          (should (string-match-p (regexp-quote "(capabilities (self")
                                  (ende-content-body (car (last messages))))))))))

(ert-deftest ende-test/chat-sibling-configuration-remains-history-only ()
  (dolist (first-result '("First response." :error))
    (let ((root (make-temp-file "ende-config-sibling-" t))
          (clear-block (ende-test--chat-config-block
                        '((clear-tools) (tools run_host_command)
                          (restrict-host-commands (:prefix-args "make" "test"))))))
      (ende-test--reset)
      (unwind-protect
          (let ((ende-llm-function
                 (ende-test--fake-llm (list first-result "Second response."))))
            (with-temp-buffer
              (org-mode)
              (insert
               (ende-test--chat-config-block
                `((root ,root)
                  (resource project (include "*.el"))
                  (tools read_file run_host_command)
                  (restrict-host-commands "git")
                  (set-tool-resources read_file :resources project)))
               "\n* Conversation\n** First\n"
               clear-block
               "Temporary access change.\n** Second\nUse the document permissions.\n")
              (ende-test--chat-goto "** First")
              (let ((job (ende-ask)))
                (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                (should (eq (ende-job-state job)
                            (if (eq first-result :error) 'failed 'completed))))
              (ende-test--chat-goto "** Second")
              (let ((job (ende-ask)))
                (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
                (should (eq (ende-job-state job) 'completed)))
              (let* ((document (ende-chat--build-document))
                     (first (ende-test--chat-config-at document "First"))
                     (second (ende-test--chat-config-at document "Second"))
                     (first-call (car ende-test--calls))
                     (second-call (cadr ende-test--calls))
                     (first-definitions
                      (plist-get (plist-get first-call :options) :tool-definitions))
                     (second-definitions
                      (plist-get (plist-get second-call :options) :tool-definitions))
                     (second-messages (plist-get second-call :messages)))
                (should-not (memq 'read_file (plist-get first :active-tools)))
                (should (memq 'read_file (plist-get second :active-tools)))
                (should (equal (cdr (assq 'read_file
                                          (plist-get second :tool-resources)))
                               '(project)))
                (should (equal (json-encode first-definitions) (json-encode second-definitions)))
                (should (equal (json-encode first-definitions)
                               (json-encode (ende-tool-definitions))))
                (should-not
                 (cl-some
                  (lambda (message)
                    (string-match-p (regexp-quote clear-block)
                                    (ende-content-readable (ende-content-body message))))
                  second-messages))
                (let* ((first-messages (plist-get first-call :messages))
                       (snapshots (cl-remove-if-not #'ende-content-capabilities-p second-messages))
                       (old (ende-content-body (car snapshots)))
                       (current (ende-content-body (cadr snapshots))))
                  (should (equal first-messages (cl-subseq second-messages 0 (length first-messages))))
                  (dolist (spec '((ende-llm--request-body . :messages)
                                  (ende-responses--request-body . :input)
                                  (ende-codex--request-body . :input)
                                  (ende-messages--request-body . :messages)))
                    (ert-info ((format "%s after %s" (car spec) first-result))
                      (let* ((first-profile (list :model "test" :output-tokens 100
                                                  :tool-definitions first-definitions))
                             (second-profile (list :model "test" :output-tokens 100
                                                   :tool-definitions second-definitions))
                             (before (funcall (car spec) first-messages first-profile))
                             (after (funcall (car spec) second-messages second-profile))
                             (prefix (alist-get (cdr spec) before)))
                        (should (equal prefix
                                       (cl-subseq (alist-get (cdr spec) after) 0 (length prefix))))
                        (should (equal (alist-get :system before) (alist-get :system after)))
                        (should (equal (json-encode (alist-get :tools before))
                                       (json-encode (alist-get :tools after)))))))
                  (should (= (length snapshots) 2))
                  (should (equal old (ende-chat-config-capabilities (list :access-policy first))))
                  (should (equal current (ende-chat-config-capabilities (list :access-policy second))))
                  (should-not (equal old current))))))
        (ende-test--reset)
        (delete-directory root t)))))

(ert-deftest ende-test/chat-compaction-keeps-its-stable-system-prompt ()
  (ende-test--reset)
  (let* ((configuration
          (ende-test--chat-config-block '((tools about_thinking))))
         (ende-auto-compact nil)
         (ende-agent-auto-compact nil)
         (ende-llm-function (ende-test--fake-llm '("Earlier answer." "Summary.") t)))
    (with-temp-buffer
      (org-mode)
      (insert configuration "\n* Conversation\n** Earlier\nFacts.\n"
              "** Summary\nKeep the key facts.\n** Next\nContinue.\n")
      (ende-test--chat-goto "** Earlier")
      (let ((work (ende-ask)))
        (ende-test--complete-call (car ende-test--calls))
        (should (eq (ende-job-state work) 'completed))
        (ende-test--chat-goto "** Summary")
        (let* ((job (ende-compact (ende-job-profile work)))
               (_ (ende-test--wait-for (lambda () (cadr ende-test--calls))))
               (before (car ende-test--calls))
               (call (cadr ende-test--calls))
               (messages (plist-get call :messages))
               (prefix (plist-get before :messages))
               (options (plist-get call :options))
               (snapshots (cl-remove-if-not #'ende-content-capabilities-p messages)))
          (should (eq (ende-job-state job) 'running))
          (should (equal prefix (cl-subseq messages 0 (length prefix))))
          (should (ende-protocol-json-equal-p
                   (plist-get options :tool-definitions)
                   (plist-get (plist-get before :options) :tool-definitions)))
          (should (ende-protocol-json-equal-p
                   (plist-put (copy-sequence options) :request-phase 'work)
                   (plist-put (copy-sequence (ende-job-profile job)) :request-phase 'work)))
          (should (= (length snapshots) 2))
          (should (equal (car (last messages))
                         (ende-content-capabilities
                          (ende-chat-config-capabilities '(:access-policy (:active-tools nil))))))
          (should (string-match-p "Keep the key facts"
                                  (ende-content-body (car (last messages 2)))))
          (should-not (string-match-p "Keep the key facts"
                                      (ende-test--chat-context-text (butlast messages 2))))
          (let ((document (ende-chat--build-document)))
            (should-not (cl-some (lambda (headline) (ende-chat--context-fence-p document headline))
                                (ende-chat--document-headlines document))))
          (ende-test--complete-call call)
          (should (eq (ende-job-state job) 'completed))
          (ende-test--chat-goto "** Next")
          (should-not (string-match-p "Keep the key facts"
                                      (ende-test--chat-context-text (ende-chat-context-at-point)))))))))

(provide 'ende-chat-config-test)

;;; ende-chat-config-test.el ends here
