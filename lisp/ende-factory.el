;;; ende-factory.el --- Explicit factory registration and submission -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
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

;; A factory is a named, stopped inbox, not a running agent.  Register its
;; file-level Org configuration and allowlist explicitly.  Submitting is a
;; user operation, never a file, tag or mode hook.

;;; Code:

(require 'ende-agent)
(require 'ende-chat)
(require 'ende-factory-store)

(defun ende-factory--org-file (file)
  "Return the canonical, readable local Org FILE for registration or intake."
  (unless (and (stringp file) (not (file-remote-p file))
               (string-match-p "\\.org\\'" (downcase file))
               (file-regular-p file) (file-readable-p file))
    (user-error "Factory input/configuration must be a readable local .org file: %s" file))
  (file-truename file))

(defun ende-factory--role-identities (environment bindings)
  "Resolve BINDINGS in ENVIRONMENT without creating jobs or capturing credentials."
  (when bindings
    (let* ((policy (plist-get environment :access-policy))
           (template (ende-provider-profile-for-model (plist-get policy :provider) (plist-get policy :model)))
           (registry (plist-get environment :registry)))
      (mapcar
       (lambda (binding)
         (let* ((name (cdr binding)) (child (cdr (assq name registry)))
                (profile (ende-agent-profile-from-template template child)))
           ;; This is an allowlist.  In particular, never persist PROFILE or
           ;; an agent family: both can carry process-local credential state.
           (list (car binding) :config name :provider (plist-get profile :name)
                 :model (plist-get profile :model)
                 :capabilities (ende-chat-config-capabilities
                                (list :access-policy child :registry registry
                                      :spawn-agent-config (plist-get child :spawn-agent-config))))))
       bindings))))

(defun ende-factory--defaults (name config)
  "Read factory NAME's defaults from the saved document scope of CONFIG."
  (with-temp-buffer
    (setq default-directory (file-name-directory config)
          buffer-file-name config)
    (insert-file-contents config)
    (delay-mode-hooks (org-mode))
    (let* ((tree (org-element-parse-buffer 'element))
           (env (ende-chat-config-resolve-environment tree nil nil))
           (settings (plist-get env :factory))
           (bindings (plist-get settings :roles)))
      (when (and (plist-get settings :name) (not (eq name (plist-get settings :name))))
        (user-error "Factory name in %s does not match %s" config name))
      (unless (assq 'schedule bindings)
        (user-error "Set (factory-role schedule CONFIG) in the file-level ende block of %s" config))
      (plist-put (copy-sequence settings) :roles (ende-factory--role-identities env bindings)))))

(defun ende-factory--read-registration ()
  "Prompt for a factory, its explicit configuration, and its approved inputs."
  (let ((name (read-string "Factory name: "))
        (config (read-file-name "Factory configuration Org file: " nil nil t))
        inputs)
    (while (progn (push (read-file-name "Approve Org input file: " nil nil t) inputs)
                  (y-or-n-p "Approve another input? ")))
    (list name config (nreverse inputs))))

;;;###autoload
(defun ende-factory-register (name config inputs)
  "Register stopped factory NAME from CONFIG, approving exactly INPUTS.
CONFIG is an explicit Org file whose document-level ende block binds the
schedule role.  Work and review may be bound here or in approved inputs.
Re-register to replace the defaults and input allowlist for future tickets."
  (interactive (ende-factory--read-registration))
  (unless (and (stringp name) (string-match-p "\\`[[:alnum:]_-]+\\'" name)
               (not (equal name "nil")))
    (user-error "Expected a nonempty symbolic factory name"))
  (unless inputs (user-error "Approve at least one Org input file"))
  (let* ((config (ende-factory--org-file config))
         (defaults (ende-factory--defaults (intern name) config))
         (paths (delete-dups (mapcar #'ende-factory--org-file inputs))))
    (ende-factory-store-register name config defaults paths)
    (message "Registered stopped factory %s with %d approved input(s)" name (length paths))))

(defun ende-factory-inspection (environment)
  "Return effective factory and role identities for ENVIRONMENT in this input."
  (let* ((settings (plist-get environment :factory))
         (name (or (plist-get settings :name)
                   (user-error "Select a factory with (factory NAME) in an ende block")))
         (file (ende-factory--org-file buffer-file-name))
         (registration (ende-factory-store-registration (symbol-name name) file))
         (defaults (plist-get registration :defaults))
         (roles (plist-get defaults :roles))
         (schedule (assq 'schedule roles))
         (bindings (plist-get settings :roles))
         (local-schedule (assq 'schedule bindings)))
    (when (and local-schedule
               (not (and (equal file (plist-get registration :config))
                         (eq (cdr local-schedule) (plist-get (cdr schedule) :config)))))
      (user-error "Only the registered factory configuration may bind factory-role schedule"))
    (let ((local (ende-factory--role-identities environment (assq-delete-all 'schedule (copy-sequence bindings)))))
      (list :factory name :state (plist-get registration :state)
            :roles (cons schedule
                         (mapcar (lambda (role)
                                   (or (assq role local) (assq role roles)
                                       (user-error "Bind (factory-role %s CONFIG) for factory %s" role name)))
                                 '(work review)))
            :delivery (or (plist-get settings :delivery) (plist-get defaults :delivery) 'none)
            :start-ref (or (plist-get settings :start-ref) (plist-get defaults :start-ref))
            :pr-target (or (plist-get settings :pr-target) (plist-get defaults :pr-target))))))

(defun ende-factory--git-value (directory purpose &rest args)
  "Read a single, unambiguous Git value for PURPOSE in DIRECTORY using ARGS."
  (let ((default-directory directory)
        (process-environment (copy-sequence process-environment)))
    (dolist (variable '("GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR" "GIT_INDEX_FILE"
                        "GIT_OBJECT_DIRECTORY" "GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_NAMESPACE"))
      (setenv variable nil))
    (setenv "GIT_NO_LAZY_FETCH" "1")
    (setenv "GIT_TERMINAL_PROMPT" "0")
    (with-temp-buffer
      (let* ((status (apply #'call-process "git" nil '(t t) nil "--no-optional-locks"
                            "-c" "core.warnAmbiguousRefs=true" args))
             (text (string-trim-right (buffer-string))))
        ;; Include stderr: rev-parse can succeed *and* warn a ref is ambiguous.
        (unless (and (equal status 0) (not (string-empty-p text))
                     (not (string-match-p "[\n\r]" text)))
          (user-error "Cannot resolve %s in %s%s" purpose directory
                      (if (string-empty-p text) "" (concat ": " text))))
        text))))

(defun ende-factory--git-metadata (settings root)
  "Resolve optional Git delivery SETTINGS using only the explicit policy ROOT."
  (when (eq (plist-get settings :delivery) 'git)
    (unless (and root (not (file-remote-p root)) (file-directory-p root))
      (user-error "Git delivery requires an explicit local (root CHECKOUT)"))
    (unless (file-equal-p root (ende-factory--git-value root "project checkout" "rev-parse" "--show-toplevel"))
      (user-error "Git delivery root must be the authorized checkout root: %s" root))
    (let* ((start (plist-get settings :start-ref)) (target (plist-get settings :pr-target))
           (branch (unless (and start target)
                     (ende-factory--git-value root "current branch; set both factory-start-ref and factory-pr-target if detached"
                                              "symbolic-ref" "--quiet" "HEAD")))
           (start (or start branch)) (target (or target branch))
           (commit (ende-factory--git-value root (format "start ref %S" start) "rev-parse" "--verify"
                                            "--end-of-options" (concat start "^{commit}")))
           (base (ende-factory--git-value root (format "PR target %S" target) "rev-parse" "--verify"
                                          "--symbolic-full-name" "--end-of-options" target)))
      (unless (string-match "\\`refs/\\(?:heads\\|remotes\\)/\\(.+\\)\\'" base)
        (user-error "PR target %s must resolve to a local or remote-tracking branch" target))
      (list :checkout root :start-ref start :start-commit commit
            :pr-target (match-string 1 base) :pr-target-ref base))))

(provide 'ende-factory)
;;; ende-factory.el ends here
