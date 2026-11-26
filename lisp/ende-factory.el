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
(require 'ende-factory-source)
(require 'ende-factory-snapshot)
(require 'org-id)

(defvar-local ende-factory--receipt-p nil
  "Non-nil in a buffer owned by the factory receipt viewer.")

(defun ende-factory--org-file (file &optional register)
  "Return the canonical local FILE.  REGISTER requires an explicit .org name."
  (unless (and (stringp file) (not (file-remote-p file))
               (or (not register) (string-suffix-p ".org" file t))
               (file-regular-p file) (file-readable-p file))
    (user-error "Factory input/configuration must be a readable local .org file: %s" file))
  (let ((true (ende-factory-placement-true file)))
    (funcall (ende-factory-store--input-guard) file true)
    true))

(defun ende-factory--config-profile (provider model)
  "Resolve PROVIDER and MODEL for inspection, never consulting accounts.
With no configured provider, retain MODEL without inventing a default."
  (if (or provider ende-providers)
      (ende-provider-config-resolve (or provider (car ende-providers)) model)
    (list :name nil :model model)))

(defmacro ende-factory--at-source (&rest body)
  "Run BODY in the widened base Org buffer with the calling view's context."
  (declare (indent 0) (debug t))
  (let ((position (make-symbol "position")) (view (make-symbol "view")))
    `(let ((,position (point)) (,view (current-buffer)))
       (org-with-base-buffer nil
         (org-with-wide-buffer
          (goto-char ,position)
          (ende-chat--with-context-from ,view ,@body))))))

(defun ende-factory--source-file ()
  "Return the canonical input, refusing a retargeted visiting buffer."
  (let ((file (ende-factory--org-file buffer-file-name)))
    (unless (equal file buffer-file-truename)
      (user-error "Factory input %s changed target; revisit and re-register it" buffer-file-name))
    file))

(defun ende-factory--inference-identity (template policy)
  "Return POLICY's provider and model identities relative to TEMPLATE."
  ;; Neither the profile nor the model-facing capabilities are storage formats:
  ;; one can contain runtime credentials, the other literal access constraints.
  (let ((profile (ende-agent-select-profile template policy #'ende-factory--config-profile)))
    (list :provider (plist-get profile :name) :model (plist-get profile :model))))

(defun ende-factory--policy-identity (template policy &optional direct)
  "Return POLICY's inference and grant identities relative to TEMPLATE.
A DIRECT factory binding can use a sole choice; only delegates have selectors."
  (let ((choices (plist-get policy :models)))
    (append (cond
             ((not choices) (ende-factory--inference-identity template policy))
             ((not direct)
              (list :models (mapcar (lambda (choice) (ende-factory--inference-identity template choice)) choices)))
             ((cdr choices) (user-error "Factory-bound role offers several models"))
             (t (ende-factory--inference-identity template (car choices))))
            (ende-chat-config-grant-identities policy))))

(defun ende-factory--role-identities (environment bindings)
  "Resolve BINDINGS and their reachable delegates in ENVIRONMENT for storage."
  (when bindings
    (let* ((policy (plist-get environment :access-policy))
           (template (ende-factory--config-profile (plist-get policy :provider) (plist-get policy :model)))
           (registry (plist-get environment :registry)))
      (mapcar
       (lambda (binding)
         (let* ((name (cdr binding)) (child (cdr (assq name registry)))
                (agents (ende-chat-config-reachable-agents child registry)))
           (append (list (car binding) :config name)
                   (ende-factory--policy-identity template child t)
                   (when agents
                     (list :agents (cl-loop for (agent . policy) in agents
                                            collect (cons agent (ende-factory--policy-identity template policy))))))))
       bindings))))

(defun ende-factory--role-capabilities (name registry)
  "Return the canonical capabilities of NAME and its delegates in REGISTRY."
  (let ((policy (alist-get name registry)))
    (ende-chat-config-capabilities
     (list :access-policy policy :registry registry) t)))

(defun ende-factory--capability-digest (capabilities)
  "Fingerprint CAPABILITIES without retaining any literal constraints."
  (secure-hash 'sha256 (encode-coding-string capabilities 'utf-8-unix)))

(defun ende-factory--document-roles (name config env)
  "Resolve registered role identities for factory NAME from CONFIG's document ENV."
  (let* ((settings (plist-get env :factory)) (bindings (plist-get settings :roles)))
    (when (and (plist-get settings :name) (not (eq name (plist-get settings :name))))
      (user-error "Factory name in %s does not match %s" config name))
    (unless (assq 'schedule bindings)
      (user-error "Set (factory-role schedule CONFIG) in the file-level ende block of %s" config))
    (ende-factory--role-identities env bindings)))

(defun ende-factory--environment-defaults (name config env)
  "Return defaults and role digests for factory NAME from CONFIG's ENV."
  (let ((roles (ende-factory--document-roles name config env)) (settings (plist-get env :factory)))
    (list :name name :roles roles
          :role-digests (cl-loop for (role . identity) in roles
                                 for caps = (ende-factory--role-capabilities (plist-get identity :config) (plist-get env :registry))
                                 collect (cons role (ende-factory--capability-digest caps)))
          :delivery (plist-get settings :delivery) :start-ref (plist-get settings :start-ref)
          :pr-target (plist-get settings :pr-target))))

(defun ende-factory--read-registration ()
  "Prompt for a factory, its explicit configuration, and its approved inputs."
  (let ((name (read-string "Factory name: "))
        (config (read-file-name "Factory configuration Org file: " nil nil t))
        inputs)
    (while (progn (push (read-file-name "Approve Org input file: " nil nil t) inputs)
                  (y-or-n-p "Approve another input? ")))
    (list name config (nreverse inputs))))

(defun ende-factory--document-bindings (paths)
  "Pair each canonical document in PATHS with its selected absolute spelling."
  (let (bindings)
    (dolist (path paths (nreverse bindings))
      (let* ((selected (expand-file-name path)) (true (ende-factory--org-file selected t)) (old (cdr (assoc true bindings))))
        (when (and old (not (equal (file-name-directory old) (file-name-directory selected))))
          (user-error "Conflicting factory resolution bases for %s: %s and %s; select one base" true
                      (file-name-directory old) (file-name-directory selected)))
        (push (cons true selected) bindings)))))

;;;###autoload
(defun ende-factory-register (name config inputs)
  "Register stopped factory NAME from CONFIG, approving exactly INPUTS.
CONFIG is an explicit Org file whose document-level ende block binds the
schedule role.  Work and review may be bound here or in approved inputs.
The selected path fixes the base for relative imports and roots, including
when visiting a symlink target.  Use one base per document across factories.
Re-register to replace the defaults and input allowlist for future tickets.
Existing receipts remain unchanged.  Only this command creates the ledger."
  (interactive (ende-factory--read-registration))
  (unless (and (stringp name) (string-match-p "\\`[[:alnum:]_-]+\\'" name)
               (not (equal name "nil")))
    (user-error "Expected a nonempty symbolic factory name"))
  (unless inputs (user-error "Approve at least one Org input file"))
  (let* ((bindings (ende-factory--document-bindings (cons config inputs))) (cfg (car bindings))
         (approved (cl-remove-duplicates (cdr bindings) :key #'car :test #'equal))
         (guard (ende-factory-store--input-guard)) defaults policies)
    (cl-flet ((check (env) (setq policies (nconc (ende-factory-placement-policies env) policies))))
      (ende-factory-placement-visit cfg guard nil (lambda (env) (check env)
                                                    (setq defaults (ende-factory--environment-defaults (intern name) config env))))
      (dolist (binding approved) (ende-factory-placement-visit binding guard t #'check)))
    (ende-factory-store-register name cfg defaults approved (delete-dups policies))
    (message "Registered stopped factory %s with %d approved input(s)" name (length approved))))

(defun ende-factory--selected-name (environment)
  "Return the factory selected by ENVIRONMENT, or report the missing choice."
  (or (plist-get (plist-get environment :factory) :name)
      (user-error "Select a factory with (factory NAME) in an ende block")))

(defun ende-factory--configuration (doc node file registrations)
  "Resolve DOC's NODE for canonical FILE using only its REGISTRATIONS."
  (unless registrations (user-error "Approve %s with ende-factory-register before submitting" file))
  (let* ((tree (ende-chat--document-tree doc)) (parents (ende-chat--document-parent doc))
         ;; All approvals join to the same canonical document row.
         (selected (plist-get (cdar registrations) :selected))
         (env (ende-factory-placement-resolve (cons file selected) (ende-factory-store--input-guard) tree parents node))
         (name (ende-factory--selected-name env))
         (registration (or (cdr (assoc (symbol-name name) registrations))
                           (user-error "%s is not an approved input for factory %s; use ende-factory-register" file name)))
         (policies (ende-factory-placement-policies env)))
    (ende-factory-store--file (list file selected (plist-get registration :config)) policies)
    (list :environment env :registration registration :policies policies
          :settings (ende-factory--settings env file name registration))))

(defun ende-factory--verified-capabilities (name registration)
  "Read verified (ROLE . CAPABILITIES) from NAME's saved REGISTRATION file.
Omit changed roles.  Return a reason string if the file cannot be verified."
  (let* ((defaults (plist-get registration :defaults)) (digests (plist-get defaults :role-digests))
         (file (plist-get registration :config)) (selected (plist-get registration :config-selected))
         verified)
    (condition-case nil
        (cond
         ((not digests) "No capability fingerprints; re-register to verify this configuration.")
         ((not (file-regular-p file)) "The registered configuration file is missing or not a regular file.")
         (t
          (ende-factory-placement-visit
           (cons file selected) (ende-factory-store--input-guard) nil
           (lambda (env)
             (ende-factory-store--file (list file selected) (ende-factory-placement-policies env))
             (setq verified
                   (cl-loop for (role . identity) in (ende-factory--document-roles name file env)
                            for caps = (ende-factory--role-capabilities (plist-get identity :config) (plist-get env :registry))
                            when (and (equal identity (alist-get role (plist-get defaults :roles)))
                                      (equal (alist-get role digests) (ende-factory--capability-digest caps)))
                            collect (cons role caps)))))
          verified))
      (error "The registered configuration or an import is unavailable, unsafe or invalid."))))

(defun ende-factory-describe-submission ()
  "Describe receipt identities, live input bindings and verified registered roles."
  (ende-factory--at-source
   (let* ((file (ende-factory--source-file))
          (registrations (ende-factory-store-registrations file))
          (doc (ende-chat--conversation-document))
          (config (ende-factory--configuration doc (ende-chat--headline-at-point doc) file registrations))
          (settings (plist-get config :settings)) (env (plist-get config :environment))
          (bindings (plist-get (plist-get env :factory) :roles)) (registry (plist-get env :registry))
          (verified (ende-factory--verified-capabilities (plist-get settings :factory) (plist-get config :registration))))
     (with-output-to-string
       (pp settings)
       (dolist (row (plist-get settings :roles))
         (let* ((role (car row)) (binding (and (not (eq role 'schedule)) (assq role bindings))))
           (if binding
               (princ (format "\n%s (live capabilities):\n%s\n" role (ende-factory--role-capabilities (cdr binding) registry)))
             (princ (format "\n%s (frozen registration identity):\n" role))
             (pp (cdr row))
             (if-let* ((caps (and (listp verified) (alist-get role verified))))
                 (princ (format "%s (verified registered capabilities):\n%s\n" role caps))
               (princ (format "Identity only: %s\n" (if (stringp verified) verified
                                                     "The live role is missing, changed or unverifiable.")))))))))))

(defun ende-factory--settings (environment file name registration)
  "Combine ENVIRONMENT for FILE with factory NAME's approved REGISTRATION."
  (let* ((settings (plist-get environment :factory))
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
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory directory))
          (process-environment (seq-remove (lambda (entry) (string-prefix-p "GIT_" entry))
                                           process-environment)))
      (setenv "GIT_NO_LAZY_FETCH" "1")
      (setenv "GIT_TERMINAL_PROMPT" "0")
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
                                          "--symbolic-full-name" "--end-of-options" target))
           (case-fold-search nil))
      (unless (string-match "\\`refs/\\(?:heads\\|remotes\\)/\\(.+\\)\\'" base)
        (user-error "PR target %s must resolve to a local or remote-tracking branch" target))
      (list :checkout root :start-ref start :start-commit commit
            :pr-target (match-string 1 base) :pr-target-ref base))))

(defun ende-factory--read-ticket ()
  "Read a durable receipt ID, displaying the factory and title as well."
  (let ((choices (mapcar (lambda (row) (cons (apply #'format "%s  [%s]  %s" row) (car row)))
                         (ende-factory-store-tickets))))
    (unless choices (user-error "No factory tickets have been accepted"))
    (cdr (assoc (completing-read "Open factory receipt: " choices nil t) choices))))

(defun ende-factory--show-payload (title data &optional image)
  "Show archived DATA in a read-only buffer for TITLE, optionally as an IMAGE."
  (unless data (user-error "Missing archived %s" title))
  (let ((buffer (generate-new-buffer (format "*ende %s*" title))))
    (with-current-buffer buffer
      (when image (set-buffer-multibyte nil))
      (insert data)
      (goto-char (point-min))
      (if (and image (display-images-p)) (image-mode) (special-mode))
      (set-buffer-modified-p nil)
      (setq buffer-read-only t))
    (pop-to-buffer buffer)))

(defun ende-factory--insert-attachments (ticket)
  "Insert buttons to inspect archived records and images from TICKET."
  (let ((id (plist-get ticket :id)) (ledger (plist-get ticket :ledger)))
    (when-let* ((records (plist-get ticket :records)))
      (insert "\nArchived records:\n")
      (dolist (row records)
        (pcase-let ((`(,key ,kind ,provider ,item-kind) row))
          (insert-text-button
           (string-join (delq nil (list key kind provider item-kind)) "  ")
           'follow-link t 'action (lambda (_) (ende-factory--show-payload
                                               (concat kind " " key) (ende-factory-store-record id key kind ledger))))
          (insert "\n"))))
    (when-let* ((images (plist-get ticket :artifacts)))
      (insert "\nArchived artifacts:\n")
      (dolist (row images)
        (pcase-let ((`(,path ,media ,size) row))
          (insert-text-button
           (let ((links (cl-loop for (link target) in (plist-get ticket :links) when (equal target path) collect link)))
             (concat (when links (concat (string-join links ", ") " → ")) (format "%s  [%s, %d bytes]" path media size)))
           'follow-link t 'action (lambda (_) (ende-factory--show-payload
                                               (file-name-nondirectory path) (ende-factory-store-artifact id path ledger) t)))
          (insert "\n"))))))

;;;###autoload
(defun ende-factory-open-ticket (id)
  "Open ID's immutable receipt, submitted Org subtree and context.
This consults only private ticket storage; it does not visit or run the source."
  (interactive (list (ende-factory--read-ticket)))
  (ende-factory--show-ticket (ende-factory-store-ticket id)))

(defun ende-factory--show-ticket (ticket)
  "Display the already committed TICKET, without opening the ledger."
  (let* ((id (plist-get ticket :id))
         (buffer (ende-owned-buffer nil (format "*ende factory %s*" id)
                                    'ende-factory--receipt-p #'special-mode)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Receipt: %s\nFactory: %s\nSource: %s\n"
                        id (plist-get ticket :factory) (plist-get ticket :source)))
        (dolist (event (plist-get ticket :events))
          (insert (format "%s: %s\n" (car event) (cadr event))))
        (insert "\nSubmitted Org subtree:\n\n" (plist-get ticket :request)
                "\nConversation at submission:\n\n" (ende-chat--render-context (plist-get ticket :context))
                "\nConfiguration at submission:\n")
        (pp (plist-get ticket :settings) (current-buffer))
        (ende-factory--insert-attachments ticket)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun ende-factory--submit-heading ()
  "Snapshot the current heading and return the committed ticket."
  (org-back-to-heading t)
  (ende-factory-source-check-modtime)
  (let* ((saved (ende-factory-source-id)) (id (or saved (downcase (org-id-uuid))))
         (file (ende-factory--source-file))
         (admission (ende-factory-store-intake file id))
         (ticket (plist-get admission :ticket)))
    (when (and ticket (not saved)) (user-error "Could not assign a fresh factory UUID; retry"))
    (unless ticket
      (unless (plist-get admission :registrations)
        (user-error "Approve %s with ende-factory-register before submitting" file))
      (when (org-entry-get nil ende-org-factory-ticket-property)
        (user-error "Source has a receipt but no matching ticket in this ledger"))
      (unless saved (ende-factory-source-require-clean))
      (let* ((tick (buffer-chars-modified-tick)) (doc (ende-chat--conversation-document))
             (node (ende-chat--headline-at-point doc))
             (config (ende-factory--configuration doc node file (plist-get admission :registrations)))
             (settings (plist-get config :settings))
             (git (ende-factory--git-metadata settings (plist-get (plist-get (plist-get config :environment) :access-policy) :root)))
             (snapshot (save-excursion (ende-factory-snapshot doc node))))
        ;; No ledger connection spans parsing, capture, or saving the ID.
        (goto-char (org-element-property :begin node))
        (ende-factory-source-establish file id (not saved) tick)
        (setq ticket (ende-factory-store-accept id file (org-element-property :raw-value node) snapshot
                                                (if git (plist-put settings :git git) settings)
                                                (plist-get config :policies) (plist-get config :registration)))))
    (condition-case err (ende-factory-source-acknowledge id)
      (error (message "Ticket %s accepted; source not acknowledged: %s" id (error-message-string err))))
    ticket))

;;;###autoload
(defun ende-factory-submit ()
  "Explicitly submit the Org heading at point and open its durable receipt.
Retrying from the original or an approved input opens the original snapshot,
even after refile.  Copies retaining ENDE_FACTORY_ID denote the same ticket.
Save a new dirty heading before assigning its factory ID.  Submission never
starts a factory, enqueues a job, or creates a checkout."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Factory submission requires an Org heading"))
  (let ((ticket (ende-factory--at-source (ende-factory--submit-heading))))
    (ende-factory--show-ticket ticket)
    (plist-get ticket :id)))

(provide 'ende-factory)
;;; ende-factory.el ends here
