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
(require 'ende-factory-snapshot)

(defcustom ende-factory-tag-submitted nil
  "When non-nil, also mark safely acknowledged headings :factory_submitted:.
Tags never submit tickets."
  :type 'boolean :group 'ende)

(defvar-local ende-factory--receipt-p nil
  "Non-nil in a buffer owned by the factory receipt viewer.")

(defun ende-factory--org-file (file)
  "Return the canonical, readable local Org FILE for registration or intake."
  (unless (and (stringp file) (not (file-remote-p file))
               (string-match-p "\\.org\\'" (downcase file))
               (file-regular-p file) (file-readable-p file))
    (user-error "Factory input/configuration must be a readable local .org file: %s" file))
  (let ((true (ende-factory-store--local-truename file)))
    ;; A selected Org symlink can have a source directory of its own, as
    ;; well as the directory of its canonical target in the registration.
    (unless (equal (file-name-directory (expand-file-name file)) (file-name-directory true))
      (let ((sources (list file true)))
        (ende-factory-store--recovery-area (ende-factory-store--file sources) sources nil)))
    true))

(defun ende-factory--config-profile (provider model)
  "Resolve PROVIDER and MODEL for inspection, never consulting accounts.
With no configured provider, retain MODEL without inventing a default."
  (if (or provider ende-providers)
      (ende-provider-config-resolve (or provider (car ende-providers)) model)
    (list :name nil :model model)))

(defun ende-factory--policy-identity (template policy)
  "Return POLICY's provider, model and grant identities relative to TEMPLATE."
  ;; Neither the profile nor the model-facing capabilities are storage formats:
  ;; one can contain runtime credentials, the other literal access constraints.
  (let ((profile (ende-agent-select-profile template policy #'ende-factory--config-profile)))
    (append (list :provider (plist-get profile :name) :model (plist-get profile :model))
            (ende-chat-config-grant-identities policy (plist-get policy :spawn-agent-config)))))

(defun ende-factory--role-identities (environment bindings)
  "Resolve BINDINGS and their reachable delegates in ENVIRONMENT for storage."
  (when bindings
    (let* ((policy (plist-get environment :access-policy))
           (template (ende-factory--config-profile (plist-get policy :provider) (plist-get policy :model)))
           (registry (plist-get environment :registry)))
      (mapcar
       (lambda (binding)
         (let* ((name (cdr binding)) (child (cdr (assq name registry)))
                (agents (ende-chat-config-reachable-agents
                         child (plist-get child :spawn-agent-config) registry)))
           (append (list (car binding) :config name)
                   (ende-factory--policy-identity template child)
                   (when agents
                     (list :agents (cl-loop for (agent . policy) in agents
                                            collect (cons agent (ende-factory--policy-identity template policy))))))))
       bindings))))

(defun ende-factory--project-roots (env)
  "Return ENV's explicit document, role and reachable delegate roots.
Use these only to exclude storage locations, not as grants or metadata."
  (let* ((registry (plist-get env :registry))
         (policies (cons (plist-get env :access-policy)
                         (mapcar (lambda (role) (alist-get (cdr role) registry)) (plist-get (plist-get env :factory) :roles))))
         roots)
    (dolist (policy policies)
      (push (plist-get policy :root) roots)
      (dolist (child (ende-chat-config-reachable-agents policy (plist-get policy :spawn-agent-config) registry))
        (push (plist-get (cdr child) :root) roots)))
    (delete-dups (delq nil roots))))

(defun ende-factory--input-roots (file)
  "Collect placement exclusions from every distinct policy scope in saved FILE."
  (with-temp-buffer
    (setq default-directory (file-name-directory file))
    (insert-file-contents file)
    ;; This scratch parser must not become a second Org visitor to FILE or
    ;; read/publish persistent element positions for a live visiting buffer.
    (let ((org-element-use-cache nil))
      (delay-mode-hooks (org-mode))
      (let* ((tree (org-element-parse-buffer 'element))
             (blocks (ende-chat-config--local-blocks tree))
             (parents (make-hash-table :test #'eq)) roots)
        (org-element-map tree 'headline (lambda (node) (puthash node (org-element-lineage node '(headline)) parents)))
        ;; Nodes without a block can only inherit.  Index their ancestry
        ;; above, but do not repeat the resolver for every such heading.
        (maphash (lambda (node _blocks)
                   (setq roots (nconc (ende-factory--project-roots
                                       (ende-chat-config-resolve-environment tree parents (unless (eq node tree) node) blocks))
                                      roots)))
                 blocks)
        (delete-dups roots)))))

(defun ende-factory--defaults (name config &optional with-roots)
  "Read factory NAME's defaults from the saved document scope of CONFIG.
With WITH-ROOTS return (DEFAULTS . ROOTS); the roots are never archived."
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
      (let ((defaults (list :role-format 'grant-identities :name name
                            :roles (ende-factory--role-identities env bindings)
                            :delivery (plist-get settings :delivery) :start-ref (plist-get settings :start-ref)
                            :pr-target (plist-get settings :pr-target))))
        (if with-roots (cons defaults (ende-factory--project-roots env)) defaults)))))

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
Re-register to replace the defaults and input allowlist for future tickets.
Existing receipts, including any legacy configuration text, are not scrubbed."
  (interactive (ende-factory--read-registration))
  (unless (and (stringp name) (string-match-p "\\`[[:alnum:]_-]+\\'" name)
               (not (equal name "nil")))
    (user-error "Expected a nonempty symbolic factory name"))
  (unless inputs (user-error "Approve at least one Org input file"))
  (let* ((config (ende-factory--org-file config))
         (data (ende-factory--defaults (intern name) config t))
         (paths (delete-dups (mapcar #'ende-factory--org-file inputs))))
    (ende-factory-store-register name config (car data) paths
                                 (delete-dups (append (cdr data) (mapcan #'ende-factory--input-roots paths))))
    (message "Registered stopped factory %s with %d approved input(s)" name (length paths))))

(defun ende-factory--selected-name (environment)
  "Return the factory selected by ENVIRONMENT, or report the missing choice."
  (or (plist-get (plist-get environment :factory) :name)
      (user-error "Select a factory with (factory NAME) in an ende block")))

(defun ende-factory-inspection (environment)
  "Return effective factory and role identities for ENVIRONMENT in this input."
  (let* ((name (ende-factory--selected-name environment))
         (file (ende-factory--org-file buffer-file-name))
         (registration (ende-factory-store-registration (symbol-name name) file (ende-factory--project-roots environment))))
    (ende-factory--settings environment file name registration)))

(defun ende-factory--settings (environment file name registration)
  "Combine ENVIRONMENT for FILE with factory NAME's approved REGISTRATION."
  (let* ((settings (plist-get environment :factory))
         (defaults (plist-get registration :defaults))
         (roles (plist-get defaults :roles))
         (schedule (assq 'schedule roles))
         (bindings (plist-get settings :roles))
         (local-schedule (assq 'schedule bindings)))
    ;; Legacy defaults contain model-facing capability text.  Don't copy it
    ;; into new receipts, or reinterpret it against a possibly changed config.
    (unless (eq (plist-get defaults :role-format) 'grant-identities)
      (user-error "Factory %s has legacy defaults that may contain secrets; re-register with ende-factory-register before new submissions" name))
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
  (let ((id (plist-get ticket :id)))
    (when-let* ((records (plist-get ticket :records)))
      (insert "\nArchived records:\n")
      (dolist (row records)
        (pcase-let ((`(,key ,kind ,provider ,item-kind) row))
          (insert-text-button
           (string-join (delq nil (list key kind provider item-kind)) "  ")
           'follow-link t 'action (lambda (_) (ende-factory--show-payload
                                               (concat kind " " key) (ende-factory-store-record id key kind))))
          (insert "\n"))))
    (when-let* ((images (plist-get ticket :artifacts)))
      (insert "\nArchived artifacts:\n")
      (dolist (row images)
        (pcase-let ((`(,path ,media ,size) row))
          (insert-text-button
           (format "%s  [%s, %d bytes]" path media size)
           'follow-link t 'action (lambda (_) (ende-factory--show-payload
                                               (file-name-nondirectory path) (ende-factory-store-artifact id path) t)))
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
        (insert (format "Receipt: %s\nSource: %s\nHeading ID: %s\n"
                        id (plist-get ticket :source) (plist-get ticket :heading-id)))
        (dolist (event (plist-get ticket :events))
          (insert (format "%s: %s\n" (car event) (cadr event))))
        (insert "\nSubmitted Org subtree:\n\n" (plist-get ticket :request)
                "\nConversation at submission:\n\n" (ende-chat--render-context (plist-get ticket :context))
                "\nConfiguration at submission:\n")
        (pp (plist-get ticket :settings) (current-buffer))
        (ende-factory--insert-attachments ticket)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun ende-factory--clean-source-p ()
  "Whether writing acknowledgement metadata can safely save just that change."
  (and (not buffer-read-only) (not (buffer-modified-p))
       (verify-visited-file-modtime (current-buffer)) (file-writable-p buffer-file-name)))

(defun ende-factory--check-source-modtime ()
  "Refuse intake from a stale visiting buffer."
  (unless (verify-visited-file-modtime (current-buffer))
    (user-error "Factory input changed on disk; reconcile it before submitting")))

(defun ende-factory--subtree-digest ()
  "Digest the current heading's subtree text for a same-title comparison."
  (let ((coding-system-for-write 'utf-8-unix))
    (secure-hash 'sha256 (current-buffer) (point) (save-excursion (org-end-of-subtree t) (point)))))

(defun ende-factory--owner-step ()
  "Describe this heading's slot among its actual siblings.
Return (SLOT OWN PEERS).  SLOT records the literal heading line and how
many same-title siblings precede and follow it.  Only for repeated titles,
retain subtree digests of the candidate and its competing siblings."
  (let ((title (org-get-heading t t t t)) (level (org-outline-level))
        (line (buffer-substring-no-properties (point) (line-end-position))))
    (cl-flet ((peers (step)
                (save-excursion
                  (let (matches)
                    (while (and (funcall step) (= level (org-outline-level)))
                      (when (equal title (org-get-heading t t t t))
                        (push (ende-factory--subtree-digest) matches)))
                    matches))))
      (let ((before (peers #'org-get-previous-sibling)) (after (peers #'org-get-next-sibling)))
        (list (list line (length before) (length after))
              (when (or before after) (ende-factory--subtree-digest))
              (append before after))))))

(defun ende-factory--same-owner-p (live saved)
  "Whether LIVE and SAVED owner paths identify the same outline entry."
  (and live (= (length live) (length saved))
       ;; A removed owner and a newly inserted twin can preserve *both*
       ;; rank and count.  In a repeated-title group require either this
       ;; subtree or all its competing siblings to have stayed intact.
       (cl-every (lambda (a b)
                   (pcase-let ((`(,slot ,own ,peers) a) (`(,old-slot ,old-own ,old-peers) b))
                     (and (equal slot old-slot) (or (equal own old-own) (equal peers old-peers)))))
                 live saved)))

(defun ende-factory--id-location (id &optional with-path)
  "Return the position of the unique heading with local ID, or nil.
With WITH-PATH, return its root-to-heading address instead.  Check the
whole input, including archived headings, regardless of narrowing."
  (org-with-wide-buffer
   (let (owner)
     (org-map-region
      (lambda ()
        (when (equal id (org-entry-get nil ende-chat-id-property nil))
          (when owner (user-error "Ambiguous ENDE_CHAT_ID %s; assign a unique ID and save the input" id))
          (setq owner (point))))
      (point-min) (point-max))
     (if (not (and owner with-path)) owner
       (goto-char owner)
       (let ((path (list (ende-factory--owner-step))))
         (while (org-up-heading-safe) (push (ende-factory--owner-step) path))
         path)))))

(defun ende-factory--local-id ()
  "Read just this heading's non-inherited ID, refusing an empty property."
  (ende-factory--check-source-modtime)
  (when-let* ((id (org-entry-get nil ende-chat-id-property nil)))
    (when (string-match-p "\\`[[:space:]]*\\'" id)
      (user-error "Blank ENDE_CHAT_ID; assign a unique ID or remove the property and save"))
    id))

(defun ende-factory--validate-owner (file id)
  "Require this heading and its saved counterpart in FILE to uniquely own ID."
  (let ((path (and (equal id (ende-factory--local-id)) (ende-factory--id-location id t)))
        (coding buffer-file-coding-system))
    (unless (and path (with-temp-buffer
                        (let ((coding-system-for-read coding)) (insert-file-contents file))
                        (delay-mode-hooks (org-mode))
                        (ende-factory--same-owner-p path (ende-factory--id-location id t))))
      (user-error "Cannot match this heading's ENDE_CHAT_ID to the saved outline; save the input first"))))

(defun ende-factory--establish-id (file id candidate)
  "Keep validated ID or assign the ledger-checked CANDIDATE in FILE."
  (ende-factory--check-source-modtime)
  (if id id
    (unless (ende-factory--clean-source-p)
      (user-error "Save the input first so Ende can durably assign ENDE_CHAT_ID"))
    (when (ende-factory--id-location candidate)
      (user-error "Could not assign a fresh ENDE_CHAT_ID; retry submission"))
    (atomic-change-group (org-entry-put nil ende-chat-id-property candidate) (save-buffer))
    (ende-factory--validate-owner file candidate)
    candidate))

(defun ende-factory--acknowledge (heading id)
  "Optionally acknowledge committed ID on HEADING, never replacing source text."
  (when (and (ende-factory--clean-source-p) (equal heading (org-entry-get nil ende-chat-id-property nil)))
    (let ((receipt (org-entry-get nil ende-org-factory-ticket-property))
          (tag (and ende-factory-tag-submitted (not (member "factory_submitted" (org-get-tags nil t))))))
      (when (and receipt (not (equal receipt id)))
        (user-error "Source already records a different receipt: %s" receipt))
      (when (or (not receipt) tag)
        (atomic-change-group
          (org-entry-put nil ende-org-factory-ticket-property id)
          (when tag (org-toggle-tag "factory_submitted" 'on))
          (save-buffer))))))

(defun ende-factory--submit-heading ()
  "Snapshot the current heading and return the committed ticket."
  (org-back-to-heading t)
  (let* ((heading (ende-factory--local-id))
         (file (ende-factory--org-file buffer-file-name))
         (candidate (unless heading (ende-chat--new-id "question")))
         (admission (ende-factory-store-intake file heading candidate))
         (ticket (plist-get admission :ticket)))
    (unless ticket
      (when (org-entry-get nil ende-org-factory-ticket-property)
        (user-error "Source has a receipt but no matching ticket in this ledger"))
      (unless (plist-get admission :registrations)
        (user-error "Approve %s with ende-factory-register before submitting" file)))
    (when heading (ende-factory--validate-owner file heading))
    (unless ticket
      (let* ((doc (ende-chat--conversation-document))
             (node (ende-chat--headline-at-point doc))
             (env (ende-chat-config-resolve-environment
                   (ende-chat--document-tree doc) (ende-chat--document-parent doc) node))
             (roots (ende-factory--project-roots env))
             (name (ende-factory--selected-name env))
             (registration (or (cdr (assoc (symbol-name name) (plist-get admission :registrations)))
                               (user-error "%s is not an approved input for factory %s" file name))))
        (ende-factory-store--check-view-location (plist-get admission :view) (list file) roots)
        (let* ((settings (ende-factory--settings env file name registration))
               (git (ende-factory--git-metadata settings (plist-get (plist-get env :access-policy) :root)))
               (snapshot (save-excursion (ende-factory-snapshot doc node))))
          ;; No ledger connection spans parsing, capture, or saving the ID.
          (goto-char (org-element-property :begin node))
          (setq heading (ende-factory--establish-id file heading candidate)
                ticket (ende-factory-store-accept (ende-chat--new-id "ticket") file heading
                                                  (org-element-property :raw-value node) snapshot
                                                  (if git (plist-put settings :git git) settings) roots admission)))))
    (let ((id (plist-get ticket :id)))
      (condition-case err (ende-factory--acknowledge heading id)
        (error (message "Ticket %s accepted; source not acknowledged: %s" id (error-message-string err)))))
    ticket))

;;;###autoload
(defun ende-factory-submit ()
  "Explicitly submit the Org heading at point and open its durable receipt.
Retrying a submitted heading opens the original snapshot.  A new heading
without a saved ENDE_CHAT_ID must be saved before submission.  This command
never starts a factory, enqueues a job, or creates a checkout."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Factory submission requires an Org heading"))
  (let ((ticket (org-with-wide-buffer (ende-factory--submit-heading))))
    (ende-factory--show-ticket ticket)
    (plist-get ticket :id)))

(provide 'ende-factory)
;;; ende-factory.el ends here
