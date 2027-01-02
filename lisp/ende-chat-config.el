;;; ende-chat-config.el --- Declarative chat tool configuration -*- lexical-binding: t; -*-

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

;; Parse and resolve the deliberately small data language used by Org chat
;; buffers.  Configuration is never evaluated as Emacs Lisp.

;;; Code:

(require 'cl-lib)
(require 'org-element)
(require 'subr-x)
(require 'ende-core)
(require 'ende-org)
(require 'ende-project)
(require 'ende-url)
(require 'ende-tools)
(require 'ende-memory)
(require 'ende-curl)

(declare-function ende-provider-names "ende-provider" ())

(cl-defstruct (ende-chat-config--form
               (:constructor ende-chat-config--make-form))
  value file line parent)

(defvar ende-chat-config--current-form nil
  "Source form being read or applied.")

(defconst ende-chat-config--max-import-depth 32
  "Maximum number of files on an active import chain.")

(defconst ende-chat-config--max-import-bytes (* 4 1024 1024)
  "Maximum cumulative source size per configuration resolution.")

(defvar ende-chat-config--import-bytes-left 0
  "Remaining source budget for the current resolution.")

(defconst ende-chat-config--max-list-depth 32
  "Maximum number of list definitions on an active expansion chain.")

(defconst ende-chat-config--max-list-items 65536
  "Maximum cumulative number of strings spliced per configuration resolution.")

(defconst ende-chat-config--max-list-bytes (* 4 1024 1024)
  "Maximum cumulative byte size of strings spliced per configuration resolution.")

(defvar ende-chat-config--list-items-left 0
  "Remaining string count budget for the current resolution.")

(defvar ende-chat-config--list-bytes-left 0
  "Remaining string byte budget for the current resolution.")

(defcustom ende-mcp-catalog-file (expand-file-name "ende/mcp-servers.ende" user-emacs-directory)
  "User-owned local data file defining MCP servers, never an Org setting.
Each form is (mcp-server NAME (stdio PROGRAM ARG...) (cwd PATH)),
(mcp-server NAME (http URL)) or (mcp-server NAME (codex-app CONNECTOR-ID)).
Use an absolute local executable and literal arguments, or an HTTPS
endpoint (HTTP is allowed on loopback).
The optional stdio (cwd PATH) names an existing local directory.  Relative
paths require an explicit project root; \".\" uses that root.  Absolute paths
and ~/ paths need no root.  Omit cwd to run in `temporary-file-directory'.
Do not put credentials in arguments or URLs.
For codex-app, use a literal connector ID string.  Ende runs the local
`codex app-server' from the global `exec-path' with the CLI's own login.
Grant only trusted actions: direct calls skip Codex's model per-action
approval checks.  Ende declines server requests for approval or input.
Any server may opt into resource downloads with one additional option:
  (download-resources (metadata-key KEY) (directory PATH)
                      (allowed-hosts HOST...) (allowed-types MIME...))
Use literal strings for all values.  Use a local absolute directory or a
path under the explicit project root, without .. components.  List exact
MIME types without parameters and DNS names.  A trailing * after a prefix
in the first DNS label (e.g. cdn*.example.org) matches within that label.
In a chat or role, (tools (mcp NAME \"TOOL\" ...)) grants
only those tools; use \"*\" for all current and future tools on NAME.
The same selectors work with clear-tools."
  :type 'file :risky t :group 'ende)

(defvar ende-chat-config--mcp-catalog-cache nil
  "Optional cell memoizing the catalog within one policy resolution.")

(defun ende-chat-config--location (form)
  "Describe FORM's source and inclusion chain."
  (mapconcat
   #'identity
   (cl-loop for source = form then (ende-chat-config--form-parent source)
            while source
            collect (format "%s:%d" (ende-chat-config--form-file source)
                            (ende-chat-config--form-line source)))
   " <- "))

(defun ende-chat-config--error (format-string &rest arguments)
  "Signal a configuration error formatted with FORMAT-STRING and ARGUMENTS."
  (error "ende chat config: %s%s"
         (apply #'format format-string arguments)
         (if ende-chat-config--current-form
             (format " (at %s)"
                     (ende-chat-config--location ende-chat-config--current-form))
           "")))

(defun ende-chat-config--reject-reader-dispatch (source)
  "Reject Emacs reader dispatch syntax in SOURCE, outside strings/comments."
  (let ((index 0)
        (length (length source))
        (in-string nil)
        (escaped nil)
        (in-comment nil))
    (while (< index length)
      (let ((character (aref source index)))
        (cond
         (in-comment
          (when (= character ?\n)
            (setq in-comment nil)))
         (in-string
          (cond
           (escaped (setq escaped nil))
           ((= character ?\\) (setq escaped t))
           ((= character ?\") (setq in-string nil))))
         ((= character ?\;) (setq in-comment t))
         ((= character ?\") (setq in-string t))
         ((= character ?#)
          (ende-chat-config--error
           "reader dispatch syntax is not allowed")))
        (setq index (1+ index))))))

(defun ende-chat-config--skip-space (source position)
  "Return the first non-whitespace, non-comment position in SOURCE."
  (let ((length (length source))
        done)
    (while (and (< position length) (not done))
      (cond
       ((memq (aref source position) '(?\s ?\t ?\r ?\n))
        (setq position (1+ position)))
       ((= (aref source position) ?\;)
        (setq position
              (or (string-match "\n" source position) length)))
       (t (setq done t))))
    position))

(defun ende-chat-config--locate-form (value source)
  "Attach SOURCE to VALUE and its agent configuration body, if any."
  (let ((form (copy-ende-chat-config--form source)))
    (setf (ende-chat-config--form-value form)
          (if (and (ende-chat-config--proper-list-p value)
                   (eq (car value) 'agent-config)
                   (>= (length value) 2))
              (cons 'agent-config
                    (cons (cadr value)
                          (mapcar (lambda (body-form)
                                    (ende-chat-config--locate-form body-form source))
                                  (cddr value))))
            value))
    form))

(defun ende-chat-config--read-forms (source &optional file line parent)
  "Read located data forms from SOURCE, starting at FILE and LINE.
PARENT identifies the importing form, if any."
  (let* ((file (or file buffer-file-name (buffer-name)))
         (line (or line 1))
         (ende-chat-config--current-form
          (ende-chat-config--make-form :file file :line line :parent parent))
         (position 0)
         forms)
    (ende-chat-config--reject-reader-dispatch source)
    (while (< position (length source))
      (let ((start (ende-chat-config--skip-space source position)))
        (cl-incf line (cl-count ?\n source :start position :end start))
        (setq position start))
      (when (< position (length source))
        (let ((ende-chat-config--current-form
               (ende-chat-config--make-form :file file :line line :parent parent)))
          (condition-case caught
              (let* ((parsed (read-from-string source position))
                     (end (cdr parsed)))
                (push (ende-chat-config--locate-form
                       (car parsed) ende-chat-config--current-form)
                      forms)
                (cl-incf line (cl-count ?\n source :start position :end end))
                (setq position end))
            (error
             (ende-chat-config--error "%s" (error-message-string caught)))))))
    (nreverse forms)))

(defun ende-chat-config--proper-list-p (value)
  "Return non-nil when VALUE is a proper list."
  (and (listp value) (proper-list-p value)))

(defun ende-chat-config--name (value context)
  "Validate and return symbolic VALUE used as a name in CONTEXT."
  (unless (and (symbolp value)
               (not (keywordp value))
               (string-match-p "\\`[[:alnum:]_-]+\\'"
                               (symbol-name value)))
    (ende-chat-config--error "invalid %s name: %S" context value))
  value)

(defun ende-chat-config--tool-name (value)
  "Validate and return registered tool VALUE."
  (let* ((name (ende-chat-config--name value "tool"))
         (tool (ende-tool--find name)))
    (unless tool
      (ende-chat-config--error "unknown tool: %s" name))
    (when (ende-tool-internal-only tool)
      (ende-chat-config--error "internal tool cannot be configured: %s" name))
    (when (eq (ende-tool-resource-kind tool) 'job-evidence)
      (ende-chat-config--error "job-evidence tool cannot be configured: %s" name))
    name))

(defun ende-chat-config--mcp-local-path-p (path)
  "Whether PATH is absolute and local without home expansion."
  (and (stringp path) (file-name-absolute-p path)
       (not (string-prefix-p "~" path)) (not (file-remote-p path))))

(defun ende-chat-config--mcp-transport (spec)
  "Validate catalog transport SPEC without starting it or echoing its values."
  (pcase spec
    (`(stdio ,program . ,args)
     (unless (and (proper-list-p args) (cl-every #'stringp (cons program args))
                  (ende-chat-config--mcp-local-path-p program)
                  (not (cl-some (lambda (arg) (string-match-p "\0" arg)) (cons program args))))
       (error "Invalid MCP stdio transport"))
     spec)
    (`(http ,(and (pred stringp) url))
     (list 'http (ende-curl--validated-url (list :url url))))
    (`(codex-app ,(and (pred stringp) connector))
     (when (or (string-empty-p connector) (string-match-p "[[:space:][:cntrl:]]" connector))
       (error "Invalid Codex app connector ID"))
     ;; Never search the chat's directory, including via nil or relative entries.
     (let ((exec-path (seq-filter #'ende-chat-config--mcp-local-path-p (default-value 'exec-path)))
           (exec-suffixes (default-value 'exec-suffixes)))
       (list 'codex-app connector (executable-find "codex") "app-server")))
    (_ (error "Invalid MCP transport"))))

(defun ende-chat-config--mcp-download-host (value)
  "Normalize a DNS name or first-label prefix pattern VALUE."
  ;; Substitute one DNS character so ordinary host validation still checks
  ;; label lengths, all other characters and the fixed suffix.
  (let* ((star (string-search "*" value))
         (probe (if star (concat (substring value 0 star) "x" (substring value (1+ star))) value))
         (parsed (ende-url--host probe))
         (host (plist-get parsed :host)))
    (unless (and (eq (plist-get parsed :host-kind) 'dns)
                 (or (not star) (and (> star 0) (equal (string-search "." host) (1+ star)))))
      (error "Invalid MCP download host"))
    (when star (aset host star ?*))
    host))

(defun ende-chat-config--mcp-download-type (value)
  "Normalize a literal MIME type VALUE without parameters or wildcards."
  (let ((case-fold-search nil)
        (name "[a-zA-Z0-9][a-zA-Z0-9!#$&^_.+-]\\{0,126\\}"))
    (unless (string-match-p (concat "\\`" name "/" name "\\'") value)
      (error "Invalid MCP download MIME type"))
    (downcase value)))

(defun ende-chat-config--mcp-allowlist (values normalize)
  "Apply NORMALIZE to VALUES and return a canonical JSON array."
  (let ((items (delete-dups (mapcar normalize values))))
    (unless (= (length items) (length values)) (error "Duplicate MCP download rule"))
    (vconcat (sort items #'string<))))

(defun ende-chat-config--mcp-downloads (options)
  "Validate literal download OPTIONS and return the private binding data."
  (let (key directory hosts types)
    (dolist (option options)
      (unless (and (proper-list-p option) (cdr option)) (error "Invalid MCP download option"))
      (dolist (value (cdr option))
        (unless (and (stringp value) (not (string-blank-p value)) (not (string-match-p "[[:cntrl:]]" value)))
          (error "Invalid MCP download value")))
      (pcase option
        ((and `(metadata-key ,value) (guard (not key))) (setq key value))
        ((and `(directory ,path) (guard (not directory)))
         (when (member ".." (split-string path "[/\\\\]" t)) (error "Invalid MCP download directory"))
         (setq directory (ende-tools-validate-host-cwd path)))
        ((and `(allowed-hosts . ,values) (guard (not hosts)))
         (setq hosts (ende-chat-config--mcp-allowlist values #'ende-chat-config--mcp-download-host)))
        ((and `(allowed-types . ,values) (guard (not types)))
         (setq types (ende-chat-config--mcp-allowlist values #'ende-chat-config--mcp-download-type)))
        (_ (error "Invalid MCP download option"))))
    (unless (and key directory hosts types) (error "Incomplete MCP download options"))
    (list :metadata-key key :directory directory :allowed-hosts hosts :allowed-types types)))

(defun ende-chat-config--mcp-entry (name spec options)
  "Bind NAME to transport SPEC and literal OPTIONS without resolving paths."
  (let ((transport (ende-chat-config--mcp-transport spec)) cwd downloads)
    (dolist (option options)
      (pcase option
        ((and `(cwd ,path) (guard (and (not cwd) (eq (car transport) 'stdio))))
         (setq cwd (ende-tools-validate-host-cwd path)))
        ((and `(download-resources . ,rules) (guard (not downloads)))
         (setq downloads (ende-chat-config--mcp-downloads rules)))
        (_ (error "Invalid MCP server options"))))
    (let* ((launch (vconcat (list (symbol-name (car transport))) (cdr transport)))
           (binding (cond (downloads (vector launch (or cwd :null) downloads))
                          (cwd (vector launch cwd))
                          (t launch))))
      (list name transport (secure-hash 'sha256 (json-serialize binding)) cwd downloads))))

(defun ende-chat-config-mcp-catalog ()
  "Read trusted definitions as (NAME TRANSPORT BINDING CWD DOWNLOADS) entries.
BINDING identifies the transport and options without copying them into grants."
  (let ((file (default-value 'ende-mcp-catalog-file)))
    (unless (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file)))
      (error "The MCP catalog must be an absolute local file"))
    (let ((attrs (file-attributes file 'integer)))
      (unless (and attrs (not (file-attribute-type attrs)) (file-regular-p file)
                   (equal (file-attribute-user-id attrs) (user-uid))
                   (zerop (logand (file-modes file) #o022)))
        (error "Expected a user-owned regular MCP catalog, not writable by group or others")))
    ;; Never interpolate parser errors: malformed entries can contain credentials.
    (condition-case nil
        (let ((ende-chat-config--import-bytes-left (* 256 1024)) entries)
          (dolist (source (ende-chat-config--read-config-file file))
            (pcase (ende-chat-config--form-value source)
              (`(mcp-server ,name ,spec . ,options)
               (unless (and name (not (eq name t)) (ende-chat-config--name name "MCP server")
                            (not (assq name entries)))
                 (error "Invalid MCP server name"))
               (push (ende-chat-config--mcp-entry name spec options) entries))
              (_ (error "Not an MCP server definition"))))
          (nreverse entries))
      (error (error "Invalid MCP catalog; check its server definitions")))))

(defun ende-chat-config--mcp-alias (server remote)
  "Return a stable provider-safe name for SERVER's REMOTE tool."
  (let* ((case-fold-search nil)
         (component (rx string-start (+ (any "a-zA-Z0-9-")) (* "_" (+ (any "a-zA-Z0-9-"))) string-end))
         (server (symbol-name server))
         (label (concat server "__" remote)))
    (intern
     (if (and (<= (length label) 59) (string-match-p component server) (string-match-p component remote))
         (concat "mcp__" label)
       (concat "mcpx_" (replace-regexp-in-string "[^A-Za-z0-9_-]" "_" (substring label 0 (min 34 (length label))))
               "_" (substring (secure-hash 'sha256 (concat server "\0" remote)) 0 24))))))

(defun ende-chat-config--mcp-tool-name-p (name)
  "Return non-nil for a valid MCP tool NAME."
  (and (stringp name) (<= 1 (length name) 256)
       (not (string-match-p "[[:cntrl:]]" name))))

(defun ende-chat-config--mcp-grants (selector configuration)
  "Resolve (mcp SERVER TOOL...) SELECTOR in CONFIGURATION without discovery."
  (let* ((remotes (and (proper-list-p selector) (eq (car-safe selector) 'mcp)
                       (ende-chat-config--resolve-strings (cddr selector) configuration)))
         (server (if (and remotes (cl-every #'ende-chat-config--mcp-tool-name-p remotes))
                     (ende-chat-config--name (cadr selector) "MCP server")
                   (ende-chat-config--error "expected (mcp SERVER \"tool\" ...)")))
         (cache ende-chat-config--mcp-catalog-cache)
         (catalog (if (and cache (car cache)) (cdr cache)
                    (let ((entries (ende-chat-config-mcp-catalog)))
                      (when cache (setcar cache t) (setcdr cache entries)) entries)))
         (entry (assq server catalog)))
    (unless entry (ende-chat-config--error "unknown MCP server: %s" server))
    (pcase (cadr entry)
      (`(codex-app ,_ nil . ,_) (ende-chat-config--error "No local codex executable on global exec-path")))
    (cl-loop for remote in remotes for name = (ende-chat-config--mcp-alias server remote)
             when (ende-tool--find name) do (ende-chat-config--error "MCP name conflicts with registered tool: %s" name)
             collect (list name server remote (nth 2 entry)))))

(defun ende-chat-config--select-mcp (configuration selector clear)
  "Apply SELECTOR to CONFIGURATION, removing grants when CLEAR.
A server has either named grants or one wildcard with excluded names
in its fifth field.  Never mutate a grant inherited from another scope."
  (dolist (grant (ende-chat-config--mcp-grants selector configuration))
    (let* ((grants (plist-get configuration :mcp-tools))
           (server (cadr grant)) (remote (caddr grant))
           (wild (cl-find-if (lambda (g) (and (eq (cadr g) server) (equal (caddr g) "*"))) grants))
           (existing (assq (car grant) grants)))
      (when (and existing (not (equal (cl-subseq existing 0 4) grant)))
        (ende-chat-config--error "conflicting MCP tool name: %s" (car grant)))
      (setf (plist-get configuration :mcp-tools)
            (cond
             ((equal remote "*")
              (let ((others (cl-remove server grants :key #'cadr)))
                (if clear others (cons grant others))))
             (wild
              (let* ((excluded (nth 4 wild))
                     (names (if clear (cl-adjoin remote excluded :test #'equal) (remove remote excluded))))
                (cons (append (cl-subseq wild 0 4) (when names (list names))) (remq wild grants))))
             (clear (remq existing grants))
             (existing grants)
             (t (cons grant grants)))))))

(defun ende-chat-config--provider-name (value)
  "Validate and return configured provider VALUE."
  (unless (and (symbolp value) (not (keywordp value))
               (memq value (ende-provider-names)))
    (ende-chat-config--error "provider expects a configured provider name"))
  value)

(defun ende-chat-config--model-id (value configuration)
  "Resolve and validate model ID VALUE in CONFIGURATION."
  (setq value (ende-chat-config--resolve-string value configuration))
  (unless (ende-valid-model-id-p value)
    (ende-chat-config--error
     "model ID must be 1 to 512 characters without controls or line/paragraph separators"))
  value)

(defun ende-chat-config--model-choice (entry configuration)
  "Parse ENTRY into one model choice in a named role's CONFIGURATION."
  (unless (ende-chat-config--proper-list-p entry)
    (ende-chat-config--error "models expects a list for each model"))
  (let* ((model (ende-chat-config--model-id (car entry) configuration))
         (options (cdr entry))
         (choice (list :model model)))
    (when (string-blank-p model)
      (ende-chat-config--error "models expects entries starting with a nonblank model ID"))
    (unless (cl-evenp (length options))
      (ende-chat-config--error "model %S expects option/value pairs" model))
    (cl-loop for (key value) on options by #'cddr do
             (unless (memq key '(:purpose :provider :reasoning-effort))
               (ende-chat-config--error "unknown option %S for model %S" key model))
             (when (plist-member choice key)
               (ende-chat-config--error "model %S repeats %s" model key))
             (if (eq key :provider)
                 (ende-chat-config--provider-name value)
               (setq value (ende-chat-config--resolve-string value configuration))
               (when (string-blank-p value)
                 (ende-chat-config--error "model %S expects a nonblank string for %s" model key)))
             (setq choice (plist-put choice key value)))
    (plist-put choice :model-source (ende-chat-config--location ende-chat-config--current-form))))

(defun ende-chat-config--model-choices (arguments configuration)
  "Parse model choices and optional provider from ARGUMENTS in CONFIGURATION."
  (let ((seen (make-hash-table :test #'equal)) choices)
    (while (consp (car arguments))
      (let* ((choice (ende-chat-config--model-choice (pop arguments) configuration))
             (model (plist-get choice :model)))
        (when (gethash model seen)
          (ende-chat-config--error "duplicate model ID %S" model))
        (puthash model t seen)
        (push choice choices)))
    (unless choices
      (ende-chat-config--error "models expects one or more model entries"))
    (when arguments
      (unless (and (eq (car arguments) :provider) (= (length arguments) 2))
        (ende-chat-config--error "models accepts only a single trailing :provider NAME"))
      (let ((provider (ende-chat-config--provider-name (cadr arguments))))
        (setq choices
              (mapcar (lambda (choice)
                        (when (plist-get choice :provider)
                          (ende-chat-config--error "shared :provider conflicts with :provider for model %S"
                                                   (plist-get choice :model)))
                        (plist-put choice :provider provider))
                      choices))))
    (cl-sort choices #'string< :key (lambda (choice) (plist-get choice :model)))))

(defun ende-chat-config--file-pattern (value resource)
  "Validate existing project-relative file pattern VALUE for RESOURCE."
  (unless (and (stringp value)
               (not (string-empty-p value))
               (not (file-name-absolute-p value))
               (not (member ".." (split-string value "/" t))))
    (ende-chat-config--error
     "invalid path pattern in resource %s: %S" resource value))
  value)

(defun ende-chat-config--resource-pattern (value type resource)
  "Validate VALUE for RESOURCE of TYPE, compiling URL patterns."
  (if (eq type 'file)
      (ende-chat-config--file-pattern value resource)
    (unless (stringp value)
      (ende-chat-config--error
       "URL pattern in resource %s must be a string" resource))
    (condition-case caught
        (ende-url-pattern-compile value)
      (error
       (ende-chat-config--error
        "invalid URL pattern in resource %s: %s"
        resource (error-message-string caught))))))

(defun ende-chat-config--resource-type (value resource)
  "Validate resource type VALUE for RESOURCE."
  (unless (memq value '(file url))
    (ende-chat-config--error "unsupported type %S in resource %s" value resource))
  value)

(defun ende-chat-config--local-blocks (tree)
  "Map Org nodes in TREE to their direct, authored `ende' config blocks."
  (let ((blocks (make-hash-table :test #'eq))
        (candidates (make-hash-table :test #'eql))
        end)
    (org-element-map tree 'special-block
      (lambda (block)
        (let* ((section (org-element-parent block))
               (node (and (eq (org-element-type section) 'section)
                          (org-element-parent section))))
          (when (and node (memq (org-element-type node) '(org-data headline))
                     (string= (downcase (org-element-property :type block)) "ende")
                     (not (org-element-property :results block)))
            (puthash (org-element-post-affiliated block) (cons node block) candidates)
            (setq end (org-element-end block))))))
    ;; Org can expose complete special blocks inside an unfinished literal.
    ;; Only the actual opening lines of outer blocks are eligible.
    (when end
      (org-with-wide-buffer
       (narrow-to-region (point-min) end)
       (dolist (range (plist-get (ende-org--scan-blocks) :ranges))
         (when-let* ((entry (gethash (car range) candidates)))
           (push (cdr entry) (gethash (car entry) blocks))))))
    blocks))

(defun ende-chat-config--block-source (block)
  "Return the body text of Org configuration BLOCK."
  (let ((begin (org-element-property :contents-begin block))
        (end (org-element-property :contents-end block)))
    (if (and begin end)
        (buffer-substring-no-properties begin end)
      "")))

(defun ende-chat-config--block-forms (block &optional file parent)
  "Read configuration BLOCK in FILE, imported by PARENT if non-nil."
  (let* ((file (or file buffer-file-name (buffer-name)))
         (ende-chat-config--current-form
          (ende-chat-config--make-form
           :file file :line (line-number-at-pos
                            (org-element-property :begin block) t)
           :parent parent))
         (parameters (string-trim
                      (or (org-element-property :parameters block) ""))))
    (unless (string-empty-p parameters)
      (ende-chat-config--error "ende blocks do not accept parameters"))
    (ende-chat-config--read-forms
     (ende-chat-config--block-source block) file
     (line-number-at-pos (or (org-element-property :contents-begin block)
                            (org-element-property :begin block)) t)
     parent)))

(defun ende-chat-config--agent-definition (form)
  "Validate and return the (NAME . BODY) definition in FORM."
  (unless (and (ende-chat-config--proper-list-p form) (cadr form))
    (ende-chat-config--error "malformed agent-config definition: %S" form))
  (let ((name (ende-chat-config--name (nth 1 form) "agent config"))
        (body (cddr form)))
    (dolist (source body)
      (let ((ende-chat-config--current-form source)
            (body-form (ende-chat-config--form-value source)))
        (unless (ende-chat-config--proper-list-p body-form)
          (ende-chat-config--error "malformed form in agent-config %s: %S"
                                   name body-form))
        (when (eq (car body-form) 'agent-config)
          (ende-chat-config--error "nested agent-config definitions are not allowed"))))
    (cons name body)))

(defun ende-chat-config--read-config-file (file)
  "Read UTF-8 configuration or a single whole-file Ende block from FILE."
  (let ((parent ende-chat-config--current-form))
    (with-temp-buffer
      (let ((ende-chat-config--current-form
             (ende-chat-config--make-form :file file :line 1 :parent parent))
            (case-fold-search t))
        (insert-file-contents-literally
         file nil 0 (1+ ende-chat-config--import-bytes-left))
        (cl-decf ende-chat-config--import-bytes-left (buffer-size))
        (when (< ende-chat-config--import-bytes-left 0)
          (ende-chat-config--error "config imports exceed the %d-byte limit"
                                   ende-chat-config--max-import-bytes))
        (decode-coding-region (point-min) (point-max) 'utf-8)
        (goto-char (point-min))
        (skip-chars-forward " \t\r\n")
        (if (looking-at-p "#\\+begin_ende\\(?:[ \t\r\n]\\|\\'\\)")
            (let* ((tree (org-element-parse-buffer 'element))
                   (blocks (gethash tree (ende-chat-config--local-blocks tree)))
                   (block (car blocks)))
              (unless (and block (null (cdr blocks))
                           (string-blank-p
                            (buffer-substring-no-properties
                             (point-min) (org-element-property :begin block)))
                           (string-blank-p
                            (buffer-substring-no-properties
                             (org-element-property :end block) (point-max))))
                (ende-chat-config--error
                 "config file must contain only one complete Ende block"))
              (ende-chat-config--block-forms block file parent))
          (ende-chat-config--read-forms (buffer-string) file 1 parent))))))

(defun ende-chat-config--expand-file (path directory stack)
  "Expand PATH relative to DIRECTORY, checking the active import STACK."
  (let* ((named (expand-file-name path directory)) (file named))
    (when (file-remote-p file)
      (ende-chat-config--error "config files must be local: %s" file))
    (condition-case failure
        (progn
          (setq file (file-truename file))
          (unless (and (not (file-remote-p file))
                       (file-regular-p file) (file-readable-p file))
            (ende-chat-config--error
             "config requires a readable regular file: %s" file))
          (when (member file stack)
            (ende-chat-config--error "config import cycle: %s" file))
          (when (>= (length stack) ende-chat-config--max-import-depth)
            (ende-chat-config--error "config import depth exceeds %d"
                                     ende-chat-config--max-import-depth))
          (ende-chat-config--expand-body
           (ende-chat-config--read-config-file file)
           ;; Cycles use canonical identities; a relative import uses the
           ;; directory by which its author selected the including file.
           (file-name-directory named) (cons file stack)))
      (file-error
       (ende-chat-config--error "cannot read config %s: %s"
                                file (error-message-string failure))))))

(defun ende-chat-config--expand-body (forms directory &optional stack)
  "Prepend imports to located FORMS, resolving paths against DIRECTORY.
STACK contains the canonical filenames currently being expanded."
  (let (imports local)
    (dolist (source forms)
      (let ((ende-chat-config--current-form source)
            (form (ende-chat-config--form-value source)))
        (unless (ende-chat-config--proper-list-p form)
          (ende-chat-config--error "configuration form must be a list: %S" form))
        (pcase (car form)
          ('config
           (unless (and (cdr form)
                        (cl-every (lambda (path)
                                    (and (stringp path)
                                         (not (string-blank-p path))))
                                  (cdr form)))
             (ende-chat-config--error "config expects one or more path strings"))
           (dolist (path (cdr form))
             (dolist (import (ende-chat-config--expand-file path directory stack))
               (push import imports))))
          ('agent-config
           (let* ((definition (ende-chat-config--agent-definition form))
                  (expanded
                   (cons 'agent-config
                         (cons (car definition)
                               (ende-chat-config--expand-body
                                (cdr definition) directory stack)))))
             (ende-chat-config--agent-definition expanded)
             (setf (ende-chat-config--form-value source) expanded)
             (push source local)))
          (_ (push source local)))))
    (nconc (nreverse imports) (nreverse local))))

(defun ende-chat-config--lookup (name definitions)
  "Return NAME's definition in alist DEFINITIONS."
  (cdr (assq name definitions)))

(defun ende-chat-config--put (name value definitions)
  "Set NAME to VALUE in DEFINITIONS and return the updated alist."
  (if (assq name definitions)
      (cons (cons name value) (assq-delete-all name definitions))
    (cons (cons name value) definitions)))

(defun ende-chat-config--define-string (form configuration)
  "Install a string, path or pending list from FORM in CONFIGURATION."
  (unless (and (= (length form) 3) (not (memq (cadr form) '(nil t))))
    (ende-chat-config--error
     "define expects a name and a string, (path STRING) or (list VALUE...)"))
  (let* ((name (ende-chat-config--name (cadr form) "string"))
         (value (pcase (caddr form)
                  ((pred stringp) (caddr form))
                  (`(path ,(and (pred stringp) path))
                   ;; Imports have already been expanded; use the chat's directory.
                   (condition-case failure
                       (expand-file-name path default-directory)
                     (error (ende-chat-config--error "cannot expand path: %s"
                                                     (error-message-string failure)))))
                  ;; Keep the source until forward references can be resolved.
                  ((and `(list . ,_) (pred proper-list-p)) ende-chat-config--current-form)
                  (_ (ende-chat-config--error
                      "define %s expects a string, (path STRING) or (list VALUE...)" name)))))
    (plist-put configuration :strings
               (ende-chat-config--put name value (plist-get configuration :strings)))))

(defun ende-chat-config--string-value (value configuration &optional stack)
  "Return a string or list for VALUE in CONFIGURATION.
STACK holds the list names currently being expanded."
  (cond
   ((stringp value) value)
   ((and (symbolp value) (not (keywordp value)) (not (memq value '(nil t))))
    (let ((entry (assq value (plist-get configuration :strings))))
      (unless entry (ende-chat-config--error "undefined string: %s" value))
      (when (ende-chat-config--form-p (cdr entry))
        (when (memq value stack)
          (ende-chat-config--error "string list cycle: %s" value))
        (when (>= (length stack) ende-chat-config--max-list-depth)
          (ende-chat-config--error "string list depth exceeds %d" ende-chat-config--max-list-depth))
        (let* ((ende-chat-config--current-form (cdr entry))
               (form (ende-chat-config--form-value ende-chat-config--current-form)))
          ;; Freeze each list once in its defining scope, including empty lists.
          (setcdr entry (ende-chat-config--resolve-strings
                         (cdr (caddr form)) configuration (cons value stack)))))
      (cdr entry)))
   (t (ende-chat-config--error "expected a string or a defined name"))))

(defun ende-chat-config--resolve-string (value configuration)
  "Return one literal or defined string for VALUE in CONFIGURATION."
  (let ((resolved (ende-chat-config--string-value value configuration)))
    (unless (stringp resolved)
      (ende-chat-config--error "expected a single string, not list %s" value))
    resolved))

(defun ende-chat-config--resolve-strings (values configuration &optional stack)
  "Resolve VALUES in CONFIGURATION, splicing named lists in order.
STACK holds the list names currently being expanded."
  (let (strings)
    (dolist (value values (nreverse strings))
      (let ((resolved (ende-chat-config--string-value value configuration stack)))
        (if (stringp resolved)
            (push resolved strings)
          (dolist (string resolved)
            (when (or (< (cl-decf ende-chat-config--list-items-left) 0)
                      (< (cl-decf ende-chat-config--list-bytes-left (string-bytes string)) 0))
              (ende-chat-config--error
               "string list expansion exceeds %d items or %d bytes"
               ende-chat-config--max-list-items ende-chat-config--max-list-bytes))
            (push string strings)))))))

(defun ende-chat-config--canonical-root (path)
  "Expand and canonicalize existing directory PATH."
  (unless (stringp path)
    (ende-chat-config--error "root must be a string"))
  (let ((expanded (expand-file-name path)))
    (unless (file-directory-p expanded)
      (ende-chat-config--error "root is not an existing directory: %s" path))
    (ende-project-normalize-root expanded)))

(defun ende-chat-config--podman-image (value)
  "Validate and return digest-pinned Podman image VALUE."
  (unless (and (stringp value)
               (string-match-p
                "\\`[[:graph:]]+@sha256:[[:xdigit:]]\\{64\\}\\'"
                value))
    (ende-chat-config--error
     "podman-image must be pinned with a sha256 digest"))
  value)

(defun ende-chat-config--podman-args (args)
  "Validate and return the trusted Podman run options ARGS."
  ;; A bare option could consume the next argument, and a positional
  ;; argument would replace the pinned image instead of configuring it.
  (let ((case-fold-search nil))
    (dolist (arg args args)
      (unless (and (stringp arg)
                   (string-match "\\`--\\([a-z][a-z0-9-]*\\)=[^[:cntrl:]]*\\'" arg))
        (ende-chat-config--error "podman-args expects --option=value strings"))
      (let ((name (match-string 1 arg)))
        (when (member name '("detach" "entrypoint" "name" "pull" "rootfs"))
          (ende-chat-config--error "podman-args: Ende manages --%s" name))))))

(defun ende-chat-config--remove-grants (predicate configuration)
  "Remove grants matching PREDICATE from CONFIGURATION.
Grants are (RESOURCE . TARGET) pairs, keyed by tool."
  (let (assignments)
    (dolist (entry (plist-get configuration :grants))
      (let ((remaining (cl-remove-if predicate (cdr entry))))
        (when remaining
          (push (cons (car entry) remaining) assignments))))
    (plist-put configuration :grants (nreverse assignments))))

(defun ende-chat-config--define-group (form configuration)
  "Install group FORM in CONFIGURATION, revoking its inherited permissions."
  (unless (and (ende-chat-config--proper-list-p form) (>= (length form) 3))
    (ende-chat-config--error "malformed group definition: %S" form))
  (let* ((name (ende-chat-config--name (nth 1 form) "group"))
         (groups (plist-get configuration :groups))
         (tools (delete-dups
                 (mapcar #'ende-chat-config--tool-name (cddr form)))))
    (when (ende-tool--find name)
      (ende-chat-config--error "group name conflicts with registered tool: %s"
                               name))
    (when (assq name groups)
      (setq configuration
            (plist-put configuration :active-targets
                       (remq name (plist-get configuration :active-targets)))
            configuration
            (ende-chat-config--remove-grants
             (lambda (grant) (eq (cdr grant) name)) configuration)))
    (plist-put configuration :groups
               (ende-chat-config--put name tools groups))))

(defun ende-chat-config--define-resource (form configuration)
  "Install resource FORM in CONFIGURATION, revoking its inherited grants."
  (unless (and (ende-chat-config--proper-list-p form) (>= (length form) 3))
    (ende-chat-config--error "malformed resource definition: %S" form))
  (let* ((name (ende-chat-config--name (nth 1 form) "resource"))
         (resources (plist-get configuration :resources))
         (tail (cddr form))
         (type 'file)
         (type-seen nil)
         (resource-root nil)
         (root-seen nil)
         (private nil)
         (private-seen nil)
         (rules-seen nil)
         includes excludes include-patterns exclude-patterns)
    (while tail
      (let ((form-part (pop tail)))
        (cond
         ((and (ende-chat-config--proper-list-p form-part)
               (memq (car form-part) '(include exclude)))
          (setq rules-seen t)
          (dolist (value (or (ende-chat-config--resolve-strings (cdr form-part) configuration)
                             (ende-chat-config--error "%s needs a pattern in resource %s"
                                                      (car form-part) name)))
            (let ((include (eq (car form-part) 'include))
                  (pattern (ende-chat-config--resource-pattern value type name)))
              (if include (push value includes) (push value excludes))
              (when (eq type 'url)
                (if include
                    (push pattern include-patterns)
                  (push pattern exclude-patterns))))))
         ((memq form-part '(:type :root :allow-private-addresses))
          (when rules-seen
            (ende-chat-config--error
             "resource options must precede include/exclude rules (%s)" name))
          (unless tail
            (ende-chat-config--error "resource option %s needs a value" form-part))
          (let ((value (pop tail)))
            (pcase form-part
              (:type
               (when type-seen
                 (ende-chat-config--error "resource %s repeats :type" name))
               (setq type (ende-chat-config--resource-type value name)
                     type-seen t))
              (:root
               (when root-seen
                 (ende-chat-config--error "resource %s repeats :root" name))
               (setq value (ende-chat-config--resolve-string value configuration))
               (when (file-remote-p value)
                 (ende-chat-config--error
                  "resource :root must be a local directory (%s)" name))
               (setq resource-root
                     (ende-chat-config--canonical-root value)
                     root-seen t))
              (:allow-private-addresses
               (when private-seen
                 (ende-chat-config--error
                  "resource %s repeats :allow-private-addresses" name))
               (unless (memq value '(t nil))
                 (ende-chat-config--error
                  ":allow-private-addresses must be t or nil in resource %s" name))
               (setq private value private-seen t)))))
         (t
          (ende-chat-config--error "malformed rule or option in resource %s: %S"
                                   name form-part)))))
    (unless includes
      (ende-chat-config--error "resource %s needs an explicit include" name))
    (setq includes (nreverse includes)
          excludes (nreverse excludes)
          include-patterns (nreverse include-patterns)
          exclude-patterns (nreverse exclude-patterns))
    (when (and private-seen (not (eq type 'url)))
      (ende-chat-config--error
       ":allow-private-addresses is only valid for URL resources (%s)" name))
    (when (and root-seen (not (eq type 'file)))
      (ende-chat-config--error
       ":root is only valid for file resources (%s)" name))
    (when (and private
               (cl-some (lambda (pattern)
                          (memq (plist-get pattern :host-kind)
                                '(any-dns subdomains)))
                        (append include-patterns exclude-patterns)))
      (ende-chat-config--error
       "private-enabled resource %s must use exact URL hosts" name))
    (when (assq name resources)
      (let ((revoked (plist-get configuration :revoked-resources)))
        (dolist (entry (plist-get configuration :grants))
          (when (assq name (cdr entry))
            (setq revoked
                  (ende-chat-config--put
                   (car entry)
                   (cl-adjoin name (cdr (assq (car entry) revoked)))
                   revoked))))
        (setq configuration
              (plist-put configuration :revoked-resources revoked)))
      (setq configuration
            (ende-chat-config--remove-grants
             (lambda (grant) (eq (car grant) name)) configuration)))
    (plist-put configuration :resources
               (ende-chat-config--put
                name (list :type type
                           :root resource-root
                           :include includes :exclude excludes
                           :allow-private-addresses private
                           :include-regexps
                           (and (eq type 'file)
                                (mapcar #'wildcard-to-regexp includes))
                           :exclude-regexps
                           (and (eq type 'file)
                                (mapcar #'wildcard-to-regexp excludes))
                           :include-url-patterns include-patterns
                           :exclude-url-patterns exclude-patterns)
                resources))))

(defun ende-chat-config--target-tools (name configuration)
  "Return the tools selected by group or tool NAME in CONFIGURATION."
  (let ((name (ende-chat-config--name name "tool or group")))
    (or (ende-chat-config--lookup name (plist-get configuration :groups))
        (list (ende-chat-config--tool-name name)))))

(defun ende-chat-config--resolve-tools (names configuration)
  "Expand tool or group NAMES using CONFIGURATION's group definitions."
  (let (tools)
    (dolist (name names)
      (dolist (tool (ende-chat-config--target-tools name configuration))
        (push tool tools)))
    (delete-dups (nreverse tools))))

(defun ende-chat-config--host-command-program (program)
  "Validate PROGRAM as a bare executable name or local absolute path."
  (unless (and (not (member program '("." "..")))
               (not (file-remote-p program))
               (not (string-match-p "[[:cntrl:]]" program))
               (or (string-match-p "\\`[^/[:space:]]+\\'" program)
                   (and (file-name-absolute-p program)
                        (not (string-prefix-p "~" program)))))
    (ende-chat-config--error
     "host command executable must be a bare name or local absolute path: %S"
     program)))

(defun ende-chat-config--host-command-rules (rules configuration)
  "Resolve, validate and normalize host command RULES in CONFIGURATION."
  (cond
   ((equal rules '(:unrestricted)) :unrestricted)
   ((or (null rules) (memq :unrestricted rules))
    (ende-chat-config--error
     "expected host command rules or sole :unrestricted"))
   (t
    (let (open fixed prefix project-git)
      (dolist (rule rules)
        (cond
         ((eq rule :project-git) (setq project-git t))
         ((or (stringp rule) (symbolp rule))
          (let ((program (ende-chat-config--resolve-string rule configuration)))
            (ende-chat-config--host-command-program program)
            (push program open)))
         ((and (ende-chat-config--proper-list-p rule)
               (memq (car rule) '(:fixed-args :prefix-args)))
          (let ((argv (ende-chat-config--resolve-strings (cdr rule) configuration)))
            (unless argv
              (ende-chat-config--error "%s needs a command" (car rule)))
            (when (and (eq (car rule) :prefix-args) (null (cdr argv)))
              (ende-chat-config--error ":prefix-args needs a command and at least one argument"))
            (ende-chat-config--host-command-program (car argv))
            (if (eq (car rule) :fixed-args)
                (push argv fixed)
              (push argv prefix))))
         (t
          (ende-chat-config--error
           "expected :project-git, a command, (:fixed-args COMMAND ARG...), or (:prefix-args COMMAND ARG...): %S"
           rule))))
      (when (and project-git
                 (cl-some (lambda (program) (equal (file-name-nondirectory program) "git"))
                          (append open (mapcar #'car fixed) (mapcar #'car prefix))))
        (ende-chat-config--error "use :project-git instead of other git rules"))
      (setq open (delete-dups (nreverse open))
            fixed (delete-dups (nreverse fixed))
            prefix (delete-dups (nreverse prefix)))
      (setq prefix
            (cl-remove-if
             (lambda (argv)
               (or (member (car argv) open)
                   (cl-some (lambda (other)
                              (and (not (equal argv other))
                                   (ende-tools--argv-prefix-p other argv)))
                            prefix)))
             prefix)
            fixed
            (cl-remove-if
             (lambda (argv)
               (or (member (car argv) open)
                   (cl-some (lambda (rule)
                              (ende-tools--argv-prefix-p rule argv))
                            prefix)))
             fixed))
      (append (list :restricted t :open open :fixed fixed)
              (when prefix (list :prefix prefix))
              (when project-git (list :project-git t)))))))

(defun ende-chat-config--resource-names (names configuration)
  "Validate resource NAMES against CONFIGURATION."
  (unless names
    (ende-chat-config--error "at least one resource is required"))
  (delete-dups
   (mapcar (lambda (name)
             (let ((name (ende-chat-config--name name "resource")))
               (unless (assq name (plist-get configuration :resources))
                 (ende-chat-config--error "unknown resource: %s" name))
               name))
           names)))

(defun ende-chat-config--check-assignment-types (tools resources configuration)
  "Reject incompatible RESOURCES assigned to TOOLS."
  (dolist (tool-name tools)
    (let* ((tool (ende-tool--find tool-name))
           (kind (ende-tool-resource-kind tool)))
      (unless (eq kind 'none)
        (dolist (resource-name resources)
          (let* ((resource (ende-chat-config--lookup
                            resource-name (plist-get configuration :resources)))
                 (type (plist-get resource :type)))
            (unless (eq kind type)
              (ende-chat-config--error
               "resource %s has type %s and cannot be assigned to %s (%s)"
               resource-name type tool-name kind))))))))

(defun ende-chat-config--validate-grant-types (configuration)
  "Validate all grants in CONFIGURATION, including inactive tool grants."
  (dolist (entry (plist-get configuration :grants))
    (ende-chat-config--check-assignment-types
     (list (car entry)) (mapcar #'car (cdr entry)) configuration))
  configuration)

(defun ende-chat-config--describe-assignment (source)
  "Describe the original selectors and resources of assignment SOURCE."
  (let ((form (ende-chat-config--form-value source)))
    (format "      - %s at %s: %s"
            (if (eq (car form) 'set-tool-resources) "set" "add")
            (ende-chat-config--location source)
            (mapconcat (lambda (name)
                         (if (eq name :resources) "→" (symbol-name name)))
                       (cdr form) " "))))

(defun ende-chat-config--declare-assignment (tools additive declarations)
  "Record the assignment to TOOLS in this block's DECLARATIONS.
Only ADDITIVE assignments may target previously assigned tools."
  (unless additive
    (let ((sources (list ende-chat-config--current-form)) shared repeated)
      (pcase-dolist (`(,source . ,targets) (gethash :assignments declarations))
        (when-let* ((overlap (cl-intersection tools targets)))
          (push source sources)
          (setq shared (append overlap shared))
          (when (eq (car (ende-chat-config--form-value source)) 'set-tool-resources)
            (setq repeated t))))
      (when shared
        (let ((ende-chat-config--current-form nil)
              (conflicts (cl-loop for tool in tools when (memq tool shared) collect tool)))
          (ende-chat-config--error
           "set-tool-resources %s\n  Tools: %s\n%s"
           (if repeated "used on a tool multiple times in the same block"
             "would overwrite resources added earlier in this block")
           (mapconcat #'symbol-name conflicts ", ")
           (mapconcat #'ende-chat-config--describe-assignment sources "\n"))))))
  (push (cons ende-chat-config--current-form tools) (gethash :assignments declarations)))

(defun ende-chat-config--assign-resources (form configuration declarations)
  "Apply resource assignment FORM to CONFIGURATION using local DECLARATIONS."
  (unless (ende-chat-config--proper-list-p form)
    (ende-chat-config--error "malformed resource assignment: %S" form))
  (let ((separator (cl-position :resources form)))
    (unless (and separator (>= separator 2)
                 (< separator (1- (length form))))
      (ende-chat-config--error
       "resource assignment needs tools, :resources, and resources: %S" form))
    (let ((names (cl-subseq form 1 separator))
          (raw-resources (nthcdr (1+ separator) form)))
      (when (memq :resources raw-resources)
        (ende-chat-config--error
         "resource assignment may contain only one :resources separator: %S"
         form))
      (let ((additive (eq (car form) 'add-tool-resources))
            (tools (ende-chat-config--resolve-tools names configuration))
            (resources (ende-chat-config--resource-names
                        raw-resources configuration))
            (assignments (plist-get configuration :grants)))
        (ende-chat-config--check-assignment-types
         tools resources configuration)
        (ende-chat-config--declare-assignment tools additive declarations)
        ;; Clear once so overlapping targets retain both origins.
        (unless additive
          (setq assignments
                (cl-remove-if (lambda (entry) (memq (car entry) tools))
                              assignments)))
        (dolist (name (delete-dups names))
          (dolist (tool (ende-chat-config--target-tools name configuration))
            (let ((current (cdr (assq tool assignments)))
                  (grants (mapcar (lambda (resource) (cons resource name))
                                  resources)))
              (setq assignments
                    (ende-chat-config--put
                     tool (delete-dups (append current grants)) assignments)))))
        (plist-put configuration :grants assignments)))))

(defconst ende-chat-config--swarm-presets
  '((main (message children) (read all) (goals all) (tasks all) (verify all) (accept all))
    (lead (message parent children) (read self subtree)
          (goals subtree) (tasks subtree) (verify subtree) (accept subtree))
    (worker (message parent children) (read self) (goals) (tasks) (verify) (accept))
    (reviewer (message parent children) (read self siblings)
              (goals) (tasks) (verify siblings) (accept)))
  "Default operation scopes by Swarm preset, in presentation order.")

(defun ende-swarm-permissions (policy child)
  "Return the Swarm operation alist for normalized access POLICY.
A CHILD defaults to worker, otherwise main.  Each override replaces one
operation's scopes; an empty scope list disables that operation."
  (let* ((swarm (plist-get policy :swarm-policy))
         (preset (or (car swarm) (if child 'worker 'main))))
    (mapcar (lambda (default)
              (copy-tree (or (assq (car default) (cdr swarm)) default)))
            (alist-get preset ende-chat-config--swarm-presets))))

(defun ende-swarm-scope-matches-p (scopes relation role)
  "Return non-nil if SCOPES grant RELATION to a target with ROLE.
Callers must first restrict targets to the same Swarm.  Direct children
also match subtree grants, including their role filters."
  (cl-some (lambda (scope)
             (let ((kind (if (consp scope) (car scope) scope)))
               (and (or (symbolp scope) (memq role (cdr scope)))
                    (or (eq kind 'all) (eq kind relation)
                        (and (eq kind 'subtree) (eq relation 'children))))))
           scopes))

(defun ende-chat-config--swarm-filter (operation scope)
  "Validate and canonicalize role-filtered SCOPE for OPERATION."
  (unless (and (memq (car scope) '(children siblings subtree))
               (not (memq operation '(goals tasks)))
               (ende-chat-config--proper-list-p scope) (cdr scope) (not (memq nil (cdr scope))))
    (ende-chat-config--error "invalid swarm %s role filter: %S" operation scope))
  (dolist (role (cdr scope)) (ende-chat-config--name role "agent config"))
  (let ((roles (ende-chat-config--capability-set (cdr scope))))
    (unless (= (length roles) (length (cdr scope)))
      (ende-chat-config--error "duplicate role in swarm %s filter: %S" operation scope))
    (cons (car scope) roles)))

(defun ende-chat-config--swarm-scopes (operation scopes)
  "Validate override SCOPES for OPERATION and return them in canonical order."
  (let ((allowed (pcase operation
                   ('message '(parent children siblings subtree root all))
                   ('read '(self parent children siblings subtree root all))
                   ((or 'goals 'tasks) '(children subtree all))
                   ((or 'verify 'accept) '(children siblings subtree all))
                   (_ (ende-chat-config--error "unknown swarm operation: %S" operation))))
        grants)
    (unless (equal scopes '(none))
      (dolist (scope scopes)
        (let ((relation (if (consp scope) (car scope) scope)))
          (unless (memq relation allowed)
            (ende-chat-config--error "invalid swarm %s scope: %S" operation scope))
          (when (assq relation grants)
            (ende-chat-config--error "duplicate swarm %s scope: %s" operation relation))
          (push (cons relation (if (consp scope)
                                   (ende-chat-config--swarm-filter operation scope)
                                 scope)) grants))))
    (cl-loop for relation in allowed for grant = (alist-get relation grants)
             when grant collect grant)))

(defun ende-chat-config--swarm-policy (arguments role)
  "Parse swarm ARGUMENTS in named ROLE or the main chat scope."
  (let* ((preset (car arguments))
         (defaults (alist-get preset ende-chat-config--swarm-presets))
         overrides)
    (unless (and defaults (if role (not (eq preset 'main)) (eq preset 'main)))
      (ende-chat-config--error "swarm expects %s" (if role "lead, worker or reviewer" "main")))
    (dolist (entry (cdr arguments))
      (unless (and (ende-chat-config--proper-list-p entry) (cdr entry))
        (ende-chat-config--error "swarm expects (OPERATION SCOPE...) not %S" entry))
      (when (assq (car entry) overrides)
        (ende-chat-config--error "duplicate swarm operation: %s" (car entry)))
      (push (cons (car entry) (ende-chat-config--swarm-scopes (car entry) (cdr entry))) overrides))
    (cons preset (cl-loop for (operation) in defaults for entry = (assq operation overrides)
                          when entry collect entry))))

(defun ende-chat-config--apply-form (form configuration role declarations)
  "Apply FORM to CONFIGURATION with local DECLARATIONS for ROLE or an Org scope."
  (unless (ende-chat-config--proper-list-p form)
    (ende-chat-config--error "configuration form must be a list: %S" form))
  (pcase (car form)
    ('root
     (unless (= (length form) 2)
       (ende-chat-config--error "root expects one path string"))
     (plist-put configuration :root
                (ende-chat-config--canonical-root
                 (ende-chat-config--resolve-string (cadr form) configuration))))
    ('skills
     (unless (and (= (length form) 2) (memq (cadr form) '(t nil)))
       (ende-chat-config--error "skills expects t or nil"))
     (plist-put configuration :skills (cadr form)))
    ('podman-image
     (unless (= (length form) 2)
       (ende-chat-config--error "podman-image expects one image string"))
     (plist-put configuration :podman-image
                (ende-chat-config--podman-image
                 (ende-chat-config--resolve-string (cadr form) configuration))))
    ('podman-args
     (plist-put configuration :podman-args
                (ende-chat-config--podman-args
                 (ende-chat-config--resolve-strings (cdr form) configuration))))
    ('swarm
     (plist-put configuration :swarm-policy (ende-chat-config--swarm-policy (cdr form) role)))
    ('spawn-agent-config
     (unless (and (cdr form) (not (memq nil (cdr form))))
       (ende-chat-config--error "spawn-agent-config expects one or more role IDs"))
     (plist-put configuration :spawn-roles
                (ende-chat-config--capability-set
                 (mapcar (lambda (name) (ende-chat-config--name name "agent config"))
                         (cdr form)))))
    ((or 'purpose 'system-prompt)
     (unless role (ende-chat-config--error "%s belongs inside agent-config" (car form)))
     (let ((value (and (= (length form) 2)
                       (ende-chat-config--resolve-string (cadr form) configuration))))
       (unless (and value (not (string-blank-p value)))
         (ende-chat-config--error "%s expects one nonblank string" (car form)))
       (plist-put configuration (if (eq (car form) 'purpose) :purpose :system-prompt) value)))
    ('provider
     (unless (= (length form) 2)
       (ende-chat-config--error "provider expects a configured provider name"))
     (plist-put configuration :provider (ende-chat-config--provider-name (cadr form))))
    ('model
     (let ((model (ende-chat-config--model-id (cadr form) configuration))
           (options (cddr form)) effort)
       (when options
         (unless role (ende-chat-config--error "model options belong inside agent-config"))
         (setq effort (and (= (length options) 2) (eq (car options) :reasoning-effort)
                           (ende-chat-config--resolve-string (cadr options) configuration)))
         (unless (and effort (not (string-blank-p effort)))
           (ende-chat-config--error "model accepts only :reasoning-effort and a nonblank string")))
       ;; Replacing a model replaces its options, including an omitted effort.
       (setf (plist-get configuration :model) model
             (plist-get configuration :reasoning-effort) effort)
       configuration))
    ('models
     (unless role (ende-chat-config--error "models belongs inside agent-config"))
     (plist-put configuration :models (ende-chat-config--model-choices (cdr form) configuration)))
    ('group (ende-chat-config--define-group form configuration))
    ('resource (ende-chat-config--define-resource form configuration))
    ('tools
     (unless (cdr form) (ende-chat-config--error "tools expects one or more selectors"))
     (let* ((names (cl-remove-if #'consp (cdr form)))
            (selected (ende-chat-config--resolve-tools names configuration)))
       (dolist (selector (cl-remove-if-not #'consp (cdr form)))
         (ende-chat-config--select-mcp configuration selector nil))
       (setq configuration
             (plist-put configuration :active-targets
                        (delete-dups
                         (append (plist-get configuration :active-targets)
                                 names))))
       (setq configuration
             (plist-put configuration :excluded-tools
                        (cl-set-difference
                         (plist-get configuration :excluded-tools) selected)))
       configuration))
    ('clear-tools
     (if (null (cdr form))
         (progn
           ;; Mandatory tools are added during normalization, not inherited here.
           (setf (plist-get configuration :mcp-tools) nil)
           (setq configuration
                 (plist-put configuration :active-targets nil))
           (setq configuration
                 (plist-put configuration :excluded-tools nil))
           configuration)
       (let ((tools (mapcar #'ende-chat-config--tool-name (cl-remove-if #'consp (cdr form)))))
         (dolist (selector (cl-remove-if-not #'consp (cdr form)))
           (ende-chat-config--select-mcp configuration selector t))
         (setq configuration
               (plist-put configuration :excluded-tools
                          (delete-dups
                           (append (plist-get configuration :excluded-tools)
                                   tools))))
         configuration)))
    ('restrict-host-commands
     (plist-put configuration :host-command-policy
                (ende-chat-config--host-command-rules (cdr form) configuration)))
    ((or 'set-tool-resources 'add-tool-resources)
     (ende-chat-config--assign-resources form configuration declarations))
    ('clear-tool-resources
     (unless (= (length form) 1)
       (ende-chat-config--error "clear-tool-resources takes no arguments"))
     (plist-put configuration :grants nil))
    (_ (ende-chat-config--error "unsupported form: %S" (car form)))))

(defun ende-chat-config--declare (source declarations &optional role)
  "Record SOURCE in DECLARATIONS, rejecting duplicate or conflicting forms in ROLE."
  (let* ((form (ende-chat-config--form-value source))
         (operation (car form))
         (key (pcase operation
                ((or 'define 'group 'resource 'agent-config)
                 (cons operation (cadr form)))
                ((or 'root 'skills 'podman-image 'podman-args 'spawn-agent-config 'swarm
                     'purpose 'system-prompt 'restrict-host-commands 'models)
                 operation))))
    (when (and role (memq operation '(purpose provider model models)))
      (let ((fixed (not (eq operation 'models))))
        (when-let* ((previous (gethash (if fixed 'models :fixed-model) declarations)))
          (ende-chat-config--error "%s conflicts with %s (at %s)" operation
                                   (car (ende-chat-config--form-value previous))
                                   (ende-chat-config--location previous)))
        ;; Unlike models, legacy provider/model forms can replace earlier forms.
        (when fixed (puthash :fixed-model source declarations))))
    (when key
      (when-let* ((previous (gethash key declarations)))
        (ende-chat-config--error
         "%s is defined twice (first at %s)"
         (if (consp key) (format "%s %s" (car key) (cdr key)) key)
         (ende-chat-config--location previous)))
      (puthash key source declarations))))

(defun ende-chat-config--apply-forms (forms configuration &optional role)
  "Apply ordinary FORMS to CONFIGURATION in an Org block or named ROLE.
Resolve strings and lists before groups, resources, root and image for
forward references.  Apply remaining forms in source order.
Duplicate declarations are local to this evaluation, not inherited state."
  (let ((declarations (make-hash-table :test #'equal))
        (sources (plist-get configuration :sources))
        staged remaining)
    (condition-case failure
        (progn
          (dolist (source forms)
            (let ((ende-chat-config--current-form source)
                  (form (ende-chat-config--form-value source)))
              (unless (ende-chat-config--proper-list-p form)
                (ende-chat-config--error
                 "configuration form must be a list: %S" form))
              (ende-chat-config--declare source declarations role)
              (unless (assoc (ende-chat-config--form-file source) sources)
                (push (cons (ende-chat-config--form-file source)
                            (ende-chat-config--form-line source)) sources))
              (pcase (car form)
                ('define
                 (setq configuration (ende-chat-config--define-string form configuration)))
                ((or 'group 'resource 'root 'podman-image) (push source staged))
                (_ (push source remaining)))))
          ;; Validate even unused lists before applying any policy.
          (dolist (entry (plist-get configuration :strings))
            (when (ende-chat-config--form-p (cdr entry))
              (ende-chat-config--string-value (car entry) configuration)))
          (dolist (source (nconc (nreverse staged) (nreverse remaining)))
            (let ((ende-chat-config--current-form source)
                  (form (ende-chat-config--form-value source)))
              (setq configuration
                    (ende-chat-config--apply-form form configuration role declarations)))))
      (error
       (error "%s (in %s)" (error-message-string failure)
              (if role (format "agent-config %s" role) "block"))))
    (plist-put configuration :sources sources)))

(defun ende-chat-config--empty ()
  "Return fresh resolver state, including activation and grant provenance."
  (list :root nil :skills nil :podman-image nil :podman-args nil
        :strings nil :groups nil :resources nil :provider nil :model nil
        :active-targets nil :excluded-tools nil :mcp-tools nil
        :host-command-policy nil
        :grants nil :revoked-resources nil))

(defun ende-chat-config--normalize (configuration)
  "Convert resolver state CONFIGURATION to a runtime access policy."
  (let* ((active-tools
          (ende-tool-active-names
           (cl-set-difference
            (ende-chat-config--resolve-tools
             (plist-get configuration :active-targets) configuration)
            (plist-get configuration :excluded-tools))))
         (configured-policy (plist-get configuration :host-command-policy)))
    (list :root (plist-get configuration :root)
          :skills (plist-get configuration :skills)
          :purpose (plist-get configuration :purpose)
          :provider (plist-get configuration :provider)
          :model (plist-get configuration :model)
          :reasoning-effort (plist-get configuration :reasoning-effort)
          :podman-image (plist-get configuration :podman-image)
          :podman-args (plist-get configuration :podman-args)
          :groups (plist-get configuration :groups)
          :resources (plist-get configuration :resources)
          :mcp-tools (plist-get configuration :mcp-tools)
          :active-tools (append active-tools (cl-remove-if-not #'ende-tool--find '(list_evidence read_evidence)))
          :host-command-policy
          (or configured-policy
              (if (memq 'run_host_command active-tools) :unrestricted :inactive))
          :spawn-roles (plist-get configuration :spawn-roles)
          :tool-resources
          (mapcar (lambda (entry)
                    (cons (car entry) (delete-dups (mapcar #'car (cdr entry)))))
                  (plist-get configuration :grants)))))

(defun ende-chat-config--validate-access (normalized configuration)
  "Check active tools in NORMALIZED using CONFIGURATION for diagnostics."
  (when (cl-some (lambda (tool-name)
                   (ende-tool-requires-root (ende-tool--find tool-name)))
                 (plist-get normalized :active-tools))
    (unless (plist-get normalized :root)
      (ende-chat-config--error "an explicit root is required by the active tools")))
  (dolist (tool (plist-get normalized :active-tools))
    (when (and (ende-tool-requires-resources (ende-tool--find tool))
               (null (cdr (assq tool (plist-get normalized :tool-resources)))))
      (let ((revoked (cdr (assq tool (plist-get configuration
						:revoked-resources)))))
        (ende-chat-config--error
         (concat "active tool %s has no assigned resources%s; "
                 "use (set-tool-resources %s :resources RESOURCE)")
         tool
         (if revoked
             (format " after resource redefinition revoked %s"
                     (mapconcat #'symbol-name revoked ", "))
           "")
         tool))))
  (when (and (memq 'run_sandbox_command (plist-get normalized :active-tools))
             (not (plist-get normalized :podman-image)))
    (ende-chat-config--error
     "active tool run_sandbox_command requires a digest-pinned podman-image")))

(defun ende-chat-config--finalize-policy (configuration)
  "Validate CONFIGURATION and return its normalized access policy."
  (condition-case failure
      (progn
        (setq configuration (ende-chat-config--validate-grant-types configuration))
        (let ((policy (ende-chat-config--normalize configuration)))
          (ende-chat-config--validate-access policy configuration)
          (when-let* ((swarm (plist-get configuration :swarm-policy)))
            (setf (plist-get policy :swarm-policy) swarm))
          policy))
    (error
     (error "%s%s" (error-message-string failure)
            (if-let* ((sources (plist-get configuration :sources)))
                (format " (sources: %s)"
                        (mapconcat (lambda (source)
                                     (format "%s:%d" (car source) (cdr source)))
                                   sources ", "))
              "")))))

(defun ende-chat-config--validate-roles (policy names)
  "Check POLICY's delegation allowlist and Swarm filters against visible NAMES."
  (let ((roles (plist-get policy :spawn-roles)))
    (when (and (memq 'spawn_agent (plist-get policy :active-tools)) (null roles))
      (ende-chat-config--error "active spawn_agent requires spawn-agent-config"))
    (dolist (override (cdr (plist-get policy :swarm-policy)))
      (dolist (scope (cdr override))
        (when (consp scope) (setq roles (append (cdr scope) roles)))))
    (dolist (role roles)
      (unless (memq role names)
        (ende-chat-config--error "unknown agent-config %s" role))))
  policy)

(defun ende-chat-config--normalize-named-policy
    (name body registry-names visible)
  "Normalize isolated named agent policy NAME with symbolic REGISTRY-NAMES.
Copy only string, list, group and resource definitions from VISIBLE."
  (let ((configuration (ende-chat-config--empty)))
    ;; Expanded lists are immutable and can be shared across roles.
    (setf (plist-get configuration :strings) (copy-alist (plist-get visible :strings)))
    (dolist (key '(:groups :resources))
      (setf (plist-get configuration key) (copy-tree (plist-get visible key))))
    (setq configuration (ende-chat-config--apply-forms body configuration name))
    (condition-case failure
        (let ((policy (ende-chat-config--finalize-policy configuration)))
          (dolist (key '(:models :system-prompt))
            (when-let* ((value (plist-get configuration key)))
              (setf (plist-get policy key) value)))
          (ende-chat-config--validate-roles policy registry-names))
      (error
       (error "%s (in agent-config %s)" (error-message-string failure) name)))))

(defun ende-chat-config--capability-set (values)
  "Return a sorted, duplicate-free copy of capability VALUES."
  (sort (delete-dups (copy-sequence values))
        :key #'prin1-to-string :lessp #'string< :in-place t))

(defun ende-chat-config-spawn-roles (policy)
  "Return role IDs directly callable under normalized POLICY."
  (when (memq 'spawn_agent (plist-get policy :active-tools))
    (plist-get policy :spawn-roles)))

(defun ende-chat-config-reachable-agents (policy registry)
  "Return entries of REGISTRY reachable from POLICY by active delegation.
Visit each role once, including across branches, shared delegates and cycles."
  (let ((pending (ende-chat-config-spawn-roles policy)) agents)
    (while pending
      (let ((entry (assq (pop pending) registry)))
        (when (and entry (not (assq (car entry) agents)))
          (push entry agents)
          (setq pending (append (ende-chat-config-spawn-roles (cdr entry)) pending)))))
    (nreverse agents)))

(defun ende-chat-config--capability-resource (name policy)
  "Return whitelisted data for resource NAME in normalized POLICY."
  (let* ((resource (ende-chat-config--lookup
                    name (plist-get policy :resources)))
         (type (plist-get resource :type))
         (root (plist-get resource :root)))
    `(,name
      (type ,type)
      ,@(when (eq type 'file)
          `((root ,(if (or (null root)
                           (equal root (plist-get policy :root)))
                       'policy-root
                     root))))
      (include ,@(ende-chat-config--capability-set
                  (plist-get resource :include)))
      (exclude ,@(ende-chat-config--capability-set
                  (plist-get resource :exclude)))
      ,@(when (eq type 'url)
          `((allow-private-addresses
             ,(plist-get resource :allow-private-addresses)))))))

(defun ende-chat-config--capability-description (policy &optional inference)
  "Return public role descriptions from POLICY, if configured.
With INFERENCE, include explicit provider and effort settings in model choices."
  (append
   (when-let* ((purpose (plist-get policy :purpose)))
     `((purpose ,purpose)))
   (when-let* ((choices (plist-get policy :models)))
     (list
      (cons 'models
            (cl-loop for choice in choices
                     collect (cons (plist-get choice :model)
                                   (cl-loop for key in (if inference '(:purpose :provider :reasoning-effort) '(:purpose))
                                            for value = (plist-get choice key)
                                            when value append (list key value)))))))))

(defun ende-chat-config--capability-host-commands (commands)
  "Describe the active host command policy COMMANDS for the model."
  (if (and (listp commands) (plist-get commands :restricted))
      `(host-commands allowlist
                      (open ,@(ende-chat-config--capability-set (plist-get commands :open)))
                      (fixed ,@(ende-chat-config--capability-set (plist-get commands :fixed)))
                      (prefix ,@(ende-chat-config--capability-set (plist-get commands :prefix)))
                      ,@(when (plist-get commands :project-git)
                          `((project-git "git" (cwd root) (optional-once ("-C" ".") ("-C" root))
                                         (global-flags ,@ende-tools-project-git-flags)
                                         (subcommands any)))))
    '(host-commands unrestricted)))

(defun ende-chat-config--capability-policy (policy &optional fenced)
  "Return available capabilities for POLICY, including history only if FENCED."
  (let ((tools (ende-chat-config--capability-set
                (append (cl-loop for grant in (plist-get policy :mcp-tools)
                                 collect (if (equal (caddr grant) "*")
                                             `(mcp ,(cadr grant) "*" ,@(when (nth 4 grant) `(:except ,(nth 4 grant))))
                                           (car grant)))
                        (cl-loop for name in (plist-get policy :active-tools)
                                 unless (or (and (not fenced) (memq name ende-tools-history-names))
                                            (ende-tools-unavailable-reason name))
                                 collect name))))
        (commands (plist-get policy :host-command-policy))
        groups referenced)
    (dolist (tool tools)
      (when-let* ((grant (assq tool (plist-get policy :tool-resources))))
        (let* ((names (ende-chat-config--capability-set (cdr grant)))
               (group (assoc names groups)))
          (if group
              (push tool (cdr group))
            (push (list names tool) groups))
          (setq referenced (append names referenced)))))
    `((tools ,@tools)
      ,@(when-let* ((ids (plist-get policy :evidence-ids)))
          `((evidence-ids ,@(ende-chat-config--capability-set ids))))
      ,@(ende-chat-config--capability-description policy t)
      ,@(when (plist-get policy :root)
          `((root ,(plist-get policy :root))))
      (grants ,@(ende-chat-config--capability-set
                 (mapcar (lambda (group)
                           (list (ende-chat-config--capability-set (cdr group))
                                 (car group)))
                         groups)))
      (resources ,@(mapcar (lambda (name)
                             (ende-chat-config--capability-resource name policy))
                           (ende-chat-config--capability-set referenced)))
      ,@(when (memq 'run_host_command tools)
          (list (ende-chat-config--capability-host-commands commands)))
      ,@(when (memq 'run_sandbox_command tools)
          `((sandbox-image ,(plist-get policy :podman-image))))
      ,@(when (plist-get policy :provider)
          `((provider ,(plist-get policy :provider))))
      ,@(when-let* ((model (plist-get policy :model)))
          `((model ,model ,@(when-let* ((effort (plist-get policy :reasoning-effort)))
                              (list :reasoning-effort effort)))))
      ,@(when-let* ((permissions (cl-remove-if-not #'cdr (plist-get policy :swarm-permissions))))
          `((swarm ,@permissions)))
      ,@(when-let* ((roles (ende-chat-config-spawn-roles policy)))
          `((spawn-agent-config ,@roles))))))

(defun ende-chat-config-capabilities (environment &optional isolated fenced)
  "Format canonical model-visible capabilities in frozen ENVIRONMENT.
An Org scope advertises visible roles and their descriptions, but only
reachable roles expose their effective capabilities and inference settings.
An ISOLATED role has no view of unrelated entries in its family's registry.
FENCED applies only to self, never to prospective delegates."
  (let* ((print-length nil)
         (print-level nil)
         (print-escape-newlines t)
         (policy (plist-get environment :access-policy))
         (registry (plist-get environment :registry))
         (reachable (ende-chat-config-reachable-agents policy registry))
         (agents (cl-loop for (name . child) in (if isolated reachable registry)
                          collect (cons name (if (assq name reachable)
                                                 (ende-chat-config--capability-policy child)
                                               (ende-chat-config--capability-description child))))))
    (prin1-to-string
     `(capabilities
       (self ,@(ende-chat-config--capability-policy policy fenced))
       (agents ,@(ende-chat-config--capability-set agents))))))

(defun ende-chat-config--agent-registry (definitions visible)
  "Normalize agent DEFINITIONS using definitions from VISIBLE."
  (let ((names (mapcar #'car definitions)))
    (mapcar
     (lambda (definition)
       (cons (car definition)
             (ende-chat-config--normalize-named-policy
              (car definition) (cdr definition) names visible)))
     definitions)))

(defun ende-chat-config--merge-agent-definitions (current additions)
  "Replace same-name CURRENT definitions with ADDITIONS in scope order."
  (dolist (definition additions current)
    (setq current
          (cons definition (assq-delete-all (car definition) current)))))

(defun ende-chat-config--ancestry (tree parent-table headline)
  (let (ancestors)
    (while headline
      (push headline ancestors)
      (setq headline (gethash headline parent-table)))
    (cons tree ancestors)))

(defun ende-chat-config--resolve-scopes (tree parent-table headline &optional blocks-by-node)
  "Return (CONFIGURATION . DEFINITIONS) visible at HEADLINE in TREE.
PARENT-TABLE supplies ancestry.  Optionally reuse TREE's BLOCKS-BY-NODE index."
  (let ((blocks-by-node (or blocks-by-node (ende-chat-config--local-blocks tree)))
        (ende-chat-config--import-bytes-left ende-chat-config--max-import-bytes)
        (configuration (ende-chat-config--empty))
        (definitions nil))
    (dolist (node (ende-chat-config--ancestry tree parent-table headline))
      (let ((blocks (gethash node blocks-by-node)))
        (when blocks
          (let ((ende-chat-config--current-form
                 (ende-chat-config--make-form
                  :file (or buffer-file-name (buffer-name))
                  :line (line-number-at-pos
                         (org-element-property :begin (car blocks)) t)))
                (declarations (make-hash-table :test #'equal))
                (ordinary-forms nil)
                (local-definitions nil))
            (when (cdr blocks)
              (ende-chat-config--error
               "only one config block is allowed per Org node"))
            (dolist (source (ende-chat-config--expand-body
                            (ende-chat-config--block-forms (car blocks))
                            default-directory))
              (let ((ende-chat-config--current-form source)
                    (form (ende-chat-config--form-value source)))
                (if (eq (car-safe form) 'agent-config)
                    (let ((definition (ende-chat-config--agent-definition form)))
                      (ende-chat-config--declare source declarations)
                      (push definition local-definitions))
                  (push source ordinary-forms))))
            (setq configuration
                  (ende-chat-config--apply-forms
                   (nreverse ordinary-forms) configuration)
                  definitions
                  (ende-chat-config--merge-agent-definitions
                   definitions (nreverse local-definitions)))))))
    (cons configuration definitions)))

(defun ende-chat-config-resolve-environment (tree parent-table headline &optional blocks-by-node)
  "Resolve policy and visible agents for HEADLINE in TREE using PARENT-TABLE.
Optionally reuse TREE's BLOCKS-BY-NODE index."
  (let* ((ende-chat-config--mcp-catalog-cache (list nil))
         (ende-chat-config--list-items-left ende-chat-config--max-list-items)
         (ende-chat-config--list-bytes-left ende-chat-config--max-list-bytes)
         (scopes (ende-chat-config--resolve-scopes tree parent-table headline blocks-by-node))
         (configuration (car scopes))
         (definitions (cdr scopes))
         (registry (ende-chat-config--agent-registry definitions configuration))
         (policy (ende-chat-config--validate-roles
                  (ende-chat-config--finalize-policy configuration) (mapcar #'car registry))))
    (list :access-policy policy :registry registry)))

(defun ende-chat-config-resolve (tree parent-table headline)
  "Resolve chat tool configuration for HEADLINE in parsed Org TREE.
PARENT-TABLE maps headlines to their parents.  Apply the document block,
ancestor blocks, and HEADLINE's own block, never preceding sibling blocks.
Return a normalized access policy.  Always-available tools remain active even
without config blocks or after `clear-tools'; resource grants cannot disable
them.  Definitions need not be used.  An explicit root is required only when
an active tool needs a project.  Invalid forms or
active tools without required resources or roots signal errors before dispatch."
  (let ((ende-chat-config--mcp-catalog-cache (list nil))
        (ende-chat-config--list-items-left ende-chat-config--max-list-items)
        (ende-chat-config--list-bytes-left ende-chat-config--max-list-bytes))
    (ende-chat-config--finalize-policy
     (car (ende-chat-config--resolve-scopes tree parent-table headline)))))

(provide 'ende-chat-config)

;;; ende-chat-config.el ends here
