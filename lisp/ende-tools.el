;;; ende-tools.el --- Project tools for ende agents -*- lexical-binding: t; -*-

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

;; A provider-independent registry and implementation of project-scoped read
;; tools, disk-file edits, file creation, and agent progress reporting.
;; Path-based tools use disk contents; buffer tools explicitly use visiting-buffer
;; contents.  about_thinking is always available, requires no project permissions,
;; and reports public activity rather than provider reasoning traces.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'ende-core)
(require 'ende-content)
(require 'ende-diagnostics)
(require 'ende-recorder)
(require 'ende-transcript)
(require 'ende-edit)
(require 'ende-file)
(require 'ende-project)
(require 'ende-browse)
(require 'ende-worker)
(require 'ende-curl)
(require 'ende-url)
(require 'ende-patch)
(require 'ende-web-fetch)
(require 'ende-web)
(require 'ende-sandbox)
(require 'ende-snapshot)
(declare-function ende-queue-live-job-by-id "ende-queue" (id))
(declare-function ende-queue-retained-job-by-id "ende-queue" (id))
(declare-function ende-job-swarm "ende-queue" (job))
(declare-function ende-job-id "ende-queue" (job))
(declare-function ende-job-parent "ende-queue" (job))
(declare-function ende-job-family "ende-queue" (job))
(declare-function ende-job-family-root "ende-queue" (family))
(declare-function ende-job-access-policy "ende-queue" (job))
(declare-function ende-job-state "ende-queue" (job))
(declare-function ende-job-instruction "ende-queue" (job))
(declare-function ende-stream-capture-create "ende-stream" (limit))
(declare-function ende-stream-capture-clipped "ende-stream" (capture))
(declare-function ende-stream-capture-append "ende-stream" (capture chunk))
(declare-function ende-stream-text-string "ende-stream" (text))
(declare-function ende-evidence-capture-writer "ende-evidence" (label arguments))
(declare-function ende-evidence-overflow-writer "ende-evidence" (arguments))

(defcustom ende-tools-max-listed-files 200
  "Maximum records returned by a file or visiting-buffer listing."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-read-lines 500
  "Maximum lines returned by one file or buffer read call."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-search-files 1000
  "Maximum files inspected by one `search_project' call."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-search-results 100
  "Maximum distinct matching source lines returned by `search_project'."
  :type 'integer
  :group 'ende)

(defun ende-tools--valid-browse-limit-p (value)
  "Return non-nil if VALUE leaves room for the smallest JSON failure."
  (and (integerp value) (>= value 12)))

(defcustom ende-tools-max-browse-output-bytes 16384
  "Maximum serialized bytes per browsing response, including its envelope.
Allow room for the tool and source metadata and at least one item or character.
An invalid setting allows only the smallest failure response (12 bytes)."
  :type '(restricted-sexp :match-alternatives (ende-tools--valid-browse-limit-p))
  :group 'ende)

(defcustom ende-tools-max-search-output-bytes nil
  "Legacy search-only ceiling, or nil to use `ende-tools-max-browse-output-bytes'.
An explicit value can further limit search, but cannot enlarge the shared
ceiling or affect reads or listings.  Use an integer of at least 12; an
invalid non-nil setting allows only the 12-byte failure response.  Prefer
the shared option in new setups."
  :type '(choice (const :tag "Use the shared browse limit" nil)
                 (restricted-sexp :tag "Legacy search limit" :match-alternatives (ende-tools--valid-browse-limit-p)))
  :group 'ende)

(defvar ende-tools--legacy-search-limit-warned nil)

(defun ende-tools--browse-byte-limit (tool)
  "Return the effective complete response byte limit for TOOL's name."
  (let ((shared (if (ende-tools--valid-browse-limit-p ende-tools-max-browse-output-bytes)
                    ende-tools-max-browse-output-bytes 12)))
    (when (equal tool "web_fetch")
      (setq shared (min shared ende-web-call-bytes)))
    (if (not (and (equal tool "search_project") ende-tools-max-search-output-bytes)) shared
      (unless ende-tools--legacy-search-limit-warned
        (setq ende-tools--legacy-search-limit-warned t)
        (display-warning 'ende "Legacy ende-tools-max-search-output-bytes limits search only; prefer ende-tools-max-browse-output-bytes for all browsing."))
      (if (ende-tools--valid-browse-limit-p ende-tools-max-search-output-bytes)
          (min shared ende-tools-max-search-output-bytes) 12))))

(defcustom ende-tools-max-search-context-lines 20
  "Maximum context lines returned around one search match."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-edits 100
  "Maximum edits accepted by one `edit_file' call."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-mutation-operations 50
  "Maximum file or directory operations in one batch or recursive mutation."
  :type 'integer
  :group 'ende)

(defcustom ende-tools-max-prepared-bytes (* 20 1024 1024)
  "Maximum combined original and prepared data for one mutation batch."
  :type 'integer
  :group 'ende)

;;;; Tool registry

(cl-defstruct (ende-tool (:constructor ende-tool--create))
  "One model-callable ende tool."
  name description parameters handler resource-kind requires-resources requires-root
  mutates-local async always-available internal-only mcp-grant)

(defvar ende-tools--registry nil
  "Registered model tools, keyed by their symbolic names.")

(defvar ende-tools--local-tools nil
  "Discovered tools owned by the job currently dispatching a call.")

(defvar ende-tools--access-config nil
  "Dynamically bound resolved chat access configuration for a tool call.")

(defvar ende-tools--project-cache nil
  "Job-owned policy cache supplied by the caller, or an operation-local cache.")

(defvar ende-tools--commit-project-cache nil
  "Callback accepting a context key and successful worker cache additions.")

(defvar ende-tools--project-cache-delta nil)
(defvar ende-tools--project-cache-room 0)

(defvar ende-tools--project-context nil
  "Prepared read policy for the current project operation.")

(defvar ende-tools--access-tool nil
  "Tool symbol currently being authorized by a handler.")

(defvar ende-tools--execution-owner nil
  "Ende job ID currently dispatching a tool call.")

(defvar ende-tools--call-entry nil
  "Host-prepared transcript call currently entering tool dispatch.")

(defvar ende-tools--web-metrics nil
  "Host measurements shared with this dispatch's web handler only.")

(defvar ende-tools--observe-call-function nil
  "Optional function of decoded arguments returning a one-shot result observer.")

(defvar ende-tools--model-profile nil
  "Frozen model profile of the job receiving the current tool result.")

(defvar ende-tools--recording-turn nil "Provider turn dispatching the current tools.")
(defvar ende-tools--recording-execution nil "Distinct tool execution publishing a child.")

(defvar ende-tools--diagnostics-context nil
  "Frozen diagnostic context of the job dispatching a tool call.")

(cl-defstruct (ende-tools--mutation (:constructor ende-tools--mutation-create))
  "Prepared host write with its original preconditions and result builder."
  roots changes commit)

(defvar ende-tools--request-phase 'work
  "Host-owned phase of the tool batch currently being executed.")

(defvar ende-tools--generate-title-function nil
  "Job-scoped callback accepting a validated generated title.")

(defconst ende-title-max-length 60
  "Maximum number of characters in a generated task title.")

(defun ende-title-valid-p (title)
  "Return non-nil for a concise, plain, single-line TITLE."
  (and (stringp title)
       (not (string-blank-p title))
       (<= (length title) ende-title-max-length)
       (equal title (string-trim title))
       (not (string-match-p "[[:cntrl:]  ]" title))
       ;; A single non-leading asterisk (as in a glob) is literal Org text.
       (not (string-match-p "\\`\\*\\|\\*.*\\*" title))
       (not (cl-some (lambda (char) (memq char '(?\" ?` ?~ ?= ?< ?> ?\[ ?\])))
                     (string-to-list title)))
       (not (string-prefix-p "#+" title))
       (not (string-match-p "\\`['‘“].*['’”]\\'" title))
       (not (string-match-p
             "\\(?:\\`\\|[[:space:]]\\)\\([/_+]\\)[^[:space:]].*\\1\\(?:\\'\\|[[:space:][:punct:]]\\)"
             title))
       (not (string-match-p "\\`:[[:alnum:]_@#%]+:\\'" title))))

(defun ende-tools-phase-allows-p (name phase)
  "Return whether tool NAME may execute during host PHASE."
  (pcase phase
    ((or 'compact 'spawn-correction) nil)
    ('title (equal (format "%s" name) "generate_title"))
    (_ (not (equal (format "%s" name) "generate_title")))))

(defvar ende-tools--register-cancellation-function nil
  "Optional function used to attach and detach an active tool cancellation.")

(defvar ende-tools--report-activity-function nil
  "Job-scoped callback accepting an activity title and status paragraph.
Return non-nil if the originating agent job still accepts reports.")

(define-error 'ende-tool-mutation-failure "Ende mutation failed")

(defun ende-tool-register (name description parameters handler &optional options)
  "Register tool NAME with DESCRIPTION, PARAMETERS, and HANDLER.

PARAMETERS is a JSON schema or a function receiving the resolved access config
and provider API and returning a schema.  HANDLER receives arguments and the
canonical project root or nil; async handlers also receive a callback.
NAME is exposed to model transports as a string.

OPTIONS is a plist.  `:resource-kind' is `file' (the default), `url',
`none', or `job-evidence'.  `:requires-resources' defaults to t for file
and URL tools and nil otherwise.  `:requires-root' defaults to t.
Job-evidence tools are read-only and rootless and are granted by the host,
not by chat configuration.  `:mutates-local', `:async', `:internal-only',
and `:always-available' default to nil.  Set `:mutates-local' to t for
tools that mutate local files.
Always-available tools must be resource-free, rootless, and non-mutating;
chat configuration cannot disable them."
  (unless (and (symbolp name) (functionp handler))
    (error "invalid ende tool registration: %s" name))
  (unless (plistp options)
    (error "ende tool options must be a plist: %s" name))
  (let* ((kind (or (plist-get options :resource-kind) 'file))
         (mutates-local (plist-get options :mutates-local))
         (requires-resources
          (if (plist-member options :requires-resources)
              (plist-get options :requires-resources)
            (not (memq kind '(none job-evidence)))))
         (requires-root (if (plist-member options :requires-root)
                            (plist-get options :requires-root)
                          t))
         (tool (ende-tool--create
                :name name :description description :parameters parameters
                :handler handler :resource-kind kind
                :requires-resources requires-resources
                :requires-root requires-root
                :async (eq (plist-get options :async) t)
                :always-available (eq (plist-get options :always-available) t)
                :internal-only (eq (plist-get options :internal-only) t)
                :mutates-local mutates-local)))
    (unless (booleanp mutates-local)
      (error "invalid :mutates-local for %s (expected nil or t): %S" name mutates-local))
    (unless (memq kind '(file url none job-evidence))
      (error "invalid ende tool resource kind: %s" kind))
    (unless (memq requires-resources '(nil t))
      (error "invalid ende tool resource requirement: %s" requires-resources))
    (when (and (eq kind 'job-evidence)
               (or requires-root requires-resources mutates-local
                   (ende-tool-always-available tool) (ende-tool-internal-only tool)))
      (error "Job-evidence tools must be rootless, read-only, and host-granted: %s" name))
    (when (and (eq kind 'none) requires-resources)
      (error "resource-free tool cannot require assigned resources: %s" name))
    (when (and (ende-tool-always-available tool)
               (or (not (eq kind 'none)) requires-root
                   (ende-tool-mutates-local tool)))
      (error "always-available tool must be resource-free and non-mutating: %s"
             name))
    (let ((entry (cons name tool))
          (tail ende-tools--registry)
          previous)
      (while (and tail (string< (caar tail) name))
        (setq previous tail
              tail (cdr tail)))
      (cond ((and tail (string= (caar tail) name)) (setcar tail entry))
            (previous (setcdr previous (cons entry tail)))
            (t (push entry ende-tools--registry))))
    tool))

(defun ende-tool-read-only (tool)
  "Return non-nil when TOOL does not mutate local files."
  (not (ende-tool-mutates-local tool)))

(defun ende-tool--find (name &optional local-tools)
  "Find NAME in the registry, also searching job-owned LOCAL-TOOLS if supplied."
  (unless (or (symbolp name) (stringp name)) (setq name (format "%s" name)))
  (cdr (or (assoc name local-tools #'string=)
           (assoc name ende-tools--registry #'string=))))

(defun ende-tool-active-names (configured)
  "Return CONFIGURED names plus always-available tools, without duplicates.
Do not modify CONFIGURED.  Resource-free tools are not implicitly activated."
  (delete-dups
   (append configured
           (cl-loop for (name . tool) in ende-tools--registry
                    when (ende-tool-always-available tool) collect name))))

(defconst ende-tools--opt-in-names '(updated_memory query_dev_db)
  "Rootless tools whose schemas and calls require explicit activation.")

(defconst ende-tools-history-names '(list_history search_history read_history)
  "Opt-in tools whose schemas also require a selected, committed fence.")

(defconst ende-tools-swarm-names
  '(list_agents agent_result wait_agents cancel_agent send_agent_message swarm_board swarm_history)
  "Family operations enabled only by a captured swarm policy.")

(defun ende-tools-bookkeeping-p (name)
  "Whether NAME tracks progress rather than providing evidence."
  (member name '("about_thinking" "updated_memory")))

(defun ende-tools-history-name-p (name)
  "Whether string NAME identifies a fence-gated history tool."
  (and (stringp name) (memq (intern-soft name) ende-tools-history-names)))

(defun ende-tools-history-configured-p (policy)
  "Whether POLICY opts in to any fence-gated history tool."
  (cl-some (lambda (name) (memq name (plist-get policy :active-tools))) ende-tools-history-names))

(defun ende-tools-unavailable-reason (name)
  "Return why registered tool NAME cannot run on this host, or nil.
Keep the registration so a shared configuration remains valid without
the optional build.  Probe only after checking explicit activation."
  (when (and (eq name 'query_dev_db) (not (ende-tools--query-dev-db-available-p)))
    "query_dev_db is unavailable; enable Emacs module and SQLite support and run make archive"))

(defun ende-tool-definitions (&optional access-config omit-internal api fenced local-tools)
  "Return tool schemas for ACCESS-CONFIG and API, including job-owned LOCAL-TOOLS.
Omit host-only tools when OMIT-INTERNAL is non-nil.  Memory and developer SQL
are opt-in; omit unavailable tools and require FENCED for history schemas."
  (cl-loop for (_ . tool) in (append local-tools ende-tools--registry)
           for name = (ende-tool-name tool)
           unless (or (and omit-internal (ende-tool-internal-only tool))
                      (and (memq name ende-tools-swarm-names)
                           (not (memq name (plist-get access-config :swarm-tools))))
                      (and (memq name ende-tools--opt-in-names)
                           (not (memq name (plist-get access-config :active-tools))))
                      (and (memq name ende-tools-history-names)
                           (not (and fenced (memq name (plist-get access-config :active-tools)))))
                      (ende-tools-unavailable-reason name))
           collect
           (list (cons :type "function")
                 (cons :function
                       (list (cons :name (symbol-name (ende-tool-name tool)))
                             (cons :description (ende-tool-description tool))
                             (cons :parameters
                                   (let ((parameters (ende-tool-parameters tool)))
                                     (if (functionp parameters)
                                         (funcall parameters access-config api)
                                       parameters))))))))

(defun ende-tool--call-root (tool root access-config)
  (let* ((tool-name (ende-tool-name tool))
         (root-required (ende-tool-requires-root tool))
         (assigned (cdr (assq tool-name
                              (plist-get access-config :tool-resources)))))
    (when (and (memq tool-name ende-tools-swarm-names)
               (not (memq tool-name (plist-get access-config :swarm-tools))))
      (error "Not enabled for this swarm: %s" tool-name))
    (unless (ende-tools-phase-allows-p tool-name ende-tools--request-phase)
      (if (eq tool-name 'generate_title)
          (error "title generation was not requested")
        (error "tool is disabled during the %s phase: %s"
               ende-tools--request-phase tool-name)))
    (when (and (ende-tool-internal-only tool)
               (not (functionp ende-tools--generate-title-function)))
      (error "internal tool requires a host-created title phase"))
    (when (and (not (ende-tool-internal-only tool))
               (or access-config (memq tool-name ende-tools--opt-in-names)
                   (eq (ende-tool-resource-kind tool) 'mcp)))
      (unless (if (eq (ende-tool-resource-kind tool) 'mcp)
                  (member (ende-tool-mcp-grant tool) (plist-get access-config :mcp-tools))
                (memq tool-name (ende-tool-active-names (plist-get access-config :active-tools))))
        (error "tool is not active in this chat: %s" tool-name))
      (when (and (ende-tool-requires-resources tool) (null assigned))
        (error "tool has no assigned resources: %s" tool-name)))
    (when-let* ((reason (ende-tools-unavailable-reason tool-name)))
      (error "%s" reason))
    (when (and access-config root-required
               (null (plist-get access-config :root)))
      (error "chat tool configuration has no explicit root"))
    (let ((root-value
           ;; Activity, title, and job-local evidence do not access the project.
           (unless (or (ende-tool-always-available tool)
                       (ende-tool-internal-only tool)
                       (memq tool-name ende-tools--opt-in-names)
                       (memq tool-name ende-tools-swarm-names)
                       (memq (ende-tool-resource-kind tool) '(job-evidence mcp))
                       (memq tool-name ende-tools-history-names))
             (or root
                 (and access-config root-required
                      (plist-get access-config :root))))))
      (cond
       (root-value (ende-project-normalize-root root-value))
       (root-required (ende-project-root))
       (t nil)))))

(defconst ende-tools--json-boolean-fields
  '(:ok :accepted :truncated :visiting_buffer :buffer_modified :process_ok
    :stdout_truncated :stderr_truncated :clipped :found)
  "Tool-result fields whose values are semantically booleans.")

(defun ende-tools--json-boolean-value (value)
  "Return VALUE encoded as a JSON boolean, respecting false sentinels."
  (if (memq value '(nil :false :json-false)) :json-false t))

(defun ende-tools--json-normalize-value (value)
  "Normalize boolean fields recursively in protocol VALUE only."
  (cond
   ((and (vectorp value) (not (stringp value)))
    (vconcat (mapcar #'ende-tools--json-normalize-value value)))
   ((and (listp value) (keywordp (car-safe value))
         (zerop (% (length value) 2)))
    (let ((copy (copy-sequence value))
          (tail nil))
      (setq tail copy)
      (while tail
        (let* ((field (car tail))
               (item (cadr tail)))
          (setcar (cdr tail)
                  (cond
                   ((and (eq field :visiting_buffer_modified)
                         (or (not (plist-member value :visiting_buffer))
                             (not (plist-get value :visiting_buffer))))
                    item)
                   ((memq field '(:visiting_buffer_modified :buffer_modified))
                    (ende-tools--json-boolean-value item))
                   ((memq field ende-tools--json-boolean-fields)
                    (ende-tools--json-boolean-value item))
                   (t (ende-tools--json-normalize-value item))))
          (setq tail (cddr tail))))
      copy))
   (t value)))

(defun ende-tools--json-tool-result (result)
  "Copy tool RESULT with semantically boolean fields JSON-normalized."
  (ende-tools--json-normalize-value result))

(defconst ende-tools--browse-names
  '("web_fetch" "project_info" "list_project_files" "file_info" "read_file"
    "list_project_buffers" "read_buffer" "search_project" "list_evidence" "read_evidence"
    "list_history" "search_history" "read_history"))

(defun ende-tool--success-result (name result)
  "Wrap RESULT for a successful tool NAME."
  (list :ok t :tool (symbol-name name) :result result))

(defun ende-tools--browse-json (value)
  "Encode VALUE exactly as in the compact browsing protocol."
  (let ((json-encoding-pretty-print nil))
    (json-encode (ende-tools--json-tool-result value))))

(defun ende-tools--browse-json-bytes (value)
  "Measure one encoded browsing VALUE in bytes."
  (string-bytes (ende-tools--browse-json value)))

(defun ende-tools--browse-response-bytes (tool result)
  "Measure the complete serialized success response for TOOL's RESULT."
  (ende-tools--browse-json-bytes (ende-tool--success-result tool result)))

(defun ende-tools--fit-window (low high build fits)
  "Try HIGH separately, then find the longest fitting window down to LOW.
FITS on BUILD's results below HIGH must be monotone."
  (let ((full (funcall build high)) best)
    (if (funcall fits full) full
      (cl-decf high)
      (while (<= low high)
        (let* ((mid (/ (+ low high) 2)) (candidate (funcall build mid)))
          (if (funcall fits candidate)
              (setq best candidate low (1+ mid))
            (setq high (1- mid)))))
      best)))

(defconst ende-tools--max-literal-query 256)
(defconst ende-tools--scan-chars 65536
  "Maximum candidate character positions tested by one catalog search page.
Each visited field can additionally read one query-length minus one for overlap.")
(defconst ende-tools--scan-fields 128
  "Maximum catalog fields or filtered items visited per search page.")

(defun ende-tools--literal-query (args &optional required)
  "Return the bounded literal query in ARGS, optionally REQUIRED."
  (let ((query (ende-tools--argument args "query")))
    (when (or required query)
      (unless (and (stringp query) (<= 1 (length query) ende-tools--max-literal-query))
        (error "Expected a nonempty literal query of at most %d characters" ende-tools--max-literal-query))
      query)))

(defun ende-tools--literal-window (size start query budget reader)
  "Find the first literal QUERY in a field of SIZE using READER.
Return (HIT NEXT SPAN): the absolute hit offset, the continuation on a
bounded miss, and the number of candidate starts in this window.  Test up
to BUDGET starts from START, reading right overlap for split matches."
  (when (> start size) (error "Search position is outside this field"))
  (let* ((overlap (1- (length query))) (span (min budget (max 0 (- size start overlap))))
         (hit (and (> span 0) (string-search query (funcall reader start (+ span overlap)))))
         (next (+ start span)))
    (list (and hit (+ start hit)) (and (not hit) (< (+ next overlap) size) next) span)))

(defun ende-tools--page-state (entries cursor key revision field-count &optional allow-pending)
  "Validate CURSOR against KEY and the original ordered prefix of ENTRIES.
REVISION maps an entry to its immutable identity and revision, never its body.
Return (PREFIX-VECTOR SIGNATURE POSITION); POSITION is (INDEX FIELD OFFSET)
or nil for a fresh page.  A field index must be below FIELD-COUNT.
ALLOW-PENDING permits one extra offset for a hit awaiting another field."
  (let* ((total (length entries)) (size total) pos)
    (when cursor
      (unless (and (stringp cursor) (< (length cursor) 140)
                   (string-match (rx string-start "h1." (group (+ digit)) "." (group (+ digit)) "."
                                     (group (+ digit)) "." (group (+ digit)) "." (? (group (+ digit)) ".")
                                     (= 32 xdigit) string-end) cursor))
        (error "Malformed page cursor"))
      (setq pos (cl-loop for i from 2 to 5 for value = (match-string i cursor) when value collect (string-to-number value))
            size (string-to-number (match-string 1 cursor)))
      (unless (and (> size 0) (<= size total) (< (car pos) size) (< (cadr pos) field-count)
                   (or allow-pending (not (nth 3 pos))))
        (error "Cursor is outside this scope")))
    (let* ((print-level nil) (print-length nil) (prefix (if (= size total) entries (seq-take entries size)))
           (digest (substring (secure-hash 'sha256 (prin1-to-string (cons key (mapcar revision prefix)))) 0 32)))
      (when (and cursor (not (equal cursor (ende-tools--page-cursor size digest pos))))
        (error "Cursor, selection or query changed; start a new page"))
      (list (vconcat prefix) digest pos))))

(defun ende-tools--page-cursor (size signature pos)
  "Bind POS, including any pending hit, to a snapshot of SIZE with SIGNATURE."
  (when (and pos (<= 0 (car pos)) (< (car pos) size))
    (let ((prefix (format "h1.%d.%s." size (mapconcat #'number-to-string pos "."))))
      (concat prefix (substring (secure-hash 'sha256 (concat prefix signature)) 0 32)))))

(defun ende-tools--json-encode-tool-result (result &optional limit)
  "Serialize tool RESULT, using a dispatch-time browsing LIMIT when supplied."
  (if (not (and (listp result) (member (plist-get result :tool) ende-tools--browse-names)))
      (json-encode (ende-tools--json-tool-result result))
    (let ((encoded (ende-tools--browse-json result))
          (limit (or limit (ende-tools--browse-byte-limit (plist-get result :tool)))))
      (if (<= (string-bytes encoded) limit) encoded
        ;; Fixed metadata (including a path in an error) may itself not fit.
        (let ((failure (ende-tools--browse-json (list :ok nil :tool (plist-get result :tool)
                                                      :error "Browse metadata exceeds byte limit"))))
          (cond ((<= (string-bytes failure) limit) failure)
                ((>= limit 12) "{\"ok\":false}")
                (t (error "Browse byte limit must be at least 12"))))))))

(defun ende-tools-call-value (call key)
  "Return KEY from normalized tool CALL."
  (if (hash-table-p call)
      (gethash (substring (symbol-name key) 1) call)
    (plist-get call key)))

(defun ende-tools-call-async (call configuration callback)
  "Execute normalized CALL under CONFIGURATION.
Pass captured media or a JSON result string to CALLBACK."
  (let ((id (ende-tools-call-value call :id))
        (name (ende-tools-call-value call :name))
        (arguments (ende-tools-call-value call :arguments)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name))
                 (stringp arguments))
      (error "Malformed provider tool call: %S" call))
    (let* ((execution (ende-recorder-start-tool ende-tools--recording-turn id name arguments))
           (ende-tools--recording-execution execution)
           (entry ende-tools--call-entry)
           (metrics (and (equal name "web_fetch") (or entry execution)
                         (list :cache_hit :false :download_bytes 0 :extracted_bytes 0 :processing_ms 0)))
           (ende-tools--web-metrics metrics)
           (report ende-tools--report-activity-function)
           (ende-tools--report-activity-function
            (if (and report execution)
                (lambda (title status)
                  (when (funcall report title status) (ende-recorder-tool-progress execution title status) t))
              report))
           (context ende-tools--diagnostics-context)
           (call-id (and context (ende-ignore-errors #'ende-diagnostics-next-call)))
           (started (and call-id (float-time)))
           (register ende-tools--register-cancellation-function)
           (parsed (condition-case caught (json-parse-string arguments :object-type 'hash-table)
                     (error (list :invalid-arguments (error-message-string caught)))))
           ;; Capture the caller's ceiling even if an asynchronous handler fails.
           ;; Invalid limits are reported by normal tool argument validation.
           (limit (cond ((equal name "web_fetch")
                         (or (and (hash-table-p parsed) (ignore-errors (ende-tools--web-byte-limit parsed)))
                             (ende-tools--web-byte-limit nil)))
                        ((member name ende-tools--browse-names) (ende-tools--browse-byte-limit name))))
           (observe (when ende-tools--observe-call-function (funcall ende-tools--observe-call-function parsed))))
      (cl-labels
          ((record (kind)
             (when context
               (let ((frozen context))
                 (setq context nil)
                 (ende-ignore-errors #'ende-diagnostics-record kind frozen
                                     :tool name :call call-id
                                     :elapsed (and started (- (float-time) started))))))
           (deliver (result)
             (record (if (plist-get result :ok) 'tool-done 'tool-failed))
             (let* ((value (plist-get result :result))
                    (content (if (and (plist-get result :ok) (ende-content-tool-media value)) value
                               (ende-tools--json-encode-tool-result result limit))))
               (when (and observe (stringp content)) (funcall observe result))
               (when metrics
                 (setq metrics (plist-put metrics :returned_bytes (string-bytes content)))
                 (when entry
                   (setf (plist-get (ende-transcript-entry-data entry) :web-metrics) metrics)))
               (ende-recorder-finish-tool execution content (plist-get result :error) metrics)
               (funcall callback content))))
        (ende-ignore-errors #'ende-diagnostics-record 'tool-started context
                            :tool name :call call-id)
        (let ((ende-tools--register-cancellation-function
               (if (and context (functionp register))
                   (lambda (cancel)
                     (funcall register
                              (when cancel
                                (lambda ()
                                  (record 'tool-cancelled)
                                  (funcall cancel)))))
                 register)))
          (cond ((eql limit 12) ; No success can fit.  Do not dispatch work.
                 (deliver (list :ok nil :tool name :error "Browse byte limit allows only a failure")))
                ((hash-table-p parsed)
                 (ende-tool-call-async name parsed (plist-get configuration :root) configuration #'deliver))
                (t (deliver (list :ok nil :tool name
                                  :error (format "tool arguments are not a JSON object: %s"
                                                 (plist-get parsed :invalid-arguments)))))))))))

(defun ende-tool--failure-result (tool caught)
  (if (eq (car-safe caught) 'ende-tool-mutation-failure)
      (list :ok nil
            :tool (symbol-name (ende-tool-name tool))
            :error (or (cadr caught) (error-message-string caught))
            :recovery (caddr caught))
    (list :ok nil
          :tool (symbol-name (ende-tool-name tool))
          :error (error-message-string caught))))

(defun ende-tool--invoke-sync (tool arguments root)
  "Run authorized synchronous TOOL with ARGUMENTS under canonical ROOT."
  ;; Return failures before unwinding the dispatch callback's access bindings.
  (condition-case caught
      (let ((result (funcall (ende-tool-handler tool) arguments root)))
        (ende-tool--success-result (ende-tool-name tool)
                                   (if (ende-tools--mutation-p result)
                                       (ende-tools--commit-synchronously result)
                                     result)))
    ((ende-tool-mutation-failure error quit)
     (ende-tool--failure-result tool caught))))

(defun ende-tool-call (name arguments &optional root access-config)
  "Invoke synchronous tool NAME with ARGUMENTS within project ROOT."
  (let ((tool (ende-tool--find name)))
    (if (null tool)
        (list :ok nil :tool (format "%s" name)
              :error (format "unknown ende tool: %s" name))
      (condition-case caught
          (let* ((tool-name (ende-tool-name tool))
                 (root (ende-tool--call-root tool root access-config))
                 (ende-tools--access-config access-config)
                 (ende-tools--access-tool tool-name))
            (when (ende-tool-async tool)
              (error "tool %s requires asynchronous dispatch" tool-name))
            (when (and (ende-tool-mutates-local tool)
                       ende-tools--execution-owner
                       (ende-sandbox-for-owner ende-tools--execution-owner))
              (error "tool %s requires asynchronous dispatch with a sandbox"
                     tool-name))
            (ende-tool--invoke-sync tool arguments root))
        ((ende-tool-mutation-failure error quit)
         (ende-tool--failure-result tool caught))))))

(defun ende-tool-call-async (name arguments root access-config callback)
  (let ((tool (ende-tool--find name ende-tools--local-tools)))
    (if (null tool)
        (funcall callback
                 (list :ok nil :tool (format "%s" name)
                       :error (format "unknown ende tool: %s" name)))
      (let ((settled nil))
        (cl-labels ((deliver (result)
                     (unless settled
                       (setq settled t)
                       (funcall callback result)))
                    (finish (value error)
                      (deliver
                       (if error
                           (ende-tool--failure-result
                            tool (if (consp error) error (list 'error (format "%s" error))))
                         (ende-tool--success-result (ende-tool-name tool) value)))))
          (condition-case caught
              (let* ((tool-name (ende-tool-name tool))
                     (call-root (ende-tool--call-root
                                 tool root access-config))
                     (ende-tools--access-config access-config)
                     (ende-tools--access-tool tool-name))
                (cond
                 ((ende-tool-async tool)
                  (funcall (ende-tool-handler tool) arguments call-root #'finish))
                 ((ende-tool-mutates-local tool)
                  (ende-tools--call-sandbox-mutation
                   (lambda (_operation commit)
                     (funcall commit (funcall (ende-tool-handler tool) arguments call-root)))
                   #'finish))
                 (t (deliver (ende-tool--invoke-sync tool arguments call-root)))))
            ((ende-tool-mutation-failure error quit)
             (deliver (ende-tool--failure-result tool caught)))))))))

(defun ende-tools--resource-allows-p (relative resource)
  "Return non-nil when RESOURCE permits root-relative path RELATIVE.
Honor `case-fold-search', but interpret filename globs independently of
the current buffer's character tables and interactive space matching."
  (let ((search-spaces-regexp nil))
    (with-case-table (standard-case-table)
      (with-syntax-table (standard-syntax-table)
        (and (cl-some (lambda (regexp) (string-match-p regexp relative))
                      (plist-get resource :include-regexps))
             (not (cl-some (lambda (regexp) (string-match-p regexp relative))
                           (plist-get resource :exclude-regexps))))))))

(defun ende-tools--prepare-path-context (tool root &optional project-only)
  "Prepare TOOL's policy once for canonical ROOT.
PROJECT-ONLY excludes resources with fixed roots.  Configured resource roots
have already been canonicalized by configuration resolution."
  (let (scopes)
    (if (null ende-tools--access-config)
        (push (list :id 'project :root root
                    :ignore-case (file-name-case-insensitive-p root)) scopes)
      (dolist (name (cdr (assq tool (plist-get ende-tools--access-config
                                               :tool-resources))))
        (let* ((resource (cdr (assq name (plist-get ende-tools--access-config
                                                    :resources))))
               (fixed (plist-get resource :root))
               (scope-root (file-name-as-directory (or fixed root))))
          (when (and (eq (plist-get resource :type) 'file)
                     (not (and project-only fixed)))
            (push (list :id name :root scope-root :fixed-root fixed
                        :ignore-case (file-name-case-insensitive-p scope-root)
                        :resource (list :include-regexps (plist-get resource :include-regexps)
                                        :exclude-regexps (plist-get resource :exclude-regexps)))
                  scopes)))))
    (list :root root :tool tool :scopes (nreverse scopes)
          :excluded ende-project-excluded-path-patterns
          :case-fold case-fold-search
          :ignore-case (file-name-case-insensitive-p root))))

(defun ende-tools--resolved-scope (canonical scope relative)
  "Describe CANONICAL in the authorizing SCOPE, where its name is RELATIVE."
  (let ((fixed (plist-get scope :fixed-root)))
    (list :root (plist-get scope :root) :relative relative
          :public-path (if fixed canonical relative) :fixed-root fixed)))

(defun ende-tools--matching-path-scopes (context canonical &optional first-only details)
  "Return prepared scopes in CONTEXT that authorize CANONICAL.
Stop at the first match when FIRST-ONLY is non-nil.  With DETAILS,
return resolved path descriptions for reads and mutations instead."
  (let ((case-fold-search (plist-get context :case-fold))
        (ende-project-excluded-path-patterns (plist-get context :excluded))
        scopes)
    (catch 'matched
      (dolist (scope (plist-get context :scopes))
        (let ((root (plist-get scope :root)))
          (when (ende-project--contains-p
                 canonical root (plist-get scope :ignore-case))
            (let ((relative (ende-project--relative-name canonical root))
                  (resource (plist-get scope :resource)))
              (when (and (not (ende-project--excluded-p relative))
                         (or (null resource)
                             (ende-tools--resource-allows-p relative resource)))
                (push (if details (ende-tools--resolved-scope canonical scope relative) scope)
                      scopes)
                (when first-only (throw 'matched nil))))))))
    (nreverse scopes)))

(defun ende-tools--resolved-path (path root no-follow-final)
  "Resolve local PATH from ROOT, optionally without following its final link."
  (when (and (stringp path) (not (file-remote-p path)))
    (condition-case nil
        (let ((expanded (expand-file-name path root)))
          (if no-follow-final
              (let ((parent (file-name-directory expanded)))
                (when (file-directory-p parent)
                  (expand-file-name (file-name-nondirectory expanded)
                                    (file-truename parent))))
            (file-truename expanded)))
      (error nil))))

(defun ende-tools--path-scopes-for
    (tool path project-root &optional no-follow-final project-only first-only)
  "Return matching file scopes for TOOL and PATH under PROJECT-ROOT."
  (let* ((root (ende-project-normalize-root project-root))
         (canonical (ende-tools--resolved-path path root no-follow-final)))
    (when canonical
      (ende-tools--matching-path-scopes
       (ende-tools--prepare-path-context tool root project-only)
       canonical first-only t))))

(defun ende-tools--path-scope-for
    (tool path root &optional no-follow-final project-only)
  "Return the first authorization scope for TOOL and PATH below ROOT."
  (car (ende-tools--path-scopes-for
        tool path root no-follow-final project-only t)))

(defun ende-tools--path-authorized-for-p
    (tool path root &optional no-follow-final)
  "Return non-nil when PATH is authorized for TOOL below project ROOT.
When NO-FOLLOW-FINAL is non-nil, PATH's final component is not followed."
  (and (ende-tools--path-scope-for
        tool path root no-follow-final)
       t))

(defun ende-tools--authorized-project-files (tool root)
  "Return project files authorized for TOOL below ROOT."
  (let* ((root (ende-project-normalize-root root))
         (context (ende-tools--prepare-path-context tool root t)))
    (cl-remove-if-not
     (lambda (path)
       (when-let* ((canonical (ende-tools--resolved-path path root nil)))
         (ende-tools--matching-path-scopes context canonical t)))
     (ende-project-files root))))

(defun ende-tools--assert-path-authorized-for
    (tool path root &optional no-follow-final)
  "Signal unless PATH is allowed for TOOL in ROOT."
  (unless (ende-tools--path-authorized-for-p
           tool path root no-follow-final)
    (error "path is not authorized for %s by this chat's resources: %s"
           tool path))
  path)

(defun ende-tools--assert-path-authorized (path root)
  "Signal unless PATH is allowed for the current tool in ROOT."
  (ende-tools--assert-path-authorized-for
   ende-tools--access-tool path root))

(defun ende-tools--url-resource-allows-p (url resource)
  "Return non-nil when URL is included and not excluded by RESOURCE."
  (and (cl-some (lambda (pattern)
                  (ende-url-pattern-allows-p pattern url))
                (plist-get resource :include-url-patterns))
       (not (cl-some (lambda (pattern)
                       (ende-url-pattern-allows-p pattern url))
                     (plist-get resource :exclude-url-patterns)))))

(defun ende-tools--url-authorized-p (url)
  "Return non-nil when current tool's frozen URL grants permit URL."
  (if (null ende-tools--access-config)
      nil
    (let* ((assignments (plist-get ende-tools--access-config :tool-resources))
           (resource-names (cdr (assq ende-tools--access-tool assignments)))
           (resources (plist-get ende-tools--access-config :resources)))
      (cl-some (lambda (name)
                 (let ((resource (cdr (assq name resources))))
                   (and resource
                        (eq (plist-get resource :type) 'url)
                        (ende-tools--url-resource-allows-p url resource))))
               resource-names))))

(defun ende-tools--web-url-permission (url)
  "Return URL policy details for normalized URL, or nil when denied."
  (let* ((normalized (if (plist-get url :url) url (ende-url-normalize url)))
         (allowed (ende-tools--url-authorized-p normalized)))
    (when allowed
      (let* ((assignments (plist-get ende-tools--access-config :tool-resources))
             (resource-names (cdr (assq ende-tools--access-tool assignments)))
             (resources (plist-get ende-tools--access-config :resources))
             (private
              (cl-some
               (lambda (name)
                 (let ((resource (cdr (assq name resources))))
                   (and resource
                        (eq (plist-get resource :type) 'url)
                        (eq (plist-get resource :allow-private-addresses) t)
                        (ende-tools--url-resource-allows-p normalized resource))))
               resource-names)))
        (list :authorized t :allow-private-addresses private)))))

;;;; Arguments and source resolution

(defun ende-tools--argument (arguments name)
  "Return NAME from JSON hash table, plist, or alist ARGUMENTS."
  (cond
   ((hash-table-p arguments)
    (gethash name arguments))
   ((listp arguments)
    (or (plist-get arguments (intern (concat ":" name)))
        (alist-get name arguments nil nil #'equal)
        (alist-get (intern name) arguments)))
   (t nil)))

(defun ende-tools--required-string (arguments name)
  "Return required string argument NAME from ARGUMENTS."
  (let ((value (ende-tools--argument arguments name)))
    (unless (and (stringp value) (not (string-empty-p value)))
      (error "tool argument %s must be a non-empty string" name))
    value))

(defun ende-tools--enum (args key values &optional default)
  "Read KEY from ARGS, restricted to VALUES, with optional DEFAULT."
  (if-let* ((value (ende-tools--argument args key)))
      (if (member value values) value (error "Invalid %s: expected one of %s" key values))
    default))

(defun ende-tools--bounded-integer
    (arguments name default maximum &optional minimum)
  "Return integer NAME from ARGUMENTS bounded by MINIMUM and MAXIMUM."
  (let ((value (or (ende-tools--argument arguments name) default))
        (minimum (or minimum 1)))
    (unless (and (integerp value) (>= value minimum) (<= value maximum))
      (error "tool argument %s must be an integer from %d to %d"
             name minimum maximum))
    value))

(defun ende-tools--resolve-buffer-source (buffer-id root)
  "Resolve BUFFER-ID to an authorized live visiting buffer source below ROOT."
  (let* ((buffer (ende-project-buffer-for-id buffer-id root))
         (path (ende-project-buffer-path buffer))
         (relative (file-relative-name path root)))
    (ende-tools--assert-path-authorized path root)
    (list :kind 'buffer :buffer buffer :path path
          :relative relative :buffer-id buffer-id)))

(defun ende-tools--resolve-disk-source (arguments root)
  "Resolve an authorized disk file in ARGUMENTS below project ROOT."
  (let* ((path-value (ende-tools--required-string arguments "path"))
         (_ (when (file-remote-p path-value)
              (error "remote/TRAMP paths are not supported")))
         (_ (when (and (file-name-absolute-p path-value)
                       (null ende-tools--access-config))
              (error "absolute paths require an explicit file resource grant")))
         (candidate (if (file-name-absolute-p path-value)
                        (expand-file-name path-value)
                      (expand-file-name path-value root)))
         (_ (when (and (not (file-name-absolute-p path-value))
                       (not (file-in-directory-p candidate root)))
              (error "relative path is outside the project: %s" path-value)))
         (path (if (file-exists-p candidate)
                   (file-truename candidate)
                 candidate))
         (scope (ende-tools--path-scope-for
                 ende-tools--access-tool path root))
         (_ (unless scope
              (error "path is not authorized for %s by this chat's resources: %s"
                     ende-tools--access-tool path)))
         (relative (plist-get scope :relative)))
    (ende-project-assert-readable-file path)
    (list :kind 'file :path path :root (plist-get scope :root)
          :relative relative :public-path (plist-get scope :public-path))))

(defun ende-tools--first-visiting-buffer (path)
  "Return the first buffer visiting PATH for reports, not mutation checks."
  (car (ende-tools--visiting-buffers-for-path path)))

(defun ende-tools--visit-state (buffer)
  "Describe BUFFER for disk presentation, without reading its contents."
  (and buffer (if (buffer-modified-p buffer) 'modified 'clean)))

(defun ende-tools--visit-fields (state &optional record)
  "Return the visiting fields for STATE, updating RECORD when supplied."
  (plist-put (plist-put record :visiting_buffer (and state t))
             :visiting_buffer_modified (eq state 'modified)))

(defun ende-tools--with-disk-file (source function)
  "Call FUNCTION with SOURCE's checked path and attributes for one disk read."
  (let* ((path (plist-get source :path))
         (current (ende-project--file-truename path)))
    (unless (equal current path)
      (unless (and ende-tools--project-context
                   (ende-tools--project-path-allowed-p
                    ende-tools--project-context current
                    (file-relative-name current (plist-get ende-tools--project-context :root))))
        (error "project source target is no longer authorized: %s" path))
      (setq path current))
    (ende-project-assert-readable-file path)
    (let ((before (file-attributes path)))
      (when-let* ((expected (plist-get source :expected-identity)))
        (unless (equal expected (ende-tools--file-identity before))
          (error "source changed while reading: %s" path)))
      (prog1 (funcall function path before)
        (unless (equal (ende-tools--file-identity before)
                       (ende-tools--file-identity (file-attributes path)))
          (error "source changed while reading: %s" path))))))

(defun ende-tools--with-disk-source (source function &optional skip-nul)
  "Call FUNCTION with file attributes in a complete browsing-text buffer.
With SKIP-NUL, return :skipped without calling FUNCTION on text with a NUL."
  (ende-tools--with-disk-file
   source (lambda (path attributes)
            (ende-browse-with-file-buffer (coding path)
              (if (ende-browse-insert-file path (file-attribute-size attributes) coding skip-nul)
                  (funcall function attributes)
                :skipped)))))

(defun ende-tools--source-digest ()
  "Return a SHA-256 digest of the complete current source buffer."
  (secure-hash 'sha256 (current-buffer) (point-min) (point-max)))

(defun ende-tools--read-position (line offset)
  "Move to zero-based character OFFSET inside one-based LINE."
  (goto-char (point-min))
  (when (and (> line 1) (not (search-forward "\n" nil t (1- line))))
    (error "start_line %d is beyond the end of the source" line))
  (let ((target (+ (point) offset)))
    (when (or (> target (point-max)) (search-forward "\n" target t))
      (error "char_offset %d is beyond the end of line %d" offset line))
    (goto-char target)))

(defun ende-tools--excerpt-page (metadata line offset end-line content next-line next-offset more)
  "Describe CONTENT from LINE and OFFSET, continuing at NEXT-LINE/NEXT-OFFSET.
END-LINE is the last included line.  METADATA identifies the source.
MORE means there is text after this page."
  (append metadata
          (list :start_line line :char_offset offset
                :end_line end-line
                :content content :truncated more)
          (when (> offset 0) (list :partial_start t))
          (when (and more (> next-offset 0)) (list :partial_end t))
          (when more
            (list :next_position (list :start_line next-line :char_offset next-offset
                                       :expected_version (plist-get metadata :source_version))))))

(defun ende-tools--escaped-prefix-bytes (text)
  "Return cumulative JSON string payload sizes at character boundaries in TEXT.
Use the wire encoder for each distinct character, not a serialization of
each successively larger substring."
  (let ((widths (make-hash-table :test #'eql)) (bytes (make-vector (1+ (length text)) 0)))
    (dotimes (i (length text))
      (let* ((ch (aref text i))
             (width (or (gethash ch widths)
                        (puthash ch (- (ende-tools--browse-json-bytes (substring text i (1+ i))) 2)
                                 widths))))
        (aset bytes (1+ i) (+ (aref bytes i) width))))
    bytes))

(defun ende-tools--fit-excerpt (tool metadata line offset text at-eof)
  "Return the longest legal page of TEXT for TOOL, or nil if none fits.
METADATA, LINE and OFFSET describe the start.  AT-EOF applies only to the
full candidate.  A newline or EOF can *remove* continuation metadata."
  (let ((length (length text)) (starts '(0)) (next-line line) (pos 0) nl)
    (while (setq nl (string-search "\n" text pos))
      (push (setq pos (1+ nl)) starts) (cl-incf next-line))
    (cl-labels
        ((page (n &optional metadata-only)
           (let* ((bol (car starts)) (next-offset (+ (- n bol) (if (= bol 0) offset 0))))
             (ende-tools--excerpt-page
              metadata line offset (if (or (zerop n) (zerop next-offset)) (1- next-line) next-line)
              (if metadata-only "" (substring text 0 n)) next-line next-offset
              (not (and at-eof (= n length))))))
         (size (result) (ende-tools--browse-response-bytes tool result)))
      (let ((full (page length)))
        (if (and (or at-eof (> length 0)) (<= (size full) ende-tools-max-browse-output-bytes)) full
          (let ((bytes (ende-tools--escaped-prefix-bytes text)) (high (1- length)))
            (catch 'found
              ;; Walk lines backwards.  Within each span the offset grows,
              ;; partial_end can only be added, and payload bytes increase.
              (while starts
                (let* ((bol (car starts)) (low (max 1 bol)))
                  (when (and (<= low high) (<= (aref bytes low) ende-tools-max-browse-output-bytes))
                    (when-let* ((n (ende-tools--fit-window
                                    low high #'identity
                                    (lambda (k) (<= (+ (size (page k t)) (aref bytes k))
                                                    ende-tools-max-browse-output-bytes))))
                                (candidate (page n))
                                (_ (<= (size candidate) ende-tools-max-browse-output-bytes)))
                      (throw 'found candidate)))
                  (setq high (1- bol)))
                (pop starts) (cl-decf next-line))
              nil)))))))

(defun ende-tools--read-at-point (tool metadata line offset lines chars &optional destination)
  "Page the source at LINE and OFFSET for TOOL, or freeze it in DESTINATION.
METADATA includes its version.  LINES and CHARS bound the requested window."
  (let* ((beg (point)) (eof (point-max))
         (bound (min eof (+ beg chars)))
         (end (or (save-excursion (search-forward "\n" bound t lines)) bound))
         (keep (if destination (min end (+ beg (car destination))) end))
         (text (ende-browse-unicode-text (buffer-substring-no-properties beg keep))))
    (if destination
        (save-excursion
          (goto-char keep)
          (let ((end-line (+ line (count-lines beg keep) -1)))
            (funcall (cdr destination) (list (list "content" text (< keep end)))
                     (list :buffer_id (plist-get metadata :buffer_id) :source_version (plist-get metadata :source_version)
                           :start_line line :char_offset offset)
                     (ende-tools--excerpt-page metadata line offset end-line ""
                                               (if (or (= keep beg) (bolp)) (1+ end-line) end-line)
                                               (- keep (line-beginning-position)) (< keep eof)))))
      (or (ende-tools--fit-excerpt tool metadata line offset text (= end eof))
          (error "Browse byte limit too small for a source excerpt")))))

(defun ende-tools--read-source (source arguments &optional destination)
  "Return a bounded excerpt from SOURCE for ARGUMENTS.
For a live buffer, an evidence DESTINATION returns a receipt instead."
  (let* ((disk (eq (plist-get source :kind) 'file))
         (buffer (if disk (ende-tools--first-visiting-buffer (plist-get source :path))
                   (plist-get source :buffer)))
         (tool (if disk 'read_file 'read_buffer))
         (line (ende-tools--bounded-integer arguments "start_line" 1 most-positive-fixnum))
         (offset (ende-tools--bounded-integer arguments "char_offset" 0 most-positive-fixnum 0))
         (lines (ende-tools--bounded-integer arguments "line_count" ende-tools-max-read-lines
                                             ende-tools-max-read-lines))
         ;; A one-character lookahead distinguishes a clipped capture from
         ;; one whose selected range ends exactly at the retention limit.
         (chars (min (if destination (1+ (car destination)) ende-tools-max-browse-output-bytes)
                     (ende-tools--bounded-integer arguments "char_count" most-positive-fixnum
                                                  most-positive-fixnum)))
         (expected (ende-tools--argument arguments "expected_version")))
    (cl-labels ((metadata (version)
                  (unless (or (null expected) (equal expected "") (equal expected version))
                    (error "Source changed since the requested version"))
                  (let ((state (ende-tools--visit-state buffer)))
                    (append (list :path (or (plist-get source :public-path) (plist-get source :relative))
                                  :source_kind (if disk "file" "buffer") :source_version version)
                            (if disk
                                (ende-tools--visit-fields state)
                              (list :buffer_id (ende-project-buffer-id buffer)
                                    :buffer_modified (eq state 'modified)))))))
      (if disk
          (ende-tools--with-disk-file
           source (lambda (path attributes)
                    (let ((info (metadata (ende-tools--disk-version attributes))))
                      (ende-browse-with-file-buffer (coding path)
                        (ende-browse-insert-window path (file-attribute-size attributes) coding line offset chars lines)
                        (ende-tools--read-at-point tool info line offset lines chars)))))
        (with-current-buffer buffer
          (save-excursion
            (save-restriction
              (widen)
              (let ((info (metadata (number-to-string (buffer-chars-modified-tick)))))
                (ende-tools--read-position line offset)
                (ende-tools--read-at-point tool info line offset lines chars destination)))))))))

;;;; Read tools

(defun ende-tools--map-project-visits (root ignore-case visit)
  "Call VISIT with each local visiting buffer's relative name and buffer.
ROOT is canonical; IGNORE-CASE describes its filesystem."
  (dolist (buffer (buffer-list))
    (when-let* ((filename (buffer-file-name buffer))
                (_ (not (file-remote-p filename)))
                (path (or (buffer-local-value 'buffer-file-truename buffer)
                          (condition-case nil (file-truename filename) (error nil))))
                (_ (ende-project--contains-p path root ignore-case)))
      (funcall visit (ende-project--relative-name path root) buffer))))

(defun ende-tools--visit-case-table ()
  "Snapshot the standard downcase map used to key visiting filenames."
  (let* ((table (copy-case-table (standard-case-table))) (child table))
    ;; `copy-case-table' leaves inherited downcase mappings live.
    (while-let ((parent (char-table-parent child)))
      (setq parent (copy-sequence parent))
      (set-char-table-parent child parent)
      (setq child parent))
    table))

(defun ende-tools--project-visits (root ignore-case)
  "Return a lookup of visiting state by project-relative name under ROOT.
Freeze both flags and filename folding at dispatch.  IGNORE-CASE describes
the filesystem; the snapshot stays in the host and grants no file access."
  (let ((visits (make-hash-table :test #'equal)) (table (and ignore-case (ende-tools--visit-case-table))))
    (cl-flet ((key (name) (if table (with-case-table table (downcase name)) name)))
      (ende-tools--map-project-visits
       root ignore-case (lambda (relative buffer)
                          (let ((key (key relative)))
                            (unless (gethash key visits) (puthash key (ende-tools--visit-state buffer) visits)))))
      (lambda (relative) (gethash (key relative) visits)))))

(defun ende-tools--search-filename-decider (context)
  "Capture host coding and visiting decisions for a search in CONTEXT."
  (let* ((root (plist-get context :root)) (visits (ende-tools--project-visits root (plist-get context :ignore-case)))
         (coding (ende-browse-host-filename-decider)))
    (lambda (path) (cons (funcall coding path) (funcall visits (ende-project--relative-name path root))))))

(defun ende-tools--project-result (context result)
  "Add visiting metadata to CONTEXT's listing or project summary RESULT.
Search groups already carry the flags used for their byte budget."
  (let ((root (plist-get context :root)) (ignore-case (plist-get context :ignore-case))
        (case-fold-search (plist-get context :case-fold)))
    (pcase (plist-get context :tool)
      ('project_info
       (let ((count 0) (ende-project-excluded-path-patterns (plist-get context :excluded)))
         (ende-tools--map-project-visits
          root ignore-case (lambda (relative _buffer)
                             (unless (ende-project--excluded-p relative) (cl-incf count))))
         (plist-put result :buffer_count count)))
      ('list_project_files
       (let ((files (plist-get result :files)))
         (unless (zerop (length files))
           (let ((visits (ende-tools--project-visits root ignore-case)))
             (seq-doseq (record files)
               (when (plist-member record :visiting_buffer)
                 (ende-tools--visit-fields (funcall visits (plist-get record :path)) record))))))
       result)
      (_ result))))

(defun ende-tools--project-cache-snapshot (cache context)
  "Return bounded CACHE decisions relevant to CONTEXT's tool and selector."
  (let ((allowed (ende-project-cache-allowed cache))
        (tool (plist-get context :tool))
        (root (plist-get context :root))
        (regexp (plist-get context :glob-regexp))
        (literal (plist-get context :literal))
        (case-fold-search (plist-get context :case-fold))
        (count 0)
        entries)
    (if literal
        (let* ((path (ende-tools--resolved-path literal root nil))
               (key (cons tool path))
               (id (gethash key allowed)))
          (when id (push (cons (ende-project--relative-name path root) id) entries)))
      (maphash
       (lambda (key id)
         (when (and (eq (car key) tool)
                    (< count ende-project-cache-limit)
                    (ende-project--contains-p
                     (cdr key) root (plist-get context :ignore-case))
                    (or (null regexp)
                        (string-match-p regexp (ende-project--relative-name (cdr key) root))))
           (push (cons (ende-project--relative-name (cdr key) root) id) entries)
           (cl-incf count)))
       allowed))
    entries))

(defun ende-tools--expand-project-memo (context entries)
  "Expand compact root-relative ENTRIES into CONTEXT's internal cache keys."
  (let ((tool (plist-get context :tool)) (root (plist-get context :root)))
    (mapcar (lambda (entry)
              (cons (cons tool (expand-file-name (car entry) root)) (cdr entry)))
            entries)))

(defun ende-tools--project-worker (function request)
  "Run project FUNCTION with a prepared policy and bounded positive memo."
  (let* ((ende-tools--project-context (plist-get request :context))
         (ende-browse--filename-decider (when (eq function #'ende-tools--search-project)
                                          (ende-worker-filename-decider t)))
         (key (plist-get ende-tools--project-context :key))
         (ende-tools--project-cache (ende-project-cache-create :context-key key))
         (ende-tools--project-cache-delta nil)
         (ende-tools--project-cache-room
          (min ende-project-cache-limit (plist-get request :room)))
         (case-fold-search (plist-get ende-tools--project-context :case-fold))
         (ende-project-excluded-path-patterns
          (plist-get ende-tools--project-context :excluded)))
    (ende-project-cache-merge
     ende-tools--project-cache
     (ende-tools--expand-project-memo ende-tools--project-context (plist-get request :memo)))
    (let ((result (funcall function (plist-get request :arguments) (plist-get ende-tools--project-context :root))))
      (list :result result :context-key key
            :cache-delta ende-tools--project-cache-delta))))

(defun ende-tools--run-project-tool (function arguments root callback)
  "Run disk FUNCTION with prepared policy, returning live metadata via CALLBACK.
Only an exact single-file listing is local; traversal uses a cancellable worker."
  (let* ((tool ende-tools--access-tool)
         (context (ende-tools--prepare-project-context arguments root))
         (cache (or ende-tools--project-cache (ende-project-cache-create)))
         (commit ende-tools--commit-project-cache))
    (ende-project-cache-context cache (plist-get context :key))
    (let ((request (list :context context :arguments arguments
                         :memo (ende-tools--project-cache-snapshot cache context)
                         :room (- ende-project-cache-limit
                                  (hash-table-count (ende-project-cache-allowed cache))))))
      (cl-flet
          ((finish (value error)
             (if error
                 (funcall callback nil error)
               (let ((reply
                      (condition-case caught
                          (progn
                            (when commit
                              (funcall commit (plist-get value :context-key)
                                       (ende-tools--expand-project-memo context (plist-get value :cache-delta))))
                            (list :value (ende-tools--project-result context (plist-get value :result))))
                        ((error quit) (list :error (error-message-string caught))))))
                 (funcall callback (plist-get reply :value) (plist-get reply :error))))))
        (if (and (eq tool 'list_project_files) (plist-get context :literal))
            (finish (ende-tools--project-worker function request) nil)
          (ende-worker-run-prewarmed
           'ende-tools #'ende-tools--project-worker (list function request)
           (pcase tool
             ('list_project_files
              (list (cons 'ende-tools-max-listed-files ende-tools-max-listed-files)
                    (cons 'ende-tools-max-browse-output-bytes ende-tools-max-browse-output-bytes)))
             ('search_project
              (append (ende-browse-worker-bindings)
                      (list (cons 'ende-tools-max-browse-output-bytes (ende-tools--browse-byte-limit "search_project")))
                      (mapcar (lambda (variable) (cons variable (symbol-value variable)))
                              '(ende-tools-max-search-files ende-tools-max-search-results
                                ende-tools-max-search-context-lines)))))
           #'finish ende-tools--register-cancellation-function
           (when (eq tool 'search_project) (ende-tools--search-filename-decider context))))))))

(defun ende-tools--prepare-project-context (arguments root)
  "Prepare the current project read operation's policy and selector."
  (let* ((tool (or ende-tools--access-tool 'search_project))
         (policies (unless (eq tool 'project_info)
                     (mapcar (lambda (name)
                               (cons name (ende-tools--prepare-path-context
                                           name root (eq name 'list_project_files))))
                             '(search_project list_project_files))))
         (context (or (cdr (assq tool policies))
                      (list :tool tool :root root
                            :ignore-case (file-name-case-insensitive-p root)
                            :excluded ende-project-excluded-path-patterns
                            :case-fold case-fold-search)))
         (key (secure-hash 'sha256 (ende-worker--print (or policies context))))
         (glob (ende-tools--argument arguments "glob"))
         (regexp (and glob (wildcard-to-regexp glob)))
         ;; Escapes and bracket expressions require wildcard interpretation.
         (literal (and glob (not (string-match-p "[][?*\\\\]" glob))
                       (not (file-name-absolute-p glob))
                       (not (file-remote-p glob))
                       (not (string-prefix-p "~" glob))
                       (not (cl-intersection '("." ".." "")
                                             (split-string glob "/") :test #'equal))
                       glob))
         (prefix (and glob (file-name-directory
                            (substring glob 0 (or (string-match "[][?*\\\\]" glob)
                                                  (length glob)))))))
    (append context (list :key key :glob-regexp regexp :literal literal :prefix prefix))))

(defun ende-tools--project-path-allowed-p (context path relative)
  "Return non-nil if CONTEXT permits PATH named RELATIVE in the project.
Reuse only positive decisions from a scope still present in CONTEXT."
  (let* ((allowed (and ende-tools--project-cache
                       (ende-project-cache-allowed ende-tools--project-cache)))
         (key (and allowed (cons (plist-get context :tool) path)))
         (id (and allowed (gethash key allowed))))
    (or (and id (cl-some (lambda (scope) (eq id (plist-get scope :id)))
                         (plist-get context :scopes)))
        (let ((case-fold-search (plist-get context :case-fold))
              (ende-project-excluded-path-patterns (plist-get context :excluded)))
          (when-let* (((ende-project--contains-p
                        path (plist-get context :root) (plist-get context :ignore-case)))
                      ((not (ende-project--excluded-p relative)))
                      (scope (car (ende-tools--matching-path-scopes context path t))))
            (when (and allowed (not id) (> ende-tools--project-cache-room 0)
                       (< (hash-table-count allowed) ende-project-cache-limit))
              (setq id (plist-get scope :id))
              (puthash key id allowed)
              (push (cons relative id) ende-tools--project-cache-delta)
              (cl-decf ende-tools--project-cache-room))
            t)))))

(defun ende-tools--map-project-sources (context visit &optional stop-p)
  "Call VISIT for currently discovered, selected, authorized sources.
Each source has :kind, :path, :attributes and :project-relative.
Return non-nil when selection was exhausted.  On directory walks STOP-P
can also stop traversal before the next entry is examined."
  (let* ((root (plist-get context :root))
         (literal (plist-get context :literal))
         (regexp (plist-get context :glob-regexp))
         (prefix (plist-get context :prefix))
         (case-fold-search (plist-get context :case-fold))
         (visit-file
          (lambda (path relative attributes)
            (or (not (ende-tools--project-path-allowed-p context path relative))
                (funcall visit (list :kind 'file :path path :attributes attributes
                                     :project-relative relative))))))
    (if literal
        (let ((path (ende-tools--resolved-path literal root nil)))
          (if (and path (ende-project--contains-p
                         path root (plist-get context :ignore-case))
                   (file-regular-p path))
              (funcall visit-file path (ende-project--relative-name path root)
                       (file-attributes path))
            t))
      (ende-project--map-files
       root visit-file
       (and prefix
            (lambda (relative)
              (let ((directory (file-name-as-directory relative)))
                (or (string-prefix-p directory prefix case-fold-search)
                    (string-prefix-p prefix directory case-fold-search)))))
       (and regexp (lambda (relative) (string-match-p regexp relative))) stop-p))))

(defun ende-tools--project-info (_arguments root)
  "Count the current project scope without search authorization work."
  (let ((count 0))
    (ende-project--map-files
     root (lambda (_path _relative _attributes) (cl-incf count) t))
    (list :root root
          :name (file-name-nondirectory (directory-file-name root))
          :file_count count :buffer_count 0)))

(defconst ende-tools--disk-version-hash 'sha1
  "Hash used for fixed-width disk change tokens.")

(defun ende-tools--disk-version (attributes)
  "Return an opaque change token for file ATTRIBUTES, not a content digest."
  (secure-hash ende-tools--disk-version-hash (ende-worker--print (ende-tools--file-identity attributes))))

(defun ende-tools--file-record (path attributes details &optional visitor)
  "Describe public PATH from ATTRIBUTES, with optional stat DETAILS and VISITOR.
Project listings fill in visiting state in bulk on the host."
  (append (list :path path :source_kind "file" :byte_count (file-attribute-size attributes))
          (when details
            (list :disk_mtime (format-time-string "%Y-%m-%dT%H:%M:%S%z"
                                                  (file-attribute-modification-time attributes))
                  :source_version (ende-tools--disk-version attributes)))
          (ende-tools--visit-fields (ende-tools--visit-state visitor))))

(defun ende-tools--list-page (tool field arguments map-sources describe)
  "Collect one FIELD page from MAP-SOURCES using DESCRIBE and TOOL's limits."
  (let* ((start (ende-tools--bounded-integer arguments "start_index" 0 most-positive-fixnum 0))
         (maximum (ende-tools--bounded-integer
                   arguments "max_results" ende-tools-max-listed-files
                   ende-tools-max-listed-files))
         (index 0) records omitted
         (bytes (ende-tools--browse-response-bytes
                 tool (list field [] :truncated nil :next_index (+ start maximum))))
         (complete
          (funcall
           map-sources
           (lambda (source)
             (cond ((< index start) (cl-incf index))
                   ((>= (- index start) maximum) nil)
                   (t
                    (let* ((record (funcall describe source))
                           (room (- ende-tools-max-browse-output-bytes bytes (if records 1 0)))
                           (size (ende-tools--browse-json-bytes record)))
                      (when (and (> size room) (null records))
                        (setq record (append (list :path (plist-get record :path)
                                                   :byte_count (plist-get record :byte_count)
                                                   :metadata_truncated t)
                                             (when-let* ((id (plist-get record :buffer_id)))
                                               (list :buffer_id id)))
                              size (ende-tools--browse-json-bytes record)))
                      (cond ((<= size room)
                             (cl-incf bytes (+ size (if records 1 0)))
                             (push record records) (cl-incf index))
                            (records nil)
                            ;; Even the path cannot fit.  Do not strand later records.
                            (t (setq omitted index) (cl-incf index) nil)))))))))
    (append (list field (vconcat (nreverse records)) :truncated (not complete))
            (unless complete (list :next_index index))
            (when omitted (list :omitted_index omitted)))))

(defun ende-tools--list-project-files (arguments root)
  "List current allowed files below ROOT, optionally filtered by a glob."
  (let* ((ende-tools--access-tool 'list_project_files)
         (ende-tools--project-context
          (or ende-tools--project-context
              (ende-tools--prepare-project-context arguments root)))
         (details (eq (ende-tools--argument arguments "include_metadata") t)))
    (ende-tools--list-page
     'list_project_files :files arguments
     (apply-partially #'ende-tools--map-project-sources ende-tools--project-context)
     (lambda (source)
       (ende-project-assert-readable-file (plist-get source :path))
       (ende-tools--file-record (plist-get source :project-relative)
                                (plist-get source :attributes) details)))))

(defun ende-tools--file-content-metadata (path identity &optional coding)
  "In a worker, describe authorized plain PATH if it still has IDENTITY.
The public digest uses exactly the same decoded snapshot as delete_file;
line counting uses the bounded browsing decoder with the host's CODING."
  ;; Pre-reload hosts did not resolve the coding for this path.  Their
  ;; regexps alone cannot tell us what the caller would have matched.
  (unless (and coding ende-browse--worker-settings) (error "Reload Ende to send the caller's decoding settings with file_info"))
  (ende-tools--with-disk-file
   (list :path path :expected-identity identity)
   (lambda (checked attributes)
     (let ((hint (ende-browse-require-coding coding)))
       ;; Unlike the browsing line count, delete_file's snapshot always
       ;; decodes with `undecided', even for an explicit filename hint.
       (list :digest (ende-browse-call-with-worker-settings
                      (lambda ()
                        (ende-browse-require-coding 'undecided)
                        (let ((snapshot (ende-tools--decode-file-bytes (ende-browse-plain-bytes checked))))
                          (ende-browse-check-detected-coding (plist-get snapshot :coding-system) t)
                          (ende-tools--snapshot-public-digest snapshot))))
             :line_count (ende-browse-count-lines checked (file-attribute-size attributes) hint))))))

(defun ende-tools--file-info (arguments root callback)
  "Return authorized disk stats via CALLBACK, reading only on explicit opt-in."
  (let* ((source (ende-tools--resolve-disk-source arguments root))
         (path (plist-get source :path))
         (visitor (ende-tools--first-visiting-buffer path))
         (attributes (file-attributes path))
         (record (ende-tools--file-record (plist-get source :public-path) attributes t visitor)))
    (if (not (eq (ende-tools--argument arguments "include_content_metadata") t))
        (funcall callback record nil)
      ;; Match the authorized canonical name here, before dispatch.
      ;; `ende-tools--with-disk-file' fails closed on a retargeted path.
      (let ((hint (ende-browse-plain-file-coding path)))
        (ende-worker-run
         'ende-tools #'ende-tools--file-content-metadata
         (list path (ende-tools--file-identity attributes) hint)
         ;; The deletion guard hashes in a fresh buffer, not the caller's buffer.
         (ende-browse-worker-bindings (default-value 'coding-system-for-write) hint)
         (lambda (value error) (funcall callback (unless error (append record value)) error))
         ende-tools--register-cancellation-function)))))

(defun ende-tools--read-file (arguments root)
  "Read a bounded range from disk, regardless of visiting-buffer contents."
  (when (ende-tools--argument arguments "destination")
    (error "read_file does not support a capture destination"))
  (ende-tools--read-source (ende-tools--resolve-disk-source arguments root) arguments))

(defvar ende-tools--query-module-check nil
  "Last archive module signature and whether it supports developer SQL.")

(defun ende-tools--probe-query-module (emacs module)
  "Check the SQL entry point in MODULE in a fresh batch EMACS.
The editor may still have an older module mapped after a rebuild."
  (equal 0 (call-process emacs nil nil nil "-Q" "--batch"
                         "--eval" "(module-load (pop command-line-args-left))" module
                         "--eval" "(unless (and (fboundp 'ende-archive--query)
                                        (equal (func-arity 'ende-archive--query) '(6 . 6)))
                                   (kill-emacs 1))")))

(defun ende-tools--query-dev-db-available-p ()
  "Check native SQL support once per build without opening the archive."
  (let ((module (ende-archive-module-file))
        (emacs (expand-file-name invocation-name invocation-directory))
        (default-directory ende-worker--directory))
    (ignore-error file-error
      (and (fboundp 'module-load) (fboundp 'sqlite-available-p) (sqlite-available-p)
           (file-executable-p emacs) (not (file-remote-p module))
           (file-regular-p module) (file-readable-p module)
           (let ((signature (ende-worker--dependency-entry module)))
             (unless (equal signature (car ende-tools--query-module-check))
               (setq ende-tools--query-module-check
                     (cons signature (ende-tools--probe-query-module emacs module))))
             (cdr ende-tools--query-module-check))))))

(defun ende-tools--query-dev-db (arguments _root callback)
  "Query the configured activity archive with ARGUMENTS and notify CALLBACK."
  (ende-tools--assert-properties arguments '("sql" "params" "refresh_analytics") "query_dev_db")
  (let ((sql (ende-tools--required-string arguments "sql"))
        (params (or (ende-tools--argument arguments "params") []))
        (refresh (ende-tools--argument arguments "refresh_analytics")))
    (when (or (string-blank-p sql) (> (string-bytes sql) 32768))
      (error "Expected a nonblank SQL statement of at most 32768 bytes"))
    (unless (and (vectorp params)
                 (cl-every (lambda (v) (or (stringp v) (numberp v) (memq v '(t :false :null)))) params))
      (error "params must be an array of SQL scalar values"))
    (unless (memq refresh '(nil t :false :json-false))
      (error "refresh_analytics must be a boolean"))
    ;; Killing the worker skips its unwind-protect.  Own both the process
    ;; input file and any SQLite staging files here, even on cancellation.
    (let* ((file (expand-file-name ende-dev-database-file user-emacs-directory))
           (base (if (eq refresh t) (file-name-directory file) (ende-curl-local-directory))))
      (when (file-remote-p file) (user-error "Ende activity archive must be local"))
      (let ((directory (make-temp-file (expand-file-name ".ende-query-" base) t)))
        (ende-worker-run 'ende-analytics 'ende-analytics-query
                         (list file sql params (when (eq refresh t) directory))
                         (list (cons 'temporary-file-directory (file-name-as-directory directory))
                               (cons 'user-emacs-directory user-emacs-directory))
                         (lambda (value error)
                           (ende-ignore-errors #'delete-directory directory t)
                           (funcall callback value error))
                         ende-tools--register-cancellation-function)))))

(defun ende-tools--capture-media (path identity capture)
  "Run CAPTURE on authorized PATH in a worker only if it still has IDENTITY."
  (ende-tools--with-disk-file
   (list :path path :expected-identity identity)
   (lambda (checked _attributes) (list (funcall capture checked)))))

(defun ende-tools--inspect-media (arguments root callback capture limit bindings)
  "Authorize ARGUMENTS under ROOT and return captured media to CALLBACK.
Check LIMIT and provider limits before running CAPTURE with BINDINGS."
  (unless ende-tools--access-config
    (error "%s requires an explicit file resource grant" ende-tools--access-tool))
  (let* ((source (ende-tools--resolve-disk-source arguments root))
         (path (plist-get source :path)) (attributes (file-attributes path))
         (bytes (file-attribute-size attributes)))
    (when (> bytes limit)
      (error "%s exceeds the size limit (%d bytes)" ende-tools--access-tool limit))
    (when-let* (((eq ende-tools--access-tool 'listen_audio))
                (reason (ende-content-audio-size-error ende-tools--model-profile
                                                       (ende-artifact-audio-media path) bytes)))
      (error "%s" reason))
    (ende-worker-run 'ende-tools #'ende-tools--capture-media
                     (list path (ende-tools--file-identity attributes) capture)
                     bindings callback ende-tools--register-cancellation-function)))

(defun ende-tools--view-image (arguments root callback)
  "Return a captured image from authorized ARGUMENTS under ROOT to CALLBACK."
  (ende-content-check-image-input ende-tools--model-profile)
  (ende-tools--inspect-media arguments root callback #'ende-artifact-capture-image
                             ende-artifact-snapshot-byte-limit (list (cons 'exec-path exec-path))))

(defun ende-tools--listen-audio (arguments root callback)
  "Return captured audio from authorized ARGUMENTS under ROOT to CALLBACK.
Check both `ende-audio-input-byte-limit' and the provider's encoded URL
limit before capture.  OpenAI and Codex Responses fit up to 39,321,582
bytes of WAV or MP3 audio."
  (ende-content-check-audio-input ende-tools--model-profile (plist-get ende-tools--model-profile :api))
  (ende-tools--assert-properties arguments '("path") "listen_audio")
  (ende-tools--inspect-media arguments root callback #'ende-artifact-capture-audio
                             ende-audio-input-byte-limit (list (cons 'ende-audio-input-byte-limit ende-audio-input-byte-limit))))

(defun ende-tools--list-project-buffers (arguments root)
  "List a page of allowed live visiting buffers below ROOT."
  (ende-tools--list-page
   'list_project_buffers :buffers arguments
   (lambda (visit)
     (let* ((context (ende-tools--prepare-path-context ende-tools--access-tool root))
            (buffers
             (cl-remove-if-not
              (lambda (buffer)
                (when-let* ((path (ende-project-buffer-path buffer))
                            (canonical (ende-tools--resolved-path path root nil)))
                  (ende-tools--matching-path-scopes context canonical t)))
              (ende-project-buffers root))))
       (seq-every-p visit (sort buffers (lambda (a b) (string< (buffer-file-name a) (buffer-file-name b)))))))
   (lambda (buffer)
     (with-current-buffer buffer
       (save-restriction
         (widen)
         (list :name (buffer-name) :path (file-relative-name (ende-project-buffer-path buffer) root)
               :source_kind "buffer" :buffer_id (ende-project-buffer-id buffer)
               :buffer_modified (buffer-modified-p)
               :byte_count (- (position-bytes (point-max)) (position-bytes (point-min)))))))))

(defun ende-tools--read-buffer (arguments root)
  "Read or freeze a bounded range from one allowed visiting buffer."
  (ende-tools--read-source (ende-tools--resolve-buffer-source
                            (ende-tools--required-string arguments "buffer_id") root)
                           arguments (ende-tools--capture-destination arguments)))

(defun ende-tools--map-matching-lines (source regexp visit)
  "Call VISIT once per distinct matching line of disk SOURCE.
Pass the checked capture attributes, line number, line bounds and first
match bounds.  A nil return stops scanning.  Return non-nil if exhausted
or if a nonliteral search skips SOURCE because of a decoded NUL."
  (ende-tools--with-disk-source
   source (lambda (attributes)
            (goto-char (point-min))
            (let ((line 1) (previous (point)) (more t) done)
              (while (and more (not done) (re-search-forward regexp nil t))
                (let* ((start (match-beginning 0)) (end (match-end 0))
                       (bol (progn (goto-char start) (line-beginning-position)))
                       (eol (line-end-position)))
                  (setq done (= eol (point-max)))
                  (cl-incf line (count-lines previous bol))
                  (setq previous bol more (funcall visit attributes line bol eol start end))
                  ;; Never rewind a multiline match or revisit its starting line.
                  (unless done (goto-char (max (1+ eol) end)))))
              (or done more)))
   (not (plist-get ende-tools--project-context :literal))))

(defun ende-tools--search-record (line bol eol start end before after bytes)
  "Return (RECORD . SIZE) for the first match START..END on LINE.
SIZE counts encoded JSON bytes.  Return nil if no record fits BYTES.
BOL..EOL bounds its source line.  BEFORE and AFTER request context lines."
  (when (> bytes 0)
    (let* ((width (- eol bol)) (requested (or (> before 0) (> after 0)))
           (context (when (and requested (<= width bytes))
                      (let ((beg (save-excursion (goto-char bol) (forward-line (- before)) (point)))
                            (stop (save-excursion (goto-char bol) (forward-line after) (line-end-position))))
                        (when (<= (- stop beg) bytes)
                          (list :context (buffer-substring-no-properties beg stop)))))))
      ;; Appending a one-field JSON object costs its bytes minus the two
      ;; braces, plus a comma.  The context does not change between probes.
      (let* ((context-cost (and context (1- (ende-tools--browse-json-bytes context))))
             (fallback (and requested '(:context_truncated t)))
             (fallback-cost (if fallback (1- (ende-tools--browse-json-bytes fallback)) 0)))
        (cl-flet ((build (n)
                    (let* ((hit-width (min n (- (min eol end) start)))
                           (beg (max bol (min (- eol n) (- start (/ (- n hit-width) 2)))))
                           (record (append (list :line line :char_offset (- start bol)
                                                 :match (buffer-substring-no-properties beg (+ beg n)))
                                           (when (< n width) (list :partial_line t :snippet_offset (- beg bol)))))
                           (size (ende-tools--browse-json-bytes record))
                           (room (- bytes size)))
                      (cond ((and context-cost (<= context-cost room))
                             (cons (append record context) (+ size context-cost)))
                            ((<= fallback-cost room)
                             (cons (if fallback (append record fallback) record) (+ size fallback-cost)))))))
          (ende-tools--fit-window 1 (min width bytes) #'build #'identity))))))

(defun ende-tools--search-regexp (arguments)
  "Normalize one search form from ARGUMENTS into an Emacs regexp."
  (let* ((forms '("query" "patterns" "regexp"))
         (keys (mapcar #'ende-tools--property-name
                       (ende-tools--object-keys arguments)))
         (present (cl-remove-if-not (lambda (name) (member name keys)) forms)))
    (unless (= (length present) 1)
      (error "search_project requires exactly one of query, patterns, or regexp"))
    (pcase (car present)
      ("query"
       (regexp-quote (ende-tools--required-string arguments "query")))
      ("patterns"
       (let* ((raw (ende-tools--argument arguments "patterns"))
              (patterns (ende-tools--sequence raw)))
         (unless (and (vectorp raw) (not (stringp raw))
                      patterns
                      (cl-every (lambda (pattern)
                                  (and (stringp pattern)
                                       (not (string-empty-p pattern))))
                                patterns))
           (error "patterns must be a non-empty array of non-empty strings"))
         (regexp-opt patterns)))
      ("regexp"
       (ende-tools--required-string arguments "regexp")))))

(defun ende-tools--search-arguments (arguments)
  "Copy nested Responses selectors into flat search ARGUMENTS for execution."
  (if (not (member "selector" (mapcar #'ende-tools--property-name
                                     (ende-tools--object-keys arguments))))
      arguments
    (let* ((options '("glob" "context_before" "context_after" "max_results"))
           (forms '("query" "patterns" "regexp"))
           (selector (ende-tools--argument arguments "selector")))
      (ende-tools--assert-properties arguments (cons "selector" options) "search_project")
      (ende-tools--assert-properties selector forms "search selector")
      (let ((copy (ende-tools--json-object selector forms)))
        (dolist (name options)
          (let ((value (ende-tools--argument arguments name)))
            (unless (memq value '(nil :null))
              (puthash name value copy))))
        copy))))

(defun ende-tools--search-project-async (arguments root callback)
  "Search ROOT using provider ARGUMENTS and return results through CALLBACK."
  (ende-tools--run-project-tool
   #'ende-tools--search-project (ende-tools--search-arguments arguments) root callback))

(defun ende-tools--search-group (relative version state)
  "Return the empty wire record for RELATIVE at VERSION with visiting STATE."
  (append (list :path relative :source_kind "file" :source_version version)
          (ende-tools--visit-fields state) (list :matches [])))

(defun ende-tools--search-literal-bytes (literals)
  "Bound wire bytes needed for the start of any one of LITERALS."
  ;; Match the case tables of the temporary source text buffer, not those
  ;; of the caller.  Case folding can match a shorter encoding (e.g. Å/Å).
  (with-temp-buffer
    (let ((equivalents (and case-fold-search (char-table-extra-slot (current-case-table) 2)))
          (widths (make-hash-table :test #'eql)))
      (cl-labels ((payload (ch) (- (ende-tools--browse-json-bytes (char-to-string ch)) 2))
                  (width (ch)
                    (or (gethash ch widths)
                        (let ((n (payload ch)) (other ch))
                          (while (and equivalents (> n 1) (setq other (aref equivalents other)) (/= other ch))
                            (setq n (min n (payload other))))
                          (puthash ch n widths)))))
        (seq-min (mapcar (lambda (s)
                           ;; A newline ends the starting line; interactive
                           ;; space matching need not consume a literal space.
                           (let ((n 0))
                             (dotimes (i (or (string-match-p "[ \n]" s) (length s)))
                               (cl-incf n (width (aref s i))))
                             n))
                         literals))))))

(defun ende-tools--search-hit-floor (arguments regexp before after)
  "Return a lower wire bound per line for REGEXP from search ARGUMENTS.
Account for both snippet forms and both representations of BEFORE/AFTER."
  (let* ((literals (or (ende-tools--argument arguments "patterns")
                       (list (or (ende-tools--argument arguments "query")
                                 (and (equal (regexp-quote regexp) regexp) regexp) ""))))
         (width (ende-tools--search-literal-bytes literals))
         (context (or (> before 0) (> after 0))))
    (cl-flet ((floor-with (suffix)
                (min (+ width (ende-tools--browse-json-bytes (append '(:line 1 :char_offset 0 :match "") suffix)))
                     (ende-tools--browse-json-bytes
                      (append '(:line 1 :char_offset 0 :match "x" :partial_line t :snippet_offset 0) suffix)))))
      (let* ((actual (+ (if context width 0) (floor-with (and context '(:context "")))))
             (fallback (if context (floor-with '(:context_truncated t)) actual)))
        (lambda (line)
          ;; Later lines need at least as many digits and preceding JSON \n's.
          (+ (1- (length (number-to-string line)))
             (min fallback (+ actual (* 2 (min before (1- line)))))))))))

(defun ende-tools--search-project (arguments root)
  "Search allowed project files on disk with an Emacs regexp."
  (let* ((limit (ende-tools--browse-byte-limit "search_project"))
         (regexp (ende-tools--search-regexp arguments))
         (ende-tools--project-context
          (or ende-tools--project-context
              (ende-tools--prepare-project-context arguments root)))
         (context-before
          (ende-tools--bounded-integer
           arguments "context_before" 0
           ende-tools-max-search-context-lines 0))
         (context-after
          (ende-tools--bounded-integer
           arguments "context_after" 0
           ende-tools-max-search-context-lines 0))
         (maximum (ende-tools--bounded-integer
                   arguments "max_results" (min 30 ende-tools-max-search-results)
                   ende-tools-max-search-results))
         ;; A giant hit must leave space for other matching lines.
         (per-hit (max 128 (/ limit 4)))
         (remaining (- limit
                       (ende-tools--browse-response-bytes
                        'search_project (list :files [] :files_inspected 0 :truncated t))))
         (hit-floor (ende-tools--search-hit-floor arguments regexp context-before context-after))
         (min-hit (funcall hit-floor 1))
         ;; A one-character path is the shortest possible.  Never publish
         ;; the sizing token: only the attributes of the checked read count.
         (sizing-version (secure-hash ende-tools--disk-version-hash ""))
         (decide (or ende-browse--filename-decider (ende-tools--search-filename-decider ende-tools--project-context)))
         ;; true/true is the shortest possible shell.  An excluded visit
         ;; must not affect the decision to start traversal.
         (min-group (+ min-hit (ende-tools--browse-json-bytes
                                (ende-tools--search-group "a" sizing-version 'modified))))
         (count 0) (inspected 0) (next-digit 10) files omitted)
    ;; Validate the regexp before opening project files.
    (string-match-p regexp "")
    (cl-labels
        ((scan (source file match-room)
           ;; MATCH-ROOM already excludes this group's shell and file separator.
           ;; Commit that space only if the file actually contributes a match.
           (let (matches)
             (unless
                 (ende-tools--map-matching-lines
                  source regexp
                  (lambda (attributes line bol eol start end)
                    (let* ((room (- match-room (if matches 1 0)))
                           (fit (and (>= room (funcall hit-floor line))
                                     (ende-tools--search-record line bol eol start end context-before context-after
                                                                (min per-hit room)))))
                      (if (null fit) (setq omitted t)
                        (unless matches (plist-put file :source_version (ende-tools--disk-version attributes)))
                        (push (car fit) matches) (cl-incf count)
                        (setq match-room (- room (cdr fit))))
                      (and (< count maximum)
                           (>= (- match-room (if matches 1 0)) (funcall hit-floor (1+ line)))))))
               (setq omitted t))
             (when matches
               (setq remaining match-room)
               (plist-put file :matches (vconcat (nreverse matches)))
               (push file files))
             t))
         (visit (source)
           (let* ((digit (if (= (1+ inspected) next-digit) 1 0)) (comma (if files 1 0))
                  (room (- remaining digit comma)) decision)
             (cond ((or (< room min-group) (>= inspected ende-tools-max-search-files)) nil)
                   ((eq (car (setq decision (funcall decide (plist-get source :path)))) :handled) t)
                   (t (let* ((relative (plist-get source :project-relative))
                             (file (ende-tools--search-group relative sizing-version (cdr decision)))
                             (match-room (- room (ende-tools--browse-json-bytes file))))
                        (if (< match-room min-hit) (setq omitted t) ; A shorter path may still fit.
                          (cl-incf inspected) (cl-decf remaining digit)
                          (when (> digit 0) (setq next-digit (* next-digit 10)))
                          (scan source file match-room))))))))
      ;; The limiting hit may be the last entry in every enumerated directory.
      ;; Stop before stat'ing another entry, not before learning that there is none.
      (let ((complete (and (>= remaining min-group)
                           (ende-tools--map-project-sources ende-tools--project-context #'visit
                                                            (lambda () (>= count maximum))))))
        (list :files (vconcat (nreverse files)) :files_inspected inspected
              ;; At the exact byte boundary only "true" fits, not "false".
              :truncated (or omitted (not complete) (< remaining 1)))))))

;;;; Change sets and writes

(cl-defstruct (ende-change-set (:constructor ende-change-set--create))
  "A validated disk mutation, prepared separately from its commit."
  operation root project-root source-kind path public-path patch-hunks (edit-count 0)
  content absolute-path expected-exists original-content original-bytes
  raw-digest coding-system file-mode identity prepared-coding-system
  strict-path-policy strict-buffer-policy authorization-tools visiting-buffers
  recovery-path stage-path committed-identity prepared-raw-digest state prepared-mode)

(cl-defstruct (ende-tools--reservation (:constructor ende-tools--reservation-create))
  "One operation's shared read or exclusive write reservation."
  shared roots resume)

(defvar ende-tools--mutation-locks (make-hash-table :test #'equal)
  "Editor-owned FIFO of reservations per canonical root.
Only the first writer or the leading group of readers may run.")

(defun ende-tools--mutation-roots-available-p (roots reservation)
  "Whether RESERVATION has no earlier incompatible request on any of ROOTS."
  (cl-every
   (lambda (root)
     (let ((queue (gethash root ende-tools--mutation-locks)))
       (or (null queue) (eq (car queue) reservation)
           (and (ende-tools--reservation-shared reservation)
                (cl-loop for earlier in queue until (eq earlier reservation)
                         always (ende-tools--reservation-shared earlier))))))
   roots))

(defun ende-tools--reserve-mutation-roots (roots reservation &optional resume)
  "Reserve canonical ROOTS together and call RESUME when admitted.
Without RESUME, a synchronous caller must fail rather than block Emacs."
  ;; A validated promotion reuses its reservation.  Never wait for another
  ;; scope while holding one: a writer ahead of us could need both.
  (when (and (ende-tools--reservation-roots reservation)
             (not (cl-subsetp roots (ende-tools--reservation-roots reservation) :test #'equal)))
    (error "Mutation scopes changed after reservation"))
  (let ((ready (ende-tools--mutation-roots-available-p roots reservation)))
    (unless (or ready resume) (error "another Ende operation is using a target scope"))
    ;; Enqueue on every root in the same turn, before calling any user code.
    (dolist (root roots)
      (unless (member root (ende-tools--reservation-roots reservation))
        (push root (ende-tools--reservation-roots reservation))
        (puthash root (nconc (gethash root ende-tools--mutation-locks) (list reservation))
                 ende-tools--mutation-locks)))
    (when resume
      (if ready (funcall resume)
        (setf (ende-tools--reservation-resume reservation) resume)))))

(defun ende-tools--wake-reservations (queue)
  "Schedule newly eligible requests at the front of QUEUE."
  (while queue
    (let* ((next (pop queue)) (resume (ende-tools--reservation-resume next)))
      (unless (ende-tools--reservation-shared next) (setq queue nil))
      (when (and resume (ende-tools--mutation-roots-available-p
                         (ende-tools--reservation-roots next) next))
        ;; Do not reenter the releasing job's transaction or cancellation hook.
        (setf (ende-tools--reservation-resume next) nil)
        (run-at-time 0 nil (lambda ()
                             ;; Cancellation may win after admission but before this turn.
                             (when (ende-tools--reservation-roots next) (funcall resume))))))))

(defun ende-tools--release-mutation-roots (reservation)
  "Release or withdraw RESERVATION and wake any newly eligible requests."
  (let ((roots (ende-tools--reservation-roots reservation)))
    (setf (ende-tools--reservation-roots reservation) nil
          (ende-tools--reservation-resume reservation) nil)
    (dolist (root roots)
      (let ((remaining (delq reservation (gethash root ende-tools--mutation-locks))))
        (if (null remaining) (remhash root ende-tools--mutation-locks)
          (puthash root remaining ende-tools--mutation-locks)
          (ende-tools--wake-reservations remaining))))))

(defun ende-tools--commit-synchronously (mutation)
  "Commit MUTATION immediately or fail without waiting for a busy root."
  (let ((reservation (ende-tools--reservation-create)))
    (ende-tools--reserve-mutation-roots (ende-tools--mutation-roots mutation) reservation)
    (unwind-protect (funcall (ende-tools--mutation-commit mutation))
      (ende-tools--release-mutation-roots reservation))))

(defun ende-tools--file-identity (attributes)
  "Return stable identity and mutable preconditions from file ATTRIBUTES."
  (list (file-attribute-file-identifier attributes)
        (file-attribute-size attributes)
        (file-attribute-modification-time attributes)
        (file-attribute-status-change-time attributes)
        (file-attribute-modes attributes)))

(defun ende-tools--literal-file-bytes (path)
  "Return PATH contents as unibyte data under the caller's filename handlers."
  (let ((read (ende-browse-capture-filename-context #'insert-file-contents-literally)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (funcall read path)
      (buffer-string))))

(defun ende-tools--decode-file-bytes (bytes)
  "Return decoded file BYTES and their detected coding system."
  (let* ((last-coding-system-used nil)
         (content (decode-coding-string bytes 'undecided)))
    (list :content (substring-no-properties content)
          :coding-system (or last-coding-system-used 'utf-8-unix))))

(defun ende-tools--snapshot-public-digest (snapshot)
  "Return the file_info digest of SNAPSHOT using its captured coding system."
  (with-temp-buffer
    (insert (plist-get snapshot :content))
    (setq buffer-file-coding-system (plist-get snapshot :coding-system))
    (ende-tools--source-digest)))

(defun ende-tools--read-stable-file (path attributes &optional inspect)
  "Return PATH's raw digest and identity, checking against ATTRIBUTES.
If supplied, call INSPECT on the bytes between reads and include its fields."
  (let* ((before-identity (ende-tools--file-identity attributes))
         (bytes (ende-tools--literal-file-bytes path))
         (fields (and inspect (funcall inspect bytes)))
         (after (file-attributes path))
         (after-bytes (ende-tools--literal-file-bytes path)))
    (unless (and after
                 (equal before-identity (ende-tools--file-identity after))
                 (string= bytes after-bytes))
      (error "source changed while preparing mutation: %s" path))
    (append fields
            (list :raw-digest (secure-hash 'sha256 bytes)
                  :identity before-identity))))

(defun ende-tools--capture-file-bytes (path &optional retained-bytes decode)
  "Capture PATH's bytes, raw digest, mode and identity consistently.
Count RETAINED-BYTES toward the prepared-data limit.  If supplied,
call DECODE on the bytes between reads and include its snapshot fields."
  (when (file-symlink-p path)
    (error "final-component symlinks are not allowed: %s" path))
  (unless (and (file-regular-p path) (file-readable-p path))
    (error "mutation source is not a readable regular file: %s" path))
  (let* ((attributes (file-attributes path))
         (size (file-attribute-size attributes))
         (retained (or retained-bytes 0)))
    (when (and ende-project-max-file-bytes (> size ende-project-max-file-bytes))
      (error "project file is larger than the tool limit: %s" path))
    (ende-tools--assert-prepared-bytes (+ retained size))
    (ende-tools--read-stable-file
     path attributes
     (lambda (bytes)
       (ende-tools--assert-prepared-bytes (+ retained (string-bytes bytes)))
       (append (and decode (funcall decode bytes))
               (list :bytes bytes :file-mode (file-modes path)))))))

(defun ende-tools--capture-file (path &optional retained-bytes)
  "Prepare a mutation snapshot of PATH including decoded text and coding.
RETAINED-BYTES is preparation data already held by the rest of the operation."
  (ende-tools--capture-file-bytes path retained-bytes #'ende-tools--decode-file-bytes))

(defun ende-tools--strict-relative-path (path)
  "Validate relative literal mutation PATH and return it unchanged."
  (unless (and (stringp path) (not (string-empty-p path)))
    (error "mutation path must be a non-empty relative string"))
  (when (or (file-name-absolute-p path)
            (file-remote-p path)
            (string-match-p "[[:cntrl:]\\\\]" path))
    (error "mutation path must be local: %s" path))
  (when (cl-some (lambda (component)
                   (or (string-empty-p component)
                       (member component '("." ".."))))
                 (split-string path "/" nil))
    (error "mutation path must not contain empty, . or .. components: %s" path))
  path)

(defun ende-tools--strict-absolute-path (path)
  "Validate absolute local mutation PATH and return it unchanged."
  (unless (and (stringp path) (file-name-absolute-p path)
               (not (file-remote-p path))
               (not (string-match-p "[[:cntrl:]\\\\]" path))
               (not (member ".." (split-string path "/" t)))
               (not (member "." (split-string path "/" t))))
    (error "mutation path must be an absolute local path without . or ..: %s"
           path))
  path)

(defun ende-tools--resolve-mutation-path (path root &optional strict)
  "Resolve PATH through its existing parent, optionally below scope ROOT.
The final component is deliberately not followed through a symlink."
  (unless (and (stringp path) (not (string-empty-p path))
               (not (file-remote-p path))
               (not (string-match-p "[[:cntrl:]\\\\]" path)))
    (error "mutation target must be a non-empty local path"))
  (if (file-name-absolute-p path)
      (when strict (ende-tools--strict-absolute-path path))
    (when strict (ende-tools--strict-relative-path path)))
  (let* ((root (and root (ende-project-normalize-root root)))
         (expanded (expand-file-name path (or root default-directory)))
         (parent (file-name-directory expanded))
         (name (file-name-nondirectory expanded)))
    (when (file-remote-p expanded)
      (error "remote mutation paths are not supported"))
    (unless (file-directory-p parent)
      (error "parent directory does not exist: %s"
             (file-name-directory path)))
    (let* ((canonical-parent (file-truename parent))
           (canonical (expand-file-name name canonical-parent))
           (relative (and root (file-relative-name canonical root))))
      ;; Inspect the link itself before containment helpers can resolve its
      ;; final component.
      (when (file-symlink-p canonical)
        (error "final-component symlinks are not allowed: %s" path))
      (when (and root (not (file-in-directory-p canonical root)))
        (error "path is outside the authorized resource root: %s" path))
      (when (and relative (ende-project--excluded-p relative))
        (error "path is excluded from tool access: %s" path))
      (list :path canonical :relative relative :root root))))

(defun ende-tools--authorized-mutation-target (path project-root tools)
  "Safely resolve PATH and find a scope for the first TOOL.
Every TOOL must independently authorize the canonical target.
Return canonical target and root-relative/public path details."
  (when (and (file-name-absolute-p path)
             (null ende-tools--access-config))
    (error "absolute paths require an explicit file resource grant"))
  (let* ((project-root (ende-project-normalize-root project-root))
         (candidate
          (ende-tools--resolve-mutation-path
           path (unless (file-name-absolute-p path) project-root) t))
         (canonical (plist-get candidate :path))
         (scope-lists
          (mapcar (lambda (tool)
                    (ende-tools--path-scopes-for tool canonical project-root t))
                  tools))
         (scope (caar scope-lists)))
    (unless (and scope (cl-every #'identity scope-lists))
      (error "path is not authorized for %s by this chat's resources: %s"
             (mapconcat #'symbol-name tools ", ") canonical))
    (let* ((resolved (ende-tools--resolve-mutation-path
                      canonical (plist-get scope :root) t)))
      (append resolved
              (list :project-root project-root
                    :public-path (plist-get scope :public-path)
                    :fixed-root (plist-get scope :fixed-root))))))

(defun ende-tools--visiting-buffers-for-path (path)
  "Return every visiting buffer that names PATH, including missing files."
  (cl-remove-if-not
   (lambda (buffer)
     (let ((buffer-path (and (buffer-live-p buffer)
                             (buffer-file-name buffer))))
       (when (and buffer-path (not (file-remote-p buffer-path)))
         (let ((candidate
                (condition-case nil
                    (if (file-exists-p buffer-path)
                        (file-truename buffer-path)
                      (expand-file-name buffer-path))
                  (error nil))))
           (and candidate (file-equal-p candidate path))))))
   (buffer-list)))

(defun ende-tools--modified-buffers (buffers)
  "Return modified live buffers among BUFFERS."
  (cl-remove-if-not
   (lambda (buffer)
     (and (buffer-live-p buffer)
          (with-current-buffer buffer (buffer-modified-p))))
   buffers))

(defun ende-tools--mutation-existing-p (change-set)
  "Return non-nil when CHANGE-SET expects an existing source."
  (eq (ende-change-set-expected-exists change-set) t))

(defun ende-tools--delete-preconditions (path &optional digest)
  "Capture PATH's identity for a standalone Trash move.
With DIGEST `raw', also hash the bytes.  With `public', include both
the raw hash and the decoded file_info digest."
  (ende-project-assert-readable-file path)
  (let ((attributes (file-attributes path)))
    (unless (and attributes (not (file-attribute-type attributes)))
      (error "delete_file target is no longer a regular file: %s" path))
    (if (not digest)
        (list :identity (ende-tools--file-identity attributes))
      (ende-tools--read-stable-file
       path attributes
       (when (eq digest 'public)
         (lambda (bytes)
           (list :public-digest (ende-tools--snapshot-public-digest
                                 (ende-tools--decode-file-bytes bytes)))))))))

(defun ende-tools--elisp-syntax-error (content)
  "Return a structural syntax error in CONTENT, or nil."
  (with-temp-buffer
    (insert content)
    ;; Configure the syntax table without running user or project mode hooks.
    (delay-mode-hooks (emacs-lisp-mode))
    (condition-case err
        (progn
          (check-parens)
          nil)
      (error
       (format "line %d, column %d: %s"
               (line-number-at-pos)
               (1+ (current-column))
               (error-message-string err))))))

(defun ende-tools--validate-elisp-change-set (change-set)
  "Reject structurally invalid proposed Elisp in CHANGE-SET."
  (unless (or (eq (ende-change-set-operation change-set) 'delete)
              (not (string-suffix-p ".el" (ende-change-set-path change-set))))
    (let ((problem
           (ende-tools--elisp-syntax-error
            (ende-change-set-content change-set))))
      (when (and problem
                 (or (not (ende-tools--mutation-existing-p change-set))
                     (not (ende-tools--elisp-syntax-error
                           (ende-change-set-original-content change-set)))))
        (error "Invalid Emacs Lisp in %s:\n%s\n\nMutation rejected. No files were changed."
               (ende-change-set-path change-set)
               problem)))))

(defun ende-tools--mutation-assert-authorized (change-set path)
  "Reauthorize CHANGE-SET's complete operation scope at PATH."
  (let ((tools (ende-change-set-authorization-tools change-set))
        (root (ende-project-normalize-root
               (ende-change-set-root change-set)))
        (project-root (or (ende-change-set-project-root change-set)
                          (ende-change-set-root change-set))))
    (dolist (tool tools)
      (let ((scopes (ende-tools--path-scopes-for
                     tool path project-root t)))
        (unless (and scopes
                     (or (not (eq tool (car tools)))
                         (cl-some
                          (lambda (scope)
                            (equal root
                                   (ende-project-normalize-root
                                    (plist-get scope :root))))
                          scopes)))
          (error "path is no longer authorized for %s: %s" tool path))))))

(defun ende-tools--validate-change-set (change-set)
  "Revalidate target identity, permissions and buffer policy for CHANGE-SET."
  (let* ((root (ende-change-set-root change-set))
         (resolved (ende-tools--resolve-mutation-path
                    (ende-change-set-path change-set) root
                    (ende-change-set-strict-path-policy change-set)))
         (path (plist-get resolved :path))
         (exists (or (file-exists-p path) (file-symlink-p path))))
    (unless (equal path (ende-change-set-absolute-path change-set))
      (error "mutation target resolved differently since preparation: %s"
             (ende-change-set-path change-set)))
    (ende-tools--mutation-assert-authorized change-set path)
    (unless (eq (not (null exists))
		(ende-tools--mutation-existing-p change-set))
      (error (if exists
                 "file appeared after mutation preparation: %s"
               "file disappeared after mutation preparation: %s")
             (ende-change-set-path change-set)))
    (when (ende-tools--mutation-existing-p change-set)
      ;; Patch deletes retain the original bytes for rollback.
      (let ((current (if (and (eq (ende-change-set-operation change-set) 'delete)
                              (not (ende-change-set-original-bytes change-set)))
                         (ende-tools--delete-preconditions
                          path (and (ende-change-set-raw-digest change-set) 'raw))
                       (ende-tools--capture-file-bytes path))))
        (unless (and (equal (plist-get current :identity)
                            (ende-change-set-identity change-set))
                     (equal (plist-get current :raw-digest)
                            (ende-change-set-raw-digest change-set)))
          (error "source changed since mutation preparation: %s"
                 (ende-change-set-path change-set)))))
    (when (ende-change-set-strict-buffer-policy change-set)
      (let ((buffers (ende-tools--visiting-buffers-for-path path)))
        (when (ende-tools--modified-buffers buffers)
          (error "unsaved visiting buffer prevents mutation of %s"
                 (ende-change-set-path change-set)))
        (setf (ende-change-set-visiting-buffers change-set) buffers)))
    path))

(defun ende-tools--validate-change-sets (change-sets)
  "Validate the complete CHANGE-SETS batch before commit."
  (dolist (change-set change-sets)
    (ende-tools--validate-change-set change-set)))

(defun ende-tools--set-snapshot (change-set snapshot)
  "Store file SNAPSHOT preconditions and source details in CHANGE-SET."
  (setf (ende-change-set-original-content change-set)
        (plist-get snapshot :content)
        (ende-change-set-original-bytes change-set) (plist-get snapshot :bytes)
        (ende-change-set-raw-digest change-set)
        (plist-get snapshot :raw-digest)
        (ende-change-set-coding-system change-set)
        (plist-get snapshot :coding-system)
        (ende-change-set-file-mode change-set) (plist-get snapshot :file-mode)
        (ende-change-set-identity change-set) (plist-get snapshot :identity))
  change-set)

(defun ende-tools--change-set-size (change-set)
  "Estimate original and prepared bytes held by CHANGE-SET."
  (+ (string-bytes (or (ende-change-set-original-bytes change-set) ""))
     (string-bytes (or (ende-change-set-content change-set) ""))))

(defun ende-tools--assert-change-set-limits (change-sets)
  "Reject excessive operation count or cumulative prepared data."
  (when (> (length change-sets) ende-tools-max-mutation-operations)
    (error "mutation batch contains too many file operations (maximum %d)"
           ende-tools-max-mutation-operations))
  (let ((total (cl-loop for change-set in change-sets
                        sum (ende-tools--change-set-size change-set))))
    (ende-tools--assert-prepared-bytes total)))

(defun ende-tools--assert-prepared-bytes (total)
  "Reject TOTAL original and prepared bytes above the existing batch budget."
  (when (> total ende-tools-max-prepared-bytes)
    (error "mutation batch exceeds the %d-byte prepared-data limit"
           ende-tools-max-prepared-bytes)))

(defun ende-tools--assert-change-set-targets-unique (change-sets)
  "Reject duplicate canonical paths and hard-link aliases in CHANGE-SETS."
  (let ((paths (make-hash-table :test #'equal))
        (identities (make-hash-table :test #'equal)))
    (dolist (change-set change-sets)
      (let ((path (ende-change-set-absolute-path change-set)))
        (when (gethash path paths)
          (error "mutation batch targets %s more than once"
                 (ende-change-set-path change-set)))
        (puthash path t paths)
        (when (ende-tools--mutation-existing-p change-set)
          (let* ((attributes (file-attributes path))
                 (identity (and attributes
                                (file-attribute-file-identifier attributes))))
            (when (and identity (gethash identity identities))
              (error "mutation batch targets the same existing file through aliases: %s"
                     (ende-change-set-path change-set)))
            (when identity
              (puthash identity t identities))))))))

(defun ende-tools--write-private-bytes (path bytes)
  "Write raw BYTES to existing private PATH without encoding conversion."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (let ((coding-system-for-write 'no-conversion)
          (inhibit-message t))
      (write-region (point-min) (point-max) path nil 'silent))))

(defun ende-tools--write-raw-exclusive (path bytes mode)
  "Exclusively create PATH from uninterpreted BYTES and restore MODE."
  (ende-file-write-new path bytes 'no-conversion mode))

(defun ende-tools--write-change-set-stage (change-set)
  "Create a private, adjacent staged file for existing-file CHANGE-SET."
  (let* ((path (ende-change-set-absolute-path change-set))
         (directory (file-name-directory path))
         (stage (make-temp-file (expand-file-name ".ende-stage-" directory))))
    (unwind-protect
        (progn
          (set-file-modes stage #o600)
          (with-temp-buffer
            (when (eq (ende-change-set-prepared-coding-system change-set)
                      'no-conversion)
              (set-buffer-multibyte nil))
            (insert (ende-change-set-content change-set))
            (let ((coding-system-for-write
                   (or (ende-change-set-prepared-coding-system change-set)
                       (ende-change-set-coding-system change-set)
                       'utf-8-unix))
                  (require-final-newline nil)
                  (inhibit-message t))
              (write-region (point-min) (point-max) stage nil 'silent)))
          (setf (ende-change-set-stage-path change-set) stage
                (ende-change-set-prepared-raw-digest change-set)
                (secure-hash 'sha256 (ende-tools--literal-file-bytes stage))
                (ende-change-set-committed-identity change-set)
                (ende-tools--file-identity (file-attributes stage)))
          stage)
      (unless (equal stage (ende-change-set-stage-path change-set))
        (when (file-exists-p stage)
          (delete-file stage))))))

(defun ende-tools--write-change-set-recovery (change-set)
  "Create restrictive recovery material for existing CHANGE-SET."
  (let* ((path (ende-change-set-absolute-path change-set))
         (recovery (make-temp-file
                    (expand-file-name ".ende-recovery-"
                                      (file-name-directory path)))))
    (unwind-protect
        (progn
          (set-file-modes recovery #o600)
          (ende-tools--write-private-bytes
           recovery (ende-change-set-original-bytes change-set))
          (set-file-modes recovery #o600)
          (setf (ende-change-set-recovery-path change-set) recovery)
          recovery)
      (unless (equal recovery (ende-change-set-recovery-path change-set))
        (when (file-exists-p recovery)
          (delete-file recovery))))))

(defun ende-tools--prepare-change-set-resources (change-sets)
  "Create all private recovery and staging files for CHANGE-SETS."
  (dolist (change-set change-sets)
    (when (ende-tools--mutation-existing-p change-set)
      (ende-tools--write-change-set-recovery change-set)
      (unless (eq (ende-change-set-operation change-set) 'delete)
        (ende-tools--write-change-set-stage change-set)))))

(defun ende-tools--file-current-raw-digest (path)
  "Return PATH's raw digest, or nil when no regular file exists."
  (when (and (file-regular-p path) (not (file-symlink-p path)))
    (secure-hash 'sha256 (ende-tools--literal-file-bytes path))))

(defun ende-tools--file-current-identity (path)
  "Return PATH's stable file identifier if it is a regular non-symlink file."
  (when (and (file-regular-p path) (not (file-symlink-p path)))
    (file-attribute-file-identifier
     (or (file-attributes path) (error "Cannot inspect file identity: %s" path)))))

(defun ende-tools--change-set-result-entry (change-set status)
  "Return a JSON-compatible per-file report for CHANGE-SET and STATUS."
  (list :operation (symbol-name (ende-change-set-operation change-set))
        :path (or (ende-change-set-public-path change-set)
                  (ende-change-set-path change-set))
        :status status))

(defun ende-tools--recovery-error-entry (change-set caught)
  "Return recovery status for CHANGE-SET after rollback condition CAUGHT."
  (append (ende-tools--change-set-result-entry change-set "recovery_needed")
          (list :recovery_error (error-message-string caught))))

(defvar ende-tools--mutation-retained-recovery nil
  "Absolute recovery filenames that must survive this mutation's cleanup.")

(defun ende-tools--rollback-version-p (path digest expected identity)
  "Whether DIGEST and PATH's file ID match EXPECTED and captured IDENTITY."
  (and digest (equal digest expected) (car identity)
       (equal (ende-tools--file-current-identity path) (car identity))))

(defun ende-tools--restore-target (change-set)
  "Inspect and roll back CHANGE-SET's target; return its status or signal."
  (let* ((path (ende-change-set-absolute-path change-set))
         (exists (or (file-exists-p path) (file-symlink-p path)))
         (operation (ende-change-set-operation change-set))
         (digest (and exists (ende-tools--file-current-raw-digest path)))
         (prepared (ende-change-set-prepared-raw-digest change-set))
         (committed (ende-change-set-committed-identity change-set)))
    (cond
     ((memq operation '(create add))
      (cond
       ((not exists) "not_applied")
       ((ende-tools--rollback-version-p path digest prepared committed)
        (let ((delete-by-moving-to-trash nil)) (delete-file path))
        "restored")
       (t "concurrent_change_preserved")))
     ((ende-tools--rollback-version-p path digest (ende-change-set-raw-digest change-set)
                                      (ende-change-set-identity change-set))
      "not_applied")
     ((eq operation 'delete)
      (if exists "concurrent_change_preserved"
        (let ((bytes (ende-tools--literal-file-bytes
                      (ende-change-set-recovery-path change-set))))
          (ende-tools--resolve-mutation-path
           (ende-change-set-path change-set) (ende-change-set-root change-set)
           (ende-change-set-strict-path-policy change-set))
          (ende-tools--write-raw-exclusive path bytes (ende-change-set-file-mode change-set)))
        "restored"))
     ((ende-tools--rollback-version-p path digest prepared committed)
      (let* ((bytes (ende-tools--literal-file-bytes (ende-change-set-recovery-path change-set)))
             (stage (make-temp-file
                     (expand-file-name ".ende-restore-" (file-name-directory path)))))
        (unwind-protect
            (progn
              (set-file-modes stage #o600)
              (ende-tools--write-private-bytes stage bytes)
              (unless (ende-tools--rollback-version-p
                       path (ende-tools--file-current-raw-digest path) prepared committed)
                (error "target changed during rollback"))
              (rename-file stage path t)
              (when-let* ((mode (ende-change-set-file-mode change-set)))
                (set-file-modes path mode))
              "restored")
          (when (file-exists-p stage) (delete-file stage)))))
     (t "concurrent_change_preserved"))))

(defun ende-tools--restore-change-set (change-set)
  "Best-effort rollback for one CHANGE-SET; return its actual-state report."
  (let ((entry (condition-case caught
                   (ende-tools--change-set-result-entry
                    change-set (ende-tools--restore-target change-set))
                 ((error quit) (ende-tools--recovery-error-entry change-set caught)))))
    (if-let* ((recovery (ende-change-set-recovery-path change-set))
              ((member (plist-get entry :status) '("recovery_needed" "concurrent_change_preserved"))))
        (progn
          (push recovery ende-tools--mutation-retained-recovery)
          (append entry (list :recovery_file
                              (file-relative-name recovery (ende-change-set-root change-set)))))
      entry)))

(defun ende-tools--rollback-change-sets (change-sets)
  "Roll back attempted CHANGE-SETS in reverse order and return a report."
  (vconcat
   (mapcar (lambda (change-set)
             (if (memq (ende-change-set-state change-set) '(committing applied))
                 (ende-tools--restore-change-set change-set)
               (ende-tools--change-set-result-entry
                change-set "not_applied")))
           (reverse change-sets))))

(defun ende-tools--commit-change-set (change-set)
  "Apply one fully prepared CHANGE-SET after its final revalidation."
  (let* ((path (ende-tools--validate-change-set change-set))
         (operation (ende-change-set-operation change-set)))
    (setf (ende-change-set-state change-set) 'committing)
    (pcase operation
      ((or 'create 'add)
       (let* ((coding-system
               (or (ende-change-set-prepared-coding-system change-set)
                   (and (eq operation 'create)
                        (ende-change-set-coding-system change-set))
                   'utf-8-unix))
              (coding-system-for-write coding-system))
         (if-let* ((mode (ende-change-set-prepared-mode change-set)))
             (ende-tools--write-raw-exclusive path (ende-change-set-content change-set) mode)
           (ende-tools--write-new-file (ende-change-set-content change-set) path)))
       (setf (ende-change-set-prepared-raw-digest change-set)
             (ende-tools--file-current-raw-digest path)
             (ende-change-set-committed-identity change-set)
             (list (ignore-errors (ende-tools--file-current-identity path)))
             (ende-change-set-state change-set) 'applied))
      ('delete
       (move-file-to-trash path)
       (when (or (file-exists-p path) (file-symlink-p path))
         (error "delete operation did not remove the target: %s"
                (ende-change-set-path change-set)))
       (setf (ende-change-set-state change-set) 'applied))
      (_
       (unless (ende-change-set-stage-path change-set)
         (error "missing staged contents for %s"
                (ende-change-set-path change-set)))
       (when-let* ((mode (ende-change-set-prepared-mode change-set)))
         (set-file-modes (ende-change-set-stage-path change-set) mode 'nofollow))
       (rename-file (ende-change-set-stage-path change-set) path t)
       (setf (ende-change-set-stage-path change-set) nil)
       (when (and (not (ende-change-set-prepared-mode change-set))
                  (ende-change-set-file-mode change-set))
         (set-file-modes path (ende-change-set-file-mode change-set)))
       (setf (ende-change-set-state change-set) 'applied)))))

(defun ende-tools--cleanup-change-set-resources (change-sets keep-recovery)
  "Clean staging resources for CHANGE-SETS, retaining recovery if requested."
  (dolist (change-set change-sets)
    (let ((stage (ende-change-set-stage-path change-set))
          (recovery (ende-change-set-recovery-path change-set)))
      (when (and stage (file-exists-p stage))
        (condition-case nil (delete-file stage) (error nil)))
      (when (and recovery (not (member recovery keep-recovery))
                 (file-exists-p recovery))
        (condition-case nil (delete-file recovery) (error nil))))))

(defun ende-tools--signal-mutation-commit-failure
    (change-sets caught)
  "Roll back CHANGE-SETS and signal a structured failure for CAUGHT."
  (let ((report (ende-tools--rollback-change-sets change-sets)))
    (signal 'ende-tool-mutation-failure
            (list (format "mutation commit failed: %s"
                          (error-message-string caught))
                  report))))

(defun ende-tools--sandbox-sync-warning (result error)
  "Keep committed host RESULT successful while exposing sandbox sync ERROR."
  (if error
      (append result
              (list :sandbox_warning
                    (format "Host changes were committed; the sandbox was retired: %s"
                            error)))
    result))

(defun ende-tools--sandbox-worker-bindings ()
  "Capture the current sandbox's file policy and existing prepared-data limit."
  (mapcar (lambda (variable) (cons variable (symbol-value variable)))
          '(ende-tools--access-config ende-project-excluded-path-patterns
            case-fold-search ende-tools-max-prepared-bytes ende-tools-max-mutation-operations)))

(defun ende-tools--prepare-sandbox (root workspace store)
  "Snapshot authorized files from ROOT into WORKSPACE via STORE in a worker."
  (ende-snapshot-prepare store root (ende-tools--authorized-project-files 'run_sandbox_command root)
                         workspace))

(defun ende-tools--run-snapshot-worker (operation root reservation function arguments bindings done)
  "Run FUNCTION with ARGUMENTS and BINDINGS when ROOT is readable.
OPERATION owns cancellation, including withdrawal of RESERVATION while
queued.  Release before DONE can start the command or resume the container."
  (ende-tools--reserve-mutation-roots
   (list root) reservation
   (lambda ()
     (condition-case caught
         (ende-sandbox--run-worker
          operation 'ende-tools function arguments bindings
          (lambda (value error)
            (ende-tools--release-mutation-roots reservation)
            (funcall done value error)))
       ;; A queued launch no longer has the initiating call's error handler.
       ((error quit) (funcall done nil (error-message-string caught)))))))

(defun ende-tools--sync-sandbox-workspace (workspace syncs)
  "Apply authorized file SYNCS to paused WORKSPACE in a worker."
  (let* ((sandbox (ende-sandbox--create :workspace workspace))
         (baseline (ende-snapshot-baseline workspace))
         (store (car baseline))
         (table (and store (ende-snapshot-table store (cdr baseline)))))
    (pcase-dolist (`(,operation ,source ,relative) syncs)
      (if (eq operation 'delete)
          (ende-sandbox-delete-file sandbox relative)
        (ende-sandbox-sync-file sandbox source relative))
      (when table
        (ende-snapshot-set table relative (ende-snapshot-capture store workspace relative))))
    (when table (ende-snapshot-record workspace store table)))
  t)

(defun ende-tools--sandbox-source-bytes (workspace relative retained-bytes)
  "Read regular RELATIVE from paused WORKSPACE in a worker."
  (let* ((sandbox (ende-sandbox--create :workspace workspace))
         (source (ende-sandbox--workspace-path sandbox relative))
         (size (file-attribute-size (file-attributes source))))
    (ende-tools--assert-prepared-bytes (+ retained-bytes size))
    (let ((bytes (ende-tools--literal-file-bytes source)))
      (ende-tools--assert-prepared-bytes (+ retained-bytes (string-bytes bytes)))
      bytes)))

(defun ende-tools--await-write (roots reservation start fail register)
  "Call START with ROOTS reserved or report an error to FAIL.
REGISTER owns cancellation only while waiting outside a sandbox operation."
  (let (waiting bindings)
    (cl-labels
        ((resume ()
           (condition-case caught
               (if (not waiting) (funcall start)
                 (setq waiting nil)
                 (when register (funcall register nil))
                 (cl-progv (mapcar #'car bindings) (mapcar #'cdr bindings) (funcall start)))
             ((error quit) (funcall fail caught))))
         (cancel ()
           (when waiting
             (setq waiting nil)
             (ignore-errors (funcall register nil))
             (funcall fail "Host mutation cancelled"))))
      (ende-tools--reserve-mutation-roots roots reservation #'resume)
      (when (ende-tools--reservation-resume reservation)
        (setq waiting t
              bindings (append (ende-tools--sandbox-worker-bindings)
                               (mapcar (lambda (var) (cons var (symbol-value var)))
                                       '(ende-tools--access-tool ende-tools--execution-owner
                                         ende-project-max-file-bytes default-directory))))
        (when register (funcall register (ende-worker-main-callback #'cancel)))))))

(defun ende-tools--call-sandbox-mutation (prepare callback &optional reservation)
  "Call PREPARE with the optional sandbox operation and a commit continuation.
Hold RESERVATION through host revalidation, commit and workspace sync, then
deliver the host result to CALLBACK even if only the sync failed."
  (let* ((owner ende-tools--execution-owner) (sandbox (and owner (ende-sandbox-for-owner owner)))
         (register ende-tools--register-cancellation-function)
         (reservation (or reservation (ende-tools--reservation-create)))
         operation host-result committed)
    (cl-labels
        ((finish (_value error)
           (ende-tools--release-mutation-roots reservation)
           (if committed
               (funcall callback (ende-tools--sandbox-sync-warning host-result error) nil)
             (funcall callback nil error)))
         (fail (error)
           (if operation (ende-sandbox--finish-operation operation nil error)
             (finish nil error)))
         (commit (plan)
           (if (not (ende-tools--mutation-p plan))
               ;; No disk change, e.g. an existing directory.
               (progn (setq host-result plan committed t) (fail nil))
             (ende-tools--await-write
              (ende-tools--mutation-roots plan) reservation
              (lambda ()
                (setq host-result (funcall (ende-tools--mutation-commit plan)) committed t)
                (if (not operation) (finish nil nil)
                  (ende-tools--sync-change-sets-to-sandbox
                   operation (ende-tools--mutation-changes plan)
                   (lambda (value error) (ende-sandbox--complete-operation operation value error)))))
              #'fail (unless operation register))))
         (start (op)
           (setq operation op)
           (condition-case caught (funcall prepare op #'commit)
             ((error quit) (fail caught)))))
      (if sandbox (ende-sandbox--operate sandbox #'finish register #'start)
        (start nil)))))

(defun ende-tools--sync-change-sets-to-sandbox (operation change-sets callback)
  "Mirror committed CHANGE-SETS under OPERATION, then call CALLBACK."
  (condition-case caught
      (let ((sandbox (ende-sandbox--operation-sandbox operation))
            (bindings (ende-tools--sandbox-worker-bindings))
            (syncs
             (delq nil
                   (mapcar
                    (lambda (change-set)
                      (when-let* ((scope
                                   (ende-tools--path-scope-for
                                    'run_sandbox_command
                                    (ende-change-set-absolute-path change-set)
                                    (ende-change-set-project-root change-set) t t)))
                        (list (ende-change-set-operation change-set)
                              (ende-change-set-absolute-path change-set)
                              (plist-get scope :relative))))
                    change-sets))))
        (if (null syncs)
            (funcall callback nil nil)
          (ende-sandbox--quiesce
           operation
           (lambda (operation done)
             (ende-sandbox--run-worker
              operation 'ende-tools #'ende-tools--sync-sandbox-workspace
              (list (ende-sandbox-workspace sandbox) syncs) bindings done))
           callback)))
    ((error quit) (funcall callback nil (error-message-string caught)))))

(defun ende-tools--plan-mutation (change-sets commit)
  "Collect all target scopes before scheduling COMMIT of CHANGE-SETS."
  (let (roots)
    (dolist (change-set change-sets)
      (dolist (root (list (ende-change-set-project-root change-set)
                          (ende-change-set-root change-set)))
        (when root (cl-pushnew root roots :test #'equal))))
    (ende-tools--mutation-create :roots (mapcar #'ende-project-normalize-root roots)
                                 :changes change-sets :commit commit)))

(defun ende-tools--commit-change-sets (change-sets)
  "Validate and commit reserved CHANGE-SETS with best-effort reverse rollback."
  (unless change-sets
    (error "mutation batch must contain at least one operation"))
  (ende-tools--assert-change-set-limits change-sets)
  (ende-tools--assert-change-set-targets-unique change-sets)
  (ende-tools--validate-change-sets change-sets)
  (dolist (change-set change-sets)
    (ende-tools--validate-elisp-change-set change-set))
  (let ((ende-tools--mutation-retained-recovery nil))
    (unwind-protect
        (progn
          (ende-tools--prepare-change-set-resources change-sets)
          (ende-tools--validate-change-sets change-sets)
          (condition-case caught
              (progn
                (dolist (change-set change-sets)
                  (ende-tools--commit-change-set change-set))
                (mapcar (lambda (change-set)
                          (ende-tools--change-set-result-entry change-set "applied"))
                        change-sets))
            ((error quit)
             (ende-tools--signal-mutation-commit-failure change-sets caught))))
      (ende-tools--cleanup-change-set-resources
       change-sets ende-tools--mutation-retained-recovery))))

(defun ende-tools--apply-batch (change-sets result)
  "Plan a batch of CHANGE-SETS and pass committed entries to RESULT."
  (ende-tools--plan-mutation
   change-sets (lambda () (funcall result (ende-tools--commit-change-sets change-sets)))))

(defun ende-tools--sequence (value)
  "Return VALUE as a list when it is a JSON array or Lisp sequence."
  (cond
   ((and (vectorp value) (not (stringp value))) (append value nil))
   ((listp value) value)
   (t nil)))

(defun ende-tools--object-keys (object)
  "Return property names from JSON OBJECT, alist, or plist."
  (cond
   ((hash-table-p object)
    (let (keys)
      (maphash (lambda (key _value) (push key keys)) object)
      keys))
   ((and (listp object) (cl-every #'consp object))
    (mapcar #'car object))
   ((and (listp object) (zerop (% (length object) 2)))
    (cl-loop for (key _value) on object by #'cddr collect key))
   (t
    (error "tool argument must be an object"))))

(defun ende-tools--property-name (key)
  "Return KEY as a string property name."
  (cond
   ((stringp key) key)
   ((keywordp key) (substring (symbol-name key) 1))
   ((symbolp key) (symbol-name key))
   (t (format "%s" key))))

(defun ende-tools--assert-properties (object allowed context)
  "Signal when OBJECT has a property outside ALLOWED for CONTEXT."
  (dolist (key (ende-tools--object-keys object))
    (let ((name (ende-tools--property-name key)))
      (unless (member name allowed)
        (error "%s has unknown property %s" context name)))))

(defun ende-tools--json-object (object properties)
  "Copy PROPERTIES from OBJECT into a JSON-compatible hash table."
  (let ((keys (mapcar #'ende-tools--property-name
                      (ende-tools--object-keys object)))
        (copy (make-hash-table :test #'equal)))
    (dolist (name properties)
      (when (member name keys)
        (puthash name (ende-tools--argument object name) copy)))
    copy))

(defun ende-tools--anchor-edits (raw-edits)
  "Validate and copy RAW-EDITS into a vector of JSON-compatible objects."
  (let ((edits (ende-tools--sequence raw-edits)))
    (unless edits
      (error "edit_file requires a non-empty edits array"))
    (when (> (length edits) ende-tools-max-edits)
      (error "edit_file contains too many edits"))
    (vconcat
     (mapcar (lambda (edit)
               (let ((keys (mapcar #'ende-tools--property-name
                                   (ende-tools--object-keys edit))))
                 (ende-tools--assert-properties
                  edit '("anchor" "position" "text" "occurrence" "all")
                  "edit item")
                 (when (and (member "all" keys)
                            (not (eq (ende-tools--argument edit "all") t)))
                   (error "edit item property all must be true when present"))
                 (when (and (member "occurrence" keys)
                            (member "all" keys))
                   (error "edit item cannot specify both occurrence and all"))
                 (ende-tools--json-object
                  edit '("anchor" "position" "text" "occurrence" "all"))))
             edits))))

(defun ende-tools--normalize-anchor-edits (raw-edits source)
  "Resolve RAW-EDITS against SOURCE into replacements in application order."
  (let* ((parsed (ende-edit-parse-tool-replacements
                  raw-edits source ende-tools-max-edits))
         (failures (plist-get parsed :errors)))
    (when failures
      (error "edit_file failed validation: %s"
             (ende-edit-format-failures failures)))
    (mapcar (lambda (edit)
              (let ((start (plist-get edit :start))
                    (end (plist-get edit :end)))
                (list :index (plist-get edit :index)
                      :start start
                      :end end
                      :expected (substring-no-properties source start end)
                      :replacement (plist-get edit :text))))
            (plist-get parsed :edits))))

(defun ende-tools--change-set-result (change-set)
  "Return a JSON-compatible summary of the applied CHANGE-SET."
  (let* ((operation (or (ende-change-set-operation change-set) 'edit))
         (result (list :operation (symbol-name operation)
                       :status "applied"
                       :source_kind (ende-change-set-source-kind change-set)
                       :path (ende-change-set-path change-set))))
    (when (eq operation 'edit)
      (setq result
            (append result
                    (list :edit_count (ende-change-set-edit-count change-set)))))
    result))

(defun ende-tools--prepare-edit-file (arguments root)
  "Prepare a disk change set from edit_file ARGUMENTS under ROOT."
  (ende-tools--assert-properties arguments '("path" "edits") "edit_file")
  (let* ((path (ende-tools--required-string arguments "path"))
         (anchor-edits (ende-tools--anchor-edits
                        (ende-tools--argument arguments "edits")))
         (source (ende-tools--resolve-disk-source
                  (list (cons "path" path)) root))
         (absolute-path (plist-get source :path))
         (snapshot (ende-tools--capture-file absolute-path))
         (content (plist-get snapshot :content))
         (edits (ende-tools--normalize-anchor-edits anchor-edits content))
         (_limit
          (ende-tools--assert-prepared-bytes
           (+ (string-bytes (plist-get snapshot :bytes))
              (string-bytes content)
              (cl-loop for edit in edits
                       sum (- (string-bytes (plist-get edit :replacement))
                              (string-bytes (plist-get edit :expected)))))))
         (result-content
          (with-temp-buffer
            (insert content)
            (ende-tools--apply-edits-in-buffer edits)
            (buffer-substring-no-properties (point-min) (point-max))))
         (change-set
          (ende-change-set--create
           :operation 'edit
           :root (plist-get source :root)
           :project-root root
           :source-kind "file"
           :path (plist-get source :public-path)
           :public-path (plist-get source :public-path)
           :absolute-path absolute-path
           :expected-exists t
           :edit-count (length edits)
           :content result-content
           :authorization-tools '(edit_file))))
    (ende-tools--set-snapshot change-set snapshot)))

(defun ende-tools--edit-file (arguments root)
  "Plan validated anchor edits to an authorized file on disk."
  (ende-tools--apply-change-set-object
   (ende-tools--prepare-edit-file arguments root)))

(defun ende-tools--assert-new-file-path (path root)
  "Signal if PATH already names a filesystem entry."
  (when (or (file-exists-p path) (file-symlink-p path))
    (error "file already exists; use edit_file to modify it: %s"
           (file-relative-name path root)))
  path)

(defun ende-tools--write-new-file (content path &optional coding-system)
  "Write CONTENT to new PATH, failing if the filesystem entry exists."
  (ende-file-write-new path content (or coding-system coding-system-for-write)))

(defun ende-tools--create-file (arguments root)
  "Plan a new authorized file when the chat permits it."
  (ende-tools--assert-properties arguments '("path" "content") "create_file")
  (let* ((path (ende-tools--required-string arguments "path"))
         (content (ende-tools--argument arguments "content")))
    (unless (stringp content)
      (error "tool argument content must be a string"))
    (let* ((target (ende-tools--authorized-mutation-target
                    path root '(create_file)))
           (canonical (plist-get target :path))
           (scope-root (plist-get target :root))
           (public-path (plist-get target :public-path)))
      (ende-tools--assert-new-file-path canonical scope-root)
      (ende-tools--apply-change-set-object
       (ende-change-set--create
        :operation 'create
        :root scope-root :project-root root
        :source-kind "file"
        :path public-path :public-path public-path
        :absolute-path canonical :strict-path-policy t
        :authorization-tools '(create_file)
        :content content)))))

(defun ende-tools--directory-plan (path root)
  "Return (TARGET . MISSING) for creating directory PATH from ROOT.
Resolve the existing prefix and list missing directories parent first."
  (if (file-name-absolute-p path)
      (progn
        (unless ende-tools--access-config
          (error "absolute paths require an explicit file resource grant"))
        (ende-tools--strict-absolute-path path))
    (ende-tools--strict-relative-path (directory-file-name path)))
  (let ((directory (directory-file-name (expand-file-name path root)))
        (remaining ende-tools-max-mutation-operations)
        names missing)
    (when (file-remote-p directory)
      (error "remote mutation paths are not supported"))
    (when (file-symlink-p directory)
      (error "final-component symlinks are not allowed: %s" path))
    (while (not (file-directory-p directory))
      (when (or (file-exists-p directory) (file-symlink-p directory))
        (error "not a directory: %s" directory))
      (when (< (cl-decf remaining) 0)
        (error "too many directories to create (maximum %d)" ende-tools-max-mutation-operations))
      (push (file-name-nondirectory directory) names)
      (setq directory (directory-file-name
                       (or (file-name-parent-directory directory)
                           (error "no existing directory for %s" path)))))
    (setq directory (directory-file-name (file-truename directory)))
    (dolist (name names)
      (setq directory (file-name-concat directory name))
      (push directory missing))
    (cons directory (nreverse missing))))

(defun ende-tools--create-directory (arguments root)
  "Plan creation of an authorized directory and all missing parents from ROOT."
  (ende-tools--assert-properties arguments '("path") "create_directory")
  (pcase-let* ((path (ende-tools--required-string arguments "path"))
               (`(,target . ,missing) (ende-tools--directory-plan path root))
               (context (ende-tools--prepare-path-context 'create_directory root))
               (roots (list root))
               (scope nil))
    (dolist (directory (or missing (list target)))
      (unless (or (file-name-absolute-p path)
                  (and (ende-project--contains-p directory root (plist-get context :ignore-case))
                       (not (ende-project--excluded-p (ende-project--relative-name directory root)))))
        (error "relative path is outside or excluded from the project: %s" path))
      (setq scope (car (ende-tools--matching-path-scopes context directory t t)))
      (unless scope
        (error "path is not authorized for create_directory by this chat's resources: %s" directory))
      (cl-pushnew (plist-get scope :root) roots :test #'equal))
    (let ((result (list :operation "create" :status (if missing "applied" "already_exists")
                        :source_kind "directory" :path (plist-get scope :public-path))))
      (if (not missing) result
        (ende-tools--mutation-create
         :roots (mapcar #'ende-project-normalize-root roots) :commit
         (lambda ()
           ;; A recursive mkdir could create an unplanned parent or follow a replaced one.
           (dolist (directory missing)
             (unless (equal directory (file-truename directory))
               (error "directory resolved differently since preparation: %s" directory))
             (make-directory directory))
           result))))))

(defun ende-tools--apply-edits-in-buffer (edits)
  "Apply normalized EDITS in the current buffer.
EDITS must be in application order from `ende-tools--normalize-anchor-edits'."
  (dolist (edit edits)
    (let* ((start (+ (point-min) (plist-get edit :start)))
           (end (+ (point-min) (plist-get edit :end)))
           (expected (plist-get edit :expected))
           (replacement (plist-get edit :replacement)))
      (unless (string= expected
                       (buffer-substring-no-properties start end))
        (error "source changed while applying edit %d"
               (1+ (plist-get edit :index))))
      (goto-char start)
      (delete-region start end)
      (insert replacement)))
  t)

(defun ende-tools--apply-create-change-set-object (change-set)
  "Plan new-file CHANGE-SET without replacing an existing filesystem entry."
  (let* ((root (ende-change-set-root change-set))
         (project-root (or (ende-change-set-project-root change-set) root))
         (target (ende-tools--authorized-mutation-target
                  (ende-change-set-public-path change-set) project-root
                  (ende-change-set-authorization-tools change-set)))
         (path (plist-get target :path)))
    (ende-tools--assert-new-file-path path root)
    (setf (ende-change-set-absolute-path change-set) path
          (ende-change-set-path change-set) (plist-get target :public-path)
          (ende-change-set-expected-exists change-set) nil)
    (ende-tools--apply-batch (list change-set)
                             (lambda (_) (ende-tools--change-set-result change-set)))))

(defun ende-tools--apply-change-set-object (change-set)
  "Plan CHANGE-SET through its operation-specific validation path."
  (if (eq (ende-change-set-operation change-set) 'create)
      (ende-tools--apply-create-change-set-object change-set)
    (ende-tools--apply-edit-change-set-object change-set)))

(defun ende-tools--apply-edit-change-set-object (change-set)
  "Plan a disk-file CHANGE-SET that revalidates its source upon commit."
  (setf (ende-change-set-expected-exists change-set) t)
  (ende-tools--apply-batch (list change-set)
                           (lambda (_) (ende-tools--edit-result change-set))))

(defun ende-tools--edit-result (change-set)
  "Report CHANGE-SET and any visiting buffer left stale by the commit."
  (let* ((visitor (ende-tools--first-visiting-buffer (ende-change-set-absolute-path change-set)))
         (modified (and visitor (buffer-modified-p visitor))))
    (append (ende-tools--change-set-result change-set)
            (list :applied_edits (ende-change-set-edit-count change-set)
                  :write_target "disk_file"
                  :visiting_buffer (and visitor t)
                  :visiting_buffer_modified modified
                  :visiting_buffer_warning
                  (cond (modified
                         (concat "The visiting buffer was left unchanged. "
                                 "It has unsaved changes; saving that old "
                                 "buffer later could overwrite this disk edit."))
                        (visitor
                         (concat "The visiting buffer was left unchanged and "
                                 "may not reflect this disk edit.")))))))

(defun ende-tools--delete-file (arguments root)
  "Plan a Trash move for an authorized file without touching visiting buffers."
  (ende-tools--assert-properties
   arguments '("path" "expected_digest") "delete_file")
  (let* ((path (ende-tools--required-string arguments "path"))
         (keys (mapcar #'ende-tools--property-name
                       (ende-tools--object-keys arguments)))
         (expected (ende-tools--argument arguments "expected_digest")))
    (when (and (member "expected_digest" keys)
               (not (and (stringp expected)
                         (string-match-p "\\`[[:xdigit:]]\\{64\\}\\'"
                                         expected))))
      (error "expected_digest must be a SHA-256 hex digest"))
    (let* ((resolved (ende-tools--authorized-mutation-target
                      path root '(delete_file)))
           (absolute (plist-get resolved :path))
           (scope-root (plist-get resolved :root))
           (public-path (plist-get resolved :public-path)))
      ;; This deliberately authorizes the unresolved final component: the
      ;; resolver has already canonicalized its parent and rejected symlinks.
      (ende-tools--assert-path-authorized-for
       'delete_file absolute root t)
      (unless (or (file-exists-p absolute) (file-symlink-p absolute))
        (error "file does not exist: %s" public-path))
      (unless (file-regular-p absolute)
        (error "delete_file only removes regular files: %s" public-path))
      (let* ((snapshot (ende-tools--delete-preconditions absolute (and expected 'public)))
             (change-set
              (ende-change-set--create
               :operation 'delete :root scope-root :project-root root
               :source-kind "file"
               :path public-path :public-path public-path
               :absolute-path absolute :expected-exists t
               :strict-path-policy t :strict-buffer-policy t
               :authorization-tools '(delete_file))))
        (when (and expected (not (string-equal expected (plist-get snapshot :public-digest))))
          (error "expected_digest does not match the current file: %s" public-path))
        (ende-tools--set-snapshot change-set snapshot)
        ;; A single Trash move needs no staging or batch rollback copy.
        (ende-tools--plan-mutation
         (list change-set)
         (lambda ()
           (ende-tools--commit-change-set change-set)
           (let* ((buffers (ende-change-set-visiting-buffers change-set))
                  (present (and buffers t)))
             (list :operation "delete" :path public-path :status "applied"
                   :visiting_buffer present
                   :visiting_buffer_count (length buffers)
                   :visiting_buffer_warning
                   (and present
                        (concat "Clean visiting buffers were left unchanged. "
                                "Saving one later could recreate the deleted file."))))))))))

(defun ende-tools--patch-change-set (operation root)
  "Create an unprepared change set for parsed patch OPERATION in ROOT."
  (let ((kind (plist-get operation :operation)))
    (ende-change-set--create
     :operation kind :root root :source-kind "file"
     :path (plist-get operation :path)
     :expected-exists (not (eq kind 'add))
     :strict-path-policy t :strict-buffer-policy t
     :authorization-tools '(apply_patch)
     :patch-hunks (plist-get operation :hunks)
     :content (plist-get operation :content)
     :prepared-coding-system (and (eq kind 'add) 'utf-8-unix))))

(defun ende-tools--authorize-change-set-targets (change-sets root)
  "Resolve all CHANGE-SETS targets and authorize every scope before reads."
  (dolist (change-set change-sets)
    (let* ((tools (ende-change-set-authorization-tools change-set))
           (resolved (ende-tools--authorized-mutation-target
                      (ende-change-set-path change-set) root tools)))
      (setf (ende-change-set-root change-set) (plist-get resolved :root)
            (ende-change-set-project-root change-set) root
            (ende-change-set-absolute-path change-set)
            (plist-get resolved :path)
            (ende-change-set-path change-set) (plist-get resolved :public-path)
            (ende-change-set-public-path change-set)
            (plist-get resolved :public-path))))
  (ende-tools--assert-change-set-targets-unique change-sets))

(defun ende-tools--prepare-patch-change-sets (change-sets)
  "Read sources and compute every result for pre-authorized CHANGE-SETS."
  (ende-tools--assert-change-set-limits change-sets)
  (let ((total (cl-loop for change-set in change-sets
                        sum (ende-tools--change-set-size change-set))))
    (dolist (change-set change-sets)
      (let ((path (ende-change-set-absolute-path change-set))
            (retained (- total (ende-tools--change-set-size change-set))))
        (if (ende-tools--mutation-existing-p change-set)
            (progn
              (unless (or (file-exists-p path) (file-symlink-p path))
                (error "patch source does not exist: %s"
                       (ende-change-set-path change-set)))
              (unless (file-regular-p path)
                (error "patch operation requires a regular file: %s"
                       (ende-change-set-path change-set)))
              (let* ((snapshot (ende-tools--capture-file path retained))
                     (buffers (ende-tools--visiting-buffers-for-path path)))
                (when (ende-tools--modified-buffers buffers)
                  (error "unsaved visiting buffer prevents patching %s"
                         (ende-change-set-path change-set)))
                (when (string-match-p "\0" (plist-get snapshot :content))
                  (error "binary file cannot be patched as text: %s"
                         (ende-change-set-path change-set)))
                (ende-tools--set-snapshot change-set snapshot)
                (setf (ende-change-set-visiting-buffers change-set) buffers)
                (when (eq (ende-change-set-operation change-set) 'update)
                  (setf (ende-change-set-content change-set)
                        (ende-patch-apply-update
                         (plist-get snapshot :content)
                         (ende-change-set-patch-hunks change-set))
                        (ende-change-set-patch-hunks change-set) nil
                        (ende-change-set-prepared-coding-system change-set)
                        (plist-get snapshot :coding-system)))))
          (when (or (file-exists-p path) (file-symlink-p path))
            (error "cannot add over an existing filesystem entry: %s"
                   (ende-change-set-path change-set))))
        (setq total (+ retained (ende-tools--change-set-size change-set)))
        (ende-tools--assert-prepared-bytes total))))
  change-sets)

(defun ende-tools--patch-result-entry (change-set)
  "Return successful operation and buffer-warning details for CHANGE-SET."
  (let* ((buffers (ende-change-set-visiting-buffers change-set))
         (present (and buffers t))
         (operation (ende-change-set-operation change-set))
         (warning
          (and present
               (if (eq operation 'delete)
                   (concat "Clean visiting buffers were left unchanged. "
                           "Saving one later could recreate the deleted file.")
                 (concat "The visiting buffer was left unchanged and may be "
                         "stale relative to this patch.")))))
    (append (ende-tools--change-set-result-entry change-set "applied")
            (list :visiting_buffer present
                  :visiting_buffer_count (length buffers)
                  :visiting_buffer_warning warning))))

(defun ende-tools--apply-patch (arguments root)
  "Plan one fully parsed, authorized patch as a single mutation batch."
  (ende-tools--assert-properties arguments '("patch") "apply_patch")
  (let* ((patch (ende-tools--required-string arguments "patch"))
         ;; Parsing the complete language precedes all path and filesystem work.
         (change-sets (mapcar (lambda (operation)
                                (ende-tools--patch-change-set operation root))
                              (ende-patch-parse patch))))
    (ende-tools--authorize-change-set-targets change-sets root)
    (ende-tools--prepare-patch-change-sets change-sets)
    (ende-tools--apply-batch
     change-sets (lambda (_) (list :files (vconcat (mapcar #'ende-tools--patch-result-entry change-sets)))))))

(defun ende-tools--web-byte-limit (arguments)
  "Return the complete serialized budget for web ARGUMENTS in this round."
  (let ((default (pcase (ende-tools--argument arguments "action")
                   ((or "info" "outline") 1024) ("read" 4096) (_ 2048))))
    (min (ende-tools--browse-byte-limit "web_fetch")
         (ende-tools--bounded-integer arguments "max_bytes" default ende-web-round-bytes 256))))

(defun ende-tools--web-request (arguments)
  "Validate document selection and budgets before DNS or cache access."
  (let* ((selector (ende-tools--argument arguments "selector"))
         (target (or selector arguments))
         (url (ende-tools--argument target "url"))
         (ref (ende-tools--argument target "ref"))
         (refresh (ende-tools--argument arguments "refresh"))
         (action (or (ende-tools--argument arguments "action")
                     (if (ende-tools--argument arguments "query") "find" "open")))
         (matching (member action '("find" "search")))
         (extract (or (ende-tools--argument arguments "extract") "auto"))
         (positions '("start_line" "char_offset" "line_count" "start_byte" "byte_count" "section"))
         (view (or (ende-tools--argument arguments "view") "text"))
         (options (pcase action
                    ("info" nil)
                    ("open" '("max_chars"))
                    ("read" (cons "max_chars" positions))
                    ((or "outline" "links" "search") '("query" "start_index" "max_results"))
                    ("find" '("query" "start_index" "max_results" "extract"))
                    ("follow" '("link"))
                    (_ (error "Unknown web_fetch action")))))
    (when selector (ende-tools--assert-properties selector '("url" "ref") "web selector"))
    (ende-tools--assert-properties
     arguments (append (if selector '("selector") '("url" "ref"))
                       '("action" "max_bytes" "refresh" "view") options) "web_fetch")
    (unless (member view '("text" "raw")) (error "Expected text or raw document view"))
    (unless (member extract '("auto" "match" "line" "sentence" "paragraph" "row" "code" "section"))
      (error "Unknown extraction unit"))
    (when (and (equal action "follow") (not (and ref (ende-tools--argument arguments "link"))))
      (error "follow requires ref and link"))
    (unless (and (not (and url ref)) (stringp (or url ref)) (not (string-empty-p (or url ref))))
      (error "Specify exactly one nonempty url or ref"))
    (unless (and (memq refresh '(nil t :false :json-false)) (not (and ref (eq refresh t))))
      (error "refresh must be a boolean and requires a URL"))
    (when (and (ende-tools--argument arguments "start_byte")
               (or (ende-tools--argument arguments "start_line") (ende-tools--argument arguments "char_offset")))
      (error "Use start_byte or line coordinates, not both"))
    (let ((request (list :action action :url url :ref ref :refresh (eq refresh t) :view view
                         :query (ende-tools--literal-query arguments matching) :extract extract
                         :max_results (ende-tools--bounded-integer arguments "max_results"
                                                                   (if matching 5 10) 50)
                         :max_bytes (ende-tools--web-byte-limit arguments)
                         :max_chars (ende-tools--bounded-integer arguments "max_chars"
                                                                 ende-web-fetch-max-output-chars
                                                                 ende-web-fetch-max-output-chars))))
      (when (equal action "search")
        (let ((words (split-string (plist-get request :query) "[ \t\n\r\f\v\u00a0]+" t)))
          (unless words (error "Search requires at least one keyword"))
          (setq request (plist-put request :terms (cl-delete-duplicates words :test #'string-equal-ignore-case)))))
      (dolist (name (append positions '("start_index" "link")))
        (when (ende-tools--argument arguments name)
          (setq request (plist-put request (intern (concat ":" name))
                                   (ende-tools--bounded-integer
                                    arguments name nil most-positive-fixnum
                                    (if (member name '("char_offset" "start_byte" "start_index")) 0 1))))))
      request)))

(defun ende-tools--web-fetch (arguments _root callback)
  (let ((access-config ende-tools--access-config)
        (access-tool ende-tools--access-tool))
    (ende-web-request
     (ende-tools--web-request arguments)
     (lambda (normalized)
       (let ((ende-tools--access-config access-config)
             (ende-tools--access-tool access-tool))
         (ende-tools--web-url-permission normalized)))
     callback ende-tools--register-cancellation-function ende-tools--web-metrics)))

;;;; Agent activity

(defconst ende-tools--activity-title-limit 120
  "Maximum characters accepted for an agent activity title.")

(defconst ende-tools--activity-status-limit 1000
  "Maximum characters accepted for an agent activity paragraph.")

(defun ende-tools--activity-text (arguments name limit &optional single-line)
  "Validate activity argument NAME in ARGUMENTS, bounded by LIMIT.
SINGLE-LINE disallows control characters, including newlines and tabs.
Return trimmed plain text without text properties."
  (let ((text (ende-tools--required-string arguments name)))
    (when (string-blank-p text)
      (error "%s must not be blank" name))
    (when (> (length text) limit)
      (error "%s exceeds %d characters" name limit))
    (when (and single-line (string-match-p "[[:cntrl:]]" text))
      (error "%s must be a single line without control characters" name))
    (string-trim (substring-no-properties text))))

(defun ende-tools--generate-title (arguments _root)
  "Validate ARGUMENTS and report a title to the originating job."
  (ende-tools--assert-properties arguments '("title") "generate_title")
  (let ((title (ende-tools--argument arguments "title")))
    (unless (ende-title-valid-p title)
      (error "title must be plain, nonblank, single-line text of at most %d characters"
             ende-title-max-length))
    (unless (and (eq ende-tools--request-phase 'title)
                 (functionp ende-tools--generate-title-function)
                 (funcall ende-tools--generate-title-function title))
      (error "generate_title requires a current title phase"))
    (list :accepted t)))

(defun ende-tools--about-thinking (arguments _root)
  "Report ARGUMENTS as the originating agent job's current activity."
  (ende-tools--assert-properties arguments '("title" "status") "about_thinking")
  (let ((title (ende-tools--activity-text
                arguments "title" ende-tools--activity-title-limit t))
        (status (ende-tools--activity-text
                 arguments "status" ende-tools--activity-status-limit)))
    (unless (and (functionp ende-tools--report-activity-function)
                 (funcall ende-tools--report-activity-function title status))
      (error "about_thinking requires an active agent session"))
    (list :accepted t)))

(defun ende-tools--sandbox-permission (root tool)
  "Return a predicate intersecting TOOL's project paths with sandbox access."
  (let ((contexts (mapcar (lambda (name) (ende-tools--prepare-path-context name root t))
                          (delete-dups (list 'run_sandbox_command tool)))))
    (lambda (path)
      (let ((absolute (ende-sandbox--join-relative-path root path)))
        (cl-every (lambda (context) (ende-tools--matching-path-scopes context absolute t))
                  contexts)))))

(defun ende-tools--refresh-paths (root store base paths allowed)
  "Select current and former authorized files under ROOT matching PATHS.
STORE and BASE identify the previous names.  ALLOWED checks both grants."
  (let (files prefixes)
    (dolist (path paths)
      (cond ((equal path ".") (push "" prefixes))
            ((directory-name-p path)
             (ende-tools--strict-relative-path (directory-file-name path))
             (push path prefixes))
            (t (ende-tools--strict-relative-path path)
               (unless (funcall allowed path) (error "Unauthorized refresh path: %s" path))
               (push path files))))
    (when prefixes
      (dolist (path (append (hash-table-keys (ende-snapshot-table store base))
                            (mapcar (lambda (file) (file-relative-name file root))
                                    (ende-project-files root))))
        (when (and (cl-some (lambda (prefix) (string-prefix-p prefix path)) prefixes)
                   (funcall allowed path))
          (push path files))))
    (sort (delete-dups files) #'string<)))

(defun ende-tools--workspace-worker (tool root workspace store selection)
  "Plan TOOL for SELECTION against paused WORKSPACE under ROOT using STORE.
Report rejected inputs as values so the container can safely resume."
  (let ((plan
         (condition-case caught
             (let* ((baseline (ende-snapshot-baseline workspace)) (base (cdr baseline))
                    (allowed (ende-tools--sandbox-permission root tool)))
               (unless (equal (car baseline) store) (error "Wrong sandbox baseline"))
               (pcase tool
                 ('run_sandbox_command
                  (list :local (ende-snapshot-local store base workspace allowed)))
                 ('merge_changes
                  (ende-snapshot-merge-plan
                   store workspace (ende-snapshot-changesets store selection allowed)
                   ende-tools-max-prepared-bytes))
                 ('refresh_sandbox
                  (ende-snapshot-refresh-plan
                   store base workspace root
                   (ende-tools--refresh-paths root store base selection allowed)))
                 ('publish_changes
                  (dolist (path selection)
                    (ende-tools--strict-relative-path path)
                    (unless (funcall allowed path) (error "Unauthorized publication path: %s" path)))
                  (ende-snapshot-publish store base workspace selection ende-tools-max-prepared-bytes))))
           (error (list :rejected (error-message-string caught))))))
    (if (plist-member plan :changes) (ende-snapshot-apply store workspace plan) plan)))

(defun ende-tools--sandbox-selection (arguments name)
  "Validate and canonicalize ARGUMENTS' selection array NAME."
  (let ((items (ende-tools--sequence (ende-tools--argument arguments name))))
    (unless (and items (<= (length items) ende-tools-max-mutation-operations)
                 (cl-every (lambda (s) (and (stringp s) (not (string-empty-p s)))) items))
      (error "Expected 1 to %d strings in %s" ende-tools-max-mutation-operations name))
    (sort (delete-dups (copy-sequence items)) #'string<)))

(defun ende-tools--workspace-action (arguments root callback)
  "Run a collaboration operation for ARGUMENTS under ROOT and notify CALLBACK."
  (let* ((tool ende-tools--access-tool) (owner ende-tools--execution-owner)
         (sandbox (ende-sandbox-for-owner owner)) (refresh (eq tool 'refresh_sandbox))
         (merge (eq tool 'merge_changes))
         (selection (unless (eq tool 'run_sandbox_command)
                      (ende-tools--sandbox-selection arguments (if merge "changesets" "paths"))))
         (store (ende-sandbox-store owner root))
         (bindings (ende-tools--sandbox-worker-bindings))
         (reservation (and refresh (ende-tools--reservation-create :shared t))))
    (unless (and sandbox (equal root (ende-sandbox-root sandbox)))
      (error "%s requires an existing project sandbox" tool))
    (ende-tools--assert-properties arguments (cond (refresh '("paths" "strategy"))
                                                   (merge '("changesets" "target"))
                                                   (t '("paths"))) tool)
    (when refresh (ende-tools--enum arguments "strategy" '("preserve-local")))
    (when merge (ende-tools--enum arguments "target" '("sandbox")))
    (ende-sandbox-with-quiesced-workspace
     sandbox
     (lambda (operation done)
       (let ((args (list tool root (ende-sandbox-workspace sandbox) store selection)))
         (if refresh
             (ende-tools--run-snapshot-worker
              operation root reservation #'ende-tools--workspace-worker args bindings done)
           (ende-sandbox--run-worker operation 'ende-tools #'ende-tools--workspace-worker
                                     args bindings done))))
     (lambda (result error)
       (when reservation (ende-tools--release-mutation-roots reservation))
       (when-let* ((_ (not error)) (id (plist-get result :changeset)))
         (cl-pushnew (cons id owner) (gethash store ende-sandbox--publications) :test #'equal))
       (funcall callback result (or error (plist-get result :rejected))))
     ende-tools--register-cancellation-function)))

(defun ende-tools-swarm-changesets (parent policy ids)
  "Resolve IDS for PARENT's tester under POLICY before publishing the child.
Only check publication here.  The snapshot worker checks every affected
path against the tester's actual command grants, without implicit filtering."
  (unless (ende-job-swarm parent) (error "Assigning changesets requires swarm mode"))
  (unless policy (error "Missing tester policy"))
  (let* ((selection (ende-tools--sandbox-selection (list :changesets ids) "changesets"))
         (root (ende-tool--call-root (ende-tool--find 'run_sandbox_command) nil policy))
         (store (ende-sandbox-store (ende-job-id parent) root))
         (publications (gethash store ende-sandbox--publications)))
    (dolist (id selection)
      (unless (assoc id publications) (error "Expected a published family changeset ID")))
    (mapcar #'substring-no-properties selection)))

(defun ende-tools--candidate-key (job)
  "Return JOB's verification slot key in the shared Swarm table.
Main owns the dashboard entry.  Job IDs already key the mailboxes."
  (if (eq job (ende-job-family-root (ende-job-family job))) :candidate job))

(defun ende-tools-swarm-candidate (job)
  "Return JOB's own current verification candidate, or nil.
The returned record belongs to the family and must not be modified."
  (when-let* ((swarm (ende-job-swarm job)))
    (gethash (ende-tools--candidate-key job) swarm)))

(defun ende-tools--candidate-owner (job)
  "Return the job whose verification slot JOB tests against."
  (if (plist-get (ende-job-instruction job) :changesets) (ende-job-parent job) job))

(defun ende-tools--candidate-status (parent revision status)
  "Set STATUS on REVISION only while it is PARENT's current candidate."
  (when-let* ((swarm (ende-job-swarm parent)) (key (ende-tools--candidate-key parent))
              ((eq revision (gethash key swarm))))
    (setf (plist-get revision :status) status)
    (when (eq key :candidate)
      (puthash :integration (format "v%d %s (#%d)" (plist-get revision :version) status
                                    (plist-get revision :tester)) swarm))))

(defun ende-tools--new-candidate (parent tester ids)
  "Issue PARENT's next candidate for TESTER and frozen changeset IDS."
  (let* ((swarm (ende-job-swarm parent)) (previous (ende-tools-swarm-candidate parent))
         (deliveries (or (gethash :candidate-deliveries swarm)
                         (puthash :candidate-deliveries (make-hash-table :test #'eql) swarm)))
         (revision (list :version (1+ (or (plist-get previous :version) 0))
                         :tester tester :changesets (vconcat ids) :status "assigned")))
    (when (member (plist-get previous :status) '("assigned" "testing" "verified" "promoting"))
      (setf (plist-get previous :status) "superseded"))
    (puthash tester revision deliveries)
    (puthash (ende-tools--candidate-key parent) revision swarm)
    (ende-tools--candidate-status parent revision "assigned")
    revision))

(defun ende-tools-swarm-delivery (job)
  "Return JOB's last verification receipt, accounting for terminal state.
Delegated settlement can deliver this before the queue emits :settled."
  (when-let* ((swarm (ende-job-swarm job)) (deliveries (gethash :candidate-deliveries swarm))
              (revision (gethash (ende-job-id job) deliveries)) (parent (ende-tools--candidate-owner job)))
    (unless (equal (plist-get revision :status) "accepted")
      (pcase (ende-job-state job)
        ((or 'cancelled 'failed 'skipped)
         (ende-tools--candidate-status parent revision (symbol-name (ende-job-state job))))
        ('completed
         (when (member (plist-get revision :status) '("assigned" "testing"))
           (ende-tools--candidate-status parent revision "untested")))))
    (copy-tree revision t)))

(defun ende-tools--candidate-job-event (job event)
  "Use JOB's publication EVENT, not dispatch order, to version assignments."
  (pcase (plist-get event :type)
    (:queued
     (when-let* (((ende-job-swarm job)) (parent (ende-job-parent job))
                 (ids (plist-get (ende-job-instruction job) :changesets)))
       (ende-tools--new-candidate parent (ende-job-id job) ids)
       ;; An earlier observer may already have emitted :settled.
       (when (ende-job-terminal-p job) (ende-tools-swarm-delivery job))))
    (:settled (ende-tools-swarm-delivery job))))

(add-hook 'ende-job-event-functions #'ende-tools--candidate-job-event)

(defun ende-tools--verify-candidate (parent tester assigned ids)
  "Start TESTER's verification of IDS for PARENT, respecting ASSIGNED inputs."
  (let ((revision (ende-tools-swarm-candidate parent)))
    (when (and assigned revision (not (and (eql (plist-get revision :tester) tester)
                                           (equal (plist-get revision :changesets) (vconcat assigned)))))
      (error "Candidate assignment superseded"))
    ;; Re-testing identical bytes must also invalidate the old promotion ID.
    (unless (and assigned (equal (plist-get revision :status) "assigned"))
      (setq revision (ende-tools--new-candidate parent tester ids)))
    (ende-tools--candidate-status parent revision "testing")
    revision))

(defun ende-tools--candidate-callback (parent revision callback)
  "Bind PARENT's verification receipt to REVISION before invoking CALLBACK."
  (lambda (value error)
    (when (equal (plist-get revision :status) "testing")
      (when (plist-get value :snapshot)
        (setf (plist-get revision :changesets) (plist-get value :changesets))
        (nconc revision (list :snapshot (plist-get value :snapshot) :base (plist-get value :base)
                              :exit_code (plist-get value :exit_code))))
      (ende-tools--candidate-status
       parent revision (cond ((plist-get value :conflicts) "conflict")
                             ((or error (not (plist-get value :snapshot))
                                  (not (eq (plist-get value :exit_code) 0))) "failed")
                             (t "verified"))))
    (funcall callback (when value (append value (list :version (plist-get revision :version)
                                                      :verification (plist-get revision :status)))) error)))

(defun ende-tools--prepare-candidate (root workspace store ids published local)
  "Build temporary WORKSPACE from ROOT, frozen IDS and optional LOCAL changes.
Filter implicit PUBLISHED selection in STORE against the caller's grants."
  (let* ((allowed (ende-tools--sandbox-permission root 'run_sandbox_command))
         (sets (ende-snapshot-changesets store ids allowed published))
         (files (ende-tools--authorized-project-files 'run_sandbox_command root)))
    (ende-snapshot-candidate store workspace (ende-snapshot-index store root files)
                             sets local ende-tools-max-prepared-bytes)))

(defun ende-tools--candidate-command (arguments root command cwd timeout dest callback swarm-job assigned)
  "Run COMMAND at CWD with TIMEOUT on a frozen composition under ROOT.
ARGUMENTS select inputs within any ASSIGNED changesets for SWARM-JOB.
Preserve metadata for DEST and notify CALLBACK."
  (let* ((owner ende-tools--execution-owner) (store (ende-sandbox-store owner root))
         (selection (ende-tools--argument arguments "changesets"))
         (explicit (when (and selection (not (equal selection "published")))
                     (ende-tools--sandbox-selection arguments "changesets")))
         (published (and (not assigned) (equal selection "published")))
         (include (eq (ende-tools--argument arguments "include_local_changes") t))
         ;; Select before quiescing, scheduling workers or yielding to other jobs.
         (ids (cond (assigned
                     (when (or include (and explicit (not (equal assigned explicit))))
                       (error "Test only the assigned changesets, without local changes"))
                     assigned)
                    (published
                     (sort (delete-dups
                            (cl-loop for (id . publisher) in (gethash store ende-sandbox--publications)
                                     unless (and include (eql owner publisher)) collect id)) #'string<))
                    (t explicit)))
         (image (plist-get ende-tools--access-config :podman-image))
         (args (plist-get ende-tools--access-config :podman-args))
         (bindings (ende-tools--sandbox-worker-bindings))
         (register ende-tools--register-cancellation-function)
         (parent (and swarm-job (ende-tools--candidate-owner swarm-job)))
         (main (and parent (eq (ende-tools--candidate-key parent) :candidate)))
         (permissions (and swarm-job (plist-get (ende-job-access-policy swarm-job) :swarm-permissions)))
         (revision (and parent (or main assigned (and explicit (alist-get 'verify permissions)))
                        (ende-tools--verify-candidate parent owner assigned ids)))
         (callback (if revision (ende-tools--candidate-callback parent revision callback) callback))
         ;; Branch tests are readers; only Main can promote its snapshot.
         (reservation (ende-tools--reservation-create :shared (not main))) temporary candidate local-id)
    (cl-labels
        ((prepare (operation done)
           (ende-tools--run-snapshot-worker
            operation root reservation #'ende-tools--prepare-candidate
            (list root (ende-sandbox-workspace temporary) store ids published local-id) bindings
            (lambda (value error)
              (if (plist-get value :conflicts)
                  (ende-sandbox--finish-operation operation value nil)
                (setq candidate value)
                (funcall done value error)))))
         (finish (result error)
           (ende-tools--release-mutation-roots reservation)
           (unless (ende-sandbox-closing temporary) (ende-sandbox-invalidate temporary))
           (if (or error (not candidate)) (funcall callback result error)
             (condition-case caught
                 (let ((id (ende-snapshot-save
                            store "candidate"
                            (append (list :base (plist-get candidate :base) :tree (plist-get candidate :tree)
                                          :passed (eq (plist-get result :exit_code) 0))
                                    (when revision
                                      (list :version (plist-get revision :version) :tester owner
                                            :changesets (plist-get candidate :changesets)))))))
                   (funcall (ende-tools--command-callback
                             dest (lambda (output failure)
                                    (funcall callback (append output (list :snapshot id) candidate) failure)))
                            result nil))
               (error (funcall callback nil caught)))))
         (start (local error)
           (if error (funcall callback nil error)
             (condition-case caught
                 (progn
                   (setq local-id (plist-get local :local)
                         temporary (ende-sandbox-create owner root image args t))
                   (ende-sandbox-run-command temporary command cwd timeout #'finish register
                                             #'prepare (car dest)))
               ((error quit)
                (when temporary (ende-sandbox-invalidate temporary))
                (funcall callback nil caught))))))
      (if (not include) (start nil nil)
        (condition-case caught (ende-tools--workspace-action nil root #'start)
          ((error quit) (funcall callback nil caught)))))))

(defun ende-tools--run-sandbox-command (arguments root callback)
  "Execute an authorized command asynchronously in the current job sandbox."
  (ende-tools--assert-properties
   arguments '("command" "cwd" "timeout" "destination" "changesets" "include_local_changes")
   "run_sandbox_command")
  (let* ((owner ende-tools--execution-owner)
         (job (and (fboundp 'ende-queue-live-job-by-id) (ende-queue-live-job-by-id owner)))
         (swarm-job (and job (ende-job-swarm job) job))
         (assigned (and swarm-job (plist-get (ende-job-instruction job) :changesets)))
         (command (ende-tools--required-string arguments "command"))
         (cwd (or (ende-tools--argument arguments "cwd") "."))
         (timeout (ende-tools--bounded-integer
                   arguments "timeout" 300 3600))
         (dest (ende-tools--capture-destination arguments))
         (include (ende-tools--enum arguments "include_local_changes" '(t :false :json-false)))
         (overflow (when (and job (not dest))
                     (require 'ende-evidence)
                     (ende-evidence-overflow-writer arguments)))
         (deliver (ende-tools--command-callback dest callback overflow))
         (sandbox (and owner (ende-sandbox-for-owner owner)))
         (reservation nil)
         (prepare nil))
    (unless owner
      (error "run_sandbox_command requires an active Ende job"))
    (when (string-match-p (string 0) command)
      (error "command must be a string without NUL characters"))
    (if (or assigned (ende-tools--argument arguments "changesets") (eq include t))
        ;; Explicit capture precedes the snapshot receipt; fit inline output after it.
        (ende-tools--candidate-command arguments root command cwd timeout dest (if dest callback deliver)
                                       swarm-job assigned)
      (unless sandbox
        (let ((image (plist-get ende-tools--access-config :podman-image))
              (podman-args (plist-get ende-tools--access-config :podman-args))
              (bindings (ende-tools--sandbox-worker-bindings)))
          (setq sandbox (ende-sandbox-create owner root image podman-args)
                reservation (ende-tools--reservation-create :shared t)
                prepare
                (lambda (operation done)
                  (ende-tools--run-snapshot-worker
                   operation root reservation #'ende-tools--prepare-sandbox
                   (list root (ende-sandbox-workspace sandbox) (ende-sandbox-store owner root))
                   bindings done)))))
      (apply #'ende-sandbox-run-command
       sandbox command cwd timeout
       (lambda (value error)
         (when reservation (ende-tools--release-mutation-roots reservation))
         (funcall deliver value error))
       ende-tools--register-cancellation-function prepare (when dest (list (car dest)))))))

(defconst ende-tools--host-command-output-limit 65536
  "Maximum characters returned inline per host command output stream.")

(defconst ende-tools--capture-default-chars (* 256 1024))
(defconst ende-tools--capture-max-chars (* 1024 1024)
  "Hard character limit per explicitly captured stream.")

(defun ende-tools--capture-destination (arguments)
  "Return (LIMIT . WRITER) for ARGUMENTS' evidence destination, or nil."
  (when-let* ((dest (ende-tools--argument arguments "destination")))
    (ende-tools--assert-properties dest '("type" "label" "max_chars") "destination")
    (unless (equal (ende-tools--argument dest "type") "evidence")
      (error "Expected destination type evidence"))
    (let ((limit (ende-tools--bounded-integer dest "max_chars" ende-tools--capture-default-chars
                                              ende-tools--capture-max-chars))
          (label (if (ende-tools--argument dest "label")
                     (ende-tools--activity-text dest "label" 120 t)
                   (symbol-name ende-tools--access-tool))))
      (require 'ende-evidence)
      (cons limit (ende-evidence-capture-writer label arguments)))))

(defconst ende-tools--sandbox-inline-bytes 8192
  "Byte budget for a successful inline sandbox response, including its envelope.")

(defun ende-tools--sandbox-result-bytes (value)
  "Measure VALUE with the same envelope and encoding as the command reply."
  (string-bytes (ende-tools--json-encode-tool-result (ende-tool--success-result 'run_sandbox_command value))))

(defun ende-tools--json-string-payload-bytes (text)
  "Measure escaped TEXT in bytes, excluding the two JSON quotes."
  (- (ende-tools--browse-json-bytes text) 2))

(defun ende-tools--stream-preview (text budget)
  "Fit both ends of TEXT in BUDGET bytes of JSON string payload."
  (or (ende-tools--fit-window
       0 (min budget (length text))
       (lambda (n)
         (if (= n (length text)) text
           (concat (substring text 0 (/ (1+ n) 2)) "\n…\n" (substring text (- (length text) (/ n 2))))))
       (lambda (preview) (<= (ende-tools--json-string-payload-bytes preview) budget)))
      ""))

(defun ende-tools--sandbox-preview (receipt)
  "Shorten the inline streams in fresh RECEIPT, retaining all candidate fields."
  (let ((stdout (plist-get receipt :stdout)) (stderr (plist-get receipt :stderr)))
    (setf (plist-get receipt :stdout) "" (plist-get receipt :stderr) "" (plist-get receipt :truncated) t)
    ;; Split the available bytes, letting each stream use the other's spare room.
    (let* ((room (max 0 (- ende-tools--sandbox-inline-bytes (ende-tools--sandbox-result-bytes receipt))))
           (half (/ room 2))
           (reserve (if (>= (length stdout) half) half (min half (ende-tools--json-string-payload-bytes stdout))))
           (err (ende-tools--stream-preview stderr (- room reserve)))
           (out (ende-tools--stream-preview stdout (- room (ende-tools--json-string-payload-bytes err)))))
      (setf (plist-get receipt :stdout) out (plist-get receipt :stderr) err)
      (unless (equal out stdout) (setf (plist-get receipt :stdout_truncated) t))
      (unless (equal err stderr) (setf (plist-get receipt :stderr_truncated) t))
      receipt)))

(defun ende-tools--command-output (value writer inline)
  "Return a capture receipt from WRITER, keeping INLINE sandbox output that fits."
  (let* ((stdout (ende-browse-unicode-text (plist-get value :stdout)))
         (stderr (ende-browse-unicode-text (plist-get value :stderr)))
         (fields (if inline (copy-sequence value)
                   (list :exit_code (plist-get value :exit_code)
                         :process_ok (ende-tools--json-boolean-value (plist-get value :process_ok))))))
    (when inline
      (setf (plist-get fields :stdout) stdout (plist-get fields :stderr) stderr))
    (if (and inline (<= (+ (length stdout) (length stderr)) ende-tools--sandbox-inline-bytes)
             (<= (ende-tools--sandbox-result-bytes fields) ende-tools--sandbox-inline-bytes))
        fields
      (let* ((streams (list (list "stdout" stdout (eq (plist-get value :stdout_truncated) t))
                            (list "stderr" stderr (eq (plist-get value :stderr_truncated) t))))
             (receipt (funcall writer streams fields)))
        (if inline (ende-tools--sandbox-preview receipt) receipt)))))

(defun ende-tools--command-callback (destination callback &optional overflow)
  "Deliver output to CALLBACK, using DESTINATION or an inline OVERFLOW writer."
  (let ((writer (or (cdr destination) overflow)) (inline (not destination)))
    (if (not writer) callback
      (lambda (value error)
        (when writer
          (let ((publish writer))
            (setq writer nil)
            (when (and (not error) (or (not inline) (eq (plist-get value :exit_code) 0)))
              (condition-case caught
                  (setq value (ende-tools--command-output value publish inline))
                ((error quit) (setq error (error-message-string caught)))))
            (funcall callback (unless error value) error)))))))

(defun ende-tools--run-host-command-process
    (argv cwd timeout callback register-cancellation &optional output-limit)
  "Run host ARGV in CWD, timing out after TIMEOUT seconds.
CALLBACK receives a result and error.  REGISTER-CANCELLATION associates the
process-group cancellation function with the active Ende job.  OUTPUT-LIMIT
defaults to the inline character limit for each stream."
  (require 'ende-stream)
  (let* ((limit (or output-limit ende-tools--host-command-output-limit))
         (stdout (ende-stream-capture-create limit))
         (stderr (ende-stream-capture-create limit))
         stderr-process process timer registered finished)
    (cl-labels
        ((kill-group ()
           (when (processp process)
             (ignore-errors
               (signal-process (- (process-id process)) 'sigkill))))
         (clean-stderr ()
           (when stderr-process
             (when (process-live-p stderr-process)
               (ignore-errors (accept-process-output stderr-process 0)))
             (ignore-errors (delete-process stderr-process))))
         (unregister-cancellation ()
           (when registered
             (setq registered nil)
             (ignore-errors (funcall register-cancellation nil))))
         (finish (code error)
           (unless finished
             (setq finished t)
             (when (timerp timer)
               (cancel-timer timer))
             (clean-stderr)
             (unregister-cancellation)
             (let ((value (unless error
                            (list :exit_code code :process_ok (= code 0)
                                  :stdout (ende-stream-text-string stdout) :stderr (ende-stream-text-string stderr)
                                  :stdout_truncated (if (ende-stream-capture-clipped stdout) t :json-false)
                                  :stderr_truncated (if (ende-stream-capture-clipped stderr) t :json-false)))))
               (setq stdout nil stderr nil)
               (funcall callback value error))))
         (cancel ()
           (unless finished
             (kill-group)
             (finish nil "command cancelled")))
         (on-timeout ()
           (unless finished
             (kill-group)
             (finish 124 nil)))
         (on-sentinel (proc _event)
           (unless (process-live-p proc)
             (finish (if (eq (process-status proc) 'exit)
                         (process-exit-status proc)
                       125)
                     nil))))
      (condition-case caught
          (progn
            (setq stderr-process
                  (make-pipe-process
                   :name (generate-new-buffer-name "ende-host-command-stderr")
                   :buffer nil :noquery t :coding 'utf-8-unix
                   :filter (lambda (_proc chunk) (when stderr (ende-stream-capture-append stderr chunk))))
                  process
                  (let ((default-directory cwd))
                    (make-process
                     :name (generate-new-buffer-name "ende-host-command")
                     :command argv
                     :buffer nil :stderr stderr-process
                     :connection-type 'pipe :coding 'utf-8-unix :noquery t
                     :filter (lambda (_proc chunk) (when stdout (ende-stream-capture-append stdout chunk)))
                     :sentinel (ende-worker-main-callback #'on-sentinel))))
            (ignore-errors (process-send-eof process))
            (setq timer (run-at-time timeout nil #'on-timeout))
            (when (functionp register-cancellation)
              (setq registered t)
              (funcall register-cancellation #'cancel)))
        ((error quit)
         (kill-group)
         (finish nil (error-message-string caught)))))))

(defun ende-tools-validate-host-cwd (cwd)
  "Validate and return literal host CWD without resolving a relative path."
  (unless (and (stringp cwd) (not (string-empty-p cwd)))
    (error "cwd must be a non-empty string"))
  (when (string-match-p (string 0) cwd)
    (error "cwd must not contain NUL characters"))
  (when (file-remote-p cwd)
    (error "remote/TRAMP working directories are not supported"))
  cwd)

(defun ende-tools-resolve-host-cwd (cwd root)
  "Resolve host CWD relative to ROOT and require an existing local directory."
  (let ((directory (expand-file-name (ende-tools-validate-host-cwd cwd) root)))
    (when (file-remote-p directory)
      (error "remote/TRAMP working directories are not supported"))
    (unless (file-directory-p directory)
      (error "cwd is not an existing directory: %s" cwd))
    (file-name-as-directory directory)))

(defun ende-tools--argv-prefix-p (prefix argv)
  "Return non-nil when PREFIX is an argv-list prefix of ARGV."
  (and (<= (length prefix) (length argv))
       (equal prefix (cl-subseq argv 0 (length prefix)))))

(defconst ende-tools-project-git-flags
  '("--no-pager" "-P" "--paginate" "-p" "--no-optional-locks" "--no-replace-objects"
    "--literal-pathspecs" "--no-literal-pathspecs" "--glob-pathspecs" "--noglob-pathspecs"
    "--icase-pathspecs" "--version" "-v" "--help" "-h")
  "Standalone global flags permitted by the :project-git host rule.")

(defun ende-tools--check-project-git (args directory root)
  "Check Git's global ARGS and resolved DIRECTORY against policy ROOT.
This guards against accidental redirection, not arbitrary subcommand effects."
  (unless (equal directory root)
    (error ":project-git requires the project root as cwd"))
  ;; Stop at the subcommand: e.g. diff -C and commit -C do not change directory.
  (let (seen-directory)
    (while (and args (string-prefix-p "-" (car args)))
      (let ((flag (pop args)))
        (cond
         ((equal flag "-C")
          (unless (and (not seen-directory)
                       (member (pop args) (list "." root (directory-file-name root))))
            (error ":project-git permits one global -C with . or the project root"))
          (setq seen-directory t))
         ((not (member flag ende-tools-project-git-flags))
          (error "Global Git option %s is not allowed by :project-git" flag)))))))

(defun ende-tools--run-host-command (arguments root callback)
  "Execute a host command asynchronously from ROOT under resolved policy."
  (let* ((policy (plist-get ende-tools--access-config :host-command-policy))
         (restricted (and (listp policy) (plist-get policy :restricted))))
    (ende-tools--assert-properties
     arguments '("command" "cwd" "timeout" "destination") "run_host_command")
    (let* ((command (ende-tools--argument arguments "command"))
           (_ (unless (hash-table-p command)
                (error "command must be an object with program and args")))
           (_ (ende-tools--assert-properties command '("program" "args") "command"))
           (program (ende-tools--required-string command "program"))
           (args (ende-tools--argument command "args"))
           (_ (unless (and (vectorp args) (not (stringp args))
                           (cl-every #'stringp (append args nil)))
                (error "command args must be an array of strings")))
           (argv (cons program (append args nil)))
           (project-git (and restricted (equal program "git") (plist-get policy :project-git)))
           (cwd (or (ende-tools--argument arguments "cwd") "."))
           (timeout (ende-tools--bounded-integer arguments "timeout" 300 3600)))
      (when (and restricted (not project-git)
                 (not (or (member program (plist-get policy :open))
                          (member argv (plist-get policy :fixed))
                          (cl-some (lambda (prefix)
                                     (ende-tools--argv-prefix-p prefix argv))
                                   (plist-get policy :prefix)))))
        (error "host command is not allowed by restrict-host-commands"))
      (when (cl-some (lambda (part) (string-match-p (string 0) part)) argv)
        (error "command must not contain NUL characters"))
      (let* ((directory (ende-tools-resolve-host-cwd cwd root))
             (_ (when project-git
                  (ende-tools--check-project-git
                   (cdr argv) directory (plist-get ende-tools--access-config :root))))
             (dest (ende-tools--capture-destination arguments)))
        (apply #'ende-tools--run-host-command-process argv directory timeout
               (ende-tools--command-callback dest callback) ende-tools--register-cancellation-function
               (when dest (list (car dest))))))))

(defun ende-tools--promotion-delta (root store id expected)
  "Check the complete tested input of candidate ID in STORE against ROOT.
Run the full scan in a worker.  Return only authorized, bounded target refs
after matching EXPECTED, never the temporary command's writable files."
  (let* ((candidate (ende-snapshot-load store "candidate" id))
         (base (plist-get candidate :base))
         (allowed (ende-tools--sandbox-permission root 'accept_changes)))
    (unless (plist-get candidate :passed) (error "Candidate command did not succeed"))
    (unless (equal expected base) (error "Candidate does not match expected_base"))
    (let* ((before (ende-snapshot-table store base))
           (after (ende-snapshot-table store (plist-get candidate :tree)))
           (delta (ende-snapshot-delta before after)))
      (unless (cl-every (lambda (item) (funcall allowed (car item))) delta)
        (error "Candidate contains unauthorized changes"))
      (when (> (length delta) ende-tools-max-mutation-operations)
        (error "Too many changes to accept in one transaction"))
      (let* ((files (ende-tools--authorized-project-files 'run_sandbox_command root))
             (current (ende-snapshot-index store root files)))
        (unless (equal base (ende-snapshot-tree store current))
          (error "Stale candidate: host inputs changed; reconcile and test again")))
      delta)))

(defun ende-tools--promotion-roots (root)
  "Return every possible commit scope before validating a candidate for ROOT.
Only project paths are promotable, but a fixed resource overlapping ROOT
can be their first matching write grant."
  (let ((context (ende-tools--prepare-path-context 'accept_changes root))
        (roots (list root)))
    (dolist (scope (plist-get context :scopes))
      (when-let* ((fixed (plist-get scope :fixed-root))
                  (_ (or (ende-project--contains-p fixed root (plist-get context :ignore-case))
                         (ende-project--contains-p root fixed (plist-get scope :ignore-case)))))
        (cl-pushnew (plist-get scope :root) roots :test #'equal)))
    roots))

(defun ende-tools--promote (root store id delta)
  "Plan promotion of candidate ID's verified DELTA from STORE under ROOT."
  (let ((sets (cl-loop for (path old new) in delta collect
                       (ende-change-set--create
                        :operation (cond ((null old) 'add) ((null new) 'delete) (t 'update))
                        :source-kind "file" :path path :root root :expected-exists (and old t)
                        :authorization-tools '(accept_changes run_sandbox_command)
                        :strict-path-policy t :prepared-coding-system 'no-conversion
                        :prepared-mode (car new))))
        (total 0))
    (ende-tools--authorize-change-set-targets sets root)
    (cl-loop for set in sets for (path old new) in delta do
             (unless (equal (ende-change-set-absolute-path set)
                            (ende-sandbox--join-relative-path root path))
               (error "Promotion path changed: %s" path))
             (when old
               (let ((source (ende-tools--capture-file (ende-change-set-absolute-path set) total)))
                 (unless (equal old (cons (plist-get source :file-mode) (plist-get source :raw-digest)))
                   (error "Stale candidate: source changed: %s" path))
                 (ende-tools--set-snapshot set source)
                 (cl-incf total (length (plist-get source :bytes)))))
             (when new
               (cl-incf total (file-attribute-size (file-attributes (ende-snapshot-blob store new))))
               (ende-tools--assert-prepared-bytes total)
               (setf (ende-change-set-content set) (cdr (ende-snapshot-value store new)))))
    (if (null sets) (list :snapshot id :files [])
      (ende-tools--apply-batch sets (lambda (entries) (list :snapshot id :files (vconcat entries)))))))

(defun ende-tools-swarm-verified (parent snapshot)
  "Return PARENT's verified candidate for SNAPSHOT, or nil.
Only a completed tester or the parent itself may supply verification.
The returned record belongs to the family and must not be modified."
  (when-let* ((swarm (ende-job-swarm parent)) (revision (ende-tools-swarm-candidate parent))
              ((equal (plist-get revision :status) "verified"))
              ((equal snapshot (plist-get revision :snapshot)))
              (tester (ende-queue-retained-job-by-id (plist-get revision :tester))))
    (and (eq (ende-job-swarm tester) swarm)
         (or (eq parent tester) (eq (ende-job-state tester) 'completed))
         revision)))

(defun ende-tools--accept-changes (arguments root callback)
  "Promote the successful candidate named by ARGUMENTS under ROOT, then CALLBACK."
  (ende-tools--assert-properties arguments '("snapshot" "expected_base") "accept_changes")
  (ende-sandbox-assert-parent ende-tools--execution-owner)
  (let* ((id (ende-tools--required-string arguments "snapshot"))
         (base (ende-tools--required-string arguments "expected_base"))
         (owner ende-tools--execution-owner) (store (ende-sandbox-store owner root))
         (bindings (ende-tools--sandbox-worker-bindings))
         (register ende-tools--register-cancellation-function)
         (parent (ende-queue-live-job-by-id owner)) (swarm (ende-job-swarm parent))
         (revision (and swarm (ende-tools-swarm-verified parent id)))
         (reservation (ende-tools--reservation-create)))
    (when swarm
      (unless revision (error "Expected the latest verified candidate from a completed tester"))
      (unless (equal base (plist-get revision :base)) (error "Candidate does not match expected_base"))
      (ende-tools--candidate-status parent revision "promoting"))
    (cl-labels
        ((current ()
           (ende-sandbox-assert-parent owner)
           (when (and revision (not (eq revision (ende-tools-swarm-candidate parent))))
             (error "Candidate superseded; verify the new revision")))
         (finish (value error)
           (when revision (ende-tools--candidate-status parent revision (if error "rejected" "accepted")))
           (funcall callback value error))
         (fail (error)
           (ende-tools--release-mutation-roots reservation)
           (finish nil error))
         (promote (delta failure)
           (if failure (fail failure)
             (condition-case caught
                 (cl-progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                   (let ((ende-tools--execution-owner owner) (ende-tools--access-tool 'accept_changes)
                         (ende-tools--register-cancellation-function register))
                     (current)
                     (ende-tools--call-sandbox-mutation
                      (lambda (_op commit) (funcall commit (ende-tools--promote root store id delta)))
                      #'finish reservation)))
               ((error quit) (fail caught)))))
         (validate ()
           (current)
           (ende-worker-run-prewarmed
            'ende-tools #'ende-tools--promotion-delta (list root store id base) bindings #'promote
            (when register
              (lambda (cancel) (funcall register (when cancel (ende-worker-main-callback cancel))))))))
      (condition-case caught
          (ende-tools--await-write (ende-tools--promotion-roots root) reservation #'validate #'fail register)
        ((error quit) (fail caught))))))

(defun ende-tools--copy-from-sandbox (arguments root callback)
  "Copy one sandbox regular file to an independently authorized host path."
  (ende-tools--assert-properties
   arguments '("source" "destination") "copy_from_sandbox")
  (let* ((owner ende-tools--execution-owner)
         (sandbox (and owner (ende-sandbox-for-owner owner)))
         (source (ende-tools--required-string arguments "source"))
         (destination (ende-tools--required-string arguments "destination"))
         (bindings (ende-tools--sandbox-worker-bindings)))
    (unless (and owner sandbox (not (ende-sandbox-closing sandbox)))
      (error "copy_from_sandbox requires an active Ende job"))
    (ende-tools--strict-relative-path destination)
    (let* ((resolved (ende-tools--resolve-mutation-path destination root t))
           (path (plist-get resolved :path))
           (relative (plist-get resolved :relative))
           (exists (or (file-exists-p path) (file-symlink-p path)))
           (change-set
            (ende-change-set--create
             :operation (if exists 'edit 'create)
             :root root :project-root root
             :source-kind "file" :path relative
             :absolute-path path :expected-exists (and exists t)
             :strict-path-policy t :strict-buffer-policy t
             :authorization-tools '(copy_from_sandbox)
             :prepared-coding-system 'no-conversion)))
      (ende-tools--assert-path-authorized-for
       'copy_from_sandbox path root t)
      (when (and exists (not (file-regular-p path)))
        (error "copy destination must be a regular file: %s" relative))
      (ende-tools--call-sandbox-mutation
       (lambda (operation commit)
         (when exists
           (ende-tools--set-snapshot change-set (ende-tools--capture-file path)))
         (ende-sandbox--quiesce
          operation
          (lambda (operation done)
            (ende-sandbox--run-worker
             operation 'ende-tools #'ende-tools--sandbox-source-bytes
             (list (ende-sandbox-workspace sandbox) source
                   (ende-tools--change-set-size change-set)) bindings done))
          (lambda (bytes error)
            (if error
                (ende-sandbox--complete-operation operation nil error)
              (condition-case caught
                  (cl-progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                    (let ((ende-tools--access-tool 'copy_from_sandbox)
                          (ende-tools--execution-owner owner))
                      (setf (ende-change-set-content change-set) bytes)
                      (funcall commit
                               (ende-tools--apply-batch
                                (list change-set) (lambda (_) (ende-tools--change-set-result change-set))))))
                ((error quit)
                 (ende-sandbox--finish-operation operation nil caught)))))))
       callback))))

;;;; Tool schemas and registrations

(defconst ende-tools--empty-object-schema
  (list (cons :type "object")
        (cons :properties (make-hash-table))
        (cons :additionalProperties :json-false)))

(defconst ende-tools--read-properties
  `((:start_line . ((:type . "integer") (:minimum . 1) (:description . "Start line (default 1).")))
    (:char_offset . ((:type . "integer") (:minimum . 0)
                     (:description . "Zero-based decoded character offset within start_line; a tab counts as one. Non-Unicode characters appear as one U+FFFD each. Defaults to 0.")))
    (:line_count . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-tools-max-read-lines)
                    (:description . "Maximum source lines, including a partial first or last line.")))
    (:char_count . ((:type . "integer") (:minimum . 1)
                    (:description . "Optional smaller character window, including newlines.")))
    (:expected_version . ((:type . "string")
                          (:description . "Omit or pass \"\" to read the current source. Use a returned source_version to guard against changes, or pass next_position's fields to continue.")))))

(defconst ende-tools--listing-properties
  `((:start_index . ((:type . "integer") (:minimum . 0)
                     (:description . "Zero-based record index. Use next_index to resume an unchanged listing.")))
    (:max_results . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-tools-max-listed-files)
                     (:description . "Defaults to the configured maximum.")))))

(defconst ende-tools--file-info-schema
  '((:type . "object")
    (:properties
     . ((:path . ((:type . "string")
                  (:minLength . 1)
                  (:description . "Project-relative path or authorized absolute path")))
        (:include_content_metadata
         . ((:type . "boolean")
            (:description . "Read the entire plain file to add its decoded SHA-256 digest (for delete_file) and line count. Unsupported for compressed or other handler-managed content. Defaults to false.")))))
    (:required . ("path"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--create-file-schema
  '((:type . "object")
    (:properties
     . ((:path . ((:type . "string")
                  (:minLength . 1)
                  (:description . "Project-relative path or authorized absolute path; parent directory must already exist")))
        (:content . ((:type . "string")
                     (:description . "Complete file contents; may be empty")))))
    (:required . ("path" "content"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--delete-file-schema
  '((:type . "object")
    (:properties
     . ((:path . ((:type . "string")
                  (:minLength . 1)
                  (:description . "Project-relative path or authorized absolute path")))
        (:expected_digest . ((:type . "string")
                             (:pattern . "^[0-9a-fA-F]{64}$")
                             (:description . "Optional decoded SHA-256 from file_info with include_content_metadata enabled. Requires reading the entire file.")))))
    (:required . ("path"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--apply-patch-schema
  `((:type . "object")
    (:properties
     . ((:patch . ((:type . "string")
                   (:minLength . 1)
                   (:maxLength . ,ende-patch-max-chars)
                   (:description . "Limited patch format: *** Begin Patch, one or more *** Add File, *** Update File, or *** Delete File operations, @@ update hunks with exact update context, then *** End Patch.")))))
    (:required . ("patch"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--web-properties
  `((:url . ((:type . "string") (:minLength . 1) (:description . "Authorized absolute HTTP(S) URL")))
    (:ref . ((:type . "string") (:minLength . 1) (:description . "Snapshot in this job")))
    (:action . ((:type . "string") (:enum . ["open" "info" "read" "find" "search" "outline" "links" "follow"])))
    (:extract . ((:type . "string") (:enum . ["auto" "match" "line" "sentence" "paragraph" "row" "code" "section"])
                 (:description . "Find excerpt unit. Auto prefers the containing HTML block, else line. Row and code restrict to those blocks.")))
    (:view . ((:type . "string") (:enum . ["text" "raw"])
              (:description . "Readable HTML by default; raw for original decoded source. Positions belong to the returned view.")))
    (:query . ((:type . "string") (:minLength . 1) (:maxLength . ,ende-tools--max-literal-query)))
    (:section . ((:type . "integer") (:minimum . 1) (:description . "Read a numbered outline section")))
    (:link . ((:type . "integer") (:minimum . 1) (:description . "Follow link [N] from ref")))
    (:start_index . ((:type . "integer") (:minimum . 0) (:description . "Resume with next_index and the same selection")))
    (:max_results . ((:type . "integer") (:minimum . 1) (:maximum . 50)))
    (:refresh . ((:type . "boolean") (:description . "Download a fresh snapshot by URL")))
    (:max_bytes . ((:type . "integer") (:minimum . 256) (:maximum . 16384)
                   (:description . "Serialized reply budget; defaults: info/outline 1024, read 4096, otherwise 2048")))
    (:max_chars . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-web-fetch-max-output-chars)
                   (:description . "Additional content limit for open/read")))
    (:start_line . ((:type . "integer") (:minimum . 1)))
    (:char_offset . ((:type . "integer") (:minimum . 0)))
    (:line_count . ((:type . "integer") (:minimum . 1)))
    (:start_byte . ((:type . "integer") (:minimum . 0)))
    (:byte_count . ((:type . "integer") (:minimum . 1)))))

(defconst ende-tools--capture-property
  `(:destination . ((:type . "object")
                    (:description . "Omit for inline text. Chats and agents with spawn roles may freeze bounded text at completion. Only metadata is returned; pass evidence.id in spawn_agent.evidence_ids to share it.")
                    (:properties . ((:type . ((:type . "string") (:enum . ["evidence"])))
                                    (:label . ((:type . "string") (:minLength . 1) (:maxLength . 120)
                                               (:description . "Optional single-line label; defaults to the tool name.")))
                                    (:max_chars . ((:type . "integer") (:minimum . 1) (:maximum . ,ende-tools--capture-max-chars)
                                                   (:description . ,(format "Maximum retained characters per stream (default %d)." ende-tools--capture-default-chars))))))
                    (:required . ["type"]) (:additionalProperties . :json-false))))

(defun ende-tools--capture-parameters (schema configuration _api)
  "Remove the evidence destination from SCHEMA for inline-only callers."
  (if (not (plist-get configuration :inline-output-only)) schema
    (let ((inline (copy-tree schema)))
      (setf (alist-get :properties inline)
            (assq-delete-all :destination (alist-get :properties inline)))
      inline)))

(defconst ende-tools--sandbox-selection-schema
  `((:type . "array") (:minItems . 1) (:maxItems . ,ende-tools-max-mutation-operations)
    (:items . ((:type . "string") (:minLength . 1)))))

(defconst ende-tools--run-sandbox-command-schema
  `((:type . "object")
    (:properties
     . ((:command . ((:type . "string") (:minLength . 1)))
        (:cwd . ((:type . "string") (:minLength . 1)
                 (:description . "Optional workspace-relative working directory constrained to the current private workspace; defaults to \".\".")))
        (:changesets . ((:anyOf . [,ende-tools--sandbox-selection-schema
                                   ((:type . "string") (:enum . ["published"]))])
                        (:description . "Test a temporary composition over current authorized host files. IDs or published (all compatible family publications at invocation). Returns snapshot and base IDs; conflicts skip execution.")))
        (:include_local_changes . ((:type . "boolean")
                                   (:description . "Include authorized local edits and new files from your existing workspace in a temporary test. With published, select other workers only.")))
        (:timeout . ((:type . "integer") (:minimum . 1) (:maximum . 3600)))
        ,ende-tools--capture-property))
    (:required . ("command"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--run-host-command-schema
  `((:type . "object")
    (:properties
     . ((:command . ((:type . "object")
                     (:properties
                      . ((:program . ((:type . "string") (:minLength . 1)))
                         (:args . ((:type . "array")
                                   (:items . ((:type . "string")))))))
                     (:required . ("program" "args"))
                     (:additionalProperties . :json-false)))
        (:cwd . ((:type . "string") (:minLength . 1)
                 (:description
                  . "Optional local working directory; relative values are resolved from the project root, absolute local directories are accepted, and the default is \".\".")))
        (:timeout . ((:type . "integer") (:minimum . 1) (:maximum . 3600)))
        ,ende-tools--capture-property))
    (:required . ("command"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--copy-from-sandbox-schema
  '((:type . "object")
    (:properties
     . ((:source . ((:type . "string") (:minLength . 1)
                    (:description . "Workspace-relative path to an existing regular file")))
        (:destination . ((:type . "string") (:minLength . 1)
                         (:description . "Independently authorized project-relative destination; creates a missing file or replaces an existing regular file")))))
    (:required . ("source" "destination"))
    (:additionalProperties . :json-false)))

(defconst ende-tools--edit-item-schema
  (list
   (cons :type "object")
   (cons :properties
         (list
          (cons :anchor
                '((:type . "string")
                  (:minLength . 1)
                  (:description . "Text matched against the original file contents; normally identify one location.")))
          (cons :position
                '((:type . "string")
                  (:enum . ("before" "after" "replace"))
                  (:description . "Insert before or after the anchor, or replace it.")))
          (cons :text '((:type . "string")))
          (cons :occurrence
                '((:type . "integer")
                  (:minimum . 1)
                  (:description . "Select a particular repeated anchor (1-based).")))
          (cons :all
                '((:type . "boolean")
                  (:const . t)
                  (:description . "Apply this edit to every matching occurrence.")))))
   (cons :not '((:required . ["occurrence" "all"])))
   (cons :required '("anchor" "position" "text"))
   (cons :additionalProperties :json-false)))

(defconst ende-tools--edit-file-schema
  (list
   (cons :type "object")
   (cons :description
         "Changes disk contents without modifying an already visiting buffer.")
   (cons :properties
         (list
          (cons :path '((:type . "string")
                        (:minLength . 1)
                        (:description . "Project-relative path or authorized absolute path")))
          (cons :edits
                (list (cons :type "array")
                      (cons :minItems 1)
                      (cons :maxItems ende-tools-max-edits)
                      (cons :description
                            "Resolve all edits against the same original file, not sequentially; edits must not overlap.")
                      (cons :items ende-tools--edit-item-schema)))))
   (cons :required '("path" "edits"))
   (cons :additionalProperties :json-false)))

(defun ende-tools--schema-object (properties)
  "Return a closed object schema requiring all PROPERTIES."
  `((:type . "object")
    (:properties . ,properties)
    (:required . ,(vconcat (mapcar (lambda (entry) (ende-tools--property-name (car entry)))
                                  properties)))
    (:additionalProperties . :json-false)))

(defun ende-tools--schema-choice (properties alternatives)
  "Return nested anyOf branches selecting ALTERNATIVES from PROPERTIES."
  (list (cons :anyOf
              (vconcat
               (mapcar (lambda (names)
                         (ende-tools--schema-object
                          (mapcar (lambda (name) (assq name properties)) names)))
                       alternatives)))))

(defun ende-tools--web-parameters (_configuration api)
  "Keep source selection exclusive, nested for the Responses API."
  (let ((fields ende-tools--web-properties))
    (if (eq api 'openai-responses)
        `((:type . "object")
          (:properties . ((:selector . ,(ende-tools--schema-choice fields '((:url) (:ref))))
                          ,@(cddr fields)))
          (:required . ["selector"]) (:additionalProperties . :json-false))
      `((:type . "object") (:properties . ,fields)
        (:oneOf . [((:required . ["url"])) ((:required . ["ref"]))])
        (:additionalProperties . :json-false)))))

(defun ende-tools--edit-file-parameters (_configuration api)
  "Return the edit schema for API."
  (if (not (eq api 'openai-responses))
      ende-tools--edit-file-schema
    (let* ((schema (copy-tree ende-tools--edit-file-schema))
           (properties (copy-tree (alist-get :properties ende-tools--edit-item-schema)))
           (all (assq-delete-all :const (alist-get :all properties))))
      (setf (alist-get :enum all) [t]
            (alist-get :all properties) all
            (alist-get :items (alist-get :edits (alist-get :properties schema)))
            (ende-tools--schema-choice
             properties '((:anchor :position :text)
                          (:occurrence :anchor :position :text)
                          (:all :anchor :position :text))))
      schema)))

(defconst ende-tools--search-project-schema
  `((:type . "object")
    (:properties
     . ((:query . ((:type . "string") (:minLength . 1)
                   (:description . "Literal string to search for.")))
        (:patterns . ((:type . "array") (:minItems . 1)
                      (:items . ((:type . "string") (:minLength . 1)))
                      (:description . "Literal strings to search for with OR semantics.")))
        (:regexp . ((:type . "string") (:minLength . 1)
                    (:description . "Explicit Emacs regular expression for advanced searches (not PCRE).")))
        (:glob . ((:type . "string") (:minLength . 1)))
        (:context_before . ((:type . "integer") (:minimum . 0)
                            (:maximum . ,ende-tools-max-search-context-lines)
                            (:description . "Defaults to 0.")))
        (:context_after . ((:type . "integer") (:minimum . 0)
                           (:maximum . ,ende-tools-max-search-context-lines)
                           (:description . "Defaults to 0.")))
        (:max_results . ((:type . "integer") (:minimum . 1)
                         (:maximum . ,ende-tools-max-search-results)
                         (:description . "Defaults to 30.")))))
    (:oneOf
     . [((:required . ["query"]))
        ((:required . ["patterns"]))
        ((:required . ["regexp"]))])
    (:additionalProperties . :json-false)))

(defun ende-tools--search-project-parameters (_configuration api)
  "Return the search schema for API."
  (if (not (eq api 'openai-responses))
      ende-tools--search-project-schema
    (let* ((properties (alist-get :properties ende-tools--search-project-schema))
           (options (copy-tree (cl-remove-if
                                (lambda (entry) (memq (car entry) '(:query :patterns :regexp)))
                                properties))))
      (dolist (entry options)
        (setf (alist-get :type (cdr entry)) (vector (alist-get :type (cdr entry)) "null")))
      (ende-tools--schema-object
       (cons (cons :selector (ende-tools--schema-choice properties '((:query) (:patterns) (:regexp))))
             options)))))

(setq ende-tools--registry nil)

(ende-tool-register
 'generate_title "Set a concise task title before starting the actual work."
 `((:type . "object")
   (:properties . ((:title . ((:type . "string") (:minLength . 1)
                             (:maxLength . ,ende-title-max-length)
                             (:description . "A concise, descriptive task title. Aim for 30–50 characters. Use plain text on one line, without markup or surrounding quotes.")))))
   (:required . ["title"]) (:additionalProperties . :json-false))
 #'ende-tools--generate-title
 '(:resource-kind none :requires-root nil :internal-only t))

(ende-tool-register
 'about_thinking
 (concat "Report progress at the start of work, phase changes or blockers. "
         "Call first alongside ready work in the same response, not in a separate round. "
         "Avoid unchanged updates. No project permissions needed.")
 (list
  (cons :type "object")
  (cons :properties
        (list
         (cons :title
               (list (cons :type "string") (cons :minLength 1)
                     (cons :maxLength ende-tools--activity-title-limit)
                     (cons :description "Short, single-line activity title")))
         (cons :status
               (list (cons :type "string") (cons :minLength 1)
                     (cons :maxLength ende-tools--activity-status-limit)
                     (cons :description
                           "1-3 sentences about current activity, progress, or a blocker")))))
  (cons :required '("title" "status"))
  (cons :additionalProperties :json-false))
 #'ende-tools--about-thinking
 '(:resource-kind none :requires-root nil :always-available t))

(ende-tool-register
 'query_dev_db
 (concat "Run one read-only SQLite query across the entire developer archive, including private content from all projects. "
         "Use main for committed activity and analytics for the last derived snapshot. Discover tables and views via "
         "each schema's sqlite_master. Returns columns and rows, at most 500 rows and 32 KiB; cast BLOBs to text or measure them.")
 '((:type . "object")
   (:properties . ((:sql . ((:type . "string") (:minLength . 1) (:maxLength . 32768)))
                   (:params . ((:type . "array") (:items . ((:type . ["string" "number" "boolean" "null"])))
                               (:description . "Values to bind to ? placeholders in order.")))
                   (:refresh_analytics . ((:type . "boolean")
                                          (:description . "Build or replace analytics before querying. Default false; main works without analytics.")))))
   (:required . ["sql"]) (:additionalProperties . :json-false))
 #'ende-tools--query-dev-db
 ;; Only the explicit refresh writes a local file, never the caller's SQL.
 '(:resource-kind none :requires-root nil :async t :mutates-local t))

(ende-tool-register
 'project_info
 "Return the current project root and compact source counts."
 ende-tools--empty-object-schema
 (apply-partially #'ende-tools--run-project-tool #'ende-tools--project-info)
 '(:resource-kind none :async t))

(ende-tool-register
 'list_project_files
 "List authorized regular files and byte sizes without reading contents. Resume a truncated page with next_index. An omitted_index names a record whose path cannot fit the byte limit."
 `((:type . "object")
   (:properties
    . ((:glob . ((:type . "string") (:minLength . 1)
                 (:description . "Optional project-relative wildcard")))
       ,@ende-tools--listing-properties
       (:include_metadata . ((:type . "boolean")
                             (:description . "Include modification time and source version; listing never reads file contents.")))))
   (:additionalProperties . :json-false))
 (apply-partially #'ende-tools--run-project-tool #'ende-tools--list-project-files)
 '(:async t))

(ende-tool-register
 'file_info
 "Return disk size, modification time, source version, and separate visiting-buffer state without reading contents. Opt-in content metadata counts decoded content lines and computes the full decoded-content digest in a cancellable worker."
 ende-tools--file-info-schema #'ende-tools--file-info '(:async t))

(ende-tool-register
 'read_file
 "Read decoded disk text by line and character offset. Compressed or other handler-managed content is unsupported. Coding and line endings are selected from a filename coding hint, BOM or bounded initial sample (ambiguous ASCII defaults to UTF-8). Partial lines are marked; merge next_position into the next call to resume."
 `((:type . "object")
   (:properties
    . ((:path . ((:type . "string") (:minLength . 1)
                 (:description . "Project-relative path or authorized absolute path")))
       ,@ende-tools--read-properties))
   (:required . ("path"))
   (:additionalProperties . :json-false))
 #'ende-tools--read-file)

(defconst ende-tools--path-schema
  (ende-tools--schema-object
   '((:path . ((:type . "string") (:minLength . 1)
               (:description . "Project-relative path or explicitly authorized absolute path"))))))

(ende-tool-register
 'view_image
 "Inspect an authorized local PNG, JPEG, or static SVG with an image-capable model. SVG requires a local rasterizer. Source and raster are limited to 4 MiB, 8192 pixels per side, and 16 Mi pixels."
 ende-tools--path-schema #'ende-tools--view-image '(:async t))

(ende-tool-register
 'listen_audio
 "Listen to an authorized local MP3 or WAV with an audio-capable model. Sends the entire recording as audio, not a transcript. The default limit is 50 MiB per file."
 ende-tools--path-schema #'ende-tools--listen-audio '(:async t))

(ende-tool-register
 'list_project_buffers
 "List live visiting buffers, not disk contents. Resume with next_index; omitted_index means a record did not fit."
 `((:type . "object") (:properties . ,ende-tools--listing-properties)
   (:additionalProperties . :json-false))
 #'ende-tools--list-project-buffers)

(ende-tool-register
 'read_buffer
 "Read live visiting-buffer text, including unsaved changes, by line and character offset. Merge next_position into the next call to resume an inline page."
 (apply-partially #'ende-tools--capture-parameters
                  `((:type . "object")
                    (:properties
                     . ((:buffer_id . ((:type . "string") (:minLength . 1)))
                        ,@ende-tools--read-properties ,ende-tools--capture-property))
                    (:required . ("buffer_id"))
                    (:additionalProperties . :json-false)))
 #'ende-tools--read-buffer)

(ende-tool-register
 'search_project
 "Search authorized files on disk by query, patterns, or Emacs regexp (not PCRE), skipping compressed or other handler-managed content. Skip files containing a decoded NUL unless glob is an exact relative filename. Each matching start line appears once. Pass line as read_file's start_line, char_offset, and the file's source_version as expected_version. A partial_line snippet starts at snippet_offset; context_truncated means requested context was omitted. Multiline matches belong to their starting line."
 #'ende-tools--search-project-parameters
 #'ende-tools--search-project-async
 '(:async t))

(ende-tool-register
 'edit_file
 "Apply exact-anchor edits directly to an authorized disk file without changing visiting buffers."
 #'ende-tools--edit-file-parameters
 #'ende-tools--edit-file '(:mutates-local t))

(ende-tool-register
 'create_file
 "Create a new authorized file; fail if it exists."
 ende-tools--create-file-schema
 #'ende-tools--create-file '(:mutates-local t))

(ende-tool-register
 'create_directory
 "Create a directory recursively. The target and every missing parent must be authorized. An existing directory is unchanged."
 ende-tools--path-schema
 #'ende-tools--create-directory '(:mutates-local t))

(ende-tool-register
 'delete_file
 "Move one authorized regular file to Trash without modifying visiting buffers. Use for binary or large files; only expected_digest requires a content read."
 ende-tools--delete-file-schema
 #'ende-tools--delete-file '(:mutates-local t))

(ende-tool-register
 'apply_patch
 "Apply an exact-context multi-file text patch to paths authorized for apply_patch. Deleted files go to Trash."
 ende-tools--apply-patch-schema
 #'ende-tools--apply-patch '(:mutates-local t))

(ende-tool-register
 'web_fetch
 (concat "Browse an authorized URL, then reuse its job-local ref. Send query with the URL for literal case-sensitive find; omit for an open preview. "
         "Use search for ranked, case-insensitive keywords and phrases. Info gives metadata and sizes without content. "
         "Outline and links list numbered headings and links, optionally filtered by literal query. Follow checks URL permissions. "
         "Resume lists or matches with start_index=next_index and the same selection. "
         "Read by section, one-based start_line and zero-based char_offset, or zero-based UTF-8 start_byte. "
         "On the same ref and view, merge next_position fields or set start_byte=next_byte. "
         "Web replies share 16 KiB per round. If deferred, query the ref next round.")
 #'ende-tools--web-parameters
 #'ende-tools--web-fetch
 '(:resource-kind url :requires-root nil :async t))

(ende-tool-register
 'refresh_sandbox
 "Refresh authorized host paths in the current sandbox. Use file names, directory prefixes ending in / or . for all. Preserve local changes and report conflicts."
 `((:type . "object") (:properties . ((:paths . ,ende-tools--sandbox-selection-schema)
                                      (:strategy . ((:type . "string") (:enum . ("preserve-local"))))))
   (:required . ("paths")) (:additionalProperties . :json-false))
 #'ende-tools--workspace-action '(:async t))

(ende-tool-register
 'publish_changes
 "Freeze selected sandbox-relative files, mode changes and deletions against the synchronized baseline. Return a family-scoped changeset ID without editing the host."
 `((:type . "object") (:properties . ((:paths . ,ende-tools--sandbox-selection-schema)))
   (:required . ("paths")) (:additionalProperties . :json-false))
 #'ende-tools--workspace-action '(:async t))

(ende-tool-register
 'merge_changes
 "Three-way merge family changesets in ID order into the current sandbox only. Conflicts return fragments instead of applying any files."
 `((:type . "object") (:properties . ((:changesets . ,ende-tools--sandbox-selection-schema)
                                      (:target . ((:type . "string") (:enum . ("sandbox"))))))
   (:required . ("changesets")) (:additionalProperties . :json-false))
 #'ende-tools--workspace-action '(:async t))

(ende-tool-register
 'run_sandbox_command
 (concat "Run a command in the current job's private development workspace. "
         "Use this as the normal tool for builds, tests, linters, repository "
         "inspection, temporary diagnostics, and changes intended to stay "
         "in that workspace; use dedicated project mutation tools for desired "
         "host-project edits. Successful inline replies over 8 KiB return a preview. "
         "Use read_evidence with evidence.id and stream stdout or stderr for retained output. "
         "Clipped describes the capture, not the preview.")
 (apply-partially #'ende-tools--capture-parameters ende-tools--run-sandbox-command-schema)
 #'ende-tools--run-sandbox-command
 '(:resource-kind file :requires-resources nil :async t))

(ende-tool-register
 'run_host_command
 (concat "Run an executable directly on the host with the "
         "permissions and environment of the Emacs process, bypassing the "
         "private development workspace. Use only when host execution is "
         "specifically required; do not use instead of edit_file, create_file, "
         "create_directory, delete_file, or apply_patch when modifying project source, unless the "
         "user specifically asks you to. command.program is only the executable; "
         "command.args excludes the executable and contains literal arguments, "
         "with no implicit shell interpretation. Use the latest capability "
         "snapshot for allowed commands. A prefix (\"make\" \"test\") accepts "
         "program \"make\" with args [\"test\", \"-k\"]. Examples are not permissions.")
 (apply-partially #'ende-tools--capture-parameters ende-tools--run-host-command-schema)
 #'ende-tools--run-host-command '(:resource-kind none :async t))

(ende-tool-register
 'accept_changes
 "Parent only: promote a successful temporary command's exact input snapshot to authorized host files. Pass the returned base as expected_base. Stale host inputs require a new test."
 '((:type . "object") (:properties . ((:snapshot . ((:type . "string") (:minLength . 1)))
                                      (:expected_base . ((:type . "string") (:minLength . 1)))))
   (:required . ("snapshot" "expected_base")) (:additionalProperties . :json-false))
 #'ende-tools--accept-changes '(:mutates-local t :async t))

(ende-tool-register
 'copy_from_sandbox
 "Copy one regular file from the job workspace to an independently authorized project path."
 ende-tools--copy-from-sandbox-schema
 #'ende-tools--copy-from-sandbox '(:mutates-local t :async t))

(provide 'ende-tools)

;;; ende-tools.el ends here
