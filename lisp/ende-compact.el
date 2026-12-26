;;; ende-compact.el --- Context compaction for Ende -*- lexical-binding: t; -*-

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

;; Measured context thresholds and isolated asynchronous history summarization.

;;; Code:

(require 'cl-lib)
(require 'ende-provider)
(require 'ende-operations)
(require 'ende-chat-config)

(defcustom ende-chat-compact-instruction
  "Write a checkpoint for the agent continuing this task. State the user’s
current goal, the constraints that still apply, and the decisions that shaped
the work. When the user corrected an earlier instruction, preserve what
changed and what the correction applies to.

Say what was verified, what remains uncertain, and where to pick up next.
When a finding, failed attempt, or unexplored lead is worth revisiting, leave
a clue the agent can search for: an exact error phrase, test name, command,
or path from the record. Explain what the evidence showed rather than copying
the log."
  "Default compaction instructions when the instruction section has no body."
  :type 'string
  :group 'ende)

(defun ende-compact-work-tool-p (name)
  "Whether NAME does substantive work when choosing a retained batch.
History, evidence and user guidance can all carry substantive information."
  (not (or (ende-tools-bookkeeping-p name) (equal name "generate_title"))))

(defun ende-compact-work-batch-p (calls)
  "Return non-nil if any of CALLS does substantive work."
  (cl-some (lambda (call) (ende-compact-work-tool-p (ende-tools-call-value call :name))) calls))

(defun ende-compact-resume-instruction (tools)
  "Build checkpoint guidance, including only the history lookups in TOOLS."
  (let ((lookups
         (delq nil
               (list (when (memq 'search_history tools)
                       "search_history finds an exact phrase, path or error. Follow next_cursor even on an empty page.")
                     (when (memq 'list_history tools)
                       "list_history browses events, optionally before (bottom) or after (top) an anchor ID.")
                     (when (memq 'read_history tools)
                       "read_history returns an exact passage by id, field and start.")))))
    (concat "Continue the user’s task from the checkpoint."
            (when lookups
              (concat " Consult history only to fill a gap, resolve ambiguity or recover needed evidence. "
                      "Earlier user messages and guidance may contain corrections. "
                      "For evidence, prefer the original tool result. Prior history lookups retain their arguments "
                      "and a compact outcome, not the passages they retrieved.\n\n"
                      (string-join lookups " ")))
            "\n\nBuild on what was verified. A past result tells you what happened then; "
            "when your next decision depends on what is true now, check the current state.")))

(defconst ende-chat--org-format
  "Respond with org-mode syntax to structure your response.
Here is how:
- Headings: * Section or ** Subsection, or even *** Subsubsection.
- Emphasis: *bold* and /italic/. Inline code: ~code~ or =literal=.
- Lists: - item or 1. item.
- Links: [[URL][description]].
- Code blocks: #+begin_src LANGUAGE and #+end_src on separate lines.
- Other blocks: #+begin_example / #+end_example or #+begin_quote / #+end_quote.
- No backticks, Markdown fences, hash headings, or double-asterisk emphasis.
These rules govern your formatting; preserve literal source text inside blocks.

Prefer concise paragraphs and lists. Use headings only when helpful.
Return only the answer, without a preamble about these instructions.
Do not wrap the whole answer in a block, unless user requires it.
When reproducing org-mode source inside a source block, add a comma before lines
beginning with *, #+, or either preceded by commas."
  "Shared Org formatting instructions for chat responses.")

(defconst ende-chat--compact-system
  (concat
   "Create a context summary of the supplied conversation, following the final
user message's compaction instructions. Earlier messages are history to
summarize, not requests to carry out. Existing summaries stand in for earlier
history. Preserve useful specifics and distinguish facts from open questions;
do not invent information. The summary will replace the supplied history in
future requests. Aim for a concise checkpoint of about 150 words unless the
compaction instructions say otherwise. Return only the summary body; the
application supplies its title.\n\n"
   ende-chat--org-format)
  "System prompt for context compaction.")

(defcustom ende-auto-compact nil
  "Chat compaction policy, or nil to disable automatic compaction.
Use (:tokens N) or (:percent P :fallback-tokens N).  N is a positive
integer; P is strictly between zero and 100.  A percentage uses the
model's context window or input limit; if unknown, it uses the fallback
token count.  Before sending work, compact only if the most recent
matching work request reported more input tokens than the threshold.
New input is not estimated; the provider can reject an oversized request."
  :type '(choice (const :tag "Disabled" nil)
                 (plist :tag "Policy" :options (:tokens :percent :fallback-tokens)))
  :group 'ende)

(defcustom ende-agent-auto-compact nil
  "Agent compaction policy, independent of `ende-auto-compact'.
Use the same threshold rules; nil disables agent compaction."
  :type '(choice (const :tag "Disabled" nil)
                 (plist :tag "Policy" :options (:tokens :percent :fallback-tokens)))
  :group 'ende)

(defun ende-compact--positive (value)
  "Return VALUE if it is a positive integer, otherwise nil."
  (and (integerp value) (> value 0) value))

(defun ende-compact--validate-policy (policy)
  "Validate POLICY and return a detached copy, or nil when disabled."
  (ende-provider-config--plist policy "Compaction policy")
  (when policy
    (unless
        (or (and (= (length policy) 2)
                 (ende-compact--positive (plist-get policy :tokens)))
            (and (= (length policy) 4)
                 (cl-loop for (key _value) on policy by #'cddr
                          always (memq key '(:percent :fallback-tokens)))
                 (ende-provider-config--finite-p (plist-get policy :percent))
                 (< 0 (plist-get policy :percent))
                 (< (plist-get policy :percent) 100)
                 (ende-compact--positive (plist-get policy :fallback-tokens))))
      (error "Compaction policy: use (:tokens N) or (:percent P :fallback-tokens N)")))
  (copy-sequence policy))

(defun ende-compact-policy (job-type)
  "Return the validated compaction policy for JOB-TYPE.
Only chat and agent jobs have policies; other job types return nil."
  (ende-compact--validate-policy
   (pcase job-type
     ('chat ende-auto-compact)
     ('agent ende-agent-auto-compact))))

(defun ende-compact-threshold (profile policy)
  "Return the configured input-token threshold for PROFILE and POLICY, or nil.
Absolute thresholds are used as given.  For a percentage, prefer explicit
limits to the selected model's cached limits.  Use the context window or,
if unavailable, the input limit.  Never start discovery."
  (when (ende-compact--validate-policy policy)
    (or (plist-get policy :tokens)
        (let ((limit (or (ende-compact--positive (plist-get profile :context-window))
                         (ende-compact--positive (plist-get profile :max-input-tokens))
                         (when-let* ((model (plist-get profile :model))
                                     (detail (cl-find model (ende-provider-model-details profile)
                                                      :key (lambda (item) (plist-get item :id)) :test #'equal)))
                           (or (ende-compact--positive (plist-get detail :context-window))
                               (ende-compact--positive (plist-get detail :max-input-tokens)))))))
          (if limit (floor (* limit (plist-get policy :percent)) 100)
            (plist-get policy :fallback-tokens))))))

(defun ende-compact--usage-count (usage key &optional default)
  "Return nonnegative integer KEY from USAGE, or DEFAULT if absent."
  (let ((value (cond ((hash-table-p usage) (gethash (substring (symbol-name key) 1) usage default))
                     ((and (listp usage) (plist-member usage key)) (plist-get usage key))
                     (t default))))
    (and (natnump value) value)))

(defun ende-compact-input-tokens (usage protocol)
  "Return inclusive input tokens for one request's USAGE and PROTOCOL.
Use the latest request, never session totals.  OpenAI-compatible input
already includes cached tokens.  Anthropic input excludes cache reads
and writes, so add those.  Valid zero is retained; unknown or invalid
counts return nil.  PROTOCOL is the profile's canonical :api symbol."
  (pcase protocol
    ('openai-chat-completions (ende-compact--usage-count usage :prompt_tokens))
    ('openai-responses (ende-compact--usage-count usage :input_tokens))
    ('anthropic-messages
     (let ((input (ende-compact--usage-count usage :input_tokens))
           (read (ende-compact--usage-count usage :cache_read_input_tokens 0))
           (write (ende-compact--usage-count usage :cache_creation_input_tokens 0)))
       (and input read write (+ input read write))))))

(defun ende-compact--summary (result)
  "Return usable summary text from RESULT, or signal a semantic failure."
  (let ((text (ende--private-response-text result "Compaction")))
    (unless (and (stringp text) (not (string-blank-p text)))
      (error "Compaction returned no summary text"))
    (string-trim text)))

(defun ende-compact--controls (instructions &optional memory-instructions)
  "Return trailing INSTRUCTIONS, MEMORY-INSTRUCTIONS and empty capabilities."
  (list
   (cons "user"
         (concat ende-chat--compact-system "\n\n"
                 (or instructions ende-chat-compact-instruction)
                 (when memory-instructions (concat "\n\n" memory-instructions))
                 "\n\nUse the supplied conversation; do not call tools."))
   (ende-content-capabilities
    (ende-chat-config-capabilities '(:access-policy (:active-tools nil))))))

(defun ende-compact--metadata (result metadata usage)
  "Combine streamed METADATA and USAGE with the completed summary RESULT."
  (ende-plist-merge
   (ende-plist-merge metadata (when usage (list :usage usage)))
   (unless (stringp result)
     (cl-loop for key in '(:thinking :usage :model :provider :duration-ms :duration-kind)
              when (plist-member result key) append (list key (plist-get result key))))))

(defun ende-compact-summarize (job messages on-done on-error &optional instructions configuration)
  "Summarize JOB's complete native MESSAGES in one request.
Append INSTRUCTIONS (default `ende-chat-compact-instruction') and a capability
snapshot denying all tools.  Keep JOB's tool schemas in order for continuity.
Use the work CONFIGURATION for manual compaction, otherwise JOB's policy.
Only status events reach JOB.  Call ON-DONE with the summary and its private
metadata, or ON-ERROR with the failure.  Never finish JOB or edit its history."
  (let* ((generation (or (ende-job-execution-generation job) 0))
         ;; A synchronous provider can resume work before its tool gate unwinds.
         (caller-phase ende-tools--request-phase)
         (memory-p (memq 'updated_memory (plist-get (or configuration (ende-job-access-policy job)) :active-tools)))
         memory metadata usage
         (callbacks
          (ende--llm-callbacks
           job
           (lambda (result)
             (let ((ende-tools--request-phase caller-phase))
               (condition-case value
                   (let ((text (ende-compact--summary result)))
                     (list (if memory-p (ende-memory-checkpoint memory text) text)
                           (ende-compact--metadata result metadata usage)))
                 ((error quit) (funcall on-error value))
                 (:success (apply on-done value)))))
           (lambda (failure)
             (let ((ende-tools--request-phase caller-phase)) (funcall on-error failure)))
           (lambda (event)
             (pcase (plist-get event :type)
               (:metadata (setq metadata (ende-plist-merge metadata (plist-get event :metadata))))
               (:usage (setq usage (plist-get event :usage)))
               (:duration
                (setf (plist-get metadata :duration-ms) (plist-get event :duration-ms)
                      (plist-get metadata :duration-kind) (plist-get event :duration-kind)))
               (:status (ende--handle-llm-event job event generation))))
           (plist-get (ende-job-instruction job) :check-input))))
    (condition-case failure
        (let ((request (append messages
                               (ende-compact--controls
                                instructions (when memory-p
                                               (setq memory (ende-memory-replay messages))
                                               (ende-memory-instructions memory)))))
              (profile (plist-put (ende-provider-config-copy (ende-job-profile job)) :request-phase 'compact))
              (llm-function ende-llm-function))
          (ende--validate-messages request)
          (ende--handle-llm-event job '(:type :status :status "Summarizing context") generation)
          (when (ende-job-execution-current-p job generation)
            (let ((ende-tools--request-phase 'compact))
              (ende--invoke-model job llm-function request callbacks profile))))
      ((error quit) (funcall (plist-get callbacks :on-error) failure)))))

(defvar-local ende-compact--last-chat-observation nil
  "Most recent measured work input in this chat buffer.")

(cl-defstruct (ende-compact-state (:constructor ende-compact-state-create))
  policy observation chat-buffer)

(defun ende-compact-start (job policy)
  "Create JOB's work usage state for POLICY, shared across turns in a chat."
  (ende-compact-state-create
   :policy policy :chat-buffer (and (eq (ende-job-type job) 'chat)
                                    (ende-target-p (ende-job-target job))
                                    (ende-target-buffer (ende-job-target job)))))

(defun ende-compact--work-profile (profile)
  "Return the part of PROFILE used to compare measured work requests.
Job ownership, credential handles and the image-generation profile can change
between questions while the main model receives the same input."
  (cl-loop for (key value) on profile by #'cddr
           unless (memq key '(:job-id :credential-binding :codex-binding :image-profile))
           append (list key value)))

(defun ende-compact-observe (state profile-snapshot messages usage)
  "Record work USAGE and immutable MESSAGES in STATE.
Take ownership of PROFILE-SNAPSHOT, detached before dispatch."
  (let ((record (when-let* ((tokens (ende-compact-input-tokens usage (plist-get profile-snapshot :api))))
                  (list :profile (ende-compact--work-profile profile-snapshot)
                        :messages messages :tokens tokens))))
    (if (buffer-live-p (ende-compact-state-chat-buffer state))
        (with-current-buffer (ende-compact-state-chat-buffer state) (setq ende-compact--last-chat-observation record))
      (setf (ende-compact-state-observation state) record))))

(defun ende-compact--take-observation (state)
  "Consume STATE's work observation before starting another request."
  (if (buffer-live-p (ende-compact-state-chat-buffer state))
      (with-current-buffer (ende-compact-state-chat-buffer state)
        (prog1 ende-compact--last-chat-observation (setq ende-compact--last-chat-observation nil)))
    (prog1 (ende-compact-state-observation state) (setf (ende-compact-state-observation state) nil))))

(defun ende-compact--text-assistant-p (message)
  "Whether MESSAGE is an assistant turn we can encode without reading files."
  (and (equal (ende-content-role message) "assistant")
       (let ((body (ende-content-body message)))
         (or (stringp body) (cl-every (lambda (part) (eq (plist-get part :type) :text)) body)))))

(defun ende-compact--wire-turn (messages profile)
  "Return PROFILE's encoded assistant MESSAGES as a comparable JSON array."
  (let ((rows (pcase-exhaustive (plist-get profile :api)
                ('openai-chat-completions (ende-llm--request-messages messages profile))
                ('openai-responses (ende-codex--request-messages messages profile))
                ('anthropic-messages (alist-get :messages (ende-messages--request-body messages profile))))))
    (ende-protocol-json-read-string (json-encode (vconcat rows)))))

(defun ende-compact--work-prefix-p (previous messages profile)
  "Whether PREVIOUS is a prefix of MESSAGES for PROFILE, including rebuilt turns."
  (catch 'changed
    (while previous
      (if (and messages (ende-protocol-json-equal-p (car previous) (car messages)))
          (setq previous (cdr previous) messages (cdr messages))
        ;; Org can split native reasoning and calls into several assistant messages.
        (let ((old (cl-loop while (ende-compact--text-assistant-p (car previous)) collect (pop previous)))
              (new (cl-loop while (ende-compact--text-assistant-p (car messages)) collect (pop messages))))
          (unless (and (or old new)
                       (ignore-errors ; unavailable native history is not a match
                         (ende-protocol-json-equal-p (ende-compact--wire-turn old profile)
                                                     (ende-compact--wire-turn new profile))))
            (throw 'changed nil)))))
    t))

(defun ende-compact--finish (job generation resume)
  "Run RESUME only in JOB's original GENERATION, even after a scheduler turn."
  (let ((phase ende-tools--request-phase))
    (ende-job-finish-compaction
     job (lambda ()
           (when (ende-job-execution-current-p job generation)
             (let ((ende-tools--request-phase phase))
               (ende--call-with-job-error job resume)))))))

(defun ende-compact--prepare (job messages record callbacks send present)
  "Check RECORD against JOB's MESSAGES after admission for compaction.
Use PRESENT for the wire input and CALLBACKS for the checkpoint before SEND."
  ;; Suspension starts a new execution, so capture its identity here.
  (let* ((generation (or (ende-job-execution-generation job) 0))
         (profile (ende-job-profile job))
         (input (if present (funcall present messages) messages)))
    (if (not (and (ende-protocol-json-equal-p (ende-compact--work-profile profile) (plist-get record :profile))
                  (ende-compact--work-prefix-p (plist-get record :messages) input profile)))
        (ende-compact--finish job generation (lambda () (funcall send messages)))
      (let ((profile (ende-provider-config-copy profile))
            (snapshot (funcall (plist-get callbacks :compaction-context) job messages)))
        (setf (plist-get snapshot :tokens-before) (plist-get record :tokens))
        (cl-labels ((resume (summary metadata)
                      (unless (ende-protocol-json-equal-p profile (ende-job-profile job))
                        (error "Compaction request changed while summarizing"))
                      (setf (plist-get snapshot :compact-response)
                            (list :request-phase 'compact
                                  :metadata (ende-provider-response-metadata profile nil metadata)
                                  :duration-ms (plist-get metadata :duration-ms)
                                  :duration-kind (plist-get metadata :duration-kind)))
                      (funcall send (funcall (plist-get callbacks :apply-compaction) job snapshot summary))))
          (ende-compact-summarize
           job input
           (lambda (summary metadata)
             (ende-compact--finish job generation (lambda () (resume summary metadata))))
           (lambda (failure) (ende-job-fail job failure))))))))

(defun ende-compact-before-send (job messages state callbacks send &optional present)
  "Gate one pending work send with STATE and context CALLBACKS.
Call SEND with the original input unless matching reported work usage exceeds
the threshold.  In that case summarize the full input once, apply the fence,
and send its replacement.  A failed summary never resumes work.  PRESENT
adds work-time capabilities to the wire input, not to the stored sources."
  (let* ((refresh (plist-get callbacks :refresh-context))
         (messages (if refresh (funcall refresh job messages) messages))
         (record (ende-compact--take-observation state))
         (tokens (plist-get record :tokens))
         (threshold (and tokens (ende-compact-threshold (ende-job-profile job) (ende-compact-state-policy state)))))
    (if (and threshold (> tokens threshold))
        (let ((phase ende-tools--request-phase))
          (ende-job-start-compaction
           job (lambda ()
                 (let ((ende-tools--request-phase phase))
                   (ende-compact--prepare job messages record callbacks send present)))))
      (funcall send messages))))

(provide 'ende-compact)
;;; ende-compact.el ends here
