;;; ende-compact.el --- Context budgeting for Ende -*- lexical-binding: t; -*-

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

;; Context budgets and isolated asynchronous history summarization.

;;; Code:

(require 'cl-lib)
(require 'ende-provider)
(require 'ende-operations)
(require 'ende-chat-config)

(defcustom ende-chat-compact-instruction
  "Summarize the conversation for continued work. Preserve the user's goals,
requirements and preferences, decisions and their rationale, important facts
and identifiers, current progress, unresolved questions, and next steps.
Merge earlier summaries with subsequent information, keeping corrections and
discarding superseded details. Be concise but self-contained."
  "Default compaction instructions when the instruction section has no body."
  :type 'string
  :group 'ende)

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
future requests. Return only the summary body; the application supplies its
title.\n\n"
   ende-chat--org-format)
  "System prompt for context compaction.")

(defcustom ende-auto-compact nil
  "Chat compaction policy, or nil to disable automatic compaction.
Use (:tokens N) or (:percent P :fallback-tokens N).  N is a positive
integer; P is strictly between zero and 100.  The fallback applies
when model capacity is unknown.  After an attempt resumes work on the
same context, retry when new input fills the gap from the 60% target
to the trigger, the usable input ceiling is reached, or the request
exceeds `ende-max-request-chars'.  Without a known capacity the trigger
is also the ceiling."
  :type '(choice (const :tag "Disabled" nil)
                 (plist :tag "Policy" :options (:tokens :percent :fallback-tokens)))
  :group 'ende)

(defcustom ende-agent-auto-compact nil
  "Agent compaction policy, independent of `ende-auto-compact'.
Use the same policy forms and retry rules; nil disables agent compaction."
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

(defun ende-compact-budget (profile policy)
  "Return :trigger, :capacity and :target for resolved PROFILE and POLICY.
Nil POLICY disables budgeting.  Explicit profile limits precede the
selected model's unexpired cached metadata; no discovery is started.
An explicit :context-window overrides all cached size limits.
Capacity is the usable input ceiling, or nil when unknown.  A context
window reserves the actual requested :output-tokens, not the model's
:max-output-tokens.  A separate input limit also caps usable capacity.
Anthropic input-only limits reserve :output-tokens too, since input and
output share context; input and output maxima are never added together.
Codex does not enforce :output-tokens: reserve 20% of known capacity as
conservative headroom instead, not as a guaranteed output allowance.
A percentage uses the full context window (or input-only limit), capped
at usable capacity.  Unknown capacity uses :fallback-tokens.  Absolute
triggers are also capped.  Target is floor(60% of trigger); exhausted
capacity yields zero.  These are estimates, not context-fit guarantees."
  (when (ende-compact--validate-policy policy)
    (let* ((explicit-window (ende-compact--positive (plist-get profile :context-window)))
           (model (plist-get profile :model))
           (detail (and (not explicit-window) model
                        (cl-find model (ende-provider-model-details profile)
                                 :key (lambda (item) (plist-get item :id))
                                 :test #'equal)))
           (window (or explicit-window
                       (ende-compact--positive (plist-get detail :context-window))))
           (input (or (ende-compact--positive (plist-get profile :max-input-tokens))
                      (ende-compact--positive (plist-get detail :max-input-tokens))))
           (basis (or window input))
           (codex (eq (plist-get profile :service) 'openai-codex))
           (reserve (if codex
                        (if basis (ceiling basis 5) 0)
                      (or (ende-compact--positive (plist-get profile :output-tokens)) 0)))
           (capacity (cond (window (max 0 (- window reserve)))
                           (input (if (or codex (eq (plist-get profile :api) 'anthropic-messages))
                                      (max 0 (- input reserve))
                                    input))))
           (trigger (or (plist-get policy :tokens)
                        (and basis (floor (* basis (plist-get policy :percent)) 100))
                        (plist-get policy :fallback-tokens))))
      (when (and capacity input) (setq capacity (min capacity input)))
      (when capacity (setq trigger (min trigger capacity)))
      (list :trigger trigger :capacity capacity :target (floor (* trigger 60) 100)))))

(defun ende-compact--usage-count (usage key &optional default)
  "Return nonnegative integer KEY from USAGE, or DEFAULT if absent."
  (let ((value (ende--usage-get usage key)))
    (if (null value) default
      (and (integerp value) (>= value 0) value))))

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

(defun ende-compact--field (object key)
  "Return keyword KEY from a plist, JSON object or wire alist OBJECT."
  (cond
   ((hash-table-p object) (ende--usage-get object key))
   ((and (consp object) (proper-list-p object))
    (if (keywordp (car object)) (plist-get object key)
      (when (consp (car object))
        (or (alist-get key object)
            (cdr (assoc (substring (symbol-name key) 1) object))))))))

(defun ende-compact-estimate (messages tool-definitions)
  "Estimate input tokens for full MESSAGES and TOOL-DEFINITIONS.
Count text at one token per three bytes plus structural overhead,
including system text, reasoning, tool calls/results and tool schemas.
Images and unresolved sources reserve 16384 tokens each without reading
files or decoding payloads.  Restored provider items are sized from their
contents, like live items.  Unresolved opaque references reserve 16384 each.
Encrypted reasoning and signatures are bounded to 1024..16384 tokens.
Deep or cyclic structures stop at depth 32 with a 16384-token allowance.
This conservative heuristic is not a tokenizer or a context-fit guarantee."
  (cl-labels
      ((text (value) (ceiling (string-bytes value) 3))
       (field (key value depth)
         (+ 4
            (cond
             ((and (member key '(:protocol-opaque "protocol-opaque"))
                   (not (hash-table-p value)))
              (* 16384 (if (proper-list-p value) (length value) 1)))
             ((member key '(:encrypted_content "encrypted_content" :signature "signature"))
              (if (stringp value) (min 16384 (max 1024 (text value))) 16384))
             (t (+ (walk key depth) (walk value depth))))))
       (walk (value depth)
         (cond
          ((null value) 0)
          ((stringp value)
           (if (string-prefix-p "data:image/" value) 16384 (text value)))
          ((>= depth 32) 16384)
          ((member (ende-compact--field value :type)
                   '(:image :source "image" "input_image" "image_url" "base64" "redacted_thinking"))
           16384)
          ((hash-table-p value)
           (let ((count 4))
             (maphash (lambda (key item)
                        (cl-incf count (field key item (1+ depth)))) value)
             count))
          ((vectorp value)
           (+ 4 (cl-loop for item across value sum (walk item (1+ depth)))))
          ((and (consp value) (proper-list-p value))
           (+ 4 (if (keywordp (car value))
                    (cl-loop for (key item) on value by #'cddr
                             sum (field key item (1+ depth)))
                  (cl-loop for item in value sum (walk item (1+ depth))))))
          ((consp value) (field (car value) (cdr value) (1+ depth)))
          (t 4))))
    (+ 16 (walk messages 0) (walk tool-definitions 0))))

(defun ende-compact--summary (result)
  "Return usable summary text from RESULT, or signal a semantic failure.
Inspect normalized fields and retained provider items, not just visible text."
  (cl-labels
      ((check (value depth)
         (when (> depth 32) (error "Compaction result is too deeply nested"))
         (when (or (consp value) (hash-table-p value))
           (let ((finish (or (ende-compact--field value :finish-reason)
                             (ende-compact--field value :finish_reason)
                             (ende-compact--field value :stop_reason)))
                 (status (ende-compact--field value :status))
                 (type (ende-compact--field value :type)))
             (when (or (ende-compact--field value :tool-calls)
                       (ende-compact--field value :tool_calls)
                       (ende-compact--field value :function_call)
                       (member type '("function_call" "tool_use")))
               (error "Compaction requested tools; no tools were executed"))
             (when (or (ende-compact--field value :refusal)
                       (ende-compact--field value :error)
                       (ende-compact--field value :incomplete_details)
                       (ende-compact--field value :incomplete-details)
                       (member type '("refusal" :refusal))
                       (and status (not (equal status "completed")))
                       (and finish (not (member finish '("stop" "end_turn" "stop_sequence")))))
               (error "Compaction response was refused or incomplete"))))
         (cond
          ((hash-table-p value)
           (maphash (lambda (_key item) (check item (1+ depth))) value))
          ((vectorp value) (mapc (lambda (item) (check item (1+ depth))) value))
          ((consp value)
           (if (proper-list-p value)
               (dolist (item value) (check item (1+ depth)))
             (check (car value) (1+ depth))
             (check (cdr value) (1+ depth)))))))
    (unless (stringp result) (check result 0)))
  (let ((text (ende--result-content
               (if (stringp result) (list :content result) result))))
    (unless (and (stringp text) (not (string-blank-p text)))
      (error "Compaction returned no summary text"))
    (string-trim text)))

(defun ende-compact--controls (instructions)
  "Return the trailing summary INSTRUCTIONS and empty capabilities snapshot."
  (list
   (cons "user"
         (concat ende-chat--compact-system "\n\n"
                 (or instructions ende-chat-compact-instruction) "\n\nDo not call any tools."))
   (ende-content-capabilities
    (ende-chat-config-capabilities '(:access-policy (:active-tools nil))))))

(defun ende-compact--metadata (result metadata usage)
  "Combine streamed METADATA and USAGE with the completed summary RESULT."
  (ende-plist-merge
   (ende-plist-merge metadata (when usage (list :usage usage)))
   (unless (stringp result)
     (cl-loop for key in '(:thinking :usage :model :provider :duration-ms)
              when (plist-member result key) append (list key (plist-get result key))))))

(defun ende-compact-summarize (job messages on-done on-error &optional instructions)
  "Summarize JOB's complete native MESSAGES in one request.
Append INSTRUCTIONS (default `ende-chat-compact-instruction') and a capability
snapshot denying all tools.  Preserve the work profile and tool definitions.
Only status events reach JOB.  Call ON-DONE with the summary and its private
metadata, or ON-ERROR with the failure.  Never finish JOB or edit its history."
  (let* ((generation (or (ende-job-execution-generation job) 0))
         ;; A synchronous provider can resume work before its tool gate unwinds.
         (caller-phase ende-tools--request-phase)
         metadata usage
         (callbacks
          (ende--llm-callbacks
           job
           (lambda (result)
             (let ((ende-tools--request-phase caller-phase))
               (condition-case value
                   (list (ende-compact--summary result) (ende-compact--metadata result metadata usage))
                 ((error quit) (funcall on-error value))
                 (:success (apply on-done value)))))
           (lambda (failure)
             (let ((ende-tools--request-phase caller-phase)) (funcall on-error failure)))
           (lambda (event)
             (pcase (plist-get event :type)
               (:metadata (setq metadata (ende-plist-merge metadata (plist-get event :metadata))))
               (:usage (setq usage (plist-get event :usage)))
               (:status (ende--handle-llm-event job event generation))))
           (plist-get (ende-job-instruction job) :check-input))))
    (condition-case failure
        (let ((request (append messages (ende-compact--controls instructions)))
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
  policy observation chat-buffer
  (sizes (make-hash-table :test #'eq :weakness 'key))
  definitions definitions-size retry-base)

(defun ende-compact-start (job policy)
  "Create JOB's budget state for POLICY, retaining measured chat history."
  (let ((buffer (and (eq (ende-job-type job) 'chat)
                     (ende-target-p (ende-job-target job))
                     (ende-target-buffer (ende-job-target job)))))
    (ende-compact-state-create
     :policy policy :chat-buffer buffer
     :observation (and (buffer-live-p buffer)
                       (copy-sequence (buffer-local-value 'ende-compact--last-chat-observation buffer))))))

(defun ende-compact-size (state messages definitions)
  "Estimate MESSAGES and DEFINITIONS, reusing STATE's immutable message sizes."
  (unless (and (ende-compact-state-definitions-size state)
               (ende-protocol-json-equal-p definitions (ende-compact-state-definitions state)))
    (setf (ende-compact-state-definitions state) definitions
          (ende-compact-state-definitions-size state)
          (ende-compact-estimate nil definitions)))
  (+ (ende-compact-state-definitions-size state) (if messages 4 0)
     (cl-loop for message in messages
              sum (or (gethash message (ende-compact-state-sizes state))
                      (puthash message (- (ende-compact-estimate (list message) nil) 20)
                               (ende-compact-state-sizes state))))))

(defun ende-compact--work-profile (profile)
  "Return the part of PROFILE used to compare measured work requests.
Job ownership, credential handles and the image-generation profile can change
between questions while the main model receives the same input."
  (cl-loop for (key value) on profile by #'cddr
           unless (memq key '(:job-id :credential-binding :codex-binding :image-profile))
           append (list key value)))

(defun ende-compact-observe (state profile messages usage)
  "Save the latest work request's USAGE and immutable input in STATE."
  (setf (ende-compact-state-observation state)
        (when-let* ((tokens (ende-compact-input-tokens usage (plist-get profile :api))))
          (list :profile (ende-provider-config-copy (ende-compact--work-profile profile))
                :messages messages :tokens tokens
                :size (ende-compact-size state messages (plist-get profile :tool-definitions)))))
  (when (and (ende-compact-state-observation state)
             (buffer-live-p (ende-compact-state-chat-buffer state)))
    (with-current-buffer (ende-compact-state-chat-buffer state)
      (setq ende-compact--last-chat-observation (ende-compact-state-observation state)))))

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

(defun ende-compact--prefix-size (state record profile messages)
  "Return RECORD's raw size in MESSAGES for PROFILE, or nil if not a prefix.
Rebase the estimate when Org rebuilds the same provider input in a
different representation.  Only newly appended messages count as growth."
  (when (and record (ende-protocol-json-equal-p profile (plist-get record :profile)))
    (let ((previous (plist-get record :messages)) (rest messages) rebuilt)
      (catch 'changed
        (while previous
          (if (and rest (ende-protocol-json-equal-p (car previous) (car rest)))
              (setq previous (cdr previous) rest (cdr rest))
            ;; Org can split native reasoning and calls into several assistant messages.
            (let ((old (cl-loop while (ende-compact--text-assistant-p (car previous)) collect (pop previous)))
                  (new (cl-loop while (ende-compact--text-assistant-p (car rest)) collect (pop rest))))
              (unless (and (or old new)
                           (ignore-errors ; unavailable native history is not a match
                             (ende-protocol-json-equal-p (ende-compact--wire-turn old profile)
                                                         (ende-compact--wire-turn new profile))))
                (throw 'changed nil))
              (setq rebuilt t))))
        (when rebuilt
          (let ((prefix (cl-ldiff messages rest)))
            (setf (plist-get record :messages) prefix
                  (plist-get record :size) (ende-compact-size state prefix (plist-get profile :tool-definitions)))))
        (plist-get record :size)))))

(defun ende-compact-work-size (state profile messages &optional estimate)
  "Calibrate the raw ESTIMATE for MESSAGES with STATE's work usage on PROFILE.
Compute ESTIMATE when omitted."
  (let ((size (or estimate (ende-compact-size state messages (plist-get profile :tool-definitions))))
        (observation (ende-compact-state-observation state)))
    (if-let* ((base-size (ende-compact--prefix-size
                          state observation (ende-compact--work-profile profile) messages)))
        (+ (plist-get observation :tokens) (max 0 (- size base-size)))
      (setf (ende-compact-state-observation state) nil)
      size)))

(defun ende-compact-tokens-before (snapshot)
  "Return the estimated input tokens before compacting SNAPSHOT.
Prefer the automatic gate's usage-calibrated size when available."
  (or (plist-get snapshot :tokens-before)
      (ende-compact-estimate (plist-get snapshot :messages)
                             (plist-get (ende-job-profile (plist-get snapshot :job)) :tool-definitions))))

(defun ende-compact--retry-base-size (state profile messages)
  "Return the raw size of the input last sent after an attempt, if still valid.
Forget STATE's baseline when PROFILE or the MESSAGES prefix changes."
  (or (ende-compact--prefix-size state (ende-compact-state-retry-base state) profile messages)
      (setf (ende-compact-state-retry-base state) nil)))

(defun ende-compact-before-send (job messages state callbacks send)
  "Gate one pending work send with STATE and context CALLBACKS.
SEND accepts the validated replacement or original input, without rechecking.
After an attempt, wait for the trigger-to-target gap in new input before a
soft retry.  Always attempt compaction at the input ceiling (the trigger if
capacity is unknown), or above the character limit.  Adapters own persistence;
failure never changes history."
  (let* ((refresh (plist-get callbacks :refresh-context))
         (messages (if refresh (funcall refresh job messages) messages))
         (profile (ende-provider-config-copy (ende-job-profile job)))
         (definitions (plist-get profile :tool-definitions))
         (budget (ende-compact-budget profile (ende-compact-state-policy state)))
         (raw-size (ende-compact-size state messages definitions))
         (size (ende-compact-work-size state profile messages raw-size))
         (trigger (plist-get budget :trigger))
         (target (plist-get budget :target))
         (capacity (plist-get budget :capacity))
         (ceiling (or capacity trigger))
         (generation (or (ende-job-execution-generation job) 0))
         (base-size (ende-compact--retry-base-size state profile messages))
         snapshot include-recent)
    (cl-labels
        ((current ()
           (unless (and (ende-job-execution-current-p job generation)
                        (ende-protocol-json-equal-p profile (ende-job-profile job)))
             (error "Compaction request changed while summarizing")))
         (resume (input estimate)
           (setf (ende-compact-state-retry-base state)
                 (list :profile profile :messages input :size estimate))
           (funcall send input))
         (failed (failure)
           (ende--call-with-job-error
            job
            (lambda ()
              (current)
              (if-let* ((validate (and snapshot (plist-get callbacks :validate-compaction))))
                  (funcall validate job snapshot)
                (when (and refresh
                           (not (ende-protocol-json-equal-p messages (funcall refresh job messages))))
                  (error "Compaction context changed while summarizing")))
              (let* ((char-error (ende--request-char-error messages))
                     (reason (format "Automatic compaction: input about %d tokens; trigger %d; capacity %s: %s"
                                     size trigger (or capacity "unknown")
                                     (ende-error-display-message failure))))
                (if (and (not char-error) capacity (<= size capacity))
                    (progn
                      (display-warning 'ende reason)
                      (resume messages raw-size))
                  (error "%s" (if char-error (concat reason "; " char-error) reason)))))))
         (accept (summary &optional _metadata)
           (ende--call-with-job-error
            job
            (lambda ()
              (current)
              (let* ((candidate (funcall (plist-get callbacks :compaction-messages)
                                         snapshot summary include-recent))
                     (candidate-size (ende-compact-size state candidate definitions))
                     (char-error (ende--request-char-error candidate)))
                (when (and include-recent (or char-error (> candidate-size ceiling)))
                  (setq include-recent nil
                        candidate (funcall (plist-get callbacks :compaction-messages)
                                           snapshot summary nil)
                        candidate-size (ende-compact-size state candidate definitions)
                        char-error (ende--request-char-error candidate)))
                (if (or char-error (not (< candidate-size raw-size))
                        (> candidate-size ceiling))
                    (failed (or char-error (format "Replacement needs about %d tokens; no useful fitting reduction"
                                                   candidate-size)))
                  ;; Persistence errors, including stale sources, must never fall back.
                  (let ((applied (funcall (plist-get callbacks :apply-compaction)
                                          job snapshot summary include-recent)))
                    (unless (ende-protocol-json-equal-p candidate applied)
                      (error "Compaction adapter changed its validated candidate"))
                    (setf (ende-compact-state-observation state) nil)
                    (resume applied candidate-size))))))))
      (if (and (not (ende--request-char-error messages))
               (or (< size trigger)
                   (and base-size (< size ceiling) (< (- raw-size base-size) (- trigger target)))))
          (funcall send messages)
        (let ((failure
               (condition-case caught
                   (progn
                     (setq snapshot (funcall (plist-get callbacks :compaction-context) job messages))
                     (setf (plist-get snapshot :tokens-before) size)
                     (let* ((retained (plist-get snapshot :retained))
                            (recent (plist-get snapshot :recent))
                            (fixed (ende-compact-size state retained definitions))
                            (with-recent (ende-compact-size state (append retained recent) definitions)))
                       (when (>= (+ fixed 64) ceiling)
                         (error "Protected task, system and schemas need about %d tokens" fixed))
                       (setq include-recent (and recent (<= (+ with-recent 64) target))))
                     nil)
                 (error caught))))
          (if failure (failed failure)
            (ende-compact-summarize job messages #'accept #'failed)))))))

(provide 'ende-compact)
;;; ende-compact.el ends here
