;;; ende-work-buffer.el --- Disposable transcript inspection -*- lexical-binding: t; -*-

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

;; Disposable transcript inspection for Ende.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'org)
(require 'subr-x)
(require 'ende-content)
(require 'ende-org)
(require 'ende-provider)
(require 'ende-render)
(require 'ende-queue)
(require 'ende-transcript)
(require 'ende-tool-store)

(declare-function ende-queue-ui-return-from-work "ende-queue-ui" (job))
(declare-function ende-queue-ui-guide-job "ende-queue-ui" (job &optional voice))
(declare-function ende-queue-ui-confirm-cancellation "ende-queue-ui" (ids &optional prompt))

(cl-defstruct (ende-work-buffer--section
               (:constructor ende-work-buffer--make-section))
  entry response start body-start body-end heading
  payload-start payload-end cursor
  (revision 0) presentation stale)

(defvar ende-work-buffer--viewers (make-hash-table :test #'eq)
  "Transcripts with live, disposable viewers.")
(defvar ende-work-buffer--presentations (make-hash-table :test #'eq :weakness 'key)
  "Disposable presentations retained while their transcripts are reachable.")
(defvar-local ende-work-buffer--render-cache nil)
(defvar-local ende-work-buffer--fontifier nil)
(defvar-local ende-work-buffer--stream-buffer nil)
(defvar-local ende-work-buffer--stream-owner nil)
(defvar-local ende-work-buffer--stream-round nil)
(defvar-local ende-work-buffer--job nil)
(defvar-local ende-work-buffer--transcript nil)
(defvar-local ende-work-buffer--sections nil)
(defvar-local ende-work-buffer--responses nil)
(defvar-local ende-work-buffer--rounds nil)
(defvar-local ende-work-buffer--metadata nil)
(defvar-local ende-work-buffer--dependents nil)
(defvar-local ende-work-buffer--task nil)
(defconst ende-work-buffer--refresh-delay 0.1)
(defconst ende-work-buffer--batch-size 32
  "Maximum history entries to paint in one refresh.")
(defconst ende-work-buffer--batch-seconds 0.006
  "Soft time budget for painting history between editor turns.")
(defvar-local ende-work-buffer--refresh-timer nil)
(defvar-local ende-work-buffer--pending nil)
(defvar-local ende-work-buffer--pending-order nil)
(defvar-local ende-work-buffer--backlog nil
  "History entries awaiting display in first-observation order.")
(defvar-local ende-work-buffer--backlog-tail nil
  "Last cons of `ende-work-buffer--backlog', or nil when empty.")
(defvar-local ende-work-buffer--changes nil
  "Coalesced change for each entry in the history backlog.")
(defvar-local ende-work-buffer--rendering nil)

(define-minor-mode ende-work-buffer-mode
  "Inspect a job transcript with ordinary, read-only Org navigation.
Use TAB to fold, r to inspect original data, and s to toggle live streaming.
Use i/I to type guidance or v/V to dictate and edit it for this job.
Use k/K to cancel this job and its live descendants.
Use q to kill the viewer and return to the swarm or queue dashboard."
  :lighter " Work"
  :keymap (make-sparse-keymap)
  (when ende-work-buffer-mode
    (add-to-invisibility-spec 'ende-work-buffer-hidden)
    (unless (eq font-lock-fontify-region-function #'ende-work-buffer--fontify-region)
      (setq-local ende-work-buffer--fontifier font-lock-fontify-region-function)
      (setq-local font-lock-fontify-region-function #'ende-work-buffer--fontify-region))
    (font-lock-mode 1))
  (read-only-mode (if ende-work-buffer-mode 1 -1)))

(define-key ende-work-buffer-mode-map (kbd "q") #'ende-work-buffer-quit)
(define-key ende-work-buffer-mode-map (kbd "r") #'ende-work-buffer-inspect-raw)
(define-key ende-work-buffer-mode-map (kbd "s") #'ende-work-buffer-toggle-stream)
(define-key ende-work-buffer-mode-map (kbd "i") #'ende-work-buffer-inject-guidance)
(define-key ende-work-buffer-mode-map (kbd "I") #'ende-work-buffer-inject-guidance)
(define-key ende-work-buffer-mode-map (kbd "v") #'ende-work-buffer-voice-guidance)
(define-key ende-work-buffer-mode-map (kbd "V") #'ende-work-buffer-voice-guidance)
(define-key ende-work-buffer-mode-map (kbd "k") #'ende-work-buffer-cancel)
(define-key ende-work-buffer-mode-map (kbd "K") #'ende-work-buffer-cancel)

(defun ende-work-buffer--one-line (value)
  "Make VALUE safe for a host-owned heading."
  (replace-regexp-in-string "[[:cntrl:]]" " " (ende-work-buffer--bounded value)))

(defun ende-work-buffer--bounded (text)
  "Bound TEXT before doing heading work."
  (let ((text (or text "")))
    (substring text 0 (min 180 (length text)))))

(defun ende-work-buffer--fontify-region (start end &optional loudly)
  "Fontify START to END normally, then restore generated presentation spans.
LOUDLY is passed to the buffer's original fontifier."
  (let ((bounds (funcall ende-work-buffer--fontifier start end loudly)))
    (when (eq (car-safe bounds) 'jit-lock-bounds)
      (setq start (min start (cadr bounds)) end (max end (cddr bounds))))
    (with-silent-modifications
      ;; Walk each property separately so line-number faces don't restart a
      ;; search for the next hidden comma on every line.
      (dolist (property '(ende-work-buffer-hidden ende-render-face))
        (let ((pos start))
          (while (< pos end)
            (let ((next (next-single-property-change pos property nil end))
                  (value (get-text-property pos property)))
              (when value
                (if (eq property 'ende-render-face)
                    (add-face-text-property pos next value)
                  (put-text-property pos next 'invisible 'ende-work-buffer-hidden)))
              (setq pos next))))))
    bounds))

(defun ende-work-buffer--hidden (text)
  "Mark generated TEXT as invisible without an ellipsis."
  (propertize text 'ende-work-buffer-hidden t 'invisible 'ende-work-buffer-hidden))

(defun ende-work-buffer--presentation (entry change)
  "Return ENTRY's cached presentation, invalidating only for relevant CHANGE."
  (let* ((data (ende-transcript-entry-data entry))
         (kind (ende-transcript-entry-kind entry))
         (call (plist-get data :call))
         (name (or (plist-get call :name) "tool"))
         (status (ende-transcript-entry-status entry))
         (arguments (and (eq kind 'tool-result) (plist-get call :arguments)))
         (web-metrics (and (eq kind 'tool-result) (plist-get data :web-metrics)))
         (signature (list ende-render-generation kind name status arguments
                          (plist-get data :normalized) web-metrics))
         (id (ende-transcript-entry-id entry))
         (cached (gethash id ende-work-buffer--render-cache)))
    (if (and (eq change 'metadata) (equal signature (car cached)))
        (nth 2 cached)
      (let ((raw (unless (and (eq change 'restore) (not cached))
                   (ende-work-buffer--raw-payload entry))))
        (cond
         ((and (equal signature (car cached)) (equal raw (nth 1 cached))) (nth 2 cached))
         ((eq change 'restore)
          (list :summary "preparing view" :body "" :folded (not (eq kind 'text)) :pending t))
         (t
          (let ((presentation
                 (cond
                  ((and (null raw) (memq kind '(tool-call tool-result)))
                   '(:summary "payload unavailable" :body "" :state neutral :folded t))
                  ((eq kind 'tool-call) (ende-render-tool-request name raw))
                  ((eq kind 'tool-result) (ende-render-tool-response name raw arguments web-metrics))
                  ((eq kind 'text)
                   (let* ((content (if (and (string-blank-p (or raw ""))
                                            (plist-get data :normalized))
                                       (or (plist-get (plist-get data :normalized) :content) raw "")
                                     raw))
                          (reply (and (eq status 'complete) (ende-render-reply content))))
                     (list :body (if reply
                                     (concat (plist-get reply :summary) "\n\n" (plist-get reply :body))
                                   (ende-render-readable content))
                           :folded nil)))
                  (t (list :body (or raw "") :folded t)))))
            (puthash id (list signature raw presentation) ende-work-buffer--render-cache)
            presentation)))))))

(defun ende-work-buffer--payload-text (payload)
  "Return a textual representation of original semantic PAYLOAD."
  (cond ((stringp payload) payload)
        ((or (hash-table-p payload) (vectorp payload))
         (json-serialize payload :null-object nil :false-object :false))
        ((null payload) "")
        (t (pp-to-string payload))))

(defun ende-work-buffer--remember-position (position &optional follow)
  "Remember POSITION relative to its section, following insertions if FOLLOW."
  (let* ((section (get-text-property position 'ende-work-buffer-section))
         (body (and section
                    (>= position (ende-work-buffer--section-body-start section)))))
    (list (and follow (= position (point-max))) (copy-marker position follow) section body
          (and section
               (- position (if body (ende-work-buffer--section-body-start section)
                             (ende-work-buffer--section-start section))))
          (and section (if body (ende-work-buffer--section-revision section)
                         (ende-work-buffer--section-heading section))))))

(defun ende-work-buffer--restore-position (saved)
  "Resolve and release a SAVED reader position."
  (pcase-let ((`(,following ,marker ,section ,body ,offset ,revision) saved))
    (prog1
        (cond
         (following (point-max))
         ((and section
               (equal revision (if body (ende-work-buffer--section-revision section)
                                 (ende-work-buffer--section-heading section))))
          (marker-position marker))
         ((and section (marker-buffer (ende-work-buffer--section-start section)))
          (min (+ (if body (ende-work-buffer--section-body-start section)
                    (ende-work-buffer--section-start section)) offset)
               (if body (ende-work-buffer--section-body-end section)
                 (1- (ende-work-buffer--section-body-start section)))))
         (t (marker-position marker)))
      (set-marker marker nil))))

(defun ende-work-buffer--update (function)
  "Apply presentation FUNCTION without moving readers or rebuilding the buffer."
  (let ((position (ende-work-buffer--remember-position (point) t))
        (windows (mapcar
                  (lambda (window)
                    (list window
                          (ende-work-buffer--remember-position (window-point window) t)
                          (ende-work-buffer--remember-position (window-start window))))
                  (get-buffer-window-list (current-buffer) nil t)))
        (inhibit-read-only t))
    (unwind-protect
        (save-restriction
          (widen)
          (org-fold-core-ignore-fragility-checks
            (funcall function))
          (set-buffer-modified-p nil))
      (goto-char (ende-work-buffer--restore-position position))
      (dolist (state windows)
        (pcase-let ((`(,window ,saved-point ,saved-start) state))
          (let ((point (ende-work-buffer--restore-position saved-point))
                (start (ende-work-buffer--restore-position saved-start)))
            (when (window-live-p window)
              (set-window-start window start t)
              (set-window-point window point))))))))

(defun ende-work-buffer--insert (section text)
  "Insert new TEXT with SECTION's inspection properties."
  (let ((start (point)))
    (insert text)
    ;; Annotate in place, without copying or mutating a cached body.
    (with-silent-modifications
      (add-text-properties
       start (point) (list 'ende-work-buffer-section section
                           'ende-work-buffer-entry (ende-work-buffer--section-entry section)
                           'rear-nonsticky '(ende-work-buffer-section ende-work-buffer-entry))))))

(defun ende-work-buffer--escape-example (text)
  "Escape complete Org example TEXT, hiding only the generated commas."
  ;; Replace the empty group after indentation, before any literal commas.
  (replace-regexp-in-string
   (rx line-start (* (any " \t")) (group) (* ",") (or "*" "#+"))
   (ende-work-buffer--hidden ",") text t t 1))

(defun ende-work-buffer--replace-example (section text)
  "Initially render or replace SECTION's example with raw TEXT."
  (let ((folded (ende-work-buffer--folded-p section))
        (start (marker-position (ende-work-buffer--section-start section)))
        (begin (marker-position (ende-work-buffer--section-body-start section))))
    (delete-region begin (ende-work-buffer--section-body-end section))
    (goto-char begin)
    (ende-work-buffer--insert section (ende-work-buffer--hidden "#+begin_example\n"))
    (set-marker (ende-work-buffer--section-payload-start section) (point))
    (ende-work-buffer--insert section (ende-work-buffer--escape-example (or text "")))
    (let ((end (point)))
      (unless (eq (char-before) ?\n) (ende-work-buffer--insert section "\n"))
      (ende-work-buffer--insert section (concat (ende-work-buffer--hidden "#+end_example\n") "\n"))
      (set-marker (ende-work-buffer--section-payload-end section) end))
    (set-marker (ende-work-buffer--section-body-start section) begin)
    (set-marker (ende-work-buffer--section-body-end section) (point))
    (cl-incf (ende-work-buffer--section-revision section))
    (set-marker (ende-work-buffer--section-start section) start)
    (when folded
      (save-excursion
        (goto-char (ende-work-buffer--section-start section))
        (org-fold-hide-subtree)))))

(defun ende-work-buffer--folded-p (section)
  "Return whether SECTION's body is folded."
  (save-excursion
    (goto-char (ende-work-buffer--section-start section))
    (org-fold-folded-p (line-end-position) 'outline)))

(defun ende-work-buffer--ensure-section (key entry)
  "Return KEY's section for ENTRY, allocating only its boundaries."
  (or (gethash key ende-work-buffer--sections)
      (let ((start (point-max)))
        ;; Do not let the preceding subtree absorb the new heading's newline.
        (when (and (derived-mode-p 'org-mode) (> start (point-min)))
          (org-fold-region (1- start) start nil 'outline))
        (puthash key
                 (ende-work-buffer--make-section
                  :entry entry :start (copy-marker start t)
                  :body-start (copy-marker start) :body-end (copy-marker start)
                  :payload-start (make-marker) :payload-end (copy-marker nil t))
                 ende-work-buffer--sections))))

(defun ende-work-buffer--update-heading (section entry response streaming)
  "Update SECTION's heading for ENTRY using RESPONSE and STREAMING state.
Return non-nil if the heading was replaced, leaving the body untouched."
  (let* ((title (ende-work-buffer--title entry section response streaming))
         (properties (ende-work-buffer--properties entry response))
         (drawer (not (string-empty-p properties)))
         (old (ende-work-buffer--section-heading section))
         (heading (concat "* " (ende-work-buffer--one-line title) "\n"
                          (when drawer (concat ":PROPERTIES:\n" properties ":END:\n")) "\n")))
    (when (and response (not (eq response (ende-work-buffer--section-response section))))
      (when-let* ((entries (gethash (ende-work-buffer--section-response section)
                                    ende-work-buffer--dependents)))
        (remhash entry entries))
      (let ((entries (or (gethash response ende-work-buffer--dependents)
                         (puthash response (make-hash-table :test #'eq)
                                  ende-work-buffer--dependents))))
        (puthash entry t entries))
      (setf (ende-work-buffer--section-response section) response))
    (unless (equal old heading)
      (let ((folded (and old (ende-work-buffer--folded-p section)))
            (empty (= (ende-work-buffer--section-body-start section)
                      (ende-work-buffer--section-body-end section)))
            (hide-drawer
             (and drawer
                  (or (not old) (not (string-match-p "\n:PROPERTIES:\n" old))
                      (save-excursion
                        (goto-char (ende-work-buffer--section-start section))
                        (forward-line)
                        (org-fold-folded-p (line-end-position) 'drawer)))))
            (start (marker-position (ende-work-buffer--section-start section))))
        (delete-region start (ende-work-buffer--section-body-start section))
        (goto-char start)
        (ende-work-buffer--insert section heading)
        (set-marker (ende-work-buffer--section-start section) start)
        (set-marker (ende-work-buffer--section-body-start section) (point))
        (when empty (set-marker (ende-work-buffer--section-body-end section) (point)))
        (setf (ende-work-buffer--section-heading section) heading)
        (when folded
          (save-excursion
            (goto-char start)
            (org-fold-region (line-end-position) (ende-work-buffer--section-body-start section)
                             t 'outline)))
        (when hide-drawer
          (save-excursion
            (goto-char start)
            ;; The generated drawer ends at :END: before the two newlines.
            (org-fold-region (line-end-position 2)
                             (- (ende-work-buffer--section-body-start section) 2)
                             t 'drawer))))
      t)))

(defun ende-work-buffer--record-response (entry)
  "Index ENTRY's attribution, deferring formatting to its first heading."
  (let ((data (ende-transcript-entry-data entry))
        (id (ende-transcript-entry-id entry)))
    (puthash id entry ende-work-buffer--responses)
    (unless (or (plist-get data :synthetic) (eq (plist-get data :request-phase) 'compact))
      (puthash (ende-transcript-entry-round entry) entry ende-work-buffer--rounds))
    (remhash id ende-work-buffer--metadata)))

(defun ende-work-buffer--response-properties (entry)
  "Format and cache the properties shared by response ENTRY's headings."
  (let* ((data (ende-transcript-entry-data entry))
         (profile (ende-job-profile ende-work-buffer--job))
         (metadata
          (copy-sequence
           (or (plist-get data :metadata)
               (ende-provider-response-metadata
                profile (or (plist-get data :response-metadata)
                            (list :model (plist-get profile :model)))
                (or (plist-get data :result) (plist-get data :partial-result))
                (plist-get data :usage))))))
    (when (plist-get data :synthetic)
      (dolist (field '(:input-tokens :output-tokens :cached-tokens))
        (setq metadata (plist-put metadata field nil))))
    (puthash (ende-transcript-entry-id entry) (ende-org--metadata-properties metadata)
             ende-work-buffer--metadata)))

(defun ende-work-buffer--response-for (entry)
  "Return the originating response for ENTRY."
  (or (and (eq (ende-transcript-entry-kind entry) 'response) entry)
      (gethash (ende-transcript-entry-response-id entry) ende-work-buffer--responses)
      (unless (eq (ende-transcript-entry-kind entry) 'context-fence)
        (gethash (ende-transcript-entry-round entry) ende-work-buffer--rounds))))

(defun ende-work-buffer--streaming-p (entry &optional response)
  "Whether ENTRY is still receiving output from RESPONSE.
In the live pane, resolve a summary's response in its owning viewer."
  (or (eq (ende-transcript-entry-status entry) 'streaming)
      (and (eq (ende-transcript-entry-kind entry) 'summary)
           (null (ende-transcript-entry-status entry))
           (when-let* ((source (if ende-work-buffer--stream-owner
                                   (with-current-buffer ende-work-buffer--stream-owner
                                     (ende-work-buffer--response-for entry))
                                 response)))
             (eq (ende-transcript-entry-status source) 'streaming)))))

(defun ende-work-buffer--properties (entry response)
  "Return provenance and tool identity properties for ENTRY and RESPONSE."
  (let ((kind (ende-transcript-entry-kind entry))
        (call (plist-get (ende-transcript-entry-data entry) :call)))
    (concat
     (and response (or (gethash (ende-transcript-entry-id response) ende-work-buffer--metadata)
                       (ende-work-buffer--response-properties response)))
     (ende-org--property "ENDE_CHAT_REQUEST_ID"
                         (plist-get (ende-job-instruction ende-work-buffer--job) :request-id))
     (when (memq kind '(capabilities skills))
       (concat (ende-org--property "ENDE_CHAT_REPLY_TO"
                                  (plist-get (ende-job-instruction ende-work-buffer--job) :question-id))
               (ende-org--property "ENDE_PROTOCOL_PROVIDER" "ende")
               (ende-org--property "ENDE_PROTOCOL_ITEM_KIND" (symbol-name kind))
               (ende-org--property "ENDE_PROTOCOL_ITEM_ID"
                                  (plist-get (ende-transcript-entry-data entry) :item-id))))
     (when (eq kind 'response)
       (ende-org--property "ENDE_CHAT_RESPONSE_ID" (ende-transcript-entry-id entry)))
     (when (memq kind '(response tool-result))
       (ende-org--duration-property (plist-get (ende-transcript-entry-data entry) :duration-ms)))
     (when (memq kind '(tool-call tool-result))
       (concat (ende-org--property "ENDE_TOOL_EXECUTION_ID" (plist-get call :execution-id))
               (ende-org--property "ENDE_TOOL_NAME" (plist-get call :name))
               (ende-org--property "ENDE_TOOL_KIND" (if (eq kind 'tool-call) "call" "result")))))))

(defun ende-work-buffer--tool-title (entry section)
  "Return the host-owned tool heading for ENTRY and SECTION."
  (let* ((call (plist-get (ende-transcript-entry-data entry) :call))
         (request (eq (ende-transcript-entry-kind entry) 'tool-call))
         (summary (plist-get (ende-work-buffer--section-presentation section) :summary)))
    (concat (if request "> " "  ") (or (plist-get call :name) "tool")
            (when (eq (plist-get call :host-kind) 'startup) " [startup]")
            (unless (string-empty-p (or summary ""))
              (concat (if request " " " --> ") summary)))))

(defun ende-work-buffer--heading-face (kind presentation)
  "Return the semantic heading face for KIND and PRESENTATION."
  (if (eq kind 'tool-call) 'ende-render-request-face
    (pcase (plist-get presentation :state)
      ('success 'ende-render-success-face)
      ('warning 'ende-render-warning-face)
      ('error 'ende-render-error-face))))

(defun ende-work-buffer--style-heading (section face)
  "Apply FACE to SECTION's heading and subdue its leading star."
  (let* ((start (marker-position (ende-work-buffer--section-start section)))
         (end (save-excursion (goto-char start) (line-end-position))))
    (remove-text-properties start end '(ende-render-face nil))
    (put-text-property start (1+ start) 'ende-render-face 'ende-render-subdued-face)
    (when face (put-text-property (+ start 2) end 'ende-render-face face))
    (font-lock-flush start end)))

(defun ende-work-buffer--summary-title (text)
  "Return a prominent Org heading for summary TEXT."
  (let ((text (string-trim (replace-regexp-in-string "\\*\\*" "*" (ende-work-buffer--bounded text)))))
    (concat "Agent: " (if (string-prefix-p "*" text) text (concat "*" text "*")))))

(defun ende-work-buffer--title (entry section response streaming)
  "Return ENTRY's title for SECTION, RESPONSE and STREAMING state."
  (let ((data (ende-transcript-entry-data entry)))
    (pcase (ende-transcript-entry-kind entry)
      ('response (ende-org--provider-call-title data))
      ('text
       (let* ((response-data (and response (ende-transcript-entry-data response)))
              (final (and (plist-get response-data :final)
                          (eq entry (cl-find 'text (reverse (plist-get response-data :items))
                                            :key #'ende-transcript-entry-kind)))))
         (cond ((eq (ende-transcript-entry-status entry) 'interrupted) "Agent: Interrupted reply")
               (final "Agent: Final reply") (t "Agent: Reply"))))
      ((or 'tool-call 'tool-result) (ende-work-buffer--tool-title entry section))
      ((and (or 'capabilities 'skills) kind) (concat "Agent: " (capitalize (symbol-name kind))))
      ('context-fence "Agent: Context Fence")
      ('opaque "Agent: Opaque BS")
      ('thinking "Agent: Reasoning")
      ('summary (if streaming
                    "Agent: Reasoning summary · streaming"
                  (ende-work-buffer--summary-title (ende-transcript-entry-prefix entry 180))))
      ('progress (ende-work-buffer--summary-title
                  (concat (ende-work-buffer--bounded (plist-get data :title))
                          " — " (ende-transcript-entry-prefix entry 180))))
      ('status (format "Status: %s" (ende-transcript-entry-status entry))))))

(defun ende-work-buffer--entry (entry change)
  "Render ENTRY's CHANGE in its first-observation position."
  (let* ((id (ende-transcript-entry-id entry))
         (new (not (gethash id ende-work-buffer--sections)))
         (kind (ende-transcript-entry-kind entry))
         (deferred (memq kind '(capabilities skills opaque))))
    (unless (and (eq kind 'response) (plist-get (ende-transcript-entry-data entry) :synthetic))
      (let* ((section (ende-work-buffer--ensure-section id entry))
             (response (ende-work-buffer--response-for entry))
             (streaming (ende-work-buffer--streaming-p entry response))
             (previous (ende-work-buffer--section-presentation section))
             (presentation
              (cond ((and streaming (memq kind '(tool-call text thinking summary)))
                     (list :summary "streaming" :body "" :folded (not (eq kind 'text))))
                    ((memq kind '(tool-call tool-result text thinking summary progress))
                     (ende-work-buffer--presentation entry change))))
             (face (ende-work-buffer--heading-face kind presentation)))
        (setf (ende-work-buffer--section-presentation section) presentation)
        (when (plist-get presentation :pending)
          (ende-work-buffer--queue-change entry 'replace))
        (when (or (ende-work-buffer--update-heading section entry response streaming)
                  (not (eq face (ende-work-buffer--heading-face kind previous))))
          (ende-work-buffer--style-heading section face))
        (cond
         (presentation
          (when (or new (not (equal presentation previous)))
            (ende-work-buffer--replace-example section (plist-get presentation :body))))
         (deferred
          (when new (ende-work-buffer--replace-example section "Expand to read payload."))
          (unless (and (not new) (eq change 'metadata))
            (if (or new (ende-work-buffer--folded-p section))
                (setf (ende-work-buffer--section-stale section) t)
              (ende-work-buffer--render-body section entry))))
         ((not (or (eq kind 'response) (and (not new) (eq change 'metadata))))
          (ende-work-buffer--render-body section entry)))
        (when (and new (or deferred (plist-get presentation :folded)
                           (memq kind '(thinking summary progress))))
          (save-excursion
            (goto-char (ende-work-buffer--section-start section))
            (org-fold-hide-subtree)))))))

(defun ende-work-buffer--render-body (section entry)
  "Materialize ENTRY's auxiliary payload in SECTION on demand."
  (let ((raw (ende-work-buffer--raw-payload entry)))
    (ende-work-buffer--replace-example
     section (if (eq (ende-transcript-entry-kind entry) 'opaque)
                 (ende-render-readable raw)
               (ende-work-buffer--payload-text raw))))
  (setf (ende-work-buffer--section-stale section) nil))

(defun ende-work-buffer--queue-exposed (section)
  "Queue SECTION's deferred body only if it is exposed and stale."
  (when (and section (ende-work-buffer--section-stale section)
             (not (ende-work-buffer--folded-p section)))
    (ende-work-buffer--queue-change (ende-work-buffer--section-entry section) 'replace)))

(defun ende-work-buffer--visibility-changed (state)
  "Enqueue details exposed by ordinary Org cycling to STATE."
  (pcase state
    ((or 'children 'subtree)
     (save-excursion
       (org-back-to-heading t)
       (ende-work-buffer--queue-exposed (get-text-property (point) 'ende-work-buffer-section))))
    ('all
     (maphash (lambda (_ section) (ende-work-buffer--queue-exposed section))
              ende-work-buffer--sections)))
  (ende-work-buffer--schedule-refresh))

(defun ende-work-buffer--merge-change (old new)
  "Merge pending OLD and NEW change kinds."
  (cond ((or (eq old 'restore) (eq new 'restore)) 'restore)
        ((or (eq old 'replace) (eq new 'replace)) 'replace)
        ((or (eq old 'append) (eq new 'append)) 'append)
        (t 'metadata)))

(defun ende-work-buffer--queue-change (entry change)
  "Retain one pending CHANGE for canonical ENTRY in observation order."
  (let ((old (gethash entry ende-work-buffer--pending)))
    (unless old (push entry ende-work-buffer--pending-order))
    (puthash entry (ende-work-buffer--merge-change old change) ende-work-buffer--pending)))

(defun ende-work-buffer--display-task ()
  "Return this viewer's task text, preferring a child's initial handoff."
  (if-let* (((eq (ende-job-type ende-work-buffer--job) 'agent))
            (handoff (cl-find-if #'ende-content-user-task-p
                                 (ende-transcript-initial-messages ende-work-buffer--transcript))))
      (ende-content-body handoff)
    (ende-transcript-task ende-work-buffer--transcript)))

(defun ende-work-buffer--pending-p ()
  "Return whether this viewer has runnable presentation work."
  (or ende-work-buffer--backlog ende-work-buffer--pending-order
      (not (eq ende-work-buffer--task (ende-work-buffer--display-task)))))

(defun ende-work-buffer--viewer-p ()
  "Return whether this buffer is still its job's registered viewer."
  (and ende-work-buffer-mode ende-work-buffer--job
       (eq (ende-job-work-buffer ende-work-buffer--job) (current-buffer))
       (eq (gethash ende-work-buffer--transcript ende-work-buffer--viewers) (current-buffer))))

(defun ende-work-buffer--visible-p ()
  "Whether the history or its live pane is displayed."
  (or (get-buffer-window (current-buffer) 'visible)
      (and (buffer-live-p ende-work-buffer--stream-buffer)
           (get-buffer-window ende-work-buffer--stream-buffer 'visible))))

(defun ende-work-buffer--schedule-refresh ()
  "Schedule one visible refresh from the first pending change."
  (when (and (not ende-work-buffer--refresh-timer)
             (not ende-work-buffer--rendering)
             (ende-work-buffer--viewer-p)
             (ende-work-buffer--pending-p)
             (ende-work-buffer--visible-p))
    ;; Coalesce live deltas, not finished jobs or history continuations.
    (let ((delay (if (or ende-work-buffer--backlog (ende-job-terminal-p ende-work-buffer--job)
                         (> (hash-table-count ende-work-buffer--pending) ende-work-buffer--batch-size))
                     0.001 ende-work-buffer--refresh-delay)))
      (setq ende-work-buffer--refresh-timer
            (run-at-time delay nil #'ende-work-buffer--refresh (current-buffer))))))

(defun ende-work-buffer--stage-changes ()
  "Index notifications and update the live pane ahead of history painting."
  (let ((order (nreverse ende-work-buffer--pending-order))
        (pending ende-work-buffer--pending)
        dependents)
    (setq ende-work-buffer--pending (make-hash-table :test #'eq)
          ende-work-buffer--pending-order nil)
    ;; A summary can precede its response, even across a slice boundary.
    (dolist (entry order)
      (when (eq (ende-transcript-entry-kind entry) 'response)
        (ende-work-buffer--record-response entry)
        (when-let* ((entries (gethash entry ende-work-buffer--dependents)))
          (maphash (lambda (item _)
                     (unless (gethash item pending) (push item dependents)))
                   entries))))
    (setq order (nconc order dependents))
    (ende-work-buffer--stream-refresh order pending)
    (dolist (entry order)
      (let ((old (gethash entry ende-work-buffer--changes)))
        (unless old
          (let ((cell (list entry)))
            (if ende-work-buffer--backlog-tail
                (setcdr ende-work-buffer--backlog-tail cell)
              (setq ende-work-buffer--backlog cell))
            (setq ende-work-buffer--backlog-tail cell)))
        (puthash entry (ende-work-buffer--merge-change old (gethash entry pending))
                 ende-work-buffer--changes)))))

(defun ende-work-buffer--render-pending ()
  "Paint one history slice, leaving notifications during rendering pending."
  (let ((task (ende-work-buffer--display-task))
        (deadline (+ (float-time) ende-work-buffer--batch-seconds))
        (count 0))
    (when ende-work-buffer--pending-order
      (ende-work-buffer--stage-changes))
    (ende-work-buffer--update
     (lambda ()
       (unless (and (gethash 'task ende-work-buffer--sections) (eq ende-work-buffer--task task))
         (setq ende-work-buffer--task task)
         (ende-work-buffer--replace-example
          (ende-work-buffer--ensure-section 'task nil) task))
       (while (and ende-work-buffer--backlog (< count ende-work-buffer--batch-size)
                   (or (zerop count) (and (< (float-time) deadline) (not (input-pending-p)))))
         (let ((entry (pop ende-work-buffer--backlog)))
           (unless ende-work-buffer--backlog (setq ende-work-buffer--backlog-tail nil))
           (ende-work-buffer--entry entry (gethash entry ende-work-buffer--changes))
           (remhash entry ende-work-buffer--changes)
           (cl-incf count)))))))

(defun ende-work-buffer--refresh (buffer)
  "Refresh BUFFER if it is still a displayed viewer; dispose on failure."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ende-work-buffer--refresh-timer nil)
      (when (and (ende-work-buffer--viewer-p)
                 (ende-work-buffer--visible-p)
                 (not ende-work-buffer--rendering))
        (condition-case failure
            (progn
              (let ((ende-work-buffer--rendering t))
                (ende-work-buffer--render-pending))
              (ende-work-buffer--schedule-refresh))
          (error
           (kill-buffer buffer)
           (display-warning 'ende (format "Work display: %s" (error-message-string failure))))
          (quit
           (kill-buffer buffer)
           (signal (car failure) (cdr failure))))))))

(defun ende-work-buffer--window-change (window)
  "Catch up when WINDOW displays a Work buffer."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when ende-work-buffer-mode (ende-work-buffer--schedule-refresh)))))

(defun ende-work-buffer--transcript-change (transcript entry change)
  "Invalidate ENTRY's CHANGE without rendering TRANSCRIPT's viewer."
  (when-let* ((buffer (gethash transcript ende-work-buffer--viewers))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and ende-work-buffer-mode (eq transcript ende-work-buffer--transcript))
        (ende-work-buffer--queue-change entry change)
        (ende-work-buffer--schedule-refresh)))))

(add-hook 'ende-transcript-change-functions #'ende-work-buffer--transcript-change)

(defun ende-work-buffer--release-section (section)
  "Release SECTION's buffer and stream positions."
  (setf (ende-work-buffer--section-cursor section) nil)
  (dolist (marker (list (ende-work-buffer--section-start section)
                       (ende-work-buffer--section-body-start section)
                       (ende-work-buffer--section-body-end section)
                       (ende-work-buffer--section-payload-start section)
                       (ende-work-buffer--section-payload-end section)))
    (set-marker marker nil)))

(defun ende-work-buffer--detach ()
  "Detach this disposable viewer without changing job execution."
  (when (buffer-live-p ende-work-buffer--stream-buffer)
    (kill-buffer ende-work-buffer--stream-buffer))
  (when (eq (gethash ende-work-buffer--transcript ende-work-buffer--viewers) (current-buffer))
    (remhash ende-work-buffer--transcript ende-work-buffer--viewers))
  (when (and ende-work-buffer--job
             (eq (ende-job-work-buffer ende-work-buffer--job) (current-buffer)))
    (setf (ende-job-work-buffer ende-work-buffer--job) nil))
  (when (timerp ende-work-buffer--refresh-timer)
    (cancel-timer ende-work-buffer--refresh-timer))
  (when ende-work-buffer--sections
    (maphash (lambda (_ section) (ende-work-buffer--release-section section))
             ende-work-buffer--sections))
  (with-silent-modifications
    (remove-text-properties (point-min) (point-max)
                            '(ende-work-buffer-section nil ende-work-buffer-entry nil)))
  (setq ende-work-buffer-mode nil ende-work-buffer--refresh-timer nil
        ende-work-buffer--rendering nil
        ende-work-buffer--pending nil ende-work-buffer--pending-order nil
        ende-work-buffer--backlog nil ende-work-buffer--backlog-tail nil
        ende-work-buffer--changes nil
        ende-work-buffer--job nil ende-work-buffer--transcript nil
        ende-work-buffer--sections nil ende-work-buffer--responses nil
        ende-work-buffer--rounds nil ende-work-buffer--metadata nil
        ende-work-buffer--dependents nil ende-work-buffer--task nil))

(defun ende-work-buffer-shutdown ()
  "Discard all disposable viewers without touching retained transcripts."
  (let (buffers)
    (maphash (lambda (_ buffer) (push buffer buffers)) ende-work-buffer--viewers)
    (dolist (buffer buffers)
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (clrhash ende-work-buffer--viewers)))

(defun ende-work-buffer-open (job)
  "Return JOB's Work viewer, creating or recreating it lazily.
The buffer is an ordinary, read-only Org buffer.  This factory does not display
it, execute work, prepare artifacts, or allocate transcript or execution IDs."
  (let* ((transcript (ende-job-ensure-transcript job))
         (existing (ende-job-work-buffer job)))
    (if (and (buffer-live-p existing)
             (eq transcript (buffer-local-value 'ende-work-buffer--transcript existing)))
        (progn
          (with-current-buffer existing (ende-work-buffer--schedule-refresh))
          existing)
      (let ((buffer (generate-new-buffer (format "*ende-work-%s*" (ende-job-id job))))
            ready)
        (unwind-protect
            (with-current-buffer buffer
              (org-mode)
              (setq-local truncate-lines nil)
              ;; Cache invalidation otherwise rescans long streamed lines.
              (setq-local org-element-use-cache nil)
              (setq ende-work-buffer--job job ende-work-buffer--transcript transcript
                    ende-work-buffer--render-cache
                    (or (gethash transcript ende-work-buffer--presentations)
                        (puthash transcript (make-hash-table :test #'eql)
                                 ende-work-buffer--presentations))
                    ende-work-buffer--sections (make-hash-table :test #'eql)
                    ende-work-buffer--responses (make-hash-table :test #'eql)
                    ende-work-buffer--rounds (make-hash-table :test #'eql)
                    ende-work-buffer--metadata (make-hash-table :test #'eql)
                    ende-work-buffer--dependents (make-hash-table :test #'eq)
                    ende-work-buffer--pending (make-hash-table :test #'eq)
                    ende-work-buffer--changes (make-hash-table :test #'eq)
                    ende-work-buffer--task 'unrendered)
              (when-let* ((root (plist-get (ende-job-access-policy job) :root)))
                (setq-local default-directory (file-name-as-directory root)))
              (buffer-disable-undo)
              (ende-work-buffer-mode 1)
              (add-hook 'kill-buffer-hook #'ende-work-buffer--detach nil t)
              (add-hook 'change-major-mode-hook #'ende-work-buffer--detach nil t)
              (add-hook 'window-buffer-change-functions #'ende-work-buffer--window-change nil t)
              (add-hook 'org-cycle-hook #'ende-work-buffer--visibility-changed nil t)
              (let ((inhibit-read-only t))
                (insert "#+COLUMNS: " ende-org-columns-format "\n\n")
                (set-buffer-modified-p nil))
              ;; Only the initial entries restore cached views.  Misses and live
              ;; changes can then queue normal replacements between slices.
              (let ((change (if (zerop (hash-table-count ende-work-buffer--render-cache))
                                'replace 'restore)))
                (dolist (entry (ende-transcript-entries transcript))
                  (ende-work-buffer--queue-change entry change)))
              (setf (ende-job-work-buffer job) buffer)
              (puthash transcript buffer ende-work-buffer--viewers)
              (setq ready t)
              buffer)
          (unless ready (kill-buffer buffer)))))))

(define-derived-mode ende-work-stream-mode special-mode "Ende Stream"
  "Read incoming text independently of the completed work history.
Use s to hide the stream or q to kill it without closing its Work viewer."
  (setq-local truncate-lines nil)
  (buffer-disable-undo))

(defun ende-work-stream-quit ()
  "Kill this stream buffer without closing its Work viewer."
  (interactive)
  (quit-window t))

(define-key ende-work-stream-mode-map (kbd "q") #'ende-work-stream-quit)
(define-key ende-work-stream-mode-map (kbd "r") #'ende-work-buffer-inspect-raw)
(define-key ende-work-stream-mode-map (kbd "s") #'ende-work-buffer-toggle-stream)

(defun ende-work-buffer--stream-output-p (entry)
  "Whether ENTRY contains displayable raw output, regardless of completion."
  (and (memq (ende-transcript-entry-kind entry) '(text thinking summary tool-call tool-result))
       (or (> (ende-transcript-entry-length entry) 0)
           (and (eq (ende-transcript-entry-kind entry) 'tool-call)
                (let ((arguments (plist-get (plist-get (ende-transcript-entry-data entry) :call)
                                           :arguments)))
                  (and (stringp arguments) (not (string-empty-p arguments))))))))

(defun ende-work-buffer--stream-entry (entry change)
  "Update raw ENTRY by CHANGE in the live pane, appending only new text."
  (let* ((id (ende-transcript-entry-id entry))
         (section (gethash id ende-work-buffer--sections))
         (kind (ende-transcript-entry-kind entry))
         (output (or section (ende-work-buffer--stream-output-p entry))))
    (when output
      (let* ((new (not section))
             (title (concat (ende-work-buffer--one-line
                             (if (memq kind '(tool-call tool-result))
                                 (concat (if (eq kind 'tool-call) "> " "")
                                         (or (plist-get (plist-get (ende-transcript-entry-data entry)
                                                                  :call) :name) "tool")
                                         (if (eq kind 'tool-result) " -->" ""))
                               (pcase kind ('text "Reply") ('thinking "Reasoning") (_ "Summary"))))
                            "\n")))
        (setq section (ende-work-buffer--ensure-section id entry))
        (unless (equal title (ende-work-buffer--section-heading section))
          (let ((start (marker-position (ende-work-buffer--section-start section))))
            (delete-region start (ende-work-buffer--section-body-start section))
            (goto-char start)
            (ende-work-buffer--insert section (propertize title 'face 'ende-render-subdued-face))
            (set-marker (ende-work-buffer--section-start section) start)
            (set-marker (ende-work-buffer--section-body-start section) (point))
            (setf (ende-work-buffer--section-heading section) title)))
        (when new
          (goto-char (ende-work-buffer--section-body-start section))
          (let ((start (point)))
            (ende-work-buffer--insert section "\n\n")
            (set-marker (ende-work-buffer--section-payload-start section) start)
            (set-marker (ende-work-buffer--section-payload-end section) start)
            (set-marker (ende-work-buffer--section-body-end section) (point))))
        (unless (and (not new) (eq change 'metadata))
          ;; Capture the boundary before buffer changes can trigger more deltas.
          (let ((cursor (ende-transcript-entry-cursor entry))
                (start (ende-work-buffer--section-body-start section))
                (end (ende-work-buffer--section-payload-end section)))
            (if (and (not new) (eq change 'append))
                (let ((suffix (ende-transcript-entry-suffix
                               entry (- end start) (ende-work-buffer--section-cursor section))))
                  (goto-char end)
                  (ende-work-buffer--insert section suffix))
              (let ((raw (or (ende-work-buffer--raw-payload entry) "")))
                (delete-region start end)
                (goto-char start)
                (ende-work-buffer--insert section raw)
                (cl-incf (ende-work-buffer--section-revision section))))
            (setf (ende-work-buffer--section-cursor section) cursor)))))))

(defun ende-work-buffer--stream-refresh (entries &optional changes)
  "Show the latest output in ENTRIES, applying incremental CHANGES when supplied."
  (when (and (buffer-live-p ende-work-buffer--stream-buffer)
             (get-buffer-window ende-work-buffer--stream-buffer 'visible))
    (with-current-buffer ende-work-buffer--stream-buffer
      (let ((round ende-work-buffer--stream-round))
        (dolist (entry entries)
          (when (ende-work-buffer--stream-output-p entry)
            (setq round (max (or round 0) (ende-transcript-entry-round entry)))))
        (ende-work-buffer--update
         (lambda ()
           (unless (equal round ende-work-buffer--stream-round)
             (maphash (lambda (_ section) (ende-work-buffer--release-section section))
                      ende-work-buffer--sections)
             (clrhash ende-work-buffer--sections)
             (erase-buffer)
             (setq ende-work-buffer--stream-round round))
           (dolist (entry entries)
             (when (and round (= (ende-transcript-entry-round entry) round))
               (ende-work-buffer--stream-entry entry (if changes (gethash entry changes 'metadata) 'replace))))
           (let (streaming)
             (maphash (lambda (_ section)
                        (when (ende-work-buffer--streaming-p (ende-work-buffer--section-entry section))
                          (setq streaming t)))
                      ende-work-buffer--sections)
             (setq header-line-format
                   (cond (streaming "Live stream · receiving output")
                         ((> (hash-table-count ende-work-buffer--sections) 0) "Live stream · latest output")
                         (t "Live stream · waiting for output"))))))))))

(defun ende-work-buffer--stream-window-change (window)
  "Catch up when WINDOW exposes an existing live pane."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (buffer-live-p ende-work-buffer--stream-owner)
        (with-current-buffer ende-work-buffer--stream-owner
          (ende-work-buffer--stream-refresh (ende-transcript-entries ende-work-buffer--transcript))
          (ende-work-buffer--schedule-refresh))))))

(defun ende-work-buffer--stream-detach ()
  "Release the live pane without affecting its history or job."
  (when (buffer-live-p ende-work-buffer--stream-owner)
    (with-current-buffer ende-work-buffer--stream-owner
      (setq ende-work-buffer--stream-buffer nil)))
  (ende-work-buffer--detach))

(defun ende-work-buffer-toggle-stream ()
  "Show or hide the current work viewer's independent raw stream pane."
  (interactive)
  (let ((owner (or ende-work-buffer--stream-owner (current-buffer))))
    (unless (and (buffer-live-p owner)
                 (buffer-local-value 'ende-work-buffer-mode owner))
      (user-error "Not a work viewer"))
    (with-current-buffer owner
      (if-let* ((window (and (buffer-live-p ende-work-buffer--stream-buffer)
                            (get-buffer-window ende-work-buffer--stream-buffer))))
          (quit-window nil window)
        (unless (buffer-live-p ende-work-buffer--stream-buffer)
          (setq ende-work-buffer--stream-buffer
                (generate-new-buffer (format "*ende-stream-%s*" (ende-job-id ende-work-buffer--job))))
          (with-current-buffer ende-work-buffer--stream-buffer
            (ende-work-stream-mode)
            (setq ende-work-buffer--stream-owner owner
                  ende-work-buffer--sections (make-hash-table :test #'eql))
            (add-hook 'kill-buffer-hook #'ende-work-buffer--stream-detach nil t)
            (add-hook 'change-major-mode-hook #'ende-work-buffer--stream-detach nil t)
            (add-hook 'window-buffer-change-functions #'ende-work-buffer--stream-window-change nil t)))
        (display-buffer ende-work-buffer--stream-buffer
                        '((display-buffer-reuse-window display-buffer-below-selected)
                          (window-height . 0.25)))
        (ende-work-buffer--stream-refresh (ende-transcript-entries ende-work-buffer--transcript))
        (ende-work-buffer--schedule-refresh)))))

(defun ende-work-buffer--raw-payload (entry)
  "Return ENTRY's payload or image descriptor, using its explicit store if needed."
  (let* ((data (ende-transcript-entry-data entry))
         (call (plist-get data :call))
         (file (plist-get call :store-file))
         (execution-id (plist-get call :execution-id)))
    (pcase (ende-transcript-entry-kind entry)
      ('tool-call
       (or (ende-transcript-entry-arguments entry)
           (and file execution-id
                (plist-get (ende-tool-store-load-execution execution-id file) :arguments))))
      ('tool-result
       (or (ende-transcript-entry-content entry)
           (and file execution-id
                (when-let* ((content (plist-get (ende-tool-store-load-execution execution-id file) :content)))
                  (ende-content-readable content)))))
      ('opaque
       (or (plist-get data :item)
           (and (plist-get data :store-file) (plist-get data :item-id)
                (ende-tool-store-load-opaque (plist-get data :item-id)
                                            (plist-get data :provider) (plist-get data :kind)
                                            (plist-get data :store-file)))))
      ('status (plist-get data :error))
      (_ (ende-transcript-entry-content entry)))))

(defun ende-work-buffer-inspect-raw ()
  "Inspect the payload of the transcript entry at point, describing images.
Unlike the readable viewer, string payloads are inserted verbatim.  Storage
fallbacks use the entry's explicit filename, never the viewer's local defaults."
  (interactive)
  (let ((entry (get-text-property (point) 'ende-work-buffer-entry)))
    (unless entry (user-error "No transcript entry at point"))
    (let* ((data (ende-transcript-entry-data entry))
           (file (or (plist-get (plist-get data :call) :store-file) (plist-get data :store-file)))
           (payload (ende-work-buffer--payload-text (ende-work-buffer--raw-payload entry)))
           (buffer (get-buffer-create "*ende work raw*")))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert payload)
          (special-mode)
          (setq-local header-line-format
                      (ende-work-buffer--one-line
                       (format "Original %s payload%s" (ende-transcript-entry-kind entry)
                               (if file (format " — Store: %s" file) ""))))
          (goto-char (point-min))))
      (pop-to-buffer buffer)
      buffer)))

(defun ende-work-buffer--current-job ()
  "Return the job displayed in this Work viewer."
  (unless (ende-work-buffer--viewer-p) (user-error "Not a work viewer"))
  ende-work-buffer--job)

(defun ende-work-buffer-inject-guidance ()
  "Queue user guidance for the job displayed in this Work viewer."
  (interactive)
  (require 'ende-queue-ui)
  (ende-queue-ui-guide-job (ende-work-buffer--current-job)))

(defun ende-work-buffer-voice-guidance ()
  "Dictate and edit guidance for the job displayed in this Work viewer."
  (interactive)
  (require 'ende-queue-ui)
  (ende-queue-ui-guide-job (ende-work-buffer--current-job) t))

(defun ende-work-buffer-cancel ()
  "Confirm cancellation of this job and its live descendants, keeping Work open."
  (interactive)
  (require 'ende-queue-ui)
  (let ((id (ende-job-id (ende-work-buffer--current-job))))
    (ende-queue-ui-confirm-cancellation
     (list id) (format "Cancel job %d and its live descendants? " id))))

(defun ende-work-buffer-quit ()
  "Kill this Work viewer and its stream pane, then return to the job's dashboard."
  (interactive)
  (require 'ende-queue-ui)
  (let ((job (ende-work-buffer--current-job)))
    (quit-window t)
    (ende-queue-ui-return-from-work job)))

(provide 'ende-work-buffer)
;;; ende-work-buffer.el ends here
