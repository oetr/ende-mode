;;; ende-codex-http-experiment.el --- Optional Codex HTTP experiment -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Load explicitly, then enable `ende-codex-http-experiment-mode'.  Native
;; Codex inference uses a persistent worker built from Codex's HTTP crate.
;; See README.md in this directory for conditions and interpretation.

;;; Code:

(require 'ende-codex)
(require 'ende-queue)

(defgroup ende-codex-http-experiment nil
  "Temporary Codex HTTP cache investigation."
  :group 'ende)

(defconst ende-codex-http-experiment--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this experiment's sources.")

(defcustom ende-codex-http-experiment-condition 'codex
  "HTTP experiment condition, effective on subsequent requests.
`transport' changes only the HTTP implementation and connection pool.
`cookies' also retains Codex's allowlisted infrastructure cookies.
`turn-state' instead replays the first routing token within a job.
`codex' enables both cookies and turn-state replay.
Restart the mode between measured conditions to clear worker state."
  :type '(choice (const transport) (const cookies) (const turn-state) (const codex)))

(defcustom ende-codex-http-experiment-compress nil
  "Whether to use Codex's zstd request compression.
This is a separate variable because Codex enables compression conditionally."
  :type 'boolean)

(defcustom ende-codex-http-experiment-codex-headers nil
  "Whether to also send Codex originator, user agent, and client request ID.
Leave nil to isolate transport and routing from client identity."
  :type 'boolean)

(defcustom ende-codex-http-experiment-tool-placement 'request
  "Where native Codex requests declare their tools.
`request' preserves Ende's top-level tools field.
`after-prompt' moves the same definitions into an additional_tools input item
after the initial developer message.  Change this only between user turns."
  :type '(choice (const request) (const after-prompt)))

(defvar ende-codex-http-experiment-mode nil)
(defvar ende-codex-http-experiment--worker nil)
(defvar ende-codex-http-experiment--socket nil)
(defvar ende-codex-http-experiment--profile nil)
(defvar ende-codex-http-experiment-log-directory nil
  "Directory of the most recently started worker's private metrics and provenance.")

(defun ende-codex-http-experiment--start-worker ()
  "Start the persistent worker and wait briefly for its local socket."
  (let* ((binary (expand-file-name ".build/target/debug/ende-codex-http"
                                   ende-codex-http-experiment--directory))
         (default-directory (ende-curl-local-directory)))
    (unless (file-executable-p binary)
      (user-error "Build the Codex HTTP experiment first; see its README.md"))
    (unless (executable-find "python3")
      (user-error "The Codex HTTP experiment requires python3"))
    (setq ende-codex-http-experiment-log-directory
          (make-temp-file "ende-codex-http-" t))
    (set-file-modes ende-codex-http-experiment-log-directory #o700)
    (setq ende-codex-http-experiment--socket
          (expand-file-name "worker.sock" ende-codex-http-experiment-log-directory))
    (copy-file (expand-file-name ".build/source.json" ende-codex-http-experiment--directory)
               (expand-file-name "source.json" ende-codex-http-experiment-log-directory))
    (let ((settings-file (expand-file-name "settings.json"
                                           ende-codex-http-experiment-log-directory)))
      (with-temp-file settings-file
        (insert (json-encode
                 `((condition . ,(symbol-name ende-codex-http-experiment-condition))
                   (tool_placement . ,(symbol-name ende-codex-http-experiment-tool-placement))
                   (compression . ,(if ende-codex-http-experiment-compress t json-false))
                   (codex_headers . ,(if ende-codex-http-experiment-codex-headers t json-false)))))
        (insert "\n"))
      (set-file-modes settings-file #o600))
    (setq ende-codex-http-experiment--worker
          (make-process
           :name "ende-codex-http-worker" :noquery t :connection-type 'pipe
           :buffer (get-buffer-create " *ende-codex-http-worker*")
           :command (list binary ende-codex-http-experiment--socket
                          (expand-file-name "metrics.jsonl"
                                            ende-codex-http-experiment-log-directory))))
    (let ((deadline (+ (float-time) 5)))
      (while (and (process-live-p ende-codex-http-experiment--worker)
                  (not (file-exists-p ende-codex-http-experiment--socket))
                  (< (float-time) deadline))
        (accept-process-output ende-codex-http-experiment--worker 0.05)))
    (unless (and (process-live-p ende-codex-http-experiment--worker)
                 (file-exists-p ende-codex-http-experiment--socket))
      (error "Codex HTTP worker did not start; inspect its process buffer"))))

(defun ende-codex-http-experiment--stop-worker ()
  "Stop the worker, keeping the metrics directory for inspection."
  (when (process-live-p ende-codex-http-experiment--worker)
    (delete-process ende-codex-http-experiment--worker))
  (setq ende-codex-http-experiment--worker nil)
  (when (and ende-codex-http-experiment--socket
             (file-exists-p ende-codex-http-experiment--socket))
    (delete-file ende-codex-http-experiment--socket))
  (setq ende-codex-http-experiment--socket nil))

(defun ende-codex-http-experiment--prepared (original session &rest arguments)
  "Bind the native inference SESSION's profile while invoking ORIGINAL ARGUMENTS."
  (let ((ende-codex-http-experiment--profile (ende-codex--session-profile session)))
    (apply original session arguments)))

(defun ende-codex-http-experiment--place-tools (body)
  "Optionally place BODY's tool definitions after its first developer message."
  (if (not (and ende-codex-http-experiment-mode
                (eq ende-codex-http-experiment-tool-placement 'after-prompt)))
      body
    (let* ((tools-entry (cl-find "tools" body :key (lambda (entry)
                                                    (ende-codex--json-name (car entry)))
                                :test #'equal))
           (input-entry (cl-find "input" body :key (lambda (entry)
                                                    (ende-codex--json-name (car entry)))
                                :test #'equal))
           (input (cdr input-entry)))
      (if (not (cdr tools-entry))
          body
        (unless (and (> (length input) 0)
                     (equal
                      (let ((first (seq-elt input 0)))
                        (if (hash-table-p first)
                            (gethash "role" first)
                          (cdr (cl-find "role" first
                                        :key (lambda (entry)
                                               (ende-codex--json-name (car entry)))
                                        :test #'equal))))
                      "developer"))
          (error "Tools after prompt requires a leading developer message"))
        (let* ((item (list (cons :type "additional_tools")
                           (cons :role "developer")
                           (cons :tools (vconcat (cdr tools-entry)))))
               (new-input (vconcat (list (seq-elt input 0) item)
                                   (seq-subseq input 1))))
          (cl-loop for entry in body
                   unless (eq entry tools-entry)
                   collect (if (eq entry input-entry)
                               (cons (car entry) new-input)
                             entry)))))))

(defun ende-codex-http-experiment--turn (profile)
  "Return PROFILE's job and request phase as the routing turn identity."
  (let* ((id (plist-get profile :job-id))
         (job (and id (ende-queue-live-job-by-id id))))
    (if id
        (format "%s:%s" id (if job (ende-job-request-phase job) 'work))
      ;; Direct one-shot adapter calls have no job and must not share state.
      (format "single:%s:%s" (float-time) (random most-positive-fixnum)))))

(defun ende-codex-http-experiment--command (original profile &rest arguments)
  "Adapt ORIGINAL's curl command for PROFILE and ARGUMENTS during native inference."
  (let ((command (apply original profile arguments)))
    (if (not (and ende-codex-http-experiment-mode
                  ende-codex-http-experiment--profile))
        command
      (unless (and (process-live-p ende-codex-http-experiment--worker)
                   ende-codex-http-experiment--socket)
        (error "Codex HTTP experiment worker stopped; restart its mode"))
      (unless (memq ende-codex-http-experiment-condition '(transport cookies turn-state codex))
        (error "Invalid Codex HTTP experiment condition"))
      (append
       (list (executable-find "python3")
             (expand-file-name "bridge.py" ende-codex-http-experiment--directory)
             "--socket" ende-codex-http-experiment--socket
             "--turn" (ende-codex-http-experiment--turn profile)
             "--mode" (symbol-name ende-codex-http-experiment-condition))
       (when ende-codex-http-experiment-compress '("--compress"))
       (when ende-codex-http-experiment-codex-headers '("--codex-headers"))
       '("--") (cdr command)))))

;;;###autoload
(define-minor-mode ende-codex-http-experiment-mode
  "Route native Ende Codex inference through the experimental HTTP worker.
Enable or disable between user turns.  Disabling terminates requests currently
using the worker.  Metrics remain in `ende-codex-http-experiment-log-directory'."
  :global t :group 'ende-codex-http-experiment
  (if ende-codex-http-experiment-mode
      (condition-case failure
          (progn
            (ende-codex-http-experiment--stop-worker)
            (ende-codex-http-experiment--start-worker)
            (advice-add 'ende-codex--start-prepared :around
                        #'ende-codex-http-experiment--prepared)
            (advice-add 'ende-curl-command :around #'ende-codex-http-experiment--command)
            (advice-add 'ende-codex--request-body :filter-return
                        #'ende-codex-http-experiment--place-tools)
            (add-hook 'kill-emacs-hook #'ende-codex-http-experiment--stop-worker)
            (message "Ende Codex HTTP experiment: %s; metrics: %s"
                     ende-codex-http-experiment-condition
                     ende-codex-http-experiment-log-directory))
        (error
         (ende-codex-http-experiment-mode -1)
         (signal (car failure) (cdr failure))))
    (advice-remove 'ende-codex--start-prepared #'ende-codex-http-experiment--prepared)
    (advice-remove 'ende-curl-command #'ende-codex-http-experiment--command)
    (advice-remove 'ende-codex--request-body #'ende-codex-http-experiment--place-tools)
    (remove-hook 'kill-emacs-hook #'ende-codex-http-experiment--stop-worker)
    (ende-codex-http-experiment--stop-worker)))

(provide 'ende-codex-http-experiment)
;;; ende-codex-http-experiment.el ends here
