;;; ende-speech.el --- Microphone dictation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Version: 0.3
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

;; Local microphone capture and transcription, independent of Ende's job queue.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ende-websocket)
(require 'ende-speech-audio)
(require 'ende-speech-models)

(defgroup ende-speech nil
  "Microphone dictation."
  :group 'ende)

(defcustom ende-speech-mode 'realtime
  "How to transcribe speech: stream live audio or upload recorded clips."
  :type '(choice (const :tag "Realtime" realtime) (const :tag "Recorded" recorded))
  :group 'ende-speech)

(defcustom ende-speech-api-path "/v1/audio/transcriptions/realtime"
  "WebSocket endpoint path for realtime speech transcription."
  :type 'string
  :group 'ende-speech)

(defcustom ende-speech-encryption nil
  "Whether to encrypt speech WebSocket connections using TLS."
  :type 'boolean
  :group 'ende-speech)

(defcustom ende-speech-input-device nil
  "PulseAudio/PipeWire source identifier, or nil for the system default."
  :type '(choice (const :tag "System default" nil) string)
  :group 'ende-speech)

(defcustom ende-speech-server "127.0.0.1"
  "Hostname or IP address of the realtime speech server."
  :type 'string
  :group 'ende-speech)

(defcustom ende-speech-port 8081
  "Port of the realtime speech server."
  :type 'integer
  :group 'ende-speech)

(defcustom ende-speech-recorded-api-path "/v1/audio/transcriptions"
  "HTTP endpoint path for recorded speech transcription."
  :type 'string :group 'ende-speech)

(defcustom ende-speech-recorded-server "127.0.0.1"
  "Hostname or IP address of the recorded speech server."
  :type 'string :group 'ende-speech)

(defcustom ende-speech-recorded-port 8000
  "Port of the recorded speech server."
  :type 'integer :group 'ende-speech)

(defcustom ende-speech-recorded-encryption nil
  "Whether to use HTTPS with certificate verification for recorded speech."
  :type 'boolean :group 'ende-speech)

(defcustom ende-speech-recorded-model nil
  "Explicit Recorded transcription model ID, or nil or empty for Automatic."
  :type '(choice (const :tag "Automatic" nil) string) :group 'ende-speech)

(defcustom ende-speech-recorded-models-path nil
  "Optional absolute path to the model list on the recorded speech server.
By default, replace the endpoint's /audio/transcriptions suffix with /models,
or use /v1/models if the endpoint has a nonstandard path."
  :type '(choice (const :tag "Derive from transcription endpoint" nil) string)
  :group 'ende-speech)

(defcustom ende-speech-recorded-auth-source-user nil
  "Optional auth-source login for Bearer authentication to Recorded speech.
The entry must match the HTTPS endpoint host, numeric port and login exactly.
Set this to a login, not a token.  Nil or empty sends no authentication."
  :type '(choice (const :tag "No authentication" nil) string) :group 'ende-speech)

(defcustom ende-speech-max-transcript-bytes (* 1024 1024)
  "Maximum cumulative bytes inserted from speech in one session.
Edits and recognition resets do not replenish this budget."
  :type 'natnum
  :group 'ende-speech)

(defcustom ende-speech-max-pending-audio-bytes (* 32 1024 1024)
  "Maximum total PCM bytes retained in unfinished Recorded clips.
Capture stops and queues the clip when its remaining allowance is used."
  :type 'natnum :group 'ende-speech)

(defconst ende-speech--websocket-limits
  '(:frame-bytes 65536 :message-bytes 65536 :input-bytes 131072)
  "Speech-specific incoming WebSocket byte limits.")

(cl-defstruct (ende-speech--session
               (:constructor ende-speech--make-session))
  state destination buffer source-window transcript-window websocket recorder
  recorder-stderr clear-pending needs-separator status cleanup-timer
  (transcript-bytes 0))

(cl-defstruct (ende-speech--recipient (:constructor ende-speech--make-recipient))
  "A transcript destination that accepts text instead of inserting at a marker."
  source label on-accept)

(cl-defstruct (ende-speech--recorded (:include ende-speech--session)
                                    (:constructor ende-speech--make-recorded))
  catalog model device (number 0) clips recording flight started timer)

(cl-defstruct (ende-speech--clip (:constructor ende-speech--make-clip))
  number audio anchor state)

(defvar ende-speech--changing-anchor nil)

(defun ende-speech--protect-clip (anchor after &rest _)
  "Prevent edits, including undo, from deleting a live clip's ANCHOR."
  (unless (or after (eq anchor ende-speech--changing-anchor))
    (signal 'text-read-only '("This clip is still pending"))))

(defun ende-speech--set-clip-state (clip state &optional reason)
  "Show CLIP's STATE and optional failure REASON at its anchor."
  (setf (ende-speech--clip-state clip) state)
  (let ((anchor (ende-speech--clip-anchor clip)))
    (overlay-put anchor 'display
                 (propertize (format "[Clip %d: %s]" (ende-speech--clip-number clip) state)
                             'face (if (eq state 'failed) 'error 'shadow)))
    (overlay-put anchor 'help-echo reason)))

(defun ende-speech--insert-clip (number audio)
  "Insert a protected recording placeholder for clip NUMBER with AUDIO at point."
  ;; The label is display-only, so copying or undoing text cannot resurrect
  ;; a label.  Its one-character anchor leaves an editable boundary on each side.
  (let ((start (point)))
    (insert " ")
    (let* ((anchor (make-overlay start (point) nil t nil))
           (clip (ende-speech--make-clip :number number :audio audio :anchor anchor)))
      (overlay-put anchor 'read-only t)
      (overlay-put anchor 'modification-hooks '(ende-speech--protect-clip))
      (ende-speech--set-clip-state clip 'recording)
      clip)))

(defun ende-speech--replace-clip (clip text)
  "Replace only CLIP's anchor with editable TEXT, preserving cursor affinity."
  (let* ((anchor (ende-speech--clip-anchor clip))
         (buffer (overlay-buffer anchor)))
    (unless (and (buffer-live-p buffer) (= (- (overlay-end anchor) (overlay-start anchor)) 1))
      (error "Clip %d lost its transcript anchor" (ende-speech--clip-number clip)))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (save-excursion
          (goto-char (overlay-start anchor))
          (let ((ende-speech--changing-anchor anchor))
            (atomic-change-group
              (insert text)
              (delete-char 1)))
          (delete-overlay anchor))))))

(defconst ende-speech--cleanup-timeout 3
  "Seconds to wait for capacity to queue the final audio clear.")

(defvar-local ende-speech--command-point nil)
(defvar-local ende-speech--command-tick nil)
(defvar-local ende-speech--draft-catalog nil)


(defvar ende-speech--active-session nil
  "The one active speech session, if any.")

(defconst ende-speech--endpoint-settings
  '((path ende-speech-api-path ende-speech-recorded-api-path)
    (tls ende-speech-encryption ende-speech-recorded-encryption)
    (port ende-speech-port ende-speech-recorded-port)
    (host ende-speech-server ende-speech-recorded-server)))

(defconst ende-speech--configuration-variables
  (append '(ende-speech-mode ende-speech-input-device ende-speech-recorded-model
            ende-speech-recorded-models-path ende-speech-recorded-auth-source-user)
          (cl-loop for entry in ende-speech--endpoint-settings append (cdr entry)))
  "Speech settings edited in the configuration buffer.")

(defun ende-speech--option (field)
  "Return the variable for endpoint FIELD in the selected mode."
  (nth (cl-ecase ende-speech-mode (realtime 1) (recorded 2))
       (assq field ende-speech--endpoint-settings)))

(defvar ende-speech-configure-mode-map (make-sparse-keymap)
  "Keymap for `ende-speech-configure-mode'.")

(define-key ende-speech-configure-mode-map (kbd "a") #'ende-speech--configure-api-path)
(define-key ende-speech-configure-mode-map (kbd "e") #'ende-speech--configure-encryption)
(define-key ende-speech-configure-mode-map (kbd "g") #'ende-speech--configure-refresh-models)
(define-key ende-speech-configure-mode-map (kbd "i") #'ende-speech--configure-input)
(define-key ende-speech-configure-mode-map (kbd "l") #'ende-speech--configure-models-path)
(define-key ende-speech-configure-mode-map (kbd "m") #'ende-speech--configure-mode)
(define-key ende-speech-configure-mode-map (kbd "o") #'ende-speech--configure-model)
(define-key ende-speech-configure-mode-map (kbd "p") #'ende-speech--configure-port)
(define-key ende-speech-configure-mode-map (kbd "s") #'ende-speech--configure-server)
(define-key ende-speech-configure-mode-map (kbd "u") #'ende-speech--configure-auth-user)
(define-key ende-speech-configure-mode-map (kbd "q") #'ende-speech--configure-quit)
(define-key ende-speech-configure-mode-map [escape] #'ende-speech--configure-quit)
(define-key ende-speech-configure-mode-map (kbd "RET") #'ende-speech--configure-save)

(defun ende-speech--init-draft ()
  "Keep unapplied settings local, including new options after a reload."
  (dolist (variable ende-speech--configuration-variables)
    (unless (local-variable-p variable)
      (set (make-local-variable variable) (default-value variable)))))

(define-derived-mode ende-speech-configure-mode special-mode "Ende-Speech-Configure"
  "Read-only settings view for speech dictation."
  (ende-speech--init-draft))

(defvar ende-speech-transcript-mode-map (make-sparse-keymap)
  "Keymap for `ende-speech-transcript-mode'.")

(define-key ende-speech-transcript-mode-map (kbd "C-c C-c") #'ende-speech--accept)
(define-key ende-speech-transcript-mode-map (kbd "C-c C-k") #'ende-speech--reject)
(define-key ende-speech-transcript-mode-map (kbd "C-c C-r") #'ende-speech-toggle-recording)
(define-key ende-speech-transcript-mode-map (kbd "C-c C-t") #'ende-speech-retry-failed)
(define-key ende-speech-transcript-mode-map (kbd "C-c C-m") #'ende-speech-select-model)

(define-derived-mode ende-speech-transcript-mode fundamental-mode "Ende-Speech"
  "Edit the transcript, then use C-c C-c to accept or C-c C-k to discard.
In Recorded mode, C-c C-r toggles recording and C-c C-t retries failed clips."
  (unless (ende-speech--recorded-p ende-speech--active-session)
    (add-hook 'pre-command-hook #'ende-speech--before-command nil t)
    (add-hook 'post-command-hook #'ende-speech--after-command nil t))
  (setq-local header-line-format '(:eval (ende-speech--header-line))))

(defun ende-speech--header-line ()
  "Return the status line for the current transcript buffer."
  (let ((session (and (boundp 'ende-speech--active-session)
                      ende-speech--active-session)))
    (if (and session (eq (ende-speech--session-buffer session)
                         (current-buffer)))
        (let ((destination (ende-speech--session-destination session)))
          (concat (when-let* (((ende-speech--recipient-p destination))
                              (label (ende-speech--recipient-label destination)))
                    (concat label " | "))
                  (if (ende-speech--recorded-p session)
                      (ende-speech--recorded-header session)
                    (format "Ende speech — %s | C-c C-c accept | C-c C-k cancel"
                            (ende-speech--session-status session)))))
      "Ende speech — closed")))

(defun ende-speech--configuration-buffer ()
  "Return the live speech configuration buffer, creating it if needed."
  (get-buffer-create "*ende-speech-configure*"))

(defun ende-speech--nonempty (value)
  "Return optional setting VALUE, treating an empty string as nil."
  (unless (equal value "") value))

(defun ende-speech--forget-draft-catalog ()
  "Retire the current speech draft's model lookup."
  (when ende-speech--draft-catalog
    (let ((catalog ende-speech--draft-catalog))
      (setq ende-speech--draft-catalog nil)
      (ende-speech-models-cancel catalog))))

(defun ende-speech--draft-catalog-current-p (catalog)
  "Return non-nil if CATALOG still belongs to the current endpoint draft."
  (and (eq catalog ende-speech--draft-catalog) (eq ende-speech-mode 'recorded)
       (equal (ende-speech-models-profile catalog)
              (ignore-errors (ende-speech--request-profile (ende-speech--server-url))))))

(defun ende-speech--render-configuration ()
  "Render the speech settings into the current configuration buffer."
  (ende-speech--init-draft)
  (when (and ende-speech--draft-catalog
             (not (ende-speech--draft-catalog-current-p ende-speech--draft-catalog)))
    (ende-speech--forget-draft-catalog))
  (let ((inhibit-read-only t)
        (tls (symbol-value (ende-speech--option 'tls))))
    (erase-buffer)
    (insert (format "%-8s - %-18s %s\n"
                    "m" "Mode:" (capitalize (symbol-name ende-speech-mode))))
    (insert (format "%-8s - %-18s %s\n"
                    "a" "API Path:" (symbol-value (ende-speech--option 'path))))
    (insert
     (format "%-8s - %-18s " "e" "Encryption:")
     (propertize
      (if tls
          "On - TLS with certificate verification"
        (if (eq ende-speech-mode 'recorded) "Off - loopback HTTP only" "Off - voice sent unencrypted!"))
      'face (if tls 'success 'error))
     "\n")
    (insert (format "%-8s - %-18s %s\n"
                    "i" "Input:" (or ende-speech-input-device
                                     "System default")))
    (insert (format "%-8s - %-18s %s\n"
                    "p" "Port:" (symbol-value (ende-speech--option 'port))))
    (insert (format "%-8s - %-18s %s\n"
                    "s" "Server:" (symbol-value (ende-speech--option 'host))))
    (when (eq ende-speech-mode 'recorded)
      (insert (format "%-8s - %-18s %s\n" "o" "Model ID:"
                      (if (string-blank-p (or ende-speech-recorded-model ""))
                          "Automatic" ende-speech-recorded-model))
              (format "%-8s - %-18s %s\n" "l" "Models path:"
                      (or (ende-speech--nonempty ende-speech-recorded-models-path) "Derive from API path"))
              (format "%-8s - %-18s %s\n" "u" "Auth-source login:"
                      (or (ende-speech--nonempty ende-speech-recorded-auth-source-user) "None"))
              (format "%-8s - Refresh model list%s\n" "g"
                      (if-let* ((catalog ende-speech--draft-catalog))
                          (cond ((ende-speech-models-pending catalog) " (loading…; o for manual entry)")
                                ((ende-speech-models-error catalog)
                                 (format " — %s; o for manual entry" (ende-speech-models-error catalog)))
                                (t (format " — %d available; o to choose" (length (ende-speech-models-ids catalog)))))
                        " (o to discover or choose)"))))
    (insert "\n"
            (format "%-8s - Quit without saving\n" "q/Esc")
            (format "%-8s - Save and quit\n" "Enter"))
    (goto-char (point-min))))

(defun ende-speech--configure-save ()
  "Apply pending speech settings for this Emacs session and close the buffer."
  (interactive)
  (let ((url (ende-speech--server-url)))
    (when (eq ende-speech-mode 'recorded)
      (ende-speech--request-profile url)
      (setq ende-speech-recorded-model (ende-speech--validate-model ende-speech-recorded-model))))
  (dolist (variable ende-speech--configuration-variables)
    (set-default variable (symbol-value variable)))
  (quit-window t))

(defun ende-speech--configure-quit ()
  "Discard pending speech settings and close the configuration buffer."
  (interactive)
  (quit-window t))

(defun ende-speech-configure ()
  "Open the speech configuration buffer."
  (interactive)
  (let ((buffer (ende-speech--configuration-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ende-speech-configure-mode)
        (ende-speech-configure-mode))
      (ende-speech--render-configuration))
    (pop-to-buffer buffer)))

(defun ende-speech--json-value (key object)
  "Return KEY's value from JSON alist OBJECT, accepting symbol or string keys."
  (and (listp object)
       (or (assq key object)
           (assoc (symbol-name key) object))))

(defun ende-speech--json-get (key object)
  "Return the value for symbol KEY from JSON alist OBJECT."
  (let ((entry (ende-speech--json-value key object)))
    (cdr entry)))

(defun ende-speech--pactl-output (pactl &rest arguments)
  "Run PACTL with ARGUMENTS and return (STATUS . OUTPUT)."
  (with-temp-buffer
    (let ((status
           (condition-case nil
               (apply #'process-file pactl nil t nil arguments)
             (error nil))))
      (cons status (buffer-string)))))

(defun ende-speech--json-source-devices (output)
  "Parse pactl JSON OUTPUT into (t . DEVICES), or return nil if invalid."
  (condition-case nil
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (sources (json-read-from-string output)))
        (when (listp sources)
          (cons t
                (delq nil
                      (mapcar
                       (lambda (source)
                         (let ((name (ende-speech--json-get 'name source))
                               (description
                                (ende-speech--json-get 'description source)))
                           (when (and (stringp name)
                                      (not (string-empty-p name)))
                             (cons (if (and (stringp description)
                                            (not (string-empty-p description)))
                                       description
                                     name)
                                   name))))
                       sources)))))
    (error nil)))

(defun ende-speech--text-source-devices (output)
  "Parse legacy text-format pactl OUTPUT into (t . DEVICES), or nil."
  (let ((case-fold-search nil)
        devices)
    (dolist (source (split-string output "^Source #[^\n]*\n" t))
      (let ((name (and (string-match "^[ \t]*Name:[ \t]*\\(.*\\)$" source)
                       (string-trim (match-string 1 source))))
            (description
             (and (string-match "^[ \t]*Description:[ \t]*\\(.*\\)$" source)
                  (string-trim (match-string 1 source)))))
        (when (and name (not (string-empty-p name)))
          (push (cons (if (and description (not (string-empty-p description)))
                          description name)
                      name)
                devices))))
    (cons t (nreverse devices))))

(defun ende-speech--device-candidates (devices)
  "Build friendly completion candidates from description/name pairs DEVICES."
  (let ((labels (mapcar #'car devices)))
    (cons
     (cons "System default" nil)
     (mapcar
      (lambda (device)
        (let ((label (car device))
              (name (cdr device)))
          (cons (if (or (equal label "System default")
                        (> (cl-count label labels :test #'equal) 1))
                    (format "%s [%s]" label name)
                  label)
                name)))
      devices))))

(defun ende-speech--discover-input-devices ()
  "Return display-name/source-name pairs discovered using pactl.
Try JSON first, then older pactl's normal text listing."
  (let ((default-directory temporary-file-directory)
        pactl json-result text-result)
    (setq pactl (executable-find "pactl"))
    (unless pactl
      (user-error "Cannot list audio inputs: pactl is unavailable"))
    (setq json-result
          (ende-speech--pactl-output pactl "--format=json" "list" "sources"))
    (let ((devices
           (and (integerp (car json-result))
                (= (car json-result) 0)
                (ende-speech--json-source-devices (cdr json-result)))))
      (unless devices
        (setq text-result (ende-speech--pactl-output pactl "list" "sources"))
        (setq devices
              (and (integerp (car text-result))
                   (= (car text-result) 0)
                   (ende-speech--text-source-devices (cdr text-result)))))
      (unless devices
        (user-error "Cannot list audio inputs: pactl enumeration failed"))
      (ende-speech--device-candidates (cdr devices)))))

(defun ende-speech--validate-api-path (path)
  "Return PATH if it is a valid URL path, otherwise signal a user error."
  (let ((case-fold-search nil))
    (unless (and (stringp path)
                 (string-match-p
                  "\\`/\\(?:[A-Za-z0-9._~!$&'()*+,;=:@/-]\\|%[0-9A-Fa-f]\\{2\\}\\)*\\'"
                  path))
      (user-error "API path must be an absolute URL path; percent-encode special characters")))
  path)

(defun ende-speech--validate-server (host)
  "Return HOST if it is a hostname or IP address, otherwise signal a user error."
  (let ((address (if (and (stringp host)
                          (string-prefix-p "[" host)
                          (string-suffix-p "]" host))
                     (substring host 1 -1)
                   host))
        (case-fold-search t))
    (unless
        (and (stringp address)
             (if (string-match-p ":" address)
                 (and (string-match-p "\\`[[:xdigit:]:.]+\\'" address)
                      (network-lookup-address-info address 'ipv6 'numeric))
               (and (equal host address)
                    (<= (length (string-remove-suffix "." address)) 253)
                    (cl-every
                     (lambda (label)
                       (string-match-p
                        "\\`[a-z0-9]\\(?:[a-z0-9-]\\{0,61\\}[a-z0-9]\\)?\\'"
                        label))
                     (split-string (string-remove-suffix "." address) "\\."))
                    (or (not (string-match-p
                              "\\`[0-9]+\\(?:\\.[0-9]+\\)\\{3\\}\\.?\\'" address))
                        (network-lookup-address-info
                         (string-remove-suffix "." address) 'ipv4 'numeric)))))
      (user-error "Server must be a hostname or IP address, not a URL or host:port")))
  host)

(defun ende-speech--validate-port (port)
  "Return PORT if it is an integer from 1 to 65535, otherwise signal a user error."
  (unless (and (integerp port) (<= 1 port 65535))
    (user-error "Port must be an integer from 1 to 65535"))
  port)

(defun ende-speech--validate-model (model)
  "Return the literal MODEL override, or nil for Automatic."
  (cond ((or (null model) (equal model "")) nil)
        ((ende-valid-model-id-p model) (unless (string-blank-p model) model))
        (t (user-error "Model ID must be a bounded, single-line identifier"))))

(defun ende-speech--require-recorded-mode ()
  "Signal a user error outside of Recorded speech configuration."
  (ende-speech--init-draft)
  (unless (eq ende-speech-mode 'recorded) (user-error "This setting is for Recorded mode")))

(defun ende-speech--configure-models-path ()
  "Override the Recorded endpoint's model-list path, or clear the override."
  (interactive)
  (ende-speech--require-recorded-mode)
  (let ((path (read-string "Models path (empty: derive): " ende-speech-recorded-models-path)))
    (setq ende-speech-recorded-models-path
          (unless (string-empty-p path) (ende-speech--validate-api-path path))))
  (ende-speech--render-configuration))

(defun ende-speech--configure-auth-user ()
  "Select an exact auth-source login for Recorded HTTPS, or disable auth."
  (interactive)
  (ende-speech--require-recorded-mode)
  (let ((user (read-string "Auth-source login, not API key (empty: none): "
                           ende-speech-recorded-auth-source-user)))
    (setq ende-speech-recorded-auth-source-user (unless (string-empty-p user) user)))
  (ende-speech--render-configuration))

(defun ende-speech--configure-mode ()
  "Select the speech transcription mode."
  (interactive)
  (ende-speech--init-draft)
  (setq ende-speech-mode
        (if (equal (completing-read "Mode: " '("Realtime" "Recorded") nil t nil nil
                                    (capitalize (symbol-name ende-speech-mode)))
                   "Recorded")
            'recorded 'realtime))
  (ende-speech--render-configuration))

(defun ende-speech--configure-model (&optional refresh)
  "Choose a Recorded model, Automatic, or a manual override.
With prefix REFRESH, request a fresh catalog without changing the draft."
  (interactive "P")
  (ende-speech--require-recorded-mode)
  (unless (and ende-speech--draft-catalog (ende-speech--draft-catalog-current-p ende-speech--draft-catalog))
    (ende-speech--forget-draft-catalog)
    (setq ende-speech--draft-catalog
          (ende-speech-models-create :profile (ende-speech--request-profile (ende-speech--server-url))))
    (add-hook 'kill-buffer-hook #'ende-speech--forget-draft-catalog nil t)
    (add-hook 'change-major-mode-hook #'ende-speech--forget-draft-catalog nil t))
  (let* ((buffer (current-buffer))
         (catalog ende-speech--draft-catalog)
         (changed (lambda ()
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (when (eq catalog ende-speech--draft-catalog) (ende-speech--render-configuration))))))
         (choice (ende-speech-models-choose catalog ende-speech-recorded-model changed refresh)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (not (eq choice :unchanged)) (ende-speech--draft-catalog-current-p catalog))
          (setq ende-speech-recorded-model (ende-speech--validate-model choice)))
        (when (eq catalog ende-speech--draft-catalog) (ende-speech--render-configuration))))))

(defun ende-speech--configure-refresh-models ()
  "Refresh the Recorded model list without changing the draft selection."
  (interactive)
  (ende-speech--configure-model t))

(defun ende-speech--configure-api-path ()
  "Set the selected mode's API path."
  (interactive)
  (let ((var (ende-speech--option 'path)))
    (set var (ende-speech--validate-api-path (read-string "API Path: " (symbol-value var)))))
  (ende-speech--render-configuration))

(defun ende-speech--configure-encryption ()
  "Configure encryption for the selected mode."
  (interactive)
  (let ((var (ende-speech--option 'tls)))
    (set var (equal (completing-read "Encryption: " '("Off" "On") nil t nil nil
                                     (if (symbol-value var) "On" "Off"))
                    "On")))
  (ende-speech--render-configuration))

(defun ende-speech--configure-input ()
  "Choose a PulseAudio/PipeWire input device."
  (interactive)
  (let* ((devices (ende-speech--discover-input-devices))
         (names (mapcar #'car devices))
         (current
          (or (car (cl-find ende-speech-input-device (cdr devices)
                            :key #'cdr :test #'equal))
              "System default"))
         (completion-ignore-case t)
         (completion-styles '(substring))
         (choice (completing-read "Input: " names nil t nil nil current))
         (selected (assoc choice devices)))
    (unless selected
      (user-error "Select an available audio input"))
    (setq ende-speech-input-device (cdr selected))
    (ende-speech--render-configuration)))

(defun ende-speech--configure-server ()
  "Set the selected mode's server host."
  (interactive)
  (let ((var (ende-speech--option 'host)))
    (set var (ende-speech--validate-server (read-string "Server: " (symbol-value var)))))
  (ende-speech--render-configuration))

(defun ende-speech--configure-port ()
  "Set the selected mode's server port."
  (interactive)
  (let ((var (ende-speech--option 'port)))
    (set var (ende-speech--validate-port (read-number "Port: " (symbol-value var)))))
  (ende-speech--render-configuration))

(defun ende-speech--session-active-p (session)
  "Return non-nil if SESSION is the current non-terminal speech session."
  (and session
       (eq session ende-speech--active-session)
       (not (eq (ende-speech--session-state session) 'terminal))))

(defun ende-speech--transcript-text (session)
  "Return the visible transcript text for SESSION."
  (let ((buffer (ende-speech--session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-restriction
          (when (ende-speech--recorded-p session) (widen))
          (buffer-substring-no-properties (point-min) (point-max)))))))

(defun ende-speech--before-command ()
  "Remember point and the buffer modification tick before a command."
  (setq ende-speech--command-point (point)
        ende-speech--command-tick (buffer-chars-modified-tick)))

(defun ende-speech--after-command ()
  "Clear recognition after point moves without a buffer edit."
  (let ((session ende-speech--active-session))
    (when (and (ende-speech--session-active-p session)
               ende-speech--command-point
               (/= (point) ende-speech--command-point)
               (= (buffer-chars-modified-tick) ende-speech--command-tick))
      (ende-speech--clear-recognition session)))
  (setq ende-speech--command-point nil
        ende-speech--command-tick nil))

(defun ende-speech--clear-recognition (session)
  "Clear SESSION's recognition context and pause audio until acknowledged."
  (unless (or (ende-speech--recorded-p session) (ende-speech--session-clear-pending session))
    (setf (ende-speech--session-clear-pending session) t
          (ende-speech--session-needs-separator session) t)
    (ende-speech--set-status session "Clearing...")
    (condition-case err
        (ende-speech--send-json
         (ende-speech--session-websocket session)
         '((type . "input_audio_buffer.clear")))
      (error
       (ende-speech--fail
        session (format "recognition reset failed: %s"
                        (error-message-string err)))))))

(defun ende-speech--handle-delta (session delta)
  "Insert DELTA at point in SESSION's transcript buffer."
  (let ((buffer (ende-speech--session-buffer session)))
    (when (and (buffer-live-p buffer) (not (string-empty-p delta)))
      (with-current-buffer buffer
        (let* ((separator
                (and (ende-speech--session-needs-separator session)
                     (> (point) (point-min))
                     (eq (char-syntax (char-before)) ?w)
                     (not (string-match-p "\\`[ \t\n\r,.!?:;]" delta))))
               (bytes (+ (ende-speech--session-transcript-bytes session)
                         (string-bytes delta) (if separator 1 0))))
          (when (> bytes ende-speech-max-transcript-bytes)
            (error "Transcript byte limit exceeded"))
          (insert (if separator " " "") delta)
          (setf (ende-speech--session-transcript-bytes session) bytes
                (ende-speech--session-needs-separator session) nil)
          (force-mode-line-update))))))

(defun ende-speech--set-status (session status)
  "Set SESSION's status line to STATUS."
  (let ((buffer (ende-speech--session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setf (ende-speech--session-status session) status)
        (force-mode-line-update)))))

(defun ende-speech--websocket-open-p (websocket)
  "Return non-nil when WEBSOCKET can currently send data."
  (and websocket (eq (ende-websocket-state websocket) 'open)))

(defun ende-speech--send-json (websocket object)
  "Send OBJECT as a JSON text frame over WEBSOCKET."
  (ende-websocket-send-text websocket (json-encode object)))

(defun ende-speech--start-recorder (session device on-audio on-error)
  "Capture DEVICE for SESSION, passing PCM to ON-AUDIO and failures to ON-ERROR."
  (let* ((default-directory (ende-curl-local-directory))
         (command
          (append
           (list (or (executable-find "parec")
                     (user-error "parec is unavailable; cannot record audio"))
                 "--raw" "--format=s16le" "--channels=1" "--rate=16000")
           (when device (list (concat "--device=" device)))))
         (stderr-buffer (generate-new-buffer " *ende-speech-stderr*"))
         (coding-system-for-read 'no-conversion)
         (coding-system-for-write 'no-conversion)
         process)
    (setf (ende-speech--session-recorder-stderr session) stderr-buffer)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "ende-speech-parec"
                 :command command
                 :connection-type 'pipe
                 :stderr stderr-buffer
                 :noquery t
                 :coding 'no-conversion
                 :filter
                 (lambda (proc chunk)
                   (when (and (ende-speech--session-active-p session)
                              (eq proc (ende-speech--session-recorder session)))
                     (funcall on-audio (encode-coding-string chunk 'binary t))))
                 :sentinel
                 (lambda (proc event)
                   (when (and (ende-speech--session-active-p session)
                              (eq proc (ende-speech--session-recorder session))
                              (not (string-match-p "running" event)))
                     (funcall on-error (format "recorder stopped (%s)" (string-trim event)))))))
          (setf (ende-speech--session-recorder session) process)
          (set-process-coding-system process 'no-conversion 'no-conversion))
      (unless process
        (when (buffer-live-p stderr-buffer)
          (kill-buffer stderr-buffer))))))

(defun ende-speech--stop-recorder (session)
  "Stop SESSION's recorder if it is still running."
  (let ((process (ende-speech--session-recorder session)))
    ;; Deletion may run the sentinel synchronously.  Retire its identity first.
    (setf (ende-speech--session-recorder session) nil)
    (when (and process (process-live-p process))
      (condition-case nil
          (delete-process process)
        (error nil)))
    (let ((stderr-buffer (ende-speech--session-recorder-stderr session)))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))
      (setf (ende-speech--session-recorder-stderr session) nil))))

;;;; Recorded clips

(defun ende-speech--resolved-model (session)
  "Return SESSION's upload model, nil for server default, or :pending."
  (let* ((catalog (ende-speech--recorded-catalog session))
         (ids (and catalog (ende-speech-models-ids catalog))))
    (cond ((null catalog) :pending)
          ((ende-speech--recorded-model session))
          ((ende-speech-models-error catalog) nil)
          ((length= ids 1) (car ids))
          (t :pending))))

(defun ende-speech--model-header (session)
  "Describe SESSION's model selection and any action needed to drain clips."
  (let* ((catalog (ende-speech--recorded-catalog session))
         (model (ende-speech--resolved-model session)))
    (cond ((null catalog) "Preparing endpoint…")
          ((ende-speech-models-pending catalog) "Loading models… | C-c C-m for manual entry")
          ((ende-speech-models-error catalog)
           (format "C-c C-m model: %s (%s)" (or (ende-bounded-single-line model 64) "server default")
                   (ende-speech-models-error catalog)))
          ((eq model :pending)
           (format "C-c C-m choose model (%d available)" (length (ende-speech-models-ids catalog))))
          (t (format "C-c C-m model: %s" (ende-bounded-single-line model 64))))))

(defun ende-speech--recorded-header (session)
  "Describe SESSION's microphone, outstanding work and controls separately."
  (let* ((clips (ende-speech--recorded-clips session))
         (recording (ende-speech--recorded-recording session))
         (failed (cl-count 'failed clips :key #'ende-speech--clip-state))
         (elapsed (if recording (max 0 (floor (- (float-time) (ende-speech--recorded-started session)))) 0)))
    (concat (if recording (format "Mic on %d:%02d" (/ elapsed 60) (% elapsed 60)) "Mic off")
            (format " | %d pending" (- (length clips) (if recording 1 0)))
            (if (zerop failed) "" (format " | %d failed: C-c C-t retry" failed))
            (if (eq (ende-speech--session-state session) 'finishing) " | Finishing" "")
            " | " (ende-speech--model-header session)
            (unless (eq (ende-speech--session-state session) 'finishing)
              (format " | C-c C-r %s | C-c C-c finish" (if recording "stop" "record")))
            " | C-c C-k cancel")))

(defun ende-speech--refresh-header (session)
  "Refresh the header in SESSION's transcript buffer."
  (when (buffer-live-p (ende-speech--session-buffer session))
    (with-current-buffer (ende-speech--session-buffer session) (force-mode-line-update))))

(defun ende-speech--stop-clock (session)
  "Stop SESSION's capture clock."
  (when-let* ((timer (ende-speech--recorded-timer session))) (cancel-timer timer))
  (setf (ende-speech--recorded-timer session) nil
        (ende-speech--recorded-started session) nil))

(defun ende-speech--clip-result (session clip text failure)
  "Apply TEXT to CLIP in SESSION, or retain it for retry on FAILURE."
  (unless failure
    (condition-case err
        (let ((bytes (+ (ende-speech--session-transcript-bytes session) (string-bytes text))))
          (when (> bytes ende-speech-max-transcript-bytes) (error "Transcript byte limit exceeded"))
          (ende-speech--replace-clip clip text)
          (setf (ende-speech--session-transcript-bytes session) bytes
                (ende-speech--recorded-clips session) (delq clip (ende-speech--recorded-clips session)))
          (ende-speech-audio-delete (ende-speech--clip-audio clip)))
      ((error quit) (setq failure (error-message-string err)))))
  (when failure
    (ende-speech--set-clip-state clip 'failed failure)
    (message "ende speech: clip %d failed: %s (C-c C-t to retry)" (ende-speech--clip-number clip) failure)))

(defun ende-speech--upload-clip (session clip model)
  "Start one transcription attempt for CLIP in SESSION using resolved MODEL."
  ;; The same clip can be retried.  Only this particular attempt may settle it.
  (let* ((flight (list clip))
         (current (lambda () (and (ende-speech--session-active-p session)
                                  (eq flight (ende-speech--recorded-flight session)))))
         (done (lambda (text failure)
                 (when (funcall current)
                   (setf (ende-speech--recorded-flight session) nil)
                   (ende-speech--clip-result session clip text failure)
                   (ende-speech--advance session)))))
    (setf (ende-speech--recorded-flight session) flight)
    (ende-speech--set-clip-state clip 'transcribing)
    (condition-case err
        (let ((cancel (ende-speech-audio-transcribe
                       (ende-speech--clip-audio clip)
                       (ende-speech-models-profile (ende-speech--recorded-catalog session))
                       model done current)))
          (if (funcall current) (setcdr flight cancel) (funcall cancel)))
      ((error quit) (funcall done nil (error-message-string err))))))

(defun ende-speech--advance (session)
  "Run the next queued clip or complete SESSION's pending acceptance."
  (when (ende-speech--session-active-p session)
    (unless (ende-speech--recorded-flight session)
      (let ((clips (ende-speech--recorded-clips session)))
        (if-let* ((clip (cl-find 'queued clips :key #'ende-speech--clip-state)))
            (let ((model (ende-speech--resolved-model session)))
              (unless (eq model :pending) (ende-speech--upload-clip session clip model)))
          (when (and (null clips) (eq (ende-speech--session-state session) 'finishing))
            (condition-case err (ende-speech--terminate session t nil t)
              (user-error (message "ende speech: %s" (error-message-string err))))))))
    (ende-speech--refresh-header session)))

(defun ende-speech--stop-clip (session &optional failure)
  "Stop SESSION's microphone and queue its clip, or report capture FAILURE."
  (when-let* ((clip (ende-speech--recorded-recording session)))
    (setf (ende-speech--recorded-recording session) nil)
    (ende-speech--stop-recorder session)
    (ende-speech--stop-clock session)
    (cond
     ((zerop (ende-speech-audio-bytes (ende-speech--clip-audio clip)))
      (ende-speech--clip-result session clip "" nil)
      (message "ende speech: no samples captured%s" (if failure (concat ": " failure) "")))
     (failure (ende-speech--clip-result session clip nil failure))
     (t (ende-speech--set-clip-state clip 'queued)))
    (ende-speech--advance session)))

(defun ende-speech--start-clip (session)
  "Anchor a new clip at transcript point and start capturing immediately."
  (let* ((clips (ende-speech--recorded-clips session))
         (used (cl-loop for clip in clips sum (ende-speech-audio-bytes (ende-speech--clip-audio clip))))
         (audio (ende-speech-audio-create (- ende-speech-max-pending-audio-bytes used)))
         clip)
    (condition-case err
        (progn
          (with-current-buffer (ende-speech--session-buffer session)
            (setq clip (ende-speech--insert-clip (cl-incf (ende-speech--recorded-number session)) audio)))
          (setf (ende-speech--recorded-clips session) (nconc clips (list clip))
                (ende-speech--recorded-started session) (float-time)
                (ende-speech--recorded-recording session) clip)
          (ende-speech--start-recorder
           session (ende-speech--recorded-device session)
           (lambda (bytes)
             (condition-case problem
                 (when (ende-speech-audio-append audio bytes)
                   (message "ende speech: audio limit reached; stopping clip %d" (ende-speech--clip-number clip))
                   (ende-speech--stop-clip session))
               (error (ende-speech--stop-clip session (error-message-string problem)))))
           (lambda (reason) (ende-speech--stop-clip session reason)))
          (setf (ende-speech--recorded-timer session)
                (run-at-time 1 1 #'ende-speech--refresh-header session))
          (ende-speech--refresh-header session))
      ((error quit)
       (ende-speech--stop-recorder session)
       (ende-speech--stop-clock session)
       (setf (ende-speech--recorded-recording session) nil
             (ende-speech--recorded-clips session) (delq clip (ende-speech--recorded-clips session)))
       (ende-speech-audio-delete audio)
       (when clip (ende-speech--replace-clip clip ""))
       (signal (car err) (cdr err))))))

(defun ende-speech--discard-clips (session)
  "Release all outstanding clip resources after SESSION becomes terminal."
  (when-let* ((catalog (ende-speech--recorded-catalog session))) (ende-speech-models-cancel catalog))
  (ende-speech--stop-clock session)
  (when-let* ((cancel (cdr (ende-speech--recorded-flight session)))) (funcall cancel))
  (dolist (clip (ende-speech--recorded-clips session))
    (ende-speech-audio-delete (ende-speech--clip-audio clip))
    (delete-overlay (ende-speech--clip-anchor clip)))
  (setf (ende-speech--recorded-clips session) nil
        (ende-speech--recorded-recording session) nil
        (ende-speech--recorded-flight session) nil))

;;;; Session lifecycle

(defun ende-speech--release-websocket (session)
  "Forget SESSION's WebSocket and cancel its pending cleanup timeout."
  (when-let* ((timer (ende-speech--session-cleanup-timer session)))
    (cancel-timer timer))
  (setf (ende-speech--session-cleanup-timer session) nil
        (ende-speech--session-websocket session) nil))

(defun ende-speech--cleanup-failed (session reason)
  "Abort SESSION's WebSocket and report final audio clear failure REASON."
  (let ((websocket (ende-speech--session-websocket session)))
    (ende-speech--release-websocket session)
    (when websocket
      (ende-websocket-abort websocket)
      (message "ende speech: final audio clear failed: %s" reason))))

(defun ende-speech--close-websocket (session)
  "Queue SESSION's final audio clear before gracefully closing.
Backpressure defers cleanup until a writable callback, bounded by a timeout."
  (when-let* ((websocket (ende-speech--session-websocket session)))
    (condition-case err
        (progn
          (when (and (ende-speech--session-cleanup-timer session)
                     (not (ende-speech--websocket-open-p websocket)))
            (error "connection no longer open"))
          (when (ende-speech--websocket-open-p websocket)
            (ende-speech--send-json
             websocket '((type . "input_audio_buffer.clear"))))
          (ende-websocket-close websocket)
          (ende-speech--release-websocket session))
      (ende-websocket-backpressure
       (unless (ende-speech--session-cleanup-timer session)
         (setf (ende-speech--session-cleanup-timer session)
               (run-at-time ende-speech--cleanup-timeout nil
                            #'ende-speech--cleanup-failed session
                            "timed out waiting for output capacity"))))
      (error
       (ende-speech--cleanup-failed session (error-message-string err))))))

(defun ende-speech--websocket-writable (session websocket)
  "Retry SESSION's deferred final clear when WEBSOCKET becomes writable."
  (when (and (eq websocket (ende-speech--session-websocket session))
             (ende-speech--session-cleanup-timer session))
    (ende-speech--close-websocket session)))

(defun ende-speech--clear-session (session kill-buffer)
  "Finish cleanup for SESSION; KILL-BUFFER controls transcript-buffer killing."
  (let* ((buffer (ende-speech--session-buffer session))
         (destination (ende-speech--session-destination session))
         (source (cond ((markerp destination) (marker-buffer destination))
                       ((ende-speech--recipient-p destination)
                        (ende-speech--recipient-source destination))))
         (source-window (ende-speech--session-source-window session))
         (transcript-window (ende-speech--session-transcript-window session)))
    (when (and kill-buffer (window-live-p transcript-window)
               (not (eq transcript-window source-window))
               (eq (window-buffer transcript-window) buffer)
               (not (window-dedicated-p transcript-window)))
      (condition-case nil (delete-window transcript-window) (error nil)))
    (when (and kill-buffer (buffer-live-p buffer))
      (condition-case nil (kill-buffer buffer) (error nil)))
    (if (markerp destination)
        (set-marker destination nil)
      (setf (ende-speech--session-destination session) nil))
    (when (eq session ende-speech--active-session)
      (setq ende-speech--active-session nil))
    (when (and (buffer-live-p source)
               (window-live-p source-window))
      (select-window source-window)
      (unless (eq (window-buffer source-window) source)
        (set-window-buffer source-window source)))))

(defun ende-speech--insert-at-marker (marker text)
  "Insert TEXT at the saved source MARKER."
  (let ((buffer (and (markerp marker) (marker-buffer marker))))
    (unless (and (buffer-live-p buffer) (marker-position marker))
      (error "Original destination buffer or marker no longer exists"))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (goto-char marker)
        (insert text)))))

(defun ende-speech--terminate (session accept &optional report kill-buffer)
  "Terminate SESSION, accepting its transcript when ACCEPT is non-nil.
REPORT, when non-nil, is shown to the user; KILL-BUFFER controls buffer killing."
  (when (ende-speech--session-active-p session)
    (when (and accept (ende-speech--recorded-p session) (ende-speech--recorded-clips session))
      (user-error "Cannot accept a transcript with unfinished clips"))
    ;; Terminal state comes first so recording and transcript callbacks are inert.
    (setf (ende-speech--session-state session) 'terminal)
    (let ((text (and accept (ende-speech--transcript-text session)))
          (destination (ende-speech--session-destination session))
          delivered delivery-error)
      (unwind-protect
          (progn
            (ende-speech--stop-recorder session)
            (if (ende-speech--recorded-p session) (ende-speech--discard-clips session)
              (ende-speech--close-websocket session))
            (when accept
              (condition-case err
                  (progn
                    (if (ende-speech--recipient-p destination)
                        (funcall (ende-speech--recipient-on-accept destination) text)
                      (ende-speech--insert-at-marker destination text))
                    (setq delivered t))
                ((error quit) (setq delivery-error err)))))
        (ende-speech--clear-session
         session (and kill-buffer (or (not accept) delivered))))
      (cond
       (delivery-error
        (user-error "%s failed; transcript preserved in %s: %s"
                    (if (ende-speech--recipient-p destination) "Delivery" "Insertion")
                    (buffer-name (ende-speech--session-buffer session))
                    (error-message-string delivery-error)))
       (report (message "ende speech: %s" report))))))

(defun ende-speech--fail (session reason)
  "Stop SESSION, preserving its transcript and reporting REASON."
  (when (ende-speech--session-active-p session)
    (ende-speech--terminate session nil reason)))

(defun ende-speech--transcript-buffer-killed ()
  "Cancel the active session if its transcript buffer is killed."
  (let ((session ende-speech--active-session))
    (when (and (ende-speech--session-active-p session)
               (eq (ende-speech--session-buffer session) (current-buffer)))
      (ende-speech--terminate session nil nil nil))))

(defun ende-speech--current-session ()
  (let ((session ende-speech--active-session))
    (unless (and (ende-speech--session-active-p session)
                 (eq (ende-speech--session-buffer session) (current-buffer)))
      (user-error "No active speech session"))
    session))

(defun ende-speech--current-recorded ()
  "Return the current Recorded session or signal a user error."
  (let ((session (ende-speech--current-session)))
    (unless (ende-speech--recorded-p session) (user-error "This control is for Recorded mode"))
    session))

(defun ende-speech-toggle-recording ()
  "Stop and queue the current clip, or start a new clip at point."
  (interactive)
  (let ((session (ende-speech--current-recorded)))
    (when (eq (ende-speech--session-state session) 'finishing) (user-error "Finishing transcript"))
    (if (ende-speech--recorded-recording session) (ende-speech--stop-clip session)
      (ende-speech--start-clip session))))

(defun ende-speech-select-model (&optional refresh)
  "Choose a transcription model for this talk window, or enter one manually.
With prefix REFRESH, refresh the list.  The choice applies to future uploads
and retries, not to an upload already in flight."
  (interactive "P")
  (let* ((session (ende-speech--current-recorded))
         (catalog (or (ende-speech--recorded-catalog session) (user-error "Preparing speech endpoint")))
         (choice (ende-speech-models-choose catalog (ende-speech--recorded-model session)
                                           (apply-partially #'ende-speech--advance session) refresh)))
    (when (ende-speech--session-active-p session)
      (unless (eq choice :unchanged)
        (setf (ende-speech--recorded-model session) (ende-speech--validate-model choice)))
      (ende-speech--advance session))))

(defun ende-speech-retry-failed ()
  "Requeue failed clips without moving their placeholders."
  (interactive)
  (let* ((session (ende-speech--current-recorded))
         (failed (cl-remove-if-not (lambda (clip) (eq (ende-speech--clip-state clip) 'failed))
                                   (ende-speech--recorded-clips session))))
    (unless failed (user-error "No failed clips to retry"))
    (dolist (clip failed) (ende-speech--set-clip-state clip 'queued))
    (ende-speech--advance session)))

(defun ende-speech--accept ()
  "Finish recording and accept the edited transcript after all clips succeed."
  (interactive)
  (let ((session (ende-speech--current-session)))
    (if (not (ende-speech--recorded-p session)) (ende-speech--terminate session t nil t)
      (unless (eq (ende-speech--session-state session) 'finishing)
        (setf (ende-speech--session-state session) 'finishing)
        (if (ende-speech--recorded-recording session) (ende-speech--stop-clip session)
          (ende-speech--advance session))))))

(defun ende-speech--reject ()
  "Stop recording, cancel local uploads and discard this transcript."
  (interactive)
  (ende-speech--terminate (ende-speech--current-session) nil nil t))

(defun ende-speech--handle-event (session event)
  "Handle the supported realtime transcription EVENT for SESSION."
  (when (ende-speech--session-active-p session)
    (let ((type (ende-speech--json-get 'type event)))
      (cond
       ((equal type "session.created")
        (when (eq (ende-speech--session-state session) 'connecting)
          (setf (ende-speech--session-state session) 'configuring)
          (ende-speech--set-status session "Configuring...")
          (condition-case err
              (ende-speech--send-json
               (ende-speech--session-websocket session)
               '((type . "session.update") (session . ((sample_rate . 16000)))))
            (error
             (ende-speech--fail
              session (format "session setup failed: %s"
                              (error-message-string err)))))))
       ((equal type "session.updated")
        (when (eq (ende-speech--session-state session) 'configuring)
          (condition-case err
              (progn
                (ende-speech--start-recorder
                 session ende-speech-input-device
                 (lambda (bytes)
                   (unless (ende-speech--session-clear-pending session)
                     (condition-case err
                         (ende-websocket-send-binary (ende-speech--session-websocket session) bytes)
                       (error (ende-speech--fail session (format "audio forwarding failed: %s"
                                                                (error-message-string err)))))))
                 (lambda (reason) (ende-speech--fail session reason)))
                (setf (ende-speech--session-state session) 'listening)
                (ende-speech--set-status session "Listening..."))
            (error
             (ende-speech--fail
              session (format "could not start microphone: %s"
                              (error-message-string err)))))))
       ((equal type "input_audio_buffer.cleared")
        (when (and (eq (ende-speech--session-state session) 'listening)
                   (ende-speech--session-clear-pending session))
          (setf (ende-speech--session-clear-pending session) nil)
          (ende-speech--set-status session "Listening...")))
       ((equal type "conversation.item.input_audio_transcription.delta")
        (let ((delta (ende-speech--json-get 'delta event)))
          (unless (stringp delta)
            (error "Invalid transcription delta"))
          (unless (ende-speech--session-clear-pending session)
            (ende-speech--handle-delta session delta))))
       ((equal type "error")
        (let* ((error-object (ende-speech--json-get 'error event))
               (message-text (or (ende-speech--json-get 'message error-object)
                                 (ende-speech--json-get 'message event)
                                 "speech server reported an error")))
          (ende-speech--fail session (format "%s" message-text))))))))

(defun ende-speech--websocket-message (session websocket type text)
  "Decode and dispatch TEXT for SESSION, ignoring non-text TYPE messages."
  (when (and (ende-speech--session-active-p session)
             (eq websocket (ende-speech--session-websocket session))
             (eq type 'text))
    (condition-case err
        (let* ((json-object-type 'alist)
               (json-array-type 'list)
               (json-key-type 'string)
               (event (json-read-from-string text)))
          (ende-speech--handle-event session event))
      ((error quit)
       (ende-speech--fail
        session (format "speech event processing failed: %s"
                        (error-message-string err)))))))

(defun ende-speech--server-url ()
  "Validate the selected mode's settings and return its endpoint URL."
  (let ((host (ende-speech--validate-server (symbol-value (ende-speech--option 'host))))
        (port (ende-speech--validate-port (symbol-value (ende-speech--option 'port))))
        (path (ende-speech--validate-api-path (symbol-value (ende-speech--option 'path))))
        (tls (symbol-value (ende-speech--option 'tls))))
    (when (and (string-match-p ":" host)
               (not (string-prefix-p "[" host)))
      (setq host (concat "[" host "]")))
    (let ((url (format "%s%s://%s:%d%s" (if (eq ende-speech-mode 'recorded) "http" "ws")
                       (if tls "s" "") host port path)))
      (if (eq ende-speech-mode 'realtime) url
        (condition-case err (ende-curl--validated-url (list :url url))
          (error (user-error "%s" (error-message-string err))))))))

(defun ende-speech--request-profile (url)
  "Build the nonsecret upload and model-list profile for recorded URL."
  (let* ((parsed (url-generic-parse-url url))
         (path (string-remove-suffix "/" (url-filename parsed)))
         (override (ende-speech--nonempty ende-speech-recorded-models-path))
         (user (ende-speech--nonempty ende-speech-recorded-auth-source-user))
         (profile (list :name 'recorded-speech :url url :auth-method (if user 'auth-source 'none))))
    (when user
      (unless (and (stringp user) (string-match-p "\\`[[:alnum:]_.@+-]+\\'" user))
        (user-error "Auth-source login must be a nonempty account alias"))
      (setq profile (append profile (list :auth-source-user user :auth-source-host (url-host parsed)
                                         :auth-source-port (url-port parsed) :auth-scheme 'bearer))))
    (setf (url-filename parsed)
          (cond (override
                 (ende-speech--validate-api-path override)
                 (when (string-prefix-p "//" override) (user-error "Models path must not specify a host"))
                 override)
                ((string-suffix-p "/audio/transcriptions" path)
                 (concat (string-remove-suffix "/audio/transcriptions" path) "/models"))
                (t "/v1/models")))
    (condition-case err
        (progn
          (ende-curl--validated-url profile)
          (plist-put profile :models-url (ende-curl--validated-url profile (url-recreate-url parsed))))
      (error (user-error "%s" (error-message-string err))))))

(defun ende-speech--connect-realtime (session url)
  "Connect SESSION to the realtime speech WebSocket at URL."
  (setf (ende-speech--session-websocket session)
        (ende-websocket-connect
         url :limits ende-speech--websocket-limits
         :on-message (lambda (websocket type text)
                       (ende-speech--websocket-message session websocket type text))
         :on-writable (lambda (websocket) (ende-speech--websocket-writable session websocket))
         :on-close (lambda (websocket info)
                     (when (eq websocket (ende-speech--session-websocket session))
                       (if (ende-speech--session-cleanup-timer session)
                           (ende-speech--cleanup-failed session "connection closed before clear was queued")
                         (ende-speech--fail
                          session (format "WebSocket closed (%s, code %s): %s"
                                          (plist-get info :cause) (plist-get info :code)
                                          (plist-get info :reason)))))))))

(defun ende-speech-start-talking (&optional on-accept label)
  "Open an editable speech transcript for insertion at point.
If ON-ACCEPT is non-nil, call it with the accepted text instead of inserting
it, and show the optional destination LABEL in the transcript header.
Recorded mode starts the microphone immediately, even during model discovery.
Use C-c C-m to choose a model, C-c C-r for another clip, C-c C-c to finish,
C-c C-k to cancel, or C-c C-t to retry failures."
  (interactive)
  (when ende-speech--active-session
    (user-error "A speech session is already active"))
  (let ((default-directory (ende-curl-local-directory)))
    (unless (executable-find "parec")
      (user-error "parec is unavailable; cannot record audio"))
    (when (and (eq ende-speech-mode 'recorded) (not (executable-find "curl")))
      (user-error "curl is unavailable; cannot upload recorded audio")))
  (let* ((url (ende-speech--server-url))
         (profile (when (eq ende-speech-mode 'recorded) (ende-speech--request-profile url)))
         (session (if profile
                      (ende-speech--make-recorded
                       :state 'editing :device ende-speech-input-device
                       :model (ende-speech--validate-model ende-speech-recorded-model))
                    (ende-speech--make-session :state 'connecting :status "Connecting...")))
         (source-window (selected-window))
         (source-buffer (current-buffer))
         (buffer (generate-new-buffer "*ende-speech*")))
    (setf (ende-speech--session-destination session)
          (if on-accept
              (ende-speech--make-recipient :source source-buffer :label label :on-accept on-accept)
            (copy-marker (point) t))
          (ende-speech--session-buffer session) buffer
          (ende-speech--session-source-window session) source-window)
    (setq ende-speech--active-session session)
    (condition-case err
        (progn
          (with-current-buffer buffer
            (ende-speech-transcript-mode)
            (add-hook 'kill-buffer-hook #'ende-speech--transcript-buffer-killed nil t))
          (let ((window (display-buffer buffer '((display-buffer-pop-up-window) (inhibit-same-window . t)))))
            (unless (and (window-live-p window) (not (eq window source-window)))
              (user-error "Cannot show transcript without hiding the source buffer"))
            (setf (ende-speech--session-transcript-window session) window)
            (select-window window)
            (unless (eq (window-buffer source-window) source-buffer)
              (set-window-buffer source-window source-buffer)))
          (if (not profile) (ende-speech--connect-realtime session url)
            (ende-speech--start-clip session)
            ;; Unlocking auth-source may yield.  Start the mic first, but don't
            ;; dispatch any clips until the credential identity is pinned.
            (let ((catalog (ende-speech-models-create :profile (ende-credentials-capture profile))))
              (when (ende-speech--session-active-p session)
                (setf (ende-speech--recorded-catalog session) catalog)
                (unless (ende-speech--recorded-model session)
                  (ende-speech-models-probe catalog (apply-partially #'ende-speech--advance session)))
                (ende-speech--advance session)))))
      ((error quit)
        (ende-speech--terminate session nil nil t)
        (signal (car err) (cdr err))))))

(provide 'ende-speech)

;;; ende-speech.el ends here
