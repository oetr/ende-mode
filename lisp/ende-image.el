;;; ende-image.el --- Optional asynchronous image generation -*- lexical-binding: t; -*-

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

;; Optional asynchronous image generation for Ende.

;;; Code:
(require 'ende-artifact)
(require 'ende-content)
(require 'ende-tools)
(require 'ende-provider)
(require 'ende-codex)
(require 'ende-queue)
(require 'ende-curl)
(require 'ende-request)
(require 'ende-transport)
(require 'ende-worker)

(declare-function ende-chat--artifact-storage "ende-chat" (job))

(defgroup ende-image nil
  "Image generation."
  :group 'ende-artifact)

(defcustom ende-image-api 'openai
  "Image backend.  `reuse' uses the calling chat or agent's connection.
Only native Codex OAuth and OpenAI API key connections support reuse.
An OpenAI API key uses API billing.  There is no fallback between accounts."
  :type '(choice (const :tag "Reuse connection" reuse)
                 (const :tag "OpenAI-compatible" openai)
                 (const :tag "Stable Diffusion" stable-diffusion))
  :group 'ende-image)

(defcustom ende-image-auth-profile 'openrouter
  "Optional provider profile supplying authentication and headers."
  :type '(choice (const :tag "None" nil) symbol)
  :group 'ende-image)

(defcustom ende-image-endpoint "https://openrouter.ai/api/v1/images"
  "Images API endpoint returning inline base64 image data."
  :type 'string
  :group 'ende-image)

(defcustom ende-image-model nil
  "Model for the fixed OpenAI-compatible endpoint, or nil for its default."
  :type '(choice (const :tag "Server default" nil) string)
  :group 'ende-image)

(defconst ende-image--automatic-model "gpt-image-2"
  "Renderer used by native Codex image generation.")

(defcustom ende-image-reuse-model nil
  "Image model override when reusing the calling agent's connection.
Nil uses the automatic renderer.  Overrides on Codex OAuth are experimental.
This never changes the agent's chat model."
  :type '(choice (const :tag "Automatic" nil) string)
  :group 'ende-image)

(defconst ende-image--common-properties
  '((:prompt . ((:type . "string") (:minLength . 1)))
    (:negative_prompt . ((:type . "string")))
    (:width . ((:type . "integer") (:minimum . 1)))
    (:height . ((:type . "integer") (:minimum . 1)))
    (:seed . ((:type . "integer")))
    (:steps . ((:type . "integer") (:minimum . 1)))
    (:cfg_scale . ((:type . "number"))))
  "Generation fields shared by image APIs.")

(defconst ende-image--apis
  '((reuse
     :name "Reuse connection" :model t :prompt-only t
     :images-key "data" :decode-image ende-image--openai-image)
    (openai
     :name "OpenAI-compatible" :model t
     :images-key "data" :decode-image ende-image--openai-image
     :properties
     ((:sample_method . ((:type . "string") (:minLength . 1)))
      (:batch_count . ((:type . "integer") (:minimum . 1)))))
    (stable-diffusion
     :name "Stable Diffusion"
     :images-key "images" :decode-image ende-content-generated-image
     :properties
     ((:sampler_name . ((:type . "string") (:minLength . 1)))
      (:scheduler . ((:type . "string") (:minLength . 1)))
      (:batch_size . ((:type . "integer") (:minimum . 1))))))
  "Image API schemas and response adapters.")

(defun ende-image--adapter (&optional api)
  "Return the adapter for API, defaulting to the selected API."
  (or (alist-get (or api ende-image-api) ende-image--apis)
      (user-error "Unknown image API: %s" (or api ende-image-api))))

(defun ende-image--request-properties (adapter)
  "Return generation properties supported by ADAPTER."
  (if (plist-get adapter :prompt-only)
      (list (assq :prompt ende-image--common-properties))
    (append ende-image--common-properties (plist-get adapter :properties))))

(defun ende-image--schema (_configuration _api)
  "Return the selected image API's tool schema."
  `((:type . "object")
    (:properties . ,(append (ende-image--request-properties (ende-image--adapter))
                           '((:caption . ((:type . "string"))))))
    (:required . ["prompt"]) (:additionalProperties . :json-false)))

(defun ende-image--auth-profile-names ()
  "Return profiles available for image authentication and headers."
  (delete-dups (append '(openrouter) (ende-provider-names)
                       (mapcar #'car ende-custom-providers)
                       (mapcar #'car ende-builtin-provider-settings))))

(defun ende-image--profile ()
  "Freeze image settings without resolving the calling job's credentials."
  (if (eq ende-image-api 'reuse)
      (let ((model (or ende-image-reuse-model ende-image--automatic-model)))
        (unless (and (ende-valid-model-id-p model) (not (string-blank-p model)))
          (user-error "Invalid image model ID"))
        (list :image-api 'reuse :model (copy-sequence model)))
    (ende-image--fixed-profile)))

(defun ende-image--fixed-profile ()
  "Validate the separately configured image endpoint and profile."
  (let* ((adapter (ende-image--adapter))
         (model (and (plist-get adapter :model) ende-image-model)))
    (when (and ende-image-auth-profile
               (not (memq ende-image-auth-profile (ende-image--auth-profile-names))))
      (user-error "Select an available authentication profile"))
    (unless (or (null model)
                (and (stringp model) (not (string-blank-p model))))
      (user-error "Image model must be a nonblank string or nil"))
    (let ((profile (ende-plist-merge
                    (when ende-image-auth-profile
                      (ende-provider-profile-snapshot ende-image-auth-profile))
                    (list :url ende-image-endpoint :model model
                          :image-api ende-image-api))))
      (when (memq (plist-get profile :auth-method) '(chatgpt-plan-oauth codex-oauth))
        (user-error "Images API requires an auth-source or unauthenticated profile"))
      (ende-curl--validated-url profile)
      profile)))

(defconst ende-image--configuration-variables
  '(ende-image-api ende-image-auth-profile ende-image-endpoint ende-image-model
    ende-image-reuse-model)
  "Image settings edited in the configuration buffer.")

(defvar ende-image-configure-mode-map (make-sparse-keymap)
  "Keymap for `ende-image-configure-mode'.")

(define-key ende-image-configure-mode-map (kbd "a") #'ende-image--configure-api)
(define-key ende-image-configure-mode-map (kbd "p") #'ende-image--configure-auth-profile)
(define-key ende-image-configure-mode-map (kbd "e") #'ende-image--configure-endpoint)
(define-key ende-image-configure-mode-map (kbd "m") #'ende-image--configure-model)
(define-key ende-image-configure-mode-map (kbd "RET") #'ende-image--configure-save)
(define-key ende-image-configure-mode-map (kbd "q") #'ende-image--configure-quit)

(define-derived-mode ende-image-configure-mode special-mode "Ende-Image-Configure"
  "Read-only settings view for image generation."
  (dolist (variable ende-image--configuration-variables)
    (set (make-local-variable variable) (default-value variable))))

(defun ende-image--render-configuration ()
  "Render the image settings in the current configuration buffer."
  (let* ((inhibit-read-only t)
         (adapter (ende-image--adapter))
         (reuse (eq ende-image-api 'reuse))
         (encrypted (or reuse (equal (downcase (or (url-type (url-generic-parse-url
                                                               ende-image-endpoint)) ""))
                                     "https"))))
    (erase-buffer)
    (insert (format "%-8s - %-18s %s\n" "a" "API:" (plist-get adapter :name))
            (format "%-8s - %-18s %s\n" (if reuse "" "p") "Authentication:"
                    (if reuse "Calling chat or agent" (or ende-image-auth-profile "None")))
            (format "%-8s - %-18s %s\n" (if reuse "" "e") "Endpoint:"
                    (if reuse "Automatic" ende-image-endpoint))
            (format "%-8s - %-18s " "" "Encryption:")
            (propertize (if encrypted
                            "On - TLS with certificate verification"
                          "Off - prompt and image sent unencrypted!")
                        'face (if encrypted 'success 'error))
            "\n"
            (format "%-8s - %-18s %s\n"
                    (if (plist-get adapter :model) "m" "") "Image model:"
                    (cond (reuse (or ende-image-reuse-model
                                     (format "Automatic (%s)" ende-image--automatic-model)))
                          ((plist-get adapter :model) (or ende-image-model "Server default"))
                          (t "Server-loaded")))
            (if reuse
                "\nCodex OAuth (experimental) or OpenAI API key (API billing). No fallback.\n"
              "")
            "\n"
            (format "%-8s - Quit without saving\n" "q/Esc")
            (format "%-8s - Save and quit\n" "Enter"))))

(defun ende-image--configure-api ()
  "Choose the image API without changing connection settings."
  (interactive)
  (let ((choices (mapcar (lambda (entry)
                          (cons (plist-get (cdr entry) :name) (car entry)))
                        ende-image--apis)))
    (setq ende-image-api
          (cdr (assoc (completing-read "Image API: " choices nil t nil nil
                                       (plist-get (ende-image--adapter) :name))
                      choices))))
  (ende-image--render-configuration))

(defun ende-image--configure-auth-profile ()
  "Choose an optional profile for image authentication and headers."
  (interactive)
  (when (eq ende-image-api 'reuse) (user-error "Authentication follows the calling agent"))
  (let ((choices (cons '("None")
                       (mapcar (lambda (name) (cons (symbol-name name) name))
                               (ende-image--auth-profile-names)))))
    (setq ende-image-auth-profile
          (cdr (assoc (completing-read "Authentication profile: " choices nil t nil nil
                                       (if ende-image-auth-profile
                                           (symbol-name ende-image-auth-profile) "None"))
                      choices))))
  (ende-image--render-configuration))

(defun ende-image--configure-endpoint ()
  "Set the Images API endpoint."
  (interactive)
  (when (eq ende-image-api 'reuse) (user-error "Endpoint follows the calling agent"))
  (let ((endpoint (string-trim (read-string "Image endpoint: " ende-image-endpoint))))
    (ende-curl--validated-url (list :url endpoint :allow-http t))
    (setq ende-image-endpoint endpoint))
  (ende-image--render-configuration))

(defun ende-image--configure-model ()
  "Select the renderer for the current image backend."
  (interactive)
  (cond
   ((eq ende-image-api 'reuse)
    (let* ((models (list "Automatic" ende-image--automatic-model "gpt-image-1.5" "Custom..."))
           (current (or ende-image-reuse-model "Automatic"))
           (choice (completing-read "Image model: " models nil t nil nil
                                    (if (member current models) current "Custom..."))))
      (setq ende-image-reuse-model
            (pcase choice
              ("Automatic" nil)
              ("Custom..." (string-trim (read-string "Image model ID: " ende-image-reuse-model)))
              (_ choice)))))
   ((plist-get (ende-image--adapter) :model)
    (let ((model (string-trim (read-string "Image model (empty uses server default): "
                                          ende-image-model))))
      (setq ende-image-model (unless (string-empty-p model) model))))
   (t (user-error "This API uses the server-loaded model")))
  (ende-image--render-configuration))

(defun ende-image--configure-save ()
  "Apply pending image settings for this Emacs session and close the buffer."
  (interactive)
  (ende-image--profile)
  (dolist (variable ende-image--configuration-variables)
    (set-default variable (symbol-value variable)))
  (quit-window t))

(defun ende-image--configure-quit ()
  "Discard pending image settings and close the configuration buffer."
  (interactive)
  (quit-window t))

(defun ende-image-configure ()
  "Open the image generation configuration buffer."
  (interactive)
  (let ((buffer (get-buffer-create "*ende-image-configure*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ende-image-configure-mode)
        (ende-image-configure-mode))
      (ende-image--render-configuration))
    (pop-to-buffer buffer)))

(defun ende-image--request-body (arguments profile)
  "Return a validated image request body for ARGUMENTS and PROFILE."
  (let* ((adapter (ende-image--adapter (plist-get profile :image-api)))
         (properties (ende-image--request-properties adapter))
         (fields (mapcar (lambda (entry) (ende-tools--property-name (car entry)))
                         properties))
         (body (ende-tools--json-object arguments fields)))
    (ende-tools--assert-properties arguments (cons "caption" fields) "generate_image")
    (ende-tools--required-string arguments "prompt")
    (dolist (entry properties)
      (let* ((name (ende-tools--property-name (car entry)))
             (schema (cdr entry))
             (value (gethash name body :absent)))
        (unless (eq value :absent)
          (unless (and (pcase (alist-get :type schema)
                         ("string" (stringp value))
                         ("integer" (integerp value))
                         ("number" (numberp value)))
                       (or (null (alist-get :minimum schema))
                           (>= value (alist-get :minimum schema)))
                       (or (null (alist-get :minLength schema))
                           (>= (length value) (alist-get :minLength schema))))
            (error "Invalid generate_image argument %s" name)))))
    (when-let* ((model (and (plist-get adapter :model) (plist-get profile :model))))
      (puthash "model" model body))
    (when (eq (plist-get profile :image-api) 'reuse)
      (puthash "background" "opaque" body)
      (puthash "quality" "auto" body)
      (puthash "size" "auto" body))
    body))

(defun ende-image--openai-image (image)
  "Decode one inline image object from the Images API."
  (ende-content-generated-image (gethash "b64_json" image)
                                (gethash "media_type" image)))

(defun ende-image--response (body profile &optional consume)
  "Normalize image response BODY using PROFILE's API, applying CONSUME."
  (let* ((adapter (ende-image--adapter (plist-get profile :image-api)))
         (name (plist-get adapter :name))
         (key (plist-get adapter :images-key))
         (images (and (hash-table-p body) (gethash key body))))
    (unless (and (or (vectorp images) (listp images)) (> (length images) 0))
      (error "%s response is missing a nonempty %s array" name key))
    (mapcar
     (lambda (image)
       (let ((part (condition-case nil
                       (funcall (plist-get adapter :decode-image) image)
                     (error (error "%s returned unsupported or malformed image data; expected PNG or JPEG"
                                   name)))))
         (if consume (funcall consume part) part))) images)))

(defun ende-image--store-response (file api directory &optional byte-limit)
  "Decode FILE for API and store validated images in DIRECTORY."
  (let* ((signature (ende-artifact--file-signature file))
         (body (with-temp-buffer
                 (when (and byte-limit (> (nth 1 signature) byte-limit))
                   (error "Generated image response exceeds ende-max-response-bytes"))
                 (let ((coding-system-for-read 'utf-8-unix))
                   (insert-file-contents file nil 0 (and byte-limit (1+ byte-limit))))
                 (unless (equal signature (ende-artifact--file-signature file))
                   (error "Generated image response changed while being read"))
                 (json-parse-buffer :object-type 'hash-table))))
    (ende-image--response
     body (list :image-api api)
     (lambda (part)
       (let* ((bytes (plist-get part :bytes))
              (name (ende-artifact-store directory "images" bytes (plist-get part :media-type))))
         (plist-put (ende-artifact-resolve directory "images" name) :sha256 (secure-hash 'sha256 bytes)))))))

(defun ende-image--resolve-connection (connection callback)
  "Resolve the calling job's CONNECTION for CALLBACK, never a fallback.
Return a cancellation function if authorization is asynchronous."
  (pcase (plist-get connection :service)
    ('openai-codex (ende-codex-resolve-image-request connection callback))
    ('openai
     (unless (and (eq (plist-get connection :auth-method) 'auth-source)
                  (plist-get connection :credential-binding))
       (user-error "Image generation requires the calling OpenAI API key connection"))
     (funcall callback "https://api.openai.com/v1/images/generations" nil nil)
     nil)
    (_ (user-error "Cannot reuse this connection for images; select Codex OAuth, OpenAI or a fixed image backend"))))

(defun ende-image--http-error (status file model)
  "Describe the MODEL failure using STATUS and a bounded preview of FILE."
  (let ((detail (and status (>= status 400)
                     (ignore-errors
                       (with-temp-buffer
                         (let ((coding-system-for-read 'utf-8-unix))
                           (insert-file-contents file nil 0 (min 8192 (or ende-max-error-body-bytes 8192))))
                         (ende-transport-error-detail (buffer-string)))))))
    (concat "Image request failed"
            (when model (format " for model %s" model))
            (when status (format " (HTTP %d)" status))
            (when detail (concat ": " detail)))))

(defun ende-image--request (arguments profile base id callback register &optional current-p)
  "Generate from ARGUMENTS using PROFILE into BASE and ID.
Call CALLBACK with final artifact metadata or an error.
REGISTER attaches cancellation to the existing tool lifecycle.
CURRENT-P optionally rejects stale worker results before publication."
  (let* ((reuse (eq (plist-get profile :image-api) 'reuse))
         (connection (if reuse ende-tools--model-profile profile))
         (data (json-encode (ende-image--request-body arguments profile)))
         (lifecycle (ende-transport-session-create nil nil))
         (directory (make-temp-file (expand-file-name ".pending-" (ende-artifact-directory base id t)) t))
         (file (expand-file-name "response.json" directory))
         (settled nil) (processing nil))
    (cl-labels
        ((finish (names error)
           (unless settled
             (setq settled t)
             (setf (ende-transport-session-terminal lifecycle) t)
             (ende-transport-session-cleanup lifecycle)
             (ende-ignore-errors #'delete-directory directory t)
             (when register (funcall register nil))
             (funcall callback names error)))
         (import-images (images error)
           (unless settled
             (condition-case failure
                 (cond
                  ((and current-p (not (funcall current-p)))
                   (finish nil "Image generation cancelled"))
                  (error (finish nil error))
                  (t
                   (ende-artifact--call-with-transaction
                    (lambda ()
                      (finish
                       (mapcar (lambda (info)
                                 (ende-artifact-import base id (plist-get info :path) info))
                               images) nil)))))
               (error (finish nil (error-message-string failure))))))
         (receive (process _event)
           (when (and (not settled) (not processing)
                      (memq (process-status process) '(exit signal)))
             (setq processing t)
             (condition-case failure
                 (let ((status (car (ende-curl-response-headers
                                     (ende-transport-session-headers-file lifecycle)))))
                   (unless (and (zerop (process-exit-status process))
                                status (<= 200 status) (< status 300))
                     (error "%s" (ende-image--http-error status file (plist-get profile :model))))
                   (when (and ende-max-response-bytes
                              (> (file-attribute-size (file-attributes file)) ende-max-response-bytes))
                     (error "Generated image response exceeds ende-max-response-bytes"))
                   (ende-transport-session-add-canceller
                    lifecycle
                    (ende-worker-run
                     'ende-image #'ende-image--store-response
                     (list file (plist-get profile :image-api) directory ende-max-response-bytes)
                     nil #'import-images)))
               (error (finish nil (error-message-string failure))))))
         (start (url internal-headers error)
           (unless settled
             (condition-case failure
                 (cond
                  (error (finish nil error))
                  ((and current-p (not (funcall current-p)))
                   (finish nil "Image generation cancelled"))
                  (t
                   (ende-request-start-http
                    lifecycle data :profile connection :url url :name "ende-generate-image"
                    :internal-headers internal-headers :output-file file
                    :command (lambda (headers config)
                               (ende-curl-json-command connection headers config "POST"
                                                       "application/json" t url))
                    :filter #'ignore :sentinel #'receive)))
               ((error quit) (finish nil (error-message-string failure)))))))
      (condition-case failure
          (progn
            (when register (funcall register (lambda () (finish nil "Image generation cancelled"))))
            (unless settled
              (if reuse
                  (ende-transport-session-add-canceller
                   lifecycle (ende-image--resolve-connection connection #'start))
                (start (plist-get profile :url) nil nil))))
        ((error quit) (finish nil (error-message-string failure)))))))

(defun ende-image--record (entry images)
  "Keep validated IMAGES on their host transcript ENTRY, not in model text."
  (when images
    (setf (ende-transcript-entry-data entry)
          (plist-put (ende-transcript-entry-data entry) :generated-images images))))

(defun ende-image--handoff (child entry)
  "Pass completed CHILD's image metadata to its parent's spawn ENTRY."
  (when (and entry (eq (ende-job-state child) 'completed) (ende-job-transcript child))
    (ende-image--record
     entry (cl-loop for item in (ende-transcript-entries (ende-job-transcript child))
                    when (eq (ende-transcript-entry-kind item) 'tool-call)
                    append (plist-get (ende-transcript-entry-data item) :generated-images)))))

(defun ende-image--published-result (entry images caption)
  "Record IMAGES and CAPTION on ENTRY, returning only names to the caller."
  (let (names records)
    (dolist (info images)
      (let* ((path (file-truename (plist-get info :path)))
             (name (file-name-nondirectory path)))
        (push name names)
        (push (list :artifact (list :name name :caption caption)
                    :publication (list :path path :media (plist-get info :media-type)
                                       :sha256 (plist-get info :sha256))) records)))
    (ende-image--record entry (nreverse records))
    (list :ok t :artifacts (vconcat (nreverse names)))))

(defun ende-image--generate (arguments _root callback)
  "Use the caller's image profile and its family's Org artifact store."
  (let* ((entry ende-tools--call-entry)
         (caption (ende-artifact--caption (ende-tools--argument arguments "caption")))
         (job (and ende-tools--execution-owner
                   (ende-queue-live-job-by-id ende-tools--execution-owner)))
         (family (and job (ende-job-family job)))
         (chat (and family (ende-job-family-root family)))
         (generation (and job (ende-job-execution-generation job))))
    (unless (and entry (plist-get (plist-get (ende-transcript-entry-data entry) :call) :execution-id)
                 (ende-job-live-p chat) (eq (ende-job-type chat) 'chat)
                 (buffer-live-p (ende-target-buffer (ende-job-target chat)))
                 (plist-get (ende-job-profile job) :image-profile)
                 (ende-job-execution-current-p job generation))
      (error "generate_image requires a stored tool execution in an active Org conversation"))
    (pcase-let ((`(,base ,id) (ende-chat--artifact-storage chat)))
      (ende-image--request
       arguments (plist-get (ende-job-profile job) :image-profile) base id
       (lambda (images error)
         (if error (funcall callback nil error)
           (when (ende-job-execution-current-p job generation)
             (if-let* ((result (ignore-errors (ende-image--published-result entry images caption))))
                 (funcall callback result nil)
               (funcall callback nil "Generated image could not be validated or stored")))))
       ende-tools--register-cancellation-function
       (lambda () (ende-job-execution-current-p job generation))))))

(ende-tool-register
 'generate_image
 "Generate one or more images from a prompt using the user-configured image backend. Sampling options depend on that backend; omitted generation options use server defaults. Caption is optional local presentation metadata, never sent to the backend; an omitted or empty caption means no displayed caption. The result contains artifact filenames in the artifacts array. Emit one #+ENDE_ARTIFACT: FILENAME marker for each image being attached."
 #'ende-image--schema
 #'ende-image--generate
 '(:resource-kind none :mutates-local t :requires-root nil
   :requires-resources nil :async t))

(provide 'ende-image)
;;; ende-image.el ends here
