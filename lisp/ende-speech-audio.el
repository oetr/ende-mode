;;; ende-speech-audio.el --- WAV capture and transcription requests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Each recorded clip owns a private WAV file.  Requests borrow the file;
;; their lifetime is independent of both the microphone and the transcript UI.

;;; Code:

(require 'bindat)
(require 'cl-lib)
(require 'json)
(require 'ende-curl)

(cl-defstruct (ende-speech-audio (:constructor ende-speech-audio--make))
  file limit (bytes 0) tail)

(defun ende-speech-audio--header (size)
  "Return the RIFF header for SIZE bytes of mono 16 kHz signed 16-bit PCM."
  (concat "RIFF" (bindat-pack (bindat-type uint 32 t) (+ 36 size)) "WAVEfmt "
          (unibyte-string 16 0 0 0  1 0  1 0  #x80 #x3e 0 0  0 #x7d 0 0  2 0  16 0)
          "data" (bindat-pack (bindat-type uint 32 t) size)))

(defun ende-speech-audio-create (limit)
  "Create a private local WAV with room for at most LIMIT bytes of PCM."
  (let ((default-directory (ende-curl-local-directory))
        (coding-system-for-write 'no-conversion))
    (unless (and (integerp limit) (>= limit 2))
      (user-error "Pending audio limit reached; wait for transcription"))
    (ende-speech-audio--make
     :file (make-temp-file "ende-speech-" nil ".wav" (ende-speech-audio--header 0))
     :limit (logand (min limit (- #xffffffff 36)) -2))))

(defun ende-speech-audio--write (data file offset)
  "Write binary DATA to FILE at OFFSET, or append when OFFSET is t."
  (let ((coding-system-for-write 'no-conversion)
        (write-region-annotate-functions nil)
        (write-region-inhibit-fsync t))
    (write-region data nil file offset 'silent)))

(defun ende-speech-audio-append (audio chunk)
  "Append PCM CHUNK to AUDIO, returning non-nil when its limit is reached."
  (let* ((data (concat (ende-speech-audio-tail audio) chunk))
         (used (ende-speech-audio-bytes audio))
         (count (min (length data) (- (ende-speech-audio-limit audio) used)))
         (even (logand count -2)))
    (when (> even 0)
      (ende-speech-audio--write (if (= even (length data)) data (substring data 0 even))
                                (ende-speech-audio-file audio) t))
    ;; Pipe reads can split one PCM sample between two filter invocations.
    (setf (ende-speech-audio-tail audio) (and (< even count) (substring data even count))
          (ende-speech-audio-bytes audio) (+ used even))
    (= (ende-speech-audio-bytes audio) (ende-speech-audio-limit audio))))

(defun ende-speech-audio-delete (audio)
  "Release AUDIO's private file."
  (ende-curl-cleanup-resources nil (list (ende-speech-audio-file audio)))
  (setf (ende-speech-audio-file audio) nil))

(defun ende-speech-audio--response (process)
  "Return PROCESS's completed JSON transcription or signal a useful error."
  (when-let* ((idle (process-get process :ende-idle-error)))
    (error "%s" (ende-error-message idle)))
  (unless (zerop (process-exit-status process))
    (error "Transcription request failed (curl exit %d)" (process-exit-status process)))
  (with-current-buffer (process-buffer process)
    (goto-char (point-min))
    (let ((status (car (ende-curl-response-headers (process-get process :ende-headers-file)))))
      (unless (and status (<= 200 status 299))
        (let* ((body (ignore-errors (json-parse-buffer)))
               (detail (and (hash-table-p body) (ende-transport-error-message body))))
          (error "Transcription request failed (HTTP %s)%s" (or status "status missing")
                 (if detail (concat ": " detail) "")))))
    (let ((body (json-parse-buffer)))
      (skip-chars-forward " \t\r\n")
      (unless (and (eobp) (hash-table-p body) (stringp (gethash "text" body)))
        (error "Expected a transcription response with a text string"))
      (gethash "text" body))))

(defun ende-speech-audio-transcribe (audio profile model callback &optional current-p)
  "Upload AUDIO to PROFILE and return a local cancellation function.
Send MODEL literally when non-nil; otherwise omit the model field.
Call CALLBACK once with (TEXT ERROR) unless cancelled.  The caller owns AUDIO.
When provided, CURRENT-P must still be true immediately before starting curl."
  (let* ((file (ende-speech-audio-file audio))
         (url (ende-curl--validated-url profile))
         (limit (min (* 2 1024 1024) (or ende-max-response-bytes most-positive-fixnum)))
         (request (ende-transport-session-create nil nil)))
    (ende-speech-audio--write (ende-speech-audio--header (ende-speech-audio-bytes audio)) file 0)
    (cl-labels
        ((release ()
           (unless (ende-transport-session-terminal request)
             (setf (ende-transport-session-terminal request) t)
             (ende-transport-session-cleanup request)
             t))
         (finish (text failure)
           (when (release) (funcall callback text failure)))
         (receive (process _event)
           (when (and (not (ende-transport-session-terminal request))
                      (memq (process-status process) '(exit signal closed failed)))
             (let (text failure)
               (condition-case err (setq text (ende-speech-audio--response process))
                 (error (setq failure (error-message-string err))))
               (finish text failure)))))
      (condition-case err
          (let ((resources
                 (ende-curl-start-request
                  :profile profile :name "ende-speech-transcribe" :current-p current-p
                  :buffer-name " *ende-speech-response*"
                  :command (lambda (headers config)
                             (append (ende-curl-base-command url)
                                     (ende-curl-response-options headers)
                                     (ende-curl-timeout-options ende-request-timeout limit)
                                     (when config (list "--config" config))
                                     (when model (list "--form-string" (concat "model=" model)))
                                     (list "--header" "Accept: application/json"
                                           "--form" (format "file=@\"%s\";filename=clip.wav;type=audio/wav"
                                                            (ende-curl--config-escape file))
                                           "--url" url)))
                  :filter (lambda (process chunk)
                            (unless (ende-transport-session-terminal request)
                              (with-current-buffer (process-buffer process)
                                (if (> (+ (buffer-size) (length chunk)) limit)
                                    (finish nil "Transcription response exceeds byte limit")
                                  (goto-char (point-max))
                                  (insert chunk)))))
                  :sentinel #'receive)))
            (when resources
              (ende-transport-session-set-resources request resources)
              (with-current-buffer (plist-get resources :response-buffer) (set-buffer-multibyte nil))
              (set-process-coding-system (plist-get resources :process) 'binary 'binary))
            #'release)
        ((error quit) (release) (signal (car err) (cdr err)))))))

(provide 'ende-speech-audio)
;;; ende-speech-audio.el ends here
