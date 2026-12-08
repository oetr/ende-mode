;;; ende-speech-recorded-test.el --- Recorded dictation tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-speech)
(require 'ende-test-http)
(require 'ende-test-wait)

(ert-deftest ende-speech/recorded-anchors-protect-clips-not-their-boundaries ()
  (with-temp-buffer
    (insert "left/right")
    (goto-char 5)
    (let* ((a (ende-speech--insert-clip 1 nil))
           (b (ende-speech--insert-clip 2 nil))
           (a-anchor (ende-speech--clip-anchor a))
           (b-anchor (ende-speech--clip-anchor b)))
      (should (equal (get-char-property (overlay-start a-anchor) 'display) "[Clip 1: recording]"))
      (goto-char (overlay-end a-anchor))
      (should (= (point) (overlay-start b-anchor)))
      (should-error (delete-char -1) :type 'text-read-only)
      (should-error (delete-char 1) :type 'text-read-only)
      (insert-and-inherit "between")
      (goto-char (overlay-end b-anchor))
      (insert-and-inherit "after")
      (goto-char (overlay-start a-anchor))
      (insert-and-inherit "before")
      (ende-speech--set-clip-state b 'queued)
      (should (equal (get-char-property (overlay-start b-anchor) 'display) "[Clip 2: queued]"))
      (goto-char (overlay-end a-anchor))
      (narrow-to-region (point-min) (point))
      (ende-speech--replace-clip b "B")
      (ende-speech--replace-clip a "A")
      (widen)
      (should (equal (buffer-string) "leftbeforeAbetweenBafter/right"))
      (insert "!")
      (should (equal (buffer-string) "leftbeforeA!betweenBafter/right"))
      (should-not (overlays-in (point-min) (point-max))))))

(ert-deftest ende-speech/recorded-http-endpoint-policy ()
  (let ((ende-speech-mode 'recorded)
        (ende-speech-recorded-server "::1")
        (ende-speech-recorded-encryption nil))
    (should (equal (ende-speech--server-url) "http://[::1]:8000/v1/audio/transcriptions"))
    (setq ende-speech-recorded-server "speech.example.com")
    (should-error (ende-speech--server-url) :type 'user-error)
    (setq ende-speech-recorded-encryption t)
    (should (equal (ende-speech--server-url) "https://speech.example.com:8000/v1/audio/transcriptions"))))

(ert-deftest ende-speech/recorded-upload-sends-bounded-wav-and-reads-utf8 ()
  :tags '(integration)
  (let* ((dir (make-temp-file "ende-speech wire,;\"" t))
         (temporary-file-directory (file-name-as-directory dir))
         (body (encode-coding-string "{\"text\":\"café 🎤\"}" 'utf-8-unix))
         (server (ende-test--web-http-server
                  (list (cons "/transcribe" (concat "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n"
                                                     (format "Content-Length: %d\r\n\r\n" (length body)) body)))
                  nil nil t))
         (audio (ende-speech-audio-create 4))
         (url (format "http://127.0.0.1:%s/transcribe" (plist-get server :port)))
         (model "@/not-a-file;type=text/plain")
         (wav (concat "RIFF\x28\0\0\0WAVEfmt \x10\0\0\0\1\0\1\0"
                      (unibyte-string #x80 #x3e 0 0 0 #x7d 0 0 2 0 16 0)
                      "data\4\0\0\0" (unibyte-string 0 255 128 127)))
         result cancel)
    (unwind-protect
        (progn
          (should (= (file-modes (ende-speech-audio-file audio)) #o600))
          (should-not (ende-speech-audio-append audio (unibyte-string 0)))
          (should (ende-speech-audio-append audio (unibyte-string 255 128 127 1 2)))
          (setq cancel (ende-speech-audio-transcribe audio url model (lambda (&rest args) (setq result args))))
          (ende-test--wait-for (lambda () result) :description "synthetic speech upload")
          (should (equal result '("café 🎤" nil)))
          (let ((request (cdar (funcall (plist-get server :requests)))))
            (should (string-prefix-p "POST /transcribe HTTP/" request))
            (should (string-search (concat "name=\"model\"\r\n\r\n" model "\r\n") request))
            (should (string-search (concat "name=\"file\"; filename=\"clip.wav\"\r\nContent-Type: audio/wav\r\n\r\n"
                                           wav "\r\n") request)))
          (should (equal (directory-files dir t directory-files-no-dot-files-regexp)
                         (list (ende-speech-audio-file audio)))))
      (when cancel (funcall cancel))
      (funcall (plist-get server :stop))
      (ende-speech-audio-delete audio)
      (delete-directory dir t))))

(ert-deftest ende-speech/recorded-http-failures-do-not-consume-the-clip ()
  :tags '(integration)
  (let* ((routes `(("/rejected" . "HTTP/1.1 503 Busy\r\n\r\n{\"text\":\"not a result\"}")
                   ("/invalid" . "HTTP/1.1 200 OK\r\n\r\n{\"text\":42}")
                   ("/oversize" . ,(concat "HTTP/1.1 200 OK\r\n\r\n{\"text\":\"" (make-string 300 ?x) "\"}"))))
         (server (ende-test--web-http-server routes nil nil t))
         (audio (ende-speech-audio-create 16))
         (ende-max-response-bytes 256))
    (unwind-protect
        (progn
          (ende-speech-audio-append audio "abcd")
          (dolist (route routes)
            (let* ((url (format "http://127.0.0.1:%s%s" (plist-get server :port) (car route)))
                   result
                   (cancel (ende-speech-audio-transcribe audio url "model" (lambda (&rest args) (setq result args)))))
              (unwind-protect
                  (progn
                    (ende-test--wait-for (lambda () result) :description (car route))
                    (should-not (car result))
                    (should (stringp (cadr result)))
                    (should (file-readable-p (ende-speech-audio-file audio))))
                (funcall cancel)))))
      (funcall (plist-get server :stop))
      (ende-speech-audio-delete audio))))

(ert-deftest ende-speech/recorded-cancel-stops-http-and-releases-private-resources ()
  :tags '(integration)
  (let* ((dir (make-temp-file "ende-speech-cancel" t))
         (temporary-file-directory (file-name-as-directory dir))
         (server (ende-test--web-http-server '(("/wait" . :hold)) nil nil t))
         (url (format "http://127.0.0.1:%s/wait" (plist-get server :port)))
         (audio (ende-speech-audio-create 10)) called cancel)
    (unwind-protect
        (progn
          (ende-speech-audio-append audio "ab")
          (setq cancel (ende-speech-audio-transcribe audio url "model" (lambda (&rest _) (setq called t))))
          (ende-test--wait-for (plist-get server :requests) :description "held speech upload")
          (let ((process (get-process "ende-speech-transcribe")))
            (should (process-live-p process))
            (funcall cancel)
            (should-not (process-live-p process))
            (should-not (process-get process :ende-idle-timer)))
          (should-not called)
          (should (equal (directory-files dir t directory-files-no-dot-files-regexp)
                         (list (ende-speech-audio-file audio)))))
      (when cancel (funcall cancel))
      (funcall (plist-get server :stop))
      (ende-speech-audio-delete audio)
      (delete-directory dir t))))

(provide 'ende-speech-recorded-test)
;;; ende-speech-recorded-test.el ends here
