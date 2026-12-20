;;; ende-web.el --- Bounded browsing of job-local web snapshots -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only completed downloads enter the cache.  Only the selected window enters
;; the tool transcript.  The transport and each cached hop use the same policy.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-browse)
(require 'ende-web-fetch)

(declare-function ende-tools--browse-response-bytes "ende-tools" (tool result))
(declare-function ende-tools--fit-window "ende-tools" (low high build fits))
(declare-function ende-tools--read-position "ende-tools" (line offset))

(defcustom ende-web-cache-bytes (* 32 1024 1024)
  "Maximum retained document and index budget per job, in bytes."
  :type 'integer :group 'ende)

(defvar ende-web-current-cache nil "Document cache bound by the executing job.")

(cl-defstruct (ende-web-cache (:constructor ende-web-cache-create)) pages)
(cl-defstruct (ende-web-page (:constructor ende-web--page))
  ref source metadata route cost)

(defun ende-web--retain (cache page)
  "Promote PAGE in CACHE, dropping the least recently used tail."
  (let ((left (- ende-web-cache-bytes (ende-web-page-cost page)))
        (old (delq page (ende-web-cache-pages cache))) kept)
    (when (< left 0) (error "Document exceeds the web cache budget"))
    (while (and old (>= (cl-decf left (ende-web-page-cost (car old))) 0))
      (push (pop old) kept))
    (setf (ende-web-cache-pages cache) (cons page (nreverse kept)))))

(defun ende-web--lookup (cache ref url authorize)
  "Check every hop before returning a cached REF or URL from CACHE."
  (let ((page (cl-find-if
               (lambda (item)
                 (if ref (equal ref (ende-web-page-ref item))
                   (equal url (plist-get (ende-web-page-metadata item) :requested_url))))
               (ende-web-cache-pages cache))))
    (when (and ref (not page))
      (error "Unknown or expired web reference; open the URL again"))
    (when page
      (dolist (hop (ende-web-page-route page))
        (unless (equal (cdr hop) (funcall authorize (car hop)))
          (error "Web snapshot is no longer authorized")))
      (ende-web--retain cache page)
      page)))

(defun ende-web--snapshot (response route)
  "Make an immutable snapshot from a full RESPONSE and authorized ROUTE."
  (let* ((source (ende-browse-unicode-text (plist-get response :content)))
         (metadata (list :requested_url (plist-get response :requested_url)
                         :final_url (plist-get response :final_url)
                         :status (plist-get response :status)
                         :content_type (plist-get response :content_type)
                         :download_bytes (plist-get response :download_bytes))))
    (ende-web--page
     :ref (format "w%012x" (random (ash 1 48))) :route route
     :source source :metadata metadata
     :cost (+ 1024 (string-bytes source) (string-bytes (plist-get metadata :content_type))
              (cl-loop for (hop) in route sum (* 2 (string-bytes (plist-get hop :url))))))))

(defun ende-web--fits (limit result)
  "Test the entire serialized RESULT against LIMIT."
  (<= (ende-tools--browse-response-bytes 'web_fetch result) limit))

(defun ende-web--byte-position (offset &optional round-down)
  "Convert a zero-based UTF-8 OFFSET to a buffer point, optionally ROUND-DOWN."
  (let ((pos (byte-to-position (1+ offset))))
    (unless (and pos (or round-down (= (position-bytes pos) (1+ offset))))
      (error "Byte offset is outside the view or splits a UTF-8 character"))
    pos))

(defun ende-web--read (header request limit)
  "Read from the current view under REQUEST, including HEADER within LIMIT."
  (if-let* ((byte (plist-get request :start_byte)))
      (goto-char (ende-web--byte-position byte))
    (ende-tools--read-position (or (plist-get request :start_line) 1)
                               (or (plist-get request :char_offset) 0)))
  (let* ((beg (point)) (byte (1- (position-bytes beg)))
         (line (line-number-at-pos)) (offset (- beg (line-beginning-position)))
         (end (min (point-max) (+ beg limit) (+ beg (plist-get request :max_chars))))
         (count (plist-get request :byte_count))
         (lines (plist-get request :line_count)))
    (when (and count (< count (- (position-bytes end) (position-bytes beg))))
      (setq end (ende-web--byte-position (+ byte count) t)))
    (when lines (setq end (or (save-excursion (search-forward "\n" end t lines)) end)))
    (when (and (= end beg) (< beg (point-max)))
      (error "byte_count cannot fit the next character"))
    (or (ende-tools--fit-window
         (min (1+ beg) end) end
         (lambda (stop)
           (append header
                   (list :start_line line :char_offset offset :start_byte byte
                         :content (buffer-substring-no-properties beg stop)
                         :truncated (if (< stop (point-max)) t :json-false))
                   (when (< stop (point-max))
                     (save-excursion
                       (goto-char stop)
                       (list :next_byte (1- (position-bytes stop))
                             :next_position (list :start_line (+ line (count-matches "\n" beg stop))
                                                  :char_offset (- stop (line-beginning-position))))))))
         (apply-partially #'ende-web--fits limit))
        (error "Web byte limit too small for an excerpt"))))

(defun ende-web--result (page request)
  "Return a bounded answer from PAGE for REQUEST."
  (let* ((limit (plist-get request :max_bytes))
         (action (plist-get request :action))
         (meta (ende-web-page-metadata page))
         (brief (list :ref (ende-web-page-ref page) :view "raw" :status (plist-get meta :status)))
         (header (if (or (plist-get request :ref) (not (ende-web--fits (- limit 200) meta)))
                     brief (append (list :ref (ende-web-page-ref page) :view "raw") meta))))
    (with-temp-buffer
      (insert (ende-web-page-source page))
      (if (equal action "info")
          (append header (list :bytes (1- (position-bytes (point-max))) :chars (buffer-size)
                               :lines (count-lines (point-min) (point-max))))
        (ende-web--read header request limit)))))

(defun ende-web-request (request authorize callback register)
  "Resolve validated REQUEST with AUTHORIZE, CALLBACK and cancellation REGISTER."
  (let* ((cache (or ende-web-current-cache (ende-web-cache-create)))
         (ref (plist-get request :ref))
         (url (when (not ref) (plist-get (ende-url-normalize (plist-get request :url)) :url)))
         (cached (unless (plist-get request :refresh) (ende-web--lookup cache ref url authorize)))
         route)
    (cl-labels ((finish (page)
                  (condition-case err
                      (progn
                        (unless cached (ende-web--retain cache page))
                        (funcall callback (ende-web--result page request) nil))
                    ((error quit) (funcall callback nil err)))))
      (if cached (finish cached)
        (ende-web-fetch
         url (lambda (hop)
               (let ((grant (funcall authorize hop)))
                 (when grant (push (cons hop grant) route))
                 grant))
         (lambda (response failure)
           (if failure (funcall callback nil failure)
             (condition-case err
                 (finish (ende-web--snapshot response route))
               ((error quit) (funcall callback nil err)))))
         register)))))

(provide 'ende-web)
;;; ende-web.el ends here
