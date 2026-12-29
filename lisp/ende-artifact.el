;;; ende-artifact.el --- Org conversation image artifacts -*- lexical-binding: t; -*-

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

;; Org conversation image artifacts for Ende.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'image)
(require 'xml)
(require 'nxml-mode)
(require 'ende-org)
(require 'ende-css)
(require 'ende-file)

(defgroup ende-artifact nil "Conversation media." :group 'ende)

(defcustom ende-audio-input-byte-limit (* 50 1024 1024)
  "Local maximum bytes per MP3 or WAV input before base64 encoding.
Providers can impose a smaller limit on the encoded recording."
  :type 'natnum
  :group 'ende-artifact)

(defcustom ende-artifact-preview-width 440
  "Maximum inline preview width in pixels."
  :type 'integer :group 'ende-artifact)

(defcustom ende-artifact-preview-height 360
  "Maximum inline preview height in pixels."
  :type 'integer :group 'ende-artifact)

(defconst ende-artifact--svg-byte-limit (* 4 1024 1024))
(defconst ende-artifact-snapshot-byte-limit (* 4 1024 1024)
  "Maximum source or raster bytes in a captured image input.")

(define-error 'ende-artifact-validation-error "Invalid artifact")

(defun ende-artifact--valid-name-p (name)
  "Return non-nil for a simple artifact NAME."
  (and (stringp name)
       (string-match-p "\\`[[:alnum:]_][[:alnum:]_.-]*\\'" name)
       (equal name (file-name-nondirectory name))
       (not (member name '("." "..")))))

(defun ende-artifact-base ()
  "Return the document's local artifact base, independent of project roots."
  (let ((base ".ende-artifacts/") (file (buffer-file-name (buffer-base-buffer))))
    (save-restriction
      (widen)
      (save-excursion
        (goto-char (point-min))
        (let ((end (save-excursion
                     (if (re-search-forward org-heading-regexp nil t)
                         (line-beginning-position) (point-max))))
              (case-fold-search t))
          (while (re-search-forward
                  "^[ \t]*#\\+ENDE_ARTIFACTS_BASE_PATH:[ \t]*\\(.*\\)$" end t)
            (let ((value (string-trim (match-string-no-properties 1)))
                  (begin (match-beginning 0)))
              (when (eq (org-element-type (org-element-at-point begin)) 'keyword)
                (setq base value)))))))
    (when (or (string-empty-p base) (file-remote-p base))
      (error "Artifact base must be a nonempty local directory"))
    (unless (or (file-name-absolute-p base) file)
      (error "Relative artifact storage requires an Org buffer visiting a file"))
    (when (and file (file-remote-p file)
               (not (file-name-absolute-p base)))
      (error "Relative artifact storage is unavailable for remote Org files"))
    (file-name-as-directory
     (expand-file-name base (and file (file-name-directory file))))))

(defun ende-artifact-directory (base chat-id &optional create)
  "Resolve CHAT-ID under BASE, optionally CREATE directories.
Check containment even when intermediate directories are symlinks."
  (unless (and (stringp base) (file-name-absolute-p base)
               (not (file-remote-p base))
               (ende-artifact--valid-name-p chat-id))
    (error "Artifact storage requires a local base and a valid ENDE_CHAT_ID"))
  (let* ((base (file-name-as-directory (file-truename base)))
         (directory (expand-file-name chat-id base)))
    (unless (string-prefix-p base (file-truename directory))
      (error "Conversation artifact directory escapes the configured base"))
    (when create
      (make-directory directory t))
    (file-name-as-directory directory)))

(defun ende-artifact--read-bytes (path &optional limit)
  "Read PATH without character conversion, rejecting more than LIMIT bytes."
  (when (equal (downcase (or (file-name-extension path) "")) "svg")
    (setq limit (min (or limit ende-artifact--svg-byte-limit) ende-artifact--svg-byte-limit)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path nil 0 (and limit (1+ limit)))
    (when (and limit (> (buffer-size) limit))
      (signal 'ende-artifact-validation-error '("Attachment exceeds the size limit")))
    (buffer-string)))

(defun ende-artifact--svg (bytes)
  "Parse and validate static SVG BYTES, rejecting unsupported active content."
  (when (> (string-bytes bytes) ende-artifact--svg-byte-limit)
    (error "SVG exceeds the size limit"))
  (with-temp-buffer
    (insert (decode-coding-string bytes 'utf-8))
    (goto-char (point-min))
    (when (re-search-forward "<!\\(?:DOCTYPE\\|ENTITY\\)\\|<\\?" nil t)
      (error "SVG declarations, entities and processing instructions are unsupported"))
    (let* ((nodes (xml-parse-region (point-min) (point-max)))
           (root (car nodes))
           (elements 0)
           (allowed '(svg g defs title desc style rect circle ellipse line polyline
                          polygon path text tspan linearGradient radialGradient
                          stop clipPath mask marker use symbol pattern)))
      (unless (and (= (length nodes) 1) (eq (car-safe root) 'svg)
                   (equal (cdr (assq 'xmlns (cadr root)))
                          "http://www.w3.org/2000/svg"))
        (error "Expected one complete SVG document with the SVG namespace"))
      (cl-labels
          ((walk (node depth)
             (when (consp node)
               (when (or (> (cl-incf elements) 20000) (> depth 64))
                 (error "SVG exceeds the complexity limit"))
               (unless (memq (car node) allowed)
                 (error "Unsupported SVG element: %s" (car node)))
               (dolist (attribute (cadr node))
                 (let ((key (symbol-name (car attribute)))
                       (value (cdr attribute)))
                   (cond
                    ((member key '("xmlns" "xmlns:xlink"))
                     (unless (equal value (if (equal key "xmlns")
                                              "http://www.w3.org/2000/svg"
                                            "http://www.w3.org/1999/xlink"))
                       (error "Unsupported SVG namespace: %s" value)))
                    ((equal key "style") (ende-css-validate value))
                    ((member key ende-css-properties)
                     (ende-css-validate value 'value))
                    ((member key '("href" "xlink:href"))
                     (unless (ende-css-local-reference-p value)
                       (error "External SVG reference")))
                    ((and (eq (car node) 'style) (equal key "type"))
                     (unless (equal value "text/css")
                       (error "Unsupported SVG stylesheet type")))
                    ((and (eq (car node) 'style) (equal key "media"))
                     (ende-css-validate value 'value))
                    ((not (member key
                                  '("id" "class" "viewBox" "role" "aria-label"
                                    "aria-labelledby" "aria-describedby" "aria-hidden"
                                    "focusable" "x1" "y1" "x2" "y2" "points" "dx" "dy"
                                    "xml:space" "offset" "gradientUnits"
                                    "gradientTransform" "spreadMethod" "patternUnits"
                                    "patternContentUnits" "patternTransform" "fx" "fy"
                                    "clipPathUnits" "maskUnits" "maskContentUnits"
                                    "markerWidth" "markerHeight" "refX" "refY" "orient"
                                    "markerUnits" "preserveAspectRatio")))
                     (error "Unsupported SVG attribute: %s" key)))))
               (when (eq (car node) 'style)
                 (unless (cl-every #'stringp (cddr node))
                   (error "SVG stylesheets must contain only CSS text"))
                 (ende-css-validate (apply #'concat (cddr node)) 'stylesheet))
               (dolist (child (cddr node))
                 (walk child (1+ depth))))))
        (walk root 0))
      root)))

(defun ende-artifact--u16be (bytes offset)
  "Read an unsigned big-endian 16-bit integer from BYTES at OFFSET."
  (logior (ash (aref bytes offset) 8) (aref bytes (1+ offset))))

(defun ende-artifact--u32be (bytes offset)
  "Read an unsigned big-endian 32-bit integer from BYTES at OFFSET."
  (logior (ash (ende-artifact--u16be bytes offset) 16)
          (ende-artifact--u16be bytes (+ offset 2))))

(defun ende-artifact--png-dimensions (bytes &optional require-data)
  "Return dimensions from PNG BYTES; with REQUIRE-DATA check its chunk framing."
  (unless (and (>= (length bytes) 33)
               (string-prefix-p "\211PNG\r\n\032\n" bytes)
               (= (ende-artifact--u32be bytes 8) 13)
               (equal (substring bytes 12 16) "IHDR")
               (memq (aref bytes 24)
                     (cdr (assq (aref bytes 25)
                                '((0 1 2 4 8 16) (2 8 16) (3 1 2 4 8)
                                  (4 8 16) (6 8 16)))))
               (= (aref bytes 26) 0) (= (aref bytes 27) 0)
               (memq (aref bytes 28) '(0 1)))
    (error "Malformed or truncated PNG header"))
  (let ((width (ende-artifact--u32be bytes 16))
        (height (ende-artifact--u32be bytes 20)))
    (unless (and (<= 1 width #x7fffffff) (<= 1 height #x7fffffff))
      (error "Invalid PNG dimensions"))
    (when require-data
      (let ((offset 33) (end (- (length bytes) 12)) has-data)
        (unless (string-suffix-p "\0\0\0\0IEND\256B`\202" bytes) (error "Incomplete raster image: missing PNG end"))
        (while (< offset end)
          (unless (<= (+ offset 12) end) (error "Truncated PNG chunk"))
          (let ((length (ende-artifact--u32be bytes offset)))
            (when (and (> length 0) (equal (substring bytes (+ offset 4) (+ offset 8)) "IDAT"))
              (setq has-data t))
            (cl-incf offset (+ length 12))))
        (unless (and (= offset end) has-data) (error "Missing or truncated PNG image data"))))
    (cons width height)))

(defun ende-artifact--jpeg-dimensions (bytes &optional require-data)
  "Read a JPEG frame from BYTES; with REQUIRE-DATA also require a scan and end."
  (let ((size (length bytes)) (offset 2) dimensions)
    (unless (and (>= size 4) (string-prefix-p "\377\330" bytes))
      (error "Malformed or truncated JPEG header"))
    (catch 'dimensions
      (while (< offset size)
        (unless (= (aref bytes offset) #xff)
          (error "Invalid JPEG marker boundary"))
        (while (and (< offset size) (= (aref bytes offset) #xff))
          (cl-incf offset))
        (when (= offset size) (error "Truncated JPEG marker"))
        (let ((marker (aref bytes offset)))
          (cl-incf offset)
          (cond
           ((or (= marker 0) (<= #xd0 marker #xd9))
            (error "JPEG has no supported frame header"))
           ((= marker #x01))
           (t
            (unless (<= (+ offset 2) size) (error "Truncated JPEG segment"))
            (let* ((length (ende-artifact--u16be bytes offset))
                   (end (+ offset length)))
              (unless (and (>= length 2) (<= end size))
                (error "Invalid JPEG segment length"))
              (when (memq marker '(#xc0 #xc1 #xc2 #xc3 #xc5 #xc6 #xc7
                                        #xc9 #xca #xcb #xcd #xce #xcf))
                (unless (and (>= length 8) (> (aref bytes (+ offset 7)) 0)
                             (= length (+ 8 (* 3 (aref bytes (+ offset 7))))))
                  (error "Malformed JPEG frame header"))
                (setq dimensions (cons (ende-artifact--u16be bytes (+ offset 5))
                                       (ende-artifact--u16be bytes (+ offset 3))))
                (unless require-data (throw 'dimensions dimensions)))
              (when (= marker #xda)
                (unless (and dimensions (>= length 8) (= length (+ 6 (* 2 (aref bytes (+ offset 2)))))
                             (< end (- size 2)) (string-suffix-p "\377\331" bytes))
                  (error "Incomplete JPEG image data"))
                (throw 'dimensions dimensions))
              (setq offset end))))))
      (error "JPEG has no supported frame header"))))

(defun ende-artifact--absolute-path (path)
  "Expand local PATH against the source Org file without opening it."
  (let ((file (buffer-file-name (buffer-base-buffer))))
    (when (or (file-remote-p path) (and file (file-remote-p file) (not (file-name-absolute-p path))))
      (error "Remote file attachments are unsupported: %s" path))
    (unless (or (file-name-absolute-p path) file)
      (error "Relative file attachments require an Org file: %s" path))
    (let ((absolute (expand-file-name path (and (not (file-name-absolute-p path)) (file-name-directory file)))))
      (when (file-remote-p absolute) (error "Remote file attachments are unsupported: %s" path))
      absolute)))

(defun ende-artifact--local-path (path)
  "Resolve PATH to a readable, regular local file."
  (let ((absolute (ende-artifact--absolute-path path)))
    (unless (and (file-regular-p absolute) (file-readable-p absolute))
      (error "Attachment is not a readable regular local file: %s" path))
    (file-truename absolute)))

(defconst ende-artifact--cache-entry-limit 64)
(defconst ende-artifact--cache-byte-limit (* 16 1024 1024))
(defconst ende-artifact--cache-payload-limit (* 4 1024 1024))
(defvar ende-artifact--cache (make-hash-table :test #'equal))
(defvar ende-artifact--cache-clock 0)

(defun ende-artifact-clear-cache ()
  "Release process-local validated image metadata and provider payloads."
  (clrhash ende-artifact--cache)
  (setq ende-artifact--cache-clock 0))

(defvar ende-artifact--record-stored-file nil)

(defun ende-artifact--call-with-transaction (function)
  "Call FUNCTION, removing newly stored artifacts if it fails."
  (let* ((files nil)
         (ende-artifact--record-stored-file (lambda (path) (push path files)))
         complete)
    (unwind-protect
        (prog1 (funcall function)
          (setq complete t))
      (unless complete
        (dolist (path files)
          (remhash path ende-artifact--cache)
          (when (and (file-exists-p path) (not (file-symlink-p path)))
            (delete-file path)))))))

(defun ende-artifact--file-signature (path)
  "Return PATH's practical file identity and mutable preconditions."
  (let ((attributes (file-attributes path 'integer)))
    (unless attributes
      (signal 'ende-artifact-validation-error (list (format "Attachment does not exist: %s" path))))
    (list (file-attribute-file-identifier attributes)
          (file-attribute-size attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes)
          (file-attribute-modes attributes))))

(defun ende-artifact--cache-bytes ()
  "Return the total bytes retained in the image cache."
  (let ((size 0))
    (maphash (lambda (_path entry)
               (cl-incf size (length (plist-get entry :data)))
               (dolist (payload (plist-get entry :payloads))
                 (cl-incf size (length (cdr payload))))) ende-artifact--cache)
    size))

(defun ende-artifact--cache-room (size)
  "Evict least recently used entries to make room for SIZE bytes."
  (while (and (> (hash-table-count ende-artifact--cache) 0)
              (or (>= (hash-table-count ende-artifact--cache) ende-artifact--cache-entry-limit)
                  (> (+ size (ende-artifact--cache-bytes)) ende-artifact--cache-byte-limit)))
    (let (oldest tick)
      (maphash (lambda (path entry)
                 (when (or (null tick) (< (plist-get entry :used) tick))
                   (setq oldest path tick (plist-get entry :used)))) ende-artifact--cache)
      (remhash oldest ende-artifact--cache))))

(defconst ende-artifact--image-media-types
  '(("png" . "image/png") ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg") ("svg" . "image/svg+xml")))

(defun ende-artifact--image-media (path)
  "Return PATH's supported image media type without reading its contents."
  (or (cdr (assoc (downcase (or (file-name-extension path) "")) ende-artifact--image-media-types))
      (error "Unsupported image format: %s" path)))

(defun ende-artifact--bounded-dimensions-p (dimensions)
  "Whether DIMENSIONS fit the rasterization and image snapshot limits."
  (and (<= (car dimensions) 8192) (<= (cdr dimensions) 8192)
       (<= (* (car dimensions) (cdr dimensions)) (* 16 1024 1024))))

(defun ende-artifact--svg-extent (length reference bounded)
  "Read SVG LENGTH relative to REFERENCE; for BOUNDED captures return CSS pixels."
  (let* ((text (string-trim (or length reference))) (value (string-to-number text)))
    (if (not bounded) value
      (ceiling
       (* value (pcase (and (string-match "[[:alpha:]%]+\\'" text) (downcase (match-string 0 text)))
                  ((or 'nil "px") 1) ("%" (/ (string-to-number reference) 100.0))
                  ("in" 96) ("cm" (/ 96 2.54)) ("mm" (/ 96 25.4)) ("q" (/ 96 101.6))
                  ("pt" (/ 96.0 72)) ("pc" 16)
                  (_ (error "Unsupported SVG viewport length unit"))))))))

(defun ende-artifact--image-properties (media bytes &optional bounded)
  "Validate image BYTES as MEDIA, optionally requiring BOUNDED dimensions."
  (let* ((type (cdr (assoc media '(("image/png" . png) ("image/jpeg" . jpeg)
                                   ("image/svg+xml" . svg)))))
         dimensions)
    (setq dimensions
          (if (eq type 'svg)
              (let* ((attributes (cadr (ende-artifact--svg bytes)))
                     (view (split-string (or (cdr (assq 'viewBox attributes))
                                             "0 0 300 150") "[, \t\n]+" t)))
                (cons (ende-artifact--svg-extent (cdr (assq 'width attributes)) (or (nth 2 view) "300") bounded)
                      (ende-artifact--svg-extent (cdr (assq 'height attributes)) (or (nth 3 view) "150") bounded)))
            (unless (eq (image-type-from-data bytes) type)
              (error "Image content does not match its format"))
            (if (eq type 'png) (ende-artifact--png-dimensions bytes bounded)
              (ende-artifact--jpeg-dimensions bytes bounded))))
    (unless (and dimensions (> (car dimensions) 0) (> (cdr dimensions) 0))
      (error "Malformed image content"))
    (when (and (or bounded (eq type 'svg)) (not (ende-artifact--bounded-dimensions-p dimensions)))
      (error "Image exceeds the dimension limit"))
    (list :media-type media
          :width (car dimensions) :height (cdr dimensions)
          :bytes (length bytes))))

(defun ende-artifact--validate-image (path bytes &optional bounded)
  "Validate image BYTES for PATH, optionally requiring BOUNDED raster dimensions."
  (append (list :type :image :path path)
          (ende-artifact--image-properties (ende-artifact--image-media path) bytes bounded)))

(defun ende-artifact--image-source (path &optional expected)
  "Capture PATH's identity and image preconditions, optionally checking EXPECTED."
  (setq path (ende-artifact--local-path path))
  (let* ((media (ende-artifact--image-media path))
         (signature (ende-artifact--file-signature path)))
    (when (and expected (not (equal expected media)))
      (error "Image %s has mismatched media type; expected %s" path expected))
    (when (and (equal media "image/svg+xml")
               (> (nth 1 signature) ende-artifact--svg-byte-limit))
      (signal 'ende-artifact-validation-error '("SVG exceeds the size limit")))
    (list :type :source :kind :image :path path :media-type media
          :signature signature)))

(defun ende-artifact--check-signature (path signature)
  "Require PATH to retain its captured SIGNATURE."
  (unless (equal signature (ende-artifact--file-signature path))
    (signal 'ende-artifact-validation-error (list (format "Attachment changed while being read: %s" path)))))

(defun ende-artifact--image-entry (path &optional expected)
  "Return the current validated entry for PATH, checking EXPECTED even on hits."
  (let* ((source (ende-artifact--image-source path expected))
         (path (plist-get source :path))
         (signature (plist-get source :signature))
         (entry (gethash path ende-artifact--cache)))
    (unless (equal signature (plist-get entry :signature))
      (remhash path ende-artifact--cache)
      (let* ((bytes (ende-artifact--read-bytes path))
             (info (condition-case failure (ende-artifact--validate-image path bytes)
                     (error
                      (signal 'ende-artifact-validation-error
                              (list (error-message-string failure))))))
             (retain (<= (length bytes) ende-artifact--cache-payload-limit)))
        (unless (equal signature (ende-artifact--file-signature path))
          (error "Image changed while being read: %s" path))
        (ende-artifact--cache-room (if retain (length bytes) 0))
        (setq entry (list :signature signature :info info :used 0
                          :data (and retain bytes) :payloads nil))
        (puthash path entry ende-artifact--cache)
        ;; Oversized bytes are available to this caller, but not retained.
        (unless retain (setq entry (plist-put (copy-sequence entry) :data bytes)))))
    (setf (plist-get entry :used) (cl-incf ende-artifact--cache-clock))
    (when (and expected (not (equal expected (plist-get (plist-get entry :info) :media-type))))
      (error "Image %s has mismatched media type; expected %s" path expected))
    entry))

(defun ende-artifact--load-image (path &optional expected)
  "Load PATH through the shared cache, optionally requiring EXPECTED media type."
  (copy-sequence (plist-get (ende-artifact--image-entry path expected) :info)))

(defvar ende-artifact--observe-original nil
  "Optional preparation observer of validated attachment paths and original bytes.")

(defun ende-artifact--image-data (path &optional expected)
  "Return validated raster bytes for PATH and EXPECTED at the provider boundary."
  (ende-artifact--raster-data (ende-artifact--image-entry path expected)))

(defun ende-artifact--convert-svg (program arguments svg limit)
  "Rasterize SVG with PROGRAM and ARGUMENTS, retaining at most LIMIT bytes if set."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((out (current-buffer))
          (stderr (make-pipe-process :name "ende-svg-stderr" :noquery t :filter #'ignore))
          process oversized)
      (unwind-protect
          (progn
            (setq process
                  (make-process
                   :name "ende-svg" :command (cons program arguments) :connection-type 'pipe
                   :coding 'binary :noquery t :stderr stderr :sentinel #'ignore
                   :filter (lambda (proc chunk)
                             (with-current-buffer out
                               (if (and limit (> (+ (buffer-size) (length chunk)) limit))
                                   (progn (setq oversized t) (delete-process proc))
                                 (insert chunk))))))
            (process-send-string process svg)
            (process-send-eof process)
            (while (accept-process-output process))
            (when oversized (error "Rasterized image exceeds the size limit"))
            (unless (and (eq (process-status process) 'exit) (zerop (process-exit-status process)))
              (error "SVG to PNG conversion failed"))
            (let ((data (buffer-string))) (ende-artifact--png-dimensions data) data))
        (when (process-live-p process) (delete-process process))
        (when (process-live-p stderr) (delete-process stderr))))))

(defun ende-artifact--raster-data (entry &optional limit)
  "Return raster media and bytes for validated ENTRY, bounding conversion at LIMIT."
  (let* ((info (plist-get entry :info))
         (path (plist-get info :path))
         (media (plist-get info :media-type))
         (original (or (plist-get entry :data) (and ende-artifact--observe-original (ende-artifact--read-bytes path)))))
    (when ende-artifact--observe-original (funcall ende-artifact--observe-original path original))
    (if (not (equal media "image/svg+xml"))
        (cons media (or original (ende-artifact--read-bytes path)))
      (let* ((program (or (executable-find "rsvg-convert") (executable-find "convert")))
             (_available
              (unless program
                (error "Cannot send SVG image input: install rsvg-convert (preferred) or ImageMagick convert to rasterize it")))
             (width (and limit (number-to-string (plist-get info :width))))
             (height (and limit (number-to-string (plist-get info :height))))
             (arguments (if (equal (file-name-nondirectory program) "rsvg-convert")
                            (append (when limit (list "--width" width "--height" height)) '("--format=png"))
                          (append (when limit (list "-limit" "width" width "-limit" "height" height))
                                  '("svg:-" "-strip" "png:-"))))
             (key (list program (ende-artifact--file-signature program) arguments))
             (cached (assoc key (plist-get entry :payloads))))
        (cons "image/png"
              (or (cdr cached)
                  (let ((data (ende-artifact--convert-svg program arguments (or original (ende-artifact--read-bytes path)) limit)))
                    ;; One derived payload per entry; converter changes replace it.
                    (when (and (eq entry (gethash path ende-artifact--cache))
                               (<= (length data) ende-artifact--cache-payload-limit))
                      (setf (plist-get entry :payloads) nil)
                      (ende-artifact--cache-room (length data))
                      (when (eq entry (gethash path ende-artifact--cache))
                        (setf (plist-get entry :payloads) (list (cons key data)))))
                    data)))))))

(defun ende-artifact-raster-part (name media data)
  "Make a bounded image input from raster DATA of MEDIA, labelled NAME.
NAME is display metadata only, never a path to resolve."
  (unless (and (stringp name) (not (string-empty-p name))
               (member media '("image/png" "image/jpeg"))
               (stringp data) (not (multibyte-string-p data))
               (<= (length data) ende-artifact-snapshot-byte-limit))
    (error "Invalid or oversized raster image input"))
  (append (list :type :image :name name)
          (ende-artifact--image-properties media data t) (list :data data)))

(defun ende-artifact-capture-image (path)
  "Capture an already authorized image at PATH as a self-contained raster part."
  (let* ((media (ende-artifact--image-media path))
         (bytes (ende-artifact--read-bytes path ende-artifact-snapshot-byte-limit))
         (raster (if (not (equal media "image/svg+xml")) (cons media bytes)
                   (ende-artifact--raster-data
                    (list :info (ende-artifact--validate-image path bytes t) :data bytes) ende-artifact-snapshot-byte-limit))))
    (ende-artifact-raster-part (file-name-nondirectory path) (car raster) (cdr raster))))

(defun ende-artifact-resolve (base chat-id name)
  "Resolve creation-time shorthand NAME under BASE and CHAT-ID.
Keep generated filenames contained in their output directory."
  (let ((directory (expand-file-name (or chat-id "<missing-id>") base)))
    (condition-case failure
        (progn
          (unless (ende-artifact--valid-name-p name)
            (error "invalid artifact filename"))
          (setq directory (ende-artifact-directory base chat-id))
          (let ((path (expand-file-name name directory)))
            (when (file-symlink-p path)
              (error "final-component symlinks are not allowed"))
            (unless (string-prefix-p (file-name-as-directory
                                      (file-truename directory))
                                     (file-truename path))
              (error "artifact escapes its conversation directory"))
            (ende-artifact--load-image path)))
      (error
       (signal (car failure)
               (list (format "Artifact %s in conversation %s: %s"
                             name chat-id
                             (if (eq (car failure) 'ende-artifact-validation-error)
                                 (cadr failure)
                               (error-message-string failure)))))))))

(defun ende-artifact--store (base chat-id media writer &optional bytes)
  "Store MEDIA under BASE and CHAT-ID using WRITER; return final metadata.
WRITER receives the destination and returns validated metadata.
BYTES, when supplied, seed the bounded source cache."
  (let* ((extension (cdr (assoc media '(("image/png" . "png")
                                       ("image/jpeg" . "jpg")
                                       ("image/svg+xml" . "svg")))))
         (directory (progn
                      (unless extension
                        (error "Unsupported generated image media type"))
                      (ende-artifact-directory base chat-id t)))
         (index 1) name path written complete)
    (while (progn
             (setq name (format "image-%03d.%s" index extension)
                   path (expand-file-name name directory))
             (cl-incf index)
             (or (file-exists-p path) (file-symlink-p path))))
    (unwind-protect
        (let* ((info (funcall writer path))
               (retain (<= (length bytes) ende-artifact--cache-payload-limit)))
          (setq written t)
          (ende-artifact--cache-room (if retain (length bytes) 0))
          (puthash path (list :signature (ende-artifact--file-signature path)
                             :info info :used (cl-incf ende-artifact--cache-clock)
                             :data (and retain bytes) :payloads nil)
                   ende-artifact--cache)
          (when ende-artifact--record-stored-file
            (funcall ende-artifact--record-stored-file path))
          (setq complete t)
          info)
      (unless complete
        (remhash path ende-artifact--cache)
        (when (and written (file-exists-p path) (not (file-symlink-p path)))
          (delete-file path))))))

(defun ende-artifact-store (base chat-id bytes media)
  "Validate and exclusively store BYTES of MEDIA under BASE and CHAT-ID."
  (let ((info (ende-artifact--store
               base chat-id media
               (lambda (path)
                 (let ((validated (condition-case failure (ende-artifact--validate-image path bytes)
                                    (error
                                     (signal 'ende-artifact-validation-error
                                             (list (format "Artifact %s in conversation %s: %s"
                                                           (file-name-nondirectory path) chat-id
                                                           (error-message-string failure))))))))
                   (ende-file-write-new path bytes 'no-conversion)
                   validated))
               bytes)))
    (file-name-nondirectory (plist-get info :path))))

(defun ende-artifact-import (base chat-id source info)
  "Move validated SOURCE with INFO under BASE and CHAT-ID; return final metadata."
  (ende-artifact--store
   base chat-id (plist-get info :media-type)
   (lambda (path)
     (rename-file source path nil)
     (plist-put (copy-sequence info) :path path))))

(defun ende-artifact--caption (caption)
  "Return a nonempty single-line CAPTION, or nil."
  (unless (or (null caption) (stringp caption))
    (error "Artifact caption must be a string"))
  (let ((text
         (string-trim
          (replace-regexp-in-string "[\r\n]+" " " (or caption "")))))
    (unless (string-empty-p text)
      text)))

(defun ende-artifact-render (base chat-id name org-file &optional caption)
  "Render NAME as a complete exportable Org reference with optional CAPTION.
Use a plain file link relative to ORG-FILE, or absolute without ORG-FILE."
  (unless (ende-artifact--valid-name-p name)
    (error "Invalid artifact filename: %s" name))
  (let* ((path (expand-file-name name (ende-artifact-directory base chat-id)))
         (target (if org-file
                     (file-relative-name path (file-name-directory org-file))
                   path))
         (caption (ende-artifact--caption caption)))
    (unless (or (file-name-absolute-p target)
                (string-prefix-p "../" target) (string-prefix-p "./" target))
      (setq target (concat "./" target)))
    ;; Escaping for bracket links does not protect whitespace in plain links.
    (unless (with-temp-buffer
              (org-mode)
              (insert "file:" target "\n")
              (goto-char (point-min))
              (let ((link (ende-artifact--plain-file-link)))
                (and link (not (org-element-property :search-option link))
                     (equal target (org-link-unescape (org-element-property :path link))))))
      (error "Artifact path cannot be represented losslessly as a plain Org file link: %s" target))
    (concat "#+ENDE_ARTIFACT: " name "\n"
            (when caption (concat "#+CAPTION: " caption "\n"))
            "file:" target "\n\n")))

(defun ende-artifact--plain-file-link ()
  "Return the sole plain file link on the current line, or nil."
  (save-excursion
    (beginning-of-line)
    (skip-chars-forward " \t")
    (let* ((begin (point))
           (link (org-element-context))
           (end (and (eq (org-element-type link) 'link)
                     (- (org-element-property :end link)
                        (org-element-property :post-blank link)))))
      (when (and end (eq (org-element-property :format link) 'plain)
                 (equal (org-element-property :type link) "file")
                 (= begin (org-element-property :begin link))
                 (<= end (line-end-position))
                 (string-blank-p (buffer-substring-no-properties end (line-end-position))))
        link))))

(defconst ende-artifact--keyword-regexp "^[ \t]*#\\+ENDE_ARTIFACT:")
(defconst ende-artifact--svg-regexp "^[ \t]*<svg[ \t\n>]")

(defun ende-artifact--keyword-reference (element)
  "Read the reference starting at artifact keyword ELEMENT."
  (save-excursion
    (let* ((begin (org-element-property :begin element))
           (name (string-trim (org-element-property :value element)))
           (reference (list :part nil :begin begin :name name)))
      (goto-char begin)
      (forward-line 1)
      ;; CAPTION is affiliated metadata, not an ordinary keyword node.
      (when (looking-at "[ \t]*#\\+CAPTION:[ \t]*\\(.*\\)$")
        (setq reference (plist-put reference :caption (match-string-no-properties 1)))
        (forward-line 1))
      (when-let* ((link (ende-artifact--plain-file-link)))
        (setq reference
              (append reference
                      (list :path (org-link-unescape (org-element-property :path link))
                            :link-begin (org-element-property :begin link)
                            :link-end (- (org-element-property :end link)
                                         (org-element-property :post-blank link)))))
        (forward-line 1))
      (while (and (< (point) (point-max)) (looking-at "[ \t]*$"))
        (forward-line 1))
      (plist-put reference :end (point)))))

(defun ende-artifact--parse-references (masked &optional source)
  "Resolve candidates in block-MASKED text with Org's local parser.
For generated SVGs, SOURCE supplies the original, unmasked XML."
  (with-temp-buffer
    (org-mode)
    (insert masked)
    (goto-char (point-min))
    (let ((case-fold-search t) references)
      (while (re-search-forward ende-artifact--keyword-regexp nil t)
        (let ((element (org-element-at-point)))
          (when (and (eq (org-element-type element) 'keyword)
                     (equal (upcase (org-element-property :key element)) "ENDE_ARTIFACT"))
            (push (ende-artifact--keyword-reference element) references))))
      (when source
        (goto-char (point-min))
        (let (xml-buffer)
          (unwind-protect
              (while (let ((case-fold-search nil))
                       (re-search-forward ende-artifact--svg-regexp nil t))
                (let ((begin (match-beginning 0)))
                  (unless (memq (org-element-type (org-element-context)) '(fixed-width code verbatim))
                    (unless xml-buffer
                      (setq xml-buffer (generate-new-buffer " *ende-svg*"))
                      (with-current-buffer xml-buffer
                        (insert source)
                        (let ((nxml-auto-insert-xml-declaration-flag nil)
                              (inhibit-message t))
                          (nxml-mode))))
                    (let ((end (with-current-buffer xml-buffer
                                 (save-restriction
                                   (goto-char begin)
                                   (skip-chars-forward " \t")
                                   ;; Start at the root, independent of preceding prose.
                                   (narrow-to-region (point) (point-max))
                                   (condition-case nil
                                       (progn (nxml-forward-element) (point))
                                     (error
                                      (signal 'ende-artifact-validation-error
                                              '("Incomplete generated SVG fragment"))))))))
                      (goto-char end)
                      (when (looking-at "[ \t]*$")
                        (let ((finish (min (point-max) (1+ (line-end-position)))))
                          (push (list :part nil :begin begin :end finish
                                      :svg (string-trim (substring source (1- begin) (1- end))))
                                references))
                        (forward-line 1))))))
            (when xml-buffer (kill-buffer xml-buffer)))))
      (let ((end 0) active)
        (dolist (reference (sort references (lambda (a b) (< (plist-get a :begin) (plist-get b :begin)))))
          ;; SVG text is part of the enclosing image, not an Org directive.
          (when (>= (plist-get reference :begin) end)
            (push reference active)
            (when (plist-get reference :svg) (setq end (plist-get reference :end)))))
        (nreverse active)))))

(defun ende-artifact--references (text &optional generated)
  "Discover active references in TEXT, using source buffer coordinates.
GENERATED includes standalone SVG and bare generation-time names.
Ordinary file links are prose.  No files are read or written."
  (let* ((case-fold-search t)
         (svg (and generated (string-match-p ende-artifact--svg-regexp text))))
    (when (or svg (string-match-p ende-artifact--keyword-regexp text))
      (ende-artifact--parse-references (plist-get (ende-org--blocks text) :parse-content)
                                       (and svg text)))))

(defun ende-artifact--parts (text references)
  "Split TEXT at resolved REFERENCES without rediscovering them."
  (let ((position 1) parts)
    (dolist (reference references)
      (let ((begin (plist-get reference :begin)))
        (when (< position begin)
          (push (list :type :text :text (substring text (1- position) (1- begin))) parts))
        (when-let* ((caption (ende-artifact--caption
                             (if (plist-member reference :resolved-caption)
                                 (plist-get reference :resolved-caption)
                               (plist-get reference :caption)))))
          (push (list :type :text :text (concat caption "\n")) parts))
        (push (plist-get reference :part) parts)
        (setq position (plist-get reference :end))))
    (when (<= position (length text))
      (push (list :type :text :text (substring text (1- position))) parts))
    (setq parts (nreverse parts))
    (if (cl-every (lambda (part) (eq (plist-get part :type) :text)) parts)
        (mapconcat (lambda (part) (plist-get part :text)) parts "")
      parts)))

(defconst ende-artifact--audio-media-types
  '(("mp3" . "audio/mpeg") ("wav" . "audio/wav")))

(defun ende-artifact-audio-media (path)
  "Return PATH's supported audio media type without reading its contents."
  (or (cdr (assoc (downcase (or (file-name-extension path) "")) ende-artifact--audio-media-types))
      (error "Unsupported audio format; use MP3 or WAV")))

(defun ende-artifact--header (path offset count)
  "Read up to COUNT bytes at OFFSET in PATH without loading the payload."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path nil offset (+ offset count))
    (buffer-string)))

(defun ende-artifact--mp3-p (read-header size)
  "Use READ-HEADER to check for a complete Layer III frame in SIZE bytes."
  (let* ((head (funcall read-header 0 10))
         (offset (if (not (string-prefix-p "ID3" head)) 0
                   (and (= (length head) 10) (<= 2 (aref head 3) 4)
                        (cl-loop for i from 6 to 9 always (< (aref head i) 128))
                        (+ 10 (ash (aref head 6) 21) (ash (aref head 7) 14)
                           (ash (aref head 8) 7) (aref head 9)
                           (if (and (= (aref head 3) 4) (/= 0 (logand 16 (aref head 5)))) 10 0))))))
    (when (and offset (<= (+ offset 4) size))
      (let* ((frame (if (zerop offset) head (funcall read-header offset 4)))
             (flags (aref frame 1)) (rates (aref frame 2))
             (version (logand 3 (ash flags -3)))
             (kbps (aref (if (= version 3)
                             [nil 32 40 48 56 64 80 96 112 128 160 192 224 256 320 nil]
                           [nil 8 16 24 32 40 48 56 64 80 96 112 128 144 160 nil])
                         (ash rates -4)))
             (hz (aref [44100 48000 32000 nil] (logand 3 (ash rates -2)))))
        (and (= (aref frame 0) 255) (= (logand flags #xe6) #xe2)
             (/= version 1) kbps hz
             (<= (+ offset (/ (* (if (= version 0) 288000 144000) kbps) hz)
                    (logand 1 (ash rates -1))) size))))))

(defun ende-artifact--wav-p (read-header size)
  "Use READ-HEADER to check RIFF boundaries, format and sample data in SIZE bytes."
  (let ((header (funcall read-header 0 12)) (offset 12) format-seen data-seen)
    (and (= (length header) 12) (string-prefix-p "RIFF" header) (string-suffix-p "WAVE" header)
         (= (+ 8 (ende-artifact--u32be (reverse header) 4)) size)
         (progn
           (while (<= (+ offset 8) size)
             (let* ((chunk (funcall read-header offset 8))
                    (bytes (ende-artifact--u32be (reverse chunk) 0)))
               (cond ((string-prefix-p "fmt " chunk)
                      (setq format-seen (>= bytes 16)))
                     ((string-prefix-p "data" chunk)
                      (setq data-seen (and format-seen (> bytes 0)))))
               (cl-incf offset (+ 8 bytes (mod bytes 2)))))
           (and data-seen (= offset size))))))

(defun ende-artifact--validate-audio (name media size read-header)
  "Validate NAME as MEDIA of SIZE bytes.
READ-HEADER takes a byte offset and count, returning up to that many bytes."
  (unless (pcase media
            ("audio/mpeg" (ende-artifact--mp3-p read-header size))
            ("audio/wav" (ende-artifact--wav-p read-header size)))
    (signal 'ende-artifact-validation-error
            (list (format "Invalid or truncated %s attachment: %s" media name)))))

(defun ende-artifact-audio-part (name media data)
  "Make a bounded audio input from DATA of MEDIA, labelled NAME.
NAME is display metadata only, never a path to resolve."
  (unless (and (stringp name) (not (string-empty-p name))
               (rassoc media ende-artifact--audio-media-types)
               (stringp data) (not (multibyte-string-p data))
               (<= (length data) ende-audio-input-byte-limit))
    (error "Invalid or oversized audio input"))
  (let ((size (length data)))
    (ende-artifact--validate-audio
     name media size (lambda (offset count) (substring data offset (min size (+ offset count)))))
    (list :type :audio :name name :media-type media :bytes size :data data)))

(defun ende-artifact-capture-audio (path)
  "Capture an already authorized MP3 or WAV at PATH as a self-contained part."
  (ende-artifact-audio-part (file-name-nondirectory path) (ende-artifact-audio-media path)
                            (ende-artifact--read-bytes path ende-audio-input-byte-limit)))

(defun ende-artifact-audio-data (part)
  "Return validated audio PART's captured bytes or read its unchanged file."
  (if-let* ((data (plist-get part :data))) data
    (let ((path (plist-get part :path)) (signature (plist-get part :signature)))
      (ende-artifact--check-signature path signature)
      (let ((bytes (ende-artifact--read-bytes path (nth 1 signature))))
        (ende-artifact--check-signature path signature)
        (when ende-artifact--observe-original (funcall ende-artifact--observe-original path bytes))
        bytes))))

(defun ende-artifact--text-part (path target &optional expected)
  "Read and validate text attachment PATH named TARGET, checking EXPECTED."
  (let* ((path (ende-artifact--local-path path))
         (signature (ende-artifact--file-signature path)))
    (when expected (ende-artifact--check-signature path expected))
    (let ((bytes (ende-artifact--read-bytes path)))
      (when (or (image-type-from-data bytes) (string-match-p (string 0) bytes))
        (signal 'ende-artifact-validation-error
                (list (format "Unsupported file attachment format; use PNG, JPEG, SVG, MP3, WAV or text: %s" target))))
      (ende-artifact--check-signature path signature)
      (when ende-artifact--observe-original (funcall ende-artifact--observe-original path bytes))
      (list :type :text :text
            (concat "\nAttached file contents:\n"
                    (decode-coding-string bytes 'utf-8) "\n")))))

(defun ende-artifact-resolve-source (source)
  "Resolve captured SOURCE, rejecting changed or unsupported content."
  (let ((path (plist-get source :path))
        (signature (plist-get source :signature)))
    (ende-artifact--check-signature path signature)
    (pcase (plist-get source :kind)
      (:image
       (let ((part (ende-artifact--load-image path (plist-get source :media-type))))
         (ende-artifact--check-signature path signature)
         (plist-put part :signature signature)))
      (:audio
       (let ((media (plist-get source :media-type)) (size (nth 1 signature)))
         (ende-artifact--validate-audio path media size (apply-partially #'ende-artifact--header path))
         (ende-artifact--check-signature path signature)
         (list :type :audio :path path :media-type media :bytes size :signature signature)))
      (:text (ende-artifact--text-part path (plist-get source :target) signature))
      (_ (error "Unsupported attachment source")))))

(defun ende-artifact-file-part (path &optional defer-threshold expected-target)
  "Load approved PATH as one attachment part; never interpret its contents.
With DEFER-THRESHOLD, capture media and larger text for worker validation.
Reject redirection away from EXPECTED-TARGET before loading."
  (let* ((path (ende-artifact--local-path path))
         (extension (downcase (or (file-name-extension path) ""))))
    (when (and expected-target (not (equal path expected-target)))
      (error "File injection target changed: %s" expected-target))
    (cond
     ((assoc extension ende-artifact--image-media-types)
      (if defer-threshold (ende-artifact--image-source path)
        (ende-artifact--load-image path)))
     ((assoc extension ende-artifact--audio-media-types)
      (let* ((signature (ende-artifact--file-signature path)) (size (nth 1 signature))
             (source (list :type :source :kind :audio :path path :signature signature
                           :media-type (cdr (assoc extension ende-artifact--audio-media-types)))))
        (when (> size ende-audio-input-byte-limit)
          (error "Audio file %s is %d bytes; shorten it or increase ende-audio-input-byte-limit (%d bytes)"
                 path size ende-audio-input-byte-limit))
        (if defer-threshold source (ende-artifact-resolve-source source))))
     ((member extension '("gif" "webp" "bmp" "tif" "tiff" "avif" "heic"))
      (error "Unsupported file attachment format; use PNG, JPEG, SVG, MP3, WAV or text: %s" path))
     (t (let ((signature (ende-artifact--file-signature path)))
          (if (and defer-threshold (> (nth 1 signature) defer-threshold))
              (list :type :source :kind :text :path path :target path :signature signature)
            (ende-artifact--text-part path path signature)))))))

(defun ende-artifact--reference-path (reference)
  "Resolve a complete generated REFERENCE only within artifact storage."
  (let* ((name (plist-get reference :name))
         (link (or (plist-get reference :path)
                   (error "Artifact %s needs a following file link" name)))
         (path (ende-artifact--absolute-path link))
         (directory (directory-file-name (file-name-directory path)))
         (id (file-name-nondirectory directory))
         (base (ende-artifact-base)))
    (unless (and (string-match-p (rx string-start "image-" (>= 3 digit) "."
                                     (or "png" "jpg" "svg") string-end) name)
                 (equal name (file-name-nondirectory path))
                 (equal (file-truename (file-name-directory directory)) (file-truename base))
                 (not (file-symlink-p path)))
      (error "Not a stored Ende artifact: %s" link))
    (expand-file-name name (ende-artifact-directory base id))))

(defun ende-artifact-content (text &optional defer-threshold)
  "Reconstruct stored images in TEXT, leaving ordinary links untouched.
With DEFER-THRESHOLD, capture images for worker validation."
  (let ((references (ende-artifact--references text)))
    (dolist (reference references)
      (let ((path (ende-artifact--reference-path reference)))
        (setf (plist-get reference :part)
              (if defer-threshold (ende-artifact--image-source path)
                (ende-artifact--load-image path)))))
    (if references (ende-artifact--parts text references) text)))

(defun ende-artifact-prepare-text (text storage org-file &optional artifacts)
  "Resolve normalized TEXT once into persisted Org and ordered content parts.
STORAGE lazily returns (BASE CHAT-ID) for creation-time references only.
ARTIFACTS supplies descriptors, overridden by explicit reference captions.
The returned :edits retain TEXT coordinates and the resolved reference strings."
  (let ((references (ende-artifact--references text t)) edits)
    (dolist (reference references)
      (let* ((generated (cl-find (plist-get reference :name) artifacts
                                :key (lambda (artifact) (plist-get artifact :name)) :test #'equal))
             (caption (ende-artifact--caption
                       (if (plist-member reference :caption)
                           (plist-get reference :caption)
                         (plist-get generated :caption))))
             (path (plist-get reference :path))
             (part
              (if path (ende-artifact--load-image (ende-artifact--reference-path reference))
                (pcase-let* ((`(,base ,id) (funcall storage))
                             (name (if (plist-get reference :svg)
                                       (ende-artifact-store
                                        base id (encode-coding-string (plist-get reference :svg) 'utf-8)
                                        "image/svg+xml")
                                     (plist-get reference :name))))
                  (ende-artifact-resolve base id name))))
             (directory (directory-file-name (file-name-directory (plist-get part :path)))))
        (setf (plist-get reference :part) part)
        (nconc reference (list :resolved-caption caption))
        ;; Complete references retain their resolved location, even across questions.
        (push (list (plist-get reference :begin) (plist-get reference :end)
                    (ende-artifact-render
                     (file-name-directory directory) (file-name-nondirectory directory)
                     (file-name-nondirectory (plist-get part :path)) org-file
                     caption)) edits)))
    (list :content (ende-org--apply-edits text edits)
          :parts (ende-artifact--parts text references)
          :edits edits
          :references references)))

(defvar-local ende-artifact--overlays nil)
(defvar-local ende-artifact--timer nil)
(defvar-local ende-artifact--dirty nil)
(defvar-local ende-artifact--literal-regions nil)
(defvar-local ende-artifact--analysis-valid nil)
(defvar-local ende-artifact--structural-change nil)

(defun ende-artifact--clear (&optional begin end retain)
  "Return complete preview bounds, removing affected overlays unless RETAIN."
  (let ((start (or begin (point-min)))
        (finish (or end (point-max))))
    (setq ende-artifact--overlays
          (cl-delete-if
           (lambda (overlay)
             (cond
              ((null (overlay-buffer overlay)) t)
              ((or (null begin)
                   (and (<= (overlay-start overlay) end)
                        (>= (overlay-end overlay) begin)))
               (setq start (min start (overlay-start overlay))
                     finish (max finish (overlay-end overlay)))
               (unless retain (delete-overlay overlay))
               (not retain))))
           ende-artifact--overlays))
    (cons start finish)))

(defun ende-artifact--release-analysis ()
  "Release buffer-owned literal-region markers."
  (dolist (range ende-artifact--literal-regions)
    (set-marker (car range) nil) (set-marker (cdr range) nil))
  (setq ende-artifact--literal-regions nil ende-artifact--analysis-valid nil
        ende-artifact--structural-change nil))

(defun ende-artifact--analyze ()
  "Update literal regions when structure changed; return changed region bounds."
  (unless ende-artifact--analysis-valid
    (let* ((old (mapcar (lambda (range) (cons (marker-position (car range))
                                             (marker-position (cdr range))))
                        ende-artifact--literal-regions))
           (new (plist-get (ende-org--scan-blocks) :ranges))
           (known (make-hash-table :test #'equal)) changed)
      (dolist (range old) (puthash range t known))
      (dolist (range new)
        (if (gethash range known) (remhash range known) (push range changed)))
      (maphash (lambda (range _value) (push range changed)) known)
      (ende-artifact--release-analysis)
      (setq ende-artifact--literal-regions
            (mapcar (lambda (range) (cons (copy-marker (car range))
                                          (copy-marker (cdr range) t))) new)
            ende-artifact--analysis-valid t)
      (when changed
        (cons (apply #'min (mapcar #'car changed))
              (apply #'max (mapcar #'cdr changed)))))))

(defun ende-artifact--keyword-in-region-p (begin end)
  "Return non-nil if BEGIN through END contains a potential artifact keyword."
  (save-excursion
    (goto-char begin)
    (let ((case-fold-search t))
      (re-search-forward ende-artifact--keyword-regexp end t))))

(defun ende-artifact--section-boundary (position &optional backward)
  "Find the next Org section boundary from POSITION, or previous if BACKWARD.
Keep multiline Org elements intact even across apparent headings in blocks."
  (goto-char position)
  (let ((search (if backward #'re-search-backward #'re-search-forward))
        (outline (org-get-limited-outline-regexp t))
        boundary)
    (while (and (not boundary) (funcall search outline nil t))
      (let* ((heading (match-beginning 0))
             (block (cl-find-if (lambda (range) (and (<= (car range) heading) (< heading (cdr range))))
                                ende-artifact--literal-regions)))
        (if block (goto-char (if backward (car block) (cdr block)))
          (setq boundary heading))))
    (or boundary (if backward (point-min) (point-max)))))

(defun ende-artifact--preview-references (begin end)
  "Discover references relative to BEGIN through END using known literal regions."
  (when (ende-artifact--keyword-in-region-p begin end)
    (let (ranges)
      (dolist (range ende-artifact--literal-regions)
        (when (and (< (car range) end) (> (cdr range) begin))
          (push (cons (1+ (- (max begin (car range)) begin))
                      (1+ (- (min end (cdr range)) begin))) ranges)))
      (ende-artifact--parse-references
       (ende-org--mask-ranges (buffer-substring-no-properties begin end) ranges)))))

(cl-defun ende-artifact-refresh (&optional begin end)
  "Reconcile previews in BEGIN through END, retaining unchanged displays."
  (when (derived-mode-p 'org-mode)
    (save-excursion
      (save-restriction
        (widen)
        (unless (or begin end)
          (ende-artifact--release-analysis)
          (unless (ende-artifact--keyword-in-region-p (point-min) (point-max))
            (ende-artifact--clear)
            (cl-return-from ende-artifact-refresh nil)))
        (let* ((changed (ende-artifact--analyze))
               (begin (min (or begin (point-min)) (or (car changed) (point-max))))
               (end (max (or end (point-max)) (or (cdr changed) (point-min))))
               (bounds (ende-artifact--clear
                        (ende-artifact--section-boundary begin t)
                        (ende-artifact--section-boundary end) t))
               (begin (car bounds)) (end (cdr bounds))
               (existing (make-hash-table :test #'eql))
               (kept (make-hash-table :test #'eq)))
          (dolist (overlay ende-artifact--overlays)
            (when (and (<= (overlay-start overlay) end) (>= (overlay-end overlay) begin))
              (puthash (overlay-start overlay) overlay existing)))
          (dolist (reference (ende-artifact--preview-references begin end))
            (when (plist-get reference :path)
              ;; A bad editor reference must not break unrelated previews.
              (condition-case nil
                  (let* ((entry (ende-artifact--image-entry (ende-artifact--reference-path reference)))
                         (part (plist-get entry :info))
                         (path (plist-get part :path))
                         (width (plist-get part :width)) (height (plist-get part :height))
                         (scale (min 1.0 (/ (float (min ende-artifact-preview-width
                                                       (max 80 (- (window-pixel-width) 40)))) width)
                                     (/ (float ende-artifact-preview-height) height)))
                         (pixels-x (max 1 (round (* width scale))))
                         (pixels-y (max 1 (round (* height scale))))
                         (signature (list path (plist-get entry :signature) pixels-x pixels-y))
                         (start (+ begin (1- (plist-get reference :begin))))
                         (finish (save-excursion
                                   (goto-char (+ begin (1- (plist-get reference :link-end))))
                                   (line-end-position)))
                         (overlay (or (gethash start existing)
                                      (cl-find-if
                                       (lambda (candidate)
                                         (and (overlay-get candidate 'ende-artifact)
                                              (not (gethash candidate kept))))
                                       (overlays-at (max start (1- finish)))))))
                    (unless overlay
                      (setq overlay (make-overlay start finish nil t nil))
                      (overlay-put overlay 'ende-artifact t)
                      (overlay-put overlay 'evaporate t)
                      (push overlay ende-artifact--overlays))
                    (unless (equal signature (overlay-get overlay 'ende-artifact-signature))
                      (let ((image (if (equal (plist-get part :media-type) "image/svg+xml")
                                       (create-image (plist-get entry :data) 'svg t
                                                     :width pixels-x :height pixels-y)
                                     (create-image path nil nil :width pixels-x :height pixels-y)))
                            ;; The link's end can remain visible outside a fold.
                            (collapse `(when (invisible-p (1- (overlay-start ,overlay))) . "")))
                        (when (display-graphic-p) (image-flush image t))
                        (overlay-put overlay 'after-string
                                     (propertize
                                      (concat (propertize "\n" 'display collapse)
                                              (propertize " " 'display (list collapse image)))
                                      'face 'default))
                        (overlay-put overlay 'ende-artifact-signature signature)))
                    (move-overlay overlay start finish)
                    (puthash overlay t kept))
                (error nil))))
          (setq ende-artifact--overlays
                (cl-delete-if
                 (lambda (overlay)
                   (when (and (<= (overlay-start overlay) end) (>= (overlay-end overlay) begin)
                              (not (gethash overlay kept)))
                     (delete-overlay overlay) t)) ende-artifact--overlays)))))))

(defun ende-artifact--refresh-dirty (buffer)
  "Refresh BUFFER's coalesced dirty region after editing settles."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ende-artifact--timer nil)
      (when ende-artifact--dirty
        (let ((region ende-artifact--dirty))
          (setq ende-artifact--dirty nil)
          (unwind-protect
              (ende-artifact-refresh (car region) (cdr region))
            (set-marker (car region) nil) (set-marker (cdr region) nil)))))))

(defun ende-artifact--structure-at (begin end)
  "Return non-nil if BEGIN through END touches a structural delimiter line."
  (org-with-wide-buffer
    (goto-char begin)
    ;; An insertion at a block's advancing end marker follows its closing line.
    (when (bolp) (forward-line -1))
    (beginning-of-line)
    (let ((limit (save-excursion (goto-char end) (line-end-position)))
          (case-fold-search t))
      (re-search-forward "^[ \t]*\\(?:#\\+\\(?:begin\\|end\\)_\\|\\*+[ \t]\\)" limit t))))

(defun ende-artifact--before-change (begin end)
  "Remember structural edits before delimiter text can disappear."
  (setq ende-artifact--structural-change (ende-artifact--structure-at begin end)))

(defun ende-artifact--after-change (begin end _old)
  "Debounce preview edits, invalidating literal analysis for structural changes."
  (when (or ende-artifact--structural-change (ende-artifact--structure-at begin end))
    (setq ende-artifact--analysis-valid nil))
  (setq ende-artifact--structural-change nil)
  (save-excursion
    (goto-char begin)
    (let ((start (line-beginning-position -1))
          (finish (progn (goto-char end) (line-beginning-position 4))))
      (if ende-artifact--dirty
          (progn
            (set-marker (car ende-artifact--dirty) (min start (car ende-artifact--dirty)))
            (set-marker (cdr ende-artifact--dirty) (max finish (cdr ende-artifact--dirty))))
        (setq ende-artifact--dirty (cons (copy-marker start) (copy-marker finish t))))))
  (unless ende-artifact--timer
    (setq ende-artifact--timer
          (run-with-idle-timer 0.4 nil #'ende-artifact--refresh-dirty (current-buffer)))))

(defun ende-artifact-configure (enabled)
  "Install or remove buffer-local artifact presentation according to ENABLED."
  (remove-hook 'before-change-functions #'ende-artifact--before-change t)
  (remove-hook 'after-change-functions #'ende-artifact--after-change t)
  (remove-hook 'kill-buffer-hook #'ende-artifact--disable t)
  (when (timerp ende-artifact--timer) (cancel-timer ende-artifact--timer))
  (setq ende-artifact--timer nil)
  (when ende-artifact--dirty
    (set-marker (car ende-artifact--dirty) nil)
    (set-marker (cdr ende-artifact--dirty) nil)
    (setq ende-artifact--dirty nil))
  (ende-artifact--release-analysis)
  (unless enabled (ende-artifact--clear))
  (when (and enabled (derived-mode-p 'org-mode))
    (dolist (overlay ende-artifact--overlays)
      (overlay-put overlay 'ende-artifact-signature nil))
    (add-hook 'before-change-functions #'ende-artifact--before-change nil t)
    (add-hook 'after-change-functions #'ende-artifact--after-change nil t)
    (add-hook 'kill-buffer-hook #'ende-artifact--disable nil t)
    (ende-artifact-refresh)))

(defun ende-artifact--disable ()
  "Release buffer-owned artifact presentation resources."
  (ende-artifact-configure nil))

(provide 'ende-artifact)
;;; ende-artifact.el ends here
