;;; ende-browse.el --- Bounded text windows on disk -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Read decoded text from regular files without retaining skipped lines or
;; materializing the rest of the file.  Callers own authorization and stat checks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst ende-browse--chunk-bytes 32768
  "Raw bytes per disk read.  A few trailing bytes can carry into the next read.")

(defun ende-browse--utf8-end (bytes)
  "Return the end of BYTES before any incomplete trailing UTF-8 character."
  (let* ((end (length bytes)) (i (1- end)))
    (while (and (> i 0) (<= #x80 (aref bytes i) #xbf) (< (- end i) 4))
      (cl-decf i))
    (let* ((lead (aref bytes i))
           (width (cond ((<= #xc2 lead #xdf) 2) ((<= #xe0 lead #xef) 3)
                        ((<= #xf0 lead #xf4) 4) (t 1))))
      (if (< (- end i) width) i end))))

(defun ende-browse--chunk-end (bytes endian)
  "Return a safe nonfinal cut in BYTES, respecting ENDIAN for UTF-16."
  (if endian
      (let* ((end (* 2 (/ (length bytes) 2)))
             (a (aref bytes (- end 2))) (b (aref bytes (1- end)))
             (unit (if (eq endian 'little) (+ a (ash b 8)) (+ (ash a 8) b))))
        (if (or (= unit ?\r) (<= #xd800 unit #xdbff)) (- end 2) end))
    (let ((end (ende-browse--utf8-end bytes)))
      (if (and (> end 0) (= (aref bytes (1- end)) ?\r)) (1- end) end))))

(defun ende-browse--map-prefixes (path size coding visit)
  "Decode stateful CODING from its initial state; pass new text to VISIT.
Stop as soon as VISIT returns nil.  Without incremental decoder state in
Lisp, a late seek in these encodings can require the prefix up to the seek.
SIZE is nil for file handlers whose logical size differs from the disk size."
  (let ((end (if size (min size ende-browse--chunk-bytes) ende-browse--chunk-bytes))
        (emitted 0) (more t))
    (while more
      (let* ((eof (if size (= end size)
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (let ((coding-system-for-read 'binary) (format-alist nil))
                        (insert-file-contents path nil end (1+ end)))
                      (zerop (buffer-size)))))
             (text (with-temp-buffer
                     (let ((coding-system-for-read coding)) (insert-file-contents path nil 0 end))
                     ;; Do not expose a trailing incomplete code sequence or CRLF.
                     (buffer-substring-no-properties
                      (1+ emitted) (1+ (max emitted (- (buffer-size) (if eof 0 16))))))))
        (setq more (and (funcall visit text) (not eof))
              emitted (+ emitted (length text)) end (if size (min size (* 2 end)) (* 2 end)))))))

(defun ende-browse--map-text (path size visit)
  "Pass decoded chunks of PATH (of SIZE bytes) to VISIT until it returns nil."
  (let ((pos 0) (coding 'undecided) endian (more t))
    (while (and more (< pos size))
      (let* ((end (min size (+ pos ende-browse--chunk-bytes)))
             (bytes (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally path nil pos end)
                      (buffer-string))))
        (unless (= (length bytes) (- end pos)) (error "Source changed while reading"))
        ;; ISO-2022 designations can straddle the sample used for detection.
        (when (and (eq (coding-system-get coding :coding-type) 'undecided)
                   (string-search "\e" bytes))
          (throw 'ende-browse-stateful 'undecided))
        (when (zerop pos)
          (setq endian (cond ((string-prefix-p (unibyte-string #xff #xfe) bytes) 'little)
                             ((string-prefix-p (unibyte-string #xfe #xff) bytes) 'big))))
        (let* ((cut (if (= end size) (length bytes) (ende-browse--chunk-end bytes endian)))
               (text (decode-coding-string (substring bytes 0 cut) coding))
               (used last-coding-system-used)
               (type (coding-system-get used :coding-type))
               (eol (coding-system-eol-type used)))
          (if (not (or (memq type '(undecided raw-text utf-8 utf-16))
                       (and (eq type 'charset)
                            (cl-every (lambda (set) (= (charset-dimension set) 1))
                                      (coding-system-get used :charset-list)))))
              ;; Restart from byte zero for encodings with cross-chunk state.
              (throw 'ende-browse-stateful used)
            (setq endian (coding-system-get used :endian)
                  ;; A file signature is consumed only at byte zero.
                  coding (coding-system-change-eol-conversion
                          (cond ((eq type 'utf-8) 'utf-8)
                                (endian (if (eq endian 'little) 'utf-16le 'utf-16be))
                                (t (coding-system-base used)))
                          (and (integerp eol) eol))
                  pos (+ pos cut)
                  more (funcall visit text))))))))

(defun ende-browse-insert-window (path size line offset chars)
  "Insert up to CHARS plus one lookahead character from PATH of byte SIZE.
Start at one-based LINE and zero-based decoded character OFFSET within it."
  (let ((remaining-lines (1- line)) (remaining-offset offset) (room (1+ chars)) found)
    (cl-labels
        ((accept (text)
           (let ((i 0) (len (length text)))
             (while (and (> remaining-lines 0) (< i len))
               (if-let* ((nl (string-search "\n" text i)))
                   (setq i (1+ nl) remaining-lines (1- remaining-lines))
                 (setq i len)))
             (when (< i len)
               (setq found t)
               (when (> remaining-offset 0)
                 (let ((skip (min remaining-offset (- len i))) (nl (string-search "\n" text i)))
                   (when (and nl (< nl (+ i skip)))
                     (error "char_offset %d is beyond the end of line %d" offset line))
                   (cl-incf i skip) (cl-decf remaining-offset skip)))
               (let ((take (min room (- len i))))
                 (insert (substring-no-properties text i (+ i take)))
                 (cl-decf room take)))
             (> room 0))))
      (cond ((find-file-name-handler path 'insert-file-contents)
             (ende-browse--map-prefixes path nil 'undecided #'accept))
            ((<= size ende-browse--chunk-bytes)
             (ende-browse--map-prefixes path size 'undecided #'accept))
            (t (when-let* ((coding (catch 'ende-browse-stateful (ende-browse--map-text path size #'accept) nil)))
                 (erase-buffer)
                 (setq remaining-lines (1- line) remaining-offset offset room (1+ chars) found nil)
                 (ende-browse--map-prefixes path size coding #'accept))))
      (unless (or found (= line 1)) (error "start_line %d is beyond the end of the source" line))
      (unless (zerop remaining-offset) (error "char_offset %d is beyond the end of line %d" offset line))
      (goto-char (point-min)))))

(defun ende-browse-insert-file (path size)
  "Insert the complete browsing text of PATH of SIZE bytes for regexp search.
Whole-file Emacs autodetection can revise a coding or EOL decision based
on later bytes.  Positions must use the same decoding as an early window."
  (if (and (<= size ende-browse--chunk-bytes) (not (find-file-name-handler path 'insert-file-contents)))
      (let ((coding-system-for-read 'undecided)) (insert-file-contents path nil 0 size))
    (ende-browse-insert-window path size 1 0 most-positive-fixnum)))

(provide 'ende-browse)

;;; ende-browse.el ends here
