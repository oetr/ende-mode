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
             (a (if (< end 2) 0 (aref bytes (- end 2))))
             (b (if (< end 2) 0 (aref bytes (1- end))))
             (unit (if (eq endian 'little) (+ a (ash b 8)) (+ (ash a 8) b))))
        (if (or (= unit ?\r) (<= #xd800 unit #xdbff)) (- end 2) end))
    (let ((end (ende-browse--utf8-end bytes)))
      (if (and (> end 0) (= (aref bytes (1- end)) ?\r)) (1- end) end))))

(defun ende-browse--block-reader (path size)
  "Return a reader of successive (BYTES . FINAL) blocks of PATH.
SIZE is the checked disk size, not necessarily a handler's logical size."
  (let ((pos 0) (handler (find-file-name-handler path 'insert-file-contents)))
    (lambda ()
      (let* ((end (if handler (+ pos ende-browse--chunk-bytes)
                    (min size (+ pos ende-browse--chunk-bytes))))
             (bytes (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (if handler
                          (let ((coding-system-for-read 'binary) (format-alist nil))
                            (insert-file-contents path nil pos end))
                        (insert-file-contents-literally path nil pos end))
                      (buffer-string))))
        (cl-incf pos (length bytes))
        (unless (or handler (= pos end)) (error "Source changed while reading"))
        (cons bytes (if handler (< pos end) (= pos size)))))))

(defun ende-browse--map-stateful (coding block next visit)
  "Decode BLOCK and subsequent blocks from NEXT continuously with CODING.
Emacs process decoders retain shift/designation state across reads.  The
relay only echoes bytes; it never opens the file or collects its contents."
  (let ((destination (current-buffer)) (more t))
    (with-temp-buffer
      (let* ((default-directory exec-directory)
             (process-adaptive-read-buffering nil)
             (process (make-process :name "ende-browse-decoder" :buffer (current-buffer)
                                    :command '("cat") :connection-type 'pipe :noquery t
                                    :coding (cons coding 'binary) :sentinel #'ignore)))
        (unwind-protect
            (while (and block more)
              (process-send-string process (car block))
              (if (cdr block)
                  (progn (process-send-eof process)
                         (while (accept-process-output process nil nil t))
                         (unless (zerop (process-exit-status process))
                           (error "Browse decoder relay failed")))
                ;; A block containing just control bytes may emit no text.
                (accept-process-output process 0.05 nil t)
                (while (accept-process-output process 0 nil t)))
              (let ((text (buffer-string)))
                (erase-buffer)
                (setq more (with-current-buffer destination (funcall visit text))))
              (setq block (and more (not (cdr block)) (funcall next))))
          (delete-process process))))))

(defun ende-browse--sample-coding (bytes final)
  "Detect the coding of a first block BYTES, which may be FINAL."
  (cond ((string-prefix-p (unibyte-string #xff #xfe) bytes) 'utf-16le-with-signature)
        ((string-prefix-p (unibyte-string #xfe #xff) bytes) 'utf-16be-with-signature)
        ((string-prefix-p (unibyte-string #xef #xbb #xbf) bytes) 'utf-8-with-signature)
        (t (let ((sample (if (or final (zerop (length bytes))) bytes
                           (substring bytes 0 (ende-browse--utf8-end bytes)))))
             ;; ESC in e.g. an ANSI CSI is ordinary text, not an ISO-2022
             ;; designation.  Mask it only in the detection sample.
             (when (and (string-search "\e" sample)
                        (not (string-match-p "\e[()$*+,-./]" sample)))
               (setq sample (string-replace "\e" " " sample)))
             (detect-coding-string sample t)))))

(defun ende-browse--map-text (path size visit)
  "Pass decoded chunks of PATH (of SIZE bytes) to VISIT until it returns nil."
  (let* ((next (ende-browse--block-reader path size)) (block (funcall next))
         (coding (ende-browse--sample-coding (car block) (cdr block)))
         (type (coding-system-get coding :coding-type))
         (endian (coding-system-get coding :endian)) carry)
    (if (not (or (memq type '(undecided raw-text utf-8 utf-16 no-conversion))
                 (and (eq type 'charset)
                      (cl-every (lambda (set) (= (charset-dimension set) 1))
                                (coding-system-get coding :charset-list)))))
        (ende-browse--map-stateful coding block next visit)
      (while block
        (let* ((bytes (if carry (concat carry (car block)) (car block)))
               (cut (if (cdr block) (length bytes) (ende-browse--chunk-end bytes endian)))
               (text (decode-coding-string (substring bytes 0 cut) coding))
               (used last-coding-system-used) (eol (coding-system-eol-type used)))
          (setq carry (and (< cut (length bytes)) (substring bytes cut))
                ;; Consume a signature only at byte zero.
                coding (coding-system-change-eol-conversion
                        (cond ((eq type 'utf-8) 'utf-8)
                              (endian (if (eq endian 'little) 'utf-16le 'utf-16be))
                              (t (coding-system-base used)))
                        (and (integerp eol) eol))
                block (and (funcall visit text) (not (cdr block)) (funcall next))))))))

(defun ende-browse-insert-window (path size line offset chars &optional lines)
  "Insert up to CHARS plus one lookahead character from PATH of byte SIZE.
Start at one-based LINE and zero-based decoded character OFFSET within it.
When LINES is given, stop after that many lines plus one character."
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
                 (when (and lines (> lines 0))
                   (let ((j i) nl)
                     (while (and (> lines 0) (setq nl (string-search "\n" text j))
                                 (< nl (+ i take)))
                       (setq j (1+ nl)) (cl-decf lines))
                     (when (zerop lines)
                       (setq room (min room (1+ (- j i))) take (min take room)))))
                 (insert (substring-no-properties text i (+ i take)))
                 (cl-decf room take)))
             (> room 0))))
      (ende-browse--map-text path size #'accept)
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
