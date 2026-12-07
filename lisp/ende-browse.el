;;; ende-browse.el --- Bounded text windows on disk -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Read decoded text from regular files without retaining skipped lines or
;; materializing the rest of the file.  Callers own authorization and stat checks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-worker)

(defconst ende-browse--chunk-bytes 32768
  "Raw bytes per disk read.  A few trailing bytes can carry into the next read.")

(defconst ende-browse--non-scalar "[^\0-\uD7FF\uE000-\U0010FFFF]"
  "Match an Emacs raw byte, surrogate or other non-Unicode character.")

(defun ende-browse-unicode-text (text)
  "Return TEXT with one replacement scalar per non-Unicode character.
This preserves character positions while giving JSON a valid text value."
  (if (string-match-p ende-browse--non-scalar text)
      (replace-regexp-in-string ende-browse--non-scalar "�" text t t)
    text))

(defun ende-browse--utf8-end (bytes)
  "Return the end of BYTES before any incomplete trailing UTF-8 character."
  (let* ((end (length bytes)) (i (1- end)))
    (while (and (> i 0) (<= #x80 (aref bytes i) #xbf) (< (- end i) 4))
      (cl-decf i))
    (let* ((lead (aref bytes i))
           (width (cond ((<= #xc2 lead #xdf) 2) ((<= #xe0 lead #xef) 3)
                        ((<= #xf0 lead #xf4) 4) (t 1))))
      (if (< (- end i) width) i end))))

(defun ende-browse--utf16-end (bytes endian)
  "Return the end of complete UTF-16 characters in nonfinal BYTES of ENDIAN."
  (let ((end (* 2 (/ (length bytes) 2))))
    (if (zerop end) 0
      (let* ((a (aref bytes (- end 2))) (b (aref bytes (1- end)))
             (unit (if (eq endian 'little) (+ a (ash b 8)) (+ (ash a 8) b))))
        (if (<= #xd800 unit #xdbff) (- end 2) end)))))

(defun ende-browse-plain-bytes (path &optional beg end)
  "Read literal bytes BEG..END of an already checked, plain local PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; Do not re-enable a global content handler disabled in the caller.
    (let ((file-name-handler-alist nil))
      (insert-file-contents-literally path nil beg end))
    (buffer-string)))

(defun ende-browse--block-reader (path size)
  "Return a reader of successive (BYTES . FINAL) blocks of plain PATH of SIZE."
  (let ((pos 0))
    (lambda ()
      (let* ((end (min size (+ pos ende-browse--chunk-bytes)))
             (bytes (ende-browse-plain-bytes path pos end)))
        (cl-incf pos (length bytes))
        (unless (= pos end) (error "Source changed while reading"))
        (cons bytes (= pos size))))))

(defun ende-browse--map-stateful (coding block next visit)
  "Decode BLOCK and subsequent blocks from NEXT continuously with CODING.
Emacs process decoders retain shift/designation state across reads.  The
relay only echoes bytes; it never opens the file or collects its contents."
  (let ((destination (current-buffer)) (more t))
    (with-temp-buffer
      (let* ((default-directory exec-directory)
             (process-adaptive-read-buffering nil)
             (cat (executable-find "cat"))
             (wait (if cat 0.05 ende-worker--startup-timeout))
             ;; Without cat, the executing Emacs can echo each bounded
             ;; string using the existing worker printer and Lisp reader.
             (command (if cat (list cat)
                        (list (expand-file-name invocation-name invocation-directory)
                              "-Q" "--batch" "--eval"
                              (prin1-to-string
                               '(progn
                                  (set-binary-mode 'stdout t)
                                  (condition-case nil
                                      (while t (send-string-to-terminal
                                                (read (read-from-minibuffer "" nil nil nil t))))
                                    (end-of-file nil)))))))
             (process (make-process :name "ende-browse-decoder" :buffer (current-buffer)
                                    :command command :connection-type 'pipe :noquery t
                                    :coding (cons coding 'binary) :sentinel #'ignore)))
        (unwind-protect
            (while (and block more)
              (process-send-string process (if cat (car block) (ende-worker--print (car block))))
              (if (cdr block)
                  (progn (process-send-eof process)
                         (while (accept-process-output process nil nil t))
                         (unless (zerop (process-exit-status process))
                           (error "Browse decoder relay failed")))
                ;; Allow the fallback Emacs to start before fetching another
                ;; block.  A block of control bytes may emit no text.
                (when (zerop (buffer-size)) (accept-process-output process wait nil t))
                (setq wait 0.05)
                (while (accept-process-output process 0 nil t)))
              (let ((text (buffer-string)))
                (erase-buffer)
                (setq more (with-current-buffer destination (funcall visit text))))
              (setq block (and more (not (cdr block)) (funcall next))))
          (delete-process process))))))

(defun ende-browse-canonical-coding (coding)
  "Return CODING without host-specific aliases, retaining its EOL convention."
  (when (and coding (coding-system-p coding))
    (let ((name (car (coding-system-aliases coding))))
      ;; Redefining a base or subsidiary can leave a live, independent alias.
      ;; `coding-system-equal' can also accept distinct, equal-plist codings.
      (if (and name (memq coding (coding-system-aliases name))) name coding))))

(defun ende-browse-file-codings ()
  "Return the caller's filename rules with data-only coding hints.
Do not invoke detectors that may themselves open or inspect an entire file."
  (cl-loop for (regexp . value) in file-coding-system-alist
           for coding = (ende-browse-canonical-coding (if (consp value) (car value) value))
           when (and (stringp regexp) coding)
           collect (cons regexp coding)))

(defun ende-browse--conversion (coding)
  "Describe external conversions of CODING without sending any hook or table."
  (let ((post (coding-system-get coding :post-read-conversion)) (pre (coding-system-get coding :pre-write-conversion)))
    (cond ((or (eq (coding-system-get coding :coding-type) 'ccl)
               (coding-system-get coding :decode-translation-table) (coding-system-get coding :encode-translation-table))
           :unsupported)
          ((or post pre) (secure-hash 'sha256 (ende-worker--print (list post pre)))))))

(defun ende-browse--charset-fingerprint (charset)
  "Fingerprint the live maps of CHARSET, or return nil if not bounded.
Charset properties alone need not reflect loaded map files, changes to a
superset's components, or unification.  Only plain one- and two-byte maps
are checked.  CHARSET may be an alias, as in the stock KOI8-R coding."
  (let ((dimension (charset-dimension charset)) (props (charset-plist charset)))
    (when (memq dimension '(1 2))
      (let ((decode (make-vector (ash 1 (* 8 dimension)) nil)) (room #x10000) encode)
        (dotimes (code (length decode)) (aset decode code (decode-char charset code)))
        ;; The public digest can also encode.  Duplicate mappings need not
        ;; encode to the first code that decodes to a given character.
        (catch 'unbounded
          (map-charset-chars
           (lambda (range _)
             (when (< (cl-decf room (1+ (- (cdr range) (car range)))) 0) (throw 'unbounded nil))
             (push (cons (car range) (cl-loop for ch from (car range) to (cdr range) collect (encode-char ch charset)))
                   encode))
           charset)
          (secure-hash 'sha256 (ende-worker--print (list props decode encode))))))))

(defun ende-browse--charset-decoder-fingerprint (coding)
  "Fingerprint the octets and byte pairs decoded by plain Unix-EOL CODING.
The coding retains its own charset IDs and lead-byte widths, which can
outlive the declarations under those names.  Return nil for a wider lead."
  (let ((last-coding-system-used nil) (last-code-conversion-error nil)
        (rows (make-vector 256 nil)) (pairs (make-vector 256 nil)))
    (cl-flet ((decode (bytes)
                (setq last-code-conversion-error nil)
                ;; Keep raw Emacs character values and whether a suffix still
                ;; needs input; neither text properties nor a lossy UTF-8 hash.
                (let ((chars (vconcat (decode-coding-string bytes coding))))
                  (cons last-code-conversion-error chars))))
      (catch 'unbounded
        (dotimes (first 256)
          (let ((single (decode (unibyte-string first))))
            (aset rows first
                  (if (not (eq (car single) 'insufficient-source)) single
                    ;; A literal non-byte cannot be a trail.  A two-byte lead
                    ;; recovers the first octet and preserves that character;
                    ;; a decoder still looking for more input is not bounded here.
                    (unless (equal (cdr (decode (string (unibyte-char-to-multibyte first) #x10000)))
                                   (vconcat (cdr single) [#x10000]))
                      (throw 'unbounded nil))
                    (dotimes (trail 256) (aset pairs trail (decode (unibyte-string first trail))))
                    (cons single (secure-hash 'sha256 (ende-worker--print pairs)))))))
        (secure-hash 'sha256 (ende-worker--print rows))))))

(defun ende-browse--fingerprint (cache key function argument)
  "In request-local CACHE, memoize FUNCTION of ARGUMENT under KEY."
  (or (gethash key cache)
      (puthash key (or (ignore-errors (funcall function argument)) :unsupported) cache)))

(defun ende-browse--coding-definition (coding cache)
  "Describe CODING as data, or return nil if it cannot be verified.
Reuse live charset and decoder fingerprints in request-local CACHE."
  (let* ((base (coding-system-base coding)) (family (coding-system-eol-type base))
         (eol (coding-system-eol-type coding)) (conversion (ende-browse--conversion coding))
         (maps (when (eq (coding-system-get coding :coding-type) 'charset)
                 (cl-loop for set in (coding-system-get coding :charset-list)
                          collect (ende-browse--fingerprint cache set #'ende-browse--charset-fingerprint set)))))
    (when (and (not (memq :unsupported maps))
               (or (not (vectorp family))
                   (cl-loop for member across family for i from 0
                            always (and (eq (coding-system-base member) base) (eq (coding-system-eol-type member) i))))
               (eq (ende-browse-canonical-coding coding)
                   (ende-browse-canonical-coding (if (and (integerp eol) (vectorp family)) (aref family eol) base))))
      (when (and maps (not conversion))
        (let ((unix (coding-system-change-eol-conversion coding 0)))
          (push (if (and unix (not (ende-browse--conversion unix)))
                    (ende-browse--fingerprint cache (list unix) #'ende-browse--charset-decoder-fingerprint unix)
                  :unsupported) maps)))
      (unless (memq :unsupported maps)
        (list coding base family (and (integerp eol) eol) conversion maps
              (cl-loop for key in '(:coding-type :mnemonic :charset-list :ascii-compatible-p :for-unibyte
                                    :default-char :bom :endian :eol-type :flags :designation :prefer-utf-8
                                    :inhibit-null-byte-detection :inhibit-iso-escape-detection)
                       for value = (coding-system-get coding key) when value append (list key value)))))))

(defvar ende-browse--worker-settings nil
  "Decoder settings sent by the host for one browsing request.")

(defconst ende-browse--detection-variables
  '(inhibit-null-byte-detection inhibit-iso-escape-detection inhibit-eol-conversion)
  "Boolean settings affecting Emacs coding detection and conversion.")

(defun ende-browse--detection-values ()
  "Return the caller's effective values for `ende-browse--detection-variables'."
  (if ende-browse--worker-settings
      (or (plist-get ende-browse--worker-settings :detection)
          (error "Reload Ende to send host coding detection settings"))
    (list (and inhibit-null-byte-detection t) (and inhibit-iso-escape-detection t)
          ;; Emacs performs EOL conversion in its decoding buffer, not the caller's.
          (and (default-value 'inhibit-eol-conversion) t))))

(defun ende-browse--coding-priorities ()
  "Return (BASE . MEMBER) priorities; a nil MEMBER means its EOL is unknown."
  ;; `coding-system-priority-list' reports bases, and a Lisp binding of a
  ;; category variable need not reflect the installed detector.  Without a
  ;; newline the detector itself returns the installed EOL member.  These
  ;; tiny samples cover ASCII, legacy encodings, UTF-8/16 and ISO escapes;
  ;; absence from their candidate lists is *not* evidence for automatic EOL.
  (let ((inhibit-iso-escape-detection nil) observed)
    (dolist (bytes (list "x" (unibyte-string #x80) (unibyte-string #xc3 #xa9)
                         (unibyte-string #xef #xbb #xbf ?x) (unibyte-string #xfe #xff #x30 #x42)
                         (unibyte-string #xff #xfe #x42 #x30) "\e$B$\"\e(B"))
      (dolist (coding (detect-coding-string bytes))
        (push (cons (coding-system-base coding) (ende-browse-canonical-coding coding)) observed)))
    (mapcar (lambda (base) (or (assq base observed) (list base))) (coding-system-priority-list))))

(defun ende-browse-worker-bindings (&optional write-coding file-hint)
  "Capture decoder settings for a worker, including WRITE-CODING if needed.
FILE-HINT, if supplied, is the already selected coding for a single file.
Filename matching is host-only; no regexps, tables or handlers travel."
  (let* ((read (or file-hint (ende-browse-canonical-coding coding-system-for-read)))
         (hints (if read (list read) (mapcar #'cdr (ende-browse-file-codings))))
         (write (ende-browse-canonical-coding write-coding))
         (members (ende-browse--coding-priorities))
         (priorities (mapcar (lambda (entry) (or (cdr entry) (car entry))) members)) (cache (make-hash-table :test #'equal))
         ;; The sampler and block decoder can select these without a filename
         ;; hint, even when the host replaced their category in the priorities.
         (names (delq nil (delete-dups (append '(undecided no-conversion utf-8 utf-8-unix utf-8-with-signature
                                                 utf-16be-with-signature utf-16le-with-signature utf-16be-unix utf-16le-unix)
                                               (list write) hints priorities
                                               (mapcar #'coding-system-base priorities))))))
    (list (cons 'ende-browse--worker-settings
                (list :write write :priorities priorities :detection (ende-browse--detection-values)
                      :unchecked-eols (cl-loop for (base . member) in members unless member collect base)
                      :decoders (cl-loop for name in names for def = (ende-browse--coding-definition name cache)
                                         when def collect def))))))

(defvar ende-browse--filename-decider nil
  "Worker callback returning (CODING-OR-:handled . VISIT-STATE) for a path.")

(defun ende-browse-require-coding (coding &optional priority)
  "Verify worker CODING against the host, restoring a missing plain decoder.
For PRIORITY, an existing conversion-backed candidate may participate in
detection; it must not be used to return decoded content."
  (when (and coding (or ende-browse--worker-settings ende-browse--filename-decider))
    (unless (plist-member ende-browse--worker-settings :decoders)
      (error "Reload Ende to send host decoder descriptions to the browsing worker"))
    (cl-flet ((unsupported () (error "Unsupported host coding system in browsing worker: %s" coding)))
      (pcase (assq coding (plist-get ende-browse--worker-settings :decoders))
        ((and definition `(,_ ,base ,family ,_ ,conversion ,_ ,props))
         (when (and conversion (not (and priority (stringp conversion)))) (unsupported))
         (unless (memq coding (plist-get ende-browse--worker-settings :verified))
           ;; Defining a base also defines its EOL subsidiaries.  Never replace
           ;; an already checked decoder, even as a side effect of restoration.
           (when (and (not conversion) (not (coding-system-p coding)) (not (coding-system-p base))
                      (not (and (vectorp family) (cl-some #'coding-system-p family)))
                      (memq (plist-get props :coding-type) '(charset utf-8 utf-16 raw-text))
                      (not (consp (plist-get props :bom))))
             (ignore-errors (apply #'define-coding-system base "Host browsing coding." props)))
           (let ((cache (plist-get ende-browse--worker-settings :fingerprints)))
             (unless cache (setf (plist-get ende-browse--worker-settings :fingerprints) (setq cache (make-hash-table :test #'equal))))
             (unless (and (coding-system-p coding) (equal definition (ende-browse--coding-definition coding cache)))
               (unsupported)))
           (push coding (plist-get ende-browse--worker-settings :verified)))
         ;; A BOM-switching coding delegates to two named primitive codings.
         (when-let* ((bom (plist-get props :bom)) (_ (consp bom)))
           (dolist (target (list (car bom) (cdr bom)))
             (unless (and (coding-system-p target) (not (consp (coding-system-get target :bom)))) (unsupported))
             (ende-browse-require-coding target priority))))
        (_ (unsupported)))))
  coding)

(defun ende-browse--match-filename (path read-coding codings)
  "Classify PATH by the caller's content handlers, READ-CODING and CODINGS.
Only match the name; never invoke a handler or a coding detector."
  (if (find-file-name-handler path 'insert-file-contents) :handled
    (or read-coding (assoc-default path codings #'string-match-p) 'undecided)))

(defun ende-browse-capture-filename-context (function)
  "Wrap FUNCTION of one path with the current filename-matching settings.
The wrapped function runs in the buffer where it is invoked."
  (let* ((syntax (syntax-table)) (case-map (current-case-table)) (categories (category-table))
         (variables '(case-fold-search search-spaces-regexp char-script-table
                      word-combining-categories word-separating-categories
                      file-name-handler-alist inhibit-file-name-operation inhibit-file-name-handlers))
         (values (mapcar #'symbol-value variables)))
    (lambda (path)
      ;; Dynamic bindings at dispatch may already have unwound.  Keep the
      ;; actual host tables, including changes to the standard tables.
      (with-syntax-table syntax
        (with-case-table case-map
          (with-category-table categories
            (cl-progv variables values (funcall function path))))))))

(defun ende-browse-host-filename-decider ()
  "Capture the caller's matching context for asynchronous filename questions."
  (let ((read-coding (ende-browse-canonical-coding coding-system-for-read))
        (codings (ende-browse-file-codings)))
    (ende-browse-capture-filename-context
     (lambda (path) (ende-browse--match-filename path read-coding codings)))))

(defun ende-browse-plain-file-coding (path)
  "Reject a handled PATH, otherwise return its usable coding hint."
  (let ((decision (if ende-browse--filename-decider (car (funcall ende-browse--filename-decider path))
                    (ende-browse--match-filename path (ende-browse-canonical-coding coding-system-for-read)
                                                 (ende-browse-file-codings)))))
    (when (eq decision :handled) (error "Unsupported file content handler for %s" path))
    (ende-browse-require-coding decision)))

(cl-defmacro ende-browse-with-file-buffer ((coding path) &body body)
  "Check plain PATH and bind CODING before running BODY in a temporary buffer."
  (declare (indent 1) (debug ((symbolp form) body)))
  (let ((values (gensym "detection")))
    `(let ((,coding (ende-browse-plain-file-coding ,path)) (,values (ende-browse--detection-values)))
       (with-temp-buffer
         (cl-progv ende-browse--detection-variables ,values ,@body)))))

(defun ende-browse-call-with-worker-settings (function &rest arguments)
  "Call detecting FUNCTION with ARGUMENTS under the host's coding priorities."
  (if (not ende-browse--worker-settings) (apply function arguments)
    (let ((coding-system-for-write (ende-browse-require-coding (plist-get ende-browse--worker-settings :write)))
          (priorities (plist-get ende-browse--worker-settings :priorities)))
      (unless (plist-get ende-browse--worker-settings :verified-priorities)
        (dolist (c priorities) (ende-browse-require-coding c t))
        (setf (plist-get ende-browse--worker-settings :verified-priorities) t))
      (cl-progv ende-browse--detection-variables (ende-browse--detection-values)
        (with-coding-priority priorities (apply function arguments))))))

(defun ende-browse-check-detected-coding (coding &optional digest)
  "Verify the detected CODING's family, and its priority EOL for a DIGEST."
  (when ende-browse--worker-settings
    (let ((base (coding-system-base coding)))
      (ende-browse-require-coding base)
      ;; Browsing chooses newlines separately; the public digest must match
      ;; the deletion guard's `undecided' decode including EOL conversion.
      (when digest
        (unless (plist-member ende-browse--worker-settings :unchecked-eols)
          (error "Reload Ende to send verified coding priority EOLs"))
        (when (and (memq base (plist-get ende-browse--worker-settings :unchecked-eols))
                   (vectorp (coding-system-eol-type base)))
          (error "Cannot verify host EOL priority for %s" base)))))
  coding)

(defun ende-browse--sample-coding (bytes final hint)
  "Choose a character coding from HINT, a BOM or the first block BYTES.
FINAL means BYTES ends at EOF.  Ambiguous ASCII defaults to UTF-8."
  (cond ((string-prefix-p (unibyte-string #xff #xfe) bytes) (ende-browse-require-coding 'utf-16le-with-signature))
        ((string-prefix-p (unibyte-string #xfe #xff) bytes) (ende-browse-require-coding 'utf-16be-with-signature))
        ((string-prefix-p (unibyte-string #xef #xbb #xbf) bytes) (ende-browse-require-coding 'utf-8-with-signature))
        ((and hint (not (eq (coding-system-get hint :coding-type) 'undecided))) hint)
        (t (let ((sample (if (or final (zerop (length bytes))) bytes
                           (substring bytes 0 (ende-browse--utf8-end bytes)))))
             ;; Terminals also emit ESC ( B to reset to ASCII.  Only count
             ;; another designation if its final byte is in the sample.
             (when (and (string-search "\e" sample)
                        (not (string-match-p "\e[()$*+,-./][ -/]*[0-~]"
                                             (string-replace "\e(B" "\n" sample))))
               (setq sample (string-replace "\e" " " sample)))
             (let ((detected (ende-browse-check-detected-coding
                              (ende-browse-call-with-worker-settings #'detect-coding-string sample t))))
               (if (eq (coding-system-get detected :coding-type) 'undecided)
                   (ende-browse-require-coding 'utf-8) detected))))))

(defun ende-browse--sample-eol (text final)
  "Choose an EOL rule once from decoded TEXT; FINAL means it ends at EOF.
A mixed sample follows Unix rules.  Without any complete terminator, use
universal newlines rather than allowing a later block to change the rule."
  (when (and (not final) (string-suffix-p "\r" text)) (setq text (substring text 0 -1)))
  (cond ((string-search "\r\n" text)
         (if (string-match-p "[\r\n]" (string-replace "\r\n" "" text)) 0 1))
        ((string-search "\n" text) 0)
        ((string-search "\r" text) 2)
        (t 'universal)))

(defun ende-browse--map-blocks (coding block next visit)
  "Decode BLOCK and blocks from NEXT with fixed CODING, passing text to VISIT."
  (let* ((type (coding-system-get coding :coding-type)) (endian (coding-system-get coding :endian))
         ;; A signature is consumed only at byte zero.
         (rest-coding (cond ((cdr block) coding)
                            (endian (ende-browse-require-coding (if (eq endian 'little) 'utf-16le-unix 'utf-16be-unix)))
                            ((eq (coding-system-base coding) 'utf-8-with-signature) (ende-browse-require-coding 'utf-8-unix))
                            (t coding)))
         carry)
    (if (not (or (memq type '(raw-text utf-8 utf-16))
                 (and (eq type 'charset)
                      (cl-every (lambda (set) (= (charset-dimension set) 1))
                                (coding-system-get coding :charset-list)))))
        (ende-browse--map-stateful coding block next visit)
      (while block
        (let* ((bytes (if carry (concat carry (car block)) (car block)))
               (cut (cond ((cdr block) (length bytes))
                          (endian (ende-browse--utf16-end bytes endian))
                          ((eq type 'utf-8) (ende-browse--utf8-end bytes))
                          (t (length bytes))))
               (text (decode-coding-string (substring bytes 0 cut) coding)))
          (setq carry (and (< cut (length bytes)) (substring bytes cut))
                coding rest-coding
                block (and (funcall visit text) (not (cdr block)) (funcall next))))))))

(defun ende-browse--map-text (path size hint visit)
  "Decode checked PATH (SIZE bytes) with HINT, passing chunks to VISIT until nil.
Return non-nil if VISIT accepted every chunk."
  (let* ((next (ende-browse--block-reader path size)) (block (funcall next))
         (sample (ende-browse--sample-coding (car block) (cdr block) hint))
         (coding (or (coding-system-change-eol-conversion sample 0)
                     (error "Unsupported browsing coding without a Unix EOL variant: %s" sample)))
         (hint-eol (and hint (coding-system-eol-type hint)))
         (eol (if (integerp hint-eol) hint-eol
                (ende-browse--sample-eol (decode-coding-string (car block) coding) (cdr block))))
         pending (more t))
    (ende-browse--map-blocks
     coding block next
     (lambda (text)
       (when (memq eol '(1 universal))
         (when pending (setq text (concat "\r" text)))
         (setq pending (string-suffix-p "\r" text))
         (when pending (setq text (substring text 0 -1)))
         (setq text (string-replace "\r\n" "\n" text)))
       (when (memq eol '(2 universal)) (setq text (string-replace "\r" "\n" text)))
       (setq more (funcall visit text))))
    (if (and more pending)
        (funcall visit (if (eq eol 'universal) "\n" "\r"))
      more)))

(defun ende-browse-insert-window (path size coding line offset chars &optional lines)
  "Insert up to CHARS plus one lookahead from checked PATH, using CODING.
SIZE counts bytes on disk.
Start at one-based LINE and zero-based decoded character OFFSET within it.
When LINES is given, stop after that many lines plus one character."
  (let ((remaining-lines (1- line)) (remaining-offset offset) (room (1+ chars)))
    (cl-labels
        ((accept (text)
           (let ((i 0) (len (length text)))
             (while (and (> remaining-lines 0) (< i len))
               (if-let* ((nl (string-search "\n" text i)))
                   (setq i (1+ nl) remaining-lines (1- remaining-lines))
                 (setq i len)))
             (when (< i len)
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
      (ende-browse--map-text path size coding #'accept)
      (unless (zerop remaining-lines) (error "start_line %d is beyond the end of the source" line))
      (unless (zerop remaining-offset) (error "char_offset %d is beyond the end of line %d" offset line))
      (goto-char (point-min)))))

(defun ende-browse-insert-file (path size coding &optional stop-at-nul)
  "Insert browsing text of checked PATH of SIZE bytes with CODING.
With STOP-AT-NUL, stop before inserting a chunk containing a decoded NUL.
Return non-nil if the complete text was inserted.
Whole-file Emacs autodetection can revise a coding or EOL decision based
on later bytes.  Positions must use the same decoding as an early window."
  (ende-browse--map-text
   path size coding
   (lambda (text)
     (unless (and stop-at-nul (string-search "\0" text))
       (insert (ende-browse-unicode-text text))
       t))))

(defun ende-browse-count-lines (path size coding)
  "Count content lines in plain PATH of byte SIZE using browsing hint CODING.
A final LF makes the following position addressable, not a content line."
  (let ((lines 0) last)
    (ende-browse--map-text
     path size coding
     (lambda (text)
       (unless (string-empty-p text)
         (cl-incf lines (cl-count ?\n text))
         (setq last (aref text (1- (length text)))))
       t))
    (+ lines (if (or (null last) (= last ?\n)) 0 1))))

(provide 'ende-browse)

;;; ende-browse.el ends here
