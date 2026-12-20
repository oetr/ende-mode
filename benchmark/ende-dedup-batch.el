;;; ende-dedup-batch.el --- Offline prompt benchmark operator -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Optional tiktoken lives in a single local process.  Its normal cache
;; loader can download missing ranks or replace invalid files; neither is
;; appropriate while measuring a private archive.

;;; Code:

(require 'ende-dedup-benchmark)

(defconst ende-dedup-batch--tokenizer
  "import hashlib, json, os, sys, tempfile
from pathlib import Path
try:
    import tiktoken, tiktoken.load
    from tiktoken_ext import openai_public
except ImportError:
    print('missing')
    sys.exit(1)

def cached(url, expected_hash=None):
    root = os.getenv('TIKTOKEN_CACHE_DIR', os.getenv('DATA_GYM_CACHE_DIR'))
    if root is None:
        root = os.path.join(tempfile.gettempdir(), 'data-gym-cache')
    if not root or not expected_hash:
        raise ValueError()
    data = (Path(root) / hashlib.sha1(url.encode()).hexdigest()).read_bytes()
    if hashlib.sha256(data).hexdigest() != expected_hash:
        raise ValueError()
    return data

tiktoken.load.read_file_cached = cached
try:
    enc = tiktoken.Encoding(**getattr(openai_public, sys.argv[1])())
except (OSError, ValueError, AttributeError):
    print('uncached')
    sys.exit(1)
print('ready')
for line in sys.stdin.buffer:
    print(len(enc.encode_ordinary(json.loads(line))))
")

(defun ende-dedup-batch--reply (process)
  "Read one short line from PROCESS without printing private diagnostics."
  (let ((deadline (+ (float-time) 30)))
    (while (and (not (string-suffix-p "\n" (buffer-string)))
                (< (buffer-size) 64) (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.1 nil t))
    (unless (and (< (buffer-size) 64) (string-suffix-p "\n" (buffer-string)))
      (user-error "Offline tokenizer stopped or timed out"))
    (prog1 (buffer-substring (point-min) (1- (point-max))) (erase-buffer))))

(defun ende-dedup-batch--with-counter (encoding action)
  "Call ACTION with a local string counter for ENCODING or nil for bytes."
  (if (not encoding) (funcall action nil)
    (unless (member encoding '("o200k_base" "cl100k_base"))
      (user-error "DEDUP_TOKENIZER must be o200k_base, cl100k_base or empty"))
    (with-temp-buffer
      (let* ((python (or (executable-find "python3") (user-error "Offline token counting needs Python 3")))
             (buffer (current-buffer))
             (proc (make-process :name "ende-dedup-count" :buffer buffer :connection-type 'pipe
                                 :coding 'binary :noquery t :sentinel #'ignore
                                 :command (list python "-I" "-B" "-u" "-c" ende-dedup-batch--tokenizer encoding))))
        (unwind-protect
            (pcase (ende-dedup-batch--reply proc)
              ("missing" (user-error "Offline token counting needs tiktoken in Python 3 isolated mode"))
              ("uncached" (user-error "No verified local tiktoken cache for %s" encoding))
              ("ready"
               (funcall action
                        (lambda (text)
                          (with-current-buffer buffer
                            (process-send-string proc (concat (json-serialize text) "\n"))
                            (let ((reply (ende-dedup-batch--reply proc)))
                              (unless (string-match-p "\\`[0-9]+\\'" reply)
                                (user-error "Invalid offline token count"))
                              (string-to-number reply))))))
              (_ (user-error "Failed to start offline tokenizer")))
          (delete-process proc))))))

(defun ende-dedup-batch--option (name &optional seconds)
  (when-let* ((value (getenv name)) ((not (string-empty-p value))))
    (cond ((not seconds) value)
          ((string-match-p "\\`[0-9]+\\'" value) (string-to-number value))
          (t (user-error "%s must be integer UTC epoch seconds" name)))))

(defun ende-dedup-batch--data ()
  (let ((from (ende-dedup-batch--option "DEDUP_FROM" t))
        (until (ende-dedup-batch--option "DEDUP_UNTIL" t))
        (directory (ende-dedup-batch--option "DEDUP_DIRECTORY"))
        (encoding (ende-dedup-batch--option "DEDUP_TOKENIZER")))
    (ende-dedup-batch--with-counter
     encoding (lambda (counter)
                (ende-dedup-benchmark-data (expand-file-name ende-dev-database-file user-emacs-directory)
                                           from until directory counter encoding)))))

(defun ende-dedup-benchmark-run ()
  "Print aggregate JSON for make benchmark-dedup, never message text.
DEDUP_FROM and DEDUP_UNTIL select [start,end) in UTC epoch seconds.
DEDUP_DIRECTORY matches the originating directory exactly.  Without these
filters replay all completed work.  For local tiktoken counts rather than
UTF-8 bytes set DEDUP_TOKENIZER to o200k_base or cl100k_base.  This needs
Python 3 with tiktoken and already cached ranks, and never fetches them."
  (let ((coding-system-for-write 'binary))
    (condition-case err
        (progn (princ (json-serialize (ende-dedup-batch--data) :null-object nil)) (terpri))
      (quit (message "Dedup benchmark interrupted") (kill-emacs 130))
      (user-error (message "%s" (error-message-string err)) (kill-emacs 1))
      (error (message "Dedup benchmark failed (%s); no report generated" (car err)) (kill-emacs 1)))))

(provide 'ende-dedup-batch)
;;; ende-dedup-batch.el ends here
