;;; ende-archive-query.el --- Read-only activity SQL -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Run in a batch worker or the activity-plot batch command.  The native
;; module owns the SQLite connection, authorizer and resource limits.
;;; Code:

(require 'cl-lib)
(require 'ende-recorder)

(declare-function ende-archive--query "ext:ende-archive" (main analytics sql params fast count))

(defun ende-archive-query--views (file)
  "Return [name definition] pairs for the simple views in shipped SQL FILE."
  (with-temp-buffer
    (let ((case-fold-search nil) (coding-system-for-read 'utf-8) views)
      (insert-file-contents (expand-file-name file ende-archive-directory))
      (while (re-search-forward "^CREATE VIEW \\([A-Za-z0-9_]+\\)[^;]*;" nil t)
        ;; sqlite_master omits the final semicolon.
        (push (vector (match-string 1) (buffer-substring (match-beginning 0) (1- (match-end 0)))) views))
      (vconcat (nreverse views)))))

(defun ende-archive-query--params (params)
  "Convert a JSON array PARAMS to scalar SQLite bindings."
  (unless (or (null params) (vectorp params))
    (user-error "SQL parameters must be a JSON array"))
  (vconcat (mapcar (lambda (value)
                     (pcase value
                       ((or 'nil :null) nil) ('t 1) (:false 0)
                       ((or (pred stringp) (pred numberp)) value)
                       (_ (user-error "SQL parameters must be scalar values"))))
                   params)))

(defconst ende-archive-query--token
  (rx (or (group (or (seq "--" (* not-newline))
                     (seq "/*" (*? anything) (or "*/" string-end))))
          (seq "'" (* (or "''" (not (any "'")))) "'")
          (group (or (seq "\"" (* (or "\"\"" (not (any "\"")))) "\"")
                     (seq "`" (* (or "``" (not (any "`")))) "`")
                     (seq "[" (* (not (any "]"))) "]")))
          (seq (any "$:@") (+ (any "a-zA-Z0-9_$:" nonascii)) (opt "(" (* (not (any ")"))) ")"))
          (+ (any "a-zA-Z0-9_$" nonascii))
          (not (any " \t\r\n\f"))))
  "SQL tokens for recognizing length calls.
Group 1 matches comments, group 2 quoted identifiers.")

(defun ende-archive-query--tokens ()
  "Return a vector of [word start end] tokens in the current SQL buffer."
  (goto-char (point-min))
  (let ((case-fold-search nil) tokens)
    (while (re-search-forward ende-archive-query--token nil t)
      (unless (match-beginning 1)
        (let ((word (downcase (match-string 0))))
          (when (match-beginning 2)
            (setq word (substring word 1 -1))
            ;; Changing a subquery's automatic column name can silently
            ;; turn a double-quoted reference into a string literal.
            (when (and (string-search "length" word) (string-search "bytes" word) (string-search "(" word))
              (setq word :derived-name)))
          (push (vector word (match-beginning 0) (match-end 0)) tokens))))
    (vconcat (nreverse tokens))))

(defun ende-archive-query--project-sizes (tokens)
  "Rewrite direct length calls in this buffer using SQL TOKENS.
Return the number of replacements or nil if the projection is unsuitable."
  (let ((n (length tokens)) (reads 0) edits)
    (cl-flet ((word (i) (when (< -1 i n) (aref (aref tokens i) 0)))
              (start (i) (aref (aref tokens i) 1))
              (end (i) (aref (aref tokens i) 2)))
      (catch 'fallback
        (unless (member (word 0) '("select" "with")) (throw 'fallback nil))
        (dotimes (i n)
          (pcase (word i)
            ;; A nested CTE can shadow the projection.  NATURAL and *
            ;; can read the original payload without naming it.
            ("with" (unless (zerop i) (throw 'fallback nil)))
            (:derived-name (unless (equal (word (1- i)) "as") (throw 'fallback nil)))
            ("natural" (throw 'fallback nil))
            ("*" (unless (and (equal (word (- i 2)) "count") (equal (word (1- i)) "("))
                   (throw 'fallback nil)))
            ("main"
             (when (and (member (word (1- i)) '("from" "join"))
                        (equal (word (1+ i)) ".") (equal (word (+ i 2)) "blobs"))
               (push (list (start i) (start (+ i 2)) "") edits)))
            ("bytes"
             (unless (equal (word (1- i)) "as")
               (let ((first (- i (if (equal (word (1- i)) ".") 4 2))))
                 (unless (and (equal (word first) "length") (equal (word (1+ first)) "(")
                              (equal (word (1+ i)) ")"))
                   (throw 'fallback nil))
                 ;; Unary + removes column affinity, like length().
                 (let ((qualifier (buffer-substring (start (+ first 2)) (start i))))
                   (push (list (start first) (end (1+ i)) (concat "(+" qualifier "[__ende_size])")) edits))
                 (cl-incf reads))))))
        (when (> reads 0)
          (pcase-dolist (`(,start ,end ,text) edits)
            (goto-char start)
            (delete-region start end)
            (insert text))
          (let ((view (concat "blobs AS " (when (version<= "3.35" (sqlite-version)) "NOT MATERIALIZED ")
                              "(SELECT hash,size AS [__ende_size] FROM main.manifests)")))
            (if (equal (word 0) "with")
                (progn (goto-char (end (if (equal (word 1) "recursive") 1 0))) (insert " " view ","))
              (goto-char (point-min))
              (insert "WITH " view " ")))
          reads)))))

(defun ende-archive-query--size-query (sql)
  "Return (FAST-SQL . READS) for a length-only scan of blobs, or nil.
SQLite must also resolve every candidate to main.blobs.bytes in the
original query before the module can use this alternative."
  (let ((case-fold-search t))
    (when (and (string-match-p "blobs" sql) (string-match-p "length" sql)
               (not (string-match-p "__ende_size" sql)))
      (with-temp-buffer
        (insert sql)
        (when-let* ((reads (ende-archive-query--project-sizes (ende-archive-query--tokens))))
          (cons (buffer-string) reads))))))

(defun ende-archive-query (file sql &optional params analytics)
  "Run one read-only SQL statement against FILE, binding vector PARAMS.
ANALYTICS, when non-nil, describes the private derived database to attach
with its :file, :application_id and :version.
Return the complete JSON result or signal an error; never return a prefix."
  (unless noninteractive (user-error "Run custom activity SQL in batch Emacs"))
  (when (> (length (encode-coding-string sql 'utf-8-unix t)) 32768)
    (user-error "SQL exceeds 32768 bytes"))
  (let* ((archive (ende-recorder-checked-file file))
         (version (ende-recorder--check-header archive))
         (views (vconcat (when (>= version 2) (ende-archive-query--views "ende-archive-storage.sql"))
                         (when (= version 3) (ende-archive-query--views "ende-archive-messages.sql"))))
         (main (vector archive ende-recorder--application-id version views))
         (attached (when analytics
                     (vector (ende-archive-readonly-uri (plist-get analytics :file))
                             (plist-get analytics :application_id) (plist-get analytics :version)
                             (ende-archive-query--views "ende-analytics.sql"))))
         (fast (when (>= version 2) (ende-archive-query--size-query sql))))
    (ende-archive-load-module 'ende-archive--query)
    (pcase-let* ((`[,columns ,rows] (ende-archive--query main attached sql (ende-archive-query--params params)
                                                         (car fast) (or (cdr fast) 0)))
                 (bytes (concat (json-serialize (list :columns columns :rows rows) :null-object nil) "\n")))
      (when (> (length bytes) 32768)
        (user-error "Result exceeds 32768 bytes; aggregate or narrow the query"))
      (decode-coding-string bytes 'utf-8-unix))))

(provide 'ende-archive-query)
;;; ende-archive-query.el ends here
