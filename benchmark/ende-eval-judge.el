;;; ende-eval-judge.el --- Offline evidence replay for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Trusted host code.  The input is data, never a command to re-run.  The
;; planner supplies a prefiltered, immutable export.  Only paths in the
;; private proof key are opened; a tool record cannot nominate a host file.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ende-browse)

(define-error 'ende-eval-judge--invalid "Invalid evaluation data")

(defun ende-eval-judge--bad (code)
  (signal 'ende-eval-judge--invalid (list code)))

(defun ende-eval-judge--bool-p (value) (memq value '(t :false)))
(defun ende-eval-judge--id-p (id) (and (stringp id) (not (string-empty-p id))))
(defun ende-eval-judge--epoch-p (n) (and (numberp n) (<= 0 n) (< n 1.0e+INF)))
(defun ende-eval-judge--items-p (v) (and (vectorp v) (> (length v) 0)))
(defun ende-eval-judge--object-p (o)
  (let (seen)
    (and (proper-list-p o)
         (cl-every (lambda (p) (and (consp p) (symbolp (car p)) (not (memq (car p) seen))
                                    (push (car p) seen))) o))))

(cl-defstruct ende-eval-judge--source text bols)
(cl-defstruct ende-eval-judge--fact id proofs first sufficient)
(defvar ende-eval-judge--sources nil "Trial-local key path to decoded source index.")
(defvar ende-eval-judge--shown nil "Trial-local (path . line) to disjoint shown character intervals.")
(defvar ende-eval-judge--unplaced nil "Trial has a possible delivery that cannot be located in the source.")

(defun ende-eval-judge--root (root)
  (unless (and (stringp root) (string-prefix-p "/" root) (not (file-remote-p root)))
    (ende-eval-judge--bad "invalid-source"))
  (let ((file-name-handler-alist nil) (dir (directory-file-name root)))
    (unless (and (not (equal dir "/")) (equal dir (expand-file-name dir)) (equal dir (file-truename dir)) (file-directory-p dir))
      (ende-eval-judge--bad "invalid-source"))
    (file-name-as-directory dir)))

(defun ende-eval-judge--load (root path)
  (or (gethash path ende-eval-judge--sources)
      (let ((file-name-handler-alist nil))
        (unless (and (ende-eval-judge--id-p path) (not (file-name-absolute-p path))
                     (not (string-search "\0" path)) (not (member "" (split-string path "/"))))
          (ende-eval-judge--bad "invalid-source"))
        (let ((file (directory-file-name root)))
          (dolist (part (split-string path "/"))
            (when (member part '("." "..")) (ende-eval-judge--bad "invalid-source"))
            (setq file (concat (file-name-as-directory file) part))
            (when (file-symlink-p file) (ende-eval-judge--bad "invalid-source")))
          (unless (file-regular-p file) (ende-eval-judge--bad "invalid-source"))
          (ende-browse-with-file-buffer (coding file)
            (ende-browse-insert-file file (file-attribute-size (file-attributes file)) coding)
            (goto-char (point-min))
            (let (bols)
              (while (not (eobp))
                (push (1- (point)) bols)
                (forward-line 1))
              (puthash path (make-ende-eval-judge--source :text (buffer-string) :bols (vconcat (nreverse bols)))
                       ende-eval-judge--sources)))))))

(defun ende-eval-judge--line-p (src line)
  (and src (integerp line) (<= 1 line (length (ende-eval-judge--source-bols src)))))
(defun ende-eval-judge--bol (src line) (aref (ende-eval-judge--source-bols src) (1- line)))
(defun ende-eval-judge--eol (src line)
  (let ((bols (ende-eval-judge--source-bols src)) (text (ende-eval-judge--source-text src)))
    (if (< line (length bols)) (1- (aref bols line))
      (- (length text) (if (string-suffix-p "\n" text) 1 0)))))

(defun ende-eval-judge--atoms (root span)
  "Compile SPAN into ((PATH . LINE) LO HI) atoms in decoded characters."
  (let* ((path (alist-get 'path span)) (src (ende-eval-judge--load root path))
         (start (alist-get 'start span)) (end (alist-get 'end span)) result)
    (unless (and (ende-eval-judge--line-p src start) (ende-eval-judge--line-p src end) (<= start end))
      (ende-eval-judge--bad "invalid-key"))
    (cl-loop for line from start to end
             for width = (- (ende-eval-judge--eol src line) (ende-eval-judge--bol src line))
             for lo = (if (= line start) (alist-get 'start_char span 0) 0)
             for hi = (if (= line end) (alist-get 'end_char span width) width) do
             (unless (and (natnump lo) (natnump hi) (<= lo hi width)) (ende-eval-judge--bad "invalid-key"))
             (when (< lo hi)
               (push (list (cons path line) lo hi) result)))
    (or (nreverse result) (ende-eval-judge--bad "invalid-key"))))

(defun ende-eval-judge--prepare (task root)
  (let ((rows (alist-get 'facts task)) ids)
    (unless (ende-eval-judge--items-p rows) (ende-eval-judge--bad "invalid-key"))
    (cl-loop for row across rows for id = (alist-get 'id row) for proofs = (alist-get 'proofs row) do
             (unless (and (ende-eval-judge--id-p id) (not (member id ids)) (ende-eval-judge--items-p proofs))
               (ende-eval-judge--bad "invalid-key"))
             (push id ids)
             collect (make-ende-eval-judge--fact
                      :id id :proofs (cl-loop for proof across proofs do
                                              (unless (ende-eval-judge--items-p proof) (ende-eval-judge--bad "invalid-key"))
                                              collect (cl-mapcan (apply-partially #'ende-eval-judge--atoms root) (append proof nil)))))))

(defun ende-eval-judge--show (path line lo hi)
  "Union verified [LO,HI) on LINE of PATH with earlier deliveries."
  (when (< lo hi)
    (let* ((key (cons path line)) (rest (gethash key ende-eval-judge--shown)) before)
      (while (and rest (< (cdar rest) lo)) (push (pop rest) before))
      (while (and rest (<= (caar rest) hi))
        (setq lo (min lo (caar rest)) hi (max hi (cdr (pop rest)))))
      (puthash key (nconc (nreverse before) (cons (cons lo hi) rest)) ende-eval-judge--shown))))

(defun ende-eval-judge--shown-p (atom &optional partial)
  (pcase-let ((`(,key ,lo ,hi) atom))
    (cl-some (lambda (r) (if partial (and (< (car r) hi) (< lo (cdr r)))
                           (and (<= (car r) lo) (<= hi (cdr r)))))
             (gethash key ende-eval-judge--shown))))

(defun ende-eval-judge--observe (src path line offset text)
  "Verify the entire TEXT at LINE/OFFSET before observing any of it."
  (when (and (ende-eval-judge--line-p src line) (natnump offset) (stringp text))
    (let* ((source (ende-eval-judge--source-text src)) (bol (ende-eval-judge--bol src line))
           (pos (+ bol offset)) (stop (+ pos (length text))))
      (when (and (<= pos (ende-eval-judge--eol src line)) (<= stop (length source))
                 (eq t (compare-strings text nil nil source pos stop)))
        (while (< pos stop)
          (let ((end (min stop (ende-eval-judge--eol src line))))
            (ende-eval-judge--show path line (- pos bol) (- end bol))
            (setq pos (1+ end) bol pos line (1+ line))))
        t))))

(defun ende-eval-judge--window (n) (if (memq n '(nil :null)) 0 n))

(defun ende-eval-judge--search-hit (src path hit before after)
  (let ((line (alist-get 'line hit)) (text (alist-get 'match hit)) (partial (eq (alist-get 'partial_line hit) t)))
    (when (and (ende-eval-judge--line-p src line) (stringp text) (not (string-search "\n" text)))
      (let* ((offset (if partial (alist-get 'snippet_offset hit) 0)) (match-pos (alist-get 'char_offset hit))
             (width (- (ende-eval-judge--eol src line) (ende-eval-judge--bol src line))))
        ;; char_offset locates the match, NOT the beginning of its displayed line.
        (when (and (natnump offset) (natnump match-pos) (<= offset match-pos (+ offset (length text)) width)
                   (or partial (= width (length text))) (ende-eval-judge--observe src path line offset text))
          (let ((context (alist-get 'context hit)))
            (when (and (stringp context) (not (eq (alist-get 'context_truncated hit) t))
                       (natnump before) (natnump after) (> (+ before after) 0))
              (let* ((first (max 1 (- line before))) (last (+ line after))
                     (end (if (ende-eval-judge--line-p src last) (ende-eval-judge--eol src last)
                            (length (ende-eval-judge--source-text src)))))
                (when (= (length context) (- end (ende-eval-judge--bol src first)))
                  (ende-eval-judge--observe src path first 0 context))))))))))

(defun ende-eval-judge--native (name args reply)
  ;; An unsuccessful, truncated or unrecognizable native envelope proves nothing.
  (let* ((wire (ignore-errors (json-parse-string reply :object-type 'alist))) (r (alist-get 'result wire)))
    (when (and (eq (alist-get 'ok wire) t) (equal (alist-get 'tool wire) name))
      (if (equal name "read_file")
          (let ((path (alist-get 'path r)))
            (when (equal (alist-get 'source_kind r) "file")
              (ende-eval-judge--observe (gethash path ende-eval-judge--sources) path (alist-get 'start_line r)
                                        (alist-get 'char_offset r) (alist-get 'content r))))
        (when (vectorp (alist-get 'files r))
          (cl-loop for f across (alist-get 'files r) for path = (alist-get 'path f)
                   for src = (gethash path ende-eval-judge--sources)
                   when (and src (equal (alist-get 'source_kind f) "file") (vectorp (alist-get 'matches f))) do
                   (cl-loop for hit across (alist-get 'matches f) do
                            (ende-eval-judge--search-hit src path hit (ende-eval-judge--window (alist-get 'context_before args))
                                                         (ende-eval-judge--window (alist-get 'context_after args))))))))))

(defconst ende-eval-judge--escapes '(("%25" . "%") ("%3A" . ":") ("%0D" . "\r") ("%0A" . "\n")))

(defun ende-eval-judge--record (row)
  "Observe one exact ROW, returning nil for unplaceable output."
  (when (string-match (rx string-start (group (+ (not (any ":\r\n")))) ":" (group (in "1-9") (repeat 0 8 digit)) ":") row)
    (let* ((encoded (match-string 1 row)) (line (string-to-number (match-string 2 row))) (text (substring row (match-end 0)))
           (path (catch 'invalid
                   (replace-regexp-in-string "%.?.?" (lambda (s) (or (cdr (assoc s ende-eval-judge--escapes))
                                                                     (throw 'invalid nil))) encoded t t)))
           (src (gethash path ende-eval-judge--sources)))
      (and path (or (not src) ; An explicit attribution outside every key cannot establish a fact.
                    (and (ende-eval-judge--line-p src line)
                         (= (length text) (- (ende-eval-judge--eol src line) (ende-eval-judge--bol src line)))
                         (ende-eval-judge--observe src path line 0 text)))))))

(defun ende-eval-judge--records (reply arbitrary)
  (let ((pos 0) lf (case-fold-search nil))
    (while (setq lf (string-search "\n" reply pos))
      (let ((row (substring reply pos lf)))
        (unless (or (string-empty-p row) (ende-eval-judge--record row) (not arbitrary))
          (setq ende-eval-judge--unplaced t)))
      (setq pos (1+ lf)))
    ;; Bash capture can cut even the last character of a line.
    (when (and arbitrary (< pos (length reply))) (setq ende-eval-judge--unplaced t))))

(defun ende-eval-judge--ingest (event)
  (let ((reply (alist-get 'reply event)) (name (alist-get 'name event)))
    (pcase name
      ((or "rg" "line_read" "bash") (ende-eval-judge--records reply (equal name "bash")))
      ((or "read_file" "search_project") (ende-eval-judge--native name (alist-get 'args event) reply)))))

(defun ende-eval-judge--times (facts at)
  (dolist (f facts)
    (unless (ende-eval-judge--fact-sufficient f)
      (dolist (proof (ende-eval-judge--fact-proofs f))
        (when (and (not (ende-eval-judge--fact-first f)) (cl-some (lambda (a) (ende-eval-judge--shown-p a t)) proof))
          (setf (ende-eval-judge--fact-first f) at))
        (when (cl-every #'ende-eval-judge--shown-p proof) (setf (ende-eval-judge--fact-sufficient f) at))))))

(defun ende-eval-judge--replay (trace facts answered)
  (let* ((events (alist-get 'events trace)) (start (alist-get 'started trace)) (finish (alist-get 'finished trace))
         (answer (alist-get 'answer trace)) (tools (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal))
         (clock (if (numberp start) start 0)) attempted)
    (unless (and (vectorp events) (or (eq start :null) (ende-eval-judge--epoch-p start))
                 (ende-eval-judge--epoch-p finish) (<= clock finish)
                 (if answered (and (stringp answer) (not (string-blank-p answer)))
                   (or (eq answer :null) (stringp answer))))
      (ende-eval-judge--bad "invalid-trace"))
    (cl-loop for event across events do
             (unless (ende-eval-judge--object-p event) (ende-eval-judge--bad "invalid-event"))
             (pcase (alist-get 'type event)
               ("tool"
                (let ((id (alist-get 'id event)) (reply (alist-get 'reply event)))
                  (unless (and (ende-eval-judge--id-p id) (ende-eval-judge--id-p (alist-get 'name event))
                               (assq 'args event) (stringp reply)) (ende-eval-judge--bad "invalid-tool"))
                  (when (gethash id tools) (ende-eval-judge--bad "duplicate-tool-id"))
                  (puthash id (cons (secure-hash 'sha256 (encode-coding-string reply 'utf-8-unix)) event) tools)))
               ("request"
                (let ((did (alist-get 'attempted event)) (beg (alist-get 'started event)) (at (alist-get 'sent_at event))
                      (known (alist-get 'delivery_known event)) (delivery (alist-get 'delivered event)) ids new)
                  (unless (and (ende-eval-judge--bool-p did) (ende-eval-judge--bool-p known) (vectorp delivery)
                               (or (eq known t) (zerop (length delivery))) (or (not (eq known t)) (and (eq did t) (numberp at))))
                    (ende-eval-judge--bad "invalid-delivery"))
                  (unless (and (ende-eval-judge--epoch-p beg) (<= clock beg finish)
                               (or (eq at :null) (and (eq did t) (ende-eval-judge--epoch-p at) (<= beg at finish))))
                    (ende-eval-judge--bad "invalid-timeline"))
                  (setq clock (if (numberp at) at beg) attempted (or attempted (eq did t)))
                  (when (and (eq did t) (eq known :false) (> (hash-table-count tools) (hash-table-count seen)))
                    (setq ende-eval-judge--unplaced t))
                  (cl-loop for row across delivery for id = (alist-get 'id row) for tool = (gethash id tools) do
                           (unless (and (ende-eval-judge--object-p row) tool (equal (car tool) (alist-get 'sha256 row)))
                             (ende-eval-judge--bad "delivery-mismatch"))
                           (when (member id ids) (ende-eval-judge--bad "duplicate-delivery-id"))
                           (push id ids)
                           ;; A later request normally resends conversation history.
                           ;; Validate those digests too, but do not reset first times.
                           (unless (gethash id seen)
                             (puthash id t seen)
                             (ende-eval-judge--ingest (cdr tool)) (setq new t)))
                  (when new (ende-eval-judge--times facts at))))
               (_ (ende-eval-judge--bad "invalid-event"))))
    (when (and answered (not attempted)) (ende-eval-judge--bad "missing-request"))))

(defun ende-eval-judge--citation-in-answer-p (answer path start end)
  (let* ((case-fold-search nil) (from (number-to-string start))
         (range (if (= start end) (concat from "\\(?:[-–]" from "\\)?") (format "%d[-–]%d" start end))))
    (string-match-p (concat "\\(?:\\`\\|[[:space:]([{<`'\"]\\)" (regexp-quote path) ":" range
                            "\\(?:\\'\\|[][:space:])}>`'\",;!?]\\|\\.\\(?:[[:space:]]\\|\\'\\)\\)") answer)))

(defun ende-eval-judge--cites-atom-p (citation atom)
  (let ((key (car atom)))
    (and (equal (car key) (alist-get 'path citation))
         (<= (alist-get 'start citation) (cdr key) (alist-get 'end citation)))))

(defun ende-eval-judge--citations (citations proofs answer)
  "Return a fixed diagnostic or nil for a sufficient set of CITATIONS."
  (catch 'failure
    (cl-loop for c across citations for path = (alist-get 'path c) for src = (gethash path ende-eval-judge--sources)
             for start = (alist-get 'start c) for end = (alist-get 'end c) do
             (unless (and (ende-eval-judge--object-p c) (ende-eval-judge--line-p src start) (ende-eval-judge--line-p src end) (<= start end))
               (throw 'failure "invalid-citation"))
             (unless (ende-eval-judge--citation-in-answer-p answer path start end) (throw 'failure "citation-not-in-answer"))
             (unless (cl-some (lambda (proof)
                                (cl-some (lambda (a) (and (ende-eval-judge--cites-atom-p c a) (ende-eval-judge--shown-p a))) proof)) proofs)
               (throw 'failure "citation-without-evidence")))
    (unless (cl-some (lambda (proof)
                       (cl-every (lambda (a) (and (ende-eval-judge--shown-p a)
                                                  (cl-some (lambda (c) (ende-eval-judge--cites-atom-p c a)) citations))) proof)) proofs)
      "insufficient-cited-evidence")))

(defun ende-eval-judge--review (review facts answer)
  (let ((rows (alist-get 'facts review)) (contradiction (alist-get 'contradiction review)) ids failure)
    (unless (and (ende-eval-judge--object-p review) (ende-eval-judge--bool-p contradiction)
                 (vectorp rows) (= (length rows) (length facts))) (ende-eval-judge--bad "invalid-review"))
    (cl-loop for row across rows for id = (alist-get 'id row)
             for f = (cl-find id facts :key #'ende-eval-judge--fact-id :test #'equal)
             for correct = (alist-get 'correct row) for entailed = (alist-get 'entailed row) for citations = (alist-get 'citations row) do
             (unless (and (ende-eval-judge--object-p row) f (not (member id ids)) (ende-eval-judge--bool-p correct)
                          (ende-eval-judge--bool-p entailed) (vectorp citations)) (ende-eval-judge--bad "invalid-review"))
             (push id ids)
             (setq failure (or failure (cond ((eq correct :false) "incorrect-fact") ((eq entailed :false) "not-entailed")
                                            (t (ende-eval-judge--citations citations (ende-eval-judge--fact-proofs f) answer))))))
    (or (and (eq contradiction t) "contradiction") failure)))

(defun ende-eval-judge-review-template (task)
  "Return an unfilled JSON review for TASK.  Null decisions are not votes.
Give the blinded human the prompt, claims, answer and cited source, but
not trial settings or retrieval timings.  Have the solver cite path:line
or path:start-end.  Record each fact's actual answer citations; entailed
means that those citations support that claim as used in the answer."
  (copy-tree `((contradiction . :null)
               (facts . ,(vconcat (cl-loop for f across (alist-get 'facts task) collect
                                           `((id . ,(alist-get 'id f)) (correct . :null) (entailed . :null) (citations . [])))))) t))

(defun ende-eval-judge--result (status diagnosis facts valid)
  (let (first enough)
    `((status . ,status) (diagnosis . ,(or diagnosis :null))
      (facts . ,(vconcat (cl-loop for f in facts for a = (and valid (ende-eval-judge--fact-first f))
                                  for b = (and valid (ende-eval-judge--fact-sufficient f)) do
                                  (when a (setq first (if first (min a first) a))) (when b (push b enough))
                                  collect `((id . ,(ende-eval-judge--fact-id f))
                                            (coverage . ,(cond ((not valid) "unknown") (b "sufficient") (a "partial")
                                                               (ende-eval-judge--unplaced "unknown") (t "none")))
                                            (first_evidence_at . ,(or a :null)) (sufficient_at . ,(or b :null))))))
      (first_evidence_at . ,(or first :null))
      (sufficient_at . ,(if (and enough (= (length facts) (length enough))) (apply #'max enough) :null)))))

(defun ende-eval-judge-trial (task trace root &optional review)
  "Replay one TASK and TRACE against immutable eligible source ROOT offline.
TASK facts have id, claim and proofs: a vector of alternative vectors of
conjunctive {path,start,end} spans (inclusive content lines).  Optional
start_char/end_char bound the first/last line in 0-based, half-open decoded
characters.  Across sends we union only the exact visible characters.

TRACE has status, started/finished epoch seconds, answer and ordered events.
A :null start omits the trial-time lower bound, not verified send times.
Tool events have id,name,args,reply.  Only a later attempted request's
known physical sent_at with the exact id/UTF-8 SHA-256 credits a reply.
Result times are absolute epochs: first overlap with a key, then full
coverage of one alternative per fact, as verified in the trace.  Unknown
times are :null.  Broken traces have unknown coverage.  Unplaceable Bash
output and unknown sends are not evidence of absence.

REVIEW is blinded human data, never a model call: {contradiction,facts},
with one {id,correct,entailed,citations:[{path,start,end}]} per fact.
Decisions are JSON booleans.  Every reviewed citation must occur in the
answer and contain delivered evidence for its fact.  Together they must
cover one whole delivered proof.  Surrounding lines do not substitute for
missing proof.  Without REVIEW an answered trial remains pending-review;
non-answer outcome codes are preserved.  Diagnosis never echoes payloads."
  (let* ((raw (and (ende-eval-judge--object-p trace) (alist-get 'status trace)))
         (case-fold-search nil)
         (status (and (stringp raw) (string-match-p "\\`[a-z][a-z0-9_-]\\{0,63\\}\\'" raw)
                      (not (member raw '("grounded-pass" "grounded-fail" "pending-review"))) raw))
         (answered (equal status "answered")) (ende-eval-judge--sources (make-hash-table :test #'equal))
         (ende-eval-judge--shown (make-hash-table :test #'equal)) (ende-eval-judge--unplaced nil) facts valid diagnosis)
    (condition-case err
        (progn
          (setq facts (ende-eval-judge--prepare task (ende-eval-judge--root root)))
          (unless status (ende-eval-judge--bad "missing-trace"))
          (ende-eval-judge--replay trace facts answered)
          (setq valid t)
          (cond ((not answered) (setq diagnosis "trial-not-answered"))
                ((null review) (setq status "pending-review" diagnosis "awaiting-review"))
                (t (setq diagnosis (ende-eval-judge--review review facts (alist-get 'answer trace))
                         status (if diagnosis "grounded-fail" "grounded-pass")))))
      (error
       (setq diagnosis (if (eq (car err) 'ende-eval-judge--invalid) (cadr err) (if valid "invalid-review" "invalid-trace"))
             status (cond ((and status (not answered)) status) (valid "pending-review") (t "incomplete")))))
    (ende-eval-judge--result status diagnosis facts valid)))

(provide 'ende-eval-judge)
;;; ende-eval-judge.el ends here
