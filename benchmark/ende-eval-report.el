;;; ende-eval-report.el --- Blind review and offline evaluation reports -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Host only.  The caller owns persistence and the immutable source export.
;; Load one private trace at a time; neither a packet nor a scorecard needs
;; the tool transcript after that trial.  All public inputs/outputs use JSON
;; alists, vectors, t, :false and :null.  No provider or pricing service.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ende-eval-judge)

(defun ende-eval-report--shape (object required &optional optional)
  (unless (and (ende-eval-judge--object-p object)
               (cl-every (lambda (k) (assq k object)) required)
               (cl-every (lambda (p) (or (memq (car p) required) (memq (car p) optional))) object))
    (error "Unexpected evaluation object properties (required %s, optional %s)" required optional)))

(defun ende-eval-report--select (object keys)
  (cl-loop for key in keys for entry = (assq key object) when entry collect (cons key (cdr entry))))

(defun ende-eval-report--equal (a b)
  "Compare decoded JSON, ignoring object member order, not duplicate keys."
  (cond ((vectorp a) (and (vectorp b) (= (length a) (length b)) (cl-every #'ende-eval-report--equal a b)))
        ((listp a) (and (ende-eval-judge--object-p b) (= (length a) (length b))
                        (cl-every (lambda (p) (when-let* ((q (assq (car p) b)))
                                                (ende-eval-report--equal (cdr p) (cdr q)))) a)))
        (t (equal a b))))

(defun ende-eval-report--each (manifest tasks load-trace fn)
  (let ((ids (make-hash-table :test #'equal)) (keys (make-hash-table :test #'equal))
        (schedule (alist-get 'schedule manifest)) (salt (alist-get 'review_salt manifest))
        (rubric (alist-get 'rubric_sha256 manifest)))
    (unless (and (ende-eval-judge--id-p salt) (ende-eval-judge--id-p rubric) (vectorp schedule) (vectorp tasks))
      (error "Expected frozen rubric, private review salt, task and schedule arrays"))
    (cl-loop for task across tasks for id = (alist-get 'id task) do
             (unless (and (ende-eval-judge--id-p id) (not (gethash id keys))) (error "Invalid or repeated task ID"))
             (puthash id task keys))
    (cl-loop for row across schedule for id = (alist-get 'id row) for task = (gethash (alist-get 'task row) keys) do
             (unless (and (ende-eval-judge--id-p id) (not (gethash id ids)) task
                          (equal (alist-get 'family task) (alist-get 'family row)))
               (error "Invalid or repeated trial ID, unknown task or inconsistent family"))
             (puthash id t ids)
             (funcall fn row task (funcall load-trace id)))))

(defconst ende-eval-report--trial-fields '(id block task family profile workflow repeat position))

(defun ende-eval-report--id (manifest row answer)
  (secure-hash 'sha256 (encode-coding-string
                        (json-serialize (vector "ende-review-v1" (alist-get 'review_salt manifest)
                                                (cl-map 'vector (lambda (k) (alist-get k row)) ende-eval-report--trial-fields)
                                                answer (alist-get 'rubric_sha256 manifest))) 'utf-8-unix)))

(defun ende-eval-report--proofs (fact)
  (cl-map 'vector (lambda (proof)
                    (cl-map 'vector (lambda (span) (ende-eval-report--select span '(path start end start_char end_char))) proof))
          (alist-get 'proofs fact)))

(defun ende-eval-report--answered (trace)
  (let ((answer (alist-get 'answer trace)))
    (and (equal (alist-get 'status trace) "answered") (stringp answer) (not (string-blank-p answer)) answer)))

(defun ende-eval-report-packet (manifest tasks load-trace)
  "Build a blind {version:1,items:[...]} packet from frozen MANIFEST and TASKS.
LOAD-TRACE takes a scheduled trial ID and returns its trace, or nil.  Only
answered trials have items.  Their salted IDs bind trial, answer and rubric;
the order is by opaque ID, not execution order.  Prompt and answer are
verbatim; no attempt is made to redact self-identification in their text.
Only contradiction, correct, entailed and citations are reviewer inputs.
Proof alternatives are source references, NOT records of observed evidence."
  (let (items)
    (ende-eval-report--each
     manifest tasks load-trace
     (lambda (row task trace)
       (when-let* ((answer (ende-eval-report--answered trace)))
         (let ((review (ende-eval-judge-review-template task)))
           (setf (alist-get 'facts review)
                 (cl-map 'vector (lambda (fact target)
                                   (append target `((claim . ,(alist-get 'claim fact)) (proofs . ,(ende-eval-report--proofs fact)))))
                         (alist-get 'facts task) (alist-get 'facts review)))
           (push `((id . ,(ende-eval-report--id manifest row answer))
                   (prompt . ,(alist-get 'prompt task)) (answer . ,answer) ,@review) items)))))
    `((version . 1) (items . ,(vconcat (sort items (lambda (a b) (string< (alist-get 'id a) (alist-get 'id b)))))))))

(defun ende-eval-report--reviews (packet)
  (let ((index (make-hash-table :test #'equal)))
    (when packet
      (ende-eval-report--shape packet '(version items))
      (unless (and (eql (alist-get 'version packet) 1) (vectorp (alist-get 'items packet))) (error "Invalid review packet"))
      (cl-loop for row across (alist-get 'items packet) for id = (alist-get 'id row) do
               (ende-eval-report--shape row '(id prompt answer facts) '(contradiction))
               (unless (and (ende-eval-judge--id-p id) (not (gethash id index))) (error "Invalid or duplicate review ID"))
               (puthash id row index)))
    index))

(defun ende-eval-report--decision (value)
  (cond ((memq value '(t :false)) value) ((eq value :null) nil) (t (error "Expected a review boolean or null"))))

(defun ende-eval-report--review (row task answer)
  (let* ((contradiction (ende-eval-report--decision (alist-get 'contradiction row :null)))
         (rows (alist-get 'facts row)) (facts (alist-get 'facts task)) (complete contradiction) ids votes)
    (unless (and (equal answer (alist-get 'answer row)) (equal (alist-get 'prompt task) (alist-get 'prompt row))
                 (vectorp rows) (= (length rows) (length facts))) (error "Stale or edited blind review item"))
    (cl-loop for r across rows for id = (alist-get 'id r)
             for fact = (cl-find id facts :key (lambda (f) (alist-get 'id f)) :test #'equal) do
             (ende-eval-report--shape r '(id claim proofs) '(correct entailed citations))
             (unless (and fact (not (member id ids)) (equal (alist-get 'claim r) (alist-get 'claim fact))
                          (ende-eval-report--equal (ende-eval-report--proofs fact) (alist-get 'proofs r)))
               (error "Duplicate, unknown or edited review fact"))
             (push id ids)
             (let ((correct (ende-eval-report--decision (alist-get 'correct r :null)))
                   (entailed (ende-eval-report--decision (alist-get 'entailed r :null)))
                   (citations (alist-get 'citations r :null)))
               (unless (or (vectorp citations) (eq citations :null)) (error "Expected an array of review citations"))
               (when (vectorp citations)
                 (cl-loop for c across citations do
                          (ende-eval-report--shape c '(path start end))
                          (unless (and (stringp (alist-get 'path c)) (integerp (alist-get 'start c)) (integerp (alist-get 'end c)))
                            (error "Malformed review citation"))))
               (unless (and correct entailed (vectorp citations)) (setq complete nil))
               (push `((id . ,id) (correct . ,correct) (entailed . ,entailed) (citations . ,citations)) votes)))
    (when complete `((contradiction . ,contradiction) (facts . ,(vconcat (nreverse votes)))))))

(defconst ende-eval-report--usage '(input output cached cache_write total))

(defun ende-eval-report--fields (keys value)
  (mapcar (lambda (k) (cons k value)) keys))

(defun ende-eval-report--add (a b)
  (if (and (numberp a) (numberp b)) (+ a b) :null))

(defun ende-eval-report--prices (prices config)
  (let ((index (make-hash-table :test #'equal)) (profiles (mapcar (lambda (p) (alist-get 'id p)) (alist-get 'profiles config))))
    (unless (or (memq prices '(nil :null)) (vectorp prices)) (error "Prices must be a frozen array or null"))
    (when (vectorp prices)
      (cl-loop for p across prices for id = (alist-get 'profile p) for date = (alist-get 'date p)
               for policy = (alist-get 'cache_policy p) for rates = (alist-get 'usd_per_million p) do
               (ende-eval-report--shape p '(profile date cache_policy usd_per_million))
               (unless (and (member id profiles) (not (gethash id index)) (stringp date)
                            (string-match-p (rx string-start (= 4 digit) "-" (= 2 digit) "-" (= 2 digit) string-end) date)
                            (equal date (ignore-errors (format-time-string "%F" (date-to-time (concat date "T00:00:00Z")) t)))
                            (member policy '("flat" "included" "additional"))) (error "Invalid dated profile price or cache policy"))
               (ende-eval-report--shape rates (if (equal policy "flat") '(input output) '(input output cached cache_write)))
               (unless (cl-every (lambda (p) (ende-eval-judge--epoch-p (cdr p))) rates) (error "Invalid USD per million rate"))
               (puthash id p index)))
    index))

(defun ende-eval-report--cost (price usage)
  (let* ((policy (alist-get 'cache_policy price)) (rates (alist-get 'usd_per_million price))
         (i (alist-get 'input usage)) (o (alist-get 'output usage)) (r (alist-get 'cached usage)) (w (alist-get 'cache_write usage)))
    (if (and price (natnump i) (natnump o)
             (or (equal policy "flat") (and (natnump r) (natnump w) (or (equal policy "additional") (<= (+ r w) i)))))
        (/ (+ (* (if (equal policy "included") (- i r w) i) (alist-get 'input rates)) (* o (alist-get 'output rates))
              (if (equal policy "flat") 0 (+ (* r (alist-get 'cached rates)) (* w (alist-get 'cache_write rates))))) 1000000.0)
      :null)))

(defun ende-eval-report--delta (start end)
  (if (and (ende-eval-judge--epoch-p start) (ende-eval-judge--epoch-p end) (<= start end)) (- end start) :null))

(defun ende-eval-report--observations (trace price)
  (let* ((events (alist-get 'events trace)) (pending (alist-get 'pending trace))
         (kind (and (listp pending) (alist-get 'kind pending))) (fixture (eq (alist-get 'fixture trace) t))
         (lost (and (member kind '("round" "scripted")) (not (eq (alist-get 'attempted pending) :false))))
         (clock (make-hash-table :test #'equal)) (usage (ende-eval-report--fields ende-eval-report--usage 0))
         (cost 0) (rounds 0) (calls 0) (bytes 0) start confirmed)
    (when (vectorp events)
      (cl-loop for event across events do
               (pcase (and (listp event) (alist-get 'type event))
                 ("tool" (cl-incf calls)
                  (let ((reply (alist-get 'reply event)))
                    (setq bytes (ende-eval-report--add bytes (and (stringp reply) (string-bytes (encode-coding-string reply 'utf-8-unix)))))))
                 ("request" (cl-incf rounds)
                  (when (eq (alist-get 'attempted event) t)
                    (unless confirmed (setq start (alist-get 'started event) confirmed t))
                    (let ((u (alist-get 'usage event)) (at (alist-get 'sent_at event)))
                      (unless (listp u) (setq u nil))
                      (dolist (p usage)
                        (let ((v (alist-get (car p) u))) (setcdr p (ende-eval-report--add (cdr p) (and (not fixture) (natnump v) v)))))
                      (setq cost (ende-eval-report--add cost (and (not fixture) (ende-eval-report--cost price u))))
                      ;; Epochs, not event indices, are the judge's public interface.
                      ;; An ambiguous round at a shared timestamp has no unique token cost.
                      (when (numberp at)
                        (let ((total (alist-get 'total usage)) (previous (gethash at clock)))
                          (puthash at (if (or (not previous) (equal previous total)) total :null) clock)))))))))
    (let ((did (cond (confirmed t) ((and (eq (alist-get 'attempted trace) :false) (not lost)) :false) (t :null))))
      (list :attempted did :start start :clock clock :lost lost
            :metrics `((rounds . ,(alist-get 'rounds trace (if (and (vectorp events) (not kind)) rounds :null)))
                       (calls . ,(alist-get 'calls trace (if (and (vectorp events) (not kind)) calls :null)))
                       (tool_text_bytes . ,(if (vectorp events) bytes :null))
                       (elapsed_seconds . ,(ende-eval-report--delta start (alist-get 'finished trace)))
                       (usage . ,(if (and confirmed (not lost)) usage (ende-eval-report--fields ende-eval-report--usage :null)))
                       (estimate_usd . ,(if (and confirmed (not lost)) cost :null)))))))

(defun ende-eval-report--milestone (at absent obs)
  (if (numberp at)
      `((state . "found") (seconds . ,(ende-eval-report--delta (plist-get obs :start) at))
        (tokens_through_round . ,(gethash at (plist-get obs :clock) :null)))
    `((state . ,absent) (seconds . :null) (tokens_through_round . :null))))

(defun ende-eval-report--evidence (grade obs)
  (let* ((facts (alist-get 'facts grade)) (did (plist-get obs :attempted))
         (base (cond ((eq did :false) "not-attempted") ((or (not (eq did t)) (plist-get obs :lost)) "unknown") (t "never-found")))
         ;; A missing key or an unplaceable delivery cannot establish absence.
         (absent (if (or (zerop (length facts)) (cl-some (lambda (f) (equal (alist-get 'coverage f) "unknown")) facts)) "unknown" base)))
    `((first_evidence . ,(ende-eval-report--milestone (alist-get 'first_evidence_at grade) absent obs))
      (sufficient_evidence . ,(ende-eval-report--milestone (alist-get 'sufficient_at grade) absent obs))
      (facts . ,(cl-map 'vector
                        (lambda (f)
                          (let* ((c (alist-get 'coverage f)) (missing (if (equal c "unknown") "unknown" base)))
                            `((id . ,(alist-get 'id f)) (coverage . ,c)
                              (first_evidence . ,(ende-eval-report--milestone (alist-get 'first_evidence_at f) missing obs))
                              (sufficient_evidence . ,(ende-eval-report--milestone (alist-get 'sufficient_at f) missing obs))))) facts)))))

(defun ende-eval-report--outcome (verdict diagnosis did fixture)
  (cond (fixture "fixture")
        ((and (equal verdict "excluded") (eq did :false)) "excluded")
        ((equal verdict "grounded-pass") "passed") ((equal verdict "grounded-fail") "failed")
        ((equal verdict "pending-review") "pending_review")
        ((not (equal diagnosis "trial-not-answered")) "unknown")
        ((equal verdict "timeout") "timeout")
        ((member verdict '("provider-error" "limit" "invalid-call" "invalid-config")) "failed")
        (t "unknown")))

(defun ende-eval-report--trial (manifest row task trace root reviews price)
  (let* ((answer (ende-eval-report--answered trace))
         (id (and answer (> (hash-table-count reviews) 0) (ende-eval-report--id manifest row answer)))
         (item (gethash id reviews)) (review (when item (remhash id reviews) (ende-eval-report--review item task answer)))
         (grade (ende-eval-judge-trial task trace root review)) (verdict (alist-get 'status grade))
         (diagnosis (alist-get 'diagnosis grade)) (obs (ende-eval-report--observations trace price))
         (did (plist-get obs :attempted)) (reason (alist-get 'reason trace)))
    `(,@(ende-eval-report--select row ende-eval-report--trial-fields)
      (status . ,(alist-get 'status trace :null)) (verdict . ,verdict) (diagnosis . ,diagnosis)
      (reason . ,(if (stringp reason) reason diagnosis))
      (attempted . ,did) (outcome . ,(ende-eval-report--outcome verdict diagnosis did (eq (alist-get 'fixture trace) t)))
      ,@(ende-eval-report--evidence grade obs) ,@(plist-get obs :metrics))))

(defconst ende-eval-report--outcomes '(passed failed timeout unknown pending_review excluded fixture))
(defconst ende-eval-report--pair-outcomes '(both left_only right_only neither incomplete unreviewed))

(defun ende-eval-report--rate (numerator denominator)
  (if (> denominator 0) (/ (float numerator) denominator) :null))

(defun ende-eval-report--attempted-p (trial)
  (and (eq (alist-get 'attempted trial) t) (not (equal (alist-get 'outcome trial) "fixture"))))

(defun ende-eval-report--counts (trials)
  (let ((counts (ende-eval-report--fields (append '(scheduled attempted not_attempted attempt_unknown) ende-eval-report--outcomes) 0)))
    (dolist (trial trials)
      (cl-incf (alist-get 'scheduled counts))
      (let ((outcome (intern (alist-get 'outcome trial))))
        (cl-incf (alist-get outcome counts))
        (unless (eq outcome 'fixture)
          (cl-incf (alist-get (pcase (alist-get 'attempted trial) ('t 'attempted) (:false 'not_attempted) (_ 'attempt_unknown)) counts)))))
    (append counts `((pass_rate . ,(ende-eval-report--rate (alist-get 'passed counts) (alist-get 'attempted counts)))))))

(defun ende-eval-report--families (table summarize)
  (vconcat (cl-loop for f in (sort (hash-table-keys table) #'string<) collect
                    (cons (cons 'family f) (funcall summarize (gethash f table))))))

(defun ende-eval-report--balanced (families categories denominator)
  (let ((n (length families)) (known (cl-count-if (lambda (f) (> (alist-get denominator f) 0)) families)))
    `((families . ,n) (families_with_denominator . ,known)
      (rates . ,(cl-loop for c in categories collect
                         (cons c (if (and (> n 0) (= n known))
                                     (/ (cl-loop for f across families sum (ende-eval-report--rate (alist-get c f) (alist-get denominator f))) n)
                                   :null)))))))

(defun ende-eval-report--sum (trials key &optional usage)
  (let ((sum 0) (known 0) (unknown 0))
    (dolist (trial trials)
      (let ((v (alist-get key (if usage (alist-get 'usage trial) trial))))
        (if (numberp v) (progn (cl-incf sum v) (cl-incf known)) (cl-incf unknown))))
    `((known . ,known) (unknown . ,unknown) (known_sum . ,(if (> known 0) sum :null))
      (total . ,(if (and (> known 0) (zerop unknown)) sum :null)))))

(defun ende-eval-report--checkpoints (trials)
  (let (rows)
    (dolist (metric '((seconds 30 120) (tokens_through_round 1000 4000)))
      (dolist (limit (cdr metric))
        (dolist (milestone '(first_evidence sufficient_evidence))
          (let ((hit 0) (late 0) (never 0) (unknown 0))
            (dolist (trial trials)
              (let* ((m (alist-get milestone trial)) (v (alist-get (car metric) m)))
                (cond ((numberp v) (if (<= v limit) (cl-incf hit) (cl-incf late)))
                      ((equal (alist-get 'state m) "never-found") (cl-incf never)) (t (cl-incf unknown)))))
            (push `((milestone . ,(symbol-name milestone)) (metric . ,(symbol-name (car metric))) (limit . ,limit)
                    (numerator . ,hit) (denominator . ,(+ hit late never unknown)) (after_limit . ,late)
                    (never_found . ,never) (unknown . ,unknown)) rows)))))
    (vconcat (nreverse rows))))

(defun ende-eval-report--card (profile workflow trials)
  (let ((groups (make-hash-table :test #'equal)) (attempts (cl-remove-if-not #'ende-eval-report--attempted-p trials)))
    (dolist (r trials) (push r (gethash (alist-get 'family r) groups)))
    (let ((families (ende-eval-report--families groups #'ende-eval-report--counts)))
      `((profile . ,profile) (workflow . ,workflow) ,@(ende-eval-report--counts trials)
        (resources . (,@(cl-loop for k in '(rounds calls tool_text_bytes elapsed_seconds estimate_usd) collect
                                 (cons k (ende-eval-report--sum attempts k)))
                      (usage . ,(cl-loop for k in ende-eval-report--usage collect (cons k (ende-eval-report--sum attempts k t))))))
        (checkpoints . ,(ende-eval-report--checkpoints attempts)) (by_family . ,families)
        (family_balanced . ,(ende-eval-report--balanced families '(passed) 'attempted))))))

(cl-defstruct ende-eval-report--block task family repeat (arms (make-hash-table :test #'equal)))

(defun ende-eval-report--record (blocks trial)
  (let* ((id (alist-get 'block trial)) (arm (alist-get 'workflow trial))
         (task (alist-get 'task trial)) (family (alist-get 'family trial)) (repeat (alist-get 'repeat trial))
         (block (or (gethash id blocks) (puthash id (make-ende-eval-report--block :task task :family family :repeat repeat) blocks))))
    (unless (and (ende-eval-judge--id-p id) (equal (ende-eval-report--block-task block) task)
                 (equal (ende-eval-report--block-family block) family) (eql (ende-eval-report--block-repeat block) repeat)
                 (not (gethash arm (ende-eval-report--block-arms block)))) (error "Inconsistent or duplicate matched block arm"))
    (puthash arm trial (ende-eval-report--block-arms block))))

(defun ende-eval-report--pair-outcome (a b)
  (let ((left (alist-get 'outcome a)) (right (alist-get 'outcome b)))
    (cond ((or (not (ende-eval-report--attempted-p a)) (not (ende-eval-report--attempted-p b))
               (member "unknown" (list left right))) 'incomplete)
          ((member "pending_review" (list left right)) 'unreviewed)
          ((equal left "passed") (if (equal right "passed") 'both 'left_only))
          ((equal right "passed") 'right_only) (t 'neither))))

(defun ende-eval-report--pair (profile left right blocks)
  (let* ((keys (cons 'blocks ende-eval-report--pair-outcomes)) (total (ende-eval-report--fields keys 0))
         (groups (make-hash-table :test #'equal)))
    (maphash (lambda (_ block)
               (let* ((arms (ende-eval-report--block-arms block)) (family (ende-eval-report--block-family block))
                      (outcome (ende-eval-report--pair-outcome (gethash left arms) (gethash right arms)))
                      (family-counts (or (gethash family groups) (puthash family (ende-eval-report--fields keys 0) groups))))
                 (dolist (counts (list total family-counts)) (cl-incf (alist-get 'blocks counts)) (cl-incf (alist-get outcome counts))))) blocks)
    (let ((families (ende-eval-report--families groups #'identity)))
      `((profile . ,profile) (left . ,left) (right . ,right) ,@total (by_family . ,families)
        (family_balanced . ,(ende-eval-report--balanced families ende-eval-report--pair-outcomes 'blocks))))))

(defconst ende-eval-report--definitions
  '((attempted . "At least one confirmed attempted request. Missing traces or uncertain attempts are not preflight exclusions. Local fixtures are diagnostic only; not scored or priced.")
    (outcomes . "Partition of scheduled trials: passed, failed (grounded fail or known non-timeout failure), timeout, pending_review, excluded (preflight), unknown, fixture. Pass rate uses ALL confirmed nonfixture attempts.")
    (resources . "Sums over confirmed nonfixture attempts. Total requires every such trial and at least one observation; known_sum/known/unknown describe partial data. Rounds count provider worker invocations, not individual tool calls. Tool text is captured UTF-8 reply bytes counted once per tool event. Seconds run from first confirmed request start to trace finish.")
    (usage . "Worker-recorded provider usage per attempted request; dimensions are separate, not additive. The frozen worker may normalize total from reported input and output. Missing fields or a lost round give null totals; no report-side token estimates.")
    (evidence . "First = any verified overlap; sufficient = a complete delivered proof for EVERY required fact. Found times start at the first confirmed request start. Never-found means no verified milestone in the recorded trial, not proof the solver could never find it.")
    (checkpoints . "Numerator: verified milestone at or before limit. Denominator: all confirmed nonfixture attempts, including never-found and unknown. Tokens are cumulative recorded totals THROUGH the delivery round (including its response), not a token timestamp within a request.")
    (pairs . "Within each profile/task/repeat block, both/left_only/right_only/neither count grounded passes vs known terminal outcomes. Missing, excluded, fixture or unknown arm takes precedence (incomplete); otherwise undecided review is unreviewed.")
    (family_balanced . "Unweighted mean of within-family fractions: passed/attempted in scorecards; each pair category/scheduled blocks in comparisons. Null if any scheduled family has no denominator.")
    (estimate_usd . "Scenario estimates only, not billing. Only explicitly dated per-profile USD rates and complete applicable per-request usage are used.")))

(defun ende-eval-report-score (manifest tasks root load-trace &optional packet prices)
  "Regrade a frozen run offline against eligible immutable source ROOT.
MANIFEST, TASKS and LOAD-TRACE are as in `ende-eval-report-packet'.
PACKET may omit trials or have unfilled decisions; those answers remain
pending.  Stale, duplicate, malformed and unrecognized rows signal an
error.  Only the matched human decisions/citations go to the judge.

PRICES is nil/:null or an array of {profile,date,cache_policy,
usd_per_million:{input,output[,cached,cache_write]}}.  Date is YYYY-MM-DD.
Flat input pricing (\"flat\") has no cache rates.  Otherwise disjoint
cache reads and writes are either part of input (\"included\") or in
addition to it (\"additional\"); both cache rates and counts are required.

Return {version,mode,revisions,rubric_sha256,definitions,prices,trials,
scorecards,pairs}, never the salt or transcripts.  Trials keep the judge
verdict and diagnosis even when solve status/reason differ.  See the
machine-readable definitions for units, denominators and unknowns."
  (let* ((config (alist-get 'config manifest)) (profiles (mapcar (lambda (p) (alist-get 'id p)) (alist-get 'profiles config)))
         (arms (append (alist-get 'active_workflows config) nil)) (reviews (ende-eval-report--reviews packet))
         (rates (ende-eval-report--prices prices config)) (groups (make-hash-table :test #'equal)) (blocks (make-hash-table :test #'equal))
         trials cards pairs)
    (dolist (profile profiles) (puthash profile (make-hash-table :test #'equal) blocks))
    (ende-eval-report--each
     manifest tasks load-trace
     (lambda (row task trace)
       (let ((profile (alist-get 'profile row)) (arm (alist-get 'workflow row)))
         (unless (and (gethash profile blocks) (member arm arms)) (error "Unknown scheduled profile or workflow"))
         (let ((trial (ende-eval-report--trial manifest row task trace root reviews (gethash profile rates))))
           (push trial trials) (push trial (gethash (cons profile arm) groups)) (ende-eval-report--record (gethash profile blocks) trial)))))
    (unless (zerop (hash-table-count reviews)) (error "Stale or unrecognized review item; regenerate the blind packet"))
    (dolist (p profiles)
      (cl-loop for (left . rest) on arms do
               (push (ende-eval-report--card p left (gethash (cons p left) groups)) cards)
               (dolist (right rest) (push (ende-eval-report--pair p left right (gethash p blocks)) pairs))))
    `((version . 1) ,@(ende-eval-report--select manifest '(mode revisions rubric_sha256))
      (definitions . ,ende-eval-report--definitions) (prices . ,(if (and (vectorp prices) (> (length prices) 0)) prices :null))
      (trials . ,(vconcat (nreverse trials))) (scorecards . ,(vconcat (nreverse cards))) (pairs . ,(vconcat (nreverse pairs))))))

(provide 'ende-eval-report)
;;; ende-eval-report.el ends here
