;;; ende-eval-run.el --- Host orchestration for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; A run starts from plan data and exact local commits, not a previous
;; session.  Only the box runs workers.  No exported Lisp is loaded here.

;;; Code:

(require 'cl-lib)
(require 'ende-eval-pilot)
(require 'ende-eval-loop)
(require 'ende-eval-session)
(require 'ende-eval-report)

(declare-function ende-provider-config-resolve "ende-provider-config")
(declare-function ende-codex--account-profile "ende-codex")
(declare-function ende-codex-capture-binding "ende-codex")
(declare-function ende-codex--probe-catalog "ende-codex")
(declare-function ende-codex--resolve-auth "ende-codex")
(declare-function ende-codex--access-token "ende-codex")

(defvar ende-eval-run-last-session nil
  "Most recently frozen private session directory, including on interruption.")

(defconst ende-eval-run--fixture-task
  '((id . "fixture-color") (family . "lookup") (prompt . "What color does fixture-color specify? Cite its definition.")
    (facts . [((id . "color") (claim . "The fixture uses indigo.")
               (proofs . [[((path . "fixture.el") (start . 2) (end . 2))]]))])))

(defun ende-eval-run--new (root config mode function)
  (ende-eval-plan--validate config)
  (let* ((revisions (ende-eval-plan-revisions root config))
         (tasks (if (equal mode "fixture") (vector ende-eval-run--fixture-task)
                  (ende-eval-pilot-for-revision (alist-get 'source_revision revisions))))
         (box (ende-eval-box-open (alist-get 'ram config) (alist-get 'image config)))
         (image (ende-eval-box-image-id box))
         (session (ende-eval-session-create root config revisions box image mode tasks)))
    (setq ende-eval-run-last-session session)
    (message "Private %s eval session: %s" mode session)
    (funcall function session (ende-eval-session-manifest session) box)
    session))

(defun ende-eval-run--by-id (items id)
  (or (cl-find id items :key (lambda (item) (alist-get 'id item)) :test #'equal)
      (error "Unknown ID in frozen schedule")))

(defun ende-eval-run--check-probe (reply requested)
  "Return a preflight REPLY for REQUESTED, or signal on a protocol mismatch."
  (ende-eval-plan--object reply 'preflight '(status requested resolved encoded) '(error))
  (let ((status (alist-get 'status reply)) (reason (alist-get 'error reply))
        (resolved (alist-get 'resolved reply)) (encoded (alist-get 'encoded reply)) (case-fold-search nil))
    (unless (eq resolved :null)
      (ende-eval-plan--object resolved 'resolved '(provider service auth_method model api transport effort output_tokens max_output_tokens tools)))
    (unless (eq encoded :null)
      (ende-eval-plan--object encoded 'encoded '(model effort effort_path output_tokens output_tokens_field tools)))
    (unless (and (ende-eval-report--equal requested (alist-get 'requested reply))
                 (pcase status
                   ("ready" (and (not (assq 'error reply)) (listp resolved) (listp encoded)
                                 (cl-every (lambda (k) (equal (alist-get k requested) (alist-get k resolved))) '(provider model api tools))
                                 (cl-every (lambda (k) (equal (alist-get k requested) (alist-get k encoded))) '(model tools))
                                 (or (not (assq 'auth_method requested))
                                     (and (equal (alist-get 'auth_method resolved) "chatgpt-plan-oauth")
                                          (equal (alist-get 'service resolved) "openai-codex")
                                          (equal (alist-get 'effort requested) (alist-get 'effort encoded))
                                          (eq (alist-get 'output_tokens encoded) :null)))))
                   ((or "unsupported" "error") (and (stringp reason) (string-match-p "\\`[a-z][a-z0-9-]\\{0,63\\}\\'" reason)))))
      (error "Unexpected preflight result")))
  reply)

(defun ende-eval-run--probe (box runner harness profile workflow seconds)
  (let* ((public (ende-eval-report--select profile '(provider model api auth_method effort output_tokens)))
         (tools (assq 'tools workflow)) (requested (append public (list tools)))
         (reply
          (condition-case err
              (ende-eval-run--check-probe
               (ende-eval-box-call box 'preflight runner harness nil nil `((profile . ,public) ,tools (messages . []))
                                   seconds ende-eval-box--max-bytes) requested)
            (quit '((status . "error") (error . "interrupt")))
            (ende-eval-box-error `((status . "error") (error . ,(concat "box-" (symbol-name (cadr err))))))
            (error '((status . "error") (error . "preflight-protocol"))))))
    `((profile . ,(alist-get 'id profile)) (workflow . ,(alist-get 'id workflow))
      (status . ,(alist-get 'status reply)) (reason . ,(alist-get 'error reply :null))
      (requested . ,requested) (resolved . ,(alist-get 'resolved reply :null)) (encoded . ,(alist-get 'encoded reply :null)))))

(defun ende-eval-run--preflights (session manifest box)
  "Save each completed probe in SESSION.  Return an index only on success."
  (let* ((config (alist-get 'config manifest)) (runner (expand-file-name "runner" session))
         (harness (expand-file-name "harness" session)) (seconds (alist-get 'round_seconds (alist-get 'limits config)))
         (index (make-hash-table :test #'equal)) rows)
    (cl-loop for profile across (alist-get 'profiles config) do
             (cl-loop for id across (alist-get 'active_workflows config)
                      for workflow = (ende-eval-run--by-id (alist-get 'workflows config) id)
                      for row = (ende-eval-run--probe box runner harness profile workflow seconds) do
                      (push row rows)
                      (ende-eval-session-write session "preflight.json" `((version . 1) (rows . ,(vconcat (reverse rows)))))
                      (when (equal (alist-get 'status row) "error")
                        (if (equal (alist-get 'reason row) "interrupt") (signal 'quit nil)
                          (error "Preflight failed; see %s/preflight.json" session)))
                      (puthash (cons (alist-get 'id profile) id) row index)))
    index))

(defun ende-eval-run-preflight (root config)
  "Freeze a new private session for validated CONFIG in checkout ROOT.
Run networkless adapter preflights for each profile and active workflow.
Return the session directory.  Its preflight.json records observations,
not service availability.  Unsupported settings do not start solves;
protocol, isolation and persistence failures stop the command."
  (ende-eval-run--new root config "preflight" #'ende-eval-run--preflights))

(defun ende-eval-run--eligible (session manifest index)
  "Record all known exclusions, even if a later solve never starts."
  (let (ready)
    (cl-loop for row across (alist-get 'schedule manifest)
             for probe = (gethash (cons (alist-get 'profile row) (alist-get 'workflow row)) index) do
             (pcase (alist-get 'status probe)
               ("ready" (push row ready))
               ("unsupported"
                (ende-eval-session-save-trace
                 session (alist-get 'id row)
                 `((status . "excluded") (reason . ,(alist-get 'reason probe)) (attempted . :false) (fixture . :false)
                   (started . :null) (finished . ,(float-time)) (answer . :null) (rounds . 0) (calls . 0) (pending . :null) (events . []))))
               (_ (error "Missing completed preflight"))))
    (nreverse ready)))

(defun ende-eval-run--keys (rows profiles)
  "Resolve just the credential variables required by ready live ROWS."
  (let ((keys (make-hash-table :test #'equal)) needed missing)
    (dolist (row rows)
      (cl-pushnew (alist-get 'key_env (ende-eval-run--by-id profiles (alist-get 'profile row))) needed :test #'equal))
    (dolist (name (nreverse needed))
      (let ((key (getenv name)))
        (if (and (stringp key) (<= 1 (string-bytes key) 16384) (not (string-match-p "[[:cntrl:]]" key)))
            (puthash name key keys)
          (push name missing))))
    (when missing (user-error "Set valid single-line API keys in: %s" (string-join (nreverse missing) ", ")))
    (lambda (profile _seconds)
      (or (gethash (alist-get 'key_env profile) keys) (error "No checked live credential")))))

(defun ende-eval-run--await (start seconds)
  "Wait up to SECONDS for START's callback, discarding private diagnostics."
  (let ((deadline (+ (float-time) seconds)) (inhibit-message t) (message-log-max nil)
        (debug-on-error nil) (debug-on-quit nil) done value cancel)
    (unwind-protect
        (condition-case nil
            (progn
              (setq cancel (funcall start (lambda (result &optional failure)
                                            (setq done t value (unless (or failure (ende-error-p result)) result)))))
              (while (and (not done) (< (float-time) deadline)) (accept-process-output nil 0.05))
              value)
          (error nil))
      (when (and cancel (not done)) (ignore-errors (funcall cancel))))))

(defun ende-eval-run--subscription (rows profiles seconds)
  "Check ready ROWS against one account and return a per-round token supplier."
  (require 'ende-codex)
  (let* ((connection (ende-codex-capture-binding
                      (ende-codex--account-profile
                       (ende-provider-config-resolve 'openai-codex nil 'openai-responses
                                                     '(:auth-method chatgpt-plan-oauth :account default)))))
         (catalog (ende-eval-run--await (apply-partially #'ende-codex--probe-catalog connection) seconds)))
    (unless catalog (user-error "Cannot verify the default ChatGPT-plan account catalog; check sign-in and quota"))
    (dolist (id (delete-dups (mapcar (lambda (row) (alist-get 'profile row)) rows)))
      (let* ((profile (ende-eval-run--by-id profiles id))
             (entry (cl-find (alist-get 'model profile) catalog :key (lambda (e) (plist-get e :id)) :test #'equal))
             (efforts (plist-get entry :efforts)))
        (unless (and entry (or (null efforts) (member (alist-get 'effort profile) efforts)))
          (user-error "ChatGPT-plan catalog does not advertise requested profile %s" id))))
    (lambda (_profile timeout)
      (let ((auth (ende-eval-run--await (lambda (callback) (ende-codex--resolve-auth callback connection)) timeout)))
        (or (and (eq (plist-get auth :auth-method) 'chatgpt-plan-oauth) (ende-codex--access-token auth))
            (error "ChatGPT-plan authentication unavailable"))))))

(defun ende-eval-run--invoker (box runner harness source state profile credential)
  (lambda (kind request seconds bytes)
    (cond ((eq kind 'bash) (ende-eval-box-call box kind nil nil source nil request seconds bytes))
          ((eq kind 'tool) (ende-eval-box-call box kind runner harness source nil request seconds bytes))
          ((and (eq kind 'scripted) (not credential))
           (ende-eval-box-call box kind runner harness nil nil request seconds bytes))
          ((and (eq kind 'round) credential)
           (let* ((deadline (+ (float-time) seconds)) (key (funcall credential profile seconds))
                  (remaining (if (assq 'auth_method profile) (floor (- deadline (float-time))) seconds)))
             (unless (> remaining 0) (error "Credential resolution exceeded round deadline"))
             (setf (alist-get 'seconds request) remaining)
             (ende-eval-box-call box kind runner harness nil state request remaining bytes key)))
          (t (error "Unexpected worker kind for session")))))

(defun ende-eval-run--solve-rows (session manifest box rows &optional credential)
  (let* ((config (alist-get 'config manifest)) (tasks (ende-eval-session-tasks session manifest))
         (source (ende-eval-session-source session manifest)) (runner (expand-file-name "runner" session))
         (harness (expand-file-name "harness" session)) (mode (alist-get 'mode manifest)) (fixture (equal mode "fixture")))
    (unless (or (and fixture (null credential)) (and (equal mode "live") (functionp credential))) (error "Invalid solve mode"))
    (dolist (row rows)
      (let* ((id (alist-get 'id row)) (profile (ende-eval-run--by-id (alist-get 'profiles config) (alist-get 'profile row)))
             (workflow (ende-eval-run--by-id (alist-get 'workflows config) (alist-get 'workflow row)))
             (prompt (alist-get 'prompt (ende-eval-run--by-id tasks (alist-get 'task row))))
             (state (ende-eval-session-state session id))
             (invoke (ende-eval-run--invoker box runner harness source state profile credential))
             (ende-eval-loop-journal-function (apply-partially #'ende-eval-session-save-trace session id))
             (trace (ende-eval-loop-solve profile (alist-get 'tools workflow) prompt (alist-get 'limits config) invoke fixture)))
        (let ((inhibit-quit t)) (ende-eval-session-save-trace session id trace))
        ;; The loop returns even on C-g, failed journal callbacks and box
        ;; teardown errors.  A final record is not permission to continue.
        (when (equal (alist-get 'status trace) "cancelled") (signal 'quit nil))
        ;; The adapter deliberately discards provider diagnostics.  A failed
        ;; subscription request could be an auth or quota refusal.
        (when (or (and credential (assq 'auth_method profile)
                       (or (equal (alist-get 'status trace) "provider-error")
                           (member (alist-get 'reason trace) '("incomplete" "box-credential"))))
                  (ende-eval-box--blocked box) (member (alist-get 'reason trace) '("journal-error" "box-cleanup" "supervisor-error")))
          (error "Stopped evaluation; inspect private session %s" session))))))

(defun ende-eval-run--live (session manifest box)
  (let* ((index (ende-eval-run--preflights session manifest box)) (rows (ende-eval-run--eligible session manifest index)))
    (when rows
      (let* ((config (alist-get 'config manifest)) (profiles (alist-get 'profiles config))
             (temporary-file-directory (file-name-as-directory (expand-file-name "tmp" (ende-eval-box--root box))))
             (credential (if (assq 'auth_method (aref profiles 0))
                             (ende-eval-run--subscription rows profiles (alist-get 'round_seconds (alist-get 'limits config)))
                           (ende-eval-run--keys rows profiles))))
        (ende-eval-run--solve-rows session manifest box rows credential)))))

(defun ende-eval-run-live (root config confirmation)
  "Start one fresh, sequential scored session in checkout ROOT for CONFIG.
Require literal CONFIRMATION \"RUN-SCORED\" before any preparation.  Finish
all offline preflights and check ready profiles' credentials before starting
solves.  Never resume a previous session or retry a trial.  Return the new
directory; on interruption consult `ende-eval-run-last-session'."
  (unless (equal confirmation "RUN-SCORED") (user-error "Live evaluation requires the literal RUN-SCORED"))
  (ende-eval-run--new root config "live" #'ende-eval-run--live))

(defun ende-eval-run-packet (session &optional name)
  "Write the blind review packet from SESSION to a new NAME (packet.json).
Return its path.  Never overwrite votes.  Use a different basename to
regenerate a packet after an interruption.  No runtime or key is needed."
  (let* ((manifest (ende-eval-session-manifest session)) (tasks (ende-eval-session-tasks session manifest))
         (packet (ende-eval-report-packet manifest tasks (apply-partially #'ende-eval-session-trace session))))
    (ende-eval-session-write session (or name "packet.json") packet t)))

(defun ende-eval-run-report (session &optional review-name prices-name)
  "Regrade SESSION offline and return the path to its report.json.
Optional REVIEW-NAME and PRICES-NAME are private JSON basenames in the
same session.  Without votes, answers remain pending; without prices,
costs remain unknown.  No model request or Podman inspection is made."
  (when (member "report.json" (list review-name prices-name)) (user-error "report.json is reserved for output"))
  (let* ((manifest (ende-eval-session-manifest session)) (tasks (ende-eval-session-tasks session manifest))
         (source (ende-eval-session-source session manifest))
         (report (ende-eval-report-score manifest tasks source (apply-partially #'ende-eval-session-trace session)
                                         (when review-name (ende-eval-session-read session review-name))
                                         (when prices-name (ende-eval-session-read session prices-name)))))
    (ende-eval-session-write session "report.json" report)))

(defun ende-eval-run--fixture-review (packet)
  "Review only the exact scripted answer and fixture rubric in blind PACKET.
Omit any other item: its answer remains pending, not an automatic pass."
  (let* ((task ende-eval-run--fixture-task) (key (aref (alist-get 'facts task) 0))
         (vote `((contradiction . :false)
                 (facts . [(,@key (correct . t) (entailed . t) (citations . ,(aref (alist-get 'proofs key) 0)))]))))
    `((version . 1)
      (items . ,(vconcat
                 (cl-loop for item across (alist-get 'items packet) for facts = (alist-get 'facts item)
                          when (and (equal (alist-get 'prompt item) (alist-get 'prompt task))
                                    (equal (alist-get 'answer item) "The fixture uses indigo (fixture.el:2).")
                                    (= (length facts) 1)
                                    (ende-eval-report--equal key (ende-eval-report--select (aref facts 0) '(id claim proofs))))
                          collect (append (ende-eval-report--select item '(id prompt answer)) vote)))))))

(defun ende-eval-run--fixture-card-p (arm card)
  "Does CARD count ARM only as a scheduled fixture?"
  (let ((rounds (alist-get 'rounds (alist-get 'resources card))))
    (and (equal arm (alist-get 'workflow card)) (eql (alist-get 'scheduled card) 1) (eql (alist-get 'fixture card) 1)
         (cl-every (lambda (field) (eql (alist-get field card) 0))
                   '(attempted not_attempted attempt_unknown passed failed timeout unknown pending_review excluded))
         ;; Resource aggregation has its own nonfixture attempt filter.
         (eql (alist-get 'known rounds) 0) (eql (alist-get 'unknown rounds) 0))))

(defun ende-eval-run--smoke (session manifest box)
  (let ((rows (append (alist-get 'schedule manifest) nil)) (review-name "fixture-review.json"))
    (ende-eval-run--solve-rows session manifest box rows)
    (ende-eval-run-packet session)
    (ende-eval-session-write session review-name (ende-eval-run--fixture-review (ende-eval-session-read session "packet.json")) t)
    (ende-eval-run-report session review-name)
    (let* ((report (ende-eval-session-read session "report.json")) (trials (alist-get 'trials report))
           (cards (alist-get 'scorecards report)) (arms (alist-get 'active_workflows (alist-get 'config manifest))))
      (unless (and (equal (alist-get 'mode report) "fixture")
                   (= (length arms) (length rows) (length trials) (length cards))
                   (cl-every (lambda (row trial) (and (equal (alist-get 'id row) (alist-get 'id trial))
                                                      (equal (alist-get 'outcome trial) "fixture")
                                                      (equal (alist-get 'verdict trial) "grounded-pass"))) rows trials)
                   (cl-every #'ende-eval-run--fixture-card-p arms cards))
        (error "Fixture smoke failed; inspect %s/report.json" session)))))

(defun ende-eval-run-smoke (root config)
  "Freeze a fresh, unscored fixture session for checkout ROOT and CONFIG.
Use the first profile and exercise every defined workflow once with a
scripted solver, never preflight, credentials or a provider.  Save the
blank packet.json, separate fixture-review.json and graded report.json.
Return the session only if every arm has a grounded fixture pass and no
scored attempts or passes.  On failure see `ende-eval-run-last-session'."
  ;; Check even the profiles, repetitions and active selection smoke won't use.
  (let ((plan (copy-tree (ende-eval-plan--validate config) t)))
    (setf (alist-get 'profiles plan) (vector (aref (alist-get 'profiles plan) 0))
          (alist-get 'active_workflows plan) (cl-map 'vector (lambda (w) (alist-get 'id w)) (alist-get 'workflows plan))
          (alist-get 'repetitions plan) 1)
    (ende-eval-run--new root plan "fixture" #'ende-eval-run--smoke)))

(provide 'ende-eval-run)
;;; ende-eval-run.el ends here
