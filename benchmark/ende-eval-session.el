;;; ende-eval-session.el --- Private host storage for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only runner, harness, the selected source, and a single trial's state
;; are candidates for binds.  Neither the session itself nor its traces
;; directory is a worker input.  Offline access needs tmpfs, not Podman.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ende-file)
(require 'ende-eval-plan)
(require 'ende-eval-judge)

(defconst ende-eval-session--artifact-bytes (* 64 1024 1024))
(defconst ende-eval-session--trace-bytes (* 32 1024 1024))
(defconst ende-eval-session--task-bytes (* 4 1024 1024))
(defconst ende-eval-session--modes '("live" "preflight" "fixture"))
(defconst ende-eval-session--fixture
  ";;; fixture.el --- Synthetic lookup fixture\n(defconst fixture-color \"indigo\")\n")

(defun ende-eval-session--parent (dir)
  (directory-file-name (file-name-directory (directory-file-name dir))))

(defun ende-eval-session--location (session &optional box)
  "Check SESSION independently of its contents.  Return (RAM . MOUNT-ID).
With BOX also require its exact storage root and already verified mount."
  (let* ((file-name-handler-alist nil) (path (ende-eval-box--path session))
         (sessions (ende-eval-session--parent path)) (root (ende-eval-session--parent sessions))
         (ram (ende-eval-session--parent root)) (case-fold-search nil))
    (unless (and (string-match-p "\\`s-[A-Za-z0-9_-]+\\'" (file-name-nondirectory path))
                 (equal (file-name-nondirectory sessions) "sessions")
                 (equal (file-name-nondirectory root) (format "ende-eval-%d" (user-uid)))
                 (or (not box) (and (equal root (ende-eval-box--root box)) (equal ram (ende-eval-box--ram box)))))
      (error "Expected a direct private eval session"))
    (let ((mount (ende-eval-box--verify-ram ram root)))
      (when (and box (not (equal mount (ende-eval-box--mount-id box))))
        (error "RAM mount differs from the open box"))
      (dolist (dir (list root sessions path)) (ende-eval-box--private-dir dir nil))
      (cons ram mount))))

(defun ende-eval-session--file (path &optional attrs)
  "Return checked attributes of private regular PATH, or nil if absent."
  (when-let* ((attrs (or attrs (file-attributes path 'integer))))
    (unless (and (null (file-attribute-type attrs)) (eq (aref (file-attribute-modes attrs) 0) ?-)
                 (= (file-attribute-link-number attrs) 1) (= (file-attribute-user-id attrs) (user-uid))
                 (= (file-modes path 'nofollow) #o600))
      (error "Session files must be real, singly linked, user-owned and mode 0600"))
    attrs))

(defun ende-eval-session--bytes (path limit &optional missing-ok)
  (let ((file-name-handler-alist nil))
    (if-let* ((attrs (ende-eval-session--file path)))
        (progn
          (when (> (file-attribute-size attrs) limit) (error "Session file exceeds byte limit"))
          (let ((bytes (ende-browse-plain-bytes path 0 (1+ limit))))
            (when (> (length bytes) limit) (error "Session file exceeds byte limit"))
            bytes))
      (unless missing-ok (error "Missing session file")))))

(defun ende-eval-session--encode (data limit)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (json-insert data :null-object :null :false-object :false)
    (when (> (buffer-size) limit) (error "Session JSON exceeds byte limit"))
    (buffer-string)))

(defun ende-eval-session--decode (bytes)
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (when (string-match-p ende-browse--non-scalar text) (error "Invalid UTF-8 in session JSON"))
    (json-parse-string text :object-type 'alist :array-type 'array :null-object :null :false-object :false)))

(defun ende-eval-session--publish (path bytes &optional replace)
  "Atomically publish BYTES at PATH, optionally REPLACE a checked file."
  (let ((file-name-handler-alist nil) (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil) (coding-system-for-write 'binary)
        (create-lockfiles nil))
    (if (not replace) (ende-file-write-new path bytes 'binary #o600)
      (ende-eval-session--file path)
      (let ((stage (with-file-modes #o600 (make-temp-file (expand-file-name ".journal-" (file-name-directory path))))))
        (unwind-protect
            (progn
              (write-region bytes nil stage nil 'silent)
              (ende-eval-session--file path)
              (rename-file stage path t)
              (setq stage nil))
          (when stage (delete-file stage))))
      path)))

(defun ende-eval-session--digest-p (value)
  (let ((case-fold-search nil))
    (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value))))

(defun ende-eval-session--salt ()
  (let ((bytes (ende-browse-plain-bytes "/dev/urandom" nil 32)))
    (unless (= 32 (length bytes)) (error "Cannot generate private review salt"))
    (secure-hash 'sha256 bytes)))

(defun ende-eval-session--checked-json (session name limit digest)
  (let ((bytes (ende-eval-session--bytes (expand-file-name name session) limit)))
    (unless (equal (secure-hash 'sha256 bytes) digest) (error "Frozen session JSON digest mismatch"))
    (ende-eval-session--decode bytes)))

(defun ende-eval-session--stamp (session)
  "Read the small completion stamp after checking SESSION's actual location.
Journal callbacks need the mount pin, not a scan of the whole schedule."
  (pcase-let* ((`(,ram . ,mount) (ende-eval-session--location session))
               (stamp (ende-eval-session--decode (ende-eval-session--bytes (expand-file-name ".session.json" session) 1024))))
    (ende-eval-plan--object stamp 'stamp '(mount_id mode rubric_sha256 manifest_sha256))
    (unless (and (equal (alist-get 'mount_id stamp) mount) (member (alist-get 'mode stamp) ende-eval-session--modes)
                 (ende-eval-session--digest-p (alist-get 'rubric_sha256 stamp))
                 (ende-eval-session--digest-p (alist-get 'manifest_sha256 stamp)))
      (error "Invalid session stamp or changed RAM mount"))
    (cons (cons 'ram ram) stamp)))

(defun ende-eval-session--revisions (config revisions)
  (ende-eval-plan--object revisions 'revisions '(runner_revision source_revision harness_revision))
  (dolist (item revisions) (ende-eval-plan--sha (cdr item)))
  (dolist (key '(runner_revision source_revision))
    (unless (equal (alist-get key revisions) (alist-get key config)) (error "Revisions differ from frozen plan"))))

(defun ende-eval-session--schedule (config tasks)
  (ende-eval-plan--array tasks 'tasks 256)
  (ende-eval-plan-schedule
   config (cl-map 'vector (lambda (task)
                            (unless (ende-eval-judge--object-p task) (error "Expected a task object"))
                            (mapcar (lambda (key) (assq key task)) '(id family prompt))) tasks)))

(defun ende-eval-session--new-dir (dir)
  (let ((file-name-handler-alist nil))
    (with-file-modes #o700 (make-directory dir))
    (ende-eval-box--private-dir dir nil))
  dir)

(defun ende-eval-session-create (root config revisions box image-id mode tasks)
  "Create and return an absolute host session directory, not its manifest.
Export runner, harness and eligible source from ROOT at REVISIONS.  CONFIG
is validated plan data.  IMAGE-ID must be the full content ID resolved
for this open BOX.  MODE is \"live\", \"preflight\" or \"fixture\".
Freeze all private TASKS, but pass only id, family and prompt to the
planner.  Fixture tools use a separate synthetic source, never the pilot.
No worker is started.  The caller owns a successfully returned session."
  (unless (member mode ende-eval-session--modes) (error "Unknown session mode"))
  (let* ((schedule (ende-eval-session--schedule config tasks))
         (key-bytes (ende-eval-session--encode tasks ende-eval-session--task-bytes))
         (rubric (secure-hash 'sha256 key-bytes)))
    (ende-eval-session--revisions config revisions)
    (unless (and (ende-eval-session--digest-p image-id) (equal image-id (ende-eval-box--id box))
                 (equal (alist-get 'image config) (ende-eval-box--image-name box))
                 (equal (directory-file-name (alist-get 'ram config)) (ende-eval-box--ram box)))
      (error "Plan and resolved image must match the open box"))
    (let ((session (ende-eval-box-session box)) owned done)
      (unwind-protect
          (let ((mount (cdr (ende-eval-session--location session box))))
            (when (directory-files session nil directory-files-no-dot-files-regexp t 1) (error "Expected a fresh empty session"))
            (setq owned t)
            (ende-eval-plan-export root config revisions session)
            (when (equal mode "fixture")
              (let ((dir (ende-eval-session--new-dir (expand-file-name "fixture" session))))
                (ende-eval-session--publish (expand-file-name "fixture.el" dir) ende-eval-session--fixture)))
            (dolist (name '("traces" "state")) (ende-eval-session--new-dir (expand-file-name name session)))
            (ende-eval-session--publish (expand-file-name "tasks.json" session) key-bytes)
            (let* ((manifest `((version . 1) (mode . ,mode) (config . ,config) (revisions . ,revisions)
                               (image_id . ,image-id) (mount_id . ,mount) (review_salt . ,(ende-eval-session--salt))
                               (rubric_sha256 . ,rubric) (schedule . ,schedule)))
                   (bytes (ende-eval-session--encode manifest ende-eval-session--artifact-bytes)))
              (ende-eval-session--publish (expand-file-name "manifest.json" session) bytes)
              (ende-eval-session--publish
               (expand-file-name ".session.json" session)
               (ende-eval-session--encode `((mount_id . ,mount) (mode . ,mode) (rubric_sha256 . ,rubric)
                                            (manifest_sha256 . ,(secure-hash 'sha256 bytes))) 1024)))
            (setq done t)
            session)
        (when (and owned (not done))
          (let ((inhibit-quit t) (file-name-handler-alist nil))
            (ende-eval-session--location session box)
            (ende-sandbox--delete-tree session)))))))

(defun ende-eval-session-manifest (session)
  "Read and validate the frozen v1 manifest in private RAM SESSION.
Check the exact JSON digests and schedule against the frozen task keys.
This needs neither the checkout, a provider key, nor a container runtime."
  (let* ((file-name-handler-alist nil) (stamp (ende-eval-session--stamp session))
         (manifest (ende-eval-session--checked-json session "manifest.json" ende-eval-session--artifact-bytes
                                                    (alist-get 'manifest_sha256 stamp)))
         (config (alist-get 'config manifest)))
    (ende-eval-plan--object manifest 'manifest '(version mode config revisions image_id mount_id review_salt rubric_sha256 schedule))
    (dolist (key '(mode mount_id rubric_sha256))
      (unless (equal (alist-get key manifest) (alist-get key stamp)) (error "Manifest and session stamp disagree")))
    (unless (and (eql (alist-get 'version manifest) 1) (ende-eval-session--digest-p (alist-get 'image_id manifest))
                 (ende-eval-session--digest-p (alist-get 'review_salt manifest))
                 (equal (directory-file-name (alist-get 'ram config)) (alist-get 'ram stamp)))
      (error "Invalid manifest or session location"))
    (ende-eval-session--revisions config (alist-get 'revisions manifest))
    (let ((keys (ende-eval-session--checked-json session "tasks.json" ende-eval-session--task-bytes (alist-get 'rubric_sha256 stamp))))
      (unless (equal (alist-get 'schedule manifest) (ende-eval-session--schedule config keys))
        (error "Schedule differs from frozen plan and tasks")))
    manifest))

(defun ende-eval-session-tasks (session manifest)
  "Return private keys after checking their frozen UTF-8 digest in MANIFEST."
  (let ((digest (alist-get 'rubric_sha256 (ende-eval-session--stamp session))))
    (unless (equal digest (alist-get 'rubric_sha256 manifest)) (error "Wrong rubric for session"))
    (ende-eval-session--checked-json session "tasks.json" ende-eval-session--task-bytes digest)))

(defun ende-eval-session--check-source (dir)
  ;; The export is shallow.  Check offline judge inputs too: a hard link
  ;; can appear regular and a writable private tree need not still be safe.
  (let ((file-name-handler-alist nil) (remaining 2048) (total 0))
    (unless (equal (directory-files dir nil directory-files-no-dot-files-regexp nil 3) '("lisp" "tests"))
      (error "Unexpected source layout"))
    (dolist (sub '("lisp" "tests"))
      (let ((base (expand-file-name sub dir)))
        (ende-eval-box--private-dir base nil)
        (dolist (entry (directory-files-and-attributes base t directory-files-no-dot-files-regexp t 'integer (1+ remaining)))
          (let* ((attrs (ende-eval-session--file (car entry) (cdr entry))) (size (file-attribute-size attrs)))
            (unless (and (>= (cl-decf remaining) 0) (<= size ende-eval-plan--blob-bytes)
                         (<= (cl-incf total size) ende-eval-plan--export-bytes)
                         (ende-eval-plan--eligible (file-name-nondirectory (car entry)) 'source))
              (error "Unexpected or oversized eligible source"))))))))

(defun ende-eval-session-source (session manifest)
  "Return the checked source directory for SESSION and its frozen MANIFEST.
Choose only a fixed sibling of the runner/harness, never a stored path."
  (let* ((file-name-handler-alist nil) (mode (alist-get 'mode (ende-eval-session--stamp session)))
         (fixture (equal mode "fixture")) (dir (expand-file-name (if fixture "fixture" "source") session)))
    (unless (equal mode (alist-get 'mode manifest)) (error "Wrong mode for session"))
    (ende-eval-box--private-dir dir nil)
    (if fixture
        (unless (and (equal (directory-files dir nil directory-files-no-dot-files-regexp t 2) '("fixture.el"))
                     (equal (ende-eval-session--bytes (expand-file-name "fixture.el" dir) (length ende-eval-session--fixture))
                            ende-eval-session--fixture))
          (error "Unexpected fixture source"))
      (ende-eval-session--check-source dir))
    dir))

(defun ende-eval-session--id (id)
  ;; A scheduled ID includes a block prefix AND a workflow of up to 64 chars.
  (let ((case-fold-search nil))
    (unless (and (stringp id) (<= (length id) 128) (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'" id))
      (error "Expected a plain session identifier of at most 128 characters"))))

(defun ende-eval-session--trial-path (session id trace)
  (ende-eval-session--id id)
  (ende-eval-session--stamp session)
  (let* ((file-name-handler-alist nil) (dir (expand-file-name (if trace "traces" "state") session)))
    (ende-eval-box--private-dir dir nil)
    (expand-file-name (if trace (concat id ".json") id) dir)))

(defun ende-eval-session-trace (session id)
  "Return decoded trace ID, or nil if missing in checked SESSION."
  (when-let* ((bytes (ende-eval-session--bytes (ende-eval-session--trial-path session id t) ende-eval-session--trace-bytes t)))
    (ende-eval-session--decode bytes)))

(defun ende-eval-session-save-trace (session id trace)
  "Atomically replace ID's private journal in SESSION with JSON TRACE."
  (ende-eval-session--publish (ende-eval-session--trial-path session id t)
                              (ende-eval-session--encode trace ende-eval-session--trace-bytes) t))

(defun ende-eval-session-state (session id)
  "Exclusively create and return a fresh private provider directory for ID."
  (ende-eval-session--new-dir (ende-eval-session--trial-path session id nil)))

(defun ende-eval-session--artifact (session name)
  (ende-eval-session--id name)
  (unless (and (string-suffix-p ".json" name) (not (member (downcase name) '("manifest.json" "tasks.json"))))
    (error "Expected a non-reserved top-level .json artifact name"))
  (ende-eval-session--stamp session)
  (expand-file-name name session))

(defun ende-eval-session-write (session name data &optional new)
  "Atomically write top-level JSON artifact NAME with DATA; return its path.
If NEW is non-nil, refuse to replace an existing file."
  (ende-eval-session--publish (ende-eval-session--artifact session name)
                              (ende-eval-session--encode data ende-eval-session--artifact-bytes) (not new)))

(defun ende-eval-session-read (session name)
  "Read top-level JSON artifact NAME in SESSION; signal if missing or invalid."
  (ende-eval-session--decode (ende-eval-session--bytes (ende-eval-session--artifact session name) ende-eval-session--artifact-bytes)))

(provide 'ende-eval-session)
;;; ende-eval-session.el ends here
