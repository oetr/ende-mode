;;; ende-eval-box.el --- RAM-only supervisor for repository Q&A -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Host code.  Never load the staged runner, the worker, or repository code.
;; The caller owns eligibility, pinning and session retention.  Use local
;; Podman directly, not the ordinary job sandbox with a writable checkout.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ende-sandbox)
(require 'ende-browse)

(define-error 'ende-eval-box-error "Eval isolation error")

(defcustom ende-eval-box-podman-program nil
  "Absolute symlink-free path to the operator's trusted local Podman.
Nil searches trusted absolute directories in `exec-path' and PATH.  This
search path is never passed to Podman or its helpers."
  :type '(choice (const :tag "Search the operator's path" nil) file)
  :risky t :group 'ende)

(defvar ende-eval-box-oci-runtime nil
  "Trusted absolute OCI runtime executable for new evaluation boxes.
Nil leaves runtime selection to Podman.")

(cl-defstruct (ende-eval-box (:constructor ende-eval-box--create)
                             (:conc-name ende-eval-box--))
  ram root mount-id program manager parent image-name id blocked oci-runtime)

(defconst ende-eval-box--memory (* 512 1024 1024))
(defconst ende-eval-box--pids 128)
(defconst ende-eval-box--max-bytes (* 8 1024 1024))
(defconst ende-eval-box--state-bytes (* 128 1024 1024))
(defconst ende-eval-box--stderr-bytes 16384)
(defconst ende-eval-box--max-seconds 3600)
(defconst ende-eval-box--cleanup-seconds 10)
(defconst ende-eval-box--dirs
  '("graph" "run" "tmp" "libpod" "hooks" "certs" "io" "sessions" "home"
    "home/.config" "home/.config/containers" "home/.cache" "home/.local" "home/.local/share" "home/.local/state"))
(defconst ende-eval-box--worker-files
  '("ende-eval-worker.el" "ende-eval-provider.el" "ende-eval-tools.el"))

(defun ende-eval-box--fail (code message)
  ;; Never interpolate a command, environment, request, or worker diagnostic.
  (signal 'ende-eval-box-error (list code message)))

(defun ende-eval-box--below (path dir)
  (string-prefix-p (file-name-as-directory dir) path))

(defun ende-eval-box--path (path)
  "Require an absolute local, symlink-free bind source without option delimiters."
  (unless (and (stringp path) (string-prefix-p "/" path)
               (not (string-match-p "[,:\"\\\\[:cntrl:]]\\|//" path))
               (not (file-remote-p path)))
    (ende-eval-box--fail 'path "Expected a plain absolute local path"))
  (setq path (directory-file-name path))
  (unless (and (equal path (expand-file-name path)) (equal path (file-truename path)))
    (ende-eval-box--fail 'path "Symlinks and path traversal are not allowed"))
  path)

(defun ende-eval-box--trusted-dirs-p (dir)
  "Whether DIR and all ancestors are real, root/operator-owned, unshared dirs."
  (catch 'unsafe
    (while dir
      (let ((attrs (file-attributes dir 'integer)))
        (unless (and (eq t (file-attribute-type attrs))
                     (member (file-attribute-user-id attrs) (list 0 (user-uid)))
                     (zerop (logand (file-modes dir 'nofollow) #o022)))
          (throw 'unsafe nil)))
      (setq dir (unless (equal dir "/") (directory-file-name (file-name-directory dir)))))
    t))

(defun ende-eval-box--trusted-program-p (path box)
  (condition-case nil
      (and (equal path (ende-eval-box--path path))
           (not (ende-eval-box--below path (ende-eval-box--root box)))
           (not (file-remote-p default-directory))
           (let* ((dir (file-name-directory path)) (cwd (file-truename default-directory))
                  (checkout (locate-dominating-file cwd ".git"))
                  (attrs (file-attributes path 'integer)))
             (and attrs (eq (aref (file-attribute-modes attrs) 0) ?-)
                  (= (file-attribute-link-number attrs) 1) (file-executable-p path)
                  (member (file-attribute-user-id attrs) (list 0 (user-uid)))
                  (zerop (logand (file-modes path 'nofollow) #o6022))
                  (not (equal dir (file-name-as-directory cwd)))
                  (not (and checkout (ende-eval-box--below path (expand-file-name checkout))))
                  (ende-eval-box--trusted-dirs-p (directory-file-name dir)))))
    ((ende-eval-box-error file-error) nil)))

(defun ende-eval-box--resolve-program (box)
  (let ((path (if ende-eval-box-podman-program
                  (and (ende-eval-box--trusted-program-p ende-eval-box-podman-program box)
                       ende-eval-box-podman-program)
                (cl-loop for dir in (delete-dups (append exec-path (split-string (or (getenv "PATH") "") ":" t)))
                         thereis (and (stringp dir) (string-prefix-p "/" dir)
                                      (let ((candidate (concat (file-name-as-directory dir) "podman")))
                                        (and (ende-eval-box--trusted-program-p candidate box) candidate)))))))
    (or path (ende-eval-box--fail 'prerequisite "Set ende-eval-box-podman-program to a trusted local executable"))))

(defun ende-eval-box--read (path)
  (condition-case nil
      (ende-browse-plain-bytes path)
    (file-error (ende-eval-box--fail 'prerequisite "Cannot read isolation metadata"))))

(defun ende-eval-box--mounts ()
  "Return (MOUNTPOINT ID FSTYPE OPTIONS) records from this mount namespace."
  (cl-loop for line in (split-string (ende-eval-box--read "/proc/self/mountinfo") "\n" t)
           for fields = (split-string line " " t)
           for tail = (cdr (member "-" (nthcdr 6 fields)))
           unless (= (length tail) 3) do (ende-eval-box--fail 'ram "Invalid mountinfo")
           collect (list (replace-regexp-in-string
                          "\\\\[0-7]\\{3\\}" (lambda (s) (string (string-to-number (substring s 1) 8)))
                          (nth 4 fields) t t)
                         (car fields) (car tail)
                         (split-string (concat (nth 5 fields) "," (nth 2 tail)) "," t))))

(defun ende-eval-box--ram-swap-p ()
  (let ((rows (mapcar #'split-string (split-string (ende-eval-box--read "/proc/swaps") "\n" t))))
    (and (equal (pop rows) '("Filename" "Type" "Size" "Used" "Priority"))
         (cl-every
          (lambda (row)
            (and (= (length row) 5) (equal (nth 1 row) "partition")
                 (string-match-p "\\`/dev/zram[0-9]+\\'" (car row))
                 (let* ((block (concat "/sys/class/block/" (file-name-nondirectory (car row))))
                        (backing (concat block "/backing_dev")))
                   (and (file-directory-p block)
                        (or (not (file-exists-p backing))
                            (equal "none" (string-trim (ende-eval-box--read backing))))))))
          rows))))

(defun ende-eval-box--verify-ram (ram root)
  "Verify RAM, its ancestors and the absence of overmounts of ROOT, before I/O."
  (unless (and (eq system-type 'gnu/linux) (> (user-uid) 0) (= (user-uid) (user-real-uid)))
    (ende-eval-box--fail 'prerequisite "Run as an ordinary non-root Linux user"))
  (ende-eval-box--path ram)
  (let ((dir ram) mount)
    (while dir
      (let ((attrs (file-attributes dir 'integer)) (mode (file-modes dir 'nofollow)))
        (unless (and (eq t (file-attribute-type attrs))
                     (member (file-attribute-user-id attrs) (list 0 (user-uid)))
                     (or (zerop (logand mode #o022)) (not (zerop (logand mode #o1000)))))
          (ende-eval-box--fail 'ram "RAM ancestors must be trusted directories (sticky if shared)")))
      (setq dir (unless (equal dir "/") (directory-file-name (file-name-directory dir)))))
    (dolist (m (ende-eval-box--mounts))
      (let ((point (car m)))
        (when (or (equal point root) (ende-eval-box--below point root))
          (ende-eval-box--fail 'ram "Unexpected nested mount in eval storage"))
        (when (or (equal ram point) (ende-eval-box--below ram point))
          (cond ((or (not mount) (> (length point) (length (car mount)))) (setq mount m))
                ((equal point (car mount)) (ende-eval-box--fail 'ram "Ambiguous RAM mount"))))))
    (unless (and (equal (nth 2 mount) "tmpfs") (not (member "ro" (nth 3 mount)))
                 (member "rw" (nth 3 mount)) (file-accessible-directory-p ram) (file-writable-p ram)
                 (> (or (car (file-system-info ram)) 0) 0))
      (ende-eval-box--fail 'ram "A writable, size-limited tmpfs is required; no disk fallback"))
    (unless (or (member "noswap" (nth 3 mount)) (ende-eval-box--ram-swap-p))
      (ende-eval-box--fail 'swap "Use a noswap tmpfs, disable swap, or use RAM-only zram"))
    ;; Even an empty mounts.conf does not suppress Podman's host FIPS mounts.
    (when (and (file-exists-p "/proc/sys/crypto/fips_enabled")
               (not (equal "0" (string-trim (ende-eval-box--read "/proc/sys/crypto/fips_enabled")))))
      (ende-eval-box--fail 'prerequisite "Host FIPS mounts are not supported in eval containers"))
    (nth 1 mount)))

(defun ende-eval-box--private-dir (path create)
  (when (and (eq create t) (not (file-exists-p path)) (not (file-symlink-p path)))
    (with-file-modes #o700 (make-directory path)))
  (let ((attrs (file-attributes path 'integer)))
    (unless (or (and (eq create 'doctor) (null attrs))
                (and (eq t (file-attribute-type attrs)) (= (file-attribute-user-id attrs) (user-uid))
                     (= (file-modes path 'nofollow) #o700)))
      (ende-eval-box--fail 'path "Private directories must be real, user-owned and mode 0700"))))

(defun ende-eval-box--config-file (path content create)
  (when (and (eq create t) (not (file-exists-p path)) (not (file-symlink-p path)))
    (with-file-modes #o600
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region content nil path nil 'silent nil 'excl))))
  (let ((attrs (file-attributes path 'integer)))
    (unless (or (and (eq create 'doctor) (null attrs))
                (and attrs (not (file-attribute-type attrs)) (file-regular-p path)
                     (= (file-attribute-link-number attrs) 1) (= (file-attribute-user-id attrs) (user-uid))
                     (= (file-modes path) #o600) (= (file-attribute-size attrs) (string-bytes content))
                     (equal (ende-eval-box--read path) (encode-coding-string content 'utf-8-unix))))
      (ende-eval-box--fail 'path "Unexpected Podman configuration in private RAM store"))))

(defconst ende-eval-box--controllers '("cpu" "memory" "pids"))

(defun ende-eval-box--controllers-p (file)
  (and (file-readable-p file)
       (not (cl-set-difference ende-eval-box--controllers (split-string (ende-eval-box--read file)) :test #'equal))))

(defun ende-eval-box--user-runtime () (format "/run/user/%d" (user-uid)))

(defun ende-eval-box--user-bus-p ()
  ;; A socket can be 0666: privacy comes from the real, 0700 runtime directory.
  (let* ((dir (ende-eval-box--user-runtime)) (attrs (file-attributes dir 'integer)))
    (and attrs (= (file-attribute-user-id attrs) (user-uid)) (= (file-modes dir 'nofollow) #o700)
         (ende-eval-box--trusted-dirs-p (concat dir "/systemd"))
         (cl-every (lambda (name)
                     (let* ((path (concat dir name)) (socket (file-attributes path 'integer)))
                       (and socket (eq (aref (file-attribute-modes socket) 0) ?s)
                            (= (file-attribute-user-id socket) (user-uid)) (file-writable-p path))))
                   '("/bus" "/systemd/private")))))

(defun ende-eval-box--check-oci-runtime (path box)
  (when (and path (not (ende-eval-box--trusted-program-p path box)))
    (ende-eval-box--fail 'prerequisite "EVAL_OCI_RUNTIME must name a trusted absolute local executable"))
  path)

(defun ende-eval-box--select-host (box)
  (let ((parent (ende-eval-box--cgroup-parent)))
    (setf (ende-eval-box--parent box) parent
          (ende-eval-box--manager box) (cond (parent 'cgroupfs)
                                             ((and (ende-eval-box--controllers-p "/sys/fs/cgroup/cgroup.controllers")
                                                   (ende-eval-box--user-bus-p)) 'systemd))
          (ende-eval-box--program box) (ende-eval-box--resolve-program box)
          (ende-eval-box--oci-runtime box) (ende-eval-box--check-oci-runtime ende-eval-box-oci-runtime box)))
  (unless (ende-eval-box--manager box)
    (ende-eval-box--fail 'cgroup "Require a delegated cgroup v2 parent or a private local systemd user session"))
  (when (eq (ende-eval-box--manager box) 'systemd)
    ;; Controllers *available* to the user manager, not subtree_control of
    ;; this Emacs scope. The manager enables available controllers on demand.
    (let ((service (format "/sys/fs/cgroup/user.slice/user-%d.slice/user@%d.service/cgroup.controllers"
                           (user-uid) (user-uid))))
      (when (and (file-exists-p service) (not (ende-eval-box--controllers-p service)))
        (ende-eval-box--fail 'cgroup "Delegate cpu, memory and pids to the systemd user manager")))))

(defun ende-eval-box--runtime-dir (box)
  (expand-file-name (if (eq (ende-eval-box--manager box) 'systemd) "runtime-systemd" "runtime")
                    (ende-eval-box--root box)))

(defun ende-eval-box--runtime (box create)
  (let ((dir (ende-eval-box--runtime-dir box)))
    (ende-eval-box--private-dir dir create)
    (when (eq (ende-eval-box--manager box) 'systemd)
      (unless (ende-eval-box--user-bus-p)
        (ende-eval-box--fail 'cgroup "The private local systemd user session is unavailable"))
      ;; Podman and OCI helpers can address these directly via XDG_RUNTIME_DIR
      ;; even when given a bus address. Keep all other runtime files in BOX.
      (ende-eval-box--private-dir (concat dir "/systemd") create)
      (dolist (name '("/bus" "/systemd/private"))
        (let ((path (concat dir name)) (target (concat (ende-eval-box--user-runtime) name)))
          (when (and (eq create t) (not (file-attributes path))) (make-symbolic-link target path))
          (unless (or (equal (file-symlink-p path) target)
                      (and (eq create 'doctor) (not (file-attributes path))))
            (ende-eval-box--fail 'path "Unexpected host socket link in private Podman runtime")))))))

(defun ende-eval-box--conf (box)
  (expand-file-name (format "containers-%s.conf" (ende-eval-box--manager box)) (ende-eval-box--root box)))

(defun ende-eval-box--storage (box &optional create)
  "Validate BOX.  CREATE t initializes it; `doctor' allows absent entries."
  (let* ((root (ende-eval-box--root box))
         (id (ende-eval-box--verify-ram (ende-eval-box--ram box) root)))
    (when (and (ende-eval-box--mount-id box) (not (equal id (ende-eval-box--mount-id box))))
      (ende-eval-box--fail 'ram "RAM mount changed; reopen the eval box"))
    (setf (ende-eval-box--mount-id box) id)
    (when create (ende-eval-box--select-host box))
    (ende-eval-box--private-dir root create)
    (dolist (dir ende-eval-box--dirs)
      (ende-eval-box--private-dir (expand-file-name dir root) create))
    (ende-eval-box--runtime box create)
    ;; An existing empty user mounts.conf takes precedence over host subscription
    ;; mounts.  HOME itself is private to Podman, never the operator's home.
    ;; Storage is initialized before CLI flags; a missing driver emits
    ;; warnings on stderr ahead of the trusted cgroup readiness marker.
    (dolist (item '(("home/.config/containers/mounts.conf" . "")
                    ("home/.config/containers/storage.conf" . "[storage]\ndriver=\"overlay\"\n")
                    ("home/.config/containers/auth.json" . "{\"auths\":{}}\n")
                    ("home/.config/containers/registries.conf" . "credential-helpers=[\"containers-auth.json\"]\n[aliases]\ndebian=\"docker.io/library/debian\"\n")))
      (ende-eval-box--config-file (expand-file-name (car item) root) (cdr item) create))
    (ende-eval-box--config-file (ende-eval-box--conf box)
                                (format "[engine]\nlock_type=\"file\"\nevents_logger=\"none\"\ncgroup_manager=\"%s\"\n"
                                        (ende-eval-box--manager box)) create)
    (dolist (empty '("hooks" "certs"))
      (let ((dir (expand-file-name empty root)))
        (when (and (file-directory-p dir) (directory-files dir nil directory-files-no-dot-files-regexp t 1))
          (ende-eval-box--fail 'path "The OCI hooks and registry client certificate directories must be empty"))))
    (when (ende-eval-box--blocked box)
      (ende-eval-box--fail 'cleanup (format "Check removal of %s before reopening" (ende-eval-box--blocked box))))))

(defun ende-eval-box--spec (ram image)
  (setq ram (ende-eval-box--path (or ram "/mnt/ramdisk")))
  (unless (and (stringp image) (<= (length image) 255)
               (string-match-p "\\`[a-zA-Z0-9][a-zA-Z0-9._:/@-]*\\'" image)
               (not (string-match-p "//\\|:/" image)))
    (ende-eval-box--fail 'image "Expected a local Podman image name or ID"))
  (ende-eval-box--create :ram ram :image-name image :root (expand-file-name (format "ende-eval-%d" (user-uid)) ram)))

(defun ende-eval-box-doctor (ram image)
  "Check host prerequisites for RAM and IMAGE without writing or running Podman.
Return a symbol-key alist with status `ready' or `error', and the chosen
executable, explicit OCI runtime and manager when known.
Ready does not imply that Podman can run, the image exists, or effective
payload limits have been verified."
  (let (box result)
    (condition-case err
        (progn (setq box (ende-eval-box--spec ram image)) (ende-eval-box--storage box 'doctor)
               (setq result '((status . ready))))
      (ende-eval-box-error (setq result `((status . error) (code . ,(cadr err)) (message . ,(caddr err)))))
      (file-error (setq result '((status . error) (code . prerequisite) (message . "Cannot inspect local prerequisites")))))
    (append result (when (and box (ende-eval-box--program box)) `((executable . ,(ende-eval-box--program box))))
            (when (and box (ende-eval-box--oci-runtime box)) `((oci_runtime . ,(ende-eval-box--oci-runtime box))))
            (when (and box (ende-eval-box--manager box)) `((manager . ,(ende-eval-box--manager box)))))))

(defun ende-eval-box-open (ram image)
  "Open a private per-UID store on existing writable tmpfs RAM for local IMAGE.
Nil RAM means /mnt/ramdisk.  No process, pull or build is started.
Return an opaque box handle."
  (let ((box (ende-eval-box--spec ram image)))
    (ende-eval-box--storage box t)
    box))

(defun ende-eval-box-session (box)
  "Create a fresh mode-0700 session for BOX; the caller owns its lifetime."
  (ende-eval-box--storage box)
  (with-file-modes #o700
    (make-temp-file (expand-file-name "sessions/s-" (ende-eval-box--root box)) t)))

(defun ende-eval-box--environment (box)
  (let ((root (ende-eval-box--root box)))
    (append '("PATH=/usr/sbin:/usr/bin:/sbin:/bin" "LC_ALL=C.UTF-8")
            (list (concat "XDG_RUNTIME_DIR=" (ende-eval-box--runtime-dir box))
                  (concat "CONTAINERS_CONF=" (ende-eval-box--conf box)))
            (when (eq (ende-eval-box--manager box) 'systemd)
              (list (concat "DBUS_SESSION_BUS_ADDRESS=unix:path=" (ende-eval-box--user-runtime) "/bus")))
            (mapcar (lambda (p) (concat (car p) "=" (expand-file-name (cdr p) root)))
                    '(("HOME" . "home") ("TMPDIR" . "tmp")
                      ("CONTAINERS_STORAGE_CONF" . "home/.config/containers/storage.conf")
                      ("XDG_CACHE_HOME" . "home/.cache") ("XDG_CONFIG_HOME" . "home/.config")
                      ("XDG_DATA_HOME" . "home/.local/share") ("XDG_STATE_HOME" . "home/.local/state")
                      ("REGISTRY_AUTH_FILE" . "home/.config/containers/auth.json"))))))

(defun ende-eval-box--remaining (deadline)
  (let ((remaining (- deadline (float-time))))
    (unless (> remaining 0) (ende-eval-box--fail 'timeout "Deadline expired"))
    remaining))

(defun ende-eval-box--capture (buffer limit chunk)
  "Append as many raw bytes of CHUNK as fit in BUFFER; return non-nil on overflow."
  (with-current-buffer buffer
    (let ((n (min (length chunk) (- limit (buffer-size)))))
      (when (> n 0) (insert (substring chunk 0 n)))
      (< n (length chunk)))))

(defun ende-eval-box--exec (argv cwd environment deadline out-limit err-limit)
  "Run only local Podman ARGV, with closed stdin and bounded binary pipes.
Return (EXIT STDOUT STDERR OUT-CUT ERR-CUT).  On timeout/quit kill the CLI
process group; its caller also owns teardown of the named container."
  (let ((default-directory (file-name-as-directory cwd)) (read-process-output-max 65536)
        (out (generate-new-buffer " *eval stdout*")) (err (generate-new-buffer " *eval stderr*"))
        proc pipe out-cut err-cut)
    (unwind-protect
        (progn
          (ende-eval-box--remaining deadline)
          (dolist (buf (list out err)) (with-current-buffer buf (set-buffer-multibyte nil)))
          (setq pipe (make-pipe-process
                      :name "eval stderr" :buffer nil :noquery t :coding 'binary :sentinel #'ignore
                      :filter (lambda (_ bytes) (when (ende-eval-box--capture err err-limit bytes) (setq err-cut t)))))
          (let ((process-environment environment))
            (setq proc (make-process
                        :name "eval podman" :command argv :buffer nil :stderr pipe :connection-type 'pipe
                        :coding '(binary . utf-8-unix) :noquery t :sentinel #'ignore
                        :filter (lambda (_ bytes) (when (ende-eval-box--capture out out-limit bytes) (setq out-cut t))))))
          (when (process-live-p proc) (ignore-errors (process-send-eof proc)))
          (while (process-live-p proc) (accept-process-output nil (min 0.05 (ende-eval-box--remaining deadline))))
          (dolist (p (list proc pipe)) (while (accept-process-output p 0) (ende-eval-box--remaining deadline)))
          (ende-eval-box--remaining deadline)
          (list (if (eq (process-status proc) 'exit) (process-exit-status proc) 125)
                (with-current-buffer out (buffer-string)) (with-current-buffer err (buffer-string)) out-cut err-cut))
      (when (and proc (process-live-p proc))
        (ignore-errors (signal-process (- (process-id proc)) 'sigkill))
        (delete-process proc))
      (when pipe (delete-process pipe))
      (kill-buffer out) (kill-buffer err))))

(defun ende-eval-box--podman (box args deadline out-limit &optional key)
  (ende-eval-box--storage box)
  (let* ((root (ende-eval-box--root box)) (exe (ende-eval-box--program box))
         (runtime (ende-eval-box--check-oci-runtime (ende-eval-box--oci-runtime box) box))
         (env (ende-eval-box--environment box))
         (argv (append (list exe "--remote=false" "--log-level=error" (format "--cgroup-manager=%s" (ende-eval-box--manager box))
                             "--storage-driver=overlay" "--events-backend=none"
                             "--root" (expand-file-name "graph" root) "--runroot" (expand-file-name "run" root)
                             "--tmpdir" (expand-file-name "libpod" root) "--hooks-dir" (expand-file-name "hooks" root))
                       (when runtime (list (concat "--runtime=" runtime))) args)))
    (unless (ende-eval-box--trusted-program-p exe box)
      (ende-eval-box--fail 'prerequisite "The selected Podman executable is no longer trusted"))
    (condition-case nil
        (ende-eval-box--exec argv root (if key (cons (concat "ENDE_EVAL_API_KEY=" key) env) env)
                             deadline out-limit ende-eval-box--stderr-bytes)
      (file-error (ende-eval-box--fail 'launch "Cannot execute local Podman")))))

(defun ende-eval-box--image-command (box args deadline failure)
  "Run a Podman command returning a single full image ID."
  (pcase-let ((`(,code ,raw ,_ ,cut ,_) (ende-eval-box--podman box args deadline 128)))
    (unless (zerop code) (ende-eval-box--fail 'image failure))
    (let ((id (string-remove-prefix "sha256:" (string-trim raw))) (case-fold-search nil))
      (unless (and (not cut) (string-match-p "\\`[a-f0-9]\\{64\\}\\'" id))
        (ende-eval-box--fail 'image "Podman did not return a full image content ID"))
      id)))

(defun ende-eval-box--resolve-image (box deadline)
  (ende-eval-box--image-command
   box (list "image" "inspect" "--format={{.ID}}" "--" (ende-eval-box--image-name box)) deadline
   "Cannot inspect local image in the RAM store; prepare it with ende-eval-box-build"))

(defun ende-eval-box--image (box deadline)
  (or (ende-eval-box--id box)
      (setf (ende-eval-box--id box) (ende-eval-box--resolve-image box deadline))))

(defun ende-eval-box-image-id (box)
  "Resolve BOX's local image once to an immutable 64-hex content ID; never pull."
  (ende-eval-box--storage box)
  (ende-eval-box--image box (+ (float-time) 30)))

(defun ende-eval-box--resource-args ()
  (list "--cpus=1" (format "--memory=%d" ende-eval-box--memory) (format "--memory-swap=%d" ende-eval-box--memory)
        (format "--pids-limit=%d" ende-eval-box--pids)))

(defun ende-eval-box--recipe (containerfile)
  "Read (BASE SHELL-COMMAND WORKDIR) from the supported subset of CONTAINERFILE."
  (setq containerfile (ende-eval-box--path (expand-file-name containerfile)))
  (let ((attrs (file-attributes containerfile 'integer)))
    (unless (and attrs (not (file-attribute-type attrs)) (file-regular-p containerfile)
                 (member (file-attribute-user-id attrs) (list 0 (user-uid)))
                 (zerop (logand (file-modes containerfile) #o022))
                 (<= 1 (file-attribute-size attrs) 65536))
      (ende-eval-box--fail 'build "Expected a trusted regular Containerfile of at most 64 KiB")))
  (let* ((raw (ende-eval-box--read containerfile))
         (case-fold-search t)
         (lines (cl-remove-if (lambda (line) (string-match-p "\\`[ \t]*\\(?:#\\|\\'\\)" line))
                              (split-string raw "\n" t)))
         (body (string-replace "\\\n" "" (string-join lines "\n"))))
    (unless (and (string-match-p "\\`[\n\t -~]+\\'" raw)
                 (not (string-match-p "^[ \t]*#[ \t]*\\(?:escape\\|syntax\\|check\\)[ \t]*=" raw))
                 (let ((case-fold-search nil))
                   (string-match
                    (rx string-start
                        "FROM " (group (any "a-z0-9") (* (any "a-z0-9._/-")) ":" (+ (any "a-zA-Z0-9._-"))) "\n"
                        "RUN " (group (any "a-zA-Z/") (* nonl)) "\n"
                        "WORKDIR " (group (+ "/" (any "a-zA-Z0-9_") (* (any "a-zA-Z0-9._-"))))
                        string-end) body)))
      (ende-eval-box--fail 'build "Require one tagged FROM, one shell RUN and one absolute WORKDIR"))
    (list (match-string 1 body) (match-string 2 body) (match-string 3 body))))

(defun ende-eval-box--cgroup-parent ()
  "Find an already delegated cgroup v2 ancestor; never change host delegation."
  (let ((membership (split-string (ende-eval-box--read "/proc/self/cgroup") "\n" t)))
    (when (and (length= membership 1) (string-prefix-p "0::/" (car membership)))
      (let ((path (substring (car membership) 3)))
        (when (equal path (expand-file-name path))
          (catch 'found
            (while (not (equal path "/"))
              (let* ((dir (concat "/sys/fs/cgroup" path))
                     (file (concat dir "/cgroup.subtree_control")))
                (when (and (file-writable-p dir) (ende-eval-box--controllers-p file))
                  (throw 'found path)))
              (setq path (directory-file-name (file-name-directory path))))))))))

(defconst ende-eval-box--ready "ende-eval-ready\n")
(defconst ende-eval-box--check-limits
  (concat "ok() { IFS= read -r cg </proc/self/cgroup && [ \"$cg\" = '0::/' ] && "
          "d=/sys/fs/cgroup && "
          "read -r q p <\"$d/cpu.max\" && [ \"$q\" = \"$p\" ] && [ \"$q\" -gt 0 ] && "
          "read -r m <\"$d/memory.max\" && [ \"$m\" = \"$1\" ] && "
          "read -r s <\"$d/memory.swap.max\" && [ \"$s\" = 0 ] && "
          "read -r n <\"$d/pids.max\" && [ \"$n\" = \"$2\" ] && "
          "for f in cpu.max memory.max memory.swap.max pids.max; do [ ! -w \"$d/$f\" ] || return 1; done; }; "
          "ok \"$1\" \"$2\" 2>/dev/null || { echo ende-eval-cgroup >&2; exit 125; }; "
          "shift 2; umask 077; printf '%s\\n' ende-eval-ready >&2; exec \"$@\"")
  "Trusted entrypoint fragment, inside the payload's own private cgroup.
Payload argv is positional data, not interpolated into this check.")

(defun ende-eval-box--session-path (box path)
  "Require PATH to be a directory in a private session of BOX."
  (let* ((base (file-name-as-directory (expand-file-name "sessions" (ende-eval-box--root box))))
         (parts (and (string-prefix-p base path) (split-string (substring path (length base)) "/" t))))
    (unless (and parts (string-prefix-p "s-" (car parts)))
      (ende-eval-box--fail 'path "Bind sources must be directories in private box sessions"))
    (let ((session (concat base (car parts))) (dir path))
      (ende-eval-box--private-dir session nil)
      (while (not (equal dir session))
        (let ((attrs (file-attributes dir 'integer)))
          (unless (and (eq t (file-attribute-type attrs)) (= (file-attribute-user-id attrs) (user-uid)))
            (ende-eval-box--fail 'path "Expected a user-owned session subdirectory")))
        (setq dir (directory-file-name (file-name-directory dir))))
      session)))

(defun ende-eval-box--scan (role path deadline)
  "Check the shape of one bind tree, without opening any staged file.
In particular, read-only binds do not prevent connecting to Unix sockets."
  ;; Names in a staged tree are data, not requests for Emacs file handlers.
  (let ((file-name-handler-alist nil) (pending (list path)) (remaining 100000)
        (state-bytes 0) worker (case-fold-search nil))
    (while pending
      (ende-eval-box--remaining deadline)
      (dolist (entry (directory-files-and-attributes (pop pending) t directory-files-no-dot-files-regexp
                                                     t 'integer (1+ remaining)))
        (let* ((file (car entry)) (attrs (cdr entry)) (name (file-name-nondirectory file))
               (type (file-attribute-type attrs)))
          (when (< (cl-decf remaining) 0) (ende-eval-box--fail 'limit "Too many entries in a bind mount"))
          (when (zerop (logand remaining 127)) (ende-eval-box--remaining deadline))
          (unless (and attrs (= (file-attribute-user-id attrs) (user-uid))
                       (cond ((eq type t) (memq role '(src state)))
                             ((and (null type) (= (aref (file-attribute-modes attrs) 0) ?-)
                                   (= (file-attribute-link-number attrs) 1))
                              (pcase role
                                ('runner (and (string-suffix-p ".el" name)
                                              (not (member name ende-eval-box--worker-files))))
                                ('harness (member name ende-eval-box--worker-files))
                                (_ t)))))
            (ende-eval-box--fail 'path "Unexpected entry in bind tree (links and special files are forbidden)"))
          (when (and (eq role 'state) (null type)
                     (> (cl-incf state-bytes (file-attribute-size attrs)) ende-eval-box--state-bytes))
            (ende-eval-box--fail 'limit "Provider state exceeds 128 MiB"))
          (when (eq type t) (push file pending))
          (when (equal name "ende-eval-worker.el") (setq worker t)))))
    (when (and (eq role 'harness) (not worker))
      (ende-eval-box--fail 'path "The worker-only harness must contain ende-eval-worker.el"))))

(defun ende-eval-box--bind (path dest writable)
  (format "--mount=type=bind,src=%s,dst=%s,%s,bind-nonrecursive,bind-propagation=rprivate,nodev,nosuid,noexec,relabel=shared"
          path dest (if writable "rw" "ro")))

(defun ende-eval-box--mount-args (box kind runner harness source state deadline)
  (let ((roles (pcase kind ('bash '(src)) ('tool '(runner harness src))
                      ('round '(runner harness state)) (_ '(runner harness))))
        seen mounts)
    (pcase-dolist (`(,role . ,arg) `((runner . ,runner) (harness . ,harness) (src . ,source) (state . ,state)))
      (when (or arg (memq role roles))
        (let ((path (ende-eval-box--path arg)))
          (ende-eval-box--session-path box path)
          (when (cl-some (lambda (p) (or (equal p path) (ende-eval-box--below p path)
                                         (ende-eval-box--below path p))) seen)
            (ende-eval-box--fail 'path "Use distinct non-overlapping role directories"))
          (push path seen)
          (when (memq role roles)
            (when (eq role 'state) (ende-eval-box--private-dir path nil))
            (ende-eval-box--scan role path deadline)
            (push (ende-eval-box--bind path (concat "/" (symbol-name role)) (eq role 'state)) mounts)))))
    (nreverse mounts)))

(defun ende-eval-box--check-key (json key)
  ;; Compare canonical JSON too: credentials containing quotes/backslashes
  ;; must not pass through as escapes in a request file or a worker reply.
  (when (and key (or (string-search key json)
                     (string-search (substring (json-serialize key) 1 -1) json)))
    (ende-eval-box--fail 'credential "Credential in request or reply")))

(defun ende-eval-box--request (kind request seconds max-bytes key)
  "Return a validated worker JSON string or the single literal Bash argv item."
  (unless (memq kind '(preflight round scripted tool bash))
    (ende-eval-box--fail 'request "Unknown worker kind"))
  (unless (and (integerp seconds) (<= 1 seconds ende-eval-box--max-seconds)
               (natnump max-bytes) (<= max-bytes ende-eval-box--max-bytes))
    (ende-eval-box--fail 'limit "Require 1..3600 seconds and 0..8 MiB stdout"))
  (unless (if (eq kind 'round)
              (and (stringp key) (<= 1 (string-bytes key) 16384) (not (string-match-p "[[:cntrl:]]" key)))
            (null key))
    (ende-eval-box--fail 'credential "Only a live round accepts and requires an explicit API key"))
  (unless (and (proper-list-p request)
               (cl-every (lambda (p) (and (consp p) (symbolp (car p)) (car p) (not (keywordp (car p))))) request)
               (= (length request) (length (delete-dups (mapcar #'car request))))
               (or (not (assq 'op request)) (equal (alist-get 'op request) (symbol-name kind))))
    (ende-eval-box--fail 'request "Expected a symbol-key JSON object for this worker kind"))
  (if (eq kind 'bash)
      (pcase (alist-get 'args request)
        (`((command . ,(and (pred stringp) command)))
         (unless (and (<= 1 (string-bytes command) 65536) (not (string-search "\0" command)))
           (ende-eval-box--fail 'request "Bash command must be nonempty, NUL-free and at most 64 KiB"))
         command)
        (_ (ende-eval-box--fail 'request "Bash args must contain exactly a command string")))
    (unless (assq 'op request) (push (cons 'op (symbol-name kind)) request))
    (unless (assq 'seconds request) (push (cons 'seconds seconds) request))
    (unless (and (integerp (alist-get 'seconds request)) (<= 1 (alist-get 'seconds request) seconds))
      (ende-eval-box--fail 'limit "Worker deadline must fit the call deadline"))
    (when (eq kind 'tool)
      (unless (assq 'max_bytes request) (push (cons 'max_bytes max-bytes) request))
      (unless (and (natnump (alist-get 'max_bytes request)) (<= (alist-get 'max_bytes request) max-bytes))
        (ende-eval-box--fail 'limit "Worker output budget must fit the call budget")))
    (let ((json (condition-case nil (json-serialize request :null-object :null :false-object :false)
                  (error (ende-eval-box--fail 'request "Request is not JSON")))))
      (when (> (string-bytes json) ende-eval-box--max-bytes)
        (ende-eval-box--fail 'limit "Worker JSON input exceeds 8 MiB"))
      (ende-eval-box--check-key json key)
      json)))

(defun ende-eval-box--run-args (box name deadline)
  (let ((parent (ende-eval-box--parent box)))
    (append
     (list "run" "--name" name "--pull=never"
           "--ipc=private" "--pid=private" "--uts=private" "--hostname=ende-eval" "--user=0:0"
           "--security-opt=no-new-privileges" "--ulimit=core=0:0" "--ulimit=nofile=1024:1024"
           "--cgroups=no-conmon" "--cgroupns=private" (format "--timeout=%d" (ceiling (ende-eval-box--remaining deadline)))
           "--stop-timeout=0" "--log-driver=none" "--sdnotify=ignore" "--no-healthcheck" "--image-volume=ignore"
           "--unsetenv-all" "--http-proxy=false" "--no-hosts")
     (ende-eval-box--resource-args)
     (when parent (list (concat "--cgroup-parent=" parent))))))

(defun ende-eval-box--guard-args (image &optional merge-stderr)
  (list "--entrypoint=/bin/sh" "--" image "-c"
        (if merge-stderr (concat ende-eval-box--check-limits " 2>&1") ende-eval-box--check-limits) "ende-eval"
        (number-to-string ende-eval-box--memory) (number-to-string ende-eval-box--pids)))

(defun ende-eval-box--worker-args (box name kind mounts input image deadline command)
  (let ((repo (memq kind '(tool bash))) (live (eq kind 'round)))
    (append
     (ende-eval-box--run-args box name deadline)
     (list "--rm" "--read-only" "--read-only-tmpfs=false" "--cap-drop=ALL"
           "--tmpfs=/tmp:rw,noexec,nosuid,nodev,size=64m,mode=1777"
           "--tmpfs=/home/eval:rw,noexec,nosuid,nodev,size=32m,mode=0700" "--shm-size=8m"
           "--env=PATH=/usr/bin:/bin" "--env=LC_ALL=C.UTF-8"
           "--env=HOME=/home/eval" "--env=TMPDIR=/tmp" (if repo "--workdir=/src" "--workdir=/home/eval"))
     (if live '("--network=slirp4netns:allow_host_loopback=false" "--env=ENDE_EVAL_API_KEY")
       '("--network=none"))
     (unless repo (list (format "--ulimit=fsize=%d:%d" ende-eval-box--state-bytes ende-eval-box--state-bytes)))
     mounts (when input (list (ende-eval-box--bind input "/input.json" nil)))
     (ende-eval-box--guard-args image (eq kind 'bash))
     (if (eq kind 'bash) (list "/bin/bash" "--noprofile" "--norc" "-c" command)
       '("emacs" "-Q" "--batch" "-L" "/runner" "-L" "/harness" "-l" "ende-eval-worker" "-f" "ende-eval-worker-batch")))))

(defun ende-eval-box--text (raw cut)
  (when (and cut (> (length raw) 0))
    (setq raw (substring raw 0 (ende-browse--utf8-end raw))))
  (ende-browse-unicode-text (decode-coding-string raw 'utf-8-unix)))

(defun ende-eval-box--prefix (text limit)
  ;; Replacing invalid bytes can grow text beyond the original pipe budget.
  (cond ((<= (string-bytes text) limit) text) ((zerop limit) "")
        (t (ende-eval-box--text (substring (encode-coding-string text 'utf-8-unix) 0 limit) t))))

(defun ende-eval-box--wire-limit (kind max-bytes)
  ;; A tool result is an exact string, not a cut through its JSON encoding.
  ;; Each byte can need six bytes (e.g. \\u0000), plus two quotes and LF.
  (if (eq kind 'tool) (+ 3 (* 6 max-bytes)) max-bytes))

(defun ende-eval-box--json-reply (kind raw max-bytes key)
  (let ((text (decode-coding-string raw 'utf-8-unix)))
    (unless (equal text (ende-browse-unicode-text text))
      (ende-eval-box--fail 'protocol "Worker reply is not UTF-8"))
    (let ((reply (condition-case nil
                     (json-parse-string text :object-type 'alist :array-type 'array :null-object :null :false-object :false)
                   (error (ende-eval-box--fail 'protocol "Expected exactly one complete JSON value")))))
      (cond ((eq kind 'tool)
             (unless (stringp reply) (ende-eval-box--fail 'protocol "Expected a JSON string from tool worker"))
             (when (> (string-bytes reply) max-bytes) (ende-eval-box--fail 'limit "Decoded tool reply exceeds its byte budget")))
            ((not (listp reply)) (ende-eval-box--fail 'protocol "Expected a JSON object from provider worker"))
            (key (ende-eval-box--check-key (json-serialize reply :null-object :null :false-object :false) key)))
      reply)))

(defun ende-eval-box--require-ready (code err)
  ;; 125..127 are also ordinary Bash statuses.  Only the trusted entrypoint
  ;; can precede the payload on this pipe; never expose setup diagnostics.
  (unless (string-prefix-p ende-eval-box--ready err)
    (if (and (= code 125) (string-search "ende-eval-cgroup" err))
        (ende-eval-box--fail 'cgroup "Effective private CPU, memory, swap or PID limits not enforced")
      (ende-eval-box--fail 'launch "Cannot start isolated payload; check image, cgroup delegation and Podman setup"))))

(defun ende-eval-box--reply (kind result max-bytes key)
  (pcase-let ((`(,code ,raw ,err ,out-cut ,_) result))
    (ende-eval-box--require-ready code err)
    (cond
     ((eq kind 'bash) (ende-eval-box--prefix (ende-eval-box--text raw out-cut) max-bytes))
     ((not (zerop code)) (ende-eval-box--fail 'worker (format "Isolated worker exited with status %d" code)))
     (out-cut (ende-eval-box--fail 'limit "Worker JSON exceeds its wire byte budget"))
     (t (ende-eval-box--json-reply kind raw max-bytes key)))))

(defun ende-eval-box--remove (box name)
  ;; Conmon has its own process group.  Killing the CLI is not a teardown.
  ;; Its --timeout is also a backstop if the supervisor itself disappears.
  (let ((inhibit-quit t))
    (unless (condition-case nil
                (zerop (car (ende-eval-box--podman box (list "rm" "--force" "--ignore" "--time=0" "--" name)
                                                   (+ (float-time) ende-eval-box--cleanup-seconds) 256)))
              (error nil))
      (setf (ende-eval-box--blocked box) name)
      (ende-eval-box--fail 'cleanup (format "Cannot confirm removal of %s in the RAM store; stop evaluation" name)))))

(defun ende-eval-box--with-container (box input action)
  "Call ACTION with a fresh name and optional INPUT file, then clean up."
  (let* ((dir (with-file-modes #o700 (make-temp-file (expand-file-name "io/ende-eval-" (ende-eval-box--root box)) t)))
         (name (file-name-nondirectory dir))
         (file (and input (expand-file-name "input.json" dir))))
    (unwind-protect
        (progn
          (when file (ende-eval-box--config-file file input t))
          (unwind-protect (funcall action name file)
            (ende-eval-box--remove box name)))
      (ende-sandbox--delete-tree dir))))

(defun ende-eval-box--build-run (box name id deadline &optional command workdir)
  "Run a guarded offline probe or execute COMMAND and create WORKDIR in ID."
  (let* ((args (append
                (ende-eval-box--run-args box name deadline)
                (if command
                    '("--network=private" "--env=PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin" "--env=HOME=/root")
                  '("--rm" "--network=none" "--read-only" "--read-only-tmpfs=false" "--cap-drop=ALL"))
                (ende-eval-box--guard-args id)
                (if command
                    ;; Package files must not inherit the worker's private umask.
                    (list "/bin/sh" "-c" "umask 022 && /bin/sh -c \"$1\" && mkdir -p -- \"$2\"" "ende-build" command workdir)
                  '("/bin/true"))))
         (result (ende-eval-box--podman box args deadline 0)))
    (ende-eval-box--require-ready (car result) (nth 2 result))
    (unless (zerop (car result))
      (ende-eval-box--fail 'build (if command "Eval image installation failed" "Offline base image probe failed")))))

(defun ende-eval-box--probe-base (box base deadline)
  "Pull BASE anonymously and return its ID after an offline limit check."
  (let* ((root (ende-eval-box--root box))
         ;; A tag like dir:foo must not select a local file transport.
         (pull (list "pull" "--quiet" "--authfile" (expand-file-name "home/.config/containers/auth.json" root)
                     "--cert-dir" (expand-file-name "certs" root) "--" (concat "docker://" base)))
         (id (ende-eval-box--image-command box pull deadline "Cannot pull anonymous base image in the RAM store"))
         (end (min deadline (+ (float-time) 30))))
    (ende-eval-box--with-container box nil (lambda (name _) (ende-eval-box--build-run box name id end)))
    id))

(defun ende-eval-box--startup (box id deadline)
  "Read (ENTRYPOINT CMD WORKDIR) from the local image ID."
  (pcase-let* ((args (list "image" "inspect" "--format={{json .Config}}" "--" id))
               (`(,code ,raw ,_ ,cut ,_) (ende-eval-box--podman box args deadline 65536))
               (config (and (zerop code) (not cut)
                            (ignore-errors (json-parse-string (decode-coding-string raw 'utf-8-unix) :null-object nil))))
               (entry (and (hash-table-p config) (or (gethash "Entrypoint" config) [])))
               (cmd (and (hash-table-p config) (or (gethash "Cmd" config) []))))
    ;; An empty pair cannot override the installer's command at commit time.
    (unless (and (vectorp entry) (cl-every #'stringp entry) (vectorp cmd) (cl-every #'stringp cmd)
                 (or (length> entry 0) (length> cmd 0)))
      (ende-eval-box--fail 'image "Cannot determine image startup command"))
    (list entry cmd (gethash "WorkingDir" config))))

(defun ende-eval-box--install (box base command workdir deadline)
  (pcase-let ((`(,entry ,cmd ,_) (ende-eval-box--startup box base deadline)))
    (let ((id (ende-eval-box--with-container
               box nil
               (lambda (name _)
                 (ende-eval-box--build-run box name base deadline command workdir)
                 (ende-eval-box--image-command
                  box (list "commit" "--quiet" "--change" (concat "ENTRYPOINT " (json-serialize entry))
                            "--change" (concat "CMD " (json-serialize cmd)) "--change" (concat "WORKDIR " workdir)
                            "--" name)
                  deadline "Cannot commit the eval image")))))
      (unless (equal (ende-eval-box--startup box id deadline) (list entry cmd workdir))
        (ende-eval-box--fail 'image "Committed image has unexpected startup settings"))
      id)))

(defun ende-eval-box-build (box containerfile)
  "Build BOX's image from trusted local CONTAINERFILE and return its full ID.
Only the anonymous base pull and package installation may download.  Require
one CPU, 512 MiB, zero swap and 128 tasks both offline and at installation."
  (ende-eval-box--storage box)
  (pcase-let* ((`(,from ,command ,workdir) (ende-eval-box--recipe containerfile))
               (deadline (+ (float-time) ende-eval-box--max-seconds))
               (base (ende-eval-box--probe-base box from deadline))
               (id (ende-eval-box--install box base command workdir deadline))
               (tag (list "tag" "--" id (ende-eval-box--image-name box))))
    ;; Don't publish the tag until the committed configuration has been checked.
    (setf (ende-eval-box--id box) nil)
    (unless (and (zerop (car (ende-eval-box--podman box tag deadline 0)))
                 (equal id (ende-eval-box--resolve-image box deadline)))
      (ende-eval-box--fail 'image "Cannot verify the eval image tag"))
    (setf (ende-eval-box--id box) id)))

(defun ende-eval-box-call (box kind runner harness source state request seconds max-bytes &optional key)
  "Run one disposable KIND worker in BOX against private session directories.
RUNNER (pinned *.el), HARNESS (worker only), SOURCE (eligible export) and
STATE (0700 provider archive directory) must not overlap.  Unused directories
may be nil.  Only `round' takes a KEY and has network access; `scripted' and
`preflight' are offline.  Repository workers get no archive or credential.
REQUEST is a symbol-key JSON object.  The /input.json protocol supplies `op'
and `seconds', plus `max_bytes' for `tool'.  Bash receives only args.command.
Return a JSON object for providers, the decoded JSON string for `tool', or
the raw bounded stdout and stderr together for `bash' (without exit markup).
SECONDS includes setup and work; teardown has a separate bounded grace.
MAX-BYTES bounds the provider wire reply or the returned tool/Bash text.  Signal
`ende-eval-box-error' with (CODE MESSAGE) on isolation or protocol errors."
  (let* ((start (float-time)) (payload (ende-eval-box--request kind request seconds max-bytes key))
         (deadline (+ start seconds)))
    (ende-eval-box--storage box)
    (let ((mounts (ende-eval-box--mount-args box kind runner harness source state deadline))
          (image (ende-eval-box--image box deadline)))
      (ende-eval-box--with-container
       box (unless (eq kind 'bash) payload)
       (lambda (name input)
         (let* ((args (ende-eval-box--worker-args box name kind mounts input image deadline payload))
                (result (ende-eval-box--podman box args deadline (ende-eval-box--wire-limit kind max-bytes) key)))
           (prog1 (ende-eval-box--reply kind result max-bytes key)
             (ende-eval-box--remaining deadline))))))))

(provide 'ende-eval-box)
;;; ende-eval-box.el ends here
