;;; ende-factory-placement.el --- Evidence for private factory placement -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Registration resolves policy.  Recovery does not: it checks the recorded
;; path bindings and the same authored block scopes (or imported bytes).
;; In particular it never opens a path newly mentioned by an edited source.

;;; Code:

(require 'ende-chat-config)

(defun ende-factory-placement-true (path)
  "Resolve local PATH without dispatching through a link to a remote handler."
  (when (file-remote-p path) (user-error "Factory storage requires local paths"))
  (let ((true (let ((file-name-handler-alist nil)) (file-truename path))))
    (when (file-remote-p true) (user-error "Factory storage requires local paths"))
    true))

(defun ende-factory-placement-binding (selected true &optional directory base)
  "Describe SELECTED, its canonical target TRUE and both containing trees.
For a DIRECTORY bind the directory itself, not its enclosing checkout.
Preserve the original spelling and BASE if expansion changed the name."
  (let* ((base (or base default-directory)) (named (directory-file-name (expand-file-name selected base)))
         (target (directory-file-name true))
         (tree (ende-factory-placement-true (if directory named (file-name-directory named)))))
    (unless (equal target (directory-file-name (ende-factory-placement-true named)))
      (user-error "Factory path changed during certification; re-register"))
    (list named target tree (file-attribute-file-identifier (file-attributes tree))
          (file-attribute-file-identifier (file-attributes (if directory target (file-name-directory target))))
          (unless (equal named (directory-file-name selected)) (list selected base)))))

(defun ende-factory-placement-roots (env)
  "Return ENV's document, bound role and reachable delegate checkout roots.
Only during certification also retain their selected spellings."
  (let* ((registry (plist-get env :registry))
         (policies (cons (plist-get env :access-policy)
                         (mapcar (lambda (role) (alist-get (cdr role) registry)) (plist-get (plist-get env :factory) :roles))))
         roots)
    (dolist (policy policies)
      (dolist (p (cons policy (mapcar #'cdr (ende-chat-config-reachable-agents policy (plist-get policy :spawn-agent-config) registry))))
        (when-let* ((root (plist-get p :root)))
          (push (if ende-chat-config--placement-observer
                    (pcase-let ((`(,raw ,base) (plist-get p :selected-root))) (ende-factory-placement-binding raw root t base))
                  root) roots))))
    (delete-dups roots)))

(defun ende-factory-placement-org-mode ()
  "Initialize a temporary inspection buffer using only its own Org options."
  ;; `org-collect-keywords' follows SETUPFILE even with startup inhibited
  ;; and mode hooks delayed.  Keep local heading/tag syntax, not external IO.
  (cl-letf (((symbol-function 'org-file-contents) #'ignore))
    (delay-mode-hooks (org-mode))))

(defun ende-factory-placement--inspect (file all &optional visit expected)
  "Fingerprint the document scope, or ALL scopes, of saved FILE.
At registration VISIT each distinct environment.  At recovery never run
that resolver: EXPECTED is (TEXT-HASH SCOPE-HASH) from certification."
  (with-temp-buffer
    (setq default-directory (file-name-directory file))
    (when ende-chat-config--check-input (funcall ende-chat-config--check-input file (ende-factory-placement-true file)))
    (insert-file-contents file)
    (let ((text (secure-hash 'sha256 (current-buffer)))
          (org-element-use-cache nil) (org-inhibit-startup t))
      (if (and expected (equal text (car expected))) expected
        ;; Not a visiting buffer: no file-local policy or shared Org cache.
        (ende-factory-placement-org-mode)
        (let* ((tree (org-element-parse-buffer 'element)) (blocks (ende-chat-config--local-blocks tree))
               (parents (make-hash-table :test #'eq)) (indices (make-hash-table :test #'eq))
               nodes (index 0) scopes)
          (when all
            (maphash (lambda (node _) (unless (eq tree node) (push node nodes))) blocks)
            (setq nodes (sort nodes (lambda (a b) (< (org-element-property :begin a) (org-element-property :begin b))))))
          (dolist (node (cons tree nodes))
            (let ((parent (org-element-lineage node '(headline))))
              ;; Ancestors without an authored block cannot affect placement.
              (while (and parent (not (gethash parent blocks))) (setq parent (org-element-lineage parent '(headline))))
              (puthash node parent parents)
              (puthash node (cl-incf index) indices)
              (push (list (gethash parent indices) (eq node tree)
                          (mapcar (lambda (b) (list (org-element-property :parameters b) (ende-chat-config--block-source b)))
                                  (gethash node blocks))) scopes)
              (when visit
                (funcall visit (ende-chat-config-resolve-environment tree parents (unless (eq node tree) node) blocks)))))
          (let* ((print-length nil) (print-level nil) (print-circle nil) (print-escape-newlines t)
                 (digest (secure-hash 'sha256 (prin1-to-string scopes))))
            (when (and expected (not (equal digest (cadr expected))))
              (user-error "Factory policy scopes changed in %s; re-register" file))
            (list text digest)))))))

(defun ende-factory-placement-collect (config inputs config-env)
  "Collect placement evidence from explicit CONFIG and INPUTS bindings.
CONFIG-ENV is called with the very document environment used for certification."
  (let* ((paths (cons config inputs)) current documents imports roots
         (ende-chat-config--placement-observer
          (lambda (from spelling true digest)
            (let ((binding (ende-factory-placement-binding (car spelling) true nil (cadr spelling))))
              (cl-pushnew binding paths :test #'equal)
              (cl-pushnew (list (or from current) (car binding) true digest) imports :test #'equal)))))
    (cl-labels ((visit (env) (setq roots (nconc (ende-factory-placement-roots env) roots)))
                (scan (file all callback)
                  (setq current file)
                  (push (cons file (cons all (ende-factory-placement--inspect file all callback))) documents)))
      (scan (car config) nil (lambda (env) (visit env) (funcall config-env env)))
      (dolist (file (delete-dups (mapcar #'car inputs))) (scan file t #'visit)))
    (list :selected-bases t :paths paths :documents documents :imports imports :roots (delete-dups roots))))

(defun ende-factory-placement-current-p (placement)
  "Whether PLACEMENT accounts for every selected resolver base."
  (or (plist-get placement :selected-bases)
      ;; Older certificates used the target directory even for a selected
      ;; symlink.  Unaliased evidence still describes the same resolution.
      (cl-every (lambda (b) (equal (file-name-directory (car b)) (file-name-directory (cadr b))))
                (plist-get placement :paths))))

(defun ende-factory-placement-names (placement key)
  "Return selected and canonical names from PLACEMENT's bindings under KEY."
  (delete-dups (cl-loop for binding in (plist-get placement key) append (list (car binding) (cadr binding)))))

(defun ende-factory-placement-check (placement &optional renewal)
  "Revalidate registered PLACEMENT, without resolving any config imports.
At clean registration, RENEWAL has already checked its explicitly selected
documents and imports.  Their old byte digests need not match new policy."
  (unless (ende-factory-placement-current-p placement)
    (user-error "Factory certificate lacks selected path bases; re-register"))
  (let ((process-environment (default-value 'process-environment)))
    (dolist (key '(:paths :roots))
      (dolist (b (plist-get placement key))
        (let* ((spelling (nth 5 b)) (raw (or (car spelling) (car b))) (base (cadr spelling)))
          ;; Even an unchanged ~/path may now select an outsider.  Compare
          ;; the expansion BEFORE asking for its truename or reading it.
          (unless (and (equal (car b) (directory-file-name (expand-file-name raw base)))
                       (equal b (ende-factory-placement-binding raw (cadr b) (eq key :roots) base)))
            (user-error "Factory source or checkout tree changed; re-register"))))))
  (pcase-dolist (`(,file ,all . ,digests) (plist-get placement :documents))
    (unless (cl-some (lambda (doc) (and (or (not all) (cadr doc)) (equal file (car doc))))
                     (plist-get renewal :documents))
      (ende-factory-placement--inspect file all nil digests)))
  ;; Only read these literal endpoints, after checking the bindings above.
  ;; A new edge necessarily changes an authored block or an import digest.
  (pcase-dolist (`(,_ ,named ,file ,hash) (plist-get placement :imports))
    (unless (cl-find named (plist-get renewal :imports) :key #'cadr :test #'equal)
      (when ende-chat-config--check-input (funcall ende-chat-config--check-input named file))
      (with-temp-buffer
        (insert-file-contents-literally file nil 0 (1+ ende-chat-config--max-import-bytes))
        (unless (equal hash (secure-hash 'sha256 (current-buffer)))
          (user-error "Factory import changed in %s; re-register" file))))))

(provide 'ende-factory-placement)
;;; ende-factory-placement.el ends here
