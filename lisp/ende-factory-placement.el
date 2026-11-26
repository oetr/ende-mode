;;; ende-factory-placement.el --- Inspect approved factory scopes -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only explicit registration visits every configured scope of its inputs.
;; Receipts need neither these documents nor their policy imports.

;;; Code:

(require 'ende-chat-config)

(defun ende-factory-placement-true (path)
  "Resolve local PATH without dispatching through a link to a remote handler."
  (when (file-remote-p path) (user-error "Factory storage requires local paths"))
  (let ((true (let ((file-name-handler-alist nil)) (file-truename path))))
    (when (file-remote-p true) (user-error "Factory storage requires local paths"))
    true))

(defun ende-factory-placement-policies (env)
  "Return ENV's document, bound role and reachable delegate policies."
  (let* ((registry (plist-get env :registry))
         (policies (cons (plist-get env :access-policy)
                         (mapcar (lambda (role) (alist-get (cdr role) registry))
                                 (plist-get (plist-get env :factory) :roles)))))
    (delete-dups (append policies
                         (cl-loop for policy in policies append
                                  (mapcar #'cdr (ende-chat-config-reachable-agents
                                                 policy (plist-get policy :spawn-agent-config) registry)))))))

(defun ende-factory-placement--check-tool (files tool root)
  "Refuse FILES reachable through TOOL's grants at ROOT in either case mode."
  (let ((context (ende-tools--prepare-path-context tool root)))
    ;; Dispatch can drop project exclusions.  Case folding can widen either
    ;; an include or an exclude, so check the complete grant in each mode.
    (setf (plist-get context :excluded) nil)
    (dolist (fold '(nil t))
      (setf (plist-get context :case-fold) fold)
      (dolist (file files)
        (when (ende-tools--matching-path-scopes context file t)
          (user-error "Factory storage %s is accessible to %s; choose a location outside its grants"
                      file tool))))))

(defun ende-factory-placement-check-grants (files policies)
  "Refuse FILES exposed by the active file grants of POLICIES."
  (dolist (policy policies)
    (let ((ende-tools--access-config policy) (root (plist-get policy :root)))
      (dolist (tool (plist-get policy :active-tools))
        (when (and (eq 'file (ende-tool-resource-kind (ende-tool--find tool)))
                   (alist-get tool (plist-get policy :tool-resources)))
          (ende-factory-placement--check-tool files tool root))))))

(defun ende-factory-placement-org-mode ()
  "Initialize a temporary inspection buffer using only its own Org options."
  ;; Even with startup inhibited, `org-collect-keywords' follows SETUPFILE.
  (cl-letf (((symbol-function 'org-file-contents) #'ignore))
    (delay-mode-hooks (org-mode))))

(defun ende-factory-placement--check-binding (binding guard)
  "Check that BINDING still selects its approved file and apply GUARD."
  (unless (equal (car binding) (ende-factory-placement-true (cdr binding)))
    (user-error "Factory path %s no longer selects %s; re-register the input" (cdr binding) (car binding)))
  (funcall guard (cdr binding) (car binding)))

(defun ende-factory-placement-resolve (binding guard tree parents node &optional blocks)
  "Resolve NODE in TREE and PARENTS from BINDING's selected spelling.
BINDING is (CANONICAL . SELECTED).  Use GUARD before reading any import;
BLOCKS is an optional shared index of authored configuration blocks."
  (let ((default-directory (file-name-directory (cdr binding)))
        (buffer-file-name (cdr binding))
        (process-environment (default-value 'process-environment))
        (ende-chat-config--check-input guard))
    (ende-factory-placement--check-binding binding guard)
    (ende-chat-config-resolve-environment tree parents node blocks)))

(defun ende-factory-placement-visit (binding guard all visit)
  "Call VISIT with the saved document environment of BINDING, applying GUARD.
With ALL, also visit each heading that introduces a configuration block."
  (with-temp-buffer
    (ende-factory-placement--check-binding binding guard)
    (insert-file-contents (car binding))
    (let ((org-element-use-cache nil) (org-inhibit-startup t))
      (ende-factory-placement-org-mode)
      (let* ((tree (org-element-parse-buffer 'element)) (blocks (ende-chat-config--local-blocks tree))
             (parents (make-hash-table :test #'eq)))
        (funcall visit (ende-factory-placement-resolve binding guard tree parents nil blocks))
        (when all
          (org-element-map tree 'headline
            (lambda (node)
              (puthash node (org-element-lineage node '(headline)) parents)
              (when (gethash node blocks)
                (funcall visit (ende-factory-placement-resolve binding guard tree parents node blocks))))))))))

(provide 'ende-factory-placement)
;;; ende-factory-placement.el ends here
