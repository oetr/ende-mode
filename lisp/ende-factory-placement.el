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

(defun ende-factory-placement-roots (env)
  "Return ENV's document, bound role and reachable delegate checkout roots."
  (let* ((registry (plist-get env :registry))
         (policies (cons (plist-get env :access-policy)
                         (mapcar (lambda (role) (alist-get (cdr role) registry))
                                 (plist-get (plist-get env :factory) :roles)))) roots)
    (dolist (policy policies)
      (dolist (p (cons policy (mapcar #'cdr (ende-chat-config-reachable-agents
                                             policy (plist-get policy :spawn-agent-config) registry))))
        (when-let* ((root (plist-get p :root))) (cl-pushnew root roots :test #'equal))))
    roots))

(defun ende-factory-placement-org-mode ()
  "Initialize a temporary inspection buffer using only its own Org options."
  ;; Even with startup inhibited, `org-collect-keywords' follows SETUPFILE.
  (cl-letf (((symbol-function 'org-file-contents) #'ignore))
    (delay-mode-hooks (org-mode))))

(defun ende-factory-placement-resolve (binding guard tree parents node &optional blocks)
  "Resolve NODE in TREE and PARENTS from BINDING's selected spelling.
BINDING is (CANONICAL . SELECTED).  Use GUARD before reading any import;
BLOCKS is an optional shared index of authored configuration blocks."
  (let ((default-directory (file-name-directory (cdr binding)))
        (process-environment (default-value 'process-environment))
        (ende-chat-config--check-input guard))
    (funcall guard (cdr binding) (car binding))
    (ende-chat-config-resolve-environment tree parents node blocks)))

(defun ende-factory-placement-visit (binding guard all visit)
  "Call VISIT with the saved document environment of BINDING, applying GUARD.
With ALL, also visit each heading that introduces a configuration block."
  (with-temp-buffer
    (funcall guard (cdr binding) (car binding))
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
