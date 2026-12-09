;;; ende-mcp-test.el --- Policy and wire tests for MCP tools -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Local fixtures for the external tool boundary.

;;; Code:

(require 'ert)
(require 'ende)
(require 'ende-chat-test-helpers)

(defmacro ende-mcp-test--with-catalog (forms &rest body)
  "Run BODY with a private catalog containing data FORMS."
  (declare (indent 1))
  `(let ((ende-mcp-catalog-file (make-temp-file "ende-mcp-test-")))
     (unwind-protect
         (progn
           (with-temp-file ende-mcp-catalog-file
             (dolist (entry ,forms) (prin1 entry (current-buffer)) (insert "\n")))
           ,@body)
       (delete-file ende-mcp-catalog-file))))

(defun ende-mcp-test--environment (forms)
  "Return the document-level environment for FORMS."
  (with-temp-buffer
    (org-mode)
    (insert (ende-test--chat-config-block forms))
    (ende-chat--environment (ende-chat--build-document) nil)))

(ert-deftest ende-test/mcp-grants-resolve-offline-in-their-own-scopes ()
  (ende-mcp-test--with-catalog
      '((mcp-server docs (stdio "/not-an-executable" "private-launch-argument"))
        (mcp-server issues (http "https://private.example/mcp")))
    (with-temp-buffer
      (org-mode)
      (setq-local ende-mcp-catalog-file "/untrusted/buffer-local-override")
      (insert (ende-test--chat-config-block
               '((root ".") (resource project (include "*.el"))
                 (tools read_file (mcp docs "search" "lookup"))
                 (set-tool-resources read_file :resources project)
                 (agent-config worker (tools (mcp issues "lookup")))
                 (agent-config empty)))
              "* Narrow\n" (ende-test--chat-config-block '((clear-tools read_file (mcp docs "search"))))
              "** None\n" (ende-test--chat-config-block '((clear-tools))) "* Sibling\n")
      (let* ((document (ende-chat--build-document))
             (headlines (ende-chat--document-headlines document)))
        (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (ert-fail "process during config")))
                  ((symbol-function 'make-network-process) (lambda (&rest _) (ert-fail "network during config"))))
          (cl-flet ((scope (n) (ende-chat--environment document (nth n headlines)))
                    (names (policy) (mapcar #'car (plist-get policy :mcp-tools))))
            (let* ((narrow (plist-get (scope 0) :access-policy))
                   (sibling (scope 2))
                   (policy (plist-get sibling :access-policy))
                   (roles (plist-get sibling :registry))
                   (snapshot (ende-chat-config-capabilities sibling)))
              (should-not (memq 'read_file (plist-get narrow :active-tools)))
              (should (equal (names narrow) '(mcp__docs__lookup)))
              (should-not (names (plist-get (scope 1) :access-policy)))
              (should (memq 'read_file (plist-get policy :active-tools)))
              (should (equal (sort (names policy) #'string<) '(mcp__docs__lookup mcp__docs__search)))
              (should (equal (names (cdr (assq 'worker roles))) '(mcp__issues__lookup)))
              (should-not (names (cdr (assq 'empty roles))))
              (should (string-match-p "mcp__docs__search" snapshot))
              (should-not (string-match-p "private\\|executable\\|mcp__issues" snapshot))
              (should-not (assq 'mcp__docs__search ende-tools--registry)))))))))

(ert-deftest ende-test/mcp-rejects-chat-launch-data-and-untrusted-catalogs ()
  (ende-mcp-test--with-catalog '((mcp-server docs (stdio "/bin/server")))
    (dolist (form '((tools (mcp other "search")) (tools (mcp docs))
                    (tools (mcp docs (stdio "/bin/server")))
                    (mcp-server other (http "http://localhost/override"))
                    (agent-config child (mcp-server docs (stdio "/bin/other")))))
      (should-error (ende-mcp-test--environment (list form))))
    (set-file-modes ende-mcp-catalog-file #o666)
    (should-error (ende-mcp-test--environment '((tools (mcp docs "search"))))))
  (ende-mcp-test--with-catalog '((mcp-server docs (http "https://x/?token=secret")))
    (let ((failure (should-error (ende-mcp-test--environment '((tools (mcp docs "search")))))))
      (should-not (string-match-p "token\\|secret" (error-message-string failure))))))

(provide 'ende-mcp-test)
;;; ende-mcp-test.el ends here
