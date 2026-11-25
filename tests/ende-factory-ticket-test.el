;;; ende-factory-ticket-test.el --- Factory submission regressions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Exercise explicit submission and its inspection using disposable factories.

;;; Code:

(require 'ende-factory-test)

(ert-deftest ende-test/factory-context-follows-the-submitting-view ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-min)) (insert "#+ENDE_TOOL_STORE_FILE: history.sqlite3\n")
      (goto-char (point-max))
      (insert "** Notes\n:PROPERTIES:\n:ENDE_VISIBILITY: reasoning\n:END:\nVisible rationale.\n"
              "** Earlier reply\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:ENDE_CHAT_REQUEST_ID: req\n"
              ":ENDE_CHAT_RESPONSE_ID: resp\n:ENDE_CHAT_REASONING_ID: "
              (ende-tool-store-save-reasoning "req" "resp" "Native rationale." (ende-tool-store-document-file))
              "\n:END:\nEarlier answer.\n\n** Chosen\nThis request.\n* Elsewhere\n")
      (save-buffer)
      (setq-local ende-chat-context-policy 'current-section-only ende-chat-include-reasoning nil
                  ende-chat-replay-opaque-reasoning nil)
      (let ((view (clone-indirect-buffer nil nil)))
        (unwind-protect
            (progn
              (ende-test--chat-goto "* Elsewhere") (org-narrow-to-subtree)
              (with-current-buffer view
                (ende-test--chat-goto "** Chosen") (org-narrow-to-subtree)
                (setq-local ende-chat-context-policy 'root-prefix ende-chat-include-reasoning t
                            ende-chat-replay-opaque-reasoning t)
                (let* ((id (save-current-buffer (ende-factory-submit))) (ticket (ende-factory-store-ticket id))
                       (messages (plist-get ticket :context)))
                  (should (equal source (plist-get ticket :source)))
                  (should (equal "** Chosen\nThis request.\n" (plist-get ticket :request)))
                  (should (string-search "Visible rationale." (ende-test--chat-context-text messages)))
                  (should (equal "Native rationale." (plist-get (cl-find "assistant" messages :key #'ende-content-role :test #'equal)
                                                               :reasoning-content)))
                  (should (equal id (org-entry-get nil ende-org-factory-ticket-property))))
                (should (buffer-narrowed-p)) (should (looking-at-p "\\*\\* Chosen"))
                (should (eq ende-chat-context-policy 'root-prefix))
                (should ende-chat-include-reasoning) (should ende-chat-replay-opaque-reasoning))
              (should (buffer-narrowed-p)) (should (looking-at-p "\\* Elsewhere"))
              (should (eq ende-chat-context-policy 'current-section-only))
              (should-not ende-chat-include-reasoning) (should-not ende-chat-replay-opaque-reasoning))
          (kill-buffer view))))))

(ert-deftest ende-test/factory-archives-ordinary-org-image-links ()
  (ende-test--with-factory
    (let* ((prior (expand-file-name "prior.png" dir)) (chosen (expand-file-name "chosen.png" dir))
           (hidden (expand-file-name "hidden.svg" dir))
           (svg "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"1\" height=\"1\"><rect width=\"1\" height=\"1\"/></svg>")
           id context)
      (dolist (path (list prior chosen)) (ende-file-write-new path ende-test--factory-png 'no-conversion))
      (ende-file-write-new hidden svg 'utf-8)
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-max))
        (insert "[[./prior.png][Earlier diagram]]\n** Reply\n:PROPERTIES:\n:ENDE_ROLE: assistant\n:END:\n"
                "See [[./citation.png]].\n** Submit\nfile+sys:./chosen.png\n"
                "*** Hidden\n:PROPERTIES:\n:ENDE_VISIBILITY: hidden\n:END:\n[[./hidden.svg]]\n"
                "#+begin_example\n[[./literal.png]]\n#+end_example\n")
        (save-buffer) (ende-test--chat-goto "** Submit")
        (setq context (ende-chat-context-at-point))
        (should (equal (cl-loop for msg in context for body = (ende-content-body msg) unless (stringp body)
                                append (cl-loop for part in body when (eq (plist-get part :type) :image)
                                                collect (plist-get part :path)))
                       (list prior chosen)))
        (setq id (save-current-buffer (ende-factory-submit))) (kill-buffer (current-buffer)))
      (delete-directory dir t)
      (let ((ticket (ende-factory-store-ticket id)))
        (should (equal context (plist-get ticket :context)))
        (should (equal (plist-get ticket :links) `(("./chosen.png" ,chosen) ("./hidden.svg" ,hidden) ("./prior.png" ,prior))))
        (dolist (path (list prior chosen hidden))
          (should (equal (ende-factory-store-artifact id path) (if (equal path hidden) svg ende-test--factory-png))))))))

(ert-deftest ende-test/factory-pr-target-requires-an-exact-branch-namespace ()
  (ende-test--with-project (root)
    (ende-test--factory-git root "init" "-b" "Main")
    (ende-test--factory-git root "commit" "--allow-empty" "-m" "Initial")
    (dolist (ref '("refs/Heads/release" "refs/remotes/origin/Release"))
      (ende-test--factory-git root "update-ref" ref "HEAD"))
    (with-temp-buffer
      (org-mode) (setq-local case-fold-search t)
      (let ((refs (ende-test--factory-git root "show-ref")))
        (should (string-search "must resolve to a local or remote-tracking branch"
                               (error-message-string (should-error (ende-factory--git-metadata
                                                                    '(:delivery git :pr-target "refs/Heads/release") root)
                                                                   :type 'user-error))))
        (pcase-dolist (`(,target ,full) '(("Main" "refs/heads/Main") ("origin/Release" "refs/remotes/origin/Release")))
          (let ((git (ende-factory--git-metadata (list :delivery 'git :pr-target target) root)))
            (should (equal target (plist-get git :pr-target))) (should (equal full (plist-get git :pr-target-ref)))))
        (should (equal refs (ende-test--factory-git root "show-ref")))
        (should (equal "refs/heads/Main" (ende-test--factory-git root "symbolic-ref" "HEAD")))))))

(provide 'ende-factory-ticket-test)
;;; ende-factory-ticket-test.el ends here
