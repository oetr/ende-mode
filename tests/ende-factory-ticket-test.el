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

(defun ende-test--factory-role-display (role &optional input-bound)
  "Read ROLE's verified or INPUT-BOUND capabilities in the configuration viewer."
  (with-current-buffer "*ende config*"
    (save-excursion
      (goto-char (point-min)) (search-forward "Factory submission:")
      (when (search-forward (format "%s (%s capabilities):" role (if input-bound "live" "verified registered")) nil t)
        (cdr (read (current-buffer)))))))

(ert-deftest ende-test/factory-inspects-only-matching-registered-role-definitions ()
  (ende-test--with-factory
    (let* ((base (expand-file-name "selected" fixture)) (root (expand-file-name "project" base))
           (cfg (expand-file-name "studio.org" base)) (import (expand-file-name "roles.ende" base))
           (url "https://registered.test/pattern/**") (arg "registered-argument") (local "https://ticket.test/**")
           (grant '((tools web_fetch) (set-tool-resources web_fetch :resources net))))
      (make-directory root t) (make-symbolic-link config cfg)
      (cl-flet ((document (factory review)
                  (with-temp-file config
                    (insert (ende-test--chat-config-block `((factory ,factory) (config "roles.ende") (factory-role schedule planner)
                                                            (factory-role work fetcher) (factory-role review ,review))))))
                (definitions (pattern argument)
                  (with-temp-file import
                    (insert (ende-test--chat-config-block
                             `((resource net :type url (include ,pattern))
                               (agent-config planner (tools spawn_agent) (spawn-agent-config helper))
                               (agent-config helper (root "project") (tools run_host_command)
                                             (restrict-host-commands (:fixed-args "policy-command" ,argument)))
                               (agent-config fetcher ,@grant) (agent-config twin ,@grant))))))
                (inspect (path)
                  (with-current-buffer (find-file-noselect path) (goto-char (point-max)) (ende-test--factory-inspect)))
                (includes (role &optional input-bound)
                  (let ((self (alist-get 'self (ende-test--factory-role-display role input-bound))))
                    (alist-get 'include (alist-get 'net (alist-get 'resources self))))))
        (document 'studio 'fetcher) (definitions url arg)
        (dolist (input (list source other))
          (with-temp-file input
            (insert (ende-test--chat-config-block `((factory studio) (resource net :type url (include ,local))
                                                    (agent-config planner) (agent-config fetcher ,@grant)
                                                    ,@(when (equal input other) '((factory-role work fetcher))))) "* Request\n")))
        (ende-factory-register "studio" cfg (list source other))
        (inspect other)
        (should (equal (includes 'work t) (list local))) (should (equal (includes 'review) (list url)))
        (inspect source)
        (let ((helper (alist-get 'helper (alist-get 'agents (ende-test--factory-role-display 'schedule)))))
          (should (file-equal-p root (car (alist-get 'root helper))))
          (should (member `(fixed ("policy-command" ,arg)) (alist-get 'host-commands helper))))
        (should (equal (includes 'work) (list url))) (should (equal (includes 'review) (list url)))
        (let ((read-file (symbol-function 'insert-file-contents)) read-config)
          (cl-letf (((symbol-function 'insert-file-contents)
                     (lambda (file &rest args)
                       (when (file-equal-p file config) (setq read-config t)) (apply read-file file args))))
            (with-current-buffer (find-file-noselect source) (save-current-buffer (ende-factory-submit))))
          (should-not read-config))
        (with-temp-buffer
          (insert-file-contents-literally ende-factory-store-file)
          (dolist (literal (list url local root "policy-command" arg)) (should-not (string-search literal (buffer-string)))))
        ;; The stored grant identities are unchanged by edits to these constraints.
        (definitions url "changed-argument") (inspect source)
        (should-not (ende-test--factory-role-display 'schedule)) (should (equal (includes 'work) (list url)))
        (with-current-buffer "*ende config*"
          (should (string-search "Identity only:" (buffer-string))) (should-not (string-search "changed-argument" (buffer-string))))
        (definitions "https://changed.test/**" arg) (inspect source)
        (should (ende-test--factory-role-display 'schedule)) (should-not (ende-test--factory-role-display 'review))
        (with-current-buffer "*ende config*" (should-not (string-search "https://changed.test" (buffer-string))))
        ;; Equivalent tool constraints do not authenticate a differently named binding or factory.
        (definitions url arg) (document 'studio 'twin) (inspect source)
        (should-not (ende-test--factory-role-display 'review)) (should (equal (includes 'work) (list url)))
        (document 'different 'fetcher) (inspect source)
        (should-not (ende-test--factory-role-display 'schedule))))))

(ert-deftest ende-test/factory-inspection-falls-back-without-making-intake-depend-on-config ()
  (ende-test--with-factory
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (with-temp-file config (insert (ende-test--chat-config-block `((config ,ende-factory-store-file)))))
      (let ((read-file (symbol-function 'insert-file-contents-literally)) read-private)
        (cl-letf (((symbol-function 'insert-file-contents-literally)
                   (lambda (file &rest args)
                     (when (file-equal-p file ende-factory-store-file) (setq read-private t) (error "Read private import"))
                     (apply read-file file args))))
          (should (eq 'studio (plist-get (ende-test--factory-inspect) :factory))))
        (should-not read-private) (should-not (ende-test--factory-role-display 'schedule))
        (with-current-buffer "*ende config*" (should (string-search "unsafe" (buffer-string)))))
      (delete-file config)
      (let* ((summary (ende-test--factory-inspect)) (id (save-current-buffer (ende-factory-submit))))
        (should (equal summary (plist-get (ende-factory-store-ticket id) :settings)))
        (with-current-buffer "*ende config*" (should (string-search "missing" (buffer-string))))
        ;; A version-9 registration without digests needs no migration or config read.
        (let ((db (sqlite-open ende-factory-store-file)))
          (unwind-protect
              (sqlite-execute db "UPDATE factories SET defaults=? WHERE name='studio'"
                              (list (prin1-to-string (list :name 'studio :roles (plist-get summary :roles)))))
            (sqlite-close db)))
        (with-temp-file config (insert "Unverified configuration\n"))
        (let ((read-file (symbol-function 'insert-file-contents)) read-config)
          (cl-letf (((symbol-function 'insert-file-contents)
                     (lambda (file &rest args)
                       (when (equal file config) (setq read-config t)) (apply read-file file args))))
            (should (equal summary (ende-test--factory-inspect)))
            (should-not (ende-test--factory-role-display 'schedule))
            (with-current-buffer "*ende config*" (should (string-search "re-register" (buffer-string))))
            (with-current-buffer (find-file-noselect other)
              (goto-char (point-max))
              (let ((ticket (ende-factory-store-ticket (save-current-buffer (ende-factory-submit)))))
                (should (equal summary (plist-get ticket :settings)))))
            (save-window-excursion (ende-factory-open-ticket id))
            (should (equal id (save-current-buffer (ende-factory-submit)))))
          (should-not read-config))))))

(provide 'ende-factory-ticket-test)
;;; ende-factory-ticket-test.el ends here
