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

(provide 'ende-factory-ticket-test)
;;; ende-factory-ticket-test.el ends here
