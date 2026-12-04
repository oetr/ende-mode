;;; ende-recorder-release-test.el --- Source-independent recovery gate -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; The independent client returns only digests.  Destroy its Org file, tool
;; store and original attachment before reconstructing the exchange in SQLite.
;;; Code:

(require 'ert)
(require 'ende-test-storage)
(require 'ende-responses-ws-test-helpers)
(require 'ende-artifact-test)
(require 'ende-lock-test-helpers)

(defun ende-recorder-release--digest (text)
  (secure-hash 'sha256 (encode-coding-string text 'utf-8-unix)))

(defun ende-recorder-release--object-digest (value)
  (ende-recorder-release--digest (prin1-to-string value nil t)))

(defun ende-recorder-release--client (repo)
  "Run two real Org requests in REPO.  Return only independent comparison hashes."
  (ende-responses-ws-test--with-server
    (let* ((default-directory (file-name-as-directory repo))
           (image (expand-file-name "original.png" repo))
           (chat (expand-file-name "chat.org" repo))
           (ende-tool-store-file (expand-file-name "fallback.sqlite" repo))
           (args "{ \"title\": \"Inspecting λ\", \"status\": \"Checking original pixels\" }")
           (send (symbol-function 'ende-responses-ws-test--event)) frames inputs tool-result
           (model (symbol-function 'ende-llm-default)) (ende-llm-function #'ende-llm-default))
      (let ((coding-system-for-write 'no-conversion))
        (write-region ende-artifact-test-png nil image nil 'silent))
      (with-temp-file chat
        (insert "#+ENDE_TOOL_STORE_FILE: tools.sqlite\n* Conversation\n#+ENDE_INJECT_FILES: original.png\n"
                "** Inspect\nDescribe the original image.\n** Follow up\nWhat did I correct?\n"))
      (with-current-buffer (find-file-noselect chat)
        (ende-mode 1)
        (should (equal (ende-tool-store--filename) (expand-file-name "tools.sqlite" repo)))
        (setq-local ende-chat-context-policy 'root-prefix)
        (cl-letf (((symbol-function 'ende-llm-default)
                   (lambda (messages callbacks &optional options)
                     (push (mapcar #'ende-recorder-release--object-digest messages) inputs)
                     (funcall model messages callbacks options)))
                  ((symbol-function 'ende-responses-ws-test--event)
                   (lambda (socket text) (push (ende-recorder-release--digest text) frames) (funcall send socket text))))
          (cl-labels
              ((ask (heading)
                 (ende-test--chat-goto heading)
                 (ende-injection-set (ende-injection-scope (point)) "original.png" image 'include)
                 (ende-ask (ende-responses-ws-test--profile)))
               (wire (n job)
                 (ende-test--wait-for (lambda () (or (= n (length wires)) (ende-job-terminal-p job))))
                 (should (equal (list (length wires) (ende-job-error job)) (list n nil)))
                 (cdar wires))
               (event (data) (ende-responses-ws-test--event (car sockets) (json-encode data)))
               (text-response (id text &optional partial)
                 (let ((item `((id . ,(concat id "-message")) (type . "message") (role . "assistant"))))
                   (event `((type . "response.created") (response . ((id . ,id)))))
                   (event `((type . "response.output_item.added") (output_index . 0) (item . ,(append item '((content . []))))))
                   (event `((type . "response.output_text.delta") (output_index . 0) (item_id . ,(cdar item)) (delta . ,text)))
                   (unless partial
                     (let ((output (append item `((content . [((type . "output_text") (text . ,text))])))))
                       (event `((type . "response.completed") (response . ((id . ,id) (output . ,(vector output)))))))))))
            (let ((job (ask "** Inspect")))
              (should (string-search (base64-encode-string ende-artifact-test-png t) (json-encode (wire 1 job))))
              (ende-responses-ws-test--complete
               (car sockets) "tools"
               (json-encode (vector `((type . "function_call") (id . "fc") (call_id . "inspect-pixels")
                                      (name . "about_thinking") (arguments . ,args) (status . "completed")))))
              (let ((member (cl-find "function_call_output" (gethash "input" (wire 2 job))
                                     :key (lambda (m) (gethash "type" m)) :test #'equal)))
                (should (equal (gethash "call_id" member) "inspect-pixels"))
                (setq tool-result (gethash "output" member)))
              (text-response "interrupted" "Unfinished reply" t)
              (ende-test--wait-for
               (lambda () (let* ((conn (gethash (ende-job-id job) ende-responses-ws--connections))
                                 (req (and conn (ende-responses-ws-connection-active conn))))
                            (and req (>= (ende-responses-ws-request-messages req) 3)))))
              (ende-websocket-close (car sockets) 1012 "Service Restart")
              (should (string-search (base64-encode-string ende-artifact-test-png t) (json-encode (wire 3 job))))
              (text-response "accepted" "Original accepted answer")
              (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
              (should (eq (ende-job-state job) 'completed)))
            (goto-char (org-element-property :begin (car (ende-test--chat-response-headlines))))
            (search-forward "Original accepted answer")
            (replace-match "My edited answer" t t)
            (save-buffer)
            (let* ((job (ask "** Follow up")) (actual (json-encode (wire 4 job))))
              (should (string-search "My edited answer" actual))
              (should-not (string-search "Original accepted answer" actual))
              (text-response "followup" "Correction received")
              (ende-test--wait-for (lambda () (ende-job-terminal-p job)))
              (should (eq (ende-job-state job) 'completed))
              (save-buffer)))))
      (should (file-regular-p (expand-file-name "tools.sqlite" repo)))
      (list :send (mapcar #'ende-recorder-release--digest (reverse wire-text)) :receive (nreverse frames)
            :inputs (nreverse inputs) :args (ende-recorder-release--digest args)
            :tool (ende-recorder-release--digest tool-result) :image (secure-hash 'sha256 ende-artifact-test-png)))))

(ert-deftest ende-recorder/recover-org-turn-after-client-exit-and-source-deletion ()
  :tags '(integration)
  (ende-recorder-test--with-archive
    (let ((repo (expand-file-name "disposable" dir)) child oracle)
      (make-directory repo)
      (should (zerop (call-process "git" nil nil nil "init" "-q" repo)))
      (unwind-protect
          (progn
            (setq child (ende-lock-test--start
                         `(progn
                            (setq user-emacs-directory ,(file-name-as-directory (expand-file-name "emacs-home" repo)))
                            (make-directory user-emacs-directory t)
                            (add-to-list 'load-path ,(file-name-directory (locate-library "ende")))
                            (add-to-list 'load-path ,(file-name-directory (locate-library "ende-recorder-release-test")))
                            (require 'ende-recorder-release-test)
                            (setq ende-dev-database-file ,ende-dev-database-file ende-dev-recording-enabled t auth-sources nil)
                            (message "RECOVERY-ORACLE: %S" (ende-recorder-release--client ,repo)))))
            (ende-lock-test--await child "RECOVERY-ORACLE: (")
            (ende-test--wait-for (lambda () (not (process-live-p child))))
            (should (zerop (process-exit-status child)))
            (setq oracle (with-current-buffer (process-buffer child)
                           (goto-char (point-min)) (search-forward "RECOVERY-ORACLE: ") (read (current-buffer)))))
        (ende-lock-test--stop child))
      (delete-directory repo t)
      (should-not (file-exists-p repo))
      (dolist (kind '(send receive))
        (should (equal (mapcar (lambda (row) (secure-hash 'sha256 (car row)))
                               (ende-recorder-test--rows "SELECT bytes FROM events JOIN blobs ON hash=payload WHERE kind=? ORDER BY seq"
                                                        (vector (symbol-name kind))))
                       (plist-get oracle (intern (format ":%s" kind))))))
      (should (equal (cl-loop for (id) in (ende-recorder-test--rows "SELECT id FROM requests ORDER BY rowid")
                              collect (mapcar (lambda (row) (ende-recorder-release--object-digest (read (car row))))
                                              (ende-recorder-test--rows
                                               "SELECT CAST(bytes AS TEXT) FROM messages JOIN blobs ON hash=payload
                                                WHERE request=? AND direction='input' ORDER BY ordinal" (vector id))))
                     (plist-get oracle :inputs)))
      (pcase-let ((`(("about_thinking" ,arguments ,content))
                   (ende-recorder-test--rows "SELECT name,i.bytes,o.bytes FROM tools JOIN blobs i ON i.hash=arguments JOIN blobs o ON o.hash=result")))
        (should (equal (secure-hash 'sha256 arguments) (plist-get oracle :args)))
        (should (equal (secure-hash 'sha256 content) (plist-get oracle :tool))))
      (should (equal (mapcar (lambda (row) (secure-hash 'sha256 (car row)))
                             (ende-recorder-test--rows "SELECT DISTINCT bytes FROM attachments JOIN blobs ON hash=payload"))
                     (list (plist-get oracle :image))))
      (should (equal (ende-recorder-test--rows "SELECT ordinal,status,error IS NOT NULL FROM attempts ORDER BY rowid")
                     '((1 "succeeded" 0) (1 "failed" 1) (2 "succeeded" 0) (1 "succeeded" 0))))
      (should-not (ende-recorder-test--rows "SELECT hash FROM blobs WHERE instr(bytes,'fixture-api-key')"))
      (should (equal (ende-recorder-test--rows
                      "SELECT CAST(bytes AS TEXT) FROM messages m JOIN requests r ON m.request=r.id JOIN blobs ON hash=content
                       WHERE direction='output' AND length(bytes)>0 ORDER BY r.rowid")
                     '(("Original accepted answer") ("Correction received"))))
      (should (equal (ende-recorder-test--rows "SELECT status FROM runs ORDER BY rowid") '(("completed") ("completed")))))))

(provide 'ende-recorder-release-test)
;;; ende-recorder-release-test.el ends here
