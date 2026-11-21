;;; ende-factory-test.el --- Tests for explicit factory intake -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: convenience, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; All registrations, source files and ledger writes are disposable.

;;; Code:

(require 'ende-test-helpers)
(require 'ende-chat-test-helpers)
(require 'ende-factory)

(defmacro ende-test--with-factory (&rest body)
  "Run BODY with a temporary ledger and a registered rootless inbox."
  (declare (indent 0) (debug body))
  `(ende-test--with-project (dir)
     (let ((ende-factory-store-file (expand-file-name "private/ledger.sqlite3" dir))
           (config (expand-file-name "factory.org" dir))
           (source (expand-file-name "requests.org" dir))
           (other (expand-file-name "other.org" dir))
           (ende-providers '(local remote))
           (ende-custom-providers
            (append (ende-test--custom-profile 'local :models '("scheduler" "baseline" "one"))
                    (ende-test--custom-profile 'remote :models '("reviewer" "two" "not-the-scheduler")))))
       (with-temp-file config
         (insert (ende-test--chat-config-block
                  '((agent-config planner (provider local) (model "scheduler"))
                    (agent-config worker (provider local) (model "baseline"))
                    (agent-config critic (provider remote) (model "reviewer"))
                    (factory-role schedule planner) (factory-role work worker)
                    (factory-role review critic)))))
       (dolist (file (list source other))
         (with-temp-file file (insert (ende-test--chat-config-block '((factory studio))) "* Request\n")))
       (ende-factory-register "studio" config (list source other))
       ,@body)))

(ert-deftest ende-test/factory-registration-isolates-input-roles ()
  (ende-test--with-factory
    (should (= #o600 (file-modes ende-factory-store-file)))
    (dolist (case `((,source local "one" first "https://one.example/**")
                    (,other remote "two" second "https://two.example/**")))
      (pcase-let ((`(,path ,provider ,model ,grant ,url) case))
        (with-temp-file path
          (insert (ende-test--chat-config-block
                   `((factory studio)
                     (resource ,grant :type url (include ,url))
                     (agent-config builder (provider ,provider) (model ,model)
                                   (tools web_fetch) (set-tool-resources web_fetch :resources ,grant))
                     (factory-role work builder)
                     (agent-config planner (provider remote) (model "not-the-scheduler"))))
                  "* Request\n"))))
    ;; Registration owns the scheduler; opening either input first cannot pick one.
    (delete-file config)
    (dolist (case `((,other remote "two" "two.example" "one.example")
                    (,source local "one" "one.example" "two.example")))
      (pcase-let ((`(,path ,provider ,model ,allowed ,other-url) case))
        (with-current-buffer (find-file-noselect path)
          (goto-char (point-max))
          (save-window-excursion (ende-inspect-config-at-point))
          (with-current-buffer "*ende config*"
            (goto-char (point-min))
            (search-forward "Factory submission:")
            (let* ((summary (read (current-buffer))) (roles (plist-get summary :roles))
                   (work (cdr (assq 'work roles))))
              (should (eq (plist-get summary :factory) 'studio))
              (should (equal (plist-get summary :state) "stopped"))
              (should (eq (plist-get work :config) 'builder))
              (should (eq (plist-get work :provider) provider))
              (should (equal (plist-get work :model) model))
              (should (string-match-p "(grants ((web_fetch)" (plist-get work :capabilities)))
              (should (string-match-p allowed (plist-get work :capabilities)))
              (should-not (string-match-p other-url (plist-get work :capabilities)))
              (should (equal (plist-get (cdr (assq 'schedule roles)) :model) "scheduler"))
              (should (equal (plist-get (cdr (assq 'review roles)) :model) "reviewer")))))))
    (let ((outsider (expand-file-name "unapproved.org" dir)))
      (with-temp-file outsider (insert (ende-test--chat-config-block '((factory studio))) "* Other\n"))
      (with-current-buffer (find-file-noselect outsider)
        (goto-char (point-max))
        (should (string-match-p "not an approved input" (error-message-string
                                                         (should-error (ende-inspect-config-at-point)))))))
    (with-current-buffer (find-file-noselect source)
      (goto-char (point-max))
      (insert (ende-test--chat-config-block '((factory-role schedule builder))))
      (should (string-match-p "Only the registered factory" (error-message-string
                                                             (should-error (ende-inspect-config-at-point))))))))

(provide 'ende-factory-test)
;;; ende-factory-test.el ends here
