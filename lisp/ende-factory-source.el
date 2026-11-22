;;; ende-factory-source.el --- Exact factory source metadata -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Hold the source mutex only for a saved-file check and a metadata edit,
;; never while resolving policy, capturing attachments, or accepting a ticket.

;;; Code:

(require 'ende-factory-placement)
(require 'ende-file)
(require 'ende-lock)

(defcustom ende-factory-tag-submitted nil
  "When non-nil, also mark safely acknowledged headings :factory_submitted:.
Tags never submit tickets."
  :type 'boolean :group 'ende)

(defun ende-factory-source--locked (function)
  "Call FUNCTION under the user-wide factory source mutex."
  ;; The same Org file can be approved in independently placed ledgers.
  (let ((directory (expand-file-name "ende/factory-source-lock/" (default-value 'user-emacs-directory))))
    (when (file-remote-p directory) (user-error "Factory source locking requires a local Emacs state directory"))
    (ende-file-check-private-directory directory directory)
    (with-file-modes #o700 (make-directory directory t))
    (condition-case nil (ende-lock-call (expand-file-name "metadata.sqlite3" directory) function)
      (ende-lock-busy (user-error "Factory source metadata is busy; retry")))))

(defun ende-factory-source--property (name)
  "Read the heading's unique local property NAME, refusing duplicates."
  (when-let* ((block (org-get-property-block)))
    (save-excursion
      (goto-char (car block))
      (let ((case-fold-search t) (regexp (org-re-property name nil t)))
        (when (re-search-forward regexp (cdr block) t)
          (prog1 (match-string-no-properties 3)
            (when (re-search-forward regexp (cdr block) t) (user-error "Duplicate %s on factory heading" name))))))))

(defun ende-factory-source-id ()
  "Read the local factory UUID and check its agreement with any receipt."
  (let ((id (ende-factory-source--property ende-org-factory-id-property))
        (receipt (ende-factory-source--property ende-org-factory-ticket-property)))
    (when (and receipt (not (equal id receipt))) (user-error "Factory ID and receipt disagree: %s / %s" id receipt))
    (when (and id (not (and (equal id (downcase id))
                            (string-match-p (rx string-start (= 8 xdigit) (= 3 (seq "-" (= 4 xdigit))) "-" (= 12 xdigit) string-end) id))))
      (user-error "ENDE_FACTORY_ID must be a lowercase UUID; correct it or remove it and save"))
    id))

(defun ende-factory-source--insertion (id layout &optional lines-only)
  "Return Ende's insertion for ID and LAYOUT, or just its LINES-ONLY portion."
  (let ((lines (format ":%s: %s\n:%s: %s %s\n"
                       ende-org-factory-id-property id ende-org-factory-layout-property id layout)))
    (pcase (if lines-only "lines" layout)
      ("lines" lines)
      ("drawer" (concat ":PROPERTIES:\n" lines ":END:\n"))
      ("end" (concat "\n:PROPERTIES:\n" lines ":END:"))
      (_ (user-error "Unknown factory ID layout: %s" layout)))))

(defun ende-factory-source--insert-id (id)
  "Insert ID without normalizing surrounding authored text."
  (save-excursion
    (let ((block (org-get-property-block)))
      (if block (goto-char (car block))
        (org-back-to-heading t) (forward-line 1)
        (when (looking-at-p org-planning-line-re) (forward-line 1)))
      (insert (ende-factory-source--insertion id (cond (block "lines") ((bolp) "drawer") (t "end")))))))

(defun ende-factory-source-request (begin end)
  "Return the exact subtree BEGIN..END, omitting only Ende's own UUID insertion."
  (save-excursion
    (goto-char begin)
    (let ((layout (ende-factory-source--property ende-org-factory-layout-property)))
      (if (not layout) (buffer-substring-no-properties begin end)
        (pcase-let* ((`(,owner ,kind) (split-string layout))
                     (id (ende-factory-source-id)) (block (org-get-property-block))
                     (insertion (ende-factory-source--insertion id kind))
                     (lines (ende-factory-source--insertion id kind t)))
          (unless (and id (equal owner id) block) (user-error "Factory ID layout does not match its heading"))
          (goto-char (car block)) (forward-line -1)
          (when (equal kind "end") (backward-char))
          (unless (and (not (equal kind "lines")) (looking-at-p (regexp-quote insertion)))
            ;; A user may since have added properties to an Ende-created drawer.
            (goto-char (car block))
            (unless (search-forward lines (cdr block) t) (user-error "Factory ID metadata was edited; check its layout"))
            (backward-char (length lines)) (setq insertion lines))
          (concat (buffer-substring-no-properties begin (point))
                  (buffer-substring-no-properties (+ (point) (length insertion)) end)))))))

(defun ende-factory-source-check-modtime ()
  "Refuse intake from a stale visiting buffer."
  (unless (verify-visited-file-modtime (current-buffer))
    (user-error "Factory input changed on disk; reconcile it before submitting")))

(defun ende-factory-source--clean-p ()
  "Whether writing source metadata can safely save just that change."
  (and (not buffer-read-only) (not (buffer-modified-p))
       (verify-visited-file-modtime (current-buffer)) (file-writable-p buffer-file-name)))

(defun ende-factory-source-require-clean ()
  "Require a clean writable source before assigning a new UUID."
  (unless (ende-factory-source--clean-p)
    (user-error "Save the input first so Ende can durably assign ENDE_FACTORY_ID")))

(defun ende-factory-source--check-saved (file &optional dirty-id)
  "Require FILE to equal the widened source; for dirty edits verify saved DIRTY-ID."
  (unless (equal file (ende-factory-placement-true buffer-file-name))
    (user-error "Factory input changed target; revisit and re-register it"))
  (let ((source (current-buffer)) (coding buffer-file-coding-system))
    (with-temp-buffer
      (let ((coding-system-for-read coding)) (insert-file-contents file))
      (setq case-fold-search nil)
      (if (not dirty-id)
          (unless (zerop (compare-buffer-substrings source nil nil (current-buffer) nil nil))
            (user-error "Factory input changed on disk or was not saved; reconcile it before submitting"))
        ;; A saved UUID may have moved in the edited buffer.  Copies denote one ticket.
        (ende-factory-placement-org-mode)
        (unless (catch 'found
                  (org-map-region (lambda () (when (equal dirty-id (org-entry-get nil ende-org-factory-id-property))
                                               (ende-factory-source-id) (throw 'found t))) (point-min) (point-max))
                  nil)
          (user-error "ENDE_FACTORY_ID is not saved on the input heading; save the input first"))))))

(defun ende-factory-source-establish (file id fresh tick)
  "Verify ID at TICK in saved FILE, assigning it first when FRESH."
  (ende-factory-source--locked
   (lambda ()
     (ende-factory-source-check-modtime)
     (unless (and (= tick (buffer-chars-modified-tick)) (equal (and (not fresh) id) (ende-factory-source-id)))
       (user-error "Factory heading changed during intake; retry"))
     (when fresh (ende-factory-source-require-clean))
     (ende-factory-source--check-saved file (and (buffer-modified-p) id))
     (when fresh
       (let ((require-final-newline nil))
         (atomic-change-group
           (ende-factory-source--insert-id id) (save-buffer)
           (unless (equal id (ende-factory-source-id)) (user-error "Factory UUID was not assigned"))
           (ende-factory-source--check-saved file)))))))

(defun ende-factory-source-acknowledge (id)
  "Optionally acknowledge committed ID, never saving unrelated edits."
  (when (ende-factory-source--clean-p)
    (ende-factory-source--locked
     (lambda ()
       (when (and (ende-factory-source--clean-p) (equal id (ende-factory-source-id)))
         (let ((receipt (org-entry-get nil ende-org-factory-ticket-property))
               (tag (and ende-factory-tag-submitted (not (member "factory_submitted" (org-get-tags nil t)))))
               (require-final-newline nil))
           (when (or (not receipt) tag)
             (ende-factory-source--check-saved buffer-file-truename)
             (atomic-change-group
               (unless receipt (org-entry-put nil ende-org-factory-ticket-property id))
               (when tag (org-toggle-tag "factory_submitted" 'on))
               (save-buffer)))))))))

(provide 'ende-factory-source)
;;; ende-factory-source.el ends here
