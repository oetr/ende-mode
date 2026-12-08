;;; ende-speech-models.el --- Recorded speech model selection -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; A configuration draft or a talk window owns one consumer of the provider
;; catalog.  Only a foreground command can ask the user to select a model.

;;; Code:

(require 'cl-lib)
(require 'ende-provider)

(cl-defstruct (ende-speech-models (:constructor ende-speech-models-create))
  profile pending ids error)

(defun ende-speech-models-cancel (catalog)
  "Retire CATALOG, detaching any pending probe and ignoring late callbacks."
  (setf (ende-speech-models-profile catalog) nil)
  (when-let* ((request (ende-speech-models-pending catalog)))
    (setf (ende-speech-models-pending catalog) nil)
    (when (car request) (funcall (car request)))))

(defun ende-speech-models-probe (catalog changed &optional refresh)
  "Request CATALOG's model IDs; call CHANGED when the result is available.
REFRESH bypasses a previous success, not the shared in-flight request."
  (when (and (ende-speech-models-profile catalog) (not (ende-speech-models-pending catalog)))
    (let ((request (list nil)))
      (setf (ende-speech-models-pending catalog) request
            (ende-speech-models-ids catalog) nil
            (ende-speech-models-error catalog) nil)
      (cl-labels ((done (ids error)
                    (when (eq request (ende-speech-models-pending catalog))
                      (let ((ids (delete-dups (cl-remove-if #'string-blank-p ids))))
                        (setf (ende-speech-models-pending catalog) nil
                              (ende-speech-models-ids catalog) ids
                              (ende-speech-models-error catalog)
                              (cond (error (or (ende-bounded-single-line
                                                (ende-transport-safe-error-text (ende-error-message error)) 240 t)
                                               "Model discovery failed"))
                                    ((null ids) "Server returned no model IDs"))))
                      (funcall changed))))
        (condition-case err
            (let ((profile (ende-credentials-capture (ende-speech-models-profile catalog))))
              (when (eq request (ende-speech-models-pending catalog))
                (let ((cancel (ende-provider-probe-models profile #'done refresh)))
                  ;; Cached results can finish inline; unlocking credentials can
                  ;; also yield to a cancelled or replaced consumer.
                  (if (eq request (ende-speech-models-pending catalog))
                      (setcar request cancel)
                    (when cancel (funcall cancel))))))
          ((error quit) (done nil (ende-error-create :kind 'discovery :message (error-message-string err)))))))))

(defun ende-speech-models--read (ids preferred)
  "Offer IDS, Automatic, refresh and a manual override; prefer PREFERRED."
  (cl-flet ((action (name)
              (while (member name ids) (setq name (concat name " (action)")))
              name))
    (let* ((auto (action "Automatic"))
           (manual (action "Enter model ID manually…"))
           (refresh (action "Refresh model list"))
           (choice (completing-read "Transcription model: " (append (list auto manual refresh) ids)
                                    nil t nil nil (if (member preferred ids) preferred auto))))
      (cond ((equal choice auto) nil)
            ((equal choice manual) (read-string "Model ID (empty: Automatic): " preferred))
            ((equal choice refresh) :refresh)
            (t choice)))))

(defun ende-speech-models-choose (catalog preferred changed &optional refresh)
  "Return a foreground choice for CATALOG, or :unchanged while fetching.
PREFERRED is the current selection.  CHANGED only updates the owner's view;
never reopen the minibuffer from a network callback.  REFRESH requests new IDs."
  (let ((buffer (current-buffer))
        (first (not (or (ende-speech-models-pending catalog) (ende-speech-models-ids catalog)
                        (ende-speech-models-error catalog)))))
    (when (or first refresh) (ende-speech-models-probe catalog changed refresh))
    (if (or refresh (null (ende-speech-models-profile catalog)) (not (eq buffer (current-buffer)))
            (and first (not (or (ende-speech-models-ids catalog) (ende-speech-models-error catalog)))))
        :unchanged
      (let ((choice (ende-speech-models--read (ende-speech-models-ids catalog) preferred)))
        (if (not (eq choice :refresh)) choice
          (ende-speech-models-probe catalog changed t)
          :unchanged)))))

(provide 'ende-speech-models)
;;; ende-speech-models.el ends here
