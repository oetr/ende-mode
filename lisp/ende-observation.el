;;; ende-observation.el --- Bounded tool observation descriptions -*- lexical-binding: t; -*-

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

;; Ende is distributed in the hope that it will be useful, but WITHOUT ANY
;; WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE.  See the GNU Affero General Public License for
;; more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Select fields from the actual invocation and outcome while they are still
;; structured.  Never render arbitrary arguments, scripts, or result bodies.

;;; Code:

(require 'ende-tools)

(defun ende-observation-field (value &optional limit)
  "Return a detached, single-line VALUE of at most LIMIT characters, or nil."
  (when (stringp value)
    (let* ((limit (or limit 120)) (prefix (substring-no-properties value 0 (min (1+ limit) (length value)))))
      (ende-bounded-single-line (replace-regexp-in-string "[\u2028\u2029]" " " prefix) limit t))))

(defun ende-observation--join (&rest fields)
  "Join non-nil FIELDS as compact observation details."
  (string-join (delq nil fields) "; "))

(defun ende-observation--argv (program args)
  "Describe PROGRAM with selected non-payload ARGS; stop at any unknown operand."
  (when (and (stringp program) (<= 1 (length program) 120) (vectorp args) (not (stringp args))
             (string-match-p (rx string-start (+ (any "a-zA-Z0-9._/+@-")) string-end) program))
    (let ((base (file-name-nondirectory program)) (parts (list program)) (i 0))
      (while (and (< i (min 4 (length args)))
                  (let ((arg (aref args i)))
                    (and (stringp arg) (<= 1 (length arg) 48)
                         (or (member arg '("-q" "-v" "-k" "--short" "--branch" "--cached" "--stat" "--check" "--oneline"))
                             (and (member base '("make" "gmake" "ninja"))
                                  (string-match-p (rx string-start alnum (* (any "a-zA-Z0-9_./-")) string-end) arg))
                             (and (member base '("git" "go" "cargo" "npm" "yarn" "pnpm"))
                                  (member arg '("status" "diff" "log" "show" "ls-files" "grep" "rev-parse"
                                                "build" "run" "check" "test" "lint" "fmt" "install")))))))
        (push (aref args i) parts) (cl-incf i))
      (when (< i (length args)) (push "…" parts))
      (ende-tools--browse-json (vconcat (nreverse parts))))))

(defun ende-observation--command (command)
  "Describe a structured host COMMAND or a simple sandbox invocation."
  (if (not (stringp command))
      (ende-observation--argv (ende-tools--argument command "program") (ende-tools--argument command "args"))
    (or (when (and (<= (length command) 256)
                   (string-match-p (rx string-start (+ (any "a-zA-Z0-9_./@+ -")) string-end) command))
          (let ((words (split-string command " +" t)))
            (ende-observation--argv (car words) (vconcat (cdr words)))))
        "shell script")))

(defun ende-observation--search (args)
  "Describe the selected query and scope of search ARGS."
  (let* ((selector (or (ende-tools--argument args "selector") args))
         (key (cl-find-if (lambda (k) (ende-tools--argument selector k)) '("query" "patterns" "regexp")))
         (value (and key (ende-tools--argument selector key)))
         (glob (ende-observation-field (ende-tools--argument args "glob"))))
    (ende-observation--join
     (cond ((and (equal key "patterns") (vectorp value) (not (stringp value)))
            (concat "patterns=" (ende-tools--browse-json
                                 (vconcat (cl-loop for i below (min 3 (length value))
                                                   collect (ende-observation-field (aref value i) 40))
                                          (when (> (length value) 3) '("…"))))))
           ((stringp value) (concat (if (equal key "query") "literal" key) "="
                                    (ende-tools--browse-json (ende-observation-field value 80)))))
     (if glob (concat "glob=" glob) "scope=project"))))

(defun ende-observation-invocation (name args)
  "Select a bounded description of tool NAME's decoded ARGS before dispatch."
  (cl-flet ((field (key) (ende-observation-field (ende-tools--argument args key))))
    (pcase name
      ((or "run_host_command" "run_sandbox_command")
       (ende-observation--join (ende-observation--command (ende-tools--argument args "command"))
                               (concat "cwd=" (or (field "cwd") "."))))
      ("search_project" (ende-observation--search args))
      ("read_buffer" (field "buffer_id"))
      ("spawn_agent" (field "title"))
      ("accept_changes" (field "snapshot"))
      ("copy_from_sandbox" (string-join (delq nil (list (field "source") (field "destination"))) " → "))
      ("list_project_files" (when-let* ((glob (field "glob"))) (concat "glob=" glob)))
      ((or "read_evidence" "read_history") (string-join (delq nil (list (field "id") (field "stream") (field "field"))) "/"))
      ((or "read_file" "file_info" "edit_file" "create_file" "create_directory"
           "delete_file" "view_image" "listen_audio") (field "path")))))

(defun ende-observation--read-window (target value)
  "Describe the actual returned source window in VALUE, falling back to TARGET."
  (let* ((path (or (ende-observation-field (plist-get value :path)) target))
         (start (plist-get value :start_line)) (end (plist-get value :end_line))
         (lo (plist-get value :char_offset))
         (hi (and (plist-get value :partial_end) (plist-get (plist-get value :next_position) :char_offset)))
         (from (if (and lo (> lo 0)) (number-to-string lo) "")) (to (if hi (number-to-string hi) "")))
    (if (not (and path (integerp start) (integerp end))) path
      (concat path ":" (number-to-string start)
              (cond ((< end start) " (empty)")
                    ((= start end) (unless (and (string-empty-p from) (string-empty-p to)) (format "[%s:%s]" from to)))
                    (t (concat (unless (string-empty-p from) (format "[%s:]" from)) (format "–%d" end)
                               (when hi (format "[:%s]" to)))))
              (when (eq (plist-get value :truncated) t) "; continues")))))

(defun ende-observation-description (name invocation value)
  "Describe NAME's successful VALUE using the selected INVOCATION, not its body."
  (if (member name '("read_file" "read_buffer")) (ende-observation--read-window invocation value)
    (ende-observation--join
     invocation
     (pcase name
       ((or "run_host_command" "run_sandbox_command")
        (when-let* ((code (plist-get value :exit_code))) (format "exit=%d" code)))
       ("search_project"
        (let ((count (cl-loop for file across (plist-get value :files) sum (length (plist-get file :matches)))))
          (format "%d hit%s" count (if (= count 1) "" "s"))))
       ((or "list_project_files" "apply_patch" "accept_changes") (format "%d files" (length (plist-get value :files))))
       ("list_project_buffers" (format "%d buffers" (length (plist-get value :buffers))))
       ("project_info" (when-let* ((n (plist-get value :file_count))) (format "%s files" n))))
     (when (listp value)
       (cond ((eq (plist-get value :truncated) t) "truncated")
             ((or (eq (plist-get value :stdout_truncated) t) (eq (plist-get value :stderr_truncated) t))
              (concat "clipped=" (string-join (cl-loop for (key . stream) in '((:stdout_truncated . "stdout")
                                                                                (:stderr_truncated . "stderr"))
                                                        when (eq (plist-get value key) t) collect stream) ","))))))))

(defun ende-observation-detail (note status)
  "Return the observed description of a result with NOTE and STATUS."
  (if (eq status 'failed) (ende-observation--join (plist-get note :invocation) "failed")
    (or (plist-get note :description) "")))

(provide 'ende-observation)
;;; ende-observation.el ends here
