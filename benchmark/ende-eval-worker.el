;;; ende-eval-worker.el --- One isolated repository Q&A operation -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; The box selects the mount, network and credential policy for one JSON
;; operation.  This harness knows no grading keys.  The offline smoke
;; fixture observes only messages: it cannot read the export or go online.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ende-eval-tools)
(declare-function ende-eval-provider-step "ende-eval-provider" (request))

(defun ende-eval-worker--json (value)
  (json-serialize value :null-object :null :false-object :false))

(defun ende-eval-worker--parse (text)
  (json-parse-string text :object-type 'alist :array-type 'array :null-object :null :false-object :false))

(defun ende-eval-worker--fixture-call (id name)
  (let ((args (pcase name
                ("search_project" '((selector (query . "fixture-color")) (glob . "fixture.el")))
                ("rg" '((query . "fixture-color") (glob . "fixture.el")))
                ("bash" '((command . "rg -Hn --no-heading --color=never -e fixture-color -- fixture.el")))
                ("read_file" '((path . "fixture.el") (start_line . 2) (line_count . 1)))
                ("line_read" '((path . "fixture.el") (start_line . 2) (end_line . 2))))))
    `((role . "assistant") (content . "")
      (calls . [((id . ,id) (name . ,name) (arguments . ,(ende-eval-worker--json args)))]))))

(defun ende-eval-worker--fixture-observed (message id name)
  "Does MESSAGE show the agreed fixture line at its cited location?"
  (when (equal (alist-get 'id message) id)
    (let ((line "(defconst fixture-color \"indigo\")") (text (alist-get 'content message)))
      (pcase name
        ((or "rg" "line_read" "bash") (equal text (concat "fixture.el:2:" line "\n")))
        ((or "search_project" "read_file")
         (let* ((wire (ignore-errors (ende-eval-worker--parse text))) (result (alist-get 'result wire)))
           (and (eq (alist-get 'ok wire) t) (equal (alist-get 'tool wire) name)
                (if (equal name "read_file")
                    (and (equal (alist-get 'path result) "fixture.el") (equal (alist-get 'source_kind result) "file")
                         (eql (alist-get 'start_line result) 2) (eql (alist-get 'char_offset result) 0)
                         (equal (alist-get 'content result) (concat line "\n")))
                  (cl-loop for f across (alist-get 'files result []) thereis
                           (and (equal (alist-get 'path f) "fixture.el") (equal (alist-get 'source_kind f) "file")
                                (cl-loop for hit across (alist-get 'matches f []) thereis
                                         (and (eql (alist-get 'line hit) 2) (equal (alist-get 'match hit) line)))))))))))))

(defun ende-eval-worker--scripted (request)
  (let* ((at (float-time)) (menu (alist-get 'tools request)) (history (alist-get 'messages request))
         (search (cl-find-if (lambda (n) (seq-contains-p menu n #'equal)) '("search_project" "rg" "bash")))
         (read (cl-find-if (lambda (n) (seq-contains-p menu n #'equal)) '("read_file" "line_read")))
         (received (cl-loop for m across history when (equal (alist-get 'role m) "tool") collect m))
         (delivered (cl-loop for m in received for id = (alist-get 'id m) for text = (alist-get 'content m) collect
                             (progn
                               (unless (and (stringp id) (stringp text)) (error "Invalid fixture tool message"))
                               `((id . ,id) (sha256 . ,(secure-hash 'sha256 (encode-coding-string text 'utf-8-unix)))))))
         (assistant
          (cond ((not search) nil)
                ((null received) (ende-eval-worker--fixture-call "fixture-search" search))
                ((not (ende-eval-worker--fixture-observed (car received) "fixture-search" search)) nil)
                ((and read (= 1 (length received))) (ende-eval-worker--fixture-call "fixture-read" read))
                ((if read (and (= 2 (length received)) (ende-eval-worker--fixture-observed (cadr received) "fixture-read" read))
                   (= 1 (length received)))
                 '((role . "assistant") (content . "The fixture uses indigo (fixture.el:2).") (calls . []))))))
    ;; These are observed inputs to a local fixture, NOT an HTTP send or
    ;; provider-reported token counts.  Keep the live recorder path separate.
    `((fixture . t) (delivery_origin . "scripted-fixture") (usage_origin . "fixture-unmetered")
      (status . ,(if assistant "ok" "error")) (requested . :null) (resolved . :null) (encoded . :null)
      (attempted . t) (started . ,at) (sent_at . ,at) (delivery_known . t) (delivered . ,(vconcat delivered))
      (reported (model . :null) (provider . :null) (effort . :null) (output_tokens . :null) (finish_reason . :null))
      (usage (input . :null) (output . :null) (cached . :null) (cache_write . :null) (total . :null))
      ,(if assistant (cons 'assistant assistant) '(error . "fixture-mismatch")))))

(defun ende-eval-worker-step (request &optional root)
  "Dispatch one decoded, symbol-key JSON REQUEST.  Never evaluate its text.
Only `round' and `preflight' enter the pinned provider adapter.  `scripted'
is an unscored networkless solve of the fixture.el smoke example.  `tool'
returns the exact bounded reply string from the active non-Bash tool on
/src.  ROOT substitutes a private fixture export in offline tests only."
  (unless (and (proper-list-p request) (cl-every (lambda (p) (and (consp p) (symbolp (car p)))) request)
               (= (length request) (length (delete-dups (mapcar #'car request))))
               (integerp (alist-get 'seconds request)) (> (alist-get 'seconds request) 0))
    (error "Invalid worker envelope"))
  (pcase (alist-get 'op request)
    ((or "round" "preflight" "scripted")
     (ende-tools--assert-properties request '("op" "seconds" "tools" "profile" "messages") "provider worker")
     (if (equal (alist-get 'op request) "scripted")
         (progn
           (unless (and (vectorp (alist-get 'tools request)) (vectorp (alist-get 'messages request)))
             (error "Invalid fixture request"))
           (ende-eval-worker--scripted request))
       (require 'ende-eval-provider)
       (ende-eval-provider-step request)))
    ("tool"
     (ende-tools--assert-properties request '("op" "seconds" "tools" "id" "name" "args" "max_bytes") "tool worker")
     (let* ((name (alist-get 'name request)) (tool (and (stringp name) (intern-soft name))) (id (alist-get 'id request))
            (args (alist-get 'args request)) (menu (alist-get 'tools request)) (bytes (alist-get 'max_bytes request)))
       (unless (and (vectorp menu) (seq-contains-p menu name #'equal) (ende-eval-tools-known-p tool) (not (eq tool 'bash))
                    (stringp id) (not (string-empty-p id)) (not (string-match-p "[[:space:][:cntrl:]]" id))
                    (assq 'args request) (proper-list-p args) (natnump bytes))
         (error "Invalid or inactive repository tool"))
       (ende-eval-tools-run tool args (or root "/src") bytes)))
    (_ (error "Unknown worker operation"))))

(defun ende-eval-worker-batch ()
  "Read /input.json as data and emit one UTF-8 JSON value on stdout."
  (let ((coding-system-for-read 'utf-8-unix) (coding-system-for-write 'utf-8-unix)
        (inhibit-message t) (message-log-max nil))
    (princ (condition-case nil
               (with-temp-buffer
                 (insert-file-contents "/input.json")
                 (ende-eval-worker--json (ende-eval-worker-step (ende-eval-worker--parse (buffer-string)))))
             ((error quit) "{\"status\":\"error\",\"error\":\"invalid-worker-request\"}")))
    (princ "\n")))

(provide 'ende-eval-worker)
;;; ende-eval-worker.el ends here
