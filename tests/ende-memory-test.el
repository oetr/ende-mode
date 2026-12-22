;;; ende-memory-test.el --- Working memory tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-memory)

(ert-deftest ende-memory-keyed-updates-preserve-prior-snapshots ()
  (let* ((args (json-parse-string
                "{\"set\":[{\"key\":\"decision / format\",\"value\":\"XML\"},{\"key\":\"issue\",\"value\":\"Which?\"}]}"))
         (before (car (ende-memory-update nil args)))
         (snapshot (ende-memory-encode before))
         (result (ende-memory-update
                  before '(:set [(:key "decision / format" :value "CSV\n* résumé")] :remove ["issue"])))
         (encoded (ende-memory-encode (car result)))
         (facts (gethash "facts" (json-parse-string encoded)))
         (ack (json-parse-string (ende-tools--json-encode-tool-result (cdr result)))))
    (should (equal snapshot (ende-memory-encode before)))
    (should-not (string-search "\n" encoded))
    (should (equal encoded (ende-memory-encode (ende-memory-decode encoded))))
    (should (= (length facts) 1))
    (should (equal "decision / format" (gethash "key" (aref facts 0))))
    (should (equal "CSV\n* résumé" (gethash "value" (aref facts 0))))
    (should (= 1 (gethash "updated" ack)))
    (should (= 1 (gethash "removed" ack)))
    (should (eq :false (gethash "consolidation_recommended" ack)))))

(ert-deftest ende-memory-invalid-deltas-are-atomic ()
  (let* ((state (car (ende-memory-update nil '(:set [(:key "one" :value "keep")]))))
         (before (ende-memory-encode state)))
    (dolist (bad '((:set [] :remove []) nil (:set ((:key "one" :value "list")))
                   (:set nil :remove ["one"]) (:remove [1]) (:remove [" "]) (:remove ["one" "one"])
                   (:remove ["one"] :unknown t) (:remove ["one"] :remove ["two"])
                   (:set [(:key "one" :value "x" :other nil)])
                   (:set [(:key "one" :value "x") (:key "two" :value "\n")])
                   (:set [(:key "" :value "x")]) (:set [(:key "one" :value 1)])
                   (:set [(:key "one" :value "x" :path "a")])
                   (:set [(:key "one" :value "x" :source_version "v")])
                   (:set [(:key "one" :value "x" :path nil :source_version nil)])
                   (:set [(:key "one" :value "x") (:key "one" :value "y")])
                   (:set [(:key "one" :value "x")] :remove ["one"])
                   (:set [(:key "one" :value "x" :path "a" :source_version "v")
                          (:key "two" :value "y" :path "a" :source_version "w")])))
      (should-error (ende-memory-update state bad))
      (should (equal before (ende-memory-encode state))))))

(ert-deftest ende-memory-revisions-reject-delayed-verification-across-fences ()
  (let* ((old '(:set [(:key "checks" :value "71 passed" :path "codec" :source_version "z1")
                      (:key "lint" :value "clean" :path "other" :source_version "z1")]))
         (new '(:set [(:key "checks" :value "83 passed" :path "codec" :source_version "a2")]))
         (initial (car (ende-memory-update nil old)))
         (changed (ende-memory-observe initial "codec" "a2"))
         (resumed (ende-memory-decode (ende-memory-encode changed)))
         (current (car (ende-memory-update resumed new)))
         (verified (ende-memory-decode (ende-memory-encode current)))
         (written (ende-memory-observe verified "codec" nil))
         (invalid (ende-memory-decode (ende-memory-encode written))))
    (should (string-search "71 passed" (ende-memory-encode initial)))
    (should-not (string-search "71 passed" (ende-memory-encode resumed)))
    (should (string-search "clean" (ende-memory-encode resumed)))
    (should-error (ende-memory-update resumed old))
    (should-error (ende-memory-update verified old))
    (should (string-search "83 passed" (ende-memory-encode verified)))
    (should-not (string-search "83 passed" (ende-memory-encode invalid)))
    (should-error (ende-memory-update invalid new))
    (should (ende-memory-update (ende-memory-observe invalid "codec" "a2") new))))

(ert-deftest ende-memory-unbound-observations-guard-first-use-without-fence-noise ()
  (let* ((args '(:set [(:key "check" :value "ok" :path "f" :source_version "v1")]))
         (read (ende-memory-observe nil "f" "v1"))
         (changed (ende-memory-observe read "f" "v2")))
    (should (equal (ende-memory-encode nil) (ende-memory-encode changed)))
    (should-error (ende-memory-update changed args))
    (should-error (ende-memory-update (ende-memory-observe nil "f" nil) args))
    (should (ende-memory-update read args))))

(ert-deftest ende-memory-rejects-invalid-edited-snapshots ()
  (dolist (bad '("not JSON" "{}" "{\"facts\":[],\"revisions\":[],\"extra\":true}"
                 "{\"facts\":[{\"key\":\"x\",\"value\":1}],\"revisions\":[]}"
                 "{\"facts\":[],\"revisions\":[[\"f\",false]]}"
                 "{\"facts\":[],\"revisions\":[[\"f\",null],[\"f\",\"v\"]]}"
                 "{\"facts\":[{\"key\":\"x\",\"value\":\"ok\",\"path\":\"f\",\"source_version\":\"v\"}],\"revisions\":[[\"f\",null]]}"))
    (should-error (ende-memory-decode bad))))

(ert-deftest ende-memory-utf8-budget-is-advisory ()
  (let ((state (car (ende-memory-update nil '(:set [(:key "goal" :value "keep me")])))))
    (dolist (size '(1200 1400))
      (let* ((value (make-string size ?界))
             (result (ende-memory-update state `(:set [(:key "detail" :value ,value)])))
             (ack (cdr result))
             (snapshot (ende-memory-encode (car result)))
             (tokens (ceiling (length (encode-coding-string snapshot 'utf-8-unix)) 4)))
        (should (string-search "keep me" snapshot))
        (should (string-search value snapshot))
        (should (if (= size 1200) (<= 900 tokens 1000) (> tokens 1000)))
        (should (= 1000 (plist-get ack :target_tokens)))
        (should (= tokens (plist-get ack :estimated_tokens)))
        (should (eq t (plist-get ack :consolidation_recommended)))))))

(ert-deftest ende-memory-checkpoint-reconciles-only-once-and-rejects-stale-deltas ()
  (let* ((old '(:set [(:key "test" :value "passed" :path "a" :source_version "v1")]))
         (state (car (ende-memory-update nil old)))
         (body "* Goal\nShip\n* State\nChanged\n* Progress\nRetest")
         (checkpoint (ende-memory-checkpoint state body))
         (fence (ende-memory-fence-message (cons "assistant" checkpoint)))
         (patch (list '(:role "assistant" :tool-calls ((:id "p" :name "apply_patch")))
                      (list :role "tool" :tool-call-id "p" :content
                            (json-encode '(:ok t :tool "apply_patch" :result (:files [(:path "a" :status "applied")]))))))
         (changed (ende-memory-replay (cons fence patch))))
    (should-not (ende-memory-replay (list (cons "user" checkpoint) (cons "assistant" checkpoint))))
    (should (equal (plist-get (ende-memory-replay (list fence)) :facts) (plist-get state :facts)))
    (should-not (plist-get changed :facts))
    (dolist (delta (list "invalid" "{}" (json-encode old)))
      (should-error (ende-memory-checkpoint changed (concat body "\nMemory delta: " delta))))
    (should-error (ende-memory-checkpoint state "Memory delta: {\"remove\":[\"test\"]}"))))

(provide 'ende-memory-test)

;;; ende-memory-test.el ends here
