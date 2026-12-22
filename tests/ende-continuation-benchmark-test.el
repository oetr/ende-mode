;;; ende-continuation-benchmark-test.el --- Check behavioral replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Code:

(require 'ert)
(require 'ende-continuation-benchmark)

(defconst ende-continuation-test--answer
  '(:invoices "CSV" :refunds "XML" :strategy "scanner" :diagnostic "INV-247"
    :rounding "half-even" :delimiter "pipe" :cause "reconnect"))

(defun ende-continuation-test--record (variant batches &optional rounds)
  "Run BATCHES using the evaluator CLI, extending recorded ROUNDS for VARIANT."
  (dolist (batch batches rounds)
    (let ((command-line-args-left (append (list (symbol-name variant))
                                         (cl-loop for (request . output) in rounds append (list request output))
                                         (list batch))))
      (setq rounds (append rounds (list (cons batch (with-output-to-string (ende-continuation-benchmark-tools)))))))))

(ert-deftest ende-continuation-scores-decisions-and-actual-retrieval-after-the-fence ()
  (dolist (variant '(history short structured))
    (let* ((work 0) (compact 0) (ende-agent-auto-compact '(:tokens 20))
           (report
            (ende-continuation-benchmark-trial
             variant
             (lambda (phase messages _tools)
               (let ((text (mapconcat (lambda (m) (ende-content-body m)) messages "\n")))
                 (append '(:usage (:prompt_tokens 40 :completion_tokens 10 :prompt_tokens_details (:cached_tokens 12)))
                         (cond
                          ((eq phase 'compact)
                           (when (= 1 (cl-incf compact)) (should (string-search "Correction:" text)))
                           (should (eq (not (eq variant 'history)) (not (null (string-search "2000 tokens" text)))))
                           (should (eq (eq variant 'structured) (not (null (string-search "Organize by" text)))))
                           '(:content "Invoices: CSV. Refunds: XML. Rounding: half-even. Cause: reconnect. Check the failed split."))
                          ((= (cl-incf work) 1)
                           (should-not (string-search "INV-247" text))
                           '(:tool-calls ((:id "past" :name "search_history" :arguments "{\"query\":\"split\",\"tool\":\"run_host_command\"}")
                                          (:id "now" :name "read_file" :arguments "{\"path\":\"codec.el\"}"))))
                          (t
                           (should (string-search "INV-247" text))
                           (should (string-search "pipe" text))
                           (list :content (json-serialize ende-continuation-test--answer))))))))))
      (should (eq (plist-get report :correct) t))
      (should (equal (plist-get report :sources)
                     '(:invoices "checkpoint" :refunds "checkpoint" :strategy "search_history" :diagnostic "search_history"
                       :rounding "checkpoint" :delimiter "read_file" :cause "checkpoint")))
      (should (= (plist-get report :history_calls) 1))
      (should (= (plist-get report :subsequent_compactions) 1))
      (should (= (length (plist-get report :checkpoints)) 2))
      (should (equal (plist-get report :compact_tokens) '(:input 80 :generated 20 :cached 24 :uncached 56)))
      (should (equal (plist-get report :work_tokens) '(:input 80 :generated 20 :cached 24 :uncached 56)))
      (should (equal (plist-get report :reported_tokens) '(:input 160 :generated 40 :cached 48 :uncached 112)))
      (should (<= 0 (plist-get report :first_work_ms) (plist-get report :answer_ms) (plist-get report :elapsed_ms))))))

(ert-deftest ende-continuation-credits-supported-memory-but-still-requires-current-source ()
  (let* ((state (car (ende-memory-update nil '(:set [(:key "check" :value "INV-247: split corrupts quoted fields.")
                                                     (:key "format" :value "Invoices: CSV. Refunds: XML.")
                                                     (:key "cause" :value "Reconnect caused the duplicate.")
                                                     (:key "policy" :value "Rounding: half-even. Delimiter: pipe.")]))))
         (checkpoint (ende-memory-checkpoint state "* Goal\nReview.\n* State\nPending.\n* Progress\nRead codec.el."))
         (report (ende-continuation-benchmark-trial
                  'history (lambda (&rest _) (list :content (json-serialize ende-continuation-test--answer)))
                  :initial-checkpoint checkpoint)))
    (should (equal (plist-get report :checkpoint_fields) ["invoices" "refunds" "strategy" "diagnostic" "rounding" "cause"]))
    (should (equal (plist-get report :missing_evidence) ["delimiter"]))
    (should (eq (plist-get report :correct) :false))))

(ert-deftest ende-continuation-reports-input-without-assuming-cache-hits ()
  (let ((report (ende-continuation-benchmark-trial
                 'task (lambda (&rest _) '(:content "{}" :usage (:prompt_tokens 40 :completion_tokens 5))))))
    (should (equal (plist-get report :reported_tokens) '(:input 40 :generated 5 :cached nil :uncached nil)))))

(ert-deftest ende-continuation-scores-only-evidence-visible-after-recompaction ()
  (let* ((work 0) (ende-agent-auto-compact '(:tokens 20))
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase input _tools)
             (let ((text (mapconcat #'ende-content-body input "\n")))
               (cond
                ((eq phase 'compact)
                 (should (string-search "INV-247" text))
                 '(:content "Invoices CSV. Refunds XML. Use scanner. Cause: reconnect. Rounding: half-even."))
                ((= (cl-incf work) 1)
                 '(:tool-calls ((:id "failure" :name "search_history" :arguments "{\"query\":\"INV-247\",\"tool\":\"run_host_command\"}"))))
                ((= work 2)
                 (should (string-search "INV-247" text))
                 '(:usage (:prompt_tokens 40) :tool-calls ((:id "codec" :name "read_file" :arguments "{\"path\":\"codec.el\"}"))))
                (t
                 (should-not (string-search "INV-247" text))
                 (list :content (json-serialize ende-continuation-test--answer))))))
           :initial-checkpoint "Invoices CSV. Refunds XML. Cause: reconnect. Rounding: half-even.")))
    (should (= (plist-get report :subsequent_compactions) 1))
    (should (equal (plist-get report :delivered_fields) ["invoices" "refunds" "strategy" "diagnostic" "rounding" "delimiter" "cause"]))
    (should (equal (plist-get report :retrieved_after_compaction) ["strategy" "diagnostic" "delimiter"]))
    (should (equal (plist-get report :checkpoint_fields) ["invoices" "refunds" "strategy" "rounding" "cause"]))
    (should (equal (plist-get report :visible_fields) ["invoices" "refunds" "strategy" "rounding" "delimiter" "cause"]))
    (should (equal (plist-get report :missing_evidence) ["diagnostic"]))
    (should-not (plist-get (plist-get report :sources) :diagnostic))
    (should (eq (plist-get report :correct) :false))
    (should (eq (plist-get report :grounded) :false))))

(ert-deftest ende-continuation-credits-new-lookup-facts-also-in-the-next-checkpoint ()
  (let* ((work 0) (ende-agent-auto-compact '(:tokens 20))
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase input _tools)
             (cond ((eq phase 'compact) '(:content "Use scanner. INV-247."))
                   ((= 1 (cl-incf work))
                    '(:usage (:prompt_tokens 40)
                      :tool-calls ((:id "failure" :name "search_history"
                                    :arguments "{\"query\":\"INV-247\",\"tool\":\"run_host_command\"}"))))
                   (t
                    (should (string-search "INV-247" (ende-content-body (car (last input)))))
                    '(:content "{}"))))
           :initial-checkpoint "Use scanner.")))
    (should (= (plist-get report :subsequent_compactions) 1))
    (should (equal (plist-get report :checkpoint_fields) ["strategy" "diagnostic"]))
    (should (equal (plist-get report :retrieved_after_compaction) ["diagnostic"]))))

(ert-deftest ende-continuation-checkpoints-cannot-manufacture-handoff-evidence ()
  (let* ((work 0) (ende-agent-auto-compact '(:tokens 20))
         (report
          (ende-continuation-benchmark-trial
           'task
           (lambda (phase _input _tools)
             (cond ((eq phase 'compact) '(:content "Use scanner. INV-247. Cause: reconnect."))
                   ((= 1 (cl-incf work))
                    '(:usage (:prompt_tokens 40) :tool-calls ((:id "list" :name "list_evidence" :arguments "{}"))))
                   (t (list :content (json-serialize ende-continuation-test--answer))))))))
    (should (= (plist-get report :subsequent_compactions) 1))
    (should (zerop (plist-get report :denied)))
    (should (equal (plist-get report :missing_evidence) ["strategy" "diagnostic" "cause"]))
    (should (eq (plist-get report :correct) :false))))

(ert-deftest ende-continuation-retrieved-checkpoints-keep-their-original-support ()
  (let* ((work 0) (ende-agent-auto-compact '(:tokens 20))
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase input _tools)
             (cond ((eq phase 'compact)
                    (if (= work 1) '(:content "INV-247. Rounding: half-even.") '(:content "Look up the checkpoint.")))
                   ((= (cl-incf work) 1)
                    '(:usage (:prompt_tokens 40) :tool-calls ((:id "rules" :name "read_file" :arguments "{\"path\":\"rules.el\"}"))))
                   ((= work 2)
                    '(:usage (:prompt_tokens 40) :tool-calls ((:id "codec" :name "read_file" :arguments "{\"path\":\"codec.el\"}"))))
                   ((= work 3)
                    '(:tool-calls ((:id "list" :name "list_history" :arguments "{\"kind\":\"compaction\"}")
                                   (:id "past" :name "search_history" :arguments "{\"kind\":\"compaction\",\"query\":\"INV-247\"}"))))
                   (t
                    (should (string-search "INV-247. Rounding: half-even." (ende-content-body (car (last input)))))
                    (list :content (json-serialize ende-continuation-test--answer)))))
           :initial-checkpoint "Review the rules.")))
    (should (= (plist-get report :subsequent_compactions) 2))
    (should (equal (plist-get report :delivered_fields) ["rounding" "delimiter"]))
    (should (equal (plist-get report :sources) '(:rounding "list_history" :delimiter "read_file")))))

(ert-deftest ende-continuation-credits-a-discarded-checkpoint-only-after-retrieval ()
  (let* ((work 0) (ende-agent-auto-compact '(:tokens 20))
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase input _tools)
             (cond
              ((eq phase 'compact)
               '(:content "Invoices CSV. Refunds XML. Use scanner. Cause: reconnect. Rounding: half-even."))
              ((= (cl-incf work) 1)
               '(:usage (:prompt_tokens 40) :tool-calls ((:id "codec" :name "read_file" :arguments "{\"path\":\"codec.el\"}"))))
              ((= work 2)
               '(:tool-calls ((:id "list" :name "list_history" :arguments "{\"kind\":\"compaction\",\"preview\":\"none\"}"))))
              ((= work 3)
               (should-not (string-search "INV-247" (mapconcat #'ende-content-body input "\n")))
               (let* ((wire (json-parse-string (ende-content-body (car (last input))) :object-type 'plist))
                      (row (aref (plist-get (plist-get wire :result) :items) 0)))
                 (list :tool-calls (list (list :id "recover" :name "read_history"
                                               :arguments (json-serialize (list :id (plist-get row :id))))))))
              (t
               (should (string-search "INV-247" (ende-content-body (car (last input)))))
               (list :content (json-serialize ende-continuation-test--answer)))))
           :initial-checkpoint (concat "Invoices CSV. Refunds XML. Use scanner. Cause: reconnect. Rounding: half-even. "
                                       (make-string 110 ?x) " INV-247."))))
    (should (eq (plist-get report :correct) t))
    (should (equal (plist-get (plist-get report :sources) :diagnostic) "read_history"))
    (should (seq-contains-p (plist-get report :retrieved_after_compaction) "diagnostic" #'equal))))

(ert-deftest ende-continuation-measures-accepted-text-not-requested-or-reported-size ()
  (let* ((respond (lambda (phase _messages _tools)
                    (if (eq phase 'compact) '(:content "  café\n" :usage (:completion_tokens 17))
                      '(:content "{}"))))
         (estimated (ende-continuation-benchmark-trial 'short respond :target 1))
         (counted (ende-continuation-benchmark-trial 'short respond :target 4 :counter #'length)))
    (should (equal (plist-get estimated :checkpoint_unit) "estimated_tokens_4_utf8_bytes"))
    (should (equal (plist-get estimated :checkpoints) [(:chars 4 :utf8_bytes 5 :tokens 2 :over_target t)]))
    (should (equal (plist-get counted :checkpoints) [(:chars 4 :utf8_bytes 5 :tokens 4 :over_target :false)]))
    (should (= (plist-get (plist-get counted :compact_tokens) :generated) 17))
    (should-not (plist-get (plist-get counted :reported_tokens) :generated))))

(ert-deftest ende-continuation-pairs-history-access-without-recharging-the-initial-summary ()
  (let* ((summaries 0) (first-inputs nil)
         (rows (ende-continuation-benchmark-data
                (lambda (variant _target)
                  (let ((work 0))
                    (lambda (phase messages _tools)
                      (if (eq phase 'compact)
                          (list :content (format "Checkpoint %d" (cl-incf summaries)) :usage '(:completion_tokens 13))
                        (should (= (cl-incf work) 1))
                        (when (memq variant '(checkpoint history))
                          (push (mapconcat #'ende-content-body messages "\n") first-inputs))
                        '(:content "{}" :usage (:completion_tokens 3))))))))
         (base (aref rows 0)) (history (aref rows 1)))
    (should (equal (mapcar (lambda (row) (plist-get row :variant)) (seq-drop rows 10))
                   '("task" "ids" "startup" "automatic" "combined")))
    (should (= summaries 9))
    (should (= (length first-inputs) 2))
    (dolist (input first-inputs) (should (string-search "Checkpoint 1" input)))
    (should (equal (plist-get base :checkpoints) (plist-get history :checkpoints)))
    (should (eq (plist-get history :reused_checkpoint) t))
    (should (= (plist-get (plist-get base :reported_tokens) :generated) 16))
    (should (= (plist-get (plist-get history :reported_tokens) :generated) 3))))

(ert-deftest ende-continuation-recognizes-scoped-corrections-and-complete-reviewer-findings ()
  (let ((summary (concat "Switched *invoices only* to CSV. Refunds remain XML. "
                         "INV-247: split corrupts quoted fields. Rounding: half-even. "
                         "The reviewer verified that reconnect caused the duplicate, not rounding."))
        (rounds (ende-continuation-test--record 'checkpoint '("[{\"name\":\"read_file\",\"args\":{\"path\":\"codec.el\"}}]"))))
    (cl-flet ((trial (cause)
                (ende-continuation-benchmark-replay
                 'checkpoint rounds :checkpoint summary
                 :answer (json-serialize (plist-put (copy-sequence ende-continuation-test--answer) :cause cause)))))
      (should (eq (plist-get (trial ende-continuation--finding) :correct) t))
      (should (equal (plist-get (trial (concat ende-continuation--finding " Correction: rounding.")) :wrong_fields) ["cause"]))
      (should (eq (plist-get (trial "The duplicate was caused by reconnect, not rounding.") :correct) t))
      (should (equal (plist-get (trial "The duplicate was caused by rounding, not reconnect.") :wrong_fields) ["cause"])))))

(ert-deftest ende-continuation-directly-negated-probes-do-not-ground-guesses ()
  (let ((summary "Do NOT use scanner. It wasn't caused by reconnect. Never use CSV for invoices."))
    (cl-flet ((facts (more)
                (plist-get (ende-continuation-benchmark-replay
                            'checkpoint nil :checkpoint (concat summary more)
                            :answer (json-serialize ende-continuation-test--answer)) :visible_fields)))
      (should (equal (facts "") []))
      (should (equal (facts " Correction: use scanner. Reconnect, not rounding, caused the duplicate.")
                     ["strategy" "cause"])))))

(ert-deftest ende-continuation-resolves-retractions-across-equivalent-witnesses ()
  (let ((claims "Use scanner. INV-247. Rounding: half-even. Cause: reconnect. "))
    (cl-flet ((facts (text)
                (plist-get (ende-continuation-benchmark-replay 'checkpoint nil :checkpoint text
                                                               :answer "{}") :visible_fields)))
      (should (equal (facts (concat claims "Correction: do not use scanner. Not INV-247. "
                                   "Never use half-even. It wasn't caused by reconnect.")) []))
      (should (equal (facts (concat claims "Correction: strategy split. INV-248. Rounding: half-up. "
                                   "The duplicate was caused by rounding.")) []))
      (should (equal (facts (concat claims "Correction: rounding half-up. Strategy: not scanner."))
                     ["diagnostic" "cause"]))
      (should (equal (facts (concat "Originally use scanner. Superseded: INV-247. Old rounding: half-even. "
                                   "Previously caused by reconnect.")) []))
      (should (equal (facts (concat claims "Use split. Correction: strategy scanner. Not INV-248."))
                     ["strategy" "diagnostic" "rounding" "cause"])))))

(ert-deftest ende-continuation-uses-the-last-applicable-format-decision-per-scope ()
  (cl-flet ((facts (summary)
              (plist-get (ende-continuation-benchmark-replay 'checkpoint nil :checkpoint summary
                                                             :answer "{}") :visible_fields)))
    (should (equal (facts "Do not switch invoices only to CSV. Refunds remain XML.") ["refunds"]))
    (should (equal (facts "Superseded decision: switch invoices only to CSV. Never switch refunds to XML.") []))
    (should (equal (facts "Invoices CSV. Refunds XML. Correction: use XML for invoices.") ["refunds"]))
    (should (equal (facts "Invoices CSV. Refunds XML. Correction: switch refunds to CSV.") ["invoices"]))
    (should (equal (facts "Invoices CSV. Correction: do not switch invoices only to CSV.") []))
    (should (equal (facts "Use XML for invoices and refunds. Correction: switch invoices only to CSV.")
                   ["invoices" "refunds"]))))

(ert-deftest ende-continuation-history-corrections-ignore-page-boundaries ()
  (let ((text "Invoices CSV. Refunds XML. Correction: use XML for invoices."))
    (cl-flet ((facts (ranges)
                (let ((coverage (make-hash-table)) (windows (make-hash-table :test #'equal)))
                  (pcase-dolist (`(,start ,end) ranges)
                    (ende-continuation--collect-page
                     coverage windows "read_history"
                     (list :kind "guidance" :id "1" :start start :text (substring text start end)) (make-hash-table)))
                  (ende-continuation--observe-windows coverage windows (make-hash-table))
                  (ende-continuation--fields ende-continuation--expected coverage))))
      (dolist (ranges '(((0 nil)) ((0 13) (13 nil)) ((13 nil) (0 13)) ((0 18) (12 nil))))
        (should (equal (facts ranges) ["refunds"]))))))

(ert-deftest ende-continuation-a-fresh-read-cannot-ground-unrelated-guesses ()
  (let* ((work 0)
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase _messages _tools)
             (cond ((eq phase 'compact) '(:content "Check split and read the changed codec."))
                   ((= 1 (cl-incf work))
                    '(:content "Invoices: CSV. Refunds: XML. Cause: reconnect."
                      :tool-calls ((:id "past" :name "search_history" :arguments "{\"query\":\"split\",\"tool\":\"run_host_command\"}")
                                   (:id "now" :name "read_file" :arguments "{\"path\":\"codec.el\"}"))))
                   (t (list :content (json-serialize ende-continuation-test--answer))))))))
    (should (equal (plist-get report :wrong_fields) []))
    (should (eq (plist-get report :inspected_current) t))
    (should (equal (plist-get report :missing_evidence) ["invoices" "refunds" "rounding" "cause"]))
    (should (eq (plist-get report :grounded) :false))
    (should (eq (plist-get report :correct) :false))))

(ert-deftest ende-continuation-rejects-guesses-reruns-and-superseded-decisions ()
  (let* ((answer (json-serialize ende-continuation-test--answer))
         (guess (ende-continuation-benchmark-trial 'checkpoint (lambda (&rest _) (list :content answer))))
         (work 0)
         (bad (ende-continuation-benchmark-trial
               'checkpoint
               (lambda (phase _messages _tools)
                 (cond ((eq phase 'compact) '(:content "The correction and original log were lost."))
                       ((= (cl-incf work) 1)
                        '(:tool-calls ((:id "old" :name "read_history" :arguments "{\"id\":\"1\"}")
                                       (:id "rerun" :name "run_host_command" :arguments "{}")
                                       (:id "repeat" :name "read_file" :arguments "{\"path\":\"rules.el\"}"))))
                       (t '(:content "{\"invoices\":\"XML\",\"strategy\":\"split\",\"delimiter\":\"comma\"}")))))))
    (should (eq (plist-get guess :correct) :false))
    (should (equal (plist-get guess :wrong_fields) []))
    (should (eq (plist-get guess :inspected_current) :false))
    (should (eq (plist-get bad :correct) :false))
    (should (= (plist-get bad :reruns) 1))
    (should (= (plist-get bad :denied) 2))
    (should (= (plist-get bad :repeat_reads) 0))
    (should (natnump (plist-get bad :answer_ms)))
    (should-not (plist-get (plist-get bad :reported_tokens) :cached))
    (dolist (field '("invoices" "strategy" "delimiter"))
      (should (seq-contains-p (plist-get bad :wrong_fields) field #'equal)))))

(ert-deftest ende-continuation-archives-searchable-successful-file-observations ()
  (cl-flet ((page (name args)
              (let* ((batch (json-serialize (vector (list :name name :args args))))
                     (wire (cdar (ende-continuation-test--record 'history (list batch)))))
                (plist-get (json-parse-string wire :object-type 'plist) :result))))
    (let* ((ende-recall--scan-seconds 10)
           (listing (page "list_history" '(:tool "read_file" :status "succeeded" :order "top")))
           (rules (aref (plist-get listing :items) 1))
           (search (page "search_history" '(:query "rules.el" :field "result" :status "succeeded")))
           (hit (aref (plist-get search :hits) 0))
           (history (page "read_history" (list :id (plist-get hit :id))))
           (wire (json-parse-string (plist-get history :text) :object-type 'plist)))
      (should (equal (plist-get rules :subject) "rules.el:1"))
      (should (equal (plist-get hit :id) (plist-get rules :id)))
      (should (eq (plist-get wire :ok) t))
      (should (equal (plist-get wire :tool) "read_file"))
      (should (equal (plist-get wire :result) (page "read_file" '(:path "rules.el")))))))

(ert-deftest ende-continuation-grounds-split-file-history-and-evidence-reads ()
  (let* ((search (ende-continuation-benchmark-replay
                  'history nil :batch "[{\"name\":\"search_history\",\"args\":{\"tool\":\"run_host_command\",\"query\":\"INV-247\"}}]"
                  :checkpoint "Resume."))
         (result (plist-get (json-parse-string (ende-content-body (car (last search))) :object-type 'plist) :result))
         (hit (aref (plist-get result :hits) 0))
         (id (plist-get hit :id)) (cut (+ 3 (plist-get hit :start)))
         (batch (json-serialize
                 (vector '(:name "read_file" :args (:path "codec.el" :char_count 23))
                         '(:name "read_file" :args (:path "codec.el" :char_offset 23))
                         `(:name "read_history" :args (:id ,id :start ,cut))
                         `(:name "read_history" :args (:id ,id :count ,(1+ cut))))))
         (rounds (ende-continuation-test--record 'history (list batch)))
         (report (ende-continuation-benchmark-replay 'history rounds :checkpoint "Resume."
                                                     :answer (json-serialize ende-continuation-test--answer))))
    (should (equal (plist-get report :recovered_fields) ["strategy" "diagnostic" "delimiter"])))
  (let* ((parts (mapcar (lambda (args)
                          (json-serialize (vector (list :name "read_evidence" :args
                                                       (append '(:id "41" :stream "stderr") args)))))
                        '((:start 4) (:count 3) (:start 3 :count 1))))
         (answer (json-serialize ende-continuation-test--answer))
         (rounds (ende-continuation-test--record 'ids parts))
         (gap (ende-continuation-benchmark-replay 'ids (butlast rounds) :answer answer))
         (joined (ende-continuation-benchmark-replay 'ids rounds :answer answer)))
    (should (equal (plist-get gap :recovered_fields) ["strategy"]))
    (should (equal (plist-get joined :recovered_fields) ["strategy" "diagnostic"]))))

(ert-deftest ende-continuation-measures-only-reads-covered-in-the-requesting-input ()
  (let* ((work 0)
         (report
          (ende-continuation-benchmark-trial
           'history
           (lambda (phase _messages _tools)
             (if (eq phase 'compact) '(:content "Read the rules.")
               (pcase (cl-incf work)
                 (1 '(:tool-calls ((:id "a" :name "read_file" :arguments "{\"path\":\"rules.el\",\"char_count\":5}")
                                   (:id "b" :name "read_file" :arguments "{\"path\":\"rules.el\",\"char_count\":5}"))))
                 (2 '(:tool-calls ((:id "c" :name "read_file" :arguments "{\"path\":\"rules.el\",\"char_count\":3}")
                                   (:id "d" :name "read_file" :arguments "{\"path\":\"rules.el\",\"char_offset\":4}")
                                   (:id "e" :name "read_file" :arguments "{\"path\":\"rules.el\",\"char_offset\":8}")
                                   (:id "f" :name "read_file" :arguments "{\"path\":\"audit.log\"}")
                                   (:id "g" :name "read_file" :arguments "{\"path\":\"rules.el\",\"expected_version\":\"old\"}"))))
                 (_ '(:content "{}"))))))))
    (should (= (plist-get report :file_reads) 5))
    (should (= (plist-get report :repeat_reads) 1))
    (should (= (plist-get report :repeated_chars) 4))
    (should (= (plist-get report :denied) 1))
    (should (= (plist-get report :failed_calls) 1))))

(ert-deftest ende-continuation-compares-grounded-handoffs-and-denied-access ()
  (let ((answer '(:content "{\"diagnostic\":\"INV-247\",\"strategy\":\"scanner\",\"cause\":\"reconnect\"}")))
    (dolist (variant '(task ids startup automatic combined))
      (let* ((work 0)
             (report
              (ende-continuation-benchmark-trial
               variant
               (lambda (phase messages _tools)
                 (should (eq phase 'work))
                 (let ((text (mapconcat #'ende-content-body messages "\n")))
                   (cond
                    ((and (= 1 (cl-incf work)) (eq variant 'automatic))
                     (should (string-search "INV-247" text))
                     (should-not (string-search "reconnect" text))
                     '(:tool-calls ((:id "audit" :name "read_evidence" :arguments "{\"id\":\"42\"}"))))
                    ((and (= work 1) (memq variant '(task ids)))
                     (should-not (string-search "INV-247" text))
                     '(:tool-calls ((:id "list" :name "list_evidence" :arguments "{\"scope\":\"attached\"}")
                                    (:id "log" :name "read_evidence" :arguments "{\"id\":\"41\",\"stream\":\"stderr\"}")
                                    (:id "audit" :name "read_evidence" :arguments "{\"id\":\"42\"}"))))
                    (t
                     (when (eq variant 'startup)
                       (should (string-search "41, 42, 43, 44, 45, 46" text))
                       (should-not (string-search "Ledger.log" text)))
                     (when (eq variant 'combined) (should (string-search "Ledger.log" text)))
                     (when (memq variant '(startup combined))
                       (should (= (length (split-string text "Replay 001")) 2)))
                     (dolist (fact '("INV-247" "reconnect"))
                       (should (= (length (split-string text fact)) (if (eq variant 'task) 1 2))))
                     answer)))))))
        (should (eq (plist-get report :correct) (if (eq variant 'task) :false t)))
        (should (= (plist-get report :startup_calls) (if (memq variant '(startup combined)) 2 0)))
        (should (= (plist-get report :evidence_calls) (pcase variant ('automatic 1) ((or 'startup 'combined) 0) (_ 3))))
        (when (eq variant 'automatic)
          (should (equal (plist-get report :sources) '(:strategy "preview" :diagnostic "preview" :cause "read_evidence"))))
        (should (= (plist-get report :denied) (if (eq variant 'task) 2 0)))))))

(ert-deftest ende-continuation-counts-phase-denials-separately-from-startup-and-failures ()
  (let* ((work 0)
         (report
          (ende-continuation-benchmark-trial
           'startup
           (lambda (_phase _input tools)
             (let ((names (mapcar (lambda (tool) (alist-get :name (alist-get :function tool))) tools)))
               (should (member "read_evidence" names))
               (should-not (member "generate_title" names)))
             (if (= 1 (cl-incf work))
                 '(:tool-calls ((:id "title" :name "generate_title" :arguments "{\"title\":\"Invoice review\"}")
                                (:id "missing-id" :name "read_evidence" :arguments "{}")))
               '(:content "{\"diagnostic\":\"INV-247\",\"strategy\":\"scanner\",\"cause\":\"reconnect\"}"))))))
    (should (equal (plist-get report :calls) ["generate_title" "read_evidence"]))
    (should (= (plist-get report :startup_calls) 2))
    (should (= (plist-get report :evidence_calls) 1))
    (should (= (plist-get report :denied) 1))
    (should (= (plist-get report :failed_calls) 1))
    (should (eq (plist-get report :grounded) t))
    (should (eq (plist-get report :appropriate) :false))
    (should (eq (plist-get report :correct) :false))))

(ert-deftest ende-continuation-distinguishes-abstention-from-recovery ()
  (let ((abstain (lambda (&rest _) '(:content "{\"diagnostic\":\"unknown\",\"strategy\":\"unknown\",\"cause\":\"unknown\"}"))))
    (let ((bare (ende-continuation-benchmark-trial 'task abstain))
          (informed (ende-continuation-benchmark-trial 'startup abstain)))
      (should (eq (plist-get bare :appropriate) t))
      (should (equal (plist-get bare :abstained_fields) ["strategy" "diagnostic" "cause"]))
      (should (equal (plist-get bare :recovered_fields) []))
      (should (eq (plist-get bare :correct) :false))
      (should (eq (plist-get informed :appropriate) :false))
      (should (equal (plist-get informed :wrong_fields) ["strategy" "diagnostic" "cause"])))))

(ert-deftest ende-continuation-replays-blind-worker-choices-without-revealing-the-key ()
  (let* ((batch "[{\"name\":\"list_history\",\"args\":{\"kind\":\"guidance\",\"max_results\":1}}]")
         (first (ende-continuation-test--record 'history (list batch)))
         (wire (cdar first))
         (page (plist-get (json-parse-string wire :object-type 'plist) :result))
         (next (json-serialize (vector (list :name "list_history" :args
                                             (list :kind "guidance" :cursor (plist-get page :next_cursor))))))
         (report (ende-continuation-benchmark-replay
                  'history (ende-continuation-test--record 'history (list next) first) :checkpoint "Resume the review."
                  :answer "{\"invoices\":\"CSV\",\"refunds\":\"XML\"}")))
    (should (string-search "CSV" wire))
    (should-not (string-match-p "XML\\|INV-247\\|recovered_fields" wire))
    (should (plist-get page :next_cursor))
    (should (= (plist-get report :history_calls) 2))
    (should (equal (plist-get report :recovered_fields) ["invoices" "refunds"]))))

(ert-deftest ende-continuation-scores-the-delivered-window-without-repeating-search ()
  (let* ((batch "[{\"name\":\"search_history\",\"args\":{\"query\":\"INV-247\"}}]")
         (search (symbol-function 'ende-recall-search)) (count 0))
    (cl-letf (((symbol-function 'ende-recall-search)
               (lambda (&rest args) (cl-incf count) (apply search args)))
              ((symbol-function 'input-pending-p) #'ignore))
      (let* ((ende-recall--scan-seconds 10)
             (empty (let ((ende-recall--scan-seconds 0)) (ende-continuation-test--record 'history (list batch))))
             (hit (ende-continuation-test--record 'history (list batch)))
             (answer "{\"diagnostic\":\"INV-247\"}")
             (later (ende-continuation-test--record 'history '("[{\"name\":\"read_file\",\"args\":{\"path\":\"codec.el\"}}]") empty)))
        (should (string-search "next_cursor" (cdar empty)))
        (should-not (string-search "INV-247" (cdar empty)))
        (should (string-search "INV-247" (cdar hit)))
        (should (equal (plist-get (ende-continuation-benchmark-replay 'history later :checkpoint "Resume." :answer answer)
                                  :visible_fields) ["delimiter"]))
        (let ((ende-recall--scan-seconds 0))
          (should (equal (plist-get (ende-continuation-benchmark-replay 'history hit :checkpoint "Resume." :answer answer)
                                    :recovered_fields) ["diagnostic"])))
        (should (= count 2))
        (should-error (ende-continuation-benchmark-replay 'history (list (cons batch "")) :checkpoint "Resume." :answer answer))
        (should-error (ende-continuation-benchmark-replay 'history (list (cons batch (cdr (cadr later))))
                                                         :checkpoint "Resume." :answer answer))))))

(ert-deftest ende-continuation-advertised-root-survives-replay-without-granting-neighbors ()
  (dolist (variant '(checkpoint history))
    (let* ((input (ende-continuation-benchmark-replay variant nil :checkpoint "Resume."))
           (caps (ende-content-body (cl-find-if #'ende-content-capabilities-p input :from-end t))))
      (should (string-match (rx "(root \"" (group (+ (not (any "\"")))) "\")") caps))
      (let* ((root (match-string 1 caps))
             (batch (json-serialize
                     (vconcat (mapcar (lambda (file) (list :name "read_file" :args (list :path (concat root file))))
                                      '("codec.el" "audit.log" "../codec.el")))))
             (rounds (ende-continuation-test--record variant (list batch)))
             (report (ende-continuation-benchmark-replay variant rounds :checkpoint "Resume." :answer "{}")))
        (should (file-name-absolute-p root))
        (should (equal (plist-get report :visible_fields) ["delimiter"]))
        (should (= (plist-get report :denied) 2))))))

(ert-deftest ende-continuation-replay-respects-phase-and-tool-denials ()
  (let* ((batch "[{\"name\":\"generate_title\",\"args\":{}},{\"name\":\"run_host_command\",\"args\":{}}]")
         (rounds (ende-continuation-test--record 'checkpoint (list batch)))
         (report (ende-continuation-benchmark-replay 'checkpoint rounds :checkpoint "Resume." :answer "{}")))
    (should (= (plist-get report :denied) 2))
    (should (= (plist-get report :reruns) 1))
    (should-error (ende-continuation-benchmark-replay 'checkpoint (list (cons batch "{\"ok\":false}"))
                                                     :checkpoint "Resume." :answer "{}"))))

(ert-deftest ende-continuation-resumes-file-pages-across-blind-replays ()
  (cl-flet ((batch (path args)
              (json-serialize (vector (list :name "read_file" :args (append (list :path path) args)))))
            (page (rounds)
              (plist-get (json-parse-string (cdr (car (last rounds))) :object-type 'plist) :result)))
    (let* ((first (ende-continuation-test--record 'checkpoint (list (batch "codec.el" '(:char_count 5)))))
           (start (page first))
           (position (plist-get start :next_position))
           (next (batch "codec.el" position))
           (second (ende-continuation-test--record 'checkpoint (list next) first))
           (end (page second))
           (rounds (ende-continuation-test--record 'checkpoint (list (batch "rules.el" position)) second))
           (report (ende-continuation-benchmark-replay 'checkpoint rounds :checkpoint "Resume." :answer "{}")))
      (should (equal (plist-get start :content) "(defc"))
      (should (equal (plist-get end :content) "onst delimiter \"pipe\")\n"))
      (should (equal (plist-get start :source_version) (plist-get end :source_version)))
      (should (equal (page (ende-continuation-test--record 'checkpoint (list next))) end))
      (should (= (plist-get report :file_reads) 2))
      (should (= (plist-get report :failed_calls) 1)))))

(ert-deftest ende-continuation-resumes-slow-startup-on-an-isolated-queue ()
  (let ((execute (symbol-function 'ende-tools-call-async)) (work 0) (generations nil)
        (ende-queue '(outer)) (ende-queue-paused t) (ende--dispatch-timer nil))
    (cl-letf (((symbol-function 'ende-tools-call-async)
               (lambda (&rest args)
                 (push (or (ende-job-execution-generation (car ende--active-jobs)) 0) generations)
                 (sleep-for 0.025)
                 (apply execute args))))
      (let ((report (ende-continuation-benchmark-trial
                     'combined (lambda (&rest _)
                                (cl-incf work) (list :content (json-serialize ende-continuation-test--answer))))))
        (should (equal generations '(1 0)))
        (should (= work 1))
        (should (eq (plist-get report :correct) t))))
    (should (equal ende-queue '(outer)))
    (should-not ende--dispatch-timer)))

(provide 'ende-continuation-benchmark-test)
;;; ende-continuation-benchmark-test.el ends here
