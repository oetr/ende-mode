;;; ende-recall-test.el --- Selected history browsing tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'ende-recall)

(defun ende-test--recall-item (id text &optional time)
  (list :id id :kind "tool" :revision text
        :header (list :tool "read_file" :time time :status "succeeded" :result_chars (length text) :arguments_chars 2
                      :subject "{}" :samples (ende-tool-store-samples (length text) (lambda (i n) (substring text i (+ i n)))))
        :read (lambda (field i n) (substring (if (equal field "result") text "{}") i (+ i n)))))

(ert-deftest ende-test/recall-list-cursor-is-stable-across-appends-not-scope-edits ()
  (let* ((a (ende-test--recall-item "a" "one")) (b (ende-test--recall-item "b" "two" "2026-03-01T04:05:06Z"))
         (c (ende-test--recall-item "c" "three")) (rows (list a b))
         (page (ende-recall-list rows '(:max_results 1 :preview "none"))) (cursor (plist-get page :next_cursor)))
    (should (equal (plist-get (aref (plist-get page :items) 0) :id) "b"))
    (should-not (plist-member (aref (plist-get page :items) 0) :samples))
    (should (= (plist-get page :page_size) 1)) (should (= (plist-get page :visible_count) 2))
    (should (equal (plist-get (aref (plist-get (ende-recall-list (list a b c) (list :cursor cursor)) :items) 0) :id) "a"))
    (should-error (ende-recall-list (list b c) (list :cursor cursor)))
    (should-error (ende-recall-list rows (list :cursor cursor :status "failed")))
    (should-error (ende-recall-list rows (list :cursor cursor :anchor "b")))
    (should (equal (plist-get (aref (plist-get (ende-recall-list rows '(:order "top" :anchor "a")) :items) 0) :id) "b"))
    (let ((dated (ende-recall-list rows '(:since "2025-01-01T00:00:00Z"))))
      (should (= (plist-get dated :undated_excluded) 1)) (should (= (plist-get dated :visible_count) 1)))
    (let ((other (ende-recall-list rows '(:tool "another_tool" :since "2025-01-01T00:00:00Z"))))
      (should (zerop (plist-get other :undated_excluded))) (should (zerop (plist-get other :visible_count))))))

(ert-deftest ende-test/recall-search-resumes-a-split-match-and-reads-exact-characters ()
  (let* ((text (concat (make-string 20 ?δ) "needle" (make-string 200 ?x)))
         (rows (list (ende-test--recall-item "id" text))) (ende-tools--scan-chars 12)
         (page (ende-recall-search rows '(:query "needle"))) (cursor (plist-get page :next_cursor)))
    (should (equal (plist-get page :hits) [])) (should cursor)
    (let* ((hit (aref (plist-get (ende-recall-search rows (list :query "needle" :cursor cursor)) :hits) 0))
           (read (ende-recall-read rows (list :id "id" :field "result" :start (plist-get hit :start) :count 6))))
      (should (equal (plist-get hit :field) "result")) (should (= (plist-get hit :start) 20))
      (should (string-search "needle" (plist-get hit :snippet)))
      (should (equal (plist-get read :text) "needle")) (should (= (plist-get read :next_start) 26))
      (should (= (plist-get read :length_chars) 226)))
    (should-error (ende-recall-read rows '(:id "not-selected")))
    (let* ((ende-tools-max-browse-output-bytes 180)
           (read (ende-recall-read rows '(:id "id" :count 200))))
      (should (> (plist-get read :next_start) 0))
      (should (< (plist-get read :next_start) 200))
      (should (<= (ende-tools--browse-response-bytes 'read_history read) 180)))))

(provide 'ende-recall-test)
;;; ende-recall-test.el ends here
