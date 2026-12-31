;;; ende-activity-plot.el --- Plot recorded Ende activity -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:
;; Optional analysis for the activity-plot skill; not part of live recording.
;; Keep the measured series independent of its presentation and never return
;; message text, tool arguments, or reply contents in it.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'svg)
(require 'url-util)
(require 'ende-artifact)
(require 'ende-recorder)

(defconst ende-activity-plot--tool-cohort
  " FROM archive.tools t JOIN archive.attempts a ON a.id=t.attempt
     JOIN archive.requests q ON q.id=a.request JOIN archive.runs r ON r.id=q.run
    WHERE t.started>=?1 AND t.started<?2 AND (?3 IS NULL OR r.directory=?3) ")

(defun ende-activity-plot--calls (db bounds)
  "Count executions (including unfinished ones) in DB within BOUNDS."
  (list :rows
        (vconcat (mapcar (lambda (row) (vconcat row))
                         (sqlite-select
                          db (concat "SELECT coalesce(t.name,'(unnamed)'),count(*)"
                                     ende-activity-plot--tool-cohort
                                     "GROUP BY 1 ORDER BY 2 DESC,1 COLLATE BINARY") bounds)))))

(defun ende-activity-plot--durations (db)
  "Count every execution in DB by duration band or reason for exclusion."
  (let ((rows (vconcat (mapcar (lambda (label) (vector label 0))
                               '("0 ms" "Over 0, under 100 ms" "100 ms to under 1 s"
                                 "1 s to under 10 s" "10 s to under 1 min" "1 min or more"))))
        (unfinished 0) (invalid 0))
    ;; REAL affinity does not require numeric storage. Exclude bad clocks and
    ;; non-finite differences rather than silently putting them in a tail bin.
    (pcase-dolist (`(,band ,n)
                   (sqlite-select
                    db "WITH timings AS (
                          SELECT started,finished,1000.0*(finished-started) AS ms FROM archive.tools)
                        SELECT CASE WHEN finished IS NULL THEN 'unfinished'
                                    WHEN typeof(started) NOT IN ('integer','real')
                                      OR typeof(finished) NOT IN ('integer','real')
                                      OR ms IS NULL OR ms NOT BETWEEN 0 AND 1.7976931348623157e308 THEN 'invalid'
                                    WHEN ms=0 THEN 0 WHEN ms<100 THEN 1 WHEN ms<1000 THEN 2
                                    WHEN ms<10000 THEN 3 WHEN ms<60000 THEN 4 ELSE 5 END AS band,count(*)
                          FROM timings GROUP BY band"))
      (pcase band
        ("unfinished" (setq unfinished n))
        ("invalid" (setq invalid n))
        (_ (aset (aref rows band) 1 n))))
    (list :rows rows :unfinished unfinished :invalid invalid)))

(defun ende-activity-plot--retries (db bounds)
  "Classify requests with an observed failed attempt in DB within BOUNDS."
  (let ((rows (sqlite-select
               db "WITH cohort AS (
                     SELECT q.id FROM archive.requests q JOIN archive.runs r ON r.id=q.run
                      WHERE q.started>=?1 AND q.started<?2 AND (?3 IS NULL OR r.directory=?3)),
                   observed AS (
                     SELECT a.request,a.ordinal,CASE WHEN a.finished<?2 THEN a.status END AS status
                       FROM archive.attempts a JOIN cohort ON cohort.id=a.request WHERE a.started<?2),
                   failures AS (
                     SELECT request,max(ordinal) AS last FROM observed GROUP BY request
                      HAVING sum(CASE WHEN status='failed' THEN 1 ELSE 0 END)>0)
                   SELECT CASE WHEN o.status='succeeded' THEN 'Recovered'
                               WHEN o.status='failed' AND f.last=1 THEN 'Not retried'
                               WHEN o.status='failed' THEN 'Failed after retry'
                               ELSE 'Unfinished or unknown' END,count(*)
                     FROM failures f JOIN observed o ON o.request=f.request AND o.ordinal=f.last
                    GROUP BY 1 ORDER BY 1 COLLATE BINARY" bounds)))
    (list :rows (vconcat (mapcar (lambda (row) (vconcat row)) rows)))))

(defconst ende-activity-plot--read-limit 250
  "Refuse a crowded scatter plot rather than silently sample reads.")

(defun ende-activity-plot--content-bytes (reply)
  "Return successful REPLY's UTF-8 content length, `failed', or nil.
Measure the decoded string, not JSON escaping, character count, or file size."
  (when (stringp reply)
    (let ((object (condition-case nil (json-parse-string reply) (json-error nil))))
      (when (hash-table-p object)
        (pcase (gethash "ok" object)
          (:false 'failed)
          ('t (when-let* ((result (gethash "result" object)) ((hash-table-p result))
                          (content (gethash "content" result)) ((stringp content)))
                (length (encode-coding-string content 'utf-8-unix)))))))))

(defun ende-activity-plot--reads (db bounds tool)
  "Pair successful TOOL reply text bytes with elapsed milliseconds in BOUNDS."
  ;; Sort only keys.  Including the reply in an ORDER BY query can spool
  ;; the entire population's private text before SQLite returns even one row.
  (let ((calls (sqlite-select db (concat "SELECT t.id,t.started,t.finished,t.result" ende-activity-plot--tool-cohort
                                         "AND t.name=?4 ORDER BY t.started,t.id LIMIT ?5")
                              (vconcat bounds (vector tool (1+ ende-activity-plot--read-limit)))))
        (unfinished 0) (failed 0) (unusable 0) rows)
    (when (> (length calls) ende-activity-plot--read-limit)
      (user-error "Over %d %s calls; narrow the interval or run directory" ende-activity-plot--read-limit tool))
    (pcase-dolist (`(,id ,start ,end ,hash) calls)
      (cond ((or (null end) (>= end (aref bounds 1))) (cl-incf unfinished))
            ((or (< end start) (null hash)) (cl-incf unusable))
            (t (let ((reply (caar (sqlite-select db "SELECT CAST(bytes AS TEXT) FROM archive.blobs WHERE hash=?"
                                                 (vector hash)))))
                 (pcase (ende-activity-plot--content-bytes reply)
                   ('failed (cl-incf failed))
                   ((and (pred integerp) bytes) (push (vector id bytes (* 1000.0 (- end start))) rows))
                   (_ (cl-incf unusable)))))))
    (list :rows (vconcat (nreverse rows)) :unfinished unfinished :failed failed :unusable unusable)))

(defun ende-activity-plot--attach (db file)
  "Attach local absolute FILE read-only to the in-memory DB as archive.
Emacs 30's `sqlite-open' has no read-only argument and expands filenames.
ATTACH accepts a parameterized SQLite URI and honors live committed WAL."
  (let* ((path (if (string-prefix-p "/" file) file (concat "/" file)))
         (uri (concat "file://" (mapconcat #'url-hexify-string (split-string path "/") "/") "?mode=ro&cache=private")))
    (sqlite-execute db "ATTACH DATABASE ? AS archive" (vector uri))))

(defun ende-activity-plot--checked-file (file)
  "Check private archive FILE without writes and return its absolute name."
  (unless (and (stringp file) (not (file-remote-p file)) (file-regular-p file))
    (user-error "No local Ende activity archive at %s (recording is optional)" file))
  (setq file (expand-file-name file))
  (ende-file-protect-sqlite file nil t)
  (ende-recorder--check-header file)
  file)

(defun ende-activity-plot--read (file function)
  "Call FUNCTION with a read-only snapshot of private activity archive FILE."
  (setq file (ende-activity-plot--checked-file file))
  (let ((db (ende-recorder-open-reader file t)))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA trusted_schema=OFF")
          (ende-activity-plot--attach db file)
          (sqlite-execute db "BEGIN")
          (unless (and (= (caar (sqlite-select db "PRAGMA archive.application_id")) ende-recorder--application-id)
                       (= (caar (sqlite-select db "PRAGMA archive.user_version")) (ende-recorder--check-header file)))
            (error "Not a supported Ende activity archive"))
          (funcall function db))
      (sqlite-close db))))

(defun ende-activity-plot-data (file recipe &optional from until directory)
  "Read a RECIPE series from one read-only transaction on local archive FILE.
For `tool-durations', omit all bounds: rows are [duration-band count] for
all recorded executions, plus separate counts of unfinished and invalid times.
Otherwise FROM (inclusive) and UNTIL (exclusive) are integer UTC seconds.
DIRECTORY, if non-nil, matches the recorded run directory exactly.
Select by tool start or (for retries) request start; observe finishes before
UNTIL.  Rows are [label count] for `tool-calls' and `retry-outcomes', or
[execution-id UTF-8-content-bytes elapsed-ms] for `read-file-latency' and
`read-buffer-latency'.  The latter also report excluded outcome counts."
  (if (equal recipe "tool-durations")
      (when (or from until directory) (user-error "tool-durations takes no time or directory bounds"))
    (unless (and (integerp from) (integerp until) (< from until))
      (user-error "Expected integer UTC epoch seconds FROM < UNTIL")))
  (ende-activity-plot--read
   file (lambda (db)
          (let ((bounds (vector from until directory)))
            (append (list :version 1 :recipe recipe :from from :until until :directory directory)
                    (pcase recipe
                      ("tool-durations" (ende-activity-plot--durations db))
                      ("tool-calls" (ende-activity-plot--calls db bounds))
                      ("retry-outcomes" (ende-activity-plot--retries db bounds))
                      ("read-file-latency" (ende-activity-plot--reads db bounds "read_file"))
                      ("read-buffer-latency" (ende-activity-plot--reads db bounds "read_buffer"))
                      (_ (user-error "Unknown activity plot recipe: %s" recipe))))))))

(defun ende-activity-plot--domain (peak limit)
  "Return a positive zero-based axis extent for PEAK, or use explicit LIMIT."
  (if limit
      (if (and (integerp limit) (> limit 0) (>= limit peak)) limit
        (user-error "Axis maximum %s must be a positive integer covering %s" limit peak))
    (let* ((n (max 1 (ceiling peak)))
           (power (expt 10 (1- (length (number-to-string n))))))
      (* power (cl-find-if (lambda (step) (>= (* step power) n)) '(1 2 5 10))))))

(defun ende-activity-plot--text (svg x y text size &optional anchor weight)
  "Place a TEXT label on SVG at X,Y with SIZE, ANCHOR and WEIGHT."
  (svg-text svg text :x x :y y :font-size size :text-anchor (or anchor "start")
            :font-weight (or weight "normal") :fill "#203634"))

(defun ende-activity-plot--series-json (data)
  "Return canonical JSON as text, not the unibyte UTF-8 of `json-serialize'."
  (decode-coding-string (json-serialize data :null-object nil) 'utf-8-unix))

(defun ende-activity-plot--bars (svg rows n unit x-max)
  "Draw the first N count ROWS on SVG with a shared zero baseline and UNIT.
X-MAX, if non-nil, locks the upper count bound."
  (let ((extent (ende-activity-plot--domain (seq-max (seq-map (lambda (r) (aref r 1)) rows)) x-max)))
    (dotimes (i n)
      (let* ((row (aref rows i)) (label (aref row 0)) (value (aref row 1)) (y (+ 90 (* i 37))))
        (ende-activity-plot--text svg 16 y (truncate-string-to-width label 34 nil nil "…") 14)
        (ende-activity-plot--text svg 416 y (number-to-string value) 14 "end" "bold")
        (svg-rectangle svg 16 (+ y 5) 400 9 :fill "#dce6e3")
        (svg-rectangle svg 16 (+ y 5) (/ (* 400.0 value) extent) 9 :class "bar" :fill "#17675f")))
    (let ((y (+ 84 (* 37 n))))
      (ende-activity-plot--text svg 16 y "0" 12)
      (ende-activity-plot--text svg 216 y unit 13 "middle")
      (ende-activity-plot--text svg 416 y (number-to-string extent) 12 "end"))))

(defun ende-activity-plot--scatter (svg rows x-max y-max)
  "Plot every [id bytes ms] row of ROWS on SVG with linear axes."
  (let ((x-end (ende-activity-plot--domain (seq-max (seq-map (lambda (r) (aref r 1)) rows)) x-max))
        (y-end (ende-activity-plot--domain (seq-max (seq-map (lambda (r) (aref r 2)) rows)) y-max)))
    (ende-activity-plot--text svg 16 72 "Elapsed time (ms)" 13)
    (dolist (y '(88 160 232)) (svg-line svg 72 y 408 y :stroke "#bacbc7"))
    (svg-line svg 72 88 72 232 :stroke "#536964")
    (ende-activity-plot--text svg 65 93 (number-to-string y-end) 12 "end")
    (ende-activity-plot--text svg 65 236 "0" 12 "end")
    (ende-activity-plot--text svg 72 251 "0" 12 "middle")
    (ende-activity-plot--text svg 408 251 (number-to-string x-end) 12 "end")
    (ende-activity-plot--text svg 240 273 "Returned text (UTF-8 bytes)" 14 "middle")
    (seq-doseq (row rows)
      (svg-circle svg (+ 72 (/ (* 336.0 (aref row 1)) x-end))
                  (- 232 (/ (* 144.0 (aref row 2)) y-end)) 3.5
                  :class "point" :fill "#17675f" :fill-opacity "0.76"))))

(defun ende-activity-plot-svg (data &optional x-max y-max)
  "Render the series returned by `ende-activity-plot-data' to static SVG.
Optional positive integer X-MAX and Y-MAX lock scales across comparable
windows.  Reject clipping and empty series rather than draw a misleading mark."
  (unless (eq (plist-get data :version) 1) (user-error "Unsupported activity plot series version"))
  (let* ((recipe (plist-get data :recipe)) (rows (plist-get data :rows))
         (n (length rows)) (title (pcase recipe
                                    ("tool-durations" "Tool-call durations")
                                    ("tool-calls" "Recorded tool calls")
                                    ("retry-outcomes" "After a failed attempt")
                                    ("read-file-latency" "Disk reads: size vs time")
                                    ("read-buffer-latency" "Buffer reads: size vs time")
                                    (_ (user-error "Unknown activity plot recipe: %s" recipe))))
         (scatter (member recipe '("read-file-latency" "read-buffer-latency")))
         (durations (equal recipe "tool-durations")) (calls (equal recipe "tool-calls"))
         (shown (if calls (min 6 n) n))
         (total (unless scatter (seq-reduce (lambda (sum row) (+ sum (aref row 1))) rows 0)))
         (height (if scatter 312 (+ 96 (* 37 shown))))
         (svg (dom-node 'svg `((xmlns . "http://www.w3.org/2000/svg") (width . 432) (height . ,height)
                               (viewBox . ,(format "0 0 432 %d" height)) (role . "img")
                               (aria-labelledby . "title details") (font-family . "sans-serif"))))
         (from (plist-get data :from)) (until (plist-get data :until)))
    (when (and durations (zerop total))
      (user-error "No plottable tool durations: %d unfinished · %d invalid"
                  (plist-get data :unfinished) (plist-get data :invalid)))
    (unless (> n 0) (user-error "No plottable records for %s; inspect the data and exclusions" recipe))
    (when (and y-max (not scatter)) (user-error "Count bars have no numeric Y axis"))
    (dom-append-child svg (dom-node 'title '((id . "title")) title))
    (dom-append-child
     svg (dom-node 'desc '((id . "details"))
                   (format "Ende v1, %s. %s. Series SHA-256: %s.%s"
                           recipe (if durations "All projects, all recorded time"
                                    (format "Starts in [%d, %d) UTC epoch seconds; %s" from until
                                            (if (plist-get data :directory) "one run directory" "all run directories")))
                           (secure-hash 'sha256 (encode-coding-string (concat (ende-activity-plot--series-json data) "\n")
                                                                      'utf-8-unix))
                           (cond (scatter " One dot per completed successful read with text. Dots can coincide.")
                                 (durations " Each valid completed execution counts once, including failures and zero durations.")
                                 (t "")))))
    (svg-rectangle svg 0 0 432 height :fill "#f6f9f8")
    (ende-activity-plot--text svg 16 27 title 20 nil "bold")
    (ende-activity-plot--text
     svg 16 48 (if durations "All projects · all recorded time"
                 (format "UTC   %s  →  %s" (format-time-string "%Y-%m-%d %H:%M:%S" from t)
                         (format-time-string "%Y-%m-%d %H:%M:%S" until t))) 13)
    (if scatter
        (progn
          (ende-activity-plot--scatter svg rows x-max y-max)
          (ende-activity-plot--text
           svg 16 298 (format "%d plotted · %d unfinished · %d failed · %d unusable"
                              n (plist-get data :unfinished) (plist-get data :failed) (plist-get data :unusable)) 13))
      (ende-activity-plot--text
       svg 16 68 (cond (durations (format "%d timed · %d unfinished · %d invalid" total
                                          (plist-get data :unfinished) (plist-get data :invalid)))
                       (calls (format "%d calls · %d of %d tools shown" total shown n))
                       (t (format "%d requests with a failed attempt" total))) 13)
      (ende-activity-plot--bars svg rows shown (cond (durations "Tool executions per duration band")
                                                     (calls "Tool executions") (t "Logical requests")) x-max))
    (let ((xml (with-temp-buffer (svg-print svg) (buffer-string))))
      (ende-artifact--svg (encode-coding-string xml 'utf-8-unix))
      xml)))

(defun ende-activity-plot--integer (text)
  "Parse integer TEXT without accepting partial numbers or empty strings."
  (unless (string-match-p "\\`-?[0-9]+\\'" text) (user-error "Expected an integer: %s" text))
  (string-to-number text))

(defun ende-activity-plot-batch ()
  "Print data or SVG for command-line arguments; see the activity-plot skill."
  (let ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
        (coding-system-for-write 'utf-8-unix))
    (princ
     (pcase args
       (`("replay" ,file . ,limits)
        (unless (and (<= (length limits) 2) (not (file-remote-p file)) (file-regular-p file))
          (user-error "Usage: replay LOCAL-SERIES.json [XMAX [YMAX]]"))
        (with-temp-buffer
          (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
          (goto-char (point-min))
          (apply #'ende-activity-plot-svg (json-parse-buffer :object-type 'plist :null-object nil)
                 (mapcar #'ende-activity-plot--integer limits))))
       (`(,(and mode (or "data" "svg")) ,file "tool-durations")
        (let ((data (ende-activity-plot-data file "tool-durations")))
          (if (equal mode "data") (ende-activity-plot--series-json data) (ende-activity-plot-svg data))))
       (`(,(and mode (or "data" "svg")) ,file ,recipe ,from ,until . ,options)
        (unless (<= (length options) (if (equal mode "svg") 3 1)) (user-error "Too many plot arguments"))
        (let ((data (ende-activity-plot-data file recipe (ende-activity-plot--integer from)
                                             (ende-activity-plot--integer until)
                                             (unless (equal (car options) "-") (car options)))))
          (if (equal mode "data") (ende-activity-plot--series-json data)
            (apply #'ende-activity-plot-svg data (mapcar #'ende-activity-plot--integer (cdr options))))))
       (_ (user-error "Usage: {data|svg} ARCHIVE tool-durations, {data|svg} ARCHIVE RECIPE FROM UNTIL [DIRECTORY|- [XMAX [YMAX]]], or replay SERIES.json [XMAX [YMAX]]"))))
    (terpri)))

(provide 'ende-activity-plot)
;;; ende-activity-plot.el ends here
