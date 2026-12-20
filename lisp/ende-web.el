;;; ende-web.el --- Bounded browsing of job-local web snapshots -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;; SPDX-License-Identifier: AGPL-3.0-only

;;; Commentary:

;; Only completed downloads enter the cache.  Only the selected window enters
;; the tool transcript.  The transport and each cached hop use the same policy.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ende-core)
(require 'ende-browse)
(require 'ende-web-fetch)
(require 'ende-web-html)
(require 'ende-worker)

(declare-function ende-tools--browse-response-bytes "ende-tools" (tool result))
(declare-function ende-tools--fit-window "ende-tools" (low high build fits))
(declare-function ende-tools--read-position "ende-tools" (line offset))

(defcustom ende-web-cache-bytes (* 32 1024 1024)
  "Maximum retained document and index budget per job, in bytes."
  :type 'integer :group 'ende)

(defvar ende-web-current-cache nil "Document cache bound by the executing job.")

(defconst ende-web-round-bytes 16384
  "Maximum combined serialized web replies in one tool round.")

(defvar ende-web-call-bytes ende-web-round-bytes
  "Allowance for this web dispatch, including its response envelope.")

(defun ende-web-allowance (bytes calls)
  "Share BYTES among remaining web CALLS, including the current call.
Reserve a reference receipt for each subsequent call.  For unusually
large batches, reject excess calls with the 12-byte minimum failure."
  (if (< bytes (* calls 96)) 12 (- bytes (* (1- calls) 96))))

(cl-defstruct (ende-web-cache (:constructor ende-web-cache-create))
  pages (urls (make-hash-table :test #'equal)))
(cl-defstruct (ende-web-page (:constructor ende-web--page))
  ref source metadata route cost article sections)

(defun ende-web--retain (cache page &optional hit)
  "Promote PAGE in CACHE, dropping the least recently used tail.
Only a new download, never a HIT on an old ref, updates a URL's target."
  (let ((left (- ende-web-cache-bytes (ende-web-page-cost page)))
        (urls (ende-web-cache-urls cache))
        (old (ende-web-cache-pages cache)) kept)
    (when (< left 0) (error "Document exceeds the web cache budget"))
    (if hit (setq old (delq page old))
      (puthash (plist-get (ende-web-page-metadata page) :requested_url) page urls))
    (while (and old (>= (cl-decf left (ende-web-page-cost (car old))) 0))
      (push (pop old) kept))
    (dolist (expired old)
      (let ((url (plist-get (ende-web-page-metadata expired) :requested_url)))
        (when (eq expired (gethash url urls)) (remhash url urls))))
    (setf (ende-web-cache-pages cache) (cons page (nreverse kept)))))

(defun ende-web--lookup (cache ref url authorize)
  "Check every hop before returning a cached REF or URL from CACHE."
  (let ((page (if ref (cl-find ref (ende-web-cache-pages cache) :test #'equal :key #'ende-web-page-ref)
                (gethash url (ende-web-cache-urls cache)))))
    (when (and ref (not page))
      (error "Unknown or expired web reference; open the URL again"))
    (when page
      (dolist (hop (ende-web-page-route page))
        (unless (equal (cdr hop) (funcall authorize (car hop)))
          (error "Web snapshot is no longer authorized")))
      (ende-web--retain cache page t)
      page)))

(defun ende-web--sections (blocks size)
  "Index heading BLOCKS by number, closing nested sections at peers or SIZE."
  (let (stack headings)
    (cl-loop for (kind start end level) across blocks when (eq kind 'heading) do
             (while (and stack (>= (nth 2 (car stack)) level))
               (setf (nth 3 (pop stack)) start))
             (push (list start end level size) stack)
             (push (car stack) headings))
    (vconcat (nreverse headings))))

(defun ende-web--snapshot (response route source article)
  "Keep SOURCE and authorized ROUTE from RESPONSE, adding ARTICLE if it fits."
  (let* ((text (plist-get article :text))
         (blocks (plist-get article :blocks))
         (sections (ende-web--sections blocks (length text)))
         (metadata (list :requested_url (plist-get response :requested_url)
                         :final_url (plist-get response :final_url)
                         :status (plist-get response :status)
                         :content_type (plist-get response :content_type)
                         :download_bytes (plist-get response :download_bytes)))
         (raw-cost (+ 1024 (string-bytes source) (string-bytes (plist-get metadata :content_type))
                      (cl-loop for (hop) in route sum (* 2 (string-bytes (plist-get hop :url))))))
         (cost (+ raw-cost (if text (string-bytes text) 0)
                  (string-bytes (or (plist-get article :title) ""))
                  (* 128 (+ (length blocks) (length sections)))
                  (cl-loop for (label href) across (plist-get article :links)
                           sum (+ 128 (string-bytes label) (string-bytes href))))))
    ;; A dense heading or link index can dwarf the original document.
    (when (> cost ende-web-cache-bytes)
      (setq article nil sections nil cost raw-cost))
    (ende-web--page
     :ref (format "w%012x" (random (ash 1 48))) :route route
     :source source :metadata metadata :article article :sections sections :cost cost)))

(defun ende-web--prepare (response route register callback)
  "Prepare a snapshot, keeping expensive HTML work off the editor thread."
  (let* ((source (ende-browse-unicode-text (plist-get response :content)))
         (mime (downcase (string-trim (car (split-string (plist-get response :content_type) ";")))))
         (html (member mime '("text/html" "application/xhtml+xml"))))
    (cl-labels ((finish (article failure)
                  (if failure (funcall callback nil failure)
                    (condition-case err
                        (funcall callback (ende-web--snapshot response route source article) nil)
                      ((error quit) (funcall callback nil err))))))
      (if (and html (> (string-bytes source) 32768))
          (ende-worker-run 'ende-web-html 'ende-web-html-extract (list source) nil #'finish register)
        (finish (and html (ende-web-html-extract source)) nil)))))

(defun ende-web--fits (limit result)
  "Test the entire serialized RESULT against LIMIT."
  (<= (ende-tools--browse-response-bytes 'web_fetch result) limit))

(defun ende-web--byte-position (offset &optional round-down)
  "Convert a zero-based UTF-8 OFFSET to a buffer point, optionally ROUND-DOWN."
  (let ((pos (byte-to-position (1+ offset))))
    (unless (and pos (or round-down (= (position-bytes pos) (1+ offset))))
      (error "Byte offset is outside the view or splits a UTF-8 character"))
    pos))

(defun ende-web--numbered (items number)
  "Select one-based NUMBER in ITEMS, or report a stale selection."
  (unless (<= 1 number (length items)) (error "No such item in this document"))
  (aref items (1- number)))

(defun ende-web--read (header request limit sections)
  "Read from the current view under REQUEST, including HEADER within LIMIT."
  (let* ((number (plist-get request :section))
         (section (and number (ende-web--numbered sections number))))
    (when section (narrow-to-region (point-min) (1+ (nth 3 section))))
    (cond ((plist-get request :start_byte)
           (goto-char (ende-web--byte-position (plist-get request :start_byte))))
          (t (ende-tools--read-position (or (plist-get request :start_line)
                                            (and section (line-number-at-pos (1+ (car section)))) 1)
                                        (or (plist-get request :char_offset) 0))))
    (when (and section (<= (point) (car section))) (error "Position precedes section")))
  (let* ((beg (point)) (byte (1- (position-bytes beg)))
         (line (line-number-at-pos)) (offset (- beg (line-beginning-position)))
         (end (min (point-max) (+ beg limit) (+ beg (plist-get request :max_chars))))
         (count (plist-get request :byte_count))
         (lines (plist-get request :line_count)))
    (when (and count (< count (- (position-bytes end) (position-bytes beg))))
      (setq end (ende-web--byte-position (+ byte count) t)))
    (when lines (setq end (or (save-excursion (search-forward "\n" end t lines)) end)))
    (when (and (= end beg) (< beg (point-max)))
      (error "byte_count cannot fit the next character"))
    (cl-labels ((fit (extra)
                  (ende-tools--fit-window
                   (min (1+ beg) end) end
                   (lambda (stop)
                     (append header (list :start_line line :char_offset offset) extra
                             (list :content (buffer-substring-no-properties beg stop)
                                   :truncated (if (< stop (point-max)) t :json-false))
                             (when (< stop (point-max))
                               (save-excursion
                                 (goto-char stop)
                                 (list :next_byte (1- (position-bytes stop))
                                       :next_position (list :start_line (+ line (count-matches "\n" beg stop))
                                                            :char_offset (- stop (line-beginning-position))))))))
                   (apply-partially #'ende-web--fits limit))))
      ;; Keep both continuation coordinates even when the start cannot be repeated.
      (or (fit (list :start_byte byte)) (fit nil)
          (error "Web byte limit too small for an excerpt")))))

(defun ende-web--catalog (header request items links)
  "Page numbered link or heading ITEMS, filtering before emitting labels."
  (let* ((limit (plist-get request :max_bytes))
         (max (plist-get request :max_results))
         (query (plist-get request :query))
         (pos (or (plist-get request :start_index) 0))
         (total (length items)) rows)
    (when (> pos total) (error "start_index outside document catalog"))
    (cl-labels ((page (entries next)
                  (append header (list :total total :items (vconcat (reverse entries)))
                          (when (< next total) (list :next_index next)))))
      (catch 'full
        (while (and (< pos total) (< (length rows) max))
          (let* ((item (aref items pos))
                 (label (if links (car item) (buffer-substring (1+ (car item)) (1+ (cadr item)))))
                 (number (1+ pos)))
            (when (or (not query) (string-search query label)
                      (and links (string-search query (cadr item))))
              (let* ((id (if links (list :link number)
                           (list :section number :level (nth 2 item)
                                 :line (line-number-at-pos (1+ (car item))))))
                     (row (ende-tools--fit-window
                           1 (min 160 (length label))
                           (lambda (n) (append id (list :label (substring label 0 n))
                                               (when (< n (length label)) '(:clipped t))))
                           (lambda (candidate)
                             ;; A filter may skip ahead to a wider cursor.
                             (ende-web--fits limit (page (cons candidate rows)
                                                         (if (= number total) total (1- total))))))))
                (unless row
                  (unless rows (error "Web budget too small for a catalog item"))
                  (throw 'full nil))
                (push row rows)))
            (cl-incf pos))))
      (page rows pos))))

(defun ende-web--preceding (items field offset)
  "Find the last index in sorted ITEMS whose FIELD does not exceed OFFSET."
  (let ((lo 0) (hi (length items)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (nth field (aref items mid)) offset)
            (setq lo (1+ mid)) (setq hi mid))))
    (1- lo)))

(defun ende-web--prose-span (beg end separator)
  "Locate boundaries around zero-based BEG..END delimited by SEPARATOR."
  (save-excursion
    (goto-char (1+ beg))
    (let ((left (if (re-search-backward separator nil t) (1- (match-end 0)) 0)))
      (goto-char (1+ end))
      (list left (if (re-search-forward separator nil t)
                     (1- (or (match-beginning 1) (match-beginning 0))) (buffer-size))))))

(defun ende-web--span (unit beg end blocks sections)
  "Return the range and optional column headers around a match in the view."
  (let* ((index (ende-web--preceding blocks 1 beg))
         (block (and (>= index 0) (aref blocks index)))
         (inside (and block (<= end (nth 2 block)))))
    (cond
     ((equal unit "match") (list beg end))
     ((and inside (or (equal unit "auto") (member unit '("row" "code" "paragraph"))))
      (list (cadr block) (nth 2 block) (and (eq (car block) 'row) (nth 3 block))))
     ((equal unit "section")
      (let ((i (ende-web--preceding sections 0 beg)))
        (if (< i 0) (list 0 (buffer-size))
          (let ((section (aref sections i))) (list (car section) (max end (nth 3 section)))))))
     ((equal unit "sentence") (ende-web--prose-span beg end "[.!?]\\([ \t\n]+\\)\\|\\(\n\\)"))
     ((equal unit "paragraph") (ende-web--prose-span beg end "\\(\n[ \t]*\n\\)"))
     (t (save-excursion
          (goto-char (1+ beg))
          (list (1- (line-beginning-position))
                (progn (goto-char (1+ end)) (1- (line-end-position)))))))))

(defun ende-web--hit-position (offset)
  "Return a read-compatible line and column for zero-based OFFSET."
  (save-excursion
    (goto-char (1+ offset))
    (list :line (line-number-at-pos) :char_offset (- (point) (line-beginning-position)))))

(defconst ende-web--snippet-chars 768)

(defun ende-web--snippet-window (span beg end size)
  "Center up to SIZE characters of SPAN around the match BEG..END."
  (let* ((left (car span)) (right (cadr span))
         (n (min size (- right left)))
         (start (max left (min (- right n) (- beg (/ (- n (- end beg)) 2))))))
    (cons start (+ start n))))

(defun ende-web--snippet (span beg end fits &optional section)
  "Fit a match-centered excerpt from SPAN containing BEG..END using FITS."
  (pcase-let* ((`(,left ,right . ,rest) span)
               (columns (car rest))
               (position (append (ende-web--hit-position beg) (when section (list :section section))))
               (width (- end beg))
               (fields (when columns
                         (list :columns (buffer-substring (1+ (car columns))
                                                         (1+ (min (cdr columns) (+ (car columns) 240))))))))
    (cl-labels ((build (n)
                  (pcase-let ((`(,start . ,stop) (ende-web--snippet-window span beg end n)))
                    (append position (list :start start :content (buffer-substring (1+ start) (1+ stop)))
                            fields (when (< n (- right left)) '(:clipped t)))))
                (fit () (ende-tools--fit-window width (min ende-web--snippet-chars (- right left)) #'build fits)))
      (or (fit) (when fields (setq fields nil) (fit))
          (let ((record (append position '(:clipped t)))) (and (funcall fits record) record))))))

(defun ende-web--merge-hit (row beg end span window fits)
  "Add BEG..END to ROW, extending toward WINDOW only as far as FITS.
SPAN and WINDOW are nil for a match already inside the excerpt."
  (let ((start (plist-get row :start))
        (also (vconcat (plist-get row :also) (list (ende-web--hit-position beg)))))
    (ende-tools--fit-window
     end (or (cdr window) end)
     (lambda (stop)
       (let ((merged (copy-sequence row)))
         (setf (plist-get merged :also) also)
         (when span
           (setf (plist-get merged :content) (buffer-substring (1+ start) (1+ stop)))
           (when (and (= start (car span)) (= stop (cadr span)))
             (cl-remf merged :clipped)))
         merged))
     fits)))

(defun ende-web--find (header request blocks sections)
  "Search the complete current view, limiting only the reply, not the input."
  (let* ((query (plist-get request :query)) (unit (plist-get request :extract))
         (limit (plist-get request :max_bytes)) (max (plist-get request :max_results))
         (pos (or (plist-get request :start_index) 0))
         (kind (pcase unit ("row" 'row) ("code" 'code)))
         (block-index (max 0 (ende-web--preceding blocks 1 pos)))
         (case-fold-search nil) (hits 0) rows next)
    (when (> pos (buffer-size)) (error "start_index outside document"))
    (goto-char (1+ pos))
    (cl-labels
        ((find-next ()
           (if (not kind) (search-forward query nil t)
             (let (found)
               (while (and (not found) (< block-index (length blocks)))
                 (pcase-let ((`(,type ,start ,end ,_) (aref blocks block-index)))
                   (when (and (eq type kind) (> (1+ end) (point)))
                     (goto-char (max (point) (1+ start)))
                     (setq found (search-forward query (1+ end) t)))
                   (unless found (cl-incf block-index))))
               found)))
         (page (matches resume)
           (append header (list :matches (vconcat (reverse matches)))
                   (when resume (list :next_index resume)))))
      (catch 'full
        (while (find-next)
          (let* ((end (1- (point))) (beg (- end (length query))))
            (setq next beg)
            (when (>= hits max) (throw 'full nil))
            (let* ((last (car rows)) (text (plist-get last :content))
                   (stop (and text (+ (plist-get last :start) (length text))))
                   (covered (and stop (<= end stop)))
                   (span (unless covered (ende-web--span unit beg end blocks sections)))
                   (window (and stop span (ende-web--snippet-window span beg end ende-web--snippet-chars)))
                   (merge (or covered (and window (< (car window) stop))))
                   (tail (if merge (cdr rows) rows))
                   ;; The next match can be arbitrarily far beyond this one.
                   (fits (lambda (item) (ende-web--fits limit (page (cons item tail) (buffer-size)))))
                   (record (if merge (ende-web--merge-hit last beg end span window fits)
                             (ende-web--snippet span beg end fits))))
              (unless record
                (unless rows (error "Web budget too small for a match position"))
                (throw 'full nil))
              (setq rows (cons record tail) next nil)
              (cl-incf hits)))))
      (page rows next))))

(defun ende-web--passage-end (left limit)
  "End a passage at LIMIT or a nearby break before the snippet ceiling."
  (let ((end (+ left ende-web--snippet-chars))
        (floor (1+ (+ left (/ ende-web--snippet-chars 2)))))
    (if (>= end limit) limit
      (goto-char (1+ end))
      ;; A separator's buffer position is the zero-based offset just after it.
      (or (search-backward "\n" floor t) (re-search-backward "[ \t]" floor t) end))))

(defun ende-web--score (query terms heading left right limit)
  "Score a passage and locate its phrase or first keyword, if any."
  (let ((case-fold-search t) (coverage 0) (whole t) (last 0) beg end)
    ;; Own matches by start, looking beyond a hard cut for their ends.
    (cl-labels ((locate (text)
                  (goto-char (1+ left))
                  (when (search-forward text (min (1+ limit) (+ right (length text))) t)
                    (1- (match-beginning 0))))
                (identifier-char-p (char)
                  (and char (or (memq char '(?_ ?-)) (eq (char-syntax char) ?w)))))
      (dolist (term terms)
        (when-let* ((hit (locate term)))
          (cl-incf coverage)
          (setq last (max last hit))
          (when (or (identifier-char-p (char-before (1+ hit))) (identifier-char-p (char-after)))
            (setq whole nil))
          (when (or (not beg) (< hit beg)) (setq beg hit end (1- (point))))))
      (when beg
        ;; One more distinct term outweighs every tie-breaker combined.
        (let* ((phrase (locate query))
               (score (+ (* 16 (if phrase (length terms) coverage))
                         (if phrase 8 0) (if whole 4 0)
                         (if (and heading (< beg (cadr heading))) 2 0)
                         (if (and (not phrase) (> coverage 1) (<= (- last beg) 64)) 1 0))))
          (when phrase (setq beg phrase end (1- (point))))
          (list score beg end))))))

(defun ende-web--rank (request sections)
  "Rank bounded passages in SECTIONS by distinct keyword coverage.
Prefer phrases, whole identifiers, headings and closely grouped hits.
Visit each heading's own text only, not its descendants a second time."
  (let ((query (string-trim (plist-get request :query))) (terms (plist-get request :terms)) ranked)
    (dotimes (section (1+ (length sections)))
      (let* ((heading (and (> section 0) (aref sections (1- section))))
             (left (or (car heading) 0))
             (limit (if (< section (length sections)) (car (aref sections section)) (buffer-size))))
        (while (< left limit)
          (let ((right (ende-web--passage-end left limit)))
            (pcase (ende-web--score query terms heading left right limit)
              (`(,score ,beg ,end)
               (setq right (max right end))
               (push (list score (list left right) beg end (and heading section)) ranked)))
            (setq left right)))))
    (cl-stable-sort (nreverse ranked) #'> :key #'car)))

(defun ende-web--search (header request sections)
  "Page ranked passages using a rank, not a document offset, as cursor."
  (let* ((ranked (ende-web--rank request sections))
         (total (length ranked)) (pos (or (plist-get request :start_index) 0))
         (limit (plist-get request :max_bytes))
         (stop (min total (+ pos (plist-get request :max_results)))) rows)
    (when (> pos total) (error "start_index outside ranked matches"))
    (setq ranked (nthcdr pos ranked))
    (cl-labels ((page (items next)
                  (append header (list :matches (vconcat (reverse items)))
                          (when (< next total) (list :next_index next))))
                (fits (item) (ende-web--fits limit (page (cons item rows) (1+ pos)))))
      (catch 'full
        (while (< pos stop)
          (pcase-let* ((`(,_ ,span ,beg ,end ,section) (pop ranked))
                       (row (ende-web--snippet span beg end #'fits section)))
            (unless row
              (unless rows (error "Web budget too small for a match position"))
              (throw 'full nil))
            (push row rows)
            (cl-incf pos))))
      (page rows pos))))

(defun ende-web--article (page request)
  "Select readable text in PAGE unless REQUEST asks for raw source."
  (unless (equal (plist-get request :view) "raw") (ende-web-page-article page)))

(defun ende-web--result (page request)
  "Return a bounded answer from PAGE for REQUEST."
  (let* ((limit (plist-get request :max_bytes))
         (action (plist-get request :action))
         (article (ende-web--article page request))
         (sections (and article (ende-web-page-sections page)))
         (links (plist-get article :links))
         (metadata (ende-web-page-metadata page))
         (meta (if (equal action "info") metadata
                 (list :requested_url (plist-get metadata :requested_url)
                       :final_url (plist-get metadata :final_url)
                       :status (plist-get metadata :status) :content_type (plist-get metadata :content_type))))
         (base (list :ref (ende-web-page-ref page) :view (if article "text" "raw")))
         (header (if (or (and (plist-get request :ref) (not (equal action "info")))
                         (not (ende-web--fits (- limit 320) meta)))
                     (append base (list :status (plist-get meta :status))) (append base meta))))
    (with-temp-buffer
      (insert (or (plist-get article :text) (ende-web-page-source page)))
      (pcase action
        ("info"
         (let* ((title (plist-get article :title))
                (info (append header (list :bytes (1- (position-bytes (point-max))) :chars (buffer-size)
                                           :lines (count-lines (point-min) (point-max))
                                           :sections (length sections) :links (length links))))
                (full (and title (append info (list :title (substring title 0 (min 160 (length title))))))))
           (if (and full (ende-web--fits limit full)) full info)))
        ("outline" (ende-web--catalog header request sections nil))
        ("links" (ende-web--catalog header request links t))
        ("find" (ende-web--find header request (plist-get article :blocks) sections))
        ("search" (ende-web--search header request sections))
        (_ (ende-web--read header request limit sections))))))

(defun ende-web--answer (page request callback register metrics)
  "Return a receipt or answer REQUEST, offloading large ranked searches."
  (let* ((article (ende-web--article page request))
         (text (or (plist-get article :text) (ende-web-page-source page)))
         (bytes (string-bytes text))
         (sections (and article (ende-web-page-sections page))))
    (when metrics (setf (plist-get metrics :extracted_bytes) bytes))
    (cond
     ((< (plist-get request :max_bytes) 256)
      (funcall callback (list :ref (ende-web-page-ref page)
                              :status (plist-get (ende-web-page-metadata page) :status) :deferred t) nil))
     ;; A large HTML head may leave just a few words to rank.
     ((and (equal (plist-get request :action) "search") (> (+ bytes (* 128 (length sections))) 32768))
      (let ((view (ende-web--page :ref (ende-web-page-ref page) :metadata (ende-web-page-metadata page)
                                  :source (unless article text) :article (and article (list :text text))
                                  :sections sections)))
        (ende-worker-run 'ende-tools #'ende-web--result (list view request) nil callback register)))
     (t (funcall callback (ende-web--result page request) nil)))))

(defun ende-web--follow (page number)
  "Resolve link NUMBER against PAGE's final URL; grant no access here."
  (let* ((item (ende-web--numbered (plist-get (ende-web-page-article page) :links) number))
         (base (plist-get (ende-web-page-metadata page) :final_url)))
    (plist-get (ende-web-fetch--redirect-url (cadr item) (list :url base)) :url)))

(defun ende-web-request (request authorize callback register &optional metrics)
  "Resolve validated REQUEST with AUTHORIZE, CALLBACK and cancellation REGISTER.
Populate host-only METRICS for the selected view, excluding network time."
  (let* ((cache (or ende-web-current-cache (ende-web-cache-create)))
         (link (plist-get request :link))
         (request (if (not link) request
                    (let ((page (ende-web--lookup cache (plist-get request :ref) nil authorize)))
                      (append (list :url (ende-web--follow page link) :ref nil :action "open") request))))
         (ref (plist-get request :ref))
         (url (when (not ref) (plist-get (ende-url-normalize (plist-get request :url)) :url)))
         (cached (unless (plist-get request :refresh) (ende-web--lookup cache ref url authorize)))
         (started (and cached (float-time)))
         route)
    (cl-labels ((deliver (value failure)
                  (when (and started metrics)
                    (setf (plist-get metrics :processing_ms) (ende-duration-ms started)))
                  (funcall callback value failure))
                (finish (page failure)
                  (if failure (deliver nil failure)
                    (condition-case err
                        (progn
                          (when metrics (setf (plist-get metrics :cache_hit) (if cached t :false)))
                          (unless cached (ende-web--retain cache page))
                          (ende-web--answer page request #'deliver register metrics))
                      ((error quit) (deliver nil err))))))
      (if cached (finish cached nil)
        (ende-web-fetch
         url (lambda (hop)
               (let ((grant (funcall authorize hop)))
                 (when grant (push (cons hop grant) route))
                 grant))
         (lambda (response failure)
           (if failure (deliver nil failure)
             (setq started (float-time))
             (when metrics
               (setf (plist-get metrics :download_bytes) (plist-get response :download_bytes)))
             (condition-case err
                 (ende-web--prepare response route register #'finish)
               ((error quit) (deliver nil err)))))
         register)))))

(provide 'ende-web)
;;; ende-web.el ends here
