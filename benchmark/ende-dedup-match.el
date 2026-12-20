;;; ende-dedup-match.el --- Offline literal repeat matcher -*- lexical-binding: t; -*-

(require 'cl-lib)

(defconst ende-dedup-match--minimum 512)
(defconst ende-dedup-match--copies 8)
(defconst ende-dedup-match--stride 256)

(cl-defstruct (ende-dedup-match (:constructor ende-dedup-match--make)
                                (:conc-name ende-dedup-match--))
  (exact (make-hash-table :test 'equal)) ranges previous windows)

(defun ende-dedup-match-create (mode)
  "Start an empty index for one prompt or prefix.
MODE is `exact', `overlap', `delta' or `general', in cumulative order."
  (unless (memq mode '(exact overlap delta general))
    (error "Unknown repeat matcher: %S" mode))
  (ende-dedup-match--make
   :ranges (unless (eq mode 'exact) (make-hash-table :test 'equal))
   :previous (when (memq mode '(delta general)) (make-hash-table :test 'equal))
   :windows (when (eq mode 'general) (make-hash-table :test 'eql))))

(defun ende-dedup-match--range-key (source)
  (let ((key (plist-get source :key)) (version (plist-get source :version))
        (line (plist-get source :line)))
    (when (and key version (integerp line) (> line 0))
      (cons key version))))

(defun ende-dedup-match--lines (text)
  "Return a vector of line starts in TEXT."
  (let ((pos 0) (starts (list 0)))
    (while (setq pos (string-search "\n" text pos))
      (push (cl-incf pos) starts))
    (vconcat (nreverse starts))))

(defsubst ende-dedup-match--seed (text at)
  ;; Sample across the window without allocating a substring per character.
  ;; Collisions only nominate candidates; they never establish equality.
  (logxor (ash (aref text at) 36)
          (ash (aref text (+ at 53)) 27)
          (ash (aref text (+ at 107)) 18)
          (ash (aref text (+ at 163)) 9)
          (aref text (+ at ende-dedup-match--stride))))

(defun ende-dedup-match-add (state text source id)
  "Index fully literal TEXT from SOURCE as ID in STATE.
SOURCE may supply :key, :version and a one-based :line for full-line
reads.  Keep the indexed strings immutable for the life of STATE."
  (let ((literal (cons id text))
        (key (plist-get source :key))
        (previous (ende-dedup-match--previous state))
        (ranges (ende-dedup-match--ranges state))
        (windows (ende-dedup-match--windows state)))
    (when (and previous key) (puthash key literal previous))
    (when (>= (length text) ende-dedup-match--minimum)
      (puthash text id (ende-dedup-match--exact state))
      (when-let* ((range (and ranges (ende-dedup-match--range-key source))))
        (push (list (plist-get source :line) (ende-dedup-match--lines text) literal)
              (gethash range ranges)))
      (when windows
        ;; Keep the earliest offsets of recent literals for repetitive seeds.
        (cl-loop for i downfrom (/ (- (length text) 1 ende-dedup-match--stride)
                                   ende-dedup-match--stride) to 0
                 for at = (* i ende-dedup-match--stride)
                 for seed = (ende-dedup-match--seed text at)
                 do (puthash seed (cons (cons at literal) (take 7 (gethash seed windows)))
                             windows))))))

(defun ende-dedup-match--overlap (text line ranges)
  "Project RANGES onto TEXT starting at LINE, verifying each intersection."
  (let ((lines (ende-dedup-match--lines text)) spans)
    (pcase-dolist (`(,old-line ,old-lines (,id . ,old)) ranges)
      (let ((to (max 0 (- old-line line))) (from (max 0 (- line old-line))))
        (when (and (< to (length lines)) (< from (length old-lines)))
          (let* ((start (aref lines to)) (offset (aref old-lines from))
                 (size (min (- (length text) start) (- (length old) offset))))
            (when (and (>= size ende-dedup-match--minimum)
                       (eq t (compare-strings text start (+ start size) old offset (+ offset size))))
              (push (list start size offset id) spans))))))
    (sort spans (lambda (a b)
                  (if (= (car a) (car b)) (> (cadr a) (cadr b))
                    (< (car a) (car b)))))))

(defun ende-dedup-match--prefix (text at old offset)
  "Count identical characters in TEXT from AT and OLD from OFFSET."
  (let ((cmp (compare-strings text at nil old offset nil)))
    (if (eq cmp t) (- (length text) at) (1- (abs cmp)))))

(defun ende-dedup-match--suffix (text end old old-end limit)
  "Count up to LIMIT identical characters before END and OLD-END in TEXT and OLD."
  (if (or (zerop limit) (/= (aref text (1- end)) (aref old (1- old-end)))) 0
    (ende-dedup-match--prefix (reverse (substring text (- end limit) end)) 0
                              (reverse (substring old (- old-end limit) old-end)) 0)))

(defun ende-dedup-match--delta (text literal)
  "Find disjoint common ends of TEXT and the previous LITERAL."
  (let* ((old (cdr literal)) (len (length text)) (size (length old))
         (prefix (ende-dedup-match--prefix text 0 old 0))
         (head (if (>= prefix ende-dedup-match--minimum) prefix 0))
         (tail (ende-dedup-match--suffix text len old size (- (min len size) head))))
    (append (when (> head 0) (list (list 0 head 0 (car literal))))
            (when (>= tail ende-dedup-match--minimum)
              (list (list (- len tail) tail (- size tail) (car literal)))))))

(defun ende-dedup-match--extend (text at floor candidates)
  "Return the longest verified span at AT in TEXT, not crossing FLOOR."
  (let (best)
    (pcase-dolist (`(,offset ,id . ,old) candidates)
      (let ((right (ende-dedup-match--prefix text at old offset)))
        (when (> right ende-dedup-match--stride)
          (let* ((limit (min (- at floor) offset (1- ende-dedup-match--stride)))
                 (left (ende-dedup-match--suffix text at old offset limit))
                 (size (+ left right)))
            (when (and (>= size ende-dedup-match--minimum)
                       (or (not best) (> size (cadr best))))
              (setq best (list (- at left) size (- offset left) id)))))))
    best))

(defun ende-dedup-match--general (text windows)
  "Greedily match TEXT across all literal sources indexed in WINDOWS."
  ;; Every 512-character repeat contains a 257-character window at an
  ;; indexed offset.  Probe every unmatched offset on the incoming side.
  (let ((chars (if (= (length text) (string-bytes text)) text (string-to-vector text)))
        (end (- (length text) ende-dedup-match--stride))
        (at 0) (floor 0) (count 0) spans)
    (while (and (< at end) (< count ende-dedup-match--copies))
      (if-let* ((hits (gethash (ende-dedup-match--seed chars at) windows))
                (span (ende-dedup-match--extend text at floor hits)))
          ;; Failed extensions match <512 characters per candidate;
          ;; longer comparisons advance the cursor past the verified run.
          (progn (push span spans)
                 (cl-incf count)
                 (setq floor (+ (car span) (cadr span)) at floor))
        (cl-incf at)))
    (nreverse spans)))

(defun ende-dedup-match--recipe (text spans)
  "Turn ordered (START SIZE OFFSET ID) SPANS into (COPIED . RECIPE) for TEXT."
  (let ((pos 0) (count 0) (copied 0) parts)
    (while (and spans (< count ende-dedup-match--copies))
      (pcase-let* ((`(,start ,size ,offset ,id) (pop spans))
                   (skip (max 0 (- pos start)))
                   (take (- size skip)))
        (when (>= take ende-dedup-match--minimum)
          (when (< pos start) (push (substring text pos start) parts))
          (push (list :copy id :start (+ offset skip) :length take) parts)
          (setq pos (+ start size))
          (cl-incf count)
          (cl-incf copied take))))
    (when parts
      (when (< pos (length text)) (push (substring text pos) parts))
      (cons copied (nreverse parts)))))

(defun ende-dedup-match-find (state text source)
  "Propose a recipe for TEXT from SOURCE without changing STATE, or nil.
Each part is a literal string or (:copy ID :start N :length N), using
zero-based decoded character offsets into a previously added literal."
  (when (>= (length text) ende-dedup-match--minimum)
    (if-let* ((id (gethash text (ende-dedup-match--exact state))))
        (list (list :copy id :start 0 :length (length text)))
      (let* ((ranges (ende-dedup-match--ranges state))
             (matches (and ranges (gethash (ende-dedup-match--range-key source) ranges)))
             (previous (ende-dedup-match--previous state))
             (last (and previous (gethash (plist-get source :key) previous)))
             (windows (ende-dedup-match--windows state))
             best)
        (dolist (spans (list (and matches (ende-dedup-match--overlap
                                           text (plist-get source :line) matches))
                             (and last (ende-dedup-match--delta text last))
                             (and windows (> (hash-table-count windows) 0)
                                  (ende-dedup-match--general text windows))))
          (let ((proposal (ende-dedup-match--recipe text spans)))
            (when (> (or (car proposal) 0) (or (car best) 0))
              (setq best proposal))))
        (cdr best)))))

(provide 'ende-dedup-match)
;;; ende-dedup-match.el ends here
