;;;; decorations.lisp --- Source-range faces and row style composition.

(in-package #:second-climacs-term-base)

(defgeneric view-decorations (view)
  (:documentation "Return source-range decorations supplied by VIEW.")
  (:method (view)
    (declare (ignore view))
    nil))

(defgeneric (setf view-decorations) (decorations view)
  (:documentation "Replace the static decorations supplied by VIEW."))

(defmethod view-decorations ((view terminal-view))
  (slot-value view '%decorations))

(defmethod (setf view-decorations) (decorations (view terminal-view))
  (setf (slot-value view '%decorations) decorations))

(defstruct decoration
  "A range over (source line . item index) positions.

Slot Values:
+ START: inclusive position, default (0 . 0);
+ END: exclusive position, default (0 . 0);
+ FACE: named face keyword (default :NORMAL) or a terminal style;
+ PRIORITY: integer precedence (default zero); higher wins per attribute,
  with later providers winning ties."
  (start (cons 0 0) :type cons)
  (end (cons 0 0) :type cons)
  (face :normal)
  (priority 0 :type integer))

(defparameter *faces* (make-hash-table :test #'eql))
(defvar *style-generation* 0)

(defun define-face (name style)
  "Register a named terminal-neutral style. Replacing a face invalidates
only composed display rows, never text projection or geometry."
  (check-type name keyword)
  (setf (gethash name *faces*) style)
  (incf *style-generation*)
  name)

(defun lookup-face (face)
  (cond ((typep face 'term:style) face)
        ((keywordp face)
         (or (gethash face *faces*)
             (error "Unknown terminal face ~S." face)))
        (t (error "Invalid terminal face ~S." face))))

(define-face :normal (term:make-style))
(define-face :syntax-keyword
  (term:make-style :foreground :bright-blue :bold t))
(define-face :syntax-comment
  (term:make-style :foreground :cyan :dim t))
(define-face :syntax-string
  (term:make-style :foreground :green :underline t))
(define-face :syntax-number
  (term:make-style :foreground :bright-magenta))
(define-face :syntax-ignored (term:make-style :dim t))
(define-face :region
  (term:make-style :background :blue :underline t))
(define-face :search
  (term:make-style :background :yellow :inverse t))
(define-face :diagnostic-error
  (term:make-style :foreground :bright-red :underline t))
(define-face :delimiter-match
  (term:make-style :foreground :bright-green :bold t :underline t))
(define-face :secondary-cursor (term:make-style :inverse t))
(define-face :mark (term:make-style :underline t :dim t))
(define-face :active-mark (term:make-style :underline t :bold t))
(define-face :other-match (term:make-style :foreground :yellow :underline t))

(defgeneric editor-decorations (view lines)
  (:documentation "Return editing overlays for the candidate viewport LINES.")
  (:method (view lines) nil))

(defun snapshot-decoration (decoration)
  (make-decoration
   :start (cons (car (decoration-start decoration))
                (cdr (decoration-start decoration)))
   :end (cons (car (decoration-end decoration))
              (cdr (decoration-end decoration)))
   :face (decoration-face decoration)
   :priority (decoration-priority decoration)))

(defun snapshot-decorations (decorations)
  (mapcar #'snapshot-decoration decorations))

(defun prepare-decorations (decorations)
  "Resolve faces and establish provider order once, without sorting the input."
  (stable-sort
   (loop :for decoration :in decorations
         :for start = (decoration-start decoration)
         :for end = (decoration-end decoration)
         :when (or (< (car start) (car end))
                   (and (= (car start) (car end)) (< (cdr start) (cdr end))))
           :collect (cons decoration (lookup-face (decoration-face decoration))))
   #'< :key (lambda (entry) (decoration-priority (car entry)))))

(defun decoration-intersects-p (decoration line lo hi)
  ;; PREPARE-DECORATIONS has discarded empty and reversed ranges.
  (let ((start (decoration-start decoration))
        (end (decoration-end decoration)))
    (and (or (< (car start) line) (and (= (car start) line) (< (cdr start) hi)))
         (or (> (car end) line) (and (= (car end) line) (> (cdr end) lo))))))

(defvar *composition-observer* nil
  "Optional test/benchmark callback for row and sweep work.")

(defun observe-composition (event)
  (when *composition-observer* (funcall *composition-observer* event)))

(defun row-decoration-candidates (row prepared)
  (let ((cells (physical-line-cells row)))
    (when (and prepared (plusp (length cells)))
      (let ((line (logical-line-source (physical-line-logical-line row)))
            (lo (display-cell-start (svref cells 0)))
            (hi (display-cell-end (svref cells (1- (length cells))))))
        (loop :for entry :in prepared
              :do (observe-composition :candidate)
              :when (decoration-intersects-p (car entry) line lo hi)
                :collect entry)))))

(defun first-missing-source-index (sources start count)
  "Lower bound for START in the sorted vector of missing source numbers."
  (loop :with low = 0 :with high = count
        :while (< low high)
        :for mid = (floor (+ low high) 2)
        :if (< (svref sources mid) start)
          :do (setf low (1+ mid))
        :else :do (setf high mid)
        :finally (return low)))

(defun group-decorations (rows prepared)
  "Bucket entries only for missing ROWS, supplied in viewport order."
  (let ((groups (make-hash-table)))
    (when (and rows prepared)
      ;; Multiple subrows of one projection share a single source bucket.
      (let* ((sources (make-array (length rows)))
             (count 0))
        (dolist (row rows)
          (let ((source (logical-line-source (physical-line-logical-line row))))
            (unless (and (plusp count) (= source (svref sources (1- count))))
              (setf (svref sources count) source)
              (incf count))))
        (let* ((first (svref sources 0)) (last (svref sources (1- count)))
               (dense-p (= count (1+ (- last first)))))
          (dolist (entry prepared)
            (observe-composition :entry)
            (let ((start (max first (car (decoration-start (car entry)))))
                  (end (min last (car (decoration-end (car entry))))))
              (when (<= start end)
                (loop :for index :from (if dense-p (- start first)
                                           (first-missing-source-index sources start count))
                        :below count
                      :for line = (svref sources index) :while (<= line end)
                      :do (push entry (gethash line groups)))))))))
    (maphash (lambda (line entries) (setf (gethash line groups) (nreverse entries)))
             groups)
    groups))

(defun first-cell-after (cells item)
  "Index of the first cell whose exclusive end exceeds ITEM, or LENGTH."
  (loop :with low = 0 :with high = (length cells)
        :while (< low high)
        :for mid = (floor (+ low high) 2)
        :if (<= (display-cell-end (svref cells mid)) item)
          :do (setf low (1+ mid))
        :else :do (setf high mid)
        :finally (return low)))

(defun sweep-row-styles (cells line entries capabilities emit)
  ;; Leaves are in stable priority/provider order. Each internal node keeps
  ;; the overlay of its active descendants, so even nested ranges only update
  ;; a logarithmic path. NIL subtrees cost no merges; :OFF survives to the root.
  (let* ((count (length cells))
         (events (make-array count :initial-element nil))
         (base (ash 1 (integer-length (1- (length entries)))))
         (tree (make-array (* 2 base) :initial-element nil))
         (effective (term:resolve-style :normal capabilities)))
    (loop :for (decoration . style) :in entries :for leaf :from base
          :for start = (decoration-start decoration)
          :for end = (decoration-end decoration)
          :for begin = (if (< (car start) line) 0 (first-cell-after cells (cdr start)))
          :for stop = (if (> (car end) line) count
                          (1+ (first-cell-after cells (1- (cdr end)))))
          :do (push (cons leaf style) (aref events begin))
              (when (< stop count) (push (cons leaf nil) (aref events stop))))
    (loop :for cell :across cells :for changes :across events
          :do (dolist (change changes)
                (setf (aref tree (car change)) (cdr change))
                (loop :for i = (ash (car change) -1) :then (ash i -1)
                      :while (plusp i)
                      :for lower = (aref tree (* i 2))
                      :for higher = (aref tree (1+ (* i 2)))
                      :do (observe-composition :node)
                          (setf (aref tree i)
                                (cond ((null lower) higher) ((null higher) lower)
                                      (t (term:merge-styles lower higher :preserve-off t))))))
              (when changes
                (observe-composition :resolve)
                (setf effective (term:resolve-style
                                 (if (aref tree 1)
                                     (term:merge-styles :normal (aref tree 1))
                                     :normal)
                                 capabilities)))
              (funcall emit cell effective))))

(defun with-eol-marker-cell (row prepared)
  "Offer a virtual blank at EOL only for a visible mark or secondary point.
Never change published geometry, source maps or underlying text."
  (let ((geometry (physical-line-geometry row)))
    (when (and geometry prepared)
      (let ((x (- (cell-layout-width geometry) (physical-line-left row)))
            (end (length (cell-layout-content geometry))))
        (when (and (<= 0 x) (< x (length (physical-line-source-map row)))
                   (some (lambda (entry)
                           (let ((range (car entry)))
                             (and (member (decoration-face range)
                                          '(:secondary-cursor :mark :active-mark))
                                  (= end (cdr (decoration-start range))))))
                         prepared))
          (let ((copy (copy-physical-line row)))
            (setf (physical-line-cells copy)
                  (concatenate 'simple-vector (physical-line-cells row)
                               (vector (make-display-cell end (1+ end) x 1 " "))))
            (return-from with-eol-marker-cell copy)))))
    row))

(defun compose-prepared-row (row prepared capabilities)
  (observe-composition :row)
  (setf row (with-eol-marker-cell row prepared))
  (let ((entries (row-decoration-candidates row prepared))
        (y (physical-line-y row))
        (spans ()) (run-x nil) (run-style nil) (run-end nil) (fragments ()))
    (unless entries
      (return-from compose-prepared-row
        (loop :for (x y text style) :in (physical-line-spans row)
              :collect (list x y text (term:resolve-style style capabilities)))))
    (labels ((flush ()
               (when fragments
                 (push (list run-x y (apply #'concatenate 'string (nreverse fragments))
                             run-style) spans)
                 (setf fragments nil)))
             (emit (cell style)
               (let ((column (display-cell-column cell)))
                 (unless (and (eql column run-end) (term:style-equal run-style style))
                   (flush)
                   (setf run-x column run-style style))
                 (push (display-cell-text cell) fragments)
                 (setf run-end (+ column (display-cell-width cell))))))
      (sweep-row-styles (physical-line-cells row)
                        (logical-line-source (physical-line-logical-line row))
                        entries capabilities #'emit)
      (flush))
    (nreverse spans)))

(defun compose-row (row decorations capabilities)
  "Compose source ranges over ROW's cached cells, returning coalesced spans."
  (compose-prepared-row row (prepare-decorations decorations) capabilities))

(defstruct display-row
  "Capability-resolved styled runs before SGR encoding.

Slot Values:
+ Y: zero-based screen row (default zero);
+ SPANS: ordered (X Y TEXT STYLE) runs (default empty list)."
  (y 0 :type (integer 0 *))
  (spans () :type list))

(defun retained-display-row (row previous)
  ;; The source/subrow key and frame-wide style dependencies already match.
  (when previous
    (let ((old (car previous)) (display (cdr previous)) (y (physical-line-y row)))
      (when (and (= (physical-line-left row) (physical-line-left old))
                 (= (length (physical-line-source-map row)) (length (physical-line-source-map old)))
                 (eq (logical-line-kind (physical-line-logical-line row))
                     (logical-line-kind (physical-line-logical-line old)))
                 (if (physical-line-geometry row)
                     (eq (physical-line-geometry row) (physical-line-geometry old))
                     ;; Image placeholders include projection height and label.
                     (equal (mapcar #'third (physical-line-spans row))
                            (mapcar #'third (physical-line-spans old)))))
        (if (= y (display-row-y display)) display
            (make-display-row :y y :spans (rebase-spans (display-row-spans display) y)))))))

(defun compose-frame (lines prepared capabilities previous)
  "Return the display and a candidate cache bounded by the current body."
  (let ((cache (make-hash-table :test #'equal))
        (missing ())
        (entries ()))
    (dolist (row lines)
      (let* ((source (logical-line-source (physical-line-logical-line row)))
             (key (cons source (physical-line-subrow row)))
             (display (and previous (retained-display-row row (gethash key previous))))
             (entry (cons row display)))
        (unless display (push row missing))
        (setf (gethash key cache) entry)
        (push entry entries)))
    ;; A one-row scroll only needs buckets for the entering source line.
    (when missing
      (let ((groups (group-decorations (nreverse missing) prepared)))
        (dolist (entry entries)
          (unless (cdr entry)
            (let* ((row (car entry))
                   (source (logical-line-source (physical-line-logical-line row))))
              (setf (cdr entry)
                    (make-display-row
                     :y (physical-line-y row)
                     :spans (compose-prepared-row row (gethash source groups) capabilities))))))))
    (values (mapcar #'cdr (nreverse entries)) cache)))
