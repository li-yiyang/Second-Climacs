;;;; widgets.lisp --- Bounded canvas composition and the widget protocol.

(in-package #:term)

(defparameter *tab-width* 2
  "Number of columns between tab stops for terminal display.")

(defparameter *printable-ascii-strings*
  (let ((table (make-array 128 :initial-element nil)))
    (loop :for code :from 32 :below 127
          :do (setf (aref table code) (string (code-char code))))
    table)
  "Shared read-only one-character strings for printable ASCII display cells.")

;;; Display canvas

;;; CANVAS-CELL is allocated once per painted display cell, so it stays a
;;; STRUCT with a BOA constructor instead of a CLOS instance.
(defstruct (canvas-cell
            (:constructor make-canvas-cell (column width text style)))
  "One positioned display cell on a widget canvas."
  (column 0 :type integer)
  (width  1 :type (integer 1 *))
  (text   "" :type string)
  (style  nil))

(defstruct (widget-canvas
            (:constructor %make-widget-canvas (width height rows cursor))
            (:conc-name canvas-))
  "A rectangular display surface composed from widgets before terminal I/O.

Slot Values:
+ WIDTH, HEIGHT: canvas dimensions in terminal cells;
+ ROWS: SIMPLE-VECTOR of row cell lists, indexed by screen row;
+ CURSOR: final (X Y) cursor position after overlay masking, or NIL."
  (width  0 :type (integer 0 *))
  (height 0 :type (integer 0 *))
  (rows   #() :type simple-vector)
  (cursor nil))

(defun make-widget-canvas (width height)
  "Allocate a WIDTH by HEIGHT canvas."
  (check-type width (integer 0 *))
  (check-type height (integer 0 *))
  (%make-widget-canvas width height
                       (make-array height :initial-element nil) nil))

(defun canvas-valid-row-p (canvas y)
  (and (integerp y) (<= 0 y) (< y (canvas-height canvas))))

(defun canvas-valid-column-p (canvas x)
  (and (integerp x) (<= 0 x) (< x (canvas-width canvas))))

(defun clip-cell-by-cells (cell new-cells)
  "Return CELL clipped to its uncovered columns by disjoint NEW-CELLS.
Clipped margins keep CELL's style as spaces; an entirely covered cell yields
no fragment."
  (let* ((lo (canvas-cell-column cell))
         (hi (+ lo (canvas-cell-width cell)))
         (style (canvas-cell-style cell))
         (cursor lo)
         (covered-p nil)
         (fragments ()))
    (flet ((space-fragment (start end)
             (let ((width (- end start)))
               (push (make-canvas-cell start width
                                       (make-string width :initial-element #\Space)
                                       style)
                     fragments))))
      (dolist (new new-cells)
        (let ((new-lo (canvas-cell-column new))
              (new-hi (+ (canvas-cell-column new) (canvas-cell-width new))))
          (cond ((<= new-hi lo))
                ((>= new-lo hi) (return))
                (t
                 (setf covered-p t)
                 (when (< cursor new-lo) (space-fragment cursor new-lo))
                 (setf cursor (max cursor new-hi))))))
      (if (not covered-p)
          (list cell)
          (progn
            (when (< cursor hi) (space-fragment cursor hi))
            (nreverse fragments))))))

(defun merge-sorted-cells (left right)
  "Merge two column-sorted cell lists, keeping LEFT cells first on ties."
  (let ((result ()))
    (loop :while (and left right)
          :if (<= (canvas-cell-column (first left))
                  (canvas-cell-column (first right)))
            :do (push (pop left) result)
          :else
            :do (push (pop right) result))
    (dolist (cell left) (push cell result))
    (dolist (cell right) (push cell result))
    (nreverse result)))

(defun canvas-row-insert-cells (cells new-cells)
  "Return CELLS with sorted disjoint NEW-CELLS painted last.
Clipped margins preserve non-overlapping older cells; a split wide cell leaves
spaces so no half glyph can survive.  Painting NEW-CELLS in column order
clips the row against all of them in one pass."
  (let ((clipped ()))
    (dolist (old cells)
      (dolist (fragment (clip-cell-by-cells old new-cells))
        (push fragment clipped)))
    (merge-sorted-cells (nreverse clipped) new-cells)))

(defun canvas-add-cells (canvas y cells)
  "Paint column-sorted disjoint CELLS onto row Y.
CELLS must ascend by column without overlapping; CELLS-FROM-TEXT produces
exactly that, so every row stays sorted by column."
  (when (and (canvas-valid-row-p canvas y) cells)
    (setf (aref (canvas-rows canvas) y)
          (canvas-row-insert-cells (aref (canvas-rows canvas) y) cells))))

(defun cells-from-text (text x max-width style &key pad)
  "Return cells for TEXT starting at column X, clipped to MAX-WIDTH columns.
A wide cell crossing the right edge is replaced by spaces so no half glyph is
ever emitted."
  (declare (type string text)
           (type integer x)
           (type (integer 0 *) max-width))
  (let ((style (or style :normal))
        (cells ())
        (index 0)
        (column 0))
    (loop :while (and (< index (length text)) (< column max-width))
          :do (multiple-value-bind (end string width)
                  (let ((code (char-code (char text index))))
                    (if (<= 32 code 126)
                        ;; Printable ASCII is one column and one character.
                        (values (1+ index)
                                (svref *printable-ascii-strings* code) 1)
                        (next-cell nil text index (+ x column) *tab-width*)))
                (if (<= (+ column width) max-width)
                    (progn
                      ;; NEXT-CELL expands tabs and replaces non-printing
                      ;; input; the original substring is not a display span.
                      (push (make-canvas-cell (+ x column) width string style)
                            cells)
                      (incf column width))
                    (progn
                      (when (< column max-width)
                        (let ((fragment-width (- max-width column)))
                          (push (make-canvas-cell
                                 (+ x column) fragment-width
                                 (make-string fragment-width :initial-element #\Space)
                                 style)
                                cells)))
                      (setf column max-width)))
                (setf index end)))
    (when (and pad (< column max-width))
      (let ((tail-width (- max-width column)))
        (push (make-canvas-cell
               (+ x column) tail-width
               (make-string tail-width :initial-element #\Space)
               style)
              cells)))
    (nreverse cells)))

(defun canvas-clear-range (canvas y start end)
  "Clear columns START..END-1 on row Y, preserving whole wide cells outside.
Cells partially overlapping the range are removed and their outside columns
become spaces, avoiding split wide glyphs."
  (when (canvas-valid-row-p canvas y)
    (let ((result ()))
      (dolist (cell (aref (canvas-rows canvas) y))
        (let* ((lo (canvas-cell-column cell))
               (hi (+ lo (canvas-cell-width cell))))
          (cond ((or (<= hi start) (>= lo end))
                 (push cell result))
                (t
                 (when (< lo start)
                   (let ((width (- start lo)))
                     (push (make-canvas-cell
                            lo width (make-string width :initial-element #\Space)
                            :normal)
                           result)))
                 (when (> hi end)
                   (let ((width (- hi end)))
                     (push (make-canvas-cell
                            end width (make-string width :initial-element #\Space)
                            :normal)
                           result)))))))
      (setf (aref (canvas-rows canvas) y) (nreverse result)))))

(defun canvas-replace-row (canvas y x width text style &key pad)
  "Replace columns X..X+WIDTH-1 on row Y with clipped TEXT.
When PAD is true the complete interval is filled with spaces in STYLE."
  (when (and (canvas-valid-row-p canvas y) (plusp width)
             (canvas-valid-column-p canvas x))
    (let* ((left x)
           (right (min (canvas-width canvas) (+ x width))))
      (when (< left right)
        (canvas-clear-range canvas y left right)
        (canvas-add-cells canvas y
                          (cells-from-text text left (- right left) style
                                           :pad pad))))))

(defun canvas-write-row (canvas y x width text style &key (pad t))
  "Paint TEXT in columns X..X+WIDTH-1 on row Y, occluding that interval."
  (canvas-replace-row canvas y x width text style :pad pad))

(defun canvas-draw-span (canvas x y text style &key max-width)
  "Append one styled span at absolute CANVAS coordinates without clearing."
  (when (and (canvas-valid-row-p canvas y)
             (canvas-valid-column-p canvas x))
    (let* ((available (min (- (canvas-width canvas) x)
                           (or max-width (- (canvas-width canvas) x))))
           (width (max 0 available)))
      (when (plusp width)
        (canvas-add-cells canvas y
                          (cells-from-text text x width style :pad nil))))))

(defun coalesce-row-spans (cells y)
  (let ((spans ()) (start nil) (end nil) (style nil) (parts ()))
    (labels ((flush ()
               (when parts
                 (push (list start y
                             (apply #'concatenate 'string (nreverse parts))
                             style)
                       spans)
                 (setf parts nil))))
      (dolist (cell cells)
        (let* ((column (canvas-cell-column cell))
               (width (canvas-cell-width cell))
               (cell-style (canvas-cell-style cell)))
          (when (and end (> column end))
            (flush))
          ;; CANVAS-ADD-CELLS keeps rows disjoint; this guard catches direct
          ;; corruption early instead of emitting overlapping terminal spans.
          (when (and end (< column end))
            (error "Overlapping canvas cells at row ~D column ~D." y column))
          (when (or (null parts)
                    (not (style-equal style cell-style)))
            (flush)
            (setf start column
                  style cell-style))
          (push (canvas-cell-text cell) parts)
          (setf end (+ column width))))
      (flush))
    (nreverse spans)))

(defun canvas-finalize-spans (canvas)
  "Return ordered (X Y TEXT STYLE) spans coalescing adjacent equal cells."
  ;; CANVAS-ADD-CELLS and CANVAS-CLEAR-RANGE keep every row sorted by column,
  ;; so each row is emitted in place without copying or re-sorting it.
  (let ((spans ()))
    (dotimes (y (canvas-height canvas))
      (let ((cells (aref (canvas-rows canvas) y)))
        (when cells
          (setf spans (nconc spans (coalesce-row-spans cells y))))))
    spans))

;;; Widget bounds and protocol

(defstruct widget-bounds
  "A widget rectangle assigned by the frame layout."
  (x      0 :type (integer 0 *))
  (y      0 :type (integer 0 *))
  (width  0 :type (integer 0 *))
  (height 0 :type (integer 0 *)))

(defclass widget () ()
  (:documentation "Base class for bounded terminal widgets."))

(defgeneric widget-layout (widget frame bounds)
  (:documentation
   "Measure WIDGET inside BOUNDS for FRAME, returning a widget layout object.
Layout must not paint and must not depend on cells outside BOUNDS."))

(defgeneric widget-draw (widget frame canvas bounds layout)
  (:documentation
   "Paint WIDGET's prepared LAYOUT into CANVAS without drawing outside BOUNDS."))

;;; widgets.lisp ends here
