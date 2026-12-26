;;;; line.lisp --- Source projections, display cells and physical rows.

(in-package #:second-climacs-term-base)

(defstruct logical-line
  "Projection of one source line.

Slot Values:
+ SOURCE: zero-based source line number;
+ KIND: :TEXT for text content or :IMAGE for a placeholder projection;
+ CONTENT: projected text or image description;
+ HEIGHT: positive number of physical rows in the full projection;
+ CACHE-KEY: content string used as a projection cache key, or NIL;
+ ASCII-P: true when CONTENT contains only printable ASCII."
  (source 0 :type (integer 0 *))
  (kind :text :type (member :text :image))
  (content "" :type string)
  (height 1 :type (integer 1 *))
  (cache-key nil :type (or null string))
  (ascii-p nil :type boolean))

(defstruct (display-cell
            (:constructor make-display-cell (start end column width text)))
  "One indivisible source-to-column cell. All constructor arguments are required.

Slot Values:
+ START: inclusive source item index (initially zero);
+ END: exclusive source item index (initially zero);
+ COLUMN: absolute column in measured geometry, viewport-relative in clipped cells (initially zero);
+ WIDTH: count of occupied display columns (initially one);
+ TEXT: glyph or expansion, replaced by spaces for a clipped fragment (initially empty)."
  (start 0 :type (integer 0 *))
  (end 0 :type (integer 0 *))
  (column 0 :type (integer 0 *))
  (width 1 :type (integer 1 *))
  (text "" :type string))

(defstruct (cell-layout
            (:constructor %make-cell-layout (content ascii-p width cells)))
  "Measured geometry for one text line, independent of viewport and style.
%MAKE-CELL-LAYOUT requires all four positional arguments.

Slot Values:
+ CONTENT: measured source string (initially empty);
+ ASCII-P: true for printable ASCII with identity mapping (default NIL);
+ WIDTH: total display column count (initially zero);
+ CELLS: measured display-cell vector, empty #() for ASCII (the default)."
  (content "" :type string)
  (ascii-p nil :type boolean)
  (width 0 :type (integer 0 *))
  (cells #() :type simple-vector))

(defstruct physical-line
  "One visible, clipped geometry row.

Slot Values:
+ LOGICAL-LINE: logical-line projection that produced this row;
+ SUBROW: zero-based row offset inside that projection;
+ Y: zero-based screen row used for the current layout;
+ LEFT: absolute source column at screen column zero;
+ SPANS: ordered (X Y TEXT STYLE) default plain runs in this row;
+ SOURCE-MAP: SIMPLE-VECTOR mapping visible columns to (START . END) item ranges;
+ TEXT-SNAPSHOT: text used to validate reuse of the cached layout, or NIL;
+ GEOMETRY: measured cell-layout used to clip this row, when text;
+ CELLS: clipped visible display-cell fragments, X relative to the viewport."
  (logical-line (make-logical-line) :type logical-line)
  (subrow 0 :type (integer 0 *))
  (y 0 :type (integer 0 *))
  (left 0 :type (integer 0 *))
  (spans () :type list)
  (source-map (make-array 0) :type simple-vector)
  (text-snapshot nil :type (or null string))
  (geometry nil :type (or null cell-layout))
  (cells #() :type simple-vector))

(defgeneric project-line (view number cols)
  (:documentation "Project source line NUMBER for COLS, without clipping its height.
A view may return an :IMAGE line with a label and a positive placeholder height."))

;; Only the previous successful layout owns cached projections. A scroll,
;; failed presentation or detach cannot leave an unbounded history behind.
(defvar *previous-projections* nil)

;;; Terminal views and their syntax-bearing subclasses may cache plain text
;;; projections keyed by line content. Views with custom unkeyed or
;;; width-dependent projections return NIL CACHE-KEY or override PROJECT-LINE.
(defun fundamental-terminal-view-p (view)
  (typep view 'terminal-view))

(defun previous-projections (rows same-buffer)
  (let ((table (make-hash-table :test #'equal)))
    (loop :for row :in rows
          :for line = (physical-line-logical-line row)
          :for key = (logical-line-cache-key line)
          :when key :do (setf (gethash (logical-line-source line) table) line)
                        ;; Only edits need the fallback for renumbered lines.
                        (unless same-buffer (setf (gethash key table) line)))
    table))

(defmethod project-line ((view terminal-view) number cols)
  (declare (ignore cols)
           (type (integer 0 *) number))
  (let* ((point (edit:point (core:site view)))
         (line  (c:find-line (c:buffer point) number))
         (text  (coerce (c:items line) 'string))
         (key   (when (fundamental-terminal-view-p view) text))
         (prior (and key *previous-projections* (gethash number *previous-projections*))))
    ;; Equal lines can have distinct strings backing their retained geometry.
    (when (and prior (equal key (logical-line-cache-key prior)))
      (return-from project-line prior))
    (let ((old (and key *previous-projections* (gethash key *previous-projections*))))
      (if old
          (let ((result (copy-logical-line old)))
            ;; A split or join above this line can change its source number.
            (setf (logical-line-source result) number)
            result)
          (make-logical-line :source number :content text :cache-key key
                             :ascii-p (every (lambda (ch) (<= 32 (char-code ch) 126))
                                             text))))))

(defconstant +tab-width+ 4)

(defun printable-ascii-p (text)
  (every (lambda (character)
           (let ((code (char-code character)))
             (<= 32 code 126)))
         text))

(defun measure-cell-layout (terminal text)
  "Measure TEXT once.  ASCII uses an implicit identity layout; other text
keeps one immutable cell per TERM:NEXT-CELL result."
  (declare (type string text))
  (if (printable-ascii-p text)
      (%make-cell-layout text t (length text) #())
      (let ((cells ())
            (index 0)
            (column 0))
        (loop :while (< index (length text))
              :do (multiple-value-bind (end string width)
                      (term:next-cell terminal text index column +tab-width+)
                    (push (make-display-cell index end column width string) cells)
                    (setf index end)
                    (incf column width)))
        (let ((vector (coerce (nreverse cells) 'simple-vector)))
          (%make-cell-layout text nil column vector)))))

(defun measure-projected-line (terminal line)
  ;; A projection without a cache key may reuse and mutate its string.
  (let ((content (logical-line-content line)))
    (measure-cell-layout terminal (if (logical-line-cache-key line)
                                      content (copy-seq content)))))

(defun cell-layout-column (layout offset)
  "Return the display column for source item OFFSET.  Offsets inside a
multi-item cell map to that cell's start; end-of-line maps to total width."
  (declare (type cell-layout layout)
           (type integer offset))
  (let ((offset (max 0 offset))
        (text (cell-layout-content layout)))
    (cond ((cell-layout-ascii-p layout)
           (min offset (length text)))
          ((>= offset (length text))
           (cell-layout-width layout))
          (t
           (let* ((cells (cell-layout-cells layout))
                  (low 0)
                  (high (length cells)))
             ;; First cell whose exclusive item end is greater than OFFSET.
             (loop :while (< low high)
                   :for middle = (floor (+ low high) 2)
                   :for cell = (svref cells middle)
                   :if (<= (display-cell-end cell) offset)
                     :do (setf low (1+ middle))
                   :else
                     :do (setf high middle))
             (if (< low (length cells))
                 (display-cell-column (svref cells low))
                 (cell-layout-width layout)))))))

(defun cell-layout-focus-interval (layout offset)
  "Return (VALUES COLUMN WIDTH) for the cell containing OFFSET, or a
one-column caret at end of line."
  (declare (type cell-layout layout)
           (type integer offset))
  (let ((offset (max 0 offset))
        (text (cell-layout-content layout)))
    (cond ((cell-layout-ascii-p layout)
           (values (min offset (length text)) 1))
          ((>= offset (length text))
           (values (cell-layout-width layout) 1))
          (t
           (let* ((cells (cell-layout-cells layout))
                  (low 0)
                  (high (length cells)))
             (loop :while (< low high)
                   :for middle = (floor (+ low high) 2)
                   :for cell = (svref cells middle)
                   :if (<= (display-cell-end cell) offset)
                     :do (setf low (1+ middle))
                   :else
                     :do (setf high middle))
             (if (< low (length cells))
                 (let ((cell (svref cells low)))
                   (values (display-cell-column cell) (display-cell-width cell)))
                 (values (cell-layout-width layout) 1)))))))

(defun cell-layout-first-visible-index (layout left)
  "Find the first cell intersecting absolute column LEFT."
  (let* ((cells (cell-layout-cells layout))
         (low 0)
         (high (length cells)))
    (loop :while (< low high)
          :for middle = (floor (+ low high) 2)
          :for cell = (svref cells middle)
          :if (<= (+ (display-cell-column cell) (display-cell-width cell)) left)
            :do (setf low (1+ middle))
          :else
            :do (setf high middle))
    low))

(defun text-column (terminal text offset)
  "Map an item offset inside a combined cell to the start of that cell."
  (declare (type string text)
           (type (integer 0 *) offset))
  (cell-layout-column (measure-cell-layout terminal text) offset))

(defun text-spans (terminal text left cols y style &optional source-map (start 0))
  "Clip TEXT to one row. START must be both an item offset and a cell column."
  (declare (type string text)
           (type (integer 0 *) left cols y start)
           (type keyword style)
           (type (or null simple-vector) source-map))
  (let ((right (+ left cols))
        (out   (make-string-output-stream)))
    (loop :with i = start :with column = start
          :while (and (< i (length text)) (< column right))
          :do (multiple-value-bind (end string width)
                  (term:next-cell terminal text i column +tab-width+)
                (let ((lo (max column left))
                      (hi (min (+ column width) right)))
                  (when (< lo hi)
                    (if (= (- hi lo) width)
                        (write-string string out)
                        (loop :repeat (- hi lo) :do (write-char #\Space out)))
                    (when source-map
                      (fill source-map (cons i end) :start (- lo left) :end (- hi left)))))
                (setf i end)
                (incf column width)))
    (let ((row (get-output-stream-string out)))
      (unless (zerop (length row))
        (list (list 0 y row style))))))

(defun same-line-content-p (content snapshot)
  ;; Avoid even a specialized string comparison on immutable cache hits.
  (or (eq content snapshot) (equal content snapshot)))

(defun rebase-spans (spans y)
  ;; Keep each immutable (TEXT STYLE) tail shared with the previous frame.
  (loop :for span :in spans :collect (list* (first span) y (cddr span))))

(defun layout-row (terminal line subrow left cols y
                   &optional previous geometry)
  "Clip LINE at LEFT to COLS display columns.  Geometry is independent of
style; reuse PREVIOUS at the same subrow, width, text and offset."
  (declare (type logical-line line)
           (type (integer 0 *) subrow left cols y)
           (type (or null physical-line) previous)
           (type (or null cell-layout) geometry))
  (let ((text-p (eq (logical-line-kind line) :text)))
    (when (and previous text-p
               (eq (logical-line-kind (physical-line-logical-line previous)) :text)
               (= subrow (physical-line-subrow previous))
               (= left (physical-line-left previous))
               (= cols (length (physical-line-source-map previous)))
               (same-line-content-p (logical-line-content line)
                                    (physical-line-text-snapshot previous)))
      (when (and (= y (physical-line-y previous))
                 (eq (physical-line-logical-line previous) line)
                 (or (null geometry)
                     (eq (physical-line-geometry previous) geometry)))
        (return-from layout-row previous))
      (let ((row (copy-physical-line previous)))
        (setf (physical-line-logical-line row) line)
        (unless (= y (physical-line-y previous))
          (setf (physical-line-y row) y
                (physical-line-spans row) (rebase-spans (physical-line-spans previous) y)))
        (when (logical-line-cache-key line)
          (setf (physical-line-text-snapshot row) (logical-line-content line)))
        (when (and geometry
                   (same-line-content-p (logical-line-content line)
                                        (cell-layout-content geometry)))
          (setf (physical-line-geometry row) geometry))
        (return-from layout-row row)))
    (let* ((image-p (eq (logical-line-kind line) :image))
           (content (logical-line-content line))
           (image-text (and image-p
                            (format nil "[~D/~D] ~A"
                                    (1+ subrow) (logical-line-height line)
                                    content)))
           (anchor (if image-p 0 (length content)))
           (map (make-array cols :initial-element (cons anchor anchor)))
           (spans ())
           (visible-cells ())
           (row-geometry nil))
      (cond
        (image-p
         (setf spans (text-spans terminal image-text 0 cols y :dim)))
        (text-p
         (setf row-geometry
               (or (and geometry
                        (same-line-content-p content (cell-layout-content geometry))
                        geometry)
                   (measure-projected-line terminal line)))
         (if (cell-layout-ascii-p row-geometry)
             (let* ((end (min (+ left cols) (length content)))
                    (text (if (< left end) (subseq content left end) "")))
               (when (< left end)
                 (loop :for item :from left :below end
                       :for column :from 0
                       :do (setf (aref map column) (cons item (1+ item)))
                           (push (make-display-cell
                                  item (1+ item) (- item left) 1
                                  (string (char content item)))
                                 visible-cells)))
               (unless (zerop (length text))
                 (setf spans (list (list 0 y text :normal)))))
             (let ((cells (cell-layout-cells row-geometry))
                   (index (cell-layout-first-visible-index row-geometry left))
                   (right (+ left cols))
                   (fragments ()))
               (loop :while (< index (length cells))
                     :for cell = (svref cells index)
                     :for column = (display-cell-column cell)
                     :for width = (display-cell-width cell)
                     :while (< column right)
                     :do (let ((lo (max column left))
                               (hi (min (+ column width) right)))
                           (when (< lo hi)
                             (let ((fragment
                                     (if (and (= lo column)
                                              (= hi (+ column width)))
                                         (display-cell-text cell)
                                         (make-string (- hi lo)
                                                      :initial-element #\Space))))
                               (push fragment fragments)
                               (push (make-display-cell
                                      (display-cell-start cell)
                                      (display-cell-end cell)
                                      (- lo left) (- hi lo) fragment)
                                     visible-cells))
                             (fill map
                                   (cons (display-cell-start cell)
                                         (display-cell-end cell))
                                   :start (- lo left)
                                   :end (- hi left)))
                           (incf index)))
               (let ((text (apply #'concatenate 'string
                                  (nreverse fragments))))
                 (unless (zerop (length text))
                   (setf spans (list (list 0 y text :normal)))))))))
      (make-physical-line
       :logical-line line :subrow subrow :y y :left left :spans spans
       :source-map map :geometry row-geometry
       :cells (coerce (nreverse visible-cells) 'simple-vector)
       :text-snapshot (and text-p (cell-layout-content row-geometry))))))

(defun offset-row (project count top delta &optional (clamp t))
  "Normalize TOP, then move DELTA physical rows, skipping whole projections.
When CLAMP is false, return NIL past the last row instead of repeating it."
  (declare (type function project)
           (type (integer 0 *) count)
           (type (cons integer integer) top)
           (type integer delta)
           (type boolean clamp))
  (let* ((number (max 0 (min (1- count) (car top))))
         (height (logical-line-height (funcall project number)))
         (subrow (+ delta (max 0 (min (1- height) (cdr top))))))
    (declare (type integer number height subrow))
    (loop :while (minusp subrow)
          :do (when (zerop number) (return-from offset-row (cons 0 0)))
              (setf height (logical-line-height (funcall project (decf number))))
              (incf subrow height))
    (loop :while (>= subrow height)
          :do (when (= number (1- count))
                (return-from offset-row (and clamp (cons number (1- height)))))
              (decf subrow height)
              (setf height (logical-line-height (funcall project (incf number)))))
    (cons number subrow)))
