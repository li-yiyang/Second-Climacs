;;;; line.lisp --- Source projections, display cells and physical rows.

(in-package #:second-climacs-term-base)

(defstruct logical-line
  "Projection of one source line.

Slot Values:
+ SOURCE: zero-based Cluffer line number;
+ KIND: :TEXT for text content or :IMAGE for a placeholder projection;
+ CONTENT: projected text or image description;
+ HEIGHT: positive number of physical rows in the full projection;
+ ITEMS: read-only Cluffer item vector used as a cache key, or NIL;
+ ASCII-P: true when CONTENT contains only printable ASCII."
  (source 0 :type (integer 0 *))
  (kind :text :type (member :text :image))
  (content "" :type string)
  (height 1 :type (integer 1 *))
  (items nil :type (or null vector))
  (ascii-p nil :type boolean))

(defstruct physical-line
  "One visible physical row of a projected logical line.

Slot Values:
+ LOGICAL-LINE: logical-line projection that produced this row;
+ SUBROW: zero-based row offset inside that projection;
+ Y: zero-based screen row used for the current layout;
+ SPANS: ordered (X Y TEXT STYLE) display spans in this row;
+ SOURCE-MAP: SIMPLE-VECTOR mapping visible columns to (START . END) item ranges;
+ TEXT-SNAPSHOT: text used to validate reuse of the cached layout, or NIL."
  (logical-line (make-logical-line) :type logical-line)
  (subrow 0 :type (integer 0 *))
  (y 0 :type (integer 0 *))
  (spans () :type list)
  (source-map (make-array 0) :type simple-vector)
  (text-snapshot nil :type (or null string)))

(defgeneric project-line (view number cols)
  (:documentation "Project source line NUMBER for COLS, without clipping its height.
A view may return an :IMAGE line with a label and a positive placeholder height."))

;; Only the previous successful layout owns cached projections. A scroll,
;; failed presentation or detach cannot leave an unbounded history behind.
(defvar *previous-projections* nil)

(defun previous-projections (rows)
  (let ((table (make-hash-table :test #'eq)))
    (loop :for row :in rows
          :for line = (physical-line-logical-line row)
          :for items = (logical-line-items line)
          :when items :do (setf (gethash items table) line))
    table))

(defmethod project-line ((view terminal-view) number cols)
  (declare (ignore cols)
           (type (integer 0 *) number))
  (let* ((point (edit:point (core:site view)))
         (line  (c:find-line (c:buffer point) number))
         (items (c:items line))
         ;; Cluffer standard lines replace the read-only full vector on edit,
         ;; split and join. Do not assume this for other lines or custom views.
         (key   (when (and *previous-projections*
                           (eq (class-of view) (find-class 'terminal-view))
                           (eq (class-of line) (find-class 'cluffer-standard-line:closed-line)))
                  items))
         (old   (and key (gethash key *previous-projections*))))
    (cond (old
           ;; A split or join above this line can change its source number.
           (let ((result (copy-logical-line old)))
             (setf (logical-line-source result) number)
             result))
          (t
           (let ((text (coerce items 'string)))
             (make-logical-line :source number :content text :items key
                                :ascii-p (and key (every (lambda (ch) (<= 32 (char-code ch) 126))
                                                         text))))))))

(defconstant +tab-width+ 4)

(defun text-column (terminal text offset)
  "Map an item offset inside a combined cell to the start of that cell."
  (declare (type string text)
           (type (integer 0 *) offset))
  (loop :with i = 0 :with column = 0
        :while (< i offset)
        :do (multiple-value-bind (end string width)
                (term:next-cell terminal text i column +tab-width+)
              (declare (ignore string))
              (when (> end offset) (return column))
              (setf i end)
              (incf column width))
        :finally (return column)))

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

(defun layout-row (terminal line subrow left cols y &optional previous)
  "Reuse the previous row's layout at the same horizontal offset, not its projection."
  (declare (type logical-line line)
           (type (integer 0 *) subrow left cols y)
           (type (or null physical-line) previous))
  (when (and previous (eq (logical-line-kind line) :text)
             (= y (physical-line-y previous)) (= subrow (physical-line-subrow previous))
             (= cols (length (physical-line-source-map previous)))
             (or (eq (logical-line-content line) (physical-line-text-snapshot previous))
                 (equal (logical-line-content line) (physical-line-text-snapshot previous))))
    (let ((row (copy-physical-line previous)))
      (setf (physical-line-logical-line row) line)
      (return-from layout-row row)))
  (let* ((image-p (eq (logical-line-kind line) :image))
         (content (logical-line-content line))
         (text    (if image-p
                      (format nil "[~D/~D] ~A" (1+ subrow) (logical-line-height line) content)
                      content))
         (anchor  (if image-p 0 (length text)))
         (map     (make-array cols :initial-element (cons anchor anchor)))
         (spans   (cond (image-p (text-spans terminal text 0 cols y :dim))
                        ((logical-line-ascii-p line)
                         ;; Printable ASCII has one cell per item, so clip the string once.
                         (let ((end (min (+ left cols) (length content))))
                           (when (< left end)
                             (loop :for i :from left :below end
                                   :for column :from 0
                                   :do (setf (aref map column) (cons i (1+ i))))
                             (list (list 0 y (subseq content left end) :normal)))))
                        (t (text-spans terminal text left cols y :normal map 0)))))
    (make-physical-line :logical-line line :subrow subrow :y y :spans spans :source-map map
                        :text-snapshot (cond ((logical-line-items line) text)
                                             ((eq (logical-line-kind line) :text) (copy-seq text))))))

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
