;;;; widgets.lisp --- Bounded canvas composition and overlay popups.

(in-package #:second-climacs-term-base)

(declaim (ftype (function (t t) t) prompt-candidates))

;;; Display canvas

(defstruct (canvas-cell (:constructor make-canvas-cell (column width text style)))
  "One positioned display cell on a widget canvas."
  (column 0 :type integer)
  (width 1 :type (integer 1 *))
  (text "" :type string)
  style)

(defstruct (widget-canvas (:constructor %make-widget-canvas (width height rows))
                          (:conc-name canvas-))
  "A rectangular display surface composed from widgets before terminal I/O.

Slot Values:
+ WIDTH, HEIGHT: canvas dimensions in terminal cells;
+ ROWS: SIMPLE-VECTOR of row cell lists, indexed by screen row;
+ CURSOR: final (X Y) cursor position after overlay masking, or NIL."
  (width 0 :type (integer 0 *))
  (height 0 :type (integer 0 *))
  (rows (make-array 0) :type simple-vector)
  (cursor nil))

(defun make-widget-canvas (width height)
  "Allocate a WIDTH by HEIGHT canvas without relying on slot-initform scope."
  (check-type width (integer 0 *))
  (check-type height (integer 0 *))
  (%make-widget-canvas width height (make-array height :initial-element nil)))

(defun canvas-valid-row-p (canvas y)
  (and (integerp y) (<= 0 y) (< y (canvas-height canvas))))

(defun canvas-valid-column-p (canvas x)
  (and (integerp x) (<= 0 x) (< x (canvas-width canvas))))

(defun canvas-row-insert-cell (cells cell)
  "Return CELLS with CELL painted last, preserving non-overlapping margins.
Overlapping older cells are clipped; a split wide cell leaves spaces so no
half glyph can survive."
  (let ((lo (canvas-cell-column cell))
        (hi (+ (canvas-cell-column cell) (canvas-cell-width cell)))
        (result ()))
    (dolist (old cells)
      (let* ((old-lo (canvas-cell-column old))
             (old-hi (+ old-lo (canvas-cell-width old))))
        (cond ((or (<= old-hi lo) (>= old-lo hi))
               (push old result))
              (t
               (when (< old-lo lo)
                 (let ((width (- lo old-lo)))
                   (push (make-canvas-cell old-lo width
                                           (make-string width :initial-element #\Space)
                                           (canvas-cell-style old))
                         result)))
               (when (> old-hi hi)
                 (let ((width (- old-hi hi)))
                   (push (make-canvas-cell hi width
                                           (make-string width :initial-element #\Space)
                                           (canvas-cell-style old))
                         result)))))))
    (push cell result)
    (stable-sort (nreverse result) #'< :key #'canvas-cell-column)))

(defun canvas-add-cells (canvas y cells)
  (when (and (canvas-valid-row-p canvas y) cells)
    (setf (aref (canvas-rows canvas) y)
          (let ((row (aref (canvas-rows canvas) y)))
            (dolist (cell cells row)
              (setf row (canvas-row-insert-cell row cell)))))))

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
                  (term:next-cell nil text index (+ x column) +tab-width+)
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

(defun canvas-draw-spans (canvas spans)
  "Append ordered (X Y TEXT STYLE) SPANS to CANVAS."
  (dolist (span spans)
    (destructuring-bind (x y text style) span
      (canvas-draw-span canvas x y text style))))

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
                    (not (term:style-equal style cell-style)))
            (flush)
            (setf start column
                  style cell-style))
          (push (canvas-cell-text cell) parts)
          (setf end (+ column width))))
      (flush))
    (nreverse spans)))

(defun canvas-finalize-spans (canvas)
  "Return ordered (X Y TEXT STYLE) spans coalescing adjacent equal cells."
  (let ((spans ()))
    (dotimes (y (canvas-height canvas))
      (let ((cells (sort (copy-list (aref (canvas-rows canvas) y)) #'<
                         :key #'canvas-cell-column)))
        (when cells
          (setf spans (append spans (coalesce-row-spans cells y))))))
    spans))

;;; Reusable widgets

(defstruct widget-bounds
  "A widget rectangle assigned by the frame layout."
  (x 0 :type (integer 0 *))
  (y 0 :type (integer 0 *))
  (width 0 :type (integer 0 *))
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

(defclass editor-window-widget (widget)
  ((window :initarg :window :reader editor-widget-window)
   (lines :initarg :lines :initform () :reader editor-widget-lines)
   (cursor :initarg :cursor :initform nil :reader editor-widget-cursor)
   (display-lines :initarg :display-lines :initform () :reader editor-widget-display-lines))
  (:documentation "Bounded view of one existing editor window's cached rows."))

(defclass mode-line-widget (widget)
  ((window :initarg :window :reader mode-line-window))
  (:documentation "Bounded mode/status line widget for one editor window."))

(defclass echo-widget (widget) ()
  (:documentation "Bounded echo-area widget showing FRAME's message."))

(defclass minibuffer-widget (widget) ()
  (:documentation "Bounded minibuffer widget showing FRAME's active prompt."))

(defun make-editor-window-widget (window &key lines cursor display-lines)
  (make-instance 'editor-window-widget :window window :lines lines
                                       :cursor cursor :display-lines display-lines))

(defun make-mode-line-widget (window)
  (make-instance 'mode-line-widget :window window))

(defun make-echo-widget ()
  (make-instance 'echo-widget))

(defun make-minibuffer-widget ()
  (make-instance 'minibuffer-widget))

(defstruct (editor-widget-layout (:conc-name editor-layout-))
  bounds lines display-lines cursor)

(defstruct (mode-line-layout (:conc-name mode-line-layout-))
  bounds text)

(defstruct (echo-layout (:conc-name echo-layout-))
  bounds text)

(defstruct (minibuffer-layout (:conc-name minibuffer-layout-))
  bounds text cursor candidates)

(defun first-n (list count)
  (loop :for item :in list :repeat count :collect item))

(defmethod widget-layout ((widget editor-window-widget) frame bounds)
  (declare (ignore frame))
  (let* ((height (widget-bounds-height bounds))
         (width (widget-bounds-width bounds))
         (lines (first-n (editor-widget-lines widget) height))
         (display-lines (first-n (editor-widget-display-lines widget) height))
         (relative (editor-widget-cursor widget))
         (cursor (when (and relative
                            (<= 0 (first relative) (1- width))
                            (<= 0 (second relative) (1- height)))
                   (list (+ (widget-bounds-x bounds) (first relative))
                         (+ (widget-bounds-y bounds) (second relative))))))
    (make-editor-widget-layout :bounds bounds :lines lines
                               :display-lines display-lines :cursor cursor)))

(defmethod widget-draw ((widget editor-window-widget) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((left (widget-bounds-x bounds))
        (top (widget-bounds-y bounds))
        (width (widget-bounds-width bounds))
        (height (widget-bounds-height bounds)))
    (dolist (row (editor-layout-display-lines layout))
      (dolist (span (display-row-spans row))
        (destructuring-bind (x y text style) span
          (when (and (< y height) (< x width))
            (canvas-draw-span canvas (+ left x) (+ top y) text style
                              :max-width (min (- width x)
                                              (- (canvas-width canvas)
                                                 (+ left x))))))))
    (unless (editor-layout-display-lines layout)
      (dolist (line (editor-layout-lines layout))
        (dolist (span (physical-line-spans line))
          (destructuring-bind (x y text style) span
            (when (and (< y height) (< x width))
              (canvas-draw-span canvas (+ left x) (+ top y) text style
                                :max-width (min (- width x)
                                                (- (canvas-width canvas)
                                                   (+ left x)))))))))))

(defun status-text (frame window)
  (declare (type frame frame)
           (type window window))
  (let* ((view (core:view window))
         (point (edit:point (core:site view))))
    (format nil "~:[-~;*~] Climacs  L~D C~D  ~A (~A)~{ ~A~}" (frame-modified-p frame)
            (1+ (c:line-number point)) (c:index point)
            (view-display-name view) (core:view-name view)
            (mapcar (lambda (name) (string-capitalize (symbol-name name)))
                    (view-minor-modes view)))))

(defmethod widget-layout ((widget mode-line-widget) frame bounds)
  (make-mode-line-layout :bounds bounds
                         :text (status-text frame (mode-line-window widget))))

(defmethod widget-draw ((widget mode-line-widget) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((text (mode-line-layout-text layout)))
    (when (and (plusp (widget-bounds-width bounds))
               (plusp (widget-bounds-height bounds)))
      (canvas-write-row canvas (widget-bounds-y bounds)
                        (widget-bounds-x bounds)
                        (widget-bounds-width bounds)
                        text :inverse :pad nil))))

(defmethod widget-layout ((widget echo-widget) frame bounds)
  (declare (ignore widget))
  (make-echo-layout :bounds bounds :text (frame-message frame)))

(defmethod widget-draw ((widget echo-widget) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((text (echo-layout-text layout)))
    (when (and (plusp (length text))
               (plusp (widget-bounds-width bounds))
               (plusp (widget-bounds-height bounds)))
      (canvas-write-row canvas (widget-bounds-y bounds)
                        (widget-bounds-x bounds)
                        (widget-bounds-width bounds)
                        text :normal :pad nil))))

(defun frame-minibuffer-candidates (frame)
  "Return the candidate items currently shown in FRAME's minibuffer.
When the prompt completion menu is active its captured candidates are used;
otherwise candidates are derived live from the prompt completion provider."
  (let ((state (frame-prompt-state frame))
        (menu (frame-completion-menu frame)))
    (cond ((null state) nil)
          ((not (eq (prompt-state-kind state) :string)) nil)
          (menu (completion-menu-candidates menu))
          ((null (prompt-state-completion state)) nil)
          (t (prompt-candidates frame state)))))

(defun frame-minibuffer-candidates-height (frame rows)
  "Return total minibuffer rows for FRAME on a ROWS-high terminal."
  (let ((candidates (frame-minibuffer-candidates frame)))
    (if (null candidates)
        1
        (let* ((count (length candidates))
               (max-height (max 1 (min 8 (max 1 (- rows 2))))))
          (max 1 (min (1+ count) max-height))))))

(defun minibuffer-candidate-row-text (item)
  (cond ((candidate-p item)
         (or (candidate-label item) (candidate-text item)))
        ((stringp item) item)
        (t (princ-to-string item))))

(defmethod widget-layout ((widget minibuffer-widget) frame bounds)
  (declare (ignore widget))
  (let* ((prompt (frame-prompt frame))
         (text (or prompt ""))
         (width (widget-bounds-width bounds))
         (height (widget-bounds-height bounds))
         (cursor (when (and prompt (plusp width) (plusp height))
                   (list (+ (widget-bounds-x bounds)
                            (max 0 (min (1- width)
                                        (or (frame-prompt-cursor frame) 0))))
                         (widget-bounds-y bounds))))
         (candidates (when prompt (frame-minibuffer-candidates frame)))
         (capacity (max 0 (1- height)))
         (menu (frame-completion-menu frame))
         (selected (and menu (completion-menu-selected menu)
                        (completion-menu-index menu)))
         (count (length candidates))
         (offset (if (and capacity selected count)
                     (let ((offset (or (and menu (completion-menu-offset menu)) 0)))
                       (when (< selected offset) (setf offset selected))
                       (when (>= selected (+ offset capacity))
                         (setf offset (max 0 (1+ (- selected capacity)))))
                       (setf offset (max 0 (min offset (max 0 (- count capacity)))))
                       (when menu (setf (completion-menu-offset menu) offset))
                       offset)
                     0))
         (visible (when (and candidates (plusp capacity))
                    (loop :for item :in (nthcdr offset candidates)
                          :repeat (min capacity (- count offset))
                          :for index :from offset
                          :collect (cons item index)))))
    (make-minibuffer-layout :bounds bounds :text text :cursor cursor
                            :candidates visible)))

(defmethod widget-draw ((widget minibuffer-widget) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((text (minibuffer-layout-text layout))
        (candidates (minibuffer-layout-candidates layout))
        (menu (frame-completion-menu frame)))
    (when (and (plusp (length text))
               (plusp (widget-bounds-width bounds))
               (plusp (widget-bounds-height bounds)))
      (canvas-write-row canvas (widget-bounds-y bounds)
                        (widget-bounds-x bounds)
                        (widget-bounds-width bounds)
                        text :normal :pad nil))
    (loop :for (item . index) :in candidates
          :for row :from 1
          :while (< row (widget-bounds-height bounds))
          :do (let ((selected-p (and menu
                                    (completion-menu-selected menu)
                                    (eql index (completion-menu-index menu)))))
                (canvas-write-row canvas
                                  (+ (widget-bounds-y bounds) row)
                                  (widget-bounds-x bounds)
                                  (widget-bounds-width bounds)
                                  (minibuffer-candidate-row-text item)
                                  (if selected-p :inverse :bold)
                                  :pad t)))))

(defun body-size (frame cols rows)
  "Return (COLS . BODY-HEIGHT) for FRAME.
An active prompt with completion candidates enlarges the minibuffer widget:
its first row is the prompt input and subsequent rows are candidates.
Overlay popups still float over the existing editor rows without reflowing
them."
  (declare (type frame frame)
           (type (integer 0 *) cols rows))
  (let* ((prompt (frame-prompt frame))
         (mini-height (if prompt
                          (frame-minibuffer-candidates-height frame rows)
                          1)))
    (cons cols
          (cond ((>= rows 3)
                 (max 0 (- rows 1 mini-height)))
                ((zerop rows) 0)
                ((= rows 1) (if prompt 0 1))
                (t
                 (if prompt
                     (max 0 (- rows mini-height))
                     (min rows 1)))))))

;;; Overlay protocol and typeout-window

(defgeneric overlay-layout (overlay frame cols rows &key point-cursor prompt-cursor)
  (:documentation
   "Measure OVERLAY for FRAME's COLS by ROWS screen.
POINT-CURSOR is the screen (X Y) of the editor cursor or NIL; PROMPT-CURSOR is
the screen (X Y) of the active prompt cursor or NIL. Return an overlay layout
object; the frame commits it only after presentation succeeds."))

(defgeneric overlay-draw (overlay frame canvas layout)
  (:documentation "Paint OVERLAY into CANVAS using its committed LAYOUT."))

(defgeneric overlay-capture-input-p (overlay frame)
  (:documentation
   "Return true when OVERLAY owns key routing before prompt/global dispatch.")
  (:method (overlay frame)
    (declare (ignore overlay frame))
    nil))

(defgeneric overlay-handle-key (overlay frame key)
  (:documentation
   "Route KEY to OVERLAY. Return :PASS to continue normal dispatch, :REDRAW
after handling the key, or :EXIT to leave the session.")
  (:method (overlay frame key)
    (declare (ignore overlay frame key))
    :pass))

(defgeneric overlay-layout-bounds (layout)
  (:documentation "Return (VALUES X Y WIDTH HEIGHT) of a committed overlay layout.")
  (:method (layout)
    (declare (ignore layout))
    (values 0 0 0 0)))

(defstruct (typeout-layout (:conc-name typeout-layout-))
  "Computed placement and viewport of a typeout-window overlay."
  (x 0 :type (integer 0 *))
  (y 0 :type (integer 0 *))
  (width 0 :type (integer 0 *))
  (height 0 :type (integer 0 *))
  (placement :above :type keyword)
  (offset 0 :type (integer 0 *))
  (visible-items () :type list)
  (visible-range (cons 0 0))
  (selected-row nil)
  (title-row 0)
  (item-start-row 1))

(defmethod overlay-layout-bounds ((layout typeout-layout))
  (values (typeout-layout-x layout) (typeout-layout-y layout)
          (typeout-layout-width layout) (typeout-layout-height layout)))

(defun overlay-layout-covers-p (layout x y)
  "Return true when screen cell X,Y lies inside LAYOUT's occluding rectangle."
  (multiple-value-bind (left top width height) (overlay-layout-bounds layout)
    (and (plusp width) (plusp height)
         (<= left x) (< x (+ left width))
         (<= top y) (< y (+ top height)))))

(defstruct (typeout-window
            (:constructor make-typeout-window
                (&key (title "") lines candidates (selected nil) (offset 0)
                      (anchor :point) (placement :auto) max-height source
                      (capture-input-p t) on-accept on-cancel on-selection
                      key-handler))
            (:conc-name typeout-))
  "Reusable overlay popup for titled text or selectable candidate rows.

Slot Values:
+ TITLE: leading inverse row;
+ LINES: plain text rows when CANDIDATES is empty;
+ CANDIDATES: selectable rows (strings or CANDIDATE objects);
+ SELECTED: selected candidate index, or NIL;
+ OFFSET: first visible item index, updated by layout scrolling;
+ ANCHOR: :POINT (editor cursor) or :PROMPT (minibuffer cursor);
+ PLACEMENT: :AUTO, :ABOVE or :BELOW; flips when the preferred side lacks room;
+ MAX-HEIGHT: optional maximum total popup rows including the title;
+ SOURCE: optional owner marker (for example a completion menu);
+ CAPTURE-INPUT-P: true when the overlay owns key routing;
+ ON-ACCEPT: called with (ITEM INDEX) on Return;
+ ON-CANCEL: called with no arguments on dismissal;
+ ON-SELECTION: called with (ITEM INDEX) when selection changes;
+ KEY-HANDLER: optional (lambda (OVERLAY FRAME KEY)) returning :DEFAULT to run
  typeout's default handler, :PASS to continue normal dispatch, or :REDRAW/:EXIT;
+ COMPUTED-LAYOUT: most recently measured typeout-layout."
  (title "" :type string)
  (lines () :type list)
  (candidates () :type list)
  (selected nil)
  (offset 0 :type integer)
  (anchor :point :type keyword)
  (placement :auto :type keyword)
  (max-height nil)
  (source nil)
  (capture-input-p t)
  (on-accept nil)
  (on-cancel nil)
  (on-selection nil)
  (key-handler nil)
  (computed-layout nil))

(defun make-typeout-candidate (text &key label annotation id)
  "Create a selectable typeout candidate row for next-worker completion."
  (make-candidate :text (princ-to-string text)
                  :label (or label (princ-to-string text))
                  :annotation annotation :id id))

(defun typeout-items (typeout)
  "Return the rows currently rendered by TYPEOUT."
  (if (typeout-candidates typeout)
      (typeout-candidates typeout)
      (typeout-lines typeout)))

(defun typeout-item-label (item)
  (cond ((candidate-p item) (or (candidate-label item) (candidate-text item)))
        ((stringp item) item)
        (t (princ-to-string item))))

(defun typeout-candidate-row-text (item index total selected-p)
  (format nil "~A ~D/~D ~A~@[  ~A~]"
          (if selected-p ">" " ")
          (1+ index) total
          (typeout-item-label item)
          (and (candidate-p item) (candidate-annotation item))))

(defun typeout-row-text (typeout item index)
  (if (typeout-candidates typeout)
      (typeout-candidate-row-text item index
                                  (length (typeout-candidates typeout))
                                  (eql index (typeout-selected typeout)))
      (if (stringp item) item (princ-to-string item))))

(defun display-text-width (text)
  (let ((index 0) (column 0))
    (loop :while (< index (length text))
          :do (multiple-value-bind (end string width)
                  (term:next-cell nil text index column +tab-width+)
                (declare (ignore string))
                (setf index end)
                (incf column width)))
    column))

(defun typeout-content-width (typeout)
  (let ((width (display-text-width (typeout-title typeout)))
        (items (typeout-items typeout)))
    (loop :for item :in items
          :for index :from 0
          :do (setf width (max width
                               (display-text-width
                                (typeout-row-text typeout item index)))))
    width))

(defun layout-typeout-window (typeout frame cols rows
                              &key point-cursor prompt-cursor)
  "Measure TYPEOUT against the screen and update its viewport offset."
  (declare (ignore frame))
  (let* ((available (if (plusp rows) (max 0 (1- rows)) 0))
         (items (typeout-items typeout))
         (count (length items))
         (content-width (typeout-content-width typeout)))
    (if (or (<= cols 0) (zerop available) (zerop content-width))
        (let ((layout (make-typeout-layout
                       :x 0 :y 0 :width 0 :height 0
                       :placement (if (eq (typeout-placement typeout) :below)
                                      :below :above)
                       :offset 0 :visible-items () :visible-range (cons 0 0))))
          (setf (typeout-computed-layout typeout) layout)
          layout)
        (let* ((width (max 1 (min cols content-width)))
               (anchor (typeout-anchor typeout))
               (anchor-x (cond ((eq anchor :prompt)
                                (if prompt-cursor (first prompt-cursor) 0))
                               (t (if point-cursor (first point-cursor) 0))))
               (anchor-y (cond ((eq anchor :prompt)
                                (if prompt-cursor (second prompt-cursor) (1- rows)))
                               (t (if point-cursor (second point-cursor) 0))))
               (anchor-y (max 0 (min anchor-y available)))
               (anchor-y (if (eq anchor :prompt) available anchor-y))
               (space-above (min anchor-y available))
               (space-below (max 0 (- available (1+ anchor-y))))
               (default-max (max 3 (min 8 (ceiling available 2))))
               (max-height (max 1 (min available
                                      (or (and (typeout-max-height typeout)
                                               (plusp (typeout-max-height typeout))
                                               (typeout-max-height typeout))
                                          default-max))))
               (desired (max 1 (min max-height (1+ count))))
               (preferred (case (typeout-placement typeout)
                            (:above :above)
                            (:below :below)
                            (t (if (eq anchor :prompt)
                                   :above
                                   (if (>= space-below space-above)
                                       :below :above)))))
               (other (if (eq preferred :above) :below :above))
               (preferred-space (if (eq preferred :above)
                                    space-above space-below))
               (other-space (if (eq other :above) space-above space-below)))
          (multiple-value-bind (placement height)
              (cond ((>= preferred-space desired)
                     (values preferred desired))
                    ((>= other-space desired)
                     (values other desired))
                    ((>= preferred-space other-space)
                     (values preferred (min desired preferred-space)))
                    (t
                     (values other (min desired other-space))))
            (let* ((height (max 0 height))
                   ;; On a two-row screen neither side of a body cursor has a
                   ;; row; allow the popup to cover the anchor row rather than
                   ;; disappearing entirely.
                   (height (if (and (zerop height) (plusp available))
                               (min desired available)
                               height))
                   (placement (if (and (zerop height)
                                       (plusp available))
                                  preferred
                                  placement))
                   (y (if (eq placement :above)
                          (- anchor-y height)
                          (+ anchor-y 1)))
                   (y (max 0 (min y (max 0 (- available height)))))
                   (x (max 0 (min anchor-x (max 0 (- cols width)))))
                   (capacity (max 0 (1- height)))
                   (selected (typeout-selected typeout))
                   (offset (max 0 (typeout-offset typeout))))
              (when (and selected capacity (plusp count))
                (let ((selected (max 0 (min (1- count) selected))))
                  (when (< selected offset) (setf offset selected))
                  (when (>= selected (+ offset capacity))
                    (setf offset (max 0 (1+ (- selected capacity)))))))
              (setf offset (max 0 (min offset (max 0 (- count capacity)))))
              (setf (typeout-offset typeout) offset)
              (let* ((end (min count (+ offset capacity)))
                     (visible (loop :for item :in (nthcdr offset items)
                                    :repeat (- end offset)
                                    :collect item))
                     (selected-row (when (and (typeout-candidates typeout)
                                              selected
                                              (<= offset selected (1- end)))
                                     (+ 1 (- selected offset))))
                     (layout (make-typeout-layout
                              :x x :y y :width width :height height
                              :placement placement :offset offset
                              :visible-items visible :visible-range (cons offset end)
                              :selected-row selected-row)))
                (setf (typeout-computed-layout typeout) layout)
                layout)))))))

(defmethod overlay-layout ((overlay typeout-window) frame cols rows
                           &key point-cursor prompt-cursor)
  (layout-typeout-window overlay frame cols rows
                         :point-cursor point-cursor
                         :prompt-cursor prompt-cursor))

(defmethod overlay-draw ((overlay typeout-window) frame canvas layout)
  (declare (ignore frame))
  (let ((x (typeout-layout-x layout))
        (y (typeout-layout-y layout))
        (width (typeout-layout-width layout))
        (height (typeout-layout-height layout)))
    (when (and (plusp width) (plusp height))
      (canvas-write-row canvas y x width (typeout-title overlay) :inverse :pad t)
      (let ((index (car (typeout-layout-visible-range layout)))
            (row 1))
        (dolist (item (typeout-layout-visible-items layout))
          (when (< row height)
            (let ((selected-p (and (typeout-candidates overlay)
                                   (eql index (typeout-selected overlay)))))
              (canvas-write-row canvas (+ y row) x width
                                (typeout-row-text overlay item index)
                                (if selected-p :inverse :bold)
                                :pad t)))
          (incf index)
          (incf row))))))

(defun install-overlay (frame overlay)
  "Install OVERLAY as FRAME's active popup layer."
  (setf (frame-overlay frame) overlay
        (frame-overlay-layout frame) nil)
  overlay)

(defun remove-overlay (frame)
  "Remove FRAME's active overlay and clear its committed layout."
  (let ((overlay (frame-overlay frame)))
    (setf (frame-overlay frame) nil
          (frame-overlay-layout frame) nil)
    overlay))

(defun dismiss-typeout (frame)
  "Dismiss FRAME's overlay without invoking callbacks."
  (remove-overlay frame))

(defun split-typeout-lines (text)
  "Split TEXT on newlines without depending on an implementation extension.
Empty input has no lines; a trailing newline yields a final empty line."
  (if (zerop (length text))
      nil
      (loop :with lines = ()
            :with start = 0
            :for index :below (length text)
            :when (char= (char text index) #\Newline)
              :do (push (subseq text start index) lines)
                  (setf start (1+ index))
            :finally (push (subseq text start) lines)
                     (return (nreverse lines)))))

(defun normalize-typeout-lines (text)
  (cond ((stringp text)
         (split-typeout-lines text))
        ((listp text)
         (mapcar (lambda (line) (if (stringp line) line (princ-to-string line)))
                 text))
        (t (list (princ-to-string text)))))

(defun show-typeout (frame title text
                     &key (anchor :point) (placement :auto) max-height
                       on-accept on-cancel on-selection key-handler
                       (capture-input-p t))
  "Show arbitrary titled TEXT in a scrollable overlay popup over FRAME.
The underlying editor, mode line, prompt, point and viewport are unchanged.
ANCHOR is :POINT or :PROMPT; PLACEMENT is :AUTO, :ABOVE or :BELOW. Return the
installed TYPEOUT-WINDOW."
  (let ((overlay (make-typeout-window
                  :title (if (stringp title) title (princ-to-string title))
                  :lines (normalize-typeout-lines text)
                  :anchor anchor :placement placement
                  :max-height max-height
                  :on-accept on-accept :on-cancel on-cancel
                  :on-selection on-selection :key-handler key-handler
                  :capture-input-p capture-input-p)))
    (install-overlay frame overlay)
    overlay))

(defun show-typeout-candidates (frame title candidates
                                &key selected (anchor :point) (placement :auto)
                                  max-height source on-accept on-cancel
                                  on-selection key-handler
                                  (capture-input-p t))
  "Show selectable CANDIDATES in an overlay popup over FRAME.
CANDIDATES are strings or candidate rows made by MAKE-TYPEOUT-CANDIDATE.
Return the installed TYPEOUT-WINDOW."
  (let* ((items (copy-list candidates))
         (selection (when items (or selected 0)))
         (overlay (make-typeout-window
                   :title (if (stringp title) title (princ-to-string title))
                   :candidates items :selected selection
                   :anchor anchor :placement placement
                   :max-height max-height :source source
                   :on-accept on-accept :on-cancel on-cancel
                   :on-selection on-selection :key-handler key-handler
                   :capture-input-p capture-input-p)))
    (install-overlay frame overlay)
    overlay))

(defun typeout-selected-item (typeout)
  (let ((items (typeout-items typeout))
        (selected (typeout-selected typeout)))
    (and items selected (nth selected items))))

(defun typeout-select (typeout index)
  "Select candidate INDEX in TYPEOUT, invoking ON-SELECTION when it changes."
  (let* ((items (typeout-items typeout))
         (count (length items)))
    (if (zerop count)
        (setf (typeout-selected typeout) nil)
        (let* ((index (max 0 (min (1- count) index)))
               (old (typeout-selected typeout)))
          (setf (typeout-selected typeout) index)
          (when (and (not (eql old index))
                     (typeout-on-selection typeout))
            (funcall (typeout-on-selection typeout) (nth index items) index)))))
  typeout)

(defun typeout-scroll (typeout delta)
  "Scroll TYPEOUT's viewport by DELTA rows, clamped to available content."
  (let* ((items (typeout-items typeout))
         (count (length items))
         (layout (typeout-computed-layout typeout))
         (capacity (and layout (max 0 (1- (typeout-layout-height layout)))))
         (maximum (if capacity
                      (max 0 (- count capacity))
                      (max 0 (1- count))))
         (offset (max 0 (min maximum (+ (typeout-offset typeout) delta)))))
    (setf (typeout-offset typeout) offset))
  typeout)

(defun typeout-move-selection (typeout delta)
  "Move selectable selection by DELTA with wrap-around; scroll text lines."
  (let* ((candidates (typeout-candidates typeout))
         (count (length candidates)))
    (if (plusp count)
        (let* ((current (or (typeout-selected typeout) 0))
               (next (mod (+ current delta) count)))
          (typeout-select typeout next))
        (typeout-scroll typeout delta)))
  typeout)

(defun typeout-update-candidates (typeout candidates &key selected)
  "Replace TYPEOUT's selectable CANDIDATES without dismissing the overlay.
SELECTED defaults to index zero; the viewport offset resets to the top."
  (let ((items (copy-list candidates)))
    (setf (typeout-candidates typeout) items
          (typeout-lines typeout) ()
          (typeout-selected typeout) (when items (or selected 0))
          (typeout-offset typeout) 0)
    typeout))

(defun typeout-update-lines (typeout lines &key (offset 0))
  "Replace TYPEOUT's plain text LINES without dismissing the overlay."
  (setf (typeout-lines typeout) (normalize-typeout-lines lines)
        (typeout-candidates typeout) ()
        (typeout-selected typeout) nil
        (typeout-offset typeout) (max 0 offset))
  typeout)

(defun typeout-accept (frame)
  "Accept FRAME's typeout overlay selection or plain text popup."
  (let ((overlay (frame-overlay frame)))
    (if (not (typeout-window-p overlay))
        :redraw
        (let* ((items (typeout-items overlay))
               (index (or (typeout-selected overlay) 0))
               (item (and items (nth index items)))
               (result (when (typeout-on-accept overlay)
                         (funcall (typeout-on-accept overlay) item index))))
          (when (and (eq (frame-overlay frame) overlay)
                     (not (eq result :keep)))
            (remove-overlay frame))
          (cond ((member result '(:exit :pass)) result)
                (t :redraw))))))

(defun typeout-cancel (frame)
  "Cancel FRAME's typeout overlay and invoke its ON-CANCEL callback."
  (let ((overlay (frame-overlay frame)))
    (if (not (typeout-window-p overlay))
        :redraw
        (progn
          (when (eq (frame-overlay frame) overlay)
            (remove-overlay frame))
          (let ((result (when (typeout-on-cancel overlay)
                          (funcall (typeout-on-cancel overlay)))))
            (if (eq result :exit) :exit :redraw))))))

(defun typeout-scroll-page-size (overlay frame)
  (let ((layout (or (frame-overlay-layout frame)
                    (typeout-computed-layout overlay))))
    (if layout
        (max 1 (1- (typeout-layout-height layout)))
        5)))

(defmethod overlay-capture-input-p ((overlay typeout-window) frame)
  (declare (ignore frame))
  (typeout-capture-input-p overlay))

(defmethod overlay-handle-key ((overlay typeout-window) frame key)
  (when (typeout-key-handler overlay)
    (let ((result (funcall (typeout-key-handler overlay) overlay frame key)))
      (unless (eq result :default)
        (return-from overlay-handle-key
          (cond ((eq result :pass) :pass)
                ((eq result :exit) :exit)
                (t :redraw))))))
  (if (typeout-candidates overlay)
      (cond
        ((member key '(:escape (:control #\g)) :test #'equal)
         (typeout-cancel frame))
        ((member key (list :tab :down '(:control #\n) '(:meta #\n)
                           :page-down '(:control #\v))
                 :test #'equal)
         (typeout-move-selection overlay
                                 (if (member key '(:page-down (:control #\v))
                                             :test #'equal)
                                     (typeout-scroll-page-size overlay frame)
                                     1))
         :redraw)
        ((member key (list :backtab :up '(:control #\p) '(:meta #\p)
                           :page-up '(:meta #\v))
                 :test #'equal)
         (typeout-move-selection overlay
                                 (- (if (member key '(:page-up (:meta #\v))
                                                 :test #'equal)
                                        (typeout-scroll-page-size overlay frame)
                                        1)))
         :redraw)
        ((eq key :return)
         (typeout-accept frame))
        ((and (characterp key) (member key '(#\q #\Q)))
         (typeout-cancel frame))
        (t :pass))
      (cond
        ((member key '(:escape (:control #\g) :return) :test #'equal)
         (typeout-cancel frame))
        ((and (characterp key) (member key '(#\q #\Q)))
         (typeout-cancel frame))
        ((member key (list :down #\j '(:control #\n)) :test #'equal)
         (typeout-scroll overlay 1) :redraw)
        ((member key (list :up #\k '(:control #\p)) :test #'equal)
         (typeout-scroll overlay -1) :redraw)
        ((member key (list :page-down '(:control #\v)) :test #'equal)
         (typeout-scroll overlay (typeout-scroll-page-size overlay frame))
         :redraw)
        ((member key (list :page-up '(:meta #\v)) :test #'equal)
         (typeout-scroll overlay (- (typeout-scroll-page-size overlay frame)))
         :redraw)
        ((eq key :home)
         (setf (typeout-offset overlay) 0)
         :redraw)
        ((eq key :end)
         (let* ((items (typeout-items overlay))
                (count (length items))
                (layout (or (frame-overlay-layout frame)
                            (typeout-computed-layout overlay)))
                (capacity (if layout (max 0 (1- (typeout-layout-height layout)))
                              (max 0 (1- count)))))
           (setf (typeout-offset overlay) (max 0 (- count capacity)))
           :redraw))
        (t
         ;; A plain text popup is transient: dismiss it and let the unhandled
         ;; key continue to the editor in the same event.
         (typeout-cancel frame)
         :pass))))


;;; Frame composition and hit testing

(defun compose-terminal-frame (frame cols rows
                               &key lines cursor display-lines)
  "Compose the terminal frame as bounded widgets plus overlays.
Return (VALUES SPANS CURSOR OVERLAY-LAYOUT) without performing terminal I/O.
Base widgets are composited first and the overlay occludes its rectangle while
leaving the underlying editor cache untouched."
  (declare (type frame frame)
           (type (integer 0 *) cols rows))
  (when (or (zerop cols) (zerop rows))
    (return-from compose-terminal-frame (values nil nil nil)))
  (let* ((canvas (make-widget-canvas cols rows))
         (sizes (body-size frame cols rows))
         (body-height (cdr sizes))
         (window (current-window frame))
         (prompt (frame-prompt frame))
         (message (frame-message frame))
         (echo-text (or prompt message))
         (editor-widget (make-editor-window-widget
                         window :lines lines :cursor cursor
                         :display-lines display-lines))
         (editor-bounds (make-widget-bounds :width cols :height body-height))
         (editor-layout (widget-layout editor-widget frame editor-bounds))
         (show-mode-line (or (>= rows 3)
                             (and (= rows 2) (not prompt)
                                  (zerop (length echo-text)))))
         (echo-row (cond ((>= rows 2) (1- rows))
                         ((and (= rows 1) prompt) 0)
                         (t nil)))
         (minibuffer-layout nil)
         (base-cursor nil))
    (widget-draw editor-widget frame canvas editor-bounds editor-layout)
    (when show-mode-line
      (let* ((widget (make-mode-line-widget window))
             (bounds (make-widget-bounds :y body-height :width cols :height 1))
             (layout (widget-layout widget frame bounds)))
        (widget-draw widget frame canvas bounds layout)))
    (if prompt
        (let* ((mini-height (if (>= rows 3)
                                (max 1 (- rows body-height 1))
                                (max 1 (- rows body-height
                                          (if show-mode-line 1 0)))))
               (mini-y (+ body-height (if show-mode-line 1 0)))
               (widget (make-minibuffer-widget))
               (bounds (make-widget-bounds :y mini-y :width cols
                                           :height mini-height))
               (layout (widget-layout widget frame bounds)))
          (widget-draw widget frame canvas bounds layout)
          (setf minibuffer-layout layout
                base-cursor (minibuffer-layout-cursor layout)))
        (when echo-row
          (let* ((widget (make-echo-widget))
                 (bounds (make-widget-bounds :y echo-row :width cols :height 1))
                 (layout (widget-layout widget frame bounds)))
            (widget-draw widget frame canvas bounds layout))))
    (unless base-cursor
      (setf base-cursor (editor-layout-cursor editor-layout)))
    (let ((overlay (frame-overlay frame))
          (overlay-layout nil))
      (when overlay
        (setf overlay-layout
              (overlay-layout overlay frame cols rows
                              :point-cursor (editor-layout-cursor editor-layout)
                              :prompt-cursor (and minibuffer-layout
                                                  (minibuffer-layout-cursor minibuffer-layout))))
        (when overlay-layout
          (overlay-draw overlay frame canvas overlay-layout)))
      (when (and base-cursor overlay-layout
                 (overlay-layout-covers-p overlay-layout
                                          (first base-cursor) (second base-cursor)))
        (setf base-cursor nil))
      (setf (canvas-cursor canvas) base-cursor)
      (values (canvas-finalize-spans canvas) base-cursor overlay-layout))))

(defun hit-test (frame x y)
  "Return the window, source line and item offset at screen cell X,Y, or NIL.
Cells occluded by the active overlay are not hit-testable until dismissal."
  (declare (type frame frame)
           (type integer x y))
  (let ((overlay-layout (frame-overlay-layout frame)))
    (when (and overlay-layout
               (overlay-layout-covers-p overlay-layout x y))
      (return-from hit-test nil)))
  (let* ((window (current-window frame))
         (row    (and (<= 0 y) (nth y (window-lines window))))
         (map    (and row (physical-line-source-map row))))
    (when (and (<= 0 x) (< x (length map)))
      (values window (logical-line-source (physical-line-logical-line row))
              (car (aref map x))))))

;;;; widgets.lisp ends here
