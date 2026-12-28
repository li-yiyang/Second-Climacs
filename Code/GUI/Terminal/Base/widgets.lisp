;;;; widgets.lisp --- Climacs widgets, overlays and frame composition.

(in-package #:second-climacs-term-base)

(declaim (ftype (function (t t) t) prompt-candidates))

;;; Editor window widget

(defstruct (editor-widget-layout (:conc-name editor-layout-))
  lines display-lines cursor)

(defun first-n (list count)
  (loop :for item :in list :repeat count :collect item))

(defun layout-editor-window (bounds lines display-lines relative-cursor)
  (let* ((height (term:widget-bounds-height bounds))
         (width (term:widget-bounds-width bounds))
         (lines (first-n lines height))
         (display-lines (first-n display-lines height))
         (cursor (when (and relative-cursor
                            (<= 0 (first relative-cursor) (1- width))
                            (<= 0 (second relative-cursor) (1- height)))
                   (list (+ (term:widget-bounds-x bounds) (first relative-cursor))
                         (+ (term:widget-bounds-y bounds) (second relative-cursor))))))
    (make-editor-widget-layout :lines lines
                               :display-lines display-lines :cursor cursor)))

(defun draw-editor-layout (canvas bounds layout)
  (let ((left (term:widget-bounds-x bounds))
        (top (term:widget-bounds-y bounds))
        (width (term:widget-bounds-width bounds))
        (height (term:widget-bounds-height bounds)))
    (dolist (row (editor-layout-display-lines layout))
      (dolist (span (display-row-spans row))
        (destructuring-bind (x y text style) span
          (when (and (< y height) (< x width))
            (term:canvas-draw-span canvas (+ left x) (+ top y) text style
                              :max-width (min (- width x)
                                              (- (term:canvas-width canvas)
                                                 (+ left x))))))))
    (unless (editor-layout-display-lines layout)
      (dolist (line (editor-layout-lines layout))
        (dolist (span (physical-line-spans line))
          (destructuring-bind (x y text style) span
            (when (and (< y height) (< x width))
              (term:canvas-draw-span canvas (+ left x) (+ top y) text style
                                :max-width (min (- width x)
                                                (- (term:canvas-width canvas)
                                                   (+ left x)))))))))))

(defmethod term:widget-layout ((widget window) frame bounds)
  "Layout WINDOW itself as the editor widget from its staged render rows."
  (declare (ignore frame))
  (layout-editor-window bounds
                        (or (window-render-lines widget)
                            (window-lines widget))
                        (or (window-render-display-lines widget)
                            (window-display-lines widget))
                        (window-render-cursor widget)))

(defmethod term:widget-draw ((widget window) frame canvas bounds layout)
  (declare (ignore widget frame))
  (draw-editor-layout canvas bounds layout))

;;; Mode line widget

(defstruct (mode-line-layout (:conc-name mode-line-layout-))
  text)

(defclass mode-line (term:widget)
  ((window :initarg :window :initform nil :accessor mode-line-window))
  (:documentation "Bounded mode/status line widget for one editor window."))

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

(defmethod term:widget-layout ((widget mode-line) frame bounds)
  (declare (ignore bounds))
  (make-mode-line-layout
   :text (status-text frame (or (mode-line-window widget)
                                (current-window frame)))))

(defmethod term:widget-draw ((widget mode-line) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((text (mode-line-layout-text layout)))
    (when (and (plusp (term:widget-bounds-width bounds))
               (plusp (term:widget-bounds-height bounds)))
      (term:canvas-write-row canvas (term:widget-bounds-y bounds)
                        (term:widget-bounds-x bounds)
                        (term:widget-bounds-width bounds)
                        text :inverse :pad nil))))

;;; Echo area widget

(defstruct (echo-layout (:conc-name echo-layout-))
  text)

(defclass echo-area (term:widget)
  ((frame :initarg :frame :initform nil :reader echo-area-frame))
  (:documentation "Bounded echo-area widget showing FRAME's message."))

(defmethod term:widget-layout ((widget echo-area) frame bounds)
  (declare (ignore bounds))
  (make-echo-layout :text (frame-message (or (echo-area-frame widget) frame))))

(defmethod term:widget-draw ((widget echo-area) frame canvas bounds layout)
  (declare (ignore widget frame))
  (let ((text (echo-layout-text layout)))
    (when (and (plusp (length text))
               (plusp (term:widget-bounds-width bounds))
               (plusp (term:widget-bounds-height bounds)))
      (term:canvas-write-row canvas (term:widget-bounds-y bounds)
                        (term:widget-bounds-x bounds)
                        (term:widget-bounds-width bounds)
                        text :normal :pad nil))))

;;; Minibuffer widget

(defstruct (minibuffer-layout (:conc-name minibuffer-layout-))
  text cursor candidates)

(defclass minibuffer (term:widget)
  ((frame :initarg :frame :initform nil :reader minibuffer-frame))
  (:documentation "Bounded minibuffer widget showing FRAME's active prompt."))

(defvar *minibuffer-candidate-cache* nil
  "One-entry (FRAME . (CANDIDATES)) cache bound by REDISPLAY so completion
candidates are computed once per frame per redisplay.")

(defun compute-frame-minibuffer-candidates (frame)
  "Derive the candidate items currently shown in FRAME's minibuffer."
  (let ((state (frame-prompt-state frame))
        (menu (frame-completion-menu frame)))
    (cond ((null state) nil)
          ((not (eq (prompt-state-kind state) :string)) nil)
          (menu (completion-menu-candidates menu))
          ((null (prompt-state-completion state)) nil)
          (t (prompt-candidates frame state)))))

(defun frame-minibuffer-candidates (frame)
  "Return the candidate items currently shown in FRAME's minibuffer.
When the prompt completion menu is active its captured candidates are used;
otherwise candidates are derived live from the prompt completion provider.
The provider runs at most once per redisplay through
*MINIBUFFER-CANDIDATE-CACHE*."
  (if (and *minibuffer-candidate-cache*
           (eq (car *minibuffer-candidate-cache*) frame)
           (cdr *minibuffer-candidate-cache*))
      (car (cdr *minibuffer-candidate-cache*))
      (let ((candidates (compute-frame-minibuffer-candidates frame)))
        (when (and *minibuffer-candidate-cache*
                   (eq (car *minibuffer-candidate-cache*) frame))
          (setf (cdr *minibuffer-candidate-cache*) (list candidates)))
        candidates)))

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

(defmethod term:widget-layout ((widget minibuffer) frame bounds)
  (let* ((frame (or (minibuffer-frame widget) frame))
         (prompt (frame-prompt frame))
         (text (or prompt ""))
         (width (term:widget-bounds-width bounds))
         (height (term:widget-bounds-height bounds))
         (cursor (when (and prompt (plusp width) (plusp height))
                   (list (+ (term:widget-bounds-x bounds)
                            (max 0 (min (1- width)
                                        (or (frame-prompt-cursor frame) 0))))
                         (term:widget-bounds-y bounds))))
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
    (make-minibuffer-layout :text text :cursor cursor
                            :candidates visible)))

(defmethod term:widget-draw ((widget minibuffer) frame canvas bounds layout)
  (let* ((frame (or (minibuffer-frame widget) frame))
         (text (minibuffer-layout-text layout))
         (candidates (minibuffer-layout-candidates layout))
         (menu (frame-completion-menu frame)))
    (when (and (plusp (length text))
               (plusp (term:widget-bounds-width bounds))
               (plusp (term:widget-bounds-height bounds)))
      (term:canvas-write-row canvas (term:widget-bounds-y bounds)
                        (term:widget-bounds-x bounds)
                        (term:widget-bounds-width bounds)
                        text :normal :pad nil))
    (loop :for (item . index) :in candidates
          :for row :from 1
          :while (< row (term:widget-bounds-height bounds))
          :do (let ((selected-p (and menu
                                    (completion-menu-selected menu)
                                    (eql index (completion-menu-index menu)))))
                (term:canvas-write-row canvas
                                  (+ (term:widget-bounds-y bounds) row)
                                  (term:widget-bounds-x bounds)
                                  (term:widget-bounds-width bounds)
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
  (visible-range (cons 0 0)))

(defmethod overlay-layout-bounds ((layout typeout-layout))
  (values (typeout-layout-x layout) (typeout-layout-y layout)
          (typeout-layout-width layout) (typeout-layout-height layout)))

(defun overlay-layout-covers-p (layout x y)
  "Return true when screen cell X,Y lies inside LAYOUT's occluding rectangle."
  (multiple-value-bind (left top width height) (overlay-layout-bounds layout)
    (and (plusp width) (plusp height)
         (<= left x) (< x (+ left width))
         (<= top y) (< y (+ top height)))))

(defclass typeout-window (term:widget)
  ((title :initarg :title :initform "" :type string :accessor typeout-title)
   (lines :initarg :lines :initform () :type list :accessor typeout-lines)
   (candidates :initarg :candidates :initform () :type list
               :accessor typeout-candidates)
   (selected :initarg :selected :initform nil :accessor typeout-selected)
   (offset :initarg :offset :initform 0 :type integer :accessor typeout-offset)
   (anchor :initarg :anchor :initform :point :type keyword
           :accessor typeout-anchor)
   (placement :initarg :placement :initform :auto :type keyword
              :accessor typeout-placement)
   (max-height :initarg :max-height :initform nil :accessor typeout-max-height)
   (source :initarg :source :initform nil :accessor typeout-source)
   (capture-input-p :initarg :capture-input-p :initform t
                    :accessor typeout-capture-input-p)
   (on-accept :initarg :on-accept :initform nil :accessor typeout-on-accept)
   (on-cancel :initarg :on-cancel :initform nil :accessor typeout-on-cancel)
   (on-selection :initarg :on-selection :initform nil
                 :accessor typeout-on-selection)
   (key-handler :initarg :key-handler :initform nil
                :accessor typeout-key-handler)
   (computed-layout :initarg :computed-layout :initform nil
                    :accessor typeout-computed-layout))
  (:documentation
   "Reusable overlay popup widget for titled text or selectable candidate rows.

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
+ COMPUTED-LAYOUT: most recently measured typeout-layout."))

(defun typeout-window-p (object)
  (typep object 'typeout-window))

(defun make-typeout-window (&key (title "") lines candidates (selected nil)
                              (offset 0) (anchor :point) (placement :auto)
                              max-height source (capture-input-p t)
                              on-accept on-cancel on-selection key-handler)
  (make-instance 'typeout-window
                 :title title :lines lines :candidates candidates
                 :selected selected :offset offset :anchor anchor
                 :placement placement :max-height max-height :source source
                 :capture-input-p capture-input-p
                 :on-accept on-accept :on-cancel on-cancel
                 :on-selection on-selection :key-handler key-handler))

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
  "Return the display column count of TEXT; delegates to CELL-LAYOUT."
  (cell-layout-column (measure-cell-layout nil text) (length text)))

(defun typeout-content-width (typeout max-width)
  "Return the content width of TYPEOUT, stopping once MAX-WIDTH is reached.
Only MIN of the result and the screen width is used, so a saturated result is
indistinguishable from the exact maximum."
  (let ((width (display-text-width (typeout-title typeout)))
        (items (typeout-items typeout)))
    (loop :for item :in items
          :for index :from 0
          :while (< width max-width)
          :do (setf width (max width
                               (display-text-width
                                (typeout-row-text typeout item index)))))
    width))

(defun layout-typeout-window (typeout cols rows
                              &key point-cursor prompt-cursor)
  "Measure TYPEOUT against the screen and update its viewport offset."
  (let* ((available (if (plusp rows) (max 0 (1- rows)) 0))
         (items (typeout-items typeout))
         (count (length items))
         (content-width (typeout-content-width typeout cols)))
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
                     (layout (make-typeout-layout
                              :x x :y y :width width :height height
                              :placement placement :offset offset
                              :visible-items visible :visible-range (cons offset end))))
                (setf (typeout-computed-layout typeout) layout)
                layout)))))))

(defun draw-typeout-window (overlay canvas layout)
  (let ((x (typeout-layout-x layout))
        (y (typeout-layout-y layout))
        (width (typeout-layout-width layout))
        (height (typeout-layout-height layout)))
    (when (and (plusp width) (plusp height))
      (term:canvas-write-row canvas y x width (typeout-title overlay) :inverse :pad t)
      (let ((index (car (typeout-layout-visible-range layout)))
            (row 1))
        (dolist (item (typeout-layout-visible-items layout))
          (when (< row height)
            (let ((selected-p (and (typeout-candidates overlay)
                                   (eql index (typeout-selected overlay)))))
              (term:canvas-write-row canvas (+ y row) x width
                                (typeout-row-text overlay item index)
                                (if selected-p :inverse :bold)
                                :pad t)))
          (incf index)
          (incf row))))))

(defmethod term:widget-layout ((widget typeout-window) frame bounds)
  "Layout the popup widget over FRAME using FRAME's staged anchor cursors."
  (layout-typeout-window widget
                         (term:widget-bounds-width bounds)
                         (term:widget-bounds-height bounds)
                         :point-cursor (frame-layout-point-cursor frame)
                         :prompt-cursor (frame-layout-prompt-cursor frame)))

(defmethod term:widget-draw ((widget typeout-window) frame canvas bounds layout)
  (declare (ignore frame bounds))
  (draw-typeout-window widget canvas layout))

(defun install-overlay (frame overlay)
  "Install OVERLAY as FRAME's active popup layer."
  (setf (frame-overlay frame) overlay
        (frame-overlay-layout frame) nil)
  (when (typeout-window-p overlay)
    ;; A reinstalled overlay must not lay out or scroll from a cached layout.
    (setf (typeout-computed-layout overlay) nil))
  overlay)

(defun remove-overlay (frame)
  "Remove FRAME's active overlay and clear its committed layout."
  (let ((overlay (frame-overlay frame)))
    (when (typeout-window-p overlay)
      (setf (typeout-computed-layout overlay) nil))
    (setf (frame-overlay frame) nil
          (frame-overlay-layout frame) nil)
    overlay))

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
CANDIDATES are strings or candidate rows.  Return the installed
TYPEOUT-WINDOW."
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
          (typeout-offset typeout) 0
          (typeout-computed-layout typeout) nil)
    typeout))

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

(defstruct (frame-layout (:conc-name frame-layout-))
  "Measured child layouts for one composed terminal frame."
  bounds
  editor-bounds editor-layout
  mode-line-bounds mode-line-layout
  minibuffer-bounds minibuffer-layout
  echo-bounds echo-layout
  overlay-layout
  cursor)

(defmethod term:widget-layout ((widget frame) context bounds)
  "Compose FRAME's child widgets into BOUNDS without painting."
  (declare (ignore context))
  (let* ((cols (term:widget-bounds-width bounds))
         (rows (term:widget-bounds-height bounds)))
    (if (or (zerop cols) (zerop rows))
        (make-frame-layout :bounds bounds)
        (let* ((window (current-window widget))
               ;; REDISPLAY binds *BODY-SIZE* for the current geometry.
               (sizes (or *body-size* (body-size widget cols rows)))
               (body-height (cdr sizes))
               (prompt (frame-prompt widget))
               (message (frame-message widget))
               (echo-text (or prompt message))
               (editor-bounds (term:make-widget-bounds :width cols :height body-height))
               (editor-layout (term:widget-layout window widget editor-bounds))
               (show-mode-line (or (>= rows 3)
                                   (and (= rows 2) (not prompt)
                                        (zerop (length echo-text)))))
               (mode-line-bounds (when show-mode-line
                                   (term:make-widget-bounds :y body-height
                                                       :width cols :height 1)))
               (mode-line-layout (when mode-line-bounds
                                   (term:widget-layout (frame-mode-line widget)
                                                  widget mode-line-bounds)))
               (echo-row (cond ((>= rows 2) (1- rows))
                               ((and (= rows 1) prompt) 0)
                               (t nil)))
               (minibuffer-bounds nil)
               (minibuffer-layout nil)
               (echo-bounds nil)
               (echo-layout nil)
               (base-cursor nil))
          ;; MINI-HEIGHT follows from the body height computed by BODY-SIZE:
          ;; the body is allocated first, then the mode line (when shown) and
          ;; the minibuffer take the remaining rows.
          (if prompt
              (let* ((mini-height (max 1 (- rows body-height
                                          (if show-mode-line 1 0))))
                     (mini-y (+ body-height (if show-mode-line 1 0))))
                (setf minibuffer-bounds (term:make-widget-bounds :y mini-y :width cols
                                                            :height mini-height)
                      minibuffer-layout
                      (term:widget-layout (frame-minibuffer widget) widget
                                     minibuffer-bounds)
                      base-cursor (minibuffer-layout-cursor minibuffer-layout)))
              (when echo-row
                (setf echo-bounds (term:make-widget-bounds :y echo-row
                                                      :width cols :height 1)
                      echo-layout (term:widget-layout (frame-echo-area widget)
                                                 widget echo-bounds))))
          (unless base-cursor
            (setf base-cursor (editor-layout-cursor editor-layout)))
          ;; Anchored overlay widgets read the committed screen cursors.
          (setf (frame-layout-point-cursor widget)
                (editor-layout-cursor editor-layout)
                (frame-layout-prompt-cursor widget)
                (and minibuffer-layout
                     (minibuffer-layout-cursor minibuffer-layout)))
          (let* ((overlay (frame-overlay widget))
                 (overlay-layout
                   (when overlay
                     (term:widget-layout overlay widget bounds))))
            (when (and base-cursor overlay-layout
                       (overlay-layout-covers-p overlay-layout
                                                (first base-cursor)
                                                (second base-cursor)))
              (setf base-cursor nil))
            (make-frame-layout
             :bounds bounds
             :editor-bounds editor-bounds :editor-layout editor-layout
             :mode-line-bounds mode-line-bounds :mode-line-layout mode-line-layout
             :minibuffer-bounds minibuffer-bounds
             :minibuffer-layout minibuffer-layout
             :echo-bounds echo-bounds :echo-layout echo-layout
             :overlay-layout overlay-layout
             :cursor base-cursor))))))

(defmethod term:widget-draw ((widget frame) context canvas bounds layout)
  "Paint FRAME's composed child widgets and overlay into CANVAS."
  (declare (ignore context bounds))
  (let ((window (current-window widget)))
    (when (frame-layout-editor-layout layout)
      (term:widget-draw window widget canvas
                   (frame-layout-editor-bounds layout)
                   (frame-layout-editor-layout layout)))
    (when (frame-layout-mode-line-layout layout)
      (term:widget-draw (frame-mode-line widget) widget canvas
                   (frame-layout-mode-line-bounds layout)
                   (frame-layout-mode-line-layout layout)))
    (when (frame-layout-minibuffer-layout layout)
      (term:widget-draw (frame-minibuffer widget) widget canvas
                   (frame-layout-minibuffer-bounds layout)
                   (frame-layout-minibuffer-layout layout)))
    (when (frame-layout-echo-layout layout)
      (term:widget-draw (frame-echo-area widget) widget canvas
                   (frame-layout-echo-bounds layout)
                   (frame-layout-echo-layout layout)))
    (let ((overlay (frame-overlay widget))
          (overlay-layout (frame-layout-overlay-layout layout)))
      (when (and overlay overlay-layout)
        (term:widget-draw overlay widget canvas
                          (frame-layout-bounds layout)
                          overlay-layout)))))

(defun compose-terminal-frame (frame cols rows
                               &key lines cursor display-lines)
  "Compose the terminal frame widget composition into terminal spans.
Return (VALUES SPANS CURSOR OVERLAY-LAYOUT) without performing terminal I/O.
The frame is the root widget: editor window, mode line, minibuffer, echo area
and overlay are composed in child bounds, with the overlay occluding its
rectangle while leaving the underlying editor cache untouched."
  (declare (type frame frame)
           (type (integer 0 *) cols rows))
  (when (or (zerop cols) (zerop rows))
    (return-from compose-terminal-frame (values nil nil nil)))
  (ensure-frame-widgets frame)
  (let ((window (current-window frame)))
    (setf (window-render-lines window) lines
          (window-render-cursor window) cursor
          (window-render-display-lines window) display-lines))
  (let* ((canvas (term:make-widget-canvas cols rows))
         (bounds (term:make-widget-bounds :width cols :height rows))
         (layout (term:widget-layout frame frame bounds)))
    (term:widget-draw frame frame canvas bounds layout)
    (let ((final-cursor (frame-layout-cursor layout)))
      (setf (term:canvas-cursor canvas) final-cursor)
      (values (term:canvas-finalize-spans canvas)
              final-cursor
              (frame-layout-overlay-layout layout)))))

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
