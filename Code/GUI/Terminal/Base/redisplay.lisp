;;;; redisplay.lisp --- Single-window layout and frame presentation.

(in-package #:second-climacs-term-base)

(defun manual-viewport (window)
  (or (window-pending-viewport window)
      (make-viewport-request (window-top window) (window-left window) nil)))

(defun scroll-by-rows (window delta)
  "Move the viewport by DELTA physical rows without moving point."
  (declare (type window window)
           (type integer delta))
  (let* ((request (manual-viewport window))
         (view  (core:view window))
         (point (edit:point (core:site view)))
         (count (c:line-count (c:buffer point)))
         (cols  (term:terminal-size (frame-terminal (window-frame window)))))
    (flet ((project (number) (project-line view number cols)))
      (setf (window-pending-viewport window)
            (make-viewport-request
             (offset-row #'project count (viewport-request-top request) delta)
             (viewport-request-left request) nil)))))

(defun scroll-by-columns (window delta)
  "Move the viewport horizontally by DELTA columns without moving point."
  (declare (type window window)
           (type integer delta))
  (let ((request (manual-viewport window)))
    (setf (window-pending-viewport window)
          (make-viewport-request
           (viewport-request-top request)
           (max 0 (+ (viewport-request-left request) delta)) nil))))

(defun hit-test (frame x y)
  "Return the window, source line and item offset at screen cell X,Y, or NIL."
  (declare (type frame frame)
           (type integer x y))
  (let* ((window (current-window frame))
         (row    (and (<= 0 y) (nth y (window-lines window))))
         (map    (and row (physical-line-source-map row))))
    (when (and (<= 0 x) (< x (length map)))
      (values window (logical-line-source (physical-line-logical-line row))
              (car (aref map x))))))

(defun visual-position< (left right)
  (or (< (car left) (car right))
      (and (= (car left) (car right)) (< (cdr left) (cdr right)))))

(defun follow-top (project count top target height)
  (declare (type function project)
           (type (integer 0 *) count)
           (type (cons integer integer) top target)
           (type (integer 1 *) height))
  (cond ((not (visual-position< top target)) target)
        ((visual-position< (offset-row project count top (1- height)) target)
         (offset-row project count target (- 1 height)))
        (t top)))

(defun adjust-horizontal-left (left column width cols)
  "Keep the complete cursor cell visible when it fits in COLS.  A cell wider
than the viewport starts at the left edge; the presentation clamps its caret."
  (declare (type (integer 0 *) left column width cols))
  (cond ((> width cols) column)
        ((< column left) column)
        ((> (+ column width) (+ left cols)) (- (+ column width) cols))
        (t left)))

(defun layout-window (window view terminal cols height)
  (declare (type window window)
           (type terminal-view view)
           (type (integer 1 *) cols height))
  (let* ((point                   (edit:point (core:site view)))
         (buffer                  (c:buffer point))
         (buffer-time             (c:current-time buffer))
         (count                   (c:line-count buffer))
         (target                  (cons (c:line-number point) 0))
         (cache                   (make-hash-table))
         (request                 (window-pending-viewport window))
         (left                    (if request (viewport-request-left request)
                                      (window-left window)))
         (follow-p                (if request (viewport-request-follow-p request)
                                      (window-follow-p window)))
         (cursor                  nil)
         (same-source             (eq buffer (window-buffer window)))
         (old-rows                (and same-source (window-display-layout window)))
         (old-geometries          (window-geometries window))
         (geometries              (make-hash-table :test #'eql))
         (same-buffer             (and same-source
                                       (eql buffer-time (window-buffer-time window))))
         (*previous-projections*  (when (fundamental-terminal-view-p view)
                                    (previous-projections (window-lines window) same-buffer))))
    (labels ((project (number)
               (or (gethash number cache)
                   (setf (gethash number cache)
                         (or (and same-buffer *previous-projections*
                                  (gethash number *previous-projections*))
                             (project-line view number cols)))))
             (geometry (number line)
               (or (gethash number geometries)
                   (when (eq (logical-line-kind line) :text)
                     (let* ((content (logical-line-content line))
                            (old (and same-source (gethash number old-geometries)))
                            (layout (if (and old
                                             (same-line-content-p
                                              content (cell-layout-content old)))
                                        old
                                        (measure-projected-line terminal line))))
                       (setf (gethash number geometries) layout)))))
             (point-interval ()
               (multiple-value-bind (column cell-width)
                   (let ((line (project (car target))))
                     (if (eq (logical-line-kind line) :image)
                         (values 0 1)
                         (cell-layout-focus-interval
                          (geometry (car target) line) (c:index point))))
                 (values column cell-width)))
             (point-column ()
               (multiple-value-bind (column width)
                   (point-interval)
                 (declare (ignore width))
                 column)))
      (let ((top    (offset-row #'project count
                               (if request (viewport-request-top request)
                                   (window-top window)) 0))
            (column nil)
            (lines  ()))
        (when follow-p
          (multiple-value-bind (target-column width) (point-interval)
            (setf top    (follow-top #'project count top target height)
                  column target-column
                  left   (adjust-horizontal-left left target-column width cols))))
        (loop :for y :below height
              :for pos = top :then (offset-row #'project count pos 1 nil)
              :while pos
              :do (let* ((line (project (car pos)))
                         (layout (geometry (car pos) line)))
                    (when (equal pos target)
                      (let ((x (- (or column (point-column)) left)))
                        (when (<= 0 x (1- cols))
                          (setf cursor (list x y)))))
                    (push (layout-row terminal line (cdr pos) left cols y
                                      (and old-rows (car (gethash pos old-rows))) layout)
                          lines)))
        (values (nreverse lines) cursor top left buffer buffer-time
                geometries follow-p)))))

(defun menu-height (frame rows)
  (let ((menu (frame-completion-menu frame)))
    (if menu (min 7 (max 0 (- rows 3)) (length (completion-menu-candidates menu))) 0)))

(defun menu-row-text (menu item index)
  (format nil "~A ~D/~D ~A~@[  ~A~]" (if (= index (completion-menu-index menu)) ">" " ")
          (1+ index) (length (completion-menu-candidates menu))
          (or (candidate-label item) (candidate-text item)) (candidate-annotation item)))

(defun menu-spans (frame cols rows)
  (let* ((menu (frame-completion-menu frame)) (height (menu-height frame rows)))
    (when (plusp height)
      (let* ((index (completion-menu-index menu)) (start (* height (floor index height))))
        (loop for item in (nthcdr start (completion-menu-candidates menu)) for i from start
              for row from (- rows height 1) below (1- rows)
              append (text-spans (frame-terminal frame) (menu-row-text menu item i)
                                 0 cols row (if (= index i) :inverse :normal)))))))

(defun body-size (frame cols rows)
  (declare (type frame frame)
           (type (integer 0 *) cols rows))
  (cons cols (cond ((>= rows 3) (- rows 2 (menu-height frame rows)))
                   ((and (= rows 1) (frame-prompt frame)) 0)
                   (t (min rows 1)))))

;; Keep the dimensions used by the core update chain and PRESENT identical.
(defvar *body-size* nil)
(defvar *decoration-lines* :all
  "Candidate rows for viewport-bounded decoration providers during redisplay.")

(defmethod core:update-window-from-view ((window window) (view terminal-view))
  "Return candidate rows, cursor and viewport. Only REDISPLAY publishes them."
  (let* ((frame    (window-frame window))
         (terminal (frame-terminal frame))
         (size     (or *body-size*
                       (multiple-value-bind (cols rows) (term:terminal-size terminal)
                         (body-size frame cols rows)))))
    (if (and (plusp (car size)) (plusp (cdr size)))
        (layout-window window view terminal (car size) (cdr size))
        (values () nil (window-top window) (window-left window)))))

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

(defun same-line-layout-p (lines cached)
  (and (= (length lines) (length cached))
       (every #'eq lines cached)))

(defun present-frame (frame cols rows lines cursor &optional display-lines)
  (declare (type frame frame)
           (type (integer 0 *) cols rows)
           (type list lines)
           (type (or null cons) cursor))
  (let* ((terminal (frame-terminal frame))
         (prompt   (frame-prompt frame))
         (menu     (frame-completion-menu frame))
         (echo     (if (and menu (zerop (menu-height frame rows)))
                       (format nil "~A ~A" (or prompt "")
                               (menu-row-text menu (nth (completion-menu-index menu)
                                                        (completion-menu-candidates menu))
                                              (completion-menu-index menu)))
                       (or prompt (frame-message frame))))
         (body     (if display-lines
                       (loop :for row :in display-lines
                             :append (display-row-spans row))
                       (loop :for row :in lines
                             :append (physical-line-spans row))))
         (status   (when (or (>= rows 3) (and (= rows 2) (not prompt) (zerop (length echo))))
                     (text-spans terminal (status-text frame (current-window frame))
                                 0 cols (cdr *body-size*) :inverse)))
         (message  (when (or prompt (> rows 1))
                     (text-spans terminal echo 0 cols (1- rows) :normal))))
    (when prompt
      (setf cursor (list (min (1- cols) (or (frame-prompt-cursor frame)
                                            (text-column terminal prompt (length prompt))))
                         (1- rows))))
    (term:present terminal cols rows (append body status (menu-spans frame cols rows) message) cursor (cdr *body-size*))))

(defun redisplay (frame)
  "Submit at most one frame. A stale size is retried by the next resize event."
  (declare (type frame frame))
  (let ((window (current-window frame)))
    (multiple-value-bind (cols rows) (term:terminal-size (frame-terminal frame))
      (when (or (zerop cols) (zerop rows))
        (return-from redisplay nil))
      (when (frame-prompt-state frame)
        (refresh-prompt frame cols))
      (let ((*body-size* (body-size frame cols rows)))
        (multiple-value-bind (lines cursor top left buffer buffer-time geometries follow-p)
            (core:update-window frame window)
          (let* ((terminal (frame-terminal frame))
                 (view (core:view window))
                 (*decoration-lines* lines)
                 (decorations (append (editor-decorations view lines)
                                      (view-decorations view)))
                 (capabilities (term:terminal-capabilities terminal))
                 (generation *style-generation*)
                 (same-styles (and (eq buffer (window-buffer window))
                                   (eql generation (window-display-generation window))
                                   (equalp decorations (window-display-decorations window))))
                 (snapshot (if same-styles (window-display-decorations window)
                               (snapshot-decorations decorations)))
                 (prepared (if same-styles (window-display-prepared window)
                               (prepare-decorations snapshot)))
                 (previous (and same-styles
                                (eq capabilities (window-display-capabilities window))
                                (window-display-layout window))))
            (multiple-value-bind (display-lines display-layout)
                (if (and previous (same-line-layout-p lines (window-lines window)))
                    (values (window-display-lines window) previous)
                    (compose-frame lines prepared capabilities previous))
              (let ((result (present-frame frame cols rows lines cursor display-lines)))
                (ecase result
                  (:ok
                   ;; A prompt-only frame has no body; keep its scroll request pending.
                   (when geometries
                     (publish-window-follow follow-p window)
                     (setf (window-pending-viewport window) nil
                           (window-geometries window) geometries))
                   (setf (window-lines window) lines
                         (window-top window)   top
                         (window-left window)  left
                         (window-buffer window) buffer
                         (window-buffer-time window) buffer-time
                         (window-display-lines window) display-lines
                         (window-display-layout window) display-layout
                         (window-display-prepared window) prepared
                         (window-display-decorations window) snapshot
                         (window-display-capabilities window) capabilities
                         (window-display-generation window) generation))
                  (:resized nil))
                result))))))))
