;;;; view.lisp --- A single editing window attached to a Climacs view.

(in-package #:second-climacs-term-base)

(defclass terminal-view (core:view)
  ((%decorations :initarg :decorations :initform nil)
   (%minor-modes :initform nil :accessor view-minor-modes)
   (%command-table :initform nil :accessor %view-command-table)
   ;; Content fingerprint of the file at load/save; NIL means the file was absent.
   (%disk-version :initform nil :accessor view-disk-version)
   (%buffer-name :initform nil :accessor view-buffer-name)
   (%clean-time :initform 0 :accessor view-clean-time)
   (%fill-column :initform 72 :accessor view-fill-column)
   (%saved-viewport :initform nil :accessor view-saved-viewport)))

(defclass result-view (terminal-view)
  ((resume :initform nil :accessor result-resume)
   (rows :initarg :rows :reader result-rows)
   (origin :initarg :origin :reader result-origin)
   (producer :initarg :producer :reader result-producer)
   (visit :initarg :visit :reader result-visitor)))

(defmethod core:view-name ((view result-view)) "Results · read-only")

(defun view-buffer (view)
  (c:buffer (edit:point (core:site view))))

(defun view-filepath (view)
  "Return VIEW's buffer file pathname; the buffer is the single authority."
  (core:buffer-file-pathname (view-buffer view)))

(defun (setf view-filepath) (value view)
  (setf (core:buffer-file-pathname (view-buffer view)) value))

(defun default-file-directory ()
  "Return the fallback directory for relative paths without a file buffer."
  (uiop:ensure-directory-pathname *default-pathname-defaults*))

(defun view-file-directory (view)
  "Return the directory of VIEW's file, or the default directory without one."
  (let ((pathname (view-filepath view)))
    (if (null pathname)
        (default-file-directory)
        (let* ((pathname (etypecase pathname
                           (pathname pathname)
                           (string (pathname pathname))))
               (absolute (if (uiop:absolute-pathname-p pathname)
                             pathname
                             (merge-pathnames pathname (default-file-directory)))))
          (uiop:ensure-directory-pathname
           (uiop:pathname-directory-pathname absolute))))))

(defun view-display-name (view)
  (if (view-filepath view)
      (file-namestring (view-filepath view))
      (or (view-buffer-name view) "<unnamed>")))

(defun view-modified-p (view)
  "A mode switch or cursor motion is not an edit. Each buffer has one view."
  (not (eql (view-clean-time view) (c:current-time (view-buffer view)))))

(defun (setf view-modified-p) (value view)
  (setf (view-clean-time view) (unless value (c:current-time (view-buffer view))))
  value)

(defvar *terminal-view-classes* (make-hash-table :test #'equal))

(defun register-terminal-view-class (extension class)
  "Associate EXTENSION with a terminal view class, independently of CLIM."
  (unless (subtypep class 'terminal-view)
    (error "Not a terminal view class: ~S" class))
  (setf (gethash (string-downcase extension) *terminal-view-classes*) class))

(defun terminal-view-class-for-pathname (path)
  (let ((type (and path (pathname-type path))))
    (or (and (stringp type) (gethash (string-downcase type) *terminal-view-classes*))
        'terminal-view)))

(defgeneric make-view-analyzer (class buffer)
  (:method (class buffer)
    (make-instance 'core:null-analyzer :buffer buffer)))

(defun make-view-for-path (buffer path)
  (let* ((class (terminal-view-class-for-pathname path))
         (view (make-instance class :analyzer (make-view-analyzer class buffer))))
    (setf (view-modified-p view) nil)
    view))

(defmethod core:view-name ((view terminal-view))
  "Fundamental")

(defgeneric major-mode (view)
  (:method ((view terminal-view)) :fundamental))

(defun view-modes (view)
  "Major mode followed by enabled minor modes, highest priority first."
  (cons (major-mode view) (view-minor-modes view)))

(defmethod core:update-view-from-analyzer ((view terminal-view)
                                           (buffer core:standard-buffer))
  ;; The null analyzer forwards to the buffer. Plain text needs no view cache.
  nil)

;; Body (COLS . HEIGHT) computed once per REDISPLAY for update and composition.
(defvar *body-size* nil)

(defclass frame (core:application term:widget)
  ((%terminal   :initarg :terminal :accessor frame-terminal)
   (%suspended-view :initform nil :accessor frame-suspended-view)
   (%window     :reader current-window)
   (%prefix-keys :initform nil :accessor frame-prefix-keys)
   (%prefix     :initform () :type (or null hash-table) :accessor frame-prefix)
   (%prompt     :initform nil :type (or null string))
   (%lisp-report :initform nil :accessor frame-lisp-report)
   (%prompt-history :initform (make-hash-table :test #'equal) :reader frame-prompt-history)
   (%completion-menu :initform nil :accessor frame-completion-menu)
   (%prompt-state :initform nil :accessor frame-prompt-state)
   (%prompt-cursor :initform nil :type (or null (integer 0 *)) :accessor frame-prompt-cursor)
   (%overlay :initform nil :accessor frame-overlay)
   (%overlay-layout :initform nil :accessor frame-overlay-layout)
   (%key-handler :initform nil :type (or null function) :accessor frame-key-handler)
   (%message    :initform "C-x C-c to exit" :type string :accessor frame-message)
   ;; Composed child widgets owned by this frame.
   (%minibuffer :initform nil :accessor frame-minibuffer)
   (%echo-area  :initform nil :accessor frame-echo-area)
   (%mode-line  :initform nil :accessor frame-mode-line)
   ;; Screen cursors staged by the frame layout for anchored overlays.
   (%layout-point-cursor  :initform nil :accessor frame-layout-point-cursor)
   (%layout-prompt-cursor :initform nil :accessor frame-layout-prompt-cursor)))

(defun frame-prompt (frame)
  (slot-value frame '%prompt))

(defun (setf frame-prompt) (value frame)
  (setf (frame-completion-menu frame) nil
        (frame-prompt-state frame) nil
        (frame-prompt-cursor frame) nil
        (frame-overlay frame) nil
        (frame-overlay-layout frame) nil
        (slot-value frame '%prompt) value))

(defun set-rendered-prompt (frame text cursor)
  (setf (frame-prompt-cursor frame) cursor
        (slot-value frame '%prompt) text))

(defun clear-prompt (frame)
  (setf (frame-prompt frame) nil))

(defstruct (viewport-request (:constructor make-viewport-request (top left follow-p)))
  "Stage a viewport change until presentation succeeds. All slots are required.

Slot Values:
+ TOP: zero-based (source line . physical subrow) at the viewport top;
+ LEFT: absolute column at viewport column zero;
+ FOLLOW-P: true to follow point, NIL for a manual scroll."
  top left follow-p)

(defclass window (term:widget)
  ((%frame    :initarg :frame :type frame :reader window-frame)
   (%view     :initform nil :reader core:view)
   (%top      :initform (cons 0 0) :type (cons integer integer) :accessor window-top)
   (%left     :initform 0 :type (integer 0 *) :accessor window-left)
   (%lines    :initform () :type list :accessor window-lines)
   (%follow-p :initform t :type boolean :reader window-follow-p :writer publish-window-follow)
   (%pending-viewport :initform nil :accessor window-pending-viewport)
   (%geometries :initform (make-hash-table :test #'eql)
                :type hash-table :accessor window-geometries)
   (%buffer   :initform nil :accessor window-buffer)
   (%buffer-time :initform nil :accessor window-buffer-time)
   (%display-lines :initform nil :accessor window-display-lines)
   ;; Previous viewport only: (source . subrow) -> (physical-line . display-row).
   (%display-layout :initform nil :accessor window-display-layout)
   (%display-prepared :initform nil :accessor window-display-prepared)
   (%display-decorations :initform nil :accessor window-display-decorations)
   (%display-capabilities :initform nil :accessor window-display-capabilities)
   (%display-generation :initform nil :accessor window-display-generation)
   ;; Uncommitted rows staged by redisplay for widget layout.
   (%render-lines :initform nil :accessor window-render-lines)
   (%render-cursor :initform nil :accessor window-render-cursor)
   (%render-display-lines :initform nil :accessor window-render-display-lines)))

(defun (setf window-follow-p) (follow-p window)
  ;; An edit requesting follow supersedes any unpresented manual scroll.
  (setf (window-pending-viewport window)
        (make-viewport-request (window-top window) (window-left window) follow-p))
  follow-p)

(defmethod initialize-instance :after ((frame frame) &key)
  (setf (slot-value frame '%window) (make-instance 'window :frame frame)))

(defun ensure-frame-widgets (frame)
  "Ensure FRAME owns the child widgets composed by its root widget."
  (let ((window (current-window frame)))
    (unless (frame-mode-line frame)
      (setf (frame-mode-line frame) (make-instance 'mode-line :window window)))
    (unless (frame-minibuffer frame)
      (setf (frame-minibuffer frame) (make-instance 'minibuffer :frame frame)))
    (unless (frame-echo-area frame)
      (setf (frame-echo-area frame) (make-instance 'echo-area :frame frame))))
  frame)

(defun attach-view (frame window view)
  "Associate an unoccupied WINDOW and VIEW and register VIEW with FRAME."
  (unless (and (eq window (current-window frame))
               (null (core:view window)) (null (core:window view)))
    (error "Cannot attach this view to the current window."))
  (core:expose-view view window)
  (setf (slot-value window '%view) view)
  (pushnew view (core:views frame))
  view)

(defun detach-view (window)
  "Hide WINDOW's view without removing it from the application's view list."
  (let ((view (core:view window)))
    (when view
      (core:hide-view view)
      (publish-window-follow t window)
      (setf (slot-value window '%view) nil
            (window-lines window)      ()
            (window-top window)        (cons 0 0)
            (window-left window)       0
            (window-pending-viewport window) nil
            (window-geometries window) (make-hash-table :test #'eql)
            (window-buffer window)     nil
            (window-buffer-time window) nil
            (window-display-lines window) nil
            (window-display-layout window) nil
            (window-display-prepared window) nil
            (window-display-decorations window) nil
            (window-display-capabilities window) nil
            (window-display-generation window) nil))
    view))

(defun current-view (frame)
  (core:view (current-window frame)))

(defun frame-modified-p (frame)
  (let ((view (current-view frame)))
    (and view (view-modified-p view))))

(defun (setf frame-modified-p) (value frame)
  (setf (view-modified-p (current-view frame)) value))

(defun make-frame (terminal)
  (let* ((frame    (make-instance 'frame :terminal terminal))
         (buffer   (core:make-empty-standard-buffer))
         (view     (make-view-for-path buffer nil)))
    (setf (view-buffer-name view) "<unnamed>")
    (attach-view frame (current-window frame) view)
    (ensure-frame-widgets frame)
    frame))

(defun current-cursor (frame)
  (edit:point (core:site (core:view (current-window frame)))))
