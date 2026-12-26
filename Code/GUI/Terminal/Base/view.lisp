;;;; view.lisp --- A single editing window attached to a Climacs view.

(in-package #:second-climacs-term-base)

(defclass terminal-view (core:view)
  ((%decorations :initarg :decorations :initform nil)))

(defmethod core:view-name ((view terminal-view))
  "Fundamental")

(defmethod core:update-view-from-analyzer ((view terminal-view)
                                           (buffer core:standard-buffer))
  ;; The null analyzer forwards to the buffer. Plain text needs no view cache.
  nil)

(defclass frame (core:application)
  ((%terminal   :initarg :terminal :reader frame-terminal)
   (%window     :reader current-window)
   (%prefix     :initform () :type (or null hash-table) :accessor frame-prefix)
   (%prompt     :initform nil :type (or null string) :accessor frame-prompt)
   (%message    :initform "C-x C-c to exit" :type string :accessor frame-message)
   (%modified-p :initform nil :type boolean :accessor frame-modified-p)))

(defstruct (viewport-request (:constructor make-viewport-request (top left follow-p)))
  "Stage a viewport change until presentation succeeds. All slots are required.

Slot Values:
+ TOP: zero-based (source line . physical subrow) at the viewport top;
+ LEFT: absolute column at viewport column zero;
+ FOLLOW-P: true to follow point, NIL for a manual scroll."
  top left follow-p)

(defclass window ()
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
   (%display-generation :initform nil :accessor window-display-generation)))

(defun (setf window-follow-p) (follow-p window)
  ;; An edit requesting follow supersedes any unpresented manual scroll.
  (setf (window-pending-viewport window)
        (make-viewport-request (window-top window) (window-left window) follow-p))
  follow-p)

(defmethod initialize-instance :after ((frame frame) &key)
  (setf (slot-value frame '%window) (make-instance 'window :frame frame)))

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

(defun make-frame (terminal)
  (let* ((frame    (make-instance 'frame :terminal terminal))
         (buffer   (core:make-empty-standard-buffer))
         (analyzer (make-instance 'core:null-analyzer :buffer buffer))
         (view     (make-instance 'terminal-view :analyzer analyzer)))
    (attach-view frame (current-window frame) view)
    frame))

(defun current-cursor (frame)
  (edit:point (core:site (core:view (current-window frame)))))
