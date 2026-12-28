;;;; undo.lisp --- Terminal frontend glue for base undo history.

(in-package #:second-climacs-term-base)

;;; The delta-based history implementation lives in SECOND-CLIMACS-BASE.
;;; The terminal frontend only controls when a command is recorded and
;;; reports undo/redo results in the frame.

(defun call-with-undo-transaction (buffer thunk)
  "Run THUNK as one undo transaction on BUFFER.
Nested calls join the enclosing transaction."
  (core:call-with-undo-transaction buffer thunk))

(defun com-undo (frame)
  "Undo the most recent buffer edit in FRAME's current view."
  (let ((buffer (c:buffer (current-cursor frame))))
    (if (core:undo-buffer buffer)
        (progn
          (setf (window-follow-p (current-window frame)) t)
          (setf (frame-message frame) "Undo")
          :redraw)
        (progn
          (setf (frame-message frame) "No further undo information")
          :redraw))))

(defun com-redo (frame)
  "Redo the most recently undone buffer edit in FRAME's current view."
  (let ((buffer (c:buffer (current-cursor frame))))
    (if (core:redo-buffer buffer)
        (progn
          (setf (window-follow-p (current-window frame)) t)
          (setf (frame-message frame) "Redo")
          :redraw)
        (progn
          (setf (frame-message frame) "No further redo information")
          :redraw))))
