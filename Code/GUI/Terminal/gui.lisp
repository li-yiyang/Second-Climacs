;;;; gui.lisp --- Native single-window editor.

(in-package #:second-climacs-term-base)

(defun run-editor (terminal)
  (let ((frame (make-frame terminal)))
    (unwind-protect
         (loop :initially (redisplay frame)
               :do (ecase (dispatch-event frame (term:read-event terminal))
                     (:redraw (redisplay frame))
                     (:exit (return nil))))
      (detach-view (current-window frame)))))

(defun climacs (&key (backend :native))
  "Start the terminal editor. C-x C-f opens a file, C-x C-s saves it,
and C-x C-c offers to save or discard each modified buffer before exit."
  (term:call-with-terminal #'run-editor :backend backend))
