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
  "Edit a scratch buffer in the current terminal. Use C-x C-c to quit.
Changes are not saved; exiting a modified buffer requires confirmation."
  (term:call-with-terminal #'run-editor :backend backend))
