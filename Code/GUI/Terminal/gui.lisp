;;;; gui.lisp --- Native single-window editor.

(in-package #:second-climacs-term-base)

(defvar *editor-session-frame* nil
  "Frame retained across terminal frontend sessions.
Buffers, views, point, viewports, modes, history and reports survive C-x C-c;
only the frontend window is detached until CLIMACS runs again.")

(defun resume-frame-session (frame terminal)
  "Bind FRAME to a new TERMINAL and reattach its suspended view."
  (setf (frame-terminal frame) terminal
        (frame-prefix frame) ()
        (frame-prefix-keys frame) nil
        (frame-key-handler frame) nil)
  (remove-overlay frame)
  (clear-prompt frame)
  (let ((view (frame-suspended-view frame)))
    (when (and view (null (current-view frame)))
      (let ((window (current-window frame)))
        (attach-view frame window view)
        (setf (core:views frame)
              (cons view (remove view (core:views frame))))
        (let ((saved (view-saved-viewport view)))
          (setf (view-saved-viewport view) nil)
          (when saved
            (setf (window-top window) (viewport-request-top saved)
                  (window-left window) (viewport-request-left saved))
            (setf (window-follow-p window)
                  (viewport-request-follow-p saved))))))
      (setf (frame-suspended-view frame) nil))
  (setf (frame-message frame) "C-x C-c to exit")
  frame)

(defun suspend-frame-session (frame)
  "Detach FRAME's frontend window while keeping all buffers and views alive."
  (let* ((window (current-window frame))
         (view (core:view window)))
    (when view
      (setf (view-saved-viewport view) (saved-viewport-request window)
            (frame-suspended-view frame) view)
      (detach-view window)))
  (setf (frame-prefix frame) ()
        (frame-prefix-keys frame) nil
        (frame-key-handler frame) nil)
  (remove-overlay frame)
  (clear-prompt frame)
  (setf (frame-message frame) "C-x C-c to exit")
  frame)

(defun run-editor (terminal)
  (let ((frame (or *editor-session-frame*
                   (setf *editor-session-frame* (make-frame terminal)))))
    (resume-frame-session frame terminal)
    (unwind-protect
         (loop :initially (redisplay frame)
               :do (ecase (dispatch-event frame (term:read-event terminal))
                     (:redraw (redisplay frame))
                     (:exit (return nil))))
      (suspend-frame-session frame))))

(defun climacs (&key (backend :native))
  "Start or resume the terminal editor.
C-x C-f opens a file and C-x C-s saves it. C-x C-c quits only the frontend UI;
buffers, files, modes and editing positions are retained so a later CLIMACS
call resumes the previous editing state."
  (term:call-with-terminal #'run-editor :backend backend))
