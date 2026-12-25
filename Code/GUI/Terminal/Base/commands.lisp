;;;; commands.lisp --- Key sequences and editing commands for the scratch window.

(in-package #:second-climacs-term-base)

(defun bind-key (table gestures command &rest arguments)
  "Bind GESTURES to COMMAND and ARGUMENTS, rejecting ambiguous prefixes."
  (check-type gestures cons)
  (loop :for (key . rest) :on gestures
        :for old = (gethash key table)
        :do (cond ((null rest)
                   (when (hash-table-p old)
                     (error "Key sequence ~S is already a prefix." gestures))
                   (setf (gethash key table) (cons command arguments)))
                  ((hash-table-p old) (setf table old))
                  (old (error "A prefix of ~S is already bound." gestures))
                  (t (setf table (setf (gethash key table)
                                       (make-hash-table :test #'equal))))))
  command)

(defun perform-edit (frame operation &rest arguments)
  (apply #'edit:perform (c:buffer (current-cursor frame)) operation arguments)
  (unless (eq operation 'edit:move)
    (setf (frame-modified-p frame) t))
  (setf (window-follow-p (current-window frame)) t)
  :redraw)

(defun page (frame direction)
  (let ((window (current-window frame)))
    (scroll-by-rows window (* direction (max 1 (1- (length (window-lines window)))))))
  :redraw)

(defun request-exit (frame)
  (cond ((frame-modified-p frame)
         (setf (frame-prompt frame) "Discard changes? (y/n) ")
         :redraw)
        (t :exit)))

(defparameter *global-table* (make-hash-table :test #'equal))

(bind-key *global-table* '((:control #\x) (:control #\c)) 'request-exit)
(bind-key *global-table* '(:return)    'perform-edit 'edit:insert-item #\Newline)
(bind-key *global-table* '(:tab)       'perform-edit 'edit:insert-item #\Tab)
(bind-key *global-table* '(:backspace) 'perform-edit 'edit:delete edit:item :backward)
(bind-key *global-table* '(:delete)    'perform-edit 'edit:delete edit:item :forward)
(bind-key *global-table* '((:control #\d)) 'perform-edit 'edit:delete edit:item :forward)
(bind-key *global-table* '(:page-up)   'page -1)
(bind-key *global-table* '(:page-down) 'page 1)

(flet ((motion (key letter unit direction)
         (bind-key *global-table* (list key) 'perform-edit 'edit:move unit direction)
         (bind-key *global-table* (list (list :control letter))
                   'perform-edit 'edit:move unit direction)))
  (motion :left  #\b edit:item          :backward)
  (motion :right #\f edit:item          :forward)
  (motion :up    #\p edit:line          :backward)
  (motion :down  #\n edit:line          :forward)
  (motion :home  #\a edit:line-boundary :backward)
  (motion :end   #\e edit:line-boundary :forward))

(defun cancel-input (frame)
  (setf (frame-prompt frame)  nil
        (frame-prefix frame)  ()
        (frame-message frame) "Quit")
  :redraw)

(defun handle-key (frame key)
  (let* ((prefix  (frame-prefix frame))
         (binding (gethash key (or prefix *global-table*))))
    (setf (frame-prefix frame)  ()
          (frame-message frame) "")
    (cond ((or (equal key '(:control #\g)) (eq key :escape)) (cancel-input frame))
          ((frame-prompt frame)
           (case key
             ((#\y #\Y) :exit)
             ((#\n #\N) (cancel-input frame))
             (t :redraw)))
          ((hash-table-p binding)
           (setf (frame-prefix frame)  binding
                 (frame-message frame) "C-x-")
           :redraw)
          (binding (apply (car binding) frame (cdr binding)))
          ((and (null prefix) (characterp key) (graphic-char-p key))
           (perform-edit frame 'edit:insert-item key))
          (t (setf (frame-message frame) "Undefined key") :redraw))))

(defun dispatch-event (frame event)
  "Dispatch one input event and return :REDRAW or :EXIT."
  (handler-case
      (ecase (first event)
        (:eof :exit)
        (:resize :redraw)
        (:key (handle-key frame (second event))))
    ((or c:editor-buffer-error edit:editing-condition core:climacs-error) (condition)
      (setf (frame-message frame) (princ-to-string condition))
      :redraw)))
