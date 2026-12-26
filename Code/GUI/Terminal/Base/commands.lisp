;;;; commands.lisp --- Command tables, named commands and key dispatch.

(in-package #:second-climacs-term-base)

;;; Command tables remain hash tables: entries are either (COMMAND . ARGS)
;;; bindings or nested hash tables for prefixes.  MAKE-COMMAND-TABLE links a
;;; table to its parent; prefix hash tables created under an inherited prefix
;;; link to the ancestor's prefix, so lookup walks every ancestor level.

;; Keep the parent in the child, not in a global registry that would keep
;; temporary views, tables and command closures alive indefinitely.
(defvar *parent-key* (gensym "PARENT"))

(defun make-command-table (&optional parent)
  "Create an empty command table inheriting unbound keys from PARENT."
  (check-type parent (or null hash-table))
  (let ((table (make-hash-table :test #'equal)))
    (when parent (setf (gethash *parent-key* table) parent))
    table))

(defun effective-key-entry (table key)
  "Find KEY in TABLE or its ancestors. Return (VALUES BINDING OWNER-TABLE)."
  (loop :for current = table
          :then (gethash *parent-key* current)
        :while current
        :do (multiple-value-bind (value present) (gethash key current)
              (when present
                (return (values value current))))
        :finally (return (values nil nil))))

(defparameter *global-table* (make-command-table))

(defgeneric view-command-table (view)
  (:documentation
   "Return the command table consulted for keys in VIEW.  The default is
*GLOBAL-TABLE*; modes can return a table built with MAKE-COMMAND-TABLE.")
  (:method (view)
    (declare (ignore view))
    *global-table*))

(defmethod view-command-table ((view terminal-view))
  (or (%view-command-table view) (call-next-method)))

(defmethod (setf view-command-table) (table (view terminal-view))
  (check-type table (or null hash-table))
  (setf (%view-command-table view) table))

(defun bind-key (table gestures command &rest arguments)
  "Bind GESTURES to COMMAND and ARGUMENTS, rejecting ambiguous prefixes.

COMMAND is a function designator called with FRAME followed by ARGUMENTS,
or a lowercase command name string registered with REGISTER-COMMAND; for a
registered name, ARGUMENTS pre-answer leading prompts.  TABLE is a command
table from MAKE-COMMAND-TABLE or a plain hash table.  Return COMMAND."
  (check-type gestures cons)
  (check-type table hash-table)
  (loop :with current = table
        :for (key . rest) :on gestures
        :do (let ((entry (effective-key-entry current key)))
              (cond ((null rest)
                     (when (hash-table-p entry)
                       (error "Key sequence ~S is already a prefix." gestures))
                     (setf (gethash key current) (cons command arguments)))
                    ((hash-table-p (gethash key current))
                     (setf current (gethash key current)))
                    ((and entry (not (hash-table-p entry)))
                     (error "A prefix of ~S is already bound." gestures))
                    (t
                     (setf current (setf (gethash key current)
                                         (make-command-table entry)))))))
  command)

(defun move-sites (buffer arguments)
  "Roll back a partial motion if a site hits a boundary or two points meet."
  (let* ((sites (edit:sites buffer))
         (positions (loop :for site :in sites :for p = (edit:point site)
                          :collect (list (c:line p) (c:index p) (edit:preferred-column site))))
         (seen (make-hash-table :test #'equal))
         (ok nil))
    (unwind-protect
         (progn
           (apply #'edit:perform buffer 'edit:move arguments)
           (dolist (site sites)
             (let* ((point (edit:point site)) (key (cons (c:line point) (c:index point))))
               (when (gethash key seen)
                 (error 'edit:operation-would-collapse-sites-error
                        :operation 'edit:move :arguments arguments))
               (setf (gethash key seen) t)))
           (setf ok t))
      (unless ok
        (loop :for site :in sites :for (line index preferred) :in positions
              :do (edit:move-cursor-to-line (edit:point site) line index)
                  (setf (edit:preferred-column site) preferred))))))

(defun perform-edit (frame operation &rest arguments)
  (let* ((buffer (c:buffer (current-cursor frame)))
         (before (c:current-time buffer)))
    (if (and (eq operation 'edit:move) (edit:other-sites buffer))
        (move-sites buffer arguments)
        (apply #'edit:perform buffer operation arguments))
    (unless (eql before (c:current-time buffer))
      (deactivate-regions frame)))
  (setf (window-follow-p (current-window frame)) t)
  :redraw)

(defun request-exit (frame)
  (request-file-exit frame))

(defun register-command (name function &optional prompts)
  "Register a named command for M-X invocation.

NAME is a lowercase string.  FUNCTION is called with FRAME followed by one
string for each label in PROMPTS, acquired in order before execution.
Return NAME."
  (second-climacs-command:register-command name function prompts))

(defun normalize-command-result (result)
  (if (eq result :exit) :exit :redraw))

(defun invoke-registered-command (frame name &optional supplied-arguments)
  "Acquire NAME's prompts and invoke the registered command.
SUPPLIED-ARGUMENTS, when non-NIL, pre-answers leading prompts."
  (let ((registered (second-climacs-command:find-command name)))
    (unless registered
      (setf (frame-message frame) (format nil "No such command: ~A" name))
      (return-from invoke-registered-command :redraw))
    (let ((supplied (copy-list supplied-arguments))
          (collected ()))
      (labels ((finish ()
                 (normalize-command-result
                  (second-climacs-command:invoke-command
                   registered (list* frame (nreverse collected)))))
               (acquire (prompts)
                 (cond ((null prompts) (finish))
                       (supplied
                        (push (pop supplied) collected)
                        (acquire (rest prompts)))
                       (t
                        (prompt-string
                         frame (first prompts)
                         (lambda (value)
                           (push value collected)
                           (acquire (rest prompts))))))))
        (acquire (second-climacs-command:command-prompts registered))))))

(defun command-m-x (frame)
  "Prompt for a registered command name and invoke it with argument prompts."
  (prompt-string
   frame "M-x "
   (lambda (name)
     (let ((normalized (string-downcase
                        (string-trim '(#\Space #\Tab #\Newline #\Return)
                                     name))))
       (cond ((zerop (length normalized))
              (setf (frame-message frame) "No command given")
              :redraw)
             (t (invoke-registered-command frame normalized)))))))

(defun dispatch-binding (frame binding)
  (let ((command (car binding))
        (arguments (cdr binding)))
    (cond ((stringp command)
           (invoke-registered-command frame command arguments))
          ((or (symbolp command) (functionp command))
           (normalize-command-result
            (apply command frame arguments)))
          (t
           (setf (frame-message frame) "Invalid command binding")
           :redraw))))

(bind-key *global-table* '((:control #\x) (:control #\c)) 'request-exit)
(bind-key *global-table* '(:return)    'perform-edit 'edit:insert-item #\Newline)
(bind-key *global-table* '(:tab)       'perform-edit 'edit:insert-item #\Tab)
(bind-key *global-table* '(:backspace) 'perform-edit 'edit:delete edit:item :backward)
(bind-key *global-table* '(:delete)    'perform-edit 'edit:delete edit:item :forward)
(bind-key *global-table* '((:control #\d)) 'perform-edit 'edit:delete edit:item :forward)
(bind-key *global-table* '(:page-up)   'scroll-page -1)
(bind-key *global-table* '(:page-down) 'scroll-page 1)
(bind-key *global-table* '((:meta #\x)) 'command-m-x)
(bind-key *global-table* '((:meta #\X)) 'command-m-x)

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
  (unless (frame-prompt-state frame) (deactivate-regions frame))
  (clear-prompt frame)
  (setf (frame-prefix frame)  ()
        (frame-message frame) "Quit")
  :redraw)

(defun handle-key (frame key)
  (let ((handler (frame-key-handler frame)))
    (when handler
      (return-from handle-key (funcall handler frame key))))
  (cond ((or (equal key '(:control #\g)) (eq key :escape))
         (cancel-input frame))
        ((frame-prompt-state frame)
         (setf (frame-message frame) "")
         (handle-prompt-key frame key))
        (t
         (let* ((prefix (frame-prefix frame))
                (table  (or prefix
                            (view-command-table
                             (core:view (current-window frame))))))
           (multiple-value-bind (binding present)
               (effective-key-entry table key)
             (setf (frame-prefix frame)  ()
                   (frame-message frame) "")
             (cond ((and present (hash-table-p binding))
                    (setf (frame-prefix frame)  binding
                          (frame-message frame) "C-x-")
                    :redraw)
                   ((and present binding)
                    (dispatch-binding frame binding))
                   ((and (null prefix) (characterp key) (graphic-char-p key))
                    (perform-edit frame 'edit:insert-item key))
                   (t
                    (setf (frame-message frame) "Undefined key")
                    :redraw)))))))

(defun dispatch-event (frame event)
  "Dispatch one input event and return :REDRAW or :EXIT."
  (handler-case
      (ecase (first event)
        (:eof :exit)
        (:resize :redraw)
        (:key (handle-key frame (second event))))
    ;; A command can be supplied by a mode or a user. Never unwind the
    ;; terminal session (and lose unsaved buffers) on a command error.
    (error (condition)
      (clear-prompt frame)
      (setf (frame-prefix frame)  ()
            (frame-message frame) (princ-to-string condition))
      :redraw)))
