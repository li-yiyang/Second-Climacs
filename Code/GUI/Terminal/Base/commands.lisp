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

(defun make-major-mode-command-table ()
  "Create an empty major-mode table inheriting global bindings."
  (make-command-table *global-table*))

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

(defun find-command (name)
  "Return the command descriptor registered under NAME or an alias, or NIL."
  (second-climacs-command:find-command name))

(defun command-names ()
  "Return interactive canonical command names in ascending order."
  (second-climacs-command:command-names))

(defun command-all-names ()
  "Return all canonical command names, including key-only actions."
  (second-climacs-command:command-all-names))

(defun command-function-matches-p (candidate designator)
  (let ((candidate-function
          (cond ((functionp candidate) candidate)
                ((and (symbolp candidate) (fboundp candidate))
                 (fdefinition candidate))
                (t nil)))
        (target-function
          (cond ((functionp designator) designator)
                ((and (symbolp designator) (fboundp designator))
                 (fdefinition designator))
                (t nil))))
    (and candidate-function target-function
         (eq candidate-function target-function))))

(defun command-by-function (designator)
  (when (or (functionp designator)
            (and (symbolp designator) (fboundp designator)))
    (loop :for name :in (second-climacs-command:command-all-names)
          :for command = (second-climacs-command:find-command name)
          :when (command-function-matches-p
                 (second-climacs-command:command-function command)
                 designator)
            :return command)))

(defvar *anonymous-command-counter* 0)

(defun make-anonymous-command (designator)
  (second-climacs-command:make-command
   (format nil "anonymous-command-~D" (incf *anonymous-command-counter*))
   designator
   nil
   :visibility :internal
   :category :keys
   :mutation-policy :unspecified
   :summary "Anonymous key binding"
   :documentation "Anonymous function bound directly to a key."))

(defun normalize-binding-command (command)
  "Resolve COMMAND to the canonical name or descriptor stored in a binding.

Strings must name a registered command or alias.  A command descriptor stays
registered by canonical name so key and named dispatch share the current
descriptor.  A frame-first function matching a registered command resolves to
that command; any other function becomes a private key-only descriptor."
  (cond
    ((stringp command)
     (let ((descriptor (second-climacs-command:find-command command)))
       (unless descriptor
         (error "Unknown command in key binding: ~A" command))
       (second-climacs-command:command-name descriptor)))
    ((second-climacs-command:command-p command)
     (let ((registered
             (second-climacs-command:find-command
              (second-climacs-command:command-name command))))
       (if (eq registered command)
           (second-climacs-command:command-name command)
           command)))
    (t
     (let ((registered (command-by-function command)))
       (if registered
           (second-climacs-command:command-name registered)
           (make-anonymous-command command))))))

(defun resolve-binding-command (designator)
  "Return the command descriptor for a stored binding DESIGNATOR."
  (cond
    ((stringp designator)
     (second-climacs-command:find-command designator))
    ((second-climacs-command:command-p designator)
     (let ((registered
             (second-climacs-command:find-command
              (second-climacs-command:command-name designator))))
       (if (eq registered designator)
           registered
           (or registered designator))))
    (t
     (or (command-by-function designator)
         (make-anonymous-command designator)))))

(defun bind-key (table gestures command &rest arguments)
  "Bind GESTURES to COMMAND and ARGUMENTS, rejecting ambiguous prefixes.

COMMAND is a frame-first function designator, a command descriptor, or a
lowercase command name string registered with REGISTER-COMMAND.  A registered
name or matching function resolves to the same descriptor used by named
invocation; ARGUMENTS pre-answer leading prompts or supply extra function
arguments.  TABLE is a command table from MAKE-COMMAND-TABLE or a plain hash
table.  Return COMMAND as supplied."
  (check-type gestures cons)
  (check-type table hash-table)
  (let ((designator (normalize-binding-command command)))
    (loop :with current = table
          :for (key . rest) :on gestures
          :do (let ((entry (effective-key-entry current key)))
                (cond ((null rest)
                       (when (hash-table-p entry)
                         (error "Key sequence ~S is already a prefix." gestures))
                       (setf (gethash key current) (cons designator arguments)))
                      ((hash-table-p (gethash key current))
                       (setf current (gethash key current)))
                      ((and entry (not (hash-table-p entry)))
                       (error "A prefix of ~S is already bound." gestures))
                      (t
                       (setf current (setf (gethash key current)
                                           (make-command-table entry))))))))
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

(defun undo-recording-operation-p (operation)
  (not (member operation
               '(edit:move edit:mark-object edit:set-mark-or-toggle-active
                 edit:activate-mark edit:deactivate-mark edit:pop-mark
                 edit:exchange-point-and-mark edit:copy edit:back-to-indentation)
               :test #'eq)))

(defun perform-edit (frame operation &rest arguments)
  (flet ((run ()
           (let* ((buffer (c:buffer (current-cursor frame)))
                  (before (c:current-time buffer)))
             (if (and (eq operation 'edit:move) (edit:other-sites buffer))
                 (move-sites buffer arguments)
                 (apply #'edit:perform buffer operation arguments))
             (unless (eql before (c:current-time buffer))
               (deactivate-regions frame)))))
    (if (and (undo-recording-operation-p operation)
             (not *undo-transaction-active*)
             (not *undo-command-active*))
        (call-with-undo-transaction (c:buffer (current-cursor frame)) #'run)
        (run)))
  (setf (window-follow-p (current-window frame)) t)
  :redraw)

(defun request-exit (frame)
  "Quit the frontend UI without closing buffers or files.
The next terminal session resumes the same editing state."
  (declare (ignore frame))
  :exit)

;;; Command availability

(defmethod second-climacs-command:command-context-modes ((frame frame))
  (view-modes (current-view frame)))

(defmethod second-climacs-command:command-context-modes ((view terminal-view))
  (view-modes view))

(defun command-context-view (context)
  (cond ((typep context 'frame) (current-view context))
        ((typep context 'terminal-view) context)
        (t nil)))

(defun result-view-read-only-command-p (command context)
  (let ((view (command-context-view context)))
    (and view
         (typep view 'result-view)
         (not (member (second-climacs-command:command-mutation-policy command)
                      '(:none :workspace :clipboard)))
         (not (equal (second-climacs-command:command-name command)
                     "request-exit")))))

(defmethod second-climacs-command:command-availability-status :around
    (command (context frame))
  (if (result-view-read-only-command-p command context)
      (values nil "Results are read-only")
      (call-next-method)))

(defmethod second-climacs-command:command-availability-status :around
    (command (context terminal-view))
  (if (result-view-read-only-command-p command context)
      (values nil "Results are read-only")
      (call-next-method)))

(defun command-availability-status (command frame)
  "Return (VALUES AVAILABLE-P REASON) for COMMAND in FRAME's current view."
  (second-climacs-command:command-availability-status command frame))

(defun command-availability-reason (command frame)
  "Return NIL when COMMAND is available in FRAME, otherwise a message string."
  (second-climacs-command:command-availability-reason command frame))

(defun command-available-p (command frame)
  "Return true when COMMAND may run in FRAME's current view."
  (second-climacs-command:command-available-p command frame))

(defun command-message-text (text)
  (with-output-to-string (output)
    (loop :for character :across text
          :do (write-char (if (member character '(#\Newline #\Return))
                              #\Space
                              character)
                          output))))

;;; Paste and mouse events

(defun normalize-paste-text (text)
  "Normalize terminal pasted line endings to LF without altering other text."
  (declare (type string text))
  (with-output-to-string (output)
    (loop :with index = 0
          :while (< index (length text))
          :for character = (char text index)
          :do (cond ((char= character #\Return)
                     (write-char #\Newline output)
                     (when (and (< (1+ index) (length text))
                                (char= (char text (1+ index)) #\Newline))
                       (incf index)))
                    (t
                     (write-char character output)))
              (incf index))))

(defun prompt-paste-text (text)
  (with-output-to-string (output)
    (loop :for character :across text
          :do (write-char (if (member character '(#\Newline #\Return))
                              #\Space
                              character)
                          output))))

(defun handle-paste (frame text)
  (let ((normalized (normalize-paste-text text)))
    ;; A paste is editor input, not a popup selection. Fall through to the
    ;; usual prompt, read-only and buffer handling for the same event.
    (when (and (plusp (length normalized)) (frame-overlay frame)
               (overlay-capture-input-p (frame-overlay frame) frame))
      (remove-overlay frame))
    (cond
      ((frame-key-handler frame)
       (setf (frame-message frame) "Paste unavailable in current mode")
       :redraw)
      ((frame-prompt-state frame)
       (let ((state (frame-prompt-state frame)))
         (if (eq (prompt-state-kind state) :string)
             (prompt-insert frame state normalized)
             :redraw)))
      ((and (typep (current-view frame) 'result-view) (plusp (length normalized)))
       (setf (frame-message frame) "Results are read-only") :redraw)
      ((plusp (length normalized))
       (perform-edit frame 'edit:insert-items normalized))
      (t :redraw))))

(defun mouse-source-position (frame x y)
  "Return (VALUES WINDOW LINE INDEX) for body cell X,Y, or NIL.
Clicking past the visible end of a row targets the source line end. An
occluding overlay blocks cells until it is dismissed."
  (let ((overlay-layout (frame-overlay-layout frame)))
    (when (and overlay-layout (overlay-layout-covers-p overlay-layout x y))
      (return-from mouse-source-position nil)))
  (multiple-value-bind (window line index) (hit-test frame x y)
    (if window
        (values window line index)
        (let* ((window (current-window frame))
               (row (and (>= y 0) (nth y (window-lines window)))))
          (when (and row (>= x 0))
            (let* ((view (core:view window))
                   (buffer (view-buffer view))
                   (source (logical-line-source
                            (physical-line-logical-line row))))
              (values window source (c:item-count (c:find-line buffer source)))))))))

(defun mouse-move-primary (frame line index)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (line-object (c:find-line buffer line))
         (index (max 0 (min index (c:item-count line-object)))))
    (edit:move-cursor-to-line point line-object index)
    (setf (edit:preferred-column (edit:site buffer)) index
          (window-follow-p (current-window frame)) t)
    :redraw))

(defun mouse-add-site (frame line index)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (line-object (c:find-line buffer line))
         (index (max 0 (min index (c:item-count line-object)))))
    (if (some (lambda (site)
                (let ((site-point (edit:point site)))
                  (and (= (c:line-number site-point) line)
                       (= (c:index site-point) index))))
              (edit:sites buffer))
        (progn
          (setf (frame-message frame) "Cursor already at position")
          :redraw)
        (let ((site (edit:push-site-at buffer line-object index)))
          (setf (edit:preferred-column site) index
                (window-follow-p (current-window frame)) t
                (frame-message frame)
                (format nil "~D cursor~:P" (edit:site-count buffer)))
          :redraw))))

(defun handle-mouse (frame button action x y modifiers)
  (cond
    ((and (frame-overlay frame)
          (overlay-capture-input-p (frame-overlay frame) frame)
          (frame-overlay-layout frame)
          (overlay-layout-covers-p (frame-overlay-layout frame) x y))
     (let ((overlay (frame-overlay frame)))
       (cond
         ((member button '(:wheel-up :wheel-down))
          (if (typeout-window-p overlay)
              (if (typeout-candidates overlay)
                  (typeout-move-selection
                   overlay (if (eq button :wheel-down) 1 -1))
                  (typeout-scroll
                   overlay (if (eq button :wheel-down) 3 -3)))
              (overlay-handle-key overlay frame
                                  (if (eq button :wheel-down) :down :up)))
          :redraw)
         ((and (eq button :left) (eq action :press) (typeout-window-p overlay))
          (typeout-cancel frame))
         (t :redraw))))
    ((or (frame-prompt-state frame) (frame-key-handler frame))
     :redraw)
    ((member button '(:wheel-up :wheel-down :wheel-left :wheel-right))
     (remove-overlay frame)
     (let ((window (current-window frame)))
       (when (and (>= y 0) (nth y (window-lines window)))
         (ecase button
           (:wheel-up    (scroll-by-rows window -3))
           (:wheel-down  (scroll-by-rows window 3))
           (:wheel-left  (scroll-by-columns window -4))
           (:wheel-right (scroll-by-columns window 4)))))
     :redraw)
    ((and (eq button :left) (eq action :press))
     (remove-overlay frame)
     (multiple-value-bind (window line index)
         (mouse-source-position frame x y)
       (if (null window)
           :redraw
           (if (and (member :control modifiers)
                    (member :shift modifiers))
               (mouse-add-site frame line index)
               (mouse-move-primary frame line index)))))
    (t :redraw)))

(defun register-command (name function &rest options)
  "Register a named command for M-X invocation and key bindings.

NAME is a lowercase string.  FUNCTION is called with FRAME followed by one
string for each prompt label acquired before execution.  OPTIONS accept the
metadata keywords documented by SECOND-CLIMACS-COMMAND:MAKE-COMMAND.  Return
NAME."
  (apply #'second-climacs-command:register-command name function options))

(defun normalize-command-result (result)
  (if (eq result :exit) :exit :redraw))

(defgeneric contextual-prompt (provider frame spec)
  (:documentation "Return the per-invocation prompt spec and optional initial text.
The registry retains the documented default, not a value from a particular buffer.")
  (:method (provider frame spec) (declare (ignore provider frame)) spec))

(defun resolve-prompt-answer (spec raw)
  (let ((default (second-climacs-command:command-prompt-default spec)))
    (if (and (stringp raw) (zerop (length raw)) (not (null default)))
        default
        raw)))

(defun validate-command-answer (spec value)
  (let ((validator (second-climacs-command:command-prompt-validate spec)))
    (if (null validator)
        (values t nil)
        (handler-case
            (multiple-value-bind (ok message) (funcall validator value)
              (if ok
                  (values t nil)
                  (values nil
                          (command-message-text
                           (if (stringp message)
                               message
                               (format nil "Invalid value ~S" value))))))
          (error (condition)
            (values nil (command-message-text (princ-to-string condition))))))))

(defun invalid-command-argument-message (spec message)
  (format nil "Invalid argument: ~A (~A)"
          message
          (string-trim '(#\Space #\Tab #\Newline #\Return)
                       (second-climacs-command:command-prompt-label spec))))

(defun invoke-command-descriptor (frame command &optional supplied-arguments)
  "Acquire validated arguments for COMMAND and execute it once in FRAME.

COMMAND is a command descriptor.  SUPPLIED-ARGUMENTS pre-answer leading
prompts; unused supplied values become extra function arguments after FRAME.
Availability is checked before argument collection and again before
execution.  Prompt collection never executes the command; a continuation
runs once only after every answer validates.  Errors are reported in the
frame message without unwinding the terminal session."
  (unless (second-climacs-command:command-p command)
    (error "Not a command descriptor: ~S" command))
  (multiple-value-bind (available reason)
      (command-availability-status command frame)
    (unless available
      (setf (frame-message frame) (command-message-text reason))
      (return-from invoke-command-descriptor :redraw)))
  (let* ((initial-values (make-hash-table))
         (specs (loop for spec in (second-climacs-command:command-prompt-specs command)
                      collect (multiple-value-bind (resolved initial)
                                  (contextual-prompt (second-climacs-command:command-prompt-completion spec)
                                                     frame spec)
                                (setf (gethash resolved initial-values) initial)
                                resolved)))
         (supplied (copy-list supplied-arguments))
         (collected ())
         (executed nil))
    (labels ((execute (leftover)
               (unless executed
                 (setf executed t)
                 (let ((arguments
                         (list* frame
                                (append (nreverse collected) leftover))))
                   (handler-case
                       (normalize-command-result
                        (if (and (eq (second-climacs-command:command-mutation-policy
                                      command)
                                     :buffer)
                                 (not (member (second-climacs-command:command-name
                                               command)
                                              '("undo" "redo") :test #'string=)))
                            (call-with-undo-transaction
                             (view-buffer (current-view frame))
                             (lambda ()
                               (second-climacs-command:invoke-command
                                command arguments)))
                            (second-climacs-command:invoke-command
                             command arguments)))
                     (error (condition)
                       (clear-prompt frame)
                       (setf (frame-prefix frame) ()
                             (frame-message frame)
                             (command-message-text
                              (princ-to-string condition)))
                       :redraw)))))
             (finish ()
               (multiple-value-bind (available reason)
                   (command-availability-status command frame)
                 (if available
                     (execute supplied)
                     (progn
                       (setf (frame-message frame)
                             (command-message-text reason))
                       :redraw))))
             (prompt-next (remaining initial)
               (let* ((spec (first remaining))
                      (label (second-climacs-command:command-prompt-label spec))
                      (completion
                        (or (second-climacs-command:command-prompt-completion spec)
                            (second-climacs-command:command-completion command))))
                 (prompt-string
                  frame label
                  (lambda (input)
                    (let ((value (resolve-prompt-answer spec input)))
                      (multiple-value-bind (ok message)
                          (validate-command-answer spec value)
                        (if ok
                            (progn
                              (push value collected)
                              (acquire (rest remaining)))
                            (progn
                              (setf (frame-message frame)
                                    (invalid-command-argument-message
                                     spec message))
                              (prompt-next remaining
                                           (if (stringp input) input "")))))))
                  initial
                  :completion completion)))
             (acquire (remaining)
               (cond
                 ((null remaining) (finish))
                 (supplied
                  (let* ((spec (first remaining))
                         (raw (pop supplied))
                         (value (resolve-prompt-answer spec raw)))
                    (multiple-value-bind (ok message)
                        (validate-command-answer spec value)
                      (if ok
                          (progn
                            (push value collected)
                            (acquire (rest remaining)))
                          (progn
                            (setf (frame-message frame)
                                  (invalid-command-argument-message
                                   spec message))
                            :redraw)))))
                 (t
                  (prompt-next remaining (gethash (first remaining) initial-values))))))
      (acquire specs))))

(defun invoke-registered-command (frame name &optional supplied-arguments)
  "Resolve NAME and invoke its descriptor with SUPPLIED-ARGUMENTS pre-answering
leading prompts."
  (let ((registered (find-command name)))
    (unless registered
      (setf (frame-message frame) (format nil "No such command: ~A" name))
      (return-from invoke-registered-command :redraw))
    (invoke-command-descriptor frame registered supplied-arguments)))

(defun invoke-key-command (frame name &optional arguments)
  (let ((command (find-command name)))
    (if command
        (invoke-command-descriptor frame command arguments)
        (progn
          (setf (frame-message frame)
                (format nil "No such command: ~A" name))
          :redraw))))

(defun interactive-command-name-candidates ()
  (let* ((canonical (second-climacs-command:command-names))
         (aliases (loop :for name :in canonical
                        :for command = (find-command name)
                        :append (second-climacs-command:command-aliases command))))
    (sort (remove-duplicates (append canonical aliases) :test #'string=)
          #'string<)))

(defmethod prompt-completions ((kind (eql :command)) input cursor &optional base-directory)
  (declare (ignore base-directory))
  (let* ((prefix (string-trim '(#\Space #\Tab #\Newline #\Return)
                              (subseq (string input) 0 cursor)))
         (names (interactive-command-name-candidates)))
    (if (zerop (length prefix))
        names
        (remove-if-not (lambda (name)
                         (string-prefix-p prefix name :test #'char-equal))
                       names))))

(defun command-m-x (frame &optional include-unavailable)
  "Prompt for a public command name and invoke its descriptor."
  (prompt-string
   frame "M-x "
   (lambda (name)
     (let ((normalized (string-downcase
                        (string-trim '(#\Space #\Tab #\Newline #\Return)
                                     name))))
       (cond ((zerop (length normalized))
              (setf (frame-message frame) "No command given")
              :redraw)
             (t
              (let ((command (find-command normalized)))
                (cond ((null command)
                       (setf (frame-message frame)
                             (format nil "No such command: ~A" normalized))
                       :redraw)
                      ((not (second-climacs-command:command-interactive-p command))
                       (setf (frame-message frame)
                             (format nil "Command is not available in M-x: ~A"
                                     normalized))
                       :redraw)
                      (t
                       (invoke-command-descriptor frame command nil))))))))
   nil
   :completion (if include-unavailable :any-command :command)))

(defun dispatch-binding (frame binding)
  (let* ((designator (car binding))
         (arguments (cdr binding))
         (command (resolve-binding-command designator)))
    (if command
        (invoke-command-descriptor frame command arguments)
        (progn
          (setf (frame-message frame)
                (format nil "No such command: ~A" designator))
          :redraw))))

(defun cancel-input (frame)
  (unless (frame-prompt-state frame) (deactivate-regions frame))
  (dismiss-completions frame)
  (clear-prompt frame)
  (setf (frame-prefix frame)  ()
        (frame-message frame) "Quit")
  :redraw)

(defun self-insert (frame character)
  (let* ((view (current-view frame))
         (overwrite-p (minor-mode-active-p view :overwrite)))
    (perform-edit frame 'insert-typed-character character overwrite-p)
    (when (and (minor-mode-active-p view :auto-fill)
               (member character '(#\Space #\. #\? #\!)))
      (perform-edit frame 'auto-fill-line (view-fill-column view)))
    :redraw))

(defun command-newline (frame)
  (perform-edit frame 'edit:insert-item #\Newline))

(defun command-insert-tab (frame)
  (perform-edit frame 'edit:insert-item #\Tab))

(defun command-delete-character-backward (frame)
  (perform-edit frame 'edit:delete edit:item :backward))

(defun command-delete-character-forward (frame)
  (perform-edit frame 'edit:delete edit:item :forward))

(flet ((key-command (name function summary category mutation-policy)
         (register-command name function nil
                           :visibility :key-only
                           :summary summary
                           :documentation summary
                           :category category
                           :mutation-policy mutation-policy
                           :numeric-policy :unsupported)))
  (key-command "request-exit" #'request-exit
               "Quit the frontend UI, keeping buffers for the next session" :file :file)
  (key-command "newline" #'command-newline
               "Insert a newline" :editing :buffer)
  (key-command "insert-tab" #'command-insert-tab
               "Insert a literal tab character" :editing :buffer)
  (key-command "delete-character-backward"
               #'command-delete-character-backward
               "Delete the character before point" :editing :buffer)
  (key-command "delete-character-forward"
               #'command-delete-character-forward
               "Delete the character after point" :editing :buffer)
  (key-command "self-insert" #'self-insert
               "Insert a typed character" :editing :buffer)
  (key-command "keyboard-quit" #'cancel-input
               "Cancel pending input, a prompt or the active region" :keys :none)
  (key-command "command-m-x" #'command-m-x
               "Read a command name and invoke it" :dispatch :none)
  (key-command "forward-character"
               (lambda (frame) (perform-edit frame 'edit:move edit:item :forward))
               "Move point forward by one character" :motion :none)
  (key-command "backward-character"
               (lambda (frame) (perform-edit frame 'edit:move edit:item :backward))
               "Move point backward by one character" :motion :none)
  (key-command "next-line"
               (lambda (frame) (perform-edit frame 'edit:move edit:line :forward))
               "Move point to the next line" :motion :none)
  (key-command "previous-line"
               (lambda (frame) (perform-edit frame 'edit:move edit:line :backward))
               "Move point to the previous line" :motion :none)
  (key-command "beginning-of-line"
               (lambda (frame)
                 (perform-edit frame 'edit:move edit:line-boundary :backward))
               "Move point to the beginning of the line" :motion :none)
  (key-command "end-of-line"
               (lambda (frame)
                 (perform-edit frame 'edit:move edit:line-boundary :forward))
               "Move point to the end of the line" :motion :none))

(bind-key *global-table* '((:control #\x) (:control #\c)) "request-exit")
(bind-key *global-table* '(:return)    "newline")
(bind-key *global-table* '(:tab)       "insert-tab")
(bind-key *global-table* '(:backspace) "delete-character-backward")
(bind-key *global-table* '(:delete)    "delete-character-forward")
(bind-key *global-table* '((:control #\d)) "delete-character-forward")
(bind-key *global-table* '((:meta #\x)) "command-m-x")
(bind-key *global-table* '((:meta #\X)) "command-m-x")

(flet ((motion (key letter name)
         (bind-key *global-table* (list key) name)
         (bind-key *global-table* (list (list :control letter)) name)))
  (motion :left  #\b "backward-character")
  (motion :right #\f "forward-character")
  (motion :up    #\p "previous-line")
  (motion :down  #\n "next-line")
  (motion :home  #\a "beginning-of-line")
  (motion :end   #\e "end-of-line"))

(defun handle-key (frame key)
  (let ((handler (frame-key-handler frame)))
    (when handler
      (return-from handle-key (funcall handler frame key))))
  (let ((overlay (frame-overlay frame)))
    (when (and overlay (overlay-capture-input-p overlay frame))
      (let ((result (overlay-handle-key overlay frame key)))
        (unless (eq result :pass)
          (return-from handle-key result)))))
  (cond ((or (equal key '(:control #\g)) (eq key :escape))
         (invoke-key-command frame "keyboard-quit"))
        ((frame-prompt-state frame)
         (setf (frame-message frame) "")
         (handle-prompt-key frame key))
        (t
         (let* ((prefix (frame-prefix frame))
                (table  (or prefix
                            (effective-view-table (current-view frame)))))
           (multiple-value-bind (binding present)
               (effective-key-entry table key)
             (setf (frame-prefix frame)  ()
                   (frame-message frame) "")
             (cond ((and present (hash-table-p binding))
                    (setf (frame-prefix frame)  binding
                          (frame-prefix-keys frame) (append (and prefix (frame-prefix-keys frame)) (list key))
                          (frame-message frame)
                          (prefix-hint binding (frame-prefix-keys frame) frame))
                    :redraw)
                   ((and present binding)
                    (dispatch-binding frame binding))
                   ((and (null prefix) (characterp key) (graphic-char-p key))
                    (invoke-key-command frame "self-insert" (list key)))
                   (t
                    (setf (frame-message frame) "Undefined key")
                    :redraw)))))))

(defun dispatch-event (frame event)
  "Dispatch one input event and return :REDRAW or :EXIT."
  (handler-case
      (ecase (first event)
        (:eof :exit)
        (:resize :redraw)
        (:key (handle-key frame (second event)))
        (:paste (handle-paste frame (second event)))
        (:mouse (destructuring-bind (button action x y modifiers)
                    (rest event)
                  (handle-mouse frame button action x y modifiers))))
    ;; A command can be supplied by a mode or a user. Never unwind the
    ;; terminal session (and lose unsaved buffers) on a command error.
    (error (condition)
      (clear-prompt frame)
      (remove-overlay frame)
      (setf (frame-prefix frame)  ()
            (frame-message frame) (princ-to-string condition))
      :redraw)))
