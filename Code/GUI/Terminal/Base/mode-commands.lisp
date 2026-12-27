;;;; mode-commands.lisp --- Mode discovery, description and minor-mode commands.

(in-package #:second-climacs-term-base)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((package (find-package '#:second-climacs-term-base)))
    (dolist (name '(describe-mode-text list-modes-text minor-mode-completions
                    describe-mode-command list-modes-command
                    enable-minor-mode-command disable-minor-mode-command
                    paredit-mode-command))
      (export name package))))

(defun com-fundamental-mode (frame)
  (transition-major-mode (current-view frame) 'terminal-view nil)
  (setf (frame-message frame) "Fundamental mode")
  :redraw)

(register-command "fundamental-mode" #'com-fundamental-mode nil
                    :category :mode
                    :mutation-policy :configuration
                    :summary "Switch the current view to Fundamental mode")

(defun minor-mode-name-string (name)
  "Return the lowercase display name of keyword NAME."
  (string-downcase (symbol-name name)))

(defun mode-keyword-title (mode)
  "Return a readable title for major-mode keyword MODE."
  (case mode
    (:fundamental "Fundamental")
    (:common-lisp "Common Lisp")
    (:paredit "Paredit")
    (:overwrite "Overwrite")
    (:auto-fill "Auto Fill")
    (:return-indents "Return Indents")
    (t (string-capitalize (substitute #\Space #\-
                                      (string-downcase (symbol-name mode)))))))

(defun view-major-mode-title (view)
  "Return the display title of VIEW's major mode."
  (let ((name (core:view-name view)))
    (if (and (stringp name) (plusp (length name))
             (not (string= name "Unknown")))
        name
        (mode-keyword-title (major-mode view)))))

(defun minor-mode-display-name (name)
  "Return the title of registered minor mode NAME, or its name when unknown."
  (let ((definition (gethash name *minor-modes*)))
    (if definition
        (minor-mode-title definition)
        (minor-mode-name-string name))))

(defun parse-minor-mode-name (input)
  "Normalize INPUT to a keyword mode name, or NIL for blank input."
  (cond
    ((null input) nil)
    ((keywordp input) input)
    ((symbolp input)
     (intern (string-upcase (symbol-name input)) :keyword))
    ((stringp input)
     (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) input))
            (trimmed (if (and (plusp (length trimmed))
                              (char= (char trimmed 0) #\:))
                         (subseq trimmed 1)
                         trimmed)))
       (when (plusp (length trimmed))
         (intern (string-upcase trimmed) :keyword))))
    (t
     (error "Minor mode name must be a string or symbol, got ~S." input))))

(defun minor-mode-unavailable-reason (view name)
  "Return NIL when minor mode NAME may be enabled in VIEW, else a message."
  (let ((definition (gethash name *minor-modes*)))
    (cond
      ((null definition)
       (format nil "Unknown minor mode: ~A" (minor-mode-name-string name)))
      ((and (minor-mode-major definition)
            (not (eq (minor-mode-major definition) (major-mode view))))
       (format nil "~A requires ~A mode"
               (minor-mode-title definition)
               (mode-keyword-title (minor-mode-major definition))))
      (t nil))))

(defun sorted-minor-mode-definitions ()
  "Return all registered minor modes in ascending name order."
  (let ((definitions ()))
    (maphash (lambda (name definition)
               (declare (ignore name))
               (push definition definitions))
             *minor-modes*)
    (sort definitions #'string<
          :key (lambda (definition)
                 (minor-mode-name-string (minor-mode-name definition))))))

(defun minor-mode-detail-text (definition)
  (format nil "~A, priority ~D~A"
          (minor-mode-name-string (minor-mode-name definition))
          (minor-mode-priority definition)
          (if (minor-mode-major definition)
              (format nil ", requires ~A"
                      (mode-keyword-title (minor-mode-major definition)))
              "")))

(defun minor-mode-status-text (view definition active)
  (cond
    (active "active")
    (t
     (let ((reason (minor-mode-unavailable-reason view
                                                   (minor-mode-name definition))))
       (if reason
           (format nil "unavailable: ~A" reason)
           "inactive")))))

(defun describe-mode-text (view)
  "Return a formatted multi-line description of VIEW's modes.
Suitable as the source string for a result view; commands may echo it."
  (let* ((active (view-minor-modes view))
         (definitions (sorted-minor-mode-definitions)))
    (with-output-to-string (stream)
      (format stream "Major mode: ~A~%" (view-major-mode-title view))
      (format stream "Active minor modes: ~A~%"
              (if active
                  (format nil "~{~A~^, ~}"
                          (mapcar #'minor-mode-display-name active))
                  "none"))
      (cond
        (definitions
         (format stream "Minor modes:~%")
         (dolist (definition definitions)
           (format stream "  ~A (~A): ~A~%"
                   (minor-mode-title definition)
                   (minor-mode-detail-text definition)
                   (minor-mode-status-text
                    view definition
                    (member (minor-mode-name definition) active)))))
        (t
         (format stream "Minor modes: none~%"))))))

(defun list-modes-text (&optional view)
  "Return a formatted multi-line listing of the registered modes.
When VIEW is supplied, annotate each minor mode with its state in VIEW."
  (let* ((definitions (sorted-minor-mode-definitions))
         (active (and view (view-minor-modes view))))
    (with-output-to-string (stream)
      (format stream "Major mode: ~A~%"
              (if view
                  (view-major-mode-title view)
                  "(not specified)"))
      (cond
        (definitions
         (format stream "Minor modes:~%")
         (dolist (definition definitions)
           (let* ((name (minor-mode-name definition))
                  (status (when view
                            (minor-mode-status-text
                             view definition (member name active)))))
             (format stream "  ~A (~A)~A~%"
                     (minor-mode-title definition)
                     (minor-mode-detail-text definition)
                     (if status
                         (concatenate 'string " " status)
                         "")))))
        (t
         (format stream "Minor modes: none~%"))))))

(defun minor-mode-completions (input cursor)
  "Return completion candidates for minor mode names before CURSOR."
  (let* ((text (string input))
         (raw (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (subseq text 0 (min cursor (length text)))))
         (colon-p (and (plusp (length raw)) (char= (char raw 0) #\:)))
         (prefix (string-downcase (if colon-p (subseq raw 1) raw)))
         (names (sort (loop :for name :being :the :hash-keys :of *minor-modes*
                            :collect (minor-mode-name-string name))
                      #'string<)))
    (flet ((display (name)
             (if colon-p
                 (concatenate 'string ":" name)
                 name)))
      (if (zerop (length prefix))
          (mapcar #'display names)
          (mapcar #'display
                  (remove-if-not (lambda (name)
                                   (string-prefix-p prefix name
                                                    :test #'char-equal))
                                 names))))))

(defun help-context-view (frame)
  "Return the source view whose modes help should describe."
  (let ((view (current-view frame)))
    (if (typep view 'result-view)
        (let ((origin (result-origin view)))
          (if (and origin (typep origin 'terminal-view)) origin view))
        view)))

(defun describe-mode-results (frame)
  "Show the current view's mode description in a scrollable result view."
  (let ((view (help-context-view frame)))
    (show-results frame "Describe mode"
                  (describe-mode-text view)
                  :refresh (lambda () (describe-mode-text view))
                  :replace t)))

(defun list-modes-results (frame)
  "List registered modes and their state in a scrollable result view."
  (let ((view (help-context-view frame)))
    (show-results frame "List modes"
                  (list-modes-text view)
                  :refresh (lambda () (list-modes-text view))
                  :replace t)))

(defun describe-mode-command (frame)
  "Describe the current view's major and minor modes in a result view."
  (describe-mode-results frame))

(defun list-modes-command (frame)
  "List registered modes and their state in a result view."
  (list-modes-results frame))

(defun enable-minor-mode-command (frame mode-input)
  "Enable the minor mode named MODE-INPUT in FRAME's current view."
  (let ((name (parse-minor-mode-name mode-input)))
    (cond
      ((null name)
       (setf (frame-message frame) "No minor mode given")
       :redraw)
      (t
       (let* ((view (current-view frame))
              (reason (minor-mode-unavailable-reason view name)))
         (cond
           (reason
            (setf (frame-message frame) reason)
            :redraw)
           ((member name (view-minor-modes view))
            (setf (frame-message frame)
                  (format nil "~A mode is already enabled"
                          (minor-mode-display-name name)))
            :redraw)
           (t
            (handler-case
                (progn
                  (set-minor-mode view name t)
                  (setf (frame-message frame)
                        (format nil "~A mode enabled"
                                (minor-mode-display-name name)))
                  :redraw)
              (error (condition)
                (setf (frame-message frame)
                      (format nil "Cannot enable ~A mode: ~A"
                              (minor-mode-display-name name)
                              (command-message-text
                               (princ-to-string condition))))
                :redraw)))))))))

(defun disable-minor-mode-command (frame mode-input)
  "Disable the minor mode named MODE-INPUT in FRAME's current view."
  (let ((name (parse-minor-mode-name mode-input))
        (view (current-view frame)))
    (cond
      ((null name)
       (setf (frame-message frame) "No minor mode given")
       :redraw)
      ((null (gethash name *minor-modes*))
       (setf (frame-message frame)
             (format nil "Unknown minor mode: ~A"
                     (minor-mode-name-string name)))
       :redraw)
      ((not (member name (view-minor-modes view)))
       (setf (frame-message frame)
             (format nil "~A mode is not enabled"
                     (minor-mode-display-name name)))
       :redraw)
      (t
       (handler-case
           (progn
             (set-minor-mode view name nil)
             (setf (frame-message frame)
                   (format nil "~A mode disabled"
                           (minor-mode-display-name name)))
             :redraw)
         (error (condition)
           (setf (frame-message frame)
                 (format nil "Cannot disable ~A mode: ~A"
                         (minor-mode-display-name name)
                         (command-message-text
                          (princ-to-string condition))))
           :redraw))))))

(defun apply-minor-mode-argument (frame name argument)
  "Set minor mode NAME in FRAME from ARGUMENT, reporting the outcome.
NIL toggles; positive integer enables; zero disables."
  (let* ((view (current-view frame))
         (reason (minor-mode-unavailable-reason view name)))
    (cond
      (reason
       (setf (frame-message frame) reason)
       :redraw)
      (t
       (let* ((enable-p (minor-mode-target-enabled-p view name argument))
              (active-p (minor-mode-active-p view name))
              (display (minor-mode-display-name name)))
         (cond
           ((and enable-p active-p)
            (setf (frame-message frame)
                  (format nil "~A mode is already enabled" display))
            :redraw)
           ((and (not enable-p) (not active-p))
            (setf (frame-message frame)
                  (format nil "~A mode is not enabled" display))
            :redraw)
           (t
            (handler-case
                (progn
                  (set-minor-mode view name enable-p)
                  (setf (frame-message frame)
                        (format nil "~A mode ~A" display
                                (if enable-p "enabled" "disabled")))
                  :redraw)
              (error (condition)
                (setf (frame-message frame)
                      (format nil "Cannot ~A ~A mode: ~A"
                              (if enable-p "enable" "disable")
                              display
                              (command-message-text
                               (princ-to-string condition))))
                :redraw)))))))))

(defun toggle-minor-mode-command (frame mode-input &optional argument)
  "Toggle or set the minor mode named MODE-INPUT according to ARGUMENT."
  (let ((name (parse-minor-mode-name mode-input)))
    (if (null name)
        (progn
          (setf (frame-message frame) "No minor mode given")
          :redraw)
        (apply-minor-mode-argument frame name argument))))

(defun register-minor-mode-toggle (command-name mode-name &key summary documentation)
  "Register COMMAND-NAME to toggle minor mode MODE-NAME in the current view.
The command accepts an optional prefix argument: NIL toggles, a positive
integer enables and zero disables.  Return COMMAND-NAME."
  (register-command command-name
                    (lambda (frame &optional argument)
                      (apply-minor-mode-argument frame mode-name argument))
                    nil
                    :category :mode
                    :mutation-policy :configuration
                    :summary (or summary
                                 (format nil "Toggle ~A mode"
                                         (minor-mode-display-name mode-name)))
                    :documentation
                    (or documentation
                        (format nil "Toggle minor mode ~A in the current view; an optional prefix argument enables when positive and disables when zero."
                                (minor-mode-display-name mode-name))))
  command-name)

(defun paredit-mode-command (frame)
  "Toggle Paredit in FRAME's current view, explaining unsupported modes."
  (let* ((view (current-view frame))
         (definition (gethash :paredit *minor-modes*)))
    (cond
      ((null definition)
       (setf (frame-message frame)
             (if (eq (major-mode view) :common-lisp)
                 "Paredit mode is not available"
                 "Paredit requires Common Lisp mode"))
       :redraw)
      ((and (minor-mode-major definition)
            (not (eq (minor-mode-major definition) (major-mode view))))
       (setf (frame-message frame)
             (minor-mode-unavailable-reason view :paredit))
       :redraw)
      ((member :paredit (view-minor-modes view))
       (handler-case
           (progn
             (set-minor-mode view :paredit nil)
             (setf (frame-message frame) "Paredit mode disabled")
             :redraw)
         (error (condition)
           (setf (frame-message frame)
                 (format nil "Cannot disable Paredit mode: ~A"
                         (command-message-text (princ-to-string condition))))
           :redraw)))
      (t
       (handler-case
           (progn
             (set-minor-mode view :paredit t)
             (setf (frame-message frame) "Paredit mode enabled")
             :redraw)
         (error (condition)
           (setf (frame-message frame)
                 (format nil "Cannot enable Paredit mode: ~A"
                         (command-message-text (princ-to-string condition))))
           :redraw))))))

(register-command "describe-mode" #'describe-mode-command nil
                  :category :mode
                  :mutation-policy :none
                  :summary "Describe the current major and minor modes"
                  :documentation "Show the current major mode, active minor modes, and registered minor modes with availability.")

(register-command "list-modes" #'list-modes-command nil
                  :category :mode
                  :mutation-policy :none
                  :summary "List registered modes and their state"
                  :documentation "List the current major mode and all registered minor modes, including availability.")

(register-command "enable-minor-mode" #'enable-minor-mode-command
                  :prompts '((:label "Enable minor mode: "
                              :completion minor-mode-completions))
                  :category :mode
                  :mutation-policy :configuration
                  :summary "Enable a minor mode in the current view"
                  :documentation "Read a minor mode name, then enable it in the current view or explain why it is unavailable.")

(register-command "disable-minor-mode" #'disable-minor-mode-command
                  :prompts '((:label "Disable minor mode: "
                              :completion minor-mode-completions))
                  :category :mode
                  :mutation-policy :configuration
                  :summary "Disable a minor mode in the current view"
                  :documentation "Read a minor mode name, then disable it in the current view.")

(register-command "toggle-minor-mode" #'toggle-minor-mode-command
                  :prompts '((:label "Toggle minor mode: "
                              :completion minor-mode-completions))
                  :category :mode
                  :mutation-policy :configuration
                  :summary "Toggle a minor mode in the current view"
                  :documentation "Read a minor mode name and toggle it in the current view; an optional prefix argument enables when positive and disables when zero.")

(register-command "paredit-mode" #'paredit-mode-command nil
                  :category :mode
                  :mutation-policy :configuration
                  :summary "Toggle Paredit delimiter editing"
                  :documentation "Toggle Paredit in Common Lisp mode; report a diagnostic in modes that do not support it.")
