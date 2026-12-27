;;;; help-commands.lisp --- Self-documentation commands on result views.

(in-package #:second-climacs-term-base)

;;; Command and key descriptions

(defun help-normalize-command-name (input)
  (and (stringp input)
       (let ((normalized (string-downcase
                          (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       input))))
         (if (zerop (length normalized)) nil normalized))))

(defun help-resolve-command (input)
  (let ((normalized (help-normalize-command-name input)))
    (and normalized (find-command normalized))))

(defun help-validate-command-name (input)
  (let ((normalized (help-normalize-command-name input)))
    (cond ((null normalized)
           (values nil "command name is required"))
          ((find-command normalized)
           (values t nil))
          (t
           (values nil (format nil "unknown command: ~A" normalized))))))

(defun help-validate-apropos-pattern (input)
  (if (and (stringp input)
           (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       input))))
      (values t nil)
      (values nil "pattern is required")))

(defun help-keyword-text (value)
  (cond ((keywordp value) (string-downcase (symbol-name value)))
        ((symbolp value) (string-downcase (symbol-name value)))
        (t (princ-to-string value))))

(defun help-command-modes-text (command)
  (let ((modes (second-climacs-command:command-modes command)))
    (if modes
        (format nil "~{~A~^, ~}" (mapcar #'mode-keyword-title modes))
        "any mode")))

(defun help-completion-text (value)
  (cond ((null value) "none")
        ((keywordp value) (string-downcase (symbol-name value)))
        ((or (functionp value)
             (and (symbolp value) (fboundp value)))
         "custom")
        (t (princ-to-string value))))

(defun help-prompt-argument-name (spec)
  (let ((name (string-trim '(#\Space #\Tab #\Newline #\Return #\:)
                           (second-climacs-command:command-prompt-label spec))))
    (if (plusp (length name)) name "argument")))

(defun help-usage-text (command)
  (let ((specs (second-climacs-command:command-prompt-specs command)))
    (with-output-to-string (out)
      (when (second-climacs-command:command-interactive-p command)
        (write-string "M-x " out))
      (write-string (second-climacs-command:command-name command) out)
      (dolist (spec specs)
        (let ((default (second-climacs-command:command-prompt-default spec)))
          (format out " ~A"
                  (if default
                      (format nil "[~A=~A]" (help-prompt-argument-name spec) default)
                      (format nil "<~A>" (help-prompt-argument-name spec)))))))))

(defun help-example-text (command active-bindings)
  (or (first active-bindings)
      (format nil "~A~A~{ ~A~}"
              (if (second-climacs-command:command-interactive-p command) "M-x " "")
              (second-climacs-command:command-name command)
              (mapcar (lambda (spec)
                        (or (second-climacs-command:command-prompt-default spec)
                            (format nil "<~A>" (help-prompt-argument-name spec))))
                      (second-climacs-command:command-prompt-specs command)))))

(defun help-command-argument-rows (command)
  (let ((specs (second-climacs-command:command-prompt-specs command)))
    (if (null specs)
        (list "Arguments: none")
        (cons "Arguments:"
              (loop :for spec :in specs
                    :for index :from 1
                    :collect
                    (format nil "  ~D. ~A: prompt ~S; default: ~A; completion: ~A; validator: ~A"
                            index
                            (help-prompt-argument-name spec)
                            (second-climacs-command:command-prompt-label spec)
                            (or (second-climacs-command:command-prompt-default spec)
                                "none")
                            (help-completion-text
                             (second-climacs-command:command-prompt-completion spec))
                            (if (second-climacs-command:command-prompt-validate spec)
                                "yes" "no")))))))

(defun help-command-defaults-text (command)
  (let ((entries
          (loop :for spec :in (second-climacs-command:command-prompt-specs command)
                :for default = (second-climacs-command:command-prompt-default spec)
                :when default
                  :collect (format nil "~A=~A"
                                   (help-prompt-argument-name spec) default))))
    (if entries
        (format nil "Defaults: ~{~A~^, ~}" entries)
        "Defaults: none")))

(defun help-command-core-lines (command)
  (append
   (list (format nil "Summary: ~A"
                 (second-climacs-command:command-summary command))
         (format nil "Documentation: ~A"
                 (command-message-text
                  (second-climacs-command:command-documentation command)))
         (format nil "Usage: ~A" (help-usage-text command)))
   (help-command-argument-rows command)
   (list (help-command-defaults-text command))))

(defun help-binding-owner-text (owner)
  (cond ((eq owner :global) "global")
        ((gethash owner *minor-modes*)
         (format nil "~A minor mode"
                 (minor-mode-title (gethash owner *minor-modes*))))
        (t (format nil "~A major mode" (mode-keyword-title owner)))))

(defun help-binding-line (binding)
  (format nil "  ~A  [~A]"
          (sequence-text (binding-info-keys binding))
          (help-binding-owner-text (binding-info-mode binding))))

(defun help-command-bindings (command inventory)
  (remove-if-not (lambda (binding)
                   (eq command (binding-info-command binding)))
                 inventory))

(defun help-related-command-names (command &optional (limit 8))
  (let ((category (second-climacs-command:command-category command))
        (name (second-climacs-command:command-name command)))
    (loop :for candidate :in (second-climacs-command:command-all-names)
          :for other = (find-command candidate)
          :when (and (not (string= name candidate))
                     (eq category (second-climacs-command:command-category other))
                     (second-climacs-command:command-interactive-p other))
            :collect candidate :into names
          :finally (return (subseq names 0 (min limit (length names)))))))

(defun help-availability-text (command view)
  (multiple-value-bind (available reason)
      (second-climacs-command:command-availability-status command view)
    (if available
        "available"
        (format nil "unavailable: ~A" reason))))

(defun command-help-rows (command view)
  "Return result rows describing COMMAND in the context of VIEW."
  (let* ((inventory (binding-inventory view))
         (bindings (help-command-bindings command inventory))
         (active (remove-if-not #'binding-info-active bindings))
         (shadowed (remove-if-not (lambda (binding)
                                    (not (binding-info-active binding)))
                                  bindings))
         (active-labels (mapcar (lambda (binding)
                                  (sequence-text (binding-info-keys binding)))
                                active))
         (rows nil))
    (labels ((add (text &optional target)
               (push (result-row text target) rows))
             (add-binding (binding)
               (add (help-binding-line binding)
                    (list :key (binding-info-keys binding)))))
      (add (format nil "Command: ~A"
                   (second-climacs-command:command-name command)))
      (add (format nil "Aliases: ~A"
                   (let ((aliases (second-climacs-command:command-aliases command)))
                     (if aliases (format nil "~{~A~^, ~}" aliases) "none"))))
      (add (format nil "Category: ~A"
                   (help-keyword-text
                    (second-climacs-command:command-category command))))
      (add (format nil "Visibility: ~A"
                   (help-keyword-text
                    (second-climacs-command:command-visibility command))))
      (add (format nil "Modes: ~A" (help-command-modes-text command))
           '(:describe-mode))
      (add (format nil "Availability: ~A" (help-availability-text command view)))
      (add (format nil "Completion: ~A"
                   (help-completion-text
                    (second-climacs-command:command-completion command))))
      (add (format nil "Numeric policy: ~A"
                   (help-keyword-text
                    (second-climacs-command:command-numeric-policy command))))
      (add (format nil "Mutation policy: ~A"
                   (help-keyword-text
                    (second-climacs-command:command-mutation-policy command))))
      (dolist (line (help-command-core-lines command))
        (add line))
      (add (format nil "Example: ~A"
                   (help-example-text command active-labels)))
      (if active
          (progn
            (add "Active bindings:")
            (dolist (binding active) (add-binding binding)))
          (add "Active bindings: none"))
      (if shadowed
          (progn
            (add "Shadowed bindings:")
            (dolist (binding shadowed) (add-binding binding)))
          (add "Shadowed bindings: none"))
      (add "Mode help: describe-mode" '(:describe-mode))
      (let ((related (help-related-command-names command)))
        (if related
            (progn
              (add "Related commands:")
              (dolist (name related)
                (let ((other (find-command name)))
                  (add (format nil "  ~A — ~A"
                               name
                               (second-climacs-command:command-summary other))
                       (list :command name)))))
            (add "Related commands: none")))
      (nreverse rows))))

(defun show-command-help (frame designator)
  "Show COMMAND's descriptor in a scrollable help result view."
  (let* ((view (help-context-view frame))
         (command (if (second-climacs-command:command-p designator)
                      designator
                      (help-resolve-command designator))))
    (if (null command)
        (show-results frame "Command"
                      (list (result-row (format nil "No such command: ~A" designator)))
                      :visit 'help-result-visit :replace t)
        (let ((canonical (second-climacs-command:command-name command)))
          (show-results
           frame (format nil "Command: ~A" canonical)
           (command-help-rows command view)
           :visit 'help-result-visit
           :refresh (lambda ()
                      (let ((current (find-command canonical)))
                        (if current
                            (command-help-rows current view)
                            (list (result-row
                                   (format nil "Command is no longer registered: ~A"
                                           canonical))))))
           :replace t)))))

(defun describe-command-command (frame input)
  "Describe the command named INPUT."
  (show-command-help frame input))

(defun where-is-rows (command view)
  (let* ((inventory (binding-inventory view))
         (bindings (help-command-bindings command inventory))
         (active (remove-if-not #'binding-info-active bindings))
         (shadowed (remove-if-not (lambda (binding)
                                    (not (binding-info-active binding)))
                                  bindings))
         (rows nil))
    (labels ((add (text &optional target)
               (push (result-row text target) rows))
             (add-binding (binding)
               (add (help-binding-line binding)
                    (list :key (binding-info-keys binding)))))
      (add (format nil "Command: ~A"
                   (second-climacs-command:command-name command)))
      (add (format nil "Summary: ~A"
                   (second-climacs-command:command-summary command)))
      (add (format nil "Availability: ~A"
                   (help-availability-text command view)))
      (if active
          (progn
            (add "Active bindings:")
            (dolist (binding active) (add-binding binding)))
          (add "Active bindings: none"))
      (if shadowed
          (progn
            (add "Shadowed bindings:")
            (dolist (binding shadowed) (add-binding binding)))
          (add "Shadowed bindings: none"))
      (add (format nil "Command help: ~A"
                   (second-climacs-command:command-name command))
           (list :command (second-climacs-command:command-name command)))
      (nreverse rows))))

(defun show-where-is-help (frame input)
  (let ((command (help-resolve-command input)))
    (if (null command)
        (progn
          (setf (frame-message frame)
                (format nil "No such command: ~A" input))
          :redraw)
        (let ((view (help-context-view frame))
              (canonical (second-climacs-command:command-name command)))
          (show-results
           frame (format nil "Where is: ~A" canonical)
           (where-is-rows command view)
           :visit 'help-result-visit
           :refresh (lambda ()
                      (let ((current (find-command canonical)))
                        (if current
                            (where-is-rows current view)
                            (list (result-row
                                   (format nil "Command is no longer registered: ~A"
                                           canonical))))))
           :replace t)))))

(defun where-is-command (frame input)
  "Show active and shadowed bindings for the command named INPUT."
  (show-where-is-help frame input))

;;; Key sequences

(defun key-binding-rows (keys view)
  (remove-if-not (lambda (binding)
                   (equal (binding-info-keys binding) keys))
                 (binding-inventory view)))

(defun key-help-rows (view keys fallback-command)
  (let ((bindings (key-binding-rows keys view))
        (rows nil))
    (labels ((add (text &optional target)
               (push (result-row text target) rows))
             (add-detail (command)
               (let ((name (second-climacs-command:command-name command)))
                 (add (format nil "  Availability: ~A"
                              (help-availability-text command view)))
                 (dolist (line (help-command-core-lines command))
                   (add (format nil "  ~A" line)))
                 (add (format nil "  Example: ~A"
                              (help-example-text command
                                                 (list (sequence-text keys))))))))
      (add (format nil "Key sequence: ~A" (sequence-text keys)))
      (add (format nil "Context: ~A~@[ (~{~A~^, ~})~]"
                   (view-major-mode-title view)
                   (mapcar #'minor-mode-display-name (view-minor-modes view))))
      (cond
        (bindings
         (dolist (binding bindings)
           (let* ((command (binding-info-command binding))
                  (name (second-climacs-command:command-name command)))
             (add (format nil "~A: ~A  [~A]"
                          (if (binding-info-active binding)
                              "Active binding"
                              "Shadowed binding")
                          name
                          (help-binding-owner-text (binding-info-mode binding)))
                  (and (find-command name) (list :command name)))
             (add (format nil "  Owner: ~A"
                          (help-binding-owner-text (binding-info-mode binding))))
             (add-detail command))))
        (fallback-command
         (let ((name (second-climacs-command:command-name fallback-command)))
           (add (format nil "Active binding: ~A  [global text fallback]" name)
                (list :command name))
           (add "  Owner: global")
           (add-detail fallback-command)))
        (t
         (add (format nil "Undefined key sequence: ~A" (sequence-text keys)))
         (add "Active bindings: none")))
      (nreverse rows))))

(defun show-key-help (frame keys &optional fallback-command view)
  "Show bindings for KEYS in VIEW (or the current source context)."
  (let ((view (or view (help-context-view frame))))
    (show-results
     frame (format nil "Key: ~A" (sequence-text keys))
     (key-help-rows view keys fallback-command)
     :visit 'help-result-visit
     :refresh (lambda ()
                (let ((entry (lookup-sequence view keys)))
                  (key-help-rows view keys
                                 (and (null entry)
                                      (null (rest keys))
                                      (characterp (first keys))
                                      (graphic-char-p (first keys))
                                      (find-command "self-insert")))))
     :replace t)))

(defun describe-key-command (frame)
  "Read one complete key sequence and describe its bindings without executing."
  (let ((view (current-view frame))
        (keys nil))
    (labels ((cancel ()
               (setf (frame-key-handler frame) nil
                     (frame-message frame) "Quit")
               :redraw)
             (finish (fallback)
               (setf (frame-key-handler frame) nil)
               (show-key-help frame keys fallback view))
             (handle (frame key)
               (cond
                 ((or (equal key '(:control #\g)) (eq key :escape))
                  (cancel))
                 (t
                  (setf keys (append keys (list key)))
                  (let ((entry (lookup-sequence view keys)))
                    (cond
                      ((hash-table-p entry)
                       (setf (frame-message frame) (prefix-hint entry keys frame))
                       :redraw)
                      ((consp entry)
                       (finish nil))
                      ((and (null (rest keys))
                            (characterp key)
                            (graphic-char-p key))
                       (finish (find-command "self-insert")))
                      (t
                       (finish nil))))))))
      (setf (frame-key-handler frame) #'handle
            (frame-message frame) "Describe key: ")
      :redraw)))

;;; Bindings, command lists and apropos

(defun bindings-help-rows (view)
  (let ((rows nil))
    (labels ((add (text &optional target)
               (push (result-row text target) rows)))
      (add (format nil "Context: ~A~@[ (~{~A~^, ~})~]"
                   (view-major-mode-title view)
                   (mapcar #'minor-mode-display-name (view-minor-modes view))))
      (let ((inventory (binding-inventory view)))
        (if inventory
            (progn
              (add "Bindings: active and shadowed entries in precedence order")
              (dolist (binding inventory)
                (let* ((command (binding-info-command binding))
                       (name (second-climacs-command:command-name command))
                       (reason (second-climacs-command:command-availability-reason
                                command view)))
                  (add (format nil "~A  ->  ~A  [~A]~:[~;  (shadowed)~]~@[  (unavailable: ~A)~]  — ~A"
                               (sequence-text (binding-info-keys binding))
                               name
                               (help-binding-owner-text (binding-info-mode binding))
                               (not (binding-info-active binding))
                               reason
                               (second-climacs-command:command-summary command))
                       (and (find-command name) (list :command name))))))
            (add "No bindings found"))))
    (nreverse rows)))

(defun show-bindings-help (frame)
  (let* ((view (current-view frame))
         (title (format nil "Bindings: ~A" (view-major-mode-title view))))
    (show-results frame title
                  (bindings-help-rows view)
                  :visit 'help-result-visit
                  :refresh (lambda () (bindings-help-rows view))
                  :replace t)))

(defun describe-bindings-command (frame)
  "Show effective and shadowed bindings in the current view."
  (show-bindings-help frame))

(defun command-list-rows (view)
  (let ((inventory (binding-inventory view)))
    (loop :for name :in (second-climacs-command:command-names)
          :for command = (find-command name)
          :for reason = (second-climacs-command:command-availability-reason
                         command view)
          :collect
          (result-row
           (format nil "~A~@[ (aliases: ~{~A~^, ~})~]~@[  ~{~A~^, ~}~]  [~A]  — ~A~@[  (unavailable: ~A)~]"
                   name
                   (second-climacs-command:command-aliases command)
                   (command-key-labels command inventory)
                   (help-command-modes-text command)
                   (second-climacs-command:command-summary command)
                   reason)
           (list :command name)))))

(defun show-list-commands-help (frame)
  (let ((view (help-context-view frame)))
    (show-results frame "Commands"
                  (command-list-rows view)
                  :visit 'help-result-visit
                  :refresh (lambda () (command-list-rows view))
                  :replace t)))

(defun list-commands-command (frame)
  "List public commands with bindings, modes, summaries and availability."
  (show-list-commands-help frame))

(defun apropos-matches-command-p (command pattern)
  (flet ((matches (text)
           (and (stringp text)
                (not (null (search pattern text :test #'char-equal))))))
    (or (matches (second-climacs-command:command-name command))
        (some #'matches (second-climacs-command:command-aliases command))
        (matches (second-climacs-command:command-summary command))
        (matches (second-climacs-command:command-documentation command)))))

(defun apropos-rows (pattern view)
  (let ((inventory (binding-inventory view)))
    (loop :for name :in (second-climacs-command:command-all-names)
          :for command = (find-command name)
          :for reason = (and command
                             (second-climacs-command:command-availability-reason
                              command view))
          :when (apropos-matches-command-p command pattern)
            :collect
            (result-row
             (format nil "~A~@[ (aliases: ~{~A~^, ~})~]~@[  ~{~A~^, ~}~]  — ~A~@[  [~A]~]~@[  (unavailable: ~A)~]"
                     name
                     (second-climacs-command:command-aliases command)
                     (command-key-labels command inventory)
                     (second-climacs-command:command-summary command)
                     (unless (second-climacs-command:command-interactive-p command)
                       "key-only")
                     reason)
             (list :command name)))))

(defun show-apropos-help (frame pattern)
  (let* ((pattern (string-trim '(#\Space #\Tab #\Newline #\Return) pattern))
         (view (help-context-view frame)))
    (show-results frame (format nil "Apropos: ~A" pattern)
                  (apropos-rows pattern view)
                  :visit 'help-result-visit
                  :refresh (lambda () (apropos-rows pattern view))
                  :replace t)))

(defun apropos-command (frame pattern)
  "Show commands whose names, aliases or documentation contain PATTERN."
  (show-apropos-help frame pattern))

(defun any-extended-command-command (frame)
  "Browse all public commands, including those unavailable in FRAME."
  (command-m-x frame t))

;;; Result links

(defun help-result-visit (frame target)
  "Follow a help result target to another command, key or mode description."
  (if (and (consp target) (keywordp (first target)))
      (case (first target)
        (:command
         (show-command-help frame (second target)))
        (:key
         (show-key-help frame (second target)))
        (:describe-mode
         (describe-mode-results frame))
        (t
         (setf (frame-message frame)
               (format nil "No help target for ~S" target))
         :redraw))
      (progn
        (setf (frame-message frame) "No target on this line")
        :redraw)))

;;; Command registrations

(register-command "any-extended-command" #'any-extended-command-command nil
                  :category :dispatch
                  :mutation-policy :none
                  :summary "Read any public command name, including unavailable ones"
                  :documentation "Read a public command name from completion that includes commands unavailable in the current view and show why they cannot run.")

(register-command "describe-command" #'describe-command-command
                  '((:label "Describe command: "
                     :completion :any-command
                     :validate help-validate-command-name))
                  :category :help
                  :mutation-policy :none
                  :summary "Show a command's descriptor, bindings and arguments"
                  :documentation "Prompt for a command name and show its documentation, aliases, prompt arguments, defaults, usage, examples, active and shadowed bindings, owning modes and related commands.")

(register-command "describe-key" #'describe-key-command nil
                  :category :help
                  :mutation-policy :none
                  :summary "Read a key sequence and describe its bindings without executing it"
                  :documentation "Read a complete key sequence, including prefixes and undefined keys, then show the active and shadowed bindings without executing the command.")

(register-command "where-is" #'where-is-command
                  '((:label "Where is command: "
                     :completion :any-command
                     :validate help-validate-command-name))
                  :category :help
                  :mutation-policy :none
                  :summary "Show where a command is bound, including shadowed bindings"
                  :documentation "Prompt for a command name and show its active and shadowed key bindings with their owning modes.")

(register-command "describe-bindings" #'describe-bindings-command nil
                  :category :help
                  :mutation-policy :none
                  :summary "Show effective and shadowed bindings for the current view"
                  :documentation "Show every defined key sequence in the current view, marking effective and shadowed bindings and their owning modes.")

(register-command "list-commands" #'list-commands-command nil
                  :category :help
                  :mutation-policy :none
                  :summary "List public commands with bindings, modes and availability"
                  :documentation "List public commands with their active key bindings, required modes, summaries and any reason they are unavailable in the current view.")

(register-command "apropos" #'apropos-command
                  '((:label "Apropos: "
                     :validate help-validate-apropos-pattern))
                  :category :help
                  :mutation-policy :none
                  :summary "Search commands by name and documentation"
                  :documentation "Prompt for a case-insensitive text pattern and show matching commands by name, alias, summary and documentation.")

;;; Interactive overlay example

(defparameter *quick-help-text*
  (format nil "~{~A~^~%~}"
          '("C-x C-f  open a file"
            "C-x C-s  save the current buffer"
            "C-x C-w  save the buffer under another name"
            "C-x C-c  quit the frontend UI and keep buffers for resume"
            "M-x      read a command name with completion"
            "C-g      cancel a prompt, prefix or active region"
            "C-v/M-v  scroll the editor viewport by a page"
            "M-+/-/=  manage multiple editing cursors"
            "C-s/C-r  incremental literal search"
            ""
            "The quick help itself is an overlay popup: it does not select a"
            "buffer or change the underlying window viewport, cached rows or"
            "point. Up/Down or j/k scroll one line; PgUp/PgDn or C-v/M-v"
            "scroll a page; Home/End jump to the ends; q, Escape or Return"
            "dismiss. Any other key dismisses the popup and continues normal"
            "editing in the same event.")))

(defun show-quick-help-command (frame)
  "Show a short scrollable typeout popup anchored at point."
  (show-typeout frame "Quick Help" *quick-help-text*
                :anchor :point :placement :auto :max-height 8)
  :redraw)

(register-command "show-quick-help" #'show-quick-help-command nil
                  :category :help
                  :mutation-policy :none
                  :summary "Show a scrollable quick help popup"
                  :documentation "Display a short keyboard and overlay help popup anchored at point. Up/Down or j/k scroll, PgUp/PgDn page, Home/End jump, and q/Esc/Return dismiss; other keys dismiss and continue normal editing. The underlying buffer, point, viewport, mode line and cached rows stay unchanged while the popup is visible.")
