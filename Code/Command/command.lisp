(cl:in-package #:second-climacs-command)

;;; A COMMAND is backend-neutral metadata for a named editor operation:
;;;
;;;   * NAME is a non-empty lowercase string, the stable canonical name;
;;;   * ALIASES are additional lowercase names resolving to the same descriptor;
;;;   * FUNCTION is called with the invoking frontend's context followed by the
;;;     values acquired for PROMPT-SPECS (or supplied by a key binding);
;;;   * PROMPT-SPECS describes argument acquisition separately from execution:
;;;     labels, defaults, completion providers and validators; PROMPTS remains
;;;     the legacy list of labels;
;;;   * SUMMARY/DOCUMENTATION, CATEGORY, MODES/AVAILABILITY, VISIBILITY,
;;;     NUMERIC-POLICY and MUTATION-POLICY describe how frontends present,
;;;     check and safely invoke a command.
;;;
;;; Frontends own argument acquisition and key bindings.  This system keeps the
;;; command registry and the argument-invocation protocol so terminal and other
;;; frontends can share command definitions without CLIM.

(defstruct command-prompt
  "Description of one command argument prompt.

LABEL is the prompt prefix.  DEFAULT is used when an empty answer is
submitted.  COMPLETION is a frontend completion provider designator.
VALIDATE is a predicate called with the resolved answer; it may return
(VALUES OK MESSAGE)."
  (label "" :type string)
  (default nil)
  (completion nil)
  (validate nil))

(defun validate-command-name (name)
  (unless (and (stringp name)
               (plusp (length name))
               (string= name (string-downcase name)))
    (error "Command name must be a non-empty lowercase string, got ~S."
           name))
  name)

(defun validate-command-function (function)
  (unless (or (functionp function)
              (and (symbolp function) (fboundp function)))
    (error "Command function must be a function designator, got ~S."
           function))
  (coerce function 'function))

(defun validate-documentation-string (value what)
  (unless (stringp value)
    (error "Command ~A must be a string, got ~S." what value))
  value)

(defun lambda-expression-p (value)
  (and (consp value) (eq (first value) 'lambda)))

(defun validate-function-designator (value what)
  (unless (or (functionp value)
              (lambda-expression-p value)
              (and (symbolp value) (fboundp value)))
    (error "~A must be a function designator, got ~S." what value))
  (coerce value 'function))

(defun command-name-summary (name)
  "Derive a readable default summary from canonical NAME."
  (string-capitalize (substitute #\Space #\- name)))

(defun parse-command-prompt-plist (plist)
  (unless (and (listp plist) (evenp (length plist)))
    (error "Command prompt specification must be a plist, got ~S." plist))
  (let ((label nil)
        (label-supplied-p nil)
        (default nil)
        (completion nil)
        (validate nil))
    (loop :while plist
          :for key = (pop plist)
          :for value = (pop plist)
          :do (case key
                (:label
                 (setf label value label-supplied-p t))
                (:default
                 (setf default value))
                ((:completion :completion-provider)
                 (setf completion value))
                ((:validate :validator)
                 (setf validate value))
                (t
                 (error "Unknown command prompt option ~S." key))))
    (unless label-supplied-p
      (error "Command prompt specification is missing :LABEL: ~S." plist))
    (make-command-prompt :label label
                         :default default
                         :completion completion
                         :validate validate)))

(defun normalize-completion-provider (value)
  (cond ((null value) nil)
        ((lambda-expression-p value) (coerce value 'function))
        ((or (keywordp value) (symbolp value) (functionp value)) value)
        (t
         (error "Command completion provider must be a keyword or function designator, got ~S."
                value))))

(defun normalize-command-prompt (spec)
  (let ((prompt
          (cond ((stringp spec)
                 (make-command-prompt :label spec))
                ((command-prompt-p spec)
                 (copy-command-prompt spec))
                ((and (consp spec) (keywordp (first spec)))
                 (parse-command-prompt-plist spec))
                (t
                 (error "Command prompt must be a string or plist, got ~S."
                        spec)))))
    (validate-documentation-string (command-prompt-label prompt)
                                   "prompt label")
    (setf (command-prompt-completion prompt)
          (normalize-completion-provider
           (command-prompt-completion prompt)))
    (when (command-prompt-validate prompt)
      (setf (command-prompt-validate prompt)
            (validate-function-designator
             (command-prompt-validate prompt)
             "Command prompt validator")))
    prompt))

(defun normalize-command-prompts (prompts)
  (unless (listp prompts)
    (error "Command prompts must be a list, got ~S." prompts))
  (mapcar #'normalize-command-prompt prompts))

(defun validate-command-prompts (prompts)
  "Validate the legacy list of prompt labels and return it."
  (unless (listp prompts)
    (error "Command prompts must be a list of strings, got ~S." prompts))
  (dolist (prompt prompts)
    (unless (stringp prompt)
      (error "Command prompt labels must be strings, got ~S." prompt)))
  prompts)

(defun normalize-command-defaults (specs defaults)
  (unless (listp defaults)
    (error "Command defaults must be a list, got ~S." defaults))
  (when (> (length defaults) (length specs))
    (error "Command has ~D defaults for ~D prompts."
           (length defaults) (length specs)))
  (loop :for spec :in specs
        :for index :from 0
        :for top-level = (and (< index (length defaults))
                              (nth index defaults))
        :do (when (and top-level (null (command-prompt-default spec)))
              (setf (command-prompt-default spec) top-level)))
  specs)

(defun normalize-command-aliases (name aliases)
  (unless (listp aliases)
    (error "Command aliases must be a list, got ~S." aliases))
  (let ((normalized (mapcar #'validate-command-name aliases)))
    (when (/= (length normalized)
              (length (remove-duplicates normalized :test #'string=)))
      (error "Duplicate alias in ~S." aliases))
    (when (member name normalized :test #'string=)
      (error "Command alias ~S conflicts with its canonical name." name))
    normalized))

(defun normalize-command-modes (modes)
  (unless (or (null modes) (listp modes))
    (error "Command modes must be a list, got ~S." modes))
  (mapcar (lambda (mode)
            (etypecase mode
              (keyword mode)
              (symbol (intern (string-upcase (symbol-name mode)) :keyword))
              (string (intern (string-upcase mode) :keyword))))
          modes))

(defun normalize-policy (value default what)
  (let ((policy (or value default)))
    (unless (or (keywordp policy)
                (stringp policy)
                (and (symbolp policy) policy))
      (error "Command ~A must be a symbol, keyword or string, got ~S."
             what policy))
    (cond ((keywordp policy) policy)
          ((stringp policy) (intern (string-upcase policy) :keyword))
          (t (intern (string-upcase (symbol-name policy)) :keyword)))))

(defun normalize-command-visibility (visibility interactive-p interactive-supplied-p)
  (cond
    (visibility
     (unless (member visibility '(:interactive :key-only :internal))
       (error "Command visibility must be :INTERACTIVE, :KEY-ONLY or :INTERNAL, got ~S."
              visibility))
     visibility)
    (interactive-supplied-p
     (if interactive-p :interactive :internal))
    (t :interactive)))

(defclass command ()
  ((%name              :initarg :name              :reader command-name)
   (%aliases           :initarg :aliases           :reader command-aliases)
   (%function          :initarg :function          :reader command-function)
   (%prompt-specs      :initarg :prompt-specs      :reader command-prompt-specs)
   (%defaults          :initarg :defaults          :reader command-defaults)
   (%summary           :initarg :summary           :reader command-summary)
   (%documentation     :initarg :documentation     :reader command-documentation)
   (%category          :initarg :category          :reader command-category)
   (%completion        :initarg :completion        :reader command-completion)
   (%modes             :initarg :modes             :reader command-modes)
   (%availability      :initarg :availability      :reader command-availability)
   (%visibility        :initarg :visibility        :reader command-visibility)
   (%numeric-policy    :initarg :numeric-policy    :reader command-numeric-policy)
   (%mutation-policy   :initarg :mutation-policy   :reader command-mutation-policy)))

(defun command-p (object)
  (typep object 'command))

(defun command-prompts (command)
  "Return the ordered prompt labels of COMMAND."
  (mapcar #'command-prompt-label (command-prompt-specs command)))

(defun command-interactive-p (command)
  "Return true when COMMAND is offered for extended-command invocation."
  (eq (command-visibility command) :interactive))

(defgeneric command-context-modes (context)
  (:documentation
   "Return the mode keywords active in frontend CONTEXT for availability.")
  (:method (context)
    (declare (ignore context))
    nil))

(defun normalize-mode-keyword (mode)
  (etypecase mode
    (keyword mode)
    (symbol (intern (string-upcase (symbol-name mode)) :keyword))
    (string (intern (string-upcase mode) :keyword))))

(defun format-command-mode-name (mode)
  (case mode
    (:common-lisp "Common Lisp")
    (:fundamental "Fundamental")
    (t (string-capitalize (substitute #\Space #\-
                                      (string-downcase (symbol-name mode)))))))

(defgeneric command-availability-status (command context)
  (:documentation
   "Return (VALUES AVAILABLE-P REASON) for COMMAND in frontend CONTEXT."))

(defmethod command-availability-status ((command command) context)
  (let ((availability (command-availability command)))
    (when availability
      (multiple-value-bind (ok reason)
          (handler-case (funcall availability context)
            (error (condition)
              (values nil (princ-to-string condition))))
        (unless ok
          (return-from command-availability-status
            (values nil
                    (if (stringp reason)
                        reason
                        (format nil "Command unavailable: ~A"
                                (command-name command))))))))
    (let ((required (command-modes command))
          (active (mapcar #'normalize-mode-keyword
                          (command-context-modes context))))
      (when (and required
                 (not (some (lambda (mode)
                              (member (normalize-mode-keyword mode) active))
                            required)))
        (return-from command-availability-status
          (values nil
                  (format nil "Command requires ~{~A~^ or ~} mode"
                          (mapcar #'format-command-mode-name required))))))
    (values t nil)))

(defun command-availability-reason (command context)
  "Return NIL when COMMAND is available in CONTEXT, otherwise a message."
  (multiple-value-bind (available reason)
      (command-availability-status command context)
    (unless available reason)))

(defun command-available-p (command context)
  "Return true when COMMAND may run in CONTEXT."
  (multiple-value-bind (available reason)
      (command-availability-status command context)
    (declare (ignore reason))
    available))

(defun make-command (name function &rest options)
  "Create a command named NAME executing FUNCTION after acquiring arguments.

The legacy form accepts PROMPTS as an optional third positional argument.
Keyword options may also be supplied: :PROMPTS/:PROMPT-SPECS (strings or
prompt plists), :DEFAULTS, :ALIASES, :SUMMARY, :DOCUMENTATION, :CATEGORY,
:COMPLETION, :MODES, :AVAILABILITY, :VISIBILITY, :INTERACTIVE/:INTERACTIVE-P,
:NUMERIC-POLICY and :MUTATION-POLICY.  Prompt specifications are validated
and collected separately from command execution."
  (let ((prompts nil)
        (prompts-supplied-p nil)
        (defaults nil)
        (defaults-supplied-p nil)
        (aliases nil)
        (aliases-supplied-p nil)
        (summary nil)
        (documentation nil)
        (category nil)
        (category-supplied-p nil)
        (completion nil)
        (modes nil)
        (availability nil)
        (visibility nil)
        (visibility-supplied-p nil)
        (interactive-p nil)
        (interactive-supplied-p nil)
        (numeric-policy nil)
        (mutation-policy nil))
    (declare (ignore prompts-supplied-p aliases-supplied-p
                     defaults-supplied-p category-supplied-p
                     visibility-supplied-p interactive-supplied-p))
    (labels ((set-option (key value)
               (case key
                 ((:prompts :prompt-specs)
                  (setf prompts value prompts-supplied-p t))
                 (:defaults
                  (setf defaults value defaults-supplied-p t))
                 (:aliases
                  (setf aliases value aliases-supplied-p t))
                 (:summary
                  (setf summary value))
                 (:documentation
                  (setf documentation value))
                 (:category
                  (setf category value category-supplied-p t))
                 ((:completion :completion-provider)
                  (setf completion value))
                 ((:modes :mode-availability)
                  (setf modes value))
                 (:availability
                  (setf availability value))
                 (:visibility
                  (setf visibility value visibility-supplied-p t))
                 ((:interactive :interactive-p)
                  (setf interactive-p value interactive-supplied-p t))
                 ((:numeric-policy :numeric)
                  (setf numeric-policy value))
                 ((:mutation-policy :mutation)
                  (setf mutation-policy value))
                 (t
                  (error "Unknown command option ~S." key))))
             (parse-keyword-options (plist)
               (unless (evenp (length plist))
                 (error "Command options must be a keyword plist, got ~S."
                        options))
               (loop :while plist
                     :for key = (pop plist)
                     :for value = (pop plist)
                     :do (unless (keywordp key)
                           (error "Command option names must be keywords, got ~S."
                                  key))
                         (set-option key value))))
      (cond
        ((null options))
        ((keywordp (first options))
         (parse-keyword-options options))
        (t
         (setf prompts (first options)
               prompts-supplied-p t)
         (parse-keyword-options (rest options)))))
    (let* ((canonical-name (validate-command-name name))
           (validated-function (validate-command-function function))
           (specs (normalize-command-prompts prompts))
           (effective-defaults
             (progn (normalize-command-defaults specs defaults)
                    (mapcar #'command-prompt-default specs)))
           (effective-aliases (normalize-command-aliases canonical-name aliases))
           (effective-summary
             (if summary
                 (validate-documentation-string summary "summary")
                 (command-name-summary canonical-name)))
           (effective-documentation
             (if documentation
                 (validate-documentation-string documentation "documentation")
                 effective-summary))
           (effective-category
             (if category-supplied-p
                 (progn
                   (unless (or (keywordp category)
                               (stringp category)
                               (and (symbolp category) category))
                     (error "Command category must be a symbol, keyword or string, got ~S."
                            category))
                   category)
                 :general))
           (effective-modes (normalize-command-modes modes))
           (effective-availability
             (when availability
               (validate-function-designator availability
                                             "Command availability predicate")))
           (effective-visibility
             (normalize-command-visibility visibility interactive-p
                                           interactive-supplied-p))
           (effective-numeric-policy
             (normalize-policy numeric-policy :unsupported "numeric policy"))
           (effective-mutation-policy
             (normalize-policy mutation-policy :unspecified "mutation policy"))
           (completion-from-specs
             (let ((first-completion
                     (and specs (command-prompt-completion (first specs)))))
               (when (and first-completion
                          (every (lambda (spec)
                                   (equal first-completion
                                          (command-prompt-completion spec)))
                                 specs))
                 first-completion)))
           (completion-value
             (normalize-completion-provider
              (or completion completion-from-specs))))
      (make-instance 'command
                     :name canonical-name
                     :aliases effective-aliases
                     :function validated-function
                     :prompt-specs specs
                     :defaults effective-defaults
                     :summary effective-summary
                     :documentation effective-documentation
                     :category effective-category
                     :completion completion-value
                     :modes effective-modes
                     :availability effective-availability
                     :visibility effective-visibility
                     :numeric-policy effective-numeric-policy
                     :mutation-policy effective-mutation-policy))))

(defvar *commands* (make-hash-table :test #'equal))
(defvar *aliases* (make-hash-table :test #'equal))

(defun remove-aliases-for (canonical-name)
  (let ((to-remove ()))
    (maphash (lambda (alias target)
               (when (string= target canonical-name)
                 (push alias to-remove)))
             *aliases*)
    (dolist (alias to-remove)
      (remhash alias *aliases*))))

(defun register-command (name function &rest options)
  "Register FUNCTION under the lowercase string NAME with OPTIONS.
Re-registering NAME replaces the previous definition and its aliases, then
returns NAME."
  (let* ((command (apply #'make-command name function options))
         (canonical (command-name command))
         (aliases (command-aliases command)))
    (when (gethash canonical *aliases*)
      (error "Command name ~S is already registered as an alias." canonical))
    (dolist (alias aliases)
      (when (gethash alias *commands*)
        (error "Command alias ~S conflicts with a canonical command name."
               alias))
      (let ((target (gethash alias *aliases*)))
        (when (and target (not (string= target canonical)))
          (error "Command alias ~S is already registered for ~S."
                 alias target))))
    (remove-aliases-for canonical)
    (setf (gethash canonical *commands*) command)
    (dolist (alias aliases)
      (setf (gethash alias *aliases*) canonical))
    canonical))

(defun unregister-command (name)
  "Remove NAME (or an alias) and its aliases from the registry.
Return true when a command existed."
  (let ((command (find-command name)))
    (if command
        (let ((canonical (command-name command)))
          (remhash canonical *commands*)
          (remove-aliases-for canonical)
          t)
        nil)))

(defun find-command (name)
  "Return the command registered under NAME or an alias, or NIL."
  (when (stringp name)
    (or (gethash name *commands*)
        (let ((canonical (gethash name *aliases*)))
          (and canonical (gethash canonical *commands*))))))

(defun command-all-names ()
  "Return all canonical command names in ascending order."
  (sort (loop :for name :being :the :hash-keys :of *commands* :collect name)
        #'string<))

(defun command-names ()
  "Return all interactive canonical command names in ascending order."
  (remove-if-not (lambda (name)
                   (command-interactive-p (gethash name *commands*)))
                 (command-all-names)))

(defun command-registry-issues ()
  "Return a list of registry invariant violations, or NIL when coherent."
  (let ((issues ()))
    (flet ((issue (format-control &rest arguments)
             (push (apply #'format nil format-control arguments) issues)))
      (maphash (lambda (canonical command)
                 (unless (string= canonical (command-name command))
                   (issue "Command key ~S does not match descriptor name ~S."
                          canonical (command-name command)))
                 (unless (command-interactive-p command)
                   (unless (member (command-visibility command)
                                   '(:key-only :internal))
                     (issue "Command ~A has invalid visibility ~S."
                            canonical (command-visibility command))))
                 (unless (and (stringp (command-summary command))
                              (plusp (length (command-summary command))))
                   (issue "Command ~A has no summary." canonical))
                 (unless (and (stringp (command-documentation command))
                              (plusp (length (command-documentation command))))
                   (issue "Command ~A has no documentation." canonical))
                 (unless (keywordp (command-mutation-policy command))
                   (issue "Command ~A has no mutation policy." canonical))
                 (unless (keywordp (command-numeric-policy command))
                   (issue "Command ~A has no numeric policy." canonical))
                 (dolist (alias (command-aliases command))
                   (when (string= alias canonical)
                     (issue "Command ~A lists its canonical name as alias."
                            canonical))
                   (when (gethash alias *commands*)
                     (issue "Alias ~A conflicts with a canonical command."
                            alias))
                   (let ((target (gethash alias *aliases*)))
                     (unless (and target (string= target canonical))
                       (issue "Alias ~A does not resolve to ~A."
                              alias canonical)))))
               *commands*)
      (maphash (lambda (alias target)
                 (let ((command (gethash target *commands*)))
                   (cond ((null command)
                          (issue "Alias ~A targets missing command ~A."
                                 alias target))
                         ((not (member alias (command-aliases command)
                                       :test #'string=))
                          (issue "Alias ~A is not listed by ~A."
                                 alias target)))))
               *aliases*))
    (sort issues #'string<)))
