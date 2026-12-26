(cl:in-package #:second-climacs-command)

;;; A COMMAND is backend-neutral metadata for a named editor command:
;;;
;;;   * NAME is a non-empty lowercase string used by command-line invocation;
;;;   * FUNCTION is called with the invoking frontend's context followed by
;;;     the strings acquired for PROMPTS;
;;;   * PROMPTS is the ordered list of prompt labels for required arguments.
;;;
;;; Frontends own argument acquisition and key bindings.  This system keeps
;;; the command registry and the argument-invocation protocol so terminal and
;;; other frontends can share command definitions without CLIM.

(defclass command ()
  ((%name      :initarg :name      :reader command-name)
   (%function  :initarg :function  :reader command-function)
   (%prompts   :initarg :prompts   :reader command-prompts)))

(defun command-p (object)
  (typep object 'command))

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
  function)

(defun validate-command-prompts (prompts)
  (unless (listp prompts)
    (error "Command prompts must be a list of strings, got ~S." prompts))
  (dolist (prompt prompts)
    (unless (stringp prompt)
      (error "Command prompt labels must be strings, got ~S." prompt)))
  prompts)

(defun make-command (name function &optional prompts)
  "Create a command named NAME executing FUNCTION after acquiring PROMPTS."
  (make-instance 'command
                 :name      (validate-command-name name)
                 :function  (validate-command-function function)
                 :prompts   (copy-list (validate-command-prompts prompts))))

(defvar *commands* (make-hash-table :test #'equal))

(defun register-command (name function &optional prompts)
  "Register FUNCTION under the lowercase string NAME with PROMPTS.
Re-registering NAME replaces the previous definition and returns NAME."
  (setf (gethash (validate-command-name name) *commands*)
        (make-command name function prompts))
  name)

(defun unregister-command (name)
  "Remove NAME from the command registry and return true when it existed."
  (let ((present (nth-value 1 (gethash name *commands*))))
    (remhash name *commands*)
    present))

(defun find-command (name)
  "Return the command registered under NAME, or NIL."
  (and (stringp name) (gethash name *commands*)))

(defun command-names ()
  "Return all registered command names in ascending order."
  (sort (loop :for name :being :the :hash-keys :of *commands* :collect name)
        #'string<))
