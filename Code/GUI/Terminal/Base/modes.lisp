;;;; modes.lisp --- Mode lifecycle and effective keymaps.
(in-package #:second-climacs-term-base)

(defstruct minor-mode name title table major (priority 0) activate deactivate)
(defvar *minor-modes* (make-hash-table))

(defun register-minor-mode (name title &key table major (priority 0) activate deactivate)
  "Register a keyword mode. Hooks take the view; DEACTIVATE must tolerate
partial activation. Maps contain only local bindings, without a parent."
  (check-type name keyword)
  (when (and table (gethash *parent-key* table))
    (error "Minor mode maps must not inherit global bindings."))
  (setf (gethash name *minor-modes*)
        (make-minor-mode :name name :title title :table table :major major
                         :priority priority :activate activate :deactivate deactivate)))

(defun minor-mode-definition (name)
  (or (gethash name *minor-modes*) (error "Unknown minor mode: ~A" name)))

(defun minor-precedes-p (a b)
  (let ((x (minor-mode-priority (minor-mode-definition a)))
        (y (minor-mode-priority (minor-mode-definition b))))
    (if (= x y) (string< a b) (> x y))))

(defun set-minor-mode (view name enabled)
  (let* ((mode (minor-mode-definition name))
         (required (minor-mode-major mode))
         (active (view-minor-modes view))
         (on (member name active)))
    (cond ((and enabled (not on))
           (when (and required (not (eq required (major-mode view))))
             (error "~A requires ~A mode" (minor-mode-title mode) required))
           (handler-case
               (when (minor-mode-activate mode) (funcall (minor-mode-activate mode) view))
             (error (condition)
               (when (minor-mode-deactivate mode) (funcall (minor-mode-deactivate mode) view))
               (error condition)))
           (setf (view-minor-modes view)
                 (sort (cons name (copy-list active)) #'minor-precedes-p))
           (dismiss-view-completion view))
          ((and (not enabled) on)
           (when (minor-mode-deactivate mode) (funcall (minor-mode-deactivate mode) view))
           (setf (view-minor-modes view) (remove name active))
           (dismiss-view-completion view)))
    view))

(defun minor-mode-active-p (view name)
  "Return true when minor mode NAME is active in VIEW."
  (and (member name (view-minor-modes view)) t))

(defun minor-mode-target-enabled-p (view name argument)
  "Resolve ARGUMENT for minor mode NAME in VIEW.
NIL toggles the current state, a positive integer enables, zero disables,
and :ENABLE or :DISABLE select an explicit state."
  (cond ((null argument) (not (minor-mode-active-p view name)))
        ((eq argument :enable) t)
        ((eq argument :disable) nil)
        ((integerp argument) (plusp argument))
        (t (error "Minor mode argument must be NIL, an integer, :ENABLE or :DISABLE, got ~S."
                  argument))))

(defun register-mode-command (name function &key modes prompts category
                              (mutation-policy :buffer) summary documentation
                              table key bindings aliases)
  "Register NAME with REGISTER-COMMAND and optional mode-local keymaps.
MODES restricts availability to the given mode keywords.  TABLE and KEY bind
one key sequence in a mode table; BINDINGS is a list of
(TABLE KEY &optional ARGUMENTS) lists for additional local bindings.
ALIASES are passed to REGISTER-COMMAND.  Return NAME."
  (register-command name function prompts
                    :modes modes
                    :aliases aliases
                    :category (or category :editing)
                    :mutation-policy mutation-policy
                    :summary summary
                    :documentation documentation)
  (when (and table key)
    (bind-key table key name))
  (dolist (binding bindings)
    (destructuring-bind (binding-table binding-key &optional arguments) binding
      (if arguments
          (apply #'bind-key binding-table binding-key name arguments)
          (bind-key binding-table binding-key name))))
  name)

(defun transition-major-mode (view class defaults)
  "Keep document and cursor identity, and undo a failed analyzer or mode change."
  (when (eq (class-of view) (find-class class)) (return-from transition-major-mode view))
  (dismiss-view-completion view)
  (let* ((buffer (view-buffer view)) (old-class (class-of view))
         (analyzer (core:analyzer view)) (old-buffer-analyzer (core:buffer-analyzer buffer))
         (active (view-minor-modes view)))
    (handler-case
        (progn
          (dolist (name active) (set-minor-mode view name nil))
          (setf (core:buffer-analyzer buffer) nil)
          (change-class view class :analyzer (make-view-analyzer class buffer))
          ;; Explicit per-view overrides survive a major mode change.
          (dolist (name active)
            (unless (minor-mode-major (minor-mode-definition name))
              (set-minor-mode view name t)))
          (dolist (name defaults) (set-minor-mode view name t)))
      (error (condition)
        (dolist (name (view-minor-modes view)) (set-minor-mode view name nil))
        (unless (eq old-class (class-of view))
          (change-class view old-class :analyzer analyzer))
        (setf (core:buffer-analyzer buffer) old-buffer-analyzer)
        (dolist (name active) (set-minor-mode view name t))
        (error condition)))
    view))

(defun view-key-layers (view)
  "Highest precedence first; also the source for describe-key and where-is."
  (append (loop for name in (view-minor-modes view)
                for map = (minor-mode-table (minor-mode-definition name))
                when map collect (cons name map))
          (loop for map = (view-command-table view) then (gethash *parent-key* map)
                while map collect (cons (if (eq map *global-table*) :global (major-mode view)) map))))

(defun overlay-keymap (upper lower)
  ;; Only materialize shared prefixes; no lower map is mutated.
  (let ((result (make-command-table lower)))
    (maphash (lambda (key entry)
               (unless (eq key *parent-key*)
                 (let ((under (effective-key-entry lower key)))
                   (setf (gethash key result)
                         (if (and (hash-table-p entry) (hash-table-p under))
                             (overlay-keymap entry under) entry))))) upper)
    result))

(defun effective-view-table (view)
  (let ((table (view-command-table view)))
    (dolist (name (reverse (view-minor-modes view)) table)
      (let ((map (minor-mode-table (minor-mode-definition name))))
        (when map (setf table (overlay-keymap map table)))))))
