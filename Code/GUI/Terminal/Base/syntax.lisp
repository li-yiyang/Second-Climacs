;;;; syntax.lisp --- Common Lisp syntax views, highlighting and commands.

(in-package #:second-climacs-term-base)

;;; View classes and extension dispatch

(defclass common-lisp-terminal-view (terminal-view)
  ((%syntax-decorations :initform nil :accessor syntax-decoration-cache)
   (%syntax-decorations-time :initform nil :accessor syntax-decoration-time)
   (%syntax-decorations-analyzer :initform nil :accessor syntax-decoration-analyzer)
   (%syntax-decorations-range :initform nil :accessor syntax-decoration-line-range)
   (%syntax-decorations-valid-p :initform nil :accessor syntax-decoration-valid-p)))

(register-terminal-view-class "lisp" 'common-lisp-terminal-view)
(register-terminal-view-class "asd" 'common-lisp-terminal-view)

(defmethod make-view-analyzer ((class (eql 'common-lisp-terminal-view)) buffer)
  (setf (core:buffer-analyzer buffer)
        (make-instance 'incrementalist:analyzer :buffer buffer)))

(defmethod core:view-name ((view common-lisp-terminal-view))
  "Common Lisp")

;;; Analyzer update hook for terminal views

(defmethod core:update-view-from-analyzer ((view terminal-view)
                                           (analyzer incrementalist:analyzer))
  ;; The analyzer was updated by CORE:UPDATE-ANALYZER before this method.
  (declare (ignore view analyzer))
  nil)

;;; Explicit mode switching

(defmethod second-climacs-syntax-common-lisp:set-common-lisp-mode
    ((view terminal-view))
  (let* ((buffer (view-buffer view))
         (existing (core:analyzer view))
         (analyzer (if (and (typep existing 'incrementalist:analyzer)
                            (eq (incrementalist:buffer existing) buffer))
                       existing
                       (make-instance 'incrementalist:analyzer :buffer buffer)))
         (changed-p nil))
    (unless (typep view 'common-lisp-terminal-view)
      (change-class view 'common-lisp-terminal-view)
      (setf changed-p t))
    (unless (eq (core:analyzer view) analyzer)
      (reinitialize-instance view :analyzer analyzer)
      (setf changed-p t))
    (setf (second-climacs-syntax-common-lisp:buffer-analyzer buffer) analyzer)
    (when changed-p
      (invalidate-syntax-decorations view))
    view))

(defun set-common-lisp-mode (view)
  "Put VIEW into Common Lisp mode, preserving its buffer and view metadata."
  (second-climacs-syntax-common-lisp:set-common-lisp-mode view))

;;; Syntax decorations

(defun invalidate-syntax-decorations (view)
  (setf (syntax-decoration-cache view) nil
        (syntax-decoration-time view) nil
        (syntax-decoration-analyzer view) nil
        (syntax-decoration-line-range view) nil
        (syntax-decoration-valid-p view) nil)
  view)

(defun keyword-package-p (package-name)
  (and (stringp package-name) (string= package-name "KEYWORD")))

(defun common-lisp-package-p (package-name)
  (and (stringp package-name) (string= package-name "COMMON-LISP")))

(defun wad-syntax-face (wad)
  (cond
    ((typep wad 'incrementalist:comment-wad) :syntax-comment)
    ((typep wad 'incrementalist:ignored-wad) :syntax-ignored)
    ((or (typep wad 'incrementalist:labeled-object-definition-wad)
         (typep wad 'incrementalist:labeled-object-reference-wad))
     nil)
    ((typep wad 'incrementalist:cst-wad)
     (let ((raw (concrete-syntax-tree:raw wad)))
       (cond
         ((numberp raw) :syntax-number)
         ((stringp raw) :syntax-string)
         ((typep raw 'incrementalist:existing-symbol-token)
          (let ((package (incrementalist:package-name raw)))
            (when (or (common-lisp-package-p package)
                      (keyword-package-p package))
              :syntax-keyword)))
         ((typep raw 'incrementalist:non-existing-package-symbol-token)
          :diagnostic-error)
         ((typep raw 'incrementalist:non-existing-symbol-token)
          (when (keyword-package-p (incrementalist:package-name raw))
            :syntax-keyword))
         (t nil))))
    (t nil)))

(defun wad-skips-children-p (wad)
  (or (typep wad 'incrementalist:comment-wad)
      (typep wad 'incrementalist:ignored-wad)
      (typep wad 'incrementalist:text-wad)
      (and (typep wad 'incrementalist:atom-wad)
           (let ((raw (concrete-syntax-tree:raw wad)))
             (or (null raw)
                 (numberp raw)
                 (stringp raw)
                 (typep raw 'incrementalist:symbol-token))))))

(defun syntax-decoration-range (start-line start-column end-line end-column)
  (when (or (< start-line end-line)
            (and (= start-line end-line) (< start-column end-column)))
    (cons (cons start-line start-column) (cons end-line end-column))))

(defun wad-range (wad)
  (let ((start-line (incrementalist:absolute-start-line wad)))
    (syntax-decoration-range start-line
                             (incrementalist:start-column wad)
                             (+ start-line (incrementalist:height wad))
                             (incrementalist:end-column wad))))

(defun decoration-line-range ()
  "Return :ALL, (START-LINE . END-LINE), or NIL for an empty visible range.
*DECORATION-LINES* defaults to :ALL; any list, including the empty list of
a prompt-only or zero-row body, restricts analysis to those rows."
  (cond
    ((eq *decoration-lines* :all) :all)
    ((null *decoration-lines*) nil)
    ((consp *decoration-lines*)
     (let ((min nil) (max nil))
       (dolist (row *decoration-lines*)
         (let ((line (logical-line-source
                      (physical-line-logical-line row))))
           (setf min (if min (min min line) line)
                 max (if max (max max line) line))))
       (cons min max)))
    (t :all)))

(defun wad-intersects-line-range-p (wad min-line max-line)
  (let* ((start-line (incrementalist:absolute-start-line wad))
         (end-line (+ start-line (incrementalist:height wad)))
         (end-column (incrementalist:end-column wad)))
    (and (or (null max-line) (<= start-line max-line))
         (or (null min-line)
             (> end-line min-line)
             (and (= end-line min-line) (plusp end-column))))))

(defun collect-syntax-decorations (analyzer range)
  (when (null range)
    (return-from collect-syntax-decorations nil))
  (let ((decorations ())
        (seen-errors (make-hash-table :test #'eq))
        (min-line (and (consp range) (car range)))
        (max-line (and (consp range) (cdr range))))
    (labels ((add-range (wad face priority)
               (when (wad-intersects-line-range-p wad min-line max-line)
                 (let ((range (wad-range wad)))
                   (when range
                     (push (make-decoration :start (car range)
                                            :end (cdr range)
                                            :face face
                                            :priority priority)
                           decorations)))))
             (add-errors (wad)
               (dolist (error (incrementalist:errors wad))
                 (when (and (typep error 'incrementalist:error-wad)
                            (not (gethash error seen-errors)))
                   (setf (gethash error seen-errors) t)
                   (add-range error :diagnostic-error 5))))
             (walk (wad)
               (when (wad-intersects-line-range-p wad min-line max-line)
                 (add-errors wad)
                 (let ((face (wad-syntax-face wad)))
                   (when face
                     (add-range wad face
                                (if (eq face :diagnostic-error) 5 0))))
                 (unless (wad-skips-children-p wad)
                   (dolist (child (incrementalist:children wad))
                     (when (typep child 'incrementalist:wad)
                       (walk child)))))))
      (if (eq range :all)
          (incrementalist:map-wads (lambda (wad) (walk wad))
                                   (incrementalist:cache analyzer))
          (let ((min-line (car range)) (max-line (cdr range)))
            (incrementalist:map-wads (lambda (wad) (walk wad))
                                     (incrementalist:cache analyzer)
                                     :start-line min-line
                                     :end-line max-line))))
    ;; MAP-WADS visits top-level wads in reverse buffer order; reverse
    ;; the accumulated pushes so containing wads precede their children.
    (nreverse decorations)))

(defun syntax-decorations (view)
  "Return cached syntax decorations for VIEW, recomputing after edits or
when the visible line range changes. A NIL range for an empty body caches
and returns NIL without collecting full-buffer decorations."
  (let* ((buffer (view-buffer view))
         (analyzer (core:analyzer view)))
    (when (and buffer
               (typep analyzer 'incrementalist:analyzer)
               (eq (incrementalist:buffer analyzer) buffer))
      (let ((time (c:current-time buffer))
            (range (decoration-line-range)))
        (if (and (syntax-decoration-valid-p view)
                 (eq analyzer (syntax-decoration-analyzer view))
                 (eql time (syntax-decoration-time view))
                 (equal range (syntax-decoration-line-range view)))
            (syntax-decoration-cache view)
            (if (null range)
                (progn
                  (setf (syntax-decoration-cache view) nil
                        (syntax-decoration-time view) time
                        (syntax-decoration-analyzer view) analyzer
                        (syntax-decoration-line-range view) nil
                        (syntax-decoration-valid-p view) t)
                  nil)
                (handler-case
                    (progn
                      (incrementalist:update analyzer)
                      (let ((decorations
                              (collect-syntax-decorations analyzer range)))
                        (setf (syntax-decoration-cache view) decorations
                              (syntax-decoration-time view) time
                              (syntax-decoration-analyzer view) analyzer
                              (syntax-decoration-line-range view) range
                              (syntax-decoration-valid-p view) t)
                        decorations))
                  (error () nil))))))))

(defmethod view-decorations :around ((view common-lisp-terminal-view))
  (let ((inherited (call-next-method))
        (syntax (syntax-decorations view)))
    (cond ((null syntax) inherited)
          ((null inherited) syntax)
          (t (append syntax inherited)))))

;;; Syntax operations

(defun perform-syntax-edit (frame operation &rest arguments)
  (if (typep (core:analyzer (current-view frame)) 'incrementalist:analyzer)
      (apply #'perform-edit frame operation arguments)
      (progn (setf (frame-message frame) "Command requires Common Lisp mode")
             :redraw)))

(defun com-forward-expression (frame)
  (perform-syntax-edit frame 'edit:move text.editing.expression:expression :forward))

(defun com-backward-expression (frame)
  (perform-syntax-edit frame 'edit:move text.editing.expression:expression :backward))

(defun com-forward-toplevel-expression (frame)
  (perform-syntax-edit frame 'edit:move text.editing.expression:toplevel-expression :forward))

(defun com-backward-toplevel-expression (frame)
  (perform-syntax-edit frame 'edit:move text.editing.expression:toplevel-expression :backward))

(defun com-mark-expression (frame)
  (perform-syntax-edit frame 'edit:mark-object text.editing.expression:expression :forward))

(defun com-raise-expression (frame)
  (perform-syntax-edit frame 'text.editing.expression:raise text.editing.expression:expression :forward))

(defun com-splice-expression (frame)
  (perform-syntax-edit frame 'text.editing.expression:splice text.editing.expression:expression :forward))

(defun com-split-expression (frame)
  (perform-syntax-edit frame 'text.editing.expression:split text.editing.expression:expression))

(defun com-split-toplevel-expression (frame)
  (perform-syntax-edit frame 'text.editing.expression:split text.editing.expression:toplevel-expression))

(defun com-join-expressions (frame)
  (perform-syntax-edit frame 'text.editing.expression:join text.editing.expression:expression))

(defun com-eject-expression-forward (frame)
  (perform-syntax-edit frame 'second-climacs-syntax-common-lisp:eject-forward
                       text.editing.expression:expression))

(defun com-eject-expression-backward (frame)
  (perform-syntax-edit frame 'text.editing.expression:eject text.editing.expression:expression :backward))

(defun com-absorb-expression-forward (frame)
  (perform-syntax-edit frame 'text.editing.expression:absorb text.editing.expression:expression :forward))

(defun com-absorb-expression-backward (frame)
  (perform-syntax-edit frame 'text.editing.expression:absorb text.editing.expression:expression :backward))

(defun com-delete-semi-line-or-expressions (frame)
  (perform-syntax-edit frame 'text.editing.expression:delete-semi-line-or-expressions :forward))

(defun com-fill-paragraph (frame)
  (let ((analyzer (core:analyzer (current-view frame))))
    (when (typep analyzer 'incrementalist:analyzer)
      (incrementalist:update analyzer))
    (perform-syntax-edit frame 'second-climacs-syntax-common-lisp:fill-paragraph analyzer)))

(defun com-fundamental-mode (frame)
  (let* ((view (current-view frame)) (buffer (view-buffer view)))
    (when (typep view 'common-lisp-terminal-view)
      (change-class view 'terminal-view
                    :analyzer (make-instance 'core:null-analyzer :buffer buffer))
      (setf (core:buffer-analyzer buffer) nil))
    (setf (frame-message frame) "Fundamental mode"))
  :redraw)

(defun com-common-lisp-mode (frame)
  (set-common-lisp-mode (core:view (current-window frame)))
  (setf (frame-message frame) "Common Lisp mode")
  :redraw)

;;; Command table

(defvar *common-lisp-command-table* nil)

(defun populate-common-lisp-command-table (table)
  (register-command "forward-expression" #'com-forward-expression)
  (register-command "backward-expression" #'com-backward-expression)
  (register-command "forward-toplevel-expression"
                    #'com-forward-toplevel-expression)
  (register-command "backward-toplevel-expression"
                    #'com-backward-toplevel-expression)
  (register-command "mark-expression" #'com-mark-expression)
  (register-command "raise-expression" #'com-raise-expression)
  (register-command "splice-expression" #'com-splice-expression)
  (register-command "split-expression" #'com-split-expression)
  (register-command "split-toplevel-expression"
                    #'com-split-toplevel-expression)
  (register-command "join-expressions" #'com-join-expressions)
  (register-command "eject-expression-forward"
                    #'com-eject-expression-forward)
  (register-command "eject-expression-backward"
                    #'com-eject-expression-backward)
  (register-command "absorb-expression-forward"
                    #'com-absorb-expression-forward)
  (register-command "absorb-expression-backward"
                    #'com-absorb-expression-backward)
  (register-command "delete-semi-line-or-expressions"
                    #'com-delete-semi-line-or-expressions)
  (register-command "fill-paragraph" #'com-fill-paragraph)
  (register-command "common-lisp-mode" #'com-common-lisp-mode)
  (register-command "fundamental-mode" #'com-fundamental-mode)
  (flet ((expression-command (name operation &rest arguments)
           (register-command name
                             (lambda (frame)
                               (apply #'perform-syntax-edit frame operation
                                      text.editing.expression:expression arguments)))))
    (expression-command "transpose-expressions" 'transpose-neighbors)
    (expression-command "delete-expression" 'edit:delete :forward)
    (expression-command "backward-delete-expression" 'edit:delete :backward)
    (expression-command "upcase-expression" 'edit:change-case :forward :up)
    (expression-command "downcase-expression" 'edit:change-case :forward :down)
    (expression-command "capitalize-expression" 'edit:change-case :forward :capital))
  (register-command "mark-toplevel-expression"
                    (lambda (frame)
                      (perform-syntax-edit frame 'edit:mark-object
                                           text.editing.expression:toplevel-expression :forward)))
  (bind-key table '((:meta (:control #\t))) "transpose-expressions")
  (bind-key table '((:meta (:control #\d))) "delete-expression")
  (bind-key table '((:meta (:control #\f))) 'com-forward-expression)
  (bind-key table '((:meta (:control #\b))) 'com-backward-expression)
  (bind-key table '((:meta (:control #\e))) 'com-forward-toplevel-expression)
  (bind-key table '((:meta (:control #\a))) 'com-backward-toplevel-expression)
  (bind-key table '((:meta (:control #\@))) 'com-mark-expression)
  (bind-key table '((:meta #\r)) 'com-raise-expression)
  (bind-key table '((:meta #\s)) 'com-splice-expression)
  (bind-key table '((:meta #\S)) 'com-split-expression)
  (bind-key table '((:meta (:control #\s))) 'com-split-toplevel-expression)
  (bind-key table '((:meta #\J)) 'com-join-expressions)
  (bind-key table '((:control :left)) 'com-eject-expression-forward)
  (bind-key table '((:control :right)) 'com-absorb-expression-forward)
  (bind-key table '((:meta (:control #\k))) "delete-expression")
  (bind-key table '((:meta #\q)) 'com-fill-paragraph)
  table)

(defun common-lisp-command-table ()
  "Return the shared command table for terminal Common Lisp views."
  *common-lisp-command-table*)

(setf *common-lisp-command-table*
      (populate-common-lisp-command-table (make-command-table *global-table*)))

(defmethod view-command-table ((view common-lisp-terminal-view))
  (or (%view-command-table view) (common-lisp-command-table)))
