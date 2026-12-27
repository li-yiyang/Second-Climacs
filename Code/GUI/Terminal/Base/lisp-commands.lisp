;;;; lisp-commands.lisp --- L milestone evaluation, introspection and compilation commands.

(in-package #:second-climacs-term-base)

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

;;; Command helpers

(defun lisp-call-in-view-package (frame function)
  "Run FUNCTION while *PACKAGE* names FRAME's buffer package.
The backend reports values in the caller's package, so bind it around the
whole command including report formatting."
  (let ((*package* (view-current-package (current-view frame))))
    (funcall function)))

(defun lisp-validate-expression (value)
  (if (and (stringp value)
           (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       value))))
      (values t nil)
      (values nil "expression is required")))

(defun lisp-point-line-text (frame)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (line (c:find-line buffer (c:line-number point)))
         (text (coerce (c:items line) 'string))
         (index (max 0 (min (c:index point) (length text)))))
    (values text index)))

(defun lisp-symbol-token-at-point (frame)
  "Return the symbol token containing or adjacent to point without reading it."
  (multiple-value-bind (text index) (lisp-point-line-text frame)
    (labels ((delimiter-p (position)
               (or (< position 0) (>= position (length text))
                   (symbol-delimiter-p (char text position)))))
      ;; A token under point, or immediately before it.
      (let* ((end (if (and (< index (length text))
                           (not (delimiter-p index)))
                      (let ((position index))
                        (loop :while (and (< position (length text))
                                          (not (delimiter-p position)))
                              :do (incf position))
                        position)
                      index))
             (start end))
        (loop :while (and (plusp start) (not (delimiter-p (1- start))))
              :do (decf start))
        (when (< start end)
          (return-from lisp-symbol-token-at-point (subseq text start end))))
      ;; Point just after a token or closing delimiter.
      (let ((position index))
        (loop :while (and (plusp position)
                          (member (char text (1- position))
                                  '(#\Space #\Tab #\Newline #\Return
                                    #\) #\] #\} #\' #\" #\;)))
              :do (decf position))
        (let ((end position) (start position))
          (loop :while (and (plusp start) (not (delimiter-p (1- start))))
                :do (decf start))
          (when (< start end)
            (return-from lisp-symbol-token-at-point
              (subseq text start end)))))
      ;; Point just before a token or opening delimiter.
      (let ((position index))
        (loop :while (and (< position (length text))
                          (member (char text position)
                                  '(#\Space #\Tab #\Newline #\Return
                                    #\( #\[ #\{ #\' #\` #\, #\")))
              :do (incf position))
        (let ((start position) (end position))
          (loop :while (and (< end (length text)) (not (delimiter-p end)))
                :do (incf end))
          (when (< start end)
            (subseq text start end)))))))

(defun lisp-resolve-symbol (frame &optional designator)
  "Resolve DESIGNATOR or source text at point with FIND-SYMBOL.
No Lisp reader or evaluator runs on user input."
  (cond ((and designator (symbolp designator)) designator)
        ((and designator (not (stringp designator)))
         (error "Expected a symbol name, got ~S" designator))
        (t
         (let* ((token (if designator
                           (string-trim '(#\Space #\Tab #\Newline #\Return)
                                        designator)
                           (lisp-symbol-token-at-point frame)))
                (view (current-view frame)))
           (when (or (null token) (zerop (length token)))
             (error "No symbol at point"))
           (multiple-value-bind (package-designator display-prefix
                                 symbol-prefix external-only-p)
               (parse-symbol-token token)
             (declare (ignore display-prefix external-only-p))
             (let ((package (if package-designator
                                (or (find-package
                                     (string-upcase package-designator))
                                    (error "No such package: ~A"
                                           package-designator))
                                (view-current-package view))))
               (multiple-value-bind (symbol status)
                   (find-symbol symbol-prefix package)
                 (unless status
                   (multiple-value-setq (symbol status)
                     (find-symbol (string-upcase symbol-prefix) package)))
                 (if status
                     symbol
                     (error "No symbol ~A in package ~A"
                            symbol-prefix (package-name package))))))))))

(defun lisp-introspect-lambda-list (symbol)
  "Return SYMBOL's arglist through optional implementation introspection."
  #+sbcl
  (handler-case
      (progn
        (unless (find-package "SB-INTROSPECT")
          (require :sb-introspect))
        (let* ((package (find-package "SB-INTROSPECT"))
               (function (and package
                              (find-symbol "FUNCTION-LAMBDA-LIST" package))))
          (when (and function (fboundp function))
            (funcall function symbol))))
    (error () nil))
  #+miser
  (handler-case
      (multiple-value-bind (lambda-list known)
          (miser-ext:function-lambda-list symbol)
        (when known lambda-list))
    (error () nil))
  #-(or sbcl miser)
  (progn symbol nil))

(defun lisp-symbol-arglist (symbol)
  (unless (or (fboundp symbol)
              (macro-function symbol)
              (special-operator-p symbol))
    (error "~S is not a function or macro" symbol))
  (let ((lambda-list (lisp-introspect-lambda-list symbol)))
    (unless lambda-list
      (error "No arglist available for ~S" symbol))
    lambda-list))

(defun lisp-symbol-documentation-for-kinds (symbol kinds)
  "Return (KIND DOCUMENTATION) entries for SYMBOL in KINDS."
  (let ((entries nil))
    (dolist (kind kinds)
      (let ((documentation
              (handler-case (documentation symbol kind)
                (error () nil))))
        (when (and (stringp documentation) (plusp (length documentation)))
          (push (list kind documentation) entries))))
    (nreverse entries)))

(defun lisp-symbol-documentation (symbol)
  (lisp-symbol-documentation-for-kinds
   symbol
   '(function variable type structure compiler-macro method-combination)))

;;; Definition and cross-reference introspection

(defun line-column-in-prefix (prefix)
  (let ((line 0) (column 0))
    (loop :for character :across prefix
          :do (if (char= character #\Newline)
                  (progn (incf line) (setf column 0))
                  (incf column)))
    (cons line column)))

(defun character-offset-line-column (content offset)
  (let ((position (max 0 (min (or offset 0) (length content)))))
    ;; Source records may point at whitespace before a form.
    (loop :while (and (< position (length content))
                      (member (char content position)
                              '(#\Space #\Tab #\Newline #\Return)))
          :do (incf position))
    (line-column-in-prefix (subseq content 0 position))))

#+miser
(defun offset-line-column (content offset byte-offset-p)
  (if byte-offset-p
      (handler-case
          (let* ((octets (miser-ext:string-to-octets content))
                 (limit (max 0 (min (or offset 0) (length octets))))
                 (char-offset (length (miser-ext:octets-to-string octets :end limit))))
            (character-offset-line-column content char-offset))
        (error () (cons 0 0)))
      (character-offset-line-column content offset)))

#-miser
(defun offset-line-column (content offset byte-offset-p)
  (declare (ignore byte-offset-p))
  (character-offset-line-column content offset))

(defun definition-source-location (source offset &key (byte-offset-p nil))
  "Return a LOCATION for SOURCE at 0-based OFFSET, or NIL when unavailable."
  (handler-case
      (when (and source (or (stringp source) (pathnamep source)))
        (let* ((pathname (pathname source))
               (true (or (safe-probe-file pathname)
                         (safe-probe-file
                          (merge-pathnames pathname *default-pathname-defaults*)))))
          (when (and true (not (directory-pathname-p true)))
            (let* ((content (read-file-string true))
                   (position (offset-line-column content offset byte-offset-p)))
              (make-location :path true
                             :position position
                             :fingerprint (content-fingerprint content))))))
    (error () nil)))

(defun same-source-location-p (left right)
  (and (equal (location-path left) (location-path right))
       (equal (location-position left) (location-position right))))

#+sbcl
(defun sbcl-definition-source-location (source)
  (handler-case
      (let ((pathname (sb-introspect:definition-source-pathname source))
            (offset (sb-introspect:definition-source-character-offset source)))
        (when pathname
          (definition-source-location pathname (or offset 0))))
    (error () nil)))

#+sbcl
(defun implementation-definition-locations (symbol)
  (let ((locations '()))
    (dolist (kind '(:variable :constant :type :macro :function :generic-function
                    :setf-expander :structure :condition :class))
      (ignore-errors
        (dolist (source (sb-introspect:find-definition-sources-by-name symbol kind))
          (let ((location (sbcl-definition-source-location source)))
            (when location
              (pushnew location locations :test #'same-source-location-p))))))
    (nreverse locations)))

#+sbcl
(defun implementation-xref (type symbol)
  (let ((function (ecase type
                    (:calls 'sb-introspect:who-calls)
                    (:sets 'sb-introspect:who-sets)
                    (:references 'sb-introspect:who-references))))
    (if (fboundp function)
        (mapcar (lambda (entry)
                  (cons (car entry) (sbcl-definition-source-location (cdr entry))))
                (funcall function symbol))
        :not-implemented)))

#+miser
(defun miser-definition-location (source offset)
  (definition-source-location source offset :byte-offset-p t))

#+miser
(defun implementation-definition-locations (symbol)
  (let ((locations '()))
    (flet ((add (object kind)
             (ignore-errors
               (multiple-value-bind (source offset)
                   (if kind
                       (miser-ext:definition-source object kind)
                       (miser-ext:definition-source object))
                 (let ((location (and source (miser-definition-location source offset))))
                   (when location
                     (pushnew location locations :test #'same-source-location-p)))))))
      (add symbol nil)
      (dolist (kind '(:function :macro :generic-function :variable :constant
                      :class :structure :condition :type :setf-expander))
        (add symbol kind))
      (let ((class (ignore-errors (find-class symbol nil))))
        (when class (add class nil))))
    (nreverse locations)))

#+miser
(defun miser-xref-function (name)
  (let ((symbol (find-symbol name "MISER-EXT")))
    (and symbol (fboundp symbol) (symbol-function symbol))))

#+miser
(defun implementation-xref (type symbol)
  (let ((function (ecase type
                    (:calls (miser-xref-function "WHO-CALLS"))
                    (:sets (miser-xref-function "WHO-SETS"))
                    (:references (miser-xref-function "WHO-REFERENCES")))))
    (if function
        (mapcar (lambda (name)
                  (cons name
                        (ignore-errors
                          (multiple-value-bind (source offset)
                              (miser-ext:definition-source name)
                            (and source (miser-definition-location source offset))))))
                (funcall function symbol))
        :not-implemented)))

#-(or sbcl miser)
(defun implementation-definition-locations (symbol)
  (declare (ignore symbol))
  :not-implemented)

#-(or sbcl miser)
(defun implementation-xref (type symbol)
  (declare (ignore type symbol))
  :not-implemented)

(defun source-entry-text (name location)
  (if location
      (let ((position (or (location-position location) (cons 0 0))))
        (format nil "~S  ~A:~D:~D"
                name (namestring (location-path location))
                (1+ (car position)) (1+ (cdr position))))
      (format nil "~S  (no source location)" name)))

(defun show-source-entries (frame title entries)
  (show-results
   frame title
   (mapcar (lambda (entry)
             (result-row (source-entry-text (car entry) (cdr entry)) (cdr entry)))
           entries)
   :visit #'visit-location))

;;; Evaluation, expansion and introspection

(defun com-eval-expression (frame expression)
  "Evaluate prompts-supplied EXPRESSION in the buffer's package."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (execute-lisp frame "Eval expression"
                   (lambda () (evaluate-source-forms expression))))))

(defun com-eval-last-expression (frame)
  "Evaluate the last complete expression before point."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (run-source-command frame :last :eval "Eval last expression"))))

(defun com-arglist (frame &optional designator)
  "Show the argument list for DESIGNATOR or the symbol at point."
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (arglist (lisp-symbol-arglist symbol)))
           (execute-lisp frame "Arglist"
                         (lambda () (values (list symbol arglist)))
                         :prefix "Arglist:"))))
    (error (condition)
      (report-evaluation-error frame "Arglist" condition))))

(defun com-documentation (frame &optional designator)
  "Show documentation for DESIGNATOR or the symbol at point."
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (entries (lisp-symbol-documentation symbol)))
           (execute-lisp frame "Documentation"
                         (lambda ()
                           (if entries
                               (values (list* symbol entries))
                               (error "~S is not documented" symbol)))
                         :prefix "Documentation:"))))
    (error (condition)
      (report-evaluation-error frame "Documentation" condition))))

(defun com-describe-variable (frame &optional designator)
  "Show Lisp variable documentation for DESIGNATOR or the symbol at point."
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (entries (lisp-symbol-documentation-for-kinds
                          symbol '(variable))))
           (execute-lisp frame "Describe variable"
                         (lambda ()
                           (if entries
                               (values (list* symbol entries))
                               (error "~S is not documented as a variable"
                                      symbol)))
                         :prefix "Documentation:"))))
    (error (condition)
      (report-evaluation-error frame "Describe variable" condition))))

(defun com-describe-function (frame &optional designator)
  "Show Lisp function documentation for DESIGNATOR or the symbol at point."
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (entries (lisp-symbol-documentation-for-kinds
                          symbol '(function))))
           (execute-lisp frame "Describe function"
                         (lambda ()
                           (if entries
                               (values (list* symbol entries))
                               (error "~S is not documented as a function"
                                      symbol)))
                         :prefix "Documentation:"))))
    (error (condition)
      (report-evaluation-error frame "Describe function" condition))))

(defun com-find-definition (frame &optional designator)
  "Go to the definition of DESIGNATOR or the symbol at point."
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (locations (implementation-definition-locations symbol)))
           (cond ((eq locations :not-implemented)
                  (error "Finding definitions is not supported on ~A"
                         (lisp-implementation-type)))
                 ((null locations)
                  (error "No definition found for ~S" symbol))
                 ((null (rest locations))
                  (visit-location frame (first locations)))
                 (t
                  (show-source-entries
                   frame (format nil "Definitions: ~A" symbol)
                   (mapcar (lambda (location) (cons symbol location)) locations)))))))
    (error (condition)
      (report-evaluation-error frame "Find definition" condition))))

(defun com-xref (frame type name designator)
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda ()
         (let* ((symbol (lisp-resolve-symbol frame designator))
                (entries (implementation-xref type symbol)))
           (if (eq entries :not-implemented)
               (error "~A is not available on ~A" name (lisp-implementation-type))
               (show-source-entries frame (format nil "~A: ~A" name symbol) entries)))))
    (error (condition)
      (report-evaluation-error frame name condition))))

(defun com-who-sets (frame &optional designator)
  "Show locations where DESIGNATOR or the symbol at point is set."
  (com-xref frame :sets "WHO-SETS" designator))

(defun com-who-references (frame &optional designator)
  "Show locations where DESIGNATOR or the symbol at point is referenced."
  (com-xref frame :references "WHO-REFERENCES" designator))

(defun com-who-calls (frame &optional designator)
  "Show functions and macro expanders that call DESIGNATOR or the symbol at point."
  (com-xref frame :calls "WHO-CALLS" designator))

(defun com-macroexpand-1 (frame)
  "Show one macroexpansion step for the expression at point."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (run-source-command frame :expression :macroexpand-1 "Macroexpand 1"))))

(defun com-macroexpand (frame)
  "Show the fully macroexpanded expression at point."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (run-source-command frame :expression :macroexpand "Macroexpand"))))

;;; Compilation, reports and diagnostics

(defun com-compile-region (frame)
  "Compile the active region without loading its definitions."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (run-source-command frame :region :compile "Compile region"))))

(defun com-compile-buffer (frame)
  "Compile the current buffer without loading its definitions."
  (lisp-call-in-view-package
   frame
   (lambda ()
     (run-source-command frame :buffer :compile "Compile buffer"))))

(defun lisp-compile-visited-file-command (frame load-p label)
  (handler-case
      (lisp-call-in-view-package
       frame
       (lambda () (compile-visited-file frame load-p)))
    (error (condition)
      (report-evaluation-error frame label condition))))

(defun com-compile-file (frame)
  "Compile the visited file without loading it."
  (lisp-compile-visited-file-command frame nil "Compile file"))

(defun com-compile-and-load (frame)
  "Compile and explicitly load the visited file."
  (lisp-compile-visited-file-command frame t "Compile and load"))

(defun com-show-lisp-output (frame)
  "Show the retained Lisp report in a read-only result view."
  (handler-case (show-lisp-report frame)
    (error (condition)
      (report-evaluation-error frame "Lisp output" condition))))

(defun com-next-diagnostic (frame)
  "Visit the next retained source diagnostic."
  (handler-case (step-diagnostic frame 1)
    (error (condition)
      (report-evaluation-error frame "Next diagnostic" condition))))

(defun com-previous-diagnostic (frame)
  "Visit the previous retained source diagnostic."
  (handler-case (step-diagnostic frame -1)
    (error (condition)
      (report-evaluation-error frame "Previous diagnostic" condition))))

;;; Command registrations

(register-command "eval-expression" #'com-eval-expression
                  '((:label "Eval expression: "
                     :validate lisp-validate-expression))
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Evaluate forms read from the minibuffer"
                  :documentation "Prompt for Common Lisp forms, evaluate them in the current buffer's package, and retain multiple values, output, warnings and errors in the Lisp output view. Example: M-x eval-expression (values 1 2 3)")

(register-command "eval-last-expression" #'com-eval-last-expression nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Evaluate the last expression before point"
                  :documentation "Evaluate the last top-level expression ending before point in the current buffer's package and retain output and values in the Lisp output view. Example: place point after (list 1 2) and run M-x eval-last-expression")

(register-command "arglist" #'com-arglist nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show a function or macro argument list"
                  :documentation "Resolve the symbol at point with FIND-SYMBOL and show its argument list using optional implementation introspection without evaluating source text. Example: place point on LIST in (list 1 2) and run M-x arglist")

(register-command "documentation" #'com-documentation nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show documentation for the symbol at point"
                  :documentation "Resolve the symbol at point with FIND-SYMBOL and show its function, variable, type or other documentation without evaluating source text. Example: place point on a documented symbol and run M-x documentation")

(register-command "describe-variable" #'com-describe-variable nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show Lisp documentation for a variable"
                  :documentation "Resolve the symbol at point with FIND-SYMBOL and show its Common Lisp variable documentation without evaluating source text. Example: place point on *STANDARD-OUTPUT* and press C-h v")

(register-command "describe-function" #'com-describe-function nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show Lisp documentation for a function"
                  :documentation "Resolve the symbol at point with FIND-SYMBOL and show its Common Lisp function documentation without evaluating source text. Example: place point on CAR and press C-h f")

(register-command "find-definition" #'com-find-definition nil
                  :aliases '("go-to-definition")
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Go to the definition of the symbol at point"
                  :documentation "Resolve the symbol at point with FIND-SYMBOL and visit its definition using implementation-specific source information. Multiple definitions open a result list. Example: place point on a symbol and press C-h d")

(register-command "who-sets" #'com-who-sets nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show where a variable is set"
                  :documentation "Resolve the symbol at point and list locations where it is assigned using implementation-specific cross-reference data. Example: place point on a variable and press C-h s")

(register-command "who-references" #'com-who-references nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show where a variable is referenced"
                  :documentation "Resolve the symbol at point and list locations where it is referenced using implementation-specific cross-reference data. Example: place point on a variable and press C-h r")

(register-command "who-calls" #'com-who-calls nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show callers of a function or macro"
                  :documentation "Resolve the symbol at point and list functions or macro expanders that call it using implementation-specific cross-reference data. Example: place point on a function name and press C-h c")

(register-command "macroexpand-1" #'com-macroexpand-1 nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Show one macroexpansion step for the expression at point"
                  :documentation "Macroexpand the expression at point once in the current buffer's package and retain the expansion in the Lisp output view. Example: place point at the start of (when t 1) and run M-x macroexpand-1")

(register-command "macroexpand" #'com-macroexpand nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Show the fully macroexpanded expression at point"
                  :documentation "Repeatedly macroexpand the expression at point in the current buffer's package and retain the expansion and expanded flag in the Lisp output view. Example: place point at the start of a nested macro call and run M-x macroexpand")

(register-command "compile-region" #'com-compile-region nil
                  :category :compilation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Compile the active region without loading it"
                  :documentation "Compile the active region in a private temporary file and discard the artifact. Definitions are not installed; use eval-region or compile-and-load to load them. Example: select a defun and run M-x compile-region")

(register-command "compile-buffer" #'com-compile-buffer nil
                  :category :compilation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Compile the current buffer without loading it"
                  :documentation "Compile the current buffer text in a private temporary file and discard the artifact. Definitions are not installed; warnings and errors are retained with the submitted source range. Example: run M-x compile-buffer")

(register-command "compile-file" #'com-compile-file nil
                  :category :compilation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Compile the visited file without loading it"
                  :documentation "Compile the visited file on disk, offering to save or cancel first when the buffer is modified. Compilation does not load definitions. Example: visit a Lisp file and run M-x compile-file")

(register-command "compile-and-load" #'com-compile-and-load nil
                  :category :compilation
                  :modes '(:common-lisp)
                  :mutation-policy :external
                  :summary "Compile and explicitly load the visited file"
                  :documentation "Compile the visited file on disk, offering to save or cancel first when the buffer is modified, then explicitly load the compiled artifact to install its definitions. Example: visit a Lisp file and run M-x compile-and-load")

(register-command "show-lisp-output" #'com-show-lisp-output nil
                  :category :evaluation
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Show the retained Lisp evaluation and compilation report"
                  :documentation "Open the retained values, output, warnings and errors in a read-only result view; quit returns to the source. Example: run M-x eval-expression then M-x show-lisp-output")

(register-command "next-diagnostic" #'com-next-diagnostic nil
                  :category :diagnostics
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Visit the next retained source diagnostic"
                  :documentation "Advance through retained compiler warnings and errors and visit their recorded source range, refusing stale locations after edits. Example: run M-x compile-buffer then M-x next-diagnostic")

(register-command "previous-diagnostic" #'com-previous-diagnostic nil
                  :category :diagnostics
                  :modes '(:common-lisp)
                  :mutation-policy :none
                  :summary "Visit the previous retained source diagnostic"
                  :documentation "Move backward through retained compiler warnings and errors and visit their recorded source range, refusing stale locations after edits. Example: run M-x compile-buffer then M-x previous-diagnostic")


;;; Lisp mode key bindings for documentation lookup

(bind-key (common-lisp-command-table)
          '((:control #\h) #\v) "describe-variable")
(bind-key (common-lisp-command-table)
          '((:control #\h) #\f) "describe-function")
(bind-key (common-lisp-command-table)
          '((:control #\h) #\d) "find-definition")
(bind-key (common-lisp-command-table)
          '((:control #\h) #\s) "who-sets")
(bind-key (common-lisp-command-table)
          '((:control #\h) #\r) "who-references")
(bind-key (common-lisp-command-table)
          '((:control #\h) #\c) "who-calls")
