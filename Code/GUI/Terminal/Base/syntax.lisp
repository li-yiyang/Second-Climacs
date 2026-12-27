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

(defmethod major-mode ((view common-lisp-terminal-view)) :common-lisp)

(defmethod initialize-instance :after ((view common-lisp-terminal-view) &key)
  (set-minor-mode view :paredit t))

;;; Analyzer update hook for terminal views

(defmethod core:update-view-from-analyzer ((view terminal-view)
                                           (analyzer incrementalist:analyzer))
  ;; The analyzer was updated by CORE:UPDATE-ANALYZER before this method.
  (declare (ignore view analyzer))
  nil)

;;; Explicit mode switching

(defmethod second-climacs-syntax-common-lisp:set-common-lisp-mode
    ((view terminal-view))
  (transition-major-mode view 'common-lisp-terminal-view '(:paredit)))

(defun set-common-lisp-mode (view)
  "Put VIEW into Common Lisp mode, preserving its buffer and view metadata."
  (second-climacs-syntax-common-lisp:set-common-lisp-mode view))

(defun set-lisp-mode (view)
  "Compatibility alias for SET-COMMON-LISP-MODE."
  (set-common-lisp-mode view))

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
    (if (typep analyzer 'incrementalist:analyzer)
        (progn
          (incrementalist:update analyzer)
          (perform-syntax-edit frame 'second-climacs-syntax-common-lisp:fill-paragraph analyzer))
        (progn (setf (frame-message frame) "Command requires Lisp mode")
               :redraw))))

(defun com-lisp-mode (frame)
  (set-common-lisp-mode (core:view (current-window frame)))
  (setf (frame-message frame) "Lisp mode")
  :redraw)

(defun com-common-lisp-mode (frame)
  "Compatibility alias for COM-LISP-MODE."
  (com-lisp-mode frame))

;;; Symbol and package completion

(defun symbol-delimiter-p (character)
  (or (member character '(#\Space #\Tab #\Newline #\Return
                          #\( #\) #\" #\; #\, #\' #\` #\[ #\] #\{ #\}
                          #\#))
      (not (graphic-char-p character))))

(defun symbol-token-start (text index)
  (declare (type string text)
           (type (integer 0 *) index))
  (let ((start (min index (length text))))
    (loop :while (and (plusp start)
                      (not (symbol-delimiter-p (char text (1- start)))))
          :do (decf start))
    start))

(defun parse-symbol-token (token)
  "Return (VALUES PACKAGE-DESIGNATOR DISPLAY-PREFIX SYMBOL-PREFIX EXTERNAL-ONLY-P)."
  (declare (type string token))
  (let ((last-colon (position #\: token :from-end t)))
    (if (null last-colon)
        (values nil "" token nil)
        (let* ((double-p (and (plusp last-colon)
                              (char= (char token (1- last-colon)) #\:)))
               (package-end (if double-p (1- last-colon) last-colon))
               (package-part (subseq token 0 package-end))
               (display-prefix (subseq token 0 (1+ last-colon)))
               (symbol-prefix (subseq token (1+ last-colon))))
          (values (if (zerop (length package-part))
                      "KEYWORD"
                      package-part)
                  display-prefix
                  symbol-prefix
                  (and (not double-p)
                       (plusp (length package-part))))))))

(defun view-current-package (view)
  "Use the last real top-level IN-PACKAGE at or before point, as navigation does."
  (let ((name (source-package-name view (source-position (edit:point (view-buffer view))))))
    (or (find-package name) (find-package "COMMON-LISP-USER"))))

(defun package-completion-names (package external-only-p)
  (let ((seen (make-hash-table :test #'equal))
        (names ()))
    (flet ((add (symbol)
             (let ((name (symbol-name symbol)))
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (push name names)))))
      (if external-only-p
          (do-external-symbols (symbol package) (add symbol))
          (do-symbols (symbol package) (add symbol))))
    names))

(defun adapt-completion-case (typed name)
  (cond ((every #'lower-case-p typed) (string-downcase name))
        ((every #'upper-case-p typed) (string-upcase name))
        ((some #'upper-case-p typed) name)
        (t (string-downcase name))))

(defun symbol-completion-candidates (view token)
  (multiple-value-bind (package-designator display-prefix symbol-prefix external-only-p)
      (parse-symbol-token token)
    (let ((package (if package-designator
                       (find-package (string-upcase package-designator))
                       (view-current-package view))))
      (when package
        (let ((upper-prefix (string-upcase symbol-prefix))
              (result ()))
          (dolist (name (package-completion-names package external-only-p))
            (when (string-prefix-p upper-prefix name)
              (push (concatenate 'string
                                 display-prefix
                                 (adapt-completion-case symbol-prefix name))
                    result)))
          (sort result #'string<))))))

(defun common-lisp-token-character-p (character)
  "Return true when CHARACTER can continue a Common Lisp symbol token."
  (not (symbol-delimiter-p character)))

(defun common-lisp-completion-provider (frame)
  "Return a completion context for the Lisp symbol or package token at point.
Package-qualified tokens retain their package prefix in candidates and
replacements; the current package is used for unqualified tokens."
  (let* ((view (current-view frame))
         (cursor (current-cursor frame))
         (buffer (c:buffer cursor))
         (line (c:line-number cursor))
         (index (c:index cursor))
         (text (coerce (c:items (c:find-line buffer line)) 'string))
         (start (symbol-token-start text index))
         (token (subseq text start index)))
    (make-completion-context
     :token token
     :start start
     :end index
     :candidates (when (plusp (length token))
                   (symbol-completion-candidates view token))
     :title "Completions"
     :subject "symbol"
     :token-character-p #'common-lisp-token-character-p)))

(defmethod completion-at-point-provider ((view common-lisp-terminal-view))
  #'common-lisp-completion-provider)

(defun complete-symbol (frame)
  "Complete the Common Lisp symbol or package-qualified symbol at point.
Multiple candidates open the selectable point completion popup; a unique
match inserts immediately."
  (let* ((view (current-view frame))
         (analyzer (core:analyzer view)))
    (if (not (typep analyzer 'incrementalist:analyzer))
        (progn
          (setf (frame-message frame) "Command requires Common Lisp mode")
          :redraw)
        (completion-at-point frame #'common-lisp-completion-provider))))

;;; Paredit delimiter editing

(defun paredit-insert-paren-pair (cursor)
  "Insert () around CURSOR.
Separate the pair from following non-whitespace text with a space, but do
not add a space before a closing delimiter: inserting ( before ) in
\(defun foo |\) must produce \(defun foo (|)\), not \(defun foo (|) \).
The final cursor stays between the inserted delimiters."
  (edit:insert-item cursor #\()
  (edit:insert-item cursor #\))
  (let ((next (unless (c:end-of-line-p cursor)
                (c:item-after cursor))))
    (when (and next
               (not (edit:whitespacep next))
               (not (member next '(#\) #\] #\} #\" #\|))))
      (edit:insert-item cursor #\Space)
      (c:backward-item cursor)))
  (c:backward-item cursor))

(defun com-paredit-open-paren (frame)
  (perform-edit frame 'paredit-insert-paren-pair))

(defun com-paredit-close-paren (frame)
  (handler-case
      (perform-edit frame 'edit:move-past-closing-delimiter #\)
                          :whitespace :move-past)
    (edit:no-closing-delimiter-error ()
      (perform-edit frame 'edit:insert-item #\)))))

(defun com-paredit-double-quote (frame)
  (perform-edit frame 'edit:move-past-closing-delimiter-or-insert-delimiter-pair #\"))

(defun com-paredit-vertical-line (frame)
  (perform-edit frame 'edit:move-past-closing-delimiter-or-insert-delimiter-pair #\|))

(defun paredit-delete-callback (direction)
  (lambda (cursor obstacle)
    (ecase obstacle
      (:outside
       (edit:move cursor edit:item direction))
      (:inside
       (edit:delete cursor edit:item (edit:opposite-direction direction))))))

(defun com-paredit-delete-forward (frame)
  (perform-edit frame 'edit:delete-delimiter-pair-or-item :forward
                :if-not-empty (paredit-delete-callback :forward)))

(defun com-paredit-delete-backward (frame)
  (perform-edit frame 'edit:delete-delimiter-pair-or-item :backward
                :if-not-empty (paredit-delete-callback :backward)))

(defun com-surround-expression (frame opening)
  (perform-syntax-edit frame 'edit:surround-with-delimiter-pair
                       text.editing.expression:expression :forward opening
                       :count 1))

(defun com-surround-expression-parens (frame)
  (com-surround-expression frame #\())

(defun com-surround-expression-double-quote (frame)
  (com-surround-expression frame #\"))

(defun com-surround-expression-vertical-line (frame)
  (com-surround-expression frame #\|))

;;; Common Lisp evaluation and loading

(defun buffer-line-text (buffer line)
  (coerce (c:items (c:find-line buffer line)) 'string))

(defun source-position-before-p (left right)
  (or (< (car left) (car right))
      (and (= (car left) (car right)) (< (cdr left) (cdr right)))))

(defun buffer-range-text (buffer start end)
  (when (source-position-before-p end start)
    (rotatef start end))
  (let* ((start-line (car start)) (start-column (cdr start))
         (end-line (car end)) (end-column (cdr end)))
    (with-output-to-string (output)
      (if (= start-line end-line)
          (let* ((text (buffer-line-text buffer start-line))
                 (lo (max 0 (min start-column (length text))))
                 (hi (max lo (min end-column (length text)))))
            (write-string (subseq text lo hi) output))
          (let* ((first (buffer-line-text buffer start-line))
                 (lo (max 0 (min start-column (length first)))))
            (write-string (subseq first lo) output)
            (write-char #\Newline output)
            (loop :for line :from (1+ start-line) :below end-line
                  :do (write-string (buffer-line-text buffer line) output)
                      (write-char #\Newline output))
            (let* ((last (buffer-line-text buffer end-line))
                   (hi (max 0 (min end-column (length last)))))
              (write-string (subseq last 0 hi) output)))))))

(defun current-buffer-position (cursor)
  (cons (c:line-number cursor) (c:index cursor)))

(defun expression-node-p (expression)
  (not (or (typep expression 'incrementalist:comment-wad)
           (typep expression 'incrementalist:ignored-wad)
           (typep expression 'incrementalist:text-wad))))

(defun top-level-expression-containing-point (buffer point)
  (let ((outermost nil))
    (text.editing.expression:map-expressions-containing-cursor
     (lambda (expression)
       (when (expression-node-p expression)
         (setf outermost expression)))
     point :ast
     :start-relation '<= :end-relation '<)
    outermost))

(defun expression-source-text (buffer expression)
  (multiple-value-bind (start-line start-column end-line end-column)
      (text.editing.expression:range expression)
    (buffer-range-text buffer
                       (cons start-line start-column)
                       (cons end-line end-column))))

(defun read-source-form (source)
  (with-input-from-string (input source)
    (read input nil :eof)))

(defun evaluate-source-forms (source)
  (with-input-from-string (input source)
    (loop with eof = (gensym) with results = nil
          for form = (read input nil eof) until (eq form eof)
          do (setf results (multiple-value-list (eval form)))
          finally (return (values-list results)))))

(defun format-evaluation-value (value)
  (let ((*print-length* 8)
        (*print-level* 4)
        (*print-circle* t)
        (*print-pretty* nil))
    (prin1-to-string value)))

(defun sanitize-terminal-message (text)
  (declare (type string text))
  (with-output-to-string (output)
    (loop :for character :across text
          :for count :from 0
          :while (< count 300)
          :do (write-char (if (member character '(#\Newline #\Return #\Tab))
                              #\Space
                              character)
                          output))))

(defun report-evaluation-error (frame prefix condition)
  (setf (frame-message frame)
        (sanitize-terminal-message
         (format nil "~A: ~A" prefix condition)))
  :redraw)



(defun ensure-common-lisp-view (frame)
  (let ((view (current-view frame)))
    (and (typep (core:analyzer view) 'incrementalist:analyzer) view)))

(defun com-eval-defun (frame) (run-source-command frame :defun :eval "Eval defun"))
(defun com-eval-region (frame) (run-source-command frame :region :eval "Eval region"))
(defun com-eval-buffer (frame) (run-source-command frame :buffer :eval "Eval buffer"))

(defun compile-defun-form (form)
  (unless (and (consp form) (eq (first form) 'cl:defun))
    (error "Compile defun requires a defun form"))
  (destructuring-bind (name lambda-list &body body) (rest form)
    (multiple-value-bind (function warnings-p failure-p)
        (compile name `(lambda ,lambda-list ,@body))
      (declare (ignore warnings-p))
      (if failure-p
          (error "Compilation failed for ~A" name)
          function))))

(defun com-compile-defun (frame) (run-source-command frame :defun :compile-defun "Compile defun"))

(defun load-file-from-path (frame path-input &optional base-directory)
  (let ((pathname (resolve-file-pathname
                   path-input
                   (or base-directory
                       (view-file-directory (current-view frame))))))
    (if pathname
        (execute-lisp frame "Load file" (lambda () (load pathname :verbose nil :print nil))
                      :prefix "Loaded")
        (progn (setf (frame-message frame) "Quit") :redraw))))

(defun com-load-file (frame)
  (if (null (ensure-common-lisp-view frame))
      (progn
        (setf (frame-message frame) "Command requires Common Lisp mode")
        :redraw)
      (let* ((base (view-file-directory (current-view frame)))
             (initial (directory-prompt-initial base)))
        (prompt-string
         frame "Load file: "
         (lambda (input) (load-file-from-path frame input base))
         initial
         :completion :path
         :base-directory base))))

;;; Incremental indentation

(defun indentation-error-message (frame label condition)
  (setf (frame-message frame)
        (sanitize-terminal-message (format nil "~A: ~A" label condition)))
  :redraw)

(defun active-region-line-range (view)
  (let* ((buffer (view-buffer view))
         (site (edit:site buffer))
         (mark (edit:mark site)))
    (unless (and mark (edit:mark-active-p site))
      (error "No active region"))
    (let ((start (current-buffer-position mark))
          (end (current-buffer-position (edit:point site))))
      (when (source-position-before-p end start)
        (rotatef start end))
      (let ((start-line (car start))
            (end-line (car end))
            (end-column (cdr end)))
        (when (and (> end-line start-line) (zerop end-column))
          (decf end-line))
        (values start-line end-line)))))

(defun indent-line-at-number (frame cache line-number)
  (edit:with-cloned-cursor (cursor (current-cursor frame))
    (edit:move-cursor-to-line cursor line-number 0)
    (second-climacs-syntax-common-lisp:indent-line cache cursor)))

(defun com-indent-line (frame)
  (let ((view (ensure-common-lisp-view frame)))
    (if (null view)
        (progn
          (setf (frame-message frame) "Command requires Common Lisp mode")
          :redraw)
        (handler-case
            (let ((analyzer (core:analyzer view)))
              (incrementalist:update analyzer)
              (second-climacs-syntax-common-lisp:indent-line
               (incrementalist:cache analyzer) (current-cursor frame))
              (setf (window-follow-p (current-window frame)) t)
              :redraw)
          (error (condition)
            (indentation-error-message frame "Indent line" condition))))))

(defun com-indent-region (frame)
  (let ((view (ensure-common-lisp-view frame)))
    (if (null view)
        (progn
          (setf (frame-message frame) "Command requires Common Lisp mode")
          :redraw)
        (handler-case
            (multiple-value-bind (start-line end-line)
                (active-region-line-range view)
              (let ((analyzer (core:analyzer view)))
                (loop :for line :from start-line :to end-line
                      :do (incrementalist:update analyzer)
                          (indent-line-at-number
                           frame (incrementalist:cache analyzer) line))
                (setf (window-follow-p (current-window frame)) t)
                :redraw))
          (error (condition)
            (indentation-error-message frame "Indent region" condition))))))

(defun com-indent-buffer (frame)
  (let ((view (ensure-common-lisp-view frame)))
    (if (null view)
        (progn
          (setf (frame-message frame) "Command requires Common Lisp mode")
          :redraw)
        (handler-case
            (let ((analyzer (core:analyzer view))
                  (count (c:line-count (view-buffer view))))
              (loop :for line :below count
                    :do (incrementalist:update analyzer)
                        (indent-line-at-number
                         frame (incrementalist:cache analyzer) line))
              (setf (window-follow-p (current-window frame)) t)
              :redraw)
          (error (condition)
            (indentation-error-message frame "Indent buffer" condition))))))

;;; Command table

(defvar *common-lisp-command-table* nil)

(defun register-common-lisp-command (name function &optional prompts &rest options)
  (apply #'register-command name function prompts
         (append (list :modes '(:common-lisp)
                       :category :syntax
                       :mutation-policy :buffer)
                 options)))

(defun populate-common-lisp-command-table (table)
  (register-common-lisp-command "forward-expression" #'com-forward-expression
                                nil :mutation-policy :none)
  (register-common-lisp-command "backward-expression" #'com-backward-expression
                                nil :mutation-policy :none)
  (register-common-lisp-command "forward-toplevel-expression"
                                #'com-forward-toplevel-expression
                                nil :mutation-policy :none)
  (register-common-lisp-command "backward-toplevel-expression"
                                #'com-backward-toplevel-expression
                                nil :mutation-policy :none)
  (register-common-lisp-command "mark-expression" #'com-mark-expression
                                nil :mutation-policy :none)
  (register-common-lisp-command "raise-expression" #'com-raise-expression)
  (register-common-lisp-command "splice-expression" #'com-splice-expression)
  (register-common-lisp-command "split-expression" #'com-split-expression)
  (register-common-lisp-command "split-toplevel-expression"
                                #'com-split-toplevel-expression)
  (register-common-lisp-command "join-expressions" #'com-join-expressions)
  (register-common-lisp-command "eject-expression-forward"
                                #'com-eject-expression-forward)
  (register-common-lisp-command "eject-expression-backward"
                                #'com-eject-expression-backward)
  (register-common-lisp-command "absorb-expression-forward"
                                #'com-absorb-expression-forward)
  (register-common-lisp-command "absorb-expression-backward"
                                #'com-absorb-expression-backward)
  (register-common-lisp-command "delete-semi-line-or-expressions"
                                #'com-delete-semi-line-or-expressions
                                nil :modes '(:paredit))
  (register-command "fill-paragraph" #'com-fill-paragraph nil
                    :modes '(:common-lisp)
                    :category :editing
                    :mutation-policy :buffer
                    :summary "Fill the current or next paragraph"
                    :documentation "Fill the current paragraph, or the next non-blank paragraph when point is on a blank line through the Common Lisp syntax analyzer.")
  (register-common-lisp-command "complete-symbol" #'complete-symbol
                                nil :category :completion)
  (register-common-lisp-command "eval-defun" #'com-eval-defun
                                nil :category :evaluation :mutation-policy :external)
  (register-common-lisp-command "eval-region" #'com-eval-region
                                nil :category :evaluation :mutation-policy :external)
  (register-common-lisp-command "eval-buffer" #'com-eval-buffer
                                nil :category :evaluation :mutation-policy :external)
  (register-common-lisp-command "compile-defun" #'com-compile-defun
                                nil :category :compilation :mutation-policy :external)
  (register-common-lisp-command "load-file" #'com-load-file
                                nil :category :evaluation :mutation-policy :external)
  (register-common-lisp-command "indent-line" #'com-indent-line
                                nil :category :indentation)
  (register-common-lisp-command "indent-region" #'com-indent-region
                                nil :category :indentation)
  (register-common-lisp-command "indent-buffer" #'com-indent-buffer
                                nil :category :indentation)
  (register-common-lisp-command "paredit-insert-parens" #'com-paredit-open-paren
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "paredit-close-paren" #'com-paredit-close-paren
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "paredit-double-quote" #'com-paredit-double-quote
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "paredit-vertical-line" #'com-paredit-vertical-line
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "paredit-delete-forward"
                                #'com-paredit-delete-forward
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "paredit-delete-backward"
                                #'com-paredit-delete-backward
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "surround-expression-parens"
                                #'com-surround-expression-parens
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "surround-expression-string"
                                #'com-surround-expression-double-quote
                                nil :category :paredit :modes '(:paredit))
  (register-common-lisp-command "surround-expression-vertical-line"
                                #'com-surround-expression-vertical-line
                                nil :category :paredit :modes '(:paredit))
  (register-command "lisp-mode" #'com-lisp-mode nil
                    :aliases '("common-lisp-mode")
                    :category :mode
                    :mutation-policy :configuration
                    :summary "Switch the current view to Lisp mode"
                    :documentation "Switch the current view to Common Lisp/Lisp mode. The legacy name common-lisp-mode remains an alias.")
  (flet ((expression-command (name operation &rest arguments)
           (register-common-lisp-command
            name
            (lambda (frame)
              (apply #'perform-syntax-edit frame operation
                     text.editing.expression:expression arguments)))))
    (expression-command "transpose-expressions" 'transpose-neighbors)
    (expression-command "delete-expression" 'edit:delete :forward)
    (expression-command "backward-delete-expression" 'edit:delete :backward)
    (expression-command "upcase-expression" 'edit:change-case :forward :up)
    (expression-command "downcase-expression" 'edit:change-case :forward :down)
    (expression-command "capitalize-expression" 'edit:change-case :forward :capital))
  (register-common-lisp-command
   "mark-toplevel-expression"
   (lambda (frame)
     (perform-syntax-edit frame 'edit:mark-object
                          text.editing.expression:toplevel-expression :forward))
   nil :mutation-policy :none)
  (bind-key table '((:meta (:control #\t))) "transpose-expressions")
  (bind-key table '((:meta (:control #\d))) "delete-expression")
  (bind-key table '((:meta (:control #\f))) "forward-expression")
  (bind-key table '((:meta (:control #\b))) "backward-expression")
  (bind-key table '((:meta (:control #\e))) "forward-toplevel-expression")
  (bind-key table '((:meta (:control #\a))) "backward-toplevel-expression")
  (bind-key table '((:meta (:control #\@))) "mark-expression")
  (bind-key table '((:meta #\r)) "raise-expression")
  (bind-key table '((:meta #\s)) "splice-expression")
  (bind-key table '((:meta #\S)) "split-expression")
  (bind-key table '((:meta (:control #\s))) "split-toplevel-expression")
  (bind-key table '((:meta #\J)) "join-expressions")
  (bind-key table '((:control :left)) "eject-expression-forward")
  (bind-key table '((:control :right)) "absorb-expression-forward")
  (bind-key table '((:meta (:control #\k))) "delete-expression")
  (bind-key table '((:meta #\q)) "fill-paragraph")
  (bind-key table '((:meta :tab)) "complete-symbol")
  (bind-key table '((:meta (:control #\x))) "eval-defun")
  (bind-key table '((:control #\c) (:control #\c)) "eval-defun")
  (bind-key table '(:tab) "indent-line")
  ;; Lisp's non-structural fallback is a line kill even if the global
  ;; editing map has been customized. Paredit overrides this locally.
  (bind-key table '((:control #\k)) "kill-line")
  table)

(defun populate-paredit-table (table)
  (bind-key table '(#\() "paredit-insert-parens")
  (bind-key table '(#\)) "paredit-close-paren")
  (bind-key table '(#\") "paredit-double-quote")
  (bind-key table '(#\|) "paredit-vertical-line")
  (bind-key table '((:control #\d)) "paredit-delete-forward")
  (bind-key table '(:backspace) "paredit-delete-backward")
  (bind-key table '((:control #\k)) "delete-semi-line-or-expressions")
  (bind-key table '((:meta #\()) "surround-expression-parens")
  (bind-key table '((:meta #\")) "surround-expression-string")
  (bind-key table '((:meta #\|)) "surround-expression-vertical-line")
  table)

(defun common-lisp-command-table ()
  "Return the shared command table for terminal Common Lisp views."
  *common-lisp-command-table*)

(setf *common-lisp-command-table*
      (populate-common-lisp-command-table (make-command-table *global-table*)))

(register-minor-mode :paredit "Paredit" :major :common-lisp
                     :table (populate-paredit-table (make-command-table)))

(defmethod view-command-table ((view common-lisp-terminal-view))
  (or (%view-command-table view) (common-lisp-command-table)))
