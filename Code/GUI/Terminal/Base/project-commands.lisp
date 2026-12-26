;;;; project-commands.lisp --- Project selection, definitions and textual search.
(in-package #:second-climacs-term-base)

;;; Indexing always runs with read-time evaluation disabled even though the
;;; incrementalist client does not evaluate arbitrary #. forms.
(defun project-safe-sources (frame &key refresh)
  (let ((*read-eval* nil))
    (project-sources frame :refresh refresh)))

(defun project-safe-definitions (frame &key refresh)
  (let ((*read-eval* nil))
    (project-definitions frame :refresh refresh)))

(defun project-safe-find-definitions (frame token)
  (let ((*read-eval* nil))
    (find-definitions frame token)))

(defun project-safe-match-rows (frame query)
  (let ((*read-eval* nil))
    (project-match-rows frame query)))

;;; Status and skipped-file reporting

(defun project-skipped-texts (frame)
  (mapcar #'command-message-text
          (copy-list (project-skipped (project-state frame)))))

(defun project-skipped-summary (skipped)
  (let ((shown (subseq skipped 0 (min 3 (length skipped)))))
    (format nil "~D file~:P skipped~@[ — ~{~A~^; ~}~]"
            (length skipped) shown)))

(defun project-index-summary (frame &key refresh)
  "Index FRAME's project and return the status text and skipped entries."
  (let* ((sources (project-safe-sources frame :refresh refresh))
         (definitions (loop :for (index . nil) :in sources
                            :sum (length (indexed-source-definitions index))))
         (project (project-state frame))
         (skipped (project-skipped-texts frame))
         (label (cond ((project-root project) (namestring (project-root project)))
                      ((project-files project)
                       (format nil "~D explicit file~:P"
                               (length (project-files project))))
                      (t "open buffers"))))
    (values
     (format nil "Project ~A: ~D file~:P indexed, ~D definition~:P~A"
             label (length sources) definitions
             (if skipped
                 (format nil "; incomplete index: ~A"
                         (project-skipped-summary skipped))
                 ""))
     skipped)))

(defun project-skipped-result-rows (frame)
  (let ((skipped (project-skipped-texts frame)))
    (when skipped
      (cons (result-row (format nil "Incomplete index: ~A"
                                (project-skipped-summary skipped)))
            (loop :for entry :in skipped
                  :collect (result-row (format nil "Skipped: ~A" entry)))))))

;;; Project directory prompt and completion

(defun project-directory-candidates (directory display-dir name-prefix)
  (let ((entries nil))
    (dolist (path (uiop:subdirectories directory))
      (let ((name (path-entry-name path t)))
        (when (and name (string-prefix-p name-prefix name))
          (push (concatenate 'string display-dir name) entries))))
    (sort (remove-duplicates entries :test #'string=) #'string<)))

(defun project-directory-completions (input cursor)
  "Complete subdirectories without making Return continue completion."
  (let* ((text (if (stringp input) input ""))
         (cursor (max 0 (min (or cursor (length text)) (length text))))
         (prefix (subseq text 0 cursor)))
    (handler-case
        (cond
          ((zerop (length prefix))
           (project-directory-candidates (uiop:getcwd) "" ""))
          ((string= prefix "~")
           (list "~/"))
          (t
           (let* ((slash (position #\/ prefix :from-end t))
                  (display-dir (if slash (subseq prefix 0 (1+ slash)) ""))
                  (name-prefix (if slash (subseq prefix (1+ slash)) prefix))
                  (directory (if (zerop (length display-dir))
                                 (uiop:getcwd)
                                 (merge-pathnames
                                  (uiop:ensure-directory-pathname
                                   (expand-home-prefix display-dir))
                                  (uiop:getcwd)))))
             (project-directory-candidates directory display-dir name-prefix))))
      (error () nil))))

(defun project-validate-directory (input)
  (let ((text (typecase input
                (pathname (namestring input))
                (string input)
                (t nil))))
    (cond
      ((null text)
       (values nil "project directory must be a path string"))
      ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
       (values nil "project directory is required"))
      (t
       (handler-case
           (let ((path (resolve-file-pathname text)))
             (if (and path (uiop:directory-exists-p path))
                 (values t nil)
                 (values nil (format nil "No such project directory: ~A"
                                     (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                  text)))))
         (error (condition)
           (values nil (princ-to-string condition))))))))

(defun com-select-project (frame input)
  "Select an explicit project directory and index it immediately."
  (handler-case
      (progn
        (select-project frame input)
        (let ((summary (project-index-summary frame)))
          (setf (frame-message frame) (command-message-text summary)))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "Select project: ~A" condition)))
      :redraw)))

(defun com-refresh-project (frame)
  "Invalidate the project cache and rescan with current revision data."
  (handler-case
      (let ((summary (project-index-summary frame :refresh t)))
        (setf (frame-message frame) (command-message-text summary))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "Refresh project: ~A" condition)))
      :redraw)))

;;; Find file in project

(defun project-file-display-name (path root)
  (if root
      (handler-case
          (let ((canonical (truename path)))
            (if (uiop:subpathp canonical root)
                (enough-namestring canonical root)
                (namestring canonical)))
        (error ()
          (namestring (normalize-target-pathname path))))
      (namestring (normalize-target-pathname path))))

(defun project-file-entries (frame)
  "Return sorted display names for indexed project files and open buffers."
  (let* ((project (project-state frame))
         (root (project-root project))
         (seen (make-hash-table :test #'equal))
         (entries nil))
    (flet ((add (path)
             (handler-case
                 (let ((key (pathname-key path)))
                   (unless (gethash key seen)
                     (setf (gethash key seen) t)
                     (push (project-file-display-name path root) entries)))
               (error () nil))))
      (dolist (path (project-paths frame)) (add path))
      (dolist (view (terminal-views frame))
        (let ((path (view-filepath view)))
          (when path (add path)))))
    (sort entries #'string<)))

(defun project-file-completions (frame input cursor)
  (let* ((text (if (stringp input) input ""))
         (cursor (max 0 (min (or cursor (length text)) (length text))))
         (prefix (subseq text 0 cursor)))
    (handler-case
        (loop :for name :in (project-file-entries frame)
              :when (string-prefix-p prefix name)
                :collect name)
      (error () nil))))

(defun project-resolve-file-pathname (frame input)
  (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                            (or input ""))))
    (when (zerop (length text))
      (error "File name is required"))
    (when (position (code-char 0) text)
      (error "Invalid path: NUL character"))
    (let* ((expanded (expand-home-prefix text))
           (path (pathname expanded))
           (root (project-root (project-state frame))))
      (cond ((uiop:absolute-pathname-p path)
             (normalize-target-pathname path))
            (root (merge-pathnames path root))
            (t (normalize-target-pathname path))))))

(defun project-validate-file-input (frame input)
  (handler-case
      (let ((target (project-resolve-file-pathname frame input)))
        (cond ((directory-target-p target)
               (values nil (format nil "Path is a directory: ~A" target)))
              ((safe-probe-file target)
               (values t nil))
              (t
               (values nil (format nil "No such project file: ~A"
                                   (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                input))))))
    (error (condition)
      (values nil (princ-to-string condition)))))

(defun project-find-file (frame input)
  (handler-case
      (let ((target (project-resolve-file-pathname frame input)))
        (cond ((directory-target-p target)
               (error "Path is a directory: ~A" target))
              ((not (safe-probe-file target))
               (error "No such project file: ~A" input))
              (t (find-file frame (namestring target)))))
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "Find file in project: ~A" condition)))
      :redraw)))

(defmethod contextual-prompt ((provider (eql :project-file)) frame spec)
  (let ((copy (second-climacs-command:copy-command-prompt spec)))
    (setf (second-climacs-command:command-prompt-completion copy)
          (lambda (input cursor) (project-file-completions frame input cursor))
          (second-climacs-command:command-prompt-validate copy)
          (lambda (input) (project-validate-file-input frame input)))
    copy))

;;; Definition completion and edit-definition

(defun project-definition-candidate-annotation (definitions)
  (let ((first (first definitions)))
    (if (rest definitions)
        (format nil "~D definitions (~{~A~^, ~})" (length definitions)
                (mapcar (lambda (definition)
                          (format nil "~A ~A"
                                  (definition-kind definition)
                                  (location-label (definition-location definition))))
                        definitions))
        (format nil "~A  ~A"
                (definition-kind first)
                (location-label (definition-location first))))))

(defun project-definition-completions (frame input cursor)
  (let* ((text (if (stringp input) input ""))
         (cursor (max 0 (min (or cursor (length text)) (length text))))
         (prefix (subseq text 0 cursor))
         (colon (position #\: prefix :from-end t)))
    (multiple-value-bind (typed-package separator typed-name)
        (if colon
            (let* ((double-p (and (plusp colon)
                                  (char= #\: (char prefix (1- colon)))))
                   (package-end (if double-p (1- colon) colon)))
              (values (subseq prefix 0 package-end)
                      (if double-p "::" ":")
                      (subseq prefix (1+ colon))))
            (values nil ":" prefix))
      (let ((entries (make-hash-table :test #'equal))
            (order nil))
        (let ((definitions (project-safe-definitions frame)))
          (dolist (definition definitions)
            (let ((package (definition-package definition))
                  (name (definition-name definition)))
              (when (and (or (null colon)
                             (string-prefix-p (string-upcase typed-package) package))
                         (string-prefix-p (string-upcase typed-name) name))
                (let* ((display-package (adapt-completion-case
                                         (or typed-package typed-name) package))
                       (display-name (adapt-completion-case typed-name name))
                       (token (concatenate 'string display-package separator display-name)))
                  (unless (gethash token entries)
                    (push token order))
                  (push definition (gethash token entries)))))))
        (let ((candidates nil))
          (dolist (token order)
            (push (make-candidate
                   :text token :label token :id token :start 0 :end cursor
                   :annotation (project-definition-candidate-annotation
                                (nreverse (gethash token entries))))
                  candidates))
          (sort candidates #'string< :key #'candidate-text))))))

(defun project-definition-token (frame input)
  (let ((raw (cond ((stringp input) input)
                   ((null input) "")
                   ((symbolp input) (symbol-name input))
                   (t (error "Expected a symbol name, got ~S" input)))))
    (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) raw)))
      (if (plusp (length text))
          text
          (lisp-symbol-token-at-point frame)))))

(defun project-validate-definition-input (frame input)
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (or input ""))))
    (if (or (plusp (length text))
            (lisp-symbol-token-at-point frame))
        (values t nil)
        (values nil "No symbol at point"))))

(defun project-definition-rows (frame definitions)
  (append (if definitions
              (mapcar #'definition-row definitions)
              (list (result-row "No definitions indexed")))
          (project-skipped-result-rows frame)))

(defun project-definition-rows-from-index (frame)
  (project-definition-rows frame (project-safe-definitions frame)))

(defun project-edit-definition (frame input)
  (handler-case
      (let ((token (project-definition-token frame input)))
        (unless token (error "No symbol at point"))
        (let ((matches (project-safe-find-definitions frame token)))
          (cond
            ((null matches)
             (setf (frame-message frame)
                   (command-message-text
                    (format nil "No definition found for ~A" token)))
             :redraw)
            ((= 1 (length matches))
             (let ((definition (first matches)))
               (visit-location frame (definition-location definition))
               (setf (frame-message frame)
                     (command-message-text
                      (format nil "Visited ~A (~A) at ~A"
                              (definition-label definition)
                              (definition-kind definition)
                              (location-label (definition-location definition)))))
               :redraw))
            (t
             (show-results
              frame (format nil "*Definitions: ~A*" token)
              (project-definition-rows frame matches)
              :visit #'visit-location
              :refresh (lambda ()
                         (project-definition-rows
                          frame (project-safe-find-definitions frame token))))
             (setf (frame-message frame)
                   "Multiple definitions: n/p move  RET visit  g refresh  q return")
             :redraw))))
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "Edit definition: ~A" condition)))
      :redraw)))

(defmethod contextual-prompt ((provider (eql :project-definition)) frame spec)
  (let ((copy (second-climacs-command:copy-command-prompt spec))
        (default (lisp-symbol-token-at-point frame)))
    (setf (second-climacs-command:command-prompt-default copy) default
          (second-climacs-command:command-prompt-completion copy)
          (lambda (text cursor) (project-definition-completions frame text cursor))
          (second-climacs-command:command-prompt-validate copy)
          (lambda (input)
            (if (stringp input) (project-validate-definition-input frame input)
                (values nil "Expected a symbol name"))))
    (values copy default)))

;;; Jump history

(defun com-jump-back (frame)
  "Return to the location saved before the last successful jump."
  (handler-case
      (progn
        (history-jump frame nil)
        (setf (frame-message frame)
              (command-message-text
               (format nil "Jumped back to ~A"
                       (let ((location (current-location frame)))
                         (if location (location-label location) "previous location")))))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text (format nil "Jump back: ~A" condition)))
      :redraw)))

(defun com-jump-forward (frame)
  "Move forward again after one or more jump-back commands."
  (handler-case
      (progn
        (history-jump frame t)
        (setf (frame-message frame)
              (command-message-text
               (format nil "Jumped forward to ~A"
                       (let ((location (current-location frame)))
                         (if location (location-label location) "next location")))))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text (format nil "Jump forward: ~A" condition)))
      :redraw)))

;;; Definition listing and textual project search

(defun com-list-definitions (frame)
  "List all indexed top-level definitions in a read-only result view."
  (handler-case
      (progn
        (show-results frame "*Definitions*"
                      (project-definition-rows-from-index frame)
                      :visit #'visit-location
                      :refresh (lambda ()
                                 (project-definition-rows-from-index frame)))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "List definitions: ~A" condition)))
      :redraw)))

(defun project-validate-search-query (input)
  (cond
    ((not (stringp input))
     (values nil "search query must be a string"))
    ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) input)))
     (values nil "search query is required"))
    (t (values t nil))))

(defun project-search-rows (frame query)
  (let* ((matches (project-safe-match-rows frame query))
         (rows (if matches
                   (loop :for row :in matches
                         :collect (result-row
                                   (format nil "Textual reference  ~A"
                                           (result-row-text row))
                                   (result-row-target row)))
                   (list (result-row
                          (format nil "No textual references found for ~A"
                                  query))))))
    (append rows (project-skipped-result-rows frame))))

(defun com-project-search (frame query)
  "Search project lines for QUERY and label every match as textual."
  (handler-case
      (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) query)))
        (when (zerop (length text))
          (error "Empty search"))
        (show-results
         frame (format nil "*Project search (textual): ~A*" text)
         (project-search-rows frame text)
         :visit #'visit-location
         :refresh (lambda () (project-search-rows frame text)))
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (command-message-text
             (format nil "Project search: ~A" condition)))
      :redraw)))

;;; Command registrations

(register-command "select-project" #'com-select-project
                  '((:label "Select project: "
                     :completion project-directory-completions
                     :validate project-validate-directory))
                  :category :project
                  :mutation-policy :workspace
                  :summary "Select a project directory to index"
                  :documentation "Prompt for an explicit project directory. Return accepts a typed directory path, including a trailing slash; Tab completes subdirectories. Indexing reads top-level definitions without evaluating project code and reports skipped files or an incomplete index. Example: M-x select-project /path/to/project/")

(register-command "refresh-project" #'com-refresh-project nil
                  :category :project
                  :mutation-policy :workspace
                  :summary "Reindex the selected project on demand"
                  :documentation "Invalidate the project index cache and rescan open buffers and project files, preferring unsaved buffer contents and reporting skipped files or an incomplete index. Example: M-x refresh-project")

(register-command "find-file-in-project" #'project-find-file
                  '((:label "Find file in project: " :completion :project-file))
                  :completion :project-file
                  :category :project
                  :mutation-policy :workspace
                  :summary "Visit a project file chosen with completion"
                  :documentation "Prompt for an existing file in the selected project with Tab completion from project files and open buffers, then visit it or reuse its existing buffer without discarding unsaved changes. Example: run M-x find-file-in-project, type a file name, and press Return")

(register-command "edit-definition" #'project-edit-definition
                  '((:label "Edit definition: " :default "symbol at point" :completion :project-definition))
                  :completion :project-definition
                  :category :project
                  :mutation-policy :workspace
                  :summary "Find and visit a top-level definition"
                  :documentation "Prompt for a definition name, defaulting to the symbol at point, with completion from the project index. Package-qualified names such as PKG:SYMBOL select a package; multiple matches or methods are listed for selection instead of jumping arbitrarily. The origin is stored for jump-back. Example: place point on SHARED and run M-x edit-definition")

(register-command "jump-back" #'com-jump-back nil
                  :category :project
                  :mutation-policy :workspace
                  :summary "Return to the previous definition or diagnostic location"
                  :documentation "Return to the location saved before the last successful definition or diagnostic jump. Stale locations are revalidated and refused with a diagnostic rather than jumping to an unrelated line. Example: run M-x edit-definition then M-x jump-back")

(register-command "jump-forward" #'com-jump-forward nil
                  :category :project
                  :mutation-policy :workspace
                  :summary "Move forward again after jumping back"
                  :documentation "Move forward through locations recorded after jump-back, revalidating each location before visiting it. Example: run M-x edit-definition, M-x jump-back, then M-x jump-forward")

(register-command "list-definitions" #'com-list-definitions nil
                  :category :project
                  :mutation-policy :none
                  :summary "List indexed definitions in a result view"
                  :documentation "Show every indexed top-level definition in a read-only result view. Use n/p to move, Return to visit the selected location, g to refresh, and q to return to the previous view. Skipped files and incomplete indexes are shown in the results. Example: run M-x list-definitions")

(register-command "project-search" #'com-project-search
                  '((:label "Search project: "
                     :validate project-validate-search-query))
                  :category :project
                  :mutation-policy :none
                  :summary "Search project lines for textual references"
                  :documentation "Search project files and open buffers for a literal, case-insensitive single-line query. Every result is labelled as a textual reference; this is not a runtime caller query and no caller information is claimed. Use n/p and Return in the result view and C-g to cancel the prompt. Example: M-x project-search then enter a symbol or text fragment")
