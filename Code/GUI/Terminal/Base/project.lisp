;;;; project.lisp --- Bounded, non-evaluating source discovery.
(in-package #:second-climacs-term-base)

(defstruct project root files skipped (cache (make-hash-table :test #'equal)))
(defstruct definition package name kind location)
(defstruct indexed-source key revision definitions lines)
(defparameter *project-file-limit* 128)
(defparameter *project-byte-limit* (* 2 1024 1024))

(defun project-state (frame)
  (or (frame-project frame) (setf (frame-project frame) (make-project))))

(defun select-project (frame input)
  "INPUT is a directory string or an explicit list of paths. NIL means open buffers."
  (let ((project (cond ((listp input) (make-project :files (mapcar #'pathname input)))
                       (t (let ((root (uiop:directory-exists-p (resolve-file-pathname input))))
                            (unless root (error "No such project directory: ~A" input))
                            (make-project :root (truename root)))))))
    (setf (frame-project frame) project)))

(defun project-paths (frame)
  (let* ((project (project-state frame)) (root (project-root project))
         (paths nil) (remaining *project-file-limit*) (dirs 256)
         (visited (make-hash-table :test #'equal)))
    (setf (project-skipped project) nil)
    (labels ((add (file)
               (when (zerop remaining) (push "File limit reached" (project-skipped project))
                     (return-from project-paths (nreverse paths)))
               (decf remaining) (push file paths))
             (walk (dir)
               (when (minusp (decf dirs)) (push "Directory limit reached" (project-skipped project))
                     (return-from project-paths (nreverse paths)))
               (handler-case
                   (let ((true (truename dir)))
                     (when (and (uiop:subpathp true root) (not (gethash true visited)))
                       (setf (gethash true visited) t)
                       (dolist (path (uiop:directory-files dir))
                         (when (and (member (pathname-type path) '("lisp" "asd") :test #'equalp)
                                    (not (symlink-p path)) (uiop:subpathp (truename path) root))
                           (add path)))
                       (dolist (sub (uiop:subdirectories dir))
                         (unless (or (char= #\. (char (car (last (pathname-directory sub))) 0))
                                     (symlink-p sub)) (walk sub)))))
                 (error (e) (push (format nil "~A: ~A" dir e) (project-skipped project))))))
      (if root (walk root) (mapc #'add (project-files project))))
    (nreverse paths)))

(defun wad-token (buffer wad)
  (when wad (buffer-range-text buffer (wad-start wad) (wad-end wad))))

(defun package-spelling (name)
  (let ((raw (string-trim '(#\# #\: #\' #\" #\|) name)))
    (or (when (find-package (string-upcase raw)) (package-name (find-package (string-upcase raw))))
        (string-upcase raw))))

(defun qualified-name (name default)
  (let ((colon (unless (or (string-prefix-p "#:" name) (char= (char name 0) #\"))
                 (position #\: name))))
    (values (if colon (package-spelling (subseq name 0 colon)) default)
            (string-upcase (string-trim '(#\| #\")
                              (subseq name (cond (colon (1+ (position #\: name :from-end t)))
                                                 ((string-prefix-p "#:" name) 2) (t 0))))))))

(defun form-head (buffer wad)
  (when (typep wad 'incrementalist:cons-wad)
    (let* ((children (remove-if-not #'expression-node-p (incrementalist:children wad)))
           (head (wad-token buffer (first children))))
      (when head
        (let* ((kind (nth-value 1 (qualified-name head nil)))
               (argument (second children))
               (parts (and (typep argument 'incrementalist:cons-wad)
                           (remove-if-not #'expression-node-p (incrementalist:children argument))))
               (name (cond ((and parts (equal kind "DEFSTRUCT")) (first parts))
                           ((and parts (string-equal (wad-token buffer (first parts)) "setf"))
                            (second parts))
                           (t argument))))
          (values kind (wad-token buffer name)))))))

(defun project-source-wads (view)
  ;; Analyze a private snapshot without changing the editing mode or analyzer.
  (if (typep view 'common-lisp-terminal-view)
      (source-wads view)
      (let ((buffer (core:make-empty-standard-buffer)))
        (edit:insert-items (edit:point buffer) (buffer-file-contents (view-buffer view)))
        (source-wads (make-view-for-path buffer #p"snapshot.lisp")))))

(defun lisp-source-view-p (view)
  (or (typep view 'common-lisp-terminal-view)
      (and (view-filepath view)
           (member (pathname-type (view-filepath view)) '("lisp" "asd") :test #'equalp))))

(defun source-package-name (view &optional position)
  (let ((name "COMMON-LISP-USER") (buffer (view-buffer view)))
    (when (lisp-source-view-p view)
      (dolist (wad (project-source-wads view))
        (when (and position (source-position-before-p position (wad-start wad))) (return))
        (multiple-value-bind (head arg) (form-head buffer wad)
          (when (and (equal head "IN-PACKAGE") arg) (setf name (package-spelling arg))))))
    name))

(defun index-source (view path fingerprint)
  (let* ((buffer (view-buffer view)) (package "COMMON-LISP-USER") (definitions nil)
         (lines (loop for i below (c:line-count buffer) collect (buffer-line-text buffer i))))
    (dolist (wad (project-source-wads view))
      (multiple-value-bind (kind arg) (form-head buffer wad)
        (when arg
          (cond ((equal kind "IN-PACKAGE") (setf package (package-spelling arg)))
                ((member kind '("DEFUN" "DEFMACRO" "DEFMETHOD" "DEFGENERIC" "DEFCLASS" "DEFSTRUCT"
                                "DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFTYPE" "DEFINE-CONDITION"
                                "DEFINE-SYMBOL-MACRO" "DEFPACKAGE" "DEFSYSTEM") :test #'equal)
                 (multiple-value-bind (pkg name) (qualified-name arg package)
                   (when (equal kind "DEFPACKAGE") (setf pkg (package-spelling arg) name pkg))
                   (push (make-definition :package pkg :name name :kind kind
                           :location (if fingerprint
                                         (make-location :path path :fingerprint fingerprint
                                                        :position (wad-start wad) :end (wad-end wad))
                                         (view-location view (wad-start wad) (wad-end wad)))) definitions)))))))
    (make-indexed-source :key (or fingerprint view) :revision (c:current-time buffer)
                         :lines lines :definitions (nreverse definitions))))

(defun project-sources (frame &key refresh)
  "Return (source . location) pairs. Only syntax nodes are inspected; never READ or LOAD."
  (let* ((project (project-state frame)) (paths (project-paths frame)) (cache (project-cache project))
         (seen (make-hash-table :test #'equal)) (sources nil) (remaining *project-byte-limit*))
    (when refresh (clrhash cache))
    (labels ((scan (view path)
               (handler-case
                   (let* ((key (if path (pathname-key path) view)) (old (gethash key cache)))
                     (unless (gethash key seen)
                       (setf (gethash key seen) t)
                       (let* ((size (if view (length (buffer-file-contents (view-buffer view)))
                                        (progn (ensure-regular-file path)
                                          (with-open-file (s path :element-type '(unsigned-byte 8)) (file-length s)))))
                              (fingerprint (unless view
                                             (when (<= size remaining) (file-content-fingerprint path)))))
                         (when (> size remaining) (error "Index size limit reached"))
                         (decf remaining size)
                         (let ((index
                                 (cond ((and old (if view
                                                     (and (eq view (indexed-source-key old))
                                                          (eql (c:current-time (view-buffer view)) (indexed-source-revision old)))
                                                     (equalp fingerprint (indexed-source-key old)))) old)
                                       (view (index-source view path nil))
                                       (t (multiple-value-bind (buffer original) (make-buffer-from-file path)
                                            (unless (equalp fingerprint (content-fingerprint original))
                                              (error "File changed while indexing"))
                                            (index-source (make-view-for-path buffer path) path fingerprint))))))
                           (setf (gethash key cache) index)
                           (push (cons index (if view (view-location view)
                                                 (make-location :path path :fingerprint fingerprint))) sources)))))
                 (error (e) (push (format nil "~A: ~A" (or path (view-display-name view)) e)
                                  (project-skipped project))))))
      (dolist (view (terminal-views frame))
        (when (lisp-source-view-p view) (scan view (view-filepath view))))
      (dolist (path paths) (scan (find-view-by-file frame path) path)))
    (maphash (lambda (key value) (declare (ignore value)) (unless (gethash key seen) (remhash key cache))) cache)
    (nreverse sources)))

(defun project-definitions (frame &key refresh)
  (loop for (index . nil) in (project-sources frame :refresh refresh)
        append (copy-list (indexed-source-definitions index))))

(defun definition-label (definition)
  (if (member (definition-kind definition) '("DEFPACKAGE" "DEFSYSTEM") :test #'equal)
      (definition-name definition)
      (format nil "~A::~A" (definition-package definition) (definition-name definition))))

(defun find-definitions (frame token)
  (let ((view (current-view frame)))
    (multiple-value-bind (package name)
        (qualified-name token (source-package-name view (source-position (current-cursor frame))))
      (let* ((matches (remove name (project-definitions frame) :key #'definition-name :test-not #'equal))
             (local (remove package matches :key #'definition-package :test-not #'equal)))
        (if (or local (position #\: token)) local matches)))))

(defun location-label (loc)
  (format nil "~A:~D" (or (location-path loc) (view-display-name (location-view loc)))
          (1+ (car (location-position loc)))))

(defun definition-row (definition)
  (let ((loc (definition-location definition)))
    (result-row (format nil "~A  ~A  ~A" (definition-label definition) (definition-kind definition)
                        (location-label loc)) loc)))

(defun project-match-rows (frame query)
  (when (zerop (length query)) (error "Empty search"))
  (loop for (index . base) in (project-sources frame) append
    (loop for line in (indexed-source-lines index) for i from 0 append
      (loop for start = 0 then (+ column (length query))
            for column = (search query line :start2 start :test #'char-equal) while column collect
              (let ((loc (copy-location base)))
                (setf (location-position loc) (cons i column) (location-end loc) (cons i (+ column (length query))))
                (result-row (format nil "~A:~D  ~A" (location-label loc) (1+ column) line) loc))))))
