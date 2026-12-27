;;;; files.lisp --- File and buffer lifecycle commands for the terminal frontend.

(in-package #:second-climacs-term-base)

(defparameter *file-external-format* :utf-8
  "External format used for all buffer file input and output.")

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-md5))

;;; Pathnames and safe file system access

(defun expand-home-prefix (namestring)
  "Expand a leading ~/ in NAMESTRING using the user's home directory."
  (cond ((string= namestring "~")
         (namestring (user-homedir-pathname)))
        ((and (>= (length namestring) 2)
              (char= (char namestring 0) #\~)
              (member (char namestring 1) '(#\/ #\\)))
         (namestring (merge-pathnames (subseq namestring 2)
                                      (user-homedir-pathname))))
        (t namestring)))

(defun normalize-resolved-pathname (pathname)
  "Collapse lexical . and .. components in an absolute PATHNAME."
  (let ((directory (pathname-directory pathname)))
    (if (not (and (consp directory) (eq (first directory) :absolute)))
        pathname
        (let ((stack nil))
          (dolist (component (rest directory))
            (cond ((member component '("." :current) :test #'equal))
                  ((member component '(".." :up) :test #'equal)
                   (when stack (pop stack)))
                  (t (push component stack))))
          (make-pathname :directory (cons :absolute (nreverse stack))
                         :defaults pathname)))))

(defun resolve-base-directory (base-directory)
  "Return BASE-DIRECTORY as a directory pathname, falling back to the default.
A file pathname is accepted and reduced to its containing directory."
  (let* ((base (or base-directory (default-file-directory)))
         (pathname (etypecase base
                     (pathname base)
                     (string (pathname (expand-home-prefix base)))))
         (pathname (if (uiop:absolute-pathname-p pathname)
                       pathname
                       (merge-pathnames pathname (default-file-directory)))))
    (if (or (pathname-name pathname) (pathname-type pathname))
        (uiop:ensure-directory-pathname
         (uiop:pathname-directory-pathname pathname))
        (uiop:ensure-directory-pathname pathname))))

(defun directory-prompt-initial (directory)
  "Return DIRECTORY's namestring with a trailing separator for path prompts."
  (namestring (uiop:ensure-directory-pathname directory)))

(defun resolve-file-pathname (input &optional base-directory)
  "Resolve prompted path INPUT against BASE-DIRECTORY, or NIL if blank.
Relative paths, including ../ forms, merge against BASE-DIRECTORY when it is
supplied; otherwise they merge against the initiating view's file directory
captured by the caller, or the default directory when there is no file.
Absolute and ~/ paths ignore BASE-DIRECTORY."
  (let* ((text (etypecase input
                 (pathname (namestring input))
                 (string input)))
         (text (expand-home-prefix text)))
    (when (string= (string-trim '(#\Space #\Tab #\Return #\Newline) text) "")
      (return-from resolve-file-pathname nil))
    (when (position (code-char 0) text)
      (error "Invalid path: NUL character"))
    (normalize-resolved-pathname
     (merge-pathnames (pathname text)
                      (resolve-base-directory base-directory)))))

(defun normalize-target-pathname (pathname)
  (normalize-resolved-pathname
   (merge-pathnames (pathname pathname) (default-file-directory))))

(defun directory-pathname-p (pathname)
  (and (null (pathname-name pathname))
       (null (pathname-type pathname))))

(defun safe-probe-file (pathname)
  ;; Errors (including invalid pathnames) are not evidence of a new file.
  (when (wild-pathname-p pathname)
    (error "Wild pathnames are not supported: ~A" pathname))
  (probe-file pathname))

(defun pathname-key (pathname)
  "Return a canonical string key for PATHNAME, resolving existing paths."
  (let* ((merged (normalize-target-pathname pathname))
         (true (safe-probe-file merged)))
    (namestring (or true merged))))

(defun posix-namestring (pathname)
  "Return the operating-system filename for PATHNAME without Lisp escapes."
  #+sbcl (sb-ext:native-namestring pathname)
  #-sbcl (namestring pathname))

;;; Miser has no public lstat/chmod.  On Miser these helpers degrade to NIL;
;;; WRITE-FILE-STRING relies on MISER-SYS:REPLACE-FILE to preserve an existing
;;; target's mode/owner and to refuse installing over a new target (so a
;;; dangling symlink or concurrent file still fails without clobbering it).
(defun file-mode-bits (pathname)
  #+(and sbcl unix)
  (logand (sb-posix:stat-mode (sb-posix:stat (posix-namestring pathname))) #o777)
  #-(and sbcl unix) (declare (ignore pathname))
  #-(and sbcl unix) nil)

(defun ensure-regular-file (pathname)
  #+(and sbcl unix)
  (unless (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (posix-namestring pathname))))
    (error "Not a regular file: ~A" pathname))
  pathname)

(defun set-file-mode (pathname mode)
  #+(and sbcl unix)
  (sb-posix:chmod (posix-namestring pathname) mode)
  #-(and sbcl unix)
  (declare (ignore pathname mode))
  #-(and sbcl unix) nil)

(defun symlink-p (pathname)
  #+(and sbcl unix)
  (handler-case
      (sb-posix:s-islnk
       (sb-posix:stat-mode (sb-posix:lstat (posix-namestring pathname))))
    (error () nil))
  #-(and sbcl unix)
  (declare (ignore pathname))
  #-(and sbcl unix) nil)

(defun temporary-pathname-for (pathname)
  "Allocate an unused temporary pathname in PATHNAME's directory."
  (let* ((directory (or (pathname-directory pathname) '(:relative)))
         (name (or (pathname-name pathname) "unnamed")))
    (loop :for attempt :below 100
          :for candidate =
            (make-pathname :directory directory
                           :name (format nil ".~A.climacs-~D-~D"
                                         name (get-universal-time)
                                         (random 1000000000))
                           :type nil
                           :host nil
                           :defaults pathname)
          :unless (safe-probe-file candidate)
            :return candidate
          :finally (error "Cannot allocate a temporary file for ~A" pathname))))

(defun resolve-write-target (pathname)
  "Return the effective write target, permission bits, and existence.
Follow symbolic links so saving through a link preserves the link."
  (let* ((requested (normalize-target-pathname pathname))
         (true (safe-probe-file requested)))
    (when (and (symlink-p requested) (null true))
      (error "Symbolic link target does not exist: ~A" requested))
    (when (or (directory-pathname-p requested)
              (and true (directory-pathname-p true)))
      (error "Cannot write a directory: ~A" requested))
    (let ((effective (or true requested)))
      (when true (ensure-regular-file true))
      (values effective (when true (file-mode-bits true)) (not (null true))))))

;;; File input and output

#+sbcl
(defun md5-digest-fingerprint (digest)
  "Convert MD5 DIGEST bytes to a compact integer fingerprint."
  (let ((value 0))
    (loop :for byte :across digest
          :do (setf value (logior (ash value 8) byte)))
    value))

(defun content-fingerprint (string)
  "Return a compact fingerprint of STRING's bytes in *FILE-EXTERNAL-FORMAT*.
On SBCL this is an MD5 integer; other implementations keep STRING as the
prior exact-text snapshot."
  #+sbcl
  (md5-digest-fingerprint
   (sb-md5:md5sum-string string :external-format *file-external-format*))
  #-sbcl
  string)

(defun file-content-fingerprint (pathname)
  "Return a fingerprint of PATHNAME's on-disk content, or NIL when absent.
On SBCL the raw bytes are hashed without decoding, so invalid UTF-8 still
yields a fingerprint instead of signaling a read error."
  #+sbcl
  (let ((true (safe-probe-file pathname)))
    (when true
      (when (directory-pathname-p true)
        (error "Path is a directory: ~A" pathname))
      (ensure-regular-file true)
      (md5-digest-fingerprint (sb-md5:md5sum-file true))))
  #-sbcl
  (and (safe-probe-file pathname) (read-file-string pathname)))

(defun read-file-string (pathname)
  "Read PATHNAME as UTF-8 and return its exact character contents.
Preallocate from FILE-LENGTH and fill with READ-SEQUENCE, continuing until
EOF if the file grows while it is read."
  (let ((true (safe-probe-file pathname)))
    (unless true
      (error "File does not exist: ~A" pathname))
    (when (directory-pathname-p true)
      (error "Path is a directory: ~A" pathname))
    (ensure-regular-file true)
    (with-open-file (stream true :direction :input
                            :external-format *file-external-format*)
      (let* ((length (max (or (file-length stream) 0) 0))
             (buffer (make-string length)))
        (let ((count (read-sequence buffer stream)))
          (if (< count length)
              (subseq buffer 0 count)
              ;; FILE-LENGTH counts UTF-8 bytes, so an ASCII or empty file
              ;; can fill the initial buffer exactly. Probe once to tell EOF
              ;; from a file that grew during the read.
              (let ((next (read-char stream nil nil)))
                (if (null next)
                    buffer
                    (let* ((capacity (max 2 (* 2 (max length 1))))
                           (grown (make-string capacity)))
                      (replace grown buffer)
                      (setf (char grown length) next)
                      (let ((position (1+ length)))
                        (loop
                          (setf position
                                (read-sequence grown stream :start position))
                          (when (< position (length grown))
                            (return (subseq grown 0 position)))
                          (let ((more (read-char stream nil nil)))
                            (when (null more)
                              (return grown))
                            (let ((larger (make-string (* 2 (length grown)))))
                              (replace larger grown)
                              (setf (char larger position) more
                                    grown larger
                                    position (1+ position)))))))))))))))

(defun write-file-string (string pathname)
  "Write STRING to PATHNAME as UTF-8 without truncating it on failure.
An existing target keeps its permissions; a symbolic link is followed so
the link itself remains intact.  On Miser the temporary file is created with
the process umask before atomic replacement (Miser exposes no public chmod),
and non-regular targets are not rejected because it exposes no public stat."
  (let ((requested (normalize-target-pathname pathname)))
    (multiple-value-bind (target mode existing-p) (resolve-write-target requested)
      #-miser (declare (ignore existing-p))
      (let ((temporary (temporary-pathname-for target))
            (created-p nil))
        (unwind-protect
             (progn
               (with-open-file (stream temporary
                                       :direction :output
                                       :if-exists :error
                                       :if-does-not-exist :create
                                       :external-format *file-external-format*)
                 (setf created-p t)
                 ;; On SBCL never expose private buffer contents with wider temporary permissions.
                 ;; Miser has no public chmod; its atomic replace preserves the
                 ;; existing target mode and owner when the target already exists.
                 (when mode (set-file-mode temporary #o600))
                 (write-string string stream)
                 (finish-output stream))
               #+miser
               (progn
                 (miser-sys:replace-file temporary target
                                         :if-exists (if existing-p
                                                        :supersede
                                                        :error))
                 (setf created-p nil))
               #-miser
               (progn
                 (when mode
                   (set-file-mode temporary mode))
                 (rename-file temporary target)
                 (setf created-p nil))
               requested)
          ;; Never delete a pre-existing file that made :IF-EXISTS :ERROR fail.
          (when (and created-p temporary)
            (ignore-errors (delete-file temporary))))))))

(defun buffer-file-contents (buffer)
  "Return BUFFER's exact text as a fresh string, with newlines only between
source lines.
Traverse the buffer once through the public UPDATE protocol with a negative
time so every line is reported in order without per-line line-number lookups."
  (let* ((line-count (c:line-count buffer))
         (separator-count (max 0 (1- line-count)))
         (result (make-string (+ (c:item-count buffer) separator-count)))
         (position 0)
         (line-index 0))
    (labels ((copy-line (line)
               (let ((items (c:items line)))
                 (replace result items :start1 position)
                 (incf position (length items)))
               (incf line-index)
               (when (< line-index line-count)
                 (setf (char result position) #\Newline)
                 (incf position)))
             (skip-lines (count)
               ;; A negative time should report every line through CREATE or
               ;; MODIFY, but handle SKIP too so the output stays exact.
               (loop :repeat count
                     :for line = (c:find-line buffer line-index)
                     :do (copy-line line))))
      (c:update buffer -1 #'copy-line #'skip-lines #'copy-line #'copy-line))
    result))

(defun make-buffer-from-file (pathname)
  "Return a new buffer and the text originally read from PATHNAME.
The buffer retains PATHNAME as its file identity."
  (let ((content (read-file-string pathname))
        (buffer (core:make-empty-standard-buffer)))
    (setf (core:buffer-filepath buffer) (normalize-target-pathname pathname))
    (when (plusp (length content))
      (edit:insert-items (edit:point buffer) content)
      (c:beginning-of-buffer (edit:point buffer)))
    (values buffer content)))

(defun write-buffer-to-file (buffer pathname)
  "Return the target pathname and the exact text written to it."
  (let ((content (buffer-file-contents buffer)))
    (values (write-file-string content pathname) content)))

;;; Views, buffers and switching

(defun saved-viewport-request (window)
  "Return WINDOW's effective viewport, including an unpresented scroll."
  (or (window-pending-viewport window)
      (make-viewport-request (window-top window)
                             (window-left window)
                             (window-follow-p window))))

(defun switch-to-view (frame view)
  "Show VIEW in FRAME's window, preserving each view's point and viewport."
  (let* ((window (current-window frame))
         (old (core:view window)))
    (unless (eq old view)
      (dismiss-completion-at-point frame)
      (when old
        (setf (view-saved-viewport old) (saved-viewport-request window))
        (detach-view window))
      (let ((saved (view-saved-viewport view)))
        (attach-view frame window view)
        (setf (core:views frame)
              (cons view (remove view (core:views frame))))
        (when saved
          (setf (window-top window) (viewport-request-top saved)
                (window-left window) (viewport-request-left saved))
          (setf (window-follow-p window) (viewport-request-follow-p saved)))))
    view))

(defun terminal-views (frame)
  (remove-if-not (lambda (view) (typep view 'terminal-view))
                 (core:views frame)))

(defun find-view-by-file (frame pathname)
  (let ((key (pathname-key pathname)))
    (find-if (lambda (view)
               (and (typep view 'terminal-view)
                    (view-filepath view)
                    (string= (pathname-key (view-filepath view)) key)))
             (core:views frame))))

(defun other-view-visiting-p (frame pathname current)
  (let ((key (pathname-key pathname)))
    (find-if (lambda (view)
               (and (typep view 'terminal-view)
                    (not (eq view current))
                    (view-filepath view)
                    (string= (pathname-key (view-filepath view)) key)))
             (core:views frame))))

(defun find-view-by-name (frame name)
  (let ((name (string-trim '(#\Space #\Tab #\Return #\Newline) name)))
    (when (plusp (length name))
      (find-if (lambda (view)
                 (and (typep view 'terminal-view)
                      (let ((filepath (view-filepath view)))
                        (or (string= name (view-display-name view))
                            (and filepath
                                 (or (string= name (namestring filepath))
                                     (string= name (file-namestring
                                                    (pathname filepath)))))))))
               (core:views frame)))))

(defun next-buffer-name (frame)
  "Return an unused <unnamed> style name for a new buffer."
  (loop :for index :from 1
        :for name = (if (= index 1)
                        "<unnamed>"
                        (format nil "<unnamed-~D>" index))
        :unless (find name (terminal-views frame)
                      :key #'view-display-name :test #'string=)
          :return name))

(defun dirty-views (frame)
  "Return modified terminal views, starting with the current view."
  (let* ((current (current-view frame))
         (others (remove current (core:views frame)))
         (ordered (if current (cons current others) others)))
    (remove-if-not (lambda (view)
                     (and (typep view 'terminal-view)
                          (view-modified-p view)))
                   ordered)))

;;; Opening, inserting and saving files

(defun open-file-view (frame pathname)
  (let ((pathname (normalize-target-pathname pathname)))
    (when (directory-target-p pathname)
      (error "Path is a directory: ~A" pathname))
    (let ((view (or (find-view-by-file frame pathname)
                    (multiple-value-bind (buffer original)
                        (if (safe-probe-file pathname)
                            (make-buffer-from-file pathname)
                            (core:make-empty-standard-buffer))
                      (setf (core:buffer-filepath buffer) pathname)
                      (let ((new (make-view-for-path buffer pathname)))
                        ;; NIL means absent; an existing empty file has a
                        ;; non-NIL content fingerprint.
                        (setf (view-disk-version new)
                              (and original (content-fingerprint original)))
                        new)))))
      (switch-to-view frame view)
      (setf (frame-message frame) "")
      :redraw)))

(defun find-file (frame path-input &optional base-directory)
  "Open PATH-INPUT or switch to its existing view.
Relative paths resolve against BASE-DIRECTORY, by default the current
view's file directory or the default directory when it has no file."
  (handler-case
      (let ((pathname (resolve-file-pathname
                       path-input
                       (or base-directory
                           (view-file-directory (current-view frame))))))
        (if (null pathname)
            (progn
              (setf (frame-message frame) "Quit")
              :redraw)
            (open-file-view frame pathname)))
    (error (condition)
      (setf (frame-message frame) (format nil "Find file: ~A" condition))
      :redraw)))

(defun path-entry-name (pathname directory-p)
  (if directory-p
      (let ((component (car (last (pathname-directory pathname)))))
        (and (stringp component)
             (concatenate 'string component "/")))
      (file-namestring pathname)))

(defmethod prompt-completions ((kind (eql :path)) input cursor &optional base-directory)
  (let* ((prefix (subseq (string input) 0 cursor))
         (base (resolve-base-directory base-directory)))
    (handler-case
        (cond
          ((zerop (length prefix))
           (let* ((directory base)
                  (names (append (mapcar #'file-namestring
                                         (uiop:directory-files directory))
                                 (mapcar (lambda (path)
                                           (path-entry-name path t))
                                         (uiop:subdirectories directory)))))
             (sort (remove nil names) #'string<)))
          ((string= prefix "~")
           (list "~/"))
          (t
           (let* ((slash (position #\/ prefix :from-end t))
                  (display-dir (if slash
                                   (subseq prefix 0 (1+ slash))
                                   ""))
                  (name-prefix (if slash
                                   (subseq prefix (1+ slash))
                                   prefix))
                  (directory
                    (if (zerop (length display-dir))
                        base
                        (normalize-resolved-pathname
                         (merge-pathnames
                          (uiop:ensure-directory-pathname
                           (expand-home-prefix display-dir))
                          base))))
                  (entries
                    (append
                     (mapcar (lambda (path)
                               (let ((name (path-entry-name path nil)))
                                 (and name
                                      (string-prefix-p name-prefix name)
                                      (concatenate 'string display-dir name))))
                             (uiop:directory-files directory))
                     (mapcar (lambda (path)
                               (let ((name (path-entry-name path t)))
                                 (and name
                                      (string-prefix-p name-prefix name)
                                      (concatenate 'string display-dir name))))
                             (uiop:subdirectories directory)))))
             (sort (remove nil entries) #'string<))))
      (error () nil))))

(defun prompt-find-file (frame)
  (let* ((base (view-file-directory (current-view frame)))
         (initial (directory-prompt-initial base)))
    (prompt-string frame "Find file: "
                   (lambda (input) (find-file frame input base))
                   initial
                   :completion :path
                   :base-directory base)))

(defun insert-file (frame path-input &optional base-directory)
  "Insert PATH-INPUT's contents at point and mark the current buffer modified.
Relative paths resolve like FIND-FILE against the current file directory."
  (handler-case
      (let ((pathname (resolve-file-pathname
                       path-input
                       (or base-directory
                           (view-file-directory (current-view frame))))))
        (if (null pathname)
            (progn
              (setf (frame-message frame) "Quit")
              :redraw)
            (let ((content (read-file-string pathname)))
              (when (plusp (length content))
                (perform-edit frame 'edit:insert-items content))
              (setf (frame-message frame)
                    (format nil "Inserted ~A" (namestring pathname)))
              :redraw)))
    (error (condition)
      (setf (frame-message frame) (format nil "Insert file: ~A" condition))
      :redraw)))

(defun prompt-insert-file (frame)
  (let* ((base (view-file-directory (current-view frame)))
         (initial (directory-prompt-initial base)))
    (prompt-string frame "Insert file: "
                   (lambda (input) (insert-file frame input base))
                   initial
                   :completion :path
                   :base-directory base)))

(defun directory-target-p (pathname)
  (or (directory-pathname-p pathname)
      (let ((true (safe-probe-file pathname)))
        (and true (directory-pathname-p true)))))

(defun save-view-now (frame view target on-success)
  (handler-case
      (multiple-value-bind (path content)
          (write-buffer-to-file (view-buffer view) target)
        (setf (view-filepath view) path
              (view-disk-version view) (content-fingerprint content)
              (view-modified-p view) nil)
        (when (eq view (current-view frame))
          (setf (frame-message frame)
                (format nil "Wrote ~A" (namestring target))))
        (if on-success
            (funcall on-success)
            :redraw))
    (error (condition)
      (setf (frame-message frame)
            (format nil "Write file: ~A" condition))
      :redraw)))

(defun save-view-checked (frame view pathname &key confirm-overwrite on-success)
  "Save VIEW to PATHNAME with open-buffer, directory and overwrite checks."
  (handler-case
      (let ((target (normalize-target-pathname pathname)))
        (cond
          ((other-view-visiting-p frame target view)
           (setf (frame-message frame)
                 (format nil "File is open in another buffer: ~A"
                         (namestring target)))
           :redraw)
          ((directory-target-p target)
           (setf (frame-message frame)
                 (format nil "Write file: Cannot write a directory: ~A"
                         (namestring target)))
           :redraw)
          ((not (uiop:directory-exists-p (uiop:pathname-directory-pathname target)))
           (error "No such directory for ~A" target))
          ((if confirm-overwrite
               (safe-probe-file target)
               ;; File timestamps can miss an in-place edit of the same size.
               ;; Compare content fingerprints; NIL means absent, distinct
               ;; from an existing empty file.
               (not (equal (view-disk-version view)
                           (file-content-fingerprint target))))
           (prompt-choice
            frame
            (format nil (if confirm-overwrite "Overwrite existing file ~A? (y/n) "
                            "File changed on disk. Overwrite ~A? (y/n) ")
                    (namestring target))
            '(#\y #\n)
            (lambda (choice)
              (if (char= choice #\y)
                  (save-view-now frame view target on-success)
                  (progn
                    (setf (frame-message frame) "Write cancelled")
                    :redraw)))))
          (t
           (save-view-now frame view target on-success))))
    (error (condition)
      (setf (frame-message frame)
            (format nil "Write file: ~A" condition))
      :redraw)))

(defun save-buffer (frame &optional path-input)
  "Save the current buffer, prompting for a pathname when it has none."
  (when (typep (current-view frame) 'result-view)
    (setf (frame-message frame) "Results are read-only")
    (return-from save-buffer :redraw))
  (let* ((view (current-view frame)) (path (view-filepath view)))
    (cond (path-input (save-buffer-as frame path-input))
          (path (save-view-checked frame view path))
          (t (prompt-save-buffer-as frame)))))

(defun save-buffer-as (frame path-input &optional base-directory)
  "Save the current buffer to PATH-INPUT, confirming an existing target.
Relative paths resolve against BASE-DIRECTORY, by default the current
view's file directory or the default directory when it has no file."
  (when (typep (current-view frame) 'result-view)
    (setf (frame-message frame) "Results are read-only")
    (return-from save-buffer-as :redraw))
  (handler-case
      (let* ((view (current-view frame))
             (pathname (resolve-file-pathname
                        path-input
                        (or base-directory
                            (view-file-directory view)))))
        (if (null pathname)
            (progn
              (setf (frame-message frame) "Write cancelled")
              :redraw)
            (save-view-checked frame view pathname :confirm-overwrite t)))
    (error (condition)
      (setf (frame-message frame) (format nil "Write file: ~A" condition))
      :redraw)))

(defun prompt-save-buffer-as (frame)
  (let* ((view (current-view frame))
         (base (view-file-directory view))
         (initial (directory-prompt-initial base)))
    (prompt-string frame "Write file: "
                   (lambda (input) (save-buffer-as frame input base))
                   initial
                   :completion :path
                   :base-directory base)))

;;; New, switch and kill buffer

(defun new-buffer (frame)
  "Create and switch to a new empty unnamed buffer."
  (handler-case
      (let* ((name (next-buffer-name frame))
             (buffer (core:make-empty-standard-buffer))
             (view (make-view-for-path buffer nil)))
        (setf (view-filepath view) nil
              (view-buffer-name view) name
              (view-modified-p view) nil)
        (switch-to-view frame view)
        (setf (frame-message frame) "")
        :redraw)
    (error (condition)
      (setf (frame-message frame)
            (format nil "New buffer: ~A" condition))
      :redraw)))

(defun switch-buffer (frame name-input)
  "Switch to the buffer named NAME-INPUT."
  (let* ((name (string-trim '(#\Space #\Tab #\Return #\Newline) name-input))
         (view (find-view-by-name frame name)))
    (cond ((zerop (length name))
           (setf (frame-message frame) "Quit")
           :redraw)
          (view
           (switch-to-view frame view)
           (setf (frame-message frame) "")
           :redraw)
          (t
           (setf (frame-message frame)
                 (format nil "No such buffer: ~A" name))
           :redraw))))

(defun prompt-switch-buffer (frame)
  (prompt-string frame "Switch to buffer: "
                 (lambda (input) (switch-buffer frame input)) nil :completion (buffer-name-provider frame)))

(defun kill-buffer-view (frame view)
  "Remove VIEW from FRAME after arranging another visible view when needed."
  (let ((views (terminal-views frame)))
    (cond ((<= (length views) 1)
           (setf (frame-message frame) "Cannot kill the only buffer")
           :redraw)
          (t
           (when (eq view (current-view frame))
             (let ((replacement (find-if (lambda (candidate)
                                           (and (not (eq candidate view))
                                                (typep candidate 'terminal-view)))
                                         (core:views frame))))
               (switch-to-view frame replacement)))
           (setf (core:views frame) (remove view (core:views frame)))
           (setf (view-saved-viewport view) nil)
           (setf (frame-message frame) "")
           :redraw))))

(defun kill-buffer (frame name-input)
  "Kill the buffer named NAME-INPUT, confirming when it is modified."
  (let* ((name (string-trim '(#\Space #\Tab #\Return #\Newline) name-input))
         (view (find-view-by-name frame name)))
    (cond ((zerop (length name))
           (setf (frame-message frame) "Quit")
           :redraw)
          ((null view)
           (setf (frame-message frame)
                 (format nil "No such buffer: ~A" name))
           :redraw)
          ((view-modified-p view)
           (prompt-choice
            frame
            (format nil "Discard changes in ~A? (y discard, n cancel) "
                    (view-display-name view))
            '(#\y #\n)
            (lambda (choice)
              (if (char= choice #\y)
                  (kill-buffer-view frame view)
                  (progn
                    (setf (frame-message frame) "Kill cancelled")
                    :redraw)))))
          (t (kill-buffer-view frame view)))))

(defun prompt-kill-buffer (frame)
  (prompt-string frame "Kill buffer: "
                 (lambda (input) (kill-buffer frame input)) nil :completion (buffer-name-provider frame)))

;;; Exit confirmation for all modified buffers

(defun save-exit-view (frame view continue)
  "Save dirty VIEW for exit, then invoke CONTINUE; cancel on failure."
  (let ((pathname (view-filepath view)))
    (if pathname
        (save-view-checked frame view pathname
                           :confirm-overwrite nil
                           :on-success continue)
        (let* ((base (view-file-directory view))
               (initial (directory-prompt-initial base)))
          (prompt-string
           frame "Write file: "
           (lambda (input)
             (handler-case
                 (let ((resolved (resolve-file-pathname input base)))
                   (if resolved
                       (save-view-checked frame view resolved
                                          :confirm-overwrite t :on-success continue)
                       (progn (setf (frame-message frame) "Exit cancelled") :redraw)))
               (error (condition)
                 (setf (frame-message frame) (format nil "Write file: ~A" condition))
                 :redraw)))
           initial
           :completion :path
           :base-directory base)))))

(defun prompt-exit-dirty (frame views)
  (let* ((view (first views))
         (rest (rest views))
         (name (view-display-name view)))
    (prompt-choice
     frame
     (format nil "Unsaved changes in ~A: (s save, y discard, n cancel) " name)
     '(#\y #\n #\s)
     (lambda (choice)
       (case choice
         (#\n
          (setf (frame-message frame) "Exit cancelled")
          :redraw)
         (#\y
          (if rest
              (prompt-exit-dirty frame rest)
              :exit))
         (#\s
          (save-exit-view frame view
                          (lambda ()
                            (if rest
                                (prompt-exit-dirty frame rest)
                                :exit))))
         (t
          (setf (frame-message frame) "Exit cancelled")
          :redraw))))))

(defun request-file-exit (frame)
  "Return :EXIT after every modified buffer is saved or discarded."
  (let ((dirty (dirty-views frame)))
    (if (null dirty)
        :exit
        (prompt-exit-dirty frame dirty))))

;;; Registered commands and key bindings

(register-command "find-file" #'prompt-find-file nil
                  :category :files
                  :mutation-policy :workspace
                  :completion :path
                  :summary "Visit or create a file in a buffer")
(register-command "save-buffer" #'save-buffer nil
                  :category :files
                  :mutation-policy :file
                  :summary "Save the current buffer to its file")
(register-command "save-buffer-as" #'prompt-save-buffer-as nil
                  :category :files
                  :mutation-policy :file
                  :completion :path
                  :summary "Save the current buffer under a new file name")
(register-command "insert-file" #'prompt-insert-file nil
                  :category :files
                  :mutation-policy :buffer
                  :completion :path
                  :summary "Insert a file's contents into the current buffer")
(register-command "new-buffer" #'new-buffer nil
                  :category :files
                  :mutation-policy :workspace
                  :summary "Create and switch to an empty buffer")
(register-command "switch-buffer" #'prompt-switch-buffer nil
                  :category :files
                  :mutation-policy :workspace
                  :summary "Switch the current window to another buffer")
(register-command "kill-buffer" #'prompt-kill-buffer nil
                  :category :files
                  :mutation-policy :workspace
                  :summary "Kill a buffer")

(bind-key *global-table* '((:control #\x) (:control #\f)) "find-file")
(bind-key *global-table* '((:control #\x) (:control #\s)) "save-buffer")
(bind-key *global-table* '((:control #\x) (:control #\w)) "save-buffer-as")
(bind-key *global-table* '((:control #\x) #\i) "insert-file")
(bind-key *global-table* '((:control #\x) (:control #\n)) "new-buffer")
(bind-key *global-table* '((:control #\x) #\b) "switch-buffer")
(bind-key *global-table* '((:control #\x) #\k) "kill-buffer")
