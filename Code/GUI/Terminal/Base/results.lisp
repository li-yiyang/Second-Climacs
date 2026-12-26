;;;; results.lisp --- Generated documents with stable, non-textual targets.
(in-package #:second-climacs-term-base)

(defstruct (result-row (:constructor result-row (text &optional target))) text target)
(defvar *results-table* (make-command-table *global-table*))
(defmethod major-mode ((view result-view)) :results)
(defmethod view-command-table ((view result-view)) *results-table*)

(defun text-result-rows (text)
  (with-input-from-string (stream text)
    (loop for line = (read-line stream nil) while line collect (result-row line))))

(defun result-selection (frame)
  (let ((view (current-view frame)))
    (when (typep view 'result-view)
      (aref (result-rows view) (c:line-number (current-cursor frame))))))

(defun show-results (frame title content &key visit refresh replace)
  "CONTENT is a string or a list of single-line RESULT-ROWs. VISIT accepts
FRAME and a row target; REFRESH is a thunk returning fresh content. Build the
new document before switching so producer failures leave the old view intact."
  (let* ((source (current-view frame))
         (old (and replace (typep source 'result-view) source))
         (origin (if old (result-origin old) source))
         (previous (and old (result-row-target (result-selection frame))))
         (items (if (stringp content) (text-result-rows content) content))
         (rows (coerce (or items (list (result-row "No results"))) 'vector))
         (buffer (core:make-empty-standard-buffer))
         (view (make-instance 'result-view :rows rows :origin origin
                              :producer refresh :visit visit
                              :analyzer (make-view-analyzer 'terminal-view buffer)))
         (point (edit:point buffer))
         (index (or (and previous (position previous rows :key #'result-row-target :test #'equal)) 0)))
    (edit:insert-items point
      (with-output-to-string (out)
        (loop for row across rows for i from 0 do
          (unless (zerop i) (terpri out))
          (write-string (prompt-paste-text (result-row-text row)) out))))
    (edit:move-cursor-to-line point index 0)
    (setf (view-buffer-name view) title (view-modified-p view) nil)
    (switch-to-view frame view)
    (when old (setf (result-resume view) (result-resume old)
                    (core:views frame) (remove old (core:views frame))))
    (setf (frame-message frame) "n/p move  RET visit  g refresh  q return")
    :redraw))

(defun result-move (frame delta)
  (let ((index (+ (c:line-number (current-cursor frame)) delta)))
    (if (< -1 index (length (result-rows (current-view frame))))
        (move-primary frame (cons index 0))
        (setf (frame-message frame) "No more results")))
  :redraw)

(defun result-visit (frame)
  (let* ((view (current-view frame)) (target (result-row-target (result-selection frame))))
    (if (and target (result-visitor view))
        (funcall (result-visitor view) frame target)
        (progn (setf (frame-message frame) "No target on this line") :redraw))))

(defun result-refresh (frame)
  (let* ((view (current-view frame)) (producer (result-producer view)))
    (if producer
        (show-results frame (view-buffer-name view) (funcall producer)
                      :visit (result-visitor view) :refresh producer :replace t)
        (progn (setf (frame-message frame) "Static results") :redraw))))

(defun result-quit (frame)
  (let* ((view (current-view frame)) (source (result-origin view)))
    (cond ((member source (core:views frame))
           (switch-to-view frame source)
           (setf (core:views frame) (remove view (core:views frame))
                 (frame-message frame) "")
           (when (result-resume view) (funcall (result-resume view))))
          (t (setf (frame-message frame) "Original buffer no longer exists"))))
  :redraw)
