;;;; undo.lisp --- Per-buffer undo and redo snapshots.

(in-package #:second-climacs-term-base)

(defstruct undo-site
  point-line point-index
  mark-line mark-index
  mark-active-p)

(defstruct undo-snapshot
  text
  sites)

(defstruct buffer-undo-state
  (undo () :type list)
  (redo () :type list))

(defvar *buffer-undo-states* (make-hash-table :test #'eq))
(defvar *undo-transaction-active* nil)
(defvar *undo-command-active* nil)
(defvar *undo-limit* 500)

(defun buffer-undo-state (buffer)
  (or (gethash buffer *buffer-undo-states*)
      (setf (gethash buffer *buffer-undo-states*)
            (make-buffer-undo-state))))

(defun snapshot-site (site)
  (let ((point (edit:point site))
        (mark (edit:mark site)))
    (make-undo-site
     :point-line (c:line-number point)
     :point-index (c:index point)
     :mark-line (and mark (c:line-number mark))
     :mark-index (and mark (c:index mark))
     :mark-active-p (and mark (edit:mark-active-p site)))))

(defun capture-undo-snapshot (buffer)
  (make-undo-snapshot :text (buffer-file-contents buffer)
                      :sites (mapcar #'snapshot-site (edit:sites buffer))))

(defun record-undo-change (buffer snapshot)
  (unless *undo-command-active*
    (let ((state (buffer-undo-state buffer)))
      (push snapshot (buffer-undo-state-undo state))
      (setf (buffer-undo-state-redo state) nil)
      (when (> (length (buffer-undo-state-undo state)) *undo-limit*)
        (setf (buffer-undo-state-undo state)
              (subseq (buffer-undo-state-undo state) 0 *undo-limit*))))))

(defun call-with-undo-transaction (buffer thunk)
  "Run THUNK, recording BUFFER's prior state as one undo step if it changes."
  (if *undo-transaction-active*
      (funcall thunk)
      (let ((*undo-transaction-active* t)
            (before (capture-undo-snapshot buffer)))
        (unwind-protect
             (funcall thunk)
          (unless *undo-command-active*
            (let ((after (buffer-file-contents buffer)))
              (unless (string= (undo-snapshot-text before) after)
                (record-undo-change buffer before))))))))

(defun undo-clamp-position (buffer position)
  (let* ((line (max 0 (min (car position) (1- (c:line-count buffer)))))
         (line-object (c:find-line buffer line))
         (index (max 0 (min (cdr position) (c:item-count line-object)))))
    (cons line index)))

(defun undo-replace-buffer-text (buffer text)
  (c:clear buffer)
  (let ((point (edit:point (edit:site buffer))))
    (edit:move-cursor-to-line point 0 0)
    (when (plusp (length text))
      (edit:insert-items point text))))

(defun undo-restore-site (buffer site snapshot)
  (let ((position (undo-clamp-position
                   buffer (cons (undo-site-point-line snapshot)
                                (undo-site-point-index snapshot)))))
    (edit:move-cursor-to-line (edit:point site) (car position) (cdr position))
    (setf (edit:preferred-column site) (cdr position)))
  (let ((mark-line (undo-site-mark-line snapshot)))
    (if (null mark-line)
        (let ((mark (edit:mark site)))
          (when mark
            (edit:detach mark)
            (setf (edit:mark site) nil
                  (edit:mark-active-p site) nil)))
        (let* ((position (undo-clamp-position
                          buffer (cons mark-line (undo-site-mark-index snapshot))))
               (mark (edit:mark site)))
          (unless mark
            (setf mark (edit:clone-cursor (edit:point site))
                  (edit:mark site) mark))
          (edit:move-cursor-to-line mark (car position) (cdr position))
          (setf (edit:mark-active-p site) (undo-site-mark-active-p snapshot)))))
  site)

(defun undo-restore-snapshot (frame buffer snapshot)
  (undo-replace-buffer-text buffer (undo-snapshot-text snapshot))
  (let* ((sites (undo-snapshot-sites snapshot))
         (primary (edit:site buffer))
         (others (edit:other-sites buffer)))
    (when (first sites)
      (undo-restore-site buffer primary (first sites)))
    (if (= (length others) (1- (length sites)))
        (loop :for site :in others
              :for site-snapshot :in (rest sites)
              :do (undo-restore-site buffer site site-snapshot))
        (progn
          (edit:remove-other-sites buffer)
          (dolist (site-snapshot (rest sites))
            (let* ((position (undo-clamp-position
                              buffer (cons (undo-site-point-line site-snapshot)
                                           (undo-site-point-index site-snapshot))))
                   (site (edit:push-site-at
                          buffer (c:find-line buffer (car position))
                          (cdr position))))
              (undo-restore-site buffer site site-snapshot)))))
    (setf (window-follow-p (current-window frame)) t)))

(defun com-undo (frame)
  "Undo the most recent buffer edit in FRAME's current view."
  (let* ((buffer (c:buffer (current-cursor frame)))
         (state (buffer-undo-state buffer))
         (snapshot (pop (buffer-undo-state-undo state))))
    (if (null snapshot)
        (progn
          (setf (frame-message frame) "No further undo information")
          :redraw)
        (let ((*undo-command-active* t))
          (push (capture-undo-snapshot buffer) (buffer-undo-state-redo state))
          (undo-restore-snapshot frame buffer snapshot)
          (setf (frame-message frame) "Undo")
          :redraw))))

(defun com-redo (frame)
  "Redo the most recently undone buffer edit in FRAME's current view."
  (let* ((buffer (c:buffer (current-cursor frame)))
         (state (buffer-undo-state buffer))
         (snapshot (pop (buffer-undo-state-redo state))))
    (if (null snapshot)
        (progn
          (setf (frame-message frame) "No further redo information")
          :redraw)
        (let ((*undo-command-active* t))
          (push (capture-undo-snapshot buffer) (buffer-undo-state-undo state))
          (undo-restore-snapshot frame buffer snapshot)
          (setf (frame-message frame) "Redo")
          :redraw))))
