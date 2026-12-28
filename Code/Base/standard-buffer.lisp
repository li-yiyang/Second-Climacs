(cl:in-package #:second-climacs-base)

;;; A STANDARD-BUFFER is a buffer that is restricted to contain a
;;; text.editor-buffer buffer.

(defclass standard-buffer (edit.search:search-state-mixin
                           edit:multiple-site-mixin
                           edit:site-mixin
                           text.editor-buffer.standard-buffer:buffer
                           buffer)
  ;; Expression queries start from a cursor, not a frontend or its current view.
  ;; The association lives no longer than the buffer itself.
  ((%analyzer   :initform nil :accessor buffer-analyzer)
   (%filepath   :initform nil :accessor buffer-file-pathname)
   (%undo-state :initform nil :accessor buffer-undo-state)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function MAKE-EMPTY-STANDARD-BUFFER.

(defun make-empty-standard-buffer ()
  (let* ((line (make-instance 'text.editor-buffer.standard-line:line
                              :first-line-p t :last-line-p t))
         (buffer (make-instance 'standard-buffer :initial-line line)))
    buffer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function BUFFER-CONTENTS.
;;
;;; The single implementation of whole-buffer text extraction used by file
;;; saving and by the rare whole-buffer CLEAR undo path.

(defun buffer-contents (buffer)
  "Return BUFFER's exact text as a fresh string, with newlines only between
source lines.
Traverse the buffer once through the public UPDATE protocol with a negative
time so every line is reported in order without per-line line-number lookups."
  (let* ((line-count (b:line-count buffer))
         (separator-count (max 0 (1- line-count)))
         (result (make-string (+ (b:item-count buffer) separator-count)))
         (position 0)
         (line-index 0))
    (labels ((copy-line (line)
               (let ((items (b:items line)))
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
                     :for line = (b:find-line buffer line-index)
                     :do (copy-line line))))
      (b:update buffer -1 #'copy-line #'skip-lines #'copy-line #'copy-line))
    result))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Method on FILL-BUFFER-FROM-STREAM.

(defmethod fill-buffer-from-stream ((cursor b:cursor) stream)
  (loop for char = (read-char stream nil nil)
        until (null char)
        do (edit:insert-item cursor char)))
