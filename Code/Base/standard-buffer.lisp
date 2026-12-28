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
  ((%analyzer :initform nil :accessor buffer-analyzer)
   (%filepath :initform nil :accessor buffer-file-pathname)))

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
;;; Method on FILL-BUFFER-FROM-STREAM.

(defmethod fill-buffer-from-stream ((cursor b:cursor) stream)
  (loop for char = (read-char stream nil nil)
        until (null char)
        do (edit:insert-item cursor char)))
