(cl:in-package #:second-climacs-base)

;;; A BUFFER is an object that holds data to be operated on and
;;; displayed.  An instance of this class typically contains a
;;; reference to another object, perhaps provided by an external
;;; library.
;;;
;;; A typical situation would be that a subclass of BUFFER contains a
;;; slot holding a reference to a text.editor-buffer buffer object.

(defclass buffer () ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function FILL-BUFFER-FROM-STREAM.
;;;
;;; This function takes a cursor, and inserts the contents of the
;;; character stream STREAM at the position of the cursor.

(defgeneric fill-buffer-from-stream (cursor stream))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function BUFFER-FILE-PATHNAME
;;;
;;; Return BUFFER's visisted file pathname, or NIL when it has none.

(defgeneric buffer-file-pathname (buffer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function BUFFER-UNDO-STATE
;;;
;;; Return BUFFER's undo state, or NIL when it has none.  The state is
;;; owned by the buffer object so it is not retained after the buffer is
;;; discarded, and so frontends can attach their own history format
;;; without a global side table.

(defgeneric buffer-undo-state (buffer))

(defgeneric (setf buffer-undo-state) (new-value buffer))
