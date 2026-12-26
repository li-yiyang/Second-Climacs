(cl:in-package #:second-climacs-syntax-common-lisp)

(defmethod base:buffer ((analyzer ip:analyzer))
  (ip:buffer analyzer))

(defmethod base:update-analyzer-from-buffer ((analyzer ip:analyzer) buffer)
  (declare (ignore buffer))
  (ip:update analyzer))

(defclass view (base:view) ())

(defmethod initialize-instance :after ((instance view) &key buffer)
  (let ((analyzer (make-instance 'ip:analyzer :buffer buffer)))
    (reinitialize-instance instance :analyzer analyzer)
    (when buffer
      (setf (buffer-analyzer buffer) analyzer))))

(defmethod base:view-name ((view view))
  "Common Lisp")

(setf (base:view-class "lisp") 'view
      (base:view-class "asd")  'view)
