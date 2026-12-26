(cl:in-package #:second-climacs-syntax-common-lisp)

(defgeneric set-common-lisp-mode (view)
  (:documentation
   "Put VIEW into Common Lisp mode while preserving its buffer and metadata.
Frontends with their own view class specialize this generic function."))

(defmethod set-common-lisp-mode ((view view))
  (let ((analyzer (base:analyzer view)))
    (when (typep analyzer 'ip:analyzer)
      (let ((buffer (ip:buffer analyzer)))
        (when buffer
          (setf (buffer-analyzer buffer) analyzer)))))
  view)
