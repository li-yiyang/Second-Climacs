;;;; miser-impl.lisp --- Native terminal driver for Miser.

(in-package #:term)

(defmethod call-with-native-driver ((backend (eql :native)) function)
  (unless (and (miser-term:terminal-p *standard-input*)
               (miser-term:terminal-p *standard-output*))
    (error "Standard input and output must both be terminals."))
  (miser-term:with-raw-mode ()
    (flet ((dimensions ()
             (multiple-value-bind (rows cols) (miser-term:terminal-size)
               ;; A 0x0 PTY yields two NILs; treat it like SBCL's zero size.
               (values (or cols 0) (or rows 0))))
           (read-bytes (buffer timeout)
             (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
                      (type real timeout))
             (miser-term:read-bytes buffer :timeout timeout))
           (write-output (string)
             (declare (type string string))
             ;; Miser's standard output uses UTF-8.
             (write-string string *standard-output*)
             (finish-output *standard-output*)))
      (funcall function #'dimensions #'read-bytes #'write-output))))

;;;; miser-impl.lisp ends here
