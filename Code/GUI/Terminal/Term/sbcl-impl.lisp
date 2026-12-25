;;;; sbcl-impl.lisp --- Native POSIX terminal driver for SBCL.

(in-package #:term)

;; TIOCGWINSZ is _IOR('t', 104, struct winsize) on Darwin and the
;; BSD-style Linux ABIs; the generic Linux ioctl ABI uses a fixed number.
(defconstant +tiocgwinsz+
  #+(or darwin (and linux (or ppc ppc64 mips sparc))) #x40087468
  #+(and linux (not (or ppc ppc64 mips sparc))) #x5413
  #-(or darwin linux) nil)

(defun sbcl-terminal-size ()
  ;; struct winsize contains rows, columns and two pixel dimensions.
  (sb-alien:with-alien ((size (array sb-alien:unsigned-short 4)))
    (sb-posix:ioctl 0 +tiocgwinsz+ (sb-alien:addr size))
    (values (sb-alien:deref size 1) (sb-alien:deref size 0))))

(defun sbcl-raw-termios ()
  (let ((raw (sb-posix:tcgetattr 0)))
    (setf (sb-posix:termios-iflag raw)
          (logandc2 (sb-posix:termios-iflag raw)
                    (logior sb-posix:ignbrk sb-posix:brkint sb-posix:parmrk
                            sb-posix:istrip sb-posix:inlcr sb-posix:igncr
                            sb-posix:icrnl sb-posix:ixon))
          (sb-posix:termios-oflag raw)
          (logandc2 (sb-posix:termios-oflag raw) sb-posix:opost)
          (sb-posix:termios-cflag raw)
          (logior sb-posix:cs8 (logandc2 (sb-posix:termios-cflag raw)
                                         (logior sb-posix:csize sb-posix:parenb)))
          (sb-posix:termios-lflag raw)
          (logandc2 (sb-posix:termios-lflag raw)
                    (logior sb-posix:echo sb-posix:echonl sb-posix:icanon
                            sb-posix:isig sb-posix:iexten))
          ;; Only the readiness wait may block, not the subsequent read.
          (aref (sb-posix:termios-cc raw) sb-posix:vmin) 0
          (aref (sb-posix:termios-cc raw) sb-posix:vtime) 0)
    raw))

(defun sbcl-read-bytes (buffer timeout)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type real timeout))
  (cond ((zerop (length buffer)) (values 0 :data))
        ((not (sb-sys:wait-until-fd-usable 0 :input timeout nil))
         (values 0 :timeout))
        (t
         (handler-case
             (sb-sys:with-pinned-objects (buffer)
               (let ((count (sb-posix:read 0 (sb-sys:vector-sap buffer) (length buffer))))
                 (values count (if (zerop count) :eof :data))))
           (sb-posix:syscall-error (condition)
             (case (sb-posix:syscall-errno condition)
               (#.sb-posix:eintr (values 0 :interrupted))
               (#.sb-posix:eagain (values 0 :timeout))
               (otherwise (error condition))))))))

(defun sbcl-write-string (string)
  (declare (type string string))
  ;; Use the byte side of stdout regardless of the locale's external format.
  (write-sequence (sb-ext:string-to-octets string :external-format :utf-8)
                  sb-sys:*stdout*)
  (finish-output sb-sys:*stdout*))

(defmethod call-with-native-driver ((backend (eql :native)) function)
  (unless +tiocgwinsz+
    (error "Unsupported terminal ioctl ABI on ~A." (software-type)))
  (unless (and (eql 1 (sb-unix:unix-isatty 0))
               (eql 1 (sb-unix:unix-isatty 1)))
    (error "Standard input and output must both be terminals."))
  (let ((saved (sb-posix:tcgetattr 0))
        (raw   (sbcl-raw-termios)))
    (unwind-protect
         (progn
           (sb-posix:tcsetattr 0 sb-posix:tcsanow raw)
           (funcall function #'sbcl-terminal-size #'sbcl-read-bytes #'sbcl-write-string))
      ;; A hung-up Linux PTY can return EOF and then reject TCSETATTR.
      (handler-case (sb-posix:tcsetattr 0 sb-posix:tcsanow saved)
        (sb-posix:syscall-error (condition)
          (when (eql 1 (sb-unix:unix-isatty 0))
            (error condition)))))))

;;;; sbcl-impl.lisp ends here
