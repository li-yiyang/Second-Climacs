(cl:in-package #:second-climacs-syntax-common-lisp)

(define-condition no-buffer-analyzer (base:climacs-error)
  ((%buffer :initarg :buffer :reader no-analyzer-buffer))
  (:report
   (lambda (condition stream)
     (format stream "No syntax analyzer is registered for buffer ~A."
             (no-analyzer-buffer condition)))))

;;; Expression interface

(defmethod edit.exp:range ((expression ip:wad))
  (let* ((start-line   (ip:absolute-start-line expression))
         (start-column (ip:start-column expression))
         (end-line     (+ start-line (ip:height expression)))
         (end-column   (ip:end-column expression)))
    (values start-line start-column end-line end-column)))

(defmethod edit.exp:children ((expression ip:wad))
  (ip:children expression))

(defmethod edit.exp:children ((expression ip:atom-wad))
  ;; Present a pathname as an atom with potential `text-wad' children,
  ;; but skip the `atom-wad' for the string in between.
  (if (typep (cst:raw expression) 'pathname)
      (alexandria:mappend #'ip:children (ip:children expression))
      (ip:children expression)))

(defmethod edit.exp:map-expressions-containing-cursor-using-buffer
    ((function    t)
     (buffer      base:standard-buffer)
     (cursor      b:cursor)
     (syntax-tree t)
     &key (start-relation '<=) (end-relation '<))
  (let* ((analyzer      (buffer-analyzer buffer))
         (cursor-line   (b:line-number cursor))
         (cursor-column (b:index cursor))
         ;; Defer reporting some wads so that we can filter based on
         ;; the parent. The use case is not reporting the string
         ;; `atom-wad' child of a pathname `atom-wad'.
         (deferred      nil)
         (innermostp    t))
    (unless (typep analyzer 'ip:analyzer)
      (error 'no-buffer-analyzer :buffer buffer))
    ;; Expression operations may run before the next redisplay.
    (ip:update analyzer)
    (let ((cache (ip:cache analyzer)))
      (flet ((flush ()
               (when (not (null deferred))
                 (funcall function deferred)
                 (setf deferred nil))))
        (ip:map-wads-containing-position
         (lambda (absolute-line-number wad)
           (declare (ignore absolute-line-number))
           (cond ((not innermostp)
                  (when (not (null deferred))
                    (if (and (typep wad 'ip:atom-wad)
                             (typep (cst:raw wad) 'pathname))
                        (setf deferred nil)
                        (flush)))
                  (funcall function wad))
                 ((typep wad 'ip:text-wad)) ; filter out `text-wad's
                 (t
                  (setf deferred   wad
                        innermostp nil))))
         cache cursor-line cursor-column :start-relation start-relation
                                         :end-relation   end-relation)
        (flush)))))

;;; Forward structure editing workaround
;;;
;;; SBCL 2.6.10 compiles the upstream forward EJECT branch's
;;; (VALUES-LIST (REVERSE ...)) into a call to the undefined internal
;;; function SB-C::REVERSE-VALUES-LIST.  Keep the same behavior without
;;; VALUES-LIST so terminal structural editing works on that compiler.

(defun eject-compound-expression-p (expression buffer)
  (multiple-value-bind (start-line start-column end-line end-column)
      (edit.exp:range expression)
    (declare (ignore start-line start-column))
    (and (plusp end-column)
         (< end-line (b:line-count buffer))
         (let ((line (b:find-line buffer end-line)))
           (eql (b:item line (1- end-column)) #\))))))

(defun move-to-expression-boundary (cursor expression which)
  (multiple-value-bind (start-line start-column end-line end-column)
      (edit.exp:range expression)
    (ecase which
      ((:start :backward)
       (edit:move-cursor-to-line cursor start-line start-column))
      ((:end :forward)
       (edit:move-cursor-to-line cursor end-line end-column)))))

(defun eject-forward (cursor unit)
  (let* ((syntax-tree (edit.exp:syntax-tree unit))
         (buffer (b:buffer cursor))
         (expression
           (block nil
             (edit.exp:map-expressions-containing-cursor
              (lambda (expression)
                (when (eject-compound-expression-p expression buffer)
                  (return expression)))
              cursor syntax-tree
              :start-relation '<= :end-relation '<)
             nil)))
    (when (null expression)
      (error 'edit.exp:cursor-not-inside-expression-error :cursor cursor))
    (let* ((children (edit.exp:children expression))
           (last-two (last children 2))
           (sibling (first last-two))
           (child (second last-two)))
      (when (null child)
        (error 'edit.exp:expression-does-not-have-children-error
               :cursor cursor :expression expression))
      (edit:with-cloned-cursor (sibling-boundary cursor)
        (if (null sibling)
            (move-to-expression-boundary sibling-boundary child :backward)
            (move-to-expression-boundary sibling-boundary sibling :forward))
        (edit:with-cloned-cursor (child-boundary cursor)
          (move-to-expression-boundary child-boundary child :forward)
          (edit:with-cloned-cursor (boundary cursor)
            (move-to-expression-boundary boundary expression :forward)
            (let ((adjusted-cursor-p nil))
              (loop :while (b:location<= sibling-boundary cursor)
                    :do (setf adjusted-cursor-p t)
                        (edit:move-item-backward cursor))
              (shiftf (edit:items sibling-boundary sibling-boundary :forward)
                      (edit:items child-boundary boundary :forward)
                      "")
              (when adjusted-cursor-p
                (edit:move-item-forward cursor)))))))))
