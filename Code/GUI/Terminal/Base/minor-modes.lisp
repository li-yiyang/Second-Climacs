;;;; minor-modes.lisp --- Editing minor modes and their shared commands.

(in-package #:second-climacs-term-base)

;;; Typed-character operations

(defun insert-typed-character (cursor character overwrite-p)
  "Insert CHARACTER at CURSOR, replacing the character at point in overwrite mode.
At end of line overwrite mode inserts instead of replacing the newline."
  (when (and overwrite-p (not (c:end-of-line-p cursor)))
    (c:delete-item-after cursor))
  (edit:insert-item cursor character))

(defun line-text-at-cursor (cursor)
  (coerce (c:items (c:line cursor)) 'string))

(defun line-indentation-end (text)
  "Return the index of the first non-whitespace character in TEXT."
  (or (position-if-not (lambda (character)
                         (member character '(#\Space #\Tab)))
                       text)
      (length text)))

(defun auto-fill-break-index (text fill-column)
  "Return the index of a whitespace character to replace with a line break.
Only whitespace strictly before FILL-COLUMN and after the indentation is
considered; NIL means the line cannot be broken there without splitting its
indentation."
  (let ((limit (min (1- (length text)) (1- fill-column)))
        (first-break (1+ (line-indentation-end text))))
    (loop :for index :from limit :downto first-break
          :when (member (char text index) '(#\Space #\Tab))
            :return index)))

(defun auto-fill-line (cursor fill-column)
  "Break the line at CURSOR when it exceeds FILL-COLUMN.
The break replaces the last whitespace before FILL-COLUMN and moves the
remaining tail to a new line."
  (let* ((text (line-text-at-cursor cursor))
         (line-number (c:line-number cursor))
         (point-index (c:index cursor))
         (length (length text)))
    (when (and (> fill-column 0) (> length fill-column))
      (let ((break (auto-fill-break-index text fill-column)))
        (when break
          (let* ((tail-start
                   (loop :for index = break :then (1+ index)
                         :while (and (< index length)
                                     (member (char text index)
                                             '(#\Space #\Tab)))
                         :finally (return index)))
                 (tail (subseq text tail-start)))
            (edit:with-cloned-cursor (work cursor)
              (edit:move-cursor-to-line work line-number break)
              (loop :repeat (- length break) :do (c:delete-item-after work))
              (edit:insert-item work #\Newline)
              (edit:insert-items work tail))
            (cond ((<= point-index break)
                   (edit:move-cursor-to-line cursor line-number point-index))
                  ((< point-index tail-start)
                   (edit:move-cursor-to-line cursor (1+ line-number) 0))
                  (t
                   (edit:move-cursor-to-line cursor (1+ line-number)
                                             (- point-index tail-start))))))))))

(defun indent-new-line-at-cursor (cursor)
  "Insert a newline at CURSOR and ensure the new line has the original indent.
Leading spaces or tabs moved to the new line are replaced by the exact
indentation of the original line, so splitting inside indentation or before
separator whitespace does not duplicate it."
  (let* ((text (line-text-at-cursor cursor))
         (indent-end (line-indentation-end text))
         (indent (subseq text 0 indent-end)))
    (edit:insert-item cursor #\Newline)
    (let* ((line-text (line-text-at-cursor cursor))
           (existing-end
             (loop :for index :from (c:index cursor) :below (length line-text)
                   :while (member (char line-text index) '(#\Space #\Tab))
                   :finally (return index))))
      (loop :repeat (- existing-end (c:index cursor))
            :do (c:delete-item-after cursor))
      (edit:insert-items cursor indent))))

;;; Fill column and indentation commands

(defun parse-fill-column-argument (value)
  "Parse VALUE as a fill column, or return NIL for blank input."
  (cond ((null value) nil)
        ((integerp value) value)
        ((stringp value)
         (let ((trimmed
                 (string-trim '(#\Space #\Tab #\Newline #\Return) value)))
           (if (zerop (length trimmed))
               nil
               (parse-integer trimmed :junk-allowed nil))))
        (t
         (error "Fill column must be a positive integer, got ~S." value))))

(defun validate-fill-column-argument (value)
  "Validate a fill column prompt answer; blank selects the column after point."
  (handler-case
      (let ((column (parse-fill-column-argument value)))
        (if (or (null column) (plusp column))
            (values t nil)
            (values nil "fill column must be a positive integer")))
    (condition (condition)
      (values nil (princ-to-string condition)))))

(defun com-set-fill-column (frame column-input)
  "Set the current view's fill column from COLUMN-INPUT.
Blank input uses the one-based column after point."
  (let* ((view (current-view frame))
         (column (or (parse-fill-column-argument column-input)
                     (max 1 (1+ (c:index (current-cursor frame)))))))
    (setf (view-fill-column view) column
          (frame-message frame) (format nil "Fill column set to ~D" column))
    :redraw))

(defun com-indent-new-line (frame)
  "Insert a newline with the current line's leading indentation."
  (perform-edit frame 'indent-new-line-at-cursor))

;;; Command registrations

(register-mode-command "set-fill-column" #'com-set-fill-column
                        :modes nil
                        :category :editing
                        :mutation-policy :configuration
                        :prompts '((:label "Set fill column: "
                                    :validate validate-fill-column-argument))
                        :summary "Set the current view's fill column"
                        :documentation "Set the fill column used by auto-fill in the current view only. A blank answer uses the one-based column after point; otherwise enter a positive integer.")

(register-mode-command "indent-new-line" #'com-indent-new-line
                        :modes nil
                        :category :editing
                        :mutation-policy :buffer
                        :summary "Insert a newline with the current indentation"
                        :documentation "Insert a newline at point and give the new line the exact leading spaces or tabs of the original line. Leading whitespace moved from point to the new line is replaced rather than duplicated. With Return Indents mode enabled, Return is bound to this command.")

(register-minor-mode-toggle "overwrite-mode" :overwrite
                            :summary "Toggle overwrite editing"
                            :documentation "Toggle overwrite mode in the current view. Typed characters replace the character at point; at end of line they insert instead of replacing the newline. An optional prefix argument enables when positive and disables when zero.")

(register-minor-mode-toggle "auto-fill-mode" :auto-fill
                            :summary "Toggle automatic line filling"
                            :documentation "Toggle auto-fill mode in the current view. Typing a space or sentence punctuation marks (., ?, !) breaks a line that exceeds the view's fill column at the last whitespace after its indentation and before the fill column. An optional prefix argument enables when positive and disables when zero.")

(register-minor-mode-toggle "return-indents-mode" :return-indents
                            :summary "Toggle indented Return"
                            :documentation "Toggle Return Indents mode in the current view. While enabled, Return inserts a newline with the current line's leading indentation via indent-new-line, without duplicating whitespace moved to the new line. An optional prefix argument enables when positive and disables when zero.")

;;; Minor mode tables and definitions

(defvar *return-indents-command-table*
  (let ((table (make-command-table)))
    (bind-key table '(:return) "indent-new-line")
    table))

(register-minor-mode :overwrite "Overwrite" :priority 10)

(register-minor-mode :auto-fill "Auto Fill" :priority 20)

(register-minor-mode :return-indents "Return Indents" :priority 30
                     :table *return-indents-command-table*)
