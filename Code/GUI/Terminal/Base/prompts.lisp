;;;; prompts.lisp --- Cancellable UTF-8 prompt state and rendering.

(in-package #:second-climacs-term-base)

(defstruct prompt-state
  "State of an active single-line prompt.

Slot Values:
+ KIND: :string for editable text or :choice for one character from CHOICES;
+ LABEL: prompt label exactly as supplied by the caller;
+ INPUT: editable UTF-8 string for a :string prompt (initially the initial value);
+ CURSOR: character index of the input cursor (initially at the end);
+ CHOICES: list of acceptable characters for a :choice prompt;
+ CONTINUATION: function called with the accepted string or downcased choice;
+ LEFT: cached display column scrolled off the left edge to keep the cursor visible."
  (kind :string :type (member :string :choice))
  (label "" :type string)
  (input "" :type string)
  (cursor 0 :type (integer 0 *))
  (choices () :type list)
  (continuation nil :type (or null function))
  (left 0 :type (integer 0 *)))

(defun validate-continuation (continuation)
  (unless (or (functionp continuation)
              (and (symbolp continuation) (fboundp continuation)))
    (error "Prompt continuation must be a function designator, got ~S."
           continuation))
  (coerce continuation 'function))

(defun choice-prompt-label (label choices)
  "Render LABEL plus a hint for CHOICES without duplicating an existing hint."
  (let ((hint (format nil "(~{~A~^/~})"
                      (mapcar #'char-downcase choices))))
    (cond ((or (search hint label)
               (every (lambda (choice) (search (format nil "~C " choice) label)) choices))
           label)
          ((or (zerop (length label))
               (char= (char label (1- (length label))) #\Space))
           (concatenate 'string label hint " "))
          (t
           (concatenate 'string label " " hint " ")))))

(defun prompt-full-text (state)
  (ecase (prompt-state-kind state)
    (:string (concatenate 'string
                          (prompt-state-label state)
                          (prompt-state-input state)))
    (:choice (choice-prompt-label (prompt-state-label state)
                                  (prompt-state-choices state)))))

(defun prompt-full-cursor (state)
  (ecase (prompt-state-kind state)
    (:string (+ (length (prompt-state-label state))
                (prompt-state-cursor state)))
    (:choice (let ((text (prompt-full-text state)))
               ;; Park the caret on the trailing space, not beyond it.
               (length (string-right-trim '(#\Space) text))))))

(defun layout-prompt-text (terminal full cursor-index left cols)
  "Clip FULL to COLS display columns around CURSOR-INDEX.

Return (VALUES VISIBLE-STRING NEW-LEFT CURSOR-COLUMN).  Wide cells crossing
either edge are replaced by spaces so no incomplete glyph is displayed."
  (declare (type string full)
           (type (integer 0 *) cursor-index left cols))
  (let* ((cols (max 1 cols))
         (total (text-column terminal full (length full)))
         (cursor-column (text-column terminal full cursor-index))
         (left (max 0 left)))
    (if (< total cols)
        (setf left 0)
        (progn
          (when (< cursor-column left)
            (setf left cursor-column))
          (when (>= cursor-column (+ left cols))
            (setf left (1+ (- cursor-column cols))))
          (setf left (max 0 left))))
    (let ((out (make-string-output-stream))
          (index 0)
          (column 0)
          (right (+ left cols)))
      (loop :while (< index (length full))
            :do (multiple-value-bind (end string width)
                    (term:next-cell terminal full index column +tab-width+)
                  (let ((lo (max column left))
                        (hi (min (+ column width) right)))
                    (when (< lo hi)
                      (if (and (= lo column) (= hi (+ column width)))
                          (write-string string out)
                          (loop :repeat (- hi lo) :do (write-char #\Space out)))))
                  (setf index end)
                  (incf column width)))
      (values (get-output-stream-string out)
              left
              (- cursor-column left)))))

(defun refresh-prompt (frame cols)
  "Re-render FRAME's active prompt for COLS; return true when one was active."
  (declare (type frame frame)
           (type (integer 0 *) cols))
  (let ((state (frame-prompt-state frame)))
    (when state
      (multiple-value-bind (text left cursor-column)
          (layout-prompt-text (frame-terminal frame)
                              (prompt-full-text state)
                              (prompt-full-cursor state)
                              (prompt-state-left state)
                              cols)
        (setf (prompt-state-left state) left)
        (set-rendered-prompt frame text cursor-column))
      t)))

(defun render-prompt (frame)
  "Re-render FRAME's active prompt using the terminal's current width."
  (let ((state (frame-prompt-state frame)))
    (when state
      (multiple-value-bind (cols rows)
          (term:terminal-size (frame-terminal frame))
        (declare (ignore rows))
        (refresh-prompt frame (max 1 cols))))
    state))

(defun prompt-string (frame label continuation &optional initial)
  "Prompt for an editable UTF-8 string.

LABEL prefixes the prompt and INITIAL optionally pre-fills the input with
the cursor at its end.  CONTINUATION is called with the accepted string and
must return :REDRAW or :EXIT.  Return :REDRAW while input is pending."
  (declare (type frame frame)
           (type string label))
  (check-type initial (or null string))
  (let ((input (or initial "")))
    (setf (frame-prompt-state frame)
          (make-prompt-state :kind :string
                             :label label
                             :input input
                             :cursor (length input)
                             :continuation (validate-continuation continuation)
                             :left 0))
    (render-prompt frame)
    :redraw))

(defun prompt-choice (frame label choices continuation)
  "Prompt for one character from CHOICES.

LABEL names the decision and a choice hint is appended when absent.
CONTINUATION is called with the accepted character downcased and must return
:REDRAW or :EXIT.  Return :REDRAW while input is pending."
  (declare (type frame frame)
           (type string label))
  (unless (and (listp choices) choices (every #'characterp choices))
    (error "Prompt choices must be a non-empty list of characters, got ~S."
           choices))
  (setf (frame-prompt-state frame)
        (make-prompt-state :kind :choice
                           :label label
                           :input ""
                           :cursor 0
                           :choices (copy-list choices)
                           :continuation (validate-continuation continuation)
                           :left 0))
  (render-prompt frame)
  :redraw)

(defun prompt-choice-allowed-p (state character)
  (loop :for choice :in (prompt-state-choices state)
        :thereis (char= (char-downcase character) (char-downcase choice))))

(defun update-prompt-input (frame state input cursor)
  (setf (prompt-state-input state) input
        (prompt-state-cursor state) cursor)
  (render-prompt frame)
  :redraw)

(defun finish-prompt (frame state value)
  (let ((continuation (prompt-state-continuation state)))
    (clear-prompt frame)
    (let ((result (funcall continuation value)))
      (if (eq result :exit) :exit :redraw))))

(defun handle-prompt-key (frame key)
  "Process one KEY for FRAME's active prompt and return :REDRAW or :EXIT."
  (let ((state (frame-prompt-state frame)))
    (ecase (prompt-state-kind state)
      (:choice
       (cond ((and (characterp key)
                   (prompt-choice-allowed-p state key))
              (finish-prompt frame state (char-downcase key)))
             (t :redraw)))
      (:string
       (let ((input (prompt-state-input state))
             (cursor (prompt-state-cursor state)))
         (cond
           ((and (characterp key) (graphic-char-p key))
            (update-prompt-input
             frame state
             (concatenate 'string
                          (subseq input 0 cursor)
                          (string key)
                          (subseq input cursor))
             (1+ cursor)))
           ((eq key :backspace)
            (if (plusp cursor)
                (update-prompt-input
                 frame state
                 (concatenate 'string
                              (subseq input 0 (1- cursor))
                              (subseq input cursor))
                 (1- cursor))
                :redraw))
           ((eq key :delete)
            (if (< cursor (length input))
                (update-prompt-input
                 frame state
                 (concatenate 'string
                              (subseq input 0 cursor)
                              (subseq input (1+ cursor)))
                 cursor)
                :redraw))
           ((or (eq key :left) (equal key '(:control #\b)))
            (when (plusp cursor)
              (setf (prompt-state-cursor state) (1- cursor))
              (render-prompt frame))
            :redraw)
           ((or (eq key :right) (equal key '(:control #\f)))
            (when (< cursor (length input))
              (setf (prompt-state-cursor state) (1+ cursor))
              (render-prompt frame))
            :redraw)
           ((or (eq key :home) (equal key '(:control #\a)))
            (setf (prompt-state-cursor state) 0)
            (render-prompt frame)
            :redraw)
           ((or (eq key :end) (equal key '(:control #\e)))
            (setf (prompt-state-cursor state) (length input))
            (render-prompt frame)
            :redraw)
           ((eq key :return)
            (finish-prompt frame state (copy-seq input)))
           (t :redraw)))))))
