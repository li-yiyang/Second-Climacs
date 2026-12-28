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
+ LEFT: cached display column scrolled off the left edge to keep the cursor visible;
+ COMPLETION: completion provider designator (:COMMAND, :PATH, function or
  symbol) or NIL;
+ BASE-DIRECTORY: directory captured when the prompt starts, used to resolve
  relative path input and completion even after the initial text is erased;
+ EDITOR: private Fundamental editing frame, never attached to the source."
  (kind :string :type (member :string :choice))
  (label "" :type string)
  (input "" :type string)
  (cursor 0 :type (integer 0 *))
  (choices () :type list)
  (continuation nil :type (or null function))
  (left 0 :type (integer 0 *))
  (completion nil :type (or null keyword symbol function))
  (base-directory nil)
  editor history-key (history-index -1) draft)

(defstruct candidate text label annotation id (start 0) end)
(defstruct completion-menu candidates (index 0) selected (offset 0) viewport)

(defun dismiss-completions (frame)
  (let ((menu (frame-completion-menu frame)))
    (when menu
      (when (completion-menu-viewport menu)
        (setf (window-pending-viewport (current-window frame))
              (completion-menu-viewport menu)))
      (setf (frame-completion-menu frame) nil))))

(defun make-prompt-editor (frame input cursor)
  (let* ((editor (make-frame (frame-terminal frame)))
         (point (current-cursor editor)))
    (edit:insert-items point input)
    (edit:move-cursor-to-line point (c:line point) cursor)
    editor))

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
         (layout (measure-cell-layout terminal full))
         (total (cell-layout-column layout (length full)))
         (cursor-column (cell-layout-column layout cursor-index))
         (left (max 0 left)))
    (if (< total cols)
        (setf left 0)
        (progn
          (when (< cursor-column left)
            (setf left cursor-column))
          (when (>= cursor-column (+ left cols))
            (setf left (1+ (- cursor-column cols))))
          (setf left (max 0 left))))
    (if (cell-layout-ascii-p layout)
        ;; Printable ASCII (32..126) maps one item to one column.
        (values (if (< left (length full))
                    (subseq full left (min (length full) (+ left cols)))
                    "")
                left
                (- cursor-column left))
        ;; Reuse the measured cells instead of walking the string again.
        (let ((out (make-string-output-stream))
              (right (+ left cols)))
          (loop :for cell :across (cell-layout-cells layout)
                :for column = (display-cell-column cell)
                :for width = (display-cell-width cell)
                :for string = (display-cell-text cell)
                :while (< column right)
                :do (let ((lo (max column left))
                          (hi (min (+ column width) right)))
                      (when (< lo hi)
                        (if (and (= lo column) (= hi (+ column width)))
                            (write-string string out)
                            (loop :repeat (- hi lo) :do (write-char #\Space out))))))
          (values (get-output-stream-string out)
                  left
                  (- cursor-column left))))))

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
      (if (null (frame-terminal frame))
          ;; Headless frames have no display to clip against; retain full text.
          (set-rendered-prompt frame
                               (prompt-full-text state)
                               (prompt-full-cursor state))
          (multiple-value-bind (cols rows)
              (term:terminal-size (frame-terminal frame))
            (declare (ignore rows))
            (refresh-prompt frame (max 1 cols)))))
    state))

(defun string-prefix-p (prefix string &key (test #'char=))
  (and (<= (length prefix) (length string))
       (loop :for index :below (length prefix)
             :always (funcall test (char prefix index) (char string index)))))

(defgeneric prompt-completions (kind input cursor &optional base-directory)
  (:documentation
   "Return replacement candidates for prompt INPUT before CURSOR.
KIND is :COMMAND or :PATH.  BASE-DIRECTORY is the prompt's captured
initiating directory for relative path completion.  Each candidate replaces
INPUT[0:CURSOR]."))

(defun prompt-string (frame label continuation &optional initial &key completion base-directory)
  "Prompt for an editable UTF-8 string.

LABEL prefixes the prompt and INITIAL optionally pre-fills the input with
the cursor at its end.  CONTINUATION is called with the accepted string and
must return :REDRAW or :EXIT.  COMPLETION selects TAB completion and is
:COMMAND or :PATH.  BASE-DIRECTORY is captured with the prompt state so path
resolution and completion keep the initiating file's directory after erasing
INITIAL.  Return :REDRAW while input is pending."
  (declare (type frame frame)
           (type string label))
  (check-type initial (or null string))
  (remove-overlay frame)
  (let* ((input (or initial ""))
         (base-directory (or base-directory
                             (and (eq completion :path)
                                  (view-file-directory (current-view frame))))))
    (setf (frame-prompt-state frame)
          (make-prompt-state :kind :string
                             :label label
                             :editor (make-prompt-editor frame input (length input))
                             :history-key (if (keywordp completion) completion label)
                             :input input
                             :cursor (length input)
                             :continuation (validate-continuation continuation)
                             :left 0
                             :completion completion
                             :base-directory base-directory))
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
  (remove-overlay frame)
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

(defun finish-prompt (frame state value)
  (let ((continuation (prompt-state-continuation state)))
    (when (and (stringp value) (plusp (length value)))
      (let* ((key (prompt-state-history-key state))
             (history (cons value (remove value (gethash key (frame-prompt-history frame))
                                          :test #'equal))))
        (setf (gethash key (frame-prompt-history frame))
              (subseq history 0 (min 64 (length history))))))
    (dismiss-completions frame)
    (clear-prompt frame)
    (if (eq (funcall continuation value) :exit) :exit :redraw)))
