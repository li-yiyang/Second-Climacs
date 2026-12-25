;;;; term.lisp --- Synchronous terminal sessions.

(defpackage #:term
  (:use #:common-lisp)
  (:export
   #:call-with-terminal
   #:terminal-size
   #:read-event
   #:next-cell
   #:present))

(in-package #:term)

(defstruct (screen (:constructor make-screen
                       (cols lines cursor-x cursor-y cursorp)))
  "Cached terminal screen contents.

Slot Values:
+ COLS: number of columns in the painted frame;
+ LINES: SIMPLE-VECTOR of cached row snapshots, indexed by screen row;
+ CURSOR-X: last painted cursor X position, valid when CURSORP is true;
+ CURSOR-Y: last painted cursor Y position, valid when CURSORP is true;
+ CURSORP: true when the cursor is shown at (CURSOR-X, CURSOR-Y)."
  (cols     0              :type (integer 0 *))
  (lines    (make-array 0) :type simple-vector)
  (cursor-x 0              :type (integer 0 *))
  (cursor-y 0              :type (integer 0 *))
  (cursorp  nil            :type boolean))

;; INPUT precedes TERMINAL so the terminal slot can name its type.
(defconstant +resize-interval+ (ceiling internal-time-units-per-second 10))
(defconstant +escape-interval+ (ceiling internal-time-units-per-second 20))

(defstruct input
  "Incremental input decoder state for one terminal session.

Slot Values:
+ BUFFER: SIMPLE-ARRAY of (UNSIGNED-BYTE 8) bytes reused for each read;
+ EVENTS: list of decoded events waiting to be returned;
+ EOF-P: true once the terminal reader reports end of input;
+ POLL-AT: next internal real time at which to poll the terminal size;
+ PREFIX: pending escape state (:ESCAPE, :CSI, :SS3, :META, :DISCARD) or NIL;
+ DEADLINE: internal real time at which a pending ESC prefix expires, or NIL;
+ PARAMETERS: accumulated CSI/SS3 parameter characters;
+ REMAINING: number of UTF-8 continuation bytes still expected, 0 to 3;
+ CODE: accumulated UTF-8 code point bits, or NIL when not decoding;
+ MINIMUM: smallest valid code point for the active UTF-8 sequence, or NIL."
  (buffer     (make-array 256 :element-type '(unsigned-byte 8))
   :type      (simple-array (unsigned-byte 8) (*)))
  (events     ()
   :type      list)
  (eof-p      nil
   :type      boolean)
  (poll-at    (+ (get-internal-real-time) +resize-interval+)
   :type      (integer 0 *))
  (prefix     nil
   :type      (or null (member :escape :csi :ss3 :meta :discard)))
  (deadline   nil
   :type      (or null (integer 0 *)))
  (parameters ""
   :type string)
  (remaining  0
   :type      (integer 0 3))
  (code       nil
   :type      (or null (integer 0 #x1fffff)))
  (minimum    nil
   :type      (or null (integer 0 #x10000))))

(defstruct terminal
  "Representation of a terminal session.

Slot Values:
+ DIMENSIONS: function returning (VALUES COLS ROWS), or NIL before setup;
+ READER: function reading timed bytes into a buffer;
+ WRITER: function writing one output string to the terminal;
+ INPUT: incremental INPUT decoder state, or NIL before the first read;
+ COLS: last acknowledged column count, or NIL while a resize is pending;
+ ROWS: last acknowledged row count, or NIL while a resize is pending;
+ SCREEN: last successfully presented SCREEN cache, or NIL when invalid."
  (dimensions nil :type (or null function))
  (reader     nil :type (or null function))
  (writer     nil :type (or null function))
  (input      nil :type (or null input))
  (cols       nil :type (or null (integer 0 *)))
  (rows       nil :type (or null (integer 0 *)))
  (screen     nil :type (or null screen)))

(defgeneric call-with-native-driver (backend function)
  (:documentation
   "Call FUNCTION with size, timed byte input and string output functions.

Parameter:
+ BACKEND: a keyword like `:native' for the terminal renderer
+ FUNCTION: a function with lambda list like:

      (lambda (SIZEF READF WRITEF) &body)

  + SIZEF:  (lambda () &body)
    return values are rows, cols
  + READF:  (lambda (BUFFER TIMEOUT))
    read bytes into BUFFER with timeout
  + WRITEF: (lambda (STRING) &body)
    write STRING to terminal output
")
  (:method (backend function)
    (declare (ignore function))
    (error "No terminal driver for ~S on ~A."
           backend (lisp-implementation-type))))

(defun terminal-size (terminal)
  "Return the current number of columns and rows, in that order."
  (declare (type terminal terminal))
  ;; A failed query or even a transient size (including zero) can invalidate
  ;; the painted screen. POLL-RESIZE acknowledges input events independently.
  (let ((screen (terminal-screen terminal)))
    (declare (type (or null screen) screen))
    (setf (terminal-screen terminal) nil)
    (multiple-value-bind (cols rows) (funcall (terminal-dimensions terminal))
      (unless (and (typep cols '(integer 0 *)) (typep rows '(integer 0 *)))
        (error "Cannot determine terminal dimensions."))
      ;; Remember even a short-lived change between input polls. Only
      ;; POLL-RESIZE can acknowledge the dimensions by restoring COLS.
      (unless (and (eql cols (terminal-cols terminal))
                   (eql rows (terminal-rows terminal)))
        (setf (terminal-cols terminal) nil))
      (when (and screen
                 (= cols (screen-cols screen))
                 (= rows (length (screen-lines screen))))
        (setf (terminal-screen terminal) screen))
      (values cols rows))))

(defun poll-resize (terminal)
  ;; Only the input side acknowledges a resize.
  ;; A stale PRESENT leaves it pending.
  (declare (type terminal terminal))
  (multiple-value-bind (cols rows) (terminal-size terminal)
    (unless (terminal-cols terminal)
      (setf (terminal-cols terminal) cols
            (terminal-rows terminal) rows)
      (list :resize cols rows))))

(defun controls (&rest commands)
  (declare (type list commands))
  (with-output-to-string (stream)
    (dolist (command commands)
      (write-char #\Esc stream)
      (write-string command stream))))

;; Build terminal control strings once.
(declaim (type simple-string
               +enter-screen+
               +leave-screen+
               +paint-prefix+
               +reset-style+
               +style-inverse+
               +style-dim+
               +hide-cursor+
               +show-cursor+
               +enable-wrap+
               +clear-screen+
               +clear-line+))
(defparameter +enter-screen+  (controls "[?1049h" "[?25l"))
(defparameter +leave-screen+  (controls "[0m" "[?7h" "[?1049l" "[?25h"))
(defparameter +paint-prefix+  (controls "[?25l" "[?7l" "[0m"))
(defparameter +reset-style+   (controls "[0m"))
(defparameter +style-inverse+ (controls "[0;7m"))
(defparameter +style-dim+     (controls "[0;2m"))
(defparameter +hide-cursor+   (controls "[?25l"))
(defparameter +show-cursor+   (controls "[?25h"))
(defparameter +enable-wrap+   (controls "[?7h"))
(defparameter +clear-screen+  (controls "[2J"))
(defparameter +clear-line+    (controls "[2K"))

(defvar *active-terminal* nil)

(defun call-with-terminal (function &key (backend :native))
  "Run FUNCTION with a terminal, restoring the screen and input mode on exit."
  (when *active-terminal*
    (error "A terminal session is already active."))
  (call-with-native-driver
   backend
   (lambda (dimensions reader writer)
     (let ((*active-terminal* (make-terminal :dimensions dimensions
                                             :reader     reader
                                             :writer     writer)))
       (poll-resize *active-terminal*)
       (unwind-protect
            (progn
              (funcall writer   +enter-screen+)
              (funcall function *active-terminal*))
         (ignore-errors
           (funcall writer +leave-screen+)))))))


;;;; Input

;; INPUT and its timing constants are defined above for TERMINAL's slot type.
(defun ascii-key (byte)
  (declare (type (unsigned-byte 8) byte))
  (case byte
    ((8 127) :backspace)
    (9       :tab)
    ((10 13) :return)
    (27      :escape)
    (t (if (< byte 32)
           (list :control (char-downcase (code-char (+ 64 byte))))
           (code-char byte)))))

(defun sequence-key (prefix parameters final)
  (declare (type (or null keyword) prefix)
           (type string parameters)
           (type character final))
  (let ((key (case final
               (#\A :up)
               (#\B :down)
               (#\C :right)
               (#\D :left)
               (#\H :home)
               (#\F :end))))
    (cond ((equal parameters "") key)
          ((eq prefix :ss3)      nil)
          ((char= final #\~)
           ;; One-digit CSI ~ parameter
           (and (= (length parameters) 1)
                (case (aref parameters 0)
                  (#\1       :home)
                  (#\3       :delete)
                  ((#\4 #\8) :end)
                  (#\7       :home)
                  (#\5       :page-up)
                  (#\6       :page-down))))
          ((and key
                ;; "1;2"/"1;3"/"1;5" => (:shift/:meta/:control key)
                (= (length parameters) 3)
                (char= (aref parameters 0) #\1)
                (char= (aref parameters 1) #\;)
                (case (aref parameters 2)
                  (#\2 (list :shift   key))
                  (#\3 (list :meta    key))
                  (#\5 (list :control key))))))))

(defun finish-key (input key)
  (declare (type input input))
  (when key
    (push (list :key (if (eq (input-prefix input) :meta)
                         (list :meta key)
                         key))
          (input-events input)))
  (setf (input-prefix     input) nil
        (input-deadline   input) nil
        (input-parameters input) ""
        (input-remaining  input) 0))

(defun decode-sequence-byte (input byte)
  (declare (type input input)
           (type (unsigned-byte 8) byte))
  (cond ((<= #x40 byte #x7e)
         (finish-key input (unless (eq (input-prefix input) :discard)
                             (sequence-key (input-prefix input)
                                           (input-parameters input)
                                           (code-char byte)))))
        ((>= (length (input-parameters input)) 8)
         (setf (input-prefix input) :discard))
        ((not (eq (input-prefix input) :discard))
         (setf (input-parameters input)
               (concatenate 'string
                            (input-parameters input)
                            (string (code-char byte)))))))

(defun decode-key-byte (input byte)
  (declare (type input input)
           (type (unsigned-byte 8) byte))
  (cond ((< byte 128) (finish-key input (ascii-key byte)))
        ((<= #xc2 byte #xf4)
         (let ((count (cond ((< byte #xe0) 1)
                            ((< byte #xf0) 2)
                            (t             3))))
           (setf (input-remaining input) count
                 (input-code input)      (ldb (byte (- 6 count) 0) byte)
                 (input-minimum input)   (aref #(0 #x80 #x800 #x10000) count))))
        (t (finish-key input (code-char #xfffd)))))

(defun decode-byte (input byte)
  (declare (type input input)
           (type (unsigned-byte 8) byte))
  ;; A non-continuation starts a new key, even after a broken UTF-8 prefix.
  (when (and (plusp (input-remaining input))
             (not   (<= #x80 byte #xbf)))
    (finish-key input (code-char #xfffd)))
  ;; A control key, another ESC or UTF-8 input interrupts an incomplete
  ;; CSI/SS3. Decode that byte normally, even when discarding a long sequence.
  (when (and (not (<= #x20 byte #x7e))
             (member (input-prefix input) '(:csi :ss3 :discard)))
    (finish-key input nil))
  (cond ((plusp (input-remaining input))
         (let ((code (+ (ash (input-code input) 6) (logand byte #x3f))))
           (setf (input-code input) code)
           (when (zerop (decf (input-remaining input)))
             (finish-key input (or (and (<= (input-minimum input) code #x10ffff)
                                        (not (<= #xd800 code #xdfff))
                                        (code-char code))
                                   (code-char #xfffd))))))
        ((eq (input-prefix input) :escape)
         (case byte
           (91 ;; #\[
            (setf (input-prefix input)   :csi
                  (input-deadline input) nil))
           (79 ;; #\O
            (setf (input-prefix input)   :ss3
                  (input-deadline input) nil))
           (t  ;; Any other byte after ESC is a Meta-prefixed key.
            (setf (input-prefix input)   :meta
                  (input-deadline input) nil)
            (decode-key-byte input byte))))
        ((input-prefix input)
         (decode-sequence-byte input byte))
        ((= byte 27)
         (setf (input-prefix input)   :escape
               (input-deadline input) (+ (get-internal-real-time) +escape-interval+)))
        (t (decode-key-byte input byte))))

(defun expire-prefix (input)
  (declare (type input input))
  (finish-key input (and (eq (input-prefix input) :escape) :escape)))

(defun read-input (terminal input timeout)
  (declare (type terminal terminal)
           (type input input)
           (type real timeout))
  (let ((buffer (input-buffer input)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer))
    (multiple-value-bind (count status) (funcall (terminal-reader terminal) buffer timeout)
      (ecase status
        (:data
         ;; The previous batch has drained. Reverse just once per read.
         (loop :for i :below count :do (decode-byte input (aref buffer i)))
         (setf (input-events input) (nreverse (input-events input))))
        (:resize
         ;; Coalesced resizes can crop the screen and still end at the old size.
         (setf (terminal-screen terminal) nil
               (terminal-cols terminal)   nil
               (input-poll-at input)      0))
        ((:timeout :interrupted)
         (when (and (input-deadline input)
                    (>= (get-internal-real-time) (input-deadline input)))
           (expire-prefix input)))
        (:eof
         (if (plusp (input-remaining input))
             (finish-key input (code-char #xfffd))
             (expire-prefix input))
         (setf (input-eof-p input) t))))))

(defun read-event (terminal)
  "Wait for a complete key, a size change or end of input on TERMINAL."
  (declare (type terminal terminal))
  (let ((input (or (terminal-input terminal)
                   (setf (terminal-input terminal) (make-input)))))
    (declare (type input input))
    (loop :for now      := (get-internal-real-time)
          :for deadline := (input-deadline input)
          :for poll-at  := (input-poll-at  input)
          :do (cond ((input-events input) (return (pop (input-events input))))
                    ((input-eof-p input)  (return '(:eof)))
                    ((>= now poll-at)
                     (setf (input-poll-at input) (+ now +resize-interval+))
                     (let ((event (poll-resize terminal)))
                       (when event (return event))))
                    (t
                     ;; Draining queued keys can outlast the ESC deadline.
                     ;; Poll for already buffered bytes before expiring it.
                     (let ((until (if deadline (min deadline poll-at) poll-at)))
                       (read-input terminal input
                                   (/ (max 0 (- until now)) internal-time-units-per-second))))))))


;;;; Cells

(defun control-character-p (ch)
  (declare (type character ch))
  ;; (let ((code (char-code ch)))
  ;;   (or (< code 32) (<= 127 code 159)))
  (or (char< ch #\Space)
      (char<= #\Rubout ch #\Application-Program-Command)))

(defun character-width (ch)
  (declare (type character ch))
  #-(or sbcl miser)
  (return-from character-width 1)
  (when (char< ch #\Rubout) ;; (< (char-code ch) 127)
    (return-from character-width 1))
  #+sbcl
  (cond ((member (sb-unicode:general-category ch) '(:mn :me :cf)) 0)
        ((member (sb-unicode:east-asian-width ch) '(:w :f)) 2)
        (t 1))
  #+miser
  (miser-term:char-display-width ch))

(defun combining-mark-p (ch)
  (declare (type character ch))
  (and (>= (char-code ch) #x300)
       (zerop (character-width ch))
       #+sbcl (plusp (sb-unicode:combining-class ch))
       #+miser (miser-term:combining-char-p ch)))

(defun next-cell (terminal text start column tab-width)
  "Return the next source index, printable text and width at absolute COLUMN.
Keep combining marks with their base so clipping cannot orphan a mark."
  (declare (ignore terminal)
           (type string text)
           (type (integer 0 *) start column)
           (type (integer 1 *) tab-width))
  (let ((ch  (char text start))
        (end (1+ start)))
    (cond ((char= ch #\Tab)
           (let ((width (- tab-width (mod column tab-width))))
             (values end (make-string width :initial-element #\Space) width)))
          ((control-character-p ch) (values end "?" 1))
          (t
           (loop :while (and (< end (length text))
                             (combining-mark-p (char text end)))
                 :do (incf end))
           (let ((width (character-width ch)))
             (if (zerop width)
                 (values end "?" 1)
                 (values end (subseq text start end) width)))))))


;;;; Screen

(defun move-to (stream x y cols rows)
  (declare (type stream stream)
           (type integer x y cols rows))
  (unless (and (<= 0 x) (< x cols)
               (<= 0 y) (< y rows))
    (error "Screen position (~D, ~D) is out of bounds." x y))
  (format stream "~C[~D;~DH" #\Esc (1+ y) (1+ x)))

(defun span-width (text)
  (declare (type string text))
  (loop :with width := 0
        :for ch :across text
        :for n := (character-width ch)
        :do (when (or (control-character-p ch)
                      (and (zerop n) (or (zerop width) (not (combining-mark-p ch)))))
              (error "Invalid character in display span: ~S" ch))
            (incf width n)
        :finally (return width)))

(defun update-lines (lines spans)
  "Snapshot changed rows and return their indices, including newly empty rows."
  (declare (type simple-vector lines)
           (type list spans))
  (let ((changed ()))
    (loop :for y :below (length lines)
          :for cached := (aref lines y)
          :do (let ((p    spans)
                    (c    cached)
                    (same t))
                (declare (type list p c)
                         (type boolean same))
                ;; Compare against the cached row without allocating a temporary
                ;; row list when the row is unchanged.
                (loop :while (and p (eql (second (first p)) y))
                      :do (let ((span (first p)))
                            (when same
                              (if (and c (equal span (first c)))
                                  (setf c (rest c))
                                  (setf same nil)))
                            (setf p (rest p))))
                (if (and same (null c))
                    (setf spans p)
                    (let ((snapshot
                            (loop :for q :on spans
                                  :until (eq q p)
                                  :collect (destructuring-bind (x y text style)
                                               (first q)
                                             (list x y (copy-seq text) style)))))
                      (push y changed)
                      (setf (aref lines y) snapshot
                            spans            p)))))
    (when spans (error "Unordered or out-of-bounds display rows."))
    (nreverse changed)))

(defun draw-row (stream cols rows spans)
  (declare (type stream stream)
           (type (integer 0 *) cols rows)
           (type list spans))
  (let ((right   0)
        (current :normal))
    (loop :for (x y text style) :in spans
          :do (when (< x right) (error "Unordered or overlapping display spans."))
              (setf right (+ x (span-width text)))
              (when (> right cols) (error "Display span exceeds screen width."))
              (move-to stream x y cols rows)
              (unless (eq style current)
                (write-string (ecase style
                                (:normal  +reset-style+)
                                (:inverse +style-inverse+)
                                (:dim     +style-dim+))
                              stream)
                (setf current style))
              (write-string text stream))
    ;; Erase the next row with normal attributes even after an inverse span.
    (unless (eq current :normal) (write-string +reset-style+ stream))))

(defun draw-screen (stream screen spans cursor full-p)
  (declare (type stream stream)
           (type screen screen)
           (type list spans)
           (type (or null cons) cursor)
           (type boolean full-p))
  (let* ((cols    (screen-cols screen))
         (lines   (screen-lines screen))
         (rows    (length lines))
         (changed (update-lines lines spans))
         (repaint (or full-p changed)))
    (declare (type (integer 0 *) cols rows)
             (type simple-vector lines))
    (when repaint
      ;; Disable autowrap when painting the last column, including the last row.
      (write-string +paint-prefix+ stream)
      (when full-p (write-string +clear-screen+ stream))
      (dolist (y changed)
        ;; Clear entire dirty rows so wide glyphs, gaps and old tails disappear.
        (unless full-p
          (move-to stream 0 y cols rows)
          (write-string +clear-line+ stream))
        (draw-row stream cols rows (aref lines y)))
      (write-string +enable-wrap+ stream))
    (let ((cursor-changed
            (if cursor
                (or (not (screen-cursorp screen))
                    (not (eql (first cursor) (screen-cursor-x screen)))
                    (not (eql (second cursor) (screen-cursor-y screen))))
                (screen-cursorp screen))))
      (when (or repaint cursor-changed)
        (cond (cursor
               (move-to stream (first cursor) (second cursor) cols rows)
               (write-string +show-cursor+ stream))
              ((not repaint) (write-string +hide-cursor+ stream)))
        (if cursor
            (setf (screen-cursor-x screen) (first cursor)
                  (screen-cursor-y screen) (second cursor)
                  (screen-cursorp  screen) t)
            (setf (screen-cursor-x screen) 0
                  (screen-cursor-y screen) 0
                  (screen-cursorp  screen) nil))))))

(defun present (terminal cols rows spans cursor)
  "Submit ordered (X Y TEXT STYLE) spans and an optional (X Y) cursor as a full frame.
Paint only changed rows unless the screen is invalid.
Return :RESIZED for stale dimensions."
  (declare (type terminal terminal)
           (type (integer 0 *) cols rows)
           (type list spans)
           (type (or null cons) cursor))
  (multiple-value-bind (width height) (terminal-size terminal)
    ;; Detach the snapshot until output succeeds. On error the next frame starts clean.
    (let ((previous (terminal-screen terminal)))
      (setf (terminal-screen terminal) nil)
      (when (or (/= width  cols)
                (/= height rows))
        ;; Redraw even if the terminal returns to its last acknowledged size.
        (setf (terminal-cols terminal) nil)
        (return-from present :resized))
      (let* ((screen (or previous
                         (make-screen cols
                                      (make-array rows :initial-element ())
                                      (if cursor (first  cursor) 0)
                                      (if cursor (second cursor) 0)
                                      (not (null cursor)))))
             (output (with-output-to-string (stream)
                       (draw-screen stream screen spans cursor (null previous)))))
        (unless (zerop (length output)) (funcall (terminal-writer terminal) output))
        (setf (terminal-screen terminal) screen)
        :ok))))

;;;; term.lisp ends here
