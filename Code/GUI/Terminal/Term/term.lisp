;;;; term.lisp --- Synchronous terminal sessions.

(defpackage #:term
  (:use #:common-lisp)
  (:export
   #:call-with-terminal
   #:terminal-size
   #:read-event
   #:next-cell
   #:present
   #:style
   #:make-style
   #:style-equal
   #:merge-styles
   #:resolve-style
   #:terminal-capabilities)
  ;; widgets
  (:export
   #:*tab-width*
   #:make-widget-canvas
   #:canvas-width
   #:canvas-cursor
   #:canvas-write-row
   #:canvas-draw-span
   #:canvas-finalize-spans
   #:make-widget-bounds
   #:widget-bounds-x
   #:widget-bounds-y
   #:widget-bounds-width
   #:widget-bounds-height
   #:widget
   #:widget-layout
   #:widget-draw))

(in-package #:term)

(defstruct (screen (:constructor make-screen
                       (cols lines cursor-x cursor-y cursorp &optional capabilities)))
  "Cached terminal screen contents. MAKE-SCREEN requires the first five
positional arguments; CAPABILITIES defaults to NIL.

Slot Values:
+ COLS: number of columns in the painted frame;
+ LINES: SIMPLE-VECTOR of cached row snapshots, indexed by screen row;
+ CURSOR-X: last painted cursor X position, valid when CURSORP is true;
+ CURSOR-Y: last painted cursor Y position, valid when CURSORP is true;
+ CURSORP: true when the cursor is shown at (CURSOR-X, CURSOR-Y);
+ CAPABILITIES: terminal-capabilities used for painting, or NIL if unspecified."
  (cols     0              :type (integer 0 *))
  (lines    (make-array 0) :type simple-vector)
  (cursor-x 0              :type (integer 0 *))
  (cursor-y 0              :type (integer 0 *))
  (cursorp  nil            :type boolean)
  (capabilities nil))

;;;; Styles and terminal capabilities

(defstruct (style (:constructor %make-style
                       (foreground background bold dim underline inverse)))
  "Immutable semantic text attributes.  NIL means unspecified in a face,
T enables emphasis and :OFF explicitly clears an inherited attribute.
The positional %MAKE-STYLE argument order must stay in sync with the slot
order below and with its call sites in MAKE-STYLE, MERGE-STYLES and
RESOLVE-STYLE.

Slot Values:
+ FOREGROUND: color keyword or packed #xRRGGBB (default NIL, inherit);
+ BACKGROUND: color keyword or packed #xRRGGBB (default NIL, inherit);
+ BOLD: bold emphasis (default NIL, inherit);
+ DIM: reduced intensity (default NIL, inherit);
+ UNDERLINE: underline emphasis (default NIL, inherit);
+ INVERSE: reverse video (default NIL, inherit)."
  (foreground nil :read-only t)
  (background nil :read-only t)
  (bold       nil :type (member nil t :off) :read-only t)
  (dim        nil :type (member nil t :off) :read-only t)
  (underline  nil :type (member nil t :off) :read-only t)
  (inverse    nil :type (member nil t :off) :read-only t))

(defun canonical-color (color)
  (etypecase color
    ((or null keyword (unsigned-byte 24)) color)
    (cons
     (destructuring-bind (red green blue) color
       (check-type red   (unsigned-byte 8))
       (check-type green (unsigned-byte 8))
       (check-type blue  (unsigned-byte 8))
       (logior (ash red 16) (ash green 8) blue)))))

(defun make-style (&key foreground background bold dim underline inverse)
  (%make-style (canonical-color foreground)
               (canonical-color background)
               bold dim underline inverse))

(defparameter +style-normal+    (make-style))
(defparameter +style-inverse+   (make-style :inverse   t))
(defparameter +style-dim+       (make-style :dim       t))
(defparameter +style-bold+      (make-style :bold      t))
(defparameter +style-underline+ (make-style :underline t))

(defun normalize-style (style)
  (etypecase style
    (style style)
    (keyword
     (case style
       (:normal    +style-normal+)
       (:inverse   +style-inverse+)
       (:dim       +style-dim+)
       (:bold      +style-bold+)
       (:underline +style-underline+)
       (otherwise (error "Unknown terminal style ~S." style))))))

(defun style-equal (left right)
  (let ((left (normalize-style left))
        (right (normalize-style right)))
    (or (eq left right)
        (and (eql (style-foreground left) (style-foreground right))
             (eql (style-background left) (style-background right))
             (eq (style-bold left) (style-bold right))
             (eq (style-dim left) (style-dim right))
             (eq (style-underline left) (style-underline right))
             (eq (style-inverse left) (style-inverse right))))))

(defun overlay-value (base value preserve-off)
  (cond ((null value) base)
        ((and (not preserve-off) (eq value :off)) nil)
        (t value)))

(defun merge-styles (base overlay &key preserve-off)
  "Merge OVERLAY onto BASE attribute-wise; NIL inherits, :OFF clears.
PRESERVE-OFF keeps explicit clears in an intermediate stack of overlays."
  (let ((base    (normalize-style base))
        (overlay (normalize-style overlay)))
    ;; Both operands are already canonical, so build the immutable style
    ;; directly instead of re-validating keyword arguments.
    (%make-style (overlay-value (style-foreground base)
                                (style-foreground overlay)
                                preserve-off)
                 (overlay-value (style-background base)
                                (style-background overlay)
                                preserve-off)
                 (overlay-value (style-bold base)
                                (style-bold overlay)
                                preserve-off)
                 (overlay-value (style-dim base)
                                (style-dim overlay)
                                preserve-off)
                 (overlay-value (style-underline base)
                                (style-underline overlay)
                                preserve-off)
                 (overlay-value (style-inverse base)
                                (style-inverse overlay)
                                preserve-off))))

(defstruct (terminal-capabilities
            (:constructor make-terminal-capabilities
                (&key (color-depth :term-16-color) (bold t) (dim t)
                      (underline t) (inverse t) (scroll-region t))))
  "Immutable output features used for style resolution and SGR encoding.

Slot Values:
+ COLOR-DEPTH:
  + :TERM-TRUECOLOR (default)
  + :TERM-256-COLOR
  + :TERM-16-COLOR
  + :TERM-8-COLOR
  + :TERM-NOCOLOR
+ BOLD: whether bold is supported (default T);
+ DIM: whether reduced intensity is supported (default T);
+ UNDERLINE: whether underline is supported (default T);
+ INVERSE: whether reverse video is supported (default T);
+ SCROLL-REGION: whether DECSTBM and SU/SD are supported (default T)."
  (color-depth   :term-truecolor
                 :type (member :term-truecolor :term-256-color
                               :term-16-color :term-8-color :term-nocolor)
                 :read-only t)
  (bold          t   :type boolean :read-only t)
  (dim           t   :type boolean :read-only t)
  (underline     t   :type boolean :read-only t)
  (inverse       t   :type boolean :read-only t)
  (scroll-region t   :type boolean :read-only t))

(defun environment-variable (name)
  (declare (ignorable name))
  #+sbcl (sb-ext:posix-getenv name)
  #+miser (miser-sys:getenv name)
  #-(or sbcl miser) nil)

(defun detection-getenv (getenv name)
  (if (functionp getenv)
      (funcall getenv name)
      (loop :for (key value) :on getenv :by #'cddr
            :when (string= key name) :return value)))

(defun detect-terminal-capabilities
    (&optional (getenv #'environment-variable))
  (let* ((no-color (detection-getenv getenv "NO_COLOR"))
         (colorterm (or (detection-getenv getenv "COLORTERM") ""))
         (term-name (or (detection-getenv getenv "TERM") ""))
         (term-up (string-upcase term-name))
         (color-up (string-upcase colorterm))
         (dumb (string= term-up "DUMB"))
         (depth
           (cond ((and (stringp no-color)
                       (plusp (length no-color)))
                  :term-nocolor)
                 (dumb :term-nocolor)
                 ((or (search "TRUECOLOR" color-up)
                      (search "24BIT" color-up)
                      (search "DIRECT" term-up))
                  :term-truecolor)
                 ((search "256COLOR" term-up) :term-256-color)
                 (t :term-16-color))))
    (make-terminal-capabilities
     :color-depth depth
     :bold (not dumb) :dim (not dumb)
     :underline (not dumb) :inverse (not dumb)
     :scroll-region
     (and (not dumb)
          (or (some (lambda (name) (not (null (search name term-up))))
                    '("XTERM" "SCREEN" "TMUX" "RXVT" "ALACRITTY" "KITTY"
                      "WEZTERM" "FOOT" "EAT" "DIRECT" "LINUX"))
              (some (lambda (name) (not (null (search name color-up))))
                    '("TRUECOLOR" "24BIT")))))))

(defparameter *default-capabilities* (make-terminal-capabilities))

(defun resolve-style (style capabilities)
  "Drop unsupported attributes, reusing immutable styles when possible."
  (let* ((style     (normalize-style style))
         (caps      (if (terminal-capabilities-p capabilities)
                        capabilities
                        *default-capabilities*))
         (colorp    (not (eq (terminal-capabilities-color-depth caps)
                             :term-nocolor)))
         (fg        (and colorp (style-foreground style)))
         (bg        (and colorp (style-background style)))
         (bold      (and (terminal-capabilities-bold caps)
                         (eq (style-bold style) t)))
         (dim       (and (terminal-capabilities-dim caps)
                         (eq (style-dim style) t)))
         (underline (and (terminal-capabilities-underline caps)
                         (eq (style-underline style) t)))
         (inverse   (and (terminal-capabilities-inverse caps)
                         (eq (style-inverse style) t))))
    (if (and (eql fg        (style-foreground style))
             (eql bg        (style-background style))
             (eq  bold      (style-bold       style))
             (eq  dim       (style-dim        style))
             (eq  underline (style-underline  style))
             (eq  inverse   (style-inverse    style)))
        style
        (%make-style fg bg bold dim underline inverse))))

(defparameter *color-palette*
  '((:black          #x000000 0  30 40)
    (:red            #xcd3131 1  31 41)
    (:green          #x0dbc79 2  32 42)
    (:yellow         #xe5e510 3  33 43)
    (:blue           #x2472c8 4  34 44)
    (:magenta        #xbc3fbc 5  35 45)
    (:cyan           #x11a8cd 6  36 46)
    (:white          #xe5e5e5 7  37 47)
    (:bright-black   #x666666 8  90 100)
    (:bright-red     #xf14c4c 9  91 101)
    (:bright-green   #x23d18b 10 92 102)
    (:bright-yellow  #xf5f543 11 93 103)
    (:bright-blue    #x3b8eea 12 94 104)
    (:bright-magenta #xd670d6 13 95 105)
    (:bright-cyan    #x29b8db 14 96 106)
    (:bright-white   #xffffff 15 97 107)))

(defparameter *palette-indices*
  (let ((table (make-hash-table :test #'eq)))
    (loop :for (name nil index) :in *color-palette*
          :do (setf (gethash name table) index))
    table))

(defun palette-channel (shift)
  (map 'simple-vector
       (lambda (entry) (ldb (byte 8 shift) (second entry)))
       *color-palette*))

(defparameter *palette-red*   (palette-channel 16))
(defparameter *palette-green* (palette-channel 8))
(defparameter *palette-blue*  (palette-channel 0))
(defparameter *palette-foreground*
  (map 'simple-vector #'fourth *color-palette*))
(defparameter *palette-background*
  (map 'simple-vector #'fifth  *color-palette*))

(defun color-components (color)
  (if (integerp color)
      (values (ldb (byte 8 16) color)
              (ldb (byte 8 8)  color)
              (ldb (byte 8 0)  color)
              t)
      (let ((i (gethash color *palette-indices*)))
        (if i
            (values (svref *palette-red*   i)
                    (svref *palette-green* i)
                    (svref *palette-blue*  i)
                    t)
            (values 0 0 0 nil)))))

(defun closest-palette-index (r g b)
  (declare (type (unsigned-byte 8) r g b))
  (let ((best     0)
        (distance most-positive-fixnum)
        (reds     *palette-red*)
        (greens   *palette-green*)
        (blues    *palette-blue*))
    (declare (type (simple-vector 16) reds greens blues))
    (dotimes (i 16 best)
      (let* ((dr (- r (the (unsigned-byte 8) (svref reds   i))))
             (dg (- g (the (unsigned-byte 8) (svref greens i))))
             (db (- b (the (unsigned-byte 8) (svref blues  i))))
             (d  (+ (* dr dr) (* dg dg) (* db db))))
        (when (< d distance) (setf distance d best i))))))

(defun palette-16-code (color background-p)
  (let ((index (if (integerp color)
                   (closest-palette-index
                    (ldb (byte 8 16) color)
                    (ldb (byte 8 8)  color)
                    (ldb (byte 8 0)  color))
                   (gethash color *palette-indices*))))
    (if index
        (svref (if background-p
                   *palette-background*
                   *palette-foreground*)
               index)
        0)))

(defun palette-8-code (color background-p)
  (let ((code (palette-16-code color background-p)))
    (if (>= code 90) (- code 60) code)))

(defun nearest-cube-level (value)
  (let ((best     0)
        (distance most-positive-fixnum))
    (loop :for level :in '(0 95 135 175 215 255)
          :for index :from 0
          :when (< (abs (- value level)) distance)
            :do (setf best index distance (abs (- value level))))
    best))

(defparameter *cube-levels*
  (let ((levels (make-array 256)))
    (dotimes (i 256 levels)
      (setf (svref levels i) (nearest-cube-level i)))))

(defun palette-256-index (color)
  (if (integerp color)
      (values (+ 16 (* 36 (svref *cube-levels* (ldb (byte 8 16) color)))
                 (* 6 (svref *cube-levels* (ldb (byte 8 8) color)))
                 (svref *cube-levels* (ldb (byte 8 0) color))) t)
      (gethash color *palette-indices* 0)))

;; SGR parameters are all bytes. Include their separator in the cached text.
(defparameter *sgr-parameters*
  (let ((parameters (make-array 256)))
    (dotimes (i 256 parameters)
      (setf (svref parameters i) (format nil ";~D" i)))))

(defun style-sgr (style capabilities)
  "Return a reset-plus-attributes SGR sequence for STYLE."
  (let* ((capabilities (if (terminal-capabilities-p capabilities)
                           capabilities *default-capabilities*))
         (style (resolve-style style capabilities))
         (depth (terminal-capabilities-color-depth capabilities)))
    (with-output-to-string (out)
      (write-char #\Esc out)
      (write-string "[0" out)
      (labels ((parameter (n) (write-string (svref *sgr-parameters* n) out))
               (color (value background-p)
                 (when value
                   (case depth
                     (:term-truecolor
                      (multiple-value-bind (r g b validp)
                          (color-components value)
                        (when validp
                          (parameter (if background-p 48 38))
                          (parameter 2)
                          (parameter r)
                          (parameter g)
                          (parameter b))))
                     (:term-256-color
                      (multiple-value-bind (index validp)
                          (palette-256-index value)
                        (when validp
                          (parameter (if background-p 48 38))
                          (parameter 5)
                          (parameter index))))
                     ((:term-8-color :term-16-color)
                      (let ((code (if (eq depth :term-8-color)
                                      (palette-8-code  value background-p)
                                      (palette-16-code value background-p))))
                        (when (plusp code)
                          (parameter code))))))))
        (when (style-bold      style) (parameter 1))
        (when (style-dim       style) (parameter 2))
        (when (style-underline style) (parameter 4))
        (when (style-inverse   style) (parameter 7))
        (color (style-foreground style) nil)
        (color (style-background style) t))
      (write-char #\m out))))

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
+ MINIMUM: smallest valid code point for the active UTF-8 sequence, or NIL;
+ PASTE-P: true while collecting a bracketed paste payload;
+ PASTE-BYTES: reversed octets collected for the active paste;
+ PASTE-MATCH: number of bytes matching the current paste end marker prefix."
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
   :type      (or null (integer 0 #x10000)))
  (paste-p    nil
   :type      boolean)
  (paste-bytes ()
   :type      list)
  (paste-match 0
   :type      (integer 0 6)))

(defstruct terminal
  "Representation of a terminal session.

Slot Values:
+ DIMENSIONS: function returning (VALUES COLS ROWS), or NIL before setup;
+ READER: function reading timed bytes into a buffer (default NIL);
+ WRITER: function writing one output string to the terminal (default NIL);
+ INPUT: incremental INPUT decoder state, or NIL before the first read;
+ COLS: last acknowledged column count, NIL initially and while resize is pending;
+ ROWS: last acknowledged row count, initially NIL; only COLS is cleared on resize;
+ SCREEN: last successfully presented SCREEN cache, or NIL when invalid;
+ CAPABILITIES: TERMINAL-CAPABILITIES, defaulting to DETECT-TERMINAL-CAPABILITIES."
  (dimensions nil :type (or null function))
  (reader     nil :type (or null function))
  (writer     nil :type (or null function))
  (input      nil :type (or null input))
  (cols       nil :type (or null (integer 0 *)))
  (rows       nil :type (or null (integer 0 *)))
  (screen     nil :type (or null screen))
  (capabilities (detect-terminal-capabilities)
                :type terminal-capabilities))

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
               +hide-cursor+
               +show-cursor+
               +enable-wrap+
               +clear-screen+
               +clear-line+))
(defparameter +enter-screen+  (controls "[?1049h" "[?25l" "[?2004h"
                                              "[?1000h" "[?1006h"))
(defparameter +leave-screen+  (controls "[0m" "[?7h" "[?1006l" "[?1000l"
                                              "[?2004l" "[?1049l" "[?25h"))
(defparameter +paint-prefix+  (controls "[?25l" "[?7l" "[0m"))
(defparameter +reset-style+   (controls "[0m"))
(defparameter +hide-cursor+   (controls "[?25l"))
(defparameter +show-cursor+   (controls "[?25h"))
(defparameter +enable-wrap+   (controls "[?7h"))
(defparameter +clear-screen+  (controls "[2J"))
(defparameter +clear-line+    (controls "[2K"))
(defparameter +erase-tail+    (controls "[K"))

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
    (127     :backspace)
    (9       :tab)
    ((10 13) :return)
    (27      :escape)
    (t (if (< byte 32)
           (list :control (char-downcase (code-char (+ 64 byte))))
           (code-char byte)))))

(defun split-parameters (parameters)
  (declare (type string parameters))
  (when (plusp (length parameters))
    (let ((result ())
          (start 0))
      (loop :for index :from 0 :to (length parameters)
            :when (or (= index (length parameters))
                      (char= (char parameters index) #\;))
              :do (push (subseq parameters start index) result)
                  (setf start (1+ index)))
      (nreverse result))))

(defun parse-decimal-parameter (string)
  (when (and (stringp string) (plusp (length string)))
    (let ((value 0))
      (loop :for character :across string
            :for digit = (digit-char-p character 10)
            :do (unless digit (return-from parse-decimal-parameter nil))
                (setf value (+ (* value 10) digit)))
      value)))

(defun decrement-modifiers (number)
  (when (and (integerp number) (>= number 2))
    (let ((bits (1- number)))
      (append (when (logbitp 0 bits) '(:shift))
              (when (logbitp 1 bits) '(:meta))
              (when (logbitp 2 bits) '(:control))))))

(defun modifier-key (key modifiers)
  (if modifiers
      (list (first modifiers) (modifier-key key (rest modifiers)))
      key))

(defun function-key-for-final (final)
  (case final
    (#\P :f1)
    (#\Q :f2)
    (#\R :f3)
    (#\S :f4)))

(defun tilde-key (number)
  (case number
    ((1 7) :home)
    (2     :insert)
    (3     :delete)
    ((4 8) :end)
    (5     :page-up)
    (6     :page-down)
    (11    :f1)
    (12    :f2)
    (13    :f3)
    (14    :f4)
    (15    :f5)
    (17    :f6)
    (18    :f7)
    (19    :f8)
    (20    :f9)
    (21    :f10)
    (23    :f11)
    (24    :f12)))

(defun sequence-key (prefix parameters final)
  (declare (type (or null keyword) prefix)
           (type string parameters)
           (type character final))
  (let* ((parts (split-parameters parameters))
         (numbers (mapcar #'parse-decimal-parameter parts))
         (first-number (first numbers))
         (modifier-number (and (= (length numbers) 2) (second numbers)))
         (modifiers (decrement-modifiers modifier-number)))
    (cond
      ((member final '(#\A #\B #\C #\D #\H #\F))
       (let ((key (case final
                    (#\A :up)
                    (#\B :down)
                    (#\C :right)
                    (#\D :left)
                    (#\H :home)
                    (#\F :end))))
         (cond ((string= parameters "") key)
               ((eq prefix :ss3) nil)
               ((and (= (length numbers) 2)
                     (eql first-number 1)
                     modifiers)
                (modifier-key key modifiers))
               (t nil))))
      ((and (char= final #\~) (integerp first-number))
       (let ((key (tilde-key first-number)))
         (cond ((null key) nil)
               ((= (length numbers) 1) key)
               ((and (= (length numbers) 2) modifiers)
                (modifier-key key modifiers))
               (t nil))))
      ((function-key-for-final final)
       (let* ((key (function-key-for-final final))
              (modifiers (if (string= parameters "")
                             nil
                             (and (= (length numbers) 2)
                                  (eql first-number 1)
                                  (decrement-modifiers modifier-number)))))
         (cond ((string= parameters "") key)
               ((eq prefix :ss3) nil)
               (modifiers (modifier-key key modifiers))
               (t nil))))
      (t nil))))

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
        (input-remaining  input) 0
        (input-code       input) nil
        (input-minimum    input) nil))

(defparameter +paste-end-bytes+ #(27 91 50 48 49 126))

(defun utf8-octets-to-string (octets)
  (let ((output (make-string-output-stream))
        (bytes (coerce octets '(simple-array (unsigned-byte 8) (*))))
        (total (length octets)))
    (flet ((emit (character) (write-char character output)))
      (loop :with index = 0
            :while (< index total)
            :for byte = (aref bytes index)
            :do (cond
                  ((< byte 128)
                   (emit (code-char byte))
                   (incf index))
                  ((<= #xc2 byte #xf4)
                   (let* ((count (cond ((< byte #xe0) 1)
                                       ((< byte #xf0) 2)
                                       (t             3)))
                           (minimum (aref #(0 #x80 #x800 #x10000) count)))
                     (if (and (< (+ index count) total)
                              (loop :for offset :from 1 :to count
                                    :always (<= #x80 (aref bytes (+ index offset)) #xbf)))
                         (let ((code (ldb (byte (- 6 count) 0) byte)))
                           (loop :for offset :from 1 :to count
                                 :do (setf code
                                           (+ (ash code 6)
                                              (logand (aref bytes (+ index offset)) #x3f))))
                           (emit (or (and (<= minimum code #x10ffff)
                                          (not (<= #xd800 code #xdfff))
                                          (code-char code))
                                     (code-char #xfffd)))
                           (incf index (1+ count)))
                         (progn
                           (emit (code-char #xfffd))
                           (incf index)))))
                  (t
                   (emit (code-char #xfffd))
                   (incf index)))))
    (get-output-stream-string output)))

(defun flush-paste-prefix (input)
  (declare (type input input))
  (loop :for index :below (input-paste-match input)
        :do (push (aref +paste-end-bytes+ index)
                  (input-paste-bytes input)))
  (setf (input-paste-match input) 0))

(defun finish-paste (input)
  (declare (type input input))
  (flush-paste-prefix input)
  (let ((text (utf8-octets-to-string (nreverse (input-paste-bytes input)))))
    (setf (input-paste-p input)   nil
          (input-paste-bytes input) ()
          (input-paste-match input) 0)
    (push (list :paste text) (input-events input))))

(defun begin-paste (input)
  (declare (type input input))
  (setf (input-paste-p input)     t
        (input-paste-bytes input) ()
        (input-paste-match input) 0))

(defun decode-paste-byte (input byte)
  (declare (type input input)
           (type (unsigned-byte 8) byte))
  (let* ((match  (input-paste-match input))
         (expected (aref +paste-end-bytes+ match)))
    (cond
      ((= byte expected)
       (let ((next (1+ match)))
         (if (= next (length +paste-end-bytes+))
             (progn
               (setf (input-paste-match input) 0)
               (finish-paste input))
             (setf (input-paste-match input) next))))
      (t
       (flush-paste-prefix input)
       (if (= byte (aref +paste-end-bytes+ 0))
           (setf (input-paste-match input) 1)
           (push byte (input-paste-bytes input)))))))

(defun decode-mouse-sequence (input parameters final)
  (declare (type input input)
           (type string parameters)
           (type character final))
  (when (and (plusp (length parameters))
             (char= (char parameters 0) #\<))
    (let* ((parts (split-parameters (subseq parameters 1)))
           (numbers (mapcar #'parse-decimal-parameter parts)))
      (when (and (= (length numbers) 3)
                 (every #'integerp numbers))
        (destructuring-bind (code column row) numbers
          (when (and (>= column 1) (>= row 1))
            (let* ((base (logand code 3))
                   (wheel-p (logbitp 6 code))
                   (button (cond
                             (wheel-p (case base
                                        (0 :wheel-up)
                                        (1 :wheel-down)
                                        (2 :wheel-left)
                                        (t :other)))
                             (t (case base
                                  (0 :left)
                                  (1 :middle)
                                  (2 :right)
                                  (t :other)))))
                   (modifiers (append (when (logbitp 2 code) '(:shift))
                                      (when (logbitp 3 code) '(:meta))
                                      (when (logbitp 4 code) '(:control))))
                   (action (cond
                             (wheel-p :wheel)
                             ((char= final #\m) :release)
                             ((logbitp 5 code) :drag)
                             (t :press))))
              (finish-key input nil)
              (push (list :mouse button action (1- column) (1- row) modifiers)
                    (input-events input)))))))))

(defun finish-csi-or-key (input final)
  (declare (type input input)
           (type character final))
  (let ((parameters (input-parameters input)))
    (cond
      ((and (eq (input-prefix input) :csi)
            (string= parameters "200")
            (char= final #\~))
       (finish-key input nil)
       (begin-paste input))
      ((and (eq (input-prefix input) :csi)
            (string= parameters "201")
            (char= final #\~))
       (finish-key input nil))
      ((and (eq (input-prefix input) :csi)
            (member final '(#\M #\m))
            (plusp (length parameters))
            (char= (char parameters 0) #\<))
       (decode-mouse-sequence input parameters final))
      (t
       (finish-key input (unless (eq (input-prefix input) :discard)
                           (sequence-key (input-prefix input)
                                         parameters
                                         final)))))))

(defun decode-sequence-byte (input byte)
  (declare (type input input)
           (type (unsigned-byte 8) byte))
  (cond ((<= #x40 byte #x7e)
         (finish-csi-or-key input (code-char byte)))
        ((>= (length (input-parameters input)) 32)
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
  (when (input-paste-p input)
    (decode-paste-byte input byte)
    (return-from decode-byte nil))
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
         (cond ((input-paste-p input)
                (finish-paste input))
               ((plusp (input-remaining input))
                (finish-key input (code-char #xfffd)))
               (t (expire-prefix input)))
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
  (let ((code (char-code ch)))
    (or (< code 32) (<= 127 code 159))))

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

(defun emoji-modifier-p (code)
  (<= #x1f3fb code #x1f3ff))

(defun emoji-base-p (code)
  ;; Common pictographs and symbols, not a full grapheme-break table.
  (or (and (<= #x1f000 code #x1faff) (not (emoji-modifier-p code)))
      (<= #x2600 code #x27bf)))

(defun keycap-base-p (code)
  (or (<= #x30 code #x39) (= code #x23) (= code #x2a)))

(defun display-cell-end (text start)
  "Return the exclusive cluster boundary and display width, or zero for an invalid base."
  (let* ((base               (char text start))
         (code               (char-code base))
         (end                (1+ start))
         (width              (character-width base))
         (emoji-presentation (emoji-base-p  code))
         (keycap-base        (keycap-base-p code))
         (wide-p             nil))
    (when (or (zerop width)
              (control-character-p base)
              (emoji-modifier-p code)
              (member code '(#x200d #xfe0e #xfe0f #x20e3)))
      (return-from display-cell-end (values end 0)))
    (loop :while (< end (length text))
          :for ch := (char text end)
          :for next := (char-code ch)
          :do (cond ((< next #x300) (return))
                    ((or (combining-mark-p ch)
                         (and (= next #x20e3)
                              (or keycap-base emoji-presentation)))
                     (when (= next #x20e3) (setf wide-p t))
                     (incf end))
                    ((<= #xfe0e next #xfe0f)
                     (when (and (= next #xfe0f)
                                (or emoji-presentation keycap-base))
                       (setf wide-p t))
                     (incf end))
                    ((and (emoji-modifier-p next)
                          emoji-presentation)
                     (setf wide-p t)
                     (incf end))
                    ((and (= next #x200d)
                          emoji-presentation
                          (< (1+ end) (length text))
                          (emoji-base-p (char-code (char text (1+ end)))))
                     (setf wide-p t)
                     (incf end 2))
                    (t (return))))
    (values end (if wide-p (max width 2) width))))

(defun next-cell (terminal text start column tab-width)
  "Return the next source index, printable cluster and width at absolute COLUMN."
  (declare (ignore terminal)
           (type string text)
           (type (integer 0 *) start column)
           (type (integer 1 *) tab-width))
  (if (char= (char text start) #\Tab)
      (let ((width (- tab-width (mod column tab-width))))
        (values (1+ start) (make-string width :initial-element #\Space) width))
      (multiple-value-bind (end width) (display-cell-end text start)
        (if (zerop width)
            (values end "?" 1)
            (values end (subseq text start end) width)))))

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
  (loop :with width := 0 :with i := 0
        :while (< i (length text))
        :do (multiple-value-bind (end n) (display-cell-end text i)
              (when (zerop n)
                (error "Invalid character in display span: ~S" (char text i)))
              (incf width n)
              (setf i end))
        :finally (return width)))

(defun display-span-equal (left right &optional ignore-y)
  (and (= (first left) (first right))
       (or ignore-y (= (second left) (second right)))
       (string= (third left) (third right))
       (or (eq (fourth left) (fourth right))
           (style-equal (fourth left) (fourth right)))))

(defun update-lines (lines spans)
  "Return changed indices (including newly empty rows) and, on change, a
shallow copy of the previous row vector. Never mutate the old spans."
  (declare (type simple-vector lines)
           (type list spans))
  (let ((changed ())
        (old     nil))
    (loop :for y :below (length lines)
          :for cached := (aref lines y)
          :do (let ((p    spans)
                    (c    cached)
                    (same t))
                (declare (type list p c)
                         (type boolean same))
                ;; Compare against the cached row without allocating
                ;; a temporary row list when the row is unchanged.
                (loop :while (and p (eql (second (first p)) y))
                      :do (let ((span (first p)))
                            (when same
                              (if (and c (display-span-equal span (first c)))
                                  (setf c (rest c))
                                  (setf same nil)))
                            (setf p (rest p))))
                (if (and same (null c))
                    (setf spans p)
                    (let ((snapshot
                            (loop :for q :on spans
                                  :until (eq q p)
                                  :collect (destructuring-bind
                                               (x y text style)
                                               (first q)
                                             (list x y (copy-seq text) style)))))
                      (unless old (setf old (copy-seq lines)))
                      (push y changed)
                      (setf (aref lines y) snapshot
                            spans            p)))))
    (when spans (error "Unordered or out-of-bounds display rows."))
    (values (nreverse changed) old)))

(defun draw-row (stream cols rows spans &optional capabilities
                                        (sgr-cache (make-hash-table :test #'equalp))
                                        initial-row-at-column-zero)
  (declare (type stream stream)
           (type (integer 0 *) cols rows)
           (type list spans))
  (let ((right 0)
        (previous-y initial-row-at-column-zero)
        (current (normalize-style :normal))
        (capabilities (or capabilities *default-capabilities*)))
    (loop :for (x y text style) :in spans
          :do (when (< x right)
                (error "Unordered or overlapping display spans."))
              (unless (and (eql previous-y y)
                           (= right x)
                           (< x cols))
                (move-to stream x y cols rows))
              (setf previous-y y right (+ x (span-width text)))
              (when (> right cols) (error "Display span exceeds screen width."))
              (let ((style (normalize-style style)))
                (unless (style-equal style current)
                  (write-string (or (gethash style sgr-cache)
                                    (setf (gethash style sgr-cache)
                                          (style-sgr style capabilities)))
                                stream)
                  (setf current style)))
              (write-string text stream))
    ;; Erase the next row with normal attributes even after an inverse span.
    (unless (style-equal current (normalize-style :normal))
      (write-string +reset-style+ stream))))

(defun sparse-row-difference (old new)
  "Compare contiguous spans in lockstep at complete cell boundaries.
Return changed spans, an optional erase-to-end column, and success. Leave
misaligned wide cells, gaps and empty spans to the validating full-row path."
  (let ((i 0) (j 0) (x 0) (same-style nil) (start nil) (start-index 0) (start-x 0)
        (finish nil) (finish-index 0))
    (flet ((mismatch-at (end)
             (unless start (setf start new start-index j start-x x))
             (setf finish new finish-index end)))
      (loop :while (and old new)
            :for left = (third (first old)) :for right = (third (first new))
            :do (when (or (and (zerop i) (/= x (first (first old))))
                          (and (zerop j) (/= x (first (first new))))
                          (zerop (length left)) (zerop (length right)))
                  (return-from sparse-row-difference nil))
                (when (or (zerop i) (zerop j))
                  (setf same-style (style-equal (normalize-style (fourth (first old)))
                                                (normalize-style (fourth (first new))))))
                (multiple-value-bind (next-i width) (display-cell-end left i)
                  (multiple-value-bind (next-j new-width) (display-cell-end right j)
                    (unless (= width new-width) (return-from sparse-row-difference nil))
                    (unless (and same-style
                                 (string= left right :start1 i :end1 next-i
                                                    :start2 j :end2 next-j))
                      (mismatch-at next-j))
                    (incf x width)
                    (setf i next-i j next-j)))
                (when (= i (length left)) (pop old) (setf i 0))
                (when (= j (length right)) (pop new) (setf j 0)))
      ;; A longer new row has no aligned suffix. DRAW-ROW validates the tail.
      (when new
        (when (and (zerop j) (/= x (first (first new))))
          (return-from sparse-row-difference nil))
        (mismatch-at nil)
        (setf finish nil))
      (values (loop :for tail :on start
                    :for (column y text style) = (first tail)
                    :for firstp = (eq tail start)
                    :collect (list (if firstp start-x column) y
                                   (subseq text (if firstp start-index 0)
                                           (when (eq tail finish) finish-index))
                                   style)
                    :until (eq tail finish))
              (and old x) t))))

(defun shifted-row-equal (left right)
  ;; The snapshot retains absolute Y for drawing; ignore only that coordinate.
  (loop :while (and left right)
        :do (unless (display-span-equal (pop left) (pop right) t)
              (return nil))
        :finally (return (not (or left right)))))

(defun body-scroll (old lines height changed)
  "Find a shift that saves row writes. Positive shifts scroll upward."
  (let ((best 0) (cost (count-if (lambda (y) (< y height)) changed)))
    ;; Entering rows cost at most one write each. Bound the search to small
    ;; streaming shifts rather than doing quadratic work on tall terminals.
    (loop :for n :from 1 :to (min 16 (1- height)) :while (< n cost)
          :do (dolist (delta (list n (- n)))
                (let ((writes n))
                  (loop :for y :from (max 0 (- delta)) :below (min height (- height delta))
                        :while (< writes cost)
                        :unless (shifted-row-equal (aref old (+ y delta)) (aref lines y))
                          :do (incf writes))
                  (when (< writes cost) (setf best delta cost writes)))))
    best))

(defun scroll-body (stream old lines height delta)
  "Scroll the body and align OLD with the resulting terminal contents."
  (format stream "~C[1;~Dr~C[~D~C~C[r" #\Esc height #\Esc (abs delta)
          (if (plusp delta) #\S #\T) #\Esc)
  (if (plusp delta)
      (progn (replace old old :start2 delta :end2 height)
             (fill old nil :start (- height delta) :end height))
      (progn (replace old old :start1 (- delta) :end1 height)
             (fill old nil :end (- delta))))
  (loop :for y :below (length lines)
        :unless (shifted-row-equal (aref old y) (aref lines y)) :collect y))

(defun draw-screen (stream screen spans cursor full-p &optional capabilities body-height)
  (declare (type stream stream)
           (type screen screen)
           (type list spans)
           (type (or null cons) cursor)
           (type boolean full-p))
  (let* ((capabilities (or capabilities
                           (screen-capabilities screen)
                           *default-capabilities*))
         (cols         (screen-cols screen))
         (lines        (screen-lines screen))
         (rows         (length lines))
         (repaint      full-p))
    (multiple-value-bind (changed old) (update-lines lines spans)
      (when (or full-p changed)
        (setf repaint t)
        (write-string +paint-prefix+ stream)
        (cond (full-p (write-string +clear-screen+ stream))
              ((and (terminal-capabilities-scroll-region capabilities)
                    (integerp body-height)
                    (<= 2 body-height rows))
               (let ((delta (body-scroll old lines body-height changed)))
                 (unless (zerop delta)
                   (setf changed (scroll-body stream old lines body-height delta))))))
        ;; A draw uses one immutable capability set; never retain codes across draws.
        (loop :with sgr-cache := (make-hash-table :test #'equalp)
              :with count := (length changed)
              :with sparse := (and (not full-p)
                                   (<= count 4)
                                   (or (= count 1) (< count rows)))
              :for y :in changed
              :for row := (aref lines y)
              :do (multiple-value-bind (patch erase-x patched)
                      (when (and sparse (aref old y))
                        (sparse-row-difference (aref old y) row))
                    (cond (patched
                           (draw-row stream cols rows patch capabilities sgr-cache)
                           (when erase-x
                             (move-to stream erase-x y cols rows)
                             (write-string +erase-tail+ stream)))
                          ((or full-p (null (aref old y)))
                           (draw-row stream cols rows row capabilities sgr-cache))
                          (t
                           (move-to stream 0 y cols rows)
                           (write-string +clear-line+ stream)
                           (draw-row stream cols rows row capabilities sgr-cache y)))))
        (write-string +enable-wrap+ stream)))
    (let ((cursor-changed
            (if cursor
                (or (not (screen-cursorp screen))
                    (not (eql (first  cursor) (screen-cursor-x screen)))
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

(defun present (terminal cols rows spans cursor &optional body-height)
  "Submit ordered (X Y TEXT STYLE) spans and an optional (X Y) cursor as a full frame.
Paint only changed rows unless the screen is invalid. BODY-HEIGHT opts the
top rows into region scrolling; omit it for ordinary differential painting.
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
      (let* ((capabilities (terminal-capabilities terminal))
             (previous (and previous
                            (eq (screen-capabilities previous) capabilities)
                            previous))
             (screen (or previous
                         (make-screen cols
                                      (make-array rows :initial-element ())
                                      (if cursor (first  cursor) 0)
                                      (if cursor (second cursor) 0)
                                      (not (null cursor))
                                      capabilities)))
             (output (with-output-to-string (stream)
                       (draw-screen stream screen spans cursor (null previous)
                                    capabilities body-height))))
        (unless (zerop (length output)) (funcall (terminal-writer terminal) output))
        (setf (terminal-screen terminal) screen)
        :ok))))

;;;; term.lisp ends here
