;;;; completion.lisp --- Explicit completion at point with selectable popup.

(in-package #:second-climacs-term-base)

;;; Completion contexts and local buffer words

(defun buffer-word-character-p (character)
  "Return true when CHARACTER belongs to a simple local completion word.
Letters, digits, hyphens and underscores form words; punctuation and
whitespace terminate them."
  (or (alphanumericp character)
      (char= character #\-)
      (char= character #\_)))

(defun buffer-word-start (text index)
  "Return the start index of the buffer word ending at INDEX in TEXT."
  (declare (type string text)
           (type (integer 0 *) index))
  (let ((start (min index (length text))))
    (loop :while (and (plusp start)
                      (buffer-word-character-p (char text (1- start))))
          :do (decf start))
    start))

(defstruct (completion-context
            (:constructor make-completion-context
                (&key (token "") (start 0) end candidates
                 (title "Completions") (subject "token")
                 token-character-p)))
  "Description of an explicit completion request at point.

Slot Values:
+ TOKEN: line text immediately before point being completed;
+ START, END: zero-based character indices in the current line that TOKEN
  occupies; END is normally the cursor index;
+ CANDIDATES: replacement strings (or typeout candidate rows) offered by the
  provider; NIL means no matches;
+ TITLE: popup title row;
+ SUBJECT: noun used in empty/no-match messages, such as \"symbol\";
+ TOKEN-CHARACTER-P: predicate deciding which typed characters refine TOKEN
  while the popup is active."
  (token "" :type string)
  (start 0 :type (integer 0 *))
  (end 0 :type (integer 0 *))
  candidates
  (title "Completions" :type string)
  (subject "token" :type string)
  (token-character-p nil))

(defun local-buffer-words (buffer)
  "Return distinct local words found in BUFFER in first-seen order."
  (let ((words ())
        (seen (make-hash-table :test #'equal)))
    (loop :for number :below (c:line-count buffer)
          :for text = (coerce (c:items (c:find-line buffer number)) 'string)
          :do (let ((start nil)
                    (length (length text)))
                (flet ((flush (end)
                         (when start
                           (let ((word (subseq text start end)))
                             (unless (gethash word seen)
                               (setf (gethash word seen) t)
                               (push word words)))
                           (setf start nil))))
                  (loop :for index :below length
                        :do (if (buffer-word-character-p (char text index))
                                (unless start (setf start index))
                                (flush index)))
                  (flush length))))
    words))

(defun local-buffer-word-completions (view token)
  "Return sorted local buffer words in VIEW's buffer starting with TOKEN.
The current TOKEN itself is excluded so invoking completion on a partial word
does not offer the unchanged partial word as a candidate."
  (unless (zerop (length token))
    (sort (remove-if-not (lambda (word)
                           (and (not (string= word token))
                                (string-prefix-p token word)))
                         (local-buffer-words (view-buffer view)))
          #'string<)))

(defun local-buffer-word-provider (frame)
  "Return a completion context for the local buffer word before point."
  (let* ((cursor (current-cursor frame))
         (buffer (c:buffer cursor))
         (line (c:line-number cursor))
         (index (c:index cursor))
         (text (coerce (c:items (c:find-line buffer line)) 'string))
         (start (buffer-word-start text index))
         (token (subseq text start index)))
    (make-completion-context
     :token token
     :start start
     :end index
     :candidates (local-buffer-word-completions (current-view frame) token)
     :title "Completions"
     :subject "word"
     :token-character-p #'buffer-word-character-p)))

(defgeneric completion-at-point-provider (view)
  (:documentation
   "Return the explicit completion-at-point provider for VIEW, or NIL.
A provider is a function called with FRAME that returns a
COMPLETION-CONTEXT or NIL.  The default provider completes local buffer
words.  Modes specializing this generic method automatically gain the
global M-Tab `completion-at-point` command and mode-aware M-x visibility.")
  (:method ((view terminal-view))
    #'local-buffer-word-provider)
  (:method ((view result-view))
    nil))

;;; Replacing the token at point

(defun replace-primary-range (frame line start end text)
  "Replace LINE indices START..END-1 of FRAME's primary point with TEXT.
Point ends after the inserted replacement and the window follows point."
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (line-object (c:find-line buffer line))
         (count (c:item-count line-object))
         (start (max 0 (min start count)))
         (end (max start (min end count))))
    (edit:move-cursor-to-line point line-object start)
    (loop :repeat (- end start) :do (c:delete-item-after point))
    (when (plusp (length text))
      (edit:insert-items point text))
    (edit:move-cursor-to-line point line-object (+ start (length text)))
    (setf (edit:preferred-column (edit:site buffer)) (+ start (length text))
          (window-follow-p (current-window frame)) t))
  :redraw)

;;; Selectable point completion session

(defstruct (completion-session (:conc-name completion-session-))
  "Live editor-point completion session backing a typeout overlay.
REVISION, LINE, START, END and TOKEN are updated after each completion-owned
insertion or deletion.  Accepting or refining validates them before editing
so unrelated buffer edits or mode/view changes never produce stale edits."
  frame view buffer modes provider line token start end revision
  token-character-p overlay)

(defun completion-at-point-active-p (frame)
  "Return true when FRAME has an active editor-point completion popup."
  (let ((overlay (frame-overlay frame)))
    (and (typeout-window-p overlay)
         (completion-session-p (typeout-source overlay)))))

(defun dismiss-completion-at-point (frame)
  "Dismiss FRAME's editor-point completion popup without editing."
  (when (completion-at-point-active-p frame)
    (remove-overlay frame))
  frame)

(defun dismiss-view-completion (view)
  "Dismiss an active point completion popup attached to VIEW's window."
  (let ((window (core:window view)))
    (when (typep window 'window)
      (let ((frame (window-frame window)))
        (when (typep frame 'frame)
          (dismiss-completion-at-point frame)))))
  view)

(defun completion-session-current-p (frame session)
  "Return true when SESSION still matches FRAME's buffer, point, modes and revision."
  (let* ((view (current-view frame))
         (cursor (current-cursor frame))
         (buffer (completion-session-buffer session)))
    (and (eq view (completion-session-view session))
         (eq (view-buffer view) buffer)
         (equal (view-modes view) (completion-session-modes session))
         (eq (frame-overlay frame) (completion-session-overlay session))
         (eql (c:current-time buffer) (completion-session-revision session))
         (= (c:line-number cursor) (completion-session-line session))
         (= (c:index cursor) (completion-session-end session)))))

(defun completion-session-character-p (session character)
  (let ((predicate (completion-session-token-character-p session)))
    (if predicate
        (funcall predicate character)
        (buffer-word-character-p character))))

(defun accept-completion-session (frame session item)
  "Insert completion ITEM for SESSION when its captured edit is still current."
  (if (not (completion-session-current-p frame session))
      (progn
        (setf (frame-message frame) "Completion cancelled")
        :redraw)
      (let ((text (if (stringp item) item (typeout-item-label item))))
        (replace-primary-range frame
                               (completion-session-line session)
                               (completion-session-start session)
                               (completion-session-end session)
                               text)
        (setf (frame-message frame) "Complete")
        :redraw)))

(defun refresh-completion-session (frame session overlay)
  "Recompute SESSION's token and candidates after a completion-owned edit."
  (let* ((context (funcall (completion-session-provider session) frame))
         (token (if context (completion-context-token context) ""))
         (candidates (and context (completion-context-candidates context))))
    (cond
      ((or (null context) (zerop (length token)))
       (remove-overlay frame)
       (setf (frame-message frame)
             (format nil "No ~A at point"
                     (if context
                         (completion-context-subject context)
                         "token")))
       :redraw)
      ((null candidates)
       (remove-overlay frame)
       (setf (frame-message frame)
             (format nil "No completions for ~A" token))
       :redraw)
      (t
       (let ((cursor (current-cursor frame)))
         (setf (completion-session-token session) token
               (completion-session-start session)
               (completion-context-start context)
               (completion-session-end session)
               (completion-context-end context)
               (completion-session-line session) (c:line-number cursor)
               (completion-session-revision session)
               (c:current-time (completion-session-buffer session))
               (completion-session-token-character-p session)
               (or (completion-context-token-character-p context)
                   (completion-session-token-character-p session)))
         (setf (typeout-title overlay) (completion-context-title context))
         (typeout-update-candidates overlay (copy-list candidates) :selected 0)
         :redraw)))))

(defun refine-completion-character (frame session overlay character)
  "Insert CHARACTER normally and refine SESSION's completion popup."
  (self-insert frame character)
  (refresh-completion-session frame session overlay))

(defun refine-completion-backspace (frame session overlay)
  "Delete one character before point and refine SESSION's completion popup."
  (perform-edit frame 'edit:delete edit:item :backward)
  (refresh-completion-session frame session overlay))

(defun handle-completion-session-key (overlay frame key session)
  "Route one key for a selectable completion popup.
Navigation keys move the highlighted candidate, Tab/Return accept, C-g/Escape
cancel without insertion, token characters refine the popup, and unrelated
keys dismiss the popup and continue through normal dispatch."
  (let ((fresh (completion-session-current-p frame session)))
    (cond
      ((member key '(:escape (:control #\g)) :test #'equal)
       (typeout-cancel frame))
      ((member key '(:up (:control #\p) (:meta #\p) :backtab) :test #'equal)
       (if fresh
           (progn (typeout-move-selection overlay -1) :redraw)
           (progn (remove-overlay frame)
                  (setf (frame-message frame) "Completion cancelled")
                  :redraw)))
      ((member key '(:down (:control #\n) (:meta #\n)) :test #'equal)
       (if fresh
           (progn (typeout-move-selection overlay 1) :redraw)
           (progn (remove-overlay frame)
                  (setf (frame-message frame) "Completion cancelled")
                  :redraw)))
      ((member key '(:tab :return) :test #'equal)
       (if fresh
           (typeout-accept frame)
           (progn (remove-overlay frame)
                  (setf (frame-message frame) "Completion cancelled")
                  :redraw)))
      ((and fresh (equal key :backspace))
       (refine-completion-backspace frame session overlay))
      ((and fresh (characterp key) (graphic-char-p key)
            (completion-session-character-p session key))
       (refine-completion-character frame session overlay key))
      (t
       ;; Unrelated input dismisses the popup before continuing normal dispatch.
       (remove-overlay frame)
       :pass))))

(defun start-completion-session (frame provider context)
  "Show CONTEXT's selectable candidates over FRAME at point.
PROVIDER is re-invoked to refine the token while the popup is active."
  (let* ((view (current-view frame))
         (buffer (view-buffer view))
         (cursor (current-cursor frame))
         (session (make-completion-session
                   :frame frame
                   :view view
                   :buffer buffer
                   :modes (copy-list (view-modes view))
                   :provider provider
                   :line (c:line-number cursor)
                   :token (completion-context-token context)
                   :start (completion-context-start context)
                   :end (completion-context-end context)
                   :revision (c:current-time buffer)
                   :token-character-p
                   (completion-context-token-character-p context))))
    (let ((overlay
            (show-typeout-candidates
             frame (completion-context-title context)
             (copy-list (completion-context-candidates context))
             :selected 0
             :anchor :point
             :placement :auto
             :source session
             :on-accept (lambda (item index)
                          (declare (ignore index))
                          (accept-completion-session frame session item))
             :on-cancel (lambda ()
                          (setf (frame-message frame) "Quit")
                          :redraw)
             :key-handler (lambda (overlay frame key)
                            (handle-completion-session-key
                             overlay frame key session)))))
      (setf (completion-session-overlay session) overlay)
      (setf (frame-message frame) "Tab/Return accept, C-g/Esc cancel")
      overlay)))

(defun completion-at-point (frame &optional provider)
  "Explicitly complete the token at point in FRAME.
PROVIDER defaults to COMPLETION-AT-POINT-PROVIDER for the current view.  A
unique candidate is inserted immediately; multiple candidates open a
selectable TYPEOUT-WINDOW popup anchored at point.  Return :REDRAW."
  (let* ((view (current-view frame))
         (provider (or provider (completion-at-point-provider view))))
    (cond
      ((typep view 'result-view)
       (setf (frame-message frame) "Results are read-only")
       :redraw)
      ((or (frame-prompt-state frame) (frame-key-handler frame))
       (setf (frame-message frame) "Finish current input first")
       :redraw)
      ((null provider)
       (setf (frame-message frame) "No completion provider in this mode")
       :redraw)
      (t
       (let ((context (funcall provider frame)))
         (cond
           ((null context)
            (setf (frame-message frame) "No completion at point")
            :redraw)
           ((zerop (length (completion-context-token context)))
            (setf (frame-message frame)
                  (format nil "No ~A at point"
                          (completion-context-subject context)))
            :redraw)
           ((null (completion-context-candidates context))
            (setf (frame-message frame)
                  (format nil "No completions for ~A"
                          (completion-context-token context)))
            :redraw)
           ((null (rest (completion-context-candidates context)))
            (let* ((candidate (first (completion-context-candidates context)))
                   (text (if (stringp candidate)
                             candidate
                             (typeout-item-label candidate)))
                   (cursor (current-cursor frame)))
              (replace-primary-range frame (c:line-number cursor)
                                     (completion-context-start context)
                                     (completion-context-end context)
                                     text))
            (setf (frame-message frame) "Complete")
            :redraw)
           (t
            (start-completion-session frame provider context)
            :redraw)))))))

(register-command "completion-at-point" #'completion-at-point nil
                  :category :completion
                  :mutation-policy :buffer
                  :availability
                  (lambda (context)
                    (let ((view (command-context-view context)))
                      (if (and view (completion-at-point-provider view))
                          (values t nil)
                          (values nil "No completion provider in this mode"))))
                  :summary "Complete the token at point"
                  :documentation "Explicitly complete the token before point. Multiple candidates open a selectable popup anchored at point; unique matches insert immediately. Up/Down and C-p/C-n move the highlighted candidate, Tab or Return accepts, C-g or Escape cancels without inserting, token characters and Backspace refine the list, and unrelated keys dismiss the popup before normal dispatch. Fundamental mode completes local buffer words. Common Lisp complete-symbol remains the mode-local M-Tab command for Lisp symbols. Extensions specialize completion-at-point-provider on their view class.")

(bind-key *global-table* '((:meta :tab)) "completion-at-point")
