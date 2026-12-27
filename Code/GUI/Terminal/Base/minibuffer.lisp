;;;; minibuffer.lisp --- Edit a private line with normal editor commands.
(in-package #:second-climacs-term-base)

(defun sync-prompt (frame state)
  (let ((point (current-cursor (prompt-state-editor state))))
    (setf (prompt-state-input state) (coerce (c:items (c:line point)) 'string)
          (prompt-state-cursor state) (c:index point)))
  (render-prompt frame)
  :redraw)

(defun reset-prompt-line (frame state text cursor)
  (dismiss-completions frame)
  (setf (prompt-state-editor state) (make-prompt-editor frame text cursor))
  (sync-prompt frame state))

(defun prompt-history-step (frame state delta)
  (let* ((history (gethash (prompt-state-history-key state) (frame-prompt-history frame)))
         (old (prompt-state-history-index state)) (index (+ old delta)))
    (when (<= -1 index (1- (length history)))
      (when (minusp old)
        (setf (prompt-state-draft state) (cons (prompt-state-input state) (prompt-state-cursor state))))
      (setf (prompt-state-history-index state) index)
      (if (minusp index)
          (let ((draft (prompt-state-draft state))) (reset-prompt-line frame state (car draft) (cdr draft)))
          (let ((line (nth index history))) (reset-prompt-line frame state line (length line))))))
  :redraw)

(defun prompt-insert (frame state text)
  (dismiss-completions frame)
  (let ((editor (prompt-state-editor state)))
    (when (editor-region-active-p (core:site (current-view editor)))
      (perform-edit editor 'edit:delete edit:region-or-item :forward))
    (perform-edit editor 'edit:insert-items (prompt-paste-text text)))
  (sync-prompt frame state))

(defun prompt-yank (frame state)
  (flet ((entry (target)
           (edit:top-entry (edit:insertion-stack (core:site (current-view target))))))
    (let ((item (or (entry (prompt-state-editor state)) (entry frame))))
      (when item (prompt-insert frame state (edit:insertion item)))))
  :redraw)

(defun prompt-edit-key (frame state key)
  ;; This allow-list deliberately excludes file commands, newlines, and M-x.
  (dismiss-completions frame)
  (let ((editor (prompt-state-editor state)))
    (cond ((frame-prefix editor)
           (setf (frame-prefix editor) nil)
           (when (equal key '(:control #\x))
             (invoke-registered-command editor "exchange-point-and-mark")))
          ((equal key '(:control #\x)) (setf (frame-prefix editor) *global-table*))
          ((and (characterp key) (graphic-char-p key)) (prompt-insert frame state (string key)))
          ((equal key '(:control #\y)) (prompt-yank frame state))
          ((member key '(:home :end :left :right :backspace :delete
                         (:control #\a) (:control #\b) (:control #\e) (:control #\f)
                         (:control #\d) (:control #\k) (:control #\w) (:control #\t)
                         (:control #\@) (:meta #\@) (:meta #\f) (:meta #\b) (:meta #\w)
                         (:meta #\t) (:meta #\d) (:meta :backspace)) :test #'equal)
           (dispatch-event editor (list :key key))))
    (sync-prompt frame state)))

(defgeneric completion-annotation (frame provider text)
  (:method (frame provider text) (declare (ignore frame provider text)) nil))

(defun prompt-candidates (frame state)
  (let* ((kind (prompt-state-completion state)) (input (prompt-state-input state))
         (cursor (prompt-state-cursor state))
         (items (cond ((null kind) nil)
                      ((member kind '(:command :any-command))
                       (command-candidates frame input cursor (eq kind :any-command)))
                      ((or (functionp kind) (and (symbolp kind) (fboundp kind)))
                       (funcall kind input cursor))
                      (t (prompt-completions kind input cursor
                                             (prompt-state-base-directory state))))))
    (loop for item in items collect
          (if (candidate-p item) item
              (make-candidate :text item :label item :id item :end cursor
                              :annotation (completion-annotation frame kind item))))))

(defun prompt-apply-candidate (frame state candidate)
  (let* ((input (prompt-state-input state)) (text (candidate-text candidate))
         (start (candidate-start candidate)) (end (or (candidate-end candidate) (prompt-state-cursor state))))
    (reset-prompt-line frame state (concatenate 'string (subseq input 0 start) text (subseq input end))
                       (+ start (length text)))))

(defun move-menu-selection (menu delta)
  (setf (completion-menu-index menu)
        (mod (+ (completion-menu-index menu) delta)
             (length (completion-menu-candidates menu)))
        (completion-menu-selected menu) t)
  :redraw)

(defun prompt-select-candidate (frame state delta)
  "Select the next/previous minibuffer completion candidate by DELTA."
  (let ((menu (frame-completion-menu frame)))
    (when menu
      (return-from prompt-select-candidate (move-menu-selection menu delta)))
    (let ((candidates (prompt-candidates frame state)))
      (when (null candidates)
        (return-from prompt-select-candidate :redraw))
      (setf menu (make-completion-menu
                  :candidates candidates :selected t
                  :index (if (plusp delta) 0 (1- (length candidates)))
                  :viewport (saved-viewport-request (current-window frame))))
      (setf (frame-completion-menu frame) menu))
    :redraw))

(defun selected-candidate (menu)
  (nth (completion-menu-index menu) (completion-menu-candidates menu)))

(defun complete-prompt (frame state)
  (let ((menu (frame-completion-menu frame)))
    (when menu (return-from complete-prompt (move-menu-selection menu 1))))
  (let* ((items (prompt-candidates frame state)) (first (first items)))
    (cond ((null items) (setf (frame-message frame) "No matches"))
          ((null (rest items)) (prompt-apply-candidate frame state first))
          (t
           (let* ((prefix (candidate-text first))
                  (end (or (candidate-end first) (prompt-state-cursor state)))
                  (start (candidate-start first))
                  (test (if (member (prompt-state-completion state) '(:command :any-command)) #'char-equal #'char=))
                  (n (loop for item in (rest items) minimize
                           (or (mismatch prefix (candidate-text item) :test test) (length prefix)))))
             (when (and (> n (- end start))
                        (string-prefix-p (subseq (prompt-state-input state) start end) prefix :test test)
                        (every (lambda (item) (and (= start (candidate-start item))
                                                   (= end (or (candidate-end item) end)))) items))
               (prompt-apply-candidate frame state
                                       (make-candidate :text (subseq prefix 0 n) :start start :end end))
               (dolist (item items) (setf (candidate-end item) (+ start n))))
             (let ((menu (make-completion-menu
                          :candidates items :selected nil :offset 0
                          :viewport (saved-viewport-request (current-window frame)))))
               (setf (frame-completion-menu frame) menu))))))
  :redraw)

(defun submit-prompt (frame state)
  (let ((menu (frame-completion-menu frame)))
    (when (and menu (completion-menu-selected menu))
      (prompt-apply-candidate frame state (selected-candidate menu)))
    (let ((text (prompt-state-input state)))
      (if (and (eq (prompt-state-completion state) :path) (plusp (length text))
               (char= (char text (1- (length text))) #\/))
          (complete-prompt frame state)
          (finish-prompt frame state (copy-seq text))))))

(defun handle-prompt-key (frame key)
  (let ((state (frame-prompt-state frame)) (menu (frame-completion-menu frame)))
    (cond ((eq (prompt-state-kind state) :choice)
           (if (and (characterp key) (prompt-choice-allowed-p state key))
               (finish-prompt frame state (char-downcase key)) :redraw))
          ((and menu (equal key '(:meta #\?))) (completion-help frame state))
          ((eq key :return) (submit-prompt frame state))
          ((eq key :tab) (complete-prompt frame state))
          ((member key '(:up :down (:control #\p) (:control #\n)) :test #'equal)
           (prompt-select-candidate
            frame state
            (if (member key '(:up (:control #\p)) :test #'equal) -1 1)))
          ((equal key '(:meta #\p)) (prompt-history-step frame state 1))
          ((equal key '(:meta #\n)) (prompt-history-step frame state -1))
          (t (prompt-edit-key frame state key)))))

(defun buffer-name-provider (frame)
  (lambda (input cursor)
    (let ((prefix (subseq input 0 cursor)))
      (loop for view in (terminal-views frame) for name = (view-display-name view)
            when (string-prefix-p prefix name :test #'char-equal) collect name))))
