;;;; editing.lisp --- Motion, mark, kill/yank and transformation commands.

(in-package #:second-climacs-term-base)

;;; Frame and region state

(defun editor-region-active-p (site)
  "Return true when SITE has an active mark, i.e. an active region."
  (and (edit:mark site)
       (edit:mark-active-p site)))

(defun deactivate-regions (frame)
  "Deactivate the mark of every site of FRAME's buffer without moving point or mark."
  (edit:map-sites #'edit:deactivate-mark
                  (c:buffer (current-cursor frame)))
  :redraw)

;;; Boundary-guarded word operations
;;;
;;; text.editing:move/delete/change-case on the word unit treats a cursor on
;;; the far buffer boundary as lying just inside the adjacent word.  Guard the
;;; boundary so those destructive commands cannot act on the wrong word.

(defun at-site-boundary-p (site direction)
  (ecase direction
    (:forward  (c:end-of-buffer-p (edit:point site)))
    (:backward (c:beginning-of-buffer-p (edit:point site)))))

(defun perform-guarded-word-edit (frame operation direction &rest arguments)
  (let* ((buffer   (c:buffer (current-cursor frame)))
         (sites    (edit:sites buffer))
         (eligible (remove-if (lambda (site)
                                (at-site-boundary-p site direction))
                              sites)))
    (cond ((null eligible)
           (error (if (eq direction :forward)
                      'c:end-of-buffer-error
                      'c:beginning-of-buffer-error)
                  :cursor (current-cursor frame)))
          ((null (rest sites))
           (apply #'perform-edit frame operation
                  edit:word direction arguments))
          (t
           (dolist (site eligible)
             (apply #'edit:perform site operation edit:word direction arguments))
           (setf (window-follow-p (current-window frame)) t)
           (deactivate-regions frame)))))

;;; Unlike transposing two arbitrary runs on either side of point, preserve
;;; the punctuation and whitespace between the two complete objects. Locate
;;; both objects before changing the buffer, including at end of line.
(defun transpose-neighbors (cursor unit)
  (edit:with-cloned-cursor (start cursor)
    (edit:with-cloned-cursor (left-end cursor)
      (edit:with-cloned-cursor (right-start cursor)
        (edit:with-cloned-cursor (end cursor)
          (flet ((go-to (target source)
                   (edit:move-cursor-to-line target (c:line source) (c:index source))))
            (cond ((eq unit edit:line)
                   (c:beginning-of-line start)
                   (edit:move-item-backward start)
                   (go-to left-end start)
                   (c:beginning-of-line start)
                   (c:beginning-of-line right-start)
                   (c:end-of-line end))
                  (t
                   (when (c:beginning-of-buffer-p cursor)
                     (error 'c:beginning-of-buffer-error :cursor cursor))
                   (when (c:end-of-buffer-p cursor)
                     (error 'c:end-of-buffer-error :cursor cursor))
                   (edit:move start unit :backward)
                   (go-to left-end start)
                   (edit:move left-end unit :forward)
                   (go-to end left-end)
                   (edit:move end unit :forward)
                   (go-to right-start end)
                   (edit:move right-start unit :backward)))
            (unless (and (c:location<= left-end right-start)
                         (or (eq unit edit:line) (c:location< right-start end)))
              (error 'c:end-of-buffer-error :cursor cursor))
            (let ((left (edit:items start left-end :forward))
                  (right (edit:items right-start end :forward)))
              (setf (edit:items right-start end :forward) left
                    (edit:items start left-end :forward) right))
            (go-to cursor end)))))))

;;; Command definitions and registrations

(defun command-name-starts-with-p (name prefix)
  (and (<= (length prefix) (length name))
       (string= prefix name :end2 (length prefix))))

(defun editing-command-category (name)
  (cond
    ((some (lambda (prefix) (command-name-starts-with-p name prefix))
           '("forward-" "backward-" "beginning-" "end-" "back-to-"))
     :motion)
    ((or (string= name "set-mark")
         (string= name "exchange-point-and-mark")
         (command-name-starts-with-p name "mark-"))
     :marking)
    ((or (command-name-starts-with-p name "kill-")
         (command-name-starts-with-p name "delete-")
         (command-name-starts-with-p name "erase-")
         (string= name "yank")
         (string= name "copy-region"))
     :killing)
    ((some (lambda (prefix) (command-name-starts-with-p name prefix))
           '("downcase-" "upcase-" "capitalize-"))
     :case)
    ((command-name-starts-with-p name "transpose-")
     :transpose)
    (t :editing)))

(defun editing-command-mutation-policy (name)
  (case (editing-command-category name)
    ((:motion :marking) :none)
    (otherwise (if (string= name "copy-region") :clipboard :buffer))))

(defmacro define-editing-command (m-x-name function &body body)
  `(progn
     (defun ,function (frame)
       ,@body)
     (register-command ,m-x-name #',function nil
                       :category (editing-command-category ,m-x-name)
                       :mutation-policy (editing-command-mutation-policy
                                         ,m-x-name))
     ',function))

;;; Motion

(define-editing-command "forward-word" command-forward-word
  (perform-edit frame 'edit:move edit:word :forward))

(define-editing-command "backward-word" command-backward-word
  (perform-edit frame 'edit:move edit:word :backward))

(define-editing-command "forward-sentence" command-forward-sentence
  (perform-edit frame 'edit:move edit:sentence :forward))

(define-editing-command "backward-sentence" command-backward-sentence
  (perform-edit frame 'edit:move edit:sentence :backward))

(define-editing-command "forward-paragraph" command-forward-paragraph
  (perform-edit frame 'edit:move edit:paragraph :forward))

(define-editing-command "backward-paragraph" command-backward-paragraph
  (perform-edit frame 'edit:move edit:paragraph :backward))

(define-editing-command "beginning-of-buffer" command-beginning-of-buffer
  (perform-edit frame 'edit:move edit:buffer-boundary :backward))

(define-editing-command "end-of-buffer" command-end-of-buffer
  (perform-edit frame 'edit:move edit:buffer-boundary :forward))

(define-editing-command "back-to-indentation" command-back-to-indentation
  (perform-edit frame 'edit:back-to-indentation))

;;; Mark lifecycle and marking objects

(define-editing-command "set-mark" command-set-mark
  (perform-edit frame 'edit:set-mark-or-toggle-active))

(define-editing-command "exchange-point-and-mark" command-exchange-point-and-mark
  (perform-edit frame 'edit:exchange-point-and-mark))

(define-editing-command "mark-item" command-mark-item
  (perform-edit frame 'edit:mark-object edit:item :forward))

(define-editing-command "mark-line" command-mark-line
  (perform-edit frame 'edit:mark-object edit:line :forward))

(define-editing-command "mark-sentence" command-mark-sentence
  (perform-edit frame 'edit:mark-object edit:sentence :forward))

(define-editing-command "mark-paragraph" command-mark-paragraph
  (perform-edit frame 'edit:mark-object edit:paragraph :forward))

(define-editing-command "mark-word" command-mark-word
  (perform-edit frame 'edit:mark-object edit:word :forward))

(define-editing-command "mark-whole-buffer" command-mark-whole-buffer
  (perform-edit frame 'edit:mark-object edit:buffer :forward))

;;; Deletion, killing, copying and insertion

(define-editing-command "kill-region" command-kill-region
  (perform-edit frame 'edit:delete edit:region-or-item :forward))

(define-editing-command "kill-line" command-kill-line
  (perform-edit frame 'edit:delete edit:semi-line :forward))

(define-editing-command "delete-word" command-delete-word
  (perform-guarded-word-edit frame 'edit:delete :forward))

(define-editing-command "erase-word" command-erase-word
  (perform-guarded-word-edit frame 'edit:delete :backward))

(define-editing-command "delete-sentence" command-delete-sentence
  (perform-edit frame 'edit:delete edit:sentence :forward))

(define-editing-command "erase-sentence" command-erase-sentence
  (perform-edit frame 'edit:delete edit:sentence :backward))

(define-editing-command "delete-paragraph" command-delete-paragraph
  (perform-edit frame 'edit:delete edit:paragraph :forward))

(define-editing-command "erase-paragraph" command-erase-paragraph
  (perform-edit frame 'edit:delete edit:paragraph :backward))

(define-editing-command "erase-buffer" command-erase-buffer
  (perform-edit frame 'edit:delete edit:buffer :forward))

(define-editing-command "delete-indentation" command-delete-indentation
  (perform-edit frame 'edit:delete-indentation))

(define-editing-command "delete-trailing-whitespace"
    command-delete-trailing-whitespace
  (perform-edit frame 'edit:delete-trailing-whitespace))

(define-editing-command "fixup-whitespace" command-fixup-whitespace
  (perform-edit frame 'edit:fixup-whitespace))

(define-editing-command "copy-region" command-copy-region
  (perform-edit frame 'edit:copy edit:region :forward))

(define-editing-command "yank" command-yank
  (perform-edit frame 'edit:yank :forward))

(define-editing-command "open-line" command-open-line
  (perform-edit frame 'edit:insert-item #\Newline)
  (perform-edit frame 'edit:move edit:item :backward)
  :redraw)

(define-editing-command "insert-newline" command-insert-newline
  (perform-edit frame 'edit:insert-item #\Newline))

;;; Case transformations

(define-editing-command "downcase-item-forward" command-downcase-item-forward
  (perform-edit frame 'edit:change-case
                          edit:item :forward :down))

(define-editing-command "downcase-item-backward" command-downcase-item-backward
  (perform-edit frame 'edit:change-case
                          edit:item :backward :down))

(define-editing-command "upcase-item-forward" command-upcase-item-forward
  (perform-edit frame 'edit:change-case
                          edit:item :forward :up))

(define-editing-command "upcase-item-backward" command-upcase-item-backward
  (perform-edit frame 'edit:change-case
                          edit:item :backward :up))

(define-editing-command "capitalize-item-forward"
    command-capitalize-item-forward
  (perform-edit frame 'edit:change-case
                          edit:item :forward :capital))

(define-editing-command "capitalize-item-backward"
    command-capitalize-item-backward
  (perform-edit frame 'edit:change-case
                          edit:item :backward :capital))

(define-editing-command "downcase-word" command-downcase-word
  (perform-guarded-word-edit frame 'edit:change-case :forward :down))

(define-editing-command "downcase-word-backward" command-downcase-word-backward
  (perform-guarded-word-edit frame 'edit:change-case :backward :down))

(define-editing-command "upcase-word" command-upcase-word
  (perform-guarded-word-edit frame 'edit:change-case :forward :up))

(define-editing-command "upcase-word-backward" command-upcase-word-backward
  (perform-guarded-word-edit frame 'edit:change-case :backward :up))

(define-editing-command "capitalize-word" command-capitalize-word
  (perform-guarded-word-edit frame 'edit:change-case :forward :capital))

(define-editing-command "capitalize-word-backward"
    command-capitalize-word-backward
  (perform-guarded-word-edit frame 'edit:change-case :backward :capital))

(define-editing-command "downcase-paragraph" command-downcase-paragraph
  (perform-edit frame 'edit:change-case
                          edit:paragraph :forward :down))

(define-editing-command "upcase-paragraph" command-upcase-paragraph
  (perform-edit frame 'edit:change-case
                          edit:paragraph :forward :up))

(define-editing-command "capitalize-paragraph" command-capitalize-paragraph
  (perform-edit frame 'edit:change-case
                          edit:paragraph :forward :capital))

;;; Transposition

(define-editing-command "transpose-items" command-transpose-items
  (perform-edit frame 'edit:transpose edit:item :forward))

(define-editing-command "transpose-words" command-transpose-words
  (perform-edit frame 'transpose-neighbors edit:word))

(define-editing-command "transpose-lines" command-transpose-lines
  (perform-edit frame 'transpose-neighbors edit:line))

;;; Undo and redo

(register-command "undo" #'com-undo nil
                  :category :editing
                  :mutation-policy :buffer
                  :summary "Undo the last buffer edit"
                  :documentation "Undo the most recent edit in the current buffer. Edits are recorded per top-level command so a typed character, paste or command is undone in one step.")
(register-command "redo" #'com-redo nil
                  :category :editing
                  :mutation-policy :buffer
                  :summary "Redo the last undone edit"
                  :documentation "Redo the most recently undone edit in the current buffer. A new edit clears the redo stack.")

(bind-key *global-table* '((:control #\/)) "undo")
(bind-key *global-table* '((:control #\_)) "undo")
(bind-key *global-table* '((:control #\x) #\u) "undo")
(bind-key *global-table* '((:meta (:control #\/))) "redo")
(bind-key *global-table* '((:control #\x) #\U) "redo")

;;; Key bindings

(bind-key *global-table* '((:meta #\f)) "forward-word")
(bind-key *global-table* '((:meta #\b)) "backward-word")
(bind-key *global-table* '((:meta #\e)) "forward-sentence")
(bind-key *global-table* '((:meta #\a)) "backward-sentence")
(bind-key *global-table* '((:meta #\})) "forward-paragraph")
(bind-key *global-table* '((:meta #\{)) "backward-paragraph")
(bind-key *global-table* '((:meta #\<)) "beginning-of-buffer")
(bind-key *global-table* '((:meta #\>)) "end-of-buffer")
(bind-key *global-table* '((:meta #\m)) "back-to-indentation")

(bind-key *global-table* '((:control #\@)) "set-mark")
(bind-key *global-table* '((:control #\x) (:control #\x))
          "exchange-point-and-mark")
(bind-key *global-table* '((:meta #\@)) "mark-word")
(bind-key *global-table* '((:meta #\h)) "mark-paragraph")

(bind-key *global-table* '((:control #\w)) "kill-region")
(bind-key *global-table* '((:control #\k)) "kill-line")
(bind-key *global-table* '((:meta #\d)) "delete-word")
(bind-key *global-table* '((:meta :backspace)) "erase-word")
(bind-key *global-table* '((:meta #\^)) "delete-indentation")
(bind-key *global-table* '((:meta #\w)) "copy-region")
(bind-key *global-table* '((:control #\y)) "yank")
(bind-key *global-table* '((:control #\o)) "open-line")
(bind-key *global-table* '((:control #\j)) "insert-newline")

(bind-key *global-table* '((:meta #\l)) "downcase-word")
(bind-key *global-table* '((:meta #\u)) "upcase-word")
(bind-key *global-table* '((:meta #\c)) "capitalize-word")

(bind-key *global-table* '((:control #\t)) "transpose-items")
(bind-key *global-table* '((:meta #\t)) "transpose-words")
