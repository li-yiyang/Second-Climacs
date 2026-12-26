;;;; discovery.lisp --- Reflect the effective command map, not a second key list.
(in-package #:second-climacs-term-base)

(defun gesture-text (key)
  (typecase key
    (cons (format nil "~A-~A" (case (first key) (:meta "M") (:control "C")
                                  (:shift "S") (otherwise (first key)))
                  (gesture-text (second key))))
    (character (if (char= key #\Space) "Space" (string key)))
    (otherwise (string-capitalize (string key)))))

(defun sequence-text (keys) (format nil "~{~A~^ ~}" (mapcar #'gesture-text keys)))

(defun lookup-sequence (view keys)
  "Return the actual binding, prefix map or NIL, without executing anything."
  (loop with entry = (effective-view-table view) for key in keys
        unless (hash-table-p entry) return nil
        do (setf entry (effective-key-entry entry key)) finally (return entry)))

(defstruct binding-info keys mode command active)

(defun binding-inventory (view)
  "Collect every defined sequence including hidden lower layers."
  (let ((rows nil) (root (effective-view-table view)) (seen (make-hash-table :test #'equal)))
    (labels ((walk (map prefix effective owner)
               (maphash
                (lambda (key entry)
                  (unless (eq key *parent-key*)
                    (let* ((keys (append prefix (list key)))
                           (visible (and (hash-table-p effective) (effective-key-entry effective key))))
                      (cond ((hash-table-p entry) (walk entry keys visible owner))
                            (entry
                             (let ((command (resolve-binding-command (car entry))))
                               (when command
                                 (push (make-binding-info :keys keys :mode owner :command command
                                         :active (and (eq entry visible) (not (gethash keys seen)))) rows)
                                 (setf (gethash keys seen) t)))))))) map)))
      (loop for (owner . map) in (view-key-layers view) do (walk map nil root owner)))
    (stable-sort (nreverse rows) #'string< :key (lambda (row) (sequence-text (binding-info-keys row))))))

(defun command-key-labels (command inventory)
  (loop for row in inventory when (and (binding-info-active row) (eq command (binding-info-command row)))
        collect (sequence-text (binding-info-keys row))))

(defun prefix-hint (map keys)
  (let ((options nil))
    (loop for layer = map then (gethash *parent-key* layer) while layer do
      (maphash (lambda (key binding)
                 (when (and binding (not (eq key *parent-key*)))
                   (pushnew (gesture-text key) options :test #'equal))) layer))
    (format nil "~A-  ~{~A~^  ~}" (sequence-text keys) (sort options #'string<))))

(defun component-match-p (pattern name)
  (loop with start = 0 for part in (uiop:split-string pattern :separator '(#\- #\Space))
        for hit = (search part name :start2 start :test #'char-equal)
        unless hit return nil do (setf start (+ hit (length part))) finally (return t)))

(defun command-candidates (frame input cursor &optional include-unavailable)
  (let* ((prefix (subseq input 0 cursor)) (inventory (binding-inventory (current-view frame)))
         (names (interactive-command-name-candidates))
         (matches (remove-if-not (lambda (name) (string-prefix-p prefix name :test #'char-equal)) names)))
    (loop for name in (or matches (remove-if-not (lambda (name) (component-match-p prefix name)) names))
          for command = (find-command name) for reason = (command-availability-reason command frame)
          when (or include-unavailable (null reason))
            collect (make-candidate :text name :id command :end cursor
                      :annotation (format nil "~{~A ~}~A~@[ [~A]~]~@[ — ~A~]"
                                    (command-key-labels command inventory)
                                    (second-climacs-command:command-summary command)
                                    (first (second-climacs-command:command-modes command)) reason)))))

(defun completion-help (frame state)
  "Suspend the minibuffer without submitting or recording its draft."
  (let* ((menu (frame-completion-menu frame))
         (candidate (and menu (selected-candidate menu)))
         (command (and candidate (candidate-id candidate))))
    (when (second-climacs-command:command-p command)
      (let ((source (current-view frame)))
        (dismiss-completions frame)
        (clear-prompt frame)
        (invoke-registered-command frame "describe-command" (list (second-climacs-command:command-name command)))
        (if (and (typep (current-view frame) 'result-view) (not (eq source (current-view frame))))
            (setf (result-resume (current-view frame))
                  (lambda () (setf (frame-prompt-state frame) state (frame-completion-menu frame) menu)
                             (render-prompt frame)))
            (progn (setf (frame-prompt-state frame) state (frame-completion-menu frame) menu)
                   (render-prompt frame))))))
  :redraw)
