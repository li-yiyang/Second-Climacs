;;;; standard-undo-state.lisp --- Linear undo-list history implementation.

(in-package #:second-climacs-base)

;;; Cursor and mark snapshots

(defstruct undo-site
  point-line point-index
  mark-line mark-index
  mark-active-p)

;;; Deltas

(defstruct (undo-delta (:conc-name delta-))
  ;; During recording, text is accumulated in PREFIX (forward order) and
  ;; SUFFIX (reverse order) so coalescing adjacent edits is O(1).  At commit
  ;; time the chunks are flattened into TEXT and PREFIX/SUFFIX are cleared.
  (kind :insert :type (member :insert :delete))
  (line 0 :type fixnum)
  (index 0 :type fixnum)
  (length 0 :type fixnum)
  (text "" :type string)
  (prefix () :type list)
  (suffix () :type list))

(defstruct undo-group
  (deltas () :type list)                ; chronological list of UNDO-DELTA
  (before-sites () :type list)          ; list of UNDO-SITE
  (after-sites () :type list))          ; list of UNDO-SITE

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class STANDARD-UNDO-STATE.
;;;
;;; The undo groups live in a ring buffer in chronological order with the
;;; oldest group at %UNDO-HEAD.  Recording, dropping the oldest group and
;;; popping the newest are all O(1) and cons-free, so keeping *UNDO-LIMIT*
;;; groups never copies the history.  The redo groups are an ordinary
;;; newest-first list: its length is bounded by *UNDO-LIMIT* because undo
;;; only moves a group from the ring onto it.

(defclass standard-undo-state (undo-state)
  ((undo-ring :initform (make-array 16 :initial-element nil)
              :accessor %undo-ring)
   (undo-head :initform 0 :accessor %undo-head)
   (undo-count :initform 0 :accessor %undo-count)
   (redo-list :initform () :accessor %redo-list))
  (:documentation "Linear undo-list implementation of UNDO-STATE."))

(defmethod make-buffer-undo-state ((buffer standard-buffer))
  (make-instance 'standard-undo-state))

(defun %undo-ring-index (state offset)
  "Return the ring index of STATE's OFFSET-th group counted from the oldest."
  (mod (+ (%undo-head state) offset) (length (%undo-ring state))))

(defun %grow-undo-ring (state limit)
  "Grow STATE's ring so it can hold LIMIT undo groups."
  (let ((ring (%undo-ring state))
        (capacity (length (%undo-ring state))))
    (when (< capacity limit)
      (let ((grown (make-array (max limit (* 2 capacity))
                               :initial-element nil)))
        (dotimes (offset (%undo-count state))
          (setf (aref grown offset)
                (aref ring (%undo-ring-index state offset))))
        (setf (%undo-ring state) grown
              (%undo-head state) 0)))
    state))

(defun %push-undo-group (state group)
  "Make GROUP the newest undo group of STATE, retaining *UNDO-LIMIT* groups."
  (let ((limit (max 0 *undo-limit*)))
    (if (zerop limit)
        ;; A zero limit retains no history at all.
        (progn
          (fill (%undo-ring state) nil)
          (setf (%undo-head state) 0
                (%undo-count state) 0))
        (progn
          (%grow-undo-ring state limit)
          ;; Drop the oldest groups first so the insertion never overwrites a
          ;; retained group; the loop runs more than once only when
          ;; *UNDO-LIMIT* was rebound smaller than the retained history.
          (loop :while (>= (%undo-count state) limit)
                :do (let ((capacity (length (%undo-ring state))))
                      (setf (aref (%undo-ring state) (%undo-head state)) nil)
                      (setf (%undo-head state)
                            (mod (1+ (%undo-head state)) capacity))
                      (decf (%undo-count state))))
          (setf (aref (%undo-ring state)
                      (%undo-ring-index state (%undo-count state)))
                group)
          (incf (%undo-count state)))))
  state)

(defmethod undo-state-record ((state standard-undo-state) group)
  (%push-undo-group state group)
  (setf (%redo-list state) ())
  state)

(defmethod undo-state-pop-undo ((state standard-undo-state))
  (when (plusp (%undo-count state))
    (decf (%undo-count state))
    (let* ((ring (%undo-ring state))
           (index (mod (+ (%undo-head state) (%undo-count state))
                       (length ring))))
      (prog1 (aref ring index)
        (setf (aref ring index) nil)))))

(defmethod undo-state-push-undo ((state standard-undo-state) group)
  (%push-undo-group state group))

(defmethod undo-state-pop-redo ((state standard-undo-state))
  (pop (%redo-list state)))

(defmethod undo-state-push-redo ((state standard-undo-state) group)
  (push group (%redo-list state))
  state)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Recording of primitive edits.

(defvar *undo-recording* nil)
(defvar *undo-recorded-deltas* ())      ; newest UNDO-DELTA first

(defparameter *ascii-character-strings*
  (let ((table (make-array 128 :initial-element nil)))
    (loop :for code :from 0 :below 128
          :do (setf (aref table code) (string (code-char code))))
    table)
  "Shared read-only one-character strings used to record single-character edits.")

;;; Site snapshots

(defun snapshot-site (site)
  (let ((point (edit:point site))
        (mark (edit:mark site)))
    (make-undo-site
     :point-line (b:line-number point)
     :point-index (b:index point)
     :mark-line (and mark (b:line-number mark))
     :mark-index (and mark (b:index mark))
     :mark-active-p (and mark (edit:mark-active-p site)))))

(defun capture-undo-sites (buffer)
  (mapcar #'snapshot-site (edit:sites buffer)))

;;; Delta recording

(defun merge-direction (kind last line index length)
  "Return :PREPEND or :APPEND when a new primitive edit merges into LAST."
  (when (and (eq kind (delta-kind last))
             (= line (delta-line last)))
    (if (eq kind :insert)
        (cond ((= index (delta-index last))
               ;; Inserted in front of the text already recorded at INDEX.
               :prepend)
              ((= index (+ (delta-index last) (delta-length last)))
               ;; Inserted immediately after the recorded text.
               :append))
        (cond ((= index (delta-index last))
               ;; Forward-deleted the next item at the same index.
               :append)
              ((= (+ index length) (delta-index last))
               ;; Backward-deleted the item just before the recorded text.
               :prepend)))))

(defun record-undo-delta (kind line index text)
  "Record one primitive edit, coalescing it with the previous delta."
  (when (and *undo-recording* (plusp (length text)))
    (let* ((last (first *undo-recorded-deltas*))
           (length (length text))
           (direction (and last (merge-direction kind last line index length))))
      (cond
        ((eq direction :prepend)
         (push text (delta-prefix last))
         (incf (delta-length last) length)
         (when (eq kind :delete)
           ;; The combined deletion starts at the new, earlier index.
           (setf (delta-index last) index)))
        ((eq direction :append)
         (push text (delta-suffix last))
         (incf (delta-length last) length))
        (t
         (push (make-undo-delta :kind kind :line line :index index
                                :length length :prefix (list text))
               *undo-recorded-deltas*))))))

(defun finalize-undo-delta (delta)
  (let ((prefix (delta-prefix delta))
        (suffix (delta-suffix delta)))
    (setf (delta-text delta)
          (cond ((and (null suffix) (null (rest prefix)))
                 ;; The common single-chunk delta keeps its chunk string.
                 (or (first prefix) ""))
                ((and (null prefix) (null (rest suffix)))
                 (first suffix))
                (t
                 (with-output-to-string (out)
                   (dolist (chunk prefix)
                     (write-string chunk out))
                   (dolist (chunk (reverse suffix))
                     (write-string chunk out))))))
    (setf (delta-prefix delta) ()
          (delta-suffix delta) ())
    delta))

(defun finalize-recorded-deltas (reversed-deltas)
  (loop :for delta :in (reverse reversed-deltas)
        :collect (finalize-undo-delta delta)))

;;; Recording hooks
;;;
;;; Every mutation performed through text.editing ultimately calls one of
;;; these text.editor-buffer implementation primitives.  Hooking the
;;; primitives records each change exactly once regardless of how a
;;; higher-level text.editing operation is implemented.  Because these are
;;; :AROUND methods on the library's implementation protocol, every editor
;;; buffer in the image passes through them; recording is gated on
;;; *UNDO-RECORDING*, so only edits inside CALL-WITH-UNDO-TRANSACTION are
;;; recorded and attributed to that transaction's buffer.

(defmethod i:insert-item :around ((line b:line) (index t) (item t))
  (if *undo-recording*
      (let ((line-number (b:line-number line))
            (text (if (characterp item)
                      (let ((code (char-code item)))
                        (if (< code 128)
                            (svref *ascii-character-strings* code)
                            (string item)))
                      (princ-to-string item))))
        (prog1 (call-next-method)
          (record-undo-delta :insert line-number index text)))
      (call-next-method)))

(defmethod i:insert-items :around ((line b:line) (index t)
                                   (items t) (start t) (end t))
  (if *undo-recording*
      (let* ((line-number (b:line-number line))
             (end (or end (length items)))
             (text (make-string (- end start))))
        (replace text items :start2 start :end2 end)
        (prog1 (call-next-method)
          (record-undo-delta :insert line-number index text)))
      (call-next-method)))

(defmethod i:delete-item :around ((line b:line) (index t))
  (if (and *undo-recording*
           ;; Read the text only for a valid index so an out-of-range index
           ;; still surfaces the library's own INVALID-ITEM-INDEX-ERROR.
           (integerp index)
           (<= 0 index)
           (< index (i:item-count line)))
      (let ((line-number (b:line-number line))
            (text (string (i:item line index))))
        (prog1 (call-next-method)
          (record-undo-delta :delete line-number index text)))
      (call-next-method)))

(defmethod i:clear :around ((container b:line))
  (if (and *undo-recording* (i:dock container))
      (let ((line-number (b:line-number container))
            (text (coerce (b:items container) 'string)))
        (prog1 (call-next-method)
          (record-undo-delta :delete line-number 0 text)))
      (call-next-method)))

(defmethod i:clear :around ((container b:buffer))
  (if *undo-recording*
      (let ((text (buffer-contents container)))
        ;; The implementation clears detached lines before joining them;
        ;; record the whole deletion once instead of the internal steps.
        (let ((*undo-recording* nil))
          (call-next-method))
        (record-undo-delta :delete 0 0 text)
        container)
      (call-next-method)))

(defmethod i:split-using-buffer :around ((buffer b:buffer) (dock t)
                                         (line b:line) (index t))
  (if *undo-recording*
      (let ((line-number (b:line-number line)))
        (prog1 (call-next-method)
          (record-undo-delta :insert line-number index (string #\Newline))))
      (call-next-method)))

(defmethod i:join-using-buffer :around ((buffer b:buffer) (dock t)
                                        (line b:line))
  (if *undo-recording*
      (let ((line-number (b:line-number line))
            (index (b:item-count line)))
        (prog1 (call-next-method)
          (record-undo-delta :delete line-number index (string #\Newline))))
      (call-next-method)))

;;; Transactions

(defun call-with-undo-transaction (buffer thunk)
  "Run THUNK, recording its primitive edits as one undo group for BUFFER.
Nested transactions join the enclosing group.

At most one buffer may be mutated inside a transaction: the recording hooks
are global :AROUND methods on the text.editor-buffer implementation protocol
and hold their deltas in one dynamic list, so edits to another buffer inside
THUNK would be attributed to BUFFER."
  (if *undo-transaction-active*
      (funcall thunk)
      (let ((*undo-transaction-active* t)
            (*undo-recording* t)
            (*undo-recorded-deltas* ())
            (before-sites (capture-undo-sites buffer)))
        (unwind-protect
             (funcall thunk)
          (let ((deltas (finalize-recorded-deltas *undo-recorded-deltas*)))
            (when deltas
              (undo-state-record (ensure-buffer-undo-state buffer)
                                 (make-undo-group :deltas deltas
                                                  :before-sites before-sites
                                                  :after-sites (capture-undo-sites buffer)))))))))

;;; Applying deltas

(defun undo-cursor-at (buffer line index)
  (let* ((line (max 0 (min line (1- (b:line-count buffer)))))
         (line-object (b:find-line buffer line))
         (index (max 0 (min index (b:item-count line-object))))
         (cursor (make-instance
                  'text.editor-buffer.standard-line:right-sticky-cursor)))
    (b:attach cursor line-object index)
    cursor))

(defun apply-undo-insert (buffer line index text)
  (let ((cursor (undo-cursor-at buffer line index)))
    (unwind-protect
         (b:insert-items-at cursor text :line-separator #\Newline)
      (b:detach cursor))))

(defun apply-undo-delete (buffer line index text)
  (let ((cursor (undo-cursor-at buffer line index)))
    (unwind-protect
         (loop :for character :across text
               :do (if (char= character #\Newline)
                       (progn
                         ;; A newline is the boundary between the current
                         ;; line and the next; deleting it joins the lines.
                         (b:end-of-line cursor)
                         (b:join-line cursor))
                       (b:delete-item-after cursor)))
      (b:detach cursor))))

(defun apply-undo-group (buffer group undo-p)
  (let ((*undo-recording* nil))
    (dolist (delta (if undo-p
                       (reverse (undo-group-deltas group))
                       (undo-group-deltas group)))
      (let ((insert-p (if undo-p
                          (eq (delta-kind delta) :delete)
                          (eq (delta-kind delta) :insert))))
        (if insert-p
            (apply-undo-insert buffer (delta-line delta)
                               (delta-index delta) (delta-text delta))
            (apply-undo-delete buffer (delta-line delta)
                               (delta-index delta) (delta-text delta)))))))

;;; Site restoration

(defun undo-clamp-position (buffer position)
  (let* ((line (max 0 (min (car position) (1- (b:line-count buffer)))))
         (line-object (b:find-line buffer line))
         (index (max 0 (min (cdr position) (b:item-count line-object)))))
    (cons line index)))

(defun undo-restore-site (buffer site snapshot)
  (let ((position (undo-clamp-position
                   buffer (cons (undo-site-point-line snapshot)
                                (undo-site-point-index snapshot)))))
    (edit:move-cursor-to-line (edit:point site) (car position) (cdr position))
    (setf (edit:preferred-column site) (cdr position)))
  (let ((mark-line (undo-site-mark-line snapshot)))
    (if (null mark-line)
        (let ((mark (edit:mark site)))
          (when mark
            (edit:detach mark)
            (setf (edit:mark site) nil
                  (edit:mark-active-p site) nil)))
        (let* ((position (undo-clamp-position
                          buffer (cons mark-line (undo-site-mark-index snapshot))))
               (mark (edit:mark site)))
          (unless mark
            (setf mark (edit:clone-cursor (edit:point site))
                  (edit:mark site) mark))
          (edit:move-cursor-to-line mark (car position) (cdr position))
          (setf (edit:mark-active-p site) (undo-site-mark-active-p snapshot)))))
  site)

(defun undo-restore-sites (buffer snapshots)
  (let* ((primary (edit:site buffer))
         (others (edit:other-sites buffer)))
    (when (first snapshots)
      (undo-restore-site buffer primary (first snapshots)))
    (if (= (length others) (1- (length snapshots)))
        (loop :for site :in others
              :for snapshot :in (rest snapshots)
              :do (undo-restore-site buffer site snapshot))
        (progn
          (edit:remove-other-sites buffer)
          (dolist (snapshot (rest snapshots))
            (let* ((position (undo-clamp-position
                              buffer (cons (undo-site-point-line snapshot)
                                           (undo-site-point-index snapshot))))
                   (site (edit:push-site-at
                          buffer (b:find-line buffer (car position))
                          (cdr position))))
              (undo-restore-site buffer site snapshot)))))
    buffer))

;;; Undo and redo operations

(defun undo-buffer (buffer)
  "Undo the newest undo group of BUFFER. Return true when one was undone."
  (let* ((state (buffer-undo-state buffer))
         (group (and state (undo-state-pop-undo state))))
    (when group
      (apply-undo-group buffer group t)
      (undo-restore-sites buffer (undo-group-before-sites group))
      (undo-state-push-redo state group)
      t)))

(defun redo-buffer (buffer)
  "Redo the newest undone group of BUFFER. Return true when one was redone."
  (let* ((state (buffer-undo-state buffer))
         (group (and state (undo-state-pop-redo state))))
    (when group
      (apply-undo-group buffer group nil)
      (undo-restore-sites buffer (undo-group-after-sites group))
      (undo-state-push-undo state group)
      t)))
