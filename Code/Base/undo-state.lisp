;;;; undo-state.lisp --- Per-buffer undo history protocol.

(in-package #:second-climacs-base)

;;; UNDO-STATE is the frontend-independent per-buffer undo history.  The
;;; state is owned by its buffer through BUFFER-UNDO-STATE; STANDARD-BUFFER
;;; holds it in a slot.  UNDO-STATE is a protocol base class: a concrete
;;; history format subclasses it and implements the UNDO-STATE-* generic
;;; functions below.  STANDARD-UNDO-STATE implements the linear undo-list
;;; history; an undo-tree implementation is a sibling subclass of UNDO-STATE
;;; over the same UNDO-GROUP/UNDO-DELTA entry format.
;;;
;;; Similar to Emacs' buffer-undo-list, the history is a sequence of change
;;; entries instead of full-buffer snapshots: each UNDO-GROUP holds the
;;; low-level insertions and deletions performed by one top-level command, in
;;; chronological order, together with the cursor/mark snapshots before and
;;; after the command.
;;;
;;; Deltas are text-level primitives in a (LINE . INDEX) coordinate system
;;; that is valid for the state in which the delta was recorded:
;;;
;;;   :INSERT  TEXT was inserted at (LINE, INDEX)
;;;   :DELETE  TEXT was removed from (LINE, INDEX)
;;;
;;; A #\Newline in TEXT denotes a line boundary, so a line split is recorded
;;; as an insertion of "\n" and a line join as a deletion of "\n".  Undo
;;; applies the inverse of each delta in reverse chronological order; redo
;;; replays the deltas in chronological order.  Only the affected text of a
;;; command is retained, never a full-buffer snapshot.

(defvar *undo-limit* 500
  "Maximum number of undo groups retained per buffer.")

(defvar *undo-transaction-active* nil
  "True while CALL-WITH-UNDO-TRANSACTION has a transaction open.
Exported so frontends can check whether an edit already runs inside one.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Protocol class UNDO-STATE and its generic functions.
;;;
;;; An implementation keeps the history in its own representation and
;;; provides:
;;;
;;;   MAKE-BUFFER-UNDO-STATE (buffer)
;;;     Return a fresh empty state of the implementation's class for BUFFER.
;;;
;;;   UNDO-STATE-RECORD (state group)
;;;     Make GROUP the newest undo step, discard the redo history, and keep
;;;     at most *UNDO-LIMIT* undo steps by dropping the oldest.  Return STATE.
;;;
;;;   UNDO-STATE-POP-UNDO (state)
;;;     Remove and return the newest undo group, or NIL when there is none.
;;;
;;;   UNDO-STATE-PUSH-UNDO (state group)
;;;     Make GROUP the newest undo step again without touching the redo
;;;     history; redo pushes back a group obtained from POP-UNDO.  Return
;;;     STATE.
;;;
;;;   UNDO-STATE-POP-REDO (state)
;;;     Remove and return the newest undone group, or NIL when there is
;;;     none.
;;;
;;;   UNDO-STATE-PUSH-REDO (state group)
;;;     Push GROUP as the newest undone group; undo pushes a group obtained
;;;     from POP-UNDO.  Return STATE.
;;;
;;; CALL-WITH-UNDO-TRANSACTION, UNDO-BUFFER and REDO-BUFFER (in
;;; STANDARD-UNDO-STATE.LISP) drive any implementation through these generic
;;; functions only, so another history format (for example an undo tree that
;;; branches instead of discarding redo history) is a drop-in subclass.

(defclass undo-state ()
  ()
  (:documentation
   "Protocol base class for a per-buffer undo history.
The state is attached to a buffer through BUFFER-UNDO-STATE.  Subclasses
keep the history in their own representation and implement the generic
functions UNDO-STATE-RECORD, UNDO-STATE-POP-UNDO, UNDO-STATE-PUSH-UNDO,
UNDO-STATE-POP-REDO and UNDO-STATE-PUSH-REDO."))

(defgeneric make-buffer-undo-state (buffer)
  (:documentation "Return a fresh empty UNDO-STATE for BUFFER."))

(defgeneric undo-state-record (state group)
  (:documentation
   "Record GROUP as the newest undo step of STATE.
Discard STATE's redo history and keep at most *UNDO-LIMIT* undo steps,
dropping the oldest.  Return STATE."))

(defgeneric undo-state-pop-undo (state)
  (:documentation "Remove and return STATE's newest undo group, or NIL."))

(defgeneric undo-state-push-undo (state group)
  (:documentation
   "Make GROUP STATE's newest undo step without touching the redo history.
Return STATE."))

(defgeneric undo-state-pop-redo (state)
  (:documentation "Remove and return STATE's newest undone group, or NIL."))

(defgeneric undo-state-push-redo (state group)
  (:documentation "Push GROUP as STATE's newest undone group.  Return STATE."))

(defun ensure-buffer-undo-state (buffer)
  "Return BUFFER's undo state, creating and attaching one when needed."
  (or (buffer-undo-state buffer)
      (setf (buffer-undo-state buffer) (make-buffer-undo-state buffer))))
