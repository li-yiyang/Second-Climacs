(cl:defpackage #:second-climacs-base
  (:use
   #:common-lisp)

  (:local-nicknames
   (#:b           #:text.editor-buffer)
   (#:i           #:text.editor-buffer.implementation)
   (#:edit        #:text.editing)
   (#:edit.search #:text.editing.search))

  (:export
   #:buffer
   #:buffer-file-pathname
   #:buffer-undo-state
   #:undo-state
   #:standard-undo-state
   #:make-buffer-undo-state
   #:undo-state-record
   #:undo-state-pop-undo
   #:undo-state-push-undo
   #:undo-state-pop-redo
   #:undo-state-push-redo
   #:*undo-limit*
   #:*undo-transaction-active*
   #:call-with-undo-transaction
   #:undo-buffer
   #:redo-buffer
   #:standard-buffer
   #:buffer-analyzer
   #:make-empty-standard-buffer
   #:buffer-contents
   #:fill-buffer-from-stream
   #:analyzer
   #:update-analyzer-from-buffer
   #:update-analyzer
   #:null-analyzer
   #:view
   #:view-class
   #:view-name
   #:site
   #:window
   #:update-view-from-analyzer
   #:update-view
   #:hide-view
   #:expose-view
   #:update-window-from-view
   #:update-window
   #:application
   #:views
   #:climacs-error))
