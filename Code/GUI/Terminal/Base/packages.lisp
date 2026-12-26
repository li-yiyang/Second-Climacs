;;;; packages.lisp --- Terminal frontend for Second Climacs.

(defpackage #:second-climacs-term-base
  (:use #:common-lisp)
  (:local-nicknames (#:core #:second-climacs-base)
                    (#:edit #:text.editing)
                    (#:c    #:text.editor-buffer))
  (:export #:climacs
           #:frame #:current-window #:window #:attach-view #:detach-view
           #:logical-line #:physical-line #:project-line #:hit-test
           #:terminal-view #:view-decorations #:decoration #:make-decoration
           #:define-face #:compose-row #:scroll-by-columns
           #:bind-key #:dispatch-event #:redisplay
           #:register-command #:find-command #:command-names #:command-all-names
           #:invoke-registered-command #:invoke-command-descriptor
           #:resolve-binding-command #:command-available-p
           #:command-availability-reason #:view-modes
           #:prompt-string #:prompt-choice
           #:view-command-table #:make-command-table #:frame-key-handler #:handle-key
           #:editor-region-active-p #:deactivate-regions
           #:register-terminal-view-class #:make-view-for-path
           #:common-lisp-terminal-view #:syntax-decorations #:set-common-lisp-mode
           #:common-lisp-command-table #:*decoration-lines*
           #:find-file #:save-buffer #:save-buffer-as #:insert-file #:new-buffer
           #:switch-buffer #:kill-buffer #:request-file-exit
           #:prompt-find-file #:prompt-save-buffer-as #:prompt-insert-file
           #:prompt-switch-buffer #:prompt-kill-buffer
           #:view-filepath #:view-modified-p #:view-buffer-name #:view-display-name
           #:buffer-file-contents #:read-file-string #:write-file-string
           #:make-buffer-from-file #:write-buffer-to-file))
