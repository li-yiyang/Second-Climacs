;;;; packages.lisp --- Terminal frontend for Second Climacs.

(defpackage #:second-climacs-term-base
  (:use #:common-lisp)
  (:local-nicknames (#:core #:second-climacs-base)
                    (#:edit #:text.editing)
                    (#:c    #:text.editor-buffer))
  (:export #:climacs
           #:frame #:current-window #:window #:attach-view #:detach-view
           #:make-frame #:current-view #:current-cursor #:frame-message
           #:logical-line #:physical-line #:project-line #:hit-test
           #:widget #:widget-bounds #:make-widget-bounds
           #:widget-bounds-x #:widget-bounds-y #:widget-bounds-width #:widget-bounds-height
           #:widget-layout #:widget-draw
           #:widget-canvas #:make-widget-canvas #:canvas-draw-spans
           #:canvas-write-row #:canvas-finalize-spans #:canvas-cursor
           #:editor-window-widget #:make-editor-window-widget
           #:mode-line-widget #:make-mode-line-widget
           #:echo-widget #:make-echo-widget
           #:minibuffer-widget #:make-minibuffer-widget
           #:compose-terminal-frame
           #:typeout-window #:typeout-window-p #:make-typeout-window
           #:typeout-title #:typeout-lines #:typeout-candidates #:typeout-selected
           #:typeout-offset #:typeout-anchor #:typeout-placement #:typeout-max-height
           #:typeout-source #:typeout-capture-input-p #:typeout-key-handler
           #:typeout-on-accept #:typeout-on-cancel #:typeout-on-selection
           #:make-typeout-candidate #:typeout-layout #:typeout-layout-x
           #:typeout-layout-y #:typeout-layout-width #:typeout-layout-height
           #:typeout-layout-placement #:typeout-layout-offset
           #:typeout-layout-visible-items #:typeout-layout-visible-range
           #:typeout-layout-selected-row
           #:show-typeout #:show-typeout-candidates #:dismiss-typeout
           #:typeout-select #:typeout-selected-item #:typeout-scroll
           #:typeout-move-selection #:typeout-update-candidates #:typeout-update-lines
           #:typeout-accept #:typeout-cancel
           #:overlay-layout #:overlay-draw #:overlay-capture-input-p
           #:overlay-handle-key #:overlay-layout-bounds
           #:install-overlay #:remove-overlay
           #:frame-overlay #:frame-overlay-layout
           #:terminal-view #:view-decorations #:decoration #:make-decoration
           #:define-face #:compose-row #:scroll-by-columns
           #:bind-key #:dispatch-event #:redisplay
           #:register-command #:find-command #:command-names #:command-all-names
           #:invoke-registered-command #:invoke-command-descriptor
           #:resolve-binding-command #:command-available-p
           #:command-availability-reason #:view-modes #:major-mode
           #:view-minor-modes #:view-fill-column #:minor-mode-active-p
           #:register-minor-mode #:set-minor-mode #:transition-major-mode
           #:register-mode-command #:register-minor-mode-toggle
           #:prompt-string #:prompt-choice
           #:completion-at-point #:completion-at-point-provider
           #:completion-at-point-active-p #:dismiss-completion-at-point
           #:completion-context #:completion-context-p #:make-completion-context
           #:completion-context-token #:completion-context-start
           #:completion-context-end #:completion-context-candidates
           #:completion-context-title #:completion-context-subject
           #:completion-context-token-character-p
           #:local-buffer-word-provider #:local-buffer-word-completions
           #:view-command-table #:make-command-table #:make-major-mode-command-table
           #:frame-key-handler #:handle-key
           #:perform-edit
           #:editor-region-active-p #:deactivate-regions
           #:register-terminal-view-class #:make-view-for-path
           #:common-lisp-terminal-view #:syntax-decorations #:set-common-lisp-mode
           #:set-lisp-mode
           #:common-lisp-command-table #:*decoration-lines*
           #:find-file #:save-buffer #:save-buffer-as #:insert-file #:new-buffer
           #:switch-buffer #:kill-buffer #:request-file-exit
           #:prompt-find-file #:prompt-save-buffer-as #:prompt-insert-file
           #:prompt-switch-buffer #:prompt-kill-buffer
           #:view-filepath #:view-file-directory #:view-modified-p
           #:view-buffer-name #:view-display-name #:resolve-file-pathname
           #:buffer-file-contents #:read-file-string #:write-file-string
           #:make-buffer-from-file #:write-buffer-to-file))
