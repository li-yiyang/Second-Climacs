;;;; packages.lisp --- Terminal frontend for Second Climacs.

(defpackage #:second-climacs-term-base
  (:use #:common-lisp)
  (:local-nicknames (#:core #:second-climacs-base)
                    (#:edit #:text.editing)
                    (#:c    #:text.editor-buffer))
  (:export #:climacs
           #:frame #:current-window #:window #:attach-view #:detach-view
           #:logical-line #:physical-line #:project-line #:hit-test
           #:bind-key #:dispatch-event #:redisplay))
