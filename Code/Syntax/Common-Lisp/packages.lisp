(cl:defpackage #:second-climacs-syntax-common-lisp
  (:use
   #:common-lisp)

  (:import-from #:second-climacs-base #:buffer-analyzer)

  (:shadow
   #:package-name #:symbol-name)

  (:local-nicknames
   (#:b        #:text.editor-buffer)
   (#:edit     #:text.editing)
   (#:edit.exp #:text.editing.expression)
   (#:ip       #:incrementalist)

   (#:base     #:second-climacs-base))

  (:export
   #:line-length
   #:item
   #:common-lisp-view
   #:set-common-lisp-mode
   #:view

   #:eject-forward
   #:no-buffer-analyzer
   #:buffer-analyzer

   #:indent-line

   #:not-in-paragraph-context
   #:fill-paragraph

   #:print-wad-tree
   #:first-top-level-wad))
