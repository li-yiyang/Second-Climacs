(defsystem "second-climacs-base"
  :depends-on ("text.editor-buffer"

               "text.editing")
  :serial t
  :components ((:file "packages")
               (:file "buffer")
               (:file "standard-buffer")
               (:file "undo-state")
               (:file "standard-undo-state")
               (:file "analyzer")
               (:file "null-analyzer")
               (:file "view")
               (:file "view-class")
               (:file "view-name")
               (:file "window")
               (:file "application")
               (:file "conditions")))
