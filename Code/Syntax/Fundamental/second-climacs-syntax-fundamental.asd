(defsystem "second-climacs-syntax-fundamental"
  :depends-on ("text.editor-buffer"
               "second-climacs-base")
  :serial t
  :components ((:file "packages")
               (:file "analyzer")
               (:file "view")))
