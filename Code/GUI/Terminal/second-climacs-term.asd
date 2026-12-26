(defsystem "second-climacs-term"
  :description "A terminal frontend for Second Climacs."
  :depends-on ("second-climacs-base"
               "text.editor-buffer"
               #+(and sbcl unix) "sb-posix"
               #+miser "miser-term")
  :serial t
  :components
  ((:module "term"
    :pathname "Term/"
    :serial t
    :components
    ((:file "term")
     #+(and sbcl unix) (:file "sbcl-impl")
     #+miser           (:file "miser-impl")))
   (:module "base"
    :pathname "Base/"
    :components
    ((:file "packages")
     (:file "view")
     (:file "line")
     (:file "decorations")
     (:file "redisplay")
     (:file "commands")))
   (:file "gui")))
