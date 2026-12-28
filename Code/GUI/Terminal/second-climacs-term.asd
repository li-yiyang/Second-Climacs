(defsystem "second-climacs-term/core"
  :description "Terminal editor with Fundamental mode, without syntax dependencies."
  :depends-on ("second-climacs-base"
               "second-climacs-command"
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
     (:file "widgets")
     #+(and sbcl unix) (:file "sbcl-impl")
     #+miser           (:file "miser-impl")))
   (:module "base"
    :pathname "Base/"
    :components
    ((:file "packages")
     (:file "view")
     (:file "line")
     (:file "decorations")
     (:file "prompts")
     (:file "widgets")
     (:file "redisplay")
     (:file "undo")
     (:file "commands")
     (:file "completion")
     (:file "modes")
     (:file "interaction")
     (:file "editing")
     (:file "files")
     (:file "discovery")
     (:file "minibuffer")
     (:file "results")
     (:file "result-commands")
     (:file "mode-commands")
     (:file "minor-modes")
     (:file "help-commands")))
   (:file "gui")))

(defsystem "second-climacs-term"
  :description "Terminal editor with incremental Common Lisp mode."
  :depends-on ("second-climacs-term/core" "second-climacs-syntax-common-lisp")
  :serial t
  :components ((:file "Base/syntax")
               (:file "Base/lisp-tools")
               (:file "Base/lisp-commands")))
