(cl:defpackage #:second-climacs-command
  (:use
   #:common-lisp)

  (:export
   #:command
   #:command-p
   #:command-name
   #:command-function
   #:command-prompts
   #:make-command
   #:register-command
   #:unregister-command
   #:find-command
   #:command-names
   #:invocation
   #:pass-numeric-argument-as-argument
   #:repeat-according-to-numeric-argument
   #:pass-gesture-as-argument
   #:invoke-command
   #:invoke))
