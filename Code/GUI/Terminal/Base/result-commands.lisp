;;;; result-commands.lisp --- Commands for read-only result views.

(in-package #:second-climacs-term-base)

(defun result-next (frame)
  "Move to the next result row."
  (result-move frame 1))

(defun result-previous (frame)
  "Move to the previous result row."
  (result-move frame -1))

(register-command "result-next" #'result-next nil
                  :modes '(:results)
                  :category :results
                  :mutation-policy :none
                  :summary "Move to the next result")
(register-command "result-previous" #'result-previous nil
                  :modes '(:results)
                  :category :results
                  :mutation-policy :none
                  :summary "Move to the previous result")
(register-command "result-visit" #'result-visit nil
                  :modes '(:results)
                  :category :results
                  :mutation-policy :none
                  :summary "Visit the target of the selected result")
(register-command "result-refresh" #'result-refresh nil
                  :modes '(:results)
                  :category :results
                  :mutation-policy :none
                  :summary "Refresh results through the controlled producer")
(register-command "result-quit" #'result-quit nil
                  :modes '(:results)
                  :category :results
                  :mutation-policy :none
                  :summary "Return from results to the originating view")

(bind-key *results-table* '(#\n) "result-next")
(bind-key *results-table* '(#\p) "result-previous")
(bind-key *results-table* '(:return) "result-visit")
(bind-key *results-table* '(#\g) "result-refresh")
(bind-key *results-table* '(#\q) "result-quit")
