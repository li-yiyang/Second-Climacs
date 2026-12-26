;;;; interaction.lisp --- Search, editing sites and viewport commands.

(in-package #:second-climacs-term-base)

(defun source-position (cursor)
  (cons (c:line-number cursor) (c:index cursor)))

(defun move-primary (frame position)
  (let ((point (current-cursor frame)))
    (edit:move-cursor-to-line point (car position) (cdr position))
    (setf (edit:preferred-column (edit:site (c:buffer point))) (cdr position)
          (window-follow-p (current-window frame)) t)))

(defun site-command (frame action)
  (let ((buffer (c:buffer (current-cursor frame))))
    (ecase action
      (:add
       (let* ((last (or (first (edit:other-sites buffer)) (edit:site buffer)))
              (number (1+ (c:line-number (edit:point last)))))
         (when (find number (edit:sites buffer)
                     :key (lambda (site) (c:line-number (edit:point site))))
           (setf (frame-message frame) "Next line already has a cursor")
           (return-from site-command :redraw))
         (edit:push-site-relative buffer edit:line :forward)))
      (:pop (edit:pop-site buffer))
      (:rotate (edit:rotate-sites buffer :forward))
      (:clear (edit:remove-other-sites buffer)))
    (setf (window-follow-p (current-window frame)) t
          (frame-message frame) (format nil "~D cursor~:P" (edit:site-count buffer)))
    :redraw))

(loop :for (key name action summary) :in
        '((#\+ "add-cursor" :add "Add another cursor on the next line")
          (#\- "pop-cursor" :pop "Remove the most recently added cursor")
          (#\= "rotate-cursors" :rotate "Rotate the active editing site")
          (#\_ "remove-other-cursors" :clear "Remove all but the primary cursor"))
      :do (let ((operation action))
            (register-command name
                              (lambda (frame) (site-command frame operation))
                              nil
                              :category :cursor
                              :mutation-policy :none
                              :summary summary)
            (bind-key *global-table* (list (list :meta key)) name)))

(defun recenter (frame)
  (let* ((window (current-window frame))
         (line (c:line-number (current-cursor frame)))
         (height (length (window-lines window))))
    (setf (window-pending-viewport window)
          (make-viewport-request (cons (max 0 (- line (floor height 2))) 0)
                                 (window-left window) t)))
  :redraw)

(defun scroll-page (frame direction)
  "Keep point at the same screen row where possible. Only move a single site."
  (let* ((window (current-window frame))
         (point (current-cursor frame))
         (buffer (c:buffer point))
         (step (* direction (max 1 (1- (length (window-lines window)))))))
    (cond ((> (edit:site-count buffer) 1)
           (setf (frame-message frame) "Rotate cursors or remove other cursors first"))
          (t
           (let* ((number (max 0 (min (1- (c:line-count buffer))
                                      (+ (c:line-number point) step))))
                  (index (min (c:index point) (c:item-count (c:find-line buffer number)))))
             (move-primary frame (cons number index))
             (scroll-by-rows window step)
             (setf (viewport-request-follow-p (window-pending-viewport window)) t))))
    :redraw))

(register-command "recenter" #'recenter nil
                  :category :viewport
                  :mutation-policy :none
                  :summary "Redraw the view with point near the center")
(register-command "scroll-up" (lambda (frame) (scroll-page frame 1)) nil
                  :category :viewport
                  :mutation-policy :none
                  :summary "Scroll the view down one page")
(register-command "scroll-down" (lambda (frame) (scroll-page frame -1)) nil
                  :category :viewport
                  :mutation-policy :none
                  :summary "Scroll the view up one page")
(register-command "page-down" (lambda (frame) (scroll-page frame 1)) nil
                  :visibility :key-only
                  :category :viewport
                  :mutation-policy :none
                  :summary "Scroll one page downward")
(register-command "page-up" (lambda (frame) (scroll-page frame -1)) nil
                  :visibility :key-only
                  :category :viewport
                  :mutation-policy :none
                  :summary "Scroll one page upward")
(bind-key *global-table* '((:control #\l)) "recenter")
(bind-key *global-table* '(:page-down) "page-down")
(bind-key *global-table* '(:page-up) "page-up")
(bind-key *global-table* '((:control #\v)) "page-down")
(bind-key *global-table* '((:meta #\v)) "page-up")

;;; Keep literal search directional without materializing two attached cursors
;;; per match. Search visits lines up to the next hit; highlighting only needs
;;; the clipped viewport. Positions are stable while the modal handler owns input.
(defstruct isearch origin anchor backward-p case-p (query "") match)

(defun find-literal (buffer state)
  (let* ((query (isearch-query state))
         (anchor (isearch-anchor state))
         (backward (isearch-backward-p state))
         (step (if backward -1 1))
         (count (c:line-count buffer)))
    (unless (zerop (length query))
      (loop :for n = (car anchor) :then (+ n step)
            :while (<= 0 n (1- count))
            :for text = (coerce (c:items (c:find-line buffer n)) 'string)
            :for bound = (when (= n (car anchor)) (cdr anchor))
            :for index = (search query text :from-end backward
                                 :test (if (isearch-case-p state) #'char= #'char-equal)
                                 :start2 (if (and bound (not backward)) bound 0)
                                 :end2 (when backward bound))
            :when index :return (cons n index)))))

(defun match-end (start state)
  (cons (car start) (+ (cdr start) (length (isearch-query state)))))

(defun update-isearch (frame state &optional repeat)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (backward (isearch-backward-p state))
         (query (isearch-query state))
         (empty (zerop (length query)))
         (wrapped nil))
    (when repeat
      (setf (isearch-anchor state) (source-position point)))
    (let ((hit (find-literal buffer state)))
      (when (and repeat (not hit) (not empty))
        (let ((last (1- (c:line-count buffer))))
          (setf (isearch-anchor state)
                (if backward (cons last (c:item-count (c:find-line buffer last))) '(0 . 0))
                hit (find-literal buffer state)
                wrapped hit)))
      (setf (isearch-match state) hit
            (frame-message frame)
            (format nil "~A~A~A: ~A"
                    (cond (wrapped "Wrapped ") ((or empty hit) "") (t "No match - "))
                    (if backward "I-search backward" "I-search")
                    (if (isearch-case-p state) " [case]" "") query))
      (cond (hit (move-primary frame (if backward hit (match-end hit state))))
            (empty (move-primary frame (isearch-origin state)))))
    :redraw))

(defun map-line-matches (state text function &optional (start 0) end)
  (let ((query (isearch-query state))
        (test (if (isearch-case-p state) #'char= #'char-equal)))
    (when (plusp (length query))
      (loop :for index = (search query text :start2 start :end2 end :test test)
            :while index :do (funcall function index) (setf start (1+ index))))))

(defun matches-to-sites (frame state)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (primary (match-end (isearch-match state) state)))
    (move-primary frame primary)
    (loop :for n :below (c:line-count buffer)
          :for line = (c:find-line buffer n)
          :do (map-line-matches
               state (coerce (c:items line) 'string)
               (lambda (index)
                 (let ((end (match-end (cons n index) state)))
                   (unless (equal end primary)
                     (edit:push-site-at buffer line (cdr end)))))))
    (setf (frame-message frame) (format nil "~D cursor~:P" (edit:site-count buffer)))))

(defun isearch-key (frame key)
  (let* ((site (edit:site (c:buffer (current-cursor frame))))
         (state (edit:data 'isearch site))
         (query (isearch-query state)))
    (flet ((finish ()
             (setf (frame-key-handler frame) nil (edit:data 'isearch site) nil
                   (frame-message frame) "")
             :redraw))
      (cond ((member key '(:escape (:control #\g) (:control #\c)) :test #'equal)
             (move-primary frame (isearch-origin state))
             (finish) (setf (frame-message frame) "Quit") :redraw)
            ((eq key :return) (finish))
            ((equal key '(:meta #\a))
             (if (isearch-match state)
                 (progn (finish) (matches-to-sites frame state))
                 (setf (frame-message frame) "No match"))
             :redraw)
            ((member key '((:control #\s) (:control #\r)) :test #'equal)
             (setf (isearch-backward-p state) (char= (second key) #\r))
             (update-isearch frame state t))
            ((member key '((:meta #\m) (:meta #\i)) :test #'equal)
             (setf (isearch-case-p state) (char= (second key) #\m))
             (update-isearch frame state))
            ((eq key :backspace)
             (setf (isearch-query state) (subseq query 0 (max 0 (1- (length query)))))
             (when (zerop (length (isearch-query state)))
               (setf (isearch-anchor state) (isearch-origin state)))
             (update-isearch frame state))
            ((or (eq key :tab) (and (characterp key) (graphic-char-p key)))
             (setf (isearch-query state)
                   (concatenate 'string query (string (if (eq key :tab) #\Tab key))))
             (update-isearch frame state))
            (t (finish) (handle-key frame key))))))

(defun start-search (frame backward &optional query)
  (let* ((point (current-cursor frame))
         (buffer (c:buffer point))
         (origin (source-position point))
         (state (make-isearch :origin origin :anchor origin :backward-p backward
                              :query (or query ""))))
    (cond ((edit:other-sites buffer)
           (setf (frame-message frame) "Remove other cursors before searching"))
          (query
           (let ((hit (find-literal buffer state)))
             (if hit
                 (progn (move-primary frame (if backward hit (match-end hit state)))
                        (setf (frame-message frame) "Match"))
                 (setf (frame-message frame) "No match"))))
          (t (setf (edit:data 'isearch (edit:site buffer)) state
                   (frame-key-handler frame) #'isearch-key)
             (update-isearch frame state)))
    :redraw))

(register-command "search-forward" (lambda (frame query) (start-search frame nil query))
                  '("Search: ")
                  :category :search
                  :mutation-policy :none
                  :summary "Search forward for literal text")
(register-command "search-backward" (lambda (frame query) (start-search frame t query))
                  '("Search backward: ")
                  :category :search
                  :mutation-policy :none
                  :summary "Search backward for literal text")
(register-command "isearch-forward" (lambda (frame) (start-search frame nil))
                  nil
                  :category :search
                  :mutation-policy :none
                  :summary "Start incremental literal search forward")
(register-command "isearch-backward" (lambda (frame) (start-search frame t))
                  nil
                  :category :search
                  :mutation-policy :none
                  :summary "Start incremental literal search backward")
(bind-key *global-table* '((:control #\s)) "isearch-forward")
(bind-key *global-table* '((:control #\r)) "isearch-backward")

(defmethod editor-decorations ((view terminal-view) lines)
  (let* ((primary (core:site view))
         (state (edit:data 'isearch primary))
         (ranges nil))
    (labels ((add (start end face priority)
               (push (make-decoration :start start :end end :face face :priority priority)
                     ranges))
             (marker (cursor face priority)
               (let ((at (source-position cursor)))
                 (add at (cons (car at) (1+ (cdr at))) face priority)))
             (decorate-site (site)
               (let ((point (edit:point site)) (mark (edit:mark site)))
                 (when mark
                   (if (edit:mark-active-p site)
                       (let ((a (source-position mark)) (b (source-position point)))
                         (when (visual-position< b a) (rotatef a b))
                         (add a b :region 100)
                         (marker mark :active-mark 300))
                       (marker mark :mark 300)))
                 (unless (eq site primary) (marker point :secondary-cursor 400)))))
      (edit:map-sites #'decorate-site (c:buffer (edit:point primary)))
      (when state
        (loop :with size = (length (isearch-query state))
              :for row :in lines :for cells = (physical-line-cells row)
              :for line = (physical-line-logical-line row)
              :for text = (logical-line-content line)
              :when (plusp (length cells))
                :do (map-line-matches
                     state text
                     (lambda (index)
                       (let ((start (cons (logical-line-source line) index)))
                         (if (equal start (isearch-match state))
                             (add start (match-end start state) :search 210)
                             (add start (match-end start state) :other-match 200))))
                     (max 0 (- (display-cell-start (svref cells 0)) size))
                     (min (length text)
                          (+ size (display-cell-end (svref cells (1- (length cells)))))))))
      ranges)))
