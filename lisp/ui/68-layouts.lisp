;;;; 68-layouts.lisp -- saved window layouts, after Genera's "Edit Screen" / saved screen layouts.
;;;;
;;;; A layout is the arrangement of the windows on the screen: where each window is, how big, which is in front, and
;;;; the tiling mode.  :Save Layout NAME remembers the present arrangement; :Restore Layout NAME puts the windows that
;;;; are open now back where that arrangement had them (windows are matched by kind and title; windows the layout does
;;;; not name are left alone).  A window the layout names that you have closed is opened again when the layout knows how:
;;;; each window is saved with a RECIPE, the little data it takes to make such a window again -- the files an editor
;;;; had, a notebook's file, a file browser's directory, the topic of a documentation window, Peek's mode, a game or demo,
;;;; a new Listener, Settings, Metering.  Windows that hold data only in memory (an Inspector, a graph) have no recipe and
;;;; are reported as missing.
;;;; :Layouts lists them and :Forget Layout NAME removes one.  Layouts are kept in layouts.lisp beside the settings
;;;; file, so they survive from one session to the next.

(in-package :cl)

(defvar *window-layouts* nil "Saved window layouts: an alist (name . layout) where a layout is (:tile mode :windows entries).")
(defvar *window-layouts-loaded* nil)

;;; ---- recipes: making a window again ---------------------------------------------------------------------------------------------

(defvar *window-recipes* nil
  "How to make windows again: a list of (class kind capture open), the latest first.  CAPTURE is a function of a window of CLASS (or a
subclass) giving the list of arguments to remember, or :NONE if this window cannot be made again; OPEN is a function of the window manager
and those arguments that makes the window.  The arguments must be data that can be written to a file: strings, numbers, keywords, symbols.")

(defun define-window-recipe (class kind capture open)
  "Teach layouts to make windows of CLASS again: see *WINDOW-RECIPES*.  KIND is a keyword naming the recipe in saved layouts."
  (setq *window-recipes* (cons (list class kind capture open) (remove kind *window-recipes* :key #'cadr)))
  kind)

(defun window-recipe (window)
  "The recipe (kind argument ...) for making a window like WINDOW again, or NIL if it cannot be."
  (dolist (e *window-recipes* nil)
    (when (typep window (first e))
      (let ((args (handler-case (funcall (third e) window) (error () :none))))
        (unless (eq args :none) (return (cons (second e) args)))))))

(defun window-from-recipe (wm recipe)
  "Make the window RECIPE (see WINDOW-RECIPE) describes in the window manager WM; NIL if it does not know the kind or cannot."
  (let ((e (and (consp recipe) (find (car recipe) *window-recipes* :key #'second))))
    (and e (handler-case (funcall (fourth e) wm (cdr recipe)) (error () nil)))))

(define-window-recipe 'listener-window :listener
  (lambda (w) (if (eq (class-name (class-of w)) 'listener-window) nil :none))           ; the plain Listener, not its subclasses
  (lambda (wm args)
    (declare (ignore args))
    (let* ((n (count-if (lambda (w) (eq (class-name (class-of w)) 'listener-window)) (wm-windows wm)))
           (lw (make-instance 'listener-window :title (if (zerop n) "Listener" (format nil "Listener ~D" (+ n 1)))
                                               :x (+ 2 (* 2 n)) :y (+ 1 n) :w (max 40 (- (wm-cols wm) 6)) :h (max 8 (- (wm-area-height wm) 4)))))
      (wm-add-window wm lw) lw)))

(define-window-recipe 'editor-window :editor
  (lambda (w)                                                                           ; the files of its buffers, the one in view last
    (let* ((files (remove nil (mapcar #'buffer-file (ed-buffers w)))) (cur (and (ed-buffer w) (buffer-file (ed-buffer w)))))
      (if cur (append (remove cur files :test #'equal) (list cur)) files)))
  (lambda (wm files)
    (let ((ed (make-editor-window wm)))
      (dolist (f files) (when (stringp f) (ignore-errors (ed-visit-file ed f))))
      ed)))

(define-window-recipe 'notebook-window :notebook
  (lambda (w) (if (stringp (nb-path w)) (list (nb-path w)) :none))
  (lambda (wm args) (open-notebook wm (first args))))

(define-window-recipe 'file-browser-window :files (lambda (w) (list (fb-dir w))) (lambda (wm args) (open-file-browser wm (first args))))

(define-window-recipe 'doc-window :doc
  (lambda (w) (let ((topic (rw-subject w))) (if (or (stringp topic) (and topic (symbolp topic))) (list topic (doc-window-viewer w)) :none)))
  (lambda (wm args) (open-doc-window wm (first args) (or (second args) *current-viewer*))))

(define-window-recipe 'peek-window :peek (lambda (w) (list (peek-mode w))) (lambda (wm args) (open-peek wm (or (first args) :processes))))
(define-window-recipe 'settings-window :settings (lambda (w) (declare (ignore w)) nil) (lambda (wm args) (declare (ignore args)) (open-settings-window wm)))
(define-window-recipe 'metering-window :metering (lambda (w) (declare (ignore w)) nil) (lambda (wm args) (declare (ignore args)) (open-metering wm)))

(define-window-recipe 'demo-window :demo
  (lambda (w) (let ((e (find (class-name (class-of w)) *demos* :key #'third))) (if e (list (first e)) :none)))
  (lambda (wm args) (open-demo wm (first args))))
(define-window-recipe 'game-window :game
  (lambda (w) (let ((e (find (class-name (class-of w)) *games* :key #'third))) (if e (list (first e)) :none)))
  (lambda (wm args) (open-game wm (first args))))

(defun window-layouts-path ()
  "The file layouts are kept in (beside the settings file), or NIL when there is no home directory."
  (let* ((sp (settings-path)) (slash (and sp (position #\/ sp :from-end t))))
    (and sp slash (%string-concat (subseq sp 0 slash) "/layouts.lisp"))))

(defun %layout-name-ok (name)
  (and (stringp name) (> (length name) 0) (< (length name) 60)
       (every (lambda (c) (or (alphanumericp c) (member c '(#\- #\_)))) name)))

(defun %load-window-layouts ()
  (unless *window-layouts-loaded*
    (setq *window-layouts-loaded* t)
    (let ((path (window-layouts-path)))
      (when (and path (probe-file path))
        (let ((data (ignore-errors (with-open-file (s path) (let ((*package* (find-package "COMMON-LISP"))) (read s nil nil))))))
          (when (listp data)
            (dolist (e data)
              (when (and (consp e) (stringp (car e)) (not (assoc (car e) *window-layouts* :test #'string=)))
                (setq *window-layouts* (append *window-layouts* (list e)))))))))))

(defun %save-window-layouts ()
  "Write the layouts to their file; true when written."
  (let ((path (window-layouts-path)))
    (when path
      (ignore-errors
       (ensure-directories-exist path)
       (with-open-file (o path :direction :output :if-exists :supersede)
         (let ((*print-pretty* nil) (*package* (find-package "COMMON-LISP"))) (prin1 *window-layouts* o) (terpri o)))
       t))))

(defun window-layout-capture (&optional (wm *wm*))
  "The present arrangement of WM's windows, back to front: (:tile mode :windows ((class title x y w h recipe) ...)), RECIPE being
how to make the window again (see WINDOW-RECIPE) or NIL."
  (list :tile (wm-layout wm)
        :windows (mapcar (lambda (w) (list (type-of w) (window-title w) (window-x w) (window-y w) (window-w w) (window-h w) (window-recipe w)))
                         (reverse (wm-windows wm)))))

(defun window-layouts ()
  "The names of the saved window layouts."
  (%load-window-layouts)
  (mapcar #'car *window-layouts*))

(defun save-window-layout (name &optional (wm *wm*))
  "Remember the present arrangement of the windows as the layout NAME (replacing one of that name).  Returns the layout."
  (unless (%layout-name-ok name) (error "A layout name uses letters, digits, - and _ (got ~S)" name))
  (unless wm (error "There is no window system to save a layout of"))
  (%load-window-layouts)
  (let ((layout (window-layout-capture wm)) (old (assoc name *window-layouts* :test #'string=)))
    (if old (setf (cdr old) layout) (setq *window-layouts* (append *window-layouts* (list (cons name layout)))))
    (%save-window-layouts)
    layout))

(defun forget-window-layout (name)
  "Remove the saved layout NAME; true if there was one."
  (%load-window-layouts)
  (when (assoc name *window-layouts* :test #'string=)
    (setq *window-layouts* (remove name *window-layouts* :key #'car :test #'string=))
    (%save-window-layouts)
    t))

(defun restore-window-layout (name &optional (wm *wm*) &key (reopen t))
  "Move and resize the windows to the layout NAME.  Windows are matched by kind and title, then by kind alone; one the layout names that is
not open is made again if the layout has a recipe for it (unless REOPEN is false).  Three values: how many windows were placed (the
reopened ones too), a list of (class title) for windows that are neither open nor could be made, and how many were reopened."
  (%load-window-layouts)
  (let* ((layout (cdr (assoc name *window-layouts* :test #'string=))) (entries (getf layout :windows))
         (found (make-list (length entries) :initial-element nil)) (used nil) (reopened 0) (missing nil) (placed 0))
    (unless layout (error "There is no layout named ~A  (:layouts lists them)" name))
    ;; first the windows that match in kind and title, then the others of the same kind, so that none is taken from its own entry
    (flet ((match-pass (title-too)
             (loop for e in entries for cell on found
                   do (unless (car cell)
                        (let ((win (find-if (lambda (c) (and (not (member c used)) (eq (type-of c) (first e)) (or (not title-too) (equal (window-title c) (second e)))))
                                            (wm-windows wm))))
                          (when win (setf (car cell) win) (setq used (cons win used))))))))
      (match-pass t)
      (match-pass nil))
    (loop for e in entries for cell on found
          do (destructuring-bind (class title x y w h &optional recipe) e
               (let ((win (car cell)))
                 (when (and (null win) reopen recipe)
                   (setq win (window-from-recipe wm recipe))
                   (when win
                     (setq reopened (+ reopened 1))
                     (when (eq class 'listener-window) (setf (window-title win) title))))
                 (if (null win)
                     (setq missing (cons (list class title) missing))
                     (progn (setq placed (+ placed 1))
                            (setf (window-zoom win) nil (window-x win) x (window-y win) y (window-w win) w (window-h win) h)
                            (wm-fit wm win)
                            (wm-raise wm win))))))        ; back to front, so the saved stacking order is rebuilt
    (setf (wm-layout wm) (or (getf layout :tile) :overlap) (wm-dirty wm) t)
    (values placed (nreverse missing) reopened)))

(define-command (save-layout :documentation "Remember the arrangement of the windows under a name: :save-layout NAME")
    ((name word :default ""))
  (if (string= name "")
      (format t "~&Give the layout a name: :save-layout NAME  (:layouts lists them)~%")
      (let ((layout (save-window-layout name)))
        (format t "~&Saved layout ~A: ~D window~:P~A~%" name (length (getf layout :windows))
                (if (window-layouts-path) "" "  (kept for this session only: HOME is not set)")))))

(define-command (restore-layout :documentation "Put the windows back as a saved layout had them: :restore-layout NAME")
    ((name word :default ""))
  (if (string= name "")
      (format t "~&Restore which layout?  ~{~A~^, ~}~%" (or (window-layouts) '("none saved: use :save-layout NAME")))
      (multiple-value-bind (placed missing reopened) (restore-window-layout name)
        (format t "~&Layout ~A: ~D window~:P placed~@[ (~D opened again)~]~@[; not open, and not known how to open: ~{~(~A~)~^, ~}~]~%"
                name placed (and (> reopened 0) reopened) (mapcar #'car missing)))))

(define-command (layouts :documentation "List the saved window layouts")
    ()
  (let ((names (window-layouts)))
    (if (null names)
        (format t "~&No saved layouts.  :save-layout NAME remembers the present arrangement of the windows.~%")
        (dolist (n names)
          (let ((l (cdr (assoc n *window-layouts* :test #'string=))))
            (format t "~&  ~A  (~D window~:P, ~(~A~))~%" n (length (getf l :windows)) (getf l :tile)))))))

(define-command (forget-layout :documentation "Remove a saved window layout: :forget-layout NAME")
    ((name word :default ""))
  (if (forget-window-layout name)
      (format t "~&Forgot layout ~A~%" name)
      (format t "~&No layout named ~A~%" name)))
