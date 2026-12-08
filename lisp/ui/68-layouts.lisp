;;;; 68-layouts.lisp -- saved window layouts, after Genera's "Edit Screen" / saved screen layouts.
;;;;
;;;; A layout is the arrangement of the windows on the screen: where each window is, how big, which is in front, and
;;;; the tiling mode.  :Save Layout NAME remembers the present arrangement; :Restore Layout NAME puts the windows that
;;;; are open now back where that arrangement had them (windows are matched by kind and title; a window the layout
;;;; names that is not open is reported, not created; windows the layout does not name are left alone).
;;;; :Layouts lists them and :Forget Layout NAME removes one.  Layouts are kept in layouts.lisp beside the settings
;;;; file, so they survive from one session to the next.

(in-package :cl)

(defvar *window-layouts* nil "Saved window layouts: an alist (name . layout) where a layout is (:tile mode :windows entries).")
(defvar *window-layouts-loaded* nil)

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
        (let ((data (ignore-errors (with-open-file (s path) (read s nil nil)))))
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
         (let ((*print-pretty* nil)) (prin1 *window-layouts* o) (terpri o)))
       t))))

(defun window-layout-capture (&optional (wm *wm*))
  "The present arrangement of WM's windows, back to front: (:tile mode :windows ((class title x y w h) ...))."
  (list :tile (wm-layout wm)
        :windows (mapcar (lambda (w) (list (type-of w) (window-title w) (window-x w) (window-y w) (window-w w) (window-h w)))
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

(defun restore-window-layout (name &optional (wm *wm*))
  "Move and resize the open windows to the layout NAME.  Two values: how many windows were placed, and a list of
(class title) for windows the layout names that are not open."
  (%load-window-layouts)
  (let ((layout (cdr (assoc name *window-layouts* :test #'string=))) (used nil) (missing nil) (placed 0))
    (unless layout (error "There is no layout named ~A  (:layouts lists them)" name))
    (dolist (e (getf layout :windows))
      (destructuring-bind (class title x y w h) e
        (let ((win (or (find-if (lambda (c) (and (not (member c used)) (eq (type-of c) class) (equal (window-title c) title))) (wm-windows wm))
                       (find-if (lambda (c) (and (not (member c used)) (eq (type-of c) class))) (wm-windows wm)))))
          (if (null win)
              (setq missing (cons (list class title) missing))
              (progn (setq used (cons win used) placed (+ placed 1))
                     (setf (window-zoom win) nil (window-x win) x (window-y win) y (window-w win) w (window-h win) h)
                     (wm-fit wm win)
                     (wm-raise wm win))))))        ; back to front, so the saved stacking order is rebuilt
    (setf (wm-layout wm) (or (getf layout :tile) :overlap) (wm-dirty wm) t)
    (values placed (nreverse missing))))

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
      (multiple-value-bind (placed missing) (restore-window-layout name)
        (format t "~&Layout ~A: ~D window~:P placed~@[; not open: ~{~(~A~)~^, ~}~]~%" name placed (mapcar #'car missing)))))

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
