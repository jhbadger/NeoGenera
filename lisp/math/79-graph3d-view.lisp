;;;; 79-graph3d-view.lisp -- looking at 3-D graphs from every side: the graph viewer window and ROTATE-GRAPH.
;;;;
;;;; A 3-D graph (graph-function3d, graph-surface, graph-scatter3d, graph-line3d, graph-pca3d) is one picture, but it
;;;; remembers how to draw the same scene turned a different way.  Click it in the Listener or in a notebook, or run
;;;; (view-graph g), to open it in a Graph window and turn it:
;;;;
;;;;     arrows            left/right turn it about the z axis, up/down about the x axis
;;;;     x X  y Y  z Z     turn about that axis by the step, one way or the other
;;;;     mouse drag        drag across the picture: sideways turns about z, up and down about x
;;;;     + -               a larger or smaller step (5 degrees to 45; 10 to begin with)
;;;;     r                 back to the rotation the graph came with           q   close
;;;;
;;;; The window names the rotation it shows, as the keywords to give the graph function to draw that view again.  Any other
;;;; graph opens in the window too, as a plain, larger picture.  ROTATE-GRAPH returns a 3-D graph drawn at a given rotation.

(in-package :cl)

(defun graph-rotatable-p (g)
  "True if the graph G is a 3-D graph that can be drawn from another side."
  (and (graph-p g) (functionp (graph-redraw g)) t))

(defun graph-rotation (g)
  "The rotation (rx ry rz), in degrees about the x, y and z axes, G was drawn with, or NIL for a graph that is not 3-D."
  (and (graph-rotatable-p g) (copy-list (graph-rotate g))))

(defun rotate-graph (g &optional (rx 0) (ry 0) (rz 0))
  "The 3-D graph G drawn again with the rotation RX, RY, RZ (degrees about the x, y and z axes, applied in that order, as the
:ROTATE-X, :ROTATE-Y and :ROTATE-Z keywords of the graph functions do) in place of the one it has."
  (unless (graph-rotatable-p g) (error "ROTATE-GRAPH: ~S is not a 3-D graph" g))
  (dolist (r (list rx ry rz)) (unless (realp r) (error "ROTATE-GRAPH: a rotation is a number of degrees, not ~S" r)))
  (funcall (graph-redraw g) (list (float rx) (float ry) (float rz))))

;;; ---- the window -----------------------------------------------------------------------------------------------

(defclass graph-window (window)
  ((graph :initarg :graph :accessor gw-graph)
   (home :initarg :home :accessor gw-home)                  ; the rotation the graph came with
   (step :initform 10.0 :accessor gw-step)
   (drag :initform nil :accessor gw-drag)                   ; (x y) of the last mouse position of a drag
   (message :initform nil :accessor gw-message)
   (display :initform nil :accessor gw-display)             ; the window's own image: each view is drawn into it, so the terminal updates it in place
   (target :initform nil :accessor gw-target)               ; the rotation asked for; the graph shown can lag behind it while a drag is coalesced
   (rendered-at :initform 0 :accessor gw-rendered-at)))     ; real time (ms) the last view was finished

(defparameter *graph-window-min-interval* 60
  "The least time, in milliseconds, between two views drawn while the mouse drags a graph; the others are skipped, and the last
position is always drawn when the button goes up.")

(defun %gw-ms () (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun %gw-rotation-text (w)
  (let ((r (and (graph-rotatable-p (gw-graph w)) (gw-target w))))
    (if r (format nil ":rotate-x ~D :rotate-y ~D :rotate-z ~D" (round (first r)) (round (second r)) (round (third r))) "")))

(defun %gw-install (w new)
  "Show NEW, a graph just drawn, in graph window W.  Its picture goes into the window's own image, the same object each time, and the
terminal is told that image changed (IMAGE-CHANGED): it updates the pixels where they are, instead of dropping one picture and placing
another, which flickers.  The first view made here becomes that image; the graph the window was opened on keeps its own."
  (let ((disp (gw-display w)) (img (graph-image new)))
    (cond ((and disp (= (image-width disp) (image-width img)) (= (image-height disp) (image-height img)))
           (replace (image-pixels disp) (image-pixels img))
           (setf (graph-image new) disp)
           (image-changed disp))
          (t (when disp (forget-image disp))
             (setf (gw-display w) img)))
    (setf (gw-graph w) new)))

(defun gw-render (w)
  "Draw graph window W's graph at the rotation asked for (its target), if that is not the view it shows."
  (let ((g (gw-graph w)) (r (gw-target w)))
    (when (and (graph-rotatable-p g) r (not (equal r (graph-rotation g))))
      (handler-case (progn (%gw-install w (rotate-graph g (first r) (second r) (third r))) (setf (gw-message w) nil))
        (error (e) (setf (gw-message w) (princ-to-string e) (gw-target w) (graph-rotation g)))))
    (setf (gw-rendered-at w) (%gw-ms))
    (%gw-set-dirty w)
    t))

(defun gw-turn (w dx dy dz &optional (now t))
  "Turn the graph shown in graph window W by DX, DY and DZ degrees about the x, y and z axes.  With NOW the new view is drawn at once;
without it (the mouse dragging) only when at least *GRAPH-WINDOW-MIN-INTERVAL* ms have passed since the last one, so a slow terminal
is not left behind a queue of views nobody will see."
  (let ((g (gw-graph w)))
    (if (not (graph-rotatable-p g))
        (setf (gw-message w) "This graph is not 3-D: it cannot be turned")
        (let ((r (gw-target w)))
          (setf (gw-target w) (list (mod (+ (first r) dx) 360.0) (mod (+ (second r) dy) 360.0) (mod (+ (third r) dz) 360.0)))
          (when (or now (>= (- (%gw-ms) (gw-rendered-at w)) *graph-window-min-interval*)) (gw-render w))))
    (%gw-set-dirty w)
    t))

(defun %gw-set-dirty (w) (when (window-wm w) (setf (wm-dirty (window-wm w)) t)))

(defmethod window-draw-content ((w graph-window) screen ix iy iw ih focused)
  (declare (ignore focused))
  (let* ((g (gw-graph w)) (fg (tc :fg)) (bg (tc :bg)) (dim (tc :dim)) (rows (max 1 (- ih 1))))
    (screen-fill screen iy ix ih iw 32 fg bg 0)
    (if (and (eq *graphics* :kitty) (graph-image g))
        (draw-image-cells screen iy ix (graph-image g) (min iw (graph-cols g)) (min rows (graph-rows g)))
        (let ((r 0))
          (dolist (line (split-lines (graph-text g)))
            (when (< r rows)
              (screen-draw-string screen (+ iy r) ix line fg bg 0 0 (utf8-prefix-end line 0 iw)))
            (setq r (+ r 1)))))
    (let ((status (or (gw-message w)
                      (if (graph-rotatable-p g)
                          (format nil "~A   (arrows turn, drag, +/- step ~D, r reset, q close)" (%gw-rotation-text w) (round (gw-step w)))
                          "Not a 3-D graph.   q closes"))))
      (screen-draw-string screen (+ iy ih -1) ix status dim bg 0 0 (utf8-prefix-end status 0 iw)))))

(defmethod window-key ((w graph-window) key)
  (let* ((c (key-code key)) (m (key-mods key)) (plain (zerop (logand m (logior +ctrl+ +meta+)))) (s (gw-step w)))
    (setf (gw-message w) nil)
    (flet ((turn (dx dy dz) (gw-turn w dx dy dz) (%gw-set-dirty w) t))
      (cond ((eq c :left) (turn 0 0 (- s)))
            ((eq c :right) (turn 0 0 s))
            ((eq c :up) (turn s 0 0))
            ((eq c :down) (turn (- s) 0 0))
            ((and plain (eql c 120)) (turn s 0 0)) ((and plain (eql c 88)) (turn (- s) 0 0))
            ((and plain (eql c 121)) (turn 0 s 0)) ((and plain (eql c 89)) (turn 0 (- s) 0))
            ((and plain (eql c 122)) (turn 0 0 s)) ((and plain (eql c 90)) (turn 0 0 (- s)))
            ((and plain (member c '(43 61))) (setf (gw-step w) (min 45.0 (* 2 s))) (%gw-set-dirty w) t)
            ((and plain (member c '(45 95))) (setf (gw-step w) (max 5.0 (/ s 2))) (%gw-set-dirty w) t)
            ((and plain (eql c 114))
             (when (graph-rotatable-p (gw-graph w)) (setf (gw-target w) (copy-list (gw-home w))) (gw-render w))
             (%gw-set-dirty w) t)
            ((and plain (eql c 113)) (wm-close-window (window-wm w) w) t)
            (t nil)))))

(defmethod window-mouse ((w graph-window) kind lx ly button mods)
  (declare (ignore mods))
  (when (eql button 0)
    (case kind
      (:press (setf (gw-drag w) (list lx ly)))
      (:drag (let ((d (gw-drag w)))
               (when d
                 (let ((dx (- lx (first d))) (dy (- ly (second d))))
                   (when (or (/= dx 0) (/= dy 0))
                     (setf (gw-drag w) (list lx ly))
                     (gw-turn w (* 4.0 dy) 0 (* 4.0 dx) nil)    ; across the picture: about z; up and down: about x; views are coalesced
                     (%gw-set-dirty w))))))
      (:release (setf (gw-drag w) nil) (gw-render w))))
  t)

(defmethod window-close ((w graph-window))
  (when (gw-display w) (forget-image (gw-display w)) (setf (gw-display w) nil))
  t)

(defmethod window-hover-doc ((w graph-window) lx ly)
  (declare (ignore lx ly))
  (if (graph-rotatable-p (gw-graph w))
      "Drag to turn the graph   arrows: turn   x y z (shift: back)   + -: step   r: reset   q: close"
      "q: close"))

;;; ---- opening ----------------------------------------------------------------------------------------------------

(defun open-graph-window (wm g)
  "Open a Graph window on the graph G in the window manager WM."
  (let* ((cols (max 30 (graph-cols g))) (rows (max 6 (graph-rows g)))
         (win (make-instance 'graph-window :graph g :home (or (graph-rotation g) (list 0.0 0.0 0.0))
                             :title (if (graph-rotatable-p g)
                                        (format nil "Graph: ~A (3-D)" (or (graph-title g) (string-downcase (symbol-name (graph-kind g)))))
                                        (format nil "Graph: ~A" (or (graph-title g) (string-downcase (symbol-name (graph-kind g))))))
                             :x 2 :y 1 :w (min (+ cols 2) (wm-cols wm)) :h (min (+ rows 3) (wm-area-height wm)))))
    (setf (gw-target win) (graph-rotation g))
    (wm-add-window wm win)
    win))

(defun view-graph (g)
  "Show the graph G in a Graph window, where a 3-D graph can be turned with the arrow keys or the mouse; outside the window system
the graph is printed."
  (unless (graph-p g) (error "~S is not a graph" g))
  (if *wm* (open-graph-window *wm* g) (print g))
  (values))

(define-select-activity #\V "Graph viewer" (lambda (w) (typep w 'graph-window)) nil)

;; a graph shown anywhere as a presentation: a click opens it in a window (and a 3-D graph can then be turned)
(define-presentation-command (view-graph-window graph :documentation "View in a window (3-D graphs turn)" :default t) (g)
  (when *wm* (open-graph-window *wm* g)))
