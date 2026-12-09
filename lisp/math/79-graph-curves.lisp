;;;; 79-graph-curves.lisp -- graphs of several curves at once (what Plot and ListPlot of the Wolfram reader draw).
;;;;
;;;;   (graph-curves (list (cons xs1 ys1) (cons xs2 ys2)) :names '("sin" "cos") :yrange '(-1 1) :title "Waves")
;;;;
;;;; Each curve is a pair of sequences of the same length: the x and the y values.  The curves share axes, are drawn in the colours of
;;;; *GRAPH-COLORS* in turn, and are joined by lines (or drawn as points with :JOINED NIL).  A value that is not a finite real number
;;;; (NIL, infinity, a complex number) leaves a gap, and so does one outside :YRANGE or :XRANGE: the line is broken there, as Plot
;;;; does when a curve leaves the picture.  With :NAMES a legend to the right says which curve is which.

(in-package :cl)

(defun %curve-finite-p (v) (and (realp v) (= v v) (< (abs v) 1d300)))

(defun %curves-points (curve)
  "The points of CURVE, a pair of sequences, as a list of (x . y) with y NIL where the value is not a finite real number."
  (let ((xs (%seq->list (car curve))) (ys (%seq->list (cdr curve))))
    (unless (= (length xs) (length ys)) (error "GRAPH-CURVES: a curve needs as many y values as x values (~D and ~D)" (length xs) (length ys)))
    (loop for x in xs for y in ys collect (cons x (and (%curve-finite-p x) (%curve-finite-p y) y)))))

(defun %curves-runs (points xmin xmax ymin ymax)
  "The runs of consecutive POINTS that lie inside the ranges: a list of lists of (x . y)."
  (let ((runs nil) (cur nil))
    (dolist (p points)
      (if (and (cdr p) (<= xmin (car p) xmax) (<= ymin (cdr p) ymax))
          (setq cur (cons p cur))
          (when cur (setq runs (cons (nreverse cur) runs) cur nil))))
    (when cur (setq runs (cons (nreverse cur) runs)))
    (nreverse runs)))

(defun graph-curves (curves &key names (width 60) (height 16) title xlabel ylabel xrange yrange (joined t) (colors *graph-colors*) (thickness 2))
  "A graph of CURVES, a list of (xs . ys) pairs of sequences, on shared axes: lines through the points (points only with :JOINED NIL), in the
colours of COLORS in turn.  :XRANGE and :YRANGE, each a list (low high), fix what the axes cover (default: the data); points outside are left
out and a line is broken there.  NAMES, a list of strings, adds a legend.  Values that are not finite real numbers leave gaps.  Where the terminal
cannot show pictures the graph prints as a text plot of all the curves."
  (let* ((all (mapcar #'%curves-points curves))
         (good (remove-if-not #'cdr (apply #'append all))))
    (when (null good) (error "GRAPH-CURVES: there is nothing to draw: no curve has a finite point"))
    (flet ((span (lo hi) (if (= lo hi) (values (- lo 1) (+ hi 1)) (values lo hi))))
      (multiple-value-bind (xmin xmax) (if xrange (span (first xrange) (second xrange))
                                           (span (reduce #'min (mapcar #'car good)) (reduce #'max (mapcar #'car good))))
        (multiple-value-bind (ymin ymax) (if yrange (span (first yrange) (second yrange))
                                             (span (reduce #'min (mapcar #'cdr good)) (reduce #'max (mapcar #'cdr good))))
          (let* ((legend (and names (loop for n in names for i from 0 collect (cons n (nth (mod i (length colors)) colors)))))
                 (runs (mapcar (lambda (pts) (%curves-runs pts xmin xmax ymin ymax)) all)))
            (multiple-value-bind (img box tcols trows) (%graph-canvas width height title xlabel ylabel xmin xmax ymin ymax :legend legend)
              (%graph-frame img box)
              (let ((map (%graph-mapper box xmin xmax ymin ymax)) (r (max 2 (/ (min *cell-pixel-width* *cell-pixel-height*) 3.5))))
                (loop for curve-runs in runs for i from 0
                      do (let ((color (nth (mod i (length colors)) colors)))
                           (dolist (run curve-runs)
                             (let ((px (mapcar (lambda (p) (multiple-value-bind (a b) (funcall map (car p) (cdr p)) (cons a b))) run)))
                               (if (and joined (cdr px))
                                   (image-polyline img px color thickness)
                                   (dolist (q px) (image-disc img (car q) (cdr q) (if joined (max 2 (/ r 1.4)) r) color))))))))
              (%make-graph :kind :curves :title title :image img :cols tcols :rows trows :pcols width :prows height
                           :xmin xmin :xmax xmax :ymin ymin :ymax ymax :xlabel xlabel :ylabel ylabel
                           :text (%curves-text runs xmin xmax ymin ymax width height title xlabel ylabel names joined)))))))))

(defun %curves-text (runs xmin xmax ymin ymax width height title xlabel ylabel names joined)
  "The text plot of all the curves (their RUNS of points) on one braille canvas, with the names, if any, below."
  (let ((c (make-canvas width height)))
    (flet ((cx (x) (round (* (/ (- x xmin) (- xmax xmin)) (- (canvas-width c) 1))))
           (cy (y) (- (canvas-height c) 1 (round (* (/ (- y ymin) (- ymax ymin)) (- (canvas-height c) 1))))))
      (dolist (curve-runs runs)
        (dolist (run curve-runs)
          (let ((px nil) (py nil))
            (dolist (p run)
              (let ((a (cx (car p))) (b (cy (cdr p))))
                (if (and joined px) (canvas-line c px py a b) (canvas-set c a b))
                (setq px a py b)))))))
    (let ((plot (%frame-plot-fixed (canvas-rows-strings c) width ymin ymax xmin xmax title xlabel ylabel)))
      (if names (format nil "~A~%~{~A~^   ~}" plot (loop for n in names for i from 1 collect (format nil "~D: ~A" i n))) plot))))
