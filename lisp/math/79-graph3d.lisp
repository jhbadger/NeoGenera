;;;; 79-graph3d.lisp -- static three-dimensional graphs, drawn as images like the GRAPH-* plots of 75-graph.lisp.
;;;;
;;;; GRAPH-FUNCTION3D and GRAPH-SURFACE draw a surface z = f(x, y), GRAPH-SCATTER3D and GRAPH-LINE3D data points and curves, and GRAPH-PCA3D
;;;; the scores of the first three principal components.  Each returns a GRAPH, so it appears wherever the other graphs do (a picture on a terminal
;;;; that shows images, a text projection elsewhere, a saved notebook, HTML and PDF) and WRITE-PNG-FILE of its GRAPH-IMAGE saves it.
;;;;
;;;; The picture is a single fixed view (orthographic projection), not an interactive one.  The default camera looks from the front right and a little
;;;; above, with z pointing up (*GRAPH3D-DEFAULT-VIEW*); :ROTATE-X, :ROTATE-Y and :ROTATE-Z turn the data around the x, y and z axes, in degrees,
;;;; before that camera sees them (counter-clockwise looking from the positive end of the axis towards the origin, applied in the order x, y, z),
;;;; so (graph-scatter3d x y z :rotate-z 90) shows the plot as if the camera had moved a quarter turn round it.
;;;;
;;;; The scene is a box with a light panel and grid on each of the three faces behind the data (found from the view, so they follow any rotation), tick
;;;; values at the ends and the middle of one edge per axis, and axis names beside those edges.  Surfaces are painted from the far quads to the near ones,
;;;; shaded by how squarely each quad faces the camera; points are drawn far to near, nearer ones larger and stronger.

(in-package :cl)

(defparameter *graph3d-default-view* (list -40.0 25.0)
  "The default camera of the 3-D graphs: azimuth and elevation in degrees. The azimuth turns the camera round the z axis (negative: from the front right), the elevation raises it above the xy plane.")

;;; ---- projection ---------------------------------------------------------------------------------------------------------

(defun %g3-rad (deg) (* deg (/ 3.141592653589793 180.0)))

(defun %g3-mat* (a b)
  (loop for i from 0 below 3
        collect (loop for j from 0 below 3
                      collect (let ((s 0)) (dotimes (k 3 s) (setq s (+ s (* (nth k (nth i a)) (nth j (nth k b))))))))))

(defun %g3-rotation (rx ry rz)
  "The 3 x 3 rotation matrix (rows as lists) that turns by RX degrees about x, then RY about y, then RZ about z."
  (let* ((a (%g3-rad rx)) (b (%g3-rad ry)) (c (%g3-rad rz))
         (mx (list (list 1 0 0) (list 0 (cos a) (- (sin a))) (list 0 (sin a) (cos a))))
         (my (list (list (cos b) 0 (sin b)) (list 0 1 0) (list (- (sin b)) 0 (cos b))))
         (mz (list (list (cos c) (- (sin c)) 0) (list (sin c) (cos c) 0) (list 0 0 1))))
    (%g3-mat* mz (%g3-mat* my mx))))

(defun %g3-camera (azimuth elevation)
  "The rows (screen x, screen y up, depth away from the camera) of an orthographic camera at AZIMUTH and ELEVATION degrees, z up."
  (let ((a (%g3-rad azimuth)) (e (%g3-rad elevation)))
    (list (list (cos a) (- (sin a)) 0)
          (list (* (sin e) (sin a)) (* (sin e) (cos a)) (cos e))
          (list (* (cos e) (sin a)) (* (cos e) (cos a)) (- (sin e))))))

(defstruct (g3v (:copier nil)) m ranges aspect (scale 1.0) (cx 0.0) (cy 0.0))
;;; M is the 3 x 3 matrix from box coordinates to (screen x, screen y, depth); RANGES the (mid . half-width) of the data on each axis; ASPECT the
;;; half-extents of the box in box coordinates; SCALE, CX, CY the mapping of those view coordinates to pixels (set by %G3-FIT).

(defun %g3-extent (values)
  "(lo . hi) of the finite numbers in VALUES, widened when they are all equal."
  (let ((lo nil) (hi nil))
    (dolist (v values) (when (and (realp v) (= v v) (< (abs v) 1e300)) (when (or (null lo) (< v lo)) (setq lo v)) (when (or (null hi) (> v hi)) (setq hi v))))
    (unless lo (error "The 3-D graph has no finite values to draw"))
    (if (= lo hi) (cons (- lo 1.0) (+ hi 1.0)) (cons (float lo) (float hi)))))

(defun %g3-make-view (xr yr zr aspect rotate)
  (let ((m (%g3-mat* (%g3-camera (first *graph3d-default-view*) (second *graph3d-default-view*))
                     (%g3-rotation (first rotate) (second rotate) (third rotate)))))
    (make-g3v :m m :aspect aspect
              :ranges (mapcar (lambda (r) (cons (/ (+ (car r) (cdr r)) 2.0) (/ (- (cdr r) (car r)) 2.0))) (list xr yr zr)))))

(defun %g3-apply (v u w z)
  "View coordinates (values screen-x screen-y depth) of the point (U, W, Z) given in box coordinates."
  (let ((m (g3v-m v)))
    (flet ((row (r) (+ (* (first r) u) (* (second r) w) (* (third r) z))))
      (values (row (first m)) (row (second m)) (row (third m))))))

(defun %g3-corners (v)
  (let ((a (g3v-aspect v)))
    (loop for sx in '(-1 1) append (loop for sy in '(-1 1) append (loop for sz in '(-1 1) collect (list (* sx (first a)) (* sy (second a)) (* sz (third a))))))))

(defun %g3-fit (v x0 y0 w h)
  "Choose the scale and centre of V so that the box, whatever its rotation, fills the rectangle X0, Y0, W, H of the picture."
  (let ((xs nil) (ys nil))
    (dolist (c (%g3-corners v))
      (multiple-value-bind (sx sy) (%g3-apply v (first c) (second c) (third c)) (push sx xs) (push sy ys)))
    (let* ((xmin (reduce #'min xs)) (xmax (reduce #'max xs)) (ymin (reduce #'min ys)) (ymax (reduce #'max ys))
           (s (min (/ w (max 1e-9 (- xmax xmin))) (/ h (max 1e-9 (- ymax ymin))))))
      (setf (g3v-scale v) s
            (g3v-cx v) (- (+ x0 (/ w 2.0)) (* s (/ (+ xmin xmax) 2.0)))
            (g3v-cy v) (+ (+ y0 (/ h 2.0)) (* s (/ (+ ymin ymax) 2.0)))))
    v))

(defun %g3-pixel (v u w z)
  "(values px py depth) of the box coordinates (U, W, Z); the depth, in pixel units, grows away from the camera."
  (multiple-value-bind (sx sy d) (%g3-apply v u w z)
    (values (+ (g3v-cx v) (* (g3v-scale v) sx)) (- (g3v-cy v) (* (g3v-scale v) sy)) (* (g3v-scale v) d))))

(defun %g3-project (v x y z)
  "(values px py depth) of the data point (X, Y, Z)."
  (destructuring-bind ((xm . xh) (ym . yh) (zm . zh)) (g3v-ranges v)
    (let ((a (g3v-aspect v)))
      (%g3-pixel v (* (first a) (/ (- x xm) xh)) (* (second a) (/ (- y ym) yh)) (* (third a) (/ (- z zm) zh))))))

;;; ---- the box --------------------------------------------------------------------------------------------------------------

(defun %g3-half (v axis) (nth axis (g3v-aspect v)))

(defun %g3-point (v coords)
  "Box coordinates (a list of three numbers) to (values px py depth)."
  (%g3-pixel v (first coords) (second coords) (third coords)))

(defun %g3-face-back-p (v axis sign)
  "True when the face of the box at SIGN along AXIS faces away from the camera (so it is a back wall behind the data)."
  (> (* sign (nth axis (third (g3v-m v)))) 1e-9))

(defun %g3-face-corners (v axis sign)
  (let* ((b (mod (+ axis 1) 3)) (c (mod (+ axis 2) 3)) (out nil))
    (dolist (st '((-1 -1) (1 -1) (1 1) (-1 1)))
      (let ((p (list 0 0 0)))
        (setf (nth axis p) (* sign (%g3-half v axis)) (nth b p) (* (first st) (%g3-half v b)) (nth c p) (* (second st) (%g3-half v c)))
        (push p out)))
    (nreverse out)))

(defun %g3-edge-points (v axis s1 s2)
  "The two end points (box coordinates) of the edge parallel to AXIS, at S1 along the next axis and S2 along the one after."
  (let ((b (mod (+ axis 1) 3)) (c (mod (+ axis 2) 3)) (p0 (list 0 0 0)) (p1 (list 0 0 0)))
    (dolist (p (list p0 p1))
      (setf (nth b p) (* s1 (%g3-half v b)) (nth c p) (* s2 (%g3-half v c))))
    (setf (nth axis p0) (- (%g3-half v axis)) (nth axis p1) (%g3-half v axis))
    (values p0 p1)))

(defun %g3-colors ()
  (let* ((bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))))
    (values bg ink (%mix bg ink 0.05) (%mix bg ink 0.22) (%mix bg ink 0.5) (%mix bg ink 0.85))))

(defun %g3-line-scale (img)
  "How much thicker than the 1-pixel baseline the box lines are drawn: about 1 for a 500-pixel-high picture, 2 for a 1000-pixel one, so that the terminal
shrinking a large picture into fewer cells does not lose them."
  (max 1.0 (/ (image-height img) 500.0)))

(defun %g3-draw-back (img v)
  "The three faces behind the data: a faint panel, grid lines at the quarters of the other two axes, and the outline."
  (multiple-value-bind (bg ink panel grid edge) (%g3-colors)
    (declare (ignore bg ink))
    (dotimes (axis 3)
      (dolist (sign '(-1 1))
        (when (%g3-face-back-p v axis sign)
          (let ((poly (mapcar (lambda (p) (multiple-value-bind (px py) (%g3-point v p) (cons px py))) (%g3-face-corners v axis sign)))
                (b (mod (+ axis 1) 3)) (c (mod (+ axis 2) 3)))
            (image-fill-polygon img poly panel)
            (dolist (frac '(-1/2 0 1/2))
              (dolist (pair (list (cons b c) (cons c b)))
                (let ((p0 (list 0 0 0)) (p1 (list 0 0 0)))
                  (dolist (p (list p0 p1)) (setf (nth axis p) (* sign (%g3-half v axis)) (nth (car pair) p) (* frac 2 (%g3-half v (car pair)))))
                  (setf (nth (cdr pair) p0) (- (%g3-half v (cdr pair))) (nth (cdr pair) p1) (%g3-half v (cdr pair)))
                  (multiple-value-bind (x0 y0) (%g3-point v p0)
                    (multiple-value-bind (x1 y1) (%g3-point v p1) (image-line img x0 y0 x1 y1 grid (%g3-line-scale img)))))))
            (image-polyline img (append poly (list (car poly))) edge (* 1.3 (%g3-line-scale img)))))))))

(defun %g3-draw-front (img v)
  "The edges of the box that border two faces turned towards the camera, drawn over the data."
  (multiple-value-bind (bg ink panel grid edge strong) (%g3-colors)
    (declare (ignore bg ink panel grid edge))
    (dotimes (axis 3)
      (dolist (s1 '(-1 1))
        (dolist (s2 '(-1 1))
          (let ((b (mod (+ axis 1) 3)) (c (mod (+ axis 2) 3)))
            (unless (or (%g3-face-back-p v b s1) (%g3-face-back-p v c s2))
              (multiple-value-bind (p0 p1) (%g3-edge-points v axis s1 s2)
                (multiple-value-bind (x0 y0) (%g3-point v p0)
                  (multiple-value-bind (x1 y1) (%g3-point v p1) (image-line img x0 y0 x1 y1 strong (* 1.7 (%g3-line-scale img)))))))))))))

(defun %g3-text-width (string em) (funcall (find-symbol "%GG-EM-WIDTH" "GG") string em nil))

(defun %g3-text (img x y string em color &optional (anchor :start) halo)
  "Draw STRING on IMG at X, Y (anchored :start, :middle or :end), moved if need be so that all of it stays inside the picture. HALO true first draws it in the
background colour a pixel to every side, so that it stays readable over the data."
  (let* ((w (%g3-text-width string em))
         (left (case anchor (:end (- x w)) (:middle (- x (/ w 2.0))) (t x)))
         (left (max 2.0 (min left (- (image-width img) w 2.0))))
         (y (max (* 0.6 em) (min y (- (image-height img) (* 0.6 em))))))
    (when halo
      (let ((bg (%theme-rgb :bg (rgb 255 255 255))))
        (dolist (d '((-1 0) (1 0) (0 -1) (0 1) (-1 -1) (1 1) (-1 1) (1 -1)))
          (funcall (find-symbol "%GR-TEXT-EM" "GG") img (+ left (first d)) (+ y (second d)) string em bg :start nil 0 nil))))
    (funcall (find-symbol "%GR-TEXT-EM" "GG") img left y string em color :start nil 0 nil)))

(defun %g3-round-sig (v digits)
  "V rounded to DIGITS significant digits (0 stays 0)."
  (if (or (not (realp v)) (zerop v)) v
      (let ((scale (expt 10.0 (- digits 1 (floor (/ (log (abs v)) (log 10.0)))))))
        (/ (round (* v scale)) scale))))

(defun %g3-nice-ticks (lo hi)
  "Round tick values inside [LO, HI], about four of them: returns (values ticks step)."
  (let* ((span (- hi lo)) (raw (/ span 4.0)) (mag (expt 10.0 (floor (/ (log raw) (log 10.0))))) (norm (/ raw mag))
         (step (* mag (cond ((<= norm 1.4) 1) ((<= norm 3.0) 2) ((<= norm 7.0) 5) (t 10))))
         (first (* step (ceiling (- (/ lo step) 1e-9)))) (ticks nil))
    (loop for k from 0 below 12
          do (let ((v (+ first (* k step)))) (when (<= v (+ hi (* 1e-9 span))) (push v ticks))))
    (values (nreverse ticks) step)))

(defun %g3-tick-text (v step)
  "V as a short number with just the decimals STEP needs (no rounding noise)."
  (let ((digits (max 0 (- (floor (/ (log step) (log 10.0)))))))
    (if (zerop digits)
        (format nil "~D" (round v))
        (let ((s (format nil (format nil "~~,~DF" digits) v))) (if (string= s "-0.0") "0.0" s)))))

(defun %g3-draw-labels (img v em xr yr zr names)
  "Round tick values along one edge per axis and the axis names beside the middle of those edges."
  (multiple-value-bind (bg ink panel grid edge strong) (%g3-colors)
    (declare (ignore bg panel grid edge))
    (let ((ranges (list xr yr zr)) (centre-x (g3v-cx v)) (centre-y (g3v-cy v)) (placed nil))
      (flet ((overlaps-p (x y w)
               (some (lambda (r) (and (< (abs (- x (first r))) (/ (+ w (third r)) 2.0)) (< (abs (- y (second r))) (* 0.95 em)))) placed)))
        (dolist (axis '(2 0 1))
          (let ((best nil) (best-score nil))
            (dolist (s1 '(-1 1))
              (dolist (s2 '(-1 1))
                (multiple-value-bind (p0 p1) (%g3-edge-points v axis s1 s2)
                  (multiple-value-bind (x0 y0) (%g3-point v p0)
                    (multiple-value-bind (x1 y1) (%g3-point v p1)
                      ;; x and y labels go on the lowest edge on the screen, z labels on the leftmost one
                      (let ((score (if (= axis 2) (+ (/ (+ x0 x1) 2) (* 1e-3 (- y0 y1))) (- (/ (+ y0 y1) 2)))))
                        (when (or (null best-score) (< score best-score)) (setq best-score score best (list x0 y0 x1 y1)))))))))
            (destructuring-bind (x0 y0 x1 y1) best
              (let* ((lo (car (nth axis ranges))) (hi (cdr (nth axis ranges))) (widest 0.0)
                     (mx (/ (+ x0 x1) 2)) (my (/ (+ y0 y1) 2))
                     ;; the unit normal of the edge on the side away from the middle of the box: numbers and the name are put along it
                     (ex (- x1 x0)) (ey (- y1 y0)) (elen (max 1e-6 (sqrt (+ (* ex ex) (* ey ey)))))
                     (nx (/ (- ey) elen)) (ny (/ ex elen))
                     (flip (if (< (+ (* nx (- mx centre-x)) (* ny (- my centre-y))) 0) -1 1))
                     (ux (* flip nx)) (uy (* flip ny))
                     (anchor (cond ((> ux 0.35) :start) ((< ux -0.35) :end) (t :middle))))
                (multiple-value-bind (ticks step) (%g3-nice-ticks lo hi)
                  (dolist (tk ticks)
                    (let* ((frac (/ (- tk lo) (- hi lo))) (px (+ x0 (* frac ex))) (py (+ y0 (* frac ey)))
                           (str (%g3-tick-text tk step)) (size (* 0.85 em)) (w (%g3-text-width str size))
                           (lx (+ px (* ux 0.95 em))) (ly (+ py (* uy 0.95 em)))
                           (cx (case anchor (:start (+ lx (/ w 2))) (:end (- lx (/ w 2))) (t lx))))
                      (setq widest (max widest w))
                      (unless (overlaps-p cx ly w)
                        (push (list cx ly w) placed)
                        (%g3-text img lx ly str size strong anchor t)))))
                ;; the axis name sits beyond the numbers, clear of the widest of them
                (let ((offset (+ (* 2.1 em) (* (abs ux) widest))))
                  (%g3-text img (+ mx (* ux offset)) (+ my (* uy offset)) (nth axis names) em ink anchor t))))))))))

;;; ---- canvas ---------------------------------------------------------------------------------------------------------------

(defun %g3-canvas (cols rows title note legend cbar)
  "A blank picture for a 3-D plot COLS x ROWS cells with room for the TITLE, the NOTE (top right), a LEGEND of (name . colour) and a colour
bar CBAR (lo hi): returns (values image x y width height cell-width cell-height total-cols total-rows) with the plot rectangle in pixels."
  (let* ((mt (if (or title note) 1 0))
         (mr (cond (legend (+ 3 (min 24 (reduce #'max (mapcar (lambda (e) (length (car e))) legend))))) (cbar 9) (t 0)))
         (tcols (max (+ cols mr) (+ (length (or title "")) (if (and title note) 2 0) (length (or note "")))))
         (trows (+ mt rows)) (w (* tcols *cell-pixel-width*)) (h (* trows *cell-pixel-height*)) (k (min 1 (/ 1600 w) (/ 1000 h)))
         (bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))) (dim (%mix bg ink 0.75))
         (img (make-image (max 8 (round (* w k))) (max 8 (round (* h k))) bg))
         (cw (* 1.0 *cell-pixel-width* k)) (ch (* 1.0 *cell-pixel-height* k)))
    (when title (%g3-text img 0 (* 0.5 ch) title (* 0.62 ch) ink :start))
    (when note (%g3-text img (* tcols cw) (* 0.5 ch) note (* 0.62 ch) ink :end))
    (when legend
      (let ((shown (min (length legend) (max 1 rows))) (r 0))
        (dolist (e legend)
          (when (< r shown)
            (if (and (= r (- shown 1)) (> (length legend) shown))
                (%g3-text img (* (+ cols 2.25) cw) (* (+ mt r 0.5) ch) "..." (* 0.62 ch) dim)
                (progn (image-disc img (* (+ cols 1.5) cw) (* (+ mt r 0.5) ch) (* 0.23 ch) (cdr e))
                       (%g3-text img (* (+ cols 2.25) cw) (* (+ mt r 0.5) ch) (let ((n (car e))) (if (> (length n) 24) (subseq n 0 24) n)) (* 0.62 ch) ink))))
          (setq r (+ r 1)))))
    (when cbar
      (let* ((bx (* (+ cols 1.2) cw)) (bw (* 0.9 cw)) (by (+ (* mt ch) (* 0.12 rows ch))) (bh (* 0.76 rows ch)))
        (dotimes (i (max 1 (round bh)))
          (image-fill-rect img (round bx) (+ (round by) i) (max 1 (round bw)) 1 (%viridis (- 1.0 (/ i (max 1.0 (- bh 1.0)))))))
        (%g3-text img (+ bx bw (* 0.3 cw)) (+ by (* 0.4 ch)) (%short-num (%g3-round-sig (cdr cbar) 3)) (* 0.55 ch) dim)
        (%g3-text img (+ bx bw (* 0.3 cw)) (- (+ by bh) (* 0.4 ch)) (%short-num (%g3-round-sig (car cbar) 3)) (* 0.55 ch) dim)))
    (values img 0.0 (* mt ch) (* cols cw) (* rows ch) cw ch tcols trows)))

;;; ---- text projection, for terminals that cannot show pictures --------------------------------------------------------------

(defun %g3-text-plot (title wire pts xr yr zr aspect rotate width height caption)
  "A braille drawing of the box, the polylines WIRE (lists of (x y z)) and the points PTS, seen from the same camera."
  (let* ((c (make-canvas width height)) (v (%g3-make-view xr yr zr aspect rotate)))
    (%g3-fit v 2 2 (- (canvas-width c) 5) (- (canvas-height c) 5))
    (flet ((dot (x y z) (multiple-value-bind (px py) (%g3-project v x y z) (values (round px) (round py)))))
      (dotimes (axis 3)
        (dolist (s1 '(-1 1))
          (dolist (s2 '(-1 1))
            (multiple-value-bind (p0 p1) (%g3-edge-points v axis s1 s2)
              (multiple-value-bind (x0 y0) (%g3-point v p0)
                (multiple-value-bind (x1 y1) (%g3-point v p1) (canvas-line c (round x0) (round y0) (round x1) (round y1))))))))
      (dolist (line wire)
        (let ((prev nil))
          (dolist (p line)
            (multiple-value-bind (px py) (dot (first p) (second p) (third p))
              (when prev (canvas-line c (car prev) (cdr prev) px py))
              (setq prev (cons px py))))))
      (dolist (p pts)
        (multiple-value-bind (px py) (dot (first p) (second p) (third p)) (canvas-set c px py) (canvas-set c (+ px 1) py))))
    (format nil "~@[~A~%~]~{~A~^~%~}~%~A" title (canvas-rows-strings c) caption)))

(defun %g3-caption (xr yr zr names rotate)
  (format nil "~A: ~A .. ~A   ~A: ~A .. ~A   ~A: ~A .. ~A   (view: azimuth ~A, elevation ~A; rotated ~A, ~A, ~A about x, y, z)"
          (first names) (%short-num (car xr)) (%short-num (cdr xr)) (second names) (%short-num (car yr)) (%short-num (cdr yr))
          (third names) (%short-num (car zr)) (%short-num (cdr zr))
          (first *graph3d-default-view*) (second *graph3d-default-view*) (first rotate) (second rotate) (third rotate)))

;;; ---- the common frame -----------------------------------------------------------------------------------------------------

(defun %g3-check-rotation (rx ry rz aspect who)
  (dolist (r (list rx ry rz)) (unless (realp r) (error "~A: a rotation must be a number of degrees, not ~S" who r)))
  (unless (and (listp aspect) (= (length aspect) 3) (every (lambda (a) (and (realp a) (> a 0))) aspect))
    (error "~A: :ASPECT must be three positive numbers, the relative lengths of the x, y and z sides of the box, not ~S" who aspect))
  (list (float rx) (float ry) (float rz)))

(defun %graph3d (kind who &key title (width 60) (height 24) xr yr zr aspect rotate xlabel ylabel zlabel legend note cbar draw wire pts)
  "Draw a 3-D scene and return it as a GRAPH. XR, YR, ZR are the (lo . hi) ranges of the axes; DRAW is a function of the image and the view that
draws the data between the back panels and the front edges; WIRE and PTS give the geometry for the text projection.  The graph keeps a function
that draws the same scene turned differently (its REDRAW), which the graph viewer and ROTATE-GRAPH use."
  (unless (and (integerp width) (integerp height) (>= width 20) (>= height 8)) (error "~A: :WIDTH and :HEIGHT are sizes in terminal cells (at least 20 and 8)" who))
  (labels ((render (rotate)
             (multiple-value-bind (img x0 y0 w h cw ch tcols trows) (%g3-canvas width height title note legend cbar)
               (let* ((v (%g3-make-view xr yr zr aspect rotate)) (em (* 0.62 ch)) (names (list (or xlabel "x") (or ylabel "y") (or zlabel "z"))))
                 (%g3-fit v (+ x0 (* 6.5 cw)) (+ y0 (* 1.4 ch)) (- w (* 13 cw)) (- h (* 4.6 ch)))
                 (%g3-draw-back img v)
                 (funcall draw img v)
                 (%g3-draw-front img v)
                 (%g3-draw-labels img v em xr yr zr names)
                 (%make-graph :kind kind :title title :image img :cols tcols :rows trows :pcols width :prows height
                              :xmin (car xr) :xmax (cdr xr) :ymin (car yr) :ymax (cdr yr) :xlabel xlabel :ylabel ylabel
                              :redraw (lambda (rot) (render (%g3-check-rotation (first rot) (second rot) (third rot) aspect who))) :rotate rotate
                              :text (%g3-text-plot title wire pts xr yr zr aspect rotate width height (%g3-caption xr yr zr names rotate)))))))
    (render rotate)))

(defun %g3-depth-range (items) (values (reduce #'min items :key #'third) (reduce #'max items :key #'third)))

;;; ---- surfaces -------------------------------------------------------------------------------------------------------------

(defun %g3-finite-p (v) (and (realp v) (= v v) (< (abs v) 1e300)))

(defun %g3-draw-surface (img v xs ys zs zr color mesh)
  (progn
    (let ((nx (length xs)) (ny (length ys)) (quads nil) (zlo (car zr)) (zspan (- (cdr zr) (car zr))))
      (dotimes (i (- ny 1))
        (dotimes (j (- nx 1))
          (let* ((corners (list (list i j) (list i (+ j 1)) (list (+ i 1) (+ j 1)) (list (+ i 1) j)))
                 (zv (mapcar (lambda (c) (aref (aref zs (first c)) (second c))) corners)))
            (when (every #'%g3-finite-p zv)
              (let ((pts (mapcar (lambda (c z) (multiple-value-list (%g3-project v (aref xs (second c)) (aref ys (first c)) z))) corners zv)))
                (push (list pts (/ (reduce #'+ (mapcar #'third pts)) 4.0) (/ (reduce #'+ zv) 4.0)) quads))))))
      (setq quads (sort quads (lambda (a b) (> (second a) (second b)))))              ; far quads first
      (dolist (q quads)
        (destructuring-bind (pts depth zmean) q
          (declare (ignore depth))
          (let* ((p0 (first pts)) (p1 (second pts)) (p3 (fourth pts))
                 ;; normal of the quad in (screen x, screen y up, depth) space; its depth share says how squarely the quad faces the camera
                 (ax (- (first p1) (first p0))) (ay (- (second p0) (second p1))) (az (- (third p1) (third p0)))
                 (bx (- (first p3) (first p0))) (by (- (second p0) (second p3))) (bz (- (third p3) (third p0)))
                 (nx* (- (* ay bz) (* az by))) (ny* (- (* az bx) (* ax bz))) (nz* (- (* ax by) (* ay bx)))
                 (len (max 1e-9 (sqrt (+ (* nx* nx*) (* ny* ny*) (* nz* nz*))))) (facing (/ (abs nz*) len))
                 (base (or color (%viridis (if (> zspan 0) (/ (- zmean zlo) zspan) 0.5))))
                 (fill (%mix (rgb 0 0 0) base (+ 0.55 (* 0.45 facing))))
                 (edge (if mesh (%mix fill (rgb 0 0 0) 0.3) fill))
                 (poly (mapcar (lambda (p) (cons (first p) (second p))) pts)))
            (image-fill-polygon img poly fill)
            (image-polyline img (append poly (list (car poly))) edge 1)))))
    nil))

(defun %g3-grid-vector (lo hi n) (let ((v (make-array n))) (dotimes (i n v) (setf (aref v i) (+ lo (* (- hi lo) (/ i (max 1.0 (- n 1.0)))))))))

(defun %g3-surface-wire (xs ys zs step)
  "Polylines along some rows and columns of the grid, for the text projection."
  (let ((out nil) (nx (length xs)) (ny (length ys)))
    (loop for i from 0 below ny by step
          do (push (loop for j from 0 below nx when (%g3-finite-p (aref (aref zs i) j)) collect (list (aref xs j) (aref ys i) (aref (aref zs i) j))) out))
    (loop for j from 0 below nx by step
          do (push (loop for i from 0 below ny when (%g3-finite-p (aref (aref zs i) j)) collect (list (aref xs j) (aref ys i) (aref (aref zs i) j))) out))
    out))

(defun %g3-surface (who xs ys zs &key title width height rotate-x rotate-y rotate-z aspect xlabel ylabel zlabel color (mesh t) (colorbar t))
  (let* ((rot (%g3-check-rotation rotate-x rotate-y rotate-z aspect who))
         (xr (%g3-extent (coerce xs 'list))) (yr (%g3-extent (coerce ys 'list)))
         (zr (%g3-extent (loop for row across zs append (coerce row 'list)))))
    (%graph3d :surface who :title title :width width :height height :xr xr :yr yr :zr zr :aspect aspect :rotate rot
              :xlabel xlabel :ylabel ylabel :zlabel zlabel :cbar (and colorbar (null color) (cons (car zr) (cdr zr)))
              :draw (lambda (img v) (%g3-draw-surface img v xs ys zs zr color mesh))
              :wire (%g3-surface-wire xs ys zs (max 1 (floor (max (length xs) (length ys)) 12))))))

(defun graph-function3d (f xlo xhi ylo yhi &key (grid 40) (width 60) (height 24) title xlabel ylabel zlabel color (mesh t) (colorbar t)
                           (rotate-x 0) (rotate-y 0) (rotate-z 0) (aspect (list 1 1 0.8)))
  "A surface graph of z = F(x, y) over [XLO, XHI] x [YLO, YHI], F a function of two numbers, sampled on a GRID x GRID mesh (points where F gives no
finite real number are left out). The quads are coloured by height (a colour bar at the right; COLOR, a colour from RGB, paints the surface in one
colour instead) and shaded by how squarely they face the camera; MESH nil hides the mesh lines. The picture is one fixed view: from the front right and
a little above (*GRAPH3D-DEFAULT-VIEW*), turned by :ROTATE-X, :ROTATE-Y and :ROTATE-Z degrees about the x, y and z axes (applied in that order, counter-clockwise looking
from the positive end of the axis). ASPECT gives the relative lengths of the sides of the box. WIDTH and HEIGHT are in terminal cells. Where the terminal
cannot show pictures it prints as a text projection."
  (unless (and (integerp grid) (>= grid 2)) (error "GRAPH-FUNCTION3D: :GRID must be an integer of at least 2"))
  (unless (and (< xlo xhi) (< ylo yhi)) (error "GRAPH-FUNCTION3D: the ranges must have XLO < XHI and YLO < YHI"))
  (let* ((xs (%g3-grid-vector xlo xhi grid)) (ys (%g3-grid-vector ylo yhi grid)) (zs (make-array grid)))
    (dotimes (i grid)
      (let ((row (make-array grid)))
        (dotimes (j grid) (setf (aref row j) (let ((z (handler-case (funcall f (aref xs j) (aref ys i)) (error () nil)))) (and (%g3-finite-p z) (float z)))))
        (setf (aref zs i) row)))
    (%g3-surface "GRAPH-FUNCTION3D" xs ys zs :title title :width width :height height :rotate-x rotate-x :rotate-y rotate-y :rotate-z rotate-z
                 :aspect aspect :xlabel (or xlabel "x") :ylabel (or ylabel "y") :zlabel (or zlabel "z") :color color :mesh mesh :colorbar colorbar)))

(defun graph-surface (z &key x y (width 60) (height 24) title xlabel ylabel zlabel color (mesh t) (colorbar t)
                        (rotate-x 0) (rotate-y 0) (rotate-z 0) (aspect (list 1 1 0.8)))
  "A surface graph of the data Z, a matrix or a list of rows of heights: element (i, j) is the height at y = Y[i], x = X[j], with X and Y sequences giving the
coordinates of the columns and the rows (default 1, 2, 3, ...). Missing or non-finite heights (NIL, NaN) leave a gap. Drawing and the view are those of
GRAPH-FUNCTION3D: coloured by height with a colour bar, :COLOR for one colour, :MESH, :ROTATE-X, :ROTATE-Y, :ROTATE-Z in degrees, :ASPECT."
  (let* ((rows (cond ((matrix-p z) (loop for i from 0 below (matrix-rows z) collect (loop for j from 0 below (matrix-cols z) collect (mref z i j))))
                     (t (mapcar (lambda (r) (coerce r 'list)) (coerce z 'list)))))
         (ny (length rows)) (nx (length (car rows))))
    (unless (and (>= ny 2) (>= nx 2) (every (lambda (r) (= (length r) nx)) rows)) (error "GRAPH-SURFACE needs a rectangular grid of at least 2 x 2 heights"))
    (let ((xs (if x (coerce (mapcar #'float (%seq->list x)) 'vector) (%g3-grid-vector 1.0 (float nx) nx)))
          (ys (if y (coerce (mapcar #'float (%seq->list y)) 'vector) (%g3-grid-vector 1.0 (float ny) ny)))
          (zs (coerce (mapcar (lambda (r) (coerce (mapcar (lambda (v) (and (%g3-finite-p v) (float v))) r) 'vector)) rows) 'vector)))
      (unless (= (length xs) nx) (error "GRAPH-SURFACE: X has ~D values but the grid has ~D columns" (length xs) nx))
      (unless (= (length ys) ny) (error "GRAPH-SURFACE: Y has ~D values but the grid has ~D rows" (length ys) ny))
      (%g3-surface "GRAPH-SURFACE" xs ys zs :title title :width width :height height :rotate-x rotate-x :rotate-y rotate-y :rotate-z rotate-z
                   :aspect aspect :xlabel (or xlabel "x") :ylabel (or ylabel "y") :zlabel (or zlabel "z") :color color :mesh mesh :colorbar colorbar))))

;;; ---- points and curves ----------------------------------------------------------------------------------------------------

(defun %g3-point-colors (n color-by colors who)
  "Resolve COLOR-BY for N points: returns (values per-point-colour-or-NIL legend cbar-or-NIL labels). A sequence of N values colours by group (as the 2-D PCA plot does)."
  (cond ((null color-by) (values (make-list n :initial-element (first colors)) nil nil nil))
        (t (let* ((vals (%seq->list color-by)))
             (unless (= (length vals) n) (error "~A: COLOR-BY has ~D values for ~D points" who (length vals) n))
             (let* ((labels (mapcar (lambda (v) (if (null v) "NA" (format nil "~A" v))) vals)) (groups nil))
               (dolist (l labels) (unless (member l groups :test #'string=) (setq groups (append groups (list l)))))
               (let ((legend (loop for g in groups for i from 0 collect (cons g (nth (mod i (length colors)) colors)))))
                 (values (mapcar (lambda (l) (cdr (assoc l legend :test #'string=))) labels) legend nil labels)))))))

(defun %g3-draw-points (img v pts point-colors stems)
  (multiple-value-bind (bg ink panel grid) (%g3-colors)
    (declare (ignore ink panel))
    (let* ((zlo (let ((ex (third (g3v-ranges v)))) (- (car ex) (cdr ex)))) (items nil)
           (r0 (max 3.0 (/ (min *cell-pixel-width* *cell-pixel-height*) 3.2))))
      (loop for p in pts for c in point-colors
            do (multiple-value-bind (px py d) (%g3-project v (first p) (second p) (third p))
                 (push (list px py d c p) items)))
      (setq items (sort items (lambda (a b) (> (third a) (third b)))))
      (let ((dmin (reduce #'min items :key #'third)) (dmax (reduce #'max items :key #'third)))
        (when stems
          (dolist (it items)
            (let ((p (fifth it)))
              (multiple-value-bind (fx fy) (%g3-project v (first p) (second p) zlo) (image-line img (first it) (second it) fx fy grid 1)))))
        (dolist (it items)
          (let* ((near (if (> dmax dmin) (/ (- dmax (third it)) (- dmax dmin)) 0.5))
                 (r (* r0 (+ 0.8 (* 0.45 near)))) (c (%mix (fourth it) bg (* 0.4 (- 1.0 near)))))
            (image-disc img (first it) (second it) (+ r 0.9) (%mix c (rgb 0 0 0) 0.45))
            (image-disc img (first it) (second it) r c)))))))

(defun %g3-xyz-lists (x y z who)
  (let ((xs (mapcar #'float (%seq->list x))) (ys (mapcar #'float (%seq->list y))) (zs (mapcar #'float (%seq->list z))))
    (unless (and (= (length xs) (length ys)) (= (length ys) (length zs))) (error "~A: X, Y and Z must have the same length" who))
    (when (null xs) (error "~A: there are no points to draw" who))
    (values xs ys zs)))

(defun graph-scatter3d (x y z &key color-by (width 60) (height 24) title xlabel ylabel zlabel (color (first *graph-colors*)) stems
                          (colors *graph-category-colors*) (rotate-x 0) (rotate-y 0) (rotate-z 0) (aspect (list 1 1 0.8)))
  "A 3-D scatter graph of the points (X, Y, Z). COLOR-BY, a sequence with one value per point, colours the points of each group (a legend at the
right); the symbol :Z colours them by height instead (with a colour bar). Nearer points are drawn larger and stronger, and STEMS true adds a thin line from each
point down to the floor of the box, which helps the eye find its place. The picture is one fixed view, from the front right and a little above
(*GRAPH3D-DEFAULT-VIEW*), turned by :ROTATE-X, :ROTATE-Y and :ROTATE-Z degrees about the x, y and z axes (in that order, counter-clockwise looking from the positive end of
the axis); :ASPECT gives the relative lengths of the sides of the box. WIDTH and HEIGHT are in terminal cells. Where the terminal cannot show pictures it
prints as a text projection."
  (multiple-value-bind (xs ys zs) (%g3-xyz-lists x y z "GRAPH-SCATTER3D")
    (%g3-scatter-graph :scatter3d "GRAPH-SCATTER3D" xs ys zs color-by width height title xlabel ylabel zlabel color stems colors
                       rotate-x rotate-y rotate-z aspect nil)))

(defun %g3-scatter-graph (kind who xs ys zs color-by width height title xlabel ylabel zlabel color stems colors rx ry rz aspect note)
  (let* ((rot (%g3-check-rotation rx ry rz aspect who)) (n (length xs)) (pts (mapcar #'list xs ys zs))
         (xr (%g3-extent xs)) (yr (%g3-extent ys)) (zr (%g3-extent zs)) (by-z (eq color-by :z)))
    (multiple-value-bind (pcolors legend)
        (if by-z
            (values (mapcar (lambda (zv) (%viridis (/ (- zv (car zr)) (- (cdr zr) (car zr))))) zs) nil)
            (%g3-point-colors n color-by (if color-by colors (list color)) who))
      (%graph3d kind who :title title :width width :height height :xr xr :yr yr :zr zr :aspect aspect :rotate rot
                :xlabel (or xlabel "x") :ylabel (or ylabel "y") :zlabel (or zlabel "z") :legend legend :note note
                :cbar (and by-z (cons (car zr) (cdr zr)))
                :draw (lambda (img v) (%g3-draw-points img v pts pcolors stems))
                :pts pts))))

(defun graph-line3d (x y z &key (width 60) (height 24) title xlabel ylabel zlabel (color (first *graph-colors*)) (thickness 2) points
                       (rotate-x 0) (rotate-y 0) (rotate-z 0) (aspect (list 1 1 0.8)))
  "A 3-D line graph through the points (X, Y, Z) in the order given (a curve in space), THICKNESS pixels wide; POINTS true marks the points as well. Set up
and viewed as GRAPH-SCATTER3D: one fixed view, turned by :ROTATE-X, :ROTATE-Y and :ROTATE-Z degrees, :ASPECT, :WIDTH and :HEIGHT in cells."
  (multiple-value-bind (xs ys zs) (%g3-xyz-lists x y z "GRAPH-LINE3D")
    (let* ((rot (%g3-check-rotation rotate-x rotate-y rotate-z aspect "GRAPH-LINE3D")) (pts (mapcar #'list xs ys zs)))
      (%graph3d :line3d "GRAPH-LINE3D" :title title :width width :height height :xr (%g3-extent xs) :yr (%g3-extent ys) :zr (%g3-extent zs)
                :aspect aspect :rotate rot :xlabel (or xlabel "x") :ylabel (or ylabel "y") :zlabel (or zlabel "z")
                :draw (lambda (img v)
                        (let ((prev nil))
                          (dolist (p pts)
                            (multiple-value-bind (px py) (%g3-project v (first p) (second p) (third p))
                              (when prev (image-line img (car prev) (cdr prev) px py color thickness))
                              (setq prev (cons px py))))
                          (when points
                            (dolist (p pts)
                              (multiple-value-bind (px py) (%g3-project v (first p) (second p) (third p))
                                (image-disc img px py (+ 1.5 thickness) color))))))
                :wire (list pts)))))

(defun graph-pca3d (data &key color-by columns (scale t) (x 1) (y 2) (z 3) title (width 60) (height 24) (colors *graph-category-colors*)
                         (p-value t) (permutations 999) (seed 1) stems (rotate-x 0) (rotate-y 0) (rotate-z 0) (aspect (list 1 1 0.8)))
  "A 3-D scatter graph of the scores of principal components X, Y and Z (counted from 1; default 1, 2, 3) of DATA, a data frame, a matrix or the result of PCA,
the axes naming the components and the share of the variance each holds. COLOR-BY, the name of a column of the data frame (such as \"Species\") or a sequence with
a value for every row, colours the points of each group, with a legend at the right and the p-value of a PERMANOVA of the groups (all the components are used, not
just the three shown; PERMUTATIONS and SEED make it repeatable; P-VALUE nil leaves it out) at the top right. COLUMNS and SCALE are those of PCA. STEMS true drops a thin line from
each point to the floor of the box. The view is fixed, from the front right and a little above, turned by :ROTATE-X, :ROTATE-Y and :ROTATE-Z degrees about the axes
of the plot (see GRAPH-SCATTER3D); :ASPECT gives the relative lengths of the sides of the box."
  (multiple-value-bind (p labels groups) (%pca-resolve data columns scale color-by)
    (let* ((sc (pca-scores p))
           (xs (coerce (matrix-col sc (%pca-index p x)) 'list)) (ys (coerce (matrix-col sc (%pca-index p y)) 'list)) (zs (coerce (matrix-col sc (%pca-index p z)) 'list))
           (test (%pca-test p labels groups p-value permutations seed)))
      (%g3-scatter-graph :pca3d "GRAPH-PCA3D" (mapcar #'float xs) (mapcar #'float ys) (mapcar #'float zs) labels width height title
                         (%pca-label p x) (%pca-label p y) (%pca-label p z) (first colors) stems colors rotate-x rotate-y rotate-z aspect
                         (and test (%test-note test))))))
