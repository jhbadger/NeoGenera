;;;; 79-gg-render.lisp -- a grammar of graphics: layout, geoms, legends and output.
;;;;
;;;; GG-DRAW lays a built plot out on a canvas of a given size (title, panels with strips, axes, legends) and draws every layer's
;;;; geom into its panels; GG-RENDER makes the picture (a GRAPH, which the Listener and notebooks show); GGSAVE writes PNG or SVG.

(in-package :gg)

;;; ---- small helpers ----------------------------------------------------------------------------------------------------------

(defun %gg-px (v lo hi a b) (+ a (* (- b a) (/ (- v lo) (if (= hi lo) 1.0 (- hi lo))))))

(defstruct (gpanel (:constructor %make-gpanel) (:copier nil)) index key row col x y w h xs ys show-x show-y label)

(defun %gg-px-x (p v) (+ (gpanel-x p) (* (gpanel-w p) (gg-scale-position (gpanel-xs p) v))))
(defun %gg-px-y (p v) (- (+ (gpanel-y p) (gpanel-h p)) (* (gpanel-h p) (gg-scale-position (gpanel-ys p) v))))

(defun %gg-alpha (color alpha bg)
  (if (and color alpha (< alpha 1.0)) (gg-mix color bg (- 1.0 alpha)) color))

(defun %gg-dash (linetype)
  (case linetype ((:dashed :dash) '(6 4)) ((:dotted :dot) '(1.5 3.5)) ((:dotdash) '(1.5 3 6 3)) (t nil)))

(defun %gg-lw (w) (max 1 (* 2.6 w)))

(defun %gg-key-value (aes-name)
  aes-name)

(defun %gg-title-of (gb aes)
  "The title for the axis or legend of aesthetic AES (a string): from LABS, else the scale's name, else the mapped column."
  (let* ((plist (gbuilt-labs gb)) (k (%gg-norm-key aes)) (given (getf plist k)))
    (cond ((eq given :none) nil)
          (given given)
          (t (let ((s (if (member aes '("x" "y") :test #'string=)
                          (if (string= aes "x") (aref (gbuilt-xscales gb) 0) (aref (gbuilt-yscales gb) 0))
                          (cdr (assoc aes (gbuilt-scales gb) :test #'string=)))))
               (cond ((and s (stringp (gscale-name s))) (gscale-name s))
                     ((and s (null (gscale-name s))) nil)
                     (t (let ((plot (gbuilt-plot gb)))
                          (or (loop for l in (gbuilt-layers gb)
                                    do (let ((spec (getf (%gg-layer-mapping plot l) k))) (when (stringp spec) (return spec))))
                              (and (not (member aes '("x" "y") :test #'string=)) nil))))))))))

;;; ---- point shapes -----------------------------------------------------------------------------------------------------------

(defun %gg-shape-code (s)
  (cond ((integerp s) s)
        ((keywordp s) (case s ((:circle :disc) 16) (:triangle 17) (:square 15) (:diamond 18) (:plus 3) (:cross 4) (:open-circle 1) (t 16)))
        (t 16)))

(defun %gg-draw-point (c x y shape r colour fill bg)
  (let ((code (%gg-shape-code shape)) (col (gg-color colour)) (fil (gg-color fill)))
    (case code
      ((16 19 20) (gc-circle c x y r :fill col))
      (21 (gc-circle c x y r :fill fil :stroke (or col "black") :stroke-width 1))
      (1 (gc-circle c x y r :stroke col :stroke-width 1.2))
      (15 (gc-rect c (- x r) (- y r) (* 2 r) (* 2 r) :fill col))
      (0 (gc-rect c (- x r) (- y r) (* 2 r) (* 2 r) :stroke col))
      (17 (gc-polygon c (list (cons x (- y (* 1.15 r))) (cons (+ x (* 1.0 r)) (+ y (* 0.8 r))) (cons (- x (* 1.0 r)) (+ y (* 0.8 r)))) :fill col))
      (2 (gc-polygon c (list (cons x (- y (* 1.15 r))) (cons (+ x r) (+ y (* 0.8 r))) (cons (- x r) (+ y (* 0.8 r)))) :stroke col))
      (18 (gc-polygon c (list (cons x (- y (* 1.3 r))) (cons (+ x (* 1.3 r)) y) (cons x (+ y (* 1.3 r))) (cons (- x (* 1.3 r)) y)) :fill col))
      (3 (gc-line c (- x r) y (+ x r) y :color col :width 1.4) (gc-line c x (- y r) x (+ y r) :color col :width 1.4))
      (4 (gc-line c (- x r) (- y r) (+ x r) (+ y r) :color col :width 1.4) (gc-line c (- x r) (+ y r) (+ x r) (- y r) :color col :width 1.4))
      (t (gc-circle c x y r :fill col)))
    bg))

;;; ---- the geoms --------------------------------------------------------------------------------------------------------------

(defun %gg-aes-fn (gb layer frame aes default)
  "A function of the row number giving the value of aesthetic AES in LAYER's FRAME: mapped through its scale, else the layer's
constant parameter, else DEFAULT."
  (let* ((col (%gg-col frame aes)) (key (%gg-norm-key aes)) (scale (cdr (assoc aes (gbuilt-scales gb) :test #'string=)))
         (const (getf (gglayer-params layer) key :unset)))
    (cond (col (if scale (lambda (i) (gg-scale-map scale (aref col i))) (lambda (i) (aref col i))))
          ((not (eq const :unset)) (lambda (i) (declare (ignore i)) const))
          (t (lambda (i) (declare (ignore i)) default)))))

(defun %gg-bg (gb) (gg-color (getf (gbuilt-theme gb) :background)))

(defun %gg-row-groups (frame idx)
  "The row numbers IDX split by the group column, as a list of lists in order of group."
  (let ((g (%gg-col frame "group")))
    (if (null g) (list idx)
        (let ((u (sort (remove-duplicates (mapcar (lambda (i) (aref g i)) idx)) #'<)))
          (mapcar (lambda (gv) (remove-if-not (lambda (i) (eql (aref g i) gv)) idx)) u)))))

(defun %gg-finite-xy (frame i)
  (let ((x (aref (df-col frame "x") i)) (y (aref (df-col frame "y") i))) (and (%gg-finite-p x) (%gg-finite-p y))))

(defun %gg-draw-points (cv gb layer frame panel idx)
  (let* ((colf (%gg-aes-fn gb layer frame "colour" "black")) (fillf (%gg-aes-fn gb layer frame "fill" "white"))
         (sizef (%gg-aes-fn gb layer frame "size" 1.5)) (shapef (%gg-aes-fn gb layer frame "shape" 16))
         (alphaf (%gg-aes-fn gb layer frame "alpha" 1.0)) (bg (%gg-bg gb)))
    (dolist (i idx)
      (when (%gg-finite-xy frame i)
        (let* ((x (%gg-px-x panel (aref (df-col frame "x") i))) (y (%gg-px-y panel (aref (df-col frame "y") i))) (a (funcall alphaf i)))
          (%gg-draw-point cv x y (funcall shapef i) (* 1.5 (funcall sizef i)) (%gg-alpha (gg-color (funcall colf i)) a bg) (%gg-alpha (gg-color (funcall fillf i)) a bg) bg))))))

(defun %gg-draw-lines (cv gb layer frame panel idx sort-x)
  (let* ((colf (%gg-aes-fn gb layer frame "colour" "black")) (params (gglayer-params layer))
         (lw (%gg-lw (getf params :linewidth 0.5))) (dash (%gg-dash (getf params :linetype :solid))) (bg (%gg-bg gb)) (alpha (getf params :alpha 1.0)))
    (dolist (grp (%gg-row-groups frame idx))
      (let* ((rows (remove-if-not (lambda (i) (%gg-finite-xy frame i)) grp))
             (rows (if sort-x (stable-sort (copy-list rows) #'< :key (lambda (i) (aref (df-col frame "x") i))) rows)))
        (when (cdr rows)
          (gc-polyline cv (mapcar (lambda (i) (cons (%gg-px-x panel (aref (df-col frame "x") i)) (%gg-px-y panel (aref (df-col frame "y") i)))) rows)
                       :color (%gg-alpha (gg-color (funcall colf (car rows))) alpha bg) :width lw :dash dash))))))

(defun %gg-bar-edges (frame i layer panel)
  "(values left right) pixels of the bar of row I."
  (let* ((x (aref (df-col frame "x") i)) (w (cond ((%gg-has frame "dwidth") (aref (df-col frame "dwidth") i))
                                                  (t (getf (gglayer-params layer) :width 0.9))))
         (xmin (if (and (%gg-has frame "xmin") (%gg-finite-p (aref (df-col frame "xmin") i))) (aref (df-col frame "xmin") i) (- x (/ w 2))))
         (xmax (if (and (%gg-has frame "xmax") (%gg-finite-p (aref (df-col frame "xmax") i))) (aref (df-col frame "xmax") i) (+ x (/ w 2)))))
    (values (%gg-px-x panel xmin) (%gg-px-x panel xmax))))

(defun %gg-draw-cols (cv gb layer frame panel idx)
  (let* ((fillf (%gg-aes-fn gb layer frame "fill" "grey35")) (colf (%gg-aes-fn gb layer frame "colour" nil)) (bg (%gg-bg gb))
         (alpha (getf (gglayer-params layer) :alpha 1.0)) (stacked (eq (gglayer-position layer) :stack)))
    (dolist (i idx)
      (let ((x (aref (df-col frame "x") i)) (y (aref (df-col frame "y") i)))
        (when (and (%gg-finite-p x) (%gg-finite-p y))
          (let* ((y0 (if (and stacked (%gg-has frame "ymin")) (aref (df-col frame "ymin") i) 0.0))
                 (y1 (if (and stacked (%gg-has frame "ymax")) (or (aref (df-col frame "ymax") i) y) y))
                 (pa (%gg-px-y panel y0)) (pb (%gg-px-y panel y1)))
            (multiple-value-bind (l r) (%gg-bar-edges frame i layer panel)
              (gc-rect cv (min l r) (min pa pb) (abs (- r l)) (abs (- pa pb))
                       :fill (%gg-alpha (gg-color (funcall fillf i)) alpha bg) :stroke (funcall colf i)))))))))

(defun %gg-draw-boxplots (cv gb layer frame panel idx)
  (let* ((fillf (%gg-aes-fn gb layer frame "fill" "white")) (colf (%gg-aes-fn gb layer frame "colour" "grey20"))
         (outliers (getf (gglayer-params layer) :outliers t)) (r 2.6))
    (dolist (i idx)
      (let ((x (aref (df-col frame "x") i)))
        (when (%gg-finite-p x)
          (multiple-value-bind (l rr) (%gg-bar-edges frame i layer panel)
            (let* ((cx (/ (+ l rr) 2)) (col (funcall colf i)) (yv (lambda (nm) (%gg-px-y panel (aref (df-col frame nm) i)))))
              (gc-line cv cx (funcall yv "upper") cx (funcall yv "ymax") :color col :width 1.2)
              (gc-line cv cx (funcall yv "lower") cx (funcall yv "ymin") :color col :width 1.2)
              (gc-rect cv l (funcall yv "upper") (- rr l) (- (funcall yv "lower") (funcall yv "upper")) :fill (funcall fillf i) :stroke col :stroke-width 1.2)
              (gc-line cv l (funcall yv "middle") rr (funcall yv "middle") :color col :width 2.4)
              (when outliers
                (dolist (o (aref (df-col frame "outliers") i)) (gc-circle cv cx (%gg-px-y panel o) r :fill col))))))))))

(defun %gg-draw-errorbars (cv gb layer frame panel idx)
  (let* ((colf (%gg-aes-fn gb layer frame "colour" "black")) (lw (%gg-lw (getf (gglayer-params layer) :linewidth 0.5))))
    (dolist (i idx)
      (when (and (%gg-has frame "ymin") (%gg-finite-p (aref (df-col frame "ymin") i)) (%gg-finite-p (aref (df-col frame "x") i)))
        (multiple-value-bind (l r) (let ((w (getf (gglayer-params layer) :width 0.5))
                                         (x (aref (df-col frame "x") i)))
                                     (let ((w (if (%gg-has frame "dwidth") (* (aref (df-col frame "dwidth") i) (/ w 0.9)) w)))
                                       (values (%gg-px-x panel (- x (/ w 2))) (%gg-px-x panel (+ x (/ w 2))))))
          (let* ((cx (/ (+ l r) 2)) (y0 (%gg-px-y panel (aref (df-col frame "ymin") i))) (y1 (%gg-px-y panel (aref (df-col frame "ymax") i))) (col (funcall colf i)))
            (gc-line cv cx y0 cx y1 :color col :width lw)
            (gc-line cv l y0 r y0 :color col :width lw)
            (gc-line cv l y1 r y1 :color col :width lw)))))))

(defun %gg-draw-pointranges (cv gb layer frame panel idx)
  (let ((colf (%gg-aes-fn gb layer frame "colour" "black")) (sizef (%gg-aes-fn gb layer frame "size" 1.5)))
    (dolist (i idx)
      (when (%gg-finite-xy frame i)
        (let ((cx (%gg-px-x panel (aref (df-col frame "x") i))) (col (funcall colf i)))
          (when (and (%gg-has frame "ymin") (%gg-finite-p (aref (df-col frame "ymin") i)))
            (gc-line cv cx (%gg-px-y panel (aref (df-col frame "ymin") i)) cx (%gg-px-y panel (aref (df-col frame "ymax") i)) :color col :width 1.4))
          (gc-circle cv cx (%gg-px-y panel (aref (df-col frame "y") i)) (* 1.5 (funcall sizef i)) :fill col))))))

(defun %gg-band (cv panel frame rows fill)
  (let* ((rows (remove-if-not (lambda (i) (and (%gg-finite-p (aref (df-col frame "x") i)) (%gg-finite-p (aref (df-col frame "ymin") i)) (%gg-finite-p (aref (df-col frame "ymax") i)))) rows))
         (rows (stable-sort (copy-list rows) #'< :key (lambda (i) (aref (df-col frame "x") i)))))
    (when (cdr rows)
      (gc-polygon cv (append (mapcar (lambda (i) (cons (%gg-px-x panel (aref (df-col frame "x") i)) (%gg-px-y panel (aref (df-col frame "ymax") i)))) rows)
                             (reverse (mapcar (lambda (i) (cons (%gg-px-x panel (aref (df-col frame "x") i)) (%gg-px-y panel (aref (df-col frame "ymin") i)))) rows)))
                  :fill fill))))

(defun %gg-draw-smooth (cv gb layer frame panel idx)
  (let* ((colf (%gg-aes-fn gb layer frame "colour" "#3366FF")) (fillf (%gg-aes-fn gb layer frame "fill" "grey60")) (bg (%gg-bg gb))
         (lw (%gg-lw (getf (gglayer-params layer) :linewidth 1.0))))
    (dolist (grp (%gg-row-groups frame idx))
      (when grp
        (when (%gg-has frame "ymin")
          (%gg-band cv panel frame grp (gg-mix (gg-color (funcall fillf (car grp))) bg 0.6)))
        (let ((rows (stable-sort (copy-list grp) #'< :key (lambda (i) (aref (df-col frame "x") i)))))
          (gc-polyline cv (mapcar (lambda (i) (cons (%gg-px-x panel (aref (df-col frame "x") i)) (%gg-px-y panel (aref (df-col frame "y") i)))) rows)
                       :color (funcall colf (car grp)) :width lw))))))

(defun %gg-draw-ribbon (cv gb layer frame panel idx area)
  (let* ((fillf (%gg-aes-fn gb layer frame "fill" "grey60")) (colf (%gg-aes-fn gb layer frame "colour" nil)) (bg (%gg-bg gb))
         (alpha (getf (gglayer-params layer) :alpha 0.6)) (f frame))
    (when area
      (setq f (%gg-set (%gg-set frame "ymin" (make-array (df-nrow frame) :initial-element 0.0)) "ymax" (df-col frame "y"))))
    (dolist (grp (%gg-row-groups f idx))
      (when grp
        (%gg-band cv panel f grp (gg-mix (gg-color (funcall fillf (car grp))) bg (- 1.0 alpha)))
        (let ((rows (stable-sort (remove-if-not (lambda (i) (%gg-finite-xy f i)) (copy-list grp)) #'< :key (lambda (i) (aref (df-col f "x") i))))
              (col (or (funcall colf (car grp)) (if area "black" nil))))
          (when (and col (cdr rows) (or area (funcall colf (car grp))))
            (gc-polyline cv (mapcar (lambda (i) (cons (%gg-px-x panel (aref (df-col f "x") i)) (%gg-px-y panel (aref (df-col f "y") i)))) rows)
                         :color col :width 1.4)))))))

(defun %gg-intercepts (layer frame key idx scale)
  "The values of the intercept aesthetic KEY ('xintercept' ...) for a reference line layer, in transformed space."
  (let* ((from-frame (and (%gg-has frame key) (mapcar (lambda (i) (aref (df-col frame key) i)) idx)))
         (p (getf (gglayer-params layer) (%gg-norm-key key)))
         (from-param (cond ((null p) nil) ((listp p) p) ((vectorp p) (coerce p 'list)) (t (list p))))
         (f (gg-trans (gscale-trans scale))))
    (remove-if-not #'%gg-finite-p
                   (append from-frame (mapcar (lambda (v) (if (and (realp v) (%gg-trans-ok (gscale-trans scale) v)) (funcall f v) nil)) from-param)))))

(defun %gg-draw-reflines (cv gb layer frame panel idx kind)
  (let* ((params (gglayer-params layer)) (col (gg-color (getf params :colour (if (eq kind :abline) "black" "black"))))
         (lw (%gg-lw (getf params :linewidth 0.5))) (dash (%gg-dash (getf params :linetype :solid)))
         (x0 (gpanel-x panel)) (x1 (+ (gpanel-x panel) (gpanel-w panel))) (y0 (gpanel-y panel)) (y1 (+ (gpanel-y panel) (gpanel-h panel))))
    (declare (ignorable gb))
    (ecase kind
      (:hline (dolist (v (%gg-intercepts layer frame "yintercept" idx (gpanel-ys panel)))
                (let ((y (%gg-px-y panel v))) (gc-line cv x0 y x1 y :color col :width lw :dash dash))))
      (:vline (dolist (v (%gg-intercepts layer frame "xintercept" idx (gpanel-xs panel)))
                (let ((x (%gg-px-x panel v))) (gc-line cv x y0 x y1 :color col :width lw :dash dash))))
      (:abline (let* ((a (getf params :intercept 0.0)) (b (getf params :slope 1.0)) (r (gg-scale-range (gpanel-xs panel))) (xa (first r)) (xb (second r)))
                 (gc-line cv (%gg-px-x panel xa) (%gg-px-y panel (+ a (* b xa))) (%gg-px-x panel xb) (%gg-px-y panel (+ a (* b xb))) :color col :width lw :dash dash))))))

(defun %gg-label-string (v) (cond ((stringp v) v) ((null v) "") ((floatp v) (car (gg-format-numbers (list v)))) (t (princ-to-string v))))

(defun %gg-text-items (gb layer frame panel idx)
  "The labels of a text layer in PANEL: a list of (string px py colour size)."
  (let* ((params (gglayer-params layer)) (labf (%gg-col frame "label")) (colf (%gg-aes-fn gb layer frame "colour" "black")) (sizef (%gg-aes-fn gb layer frame "size" 3.9))
         (nx (getf params :nudge-x 0.0)) (ny (getf params :nudge-y 0.0)) (out nil))
    (unless labf (error "GEOM-TEXT needs a label aesthetic: (aes :label \"name\")"))
    (dolist (i idx)
      (when (%gg-finite-xy frame i)
        (setq out (cons (list (%gg-label-string (aref labf i)) (%gg-px-x panel (+ (aref (df-col frame "x") i) nx)) (%gg-px-y panel (+ (aref (df-col frame "y") i) ny))
                              (funcall colf i) (* 2.9 (funcall sizef i)))
                        out))))
    (reverse out)))

(defun %gg-draw-texts (cv gb layer frame panel idx)
  (let* ((params (gglayer-params layer)) (hj (getf params :hjust 0.5)) (vj (getf params :vjust 0.5)))
    (dolist (it (%gg-text-items gb layer frame panel idx))
      (destructuring-bind (str x y col size) it
        (let ((ch (gg-text-height size)))
          (gc-text cv x (- y (* (- 0.5 vj) ch)) str :size size :color col :anchor (cond ((< hj 0.25) :start) ((> hj 0.75) :end) (t :middle))))))))

(defun %gg-dir (d i j)
  "The sign (1 or -1) of the offset D of label I from J; nearly equal positions are told apart by their numbers so they separate."
  (cond ((> d 0.5) 1) ((< d -0.5) -1) ((< i j) -1) (t 1)))

(defun %gg-repel (items panel)
  "Positions for the labels ITEMS (string px py colour size) that keep them apart and off the points: a list of (cx cy w h) per item."
  (let* ((n (length items)) (px (make-array n)) (py (make-array n)) (cx (make-array n)) (cy (make-array n)) (w (make-array n)) (h (make-array n))
         (x0 (gpanel-x panel)) (x1 (+ (gpanel-x panel) (gpanel-w panel))) (y0 (gpanel-y panel)) (y1 (+ (gpanel-y panel) (gpanel-h panel))) (pad 3.0) (prad 5.0))
    (loop for it in items for i from 0
          do (setf (aref px i) (second it) (aref py i) (third it)
                   (aref w i) (+ (gg-text-width (first it) (fifth it)) 2.0) (aref h i) (+ (gg-text-height (fifth it)) 2.0)
                   (aref cx i) (second it) (aref cy i) (- (third it) (+ prad (/ (+ (gg-text-height (fifth it)) 2.0) 2)))))
    (dotimes (iter 600)
      (let ((moved 0.0) (fx (make-array n :initial-element 0.0)) (fy (make-array n :initial-element 0.0)))
        (dotimes (i n)
          ;; repel from the other labels
          (dotimes (j n)
            (unless (= i j)
              (let* ((dx (- (aref cx i) (aref cx j))) (dy (- (aref cy i) (aref cy j)))
                     (ox (- (/ (+ (aref w i) (aref w j)) 2) (abs dx) (- pad))) (oy (- (/ (+ (aref h i) (aref h j)) 2) (abs dy) (- pad))))
                (when (and (> ox 0) (> oy 0))
                  (when (and (< (abs dx) 0.01) (< (abs dy) 0.01)) (setq dx (if (evenp (+ i j)) 0.5 -0.5) dy (if (evenp i) 0.5 -0.5)))
                  ;; push along the axis of least overlap
                  (if (< ox oy)
                      (setf (aref fx i) (+ (aref fx i) (* 0.5 ox (%gg-dir dx i j))))
                      (setf (aref fy i) (+ (aref fy i) (* 0.5 oy (%gg-dir dy i j)))))))))
          ;; repel from every point
          (dotimes (j n)
            (let* ((dx (- (aref cx i) (aref px j))) (dy (- (aref cy i) (aref py j)))
                   (ox (- (+ (/ (aref w i) 2) prad pad) (abs dx))) (oy (- (+ (/ (aref h i) 2) prad pad) (abs dy))))
              (when (and (> ox 0) (> oy 0))
                (when (and (< (abs dx) 0.01) (< (abs dy) 0.01)) (setq dy -0.5))
                ;; a label squeezed against the top or bottom edge must move sideways instead
                (let ((edge-y (or (<= (- (aref cy i) (/ (aref h i) 2)) (+ y0 1)) (>= (+ (aref cy i) (/ (aref h i) 2)) (- y1 1)))))
                  (if (or (< ox oy) (and (not edge-y) nil))
                      (setf (aref fx i) (+ (aref fx i) (* 0.5 ox (if (>= dx 0) 1 -1))))
                      (if edge-y
                          (setf (aref fx i) (+ (aref fx i) (* 0.5 ox (if (>= dx 0) 1 -1))))
                          (setf (aref fy i) (+ (aref fy i) (* 0.5 oy (if (>= dy 0) 1 -1))))))))))
          ;; a weak pull back toward the own point
          (let ((k (if (< iter 250) 0.02 0.0)))
            (setf (aref fx i) (+ (aref fx i) (* k (- (aref px i) (aref cx i)))) (aref fy i) (+ (aref fy i) (* k (- (aref py i) (aref cy i)))))))
        (dotimes (i n)
          (let ((nx (+ (aref cx i) (aref fx i))) (ny (+ (aref cy i) (aref fy i))))
            (setq nx (max (+ x0 (/ (aref w i) 2)) (min (- x1 (/ (aref w i) 2)) nx)) ny (max (+ y0 (/ (aref h i) 2)) (min (- y1 (/ (aref h i) 2)) ny)))
            (setq moved (max moved (abs (- nx (aref cx i))) (abs (- ny (aref cy i)))))
            (setf (aref cx i) nx (aref cy i) ny)))
        (when (< moved 0.05) (return))))
    (loop for i from 0 below n collect (list (aref cx i) (aref cy i) (aref w i) (aref h i)))))

(defun %gg-draw-text-repel (cv gb layer frame panel idx)
  (let* ((items (%gg-text-items gb layer frame panel idx)) (pos (%gg-repel items panel)) (bgc (getf (gglayer-params layer) :bg-colour (%gg-bg gb)))
         (seg (gg-color (getf (gglayer-params layer) :segment-colour "grey50"))))
    ;; segments first, then labels on top of them
    (loop for it in items for p in pos
          do (destructuring-bind (cx cy w h) p
               (let* ((px (second it)) (py (third it)) (nx (max (- cx (/ w 2)) (min (+ cx (/ w 2)) px))) (ny (max (- cy (/ h 2)) (min (+ cy (/ h 2)) py)))
                      (d (sqrt (+ (expt (- nx px) 2) (expt (- ny py) 2)))))
                 (when (> d 6.0) (gc-line cv px py nx ny :color seg :width 1)))))
    (loop for it in items for p in pos
          do (destructuring-bind (str x y col size) it
               (declare (ignore x y))
               (when bgc (dolist (d '((1 . 0) (-1 . 0) (0 . 1) (0 . -1) (1 . 1) (-1 . -1) (1 . -1) (-1 . 1)))
                           (gc-text cv (+ (first p) (car d)) (+ (second p) (cdr d)) str :size size :color bgc :anchor :middle)))
               (gc-text cv (first p) (second p) str :size size :color col :anchor :middle)))))

(defun %gg-draw-segments (cv gb layer frame panel idx)
  (let ((colf (%gg-aes-fn gb layer frame "colour" "black")) (lw (%gg-lw (getf (gglayer-params layer) :linewidth 0.5))))
    (dolist (i idx)
      (let ((x (aref (df-col frame "x") i)) (y (aref (df-col frame "y") i)) (xe (aref (df-col frame "xend") i)) (ye (aref (df-col frame "yend") i)))
        (when (and (%gg-finite-p x) (%gg-finite-p y) (%gg-finite-p xe) (%gg-finite-p ye))
          (gc-line cv (%gg-px-x panel x) (%gg-px-y panel y) (%gg-px-x panel xe) (%gg-px-y panel ye) :color (funcall colf i) :width lw))))))

(defun %gg-draw-tiles (cv gb layer frame panel idx)
  (let* ((fillf (%gg-aes-fn gb layer frame "fill" "grey50")) (params (gglayer-params layer))
         (w (or (getf params :width) (%gg-resolution (coerce (df-col frame "x") 'list)))) (h (or (getf params :height) (%gg-resolution (coerce (df-col frame "y") 'list)))))
    (dolist (i idx)
      (when (%gg-finite-xy frame i)
        (let* ((x (aref (df-col frame "x") i)) (y (aref (df-col frame "y") i))
               (l (%gg-px-x panel (- x (/ w 2)))) (r (%gg-px-x panel (+ x (/ w 2)))) (b (%gg-px-y panel (- y (/ h 2)))) (tp (%gg-px-y panel (+ y (/ h 2)))))
          (gc-rect cv (min l r) (min tp b) (+ 0.5 (abs (- r l))) (+ 0.5 (abs (- b tp))) :fill (funcall fillf i)))))))

(defun %gg-draw-layer (cv gb layer frame)
  "Draw LAYER, whose computed frame is FRAME, into every panel."
  (let ((geom (gglayer-geom layer)))
    (dolist (panel (gbuilt-panel-objects gb))
      (let* ((idx (if (and (%gg-has frame "PANEL") (> (df-nrow frame) 0))
                      (loop for i from 0 below (df-nrow frame) when (eql (aref (df-col frame "PANEL") i) (gpanel-index panel)) collect i)
                      nil)))
        (with-gcanvas-clip (cv (gpanel-x panel) (gpanel-y panel) (gpanel-w panel) (gpanel-h panel))
          (case geom
            (:point (%gg-draw-points cv gb layer frame panel idx))
            (:line (%gg-draw-lines cv gb layer frame panel idx t))
            (:path (%gg-draw-lines cv gb layer frame panel idx nil))
            (:col (%gg-draw-cols cv gb layer frame panel idx))
            (:boxplot (%gg-draw-boxplots cv gb layer frame panel idx))
            (:errorbar (%gg-draw-errorbars cv gb layer frame panel idx))
            (:pointrange (%gg-draw-pointranges cv gb layer frame panel idx))
            (:smooth (%gg-draw-smooth cv gb layer frame panel idx))
            (:ribbon (%gg-draw-ribbon cv gb layer frame panel idx nil))
            (:area (%gg-draw-ribbon cv gb layer frame panel idx t))
            ((:hline :vline :abline) (%gg-draw-reflines cv gb layer frame panel idx geom))
            (:text (%gg-draw-texts cv gb layer frame panel idx))
            (:text-repel (%gg-draw-text-repel cv gb layer frame panel idx))
            (:segment (%gg-draw-segments cv gb layer frame panel idx))
            (:tile (%gg-draw-tiles cv gb layer frame panel idx))
            (t (error "Unknown geom ~S" geom))))))))

;;; ---- legends ----------------------------------------------------------------------------------------------------------------

(defstruct (glegend (:constructor %make-glegend) (:copier nil)) title aes scale kind levels w h)

(defun %gg-legend-entries (gb)
  "The legends of the plot: one per scale used by a layer, colour and fill merged when they show the same thing."
  (let ((entries nil) (bsz (getf (gbuilt-theme gb) :base-size)))
    (dolist (pair (remove-if (lambda (pr) (member (%gg-norm-key (car pr)) (getf (gbuilt-theme gb) :hide-legends))) (gbuilt-scales gb)))
      (let* ((aes (car pair)) (s (cdr pair)) (title (%gg-title-of gb aes))
             (used (some (lambda (l f) (and (gglayer-show-legend l) (%gg-has f aes))) (gbuilt-layers gb) (gbuilt-frames gb))))
        (when used
          (let* ((discrete (eq (gscale-kind s) :discrete))
                 (levels (if discrete (gg-scale-levels s) nil))
                 (twin (find-if (lambda (e) (and (equal (glegend-title e) title) discrete (eq (glegend-kind e) :discrete) (equal (glegend-levels e) levels)
                                                 (not (member aes (glegend-aes e) :test #'string=))))
                                entries)))
            (if twin
                (setf (glegend-aes twin) (append (glegend-aes twin) (list aes)))
                (setq entries (append entries (list (%make-glegend :title title :aes (list aes) :scale s :kind (if discrete :discrete :continuous) :levels levels)))))))))
    (let* ((tsz (* bsz 0.85)) (th (gg-text-height tsz)) (key 16))
      (dolist (e entries)
        (let* ((title-w (if (glegend-title e) (gg-text-width (glegend-title e) bsz) 0)) (title-h (if (glegend-title e) (+ (gg-text-height bsz) 5) 0)) (s (glegend-scale e)))
          (cond ((eq (glegend-kind e) :discrete)
                 (let ((maxlab (reduce #'max (mapcar (lambda (lv) (gg-text-width (%gg-label-string lv) tsz)) (glegend-levels e)) :initial-value 0)))
                   (setf (glegend-w e) (max title-w (+ key 6 maxlab)) (glegend-h e) (+ title-h (* (length (glegend-levels e)) (+ (max key th) 3))))))
                ((member "size" (glegend-aes e) :test #'string=)
                 (let* ((d (gg-scale-domain s)) (bks (gg-nice-breaks (first d) (second d) 4)) (labs (gg-format-numbers bks))
                        (maxlab (reduce #'max (mapcar (lambda (l) (gg-text-width l tsz)) labs) :initial-value 0)))
                   (setf (glegend-w e) (max title-w (+ 26 6 maxlab)) (glegend-h e) (+ title-h (* (max 1 (length bks)) 24)))))
                (t (let* ((d (gg-scale-domain s)) (bks (gg-nice-breaks (first d) (second d) 4)) (labs (gg-format-numbers bks))
                          (maxlab (reduce #'max (mapcar (lambda (l) (gg-text-width l tsz)) labs) :initial-value 0)))
                     (setf (glegend-w e) (max title-w (+ key 6 maxlab)) (glegend-h e) (+ title-h 100))))))))
    entries))

(defun %gg-draw-key (cv gb e level x y size)
  "Draw the key of LEVEL of legend E in the SIZE x SIZE square with top left X, Y."
  (let* ((s (glegend-scale e)) (cx (+ x (/ size 2.0))) (cy (+ y (/ size 2.0))) (bg (%gg-bg gb)) (any nil))
    (loop for l in (gbuilt-layers gb) for f in (gbuilt-frames gb)
          do (when (and (gglayer-show-legend l) (some (lambda (a) (%gg-has f a)) (glegend-aes e)))
               (setq any t)
               (flet ((val (aes default)
                        (cond ((member aes (glegend-aes e) :test #'string=) (gg-scale-map s level))
                              ((not (eq (getf (gglayer-params l) (%gg-norm-key aes) :unset) :unset)) (getf (gglayer-params l) (%gg-norm-key aes)))
                              (t default))))
                 (case (gglayer-geom l)
                   (:point (%gg-draw-point cv cx cy (val "shape" 16) (* 1.5 (let ((v (val "size" 1.5))) (if (realp v) v 1.5))) (val "colour" "black") (val "fill" "white") bg))
                   ((:line :path :hline :vline :abline :smooth :segment) (gc-line cv x cy (+ x size) cy :color (val "colour" (if (eq (gglayer-geom l) :smooth) "#3366FF" "black")) :width 2))
                   (:text (gc-text cv cx cy "a" :color (val "colour" "black") :anchor :middle :size 10))
                   (t (gc-rect cv (+ x 1) (+ y 1) (- size 2) (- size 2) :fill (val "fill" (if (eq (gglayer-geom l) :boxplot) "white" "grey35")) :stroke (val "colour" nil)))))))
    (unless any (gc-rect cv (+ x 1) (+ y 1) (- size 2) (- size 2) :fill (gg-scale-map s level)))))

(defun %gg-draw-legend (cv gb e x y)
  "Draw legend E with its top left at X, Y."
  (let* ((bsz (getf (gbuilt-theme gb) :base-size)) (tsz (* bsz 0.85)) (th (gg-text-height tsz)) (key 16) (ink (getf (gbuilt-theme gb) :text-colour))
         (s (glegend-scale e)) (yy y))
    (when (glegend-title e)
      (gc-text cv x (+ yy (/ (gg-text-height bsz) 2)) (glegend-title e) :size bsz :color ink)
      (setq yy (+ yy (gg-text-height bsz) 5)))
    (cond ((eq (glegend-kind e) :discrete)
           (dolist (lv (glegend-levels e))
             (%gg-draw-key cv gb e lv x yy key)
             (gc-text cv (+ x key 6) (+ yy (/ key 2.0)) (%gg-label-string lv) :size tsz :color ink)
             (setq yy (+ yy (max key th) 3))))
          ((member "size" (glegend-aes e) :test #'string=)
           (let* ((d (gg-scale-domain s)) (bks (gg-nice-breaks (first d) (second d) 4)) (labs (gg-format-numbers bks)))
             (loop for b in bks for lab in labs
                   do (let ((sz (gg-scale-map s (funcall (nth-value 1 (gg-trans (gscale-trans s))) b))))
                        (gc-circle cv (+ x 13) (+ yy 11) (* 1.5 sz) :fill "grey35")
                        (gc-text cv (+ x 32) (+ yy 11) lab :size tsz :color ink)
                        (setq yy (+ yy 24))))))
          (t (let* ((d (gg-scale-domain s)) (lo (first d)) (hi (second d)) (h 90) (nstrip 45) (fn (nth-value 1 (gg-trans (gscale-trans s)))))
               (dotimes (k nstrip)
                 (let* ((f (- 1.0 (/ (+ k 0.5) nstrip))) (v (funcall fn (+ lo (* f (- hi lo))))))
                   (gc-rect cv x (+ yy (* k (/ h nstrip))) key (+ 0.6 (/ h nstrip)) :fill (gg-scale-map s v))))
               (let* ((bks (gg-nice-breaks lo hi 4)))
                 (loop for b in bks for lab in (gg-format-numbers bks)
                       do (let ((yb (- (+ yy h) (* h (/ (- b lo) (if (= hi lo) 1.0 (- hi lo)))))))
                            (gc-line cv x yb (+ x 3) yb :color "white" :width 1)
                            (gc-line cv (+ x key -3) yb (+ x key) yb :color "white" :width 1)
                            (gc-text cv (+ x key 6) yb lab :size tsz :color ink)))))))))

;;; ---- layout and drawing ------------------------------------------------------------------------------------------------------

(defun gbuilt-panel-objects (gb) (gbuilt-panels gb))

(defun %gg-panel-label (gb p)
  (let* ((facet (gbuilt-facet gb)) (key (second p)) (txt (format nil "~{~A~^, ~}" (mapcar #'%gg-label-string key))))
    (if (and facet (ggfacet-labeller facet)) (funcall (ggfacet-labeller facet) txt) txt)))

(defun gg-wrap-text (string size maxw &optional bold)
  "STRING broken into lines of at most MAXW pixels at text SIZE (in bold if BOLD): at spaces where it can, inside a word where it must."
  (let ((lines nil) (cur ""))
    (flet ((wid (s) (gg-text-width s size bold)))
      (dolist (w (cl::%split-string string #\Space))
        (loop while (> (wid w) maxw)
              do (when (> (length cur) 0) (setq lines (cons cur lines) cur ""))
                 (let ((n 1))
                   (loop while (and (< n (length w)) (<= (wid (subseq w 0 (+ n 1))) maxw)) do (setq n (+ n 1)))
                   (when (>= n (length w)) (return))
                   (setq lines (cons (subseq w 0 n) lines) w (subseq w n))))
        (cond ((= (length cur) 0) (setq cur w))
              ((<= (wid (cl::%string-concat cur " " w)) maxw) (setq cur (cl::%string-concat cur " " w)))
              (t (setq lines (cons cur lines) cur w)))))
    (reverse (if (> (length cur) 0) (cons cur lines) (or lines (list ""))))))

(defun %gg-plot-size (plot width height)
  "(values width height): the sizes given, else the plot's own (GG-SIZE), else *GG-DEFAULT-SIZE* (GG-DEFAULT-SIZE), else 640 x 420."
  (let ((sz (or (getf (ggplot-theme plot) :size) *gg-default-size*)))
    (values (or width (first sz) 640) (or height (second sz) 420))))

(defun %gg-lines-h (lines size) (* (length lines) (+ 2 (gg-text-height size))))

(defun %gg-x-tick-lines (panel pw size)
  "The x axis tick labels of PANEL as a list of (tick . lines): on a discrete axis a label wider than its slot is wrapped (at spaces where it can), so
neighbouring labels do not run into each other; on a continuous axis every label is one line."
  (let* ((ticks (gg-scale-ticks (gpanel-xs panel)))
         (discrete (eq (gscale-kind (gpanel-xs panel)) :discrete))
         (slot (and discrete ticks (- (/ pw (max 1 (length (gg-scale-levels (gpanel-xs panel))))) 6))))
    (mapcar (lambda (tk) (cons tk (if slot (gg-wrap-text (cdr tk) size slot) (list (cdr tk))))) ticks)))

(defun gg-draw (plot &key width height)
  "Draw PLOT on a new GCANVAS of WIDTH x HEIGHT pixels (default: the plot's GG-SIZE, else 640 x 420) and return the canvas."
  (multiple-value-bind (width height) (%gg-plot-size plot width height)
  (let* ((gb (gg-build plot)) (th (gbuilt-theme gb)) (bsz (getf th :base-size)) (facet (gbuilt-facet gb))
         (cv (make-gcanvas width height (getf th :background)))
         (ink (getf th :text-colour)) (atxt (* bsz 0.85)) (margin 10) (gap 10)
         (title (%gg-title-of gb "title")) (subtitle (%gg-title-of gb "subtitle")) (caption (%gg-title-of gb "caption"))
         (xtitle (%gg-title-of gb "x")) (ytitle (%gg-title-of gb "y"))
         (panels-spec (gbuilt-panels gb)) (np (length panels-spec))
         (nrow (1+ (reduce #'max (mapcar #'third panels-spec)))) (ncol (1+ (reduce #'max (mapcar #'fourth panels-spec))))
         (free-x (and facet (member (ggfacet-scales facet) '(:free :free-x)))) (free-y (and facet (member (ggfacet-scales facet) '(:free :free-y))))
         (legend-pos (getf th :legend-position)) (legends (if (eq legend-pos :none) nil (%gg-legend-entries gb)))
         (full-w (- width (* 2 margin)))
         (title-lines (and title (gg-wrap-text title (* bsz 1.25) full-w t))) (title-h (if title (+ 4 (%gg-lines-h title-lines (* bsz 1.25))) 0))
         (subtitle-lines (and subtitle (gg-wrap-text subtitle bsz full-w))) (sub-h (if subtitle (+ 2 (%gg-lines-h subtitle-lines bsz)) 0))
         (cap-h (if caption (+ (gg-text-height (* bsz 0.8)) 6) 0))
         ;; the y axis title is turned to read upwards, left of the axis: it takes width, not height, and wraps to the height of the plot
         (ytitle-lines (and ytitle (gg-wrap-text ytitle bsz (* 0.8 (- height (* 2 margin))))))
         (ytitle-w (if ytitle (+ 3 (%gg-lines-h ytitle-lines bsz)) 0)) (ytitle-h 0)
         (xtitle-lines (and xtitle (gg-wrap-text xtitle bsz full-w))) (xtitle-h (if xtitle (+ 6 (%gg-lines-h xtitle-lines bsz)) 0))
         (xtick-h (+ 7 (gg-text-height atxt)))
         (rstrip-w (if (and facet (eq (ggfacet-kind facet) :grid) (ggfacet-row-vars facet))
                       (+ 10 (reduce #'max (mapcar (lambda (p) (gg-text-width (%gg-panel-label gb (list 0 (subseq (second p) 0 (length (ggfacet-row-vars facet)))))  atxt)) panels-spec))) 0))
         (side-w (if (and legends (member legend-pos '(:right :left))) (+ 16 (reduce #'max (mapcar #'glegend-w legends))) 0))
         (top-leg-h (if (and legends (member legend-pos '(:top :bottom))) (+ 14 (reduce #'max (mapcar #'glegend-h legends))) 0))
         (panels nil))
    ;; the panel objects with their scales and which of them show axes
    (dolist (p panels-spec)
      (let* ((i (first p)) (r (third p)) (c (fourth p))
             (below (find-if (lambda (q) (and (= (third q) (+ r 1)) (= (fourth q) c))) panels-spec)))
        (setq panels (append panels (list (%make-gpanel :index i :key (second p) :row r :col c :xs (aref (gbuilt-xscales gb) i) :ys (aref (gbuilt-yscales gb) i)
                                                         :show-x (or free-x (null below)) :show-y (or free-y (= c 0))
                                                         :label (%gg-panel-label gb p)))))))
    (setf (gbuilt-panels gb) panels)
    ;; axis sizes
    (let* ((yw (make-array ncol :initial-element 0)) (xh (make-array nrow :initial-element 0)))
      (dolist (p panels)
        (when (gpanel-show-y p)
          (setf (aref yw (gpanel-col p)) (max (aref yw (gpanel-col p))
                                              (+ 9 (reduce #'max (mapcar (lambda (tk) (gg-text-width (cdr tk) atxt)) (gg-scale-ticks (gpanel-ys p))) :initial-value 0)))))
        (when (gpanel-show-x p) (setf (aref xh (gpanel-row p)) xtick-h)))
      (let* ((total-yw (reduce #'+ yw))
             (avail-w (- width (* 2 margin) ytitle-w total-yw (* (- ncol 1) gap) rstrip-w side-w))
             (pw (max 20 (/ avail-w ncol)))
             ;; the x axis is as high as its labels need: discrete labels wrap to the width of their slot
             (xrows (progn (dolist (p panels)
                             (when (gpanel-show-x p)
                               (setf (aref xh (gpanel-row p))
                                     (+ 7 (* (reduce #'max (mapcar (lambda (e) (length (cdr e))) (%gg-x-tick-lines p pw atxt)) :initial-value 1)
                                             (+ 1 (gg-text-height atxt)))))))
                           t))
             (total-xh (reduce #'+ xh))
             (strip-label (lambda (p) (if (eq (and facet (ggfacet-kind facet)) :grid)
                                          (%gg-panel-label gb (list 0 (nthcdr (length (ggfacet-row-vars facet)) (gpanel-key p))))
                                          (gpanel-label p))))
             (strip-n (if (and facet (or (eq (ggfacet-kind facet) :wrap) (ggfacet-col-vars facet)))
                          (reduce #'max (mapcar (lambda (p) (length (gg-wrap-text (funcall strip-label p) atxt (- pw 8))))
                                                (if (eq (ggfacet-kind facet) :wrap) panels (remove-if-not (lambda (p) (= (gpanel-row p) 0)) panels)))
                                  :initial-value 1)
                          0))
             (strip-h (if (> strip-n 0) (+ 6 (* strip-n (+ 1 (gg-text-height atxt)))) 0))
             (avail-h (- height (* 2 margin) title-h sub-h cap-h ytitle-h xtitle-h top-leg-h total-xh (* nrow strip-h) (* (- nrow 1) gap)))
             (ph (max 20 (/ avail-h nrow)))
             (top (+ margin title-h sub-h ytitle-h (if (eq legend-pos :top) top-leg-h 0)))
             (left (+ margin ytitle-w (if (eq legend-pos :left) side-w 0))))
        (dolist (p panels)
          (let ((r (gpanel-row p)) (c (gpanel-col p)))
            (setf (gpanel-w p) pw (gpanel-h p) ph
                  (gpanel-x p) (+ left (loop for j from 0 to c sum (aref yw j)) (* c (+ pw gap)))
                  (gpanel-y p) (+ top (* (+ r 1) strip-h) (* r ph) (loop for j from 0 below r sum (aref xh j)) (* r gap)))))
        (let ((x-left (+ left (aref yw 0))) (x-right (+ left total-yw (* ncol pw) (* (- ncol 1) gap))) (y-bottom (+ top (* nrow strip-h) (* nrow ph) total-xh (* (- nrow 1) gap))))
          ;; titles
          (flet ((lines-at (lines x y0 size color anchor bold)
                   (loop for l in lines for k from 0
                         do (gc-text cv x (+ y0 (* k (+ 2 (gg-text-height size))) (/ (gg-text-height size) 2)) l :size size :color color :anchor anchor :bold bold))))
            (lines-at title-lines margin margin (* bsz 1.25) ink :start t)
            (lines-at subtitle-lines margin (+ margin title-h) bsz "grey50" :start nil)
            (let ((yx (+ margin (if (eq legend-pos :left) side-w 0))) (yc (/ (+ top (- y-bottom total-xh)) 2.0)))
              (loop for l in ytitle-lines for k from 0
                    do (gc-text cv (+ yx (* k (+ 2 (gg-text-height bsz))) (/ (gg-text-height bsz) 2.0)) yc l :size bsz :color ink :anchor :middle :angle 90)))
            (lines-at xtitle-lines (/ (+ x-left x-right) 2) (+ y-bottom 3) bsz ink :middle nil))
          (when caption (gc-text cv (- width margin) (- height margin (/ cap-h 2)) caption :size (* bsz 0.8) :color "grey50" :anchor :end))
          ;; panels
          (dolist (p panels)
            (let ((x (gpanel-x p)) (y (gpanel-y p)) (w (gpanel-w p)) (h (gpanel-h p)) (xt (gg-scale-ticks (gpanel-xs p))) (yt (gg-scale-ticks (gpanel-ys p))))
              (when (getf th :panel-background) (gc-rect cv x y w h :fill (getf th :panel-background)))
              (when (getf th :grid-major)
                (dolist (tk xt) (let ((px (%gg-px-x p (car tk)))) (gc-line cv px y px (+ y h) :color (getf th :grid-major) :width 1)))
                (dolist (tk yt) (let ((py (%gg-px-y p (car tk)))) (gc-line cv x py (+ x w) py :color (getf th :grid-major) :width 1))))
              ;; strips
              (when (and facet (> strip-h 0) (or (eq (ggfacet-kind facet) :wrap) (= (gpanel-row p) 0)))
                (let ((lines (gg-wrap-text (funcall strip-label p) atxt (- w 8))))
                  (when (getf th :strip-background) (gc-rect cv x (- y strip-h) w strip-h :fill (getf th :strip-background)))
                  (loop for l in lines for k from 0
                        do (gc-text cv (+ x (/ w 2)) (+ (- y strip-h) 3 (* k (+ 1 (gg-text-height atxt))) (/ (gg-text-height atxt) 2.0)) l
                                    :size atxt :color (getf th :strip-text) :anchor :middle))))
              (when (and facet (> rstrip-w 0) (= (gpanel-col p) (- ncol 1)))
                (when (getf th :strip-background) (gc-rect cv (+ x w 1) y (- rstrip-w 1) h :fill (getf th :strip-background)))
                (gc-text cv (+ x w 6) (+ y (/ h 2)) (%gg-panel-label gb (list 0 (subseq (gpanel-key p) 0 (length (ggfacet-row-vars facet))))) :size atxt :color (getf th :strip-text)))))
          ;; layers
          (loop for l in (gbuilt-layers gb) for f in (gbuilt-frames gb) do (%gg-draw-layer cv gb l f))
          ;; borders, axes
          (dolist (p panels)
            (let ((x (gpanel-x p)) (y (gpanel-y p)) (w (gpanel-w p)) (h (gpanel-h p)))
              (when (getf th :panel-border) (gc-rect cv x y w h :stroke (getf th :panel-border) :stroke-width 1))
              (when (getf th :axis-line)
                (gc-line cv x (+ y h) (+ x w) (+ y h) :color (getf th :axis-line) :width 1) (gc-line cv x y x (+ y h) :color (getf th :axis-line) :width 1))
              (when (gpanel-show-x p)
                (dolist (e (%gg-x-tick-lines p w atxt))
                  (let ((px (%gg-px-x p (car (car e)))))
                    (gc-line cv px (+ y h) px (+ y h 4) :color (getf th :axis-ticks) :width 1)
                    (loop for l in (cdr e) for k from 0
                          do (gc-text cv px (+ y h 7 (* k (+ 1 (gg-text-height atxt))) (/ (gg-text-height atxt) 2)) l :size atxt :color ink :anchor :middle)))))
              (when (gpanel-show-y p)
                (dolist (tk (gg-scale-ticks (gpanel-ys p)))
                  (let ((py (%gg-px-y p (car tk))))
                    (gc-line cv (- x 4) py x py :color (getf th :axis-ticks) :width 1)
                    (gc-text cv (- x 6) py (cdr tk) :size atxt :color ink :anchor :end))))))
          ;; legends
          (when legends
            (case legend-pos
              ((:right :left)
               (let ((lx (if (eq legend-pos :right) (- width margin side-w -16) margin)) (ly (+ top (* 0.15 (- (* nrow ph) 0)))) (cursor nil))
                 (setq cursor (+ top 4))
                 (dolist (e legends) (%gg-draw-legend cv gb e lx cursor) (setq cursor (+ cursor (glegend-h e) 14)))
                 ly))
              (t (let ((lx x-left) (ly (if (eq legend-pos :top) (+ margin title-h sub-h ytitle-h 2) (- height margin cap-h top-leg-h -6))))
                   (dolist (e legends) (%gg-draw-legend cv gb e lx ly) (setq lx (+ lx (glegend-w e) 28))))))))))
    cv)))

;;; ---- output ---------------------------------------------------------------------------------------------------------------------

(defparameter *gg-screen-cols* 76
  "How many terminal cells wide a plot is shown on screen when no size is asked for (graph-pca and the other GRAPH-* plots are about this wide).")

(defun %gg-auto-scale (width height)
  "The factor by which a WIDTH x HEIGHT plot is enlarged to fill *GG-SCREEN-COLS* terminal cells (never below 1, never past 1600 x 1000 pixels)."
  (max 1 (min (/ (* *gg-screen-cols* *cell-pixel-width*) width) (/ 1600.0 width) (/ 1000.0 height))))

(defun gg-render (plot &key width height scale)
  "Draw PLOT as a picture and return it as a GRAPH (what the Listener and notebooks show as an image; GRAPH-IMAGE is the IMAGE).
WIDTH and HEIGHT are the size in pixels, SCALE a factor applied to both.  With none of them the plot is drawn at its own size
(GG-SIZE, else 640 x 420) enlarged to about *GG-SCREEN-COLS* terminal cells wide, like the GRAPH-* plots, whatever the terminal's cell size."
  (multiple-value-bind (w h) (%gg-plot-size plot width height)
    (let* ((s (or scale (if (or width height) 1 (%gg-auto-scale w h))))
           (img (gg-raster (gg-draw plot :width w :height h) :scale s))
           (pw (image-width img)) (ph (image-height img)))
      (cl::%make-graph :kind :gg :image img :cols (ceiling pw *cell-pixel-width*) :rows (ceiling ph *cell-pixel-height*)
                       :pcols (ceiling pw *cell-pixel-width*) :prows (ceiling ph *cell-pixel-height*) :text (format nil "~A" plot)))))

(defun gg-svg-string (plot &key width height)
  "PLOT as the text of an SVG document."
  (gg-svg (gg-draw plot :width width :height height)))

(defun ggsave (path plot &key width height (scale 1))
  "Write PLOT to the file PATH: SVG (a scalable drawing) when the name ends in .svg, otherwise PNG of WIDTH x HEIGHT pixels (default the plot's
size, 640 x 420) times SCALE.  Returns PATH."
  (let ((p (if (stringp path) path (princ-to-string path))))
    (if (and (>= (length p) 4) (string-equal (subseq p (- (length p) 4)) ".svg"))
        (with-open-file (s p :direction :output :if-exists :supersede) (write-string (gg-svg-string plot :width width :height height) s))
        (cl::write-png-file p (graph-image (gg-render plot :width width :height height :scale scale))))
    path))

(defmethod print-object ((p ggplot) stream)
  (if (and (cl::%stream-terminal-p stream) (cl::%kitty-like-p ""))
      (let ((g (gg-render p))) (draw-image (graph-image g) :stream stream :cols (graph-cols g) :rows (graph-rows g)))
      (format stream "#<GGPLOT ~D layer~:P>" (length (ggplot-layers p)))))

(defmethod present-graphically ((p ggplot) stream)
  (let ((g (gg-render p))) (draw-image (graph-image g) :stream stream :cols (graph-cols g) :rows (graph-rows g)) t))

(define-presentation-type 'ggplot '(t))
