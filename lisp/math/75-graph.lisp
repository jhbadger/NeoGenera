;;;; 75-graph.lisp -- graphs drawn as images.
;;;;
;;;; GRAPH-SCATTER, GRAPH-LINE, GRAPH-FUNCTION, GRAPH-HISTOGRAM and GRAPH-HEATMAP return a GRAPH: a picture of
;;;; the data in pixels, with the title, the numbers of the axes and their labels drawn into the picture itself (in
;;;; the margins around the plot, drawn from outlines of Liberation Sans as in the grammar of graphics), so that it is one self-contained
;;;; image wherever it goes: the screen, a saved notebook, an HTML page or a PDF.  In the window system on a terminal that shows images (kitty,
;;;; Ghostty: see DETECT-GRAPHICS) a graph returned to the Listener, or shown with SHOW-PLOT, is drawn as that
;;;; picture; everywhere else it prints as the corresponding text plot (PLOT-SCATTER, ...), so the same code
;;;; works on any terminal.

(in-package :cl)

(defstruct (graph (:constructor %make-graph) (:copier nil))
  kind title image cols rows xmin xmax ymin ymax xlabel ylabel text pcols prows test redraw rotate)
;;; COLS and ROWS are the cells the whole picture covers, margins included; PCOLS and PROWS those of the plot inside it.
;;; TEST is the result (an HTEST) of the test whose p-value the picture shows, if any.
;;; REDRAW, for a 3-D graph, is a function of a rotation (rx ry rz, in degrees) that draws the same scene again and returns the new
;;; graph; ROTATE is the rotation this one was drawn with.  Both are NIL for the other graphs.

(defmethod print-object ((g graph) stream)
  (if (and (%stream-terminal-p stream) (%kitty-like-p ""))
      (draw-image (graph-image g) :stream stream :cols (graph-cols g) :rows (graph-rows g))
      (write-string (graph-text g) stream)))

(defparameter *graph-colors* (list (rgb 31 119 180) (rgb 255 127 14) (rgb 44 160 44) (rgb 214 39 40) (rgb 148 103 189))
  "Colours of the data series of graphs, in order.")

(defun %rgb-parts (c) (let ((v (%color-bits c))) (values (floor v 65536) (mod (floor v 256) 256) (mod v 256))))
(defun %mix (a b f)
  (multiple-value-bind (r1 g1 b1) (%rgb-parts a)
    (multiple-value-bind (r2 g2 b2) (%rgb-parts b)
      (rgb (round (+ r1 (* f (- r2 r1)))) (round (+ g1 (* f (- g2 g1)))) (round (+ b1 (* f (- b2 b1))))))))
(defun %theme-rgb (key default) (let ((c (tc key))) (if (>= c #x1000000) c default)))

(defstruct (gbox (:constructor %make-gbox (x y w h)) (:copier nil)) x y w h)   ; the plot's rectangle in pixels

(defun %graph-canvas (cols rows title xlabel ylabel xmin xmax ymin ymax &key xticks legend note)
  "A blank graph image for a plot of COLS x ROWS cells, at the terminal's cell resolution (at most 1600 x 1000 pixels), with
margins around the plot that already hold the TITLE, the numbers of the axes (the ranges XMIN to XMAX and YMIN to YMAX) and the
labels XLABEL and YLABEL.  XTICKS, a list of (position . text) with the position a fraction of the plot's width, replaces the x range
by texts centred under those places (the names of the groups of a box plot).  LEGEND, a list of (name . colour), is
drawn to the right of the plot, a coloured dot and the name on each row.  NOTE, a string such as the result of a test, is written at
the top right, in the row of the title.  Returns (values image plot-box total-cols total-rows)."
  (let* ((lo (%short-num ymin)) (hi (%short-num ymax)) (labw (max (length lo) (length hi)))
         (ml (+ labw 2)) (mt (if (or title note) 1 0)) (mb (if (or xlabel ylabel) 2 1))
         (xline (format nil "~A~A" (or xlabel "") (if ylabel (format nil "   (y: ~A)" ylabel) "")))
         ;; the picture is at least as wide as its plot and as the text that goes under or over it
         (mr (if legend (+ 3 (min 24 (reduce #'max (mapcar (lambda (e) (length (car e))) legend)))) 0))
         (tcols (max (+ ml cols mr) (+ ml (length (or title "")) (if (and title note) 2 0) (length (or note ""))) (+ ml (length xline))))
         (trows (+ mt rows mb))
         (w (* tcols *cell-pixel-width*)) (h (* trows *cell-pixel-height*)) (k (min 1 (/ 1600 w) (/ 1000 h)))
         (bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))) (dim (%mix bg ink 0.75))
         (img (make-image (max 8 (round (* w k))) (max 8 (round (* h k))) bg))
         (cw (* 1.0 *cell-pixel-width* k)) (ch (* 1.0 *cell-pixel-height* k)) (xlo (%short-num xmin)) (xhi (%short-num xmax)))
    ;; text is drawn from outlines (GG's font, see 75-gg-font.lisp; the GG package is defined later, so its functions are looked up when called), sized by the terminal's cell height; X is where it starts, centres or ends (ANCHOR),
    ;; ROW the terminal row whose middle it is centred on
    (flet ((text (x row string color &optional bold (anchor :start))
             (funcall (find-symbol "%GR-TEXT-EM" "GG") img x (* (+ row 0.5) ch) string (* 0.62 ch) color anchor bold 0 nil))
           (twidth (string) (funcall (find-symbol "%GG-EM-WIDTH" "GG") string (* 0.62 ch) nil)))
      (when title (text (* ml cw) 0 title ink t))
      (when note (text (* (max (+ ml cols) (+ ml (length (or title "")) (if title 2 0) (length note))) cw) 0 note ink nil :end))
      (text (* (+ labw 1) cw) mt hi dim nil :end)
      (text (* (+ labw 1) cw) (+ mt rows -1) lo dim nil :end)
      (if xticks
          (dolist (tk xticks)
            (let* ((str (cdr tk)) (centre (+ (* ml cw) (* (car tk) cols cw))) (hw (* 0.5 (twidth str))))
              (text (max hw (min (- (image-width img) hw) centre)) (+ mt rows) str dim nil :middle)))
          (progn (text (* ml cw) (+ mt rows) xlo dim)
                 (text (* (+ ml cols) cw) (+ mt rows) xhi dim nil :end)))
      (when (or xlabel ylabel) (text (* ml cw) (+ mt rows 1) xline dim))
      (when legend
        (let ((shown (min (length legend) (max 1 rows))) (r 0))
          (dolist (e legend)
            (when (< r shown)
              (if (and (= r (- shown 1)) (> (length legend) shown))
                  (text (* (+ ml cols 2.25) cw) (+ mt r) "..." dim)
                  (let ((name (let ((n (car e))) (if (> (length n) 24) (subseq n 0 24) n))))
                    (image-disc img (* (+ ml cols 1.5) cw) (* (+ mt r 0.5) ch) (* 0.23 ch) (cdr e))
                    (text (* (+ ml cols 2.25) cw) (+ mt r) name ink))))
            (setq r (+ r 1))))))
    (values img (%make-gbox (* ml cw) (* mt ch) (* cols cw) (* rows ch)) tcols trows)))

(defun %graph-frame (img box)
  "Light grid lines at the quarters and a frame around the plot rectangle BOX of IMG."
  (let* ((x0 (gbox-x box)) (y0 (gbox-y box)) (w (gbox-w box)) (h (gbox-h box))
         (ink (%theme-rgb :fg (rgb 20 20 20))) (bg (%theme-rgb :bg (rgb 255 255 255))) (grid (%mix bg ink 0.12)))
    (dotimes (i 5)
      (let ((x (+ x0 (* (- w 1) (/ i 4)))) (y (+ y0 (* (- h 1) (/ i 4)))) (c (if (or (= i 0) (= i 4)) (%mix bg ink 0.45) grid)))
        (image-line img x y0 x (+ y0 (- h 1)) c 1)
        (image-line img x0 y (+ x0 (- w 1)) y c 1)))
    img))

(defun %graph-mapper (box xmin xmax ymin ymax)
  "A function from data (x, y) to pixels (values px py) in the plot rectangle BOX."
  (let* ((x0 (gbox-x box)) (y0 (gbox-y box)) (w (gbox-w box)) (h (gbox-h box)) (pad (max 4 (* 0.04 (min w h))))
         (sx (/ (- w (* 2 pad)) (if (= xmax xmin) 1 (- xmax xmin)))) (sy (/ (- h (* 2 pad)) (if (= ymax ymin) 1 (- ymax ymin)))))
    (lambda (x y) (values (+ x0 pad (* sx (- x xmin))) (- (+ y0 h) pad (* sy (- y ymin)))))))

(defun %make-xy-graph (kind xs ys width height title xlabel ylabel draw text)
  (multiple-value-bind (xmin xmax) (%data-range xs)
    (multiple-value-bind (ymin ymax) (%data-range ys)
      (multiple-value-bind (img box tcols trows) (%graph-canvas width height title xlabel ylabel xmin xmax ymin ymax)
        (%graph-frame img box)
        (funcall draw img (%graph-mapper box xmin xmax ymin ymax))
        (%make-graph :kind kind :title title :image img :cols tcols :rows trows :pcols width :prows height
                     :xmin xmin :xmax xmax :ymin ymin :ymax ymax :xlabel xlabel :ylabel ylabel :text text)))))

(defun graph-scatter (x y &key (width 60) (height 16) title xlabel ylabel (color (first *graph-colors*)) (radius nil))
  "A scatter graph of Y against X, drawn in pixels where the terminal can (else it prints as PLOT-SCATTER)."
  (let ((xs (%seq->list x)) (ys (%seq->list y)))
    (%make-xy-graph :scatter xs ys width height title xlabel ylabel
                    (lambda (img map)
                      (let ((r (or radius (max 2 (/ (min *cell-pixel-width* *cell-pixel-height*) 3.5)))))
                        (loop for a in xs for b in ys do (multiple-value-bind (px py) (funcall map a b) (image-disc img px py r color)))))
                    (plot-scatter xs ys :width width :height height :title title :xlabel xlabel :ylabel ylabel))))

(defun graph-line (x y &key (width 60) (height 16) title xlabel ylabel (color (first *graph-colors*)) (thickness 2))
  "A line graph of Y against X (points joined in the order given)."
  (let ((xs (%seq->list x)) (ys (%seq->list y)))
    (%make-xy-graph :line xs ys width height title xlabel ylabel
                    (lambda (img map)
                      (image-polyline img (loop for a in xs for b in ys collect (multiple-value-bind (px py) (funcall map a b) (cons px py)))
                                      color thickness))
                    (plot-line xs ys :width width :height height :title title :xlabel xlabel :ylabel ylabel))))

(defun graph-function (f lo hi &key (points 300) (width 60) (height 16) title (color (first *graph-colors*)))
  "A line graph of the function F over [LO, HI]."
  (let* ((xs (loop for i from 0 below points collect (+ lo (* (- hi lo) (/ i (- points 1.0)))))) (ys (mapcar f xs)))
    (graph-line xs ys :width width :height height :title title :color color)))

(defun graph-histogram (data &key (bins 10) (width 60) (height 16) title (color (first *graph-colors*)))
  "A histogram of DATA as vertical bars (in text, as PLOT-HISTOGRAM)."
  (multiple-value-bind (counts edges) (histogram-counts data bins)
    (let ((mx (max 1 (reduce #'max (coerce counts 'list)))))
      (multiple-value-bind (img box tcols trows) (%graph-canvas width height title nil nil (aref edges 0) (aref edges bins) 0 mx)
        (%graph-frame img box)
        (let ((map (%graph-mapper box (aref edges 0) (aref edges bins) 0 mx)) (edge (%mix color (rgb 0 0 0) 0.35)))
          (dotimes (i bins)
            (multiple-value-bind (x0 y0) (funcall map (aref edges i) (aref counts i))
              (multiple-value-bind (x1 y1) (funcall map (aref edges (+ i 1)) 0)
                (when (> (aref counts i) 0)
                  (image-fill-rect img (+ x0 1) y0 (max 1 (- x1 x0 2)) (- y1 y0) color)
                  (image-line img (+ x0 1) y0 (- x1 1) y0 edge 1))))))
        (%make-graph :kind :histogram :title title :image img :cols tcols :rows trows :pcols width :prows height
                     :xmin (aref edges 0) :xmax (aref edges bins) :ymin 0 :ymax mx :text (plot-histogram data :bins bins :title title))))))

(defun %boxplot-stats (data whisker)
  "(values q1 median q3 lowest-whisker highest-whisker outliers) of the numbers in DATA.  The whiskers reach the furthest data within
WHISKER times the interquartile range of the box (NIL: to the extremes, and there are no outliers); the outliers are what lies beyond."
  (let* ((v (sort (copy-list (remove nil (%seq->list data))) #'<))
         (q1 (quantile v 0.25)) (med (quantile v 0.5)) (q3 (quantile v 0.75)) (iqr (- q3 q1))
         (lo-fence (if whisker (- q1 (* whisker iqr)) (first v))) (hi-fence (if whisker (+ q3 (* whisker iqr)) (car (last v))))
         (inside (remove-if (lambda (x) (or (< x lo-fence) (> x hi-fence))) v)))
    (values q1 med q3 (if inside (first inside) q1) (if inside (car (last inside)) q3)
            (remove-if (lambda (x) (and (>= x lo-fence) (<= x hi-fence))) v))))

(defun graph-boxplot (groups &key labels (width 60) (height 16) title xlabel ylabel (whisker 1.5) (colors *graph-colors*) (p-value t))
  "Box plots of GROUPS (a list of data sequences) side by side, upright: each box spans the quartiles with a line at the median,
whiskers reach the furthest data within WHISKER times the interquartile range (NIL: to the extremes) and the points beyond are
drawn as dots.  LABELS name the groups under their boxes.  Drawn in pixels where the terminal can (else it prints as PLOT-BOXPLOT,
which lies the boxes on their side).  With several groups the p-value of a test that they differ is written at the top right:
Mann-Whitney for two groups, one-way ANOVA for more; P-VALUE NIL leaves it out (it may also be the result of such a test, to show
that one).  GRAPH-TEST is the test shown."
  (let* ((gs (mapcar (lambda (g) (remove nil (%seq->list g))) groups)) (n (length gs)))
    (when (= n 0) (error "GRAPH-BOXPLOT needs at least one group of data"))
    (dolist (g gs) (when (null g) (error "GRAPH-BOXPLOT: a group has no data")))
    (let ((names (or labels (loop for i from 1 to n collect (format nil "~D" i)))) (all (apply #'append gs)))
      (multiple-value-bind (ymin ymax) (%data-range all)
        (let* ((maxc (max 1 (floor width n)))
               (test (cond ((htest-p p-value) p-value) (p-value (%boxplot-test gs))))
               (ticks (loop for nm in names for i from 0
                            collect (cons (/ (+ i 0.5) n) (let ((str (format nil "~A" nm))) (if (> (length str) maxc) (subseq str 0 maxc) str))))))
          (multiple-value-bind (img box tcols trows)
              (%graph-canvas width height title xlabel ylabel 0.5 (+ n 0.5) ymin ymax :xticks ticks
                             :note (and test (%test-note test)))
            (%graph-frame img box)
            (let* ((map (%graph-mapper box 0 1 ymin ymax)) (slot (/ (gbox-w box) n)) (bw (min (* 0.55 slot) 120)) (i 0)
                   (bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20)))
                   (dot (max 3 (/ (min *cell-pixel-width* *cell-pixel-height*) 2.8))))
              (flet ((yat (v) (nth-value 1 (funcall map 0 v))))
                (dolist (g gs)
                  (let* ((color (nth (mod i (length colors)) colors)) (fill (%mix color bg 0.6)) (edge (%mix color (rgb 0 0 0) 0.35))
                         (cx (+ (gbox-x box) (* (+ i 0.5) slot))) (left (- cx (/ bw 2))) (right (+ cx (/ bw 2))))
                    (multiple-value-bind (q1 med q3 low high outliers) (%boxplot-stats g whisker)
                      (let ((yq1 (yat q1)) (yq3 (yat q3)) (ymed (yat med)) (ylo (yat low)) (yhi (yat high)) (cap (/ bw 4)))
                        (image-line img cx yq3 cx yhi edge 1) (image-line img cx yq1 cx ylo edge 1)             ; whiskers
                        (image-line img (- cx cap) yhi (+ cx cap) yhi edge 1) (image-line img (- cx cap) ylo (+ cx cap) ylo edge 1)
                        (image-fill-rect img (round left) (round yq3) (max 1 (round bw)) (max 1 (round (- yq1 yq3))) fill)   ; the box
                        (image-line img left yq3 right yq3 edge 1) (image-line img left yq1 right yq1 edge 1)
                        (image-line img left yq3 left yq1 edge 1) (image-line img right yq3 right yq1 edge 1)
                        (image-line img left ymed right ymed ink 2)                                            ; the median
                        (dolist (o outliers) (image-disc img cx (yat o) dot edge))))
                    (setq i (+ i 1)))))
              (%make-graph :kind :boxplot :title title :image img :cols tcols :rows trows :pcols width :prows height
                           :xmin 0.5 :xmax (+ n 0.5) :ymin ymin :ymax ymax :xlabel xlabel :ylabel ylabel :test test
                           :text (plot-boxplot gs :labels labels :title title :p-value test)))))))))

(defparameter *graph-category-colors*
  (list (rgb 31 119 180) (rgb 255 127 14) (rgb 44 160 44) (rgb 214 39 40) (rgb 148 103 189)
        (rgb 140 86 75) (rgb 227 119 194) (rgb 127 127 127) (rgb 188 189 34) (rgb 23 190 207))
  "Colours of the groups of a graph that tells groups apart by colour, in order (they repeat after ten).")

(defun graph-pca (data &key color-by columns (scale t) (x 1) (y 2) title (width 60) (height 16) (colors *graph-category-colors*)
                       (p-value t) (permutations 999) (seed 1))
  "A scatter graph of the scores of principal components X and Y (counted from 1) of DATA, a data frame, a matrix or the result of
PCA, with lines through zero and the share of the variance each component holds on the axes.  COLOR-BY, the name of a column of
the data frame (such as \"Species\") or a sequence with a value for every row, colours the points of each group, with a legend
to the right of the plot, and the p-value of a PERMANOVA of the groups (see PERMANOVA; all the components are used, not just the two
shown, and PERMUTATIONS and SEED make it repeatable) at the top right; P-VALUE NIL leaves it out.  GRAPH-TEST is the test shown.
COLUMNS and SCALE are those of PCA.  Drawn in pixels where the terminal can, else it prints as PLOT-PCA."
  (multiple-value-bind (p labels groups) (%pca-resolve data columns scale color-by)
    (let* ((sc (pca-scores p)) (xs (coerce (matrix-col sc (%pca-index p x)) 'list)) (ys (coerce (matrix-col sc (%pca-index p y)) 'list))
           (xlabel (%pca-label p x)) (ylabel (%pca-label p y))
           (legend (when labels (loop for gname in groups for i from 0 collect (cons gname (nth (mod i (length colors)) colors)))))
           (test (%pca-test p labels groups p-value permutations seed)))
      (multiple-value-bind (xmin xmax) (%data-range xs)
        (multiple-value-bind (ymin ymax) (%data-range ys)
          (multiple-value-bind (img box tcols trows) (%graph-canvas width height title xlabel ylabel xmin xmax ymin ymax :legend legend :note (and test (%test-note test)))
            (%graph-frame img box)
            (let* ((map (%graph-mapper box xmin xmax ymin ymax)) (dot (max 3 (/ (min *cell-pixel-width* *cell-pixel-height*) 3.2)))
                   (bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))) (zero (%mix bg ink 0.3)))
              (when (< xmin 0 xmax)
                (multiple-value-bind (px py0) (funcall map 0 ymin) (declare (ignore py0))
                  (image-line img px (gbox-y box) px (+ (gbox-y box) (gbox-h box) -1) zero 1)))
              (when (< ymin 0 ymax)
                (multiple-value-bind (px0 py) (funcall map xmin 0) (declare (ignore px0))
                  (image-line img (gbox-x box) py (+ (gbox-x box) (gbox-w box) -1) py zero 1)))
              (loop for a in xs for b in ys for i from 0
                    do (let ((color (if labels (cdr (assoc (nth i labels) legend :test #'string=)) (first colors))))
                         (multiple-value-bind (px py) (funcall map a b) (image-disc img px py dot color)))))
            (%make-graph :kind :pca :title title :image img :cols tcols :rows trows :pcols width :prows height
                         :xmin xmin :xmax xmax :ymin ymin :ymax ymax :xlabel xlabel :ylabel ylabel :test test
                         :text (plot-pca p :color-by labels :x x :y y :title title :width width :height height :p-value test))))))))

(defun graph-pcoa (data &key color-by columns (method :euclidean) distances (x 1) (y 2) title (width 60) (height 16)
                         (colors *graph-category-colors*) (p-value t) (permutations 999) (seed 1))
  "A scatter graph of axes X and Y (counted from 1) of the principal coordinate analysis of DATA (see PCOA and PLOT-PCOA), drawn as
GRAPH-PCA draws components: COLOR-BY colours the groups, with a legend and the p-value of a PERMANOVA of them on the same distances."
  (multiple-value-bind (p groups) (%pcoa-for-plot data columns method distances color-by)
    (graph-pca p :color-by groups :x x :y y :title title :width width :height height :colors colors
                 :p-value p-value :permutations permutations :seed seed)))

(defun graph-dendrogram (data &key k (linkage :average) (method :euclidean) columns distances labels title (width 60) (height 16)
                               (colors *graph-category-colors*))
  "A dendrogram of the hierarchical clustering of DATA (the result of HCLUST, or data to cluster: see PLOT-DENDROGRAM), upright: the
observations along the bottom, named there when their labels fit, and each join as high as the distance at which it was made.
With K the tree is cut into K groups: the branches of each are drawn in a colour of their own, named in a legend, and a dashed line
marks the cut.  Drawn in pixels where the terminal can, else it prints as PLOT-DENDROGRAM."
  (let* ((h (%dendrogram-tree data k linkage method columns distances labels "GRAPH-DENDROGRAM"))
         (n (hclust-nobs h)) (merges (hclust-merges h)) (hmax (let ((m (reduce #'max (hclust-heights h)))) (if (> m 0) m 1.0)))
         (groups (and k (cut-tree h :k k)))
         (legend (and k (loop for g from 1 to k collect (cons (format nil "group ~D" g) (nth (mod (- g 1) (length colors)) colors)))))
         (leaf-names (map 'list (lambda (i) (aref (hclust-labels h) i)) (hclust-order h)))
         (fits (<= (* n (reduce #'max (mapcar #'length leaf-names))) (- width n)))
         (ticks (if fits
                    (loop for l in leaf-names for i from 0 collect (cons (/ (+ i 0.5) n) l))
                    (list (cons 0 ""))))
         (xlabel (format nil "~A linkage, ~A distances" (string-capitalize (%linkage-name (hclust-linkage h))) (%distance-name (hclust-method h)))))
    (multiple-value-bind (img box tcols trows) (%graph-canvas width height title xlabel "height" 0 (- n 1) 0 hmax :xticks ticks :legend legend)
      (multiple-value-bind (pos ht) (%dendrogram-layout h)
        (let* ((bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))) (slot (/ (gbox-w box) n))
               (px (lambda (node) (+ (gbox-x box) (* (+ (aref pos node) 0.5) slot))))
               (pad (max 4 (* 0.04 (gbox-h box))))
               (py (lambda (v) (- (+ (gbox-y box) (gbox-h box)) pad (* (/ v hmax) (- (gbox-h box) pad pad)))))
               (first-leaf (make-array (+ n n -1))))
          (dotimes (i n) (setf (aref first-leaf i) i))
          (loop for m across merges for j from 0 do (setf (aref first-leaf (+ n j)) (aref first-leaf (car m))))
          (let ((cut (and k (%hclust-cut-height h k))))
            (when cut
              (let ((y (funcall py cut)) (x0 (gbox-x box)) (x1 (+ (gbox-x box) (gbox-w box) -1)) (dash 6))
                (loop for x from x0 below x1 by (* 2 dash)
                      do (image-line img x y (min x1 (+ x dash)) y (%mix bg ink 0.45) 1))))
            (loop for m across merges for j from 0
                  do (let* ((node (+ n j)) (color (if (and k (< j (- n k))) (cdr (nth (- (aref groups (aref first-leaf node)) 1) legend)) ink))
                            (y (funcall py (aref ht node))) (thick (if (> slot 6) 2 1)))
                       (dolist (child (list (car m) (cdr m)))
                         (let ((cx (funcall px child)))
                           (image-line img cx (funcall py (aref ht child)) cx y color thick)))
                       (image-line img (funcall px (car m)) y (funcall px (cdr m)) y color thick))))
          (%make-graph :kind :dendrogram :title title :image img :cols tcols :rows trows :pcols width :prows height
                       :xmin 0 :xmax (- n 1) :ymin 0 :ymax hmax :xlabel xlabel :ylabel "height"
                       :text (plot-dendrogram h :k k :title title :width width)))))))

(defun %viridis (f)
  "A colour from dark blue (0) through green to yellow (1)."
  (let* ((stops (list (rgb 68 1 84) (rgb 59 82 139) (rgb 33 145 140) (rgb 94 201 98) (rgb 253 231 37)))
         (f (max 0 (min 1 f))) (i (min 3 (floor (* f 4)))))
    (%mix (nth i stops) (nth (+ i 1) stops) (- (* f 4) i))))

(defun graph-heatmap (m &key (width nil) (height nil) title)
  "A heatmap of the matrix M, coloured from dark blue (smallest) to yellow (largest)."
  (let* ((nr (matrix-rows m)) (nc (matrix-cols m))
         (width (or width (min 80 (max 10 (* 2 nc))))) (height (or height (min 40 (max 4 nr))))
         (data (coerce (matrix-data m) 'list)) (lo (reduce #'min data)) (hi (reduce #'max data)) (span (if (= lo hi) 1 (- hi lo)))
         (xlabel (format nil "scale: ~A (blue) to ~A (yellow)" (%short-num lo) (%short-num hi))))
    (multiple-value-bind (img box tcols trows) (%graph-canvas width height title xlabel nil 1 nc nr 1)
      (let ((cw (/ (gbox-w box) nc)) (ch (/ (gbox-h box) nr)))
        (dotimes (i nr)
          (dotimes (j nc)
            (image-fill-rect img (round (+ (gbox-x box) (* j cw))) (round (+ (gbox-y box) (* i ch))) (+ (round cw) 1) (+ (round ch) 1)
                             (%viridis (/ (- (mref m i j) lo) span))))))
      (%make-graph :kind :heatmap :title title :image img :cols tcols :rows trows :pcols width :prows height
                   :xmin 1 :xmax nc :ymin nr :ymax 1 :xlabel xlabel :text (plot-heatmap m :title title)))))

;;; ---- showing graphs ------------------------------------------------------------------------------------------

(defun %draw-graph (g out)
  "Draw graph G on the pane stream OUT: its picture, rows of cells, the title and the labels of the axes being part of it."
  (let ((rows (graph-rows g)) (cols (graph-cols g)))
    (fresh-line out)
    (dotimes (r rows)
      (draw-image-row out (graph-image g) r cols rows)
      (terpri out))
    g))

(defvar *graphs-as-pictures* nil
  "True to show graphs on a window pane as pictures even where the terminal cannot draw images (they are then drawn in half blocks):
RUN-NOTEBOOK binds it, as a notebook run without a terminal must keep its graphs as pictures to save and export them.")

(defmethod present-graphically ((g graph) stream)
  (when (or (eq *graphics* :kitty) *graphs-as-pictures*) (%draw-graph g stream) t))

(define-presentation-type 'graph '(t))
