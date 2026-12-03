;;;; 75-graph.lisp -- graphs drawn as images.
;;;;
;;;; GRAPH-SCATTER, GRAPH-LINE, GRAPH-FUNCTION, GRAPH-HISTOGRAM and GRAPH-HEATMAP return a GRAPH: a picture of
;;;; the data in pixels, with the title, the numbers of the axes and their labels drawn into the picture itself (in
;;;; the margins around the plot, with the built-in bitmap font of IMAGE-TEXT), so that it is one self-contained
;;;; image wherever it goes: the screen, a saved notebook, an HTML page or a PDF.  In the window system on a terminal that shows images (kitty,
;;;; Ghostty: see DETECT-GRAPHICS) a graph returned to the Listener, or shown with SHOW-PLOT, is drawn as that
;;;; picture; everywhere else it prints as the corresponding text plot (PLOT-SCATTER, ...), so the same code
;;;; works on any terminal.

(in-package :cl)

(defstruct (graph (:constructor %make-graph) (:copier nil))
  kind title image cols rows xmin xmax ymin ymax xlabel ylabel text pcols prows)
;;; COLS and ROWS are the cells the whole picture covers, margins included; PCOLS and PROWS those of the plot inside it.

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

(defun %graph-canvas (cols rows title xlabel ylabel xmin xmax ymin ymax)
  "A blank graph image for a plot of COLS x ROWS cells, at the terminal's cell resolution (at most 1600 x 1000 pixels), with
margins around the plot that already hold the TITLE, the numbers of the axes (the ranges XMIN to XMAX and YMIN to YMAX) and the
labels XLABEL and YLABEL.  Returns (values image plot-box total-cols total-rows)."
  (let* ((lo (%short-num ymin)) (hi (%short-num ymax)) (labw (max (length lo) (length hi)))
         (ml (+ labw 2)) (mt (if title 1 0)) (mb (if (or xlabel ylabel) 2 1))
         (xline (format nil "~A~A" (or xlabel "") (if ylabel (format nil "   (y: ~A)" ylabel) "")))
         ;; the picture is at least as wide as its plot and as the text that goes under or over it
         (tcols (max (+ ml cols) (+ ml (length (or title ""))) (+ ml (length xline)))) (trows (+ mt rows mb))
         (w (* tcols *cell-pixel-width*)) (h (* trows *cell-pixel-height*)) (k (min 1 (/ 1600 w) (/ 1000 h)))
         (bg (%theme-rgb :bg (rgb 255 255 255))) (ink (%theme-rgb :fg (rgb 20 20 20))) (dim (%mix bg ink 0.75))
         (img (make-image (max 8 (round (* w k))) (max 8 (round (* h k))) bg))
         (cw (* 1.0 *cell-pixel-width* k)) (ch (* 1.0 *cell-pixel-height* k)) (xlo (%short-num xmin)) (xhi (%short-num xmax)))
    (flet ((text (x row string color &optional bold) (image-text img (round x) (round (* row ch)) string color :cell-width cw :cell-height ch :bold bold)))
      (when title (text (* ml cw) 0 title ink t))
      (text (* (- (+ labw 1) (length hi)) cw) mt hi dim)
      (text (* (- (+ labw 1) (length lo)) cw) (+ mt rows -1) lo dim)
      (text (* ml cw) (+ mt rows) xlo dim)
      (text (* (+ ml (- cols (length xhi))) cw) (+ mt rows) xhi dim)
      (when (or xlabel ylabel) (text (* ml cw) (+ mt rows 1) xline dim)))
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

(defmethod present-graphically ((g graph) stream)
  (when (eq *graphics* :kitty) (%draw-graph g stream) t))

(define-presentation-type 'graph '(t))
