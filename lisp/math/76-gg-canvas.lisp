;;;; 76-gg-canvas.lisp -- the drawing layer of the grammar of graphics: colours, text metrics, a display list, and two
;;;; renderers for it (pixels, and SVG).
;;;;
;;;; A plot is first drawn into a GCANVAS, which only records what to draw (rectangles, lines, polygons, circles and text, each
;;;; with the clip rectangle in force).  GG-RASTER replays the list onto an IMAGE (anti-aliased lines and discs, the built-in bitmap
;;;; font: this is what the terminal, a notebook or a PNG file shows) and GG-SVG replays it as a vector drawing (scalable, with a
;;;; real font, for papers and the web).  Because both read the same list, a plot looks the same in either, and layout code never
;;;; needs to know which one it is writing to.  Coordinates are pixels, y growing downwards.

(in-package :cl)

;;; The grammar of graphics lives in its own package, GG, so that its internal helpers (%gg-..., the structure accessors, the scale and layout
;;; machinery) stay out of the general namespace.  The functions a user calls are exported from GG, and the last file of the group
;;; (79-gg-volcano.lisp) imports exactly those into COMMON-LISP, where every general-use function lives, so they work unqualified everywhere.
(defpackage :gg
  (:use :common-lisp)
  (:export
   #:ggplot #:ggplot-p #:gg+ #:aes #:labs #:xlab #:ylab #:ggtitle #:theme #:guides #:gg-size #:gg-default-size #:theme-minimal #:theme-gray
   #:theme-bw #:theme-classic #:theme-dark #:facet-wrap #:facet-grid #:stat-summary #:xlim #:ylim #:gg-render #:gg-draw
   #:gg-svg-string #:ggsave #:gg-raster #:gg-svg #:gg-color #:gg-color-hex #:gg-mix #:gg-volcano #:gcanvas #:make-gcanvas
   #:with-gcanvas-clip #:gc-rect #:gc-line #:gc-polyline #:gc-polygon #:gc-circle #:gc-text #:geom-point #:geom-jitter
   #:geom-line #:geom-path #:geom-col #:geom-bar #:geom-histogram #:geom-density #:geom-boxplot #:geom-errorbar #:geom-smooth
   #:geom-hline #:geom-vline #:geom-abline #:geom-text #:geom-text-repel #:geom-segment #:geom-tile #:geom-ribbon #:geom-area
   #:scale-x-continuous #:scale-y-continuous #:scale-x-discrete #:scale-y-discrete #:scale-x-log10 #:scale-y-log10
   #:scale-x-reverse #:scale-y-reverse #:scale-colour-manual #:scale-color-manual #:scale-fill-manual #:scale-colour-discrete
   #:scale-color-discrete #:scale-fill-discrete #:scale-colour-gradient #:scale-color-gradient #:scale-fill-gradient
   #:scale-colour-gradient2 #:scale-color-gradient2 #:scale-fill-gradient2 #:scale-colour-viridis #:scale-color-viridis
   #:scale-fill-viridis #:scale-size #:scale-size-manual #:scale-shape-manual))

(in-package :gg)


;;; ---- colours --------------------------------------------------------------------------------------------------------------

(defparameter *gg-color-names*
  '(("black" 0 0 0) ("white" 255 255 255) ("red" 255 0 0) ("green" 0 255 0) ("blue" 0 0 255) ("yellow" 255 255 0)
    ("orange" 255 165 0) ("purple" 160 32 240) ("brown" 165 42 42) ("pink" 255 192 203) ("cyan" 0 255 255) ("magenta" 255 0 255)
    ("grey" 190 190 190) ("gray" 190 190 190) ("darkgreen" 0 100 0) ("darkblue" 0 0 139) ("darkred" 139 0 0) ("steelblue" 70 130 180)
    ("firebrick" 178 34 34) ("tomato" 255 99 71) ("gold" 255 215 0) ("navy" 0 0 128) ("skyblue" 135 206 235) ("salmon" 250 128 114)
    ("orchid" 218 112 214) ("tan" 210 180 140) ("forestgreen" 34 139 34) ("royalblue" 65 105 225) ("darkorange" 255 140 0)
    ("coral" 255 127 80) ("turquoise" 64 224 208) ("violet" 238 130 238) ("maroon" 176 48 96) ("lightblue" 173 216 230))
  "Colour names GG-COLOR understands (R's values), besides #RRGGBB, #RGB and greyNN / grayNN.")

(defun %gg-hex-digit (c) (digit-char-p c 16))

(defun gg-color (c)
  "The colour C as the integer RGB makes: C may be that integer already, a string \"#RRGGBB\" or \"#RGB\", a name from
*GG-COLOR-NAMES*, or greyNN / grayNN (NN from 0 to 100, as in R: \"grey80\" is light grey).  NIL, \"NA\" and \"transparent\"
give NIL: no colour."
  (cond ((null c) nil)
        ((integerp c) (if (>= c #x1000000) c (+ #x1000000 c)))
        ((keywordp c) (gg-color (string-downcase (symbol-name c))))
        ((stringp c)
         (let ((s (string-downcase c)))
           (cond ((member s '("na" "transparent" "none" "") :test #'string=) nil)
                 ((and (char= (char s 0) #\#) (= (length s) 7) (every #'%gg-hex-digit (subseq s 1)))
                  (rgb (parse-integer s :start 1 :end 3 :radix 16) (parse-integer s :start 3 :end 5 :radix 16) (parse-integer s :start 5 :end 7 :radix 16)))
                 ((and (char= (char s 0) #\#) (= (length s) 4) (every #'%gg-hex-digit (subseq s 1)))
                  (rgb (* 17 (digit-char-p (char s 1) 16)) (* 17 (digit-char-p (char s 2) 16)) (* 17 (digit-char-p (char s 3) 16))))
                 ((and (> (length s) 4) (or (string= (subseq s 0 4) "grey") (string= (subseq s 0 4) "gray")) (every #'digit-char-p (subseq s 4)))
                  (let ((v (round (* 2.55 (min 100 (parse-integer s :start 4)))))) (rgb v v v)))
                 (t (let ((e (assoc s *gg-color-names* :test #'string=)))
                      (if e (rgb (second e) (third e) (fourth e)) (error "Unknown colour ~S" c)))))))
        (t (error "Unknown colour ~S" c))))

(defun %gg-hex2 (n) (format nil "~2,'0X" n))
(defun gg-color-hex (c)
  "The colour C (anything GG-COLOR takes) as \"#rrggbb\" text."
  (multiple-value-bind (r g b) (cl::%rgb-parts (gg-color c)) (format nil "#~A~A~A" (%gg-hex2 r) (%gg-hex2 g) (%gg-hex2 b))))

(defun gg-mix (a b f)
  "The colour F of the way from colour A to colour B (0 gives A, 1 gives B)."
  (cl::%mix (gg-color a) (gg-color b) f))

;;; ---- text ---------------------------------------------------------------------------------------------------------------------

;;; Text is drawn from the outlines of Liberation Sans (75-gg-font.lisp, generated by tools/gen-gg-font.py), filled with anti-aliasing: the
;;; same metrics as Helvetica/Arial, which the SVG form names, so layout is the same in both.  Widths come from the glyphs' advances.

(defun gg-text-height (size) "The height in pixels of a line of text of SIZE (about the font size in points)." (max 7 (round (* size 1.45))))
(defun gg-text-em (size) "The em (font size) in pixels of text of SIZE." (* 0.82 (gg-text-height size)))
(defun gg-char-width (size) "The average width in pixels of one character of text of SIZE." (max 3 (round (* (gg-text-em size) 0.56))))

(defvar *ggfont-tables* nil "(regular . bold): hash tables from character code to the glyph (CODE ADVANCE CONTOUR ...).")

(defun %ggfont-table (bold)
  (unless *ggfont-tables*
    (flet ((mk (data) (let ((h (make-hash-table))) (dolist (e data) (setf (gethash (first e) h) e)) h)))
      (setq *ggfont-tables* (cons (mk cl::*ggfont-regular-data*) (mk cl::*ggfont-bold-data*)))))
  (if bold (cdr *ggfont-tables*) (car *ggfont-tables*)))

(defun %ggfont-glyph (ch bold)
  "The glyph of character CH (a question mark for those the font lacks)."
  (let ((tb (%ggfont-table bold)))
    (or (gethash (char-code ch) tb) (gethash 63 tb))))

(defun gg-text-width (string size &optional bold)
  "The width in pixels of STRING at text SIZE (in bold if BOLD), rounded up."
  (let ((sum 0))
    (loop for ch across string do (setq sum (+ sum (second (%ggfont-glyph ch bold)))))
    (ceiling (* sum (/ (gg-text-em size) 1000.0)))))

;;; ---- the display list ------------------------------------------------------------------------------------------------------

(defstruct (gcanvas (:constructor %make-gcanvas (width height background)) (:copier nil)) width height background (items nil) (clip nil))

(defun make-gcanvas (width height &optional (background "white"))
  "An empty drawing WIDTH x HEIGHT pixels on BACKGROUND (a colour, or NIL for transparent in SVG, white in pixels)."
  (%make-gcanvas width height (and background (gg-color background))))

(defun %gc-add (c item) (setf (gcanvas-items c) (cons (cons (gcanvas-clip c) item) (gcanvas-items c))) c)

(defmacro with-gcanvas-clip ((canvas x y w h) &body body)
  "Run BODY with everything drawn on CANVAS clipped to the rectangle X, Y, W, H."
  (let ((old (gensym "CLIP")) (cv (gensym "CANVAS")))
    `(let* ((,cv ,canvas) (,old (gcanvas-clip ,cv)))
       (setf (gcanvas-clip ,cv) (list ,x ,y (+ ,x ,w) (+ ,y ,h)))
       (prog1 (progn ,@body) (setf (gcanvas-clip ,cv) ,old)))))

(defun gc-rect (c x y w h &key fill stroke (stroke-width 1))
  "Record a rectangle with top left X, Y; FILL and STROKE are colours or NIL."
  (%gc-add c (list :rect x y w h (gg-color fill) (gg-color stroke) stroke-width)))
(defun gc-line (c x0 y0 x1 y1 &key (color "black") (width 1) dash)
  "Record a line; DASH is NIL or a list (on off ...) of lengths in pixels."
  (%gc-add c (list :line x0 y0 x1 y1 (gg-color color) width dash)))
(defun gc-polyline (c points &key (color "black") (width 1) dash)
  "Record lines joining POINTS, a list of (x . y)."
  (%gc-add c (list :polyline points (gg-color color) width dash)))
(defun gc-polygon (c points &key fill stroke (stroke-width 1))
  "Record a closed polygon through POINTS, a list of (x . y)."
  (%gc-add c (list :polygon points (gg-color fill) (gg-color stroke) stroke-width)))
(defun gc-circle (c cx cy r &key fill stroke (stroke-width 1))
  "Record a circle of radius R."
  (%gc-add c (list :circle cx cy r (gg-color fill) (gg-color stroke) stroke-width)))
(defun gc-text (c x y string &key (size 11) (color "black") (anchor :start) bold (angle 0))
  "Record STRING at X, Y: Y is the middle of the line of text, X its left end, middle or right end as ANCHOR (:start :middle :end).
ANGLE turns the text counterclockwise about X, Y, in degrees (90 reads upwards, as a y axis title does)."
  (%gc-add c (list :text x y string size (gg-color color) anchor bold angle)))

;;; ---- clipping ------------------------------------------------------------------------------------------------------------------

(defun %gc-clip-line (x0 y0 x1 y1 clip)
  "The part of the segment inside CLIP (x0 y0 x1 y1), as (values ax ay bx by), or NIL when none of it is (Liang-Barsky)."
  (if (null clip)
      (values x0 y0 x1 y1)
      (let* ((xmin (first clip)) (ymin (second clip)) (xmax (third clip)) (ymax (fourth clip))
             (dx (- x1 x0)) (dy (- y1 y0)) (t0 0.0) (t1 1.0) (ok t))
        (flet ((edge (p q) (cond ((= p 0) (when (< q 0) (setq ok nil)))
                                 (t (let ((r (/ q p))) (if (< p 0) (when (> r t1) (setq ok nil)) (when (< r t0) (setq ok nil)))
                                      (when ok (if (< p 0) (when (> r t0) (setq t0 r)) (when (< r t1) (setq t1 r)))))))))
          (edge (- dx) (- x0 xmin)) (edge dx (- xmax x0)) (edge (- dy) (- y0 ymin)) (edge dy (- ymax y0)))
        (if (and ok (<= t0 t1))
            (values (+ x0 (* t0 dx)) (+ y0 (* t0 dy)) (+ x0 (* t1 dx)) (+ y0 (* t1 dy)))
            nil))))

;;; ---- the pixel renderer ------------------------------------------------------------------------------------------------

(defun %gr-dashed (img x0 y0 x1 y1 color width dash)
  (if (null dash)
      (image-line img x0 y0 x1 y1 color width)
      (let* ((len (sqrt (+ (* (- x1 x0) (- x1 x0)) (* (- y1 y0) (- y1 y0))))) (pos 0.0) (i 0) (n (length dash)))
        (when (> len 0)
          (loop while (< pos len)
                do (let* ((seg (max 0.5 (* 1.0 (nth (mod i n) dash)))) (end (min len (+ pos seg))))
                     (when (evenp i)
                       (image-line img (+ x0 (* (/ pos len) (- x1 x0))) (+ y0 (* (/ pos len) (- y1 y0)))
                                   (+ x0 (* (/ end len) (- x1 x0))) (+ y0 (* (/ end len) (- y1 y0))) color width))
                     (setq pos end i (+ i 1))))))))

(defun %gr-fill-polygon (img points color clip)
  "Fill the polygon POINTS ((x . y) ...) by scanlines (even-odd), inside CLIP."
  (let* ((ys (mapcar #'cdr points)) (ymin (floor (reduce #'min ys))) (ymax (ceiling (reduce #'max ys)))
         (pv (coerce points 'vector)) (n (length pv)))
    (when clip (setq ymin (max ymin (ceiling (second clip))) ymax (min ymax (floor (fourth clip)))))
    (setq ymin (max ymin 0) ymax (min ymax (- (image-height img) 1)))
    (loop for y from ymin to ymax
          do (let ((yy (+ y 0.5)) (xs nil))
               (dotimes (i n)
                 (let* ((a (aref pv i)) (b (aref pv (mod (+ i 1) n))) (ya (cdr a)) (yb (cdr b)))
                   (when (or (and (<= ya yy) (< yy yb)) (and (<= yb yy) (< yy ya)))
                     (setq xs (cons (+ (car a) (* (/ (- yy ya) (- yb ya)) (- (car b) (car a)))) xs)))))
               (setq xs (sort xs #'<))
               (loop while (cdr xs)
                     do (let ((xa (car xs)) (xb (cadr xs)))
                          (when clip (setq xa (max xa (first clip)) xb (min xb (third clip))))
                          (when (> xb xa) (image-fill-rect img (round xa) y (max 1 (- (round xb) (round xa))) 1 color))
                          (setq xs (cddr xs))))))))

(defparameter *ggfont-subsamples* 5 "Sub-scanlines per pixel row when filling glyphs (coverage across a row is exact).")

(defun %ggfont-contours (string em bold ox oy ca sa u0)
  "The outlines of STRING as a list of vectors of pixel coordinates #(x0 y0 x1 y1 ...): EM pixels to the em, the baseline origin at OX, OY after
starting U0 pixels along the text, the text direction (CA, -SA) -- cos and sin of the angle -- and glyph 'up' (-SA, -CA)."
  (let ((k (/ em 1000.0)) (u u0) (out nil))
    (loop for ch across string
          do (let ((g (%ggfont-glyph ch bold)))
               (dolist (c (cddr g))
                 (let* ((n (length c)) (v (make-array n)))
                   (loop for i from 0 below n by 2
                         do (let ((gu (+ u (* k (aref c i)))) (gv (* k (aref c (+ i 1)))))
                              (setf (aref v i) (+ ox (* gu ca) (* gv (- sa)))
                                    (aref v (+ i 1)) (+ oy (* gu (- sa)) (* gv (- ca))))))
                   (setq out (cons v out))))
               (setq u (+ u (* k (second g))))))
    out))

(defun %ggfont-add-span (mask w base xa xb s)
  "Add the coverage of the span XA to XB on one sub-scanline to row MASK[BASE ...] of width W (each sub-scanline is worth 1/S)."
  (let ((xa (max xa 0.0)) (xb (min xb (float w))))
    (when (> xb xa)
      (let* ((ia (floor xa)) (ib (floor xb)) (inv (/ 1.0 s)))
        (if (= ia ib)
            (setf (svref mask (+ base ia)) (+ (svref mask (+ base ia)) (* inv (- xb xa))))
            (progn
              (setf (svref mask (+ base ia)) (+ (svref mask (+ base ia)) (* inv (- (+ ia 1) xa))))
              (loop for i from (+ ia 1) below ib do (setf (svref mask (+ base i)) (+ (svref mask (+ base i)) inv)))
              (when (< ib w) (setf (svref mask (+ base ib)) (+ (svref mask (+ base ib)) (* inv (- xb ib)))))))))))

(defun %ggfont-mask (contours bx by w h)
  "The coverage (0 to 1 per pixel, a simple-vector W x H) of the nonzero-winding fill of CONTOURS, whose pixel box starts at BX, BY."
  (let* ((s *ggfont-subsamples*) (mask (make-array (* w h) :initial-element 0.0)) (rows (make-array (* h s) :initial-element nil)) (nrows (* h s)))
    (dolist (c contours)
      (let ((n (length c)))
        (loop for i from 0 below n by 2
              do (let* ((j (mod (+ i 2) n)) (ax (- (aref c i) bx)) (ay (- (aref c (+ i 1)) by)) (bx2 (- (aref c j) bx)) (by2 (- (aref c (+ j 1)) by)))
                   (unless (= ay by2)
                     (let* ((lo (min ay by2)) (hi (max ay by2)) (dir (if (> by2 ay) 1 -1))
                            (k0 (max 0 (ceiling (- (* s lo) 0.5)))) (k1 (min (- nrows 1) (- (ceiling (- (* s hi) 0.5)) 1))))
                       (loop for k from k0 to k1
                             do (let* ((yc (/ (+ k 0.5) s)) (x (+ ax (* (- yc ay) (/ (- bx2 ax) (- by2 ay))))))
                                  (setf (svref rows k) (cons (cons x dir) (svref rows k)))))))))))
    (dotimes (k nrows)
      (let ((xs (svref rows k)))
        (when xs
          (setq xs (sort xs #'< :key #'car))
          (let ((wind 0) (start 0.0) (base (* (floor k s) w)))
            (dolist (e xs)
              (let ((was wind))
                (setq wind (+ wind (cdr e)))
                (cond ((and (= was 0) (/= wind 0)) (setq start (car e)))
                      ((and (/= was 0) (= wind 0)) (%ggfont-add-span mask w base start (car e) s)))))))))
    mask))

(defun %gg-em-width (string em bold)
  "The width in pixels of STRING at EM pixels to the em (not rounded)."
  (let ((sum 0))
    (loop for ch across string do (setq sum (+ sum (second (%ggfont-glyph ch bold)))))
    (* sum (/ em 1000.0))))

(defun %gr-text (img x y string size color anchor bold angle clip)
  "Draw STRING on IMG from outlines, anti-aliased, blending COLOR in by coverage; the display-list :text item's meaning (see GC-TEXT)."
  (%gr-text-em img x y string (gg-text-em size) color anchor bold angle clip))

(defun %gr-text-em (img x y string em color anchor bold angle clip)
  "%GR-TEXT with the font size given as EM pixels (the graphs of 75-graph.lisp use this: their text is sized by terminal cells, not points)."
  (let* ((w (%gg-em-width string em bold))
         (rad (* angle (/ 3.14159265358979 180.0))) (ca (cos rad)) (sa (sin rad))
         (u0 (case anchor (:middle (- (/ w 2.0))) (:end (- w)) (t 0.0)))
         ;; the baseline lies 0.35 em below the middle of the line, as the SVG's dy says
         (ox (+ x (* 0.35 em sa))) (oy (+ y (* 0.35 em ca)))
         (contours (%ggfont-contours string em bold ox oy ca sa u0)))
    (when contours
      (let ((minx 1e9) (maxx -1e9) (miny 1e9) (maxy -1e9))
        (dolist (c contours)
          (loop for i from 0 below (length c) by 2
                do (setq minx (min minx (aref c i)) maxx (max maxx (aref c i)) miny (min miny (aref c (+ i 1))) maxy (max maxy (aref c (+ i 1))))))
        (let* ((x0 (max (floor minx) 0 (if clip (ceiling (first clip)) 0))) (y0 (max (floor miny) 0 (if clip (ceiling (second clip)) 0)))
               (x1 (min (+ (ceiling maxx) 1) (image-width img) (if clip (floor (third clip)) (image-width img))))
               (y1 (min (+ (ceiling maxy) 1) (image-height img) (if clip (floor (fourth clip)) (image-height img))))
               (bw (- x1 x0)) (bh (- y1 y0)))
          (when (and (> bw 0) (> bh 0))
            (let* ((mask (%ggfont-mask contours x0 y0 bw bh)) (bits (cl::%color-bits color))
                   (cr (floor bits 65536)) (cg (mod (floor bits 256) 256)) (cb (mod bits 256)))
              (dotimes (j bh)
                (dotimes (i bw)
                  (let ((cov (svref mask (+ (* j bw) i))))
                    (when (> cov 0.02)
                      (let* ((a (min 1.0 (* cov (- 1.25 (* 0.25 cov)))))      ; a touch of stem darkening, for small text
                             (px (+ x0 i)) (py (+ y0 j)))
                        (if (>= a 0.98)
                            (image-fill-rect img px py 1 1 color)
                            (let* ((old (cl::%color-bits (image-pixel img px py))) (orr (floor old 65536)) (og (mod (floor old 256) 256)) (ob (mod old 256)))
                              (image-fill-rect img px py 1 1
                                               (rgb (round (+ orr (* a (- cr orr)))) (round (+ og (* a (- cg og)))) (round (+ ob (* a (- cb ob))))))))))))))))))))

(defun %gr-item (img bg item)
  (let ((clip (car item)) (it (cdr item)))
    (ecase (car it)
      (:rect (destructuring-bind (x y w h fill stroke sw) (cdr it)
               (let* ((xa (if clip (max x (first clip)) x)) (ya (if clip (max y (second clip)) y))
                      (xb (if clip (min (+ x w) (third clip)) (+ x w))) (yb (if clip (min (+ y h) (fourth clip)) (+ y h))))
                 (when (and fill (> xb xa) (> yb ya))
                   (image-fill-rect img (round xa) (round ya) (max 1 (- (round xb) (round xa))) (max 1 (- (round yb) (round ya))) fill))
                 (when stroke
                   (dolist (s (list (list x y (+ x w) y) (list (+ x w) y (+ x w) (+ y h)) (list (+ x w) (+ y h) x (+ y h)) (list x (+ y h) x y)))
                     (multiple-value-bind (a b c d) (%gc-clip-line (first s) (second s) (third s) (fourth s) clip)
                       (when a (image-line img a b c d stroke sw))))))))
      (:line (destructuring-bind (x0 y0 x1 y1 color width dash) (cdr it)
               (multiple-value-bind (a b c d) (%gc-clip-line x0 y0 x1 y1 clip)
                 (when (and a color) (%gr-dashed img a b c d color width dash)))))
      (:polyline (destructuring-bind (points color width dash) (cdr it)
                   (when color
                     (do ((l points (cdr l))) ((null (cdr l)))
                       (multiple-value-bind (a b c d) (%gc-clip-line (car (car l)) (cdr (car l)) (car (cadr l)) (cdr (cadr l)) clip)
                         (when a (%gr-dashed img a b c d color width dash)))))))
      (:polygon (destructuring-bind (points fill stroke sw) (cdr it)
                  (when (and fill (> (length points) 2)) (%gr-fill-polygon img points fill clip))
                  (when stroke
                    (let ((closed (append points (list (car points)))))
                      (do ((l closed (cdr l))) ((null (cdr l)))
                        (multiple-value-bind (a b c d) (%gc-clip-line (car (car l)) (cdr (car l)) (car (cadr l)) (cdr (cadr l)) clip)
                          (when a (image-line img a b c d stroke sw))))))))
      (:circle (destructuring-bind (cx cy r fill stroke sw) (cdr it)
                 (when (or (null clip) (and (>= cx (- (first clip) 0.5)) (<= cx (+ (third clip) 0.5)) (>= cy (- (second clip) 0.5)) (<= cy (+ (fourth clip) 0.5))))
                   (cond ((and stroke fill) (image-disc img cx cy r stroke) (when (> r sw) (image-disc img cx cy (- r sw) fill)))
                         (fill (image-disc img cx cy r fill))
                         (stroke (image-disc img cx cy r stroke) (when (> r sw) (image-disc img cx cy (- r sw) bg)))))))
      (:text (destructuring-bind (x y string size color anchor bold angle) (cdr it)
               (when color (%gr-text img x y string size color anchor bold angle clip)))))))

(defun %gg-scale-item (item s)
  "ITEM of a display list ((clip . drawing)) with every length multiplied by S: positions, sizes, line widths, dashes and the clip."
  (flet ((pts (l) (mapcar (lambda (p) (cons (* s (car p)) (* s (cdr p)))) l)))
    (let ((clip (car item)) (it (cdr item)))
      (cons (and clip (mapcar (lambda (v) (* s v)) clip))
            (ecase (car it)
              (:rect (destructuring-bind (x y w h fill stroke sw) (cdr it) (list :rect (* s x) (* s y) (* s w) (* s h) fill stroke (* s sw))))
              (:line (destructuring-bind (x0 y0 x1 y1 color width dash) (cdr it)
                       (list :line (* s x0) (* s y0) (* s x1) (* s y1) color (* s width) (and dash (mapcar (lambda (d) (* s d)) dash)))))
              (:polyline (destructuring-bind (points color width dash) (cdr it)
                           (list :polyline (pts points) color (* s width) (and dash (mapcar (lambda (d) (* s d)) dash)))))
              (:polygon (destructuring-bind (points fill stroke sw) (cdr it) (list :polygon (pts points) fill stroke (* s sw))))
              (:circle (destructuring-bind (cx cy r fill stroke sw) (cdr it) (list :circle (* s cx) (* s cy) (* s r) fill stroke (* s sw))))
              (:text (destructuring-bind (x y string size color anchor bold angle) (cdr it)
                       (list :text (* s x) (* s y) string (* s size) color anchor bold angle))))))))

(defun gg-raster (canvas &key (scale 1))
  "Replay the display list of CANVAS onto a new IMAGE and return it.  With SCALE other than 1 the picture is SCALE times as large in each
direction (lines, points and text grow with it, so the plot looks the same, only sharper and bigger)."
  (let* ((bg (or (gcanvas-background canvas) (rgb 255 255 255)))
         (img (make-image (max 1 (round (* scale (gcanvas-width canvas)))) (max 1 (round (* scale (gcanvas-height canvas)))) bg)))
    (dolist (item (reverse (gcanvas-items canvas))) (%gr-item img bg (if (= scale 1) item (%gg-scale-item item scale))))
    img))

;;; ---- the SVG renderer ----------------------------------------------------------------------------------------------------

(defun %gg-num (x)
  "X as short decimal text (two decimals at most)."
  (let* ((r (/ (round (* x 100)) 100.0)) (s (format nil "~A" r)))
    (if (and (> (length s) 2) (string= (subseq s (- (length s) 2)) ".0")) (subseq s 0 (- (length s) 2)) s)))

(defun %gg-svg-color (c) (if c (gg-color-hex c) "none"))

(defun %gg-svg-dash (dash) (if dash (format nil " stroke-dasharray=\"~{~A~^,~}\"" (mapcar #'%gg-num dash)) ""))

(defun %gg-svg-item (out it)
  (ecase (car it)
    (:rect (destructuring-bind (x y w h fill stroke sw) (cdr it)
             (format out "<rect x=\"~A\" y=\"~A\" width=\"~A\" height=\"~A\" fill=\"~A\" stroke=\"~A\" stroke-width=\"~A\"/>~%"
                     (%gg-num x) (%gg-num y) (%gg-num w) (%gg-num h) (%gg-svg-color fill) (%gg-svg-color stroke) (%gg-num sw))))
    (:line (destructuring-bind (x0 y0 x1 y1 color width dash) (cdr it)
             (when color
               (format out "<line x1=\"~A\" y1=\"~A\" x2=\"~A\" y2=\"~A\" stroke=\"~A\" stroke-width=\"~A\" stroke-linecap=\"round\"~A/>~%"
                       (%gg-num x0) (%gg-num y0) (%gg-num x1) (%gg-num y1) (%gg-svg-color color) (%gg-num width) (%gg-svg-dash dash)))))
    (:polyline (destructuring-bind (points color width dash) (cdr it)
                 (when (and color (cdr points))
                   (format out "<polyline points=\"~{~A~^ ~}\" fill=\"none\" stroke=\"~A\" stroke-width=\"~A\" stroke-linejoin=\"round\" stroke-linecap=\"round\"~A/>~%"
                           (mapcar (lambda (p) (format nil "~A,~A" (%gg-num (car p)) (%gg-num (cdr p)))) points)
                           (%gg-svg-color color) (%gg-num width) (%gg-svg-dash dash)))))
    (:polygon (destructuring-bind (points fill stroke sw) (cdr it)
                (format out "<polygon points=\"~{~A~^ ~}\" fill=\"~A\" stroke=\"~A\" stroke-width=\"~A\"/>~%"
                        (mapcar (lambda (p) (format nil "~A,~A" (%gg-num (car p)) (%gg-num (cdr p)))) points)
                        (%gg-svg-color fill) (%gg-svg-color stroke) (%gg-num sw))))
    (:circle (destructuring-bind (cx cy r fill stroke sw) (cdr it)
               (format out "<circle cx=\"~A\" cy=\"~A\" r=\"~A\" fill=\"~A\" stroke=\"~A\" stroke-width=\"~A\"/>~%"
                       (%gg-num cx) (%gg-num cy) (%gg-num r) (%gg-svg-color fill) (%gg-svg-color stroke) (%gg-num sw))))
    (:text (destructuring-bind (x y string size color anchor bold angle) (cdr it)
             (when color
               (format out "<text x=\"~A\" y=\"~A\" dy=\"0.35em\" font-family=\"Liberation Sans, Helvetica, Arial, sans-serif\" font-size=\"~A\" fill=\"~A\" text-anchor=\"~A\"~A~A>~A</text>~%"
                       (%gg-num x) (%gg-num y) (%gg-num (gg-text-em size)) (%gg-svg-color color)
                       (case anchor (:middle "middle") (:end "end") (t "start")) (if bold " font-weight=\"bold\"" "")
                       (if (and angle (/= angle 0)) (format nil " transform=\"rotate(~A ~A ~A)\"" (%gg-num (- angle)) (%gg-num x) (%gg-num y)) "")
                       (cl::%svg-escape string)))))))

(defun gg-svg (canvas)
  "The display list of CANVAS as the text of an SVG document."
  (let ((out (make-string-output-stream)) (clips nil) (open nil))
    (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~A\" height=\"~A\" viewBox=\"0 0 ~A ~A\">~%"
            (%gg-num (gcanvas-width canvas)) (%gg-num (gcanvas-height canvas)) (%gg-num (gcanvas-width canvas)) (%gg-num (gcanvas-height canvas)))
    (when (gcanvas-background canvas)
      (format out "<rect width=\"100%\" height=\"100%\" fill=\"~A\"/>~%" (%gg-svg-color (gcanvas-background canvas))))
    (let ((cur :none))
      (dolist (item (reverse (gcanvas-items canvas)))
        (let ((clip (car item)))
          (unless (equal clip cur)
            (when open (format out "</g>~%") (setq open nil))
            (when clip
              (let ((id (or (cdr (assoc clip clips :test #'equal)) (let ((n (length clips))) (setq clips (cons (cons clip n) clips)) n))))
                (format out "<clipPath id=\"clip~D\"><rect x=\"~A\" y=\"~A\" width=\"~A\" height=\"~A\"/></clipPath>~%<g clip-path=\"url(#clip~D)\">~%"
                        id (%gg-num (first clip)) (%gg-num (second clip)) (%gg-num (- (third clip) (first clip))) (%gg-num (- (fourth clip) (second clip))) id)
                (setq open t)))
            (setq cur clip))
          (%gg-svg-item out (cdr item)))))
    (when open (format out "</g>~%"))
    (format out "</svg>~%")
    (get-output-stream-string out)))
