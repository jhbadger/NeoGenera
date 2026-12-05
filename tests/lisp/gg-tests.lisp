;;;; gg-tests.lisp -- the grammar of graphics: colours, scales, statistics (against R's numbers on the built-in datasets), positions,
;;;; facets, the display list, and the PNG / SVG output.  Reference values: R's summary() and lm() of mtcars and ToothGrowth.
;;;; The tests are in the GG package, like the code, so they can reach its internals.  (Loaded after wrangle-tests.lisp: uses NEAR.)

(in-package :gg)

(defvar *gg-t-mt* (load-dataset "mtcars"))
(defvar *gg-t-tg* (load-dataset "toothgrowth"))
(defvar *gg-t-iris* (load-dataset "iris"))

(defun %gg-t-col (d name) (coerce (df-col d name) 'list))
(defun %gg-t-items (canvas op) (remove-if-not (lambda (it) (eq (car (cdr it)) op)) (gcanvas-items canvas)))
(defun %gg-t-near-list (a b &optional (tol 1e-6)) (and (= (length a) (length b)) (every (lambda (x y) (near x y tol)) a b)))

(deftest gg-colours
  (is-equal (rgb 178 24 43) (gg-color "#B2182B"))
  (is-equal (rgb 204 204 204) (gg-color "grey80"))
  (is-equal (rgb 115 115 115) (gg-color "gray45"))
  (is-equal (rgb 255 255 255) (gg-color "#fff"))
  (is-equal (rgb 255 0 0) (gg-color "red"))
  (is-equal (rgb 70 130 180) (gg-color :steelblue))
  (is-equal (rgb 1 2 3) (gg-color (rgb 1 2 3)))
  (is (null (gg-color nil)))
  (is (null (gg-color "NA")))
  (is-equal "#B2182B" (gg-color-hex "#b2182b"))
  (is-equal (rgb 128 128 128) (gg-mix "black" "white" 0.5))   ; 127.5 rounds to even
  (signals-error (gg-color "notacolour")))

(deftest gg-breaks-and-labels
  (is-equal '(0.0 2.0 4.0 6.0 8.0 10.0) (gg-nice-breaks 0 10))
  (is-equal '(0.0 20.0 40.0 60.0 80.0 100.0) (gg-nice-breaks 0 100))
  (is (%gg-t-near-list (gg-nice-breaks 0.0 1.0) '(0.0 0.2 0.4 0.6 0.8 1.0)))
  (is (%gg-t-near-list (gg-nice-breaks -3.2 3.4) '(-3.0 -2.0 -1.0 0.0 1.0 2.0 3.0)))
  (is-equal '("0" "2" "4") (gg-format-numbers '(0 2 4)))
  (is-equal '("0.00" "0.25" "0.50") (gg-format-numbers '(0.0 0.25 0.5)))
  (is-equal '("-1.5" "0.0" "2.5") (gg-format-numbers '(-1.5 0.0 2.5)))
  (is-equal "3.14" (%gg-fixed 3.14159 2))
  (is-equal "-0.05" (%gg-fixed -0.049 2))
  (is-equal "0" (%gg-fixed -0.2 0)))

(deftest gg-scales
  ;; discrete: numbers ascending then text alphabetically, unless :limits says otherwise
  (let ((s (scale-x-discrete)))
    (gg-scale-train s '("b" "a" "b" "c"))
    (is-equal '("a" "b" "c") (gg-scale-levels s))
    (is-equal '("1" "2" "3") (mapcar #'cdr (gg-scale-ticks (let ((n (scale-x-discrete))) (gg-scale-train n '(3 1 2)) n)))))
  (let ((s (scale-x-discrete :limits '("c" "a"))))
    (gg-scale-train s '("a" "b" "c"))
    (is-equal '("c" "a") (gg-scale-levels s)))
  ;; manual colours: alist and list
  (let ((s (scale-colour-manual :values '(("MPR" . "#B2182B") ("Non" . "#2166AC")))))
    (gg-scale-train s '("Non" "MPR"))
    (is-equal (rgb 178 24 43) (gg-color (gg-scale-map s "MPR")))
    (is-equal (rgb 33 102 172) (gg-color (gg-scale-map s "Non")))
    (is-equal (gscale-na-value s) (gg-scale-map s nil)))
  (let ((s (scale-fill-manual :values '("red" "blue"))))
    (is-equal "fill" (gscale-aes s))
    (gg-scale-train s '("x" "y"))
    (is-equal (rgb 0 0 255) (gg-scale-map s "y")))
  ;; continuous gradient ends and the midpoint of a diverging scale
  (let ((s (scale-colour-gradient :low "black" :high "white")))
    (gg-scale-train s '(0 10))
    (is-equal (rgb 0 0 0) (gg-scale-map s 0))
    (is-equal (rgb 255 255 255) (gg-scale-map s 10))
    (is-equal (rgb 255 255 255) (gg-scale-map s 99)))      ; clamped
  (let ((s (scale-colour-gradient2 :low "blue" :mid "white" :high "red" :midpoint 0)))
    (gg-scale-train s '(-2 4))
    (is-equal (rgb 255 255 255) (gg-scale-map s 0))
    (is-equal (rgb 255 0 0) (gg-scale-map s 4)))
  ;; size grows with the value, by area
  (let ((s (scale-size :range '(1 5)))) (gg-scale-train s '(0 100))
    (is (near (gg-scale-map s 0) 1.0)) (is (near (gg-scale-map s 100) 5.0)) (is (near (gg-scale-map s 25) 3.0)))
  ;; log scale ticks are powers of ten
  (let ((s (scale-x-log10))) (gg-scale-train s '(1 10 1000))
    (is-equal '("1" "10" "100" "1000") (mapcar #'cdr (gg-scale-ticks s)))
    (is (%gg-t-near-list (mapcar #'car (gg-scale-ticks s)) '(0.0 1.0 2.0 3.0))))
  ;; limits and expansion
  (let ((s (scale-y-continuous :limits '(0 10)))) (gg-scale-train s '(3 4))
    (is (%gg-t-near-list (gg-scale-range s) '(-0.5 10.5))))
  (is-equal :discrete (gscale-kind (xlim "a" "b")))
  (is-equal :continuous (gscale-kind (ylim 0 1))))

(deftest gg-plot-spec
  (let* ((p0 (ggplot *gg-t-mt* (aes :x "wt" :y "mpg")))
         (p1 (gg+ p0 (geom-point) (labs :title "T")))
         (p2 (gg+ p1 (list (geom-smooth) (facet-wrap "cyl")))))
    (is-equal 0 (length (ggplot-layers p0)))
    (is-equal 1 (length (ggplot-layers p1)))
    (is-equal 2 (length (ggplot-layers p2)))
    (is (ggfacet-p (ggplot-facet p2)))
    (is (null (ggplot-facet p1)))
    (is-equal "T" (getf (ggplot-labs p2) :title))
    (is-equal "#<GGPLOT 2 layers>" (princ-to-string p2))
    (is-equal "#<GGPLOT 1 layer>" (princ-to-string p1)))
  ;; aes accepts color and colour; scales replace by aesthetic
  (is-equal '(:colour "g") (gaes-plist (aes :color "g")))
  (let ((p (gg+ (ggplot *gg-t-mt* (aes :x "wt" :y "mpg")) (geom-point) (scale-x-log10) (scale-x-continuous :name "w"))))
    (is-equal 1 (length (ggplot-scales p)))
    (is-equal "w" (gscale-name (first (ggplot-scales p)))))
  (signals-error (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg"))))                       ; no layers
  (signals-error (gg-build (ggplot *gg-t-mt* (aes :x "nosuchcolumn" :y "mpg") (geom-point))))
  (signals-error (gg-draw (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-text)))))

(deftest gg-stat-count-bin-summary
  ;; geom-bar counts: iris has 50 of each species at x = 1 2 3
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Species") (geom-bar)))) (f (first (gbuilt-frames b))))
    (is-equal '(1.0 2.0 3.0) (%gg-t-col f "x"))
    (is (%gg-t-near-list (%gg-t-col f "y") '(50.0 50.0 50.0))))
  ;; histogram: counts add up, bins are as wide as the range / bins
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length") (geom-histogram :bins 10)))) (f (first (gbuilt-frames b))))
    (is-equal 10 (df-nrow f))
    (is (near (reduce #'+ (%gg-t-col f "count")) 150))
    (is (near (- (df-ref f 0 "xmax") (df-ref f 0 "xmin")) (/ (- 7.9 4.3) 10) 1e-9)))
  ;; the same, split by fill: the stacked tops add up to the total in each bin
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :fill "Species") (geom-histogram :bins 10)))) (f (first (gbuilt-frames b))))
    (is-equal 30 (df-nrow f))
    (is (near (reduce #'+ (%gg-t-col f "count")) 150))
    (is (near (reduce #'max (remove nil (%gg-t-col f "ymax"))) (reduce #'max (loop for x in (remove-duplicates (%gg-t-col f "x"))
                                                                                    collect (loop for i from 0 below (df-nrow f) when (= (df-ref f i "x") x) sum (df-ref f i "count")))))))
  ;; stat-summary: ToothGrowth mean len of OJ at dose 0.5 is 13.23 and of VC 7.98; se = sd / sqrt(10)
  (let* ((b (gg-build (ggplot *gg-t-tg* (aes :x "supp" :y "len") (stat-summary :geom :col) (facet-wrap "dose"))))
         (f (first (gbuilt-frames b))))
    (is-equal 6 (df-nrow f))
    (let ((i (loop for i from 0 below (df-nrow f) when (and (= (df-ref f i "x") 1.0) (= (df-ref f i "PANEL") 0)) return i)))
      (is (near (df-ref f i "y") 13.23 1e-9))
      (is (near (- (df-ref f i "ymax") (df-ref f i "y")) (/ 4.459709 (sqrt 10.0)) 1e-5))
      (is (near (- (df-ref f i "y") (df-ref f i "ymin")) (/ 4.459709 (sqrt 10.0)) 1e-5)))
    (let ((i (loop for i from 0 below (df-nrow f) when (and (= (df-ref f i "x") 2.0) (= (df-ref f i "PANEL") 0)) return i)))
      (is (near (df-ref f i "y") 7.98 1e-9)))))

(deftest gg-stat-boxplot-and-smooth
  ;; R: tapply(mtcars$mpg, mtcars$cyl, quantile): 4: 22.8 26 30.4   6: 18.65 19.7 21   8: 14.4 15.2 16.25
  (let* ((b (gg-build (ggplot *gg-t-mt* (aes :x "cyl" :y "mpg") (geom-boxplot)))) (f (first (gbuilt-frames b))))
    (is-equal '(4.0 6.0 8.0) (sort (%gg-t-col f "x") #'<))
    (let ((row (lambda (x) (loop for i from 0 below (df-nrow f) when (= (df-ref f i "x") x) return i))))
      (is (%gg-t-near-list (mapcar (lambda (nm) (df-ref f (funcall row 4.0) nm)) '("lower" "middle" "upper")) '(22.8 26.0 30.4) 1e-9))
      (is (%gg-t-near-list (mapcar (lambda (nm) (df-ref f (funcall row 6.0) nm)) '("lower" "middle" "upper")) '(18.65 19.7 21.0) 1e-9))
      (is (%gg-t-near-list (mapcar (lambda (nm) (df-ref f (funcall row 8.0) nm)) '("lower" "middle" "upper")) '(14.4 15.2 16.25) 1e-9))
      ;; cyl 8 has the outliers 10.4 10.4 and cyl 4 has 33.9 within its whisker (33.9 <= 30.4 + 1.5 * 7.6)
      (is-equal '(33.9) (list (df-ref f (funcall row 4.0) "ymax")))
      (is-equal 0 (length (aref (df-col f "outliers") (funcall row 4.0))))))
  ;; lm: mpg ~ wt has intercept 37.2851 and slope -5.3445; the band is symmetric and wider away from the mean
  (let* ((b (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-smooth :method :lm)))) (f (first (gbuilt-frames b)))
         (xs (%gg-t-col f "x")) (ys (%gg-t-col f "y")))
    (is-equal 80 (df-nrow f))
    (is (near (first xs) 1.513 1e-9)) (is (near (car (last xs)) 5.424 1e-9))
    (is (every (lambda (x y) (near y (+ 37.2851 (* -5.3445 x)) 5e-4)) xs ys))
    (is (every (lambda (y lo hi) (near (- y lo) (- hi y) 1e-9)) ys (%gg-t-col f "ymin") (%gg-t-col f "ymax")))
    (let ((w (lambda (i) (- (df-ref f i "ymax") (df-ref f i "ymin")))))
      (is (> (funcall w 0) (funcall w 35))) (is (> (funcall w 79) (funcall w 35)))))
  ;; with se nil there is no band
  (is (not (%gg-has (first (gbuilt-frames (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-smooth :se nil))))) "ymin"))))

(deftest gg-positions-and-groups
  ;; dodge: two groups at each x sit side by side, symmetric about x, a half width apart
  (let* ((d (make-dframe '("g" "h" "v") (list '("a" "a" "b" "b") '("p" "q" "p" "q") '(1 2 3 4))))
         (b (gg-build (ggplot d (aes :x "g" :y "v" :fill "h") (geom-col :position :dodge))))
         (f (first (gbuilt-frames b))))
    (is (%gg-t-near-list (%gg-t-col f "x") '(0.775 1.225 1.775 2.225)))
    (is (%gg-t-near-list (%gg-t-col f "dwidth") '(0.45 0.45 0.45 0.45))))
  ;; stack: the second group sits on the first (the first group is on top, as in ggplot)
  (let* ((d (make-dframe '("g" "h" "v") (list '("a" "a") '("p" "q") '(1 2))))
         (f (first (gbuilt-frames (gg-build (ggplot d (aes :x "g" :y "v" :fill "h") (geom-col)))))))
    (is (%gg-t-near-list (%gg-t-col f "ymin") '(2.0 0.0)))
    (is (%gg-t-near-list (%gg-t-col f "ymax") '(3.0 2.0))))
  ;; jitter is reproducible and stays within the width
  (let* ((mk (lambda () (first (gbuilt-frames (gg-build (ggplot *gg-t-tg* (aes :x "supp" :y "len") (geom-jitter :width 0.2 :height 0)))))))
         (a (funcall mk)) (b (funcall mk)))
    (is-equal (%gg-t-col a "x") (%gg-t-col b "x"))
    (is (every (lambda (x) (or (<= 0.8 x 1.2) (<= 1.8 x 2.2))) (%gg-t-col a "x")))
    (is (some (lambda (x) (not (or (= x 1.0) (= x 2.0)))) (%gg-t-col a "x")))
    (is (%gg-t-near-list (%gg-t-col a "y") (%gg-t-col *gg-t-tg* "len")) ))
  ;; groups: one per colour level; a constant parameter overrides a mapped aesthetic of the same name
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species") (geom-point))))
         (f (first (gbuilt-frames b))))
    (is-equal '(0 1 2) (sort (remove-duplicates (%gg-t-col f "group")) #'<))
    (is-equal 3 (length (gscale-levels (cdr (assoc "colour" (gbuilt-scales b) :test #'string=))))))
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species") (geom-point :colour "red")))))
    (is (not (%gg-has (first (gbuilt-frames b)) "colour")))
    (is (null (gbuilt-scales b)))))

(deftest gg-facets
  (let ((b (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-wrap "cyl")))))
    (is-equal 3 (length (gbuilt-panels b)))
    (is-equal '((0 (4) 0 0) (1 (6) 0 1) (2 (8) 1 0)) (gbuilt-panels b))                       ; 3 panels: 2 columns, as ggplot
    (is-equal 32 (df-nrow (first (gbuilt-frames b))))
    (is-equal 11 (count 0 (%gg-t-col (first (gbuilt-frames b)) "PANEL"))))
  (is-equal '((0 (4) 0 0) (1 (6) 1 0) (2 (8) 2 0)) (gbuilt-panels (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-wrap "cyl" :ncol 1)))))
  (is-equal '((0 (4) 0 0) (1 (6) 0 1) (2 (8) 0 2)) (gbuilt-panels (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-wrap "cyl" :nrow 1)))))
  ;; grid: rows x columns
  (let ((b (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-grid "cyl" "am")))))
    (is-equal 6 (length (gbuilt-panels b)))
    (is-equal '(2 1) (let ((p (car (last (gbuilt-panels b))))) (list (third p) (fourth p)))))
  ;; fixed scales share one scale object, free scales have one each
  (let ((b (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-wrap "cyl")))))
    (is (eq (aref (gbuilt-yscales b) 0) (aref (gbuilt-yscales b) 1))))
  (let ((b (gg-build (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (facet-wrap "cyl" :scales :free-y)))))
    (is (not (eq (aref (gbuilt-yscales b) 0) (aref (gbuilt-yscales b) 1))))
    (is (eq (aref (gbuilt-xscales b) 0) (aref (gbuilt-xscales b) 1)))
    (is (< (gscale-dmax (aref (gbuilt-yscales b) 2)) (gscale-dmax (aref (gbuilt-yscales b) 0))))
    (is (near (gscale-dmax (aref (gbuilt-yscales b) 0)) 33.9)))
  ;; histograms and densities: with fixed x scales every panel is binned over the range of all the data (comparable bins); with free x
  ;; scales each panel over its own range, as ggplot2 does, so a panel whose values span a small part of the range still gets its bins
  (let* ((d (make-dframe '("v" "k") (list (append (loop for i below 20 collect (+ 1.0 (* 0.1 i))) (loop for i below 20 collect (+ 100.0 (* 10 i))))
                                          (append (make-list 20 :initial-element "a") (make-list 20 :initial-element "b")))))
         (bins (lambda (scales)
                 (let* ((f (first (gbuilt-frames (gg-build (ggplot d (aes :x "v") (geom-histogram :bins 10) (facet-wrap "k" :scales scales))))))
                        (pc (df-col f "PANEL")) (cc (df-col f "count")) (xc (df-col f "xmin")))
                   (loop for p in '(0 1)
                         collect (list (count-if (lambda (i) (and (= (aref pc i) p) (> (aref cc i) 0))) (loop for i below (df-nrow f) collect i))
                                       (loop for i below (df-nrow f) when (= (aref pc i) p) minimize (aref xc i))))))))
    (let ((fixed (funcall bins :fixed)) (free (funcall bins :free-x)))
      (is-equal 1 (first (first fixed)))                 ; panel a's 20 values all fall in the first of 10 bins over 1..290
      (is-equal 10 (first (first free)))                 ; over its own range 1..2.9 they fill all 10
      (is (near 1.0 (second (first free))))
      (is (near 100.0 (second (second free))))
      (is (eql (second (first fixed)) (second (second fixed))))))
  (let* ((d (make-dframe '("v" "k") (list '(1.0 1.5 2.0 2.5 100.0 150.0 200.0 250.0) '("a" "a" "a" "a" "b" "b" "b" "b"))))
         (f (first (gbuilt-frames (gg-build (ggplot d (aes :x "v") (geom-density) (facet-wrap "k" :scales :free))))))
         (xa (loop for i below (df-nrow f) when (= (aref (df-col f "PANEL") i) 0) collect (aref (df-col f "x") i))))
    (is (near 1.0 (reduce #'min xa))) (is (near 2.5 (reduce #'max xa)))))

(deftest gg-drawing
  ;; every point is a circle; positions follow the data; the title is text; SVG and PNG agree
  (let* ((d (make-dframe '("a" "b") (list '(1 2 3 4) '(10 20 30 40))))
         (p (ggplot d (aes :x "a" :y "b") (geom-point :colour "#FF0000" :size 3) (labs :title "Hello")))
         (c (gg-draw p :width 400 :height 300))
         (circles (reverse (%gg-t-items c :circle))))
    (is-equal 4 (length circles))
    (let ((xs (mapcar (lambda (it) (second (cdr it))) circles)) (ys (mapcar (lambda (it) (third (cdr it))) circles)))
      (is (apply #'< xs)) (is (apply #'> ys))
      ;; equal steps in data are equal steps on the page
      (is (near (- (second xs) (first xs)) (- (third xs) (second xs)) 1e-6))
      (is (near (- (first ys) (second ys)) (- (second ys) (third ys)) 1e-6)))
    (is (some (lambda (it) (equal (fourth (cdr it)) "Hello")) (%gg-t-items c :text)))
    ;; the clip rectangle is the panel
    (is (every (lambda (it) (car it)) circles))
    (let* ((svg (gg-svg c)))
      (is (search "<svg" svg)) (is (search "</svg>" svg))
      (is-equal 4 (let ((n 0) (pos 0)) (loop (let ((h (search "<circle" svg :start2 pos))) (if h (setq n (+ n 1) pos (+ h 1)) (return)))) n))
      (is (search ">Hello</text>" svg)) (is (search "#FF0000" svg)) (is (search "clip-path" svg)))
    ;; in the pixels, the first circle's centre is red
    (let* ((img (gg-raster c)) (first-c (cdr (first circles))))
      (is-equal 400 (image-width img)) (is-equal 300 (image-height img))
      (is-equal (rgb 255 0 0) (image-pixel img (round (second first-c)) (round (third first-c))))))
  ;; GG-RENDER makes a graph holding an image of the right size
  (let ((g (gg-render (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point)) :width 320 :height 240)))
    (is (graph-p g)) (is-equal 320 (image-width (graph-image g))) (is-equal 240 (image-height (graph-image g)))))

(deftest gg-geoms-render
  ;; every geom draws something without error; the display list gets the expected kinds of item
  (let ((geoms (list (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-line)) :polyline)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-path)) :polyline)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-smooth)) :polygon)
                     (list (ggplot *gg-t-iris* (aes :x "Species") (geom-bar)) :rect)
                     (list (ggplot *gg-t-iris* (aes :x "Sepal.Length") (geom-histogram)) :rect)
                     (list (ggplot *gg-t-iris* (aes :x "Sepal.Length") (geom-density)) :polygon)
                     (list (ggplot *gg-t-mt* (aes :x "cyl" :y "mpg") (geom-boxplot)) :rect)
                     (list (ggplot *gg-t-tg* (aes :x "supp" :y "len") (stat-summary :geom :errorbar)) :line)
                     (list (ggplot *gg-t-tg* (aes :x "supp" :y "len") (stat-summary :geom :pointrange)) :circle)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (geom-hline :yintercept 20) (geom-vline :xintercept '(3 4))) :line)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-abline :intercept 37 :slope -5)) :line)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg" :label "model") (geom-text :size 2.5)) :text)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg" :label "model") (geom-text-repel :size 2.5)) :text)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg" :colour "hp") (geom-point) (scale-colour-viridis)) :circle)
                     (list (ggplot *gg-t-mt* (aes :x "wt" :y "mpg" :size "hp" :shape "cyl") (geom-point)) :circle))))
    (dolist (g geoms)
      (let* ((c (gg-draw (first g) :width 480 :height 320)))
        (is (> (length (%gg-t-items c (second g))) 0))
        (is (search "<svg" (gg-svg c))))))
  ;; geom-hline with a vector of intercepts draws one line each (plus grid lines and ticks)
  (let* ((c (gg-draw (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (geom-hline :yintercept '(15 20 25) :colour "#00FF00")) :width 400 :height 300))
         (green (remove-if-not (lambda (it) (equal (sixth (cdr it)) (rgb 0 255 0))) (%gg-t-items c :line))))
    (is-equal 3 (length green)))
  ;; the repel function keeps labels apart
  (let* ((panel (%make-gpanel :x 0 :y 0 :w 300 :h 200))
         (items (loop for i from 0 below 6 collect (list (format nil "label~D" i) (+ 150 (* i 2)) 100 "black" 10)))
         (pos (%gg-repel items panel)))
    (loop for a in pos for i from 0
          do (loop for b in pos for j from 0
                   when (< i j)
                     do (is (or (>= (abs (- (first a) (first b))) (- (/ (+ (third a) (third b)) 2.0) 3.5))
                                (>= (abs (- (second a) (second b))) (- (/ (+ (fourth a) (fourth b)) 2.0) 3.5))))))))

(deftest gg-legends-and-themes
  ;; a discrete colour gets a legend with one entry per level; fill and colour mapped to one variable share it
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species" :fill "Species") (geom-point))))
         (es (%gg-legend-entries b)))
    (is-equal 1 (length es))
    (is-equal '("colour" "fill") (glegend-aes (first es)))
    (is-equal "Species" (glegend-title (first es)))
    (is-equal '("setosa" "versicolor" "virginica") (glegend-levels (first es))))
  (let* ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species" :size "Petal.Width") (geom-point)))))
    (is-equal 2 (length (%gg-legend-entries b))))
  ;; labs :colour nil removes the title; :legend-position :none removes the legend
  (is (null (glegend-title (first (%gg-legend-entries (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species") (geom-point) (labs :colour nil))))))))
  (let ((with (length (gcanvas-items (gg-draw (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species") (geom-point))))))
        (without (length (gcanvas-items (gg-draw (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species") (geom-point) (theme :legend-position :none)))))))
    (is (> with without)))
  ;; themes: the settings differ and overrides win
  (is (getf (gg-theme-settings (ggtheme-plist (theme-gray))) :panel-background))
  (is (null (getf (gg-theme-settings (ggtheme-plist (theme-minimal))) :panel-background)))
  (is-equal :bottom (getf (gg-theme-settings (list :base :bw :legend-position :bottom)) :legend-position))
  (is-equal "black" (getf (gg-theme-settings (ggtheme-plist (theme-classic))) :axis-line)))

(deftest gg-save-files
  (let* ((dir (format nil "/tmp/ng-gg-test-~D" (get-universal-time))) (png (format nil "~A.png" dir)) (svg (format nil "~A.svg" dir))
         (p (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point))))
    (ggsave png p :width 200 :height 150)
    (ggsave svg p :width 200 :height 150)
    (let ((img (cl::read-png-file png))) (is-equal 200 (image-width img)) (is-equal 150 (image-height img)))
    (is (search "<svg" (with-open-file (s svg) (read-line s))))
    (ignore-errors (delete-file png)) (ignore-errors (delete-file svg))))

(deftest gg-wrangle-to-plot
  ;; the report's workflow: one test per marker with GROUP-MODIFY, FDR, and a volcano from the result
  (let* ((rows (loop for m from 0 below 12
                     append (loop for p from 1 to 10 collect (list (format nil "m~D" m) p (+ (if (< m 2) (* 0.8 p) 0) (* 0.37 (mod (* (+ m 3) (+ p 5)) 7)))))))
         (long (df-from-rows '("marker" "pid" "x") rows))
         (res (df-group-modify long '("marker")
                               (lambda (sub key) (declare (ignore key))
                                 (list (cons "rho" (htest-estimate (cor-test (%gg-t-col sub "pid") (%gg-t-col sub "x") :method :spearman)))
                                       (cons "p" (htest-p-value (cor-test (%gg-t-col sub "pid") (%gg-t-col sub "x") :method :spearman)))))))
         (res (df-set-column res "FDR" (p-adjust (%gg-t-col res "p") :bh)))
         (res (df-set-column res "sig" (lambda (r) (let ((f (funcall r "FDR"))) (if (and f (< f 0.1)) "yes" "no")))))
         (plot (ggplot res (aes :x "rho" :y (lambda (r) (let ((p (funcall r "p"))) (and p (- (/ (log p) (log 10.0)))))) :colour "sig")
                       (geom-point) (geom-text-repel (aes :label "marker")) (labs :x "rho" :y "-log10 p"))))
    (is-equal 12 (df-nrow res))
    (is (> (df-ref res 0 "rho") 0.9))
    (is-equal 2 (count nil (%gg-t-col res "p")))
    (let ((c (gg-draw plot :width 400 :height 300)))
      (is-equal 12 (length (%gg-t-items c :circle)))         ; 10 points (two markers are constant: no correlation, no point, as ggplot drops NA) + 2 legend keys
      (is (some (lambda (it) (equal (fourth (cdr it)) "-log10 p")) (%gg-t-items c :text))))))

(deftest gg-presentation
  ;; a plot returned to the Listener or a notebook cell is shown as an image (on a plain stream, printed as the image object)
  (let* ((p (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point)))
         (text (with-output-to-string (s) (is (present-graphically p s)))))
    (is (search "#<IMAGE " text))))

(deftest gg-outline-text
  ;; proportional metrics from the font's advances: Liberation Sans, as Helvetica/Arial (i 0.222 em, m 0.833 em, bold a little wider)
  (is (< (* 2 (gg-text-width "i" 11)) (gg-text-width "m" 11)))
  (is (< (gg-text-width "Weight" 11) (gg-text-width "Weight" 11 t)))
  (is (<= (abs (- (gg-text-width "m" 100) (ceiling (* 0.833 (gg-text-em 100))))) 1))
  ;; the y axis title is turned to read upwards and sits left of the panels
  (let* ((c (gg-draw (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (labs :y "Miles per gallon")) :width 300 :height 260))
         (yt (find "Miles per gallon" (%gg-t-items c :text) :key (lambda (it) (fourth (cdr it))) :test #'string=)))
    (is yt)
    (is (eql 90 (ninth (cdr yt))))
    (is (< (second (cdr yt)) 25)))
  ;; text is anti-aliased: ink in grey levels, none outside the box, and rotated text covers a tall box
  (let* ((c (make-gcanvas 120 120 "white")) img)
    (gc-text c 60 30 "Hello" :size 14 :color "black" :anchor :middle)
    (gc-text c 20 90 "Up" :size 14 :color "black" :anchor :middle :angle 90)
    (setq img (gg-raster c))
    (flet ((ink (x0 y0 x1 y1) (let ((n 0) (grey 0))
                                (loop for y from y0 below y1
                                      do (loop for x from x0 below x1
                                               do (let ((v (mod (image-pixel img x y) 256)))
                                                    (when (< v 255) (setq n (+ n 1)))
                                                    (when (and (< v 235) (> v 20)) (setq grey (+ grey 1))))))
                                (values n grey))))
      (multiple-value-bind (n grey) (ink 30 15 90 45) (is (> n 60)) (is (> grey 20)))
      (is (= 0 (ink 0 50 120 70)))            ; blank between the two texts
      (is (> (ink 8 72 32 108) 20))           ; the rotated text stands in a tall column
      (is (= 0 (ink 40 50 120 120)))))
  ;; SVG: rotation and the metric-compatible font stack
  (let ((c (make-gcanvas 100 100 "white")))
    (gc-text c 20 50 "Y" :angle 90)
    (is (search "rotate(-90 20 50)" (gg-svg c)))
    (is (search "Liberation Sans" (gg-svg c)))))

(deftest gg-wrapping-guides-and-size
  ;; long titles and facet labels are wrapped to the room they have, at spaces where possible
  (is-equal '("aaa bbb" "ccc") (gg-wrap-text "aaa bbb ccc" 11 (+ 2 (gg-text-width "aaa bbb" 11))))
  (is-equal '("abcdefg" "hij") (gg-wrap-text "abcdefghij" 11 (gg-text-width "abcdefg" 11)))
  (is-equal '("") (gg-wrap-text "" 11 100))
  (let* ((long "A title that is much too long to fit on one line of a small plot, so it must wrap")
         (c (gg-draw (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point) (labs :title long)) :width 300 :height 260))
         (texts (remove-if-not (lambda (it) (> (length (fourth (cdr it))) 10)) (%gg-t-items c :text))))
    (is (> (length texts) 1))
    (is (every (lambda (it) (<= (gg-text-width (fourth (cdr it)) (fifth (cdr it)) (eighth (cdr it))) 300)) (%gg-t-items c :text))))
  ;; GUIDES switches a legend off; the others stay
  (let ((b (gg-build (ggplot *gg-t-iris* (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species" :size "Petal.Width") (geom-point) (guides :size :none)))))
    (is-equal 1 (length (%gg-legend-entries b)))
    (is-equal "Species" (glegend-title (first (%gg-legend-entries b)))))
  ;; GG-SIZE is the plot's own size; arguments still win.  On screen (no size, no scale) the plot is enlarged to the width of the GRAPH-* plots
  (let ((p (gg+ (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point)) (gg-size 320 200))))
    (is-equal 320 (image-width (graph-image (gg-render p :scale 1))))
    (is-equal 200 (image-height (graph-image (gg-render p :scale 1))))
    (is-equal 100 (image-width (graph-image (gg-render p :width 100))))
    (is-equal 640 (image-width (graph-image (gg-render p :scale 2))))
    (let* ((g (gg-render p)) (s (%gg-auto-scale 320 200)))
      (is (>= s 1))
      (is-equal (round (* s 320)) (image-width (graph-image g)))
      (is-equal (ceiling (image-width (graph-image g)) cl::*cell-pixel-width*) (graph-cols g))
      (is (>= (image-width (graph-image g)) (min 1600 (* *gg-screen-cols* cl::*cell-pixel-width*)))))
    ;; the PNG a user saves keeps its stated size unless a scale is asked for
    (is-equal 320 (image-width (graph-image (gg-render p :width 320 :height 200)))))
  ;; GG-DEFAULT-SIZE is the size of every later plot without a GG-SIZE of its own; a plot's GG-SIZE still wins; no arguments resets it
  (let ((*gg-default-size* nil) (q (ggplot *gg-t-mt* (aes :x "wt" :y "mpg") (geom-point))))
    (is-equal '(640 420) (gg-default-size))
    (is-equal 640 (image-width (graph-image (gg-render q :scale 1))))
    (is-equal '(500 300) (gg-default-size 500 300))
    (is-equal 500 (image-width (graph-image (gg-render q :scale 1))))
    (is-equal 300 (image-height (graph-image (gg-render q :scale 1))))
    (is-equal 320 (image-width (graph-image (gg-render (gg+ q (gg-size 320 200)) :scale 1))))
    (is-equal '(640 420) (gg-default-size))
    (is-equal 420 (image-height (graph-image (gg-render q :scale 1)))))
  ;; a layer of numbers on a discrete axis (a label at x = 1.5) is positioned, not dropped
  (let* ((labels (make-dframe '("x" "y" "label") (list '(1.5) '(30.0) '("p = 0.01"))))
         (b (gg-build (ggplot *gg-t-tg* (aes :x "supp" :y "len")
                              (geom-jitter :height 0) (geom-text (aes :x "x" :y "y" :label "label") :data labels :inherit-aes nil))))
         (f (second (gbuilt-frames b))))
    (is-equal '(1.5) (%gg-t-col f "x"))
    (is (every (lambda (x) (<= 0.55 x 2.45)) (%gg-t-col (first (gbuilt-frames b)) "x")))   ; the jittered points stay around the 2 text levels
    (is (some (lambda (it) (equal (fourth (cdr it)) "p = 0.01")) (%gg-t-items (gg-draw (ggplot *gg-t-tg* (aes :x "supp" :y "len") (geom-jitter :height 0)
                                                                                          (geom-text (aes :x "x" :y "y" :label "label") :data labels :inherit-aes nil)))
                                                                          :text)))))

(deftest gg-volcano-plot
  ;; 60 features: 3 clearly up, 2 clearly down, the rest null; one with no p-value
  (let* ((rng (make-rng 3))
         (rows (loop for i from 0 below 60
                     collect (let* ((eff (cond ((< i 3) 2.0) ((< i 5) -2.0) (t 0.0)))
                                    (a (loop repeat 8 collect (+ eff (rand-normal 0.0 0.5 rng))))
                                    (b (loop repeat 8 collect (rand-normal 0.0 0.5 rng))))
                               (list (format nil "g~D" i) (- (mean a) (mean b)) (htest-p-value (mann-whitney a b))))))
         (d (df-from-rows '("gene" "log2fc" "p") (append rows (list (list "gNA" 0.1 nil)))))
         (plot (gg-volcano d :title "T"))
         (b (gg-build plot)) (f (first (gbuilt-frames b))))
    (is (ggplot-p plot))
    (is-equal 60 (df-nrow f))                                              ; the row without p is left out
    (is (every (lambda (y) (>= y 0)) (%gg-t-col f "y")))
    (is (near (first (%gg-t-col f "y")) (- (/ (log (df-ref d 0 "p")) (log 10.0)))))
    (is (>= (count "TRUE" (%gg-t-col f "size") :test #'string=) 5))
    (is (every (lambda (c k) (if (string= k "TRUE") (not (string= c "Not significant")) t)) (%gg-t-col f "fill") (%gg-t-col f "size")))
    (is (member "Higher" (%gg-t-col f "fill") :test #'string=))
    (is (member "Lower" (%gg-t-col f "fill") :test #'string=))
    ;; layers: dashed p line, dotted FDR line, vline, points, labels
    (is-equal '(:hline :hline :vline :point :text-repel) (mapcar #'gglayer-geom (ggplot-layers plot)))
    (let ((c (gg-draw plot)))
      (is-equal 63 (length (%gg-t-items c :circle)))              ; 60 points + 3 legend keys
      (is (some (lambda (it) (equal (fourth (cdr it)) "g0")) (%gg-t-items c :text)))
      (is (some (lambda (it) (equal (fourth (cdr it)) "log2fc")) (%gg-t-items c :text))))
    ;; own FDR column, no labels, other names, extendable
    (let ((p2 (gg-volcano (df-set-column d "q" (lambda (r) (declare (ignore r)) 0.5)) :fdr "q" :label nil :up "Up" :down "Down" :effect "log2fc")))
      (is-equal '(:hline :vline :point) (mapcar #'gglayer-geom (ggplot-layers p2)))   ; nothing passes: no dotted line, no labels needed for the null ones
      (is-equal 0 (count "TRUE" (%gg-t-col (first (gbuilt-frames (gg-build p2))) "size") :test #'string=))
      (is (ggplot-p (gg+ p2 (geom-hline :yintercept 3)))))))

(deftest gg-package-hygiene
  ;; every exported name is defined, and the public ones work unqualified from CL; the internals are not in CL
  (let ((undefined nil) (n 0) (cl (find-package "COMMON-LISP")) (not-visible nil))
    (do-external-symbols (s (find-package "GG"))
      (incf n)
      (unless (or (fboundp s) (macro-function s) (find-class s nil)) (push s undefined))
      (unless (eq (find-symbol (symbol-name s) cl) s) (push s not-visible)))
    (is (> n 80))
    (is-equal nil undefined)
    (is-equal nil not-visible))
  (let ((leaks nil))
    (do-symbols (s (find-package "COMMON-LISP"))
      (let ((nm (symbol-name s)))
        (when (and (eq (symbol-package s) (find-package "COMMON-LISP"))
                   (or (and (>= (length nm) 4) (string= "%GG-" (subseq nm 0 4)))
                       (member nm '("GG-BUILD" "GG-SCALE-TRAIN" "GG-THEME-SETTINGS" "GBUILT-FRAMES" "GSCALE-KIND" "GGPLOT-LAYERS" "GCANVAS-ITEMS") :test #'string=)))
          (push nm leaks))))
    (is-equal nil leaks))
  (is (eq (find-package "GG") (symbol-package 'gg-build)))
  (is (eq (find-package "GG") (symbol-package 'ggplot))))

(deftest gg-wrapped-axis-labels
  ;; long labels on a discrete x axis are wrapped to their slot instead of overlapping, and the axis grows to hold the extra lines
  (let* ((d (make-dframe '("g" "y") (list '("NR (PFS < 12 months)" "R (PFS > 12 months)" "NR (PFS < 12 months)" "R (PFS > 12 months)") '(1 2 3 4))))
         (plot (ggplot d (aes :x "g" :y "y") (geom-point) (facet-wrap "g")))
         (short (ggplot (make-dframe '("g" "y") (list '("a" "b") '(1 2))) (aes :x "g" :y "y") (geom-point)))
         (c (gg-draw (gg+ (ggplot d (aes :x "g" :y "y") (geom-point)) (gg-size 300 240)) :width 300 :height 240))
         (texts (mapcar (lambda (it) (fourth (cdr it))) (%gg-t-items c :text))))
    (declare (ignore plot short))
    ;; the two labels are cut into pieces of at most the slot width; no single text item holds a whole long label
    (is (notany (lambda (tx) (search "NR (PFS < 12 months)" tx)) texts))
    (is (some (lambda (tx) (search "months)" tx)) texts))
    (is (every (lambda (it) (<= (gg-text-width (fourth (cdr it)) (fifth (cdr it))) 150)) (%gg-t-items c :text)))
    ;; short labels stay on one line
    (let ((c2 (gg-draw (ggplot (make-dframe '("g" "y") (list '("a" "b") '(1 2))) (aes :x "g" :y "y") (geom-point)) :width 300 :height 240)))
      (is (some (lambda (it) (equal (fourth (cdr it)) "a")) (%gg-t-items c2 :text))))))
