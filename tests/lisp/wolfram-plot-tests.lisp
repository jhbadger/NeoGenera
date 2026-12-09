;;;; wolfram-plot-tests.lisp -- GRAPH-CURVES and the plot functions of the Wolfram reader (Plot, ListPlot, Plot3D, Histogram, ...).
;;;; Uses with-wl-session (wolfram-language-tests.lisp), %g3t-count-near (graph3d-tests.lisp), %nbw-open (notebook-window-tests.lisp).

(in-package :cl)

(defun %wlp-error (text) (handler-case (progn (wl text) "no error") (error (e) (princ-to-string e))))

(deftest graph-curves-function
  (let* ((xs '(0 1 2 3 4)) (g (graph-curves (list (cons xs '(0 1 4 9 16)) (cons xs '(16 9 4 1 0))))))
    (is (graph-p g)) (is-equal :curves (graph-kind g))
    (is-equal '(0 4 0 16) (list (graph-xmin g) (graph-xmax g) (graph-ymin g) (graph-ymax g)))
    (is (> (image-width (graph-image g)) 100))
    ;; each curve is drawn in its own colour
    (is (> (%g3t-count-near (graph-image g) (first *graph-colors*) 12) 20))
    (is (> (%g3t-count-near (graph-image g) (second *graph-colors*) 12) 20))
    ;; the text plot stands in where there are no pictures
    (is (search "16" (graph-text g)))
    (is (not (graph-rotatable-p g))))
  ;; names add a legend, which widens the picture
  (let ((plain (graph-curves (list (cons '(1 2 3) '(1 2 3)))))
        (named (graph-curves (list (cons '(1 2 3) '(1 2 3))) :names '("a long curve name"))))
    (is (> (graph-cols named) (graph-cols plain)))
    (is (search "1: a long curve name" (graph-text named))))
  ;; ranges: given ranges are used, and what falls outside is cut out
  (let ((g (graph-curves (list (cons '(0 1 2 3 4) '(0 1 100 3 4))) :yrange '(0 5) :xrange '(0 4) :title "T" :xlabel "x" :ylabel "y")))
    (is-equal '(0 5) (list (graph-ymin g) (graph-ymax g)))
    (is-equal "T" (graph-title g)) (is-equal "x" (graph-xlabel g)) (is-equal "y" (graph-ylabel g)))
  (is-equal '(((0 . 0) (1 . 1)) ((3 . 3) (4 . 4))) (%curves-runs (%curves-points (cons '(0 1 2 3 4) '(0 1 100 3 4))) 0 4 0 5))   ; the line breaks where the curve leaves
  (is-equal '(((0 . 0) (1 . 1))) (%curves-runs (%curves-points (cons '(0 1 2) (list 0 1 nil))) 0 2 0 5))                          ; and where there is no value
  ;; values that are not finite real numbers are gaps, not errors
  (is (graph-p (graph-curves (list (cons '(0 1 2 3) (list 0 nil #C(1 1) 3))))))
  (is (graph-p (graph-curves (list (cons '(1 2 3) '(1 2 3))) :joined nil)))                       ; points only
  (is (graph-p (graph-curves (list (cons #(1 2 3) #(1 4 9))))))                                   ; vectors as well as lists
  (is (graph-p (graph-curves (list (cons '(5) '(5))))))                                           ; one point: the range is widened
  ;; errors
  (is (search "nothing to draw" (handler-case (graph-curves (list (cons '(1 2) (list nil nil)))) (error (e) (princ-to-string e)))))
  (is (search "nothing to draw" (handler-case (graph-curves nil) (error (e) (princ-to-string e)))))
  (is (search "as many y values" (handler-case (graph-curves (list (cons '(1 2 3) '(1 2)))) (error (e) (princ-to-string e))))))

(deftest wolfram-plot
  (with-wl-session
    (let ((g (wl "Plot[Sin[x], {x, 0, 2 Pi}]")))
      (is (graph-p g)) (is-equal :curves (graph-kind g))
      (is (%wlt-near (* 2 pi) (graph-xmax g))) (is-equal 0 (graph-xmin g))
      (is (< 0.99 (graph-ymax g) 1.01)) (is (> -0.99 (- (graph-ymax g))) ) (is (< -1.01 (graph-ymin g) -0.99)))
    ;; several curves, a legend, a title, axis labels
    (let ((plain (wl "Plot[{Sin[x], Cos[x]}, {x, 0, Pi}]"))
          (g (wl "Plot[{Sin[x], Cos[x]}, {x, 0, Pi}, PlotLegends -> {\"sin\", \"cos\"}, PlotLabel -> \"Waves\", AxesLabel -> {\"t\", \"v\"}]")))
      (is-equal "Waves" (graph-title g)) (is-equal "t" (graph-xlabel g)) (is-equal "v" (graph-ylabel g))
      (is (> (graph-cols g) (graph-cols plain))))
    (is (> (graph-cols (wl "Plot[{x, 2 x}, {x, 0, 1}, PlotLegends -> \"Expressions\"]")) (graph-cols (wl "Plot[{x, 2 x}, {x, 0, 1}]"))))
    ;; options: the range, the size and the number of points
    (let ((g (wl "Plot[x^2, {x, 0, 1}, PlotRange -> {0, 2}]"))) (is-equal '(0 2) (list (graph-ymin g) (graph-ymax g))))
    (let ((g (wl "Plot[x^2, {x, 0, 1}, PlotRange -> {{0, 3}, {-1, 2}}]"))) (is-equal '(0 3 -1 2) (list (graph-xmin g) (graph-xmax g) (graph-ymin g) (graph-ymax g))))
    (let ((g (wl "Plot[x^2, {x, 0, 1}, PlotRange -> All]"))) (is (%wlt-near 1 (graph-ymax g))))
    (is (< (graph-cols (wl "Plot[x, {x, 0, 1}, ImageSize -> Small]")) (graph-cols (wl "Plot[x, {x, 0, 1}]"))))
    (is (> (graph-cols (wl "Plot[x, {x, 0, 1}, ImageSize -> Large]")) (graph-cols (wl "Plot[x, {x, 0, 1}]"))))
    (is (< (graph-cols (wl "Plot[x, {x, 0, 1}, ImageSize -> 300]")) (graph-cols (wl "Plot[x, {x, 0, 1}, ImageSize -> 700]"))))
    (is (graph-p (wl "Plot[x, {x, 0, 1}, PlotPoints -> 5]")))
    (is (graph-p (wl "Plot[x, {x, 0, 1}, PlotStyle -> Red, Axes -> False, Frame -> True, GridLines -> Automatic]")))   ; accepted and ignored
    ;; asymptotes do not flatten the rest of the picture
    (let ((g (wl "Plot[Tan[x], {x, 0, 3}]"))) (is (< (graph-ymax g) 100)) (is (> (graph-ymin g) -100)))
    (is (graph-p (wl "Plot[1/x, {x, -1, 1}]")))                                                   ; a division by zero is a gap
    (is (graph-p (wl "Plot[Sqrt[x], {x, -1, 1}]")))                                               ; and so are complex values
    (is (graph-p (wl "Plot[3, {x, 0, 1}]")))
    ;; the plot variable is its own: an x assigned before does not get in, and defined functions work
    (wl "x = 5")
    (let ((g (wl "Plot[x^2, {x, 0, 1}]"))) (is (%wlt-near 1 (graph-ymax g))))
    (is-equal 5 (wl "x"))
    (wl "f[t_] := t^2")
    (let ((g (wl "Plot[f[x], {x, 0, 2}]"))) (is (%wlt-near 4 (graph-ymax g))))
    (wl "a = 3")
    (let ((g (wl "Plot[a x, {x, 0, 1}]"))) (is (%wlt-near 3 (graph-ymax g))))                     ; other variables keep their values
    ;; parametric
    (let ((g (wl "ParametricPlot[{Cos[t], Sin[t]}, {t, 0, 2 Pi}]"))) (is (< 0.99 (graph-xmax g) 1.01)) (is (< -1.01 (graph-xmin g) -0.99)))
    (is (graph-p (wl "ParametricPlot[{{Cos[t], Sin[t]}, {2 Cos[t], Sin[t]}}, {t, 0, 2 Pi}]")))
    ;; printing and parse-only
    (is-equal "-Graphics-" (wl-string "Plot[x, {x, 0, 1}]"))
    (is-equal "{-Graphics-, -Graphics-}" (wl-string "Table[Plot[x^k, {x, 0, 1}], {k, 1, 2}]"))
    (is-equal '(plot (sin x) (x 0 1)) (wl-form "Plot[Sin[x], {x, 0, 1}]"))
    ;; errors
    (is (search "needs a range" (%wlp-error "Plot[Sin[x], x]")))
    (is (search "needs a range" (%wlp-error "Plot[Sin[x], {x, 0}]")))
    (is (search "nothing to draw" (%wlp-error "Plot[y, {x, 0, 1}]")))
    (is (search "PlotPoints" (%wlp-error "Plot[x, {x, 0, 1}, PlotPoints -> 1]")))
    (is (search "PlotRange is" (%wlp-error "Plot[x, {x, 0, 1}, PlotRange -> {1, 2, 3}]")))
    (is (search "needs numbers" (%wlp-error "Plot[x, {x, 0, a b}]")))
    (is (search "built-in" (%wlp-error "Plot = 1")))
    (is (search "ParametricPlot needs" (%wlp-error "ParametricPlot[{t}, {t, 0, 1}]")))))

(deftest wolfram-list-plots
  (with-wl-session
    (let ((g (wl "ListPlot[{1, 4, 9}]")))
      (is-equal :curves (graph-kind g)) (is-equal '(1 3 1 9) (list (graph-xmin g) (graph-xmax g) (graph-ymin g) (graph-ymax g))))
    (let ((g (wl "ListPlot[{{1, 2}, {3, 5}}]"))) (is-equal '(1 3 2 5) (list (graph-xmin g) (graph-xmax g) (graph-ymin g) (graph-ymax g))))
    (is (graph-p (wl "ListLinePlot[{{1, 2, 3}, {3, 2, 1}}, PlotLegends -> {\"up\", \"down\"}]")))
    (is (> (graph-cols (wl "ListLinePlot[{{1, 2, 3}, {3, 2, 1}}, PlotLegends -> {\"up\", \"down\"}]")) (graph-cols (wl "ListLinePlot[{{1, 2, 3}, {3, 2, 1}}]"))))
    (is (graph-p (wl "ListPlot[{{{1, 2}, {2, 3}}, {{1, 5}, {2, 1}}}]")))                          ; several datasets of points
    (is (graph-p (wl "ListPlot[Table[i^2, {i, 10}], Joined -> True, PlotLabel -> \"Squares\"]")))
    (is-equal "Squares" (graph-title (wl "ListPlot[{1, 2}, PlotLabel -> \"Squares\"]")))
    (is (graph-p (wl "ListPlot[{Sin[1], Cos[1]}]")))                                              ; expressions that are numbers
    (is (search "needs a list of numbers" (%wlp-error "ListPlot[{1, a}]")))
    (is (search "needs numbers" (%wlp-error "ListPlot[{{1, a}, {2, 3}}]")))
    (is (search "needs a list of numbers" (%wlp-error "ListPlot[{a, b}]")))
    (is (search "needs a list of data" (%wlp-error "ListPlot[3]")))
    (is (search "there is no data" (%wlp-error "ListPlot[{}]")))
    ;; histograms and box plots
    (let ((g (wl "Histogram[Table[Mod[i^2, 7], {i, 1, 50}]]"))) (is-equal :histogram (graph-kind g)))
    (is (graph-p (wl "Histogram[{1, 2, 2, 3, 3, 3}, 3]")))
    (is (search "at least two" (%wlp-error "Histogram[{1}]")))
    (is (search "bins" (%wlp-error "Histogram[{1, 2, 3}, 0]")))
    (is-equal :boxplot (graph-kind (wl "BoxWhiskerChart[{{1, 2, 3, 4}, {2, 3, 4, 9}}]")))
    (is-equal :boxplot (graph-kind (wl "BoxWhiskerChart[{1, 2, 3, 4, 9}]")))
    ;; matrices
    (is-equal :heatmap (graph-kind (wl "MatrixPlot[{{1, 2}, {3, 4}}]")))
    (is (search "rows of the same length" (%wlp-error "MatrixPlot[{{1, 2}, {3}}]")))
    (is (search "needs a matrix" (%wlp-error "MatrixPlot[{1, 2}]")))))

(deftest wolfram-3d-plots
  (with-wl-session
    (let ((g (wl "Plot3D[Sin[x] Cos[y], {x, -3, 3}, {y, -3, 3}, PlotPoints -> 12]")))
      (is (graph-rotatable-p g)) (is-equal :surface (graph-kind g)) (is-equal '(-3.0 3.0) (list (graph-xmin g) (graph-xmax g))))
    (let ((g (wl "Plot3D[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 8, PlotLabel -> \"Saddle\", AxesLabel -> {\"a\", \"b\", \"c\"}]")))
      (is-equal "Saddle" (graph-title g)))
    ;; the picture can be turned, as any 3-D graph
    (let* ((g (wl "Plot3D[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 8]")) (r (rotate-graph g 20 0 30)))
      (is-equal '(20.0 0.0 30.0) (graph-rotation r)))
    (is-equal "-Graphics3D-" (wl-string "Plot3D[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 6]"))
    (is (graph-rotatable-p (wl "ListPlot3D[{{1, 2, 3}, {2, 3, 4}, {3, 4, 5}}]")))
    (is (graph-rotatable-p (wl "ListPointPlot3D[{{1, 2, 3}, {2, 3, 1}, {3, 1, 2}}]")))
    (is-equal :heatmap (graph-kind (wl "DensityPlot[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 10]")))
    (is (search "takes 3 arguments" (%wlp-error "Plot3D[x y, {x, 0, 1}]")))
    (is (search "needs a range" (%wlp-error "Plot3D[x y, {x, 0, 1}, y]")))
    (is (search "triples" (%wlp-error "ListPointPlot3D[{{1, 2}, {3, 4}}]")))
    (is (search "no real values" (%wlp-error "DensityPlot[y z, {x, 0, 1}, {y, 0, 1}]")))))

(deftest wolfram-plots-in-notebooks-and-the-listener
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```wolfram" "Plot[Sin[x], {x, 0, 2 Pi}]" "```")) :rows 40 :cols 100)
    (is-equal :ok (nb-run-cell nb 0)) (wm-draw wm)
    (is (graph-p (car (nbx-values (car (nb-cells nb))))))                                          ; the value is the graph
    (is (search "1.00" (%nb-obuf-text (nbx-obuf (car (nb-cells nb))))))                            ; shown as the plot (a text plot here, a picture on a terminal) ...
    (is (not (search "-Graphics-" (%nb-obuf-text (nbx-obuf (car (nb-cells nb)))))))                ; ... not as the name of one
    (let ((hit (find 'graph (nb-hits nb) :key (lambda (h) (pres-type (fourth h))))))              ; and it can be clicked, like the graph of a Lisp cell
      (is hit)
      (when hit
        (wm-mouse wm :press (second hit) (first hit) 0 0) (wm-mouse wm :release (second hit) (first hit) 0 0) (wm-draw wm)
        (is (some (lambda (w) (typep w 'graph-window)) (wm-windows wm))))))
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```wolfram" "g = Plot3D[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 6];" "ListPlot[{1, 2, 3}]" "```")) :rows 40 :cols 100)
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (graph-p (car (nbx-values (car (nb-cells nb)))))))
  (multiple-value-bind (wm lw) (make-test-wm 40 100)
    (declare (ignore lw))
    (let ((*wm* wm))
      (type-line wm ":wl Plot[x^2, {x, 0, 1}]") (wm-draw wm)
      (is (not (screen-has wm "Error")))
      (type-line wm ":wl Plot[x^2, x]") (wm-draw wm)
      (is (screen-has wm "needs a range")))))
