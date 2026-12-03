;;;; pca-tests.lisp -- principal component analysis and its plots.

(in-package :cl)

(defun %pca-close (a b &optional (tolerance 0.002)) (< (abs (- a b)) tolerance))

(deftest pca-iris
  (let* ((iris (load-dataset "iris")) (p (pca iris)))
    (is (pca-p p))
    (is-equal '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width") (pca-names p))      ; the numeric columns, not Species
    (is-equal 150 (pca-nobs p))
    ;; the variances and shares the manual's walkthrough finds by hand
    (is (every #'%pca-close (coerce (pca-eigenvalues p) 'list) '(2.918 0.914 0.147 0.021)))
    (is (every (lambda (a b) (%pca-close a b 0.001)) (pca-explained p) '(0.7296 0.2285 0.0367 0.0052)))
    (is (%pca-close 4.0 (reduce #'+ (coerce (pca-eigenvalues p) 'list)) 1e-6))                 ; standardised: the variances add up to the number of variables
    ;; the scores: a row per flower, centred, with the variance of each component
    (let ((sc (pca-scores p)))
      (is-equal 150 (matrix-rows sc)) (is-equal 4 (matrix-cols sc))
      (dotimes (k 4)
        (let ((col (coerce (matrix-col sc k) 'list)))
          (is (%pca-close 0.0 (mean col) 1e-6))
          (is (%pca-close (aref (pca-eigenvalues p) k) (variance col) 1e-3)))))
    ;; the loadings are orthonormal, and the largest of each component is positive
    (let ((v (pca-loadings p)))
      (dotimes (a 4)
        (dotimes (b 4)
          (is (%pca-close (if (= a b) 1.0 0.0) (loop for i below 4 sum (* (mref v i a) (mref v i b))) 1e-6)))
        (let ((best 0)) (dotimes (i 4) (when (> (abs (mref v i a)) (abs (mref v best a))) (setq best i)))
          (is (> (mref v best a) 0)))))
    ;; setosa has the lowest scores on the first component
    (let* ((sc (pca-scores p)) (species (df-col iris "Species")) (sums (list (cons "setosa" 0.0) (cons "virginica" 0.0))))
      (dotimes (i 150) (let ((c (assoc (aref species i) sums :test #'string=))) (when c (incf (cdr c) (mref sc i 0)))))
      (is (< (cdr (assoc "setosa" sums :test #'string=)) 0 (cdr (assoc "virginica" sums :test #'string=)))))
    ;; the summary, which is also how it prints
    (let ((text (pca-summary p)))
      (is (search "PCA of 150 observations of 4 variables (standardised)" text))
      (is (search "Proportion" text)) (is (search "Cumulative" text)) (is (search "Sepal.Length" text)) (is (search "0.730" text))
      (is (string= text (prin1-to-string p))))))

(deftest pca-options
  (let ((iris (load-dataset "iris")))
    ;; a choice of columns, by name in any case
    (let ((p (pca iris :columns '("Petal.Length" "petal.width"))))
      (is-equal '("Petal.Length" "Petal.Width") (pca-names p))
      (is (> (first (pca-explained p)) 0.95)))
    ;; centred only: the variances add up to the total variance of the columns
    (let ((p (pca iris :scale nil)) (total 0.0))
      (dolist (n '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width")) (incf total (variance (coerce (df-col iris n) 'list))))
      (is (%pca-close total (reduce #'+ (coerce (pca-eigenvalues p) 'list)) 1e-6))
      (is (search "centred only" (pca-summary p))))
    ;; a matrix
    (let ((p (pca (mat '((1 2) (2 4.1) (3 5.9) (4 8.2))))))
      (is-equal '("V1" "V2") (pca-names p)) (is (> (aref (pca-eigenvalues p) 0) 1.99)))
    ;; rows with a missing value are left out, and remembered
    (let* ((d (make-dframe '("a" "b" "g") (list (vector 1 2 nil 4 5) (vector 2 1 4 3 6) (vector "x" "y" "x" "y" "x")))) (p (pca d)))
      (is-equal '("a" "b") (pca-names p)) (is-equal 4 (pca-nobs p)) (is-equal 5 (pca-total p)) (is-equal '(0 1 3 4) (pca-rows p)))
    ;; mistakes
    (is-equal :error (handler-case (pca (make-dframe '("a" "b") (list (vector 1 1 1) (vector 1 2 3)))) (error () :error)))      ; a constant column
    (is (pca (make-dframe '("a" "b") (list (vector 1 1 1) (vector 1 2 3))) :scale nil))                                      ; ... is fine when only centring
    (is-equal :error (handler-case (pca (make-dframe '("a" "b") (list (vector 1) (vector 2)))) (error () :error)))          ; one row
    (is-equal :error (handler-case (pca (make-dframe '("s") (list (vector "a" "b" "c")))) (error () :error)))                ; nothing numeric
    (is-equal :error (handler-case (pca iris :columns '("nosuch")) (error () :error)))
    (is-equal :error (handler-case (pca 42) (error () :error)))))

(defun %pca-plot-columns (text char)
  "The columns at which CHAR occurs in the rows of the plot area of the text plot TEXT (the lines with the | of the frame)."
  (let ((acc nil))
    (dolist (l (split-lines text))
      (let ((bar (position #\| l)))
        (when bar (loop for c from (+ bar 1) below (length l) do (when (char= (char l c) char) (push (- c bar) acc))))))
    acc))

(deftest plot-pca-text
  (let* ((iris (load-dataset "iris")) (text (plot-pca iris :color-by "Species" :title "Iris")))
    (is (search "Iris" text)) (is (search "PC1 (73.0%)" text)) (is (search "PC2 (22.9%)" text))
    (is (search "o setosa" text)) (is (search "+ versicolor" text)) (is (search "x virginica" text))
    ;; each group has its own mark, and setosa lies apart from virginica along the first component
    (let ((o (%pca-plot-columns text #\o)) (x (%pca-plot-columns text #\x)) (plus (%pca-plot-columns text #\+)))
      (is (and o x plus))
      (is (< (reduce #'max o) (reduce #'min x))))
    ;; the other ways to say what to colour by
    (is (string= text (plot-pca iris :color-by :species :title "Iris")))
    (is (string= text (plot-pca iris :color-by (coerce (df-col iris "Species") 'list) :title "Iris")))
    (is (string= text (plot-pca (pca iris) :color-by (df-col iris "Species") :title "Iris")))
    ;; without groups: the braille scatter plot, with the same axes
    (let ((plain (plot-pca iris)))
      (is (search "PC1 (73.0%)" plain)) (is (not (search "setosa" plain))) (is (not (search "versicolor" plain))))
    ;; other components
    (is (search "PC3 (3.7%)" (plot-pca iris :x 3 :y 4)))
    (is (search "PC4 (0.5%)" (plot-pca iris :x 3 :y 4)))
    ;; many groups: the marks repeat and the key wraps
    (let ((t2 (plot-pca (mat (loop for i below 40 collect (list (mod (* i 7) 11) (mod (* i 5) 13) (mod (* i 3) 7)))) :color-by (loop for i below 40 collect (mod i 12)))))
      (is (search "11" t2)))
    ;; mistakes
    (is-equal :error (handler-case (plot-pca iris :color-by "Nosuch") (error () :error)))
    (is-equal :error (handler-case (plot-pca iris :color-by '(1 2 3)) (error () :error)))
    (is-equal :error (handler-case (plot-pca iris :x 5) (error () :error)))
    (is-equal :error (handler-case (plot-pca (mat '((1 2) (2 3) (3 5))) :color-by "g") (error () :error)))))

(defun %pca-pixels-of (img color x0 y0 x1 y1)
  "The x positions of the pixels of IMG inside the rectangle that are exactly COLOR."
  (let ((acc nil))
    (loop for y from y0 below y1 do (loop for x from x0 below x1 do (when (= (image-pixel img x y) color) (push x acc))))
    acc))

(deftest graph-pca-picture
  (let* ((iris (load-dataset "iris")) (g (graph-pca iris :color-by "Species" :title "Iris")) (img (graph-image g)))
    (is (graph-p g)) (is-equal :pca (graph-kind g))
    (is-equal 60 (graph-pcols g)) (is-equal 16 (graph-prows g))
    (is (string= (graph-text g) (plot-pca iris :color-by "Species" :title "Iris")))              ; the text plot is what it prints as elsewhere
    (let* ((w (image-width img)) (h (image-height img)))
      ;; the picture is wider than the plot: there is room on the right for the legend
      (is (> (graph-cols g) 60))
      (let* ((c0 (nth 0 *graph-category-colors*)) (c1 (nth 1 *graph-category-colors*)) (c2 (nth 2 *graph-category-colors*))
             (right (round (* w 0.84))))
        ;; every group has points in the plot (a dot's centre is exactly its colour), setosa to the left of virginica
        (let ((p0 (%pca-pixels-of img c0 0 0 right h)) (p1 (%pca-pixels-of img c1 0 0 right h)) (p2 (%pca-pixels-of img c2 0 0 right h)))
          (is (and p0 p1 p2))
          (is (< (reduce #'max p0) (reduce #'min p2))))
        ;; and the legend on the right shows a dot of each colour
        (is (%pca-pixels-of img c0 right 0 w h)) (is (%pca-pixels-of img c1 right 0 w h)) (is (%pca-pixels-of img c2 right 0 w h))))
    ;; without groups: one colour, no legend, a narrower picture
    (let ((plain (graph-pca iris)))
      (is (< (graph-cols plain) (graph-cols g)))
      (is (%pca-pixels-of (graph-image plain) (first *graph-category-colors*) 0 0 (image-width (graph-image plain)) (image-height (graph-image plain))))
      (is (null (%pca-pixels-of (graph-image plain) (second *graph-category-colors*) 0 0 (image-width (graph-image plain)) (image-height (graph-image plain))))))
    ;; the axes say what each component is; other components; colours of your own
    (is (graph-p (graph-pca iris :x 3 :y 4 :color-by "Species" :colors (list (rgb 200 0 0) (rgb 0 200 0) (rgb 0 0 200)))))
    (is (string= (graph-xlabel g) "PC1 (73.0%)")) (is (string= (graph-ylabel g) "PC2 (22.9%)"))
    ;; more groups than the legend has rows: it ends with "..." and nothing fails
    (is (graph-p (graph-pca (mat (loop for i below 30 collect (list (mod (* i 7) 11) (mod (* i 5) 13) (mod (* i 3) 7))))
                            :color-by (loop for i below 30 collect (format nil "group-~D" (mod i 15))) :height 5)))
    (is-equal :error (handler-case (graph-pca iris :x 9) (error () :error)))))
