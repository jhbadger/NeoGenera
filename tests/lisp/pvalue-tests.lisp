;;;; pvalue-tests.lisp -- PERMANOVA, and the p-values that box plots and PCA plots show.

(in-package :cl)

(defun %pv-ink-in (img x0 y0 x1 y1)
  "True if some pixel of IMG in the rectangle differs from the background pixel at 0, 0."
  (let ((bg (image-pixel img 0 0)))
    (block found
      (loop for y from (round y0) below (round y1) do (loop for x from (round x0) below (round x1) do (when (/= (image-pixel img x y) bg) (return-from found t))))
      nil)))

(deftest permanova-statistic
  ;; four points on a line: groups {0, 2} and {10, 12}; SS total 104, within 4, between 100: F = (100/1) / (4/2) = 50
  (let ((h (permanova (matrix-from-columns (list '(0 2 10 12))) '(a a b b) :permutations 999)))
    (is (< (abs (- 50.0 (htest-statistic h))) 1e-9))
    (is-equal '(1 2) (htest-df h))
    (is (< (abs (- (/ 100.0 104.0) (getf (htest-details h) :r-squared))) 1e-9))
    (is (< (abs (- 4.0 (getf (htest-details h) :ss-within))) 1e-9))
    ;; of the 6 ways to split 4 points into two pairs, only this one and its mirror image are as extreme: p = 1/3
    (is (< (abs (- 0.3333 (htest-p-value h))) 0.08))
    (is-equal 999 (getf (htest-details h) :permutations)))
  ;; with one variable and two groups, PERMANOVA's pseudo-F is the F of a one-way ANOVA
  (let* ((a '(1.0 2.0 3.5 2.2 1.7)) (b '(3.0 4.5 5.1 4.2 3.9 6.0))
         (h (permanova (matrix-from-columns (list (append a b))) (append (mapcar (constantly "a") a) (mapcar (constantly "b") b)) :permutations 99)))
    (is (< (abs (- (htest-statistic h) (htest-statistic (anova-oneway (list a b))))) 1e-8)))
  ;; and so is it with three groups
  (let* ((a '(1 2 3 2)) (b '(4 5 6 5 7)) (c '(9 8 10)) (all (append a b c))
         (h (permanova (matrix-from-columns (list all)) (append (mapcar (constantly 1) a) (mapcar (constantly 2) b) (mapcar (constantly 3) c)) :permutations 99)))
    (is (< (abs (- (htest-statistic h) (htest-statistic (anova-oneway (list a b c))))) 1e-8))
    (is-equal '(2 9) (htest-df h)))
  ;; R2 and F are two views of the same sums of squares
  (let* ((iris (load-dataset "iris")) (h (permanova (df->matrix iris '("Sepal.Length" "Petal.Length")) (coerce (df-col iris "Species") 'list) :permutations 49))
         (f (htest-statistic h)) (r2 (getf (htest-details h) :r-squared)))
    (is (< (abs (- r2 (/ (* f 2) (+ (* f 2) 147)))) 1e-9))))

(deftest permanova-distances-and-permutations
  ;; a matrix of distances gives the same statistic as the data it comes from
  (let* ((x (mat '((1 2) (2 1) (3 5) (8 9) (9 7) (7 8) (2 2) (9 9)))) (labels '(a a a b b b a b)) (n 8) (d (make-matrix n n)))
    (dotimes (i n) (dotimes (j n) (setf (mref d i j) (sqrt (loop for k below 2 sum (square (- (mref x i k) (mref x j k))))))))
    (is (< (abs (- (htest-statistic (permanova x labels :permutations 49)) (htest-statistic (permanova d labels :permutations 49 :distances t)))) 1e-9)))
  ;; the p-value is repeatable and cannot be below 1 / (permutations + 1)
  (let* ((iris (load-dataset "iris")) (m (df->matrix iris '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width"))) (sp (coerce (df-col iris "Species") 'list)))
    (is-equal 0.001 (htest-p-value (permanova m sp)))
    (is (< (abs (- 0.01 (htest-p-value (permanova m sp :permutations 99)))) 1e-9))
    (let ((mixed (loop for i below 150 collect (mod (* i 7) 3))))              ; labels unrelated to the data
      (let ((p1 (htest-p-value (permanova m mixed :permutations 199 :rng (make-rng 3)))) (p2 (htest-p-value (permanova m mixed :permutations 199 :rng (make-rng 3)))))
        (is-equal p1 p2) (is (> p1 0.05)) (is (<= p1 1.0))))
    (is (> (htest-statistic (permanova m sp :permutations 9)) 50)))
  ;; groups that do not vary inside: the statistic is infinite, the p-value the smallest there is
  (let ((h (permanova (mat '((0) (0) (5) (5))) '(a a b b) :permutations 99)))
    (is (> (htest-statistic h) 1e30)) (is-equal 1.0 (getf (htest-details h) :r-squared)))
  ;; mistakes
  (is-equal :error (handler-case (permanova (mat '((1) (2) (3))) '(a a a)) (error () :error)))                  ; one group
  (is-equal :error (handler-case (permanova (mat '((1) (2) (3))) '(a b c)) (error () :error)))                  ; as many groups as observations
  (is-equal :error (handler-case (permanova (mat '((1) (2) (3))) '(a b)) (error () :error)))                    ; wrong number of labels
  (is-equal :error (handler-case (permanova (mat '((1 2) (2 3) (3 4) (4 5))) '(a a b b) :distances t) (error () :error))))  ; not square

(deftest boxplot-p-values
  (let* ((iris (load-dataset "iris")) (sp '("setosa" "versicolor" "virginica"))
         (by (mapcar (lambda (s) (df-col (df-filter iris (lambda (row) (string= (funcall row "Species") s))) "Sepal.Width")) sp)))
    ;; text: ANOVA for three groups, Mann-Whitney for two, nothing for one or on request
    (let ((text (plot-boxplot by :labels sp)))
      (is (search "ANOVA F(2, 147) = 49.16, p < 0.001" text))
      (is (string= (car (last (split-lines text))) (%string-concat "           " "ANOVA F(2, 147) = 49.16, p < 0.001"))))
    (is (search "Mann-Whitney U = 2312, p < 0.001" (plot-boxplot (list (first by) (second by)))))
    (is (not (search "p " (plot-boxplot by :p-value nil))))
    (is (not (search "ANOVA" (plot-boxplot (list (first by))))))
    ;; a moderate p-value has three decimals, as the test computes it
    (let* ((a '(1 2 3 4 5 6)) (b '(3 4 5 6 8 9)) (p (htest-p-value (mann-whitney a b))))
      (is (> p 0.01)) (is (search (format nil "p = ~,3F" p) (plot-boxplot (list a b)))))
    ;; any test result can be shown
    (is (search "Kruskal-Wallis rank sum test: p < 0.001" (plot-boxplot by :p-value (kruskal-wallis by))))
    ;; missing values do not matter
    (is (search "Mann-Whitney" (plot-boxplot (list '(1 2 3 nil 4) '(5 6 7 8)))))
    ;; groups too small for a test: no line, no error
    (is (not (search "ANOVA" (plot-boxplot (list '(1) '(2) '(3))))))
    ;; the picture: the test is part of it, at the top right, and is GRAPH-TEST
    (let* ((g (graph-boxplot by :labels sp :title "T")) (plain (graph-boxplot by :labels sp :title "T" :p-value nil)) (img (graph-image g)))
      (is (htest-p (graph-test g))) (is (search "analysis of variance" (htest-method (graph-test g))))
      (is (null (graph-test plain)))
      (is (%pv-ink-in img (* 0.55 (image-width img)) 0 (image-width img) (- (/ (image-height img) (graph-rows g)) 3)))
      (let ((pimg (graph-image plain))) (is (not (%pv-ink-in pimg (* 0.55 (image-width pimg)) 0 (image-width pimg) (- (/ (image-height pimg) (graph-rows plain)) 3)))))
      (is (string= (graph-text g) (plot-boxplot by :labels sp :title "T"))))
    ;; without a title the note still gets a row of its own
    (is-equal (+ 1 (graph-rows (graph-boxplot by :labels sp :p-value nil))) (graph-rows (graph-boxplot by :labels sp)))
    (is (graph-p (graph-boxplot by :labels sp :p-value (kruskal-wallis by))))))

(deftest pca-permanova
  (let* ((iris (load-dataset "iris")) (text (plot-pca iris :color-by "Species")))
    (is-equal "PERMANOVA F = 191.30, R2 = 0.72, p = 0.001" (car (last (split-lines text))))
    (is (search "p = 0.010" (plot-pca iris :color-by "Species" :permutations 99)))              ; 99 permutations: at best 1/100
    (is (string= text (plot-pca iris :color-by "Species")))                                     ; repeatable
    (is (not (search "PERMANOVA" (plot-pca iris :color-by "Species" :p-value nil))))
    (is (not (search "PERMANOVA" (plot-pca iris))))                                             ; no groups, no test
    ;; the picture shows it at the top right and keeps the test
    (let* ((g (graph-pca iris :color-by "Species" :title "Iris")) (img (graph-image g)) (w (image-width img)))
      (is (htest-p (graph-test g))) (is (< (abs (- 191.30 (htest-statistic (graph-test g)))) 0.01))
      (is (%pv-ink-in img (* 0.4 w) 0 (* 0.75 w) (- (/ (image-height img) (graph-rows g)) 3)))
      (is (string= (graph-text g) (plot-pca iris :color-by "Species" :title "Iris")))
      (let* ((plain (graph-pca iris :color-by "Species" :title "Iris" :p-value nil)) (pimg (graph-image plain)))
        (is (null (graph-test plain)))
        (is (not (%pv-ink-in pimg (* 0.4 (image-width pimg)) 0 (* 0.75 (image-width pimg)) (- (/ (image-height pimg) (graph-rows plain)) 3))))))
    (is (null (graph-test (graph-pca iris))))                                                   ; no groups
    ;; a test result worked out beforehand is shown as it is, which saves doing it again
    (let ((h (permanova (pca-scores (pca iris)) (coerce (df-col iris "Species") 'list) :permutations 19)))
      (is-equal h (graph-test (graph-pca iris :color-by "Species" :p-value h)))
      (is (search "p = 0.050" (plot-pca iris :color-by "Species" :p-value h))))
    ;; all the groups the same, or one group per observation: no test, and no error
    (let ((m (mat (loop for i below 12 collect (list (mod (* i 5) 7) (mod (* i 3) 5))))))
      (is (null (graph-test (graph-pca m :color-by (loop repeat 12 collect "same")))))
      (is (null (graph-test (graph-pca m :color-by (loop for i below 12 collect i)))))
      (is (not (search "PERMANOVA" (plot-pca m :color-by (loop for i below 12 collect (mod i 12)))))))
    ;; groups that are not different: a large p-value
    (let* ((m (mat (loop for i below 60 collect (list (mod (* i 7) 11) (mod (* i 5) 13) (mod (* i 3) 7)))))
           (h (graph-test (graph-pca m :color-by (loop for i below 60 collect (mod i 3))))))
      (is (> (htest-p-value h) 0.05)))))
