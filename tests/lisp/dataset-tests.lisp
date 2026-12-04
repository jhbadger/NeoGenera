;;;; dataset-tests.lisp -- the built-in datasets: their values against R's published summaries, the dataset API, and
;;;; the results quoted in the data-analysis manual's walkthrough.  (Loaded after math-tests.lisp: uses NEAR.)

(in-package :cl)

(defun %ds-col (d name) (coerce (df-col d name) 'list))
(defun %ds-where (d column value)
  (df-filter d (lambda (row) (equal (funcall row column) value))))
(defun %ds-group-col (d group-column value column) (%ds-col (%ds-where d group-column value) column))

(deftest dataset-api
  (is-equal '("iris" "mtcars" "airquality" "toothgrowth") (list-datasets))
  (is-equal '(150 5) (let ((d (load-dataset "iris"))) (list (df-nrow d) (df-ncol d))))
  (is-equal '(32 12) (let ((d (load-dataset 'mtcars))) (list (df-nrow d) (df-ncol d))))
  (is-equal '(153 6) (let ((d (load-dataset :airquality))) (list (df-nrow d) (df-ncol d))))
  (is-equal '(60 3) (let ((d (load-dataset "ToothGrowth"))) (list (df-nrow d) (df-ncol d))))
  ;; each call is a fresh frame
  (let ((a (load-dataset "iris")) (b (load-dataset "iris")))
    (setf (aref (df-col a "Sepal.Length") 0) 99.0)
    (is (near 5.1 (aref (df-col b "Sepal.Length") 0))))
  (is (search "No dataset named nosuch" (handler-case (progn (load-dataset "nosuch") "") (error (e) (princ-to-string e)))))
  (let ((text (with-output-to-string (s) (describe-dataset "airquality" s))))
    (is (search "153 rows x 6 columns" text)) (is (search "Solar.R" text)) (is (search "Source:" text)))
  (let ((text (with-output-to-string (s) (show-datasets s))))
    (is (search "toothgrowth" text)) (is (search "150 x  5" text))))

(deftest dataset-iris-values
  ;; R: aggregate(. ~ Species, iris, mean) and sd; cor(iris[,1:4])
  (let ((d (load-dataset "iris")))
    (is-equal '("setosa" "versicolor" "virginica") (remove-duplicates (%ds-col d "Species") :test #'string= :from-end t))
    (loop for sp in '("setosa" "versicolor" "virginica")
          for means in '((5.006 3.428 1.462 0.246) (5.936 2.770 4.260 1.326) (6.588 2.974 5.552 2.026))
          for sds in '((0.3524897 0.3790644 0.1736640 0.1053856) (0.5161711 0.3137983 0.4699110 0.1977527) (0.6358796 0.3224966 0.5518947 0.2746501))
          do (loop for col in '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width") for m in means for s in sds
                   do (let ((x (%ds-group-col d "Species" sp col)))
                        (is-equal 50 (length x))
                        (is (near (mean x) m 1e-9))
                        (is (near (std-dev x) s 1e-6)))))
    (flet ((r (a b) (correlation (df-col d a) (df-col d b))))
      (is (near (r "Sepal.Length" "Sepal.Width") -0.1175698 1e-6))
      (is (near (r "Sepal.Length" "Petal.Length") 0.8717538 1e-6))
      (is (near (r "Sepal.Width" "Petal.Width") -0.3661259 1e-6))
      (is (near (r "Petal.Length" "Petal.Width") 0.9628654 1e-6)))))

(deftest dataset-mtcars-values
  (let ((d (load-dataset "mtcars")))
    (is-equal "Mazda RX4" (df-ref d 0 "model")) (is-equal "Volvo 142E" (df-ref d 31 "model"))
    (loop for col in '("mpg" "cyl" "disp" "hp" "drat" "wt" "qsec" "vs" "am" "gear" "carb")
          for m in '(20.09062 6.1875 230.7219 146.6875 3.596563 3.21725 17.84875 0.4375 0.40625 3.6875 2.8125)
          for s in '(6.026948 1.785922 123.9387 68.56287 0.5346787 0.9784574 1.786943 0.5040161 0.4989909 0.7378041 1.6152)
          do (is (near (mean (df-col d col)) m 1e-6)) (is (near (std-dev (df-col d col)) s 1e-5)))
    ;; R: lm(mpg ~ wt, mtcars); lm(mpg ~ wt + hp); glm(am ~ wt, binomial)
    (let ((f (lm (df-col d "mpg") (df-col d "wt"))))
      (is (near (aref (lm-fit-coefficients f) 0) 37.2851 1e-5)) (is (near (aref (lm-fit-coefficients f) 1) -5.3445 1e-4))
      (is (near (lm-fit-r-squared f) 0.7528 1e-4)))
    (let ((f (lm (df-col d "mpg") (list (df-col d "wt") (df-col d "hp")))))
      (is (vnear (coerce (lm-fit-coefficients f) 'list) '(37.22727 -3.87783 -0.03177) 1e-4)))
    (let ((g (glm (df-col d "am") (df-col d "wt") :family :binomial)))
      (is (vnear (coerce (glm-fit-coefficients g) 'list) '(12.040 -4.024) 1e-3)) (is (near (glm-fit-aic g) 23.176 1e-4)))))

(deftest dataset-airquality-values
  (let ((d (load-dataset "airquality")))
    (is-equal 37 (count nil (df-col d "Ozone"))) (is-equal 7 (count nil (df-col d "Solar.R")))
    (is-equal 0 (count nil (df-col d "Wind")))
    (loop for col in '("Ozone" "Solar.R" "Wind" "Temp") for m in '(42.12931 185.93151 9.957516 77.88235) for med in '(31.5 205 9.7 79)
          do (is (near (mean (df-col d col) :ignore-nil t) m 1e-6)) (is (near (median (df-col d col) :ignore-nil t) med)))
    ;; R: tapply(Ozone, Month, mean, na.rm = TRUE) and the same for Temp
    (let ((s (df-summarize d '("Month") (list "o" #'mean "Ozone") (list "t" #'mean "Temp"))))
      (is-equal '(5 6 7 8 9) (%ds-col s "Month"))
      (is (vnear (%ds-col s "o") '(23.61538 29.44444 59.11538 59.96154 31.44828) 1e-6))
      (is (vnear (%ds-col s "t") '(65.54839 79.1 83.90323 83.96774 76.9) 1e-6)))
    ;; R: lm(Ozone ~ Solar.R + Wind + Temp, airquality)  (complete cases)
    (let* ((cc (df-filter d (lambda (row) (and (funcall row "Ozone") (funcall row "Solar.R")))))
           (f (lm (df-col cc "Ozone") (mapcar (lambda (n) (df-col cc n)) '("Solar.R" "Wind" "Temp")))))
      (is-equal 111 (df-nrow cc))
      (is (vnear (coerce (lm-fit-coefficients f) 'list) '(-64.34208 0.05982 -3.33359 1.65209) 1e-4))
      (is (near (lm-fit-r-squared f) 0.6059 1e-3)))
    (is (near (correlation (df-col d "Ozone") (df-col d "Temp") :ignore-nil t) 0.6983603 1e-6))))

(deftest dataset-toothgrowth-values
  (let ((d (load-dataset "toothgrowth")))
    (let ((s (df-summarize d '("supp" "dose") (list "m" #'mean "len") (list "s" #'std-dev "len"))))
      (is-equal '("VC" "VC" "VC" "OJ" "OJ" "OJ") (%ds-col s "supp"))
      (is (vnear (%ds-col s "m") '(7.98 16.77 26.14 13.23 22.70 26.06) 1e-9))
      (is (vnear (%ds-col s "s") '(2.746634 2.515309 4.797731 4.459709 3.910953 2.655058) 1e-6)))
    ;; R: t.test(len ~ supp, ToothGrowth) -> t = 1.9153, df = 55.309, p-value = 0.06063
    (let ((h (t-test (%ds-group-col d "supp" "OJ" "len") :y (%ds-group-col d "supp" "VC" "len"))))
      (is (near (htest-statistic h) 1.9153 1e-4)) (is (near (htest-df h) 55.309 1e-4)) (is (near (htest-p-value h) 0.06063 1e-3)))))

(deftest dataset-walkthrough-results
  ;; the numbers the data-analysis manual's walkthrough prints
  (let* ((iris (load-dataset "iris"))
         (groups (mapcar (lambda (sp) (%ds-group-col iris "Species" sp "Sepal.Width")) '("setosa" "versicolor" "virginica"))))
    (is (near (htest-statistic (t-test (second groups) :y (third groups))) -3.20576 1e-5))
    (is (near (htest-statistic (anova-oneway groups)) 49.16004 1e-6))
    (is (near (htest-statistic (kruskal-wallis groups)) 63.57115 1e-6))
    ;; principal components: R prcomp(iris[,1:4], scale. = TRUE)$sdev^2
    (let ((ev (eigen-symmetric (correlation-matrix (mapcar (lambda (n) (df-col iris n)) '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width"))))))
      (is (vnear (coerce ev 'list) '(2.91849782 0.91403047 0.14675688 0.02071484) 1e-6)))
    (is (vnear (%ds-col (df-summarize iris '("Species") (list "r" #'median "Petal.Width")) "r") '(0.2 1.3 2.0)))))


(deftest df-subsetter
  (let* ((iris (load-dataset "iris")) (by (df-subsetter iris "Species")))
    ;; no argument: the values of the column, in order of appearance
    (is-equal '("setosa" "versicolor" "virginica") (funcall by))
    (is-equal '("setosa" "versicolor" "virginica") (df-levels iris "Species"))
    ;; a value: its rows; several: the rows of any of them
    (is-equal 50 (df-nrow (funcall by "virginica")))
    (is-equal '("virginica") (df-levels (funcall by "virginica") "Species"))
    (is-equal 100 (df-nrow (funcall by "setosa" "virginica")))
    (is-equal 0 (df-nrow (funcall by "nosuch")))
    (is-equal (df-names iris) (df-names (funcall by "setosa")))
    ;; the column may be named in any case, or as a keyword
    (is-equal 50 (df-nrow (funcall (df-subsetter iris "species") "setosa")))
    (is-equal 50 (df-nrow (funcall (df-subsetter iris :species) "setosa")))
    (is-equal :error (handler-case (df-subsetter iris "Nosuch") (error () :error))))
  ;; numbers match by value, and NIL is a missing value that is not a level
  (let* ((d (make-dframe '("n" "g") (list (vector 4 6 4 nil 8.0) (vector "a" "b" "c" "d" "e")))) (n (df-subsetter d "n")))
    (is-equal '(4 6 8.0) (funcall n))
    (is-equal 2 (df-nrow (funcall n 4.0)))
    (is-equal 1 (df-nrow (funcall n 8)))
    (is-equal 1 (df-nrow (funcall n nil)))
    (is-equal 3 (df-nrow (funcall n 4 6))))
  ;; the macro defines a function that keeps the frame it was given
  (let ((iris (load-dataset "iris")))
    (is-equal 'nb-test-species (define-df-subset nb-test-species iris "Species"))
    (is (fboundp 'nb-test-species))
    (is-equal '("setosa" "versicolor" "virginica") (nb-test-species))
    (is-equal 50 (df-nrow (nb-test-species "versicolor")))
    (is-equal 100 (df-nrow (nb-test-species "versicolor" "virginica")))))


(deftest table
  (let ((iris (load-dataset "iris")))
    ;; a column of a data frame: its values and how often each occurs, as a data frame
    (let ((tb (table iris "Species")))
      (is (dframe-p tb))
      (is-equal '("Species" "Freq") (df-names tb))
      (is-equal '("setosa" "versicolor" "virginica") (coerce (df-col tb "Species") 'list))
      (is-equal '(50 50 50) (coerce (df-col tb "Freq") 'list)))
    (is-equal '(50 50 50) (coerce (df-col (df-table iris "species") "Freq") 'list))
    (is-equal :error (handler-case (table iris) (error () :error))))
  ;; a sequence: sorted by value as R does, numbers first
  (let ((tb (table '("b" "a" "b" 3 "c" "b" 1 3))))
    (is-equal '("value" "Freq") (df-names tb))
    (is-equal '(1 3 "a" "b" "c") (coerce (df-col tb "value") 'list))
    (is-equal '(1 2 1 3 1) (coerce (df-col tb "Freq") 'list)))
  (is-equal '("x" "Freq") (df-names (table #(a b a) :name "x")))
  ;; by count, or in order of appearance
  (is-equal '(b a c) (coerce (df-col (table '(a b c b a b) :sort :count) "value") 'list))
  (is-equal '(c b a) (coerce (df-col (table '(c b a b) :sort nil) "value") 'list))
  ;; missing values are left out unless asked for
  (is-equal '(2 1) (coerce (df-col (table '(x nil x y nil nil)) "Freq") 'list))
  (let ((tb (table '(x nil x y nil nil) :missing t)))
    (is-equal '(x y nil) (coerce (df-col tb "value") 'list))
    (is-equal '(2 1 3) (coerce (df-col tb "Freq") 'list)))
  (is-equal 0 (df-nrow (table '()))))


(deftest df-typical
  ;; a small frame where row 2 sits at both medians
  (let* ((d (make-dframe '("name" "height" "weight")
                         (list (vector "a" "b" "c" "d" "e") (vector 150 165 170 175 190) (vector 50 80 70 60 95))))
         (tp (df-typical d)))
    (is-equal 1 (df-nrow tp))
    (is-equal '("name" "height" "weight" "distance") (df-names tp))
    (is-equal "c" (df-ref tp 0 "name"))
    (is (< (abs (df-ref tp 0 "distance")) 1e-9))
    ;; several, nearest first
    (let ((t3 (df-typical d :n 3)))
      (is-equal 3 (df-nrow t3))
      (is-equal "c" (df-ref t3 0 "name"))
      (is (apply #'<= (coerce (df-col t3 "distance") 'list))))
    ;; only some columns; more rows asked for than there are
    (is-equal "c" (df-ref (df-typical d :columns '("height")) 0 "name"))
    (is-equal 5 (df-nrow (df-typical d :n 10))))
  ;; missing values: a row is judged on the values it has, and one with none is left out
  (let ((d (make-dframe '("x" "y") (list (vector 1 2 3 nil nil) (vector 10 20 30 20 nil)))))
    (is-equal 4 (df-nrow (df-typical d :n 10)))
    (is-equal 20 (df-ref (df-typical d) 0 "y")))
  ;; scaling: a column measured in large units does not dominate
  (let ((iris (load-dataset "iris")))
    (is-equal 1 (df-nrow (df-typical iris)))
    (is-equal 4 (df-ncol (df-typical (df-select iris '("Sepal.Length" "Petal.Length" "Species")) :n 2)))
    (is-equal :error (handler-case (df-typical (df-select iris '("Species"))) (error () :error)))))
