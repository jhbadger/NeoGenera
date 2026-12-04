;;;; wrangle-tests.lisp -- data frame verbs (bind, pivot, group-modify, ...) and the R-compatible rank tests used with them.
;;;; Expected p-values are R's (wilcox.test, cor.test(method = "spearman", exact = FALSE), p.adjust) -- the airquality case is the
;;;; example in R's ?wilcox.test; the others were computed with an independent numpy/mpmath implementation of R's algorithms.
;;;; (Loaded after math-tests.lisp: uses NEAR.)

(in-package :cl)

(defun %wr-col (d name) (coerce (df-col d name) 'list))
(defun %wr-rows (d) (loop for i from 0 below (df-nrow d) collect (df-row d i)))

(deftest wilcoxon-matches-r
  ;; R: wilcox.test(Ozone ~ Month, airquality, subset = Month %in% c(5, 8))  ->  W = 127.5, p-value = 0.0001208
  (let* ((aq (load-dataset "airquality"))
         (may (%wr-col (df-filter aq (lambda (r) (= (funcall r "Month") 5))) "Ozone"))
         (aug (%wr-col (df-filter aq (lambda (r) (= (funcall r "Month") 8))) "Ozone"))
         (h (mann-whitney may aug :ignore-nil t)))
    (is (near (htest-statistic h) 127.5))
    (is (near (htest-p-value h) 0.0001208 1e-3))
    (is (search "continuity" (htest-method h)))
    ;; without :ignore-nil a missing value is an error, not a silent wrong answer
    (signals-error (mann-whitney may aug)))
  ;; ties: normal approximation with tie correction
  (let ((h (mann-whitney '(1 2 2 3 4 5 5 6) '(2 5 7 8 8 9 10))))
    (is (near (htest-statistic h) 8.0))
    (is (near (htest-p-value h) 0.022903402593522998 1e-6)))
  ;; no ties, small samples: exact
  (is (search "exact" (htest-method (mann-whitney '(1 3 5) '(2 4 6 8))))))

(deftest signed-rank-matches-r
  ;; zeros: R drops them and uses the normal approximation (no exact p) -- V = 35 with 9 differences
  (let ((h (wilcoxon-signed-rank '(1.5 -0.5 2 0 3 3 -1 0.5 2.5 -2))))
    (is (near (htest-statistic h) 35.0))
    (is (near (htest-p-value h) 0.15404354654375096 1e-6))
    (is (search "signed rank" (htest-method h))))
  ;; ties without zeros
  (let ((h (wilcoxon-signed-rank '(1 2 2 -3 4 5 6 7 -8 9))))
    (is (near (htest-statistic h) 42.0))
    (is (near (htest-p-value h) 0.15330922384913978 1e-6)))
  ;; paired, with missing values dropped pair-wise
  (let ((a (wilcoxon-signed-rank '(5 6 7 nil 9 12) :y '(4 4 4 3 nil 2) :ignore-nil t))
        (b (wilcoxon-signed-rank '(5 6 7 12) :y '(4 4 4 2))))
    (is (near (htest-p-value a) (htest-p-value b)))
    (is (near (htest-statistic a) (htest-statistic b)))))

(deftest spearman-test-matches-r
  ;; R: cor.test(x, y, method = "spearman", exact = FALSE) with ties: rho 0.9329442, p = 8.153e-05
  (let ((h (cor-test '(1 2 3 4 5 6 7 8 9 10) '(2 1 4 3 6 6 8 12 9 9) :method :spearman)))
    (is (near (htest-estimate h) 0.9329441729782294 1e-9))
    (is (near (htest-p-value h) 8.15345864194932e-05 1e-6)))
  ;; missing values dropped pair-wise
  (let ((h (cor-test '(1 2 3 4 5 6 7 8 9 10 nil 5) '(2 1 4 3 6 6 8 12 9 9 3 nil) :method :spearman :ignore-nil t)))
    (is (near (htest-estimate h) 0.9329441729782294 1e-9)))
  ;; a perfect rank correlation: p = 0, as R
  (is (= 0.0 (htest-p-value (cor-test '(1 2 3 4 5) '(2 4 6 8 10) :method :spearman)))))

(deftest cor-test-undefined-cases
  ;; a constant variable (or fewer than 3 pairs): R gives NA with a warning; here NIL, which P-ADJUST passes through
  (let ((h (cor-test '(1 2 3 4 5) '(7 7 7 7 7) :method :spearman)))
    (is (null (htest-p-value h))) (is (null (htest-estimate h))))
  (is (null (htest-p-value (cor-test '(1 2) '(3 4)))))
  (is (null (htest-p-value (cor-test '(2 2 2) '(1 2 3) :method :pearson))))
  (is-equal (list nil 0.5) (let ((r (p-adjust (list nil 0.5) :bh))) r)))

(deftest p-adjust-with-missing-values
  ;; R: p.adjust(c(0.01, 0.04, 0.03, 0.005, 0.2, 0.5), "BH")
  (is (every (lambda (a b) (near a b 1e-12)) (p-adjust '(0.01 0.04 0.03 0.005 0.2 0.5) :bh) '(0.03 0.06 0.06 0.03 0.24 0.5)))
  ;; NA stays NA and does not count: p.adjust(c(0.01, 0.04, NA, 0.005, 0.2, 0.5), "BH") has n = 5
  (let ((r (p-adjust '(0.01 0.04 nil 0.005 0.2 0.5) :bh)))
    (is (null (third r)))
    (is (every (lambda (a b) (near a b 1e-9)) (remove nil r) '(0.025 0.06666666666666667 0.025 0.25 0.5)))))

(deftest bind-rows-and-friends
  (let* ((a (make-dframe '("id" "x") (list '(1 2) '(10 20))))
         (b (make-dframe '("id" "y") (list '(3) '(7))))
         (u (df-bind-rows a b nil)))
    (is-equal '("id" "x" "y") (df-names u))
    (is-equal '(1 2 3) (%wr-col u "id"))
    (is-equal '(10 20 nil) (%wr-col u "x"))
    (is-equal '(nil nil 7) (%wr-col u "y"))
    (is-equal 0 (df-nrow (df-bind-rows))))
  (let ((d (make-dframe '("a" "b" "c") (list '(1 1 2 2 1) '("x" "y" "x" "y" "x") '(5 6 7 8 9)))))
    (is-equal '("a" "B" "c") (df-names (df-rename d "b" "B")))
    (is-equal '("a" "c") (df-names (df-drop d '("b"))))
    (is-equal '((1 "x" 5) (1 "y" 6) (2 "x" 7) (2 "y" 8)) (%wr-rows (df-distinct d '("a" "b"))))
    (is-equal '(1 2) (%wr-col (df-distinct d '("a")) "a"))
    (let ((s (df-set-column d "c" '(0 0 0 0 0))))
      (is-equal '("a" "b" "c") (df-names s))
      (is-equal '(0 0 0 0 0) (%wr-col s "c")))
    (is-equal '("a" "b" "c" "z") (df-names (df-set-column d "z" '(1 2 3 4 5)))))
  (is-equal 3 (coalesce nil nil 3 4))
  (is (null (coalesce nil nil))))

(deftest pivot-round-trip
  (let* ((wide (make-dframe '("patient" "W1" "W3") (list '("p1" "p2" "p3") '(1.0 2.0 nil) '(1.5 nil 3.5))))
         (long (df-pivot-longer wide '("W1" "W3") :names-to "time" :values-to "npx")))
    (is-equal '("patient" "time" "npx") (df-names long))
    (is-equal '("p1" "p1" "p2" "p2" "p3" "p3") (%wr-col long "patient"))
    (is-equal '("W1" "W3" "W1" "W3" "W1" "W3") (%wr-col long "time"))
    (is-equal '(1.0 1.5 2.0 nil nil 3.5) (%wr-col long "npx"))
    (let ((back (df-pivot-wider long :names-from "time" :values-from "npx")))
      (is-equal (df-names wide) (df-names back))
      (is-equal (%wr-rows wide) (%wr-rows back)))
    ;; missing combinations become NIL; numeric names become text; explicit id columns
    (let ((w (df-pivot-wider (df-take-rows long '(0 1 2)) :names-from "time" :values-from "npx")))
      (is-equal '(("p1" 1.0 1.5) ("p2" 2.0 nil)) (%wr-rows w)))
    (let ((w (df-pivot-wider (make-dframe '("k" "n" "v" "junk") (list '("a" "a") '(1 2) '(5 6) '(0 0))) :names-from "n" :values-from "v" :id-cols '("k"))))
      (is-equal '("k" "1" "2") (df-names w))
      (is-equal '(("a" 5 6)) (%wr-rows w)))
    ;; duplicates are an error
    (signals-error (df-pivot-wider (make-dframe '("k" "n" "v") (list '("a" "a") '("x" "x") '(1 2))) :names-from "n" :values-from "v"))))

(deftest group-modify-and-transform
  (let* ((d (make-dframe '("g" "h" "v") (list '("a" "a" "b" "b" "b" "c") '(1 1 1 2 2 1) '(1 3 10 20 30 7))))
         (r (df-group-modify d '("g")
                             (lambda (sub key)
                               (declare (ignorable key))
                               (when (> (df-nrow sub) 1)   ; group c has one row: left out
                                 (list (cons "n" (df-nrow sub)) (cons "mean" (mean (%wr-col sub "v")))))))))
    (is-equal '("g" "n" "mean") (df-names r))
    (is-equal '(("a" 2 2.0) ("b" 3 20.0)) (%wr-rows r)))
  ;; a function returning a frame: several rows per group, key columns repeated; the key is passed too
  (let* ((d (make-dframe '("g" "v") (list '("a" "b" "a") '(1 2 3))))
         (r (df-group-modify d '("g") (lambda (sub key) (declare (ignorable key)) (df-sort sub "v" :descending t)))))
    (is-equal '(("a" 3) ("a" 1) ("b" 2)) (%wr-rows r)))
  (let ((keys nil))
    (df-group-modify (make-dframe '("g" "h" "v") (list '("a" "a" "b") '(1 2 1) '(1 2 3)))
                     '("g" "h") (lambda (sub key) (declare (ignore sub)) (setq keys (cons key keys)) nil))
    (is-equal '(("a" 1) ("a" 2) ("b" 1)) (reverse keys)))
  ;; centre every group on its median, rows keep their order; a missing value stays missing
  (let* ((d (make-dframe '("run" "x") (list '("A" "B" "A" "B" "A") '(1 10 3 nil 5))))
         (c (df-group-transform d '("run") "x"
                                (lambda (v) (let ((m (median v :ignore-nil t))) (mapcar (lambda (x) (and x (- x m))) v))))))
    (is-equal '(-2 0 0 nil 2) (mapcar (lambda (x) (and x (round x))) (%wr-col c "x")))
    (let ((c2 (df-group-transform d '("run") "x" (lambda (v) v) :name "copy")))
      (is-equal '("run" "x" "copy") (df-names c2))))
  (signals-error (df-group-transform (make-dframe '("g" "x") (list '(1 1) '(1 2))) '("g") "x" (lambda (v) (cdr v)))))

(deftest join-on-several-columns
  (let* ((a (make-dframe '("p" "t" "x") (list '("p1" "p1" "p2") '("W1" "W3" "W1") '(1 2 3))))
         (b (make-dframe '("p" "t" "y") (list '("p1" "p2" "p1") '("W3" "W1" "W1") '(30 31 10))))
         (j (df-join a b '("p" "t"))))
    (is-equal '("p" "t" "x" "y") (df-names j))
    (is-equal '(("p1" "W1" 1 10) ("p1" "W3" 2 30) ("p2" "W1" 3 31)) (%wr-rows j))
    (is-equal '(nil 30 nil) (%wr-col (df-join a (df-take-rows b '(0)) '("p" "t") :type :left) "y"))))

(deftest marker-screen-pipeline
  ;; the shape of the NLR report: long table (patient, marker, x) + patient groups -> one test per marker -> BH over markers
  (let* ((rows (loop for m in '("m1" "m2" "m3")
                     append (loop for p from 1 to 12
                                  collect (list m p (cond ((string= m "m1") (+ (* 2.0 p) (if (oddp p) 0.3 -0.3)))   ; rises steeply with p
                                                          ((string= m "m2") (if (oddp p) 1.0 1.1))                   ; noise-like
                                                          (t (- 12.0 p (if (evenp p) 0.2 0)))))))) ; falls with p
         (long (df-from-rows '("marker" "pid" "x") rows))
         (groups (make-dframe '("pid" "grp") (list (loop for p from 1 to 12 collect p) (loop for p from 1 to 12 collect (if (> p 6) "High" "Low")))))
         (d (df-join long groups "pid"))
         (res (df-group-modify d '("marker")
                               (lambda (sub key) (declare (ignore key))
                                 (let* ((x (%wr-col sub "x")) (g (%wr-col sub "grp")) (pid (%wr-col sub "pid"))
                                        (hi (loop for v in x for k in g when (string= k "High") collect v))
                                        (lo (loop for v in x for k in g when (string= k "Low") collect v)))
                                   (list (cons "n" (length x))
                                         (cons "l2fc" (- (mean hi) (mean lo)))
                                         (cons "p_hl" (htest-p-value (mann-whitney hi lo)))
                                         (cons "rho" (htest-estimate (cor-test pid x :method :spearman)))
                                         (cons "p_rho" (htest-p-value (cor-test pid x :method :spearman))))))))
         (res (df-set-column res "fdr" (p-adjust (%wr-col res "p_hl") :bh))))
    (is-equal '("marker" "n" "l2fc" "p_hl" "rho" "p_rho" "fdr") (df-names res))
    (is-equal '("m1" "m2" "m3") (%wr-col res "marker"))
    (is (> (df-ref res 0 "l2fc") 0)) (is (< (df-ref res 2 "l2fc") 0))
    (is (> (df-ref res 0 "rho") 0.99)) (is (< (df-ref res 2 "rho") -0.99))
    (is (< (df-ref res 0 "fdr") 0.01))
    (is (> (df-ref res 1 "fdr") 0.05))))

(deftest rank-tests-exact-switch
  ;; R: wilcox.test(x, y, exact = FALSE) uses the normal approximation even for small samples without ties
  (let* ((a '(1.1 2.3 3.2 4.8 5.1 6.9)) (b '(0.4 1.9 2.8 3.5 7.7 8.2 9.3))
         (ex (mann-whitney a b)) (ap (mann-whitney a b :exact nil)))
    (is (search "exact" (htest-method ex))) (is (not (search "exact" (htest-method ap))))
    (is (not (near (htest-p-value ex) (htest-p-value ap) 1e-6))))
  (let* ((d '(1.5 -0.5 2.1 3.2 -1.1 4.4 2.7 0.9)) (ex (wilcoxon-signed-rank d)) (ap (wilcoxon-signed-rank d :exact nil)))
    (is (near (htest-statistic ex) 32.0)) (is (near (htest-statistic ap) 32.0))
    (is (not (near (htest-p-value ex) (htest-p-value ap) 1e-6)))
    ;; V = 32 (positive ranks 2+4+5+6+7+8), n = 8: the approximation is z = (32 - 18 - 0.5) / sqrt(8 * 9 * 17 / 24), continuity-corrected
    (is (near (htest-p-value ap) (* 2 (pnorm (- (/ (- 32 18 0.5) (sqrt (/ (* 8 9 17) 24.0)))))) 1e-9))))
