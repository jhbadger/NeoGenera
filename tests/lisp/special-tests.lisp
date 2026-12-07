;;;; special-tests.lisp -- phase S6 of the symbolic layer: special functions and symbolic probability.
;;;; Values are checked against closed forms, the numeric statistics library (PNORM, PEXP, PPOIS, ...), and numerical integration.

(in-package :cl)

(defun %sp-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %sp-at (e &rest binds) (evaluate-expr e (loop for (a b) on binds by #'cddr collect (cons a b))))
(defun %sp-simpson (f lo hi n)
  (let* ((h (/ (- hi lo) n)) (s (+ (funcall f lo) (funcall f hi))))
    (loop for i from 1 below n do (setq s (+ s (* (if (oddp i) 4 2) (funcall f (+ lo (* i h)))))))
    (* s (/ h 3))))
(defun %sp-num (e) (evaluate-expr e nil))
(defun %sp-num-deriv (e x0)
  "Central difference of the expression E (in X) at X0."
  (let ((h 1e-5)) (/ (- (%sp-at e 'x (+ x0 h)) (%sp-at e 'x (- x0 h))) (* 2 h))))

(deftest special-exact-values
  (is-equal 24 (simplify '(gamma 5)))
  (is-equal '(expt pi 1/2) (simplify '(gamma 1/2)))
  (is-equal '(* 15/8 (expt pi 1/2)) (simplify '(gamma 7/2)))
  (is-equal '(* -2 (expt pi 1/2)) (simplify '(gamma -1/2)))
  (is-equal '(gamma 0) (simplify '(gamma 0)))                                            ; a pole is left alone
  (is-equal '(gamma n) (simplify '(gamma n)))
  (is-equal 1/12 (simplify '(beta 2 3)))
  (is-equal 'pi (simplify '(beta 1/2 1/2)))
  (is-equal '(* 1/6 (expt pi 2)) (simplify '(zeta 2)))
  (is-equal '(* 1/90 (expt pi 4)) (simplify '(zeta 4)))
  (is-equal -1/2 (simplify '(zeta 0)))
  (is-equal -1/12 (simplify '(zeta -1)))
  (is-equal 1/120 (simplify '(zeta -3)))
  (is-equal '(zeta 3) (simplify '(zeta 3)))
  (is-equal '(* -1 euler-gamma) (simplify '(digamma 1)))
  (is-equal '(+ 11/6 (* -1 euler-gamma)) (simplify '(digamma 4)))
  (is-equal '(* 1/6 (expt pi 2)) (simplify '(polygamma 1 1)))
  (is-equal 0 (simplify '(erf 0)))
  (is-equal 1 (simplify '(erfc 0)))
  (is-equal 0 (simplify '(lambert-w 0)))
  (is-equal 1 (simplify '(bessel-j 0 0)))
  (is-equal 0 (simplify '(bessel-j 2 0)))
  (is-equal '(* -1 (bessel-j 1 x)) (simplify '(bessel-j -1 x)))                          ; J_-n = (-1)^n J_n
  (is-equal '(bessel-i 1 x) (simplify '(bessel-i -1 x)))
  (is-equal -1 (simplify '(* i i)))
  (is-equal 'i (simplify '(expt i 5))))

(deftest special-numeric-values
  ;; reference values to 12 digits
  (is (near (%sp-num '(gamma 0.5)) (sqrt pi) 1e-12))
  (is (near (%sp-num '(digamma 1.0)) -0.5772156649015329 1e-12))
  (is (near (%sp-num '(digamma 0.3)) -3.502524222200133 1e-10))                          ; reflection formula
  (is (near (%sp-num '(polygamma 1 1.0)) (/ (* pi pi) 6) 1e-12))
  (is (near (%sp-num '(polygamma 2 1.0)) (* -2 1.2020569031595942) 1e-12))
  (is (near (%sp-num '(zeta 2.0)) (/ (* pi pi) 6) 1e-12))
  (is (near (%sp-num '(zeta 3.0)) 1.2020569031595942 1e-12))
  (is (near (%sp-num '(zeta 1.5)) 2.612375348685488 1e-10))
  (is (near (%sp-num '(lambert-w 1.0)) 0.5671432904097838 1e-12))                        ; the omega constant
  (is (near (* (%sp-num '(lambert-w 100.0)) (exp (%sp-num '(lambert-w 100.0)))) 100.0 1e-10))
  (is (near (* (%sp-num '(lambert-w -0.3)) (exp (%sp-num '(lambert-w -0.3)))) -0.3 1e-12))
  (is (near (%sp-num '(bessel-j 0 1.0)) 0.7651976865579666 1e-12))
  (is (near (%sp-num '(bessel-j 1 2.5)) 0.4970941024642741 1e-12))
  (is (near (%sp-num '(bessel-i 0 1.0)) 1.2660658777520084 1e-12))
  (is (near (%sp-num '(beta 2.5 1.5)) (/ (* (gamma-function 2.5) (gamma-function 1.5)) 6.0) 1e-12))
  (is (near (%sp-num '(erf 0.5)) 0.5204998778130465 1e-12))
  (is (search "lambert-w is not real" (%sp-error (lambda () (%sp-num '(lambert-w -1.0))))))
  (is (search "pole" (%sp-error (lambda () (%sp-num '(digamma -2.0)))))))

(deftest special-derivatives
  ;; each symbolic derivative agrees with a central difference
  (dolist (e '((gamma x) (loggamma x) (digamma x) (erf (* 2 x)) (erfc x) (lambert-w x) (beta x 2) (bessel-j 0 x) (bessel-j 2 x) (bessel-i 1 x)
               (polygamma 1 x) (* x (erf x))))
    (let ((x0 1.3)) (is (near (%sp-at (differentiate e 'x) 'x x0) (%sp-num-deriv e x0) 1e-5))))
  (is-equal '(* (digamma x) (gamma x)) (differentiate '(gamma x) 'x))
  (is-equal '(polygamma 1 x) (differentiate '(digamma x) 'x))
  (is-equal '(* -1 (bessel-j 1 x)) (differentiate '(bessel-j 0 x) 'x))
  (is (search "Cannot differentiate" (%sp-error (lambda () (differentiate '(zeta x) 'x))))))

(deftest special-integrals-series-limits
  (is-equal '(* 1/2 (erf x) (expt pi 1/2)) (integrate '(exp (* -1 (expt x 2))) 'x))
  (is-equal '(expt pi 1/2) (definite-integral '(exp (* -1 (expt x 2))) 'x '(- infinity) 'infinity))
  (is-equal '(* 1/2 (expt pi 1/2)) (definite-integral '(exp (* -1 (expt x 2))) 'x 0 'infinity))
  (is (near (%sp-at (definite-integral '(exp (+ (* -2 (expt x 2)) (* 3 x))) 'x '(- infinity) 'infinity)) (* (exp 9/8) (sqrt (/ pi 2))) 1e-12))
  (dolist (e '((erf x) (erfc (* 2 x)) (digamma x) (exp (+ (* -2 (expt x 2)) (* 3 x)))))
    (let ((anti (integrate e 'x))) (is (near (%sp-num-deriv anti 0.8) (%sp-at e 'x 0.8) 1e-6))))
  (is-equal '(series-data x 0 ((* 2 (expt pi -1/2)) 0 (* -2/3 (expt pi -1/2)) 0 (* 1/5 (expt pi -1/2))) 1 6 1) (series '(erf x) 'x 0 5))
  (is-equal '(series-data x 0 (1 -1 3/2 -8/3) 1 5 1) (series '(lambert-w x) 'x 0 4))    ; sum of (-n)^(n-1) x^n / n!
  (is-equal '(series-data x 0 ((* -1 euler-gamma) (* 1/12 (expt pi 2))) 1 3 1) (series '(loggamma (+ 1 x)) 'x 0 2))
  (is-equal '(* 2 (expt pi -1/2)) (limit '(/ (erf x) x) 'x 0))
  (is-equal 1 (limit '(erf x) 'x 'infinity))
  (is-equal 0 (limit '(erfc x) 'x 'infinity)))

(deftest probability-functions
  (is-equal '(* (exp (* -1/2 (expt x 2))) (expt (* 2 pi) -1/2)) (distribution-pdf '(normal 0 1) 'x))
  (is (near (%sp-num (distribution-cdf '(normal 0 1) 1.0)) (pnorm 1.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(normal 2 3) 4.5)) (pnorm 4.5 :mean 2.0 :sd 3.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(exponential 2) 0.7)) (pexp 0.7 :rate 2.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(uniform 1 5) 2.5)) (punif 2.5 :min 1.0 :max 5.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(poisson 3) 4)) (ppois 4 3.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(binomial 10 1/3) 4)) (pbinom 4 10 (/ 1.0 3.0)) 1e-12))
  (is (near (%sp-num (distribution-cdf '(gamma 3 2) 4.0)) (pgamma 4.0 3.0 :scale 2.0) 1e-12))
  (is-equal 0 (distribution-cdf '(exponential 1) -2))                                  ; outside the support
  (is-equal 1 (distribution-cdf '(uniform 0 1) 3))
  (is-equal 'mu (distribution-mean '(normal mu sigma)))
  (is-equal '(expt sigma 2) (distribution-variance '(normal mu sigma)))
  (is-equal '(expt lam -1) (distribution-mean '(exponential lam)))
  (is (search "not available" (%sp-error (lambda () (distribution-mean '(cauchy 0 1))))))
  (is (near (%sp-num (distribution-cdf '(gamma 1.5 1) 2.0)) (pgamma 2.0 1.5) 1e-12))               ; any shape, through gamma-p
  ;; the densities integrate to one (Simpson), and match the numeric library
  (is (near (%sp-simpson (lambda (x) (%sp-at (distribution-pdf '(normal 1 2) 'x) 'x x)) -30.0 30.0 6000) 1.0 1e-9))
  (is (near (%sp-at (distribution-pdf '(normal 1 2) 'x) 'x 0.4) (dnorm 0.4 :mean 1.0 :sd 2.0) 1e-12))
  (is (near (%sp-at (distribution-pdf '(exponential 2) 'x) 'x 0.4) (dexp 0.4 :rate 2.0) 1e-12))
  (is (near (%sp-num (distribution-pdf '(poisson 3) 4)) (dpois 4 3.0) 1e-12)))

(deftest probability-moments-and-generating-functions
  (is-equal 3 (distribution-moment '(normal 0 1) 4))
  (is-equal '(+ (expt mu 2) (expt sigma 2)) (distribution-moment '(normal mu sigma) 2))
  (is-equal '(* 6 (expt lam -3)) (distribution-moment '(exponential lam) 3))
  (is-equal 1/3 (distribution-moment '(uniform 0 1) 2))
  (is-equal '(+ l (expt l 2)) (distribution-moment '(poisson l) 2))
  (is-equal 1 (distribution-moment '(normal 5 3) 0))
  ;; moments of a symbolic family agree with the mean and variance formulas: E[X^2] = Var + mean^2
  (dolist (d '((normal 1 2) (exponential 3) (uniform 2 7) (poisson 4) (binomial 6 1/3) (geometric 1/4) (gamma 3 2) (bernoulli 1/5)))
    (is (near (%sp-num (distribution-moment d 2)) (%sp-num (list '+ (distribution-variance d) (list 'expt (distribution-mean d) 2))) 1e-12)))
  (is (near (%sp-at (moment-generating-function '(normal 1 2) 't) 't 0.3) (exp (+ 0.3 (* 0.5 4 0.09))) 1e-12))
  ;; the characteristic function is the mgf at i t: |phi| <= 1 and phi(0) = 1
  (let ((cf (characteristic-function '(normal 1 2) 't)))
    (is (near (abs (%sp-at cf 't 0.7)) (exp (* -0.5 4 0.49)) 1e-12))
    (is (near (realpart (%sp-at cf 't 0.0)) 1.0 1e-12)))
  (is (near (abs (%sp-at (characteristic-function '(cauchy 0 1) 't) 't 2.0)) (exp -2.0) 1e-12))
  (is (near (realpart (%sp-at (characteristic-function '(poisson 2) 't) 't 0.5)) (* (exp (* 2 (- (cos 0.5) 1))) (cos (* 2 (sin 0.5)))) 1e-12)))   ; Re exp(2 (e^(it) - 1))

(deftest probability-expectation
  (is-equal 'mu (expectation 'x 'x '(normal mu sigma)))
  (is-equal '(expt sigma 2) (expectation '(expt x 2) 'x '(normal 0 sigma)))
  (is-equal '(+ 2 (* 3 (expt lam -1))) (expectation '(+ (* 3 x) 2) 'x '(exponential lam)))
  (is-equal '(exp 2) (expectation '(exp (* 2 x)) 'x '(normal 0 1)))
  (is-equal 2/9 (expectation '(* x (exp (* -1 x))) 'x '(exponential 2)))
  (is-equal 2 (expectation '(expt x 3) 'x '(uniform 0 2)))
  (is-equal '(+ l (expt l 2)) (expectation '(expt x 2) 'x '(poisson l)))
  (is-equal 5 (expectation 5 'x '(normal 0 1)))
  ;; not a polynomial times an exponential: integrated against the density
  (is-equal '(log 2) (expectation '(/ 1 (+ x 1)) 'x '(uniform 0 1)))
  (is-equal '(/ 2 pi) (expectation '(sin x) 'x '(uniform 0 pi)))
  ;; the expectation of x^2 equals a numerical integral against the density
  (is (near (%sp-simpson (lambda (x) (* x x (%sp-at (distribution-pdf '(exponential 2) 'x) 'x x))) 0.0 40.0 8000) (%sp-num (expectation '(expt x 2) 'x '(exponential 2))) 1e-6)))

(deftest probability-probabilities
  (is (near (%sp-num (probability '(< x 1) 'x '(normal 0 1))) (pnorm 1.0) 1e-12))
  (is (near (%sp-num (probability '(< 0 x) 'x '(normal 0 1))) 0.5 1e-12))                   ; the variable may be on the right
  (is-equal '(exp -1) (probability '(> x 2) 'x '(exponential 1/2)))
  (is-equal 1/2 (probability '(and (> x 1) (< x 3)) 'x '(uniform 0 4)))
  (is (near (%sp-num (probability '(<= x 2) 'x '(poisson 3))) (ppois 2 3.0) 1e-12))
  (is (near (%sp-num (probability '(< x 2) 'x '(poisson 3))) (ppois 1 3.0) 1e-12))           ; discrete: strict bounds step down
  (is-equal 5/16 (probability '(= x 2) 'x '(binomial 5 1/2)))
  (is-equal 9/16 (probability '(>= x 3) 'x '(geometric 1/4)))
  (is-equal 0 (probability '(= x 1) 'x '(normal 0 1)))                                      ; a point has probability 0
  (is-equal 0 (probability '(< x -1) 'x '(exponential 1)))
  (is-equal 3/4 (probability '(< x 1) 'x '(cauchy 0 1)))
  (is (near (%sp-num (probability '(and (> x -1) (< x 1)) 'x '(normal 0 1))) (- (pnorm 1.0) (pnorm -1.0)) 1e-12))
  (is (search "one lower and one upper" (%sp-error (lambda () (probability '(and (< x 1) (< x 2)) 'x '(normal 0 1))))))
  (is (search "Cannot read the condition" (%sp-error (lambda () (probability '(< y 1) 'x '(normal 0 1)))))))

(deftest special-incomplete-gamma-and-beta
  (is (near (%sp-num '(gamma-p 2.5 1.7)) (gamma-p 2.5 1.7) 1e-14))
  (is (near (%sp-num '(gamma-q 2.5 1.7)) (gamma-q 2.5 1.7) 1e-14))
  (is (near (%sp-num '(beta-inc 2.5 1.5 0.4)) (beta-inc 2.5 1.5 0.4) 1e-14))
  ;; closed forms for integer and half-integer shapes agree with the numeric routines
  (dolist (a '(1 2 3 5))
    (is (near (%sp-at (simplify (list 'gamma-p a 'x)) 'x 1.7) (gamma-p (float a) 1.7) 1e-12))
    (is (near (%sp-at (simplify (list 'gamma-q a 'x)) 'x 1.7) (gamma-q (float a) 1.7) 1e-12)))
  (is (near (%sp-at (simplify '(gamma-p 1/2 x)) 'x 1.7) (gamma-p 0.5 1.7) 1e-12))
  (is-equal '(erf (expt x 1/2)) (simplify '(gamma-p 1/2 x)))
  (is-equal '(gamma-p 5/2 x) (simplify '(gamma-p 5/2 x)))
  (is-equal 0 (simplify '(gamma-p 3 0)))
  (is-equal 1 (simplify '(gamma-q 3 0)))
  (dolist (ab '((2 3) (1 4) (3 1) (4 4)))
    (is (near (%sp-at (simplify (list 'beta-inc (first ab) (second ab) 'x)) 'x 0.35) (beta-inc (float (first ab)) (float (second ab)) 0.35) 1e-12)))
  (is-equal 0 (simplify '(beta-inc 2 3 0)))
  (is-equal 1 (simplify '(beta-inc 2 3 1)))
  ;; derivatives are the densities
  (is (near (%sp-at (differentiate '(gamma-p 3 (* 2 x)) 'x) 'x 0.8) (%sp-num-deriv '(gamma-p 3.0 (* 2 x)) 0.8) 1e-5))
  (is (near (%sp-at (differentiate '(gamma-p 2.5 x) 'x) 'x 1.1) (%sp-num-deriv '(gamma-p 2.5 x) 1.1) 1e-6))
  (is (near (%sp-at (differentiate '(beta-inc 2.5 1.5 x) 'x) 'x 0.4) (%sp-num-deriv '(beta-inc 2.5 1.5 x) 0.4) 1e-6))
  (is (search "Cannot differentiate" (%sp-error (lambda () (differentiate '(gamma-p a x) 'a)))))
  ;; the distribution functions that need them
  (is (near (%sp-num (distribution-cdf '(gamma 1.5 2) 3.0)) (pgamma 3.0 1.5 :scale 2.0) 1e-12))
  (is (near (%sp-num (distribution-cdf '(chi-square 3) 2.0)) (pgamma 2.0 1.5 :scale 2.0) 1e-12))
  (is-equal '(gamma-p 3/2 (* x (expt th -1))) (distribution-cdf '(gamma 3/2 th) 'x))
  (is (near (%sp-num (distribution-cdf '(beta-distribution 2.5 1.5) 0.4)) (beta-inc 2.5 1.5 0.4) 1e-12))
  (is-equal 11/16 (probability '(< x 1/2) 'x '(beta-distribution 2 3)))
  (is-equal 2/5 (expectation 'x 'x '(beta-distribution 2 3)))
  (is-equal 1/25 (distribution-variance '(beta-distribution 2 3)))
  (is-equal 4/35 (expectation '(expt x 3) 'x '(beta-distribution 2 3)))
  (is (near (%sp-simpson (lambda (x) (%sp-at (distribution-pdf '(beta-distribution 2.5 1.5) 'x) 'x x)) 1e-9 (- 1.0 1e-9) 20000) 1.0 1e-4)))
