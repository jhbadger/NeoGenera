;;;; calculus-tests.lisp -- phase S3 of the symbolic layer: more elementary functions, vector calculus, series, residues, limits, sums, products,
;;;; and integration.  Expected values are textbook results; sums are checked against direct addition, antiderivatives against numeric
;;;; differentiation, series against Taylor expansions.  (Loaded after polynomial-tests.lisp, which provides nothing used here except NEAR from math-tests.)

(in-package :cl)

(defun %ct-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %ct-at (e &rest binds) (evaluate-expr e (loop for (a b) on binds by #'cddr collect (cons a b))))
(defun %ct-antiderivative-p (anti integrand)
  "The derivative of ANTI equals INTEGRAND at several points of (0.5, 2.5), checked numerically and independently of INTEGRATE's own check."
  (let ((d (differentiate anti 'x)))
    (every (lambda (x) (near (%ct-at d 'x x) (%ct-at integrand 'x x) 1e-8)) '(0.55 0.9 1.4 2.2))))
(defun %ct-sum (f lo hi) (let ((s 0)) (loop for k from lo to hi do (setq s (+ s (funcall f k)))) s))

(deftest calculus-base-functions
  (is-equal 1/2 (simplify '(sin (* 1/6 pi))))
  (is-equal 1/2 (simplify '(cos (* 1/3 pi))))
  (is-equal '(* 1/2 (expt 2 1/2)) (simplify '(sin (* 1/4 pi))))
  (is-equal -1 (simplify '(cos pi)))
  (is-equal -1 (simplify '(sin (* 3/2 pi))))
  (is-equal 1 (simplify '(tan (* 1/4 pi))))
  (is-equal 1/2 (simplify '(cos (* 5/3 pi))))
  (is-equal 0 (simplify '(sin (* 2 pi))))
  (is-equal '(tan (* 1/2 pi)) (simplify '(tan (* 1/2 pi))))                          ; undefined: left alone
  (is-equal '(sin (* 1/5 pi)) (simplify '(sin (* 1/5 pi))))                          ; not a multiple of pi/6 or pi/4
  (is-equal '(* 1/4 pi) (simplify '(atan 1)))
  (is-equal '(* 1/6 pi) (simplify '(asin 1/2)))
  (is-equal 0 (simplify '(acos 1)))
  (is-equal 1 (simplify '(cosh 0)))
  (is-equal 120 (simplify '(factorial 5)))
  (is-equal 1 (simplify '(factorial 0)))
  (is-equal '(factorial n) (simplify '(factorial n)))
  (is-equal '(* 2 (expt (+ 1 (* 4 (expt x 2))) -1)) (differentiate '(atan (* 2 x)) 'x))
  (is-equal '(expt (cosh x) -2) (differentiate '(tanh x) 'x))
  (is-equal '(cosh x) (differentiate '(sinh x) 'x))
  (is (near (%ct-at (differentiate '(asin x) 'x) 'x 0.5) (/ 1 (sqrt 0.75)) 1e-12))
  (is (near (%ct-at (differentiate '(acos x) 'x) 'x 0.5) (- (/ 1 (sqrt 0.75))) 1e-12))
  (is (near (evaluate-expr '(+ (atan 1) (sinh 0.5) (cosh 0.5) (tanh 0.5)) nil) (+ (atan 1) (sinh 0.5) (cosh 0.5) (tanh 0.5)) 1e-12))
  (is-equal 24 (evaluate-expr '(factorial 4) nil))
  (is-equal 3 (evaluate-expr '(abs -3) nil)))

(deftest calculus-vector-calculus
  (is-equal '((* 2 x y) (expt x 2) (cos z)) (gradient '(+ (* x x y) (sin z)) '(x y z)))
  (is-equal '(+ x y z) (divergence '((* x y) (* y z) (* z x)) '(x y z)))
  (is-equal '(0 0 0) (curl '((* y z) (* x z) (* x y)) '(x y z)))                    ; the gradient of xyz has no curl
  (is-equal '(0 0 2) (curl '((* -1 y) x 0) '(x y z)))                                 ; a rotation about the z axis
  (is-equal 0 (divergence '((* -1 y) x 0) '(x y z)))
  (is-equal '(+ 2 (* 6 y)) (laplacian '(+ (expt x 2) (expt y 3)) '(x y)))
  (is-equal 0 (laplacian '(+ (* x y) (expt x 2) (* -1 (expt y 2))) '(x y)))           ; harmonic: x^2 - y^2 + xy
  (is-equal '((y x) (1 1)) (jacobian '((* x y) (+ x y)) '(x y)))
  (is-equal '(((* 6 x) 1) (1 2)) (hessian '(+ (expt x 3) (* x y) (expt y 2)) '(x y)))
  (is-equal '(* 2 (expt x 3)) (wronskian '(x (expt x 2) (expt x 3)) 'x))
  (is-equal 1 (wronskian '(1 x) 'x))
  (is (near (%ct-at (wronskian '((exp x) (exp (* 2 x))) 'x) 'x 0.3) (exp 0.9) 1e-12))  ; e^3x
  (is (search "three components" (%ct-error (lambda () (curl '(x y) '(x y z))))))
  (is (search "as many components" (%ct-error (lambda () (divergence '(x y) '(x y z)))))))

(deftest calculus-series
  (is-equal '(series-data x 0 (1 1 1/2 1/6 1/24) 0 5 1) (series '(exp x) 'x 0 4))
  (is-equal '(series-data x 0 (1 0 -1/6 0 1/120) 0 5 1) (series '(/ (sin x) x) 'x 0 4))
  (is-equal '(series-data x 0 (1 1 1 1) 0 4 1) (series '(/ 1 (- 1 x)) 'x 0 3))
  (is-equal '(series-data x 0 (1 1/2 -1/8 1/16) 0 4 1) (series '(sqrt (+ 1 x)) 'x 0 3))
  (is-equal '(series-data x 0 (1 0 1/3 0 2/15) 1 6 1) (series '(tan x) 'x 0 5))
  (is-equal '(series-data x 0 (1 -1/2 1/3 -1/4) 1 5 1) (series '(log (+ 1 x)) 'x 0 4))
  (is-equal '(series-data x 0 (1 1 1/2 0 -1/8) 0 5 1) (series '(exp (sin x)) 'x 0 4))
  (is-equal '(series-data x 0 (1 0 -1/3 0 1/5) 1 6 1) (series '(atan x) 'x 0 5))
  (is-equal '(series-data x 0 (1 0 -1/2 0 1/24 0 -1/720) 0 7 1) (series '(cos x) 'x 0 6))
  ;; a pole: the series starts below zero
  (is-equal '(series-data x 0 (1 0 -1/6 0 1/120) -2 3 1) (series '(/ (sin x) (expt x 3)) 'x 0 2))
  ;; exact Laurent polynomials are returned as expressions, truncated series as data
  (is-equal '(+ x (expt x -1)) (series '(+ (/ 1 x) x) 'x 0 3))
  (is-equal '(+ 1 x) (series '(+ 1 x) 'x 0 5))
  ;; fractional powers: a Puiseux series has den 2
  (is-equal '(series-data x 0 (1 0 1 0 1/2) 1 6 2) (series '(* (sqrt x) (exp x)) 'x 0 2))
  ;; another point, and one at infinity (a series in 1/x)
  (is-equal '(series-data x 1 ((exp 1) (exp 1) (* 1/2 (exp 1))) 0 3 1) (series '(exp x) 'x 1 2))
  (is-equal '(series-data x 4 (2 1/4 -1/64) 0 3 1) (series '(sqrt x) 'x 4 2))
  (is-equal '(series-data x infinity (1/2 0 5/4 0 15/8) 0 5 1) (series '(/ (+ (expt x 2) 1) (- (* 2 (expt x 2)) 3)) 'x 'infinity 4))
  (is-equal '(series-data x infinity ((exp 1) (* -1/2 (exp 1)) (* 11/24 (exp 1))) 0 3 1) (series '(expt (+ 1 (/ 1 x)) x) 'x 'infinity 2))
  ;; symbolic coefficients
  (is-equal '(series-data x 0 (a (* a b) (* 1/2 a (expt b 2)) (* 1/6 a (expt b 3))) 0 4 1) (series '(* a (exp (* b x))) 'x 0 3))
  ;; accessors
  (is-equal '(+ 1 x (* 1/2 (expt x 2)) (* 1/6 (expt x 3)) (* 1/24 (expt x 4))) (series-normal (series '(exp x) 'x 0 4)))
  (is-equal 1/6 (series-coefficient (series '(exp x) 'x 0 4) 3))
  (is-equal 0 (series-coefficient (series '(cos x) 'x 0 6) 1))
  (is-equal 1/2 (series-coefficient (series '(* (sqrt x) (exp x)) 'x 0 2) 5/2))
  (is (search "beyond the order" (%ct-error (lambda () (series-coefficient (series '(exp x) 'x 0 4) 5)))))
  (is-equal 'x (series-normal 'x))
  ;; the series agrees with TAYLOR-SERIES
  (is-equal (taylor-series '(exp x) 'x 0 4) (series-normal (series '(exp x) 'x 0 4)))
  ;; logarithmic and essential singularities are errors
  (is (search "logarithmic" (%ct-error (lambda () (series '(log x) 'x 0 2)))))
  (is (search "diverges" (%ct-error (lambda () (series '(exp (/ 1 x)) 'x 0 2)))))
  ;; residues
  (is-equal 1/2 (residue '(/ 1 (- (expt x 2) 1)) 'x 1))
  (is-equal -1/2 (residue '(/ 1 (- (expt x 2) 1)) 'x -1))
  (is-equal 1/2 (residue '(/ (exp x) (expt x 3)) 'x 0))
  (is-equal 1 (residue '(/ 1 (sin x)) 'x 0))
  (is-equal 0 (residue '(/ 1 (+ x 2)) 'x 0))                                          ; no pole there
  (is-equal 0 (residue '(/ 1 (expt x 2)) 'x 0))                                       ; a double pole without 1/x term
  (is-equal 1 (residue '(/ (+ (* 2 x) 1) x) 'x 0)))                                   ; (2x+1)/x = 2 + 1/x

(deftest calculus-limits
  (is-equal 1 (limit '(/ (sin x) x) 'x 0))
  (is-equal 1/2 (limit '(/ (- 1 (cos x)) (expt x 2)) 'x 0))
  (is-equal 1 (limit '(/ (- (exp x) 1) x) 'x 0))
  (is-equal 1 (limit '(/ (tan x) x) 'x 0))
  (is-equal 1/6 (limit '(/ (- x (sin x)) (expt x 3)) 'x 0))
  (is-equal 1/3 (limit '(/ (- (* 2 (exp x)) 2 (* 2 x) (expt x 2)) (expt x 3)) 'x 0))
  (is-equal 3 (limit '(/ (- (expt x 3) 1) (- x 1)) 'x 1))                              ; removable: 0/0
  (is-equal 'a (limit '(/ (sin (* a x)) x) 'x 0))                                      ; a symbolic parameter
  (is-equal 5 (limit 5 'x 3))
  (is-equal 0 (limit '(- x x) 'x 0))
  ;; at infinity
  (is-equal 1/2 (limit '(/ (+ (expt x 2) 1) (- (* 2 (expt x 2)) 3)) 'x 'infinity))
  (is-equal 1/2 (limit '(- (sqrt (+ (expt x 2) x)) x) 'x 'infinity))                    ; infinity minus infinity
  (is-equal 0 (limit '(/ (log x) x) 'x 'infinity))                                      ; L'Hopital
  (is-equal 0 (limit '(* x (exp (* -1 x))) 'x 'infinity))                               ; zero times infinity
  (is-equal 0 (limit '(/ (expt x 2) (exp x)) 'x 'infinity))
  (is-equal 'infinity (limit '(/ (exp x) (expt x 3)) 'x 'infinity))
  (is-equal 0 (limit '(exp x) 'x '(- infinity)))
  (is-equal 'infinity (limit '(+ x (sin x)) 'x 'infinity))                              ; bounded plus infinite
  (is-equal 0 (limit '(- (log (+ x 1)) (log x)) 'x 'infinity))                          ; logarithms are combined
  (is-equal '(* 1/2 pi) (limit '(atan x) 'x 'infinity))
  (is-equal '(* -1/2 pi) (limit '(atan x) 'x '(- infinity)))
  ;; the classic exponential forms
  (is-equal '(exp 1) (limit '(expt (+ 1 (/ 1 x)) x) 'x 'infinity))                      ; 1^infinity
  (is-equal '(exp 1) (limit '(expt (+ 1 x) (/ 1 x)) 'x 0))
  (is-equal 1 (limit '(expt x x) 'x 0 :direction :above))                               ; 0^0
  (is-equal '(exp -1/2) (limit '(expt (cos x) (/ 1 (expt x 2))) 'x 0))
  (is-equal 0 (limit '(* x (log x)) 'x 0 :direction :above))
  (is-equal 1 (limit '(* (- x 1) (/ 1 (log x))) 'x 1))
  ;; sides and poles
  (is-equal 'indeterminate (limit '(/ 1 x) 'x 0))                                      ; the sides differ
  (is-equal 'infinity (limit '(/ 1 x) 'x 0 :direction :above))
  (is-equal '(- infinity) (limit '(/ 1 x) 'x 0 :direction :below))
  (is-equal 'infinity (limit '(/ 1 (expt x 2)) 'x 0))                                  ; the sides agree
  (is-equal 'infinity (limit '(tan x) 'x '(* 1/2 pi) :direction :below))
  (is-equal '(- infinity) (limit '(tan x) 'x '(* 1/2 pi) :direction :above))
  (is-equal 0 (limit '(sqrt x) 'x 0))
  ;; oscillation
  (is-equal 'indeterminate (limit '(sin (/ 1 x)) 'x 0))
  (is-equal 0 (limit '(* x (sin (/ 1 x))) 'x 0))                                       ; bounded times zero
  ;; what cannot be decided is an error, not a guess
  (is (search "Cannot determine" (%ct-error (lambda () (limit '(/ a x) 'x 0 :direction :above))))))

(deftest calculus-sums
  (flet ((agrees (sum f lo ns) (every (lambda (n) (equal (%ct-at sum 'n n) (%ct-sum f lo n))) ns)))
    (is (agrees (symbolic-sum 'k 'k 1 'n) #'identity 1 '(1 5 10)))
    (is (agrees (symbolic-sum '(expt k 2) 'k 1 'n) (lambda (k) (* k k)) 1 '(1 5 10)))
    (is (agrees (symbolic-sum '(expt k 3) 'k 1 'n) (lambda (k) (* k k k)) 1 '(1 5 10)))
    (is (agrees (symbolic-sum '(+ (* 3 (expt k 2)) (* 2 k) 1) 'k 0 'n) (lambda (k) (+ (* 3 k k) (* 2 k) 1)) 0 '(0 4 9)))
    (is (agrees (symbolic-sum '(expt 2 k) 'k 0 'n) (lambda (k) (expt 2 k)) 0 '(0 3 8)))
    (is (agrees (symbolic-sum '(* k (expt 2 k)) 'k 0 'n) (lambda (k) (* k (expt 2 k))) 0 '(0 3 8)))
    (is (agrees (symbolic-sum '(* (expt k 2) (expt 3 k)) 'k 1 'n) (lambda (k) (* k k (expt 3 k))) 1 '(1 3 8)))
    (is (agrees (symbolic-sum '(/ 1 (* k (+ k 1))) 'k 1 'n) (lambda (k) (/ 1 (* k (+ k 1)))) 1 '(1 3 9)))             ; telescoping
    (is (agrees (symbolic-sum '(/ 1 (* k (+ k 2))) 'k 1 'n) (lambda (k) (/ 1 (* k (+ k 2)))) 1 '(1 3 9)))
    (is (agrees (symbolic-sum '(/ 1 (* (+ k 1) (+ k 2) (+ k 3))) 'k 0 'n) (lambda (k) (/ 1 (* (+ k 1) (+ k 2) (+ k 3)))) 0 '(0 3 9)))
    (is (agrees (symbolic-sum '(+ (expt k 2) (expt 2 k) (/ 1 (* k (+ k 1)))) 'k 1 'n) (lambda (k) (+ (* k k) (expt 2 k) (/ 1 (* k (+ k 1))))) 1 '(1 4 9)))
    (is (agrees (symbolic-sum 5 'k 1 'n) (lambda (k) (declare (ignore k)) 5) 1 '(1 6))))
  ;; symbolic bounds and a symbolic ratio
  (is-equal '(+ (* 1/2 a) (* 1/2 b) (* -1/2 (expt a 2)) (* 1/2 (expt b 2))) (symbolic-sum 'k 'k 'a 'b))
  (is (near (%ct-at (symbolic-sum '(expt r k) 'k 0 'n) 'r 3.0 'n 5) (+ 1 3 9 27 81 243) 1e-9))
  (is-equal 385 (symbolic-sum '(expt k 2) 'k 1 10))                                      ; numeric bounds: direct
  (is-equal 0 (symbolic-sum 'k 'k 5 4))                                                  ; empty
  ;; infinite sums
  (is-equal 2 (symbolic-sum '(expt 1/2 k) 'k 0 'infinity))
  (is-equal 2 (symbolic-sum '(* k (expt 1/2 k)) 'k 1 'infinity))
  (is-equal 1/2 (symbolic-sum '(expt (/ 1 3) k) 'k 1 'infinity))
  (is-equal 7/2 (symbolic-sum '(+ (expt 1/2 k) (expt 1/3 k)) 'k 0 'infinity))
  (is-equal 1 (symbolic-sum '(/ 1 (* k (+ k 1))) 'k 1 'infinity))
  (is-equal '(* 1/6 (expt pi 2)) (symbolic-sum '(/ 1 (expt k 2)) 'k 1 'infinity))
  (is-equal '(* 1/90 (expt pi 4)) (symbolic-sum '(/ 1 (expt k 4)) 'k 1 'infinity))
  (is-equal '(+ -1 (* 1/6 (expt pi 2))) (symbolic-sum '(/ 1 (expt k 2)) 'k 2 'infinity))
  (is-equal '(zeta 3) (symbolic-sum '(/ 1 (expt k 3)) 'k 1 'infinity))
  (is-equal '(exp x) (symbolic-sum '(/ (expt x k) (factorial k)) 'k 0 'infinity))
  (is (near (%ct-at (symbolic-sum '(/ (expt x k) (factorial k)) 'k 0 'infinity) 'x 1.5) (exp 1.5) 1e-12))
  (is-equal 'infinity (symbolic-sum '(expt 2 k) 'k 0 'infinity))
  (is-equal 'infinity (symbolic-sum 3 'k 1 'infinity))
  (is (search "No closed form" (%ct-error (lambda () (symbolic-sum '(sin k) 'k 1 'n)))))
  ;; products
  (flet ((pagrees (prod f ns) (every (lambda (n) (equal (%ct-at prod 'n n) (funcall f n))) ns)))
    (is (pagrees (symbolic-product 'k 'k 1 'n) (lambda (n) (%expr-factorial n)) '(1 4 7)))
    (is (pagrees (symbolic-product '(+ k 1) 'k 1 'n) (lambda (n) (%expr-factorial (+ n 1))) '(1 4 7)))
    (is (pagrees (symbolic-product '(* 2 k) 'k 1 'n) (lambda (n) (* (expt 2 n) (%expr-factorial n))) '(1 4 7)))
    (is (pagrees (symbolic-product '(expt 2 k) 'k 1 'n) (lambda (n) (expt 2 (/ (* n (+ n 1)) 2))) '(1 4 7)))
    (is (pagrees (symbolic-product '(/ (+ k 1) k) 'k 1 'n) (lambda (n) (+ n 1)) '(1 4 7)))
    (is (pagrees (symbolic-product '(* k (+ k 1)) 'k 1 'n) (lambda (n) (* (%expr-factorial n) (%expr-factorial (+ n 1)))) '(1 4 7)))
    (is (pagrees (symbolic-product 3 'k 1 'n) (lambda (n) (expt 3 n)) '(1 4 7))))
  (is-equal '(+ 1 n) (symbolic-product '(/ (+ k 1) k) 'k 1 'n))                          ; factorials cancel
  (is-equal 120 (symbolic-product 'k 'k 1 5))
  (is-equal 1 (symbolic-product 'k 'k 3 2))
  (is (search "No closed form" (%ct-error (lambda () (symbolic-product '(+ (expt k 2) 1) 'k 1 'n))))))

(deftest calculus-integrate
  ;; everything here must differentiate back to the integrand
  (dolist (e '((/ 1 (+ 1 (expt x 2))) (/ 1 (- (expt x 2) 1)) (/ x (+ (expt x 2) 1)) (/ 1 (+ (expt x 2) (* 2 x) 5))
               (/ (+ x 1) (* x (+ x 2) (+ x 3))) (/ 1 (expt (+ 1 (expt x 2)) 2))
               (/ (+ (* 3 (expt x 2)) 1) (* (+ x -1) (expt (+ x 1) 2) (+ (expt x 2) 1)))
               (/ (expt x 3) (+ (expt x 2) 1)) (/ 1 (+ (expt x 3) -1)) (/ 1 (+ (expt x 2) -2))
               (log x) (atan x) (asin (* 1/2 x)) (acos (* 1/3 x)) (sinh x) (cosh (* 2 x)) (tan x) (tanh x) (log (* 2 x))
               (expt (sin x) 2) (expt (cos x) 3) (expt (tan x) 2) (expt (sin x) 4) (expt (cos x) -2)
               (expt (- 1 (expt x 2)) -1/2) (sqrt (- 1 (expt x 2))) (expt (+ (expt x 2) 1) -1/2) (sqrt (+ (expt x 2) 1)) (sqrt (- 4 (expt x 2)))
               (* (exp x) (sin x)) (* (exp (* 2 x)) (cos (* 3 x)))
               (* x (exp x)) (* (expt x 2) (exp (* 2 x))) (* x (sin x)) (* (expt x 3) (cos (* 2 x))) (* x (cosh x))
               (* x (log x)) (* (expt x 2) (log x)) (* x (atan x))
               (* 2 x (exp (expt x 2))) (* (cos x) (exp (sin x))) (* (sin x) (cos x)) (/ (cos x) (+ 1 (expt (sin x) 2)))
               (/ (log x) x) (/ 1 (* x (log x))) (* x (expt (+ (expt x 2) 1) 3)) (/ x (sqrt (+ (expt x 2) 1)))
               (+ (expt x 2) (sin x) (/ 1 (+ x 1))) (* 3 (log x))))
    (let ((anti (integrate e 'x)))
      (is (%ct-antiderivative-p anti e))))
  ;; the forms
  (is-equal '(atan x) (integrate '(/ 1 (+ 1 (expt x 2))) 'x))
  (is-equal '(+ (* 1/2 (log (+ -1 x))) (* -1/2 (log (+ 1 x)))) (integrate '(/ 1 (- (expt x 2) 1)) 'x))
  (is-equal '(+ (* -1 x) (* x (log x))) (integrate '(log x) 'x))
  (is-equal '(cosh x) (integrate '(sinh x) 'x))
  (is-equal '(* -1 (log (cos x))) (integrate '(tan x) 'x))
  (is-equal '(asin x) (integrate '(expt (- 1 (expt x 2)) -1/2) 'x))
  (is-equal '(+ (* x (exp x)) (* -1 (exp x))) (integrate '(* x (exp x)) 'x))
  (is-equal '(exp (expt x 2)) (integrate '(* 2 x (exp (expt x 2))) 'x))                  ; by substitution
  (is-equal '(* 1/2 (expt (log x) 2)) (integrate '(/ (log x) x) 'x))
  (is-equal '(+ (* 1/3 a (expt x 3)) (* b x)) (integrate '(+ (* a (expt x 2)) b) 'x))      ; symbolic coefficients
  ;; the old behaviour is unchanged
  (is-equal '(* 1/3 (expt x 3)) (integrate '(expt x 2) 'x))
  (is-equal '(* x y) (integrate 'y 'x))
  ;; and what has no elementary antiderivative is an error
  (dolist (e '((sin (expt x 2)) (exp (expt x 2)) (/ (sin x) x) (/ 1 (log x))))
    (is (search "Cannot integrate" (%ct-error (lambda () (integrate e 'x))))))
  ;; definite and improper integrals
  (is-equal 1 (definite-integral '(exp (* -1 x)) 'x 0 'infinity))
  (is-equal 1 (definite-integral '(/ 1 (expt x 2)) 'x 1 'infinity))
  (is-equal 1 (definite-integral '(* x (exp (* -1 x))) 'x 0 'infinity))
  (is-equal 'pi (definite-integral '(/ 1 (+ 1 (expt x 2))) 'x '(- infinity) 'infinity))
  (is-equal '(* 1/4 pi) (definite-integral '(/ 1 (+ 1 (expt x 2))) 'x 0 1))
  (is-equal '(+ -3/4 (* 2 (log 2))) (definite-integral '(* x (log x)) 'x 1 2))
  (is (near (definite-integral '(sin x) 'x 0 pi) 2.0 1e-12)))

(deftest calculus-series-limit-sum-agree
  ;; independent routes to the same numbers
  (is-equal (limit '(/ (sin x) x) 'x 0) (series-coefficient (series '(/ (sin x) x) 'x 0 2) 0))
  (is-equal 1/2 (residue (list '/ 1 (list '- (list 'expt 'x 2) 1)) 'x 1))
  ;; the integral of a series term by term equals the integral of the function
  (is-equal (taylor-series '(exp x) 'x 0 3) (series-normal (series '(exp x) 'x 0 3)))
  ;; the sum of a geometric series from its closed form and from its limit
  (is-equal (limit (symbolic-sum '(expt 1/2 k) 'k 0 'n) 'n 'infinity) (symbolic-sum '(expt 1/2 k) 'k 0 'infinity))
  ;; d/dx of an integral
  (let ((e '(+ (* x (exp x)) (/ 1 (+ 1 (expt x 2))))))
    (is (near (%ct-at (differentiate (integrate e 'x) 'x) 'x 0.8) (%ct-at e 'x 0.8) 1e-9))))


(deftest calculus-full-simplify
  (is-equal '(exp (+ a b)) (full-simplify '(* (exp a) (exp b))))
  (is-equal 1 (full-simplify '(* (exp x) (exp (* -1 x)))))
  (is-equal 1 (full-simplify '(+ (expt (sin x) 2) (expt (cos x) 2))))
  (is-equal '(+ 3 (* 3 y)) (full-simplify '(+ (* 3 (expt (sin x) 2)) (* 3 (expt (cos x) 2)) (* 3 y))))
  (is-equal '(expt (cos x) 2) (full-simplify '(- 1 (expt (sin x) 2))))
  (is-equal '(expt (sin x) 2) (full-simplify '(- 1 (expt (cos x) 2))))
  (is-equal '(* -1 (sin x)) (full-simplify '(sin (* -1 x))))
  (is-equal '(cos (* 2 x)) (full-simplify '(cos (* -2 x))))
  (is-equal 'x (full-simplify 'x))
  (is-equal -1 (wronskian '((sin x) (cos x)) 'x))
  (is-equal '(exp (* 3 x)) (wronskian '((exp x) (exp (* 2 x))) 'x))
  ;; never changes the value
  (dolist (e '((+ (* 2 (expt (sin x) 2)) (* 2 (expt (cos x) 2)) x) (* (exp x) (exp (* 2 x)) (sin x)) (+ 1 (* -1 (expt (cos x) 2)) (exp x))))
    (is (near (%ct-at (full-simplify e) 'x 0.7) (%ct-at e 'x 0.7) 1e-12))))

(deftest calculus-trig-powers-and-identities
  ;; products of sin and cos powers integrate (and the antiderivative differentiates back)
  (dolist (e '((* (expt (sin x) 2) (expt (cos x) 3)) (* (expt (sin x) 3) (expt (cos x) 2)) (* (expt (sin x) 2) (expt (cos x) 2))
               (* (expt (sin x) 4) (expt (cos x) 2)) (* (sin x) (cos x)) (* (sin (* 2 x)) (expt (cos (* 2 x)) 4))
               (* (expt (sin x) 5) (expt (cos x) 4)) (* (expt (sin x) 3) (cos x)) (* (expt (cos x) 3) (sin x)) (* 3 (expt (sin x) 2) (expt (cos x) 4))))
    (is (%ct-antiderivative-p (integrate e 'x) e)))
  (is-equal '(* 1/4 (expt (sin x) 4)) (integrate '(* (expt (sin x) 3) (cos x)) 'x))
  (is-equal '(* 1/2 (expt (sin x) 2)) (integrate '(* (sin x) (cos x)) 'x))
  (is (near (definite-integral '(* (expt (sin x) 2) (expt (cos x) 2)) 'x 0 pi) (/ pi 8) 1e-12))
  ;; trig-expand
  (is-equal '(* 2 (cos x) (sin x)) (trig-expand '(sin (* 2 x))))
  (is-equal '(+ (expt (cos x) 2) (* -1 (expt (sin x) 2))) (trig-expand '(cos (* 2 x))))
  (is-equal '(+ (* (cos x) (sin y)) (* (cos y) (sin x))) (trig-expand '(sin (+ x y))))
  (is-equal '(* -2 (cos x) (sin x)) (trig-expand '(sin (* -2 x))))
  (is-equal '(* 2 (cosh x) (sinh x)) (trig-expand '(sinh (* 2 x))))
  (dolist (e '((sin (* 3 x)) (cos (* 4 x)) (sin (+ x (* 2 y))) (cos (+ x y 1)) (tan (+ x y)) (sin (* 5 x)) (cosh (+ x y)) (* (sin (* 2 x)) (cos (* 3 x)))))
    (is (near (evaluate-expr (trig-expand e) '((x . 0.37) (y . 0.81))) (evaluate-expr e '((x . 0.37) (y . 0.81))) 1e-10)))
  ;; trig-reduce
  (is-equal '(* 1/2 (sin (* 2 x))) (trig-reduce '(* (sin x) (cos x))))
  (is-equal '(+ 1/2 (* -1/2 (cos (* 2 x)))) (trig-reduce '(expt (sin x) 2)))
  (is-equal '(+ (* -1/2 (cos (* 3 x))) (* 1/2 (cos x))) (trig-reduce '(* (sin x) (sin (* 2 x)))))
  (is-equal 1 (trig-reduce '(+ (expt (cos x) 2) (expt (sin x) 2))))
  (dolist (e '((expt (sin x) 3) (expt (cos x) 4) (* (sin x) (cos y)) (* (expt (sin x) 2) (expt (cos y) 2)) (* 3 (sin x) (cos x) (sin y)) (+ (expt (sin x) 5) x)))
    (is (near (evaluate-expr (trig-reduce e) '((x . 0.37) (y . 0.81))) (evaluate-expr e '((x . 0.37) (y . 0.81))) 1e-10)))
  ;; they are inverse in effect: reducing an expansion recovers a single sine
  (is-equal '(sin (* 3 x)) (trig-reduce (trig-expand '(sin (* 3 x))))))
