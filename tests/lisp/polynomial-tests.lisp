;;;; polynomial-tests.lisp -- multivariate polynomials, gcd, resultants, rational functions, factorisation, partial fractions (phase S2).
;;;; Expected values are closed forms (resultants, discriminants), known factorisations, or round trips: EXPAND of a FACTOR is the
;;;; original, and APART is checked by exact rational evaluation.  (Loaded after math-tests.lisp.)

(in-package :cl)

(defun %pt-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %pt-same (a b) (eql 0 (expand (list '- a b))))
(defun %pt-factors (e)
  "The non-numeric factors of a factored expression, with multiplicity."
  (let ((out nil))
    (dolist (f (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))
      (cond ((numberp f))
            ((and (consp f) (eq (car f) 'expt) (integerp (caddr f))) (dotimes (i (caddr f)) (push (cadr f) out)))
            (t (push f out))))
    (nreverse out)))
(defun %pt-product-check (f nfactors)
  "FACTOR of F multiplies back to F and has NFACTORS irreducible factors (counted with multiplicity)."
  (let ((e (factor f)))
    (and (%pt-same e f) (= nfactors (length (%pt-factors e))))))
(defun %pt-eval (e x) (evaluate-expr e (list (cons 'x x))))

(deftest poly-variables-and-coefficients
  (is-equal '(x y (sin z)) (poly-variables '(+ (* x y) (sin z) 3)))
  (is-equal nil (poly-variables 5))
  (is-equal '(x) (poly-variables '(expt (+ x 1) 3)))
  (is-equal '(x (expt x 1/2)) (poly-variables '(+ x (sqrt x))))                        ; a fractional power is a variable of its own
  (let ((e '(+ (* 3 (expt x 2) y) (* 2 x) 5)))
    (is-equal '(5 2 (* 3 y)) (poly-coefficient-list e 'x))
    (is-equal '((+ 5 (* 2 x)) (* 3 (expt x 2))) (poly-coefficient-list e 'y))
    (is-equal '(* 3 y) (poly-coefficient e 'x 2))
    (is-equal 2 (poly-coefficient e 'x))
    (is-equal 5 (poly-coefficient e 'x 0))
    (is-equal 0 (poly-coefficient e 'x 7))
    (is-equal 2 (poly-exponent e 'x))
    (is-equal 1 (poly-exponent e 'y))
    (is-equal 0 (poly-exponent e 'z))
    (is-equal nil (poly-exponent 0 'x)))
  (is-equal '(1 -3 3 -1) (poly-coefficient-list '(expt (- 1 x) 3) 'x))                 ; expands first
  (is-equal '(+ 1 (* 2 (sin z))) (poly-coefficient '(+ (* 2 x (sin z)) x) 'x 1))
  (is-equal '(0 1) (poly-coefficient-list '(sin z) '(sin z)))                          ; a call can be the variable
  (is-equal '(+ D (* C (expt x 2)) (* x (+ A B))) (collect-terms '(+ (* a x) (* b x) (* c (expt x 2)) d) 'x))
  (is-equal 0 (collect-terms 0 'x))
  (is (search "not a polynomial" (%pt-error (lambda () (poly-coefficient-list '(/ 1 x) 'x)))))
  (is (search "exact rational" (%pt-error (lambda () (poly-coefficient-list '(* 1.5 x) 'x))))))

(deftest poly-division
  (is-equal '(+ 1 (* -1 x) (expt x 2)) (poly-quotient '(+ (expt x 3) 1) '(+ x 1) 'x))
  (is-equal 0 (poly-remainder '(+ (expt x 3) 1) '(+ x 1) 'x))
  (is-equal 1 (poly-remainder '(+ (expt x 3) 2) '(+ x 1) 'x))
  ;; other symbols are coefficients
  (is-equal '(+ (* a x) (expt a 2)) (poly-quotient '(+ (* a (expt x 2)) (* 2 (expt a 2) x) (expt a 3)) '(+ x a) 'x))
  (is-equal 0 (poly-remainder '(+ (* a (expt x 2)) (* 2 (expt a 2) x) (expt a 3)) '(+ x a) 'x))
  (is (search "must be a number" (%pt-error (lambda () (poly-quotient '(+ x 1) '(* y x) 'x)))))
  (is (search "zero polynomial" (%pt-error (lambda () (poly-quotient 'x 0 'x))))))

(deftest poly-gcd-and-lcm
  (is-equal '(+ 1 x) (polynomial-gcd '(+ (expt x 2) -1) '(+ (expt x 2) (* 2 x) 1)))
  (is-equal '(+ x y) (polynomial-gcd '(- (expt x 2) (expt y 2)) '(+ (expt x 2) (* 2 x y) (expt y 2))))
  (is-equal '(* 2 x) (polynomial-gcd '(* 2 x) '(* 4 x)))                              ; the rational content is included
  (is-equal 2 (polynomial-gcd 6 4))
  (is-equal 1 (polynomial-gcd '(+ x 1) '(+ x 2)))
  (is-equal '(+ x y) (polynomial-gcd '(* (+ x y) (+ x (* 2 y))) '(* (+ x y) (+ x 3))))
  (is-equal '(+ 3 (* 3 x)) (polynomial-gcd 0 '(* -3 (+ x 1))))                         ; positive leading coefficient, content kept
  (is-equal 0 (polynomial-gcd 0 0))
  ;; a gcd of three variables, found through the pseudo-remainder sequence with polynomial coefficients
  (let* ((g '(+ (* x y) (* z z) 1)) (a (expand (list '* g '(+ x z)))) (b (expand (list '* g '(- (* y y) x)))))
    (is (%pt-same g (polynomial-gcd a b))))
  (is (%pt-same '(+ (expt x 2) -1) (polynomial-lcm '(+ x 1) '(+ (expt x 2) -1))))
  (is (%pt-same '(* (+ x 1) (+ x 2)) (polynomial-lcm '(+ x 1) '(+ x 2))))
  (is-equal 0 (polynomial-lcm 0 'x)))

(deftest poly-resultants
  (is-equal 3 (poly-resultant '(+ (expt x 2) -1) '(- x 2) 'x))
  (is-equal 0 (poly-resultant '(+ (expt x 2) -1) '(- x 1) 'x))                        ; a common root
  (is-equal 2 (poly-resultant '(* (- x 1) (- x 2)) '(- x 3) 'x))                       ; lc^deg * product of g at the roots
  (is-equal '(+ (* a d) (* -1 b c)) (poly-resultant '(+ (* a x) b) '(+ (* c x) d) 'x))
  (is-equal 1 (poly-resultant 3 5 'x))
  (is-equal 4 (poly-resultant 2 '(+ (expt x 2) 1) 'x))                                 ; a constant a: a^deg b
  (is-equal 0 (poly-resultant 0 '(+ x 1) 'x))
  ;; substituting y = x into the circle: g = y - x is monic, so the resultant is f(x, x)
  (is-equal '(+ -1 (* 2 (expt x 2))) (poly-resultant '(+ (expt x 2) (expt y 2) -1) '(- y x) 'y))
  (is-equal '(+ (* -4 a c) (expt b 2)) (poly-discriminant '(+ (* a (expt x 2)) (* b x) c) 'x))
  (is-equal '(+ (* -4 (expt p 3)) (* -27 (expt q 2))) (poly-discriminant '(+ (expt x 3) (* p x) q) 'x))
  (is-equal 4 (poly-discriminant '(- (expt x 3) x) 'x))
  (is-equal 0 (poly-discriminant '(expt (- x 1) 2) 'x))                                ; a repeated root
  (is-equal 1 (poly-discriminant '(+ (* 5 x) 2) 'x))
  (is (search "positive degree" (%pt-error (lambda () (poly-discriminant 7 'x))))))

(deftest poly-together-and-cancel
  (is-equal '(/ (+ x y) (* x y)) (together '(+ (/ 1 x) (/ 1 y))))
  (is-equal '(/ (+ 2 (* 3 x)) 6) (together '(+ (/ x 2) 1/3)))
  (is-equal '(/ (+ 1 x) (expt x 2)) (together '(+ (/ 1 x) (/ 1 (expt x 2)))))
  (is-equal '(+ 1 x) (cancel '(/ (+ (expt x 2) -1) (+ x -1))))
  (is-equal '(/ (+ -1 x) (+ 1 x)) (cancel '(/ (+ (expt x 2) -1) (+ (expt x 2) (* 2 x) 1))))
  (is-equal 0 (together '(- (/ 1 x) (/ 1 x))))
  (is-equal 1 (together '(/ (+ x 1) (+ 1 x))))
  (is-equal '(+ 1 x) (together '(+ x 1)))
  ;; a sum is cancelled term by term, not combined
  (is-equal '(+ (+ 1 x) (/ 1 y)) (cancel '(+ (/ (+ (expt x 2) -1) (+ x -1)) (/ 1 y))))
  (is (search "Division by zero" (%pt-error (lambda () (together '(/ 1 0))))))
  ;; the combined fraction has the same value
  (let ((e '(+ (/ 1 (+ x 1)) (/ (* 2 x) (+ x -3)) (/ 3 (expt x 2)))))
    (dolist (v '(2 5 7/3 -9)) (is-equal (%pt-eval e v) (%pt-eval (together e) v)))))

(deftest factor-univariate
  (is-equal '(* (+ -1 x) (+ 1 x)) (factor '(+ (expt x 2) -1)))
  (is-equal '(* (+ -1 x) (+ -2 x) (+ -3 x)) (factor '(+ (expt x 3) (* -6 (expt x 2)) (* 11 x) -6)))
  (is-equal '(+ 1 (expt x 2)) (factor '(+ (expt x 2) 1)))                              ; irreducible: unchanged
  (is-equal '(* 2 (+ -1 x) (+ 1 x)) (factor '(+ (* 2 (expt x 2)) -2)))
  (is-equal '(expt (+ 1 x (expt x 2)) 2) (factor '(+ (expt x 4) (* 2 (expt x 3)) (* 3 (expt x 2)) (* 2 x) 1)))
  (is-equal '(* (+ -2 (* 3 x)) (+ 3 (* 2 x))) (factor '(+ (* 6 (expt x 2)) (* 5 x) -6)))   ; a non-monic quadratic
  (is-equal '(* -1 (+ -1 x) (+ 1 x)) (factor '(- 1 (expt x 2))))
  (is-equal 12 (factor 12))
  (is-equal 'x (factor 'x))
  (is-equal 0 (factor 0))
  (is-equal '(* x (+ 1 x)) (factor '(+ x (expt x 2))))
  (is-equal '(expt x 3) (factor '(expt x 3)))
  ;; irreducible factors counted with multiplicity; each case multiplies back to its input
  (is (%pt-product-check '(+ (expt x 4) 4) 2))                                         ; (x^2-2x+2)(x^2+2x+2): needs recombination
  (is (%pt-product-check '(+ (expt x 6) -1) 4))
  (is (%pt-product-check '(+ (expt x 8) -1) 4))
  (is (%pt-product-check '(+ (expt x 12) -1) 6))
  (is (%pt-product-check '(+ (expt x 4) (* -10 (expt x 2)) 1) 1))                      ; irreducible, yet reducible modulo every prime
  (is (%pt-product-check '(+ (expt x 8) (* -40 (expt x 6)) (* 352 (expt x 4)) (* -960 (expt x 2)) 576) 1))   ; minimal polynomial of sqrt2+sqrt3+sqrt5
  (is (%pt-product-check '(* (expt (+ x -1) 3) (expt (+ x 2) 2)) 5))
  (is (%pt-product-check '(* (+ (* 2 x) 1) (+ (* 3 x) -2) (+ (expt x 2) x 1)) 3))
  (is (%pt-product-check '(* 6 (+ (* 4 (expt x 2)) -9) (+ (expt x 3) (* -2 x) -5)) 3)) ; content, difference of squares, an irreducible cubic
  (is (%pt-product-check '(* (+ (expt x 2) 1) (+ (expt x 2) x 1) (+ (expt x 3) (* -1 x) 1) (+ x -7)) 4))
  (is (%pt-product-check '(+ (expt x 5) (* -1 x) 1) 1)))

(deftest factor-multivariate
  (is-equal '(* (+ x (* -1 y)) (+ x y)) (factor '(- (expt x 2) (expt y 2))))
  (is-equal '(* (+ (* -1 x y) (expt x 2) (expt y 2)) (+ x y)) (factor '(+ (expt x 3) (expt y 3))))
  (is-equal '(expt (+ x y) 2) (factor '(+ (expt x 2) (* 2 x y) (expt y 2))))
  (is-equal '(* x (+ 1 y)) (factor '(+ (* x y) x)))
  (is-equal '(* (+ 2 x) (+ x y)) (factor '(+ (expt x 2) (* x y) (* 2 x) (* 2 y))))
  (is-equal '(* x y (+ x (* -1 y)) (+ x y)) (factor '(- (* (expt x 3) y) (* x (expt y 3)))))
  (is-equal '(* (expt x 2) (expt y 3)) (factor '(* (expt x 2) (expt y 3))))
  (is (%pt-product-check '(- (expt x 4) (expt y 4)) 3))
  (is (%pt-product-check '(+ (expt x 3) (* -3 x y) (expt y 3) 1) 2))                   ; x^3+y^3+1-3xy = (x+y+1)(x^2+y^2+1-xy-x-y)
  (is (%pt-product-check '(+ (expt x 2) (expt y 2) 1) 1))
  (is (%pt-product-check '(* (+ x y z) (+ x (* -1 y) z) (+ x y (* -1 z))) 3))          ; three variables
  (is (%pt-product-check '(* (+ (expt x 2) (* x y) (expt y 2)) (+ x (* -2 y)) (+ x 3)) 3))
  (is (%pt-product-check '(* (+ (* a x) b) (+ (* a x) (* -1 b)) (+ x 1)) 3))           ; symbolic coefficients are variables too
  (is (%pt-product-check '(+ (* x y) (* 2 x) (* 3 y) 6) 2))
  ;; a rational function: cancelled, then numerator and denominator factored
  (is-equal '(/ (+ x y) (+ x (* -1 y))) (factor '(/ (- (expt x 2) (expt y 2)) (expt (- x y) 2))))
  ;; beyond *factor-max-degree* the polynomial is left as it is, never wrongly factored
  (let ((*factor-max-degree* 4))
    (is-equal '(+ (expt x 2) (* -1 (expt y 2))) (factor '(- (expt x 2) (expt y 2))))))

(deftest factor-square-free-parts
  (is-equal '(* x (expt (+ 1 x) 2)) (factor-square-free '(+ (expt x 3) (* 2 (expt x 2)) x)))
  (is-equal '(* (+ 3 x) (expt (+ 1 x) 2) (expt (+ 2 x) 3)) (factor-square-free '(* (expt (+ x 1) 2) (expt (+ x 2) 3) (+ x 3))))
  ;; squarefree parts are not split further: x^4-1 is already squarefree
  (is-equal '(+ -1 (expt x 4)) (factor-square-free '(+ (expt x 4) -1)))
  (is-equal '(* (+ x (* -1 y)) (expt (+ x y) 2)) (factor-square-free '(* (expt (+ x y) 2) (- x y)))))

(deftest apart-partial-fractions
  (let ((cases '((/ 1 (+ (expt x 2) -1))
                 (/ x (expt (+ x -1) 2))
                 (/ (+ (expt x 3) 1) (+ (expt x 2) -1))
                 (/ 1 (+ (expt x 3) -1))
                 (/ (+ x 1) (* x (+ x 2) (+ x 3)))
                 (/ (+ (* 3 (expt x 2)) 1) (* (+ x -1) (expt (+ x 1) 2) (+ (expt x 2) 1)))
                 (/ (+ (expt x 5) 2) (* (+ (* 2 x) 1) (+ (expt x 2) x 1)))
                 (/ 7 (expt (+ x 2) 4)))))
    (dolist (c cases)
      (let ((a (apart c 'x)))
        (dolist (v '(2 3 5/2 -4 11))
          (is-equal (%pt-eval c v) (%pt-eval a v))))))
  (is-equal '(+ (/ -1 (* 2 (+ 1 x))) (/ 1 (* 2 (+ -1 x)))) (apart '(/ 1 (+ (expt x 2) -1))))
  (is-equal '(+ (/ 1 (expt (+ -1 x) 2)) (/ 1 (+ -1 x))) (apart '(/ x (expt (+ x -1) 2))))
  (is-equal '(+ x (/ 1 (+ -1 x))) (apart '(/ (+ (expt x 3) 1) (+ (expt x 2) -1))))      ; a polynomial part
  (is-equal '(+ (/ 1 (* 3 (+ -1 x))) (/ (* -1 (+ 2 x)) (* 3 (+ 1 x (expt x 2))))) (apart '(/ 1 (+ (expt x 3) -1))))
  (is-equal 0 (apart 0))
  (is-equal '(+ 1 x) (apart '(+ x 1)))                                                  ; a polynomial is returned as it is
  (is (search "one variable" (%pt-error (lambda () (apart '(/ 1 (* x y)))))))
  (is (search "Division by zero" (%pt-error (lambda () (apart '(/ x 0)))))))

(deftest poly-existing-functions-agree
  ;; the new functions agree with the univariate coefficient-list code and with EXPAND on the same input
  (let ((f '(+ (* 3 (expt x 3)) (* -2 (expt x 2)) x -7)) (g '(+ (expt x 2) (* 2 x) 3)))
    (is-equal (poly->expr (poly-gcd (expr->poly '(* (+ x 1) (+ x 2)) 'x) (expr->poly '(* (+ x 1) (+ x 3)) 'x)) 'x) (polynomial-gcd '(* (+ x 1) (+ x 2)) '(* (+ x 1) (+ x 3))))
    (multiple-value-bind (q r) (poly-divide (expr->poly f 'x) (expr->poly g 'x))
      (is (%pt-same (poly->expr q 'x) (poly-quotient f g 'x)))
      (is (%pt-same (poly->expr r 'x) (poly-remainder f g 'x))))
    (is (%pt-same f (factor f)))
    (is-equal '(-7 1 -2 3) (poly-coefficient-list f 'x))))
