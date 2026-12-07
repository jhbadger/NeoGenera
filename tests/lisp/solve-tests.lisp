;;;; solve-tests.lisp -- phase S4 of the symbolic layer: Groebner bases, elimination, SOLVE, ROOTS, FIND-ROOT, DSOLVE, RSOLVE, RECURRENCE-TABLE.
;;;; Solutions are checked by substituting them back (numerically), ODE and recurrence solutions against the equation, and values against closed forms.

(in-package :cl)

(defun %st-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %st-vals (sols var) (mapcar (lambda (s) (cdr (assoc var s))) sols))
(defun %st-num (e &rest binds) (evaluate-expr e (loop for (a b) on binds by #'cddr collect (cons a b))))
(defun %st-sorted-nums (vals) (sort (mapcar (lambda (v) (%st-num v)) vals) #'<))

(deftest solve-groebner
  (is-equal '((+ -1/2 (expt y 2)) (+ x (* -1 y))) (groebner-basis '((+ (expt x 2) (expt y 2) -1) (- x y)) '(x y)))
  (is-equal '((+ 1 (expt y 3)) (+ x (* -1 (expt y 2)))) (groebner-basis '((+ (expt x 2) y) (+ (* x y) 1)) '(x y)))
  (is-equal '(1) (groebner-basis '((+ x y) (+ x y 1)) '(x y)))                          ; inconsistent: the ideal is everything
  (is-equal '((+ -1 (* 3 z) (* -3 (expt z 2)) (expt z 3)) (+ 3 (* -3 y) (* -3 z) (* y z) (expt y 2) (expt z 2)) (+ -3 x y z))
            (groebner-basis '((+ x y z -3) (+ (* x y) (* y z) (* x z) -3) (+ (* x y z) -1)) '(x y z)))
  ;; elimination: the implicit equation of a parametric curve
  (is-equal '((+ (expt x 3) (* -1 (expt y 2)))) (eliminate '((- x (expt t 2)) (- y (expt t 3))) '(t)))
  (is-equal '((+ y (* -1 v x) (expt v 2))) (eliminate '((- x (+ u v)) (- y (* u v))) '(u))))

(deftest solve-one-unknown
  (is-equal '(((x . 1)) ((x . -1))) (solve '(= (+ (expt x 2) -1) 0) 'x))
  (is-equal '(((x . 2)) ((x . 3))) (solve '(+ (expt x 2) (* -5 x) 6) 'x))
  (is-equal '(((x . 4))) (solve '(= (+ (* 2 x) 3) 11) 'x))
  (is-equal '(((x . 1)) ((x . 2)) ((x . 3))) (solve '(+ (expt x 3) (* -6 (expt x 2)) (* 11 x) -6) 'x))
  (is-equal 4 (length (solve '(= (+ (expt x 4) (* -5 (expt x 2)) 4) 0) 'x)))
  ;; irrational and complex roots come from the quadratic formula
  (is-equal '(-0.41421356 2.41421356) (mapcar (lambda (v) (/ (round (* v 1e8)) 1e8)) (%st-sorted-nums (%st-vals (solve '(+ (expt x 2) (* -2 x) -1) 'x) 'x))))
  (is-equal 2 (length (solve '(+ (expt x 2) 1) 'x)))
  (is (near (abs (imagpart (%st-num (cdr (car (car (solve '(+ (expt x 2) 1) 'x))))))) 1.0 1e-12))
  ;; symbolic coefficients
  (let ((r (%st-vals (solve '(+ (* a (expt x 2)) (* b x) c) 'x) 'x)))
    (is-equal 2 (length r))
    (is (near (%st-num (first r) 'a 1.0 'b -3.0 'c 2.0) 2.0 1e-12)))
  ;; rational functions: roots of the numerator, minus poles
  (is-equal '(((x . -1))) (solve '(/ (+ (expt x 2) -1) (+ x -1)) 'x))
  (is-equal 2 (length (solve '(+ (/ 1 x) (/ 1 (+ x 1)) -1) 'x)))
  ;; inverting a function
  (is-equal '(((x log 2))) (solve '(= (exp x) 2) 'x))
  (is-equal '(((x + -1 (exp 3)))) (solve '(= (log (+ x 1)) 3) 'x))
  (is-equal '(((x . 8))) (solve '(= (sqrt (+ x 1)) 3) 'x))
  (is-equal nil (solve '(= (sqrt x) -3) 'x))                                           ; a spurious root from squaring is dropped
  (is-equal '(((x * 1/6 pi))) (solve '(= (sin x) 1/2) 'x))
  (is (search "No closed form" (%st-error (lambda () (solve '(+ (expt x 5) (* -1 x) 1) 'x)))))   ; an irreducible quintic
  (is (search "Every value" (%st-error (lambda () (solve '(- x x) 'x)))))
  (is (search "Cannot solve" (%st-error (lambda () (solve '(+ (sin x) x) 'x))))))

(deftest solve-roots-and-find-root
  (is-equal '(-2 1 1) (roots '(* (expt (+ x -1) 2) (+ x 2)) 'x))                       ; with multiplicity
  (let ((r (roots '(+ (expt x 3) x 1) 'x)))
    (is-equal 3 (length r))
    (is (every (lambda (z) (< (abs (%st-num (list '+ (list 'expt z 3) z 1))) 1e-9)) r)))
  (is (near (find-root '(- (cos x) x) 'x 1) 0.7390851332151607 1e-10))
  (is (near (find-root '(- (expt x 3) 2) 'x '(0 2)) (expt 2.0 1/3) 1e-10))
  (is (search "no sign change" (%st-error (lambda () (find-root '(+ (expt x 2) 1) 'x '(0 2))))))
  (is (search "zero derivative" (%st-error (lambda () (find-root '(+ (expt x 2) 1) 'x 0))))))

(deftest solve-systems
  (is-equal '(((x . 2) (y . 1))) (solve '((= (+ x y) 3) (= (- x y) 1)) '(x y)))
  (is-equal '(((x . 3) (y . 2)) ((x . 2) (y . 3))) (solve '((+ (* x y) -6) (+ x y -5)) '(x y)))
  (is-equal '(((x . 1) (y . 1) (z . 1))) (solve '((+ x y z -3) (+ (* x y) (* y z) (* x z) -3) (+ (* x y z) -1)) '(x y z)))
  (is-equal nil (solve '((+ x y) (+ x y 1)) '(x y)))                                   ; inconsistent
  ;; the circle meets the line y = x in two points
  (let ((s (solve '((+ (expt x 2) (expt y 2) -1) (- x y)) '(x y))))
    (is-equal 2 (length s))
    (is (every (lambda (sol) (near (%st-num (cdr (assoc 'x sol))) (%st-num (cdr (assoc 'y sol))) 1e-12)) s))
    (is (near (abs (%st-num (cdr (assoc 'x (car s))))) (/ 1 (sqrt 2.0)) 1e-12)))
  ;; underdetermined: a free parameter stays
  (is-equal '(((x * -1 (+ -3 y)))) (solve '(= (+ x y) 3) '(x y)))
  (is-equal '(((x * -1 (+ -3 y)))) (solve '((= (+ x y) 3) (= (* 2 (+ x y)) 6)) '(x y))))

(deftest solve-dsolve
  (is-equal '((* c1 (exp x))) (dsolve '(= (diff (y x) x) (y x)) 'y 'x))
  (is-equal '((* 3 (exp (* 2 x)))) (dsolve '((= (diff (y x) x) (* 2 (y x))) (= (y 0) 3)) 'y 'x))
  (is-equal '((+ (* c1 (cos x)) (* c2 (sin x)))) (dsolve '(= (+ (diff (y x) x 2) (y x)) 0) 'y 'x))
  (is-equal '((sin x)) (dsolve '((= (+ (diff (y x) x 2) (y x)) 0) (= (y 0) 0) (= (diff (y 0) x) 1)) 'y 'x))
  (is-equal '((+ (* c1 (exp x)) (* c2 (exp (* 2 x))))) (dsolve '(= (+ (diff (y x) x 2) (* -3 (diff (y x) x)) (* 2 (y x))) 0) 'y 'x))
  (is-equal '((+ (* c1 (exp x)) (* c2 x (exp x)))) (dsolve '(= (+ (diff (y x) x 2) (* -2 (diff (y x) x)) (y x)) 0) 'y 'x))   ; repeated root
  ;; forcing by undetermined coefficients, including resonance
  (is-equal '((+ (* c1 (exp (* -1 x))) (* c2 (exp (* -2 x))) (* x (exp (* -1 x)))))
            (dsolve '(= (+ (diff (y x) x 2) (* 3 (diff (y x) x)) (* 2 (y x))) (exp (* -1 x))) 'y 'x))
  (is-equal '((+ (* c1 (cos x)) (* c2 (sin x)) (* 1/2 x (sin x)))) (dsolve '(= (+ (diff (y x) x 2) (y x)) (cos x)) 'y 'x))
  (is-equal '((+ -2 (* c1 (cos x)) (* c2 (sin x)) (expt x 2))) (dsolve '(= (+ (diff (y x) x 2) (y x)) (expt x 2)) 'y 'x))
  (is-equal '((+ (* c1 (exp (* -1 x))) (* -1/2 (cos x)) (* 1/2 (sin x)))) (dsolve '(= (+ (diff (y x) x) (y x)) (sin x)) 'y 'x))
  ;; complex roots of a third order equation
  (is-equal 1 (length (dsolve '(= (+ (diff (y x) x 3) (* -1 (y x))) 0) 'y 'x)))
  ;; variable coefficients: first-order linear, with the exponentials merged
  (is-equal '((+ -1 (* c1 (exp (* 1/2 (expt x 2)))))) (dsolve '(= (diff (y x) x) (+ (* x (y x)) x)) 'y 'x))
  ;; separable, with the textbook initial value problem y' = -x y^2, y(0) = 1, whose solution is 2/(2 + x^2)
  (is-equal '((* 2 (expt (+ 2 (expt x 2)) -1))) (dsolve '((= (diff (y x) x) (* -1 x (expt (y x) 2))) (= (y 0) 1)) 'y 'x))
  (is (near (%st-num (car (dsolve '((= (diff (y x) x) (* -1 x (expt (y x) 2))) (= (y 0) 1)) 'y 'x)) 'x 1.0) (/ 2.0 3.0) 1e-12))
  (is-equal 2 (length (dsolve '(= (diff (y x) x) (expt (y x) 3)) 'y 'x)))               ; both branches of the square root
  (is (search "not a differential equation" (%st-error (lambda () (dsolve '(= (y x) 1) 'y 'x)))))
  (is (search "Cannot solve" (%st-error (lambda () (dsolve '(= (+ (diff (y x) x 2) (* x (y x))) 0) 'y 'x))))))

(deftest solve-rsolve
  (is-equal '((* c1 (expt 2 n))) (rsolve '(= (a (+ n 1)) (* 2 (a n))) 'a 'n))
  (is-equal '((+ c1 (* c2 n))) (rsolve '(= (a (+ n 2)) (+ (* 2 (a (+ n 1))) (* -1 (a n)))) 'a 'n))   ; double root 1
  ;; Fibonacci by Binet's formula, checked against the table
  (let ((f (car (rsolve '((= (a (+ n 2)) (+ (a (+ n 1)) (a n))) (= (a 0) 0) (= (a 1) 1)) 'a 'n)))
        (tab (recurrence-table '((= (a (+ n 2)) (+ (a (+ n 1)) (a n))) (= (a 0) 0) (= (a 1) 1)) 'a 'n 0 12)))
    (is-equal '(0 1 1 2 3 5 8 13 21 34 55 89 144) tab)
    (loop for k from 0 to 12 do (is (near (%st-num f 'n k) (nth k tab) 1e-9))))
  ;; complex roots: a(n+2) = -a(n) cycles with period 4
  (let ((f (car (rsolve '((= (a (+ n 2)) (* -1 (a n))) (= (a 0) 1) (= (a 1) 0)) 'a 'n))))
    (loop for k from 0 to 7 do (is (near (%st-num f 'n k) (nth (mod k 4) '(1 0 -1 0)) 1e-9))))
  ;; forcing: a(n+1) = a(n) + n gives n(n-1)/2 + a(0); a(n+1) = 2 a(n) + 2^n resonates with the root 2
  (let ((f (car (rsolve '((= (a (+ n 1)) (+ (a n) n)) (= (a 0) 1)) 'a 'n))))
    (loop for k from 0 to 6 do (is-equal (+ 1 (/ (* k (- k 1)) 2)) (%st-num f 'n k))))
  (let ((f (car (rsolve '((= (a (+ n 1)) (+ (* 2 (a n)) (expt 2 n))) (= (a 0) 1)) 'a 'n))))
    (loop for k from 0 to 6 do (is-equal (* (expt 2 k) (+ 1 (/ k 2))) (%st-num f 'n k))))
  (is-equal '(1 2 4 8 16 32) (recurrence-table '((= (a (+ n 1)) (* 2 (a n))) (= (a 0) 1)) 'a 'n 0 5))
  (is-equal '(1 1 2 6 24 120) (recurrence-table '((= (a (+ n 1)) (* (+ n 1) (a n))) (= (a 0) 1)) 'a 'n 0 5))
  (is (search "constant rational" (%st-error (lambda () (rsolve '(= (a (+ n 1)) (* n (a n))) 'a 'n)))))
  (is (search "No value" (%st-error (lambda () (recurrence-table '((= (a (+ n 1)) (a n))) 'a 'n 0 3))))))

(defun %st-max-residual (e sols)
  (reduce #'max (mapcar (lambda (s) (abs (evaluate-expr e (list (cons 'x (evaluate-expr (cdr (assoc 'x s)) nil)))))) sols)))

(deftest solve-cubic-and-quartic
  ;; every irreducible cubic and quartic gives all its roots, exactly (as expressions) and accurately
  (dolist (e '((+ (expt x 3) x 1) (+ (expt x 3) (* -3 x) 1) (+ (expt x 3) -2) (+ (expt x 3) (* 3 (expt x 2)) 3) (+ (* 2 (expt x 3)) (* 3 (expt x 2)) 5)
               (+ (expt x 3) (* -7 x) 7) (+ (expt x 3) (expt x 2) (* 2 x) 3)))
    (let ((s (solve e 'x)))
      (is-equal 3 (length s))
      (is (< (%st-max-residual e s) 1e-10))))
  (dolist (e '((+ (expt x 4) (* 4 x) 1) (+ (expt x 4) x 1) (+ (expt x 4) 1) (+ (expt x 4) (* 2 (expt x 2)) 3) (+ (expt x 4) (* -4 (expt x 2)) 2)
               (+ (expt x 4) (expt x 3) (expt x 2) x 1) (+ (expt x 4) -2) (+ (* 3 (expt x 4)) (* 2 x) -5)))
    (let ((s (solve e 'x)))
      (is-equal 4 (length s))
      (is (< (%st-max-residual e s) 1e-10))))
  ;; the real cube root of 2, and the three roots of unity times it
  (is (near (evaluate-expr (cdr (car (car (solve '(+ (expt x 3) -2) 'x)))) nil) (expt 2.0 1/3) 1e-12))
  ;; casus irreducibilis: three real roots, found through complex intermediates, with no imaginary part left
  (let ((vals (mapcar (lambda (sol) (evaluate-expr (cdr (assoc 'x sol)) nil)) (solve '(+ (expt x 3) (* -3 x) 1) 'x))))
    (is (every (lambda (v) (< (abs (imagpart v)) 1e-9)) vals))
    (is (near (reduce #'+ (mapcar #'realpart vals)) 0.0 1e-9)))                          ; the roots sum to minus the x^2 coefficient
  ;; factors are split off first, so a reducible quartic gives rational roots
  (is-equal '(((x . 1)) ((x . 2)) ((x . 3)) ((x . 4))) (solve '(* (+ x -1) (+ x -2) (+ x -3) (+ x -4)) 'x))
  ;; a quartic as a system of equations in one unknown, and a product of a cubic and a quadratic
  (is-equal 5 (length (solve '(* (+ (expt x 3) x 1) (+ (expt x 2) 1)) 'x)))
  ;; roots still gives floats
  (is-equal 4 (length (roots '(+ (expt x 4) x 1) 'x))))

(deftest solve-families
  (flet ((vals (sols k) (mapcar (lambda (s) (evaluate-expr (let ((v (cdr (assoc 'x s)))) (substitute-expr v 'k1 k)) nil)) sols)))
    ;; sin x = 1/2: both families, checked at several values of the integer parameter
    (let ((s (solve '(= (sin x) 1/2) 'x :families t)))
      (is-equal 2 (length s))
      (is-equal '(+ (* 1/6 pi) (* 2 k1 pi)) (cdr (assoc 'x (first s))))
      (is-equal '(+ (* 5/6 pi) (* 2 k1 pi)) (cdr (assoc 'x (second s))))
      (dolist (k '(-3 0 1 7)) (is (every (lambda (v) (near (sin v) 0.5 1e-10)) (vals s k)))))
    (let ((s (solve '(= (cos x) 0) 'x :families t)))
      (dolist (k '(-2 0 5)) (is (every (lambda (v) (< (abs (cos v)) 1e-10)) (vals s k)))))
    (let ((s (solve '(= (tan x) 1) 'x :families t)))
      (is-equal 1 (length s))
      (dolist (k '(-2 0 5)) (is (every (lambda (v) (near (tan v) 1.0 1e-8)) (vals s k)))))
    ;; the argument may be a multiple of x, or the equation shifted
    (let ((s (solve '(= (sin (* 2 x)) 1/2) 'x :families t)))
      (dolist (k '(-1 0 2)) (is (every (lambda (v) (near (sin (* 2 v)) 0.5 1e-10)) (vals s k)))))
    (let ((s (solve '(= (+ (sin x) 2) 3) 'x :families t)))
      (dolist (k '(-1 0 2)) (is (every (lambda (v) (near (sin v) 1.0 1e-10)) (vals s k))))))
  ;; the exponential has the complex family log 2 + 2 pi i k
  (is-equal '(((x + (* 2 i k1 pi) (log 2)))) (solve '(= (exp x) 2) 'x :families t))
  ;; without :families the principal solution only, as before
  (is-equal '(((x * 1/6 pi))) (solve '(= (sin x) 1/2) 'x))
  ;; each periodic inversion gets its own parameter
  (is (> (length (solve '(= (cos (sin x)) 1/2) 'x :families t)) 1)))
