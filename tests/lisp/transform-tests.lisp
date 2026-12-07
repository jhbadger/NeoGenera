;;;; transform-tests.lisp -- phase S5 of the symbolic layer: Laplace, Fourier and Z transforms, generating functions.
;;;; Forward transforms are checked against numerical integration, inverses by round trip, generating functions against the series of the result.

(in-package :cl)

(defun %tt-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %tt-at (e &rest binds) (evaluate-expr e (loop for (a b) on binds by #'cddr collect (cons a b))))
(defun %tt-simpson (f lo hi n)
  (let* ((h (/ (- hi lo) n)) (s (+ (funcall f lo) (funcall f hi))))
    (loop for i from 1 below n do (setq s (+ s (* (if (oddp i) 4 2) (funcall f (+ lo (* i h)))))))
    (* s (/ h 3))))
(defun %tt-laplace-numeric (f s) (%tt-simpson (lambda (tt) (* (%tt-at f 't tt) (exp (- (* s tt))))) 0.0 40.0 8000))
(defun %tt-fourier-numeric (f w) (/ (%tt-simpson (lambda (tt) (* (%tt-at f 't tt) (cos (* w tt)))) -40.0 40.0 16000) (sqrt (* 2 pi))))

(deftest transform-laplace-table
  (is-equal '(/ 1 s) (laplace-transform 1 't 's))
  (is-equal '(/ 1 (expt s 2)) (laplace-transform 't 't 's))
  (is-equal '(/ 6 (expt s 4)) (laplace-transform '(expt t 3) 't 's))
  (is-equal '(/ 1 (+ 2 s)) (laplace-transform '(exp (* -2 t)) 't 's))
  (is-equal '(/ 3 (+ 9 (expt s 2))) (laplace-transform '(sin (* 3 t)) 't 's))
  (is-equal '(/ s (+ 1 (expt s 2))) (laplace-transform '(cos t) 't 's))
  (is-equal '(/ (+ 1 s) (+ 5 (* 2 s) (expt s 2))) (laplace-transform '(* (exp (* -1 t)) (cos (* 2 t))) 't 's))
  (is-equal '(/ (* -1 a) (+ b (* -1 s))) (laplace-transform '(* a (exp (* b t))) 't 's))   ; symbolic parameters
  (is-equal 0 (laplace-transform 0 't 's))
  (is (search "Cannot find" (%tt-error (lambda () (laplace-transform '(sin (expt t 2)) 't 's))))))

(deftest transform-laplace-numeric
  ;; the transform equals the integral of f(t) e^(-s t) at a point where it converges
  (dolist (f '((* t (sin (* 2 t))) (* (expt t 2) (exp (* -1 t))) (+ (* 3 (cosh t)) 5) (* (exp (* -1 t)) (cos (* 2 t))) (* t (exp (* -2 t)))
               (+ (expt t 3) (* 2 (sin t)))))
    (let ((s 3.0)) (is (near (%tt-at (laplace-transform f 't 's) 's s) (%tt-laplace-numeric f s) 1e-6)))))

(deftest transform-inverse-laplace
  (is-equal '(sin t) (inverse-laplace-transform '(/ 1 (+ (expt s 2) 1)) 's 't))
  (is-equal '(+ 1 (* -1 (exp (* -1 t)))) (inverse-laplace-transform '(/ 1 (* s (+ s 1))) 's 't))
  (is-equal '(* 1/2 (exp (* -2 t)) (expt t 2)) (inverse-laplace-transform '(/ 1 (expt (+ s 2) 3)) 's 't))
  (is-equal '(+ (* -1 (exp (* -1 t))) (* 3 (exp (* -2 t)))) (inverse-laplace-transform '(/ (+ (* 2 s) 1) (* (+ s 1) (+ s 2))) 's 't))
  (is-equal '(* (+ (cos (* 2 t)) (sin (* 2 t))) (exp (* -1 t))) (inverse-laplace-transform '(/ (+ s 3) (+ (expt s 2) (* 2 s) 5)) 's 't))
  ;; irrational real poles give hyperbolic functions
  (is (near (%tt-at (inverse-laplace-transform '(/ 1 (+ (expt s 2) -2)) 's 't) 't 0.8) (/ (sinh (* 0.8 (sqrt 2.0))) (sqrt 2.0)) 1e-12))
  ;; round trips
  (dolist (f '((sin (* 2 t)) (* (expt t 2) (exp (* -1 t))) (+ 5 (* 3 (exp (* -1 t)))) (* (exp (* -1 t)) (cos (* 2 t)))))
    (let ((back (inverse-laplace-transform (laplace-transform f 't 's) 's 't)))
      (is (near (%tt-at back 't 0.9) (%tt-at f 't 0.9) 1e-10))))
  (is (search "delta" (%tt-error (lambda () (inverse-laplace-transform '(/ (expt s 2) (+ s 1)) 's 't)))))
  ;; repeated irreducible quadratic factors: 1/(s^2+1)^2 is (sin t - t cos t)/2
  (is (near (%tt-at (inverse-laplace-transform '(/ 1 (expt (+ (expt s 2) 1) 2)) 's 't) 't 1.3) (/ (- (sin 1.3) (* 1.3 (cos 1.3))) 2) 1e-12))
  (dolist (f '((/ 1 (expt (+ (expt s 2) 1) 2)) (/ s (expt (+ (expt s 2) 4) 2)) (/ (+ s 1) (expt (+ (expt s 2) (* 2 s) 5) 3))
               (/ 1 (expt (+ (expt s 2) -2) 2)) (+ (/ 1 (expt (+ (expt s 2) 1) 3)) (/ 1 (+ s 1)))))
    ;; the transform of the inverse is the original, checked by numerical integration at a point of convergence
    (let ((g (inverse-laplace-transform f 's 't)))
      (is (near (%tt-laplace-numeric g 3.0) (%tt-at f 's 3.0) 1e-6))))
  (is (search "delta" (%tt-error (lambda () (inverse-laplace-transform '(/ (expt s 4) (expt (+ (expt s 2) 1) 2)) 's 't))))))

(deftest transform-z-and-generating-functions
  (is-equal '(/ z (+ -1 z)) (z-transform 1 'n 'z))
  (is-equal '(/ z (+ -2 z)) (z-transform '(expt 2 n) 'n 'z))
  (is-equal '(/ z (+ 1 (* -2 z) (expt z 2))) (z-transform 'n 'n 'z))
  (is-equal '(/ (expt z 2) (+ 1 (expt z 2))) (z-transform '(cos (* 1/2 pi n)) 'n 'z))
  ;; inverse
  (is-equal '(expt 2 n) (inverse-z-transform '(/ z (- z 2)) 'z 'n))
  (is-equal 'n (inverse-z-transform '(/ z (expt (- z 1) 2)) 'z 'n))
  (is-equal '(+ -1 (expt 2 n)) (inverse-z-transform '(/ z (* (- z 1) (- z 2))) 'z 'n))
  (is-equal '(+ (* 1/2 (expt 2 n)) (* -1/2 (kronecker-delta n 0))) (inverse-z-transform '(/ 1 (- z 2)) 'z 'n))
  (dolist (f '((* n (expt 2 n)) (+ (expt 3 n) (expt 2 n)) (* (expt n 2) (expt 1/2 n)) n))
    (let ((back (inverse-z-transform (z-transform f 'n 'z) 'z 'n)))
      (loop for k from 1 to 6 do (is (near (%tt-at back 'n k) (%tt-at f 'n k) 1e-9)))))
  ;; complex and irrational poles
  (let ((f (inverse-z-transform '(/ z (+ (expt z 2) 1)) 'z 'n)))
    (loop for k from 0 to 7 do (is (near (%tt-at f 'n k) (nth (mod k 4) '(0 1 0 -1)) 1e-12))))
  (dolist (f '((* (expt 2 n) (cos (* 1/3 pi n))) (* (expt 3 n) (cos (* 2/3 pi n))) (+ (expt 3 n) (* (expt 2 n) (cos (* 1/2 pi n)))) (cos (* 1/2 pi n))))
    (let ((back (inverse-z-transform (z-transform f 'n 'z) 'z 'n)))
      (loop for k from 1 to 7 do (is (near (%tt-at back 'n k) (%tt-at f 'n k) 1e-9)))))
  (let ((back (inverse-z-transform '(/ z (+ (expt z 2) (* -1 z) -1)) 'z 'n)))                ; the Fibonacci numbers, irrational real poles
    (loop for k from 0 to 12 do (is (near (%tt-at back 'n k) (nth k '(0 1 1 2 3 5 8 13 21 34 55 89 144)) 1e-9))))
  (is (search "Repeated complex" (%tt-error (lambda () (inverse-z-transform '(/ z (expt (+ (expt z 2) 1) 2)) 'z 'n)))))
  ;; generating functions: the power series of the result has the sequence as its coefficients
  (dolist (f '(1 n (expt 2 n) (expt n 2) (* n (expt 3 n))))
    (let ((sd (series (generating-function f 'n 'x) 'x 0 6)))
      (loop for k from 0 to 6 do (is-equal (%tt-at f 'n k) (series-coefficient sd k)))))
  (is-equal '(/ -1 (+ -1 x)) (generating-function 1 'n 'x)))

(deftest transform-fourier
  ;; 1/sqrt(2 pi) integral of f(t) exp(i w t): even functions, so the cosine integral
  (dolist (f '((exp (* -1 (expt t 2))) (exp (* -3 (expt t 2))) (exp (* -1 (abs t))) (* 5 (exp (* -2 (abs t)))) (/ 1 (+ (expt t 2) 4))))
    (let ((w 1.3)) (is (near (%tt-at (fourier-transform f 't 'w) 'w w) (%tt-fourier-numeric f w) (if (equal f '(/ 1 (+ (expt t 2) 4))) 2e-3 1e-5)))))   ; the 1/t^2 tail makes the truncated integral slow to converge
  (is-equal '(* (exp (* -1/4 (expt w 2))) (expt 2 -1/2)) (fourier-transform '(exp (* -1 (expt t 2))) 't 'w))
  ;; the inverse transform recovers the function
  (dolist (f '((exp (* -1 (expt t 2))) (exp (* -1 (abs t))) (/ 1 (+ (expt t 2) 4)) (* 3 (exp (* -2 (expt t 2))))))
    (let ((back (inverse-fourier-transform (fourier-transform f 't 'w) 'w 't)))
      (is (near (%tt-at back 't 0.6) (%tt-at f 't 0.6) 1e-10))))
  (is (search "Cannot find" (%tt-error (lambda () (fourier-transform '(sin t) 't 'w)))))
  (is (search "Cannot find" (%tt-error (lambda () (inverse-fourier-transform '(sin w) 'w 't))))))
