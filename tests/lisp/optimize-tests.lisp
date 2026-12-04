;;;; optimize-tests.lisp -- NUMGRAD, NUMHESS, NEWTONMAX and NELMEADMAX (lisp/math/35-optimize.lisp).  Loaded after math-tests.lisp (uses NEAR).

(in-package :cl)

;; Cox & Snell's air-conditioner failure times and the gamma log likelihood of Tierney's Lisp-Stat, ch. 12.  (The book's text prints
;; the maximum as 83.6173 and the criterion as -166.347, but the mean of the data is 83.5172 -- the MLE of mu -- and its own
;; Nelder-Mead run reports -155.347 and 83.5181: those are typos.)
(defvar *opt-failures*
  '(90 10 60 186 61 49 14 24 56 20 79 84 44 59 29 118 25 156 310 76 26 44 23 62 130 208 70 101 208))

(defun %opt-gllik (theta)
  (let* ((mu (elt theta 0)) (beta (elt theta 1)) (n (length *opt-failures*)) (s1 0.0) (s2 0.0))
    (dolist (x *opt-failures*)
      (let ((bym (* x (/ beta mu)))) (setq s1 (+ s1 (* (- beta 1.0) (log bym)))) (setq s2 (+ s2 bym))))
    (+ (* n (- (log beta) (log mu) (log-gamma beta))) s1 (- s2))))

(defun %opt-rosenbrock (p) (- (+ (square (- 1.0 (elt p 0))) (* 100.0 (square (- (elt p 1) (square (elt p 0))))))))

(defun %opt-quiet (thunk) (with-output-to-string (*standard-output*) (funcall thunk)))

(deftest numgrad-known-functions
  ;; f = x^2 y + sin z
  (let ((g (numgrad (lambda (p) (+ (* (square (elt p 0)) (elt p 1)) (sin (elt p 2)))) '(2.0 3.0 0.5))))
    (is (listp g))
    (is (near (elt g 0) 12.0 1e-6)) (is (near (elt g 1) 4.0 1e-6)) (is (near (elt g 2) (cos 0.5) 1e-6)))
  ;; a vector in, a vector out; integers are accepted
  (let ((g (numgrad (lambda (p) (* (aref p 0) (aref p 0))) (vector 3))))
    (is (vectorp g)) (is (near (aref g 0) 6.0 1e-6)))
  ;; a badly scaled parameter: the typical size sets the step
  (let ((g (numgrad (lambda (p) (* (elt p 0) (elt p 0))) '(0.0) '(1000.0))))
    (is (near (elt g 0) 0.0 1e-6)))
  (is (near (elt (numgrad (lambda (p) (exp (elt p 0))) '(1.0) nil 1e-4) 0) (exp 1.0) 1e-6)))

(deftest numhess-known-functions
  ;; f = x^2 y + y^3: H = [[2y, 2x], [2x, 6y]]
  (let ((h (numhess (lambda (p) (+ (* (square (elt p 0)) (elt p 1)) (* (elt p 1) (elt p 1) (elt p 1)))) '(2.0 3.0))))
    (is (matrix-p h))
    (is (near (mref h 0 0) 6.0 1e-4)) (is (near (mref h 0 1) 4.0 1e-4)) (is (near (mref h 1 0) 4.0 1e-4)) (is (near (mref h 1 1) 18.0 1e-4)))
  (is (near (mref (numhess (lambda (p) (exp (elt p 0))) (vector 0.0)) 0 0) 1.0 1e-4)))

(deftest newtonmax-gamma-mle
  ;; the MLE is (mean, 1.67099); the book's standard errors are (11.9976 0.402648)
  (let ((m (newtonmax #'%opt-gllik (list 83.6 1.4) :verbose nil)))
    (is (listp m))
    (is (near (first m) 83.5172 1e-5)) (is (near (second m) 1.67099 1e-4))
    (is (near (first m) (mean *opt-failures*) 1e-6))
    (let* ((h (numhess #'%opt-gllik m)) (cov (matrix-inverse (mat-scale h -1.0))))
      (is (near (sqrt (mref cov 0 0)) 11.9976 1e-3)) (is (near (sqrt (mref cov 1 1)) 0.402648 1e-3)))))

(deftest newtonmax-output-and-return-derivs
  (let* ((result nil)
         (text (%opt-quiet (lambda () (setq result (newtonmax #'%opt-gllik (list 83.6 1.4) :return-derivs t))))))
    (is (search "maximizing ..." text))
    (is (search "Iteration 0." text))
    (is (search "Criterion value = -155.60" text))
    (is (search "Reason for termination: gradient size is less than gradient tolerance." text))
    (is-equal 4 (length result))
    (is (near (second result) -155.347 1e-5))
    (is (every (lambda (g) (< (abs g) 1e-3)) (third result)))       ; the gradient is essentially zero
    (is (matrix-p (fourth result)))
    (is (< (mref (fourth result) 0 0) 0.0)))                           ; negative definite at a maximum
  (is-equal "" (%opt-quiet (lambda () (newtonmax #'%opt-gllik (list 83.6 1.4) :verbose nil)))))

(deftest newtonmax-vectors-and-analytic-derivatives
  ;; a vector start gives a vector answer
  (let ((m (newtonmax (lambda (p) (- (+ (square (- (aref p 0) 3.0)) (square (+ (aref p 1) 1.0))))) (vector 0.0 0.0) :verbose nil)))
    (is (vectorp m)) (is (near (aref m 0) 3.0 1e-6)) (is (near (aref m 1) -1.0 1e-6)))
  ;; the function returns (value gradient hessian)
  (let* ((calls 0)
         (m (newtonmax (lambda (p)
                         (setq calls (+ calls 1))
                         (let ((x (elt p 0)) (y (elt p 1)))
                           (list (- (+ (square (- x 2.0)) (* 3.0 (square (- y 5.0)))))
                                 (list (* -2.0 (- x 2.0)) (* -6.0 (- y 5.0)))
                                 (list (list -2.0 0.0) (list 0.0 -6.0)))))
                       '(0.0 0.0) :verbose nil)))
    (is (near (first m) 2.0 1e-7)) (is (near (second m) 5.0 1e-7))
    (is (< calls 6)))
  ;; value and gradient only: the Hessian is differenced from the gradient
  (let ((m (newtonmax (lambda (p) (list (- (square (elt p 0))) (list (* -2.0 (elt p 0))))) '(4.0) :verbose nil)))
    (is (near (first m) 0.0 1e-6))))

(deftest newtonmax-hard-problems
  ;; Rosenbrock's valley, maximised as the negative
  (let ((m (newtonmax #'%opt-rosenbrock '(-1.2 1.0) :verbose nil :count-limit 200)))
    (is (near (first m) 1.0 1e-4)) (is (near (second m) 1.0 1e-4)))
  ;; a concave start region that is not concave everywhere: f = -x^4 + x^2 from x = 0.1 (negative curvature direction needs the safeguard)
  (let ((m (newtonmax (lambda (p) (+ (- (square (square (elt p 0)))) (square (elt p 0)))) '(0.1) :verbose nil)))
    (is (near (abs (first m)) (sqrt 0.5) 1e-4)))
  ;; a convex function has no maximum, but the iteration limit stops it politely
  (let ((text (%opt-quiet (lambda () (newtonmax (lambda (p) (square (elt p 0))) '(1.0) :count-limit 3)))))
    (is (search "Reason for termination:" text)))
  (signals-error (newtonmax (lambda (p) (/ 1.0 (- (elt p 0) (elt p 0)))) '(1.0) :verbose nil))
  (signals-error (newtonmax (lambda (p) (elt p 0)) '(1.0 2.0) :scale '(1.0) :verbose nil)))

(deftest nelmeadmax-basics
  ;; the book: about (83.5181 1.6709) from a single point with the size (6 .2)
  (let ((m (nelmeadmax #'%opt-gllik (list 83.6 1.4) :size (list 6.0 0.2) :verbose nil)))
    (is (near (first m) 83.5172 3e-3)) (is (near (second m) 1.67099 3e-3)))
  ;; a simplex start; the result is a list because the first point is
  (let ((m (nelmeadmax (lambda (p) (- (+ (square (- (elt p 0) 1.0)) (square (- (elt p 1) 2.0)))))
                       (list (list 0.0 0.0) (list 1.0 0.0) (list 0.0 1.0)) :verbose nil)))
    (is (listp m)) (is (near (first m) 1.0 1e-3)) (is (near (second m) 2.0 1e-3)))
  ;; vectors, a numeric SIZE, and RETURN-VALUE
  (let ((r (nelmeadmax (lambda (p) (- 5.0 (square (- (aref p 0) 4.0)))) (vector 0.0) :size 2 :verbose nil :return-value t)))
    (is (vectorp (first r))) (is (near (aref (first r) 0) 4.0 1e-3)) (is (near (second r) 5.0 1e-5)))
  ;; Rosenbrock
  (let ((m (nelmeadmax #'%opt-rosenbrock '(-1.2 1.0) :verbose nil :epsilon 1e-14 :count-limit 2000)))
    (is (near (first m) 1.0 1e-3)) (is (near (second m) 1.0 1e-3)))
  ;; a non-smooth function Newton would struggle with: -|x-2| - |y+1|
  (let ((m (nelmeadmax (lambda (p) (- (+ (abs (- (elt p 0) 2.0)) (abs (+ (elt p 1) 1.0))))) '(0.0 0.0) :verbose nil :epsilon 1e-12 :count-limit 2000)))
    (is (near (first m) 2.0 1e-3)) (is (near (second m) -1.0 1e-3)))
  ;; messages and errors
  (is (search "Value =" (%opt-quiet (lambda () (nelmeadmax (lambda (p) (- (square (elt p 0)))) '(1.0))))))
  (signals-error (nelmeadmax (lambda (p) (elt p 0)) (list (list 0.0 0.0) (list 1.0 0.0)) :verbose nil)))

(deftest nelmeadmax-survives-bad-regions
  ;; log of a negative number is not a failure: the point is just worse than any other
  (let ((m (nelmeadmax (lambda (p) (if (> (elt p 0) 0.0) (- (log (elt p 0)) (elt p 0)) (error "outside")))
                       '(3.0) :size 1.0 :verbose nil)))
    (is (near (first m) 1.0 1e-3))))
