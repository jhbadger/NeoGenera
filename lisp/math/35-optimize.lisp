;;;; 35-optimize.lisp -- numerical derivatives and maximisation: NUMGRAD, NUMHESS, NEWTONMAX, NELMEADMAX.
;;;;
;;;; The names and calling conventions are XLISP-STAT's (Tierney, "Lisp-Stat", ch. 12): the functions take a Lisp function of one
;;;; argument -- a list or a vector of parameters, whichever the caller supplied as the starting point -- and MAXIMISE it.
;;;; (To minimise, maximise the negative.)  NEWTONMAX is Newton's method with a Cholesky-safeguarded direction and backtracking
;;;; line search (after Dennis & Schnabel, Algorithm A6.3.1/A6.3.1mod); NELMEADMAX is the Nelder-Mead simplex method.

(in-package :cl)

(defvar *machine-epsilon* 2.220446049250313e-16 "The smallest double-float E with 1 + E /= 1.")

;;; ---- helpers --------------------------------------------------------------------------------------------------

(defun %opt-vec (x)
  "A fresh simple vector of floats from the list or vector X."
  (coerce (mapcar #'float (coerce x 'list)) 'vector))

(defun %opt-out (like v)
  "A fresh copy of the vector V of the same kind (list or vector) as LIKE."
  (if (listp like) (coerce v 'list) (copy-seq v)))

(defun %opt-scale (scale n)
  "The vector of N typical parameter magnitudes: SCALE may be NIL (all 1), a number or a sequence."
  (cond ((null scale) (make-array n :initial-element 1.0))
        ((numberp scale) (make-array n :initial-element (float scale)))
        (t (let ((v (%opt-vec scale)))
             (unless (= (length v) n) (error "The scale must have ~D elements, not ~D" n (length v)))
             v))))

(defun %opt-verbose-p (v) (and v (not (eql v 0))))

(defun %opt-value-fn (f)
  "F as a function returning only the number (NEWTONMAX functions may return (value gradient hessian))."
  (lambda (x)
    (let ((r (funcall f x)))
      (float (if (consp r) (car r) r)))))

(defun %opt-as-matrix (m)
  "A matrix from a matrix, a list of rows or a two-dimensional array."
  (cond ((matrix-p m) m)
        ((and (arrayp m) (= (array-rank m) 2))
         (let* ((r (array-dimension m 0)) (c (array-dimension m 1)) (out (make-matrix r c)))
           (dotimes (i r) (dotimes (j c) (setf (mref out i j) (float (aref m i j)))))
           out))
        ((listp m)
         (let* ((rows (mapcar #'%opt-vec m)) (r (length rows)) (c (length (car rows))) (out (make-matrix r c)) (i 0))
           (dolist (row rows) (dotimes (j c) (setf (mref out i j) (aref row j))) (setq i (+ i 1)))
           out))
        (t (error "Cannot make a matrix from ~S" m))))

(defun %opt-steps (xv sc rel)
  "The vector of derivative step sizes: REL times the larger of |x| and the typical size, made exactly representable."
  (let ((h (make-array (length xv))))
    (dotimes (i (length xv) h)
      (let* ((step (* rel (max (abs (aref xv i)) (aref sc i)))) (tmp (+ (aref xv i) step)))
        (setf (aref h i) (let ((d (- tmp (aref xv i)))) (if (zerop d) step d)))))))

(defun %opt-eval-shift (valfn like xv i hi j hj)
  "VALFN at XV with component I shifted by HI (and component J by HJ when J is given)."
  (let ((p (copy-seq xv)))
    (setf (aref p i) (+ (aref p i) hi))
    (when j (setf (aref p j) (+ (aref p j) hj)))
    (funcall valfn (%opt-out like p))))

(defun %opt-numgrad (valfn xv like sc rel)
  "Central-difference gradient (a vector) of VALFN at the vector XV."
  (let* ((n (length xv)) (h (%opt-steps xv sc rel)) (g (make-array n)))
    (dotimes (i n g)
      (setf (aref g i) (/ (- (%opt-eval-shift valfn like xv i (aref h i) nil 0.0)
                             (%opt-eval-shift valfn like xv i (- (aref h i)) nil 0.0))
                          (* 2.0 (aref h i)))))))

(defun %opt-symmetrize (m)
  (let ((n (matrix-rows m)))
    (dotimes (i n m)
      (dotimes (j i)
        (let ((a (* 0.5 (+ (mref m i j) (mref m j i))))) (setf (mref m i j) a) (setf (mref m j i) a))))))

(defun %opt-numhess (valfn xv like sc rel)
  "Central second-difference Hessian (a matrix) of VALFN at the vector XV."
  (let* ((n (length xv)) (h (%opt-steps xv sc rel)) (f0 (funcall valfn (%opt-out like xv))) (m (make-matrix n n)))
    (dotimes (i n)
      (let ((hi (aref h i)))
        (setf (mref m i i) (/ (+ (%opt-eval-shift valfn like xv i hi nil 0.0) (* -2.0 f0) (%opt-eval-shift valfn like xv i (- hi) nil 0.0))
                              (* hi hi)))
        (dotimes (j i)
          (let* ((hj (aref h j))
                 (v (/ (+ (%opt-eval-shift valfn like xv i hi j hj) (- (%opt-eval-shift valfn like xv i hi j (- hj)))
                          (- (%opt-eval-shift valfn like xv i (- hi) j hj)) (%opt-eval-shift valfn like xv i (- hi) j (- hj)))
                       (* 4.0 hi hj))))
            (setf (mref m i j) v (mref m j i) v)))))
    m))

(defun %opt-hess-from-grad (gradfn xv like sc rel)
  "The Hessian (a matrix) by central differences of the vector-valued function GRADFN."
  (let* ((n (length xv)) (h (%opt-steps xv sc rel)) (m (make-matrix n n)))
    (dotimes (j n)
      (let* ((p (copy-seq xv)) (q (copy-seq xv)))
        (setf (aref p j) (+ (aref p j) (aref h j)) (aref q j) (- (aref q j) (aref h j)))
        (let ((gp (%opt-vec (funcall gradfn (%opt-out like p)))) (gm (%opt-vec (funcall gradfn (%opt-out like q)))))
          (dotimes (i n) (setf (mref m i j) (/ (- (aref gp i) (aref gm i)) (* 2.0 (aref h j))))))))
    (%opt-symmetrize m)))

;;; ---- public derivatives -----------------------------------------------------------------------------------------

(defun numgrad (f x &optional scale derivstep)
  "The numerical gradient of F at X (central differences), a list or vector like X.  SCALE gives the typical magnitudes of the
parameters (default 1); DERIVSTEP is the relative step (default the cube root of machine epsilon)."
  (let* ((xv (%opt-vec x)) (g (%opt-numgrad (%opt-value-fn f) xv x (%opt-scale scale (length xv))
                                             (or derivstep (expt *machine-epsilon* (/ 1.0 3.0))))))
    (%opt-out x g)))

(defun numhess (f x &optional scale derivstep)
  "The numerical Hessian matrix of F at X (central second differences), a MATRIX.  SCALE and DERIVSTEP are as for NUMGRAD
(the default step is the fourth root of machine epsilon)."
  (let ((xv (%opt-vec x)))
    (%opt-numhess (%opt-value-fn f) xv x (%opt-scale scale (length xv)) (or derivstep (expt *machine-epsilon* 0.25)))))

;;; ---- Newton's method --------------------------------------------------------------------------------------------

(defun %opt-chol-solve (a g)
  "Solve A s = G for the symmetric positive-definite matrix A by Cholesky, or return NIL if A is not positive definite."
  (let* ((n (matrix-rows a)) (l (make-matrix n n)) (y (make-array n)) (s (make-array n)))
    (dotimes (i n)
      (dotimes (j (+ i 1))
        (let ((sum (mref a i j)))
          (dotimes (k j) (setq sum (- sum (* (mref l i k) (mref l j k)))))
          (if (= i j)
              (if (and (finite-p sum) (> sum 0.0)) (setf (mref l i i) (sqrt sum)) (return-from %opt-chol-solve nil))
              (setf (mref l i j) (/ sum (mref l j j)))))))
    (dotimes (i n)
      (let ((sum (aref g i))) (dotimes (k i) (setq sum (- sum (* (mref l i k) (aref y k))))) (setf (aref y i) (/ sum (mref l i i)))))
    (loop for i from (- n 1) downto 0
          do (let ((sum (aref y i))) (loop for k from (+ i 1) below n do (setq sum (- sum (* (mref l k i) (aref s k))))) (setf (aref s i) (/ sum (mref l i i)))))
    s))

(defun %opt-ascent-direction (g h)
  "The Newton step for maximising: solves (-H + mu I) s = g, raising mu from zero until the matrix is positive definite."
  (let* ((n (length g)) (a (make-matrix n n)) (maxdiag 1.0))
    (dotimes (i n) (dotimes (j n) (setf (mref a i j) (- (mref h i j)))))
    (dotimes (i n) (setq maxdiag (max maxdiag (abs (mref a i i)))))
    (let ((mu 0.0))
      (dotimes (try 60 (copy-seq g))                      ; give up: steepest ascent
        (let ((b (make-matrix n n)))
          (dotimes (i n) (dotimes (j n) (setf (mref b i j) (mref a i j))))
          (dotimes (i n) (setf (mref b i i) (+ (mref b i i) mu)))
          (let ((s (%opt-chol-solve b g)))
            (when (and s (every #'finite-p s)) (return s))))
        (setq mu (if (zerop mu) (* 1e-3 maxdiag) (* 10.0 mu)))))))

(defun %nm-eval (f xv like sc derivstep)
  "F at XV: (values value gradient-vector hessian-matrix), numerical derivatives filling in what F does not return."
  (let* ((r (funcall f (%opt-out like xv))) (valfn (%opt-value-fn f))
         (fx (float (if (consp r) (car r) r)))
         (g (and (consp r) (cdr r) (cadr r) (%opt-vec (cadr r))))
         (h (and (consp r) (cddr r) (caddr r) (%opt-as-matrix (caddr r)))))
    (unless g (setq g (%opt-numgrad valfn xv like sc (or derivstep (expt *machine-epsilon* (/ 1.0 3.0))))))
    (unless h
      (setq h (if (and (consp r) (cdr r))
                  (%opt-hess-from-grad (lambda (p) (cadr (funcall f p))) xv like sc (or derivstep (expt *machine-epsilon* (/ 1.0 3.0))))
                  (%opt-numhess valfn xv like sc (or derivstep (expt *machine-epsilon* 0.25))))))
    (values fx g h)))

(defun %nm-rel-grad (g x sc fx)
  (let ((m 0.0))
    (dotimes (i (length g) m)
      (setq m (max m (/ (* (abs (aref g i)) (max (abs (aref x i)) (aref sc i))) (max (abs fx) 1.0)))))))

(defun newtonmax (f start &key scale derivstep (verbose 1) return-derivs (count-limit 50))
  "Maximise F starting from START (a list or vector) by Newton's method with backtracking; returns the location of the maximum,
a list or vector like START.  F takes the parameters and returns the function value, or a list (value gradient) or
(value gradient hessian) when you have analytic derivatives; missing derivatives are computed numerically.  SCALE is the typical
magnitudes of the parameters and DERIVSTEP the relative step for numerical derivatives.  With RETURN-DERIVS the result is the list
(location value gradient hessian).  VERBOSE (default 1) prints the iterations; COUNT-LIMIT is the most iterations."
  (let* ((x (%opt-vec start)) (n (length x)) (sc (%opt-scale scale n))
         (gtol (expt *machine-epsilon* (/ 1.0 3.0))) (stol (expt *machine-epsilon* (/ 2.0 3.0)))
         (iter 0) (reason nil) (talk (%opt-verbose-p verbose)))
    (multiple-value-bind (fx g h) (%nm-eval f x start sc derivstep)
      (unless (finite-p fx) (error "newtonmax: the function is not finite at the starting point ~S" start))
      (when talk (format t "maximizing ...~%"))
      (loop
        (when talk (format t "Iteration ~D.~%Criterion value = ~A~%" iter fx))
        (cond ((<= (%nm-rel-grad g x sc fx) gtol) (setq reason "gradient size is less than gradient tolerance.") (return))
              ((>= iter count-limit) (setq reason "iteration limit exceeded.") (return)))
        (let* ((s (%opt-ascent-direction g h)) (slope 0.0) (snorm 0.0) (xnorm 0.0))
          (dotimes (i n)
            (setq slope (+ slope (* (aref g i) (aref s i)))
                  snorm (+ snorm (square (/ (aref s i) (aref sc i)))) xnorm (+ xnorm (square (/ (aref x i) (aref sc i))))))
          (setq snorm (sqrt snorm) xnorm (sqrt xnorm))
          (let ((stepmax (* 1000.0 (max xnorm (sqrt (float n))))))
            (when (> snorm stepmax) (let ((k (/ stepmax snorm))) (dotimes (i n) (setf (aref s i) (* k (aref s i)))) (setq slope (* k slope)))))
          (when (<= slope 0.0) (setq reason "unable to find an ascent direction.") (return))
          (let ((tt 1.0) (found nil) (xn nil) (fn nil))
            (dotimes (k 40)
              (setq xn (make-array n))
              (dotimes (i n) (setf (aref xn i) (+ (aref x i) (* tt (aref s i)))))
              (setq fn (let ((v (handler-case (funcall (%opt-value-fn f) (%opt-out start xn)) (error () nil)))) (and v (finite-p v) v)))
              (when (and fn (>= fn (+ fx (* 1e-4 tt slope)))) (setq found t) (return))
              (setq tt (* 0.5 tt)))
            (unless found (setq reason "unable to find a satisfactory step; the function may not be smooth, or its derivatives inaccurate.") (return))
            (let ((rel 0.0))
              (dotimes (i n) (setq rel (max rel (/ (abs (- (aref xn i) (aref x i))) (max (abs (aref xn i)) (aref sc i))))))
              (setq x xn)
              (multiple-value-setq (fx g h) (%nm-eval f x start sc derivstep))
              (setq iter (+ iter 1))
              (when (<= rel stol) (setq reason "step size is less than step tolerance.") (return))))))
      (when talk (format t "~%Reason for termination: ~A~%" reason))
      (if return-derivs
          (list (%opt-out start x) fx (%opt-out start g) h)
          (%opt-out start x)))))

;;; ---- Nelder-Mead ------------------------------------------------------------------------------------------------

(defun %nelmead-simplex-p (start)
  "True when START is a list of points (a starting simplex) rather than a single point."
  (and (consp start) (let ((e (car start))) (or (consp e) (and (vectorp e) (not (stringp e)))))))

(defun nelmeadmax (f start &key (size 1) (epsilon (sqrt *machine-epsilon*)) (count-limit 500) (verbose t)
                                (alpha 1.0) (beta 0.5) (gamma 2.0) (delta 0.5) return-value)
  "Maximise F by the Nelder-Mead simplex method.  START is a single point (a list or vector) or a starting simplex, a list of N+1
points; for a single point SIZE (a number or a sequence of N numbers, default 1) gives the initial simplex's extent along each
axis.  EPSILON is the convergence tolerance on the relative spread of the function values and COUNT-LIMIT the most iterations.
ALPHA, BETA, GAMMA and DELTA are the reflection, contraction, expansion and shrinkage coefficients.  Returns the location of the
maximum like START (or, with RETURN-VALUE, the list (location value)).  VERBOSE prints progress."
  (let* ((simplexp (%nelmead-simplex-p start))
         (like (if simplexp (car start) start))
         (pts (if simplexp (mapcar #'%opt-vec start) (list (%opt-vec start))))
         (n (length (car pts)))
         (valfn (%opt-value-fn f))
         (iter 0) (reason nil)
         (ev (lambda (p) (let ((v (handler-case (funcall valfn (%opt-out like p)) (error () nil)))) (if (and v (finite-p v)) v -1e300)))))
    (if simplexp
        (unless (= (length pts) (+ n 1)) (error "A starting simplex for ~D parameters needs ~D points, not ~D" n (+ n 1) (length pts)))
        (let ((sz (%opt-scale size n)) (p0 (car pts)))
          (dotimes (i n) (let ((p (copy-seq p0))) (setf (aref p i) (+ (aref p i) (aref sz i))) (setq pts (append pts (list p)))))))
    (let ((s (sort (mapcar (lambda (p) (cons (funcall ev p) p)) pts) (lambda (a b) (> (car a) (car b))))))
      (flet ((comb (c w k) (let ((r (make-array n))) (dotimes (i n r) (setf (aref r i) (+ (aref c i) (* k (- (aref w i) (aref c i)))))))))
        (loop
          (let* ((best (first s)) (worst (car (last s))) (second-worst (nth (- n 1) s)))
            ;; converged when the values agree AND the simplex is small (a tie among three points must not stop the search)
            (when (and (<= (* 2.0 (abs (- (car best) (car worst)))) (+ (* epsilon (+ (abs (car best)) (abs (car worst)))) 1e-300))
                       (let ((diam 0.0))
                         (dolist (e s)
                           (dotimes (j n)
                             (setq diam (max diam (/ (abs (- (aref (cdr e) j) (aref (cdr best) j))) (max (abs (aref (cdr best) j)) 1e-3))))))
                         (<= diam (sqrt epsilon))))
              (setq reason "the simplex has converged.") (return))
            (when (>= iter count-limit) (setq reason "iteration limit exceeded.") (return))
            (when (and (%opt-verbose-p verbose) (zerop (mod iter 10))) (format t "Value = ~A~%" (car best)))
            (let ((c (make-array n :initial-element 0.0)))
              (dolist (e (butlast s)) (dotimes (i n) (setf (aref c i) (+ (aref c i) (/ (aref (cdr e) i) n)))))
              (let* ((xr (comb c (cdr worst) (- alpha))) (fr (funcall ev xr)) (new nil))
                (cond ((> fr (car best))
                       (let* ((xe (comb c xr gamma)) (fe (funcall ev xe)))     ; c + gamma (xr - c)
                         (setq new (if (> fe fr) (cons fe xe) (cons fr xr)))))
                      ((> fr (car second-worst)) (setq new (cons fr xr)))
                      (t (let* ((outside (> fr (car worst)))
                                (xc (if outside (comb c xr beta) (comb c (cdr worst) beta))) (fc (funcall ev xc)))
                           (if (if outside (>= fc fr) (> fc (car worst)))
                               (setq new (cons fc xc))
                               (setq new :shrink)))))
                (if (eq new :shrink)
                    (setq s (mapcar (lambda (e) (if (eq e best) e (let ((p (comb (cdr best) (cdr e) delta))) (cons (funcall ev p) p)))) s))
                    (setq s (append (butlast s) (list new))))
                (setq s (sort s (lambda (a b) (> (car a) (car b)))))
                (setq iter (+ iter 1))))))
        (when (%opt-verbose-p verbose) (format t "Value = ~A~%" (car (first s))) (format t "Reason for termination: ~A~%" reason))
        (let ((loc (%opt-out like (cdr (first s)))))
          (if return-value (list loc (car (first s))) loc))))))
