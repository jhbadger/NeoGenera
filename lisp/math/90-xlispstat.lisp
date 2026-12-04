;;;; 90-xlispstat.lisp -- the XLISP-STAT compatibility package.
;;;;
;;;; XLISP-STAT (Tierney, "Lisp-Stat") made arithmetic work on whole data sets: (+ x y), (sqrt x) and (normal-cdf x) take lists and
;;;; vectors and return lists and vectors, so that a statistician can write (- (mean x)) or (/ (- x (mean x)) (standard-deviation x))
;;;; as if x were a number.  This file defines those functions in the package XLISP-STAT (nickname XLS), which uses COMMON-LISP but
;;;; shadows the arithmetic ones.  Work in it with (in-package :xlisp-stat) or the listener's Set Lisp Context XLisp-Stat command.
;;;;
;;;; The implementations are %XS- functions in the CL package; %XS-INSTALL, at the end, puts them in the new package under their
;;;; XLISP-STAT names (the way the Joshua package is built).  Everything a user types in XLISP-STAT is therefore ordinary NeoGenera
;;;; Lisp working on ordinary lists, vectors and MATRIX structures.
;;;;
;;;; Compound data are lists, vectors, MATRIX structures and two-dimensional arrays, nested to any depth.  A vectorized function
;;;; applied to compound arguments is applied to corresponding elements, a scalar argument standing for itself everywhere; the
;;;; result is a list if the first compound argument is a list, a vector if a vector, and a matrix (or array) if a matrix (or array).
;;;; Compound arguments must all have the same length.

(in-package :cl)

;;; ---- compound data --------------------------------------------------------------------------------------------------

(defun %xs-array2-p (x) (and (arrayp x) (not (vectorp x)) (= (array-rank x) 2)))

(defun %xs-compound-p (x)
  "True for lists (but not NIL), non-string vectors, matrices and two-dimensional arrays."
  (or (consp x) (and (vectorp x) (not (stringp x))) (matrix-p x) (%xs-array2-p x)))

(defun %xs-map (fn args)
  "Apply the scalar function FN to corresponding elements of ARGS, which may mix compound data and scalars."
  (let ((c (find-if #'%xs-compound-p args)))
    (cond
      ((null c) (apply fn args))
      ((matrix-p c)
       (dolist (a args)
         (when (and (%xs-compound-p a) (not (and (matrix-p a) (= (matrix-rows a) (matrix-rows c)) (= (matrix-cols a) (matrix-cols c)))))
           (error "A matrix can only be combined with matrices of the same size and with scalars")))
       (let ((out (make-matrix (matrix-rows c) (matrix-cols c))) (n (length (matrix-data c))))
         (dotimes (i n out)
           (let ((v (%xs-map fn (mapcar (lambda (a) (if (matrix-p a) (aref (matrix-data a) i) a)) args))))
             (unless (realp v) (error "The elements of a matrix must be real numbers, not ~S" v))
             (setf (aref (matrix-data out) i) (float v))))))
      ((%xs-array2-p c)
       (dolist (a args)
         (when (and (%xs-compound-p a) (not (and (%xs-array2-p a) (equal (array-dimensions a) (array-dimensions c)))))
           (error "An array can only be combined with arrays of the same dimensions and with scalars")))
       (let* ((r (array-dimension c 0)) (k (array-dimension c 1)) (out (make-array (list r k))))
         (dotimes (i r out)
           (dotimes (j k)
             (setf (aref out i j) (%xs-map fn (mapcar (lambda (a) (if (%xs-array2-p a) (aref a i j) a)) args)))))))
      (t
       (let* ((vecs (mapcar (lambda (a)
                              (cond ((or (matrix-p a) (%xs-array2-p a)) (error "A matrix cannot be combined with a list or a vector"))
                                    ((%xs-compound-p a) (coerce a 'vector))
                                    (t a)))
                            args))
              (n (length (find-if #'vectorp vecs))))
         (dolist (v vecs)
           (when (and (vectorp v) (/= (length v) n))
             (error "Compound data have different lengths: ~D and ~D" n (length v))))
         (let ((out (make-array n)))
           (dotimes (i n)
             (setf (aref out i) (%xs-map fn (mapcar (lambda (v) (if (vectorp v) (aref v i) v)) vecs))))
           (if (listp c) (coerce out 'list) out)))))))

(defun %xs-flatten (items)
  "A list of all the atoms in ITEMS (a list of arguments), looking inside lists, vectors, matrices and arrays."
  (let ((out nil))
    (labels ((walk (x)
               (cond ((consp x) (dolist (e x) (walk e)))
                     ((and (vectorp x) (not (stringp x))) (dotimes (i (length x)) (walk (aref x i))))
                     ((matrix-p x) (dotimes (i (length (matrix-data x))) (walk (aref (matrix-data x) i))))
                     ((%xs-array2-p x) (dotimes (i (array-dimension x 0)) (dotimes (j (array-dimension x 1)) (walk (aref x i j)))))
                     (t (push x out)))))
      (dolist (e items) (walk e)))
    (nreverse out)))

(defun %xs-seq (x)
  "X (a list or vector) as a list of its elements; a matrix gives its elements in row-major order."
  (cond ((listp x) x) ((vectorp x) (coerce x 'list)) (t (%xs-flatten (list x)))))

(defun %xs-like (like list)
  "LIST as a list or vector, whichever LIKE is."
  (if (listp like) list (coerce list 'vector)))

;;; ---- defining the exports ----------------------------------------------------------------------------------------------

(defvar *xs-exports* nil "The XLISP-STAT functions: a list of (name implementation documentation), newest first.")

(defmacro %xs-def (name lambda-list doc &body body)
  "Define the implementation of the XLISP-STAT function NAME as %XS-NAME and record it for %XS-INSTALL."
  (let ((impl (intern (string-upcase (format nil "%XS-~A" name)))))
    `(progn (defun ,impl ,lambda-list ,doc ,@body)
            (push (list ,name ',impl ,doc) *xs-exports*)
            ',impl)))

(defmacro %xs-def-unary (name fn doc)
  "A vectorized function of one argument."
  `(%xs-def ,name (x) ,doc (%xs-map ,fn (list x))))

;;; ---- vectorized arithmetic ---------------------------------------------------------------------------------------------

(defun %xs-fold (op args)
  (if (notany #'%xs-compound-p args)
      (apply op args)
      (let ((acc (car args))) (dolist (b (cdr args) acc) (setq acc (%xs-map op (list acc b)))))))

(%xs-def "+" (&rest args) "The sum of the arguments, element by element when any is compound data; (+) is 0."
  (if (null args) 0 (%xs-fold #'+ args)))
(%xs-def "*" (&rest args) "The product of the arguments, element by element when any is compound data; (*) is 1."
  (if (null args) 1 (%xs-fold #'* args)))
(%xs-def "-" (x &rest more) "Subtract the later arguments from the first, element by element; with one argument, negate it."
  (if more (%xs-fold #'- (cons x more)) (%xs-map #'- (list x))))
(%xs-def "/" (x &rest more) "Divide the first argument by each later one, element by element; with one argument, its reciprocal."
  (if more (%xs-fold #'/ (cons x more)) (%xs-map (lambda (v) (/ v)) (list x))))
(%xs-def "^" (base power) "BASE raised to POWER, element by element." (%xs-map #'expt (list base power)))
(%xs-def "**" (base power) "BASE raised to POWER, element by element." (%xs-map #'expt (list base power)))
(%xs-def "expt" (base power) "BASE raised to POWER, element by element." (%xs-map #'expt (list base power)))

(%xs-def "<" (&rest args) "True where the arguments are in strictly increasing order, element by element." (%xs-map #'< args))
(%xs-def "<=" (&rest args) "True where the arguments are in nondecreasing order, element by element." (%xs-map #'<= args))
(%xs-def "=" (&rest args) "True where the arguments are all equal, element by element." (%xs-map #'= args))
(%xs-def "/=" (&rest args) "True where no two arguments are equal, element by element." (%xs-map #'/= args))
(%xs-def ">=" (&rest args) "True where the arguments are in nonincreasing order, element by element." (%xs-map #'>= args))
(%xs-def ">" (&rest args) "True where the arguments are in strictly decreasing order, element by element." (%xs-map #'> args))

(%xs-def-unary "abs" #'abs "The absolute value of each element.")
(%xs-def-unary "sqrt" #'sqrt "The square root of each element.")
(%xs-def-unary "exp" #'exp "E raised to each element.")
(%xs-def-unary "sin" #'sin "The sine of each element (radians).")
(%xs-def-unary "cos" #'cos "The cosine of each element (radians).")
(%xs-def-unary "tan" #'tan "The tangent of each element (radians).")
(%xs-def-unary "asin" #'asin "The arc sine of each element.")
(%xs-def-unary "acos" #'acos "The arc cosine of each element.")
(%xs-def-unary "log-gamma" #'log-gamma "The log of the gamma function at each element.")
(%xs-def-unary "float" #'float "Each element as a floating-point number.")
(%xs-def "atan" (y &optional x) "The arc tangent of each element; with two arguments, of Y/X."
  (if x (%xs-map #'atan (list y x)) (%xs-map #'atan (list y))))
(%xs-def "log" (x &optional base) "The natural logarithm of each element, or the logarithm to BASE."
  (if base (%xs-map #'log (list x base)) (%xs-map #'log (list x))))
(%xs-def "floor" (x &optional divisor) "The largest integer not above each element (or element / DIVISOR)."
  (%xs-map (lambda (v) (values (if divisor (floor v divisor) (floor v)))) (list x)))
(%xs-def "ceiling" (x &optional divisor) "The smallest integer not below each element (or element / DIVISOR)."
  (%xs-map (lambda (v) (values (if divisor (ceiling v divisor) (ceiling v)))) (list x)))
(%xs-def "round" (x &optional divisor) "Each element rounded to the nearest integer."
  (%xs-map (lambda (v) (values (if divisor (round v divisor) (round v)))) (list x)))
(%xs-def "truncate" (x &optional divisor) "Each element truncated toward zero."
  (%xs-map (lambda (v) (values (if divisor (truncate v divisor) (truncate v)))) (list x)))
(%xs-def "rem" (x y) "The remainder of X divided by Y, element by element." (%xs-map #'rem (list x y)))
(%xs-def "mod" (x y) "X modulo Y, element by element." (%xs-map #'mod (list x y)))
(%xs-def "random" (n) "A uniform random number in [0, N) for each element N (an integer N gives an integer)."
  (%xs-map #'random (list n)))
(%xs-def "pmax" (&rest items) "The parallel maximum: the largest of the corresponding elements of the arguments."
  (%xs-map #'max items))
(%xs-def "pmin" (&rest items) "The parallel minimum: the smallest of the corresponding elements of the arguments."
  (%xs-map #'min items))
(%xs-def "map-elements" (function data &rest more-data) "Apply FUNCTION to corresponding elements of the compound data."
  (%xs-map function (cons data more-data)))

;;; Reducing functions: every number inside all the arguments.
(%xs-def "sum" (&rest data) "The sum of all the elements of all the arguments (0 if there are none)."
  (let ((s 0)) (dolist (v (%xs-flatten data) s) (setq s (+ s v)))))
(%xs-def "prod" (&rest data) "The product of all the elements of all the arguments (1 if there are none)."
  (let ((s 1)) (dolist (v (%xs-flatten data) s) (setq s (* s v)))))
(%xs-def "max" (x &rest more) "The largest of all the elements of all the arguments."
  (reduce #'max (%xs-flatten (cons x more))))
(%xs-def "min" (x &rest more) "The smallest of all the elements of all the arguments."
  (reduce #'min (%xs-flatten (cons x more))))
(%xs-def "count-elements" (x &rest more) "The number of elements in all the arguments."
  (length (%xs-flatten (cons x more))))

;;; ---- building and taking apart data ----------------------------------------------------------------------------------------

(%xs-def "iseq" (n &optional m)
  "(iseq n m) is the integers from N to M inclusive, counting down if N > M; (iseq n) is 0 to N-1."
  (if m
      (if (<= n m) (loop for i from n to m collect i) (loop for i from n downto m collect i))
      (loop for i from 0 below n collect i)))

(%xs-def "rseq" (a b num) "A list of NUM equally spaced points from A to B inclusive."
  (cond ((< num 1) nil)
        ((= num 1) (list (float a)))
        (t (loop for i from 0 below num collect (+ a (* (- b a) (/ (float i) (- num 1))))))))

(%xs-def "repeat" (vals times)
  "Repeat VALS: a scalar TIMES times as a list; a list or vector TIMES times end to end; or, when TIMES is compound too, each element of VALS as many times as the matching element of TIMES."
  (cond ((%xs-compound-p times)
         (let ((v (%xs-seq vals)) (tm (%xs-seq times)))
           (unless (= (length v) (length tm)) (error "VALS and TIMES must have the same length"))
           (unless (%xs-compound-p vals) (error "VALS must be a list or vector when TIMES is"))
         (%xs-like vals (loop for e in v for k in tm append (make-list k :initial-element e)))))
        ((%xs-compound-p vals)
         (%xs-like vals (loop repeat times append (%xs-seq vals))))
        (t (make-list times :initial-element vals))))

(defun %xs-indices (idx)
  (cond ((integerp idx) (list idx)) ((%xs-compound-p idx) (%xs-seq idx)) (t (error "~S is not an index or a list of indices" idx))))

(%xs-def "select" (a &rest indices)
  "Pick elements of A (a list or vector) by index (from 0): one number gives that element, a list of numbers a list of elements.  For a matrix give a row selection and a column selection, each a number or a list of numbers."
  (cond ((matrix-p a)
         (unless (= (length indices) 2) (error "SELECT on a matrix needs a row selection and a column selection"))
         (let* ((ri (%xs-indices (first indices))) (ci (%xs-indices (second indices)))
                (m (make-matrix (length ri) (length ci))))
           (loop for r in ri for i from 0
                 do (loop for c in ci for j from 0 do (setf (mref m i j) (mref a r c))))
           (cond ((and (integerp (first indices)) (integerp (second indices))) (mref m 0 0))
                 ((integerp (first indices)) (coerce (matrix-row m 0) 'list))
                 ((integerp (second indices)) (coerce (matrix-col m 0) 'list))
                 (t m))))
        (t
         (unless (= (length indices) 1) (error "SELECT on a list or vector takes one index selection"))
         (let ((idx (first indices)) (v (coerce a 'vector)))
           (flet ((pick (i) (unless (and (integerp i) (>= i 0) (< i (length v))) (error "Index ~S is out of range (0 to ~D)" i (- (length v) 1))) (aref v i)))
             (if (integerp idx)
                 (pick idx)
                 (%xs-like a (mapcar #'pick (%xs-seq idx)))))))))

(%xs-def "which" (x) "The indices (from 0) of the elements of the list or vector X that are true (not NIL)."
  (let ((i -1) (out nil)) (dolist (e (%xs-seq x) (nreverse out)) (setq i (+ i 1)) (when e (push i out)))))

(%xs-def "if-else" (first x y) "Element by element: the element of X where FIRST is true, of Y where it is NIL."
  (%xs-map (lambda (f a b) (if f a b)) (list first x y)))

(defun %xs-less (a b)
  (cond ((and (realp a) (realp b)) (< a b))
        ((and (stringp a) (stringp b)) (and (string< a b) t))
        (t (error "Cannot order ~S and ~S" a b))))

(%xs-def "order" (x) "The indices (from 0) that put the numbers or strings in X in increasing order."
  (let ((pairs (loop for e in (%xs-seq x) for i from 0 collect (cons e i))))
    (mapcar #'cdr (stable-sort pairs (lambda (p q) (%xs-less (car p) (car q)))))))

(%xs-def "rank" (x) "The rank (from 0) of each element of X in increasing order; ties are ranked in the order they occur."
  (let ((ord (%xs-order (%xs-seq x))) (r (make-array (length (%xs-seq x)))))
    (loop for i in ord for k from 0 do (setf (aref r i) k))
    (%xs-like x (coerce r 'list))))

(%xs-def "sort-data" (x) "A sorted copy of the list or vector X of numbers or strings."
  (%xs-like x (stable-sort (copy-list (%xs-seq x)) #'%xs-less)))

(%xs-def "difference" (x) "The successive differences of the sequence X (one element fewer)."
  (let ((l (%xs-seq x))) (%xs-like x (and l (mapcar #'- (cdr l) l)))))

(%xs-def "copy-vector" (v) "A copy of the vector V." (copy-seq v))

;;; ---- statistics --------------------------------------------------------------------------------------------------------

(%xs-def "standard-deviation" (x) "The sample standard deviation of all the elements of X."
  (std-dev (%xs-flatten (list x))))
(%xs-def "interquartile-range" (x) "The interquartile range of all the elements of X."
  (iqr (%xs-flatten (list x))))
(%xs-def "fivnum" (x) "The five number summary (minimum, lower quartile, median, upper quartile, maximum) of X."
  (five-number-summary (%xs-flatten (list x))))
(%xs-def "quantile" (x p) "The P-th quantile of the elements of X; P may be a number or a list of numbers."
  (let ((data (%xs-flatten (list x)))) (%xs-map (lambda (pp) (quantile data pp)) (list p))))

;;; ---- distributions -------------------------------------------------------------------------------------------------------

(defmacro %xs-def-dist (name lambda-list doc &body body)
  "A distribution function vectorized over all of its arguments."
  `(%xs-def ,name ,lambda-list ,doc (%xs-map (lambda ,lambda-list ,@body) (list ,@lambda-list))))

(defun %xs-count (n)
  (unless (and (integerp n) (>= n 0)) (error "The number of random values must be a non-negative integer, not ~S" n))
  n)

(defmacro %xs-def-rand (name lambda-list doc &body body)
  "A random-number function: the first argument is the count, the others scalar parameters."
  `(%xs-def ,name ,lambda-list ,doc
     (dolist (a (list ,@(cdr lambda-list))) (when (%xs-compound-p a) (error "The parameters of ~A must be numbers" ,name)))
     (loop repeat (%xs-count ,(car lambda-list)) collect (progn ,@body))))

(%xs-def-dist "normal-cdf" (x) "The standard normal distribution function at X." (pnorm x))
(%xs-def-dist "normal-dens" (x) "The standard normal density at X." (dnorm x))
(%xs-def-dist "normal-quant" (p) "The P-th quantile of the standard normal distribution." (qnorm p))
(%xs-def-rand "normal-rand" (n) "A list of N standard normal random numbers." (rand-normal))
(%xs-def-rand "uniform-rand" (n) "A list of N uniform random numbers on (0, 1)." (rand-uniform))

(%xs-def-dist "t-cdf" (x df) "The t distribution function with DF degrees of freedom at X." (pt x df))
(%xs-def-dist "t-dens" (x df) "The t density at X." (dt x df))
(%xs-def-dist "t-quant" (p df) "The P-th quantile of the t distribution." (qt p df))
(%xs-def-rand "t-rand" (n df) "A list of N t random numbers." (rand-t df))

(%xs-def-dist "chisq-cdf" (x df) "The chi-square distribution function at X." (pchisq x df))
(%xs-def-dist "chisq-dens" (x df) "The chi-square density at X." (dchisq x df))
(%xs-def-dist "chisq-quant" (p df) "The P-th quantile of the chi-square distribution." (qchisq p df))
(%xs-def-rand "chisq-rand" (n df) "A list of N chi-square random numbers." (rand-chisq df))

(%xs-def-dist "f-cdf" (x ndf ddf) "The F distribution function at X." (pf x ndf ddf))
(%xs-def-dist "f-dens" (x ndf ddf) "The F density at X." (df x ndf ddf))
(%xs-def-dist "f-quant" (p ndf ddf) "The P-th quantile of the F distribution." (qf p ndf ddf))
(%xs-def-rand "f-rand" (n ndf ddf) "A list of N F random numbers." (/ (/ (rand-chisq ndf) ndf) (/ (rand-chisq ddf) ddf)))

(%xs-def-dist "gamma-cdf" (x alpha) "The Gamma(ALPHA, 1) distribution function at X." (pgamma x alpha))
(%xs-def-dist "gamma-dens" (x alpha) "The Gamma(ALPHA, 1) density at X." (dgamma x alpha))
(%xs-def-dist "gamma-quant" (p alpha) "The P-th quantile of the Gamma(ALPHA, 1) distribution." (qgamma p alpha))
(%xs-def-rand "gamma-rand" (n alpha) "A list of N Gamma(ALPHA, 1) random numbers." (rand-gamma alpha))

(%xs-def-dist "beta-cdf" (x a b) "The Beta(A, B) distribution function at X." (pbeta x a b))
(%xs-def-dist "beta-dens" (x a b) "The Beta(A, B) density at X." (dbeta x a b))
(%xs-def-dist "beta-quant" (p a b) "The P-th quantile of the Beta(A, B) distribution." (qbeta p a b))
(%xs-def-rand "beta-rand" (n a b) "A list of N Beta(A, B) random numbers." (rand-beta a b))

(defun %xs-pi () (* 4.0 (atan 1.0)))
(%xs-def-dist "cauchy-cdf" (x) "The standard Cauchy distribution function at X." (+ 0.5 (/ (atan x) (%xs-pi))))
(%xs-def-dist "cauchy-dens" (x) "The standard Cauchy density at X." (/ 1.0 (* (%xs-pi) (+ 1.0 (* x x)))))
(%xs-def-dist "cauchy-quant" (p) "The P-th quantile of the standard Cauchy distribution." (tan (* (%xs-pi) (- p 0.5))))
(%xs-def-rand "cauchy-rand" (n) "A list of N standard Cauchy random numbers."
  (tan (* (%xs-pi) (- (let ((u (rand-uniform))) (if (= u 0.0) 0.5 u)) 0.5))))

(%xs-def-dist "binomial-cdf" (x n p) "The Binomial(N, P) distribution function at X." (pbinom x n p))
(%xs-def-dist "binomial-pmf" (k n p) "The Binomial(N, P) probability at the integer K." (dbinom k n p))
(%xs-def-dist "binomial-quant" (x n p) "The X-th quantile of the Binomial(N, P) distribution." (qbinom x n p))
(%xs-def-rand "binomial-rand" (k n p) "A list of K Binomial(N, P) random numbers." (rand-binomial n p))

(%xs-def-dist "poisson-cdf" (x mu) "The Poisson(MU) distribution function at X." (ppois x mu))
(%xs-def-dist "poisson-pmf" (k mu) "The Poisson(MU) probability at the integer K." (dpois k mu))
(%xs-def-dist "poisson-quant" (x mu) "The X-th quantile of the Poisson(MU) distribution." (qpois x mu))
(%xs-def-rand "poisson-rand" (k mu) "A list of K Poisson(MU) random numbers." (rand-poisson mu))

;;; The standard bivariate normal distribution function by Plackett's identity,
;;;   Phi2(x, y; r) = Phi(x) Phi(y) + 1/(2 pi) * integral from 0 to asin(r) of exp(-(x^2 - 2 x y sin(t) + y^2) / (2 cos(t)^2)) dt,
;;; whose integrand is smooth for every |r| < 1; Gauss-Legendre quadrature on four panels.

(defvar *xs-gauss-legendre* nil "Nodes and weights of the 20-point Gauss-Legendre rule on [-1, 1]: (nodes . weights).")

(defun %xs-gauss-legendre ()
  (or *xs-gauss-legendre*
      (let* ((n 20) (nodes (make-array n)) (weights (make-array n)) (pi* (%xs-pi)))
        (dotimes (i n)
          (let ((z (cos (/ (* pi* (+ i 0.75)) (+ n 0.5)))) (pp 0.0))
            (dotimes (iter 100)
              (let ((p1 1.0) (p2 0.0))
                (loop for j from 1 to n
                      do (let ((p3 p2)) (setq p2 p1) (setq p1 (/ (- (* (- (* 2.0 j) 1.0) z p2) (* (- j 1.0) p3)) j))))
                (setq pp (/ (* n (- (* z p1) p2)) (- (* z z) 1.0)))
                (let ((z1 z)) (setq z (- z1 (/ p1 pp)))
                  (when (< (abs (- z z1)) 1e-15) (return)))))
            (setf (aref nodes i) z (aref weights i) (/ 2.0 (* (- 1.0 (* z z)) pp pp)))))
        (setq *xs-gauss-legendre* (cons nodes weights)))))

(defun %xs-bivnorm (x y r)
  (let ((px (pnorm x)) (py (pnorm y)))
    (cond ((>= r (- 1.0 1e-14)) (min px py))
          ((<= r (+ -1.0 1e-14)) (max 0.0 (- (+ px py) 1.0)))
          ((= r 0.0) (* px py))
          (t (let* ((rule (%xs-gauss-legendre)) (top (asin r)) (panels 4) (h (/ top panels)) (total 0.0))
               (dotimes (k panels)
                 (let* ((a (* k h)) (mid (+ a (* 0.5 h))) (half (* 0.5 h)))
                   (dotimes (i (length (car rule)))
                     (let* ((th (+ mid (* half (aref (car rule) i)))) (c2 (square (cos th))))
                       (when (> c2 1e-300)
                         (setq total (+ total (* half (aref (cdr rule) i)
                                                 (exp (- (/ (+ (* x x) (* -2.0 x y (sin th)) (* y y)) (* 2.0 c2))))))))))))
               (+ (* px py) (/ total (* 2.0 (%xs-pi)))))))))

(%xs-def-dist "bivnorm-cdf" (x y r) "The standard bivariate normal distribution function with correlation R at (X, Y)."
  (%xs-bivnorm (float x) (float y) (float r)))

;;; ---- matrices and linear algebra -----------------------------------------------------------------------------------------

(defun %xs-2d-p (x)
  "True for a matrix, a two-dimensional array or a list of rows (a list whose elements are all compound)."
  (or (matrix-p x) (%xs-array2-p x) (and (consp x) (every #'%xs-compound-p x))))

(defun %xs-as-matrix (x)
  "A matrix from a matrix, a two-dimensional array or a list of rows (a plain list of numbers is a one-column matrix)."
  (cond ((matrix-p x) x)
        ((%xs-array2-p x)
         (let ((m (make-matrix (array-dimension x 0) (array-dimension x 1))))
           (dotimes (i (matrix-rows m) m) (dotimes (j (matrix-cols m)) (setf (mref m i j) (float (aref x i j)))))))
        ((and (%xs-compound-p x) (every #'%xs-compound-p (%xs-seq x)))
         (let* ((rows (mapcar #'%xs-seq (%xs-seq x))) (m (make-matrix (length rows) (length (car rows)))))
           (loop for r in rows for i from 0
                 do (unless (= (length r) (matrix-cols m)) (error "The rows of a matrix must all have the same length"))
                    (loop for v in r for j from 0 do (setf (mref m i j) (float v))))
           m))
        ((%xs-compound-p x) (matrix-from-columns (list (mapcar #'float (%xs-seq x)))))
        (t (error "~S is not a matrix" x))))

(%xs-def "matrix" (dim data)
  "A matrix with the dimensions DIM (a list of rows and columns, or one number for a square matrix) filled by rows from DATA, a list or vector (a list of rows also works); a short DATA is recycled."
  (let* ((r (if (listp dim) (first dim) dim)) (c (if (listp dim) (second dim) dim)) (m (make-matrix r c))
         (items (%xs-flatten (list data))))
    (when (null items) (error "MATRIX needs some data"))
    (let ((k (length items)))
      (let ((v (coerce items 'vector)))
        (dotimes (i r) (dotimes (j c) (setf (mref m i j) (float (aref v (mod (+ (* i c) j) k))))))))
    m))

(%xs-def "matrixp" (x) "True if X is a matrix." (or (matrix-p x) (%xs-array2-p x)))
(%xs-def "transpose" (m) "The transpose of the matrix M." (matrix-transpose (%xs-as-matrix m)))
(%xs-def "inverse" (m) "The inverse of the square matrix M." (matrix-inverse (%xs-as-matrix m)))
(%xs-def "determinant" (m) "The determinant of the square matrix M." (matrix-det (%xs-as-matrix m)))
(%xs-def "column-list" (m) "A list of the columns of the matrix M, each a list."
  (let ((m (%xs-as-matrix m))) (loop for j from 0 below (matrix-cols m) collect (coerce (matrix-col m j) 'list))))
(%xs-def "row-list" (m) "A list of the rows of the matrix M, each a list."
  (let ((m (%xs-as-matrix m))) (loop for i from 0 below (matrix-rows m) collect (coerce (matrix-row m i) 'list))))

(%xs-def "diagonal" (x) "The diagonal of a matrix as a list; or, for a list or vector, the diagonal matrix with those entries."
  (if (%xs-2d-p x)
      (let ((m (%xs-as-matrix x))) (loop for i from 0 below (min (matrix-rows m) (matrix-cols m)) collect (mref m i i)))
      (diagonal-matrix (coerce (mapcar #'float (%xs-seq x)) 'vector))))

(%xs-def "matmult" (a b)
  "The matrix product of A and B.  A vector on the left is a row, on the right a column; two vectors give their inner product."
  (let ((av (and (%xs-compound-p a) (not (%xs-2d-p a)))) (bv (and (%xs-compound-p b) (not (%xs-2d-p b)))))
    (cond ((and av bv) (dot (coerce (%xs-seq a) 'vector) (coerce (%xs-seq b) 'vector)))
          (av (%xs-like a (coerce (mat-vec (matrix-transpose (%xs-as-matrix b)) (coerce (%xs-seq a) 'vector)) 'list)))
          (bv (%xs-like b (coerce (mat-vec (%xs-as-matrix a) (coerce (%xs-seq b) 'vector)) 'list)))
          (t (mat* (%xs-as-matrix a) (%xs-as-matrix b))))))

(%xs-def "solve" (a b) "The solution X of A X = B; B may be a vector or list (the answer is then too) or a matrix."
  (let ((m (%xs-as-matrix a)))
    (if (%xs-2d-p b)
        (matrix-solve m (%xs-as-matrix b))
        (%xs-like b (coerce (matrix-solve m (coerce (mapcar #'float (%xs-seq b)) 'vector)) 'list)))))

(%xs-def "inner-product" (x y) "The sum of the products of corresponding elements of X and Y."
  (let ((s 0)) (loop for a in (%xs-flatten (list x)) for b in (%xs-flatten (list y)) do (setq s (+ s (* a b)))) s))

(%xs-def "outer-product" (x y &optional (fun #'*)) "The matrix whose (i, j) element is FUN applied to the i-th element of X and the j-th of Y."
  (let* ((xs (%xs-seq x)) (ys (%xs-seq y)) (m (make-matrix (length xs) (length ys))))
    (loop for a in xs for i from 0 do (loop for b in ys for j from 0 do (setf (mref m i j) (float (funcall fun a b)))))
    m))

(%xs-def "cross-product" (x) "The matrix X'X for the matrix X (the sum of squares for a vector)."
  (if (%xs-2d-p x)
      (let ((m (%xs-as-matrix x))) (mat* (matrix-transpose m) m))
      (let ((s 0)) (dolist (v (%xs-seq x) s) (setq s (+ s (* v v)))))))

(defun %xs-bind (args columnp)
  "Bind the arguments (vectors, lists, matrices) side by side as columns, or one under another as rows."
  (let ((pieces nil) (len nil))
    (dolist (a args)
      (let ((cols (if (%xs-2d-p a)
                      (let ((m (%xs-as-matrix a)))
                        (if columnp
                            (loop for j from 0 below (matrix-cols m) collect (coerce (matrix-col m j) 'list))
                            (loop for i from 0 below (matrix-rows m) collect (coerce (matrix-row m i) 'list))))
                      (list (mapcar #'float (%xs-seq a))))))
        (dolist (c cols)
          (if len (unless (= len (length c)) (error "Arguments of different lengths cannot be bound together: ~D and ~D" len (length c))) (setq len (length c)))
          (setq pieces (append pieces (list c))))))
    (let ((m (matrix-from-columns pieces)))     ; pieces are columns
      (if columnp m (matrix-transpose m)))))

(%xs-def "bind-columns" (&rest args) "A matrix with the arguments (vectors, lists or matrices) as its columns." (%xs-bind args t))
(%xs-def "bind-rows" (&rest args) "A matrix with the arguments (vectors, lists or matrices) as its rows." (%xs-bind args nil))

(%xs-def "covariance-matrix" (&rest args) "The sample covariance matrix of the data columns in ARGS (lists, vectors or matrices)."
  (let* ((m (%xs-bind args t)) (p (matrix-cols m)) (out (make-matrix p p)))
    (dotimes (i p out)
      (dotimes (j p) (setf (mref out i j) (float (covariance (matrix-col m i) (matrix-col m j))))))))

;;; ---- variables, data files ----------------------------------------------------------------------------------------------------

(defvar *xs-variables* nil "The symbols defined with DEF, newest first.")

(defun %xs-def-variable (symbol value)
  (proclaim (list 'special symbol))
  (set symbol value)
  (pushnew symbol *xs-variables*)
  (%xs-sync-variables)
  symbol)

(defun %xs-sync-variables ()
  "Keep XLISP-STAT's *VARIABLES* equal to the list of DEF'ed variables."
  (let ((s (find-symbol "*VARIABLES*" "XLISP-STAT"))) (when s (set s (copy-list *xs-variables*)))))

(%xs-def "undef" (symbol) "Remove the variable SYMBOL defined with DEF; returns the symbol."
  (when (member symbol *xs-variables*)
    (makunbound symbol)
    (setq *xs-variables* (remove symbol *xs-variables*))
    (%xs-sync-variables))
  symbol)

(%xs-def "variables" () "The list of the variables defined with DEF." (copy-list *xs-variables*))

(defun %xs-read-tokens (path)
  "The whitespace-separated tokens of the file PATH, each read as a Lisp object (numbers become numbers), one list per line."
  (let ((lines nil))
    (with-open-file (in path)
      (loop for line = (read-line in nil nil) while line
            do (let ((toks nil) (start nil))
                 (dotimes (i (+ (length line) 1))
                   (let ((ws (or (= i (length line)) (member (char line i) '(#\Space #\Tab #\Return #\,)))))
                     (cond ((and ws start) (push (subseq line start i) toks) (setq start nil))
                           ((and (not ws) (null start)) (setq start i)))))
                 (when toks (push (mapcar (lambda (tok) (let ((*read-eval* nil)) (read-from-string tok))) (nreverse toks)) lines)))))
    (nreverse lines)))

(%xs-def "read-data-file" (file) "A list of all the items (numbers, usually) in the text file FILE, separated by blanks or commas."
  (apply #'append (%xs-read-tokens file)))

(%xs-def "read-data-columns" (file cols)
  "Read the file as a table, one row per line, and return the columns numbered COLS (counting from 0, or one number) as a list of lists; one number gives a single list."
  (let* ((rows (%xs-read-tokens file)) (one (integerp cols)) (cs (if one (list cols) (%xs-seq cols)))
         (out (mapcar (lambda (c) (mapcar (lambda (r) (nth c r)) rows)) cs)))
    (if one (car out) out)))

;;; ---- regression models ---------------------------------------------------------------------------------------------------------

(defun %xs-predictor-columns (x)
  (cond ((matrix-p x) (matrix-cols x))
        ((and (consp x) (%xs-compound-p (car x))) (length x))
        (t 1)))

(defun %xs-display-model (fit)
  (format t "~%Least Squares Estimates:~%~%")
  (loop for nm in (lm-fit-names fit) for b across (lm-fit-coefficients fit) for s across (lm-fit-std-errors fit)
        do (format t "~20A~14A (~A)~%" (if (string= nm "(Intercept)") "Constant" nm) (%fmt-num b) (%fmt-num s)))
  (format t "R Squared:           ~A~%" (%fmt-num (lm-fit-r-squared fit)))
  (format t "Sigma hat:           ~A~%" (%fmt-num (lm-fit-sigma fit)))
  (format t "Number of cases:     ~D~%" (lm-fit-n fit))
  (format t "Degrees of freedom:  ~D~%" (lm-fit-df-residual fit))
  fit)

(%xs-def "regression-model" (x y &key (intercept t) (print t) weights included predictor-names)
  "Fit the least squares regression of Y on X (a list or vector, a list of lists, or a matrix) and print the usual summary; returns the model, which (SEND MODEL :HELP) describes.  :INTERCEPT NIL leaves out the constant, :PRINT NIL the summary; :WEIGHTS and :INCLUDED are as for LM."
  (let* ((k (%xs-predictor-columns x))
         (names (or (and predictor-names (%xs-seq predictor-names)) (loop for i from 0 below k collect (format nil "Variable ~D" i))))
         (fit (lm (%xs-seq y) (if (or (matrix-p x) (and (consp x) (%xs-compound-p (car x)))) x (%xs-seq x))
                  :intercept intercept :names names :weights weights :included included)))
    (when print (%xs-display-model fit))
    fit))

(defvar *xs-lm-messages* nil "The messages an LM-FIT understands: a list of (selector function documentation).")

(defmacro %xs-defmessage (selector (fit &rest args) doc &body body)
  `(push (list ,selector (lambda (,fit ,@args) ,@body) ,doc) *xs-lm-messages*))

(defun %xs-vec->list (v) (coerce v 'list))

(%xs-defmessage :coef-estimates (m) "The coefficient estimates." (%xs-vec->list (lm-fit-coefficients m)))
(%xs-defmessage :coef-standard-errors (m) "The coefficient standard errors." (%xs-vec->list (lm-fit-std-errors m)))
(%xs-defmessage :residuals (m) "The residuals (observed minus fitted)." (%xs-vec->list (lm-fit-residuals m)))
(%xs-defmessage :raw-residuals (m) "The residuals (observed minus fitted)." (%xs-vec->list (lm-fit-residuals m)))
(%xs-defmessage :fit-values (m) "The fitted values." (%xs-vec->list (lm-fit-fitted m)))
(%xs-defmessage :leverages (m) "The leverage of each case." (%xs-vec->list (lm-leverages m)))
(%xs-defmessage :cooks-distances (m) "Cook's distance of each case." (%xs-vec->list (lm-cooks-distances m)))
(%xs-defmessage :studentized-residuals (m) "The internally studentized residuals." (%xs-vec->list (lm-studentized-residuals m)))
(%xs-defmessage :externally-studentized-residuals (m) "The externally studentized residuals." (%xs-vec->list (lm-externally-studentized-residuals m)))
(%xs-defmessage :r-squared (m) "R squared." (lm-fit-r-squared m))
(%xs-defmessage :sigma-hat (m) "The estimated error standard deviation." (lm-fit-sigma m))
(%xs-defmessage :df (m) "The residual degrees of freedom." (lm-fit-df-residual m))
(%xs-defmessage :num-cases (m) "The number of cases." (lm-fit-n-total m))
(%xs-defmessage :num-included (m) "The number of cases in the fit." (lm-fit-n m))
(%xs-defmessage :num-coefs (m) "The number of coefficients." (length (lm-fit-coefficients m)))
(%xs-defmessage :intercept (m) "True if the model has a constant term." (lm-fit-intercept m))
(%xs-defmessage :predictor-names (m) "The names of the predictors."
  (if (lm-fit-intercept m) (cdr (lm-fit-names m)) (lm-fit-names m)))
(%xs-defmessage :x-matrix (m) "The design matrix." (lm-fit-design m))
(%xs-defmessage :xtxinv (m) "The inverse of X'WX." (lm-fit-xtxinv m))
(%xs-defmessage :sum-of-squares (m) "The residual sum of squares." (* (lm-fit-sigma-squared m) (lm-fit-df-residual m)))
(%xs-defmessage :display (m) "Print the summary." (%xs-display-model m) nil)
(%xs-defmessage :weights (m &optional (new nil new-p)) "The case weights; with an argument, refit with new ones."
  (if new-p (%xs-lm-update m (lm-refit m :weights new)) (%xs-vec->list (lm-fit-weights m))))
(%xs-defmessage :included (m &optional (new nil new-p)) "The indices of the cases in the fit; with an argument, refit with those cases."
  (if new-p
      (%xs-lm-update m (lm-refit m :included new))
      (loop for i from 0 below (lm-fit-n-total m) when (aref (lm-fit-included m) i) collect i)))
(%xs-defmessage :plot-residuals (m &optional x-values) "Plot the residuals against X-VALUES (default the fitted values)."
  (show-plot (plot-scatter (or (and x-values (%xs-seq x-values)) (%xs-vec->list (lm-fit-fitted m))) (%xs-vec->list (lm-fit-residuals m))
                           :title "Residuals" :xlabel (if x-values "x" "fitted") :ylabel "residual")
             :title "Residuals"))

(defun %xs-lm-update (old new)
  "Overwrite the model OLD with the fit NEW (a refit) in place, so that variables holding it see the change."
  (setf (lm-fit-names old) (lm-fit-names new) (lm-fit-coefficients old) (lm-fit-coefficients new) (lm-fit-std-errors old) (lm-fit-std-errors new)
        (lm-fit-t-values old) (lm-fit-t-values new) (lm-fit-p-values old) (lm-fit-p-values new) (lm-fit-residuals old) (lm-fit-residuals new)
        (lm-fit-fitted old) (lm-fit-fitted new) (lm-fit-r-squared old) (lm-fit-r-squared new) (lm-fit-adj-r-squared old) (lm-fit-adj-r-squared new)
        (lm-fit-sigma old) (lm-fit-sigma new) (lm-fit-df-residual old) (lm-fit-df-residual new) (lm-fit-df-model old) (lm-fit-df-model new)
        (lm-fit-f-statistic old) (lm-fit-f-statistic new) (lm-fit-f-p-value old) (lm-fit-f-p-value new) (lm-fit-n old) (lm-fit-n new)
        (lm-fit-design old) (lm-fit-design new) (lm-fit-response old) (lm-fit-response new) (lm-fit-intercept old) (lm-fit-intercept new)
        (lm-fit-weights old) (lm-fit-weights new) (lm-fit-included old) (lm-fit-included new) (lm-fit-xtxinv old) (lm-fit-xtxinv new)
        (lm-fit-n-total old) (lm-fit-n-total new))
  nil)

(%xs-def "send" (object selector &rest args)
  "Send the message SELECTOR (a keyword such as :COEF-ESTIMATES) to a regression model made by REGRESSION-MODEL or LM, with ARGS; (SEND MODEL :HELP) lists the messages."
  (unless (lm-fit-p object) (error "SEND: only regression models understand messages here, not ~S" object))
  (if (eq selector :help)
      (progn (dolist (m (reverse *xs-lm-messages*)) (format t "~S  ~A~%" (first m) (third m))) nil)
      (let ((m (assoc selector *xs-lm-messages*)))
        (unless m (error "No message ~S for a regression model (try :help)" selector))
        (apply (second m) object args))))

;;; ---- static plots -------------------------------------------------------------------------------------------------------------------

(%xs-def "plot-points" (x y &key (title "Scatter Plot") variable-labels)
  "A scatter plot of Y against X (drawn once; the interactive plots of XLISP-STAT are not available)."
  (show-plot (plot-scatter (%xs-seq x) (%xs-seq y) :title title :xlabel (first variable-labels) :ylabel (second variable-labels)) :title title))
(%xs-def "plot-lines" (x y &key (title "Line Plot") variable-labels)
  "A line plot of Y against X."
  (show-plot (plot-line (%xs-seq x) (%xs-seq y) :title title :xlabel (first variable-labels) :ylabel (second variable-labels)) :title title))
(%xs-def "histogram" (data &key (title "Histogram")) "A histogram of DATA."
  (show-plot (plot-histogram (%xs-flatten (list data)) :title title) :title title))
(%xs-def "boxplot" (data &key (title "Box Plot")) "A box plot of DATA."
  (show-plot (plot-boxplot (list (%xs-flatten (list data))) :title title :p-value nil) :title title))
(%xs-def "quantile-plot" (data &key (quantile-function #'qnorm) (title "Quantile Plot"))
  "A quantile plot of DATA: the sorted data against the quantiles of QUANTILE-FUNCTION (default the normal) at (i - 0.5)/n."
  (let* ((sorted (sort (copy-list (%xs-flatten (list data))) #'<)) (n (length sorted)))
    (show-plot (plot-scatter (loop for i from 1 to n collect (funcall quantile-function (/ (- i 0.5) n))) sorted :title title) :title title)))
(%xs-def "plot-function" (f xmin xmax &optional (num-points 50)) "A plot of the function F from XMIN to XMAX."
  (show-plot (plot-function f xmin xmax :points num-points) :title "Function Plot"))

;;; ---- the package -------------------------------------------------------------------------------------------------------------------------

(defun %xs-install ()
  "Make the package XLISP-STAT from *XS-EXPORTS*: it uses COMMON-LISP and shadows each function it redefines."
  (let ((pkg (or (find-package "XLISP-STAT") (make-package "XLISP-STAT" :use (list (find-package "COMMON-LISP")) :nicknames '("XLS")))))
    (dolist (e (reverse *xs-exports*))
      (let ((name (string-upcase (first e))))
        (shadow name pkg)
        (let ((s (intern name pkg)))
          (setf (symbol-function s) (symbol-function (second e)))
          (export s pkg)
          (ignore-errors (setf (documentation s 'function) (third e))))))
    ;; the macros
    (let ((def (progn (shadow "DEF" pkg) (intern "DEF" pkg))))
      (eval `(defmacro ,def (var form) "Set the global variable VAR to the value of FORM, remember it in (VARIABLES) and return VAR."
               (list '%xs-def-variable (list 'quote var) form)))
      (export def pkg))
    (let ((s (intern "*VARIABLES*" pkg)))
      (eval `(defvar ,s nil "The variables defined with DEF; see also (VARIABLES)."))
      (export s pkg))
    ;; everything of ours that XLISP-STAT also has under the same name is already visible through COMMON-LISP; export it for xls:name
    (dolist (n '("NEWTONMAX" "NELMEADMAX" "NUMGRAD" "NUMHESS" "IDENTITY-MATRIX" "MEAN" "MEDIAN" "LM"))
      (multiple-value-bind (s status) (find-symbol n pkg) (when status (export s pkg))))
    pkg))

(%xs-install)

(defun enter-xlisp-stat ()
  "Make XLISP-STAT the current package (the XLISP-STAT context of the listener)."
  (let ((p (find-package "XLISP-STAT"))) (when p (setq *package* p)) p))

(define-command (set-lisp-context-xlisp-stat :documentation "Use the XLISP-STAT package: arithmetic on lists and vectors, DEF, and XLISP-STAT's data and distribution functions") ()
  (enter-xlisp-stat)
  (format t "XLISP-STAT context: package ~A~%" (package-name *package*)))
