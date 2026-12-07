;;;; 84-series.lisp -- truncated power series with rational exponents: SERIES, SERIES-NORMAL, SERIES-COEFFICIENT, RESIDUE
;;;; (design: docs/design/symbolic.md, S3).
;;;;
;;;; A PSERIES is an ascending alist of (exponent . coefficient) terms plus an ORDER: every term of exponent below ORDER is
;;;; present, and nothing is known at or above it (:INF means the series is exact).  Exponents are rationals, so Laurent and
;;;; Puiseux series (1/x, sqrt(x)) are ordinary values.  Logarithmic and essential singularities are errors, not series.

(in-package :cl)

(defstruct pseries terms order)

(defvar *ps-trunc* 8 "Absolute exponent bound at which expansions of exact series are cut off.")

(defun %ps (terms order) (make-pseries :terms terms :order order))
(defun %ord< (a b) (cond ((eq a :inf) nil) ((eq b :inf) t) (t (< a b))))
(defun %ord-min (a b) (if (%ord< a b) a b))
(defun %ord+ (a b) (if (or (eq a :inf) (eq b :inf)) :inf (+ a b)))

;;; coefficients: numbers where possible, simplified expressions otherwise
(defun %sc+ (a b) (if (and (numberp a) (numberp b)) (+ a b) (simplify (list '+ a b))))
(defun %sc* (a b) (if (and (numberp a) (numberp b)) (* a b) (simplify (list '* a b))))
(defun %sc-inv (a) (if (numberp a) (/ 1 a) (simplify (list 'expt a -1))))
(defun %sc-zero-p (a)
  (if (numberp a)
      (zerop a)
      (let ((s (simplify a)))
        (or (and (numberp s) (zerop s))
            (let ((x (simplify (expand s)))) (and (numberp x) (zerop x)))))))
(defun %sc-expt (c ex)
  (cond ((eql c 1) 1)
        ((and (rationalp c) (integerp ex)) (expt c ex))
        (t (simplify (list 'expt c ex)))))

(defun %ps-val (p) (if (pseries-terms p) (car (first (pseries-terms p))) (pseries-order p)))
(defun %ps-const (c) (%ps (if (%sc-zero-p c) nil (list (cons 0 c))) :inf))
(defun %ps-one () (%ps (list (cons 0 1)) :inf))
(defun %ps-var () (%ps (list (cons 1 1)) :inf))
(defun %ps-cut (p bound)
  (%ps (remove-if-not (lambda (tm) (%ord< (car tm) bound)) (pseries-terms p)) (%ord-min (pseries-order p) bound)))
(defun %ps-shift (p s)
  (%ps (mapcar (lambda (tm) (cons (+ (car tm) s) (cdr tm))) (pseries-terms p)) (%ord+ (pseries-order p) s)))
(defun %ps-scale (p c)
  (if (%sc-zero-p c)
      (%ps nil (pseries-order p))
      (%ps (remove-if (lambda (tm) (%sc-zero-p (cdr tm))) (mapcar (lambda (tm) (cons (car tm) (%sc* (cdr tm) c))) (pseries-terms p)))
           (pseries-order p))))

(defun %ps-merge (ta tb)
  (let ((out nil))
    (loop while (and ta tb)
          do (let ((ea (caar ta)) (eb (caar tb)))
               (cond ((= ea eb)
                      (let ((c (%sc+ (cdar ta) (cdar tb)))) (unless (%sc-zero-p c) (push (cons ea c) out)))
                      (setq ta (cdr ta) tb (cdr tb)))
                     ((< ea eb) (push (car ta) out) (setq ta (cdr ta)))
                     (t (push (car tb) out) (setq tb (cdr tb))))))
    (append (nreverse out) (or ta tb))))

(defun %ps-add (a b)
  (let ((order (%ord-min (pseries-order a) (pseries-order b))))
    (%ps-cut (%ps (%ps-merge (pseries-terms a) (pseries-terms b)) order) order)))

(defun %ps-mul (a b)
  (let* ((va (%ps-val a)) (vb (%ps-val b))
         (order (%ord-min (%ord+ (pseries-order a) vb) (%ord+ (pseries-order b) va)))
         (acc nil))
    (dolist (ta (pseries-terms a))
      (dolist (tb (pseries-terms b))
        (let ((e (+ (car ta) (car tb))))
          (when (%ord< e order)
            (let ((c (%sc* (cdr ta) (cdr tb))) (cell (assoc e acc :test #'=)))
              (if cell (setf (cdr cell) (%sc+ (cdr cell) c)) (push (cons e c) acc)))))))
    (%ps (sort (remove-if (lambda (tm) (%sc-zero-p (cdr tm))) acc) (lambda (x y) (< (car x) (car y)))) order)))

(defun %ps-compose (coef h bound)
  "sum over k of (COEF k) * H^k, keeping the terms of exponent below BOUND; H must vanish at 0.  COEF returns NIL or a coefficient."
  (let ((acc (%ps-cut (%ps-const (or (funcall coef 0) 0)) bound)) (pw (%ps-one)) (k 0))
    (when (and (pseries-terms h) (<= (caar (pseries-terms h)) 0)) (error "Cannot expand: the argument does not vanish at the expansion point"))
    (loop
      (setq k (+ k 1))
      (when (> k 400) (error "Series expansion did not terminate"))
      (setq pw (%ps-cut (%ps-mul pw h) bound))
      (when (null (pseries-terms pw)) (return))
      (let ((ck (funcall coef k))) (when (and ck (not (%sc-zero-p ck))) (setq acc (%ps-add acc (%ps-scale pw ck))))))
    (if (and (null (pseries-terms h)) (eq (pseries-order h) :inf))
        (%ps (pseries-terms acc) :inf)                                   ; H is exactly zero: the result is exact
        (%ps (pseries-terms acc) (%ord-min (pseries-order acc) bound)))))

(defun %ps-split (a)
  "A = c t^v (1 + u): returns (values v c u relative-order)."
  (let ((terms (pseries-terms a)))
    (when (null terms) (error "Cannot expand: the leading term is not known (the series is zero to the order computed)"))
    (let* ((v (caar terms)) (c (cdar terms)) (ci (%sc-inv c))
           (u (%ps (mapcar (lambda (tm) (cons (- (car tm) v) (%sc* (cdr tm) ci))) (cdr terms))
                   (if (eq (pseries-order a) :inf) :inf (- (pseries-order a) v)))))
      (values v c u (pseries-order u)))))

(defun %ps-binomial-coef (ex)
  "A function k -> the generalised binomial coefficient C(EX, k), computed in sequence."
  (let ((prev 1) (last-k 0))
    (lambda (k)
      (loop while (< last-k k)
            do (setq last-k (+ last-k 1)
                     prev (if (numberp ex)
                              (* prev (/ (- ex (- last-k 1)) last-k))
                              (simplify (list '* prev (list '- ex (- last-k 1)) (/ 1 last-k))))))
      prev)))

(defun %ps-expt (a ex)
  "A raised to the power EX, a number or an expression free of the variable."
  (multiple-value-bind (v c u rr) (%ps-split a)
    (let* ((ve (cond ((numberp ex) (* v ex)) ((zerop v) 0) (t (error "Cannot expand a series raised to a symbolic power"))))
           (bound (%ord-min rr (- *ps-trunc* ve)))
           (geo (%ps-compose (%ps-binomial-coef ex) u bound)))
      (%ps-shift (%ps-scale geo (%sc-expt c ex)) ve))))

(defun %ps-inv (a) (%ps-expt a -1))

(defun %ps-pow-int (a n)
  (cond ((= n 0) (%ps-one))
        ((< n 0) (%ps-pow-int (%ps-inv a) (- n)))
        (t (let ((r nil) (b a))
             (loop while (> n 0)
                   do (when (oddp n) (setq r (if r (%ps-mul r b) b)))
                      (setq n (floor n 2))
                      (when (> n 0) (setq b (%ps-mul b b))))
             r))))

(defun %ps-has-bad-power (e)
  "True if the expression E contains a negative power of zero."
  (and (consp e)
       (or (and (eq (car e) 'expt) (eql (cadr e) 0) (realp (caddr e)) (< (caddr e) 0))
           (some #'%ps-has-bad-power (cdr e)))))

(defun %ps-taylor-coef (fname c0)
  "A function k -> the k-th Taylor coefficient of the function FNAME at C0, from repeated differentiation."
  (let ((d (list fname '%ps-z)) (done 0) (fact 1))
    (lambda (k)
      (loop while (< done k) do (setq d (differentiate d '%ps-z) done (+ done 1) fact (* fact done)))
      (let ((v (substitute-expr d '%ps-z c0)))
        (when (%ps-has-bad-power v) (error "Cannot expand: the function is not analytic at the expansion point"))
        (%sc* v (/ 1 fact))))))

(defun %ps-apply (fname g)
  "The function FNAME (exp sin cos sinh cosh log atan asin acos tanh) of the series G."
  (when (and (pseries-terms g) (< (caar (pseries-terms g)) 0))
    (error "Cannot expand ~A of an expression that diverges at the expansion point" fname))
  (let* ((c0 (let ((tm (assoc 0 (pseries-terms g) :test #'=))) (if tm (cdr tm) 0)))
         (h (%ps (remove-if (lambda (tm) (= (car tm) 0)) (pseries-terms g)) (pseries-order g)))
         (bound (%ord-min (pseries-order h) *ps-trunc*)))
    (flet ((alt (a b c d) (lambda (k) (%sc* (case (mod k 4) (0 a) (1 b) (2 c) (t d)) (/ 1 (%expr-factorial k))))))
      (case fname
        (exp (let ((e0 (if (%sc-zero-p c0) 1 (simplify (list 'exp c0)))))
               (%ps-compose (lambda (k) (%sc* e0 (/ 1 (%expr-factorial k)))) h bound)))
        (sin (let ((s (simplify (list 'sin c0))) (c (simplify (list 'cos c0))))
               (%ps-compose (alt s c (%sc* -1 s) (%sc* -1 c)) h bound)))
        (cos (let ((s (simplify (list 'sin c0))) (c (simplify (list 'cos c0))))
               (%ps-compose (alt c (%sc* -1 s) (%sc* -1 c) s) h bound)))
        (sinh (let ((s (simplify (list 'sinh c0))) (c (simplify (list 'cosh c0))))
                (%ps-compose (alt s c s c) h bound)))
        (cosh (let ((s (simplify (list 'sinh c0))) (c (simplify (list 'cosh c0))))
                (%ps-compose (alt c s c s) h bound)))
        (log (when (%sc-zero-p c0) (error "Cannot expand: logarithmic singularity at the expansion point"))
             (let ((ci (%sc-inv c0)) (l0 (simplify (list 'log c0))))
               (%ps-compose (lambda (k) (if (= k 0) l0 (%sc* (if (oddp k) 1 -1) (%sc* (/ 1 k) (%sc-expt ci k))))) h bound)))
        (lambert-w (if (%sc-zero-p c0)
                       (%ps-compose (lambda (k) (if (= k 0) 0 (/ (expt (- k) (- k 1)) (%expr-factorial k)))) h bound)
                       (%ps-compose (%ps-taylor-coef fname c0) h bound)))
        (t (%ps-compose (%ps-taylor-coef fname c0) h bound))))))

(defun %expr->ps (e var)
  "The series in VAR (about 0) of the simplified expression E."
  (cond ((%free-of e var) (%ps-const e))
        ((eq e var) (%ps-var))
        (t (case (car e)
             (+ (reduce #'%ps-add (mapcar (lambda (x) (%expr->ps x var)) (cdr e))))
             (* (reduce #'%ps-mul (mapcar (lambda (x) (%expr->ps x var)) (cdr e))))
             (- (if (cddr e)
                    (%ps-add (%expr->ps (cadr e) var) (%ps-scale (reduce #'%ps-add (mapcar (lambda (x) (%expr->ps x var)) (cddr e))) -1))
                    (%ps-scale (%expr->ps (cadr e) var) -1)))
             (/ (let ((n (%expr->ps (cadr e) var)))
                  (if (cddr e) (%ps-mul n (%ps-inv (reduce #'%ps-mul (mapcar (lambda (x) (%expr->ps x var)) (cddr e))))) (%ps-inv n))))
             (expt (let ((b (cadr e)) (ex (caddr e)))
                     (cond ((not (%free-of ex var)) (%ps-apply 'exp (%ps-mul (%expr->ps ex var) (%ps-apply-log (%expr->ps b var)))))
                           ((integerp ex) (%ps-pow-int (%expr->ps b var) ex))
                           (t (%ps-expt (%expr->ps b var) ex)))))
             (sqrt (%ps-expt (%expr->ps (cadr e) var) 1/2))
             ((exp sin cos sinh cosh log atan asin acos tanh erf erfc loggamma digamma gamma lambert-w) (%ps-apply (car e) (%expr->ps (cadr e) var)))
             (tan (let ((g (%expr->ps (cadr e) var))) (%ps-mul (%ps-apply 'sin g) (%ps-inv (%ps-apply 'cos g)))))
             (t (error "Cannot expand ~S in a series" e))))))

(defun %ps-apply-log (g) (%ps-apply 'log g))

(defun %series-ps (e var n-excl)
  "A pseries for the simplified E about VAR = 0 with every term of exponent below N-EXCL, trying larger working orders if cancellation
loses precision (or hides the leading term); the first error is reported if no working order succeeds."
  (let ((first-error nil))
    (dolist (extra '(3 6 12 24 48) (if first-error (error "~A" first-error) (error "Could not compute the series to the requested order")))
      (let ((p (handler-case (let ((*ps-trunc* (+ n-excl extra))) (%expr->ps e var))
                 (error (c) (unless first-error (setq first-error (princ-to-string c))) nil))))
        (when (and p (not (%ord< (pseries-order p) n-excl))) (return p))))))

(defun %series-shift (expr var point)
  "EXPR with VAR replaced so that expansion about VAR = 0 is expansion about POINT (a number, expression, or INFINITY)."
  (let ((e (simplify expr)))
    (cond ((eq point 'infinity) (substitute-expr e var (list 'expt var -1)))
          ((eql point 0) e)
          (t (substitute-expr e var (list '+ point var))))))

(defun %ps->series-data (p var point n-excl)
  (let* ((terms (remove-if-not (lambda (tm) (< (car tm) n-excl)) (pseries-terms p)))
         (exact (and (eq (pseries-order p) :inf) (every (lambda (tm) (< (car tm) n-excl)) (pseries-terms p)))))
    (if exact
        (list :exact terms)
        (let* ((den (reduce #'lcm (cons (denominator n-excl) (mapcar (lambda (tm) (denominator (car tm))) terms))))
               (nmax (* n-excl den))
               (nmin (if terms (* (caar terms) den) nmax))
               (coefs (loop for k from nmin below nmax
                            collect (let ((tm (assoc (/ k den) terms :test #'=))) (if tm (cdr tm) 0)))))
          (list :data (list 'series-data var point coefs nmin nmax den))))))

(defun %series-terms->expr (terms var point)
  (simplify (cons '+ (mapcar (lambda (tm)
                               (list '* (cdr tm)
                                     (let ((base (cond ((eq point 'infinity) var) ((eql point 0) var) (t (list '- var point))))
                                           (e (if (eq point 'infinity) (- (car tm)) (car tm))))
                                       (list 'expt base e))))
                             terms))))

(defun series-normal (sd)
  "The polynomial (or Laurent, Puiseux) expression of the series data SD with its order term dropped; any other expression is returned as it is."
  (if (and (consp sd) (eq (car sd) 'series-data))
      (destructuring-bind (var point coefs nmin nmax den) (cdr sd)
        (declare (ignore nmax))
        (let ((terms nil) (k nmin))
          (dolist (c coefs) (unless (%sc-zero-p c) (push (cons (/ k den) c) terms)) (setq k (+ k 1)))
          (%series-terms->expr (nreverse terms) var point)))
      sd))

(defun series-coefficient (sd n)
  "The coefficient of the power N of (x - x0) in the series data SD (0 for a missing term; an error beyond its order)."
  (if (and (consp sd) (eq (car sd) 'series-data))
      (destructuring-bind (var point coefs nmin nmax den) (cdr sd)
        (declare (ignore var point))
        (let ((k (* n den)))
          (cond ((>= k nmax) (error "The power ~S is beyond the order of the series" n))
                ((or (not (integerp k)) (< k nmin)) 0)
                (t (nth (- k nmin) coefs)))))
      (error "Not series data: ~S" sd)))

(defun series (expr var point order)
  "The series of EXPR about VAR = POINT through the power ORDER of (VAR - POINT), as (series-data var point coefficients nmin nmax den)
in the manner of Mathematica's SeriesData: the terms are coefficient_k * (VAR - POINT)^((nmin + k)/den) up to an error of order nmax/den.
POINT may be INFINITY (a series in 1/VAR).  An exact polynomial or Laurent expression is returned as an ordinary expression.  Logarithmic and essential singularities are errors."
  (let* ((n-excl (+ order 1))
         (p (%series-ps (%series-shift expr var point) var n-excl))
         (r (%ps->series-data p var point n-excl)))
    (if (eq (car r) :exact)
        (%series-terms->expr (second r) var point)
        (second r))))

(defun residue (expr var point)
  "The residue of EXPR at VAR = POINT: the coefficient of (VAR - POINT)^-1 in its Laurent series."
  (when (eq point 'infinity) (error "RESIDUE at infinity is not supported"))
  (let* ((p (%series-ps (%series-shift expr var point) var 0))
         (tm (assoc -1 (pseries-terms p) :test #'=)))
    (if tm (cdr tm) 0)))
