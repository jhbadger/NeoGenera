;;;; 93-probability.lisp -- symbolic probability: densities, distribution functions, moments, generating functions, expectations (design: docs/design/symbolic.md, S6).
;;;;
;;;; A distribution is a list: (normal mu sigma) (uniform a b) (exponential rate) (gamma shape scale) (chi-square k) (cauchy x0 gamma)
;;;; (poisson rate) (binomial n p) (bernoulli p) (geometric p), the geometric counting trials from 1.  Parameters may be numbers or symbols
;;;; (assumed to take admissible values).  Moments come from the series of the moment generating function; an expectation of a polynomial times an
;;;; exponential is read from it, anything else is integrated or summed against the density.

(in-package :cl)

(defun %dist-spec (d)
  "A plist describing the distribution D: :kind :continuous or :discrete, :support (lo hi), :pdf :cdf :mgf (functions of one expression), :mean :variance."
  (let ((name (car d)) (p (cdr d)))
    (flet ((s (e) (simplify e)))
      (ecase name
        (normal (destructuring-bind (mu sg) p
                  (list :kind :continuous :support '((- infinity) infinity)
                        :pdf (lambda (x) (s (list '* (list 'exp (list '* -1 (list 'expt (list '- x mu) 2) (list 'expt (list '* 2 (list 'expt sg 2)) -1)))
                                                  (list 'expt (list '* sg (list 'sqrt (list '* 2 'pi))) -1))))
                        :cdf (lambda (x) (s (list '* 1/2 (list '+ 1 (list 'erf (list '/ (list '- x mu) (list '* sg (list 'sqrt 2))))))))
                        :mgf (lambda (tt) (s (list 'exp (list '+ (list '* mu tt) (list '* 1/2 (list 'expt sg 2) (list 'expt tt 2))))))
                        :mean mu :variance (s (list 'expt sg 2)))))
        (uniform (destructuring-bind (a b) p
                   (list :kind :continuous :support (list a b)
                         :pdf (lambda (x) (declare (ignore x)) (s (list 'expt (list '- b a) -1)))
                         :cdf (lambda (x) (s (list '/ (list '- x a) (list '- b a))))
                         :mgf (lambda (tt) (s (list '/ (list '- (list 'exp (list '* b tt)) (list 'exp (list '* a tt))) (list '* (list '- b a) tt))))
                         :mean (s (list '/ (list '+ a b) 2)) :variance (s (list '/ (list 'expt (list '- b a) 2) 12)))))
        (exponential (destructuring-bind (r) p
                       (list :kind :continuous :support (list 0 'infinity)
                             :pdf (lambda (x) (s (list '* r (list 'exp (list '* -1 r x)))))
                             :cdf (lambda (x) (s (list '- 1 (list 'exp (list '* -1 r x)))))
                             :mgf (lambda (tt) (s (list '/ r (list '- r tt))))
                             :mean (s (list 'expt r -1)) :variance (s (list 'expt r -2)))))
        (gamma (destructuring-bind (k th) p
                 (list :kind :continuous :support (list 0 'infinity)
                       :pdf (lambda (x) (s (list '/ (list '* (list 'expt x (list '- k 1)) (list 'exp (list '* -1 x (list 'expt th -1))))
                                                 (list '* (list 'gamma k) (list 'expt th k)))))
                       :cdf (lambda (x) (s (list 'gamma-p k (list '/ x th))))
                       :mgf (lambda (tt) (s (list 'expt (list '- 1 (list '* th tt)) (list '- k))))
                       :mean (s (list '* k th)) :variance (s (list '* k (list 'expt th 2))))))
        (chi-square (destructuring-bind (k) p (%dist-spec (list 'gamma (s (list '/ k 2)) 2))))
        (beta-distribution
         (destructuring-bind (a b) p
           (list :kind :continuous :support (list 0 1)
                 :pdf (lambda (x) (s (list '/ (list '* (list 'expt x (list '- a 1)) (list 'expt (list '- 1 x) (list '- b 1))) (list 'beta a b))))
                 :cdf (lambda (x) (s (list 'beta-inc a b x)))
                 :mgf nil
                 :moment (lambda (k) (s (cons '* (loop for r from 0 below k collect (list '/ (list '+ a r) (list '+ a b r))))))
                 :mean (s (list '/ a (list '+ a b)))
                 :variance (s (list '/ (list '* a b) (list '* (list 'expt (list '+ a b) 2) (list '+ a b 1)))))))
        (cauchy (destructuring-bind (x0 g) p
                  (list :kind :continuous :support '((- infinity) infinity)
                        :pdf (lambda (x) (s (list '/ g (list '* 'pi (list '+ (list 'expt g 2) (list 'expt (list '- x x0) 2))))))
                        :cdf (lambda (x) (s (list '+ 1/2 (list '/ (list 'atan (list '/ (list '- x x0) g)) 'pi))))
                        :mgf nil :mean nil :variance nil
                        :cf (lambda (tt) (s (list 'exp (list '- (list '* 'i x0 tt) (list '* g (list 'abs tt)))))))))
        (poisson (destructuring-bind (r) p
                   (list :kind :discrete :support (list 0 'infinity)
                         :pdf (lambda (x) (s (list '/ (list '* (list 'exp (list '- r)) (list 'expt r x)) (list 'factorial x))))
                         :cdf (lambda (x) (if (integerp x)
                                              (if (< x 0) 0 (s (list '* (list 'exp (list '- r)) (cons '+ (loop for j from 0 to x collect (list '/ (list 'expt r j) (%expr-factorial j)))))))
                                              (error "The Poisson distribution function needs an integer argument")))
                         :mgf (lambda (tt) (s (list 'exp (list '* r (list '- (list 'exp tt) 1)))))
                         :mean r :variance r)))
        (binomial (destructuring-bind (n pp) p
                    (list :kind :discrete :support (list 0 n)
                          :pdf (lambda (x) (s (list '* (list '/ (list 'factorial n) (list '* (list 'factorial x) (list 'factorial (list '- n x))))
                                                    (list 'expt pp x) (list 'expt (list '- 1 pp) (list '- n x)))))
                          :cdf (lambda (x) (if (and (integerp x) (integerp n))
                                               (cond ((< x 0) 0) ((>= x n) 1)
                                                     (t (s (cons '+ (loop for j from 0 to x collect (list '* (/ (%expr-factorial n) (* (%expr-factorial j) (%expr-factorial (- n j))))
                                                                                                         (list 'expt pp j) (list 'expt (list '- 1 pp) (- n j))))))))
                                               (error "The binomial distribution function needs integer n and an integer argument")))
                          :mgf (lambda (tt) (s (list 'expt (list '+ (list '- 1 pp) (list '* pp (list 'exp tt))) n)))
                          :mean (s (list '* n pp)) :variance (s (list '* n pp (list '- 1 pp))))))
        (bernoulli (destructuring-bind (pp) p
                     (list :kind :discrete :support (list 0 1)
                           :pdf (lambda (x) (s (list '* (list 'expt pp x) (list 'expt (list '- 1 pp) (list '- 1 x)))))
                           :cdf (lambda (x) (if (numberp x) (cond ((< x 0) 0) ((< x 1) (s (list '- 1 pp))) (t 1)) (error "The Bernoulli distribution function needs a number")))
                           :mgf (lambda (tt) (s (list '+ (list '- 1 pp) (list '* pp (list 'exp tt)))))
                           :mean pp :variance (s (list '* pp (list '- 1 pp))))))
        (geometric (destructuring-bind (pp) p
                     (list :kind :discrete :support (list 1 'infinity)
                           :pdf (lambda (x) (s (list '* pp (list 'expt (list '- 1 pp) (list '- x 1)))))
                           :cdf (lambda (x) (if (and (numberp x) (< x 1)) 0 (s (list '- 1 (list 'expt (list '- 1 pp) x)))))
                           :mgf (lambda (tt) (s (list '/ (list '* pp (list 'exp tt)) (list '- 1 (list '* (list '- 1 pp) (list 'exp tt))))))
                           :mean (s (list 'expt pp -1)) :variance (s (list '/ (list '- 1 pp) (list 'expt pp 2))))))))))

(defun %dist-get (d key)
  (let ((v (getf (%dist-spec d) key)))
    (or v (error "~A is not available for the ~A distribution" key (car d)))))

(defun distribution-pdf (d x)
  "The density (or probability mass function, for a discrete distribution) of the distribution D at X, an expression."
  (funcall (%dist-get d :pdf) x))

(defun distribution-cdf (d x)
  "The distribution function P(X <= X0) of D at X. Where X is a number outside the support the answer is 0 or 1; inside it the formula is for the support."
  (let* ((spec (%dist-spec d)) (f (or (getf spec :cdf) (error "The distribution function is not available for ~S" d)))
         (lo (first (getf spec :support))) (hi (second (getf spec :support))) (xs (simplify x)))
    (cond ((and (realp xs) (realp lo) (< xs lo) (eq (getf spec :kind) :continuous)) 0)
          ((and (realp xs) (realp hi) (>= xs hi) (eq (getf spec :kind) :continuous)) 1)
          (t (funcall f xs)))))

(defun distribution-mean (d) "The mean of the distribution D (an error where it does not exist)." (%dist-get d :mean))
(defun distribution-variance (d) "The variance of the distribution D (an error where it does not exist)." (%dist-get d :variance))

(defun moment-generating-function (d tt)
  "E[exp(T X)] for the distribution D, as an expression in T."
  (funcall (%dist-get d :mgf) tt))

(defun characteristic-function (d tt)
  "E[exp(i T X)] for the distribution D, with i the imaginary unit (the symbol I)."
  (let ((spec (%dist-spec d)))
    (cond ((getf spec :cf) (funcall (getf spec :cf) tt))
          ((getf spec :mgf) (simplify (funcall (getf spec :mgf) (list '* 'i tt))))
          (t (error "The characteristic function is not available for ~S" d)))))

(defun %tidy (e) (let ((r (handler-case (full-simplify e) (error () (simplify e))))) r))

(defun distribution-moment (d k)
  "E[X^K] for the distribution D, from the series of its moment generating function."
  (when (zerop k) (return-from distribution-moment 1))
  (let ((mf (getf (%dist-spec d) :moment))) (when mf (return-from distribution-moment (%tidy (funcall mf k)))))
  (let* ((tt (make-symbol "T")) (mgf (funcall (%dist-get d :mgf) tt))
         (sd (series mgf tt 0 k)))
    (%tidy (list '* (%expr-factorial k) (if (and (consp sd) (eq (car sd) 'series-data)) (series-coefficient sd k)
                                              (poly-coefficient sd tt k))))))

(defun %expect-term (term x d)
  (multiple-value-bind (c n a kind b) (%decompose-term term x nil)
    (declare (ignore b))
    (cond ((and c (null kind))
           (if (eql a 0)
               (list '* c (distribution-moment d n))
               (let* ((tt (make-symbol "T")) (m (funcall (%dist-get d :mgf) tt)))
                 (dotimes (i n) (setq m (differentiate m tt)))
                 (list '* c (simplify (substitute-expr m tt a))))))
          (t nil))))

(defun expectation (f x d)
  "The expected value of the expression F in the random variable X distributed as D. Polynomials times exp(a X) come from the moment generating function; other F
are integrated (continuous) or summed (discrete) against the density, which succeeds only where INTEGRATE or SYMBOLIC-SUM does."
  (let* ((spec (%dist-spec d)) (lo (first (getf spec :support))) (hi (second (getf spec :support)))
         (parts (mapcar (lambda (term)
                          (or (%expect-term term x d)
                              (if (eq (getf spec :kind) :continuous)
                                  (definite-integral (simplify (list '* term (distribution-pdf d x))) x lo hi)
                                  (symbolic-sum (simplify (list '* term (distribution-pdf d x))) x lo hi))))
                        (%terms-of f))))
    (if parts (%tidy (cons '+ parts)) 0)))

(defun probability (condition x d)
  "P(CONDITION) for X distributed as D. CONDITION is (< x a), (<= x a), (> x a), (>= x a), (= x a) (either side), or (and c1 c2) with one lower and one upper bound.
Continuous distributions give the same for strict and non-strict bounds; discrete distributions are taken on the integers."
  (let ((discrete (eq (getf (%dist-spec d) :kind) :discrete)))
    (labels ((norm (c)
               (let ((op (first c)) (a (second c)) (b (third c)))
                 (cond ((equal a x) (list op b))
                       ((equal b x) (list (case op (< '>) (<= '>=) (> '<) (>= '<=) (t op)) a))
                       (t (error "Cannot read the condition ~S in the variable ~S" c x)))))
             (cdf (v) (distribution-cdf d v))
             (prob (c)
               (if (and (consp c) (eq (car c) 'and))
                   (let* ((cs (mapcar (lambda (z) (norm z)) (cdr c)))
                          (lower (find-if (lambda (z) (member (car z) '(> >=))) cs)) (upper (find-if (lambda (z) (member (car z) '(< <=))) cs)))
                     (unless (and (= (length cs) 2) lower upper) (error "An AND condition needs one lower and one upper bound"))
                     (simplify (list '- (list '+ (prob1 lower) (prob1 upper)) 1)))
                   (prob1 (norm c))))
             (prob1 (z)
               (let ((op (car z)) (a (cadr z)))
                 (ecase op
                   (<= (cdf a))
                   (< (if discrete (cdf (simplify (list '- a 1))) (cdf a)))
                   (> (simplify (list '- 1 (cdf a))))
                   (>= (simplify (list '- 1 (if discrete (cdf (simplify (list '- a 1))) (cdf a)))))
                   (= (if discrete (distribution-pdf d a) 0))))))
      (%tidy (prob condition)))))
