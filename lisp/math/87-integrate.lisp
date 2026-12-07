;;;; 87-integrate.lisp -- symbolic integration beyond the basic table in 80-symbolic.lisp (design: docs/design/symbolic.md, S3).
;;;;
;;;; INTEGRATE tries the basic table first, then: linearity; rational functions by partial fractions (logarithms, arctangents and
;;;; the reduction formula for powers of an irreducible quadratic); a table of log, atan, asin, acos, sinh, cosh, tan, tanh; powers of
;;;; sin, cos and tan; square roots of quadratics; exp times sin or cos; a polynomial times exp, sin, cos, sinh, cosh (tabular integration by
;;;; parts) or times log, atan, asin, acos (by parts); and u-substitution.  Every antiderivative found by these methods is checked by
;;;; differentiating it and comparing with the integrand at sample points, so a wrong answer is an error, never a result.

(in-package :cl)

(defvar *integrate-depth* 0 "Nesting depth of INTEGRATE's own recursive calls.")

(defun %subst-subexpr (e old new)
  (cond ((equal e old) new)
        ((atom e) e)
        (t (cons (car e) (mapcar (lambda (x) (%subst-subexpr x old new)) (cdr e))))))

(defun %expr-free-symbols (e)
  (let ((acc nil))
    (labels ((walk (x) (cond ((numberp x))
                             ((symbolp x) (unless (or (member x '(pi e)) (member x acc)) (push x acc)))
                             ((consp x) (mapc #'walk (cdr x))))))
      (walk e))
    acc))

(defun %integral-verified-p (anti expr var)
  "True if the derivative of ANTI agrees with EXPR at sample points (parameters get sample values too), and at least one point could be evaluated."
  (let ((d (handler-case (differentiate anti var) (error () nil)))
        (syms (remove var (%expr-free-symbols expr))) (ok 0))
    (and d
         (dolist (x '(0.37 0.61 1.23 1.71 2.3) (> ok 0))
           (let* ((v 1.1)
                  (binds (cons (cons var x) (mapcar (lambda (s) (setq v (+ v 0.37)) (cons s v)) syms)))
                  (a (handler-case (evaluate-expr d binds) (error () nil)))
                  (b (handler-case (evaluate-expr expr binds) (error () nil))))
             (when (and a b)
               (if (<= (abs (- a b)) (* 1e-7 (max 1.0 (abs a) (abs b)))) (setq ok (+ ok 1)) (return nil))))))))

(defun %int-coef (u var)
  "The constant d/dVAR of the linear expression U, or NIL."
  (let ((d (differentiate u var))) (and (%free-of d var) (not (eql d 0)) d)))

(defun %int-simple (f var)
  "An antiderivative of F by the basic table or the table of standard forms (an error if neither applies)."
  (or (handler-case (%integrate-basic f var) (error () nil))
      (%int-table f var)
      (error "No simple antiderivative")))

(defun %int-table (e var)
  (when (and (consp e) (= (length e) 2))
    (let* ((f (car e)) (u (cadr e)) (a (%int-coef u var)))
      (when a
        (flet ((over-a (x) (simplify (list '/ x a))))
          (case f
            (log (over-a (list '- (list '* u (list 'log u)) u)))
            (atan (over-a (list '- (list '* u (list 'atan u)) (list '* 1/2 (list 'log (list '+ 1 (list 'expt u 2)))))))
            (asin (over-a (list '+ (list '* u (list 'asin u)) (list 'sqrt (list '- 1 (list 'expt u 2))))))
            (acos (over-a (list '- (list '* u (list 'acos u)) (list 'sqrt (list '- 1 (list 'expt u 2))))))
            (sinh (over-a (list 'cosh u)))
            (cosh (over-a (list 'sinh u)))
            (tan (over-a (list '- (list 'log (list 'cos u)))))
            (tanh (over-a (list 'log (list 'cosh u))))
            (t nil)))))))

(defun %int-table-form (e var) (%int-table e var))

(defun %factors-of (e) (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))

(defun %int-linearity (e var)
  (cond ((and (consp e) (eq (car e) '+))
         (simplify (cons '+ (mapcar (lambda (x) (integrate x var)) (cdr e)))))
        ((and (consp e) (eq (car e) '*))
         (let ((consts (remove-if-not (lambda (f) (%free-of f var)) (cdr e))) (rest (remove-if (lambda (f) (%free-of f var)) (cdr e))))
           (and consts rest
                (simplify (list '* (cons '* consts) (integrate (if (cdr rest) (cons '* rest) (car rest)) var))))))
        (t nil)))

;;; ---- rational functions -------------------------------------------------------------------------------------------

(defun %int-quad-pow (qc m var)
  "The integral of 1/Q^M for the irreducible quadratic Q with dense coefficients QC = (C B A), M >= 1."
  (destructuring-bind (c b a) qc
    (let* ((q (poly->expr qc var)) (delta (- (* 4 a c) (* b b))) (lin (list '+ (list '* 2 a var) b)))
      (cond ((= m 1)
             (cond ((> delta 0) (simplify (list '* (list '/ 2 (list 'sqrt delta)) (list 'atan (list '/ lin (list 'sqrt delta))))))
                   (t (let ((s (list 'sqrt (- delta))))
                        (simplify (list '* (list '/ 1 s) (list 'log (list '/ (list '- lin s) (list '+ lin s)))))))))
            ((> delta 0)
             (simplify (list '+ (list '/ lin (list '* (- m 1) delta (list 'expt q (- m 1))))
                             (list '* (/ (* 2 (- (* 2 m) 3) a) (* (- m 1) delta)) (%int-quad-pow qc (- m 1) var)))))
            (t (error "Cannot integrate a power of a quadratic with real roots"))))))

(defun %int-rational (e var)
  (multiple-value-bind (x q parts) (%apart-raw e var)
    (declare (ignore x))
    (let ((terms nil))
      (when q (push (poly->expr (poly-integral q) var) terms))
      (dolist (pt parts)
        (destructuring-bind (rem f m) pt
          (case (- (length f) 1)
            (1 (let* ((a (second f)) (b (first f)) (c (first rem)) (lin (poly->expr f var)))
                 (push (if (= m 1)
                           (list '* (/ c a) (list 'log lin))
                           (list '* (/ c (* a (- 1 m))) (list 'expt lin (- 1 m))))
                       terms)))
            (2 (let* ((aa (third f)) (bb (second f)) (p (or (second rem) 0)) (qq (first rem)) (qexp (poly->expr f var))
                      (dq (list '+ bb (list '* 2 aa var))))
                 (declare (ignorable dq))
                 (unless (zerop p)
                   (push (list '* (/ p (* 2 aa)) (if (= m 1) (list 'log qexp) (list '/ (list 'expt qexp (- 1 m)) (- 1 m)))) terms))
                 (let ((k (- qq (/ (* p bb) (* 2 aa)))))
                   (unless (zerop k) (push (list '* k (%int-quad-pow f m var)) terms)))))
            (t (error "Cannot integrate a denominator factor of degree ~D" (- (length f) 1))))))
      (simplify (cons '+ (nreverse terms))))))

;;; ---- trig powers, quadratic roots, exp times trig -----------------------------------------------------------------

(defun %int-trig-power (e var)
  (when (and (consp e) (eq (car e) 'expt) (integerp (caddr e)) (consp (cadr e)) (= (length (cadr e)) 2))
    (let* ((n (caddr e)) (f (car (cadr e))) (u (cadr (cadr e))) (a (%int-coef u var)))
      (when a
        (cond ((and (>= n 2) (member f '(sin cos tan)))
               (labels ((i (k) (cond ((= k 0) var)
                                     ((= k 1) (%int-table-or-basic (list f u) var))
                                     ((eq f 'sin) (list '+ (list '* (/ -1 (* k a)) (list 'expt (list 'sin u) (- k 1)) (list 'cos u))
                                                        (list '* (/ (- k 1) k) (i (- k 2)))))
                                     ((eq f 'cos) (list '+ (list '* (/ 1 (* k a)) (list 'expt (list 'cos u) (- k 1)) (list 'sin u))
                                                        (list '* (/ (- k 1) k) (i (- k 2)))))
                                     (t (list '- (list '/ (list 'expt (list 'tan u) (- k 1)) (* (- k 1) a)) (i (- k 2)))))))
                 (simplify (i n))))
              ((and (eq f 'cos) (= n -2)) (simplify (list '/ (list 'tan u) a)))
              (t nil))))))

(defun %int-table-or-basic (f var) (%int-simple f var))

(defun %quadratic-coefs (base var)
  "The numeric coefficients (C B A) of BASE as a quadratic in VAR, or NIL."
  (let ((c (handler-case (poly-coefficient-list base var) (error () nil))))
    (and (= (length c) 3) (every #'rationalp c) c)))

(defun %int-quad-root (e var)
  (when (and (consp e) (eq (car e) 'expt) (member (caddr e) '(1/2 -1/2)))
    (let ((qc (%quadratic-coefs (cadr e) var)))
      (when qc
        (destructuring-bind (c b a) qc
          (let* ((q (cadr e)) (lin (list '+ (list '* 2 a var) b)) (rq (list 'sqrt q))
                 (r (cond ((> a 0) (list '/ (list 'log (list '+ (list '* 2 (list 'sqrt a) rq) lin)) (list 'sqrt a)))
                          ((> (- (* b b) (* 4 a c)) 0)
                           (list '* (list '/ 1 (list 'sqrt (- a)))
                                 (list 'asin (list '/ (list '* (list 'sqrt (- a)) (list '+ var (/ b (* 2 a))))
                                                   (list 'sqrt (- c (/ (* b b) (* 4 a))))))))
                          (t (return-from %int-quad-root nil)))))
            (simplify (if (eql (caddr e) -1/2)
                          r
                          (list '+ (list '* (list '/ lin (* 4 a)) rq) (list '* (/ (- (* 4 a c) (* b b)) (* 8 a)) r))))))))))

(defun %int-exp-trig (e var)
  "Integral of exp(u1) * sin(u2) or exp(u1) * cos(u2) with linear u1 and u2."
  (let ((fs (%factors-of e)))
    (when (= (length fs) 2)
      (let ((ex (find-if (lambda (f) (and (consp f) (eq (car f) 'exp))) fs))
            (tr (find-if (lambda (f) (and (consp f) (member (car f) '(sin cos)))) fs)))
        (when (and ex tr)
          (let ((al (%int-coef (cadr ex) var)) (ga (%int-coef (cadr tr) var)))
            (when (and al ga)
              (let ((den (list '+ (list 'expt al 2) (list 'expt ga 2))))
                (simplify (list '/ (list '* ex (if (eq (car tr) 'sin)
                                                  (list '- (list '* al tr) (list '* ga (list 'cos (cadr tr))))
                                                  (list '+ (list '* al tr) (list '* ga (list 'sin (cadr tr))))))
                                den))))))))))

(defun %int-quad-param (e var)
  "1/(A x^2 + C) with A and C free of the variable (they may be symbols): an arctangent."
  (when (and (consp e) (eq (car e) 'expt) (eql (caddr e) -1))
    (let ((c (handler-case (poly-coefficient-list (cadr e) var) (error () nil))))
      (when (and (= (length c) 3) (eql (second c) 0))
        (let ((a (third c)) (cc (first c)))
          (simplify (list '* (list 'expt (list '* a cc) -1/2)
                          (list 'atan (list '* var (list 'expt (list '/ a cc) 1/2))))))))))

(defun %int-trig-product (e var)
  "Integral of sin(u)^m cos(u)^n for a linear u and nonnegative integers m, n: an odd power gives a polynomial in the other function; two even powers are reduced with the double angle."
  (let ((m 0) (n 0) (u nil))
    (dolist (f (%factors-of e))
      (let* ((pw (and (consp f) (eq (car f) 'expt) (integerp (caddr f)) (> (caddr f) 0)))
             (base (if pw (cadr f) f)) (k (if pw (caddr f) 1)))
        (if (and (consp base) (member (car base) '(sin cos)) (= (length base) 2) (or (null u) (equal u (cadr base))))
            (progn (setq u (cadr base)) (if (eq (car base) 'sin) (setq m (+ m k)) (setq n (+ n k))))
            (return-from %int-trig-product nil))))
    (when (and u (%int-coef u var) (or (> m 0) (> n 0)))
      (let ((a (%int-coef u var)) (v (make-symbol "V")))
        (cond ((oddp n)
               (let ((ip (integrate (expand (list '* (list 'expt v m) (list 'expt (list '- 1 (list 'expt v 2)) (/ (- n 1) 2)))) v)))
                 (simplify (list '/ (substitute-expr ip v (list 'sin u)) a))))
              ((oddp m)
               (let ((ip (integrate (expand (list '* (list 'expt v n) (list 'expt (list '- 1 (list 'expt v 2)) (/ (- m 1) 2)))) v)))
                 (simplify (list '/ (list '- (substitute-expr ip v (list 'cos u))) a))))
              (t (let* ((c (make-symbol "C"))
                        (poly (expand (list '* (list 'expt (list '/ (list '- 1 c) 2) (/ m 2)) (list 'expt (list '/ (list '+ 1 c) 2) (/ n 2))))))
                   (integrate (simplify (substitute-expr poly c (list 'cos (simplify (list '* 2 u))))) var))))))))

;;; ---- integration by parts -----------------------------------------------------------------------------------------

(defun %split-poly-times-call (e var names)
  "If E is a polynomial in VAR times one call of a function in NAMES, returns (values polynomial call)."
  (let ((calls nil) (others nil))
    (dolist (f (%factors-of e))
      (cond ((and (consp f) (member (car f) names) (not (%free-of f var))) (push f calls))
            ((%poly-in-p f var) (push f others))
            (t (return-from %split-poly-times-call nil))))
    (when (= (length calls) 1) (values (simplify (cons '* (reverse others))) (car calls)))))

(defun %int-parts-tabular (e var)
  (multiple-value-bind (p f) (%split-poly-times-call e var '(exp sin cos sinh cosh))
    (when (and f (not (%free-of p var)))
      (let ((d (- (length (poly-coefficient-list p var)) 1)) (total nil) (deriv p) (anti f))
        (dotimes (k (+ d 1))
          (setq anti (%int-simple anti var))
          (push (list '* (if (evenp k) 1 -1) deriv anti) total)
          (setq deriv (differentiate deriv var)))
        (simplify (cons '+ total))))))

(defun %int-parts-log (e var)
  (multiple-value-bind (p g) (%split-poly-times-call e var '(log atan asin acos))
    (when (and g (not (%free-of p var)) (%int-coef (cadr g) var))
      (let ((pp (poly->expr (poly-integral (poly-coefficient-list p var)) var)))
        (simplify (list '- (list '* pp g) (integrate (simplify (list '* pp (differentiate g var))) var)))))))

;;; ---- u-substitution -----------------------------------------------------------------------------------------------

(defun %subexprs (e var acc)
  (if (or (atom e) (%free-of e var))
      acc
      (let ((acc (if (member e acc :test #'equal) acc (cons e acc))))
        (dolist (x (cdr e) acc) (setq acc (%subexprs x var acc))))))

(defun %tree-size (e) (if (atom e) 1 (+ 1 (reduce #'+ (mapcar #'%tree-size (cdr e))))))

(defun %int-substitution (e var)
  (let ((cands (sort (remove e (%subexprs e var nil) :test #'equal) #'< :key #'%tree-size)))
    (dolist (u cands nil)
      (let ((du (differentiate u var)))
        (unless (or (numberp du) (eql du 0))
          (let* ((q (simplify (list '/ e du))) (q2 (%subst-subexpr q u '%u)))
            (when (and (%free-of q2 var) (not (%free-of q2 '%u)))
              (let ((r (handler-case (integrate q2 '%u) (error () nil))))
                (when r
                  (let ((anti (simplify (%subst-subexpr r '%u u))))
                    (when (%integral-verified-p anti e var) (return anti))))))))))))

;;; ---- driver -------------------------------------------------------------------------------------------------------

(defun %integrate-more (e var)
  (when (< *integrate-depth* 6)
    (let ((*integrate-depth* (+ *integrate-depth* 1)))
      (dolist (m '(%int-linearity %int-rational %int-quad-param %int-table-form %int-trig-power %int-trig-product %int-quad-root %int-exp-trig %int-parts-tabular %int-parts-log %int-special %int-substitution) nil)
        (let ((r (handler-case (funcall m e var) (error () nil))))
          (when (and r (%integral-verified-p r e var)) (return r)))))))

(defun integrate (expr var)
  "An antiderivative of EXPR with respect to VAR, or an error. Tries the basic table (polynomials, powers, exp, sin, cos and linear arguments), then
linearity, rational functions (partial fractions), log, atan, asin, acos, sinh, cosh, tan, tanh, powers of sin, cos and tan, square roots of quadratics,
exp times sin or cos, polynomials times exp, sin, cos, sinh, cosh, log, atan, asin or acos (by parts), and u-substitution.
Each antiderivative found by the later methods is verified by differentiation at sample points."
  (let ((e (simplify expr)))
    (or (handler-case (%integrate-basic e var) (error () nil))
        (%integrate-more e var)
        (error "Cannot integrate ~S" expr))))
