;;;; 89-solve.lisp -- SOLVE, ROOTS, FIND-ROOT (design: docs/design/symbolic.md, S4).
;;;;
;;;; An equation is (= lhs rhs) or an expression taken to equal zero.  A solution is an alist ((var . value) ...); SOLVE returns the list of
;;;; solutions.  One unknown: polynomials are factored over the integers (rational roots, then the quadratic formula for irreducible
;;;; quadratics; irreducible factors of higher degree are an error in SOLVE and numeric in ROOTS), and a function of one occurrence of the
;;;; unknown is inverted (exp, log, sqrt, sin, cos, tan, atan, linear and power terms; principal branches).  Several unknowns: a
;;;; Groebner basis in lexicographic order is solved from the last variable up, free variables staying as parameters.  Every solution is
;;;; checked against the original equations, numerically when no symbols remain, so spurious roots from squaring are dropped.
;;;; Square roots of negative numbers appear as (expt -3 1/2), not as an imaginary unit.

(in-package :cl)

(defun %eq->expr (eq)
  (if (and (consp eq) (eq (car eq) '=)) (simplify (list '- (cadr eq) (caddr eq))) (simplify eq)))

(defun %eqs-list (eqs) (if (and (consp eqs) (symbolp (car eqs))) (list eqs) eqs))

(defun %residual-small-p (e binds)
  "True if E evaluates to zero at BINDS (numerically), NIL if it does not, :unknown if it cannot be evaluated."
  (handler-case
      (let ((v (evaluate-expr e binds))) (if (<= (abs v) 1e-7) t nil))
    (error () :unknown)))

(defun %poly-in-only-p (e var) (every (lambda (g) (equal g var)) (poly-variables e)))

(defun %quad-roots (a b c)
  (let ((disc (simplify (list '- (list 'expt b 2) (list '* 4 a c)))))
    (if (%sc-zero-p disc)
        (list (simplify (list '/ (list '- b) (list '* 2 a))))
        (mapcar (lambda (s) (simplify (list '/ (list '+ (list '- b) (list s (list 'sqrt disc))) (list '* 2 a)))) '(+ -)))))

(defun %factor-list (e var)
  "The distinct irreducible factors of the polynomial E in VAR (rational coefficients) as (factor . multiplicity)."
  (let ((f (factor e)) (out nil))
    (dolist (x (if (and (consp f) (eq (car f) '*)) (cdr f) (list f)))
      (cond ((numberp x))
            ((and (consp x) (eq (car x) 'expt) (integerp (caddr x))) (push (cons (cadr x) (caddr x)) out))
            ((%free-of x var))
            (t (push (cons x 1) out))))
    (nreverse out)))

(defvar *solve-families* nil "True while SOLVE is asked for general (periodic) solution families.")
(defvar *family-count* 0)
(defvar *family-params* nil)

(defun %family-param ()
  (let ((k (intern (format nil "K~D" (incf *family-count*))))) (pushnew k *family-params*) k))

(defun %num-abs (e) (handler-case (abs (evaluate-expr e nil)) (error () nil)))

(defun %cubic-roots (c)
  "The three roots of the cubic with rational coefficients C = (c0 c1 c2 c3) by Cardano's formula, as expressions (complex values through the symbol I)."
  (let* ((a3 (fourth c)) (p (/ (third c) a3)) (q (/ (second c) a3)) (r (/ (first c) a3))
         (pp (- q (/ (* p p) 3))) (qq (+ (/ (* 2 p p p) 27) (- (/ (* p q) 3)) r))
         (delta (+ (/ (* qq qq) 4) (/ (* pp pp pp) 27)))
         (sd (list 'sqrt delta))
         (arg+ (list '+ (- (/ qq 2)) sd)) (arg- (list '- (- (/ qq 2)) sd))
         (arg (let ((v (%num-abs arg+))) (if (and v (> v 1e-12)) arg+ arg-)))
         (u (simplify (list 'expt arg 1/3)))
         (v (if (zerop pp) 0 (simplify (list '/ (- pp) (list '* 3 u)))))
         (w (list '+ -1/2 (list '* 1/2 'i (list 'sqrt 3)))) (w2 (list '+ -1/2 (list '* -1/2 'i (list 'sqrt 3)))))
    (when (and (zerop pp) (zerop qq)) (return-from %cubic-roots (list (simplify (- (/ p 3))) (simplify (- (/ p 3))) (simplify (- (/ p 3))))))
    (when (zerop pp) (setq u (simplify (list 'expt (- qq) 1/3))))
    (mapcar #'simplify
            (list (list '+ (- (/ p 3)) u v)
                  (list '+ (- (/ p 3)) (list '* w u) (list '* w2 v))
                  (list '+ (- (/ p 3)) (list '* w2 u) (list '* w v))))))

(defun %quartic-roots (c)
  "The four roots of the quartic with rational coefficients C = (c0 .. c4) by Ferrari's method, as expressions."
  (let* ((a4 (fifth c)) (a (/ (fourth c) a4)) (b (/ (third c) a4)) (cc (/ (second c) a4)) (d (/ (first c) a4))
         (pp (- b (/ (* 3 a a) 8))) (qq (+ cc (- (/ (* a b) 2)) (/ (* a a a) 8)))
         (rr (+ d (- (/ (* a cc) 4)) (/ (* a a b) 16) (- (/ (* 3 a a a a) 256))))
         (shift (- (/ a 4))) (ys nil))
    (if (zerop qq)
        (let ((sd (list 'sqrt (- (* pp pp) (* 4 rr)))))
          (dolist (sg '(+ -))
            (let ((y2 (list '/ (list sg (- pp) sd) 2)))
              (push (list 'sqrt y2) ys) (push (list '* -1 (list 'sqrt y2)) ys))))
        (let* ((ms (%uni-poly-roots-exact (list (- (* qq qq)) (- (* 2 pp pp) (* 8 rr)) (* 8 pp) 8)))
               (m (or (find-if (lambda (mm) (let ((v (%num-abs mm))) (and v (> v 1e-9)))) ms) (error "Quartic: no nonzero resolvent root")))
               (s2m (list 'sqrt (list '* 2 m))) (cq (list '/ (list '* s2m qq) (list '* 4 m))))
          (dolist (sg '(+ -))
            (let* ((bb (if (eq sg '+) (list '- s2m) s2m))
                   (c0 (list '+ (list '/ pp 2) m (if (eq sg '+) cq (list '- cq))))
                   (sdisc (list 'sqrt (list '- (list 'expt bb 2) (list '* 4 c0)))))
              (push (list '/ (list '+ (list '- bb) sdisc) 2) ys)
              (push (list '/ (list '- (list '- bb) sdisc) 2) ys)))))
    (mapcar (lambda (y) (simplify (list '+ shift y))) (nreverse ys))))

(defun %uni-poly-roots-exact (dense)
  "Exact roots of the polynomial with the rational coefficient list DENSE (lowest degree first)."
  (let ((x (make-symbol "X")))
    (%uni-poly-roots (simplify (cons '+ (let ((i -1)) (mapcar (lambda (cf) (setq i (+ i 1)) (list '* cf (list 'expt x i))) dense)))) x)))

(defun %uni-poly-roots (num var &optional numeric)
  "All roots (with multiplicity) of the polynomial NUM in VAR."
  (let ((cl (poly-coefficient-list num var)))
    (cond ((null cl) (error "Every value solves the equation 0 = 0"))
          ((< (length cl) 2) nil)
          ((every #'rationalp cl)
           (let ((out nil))
             (dolist (fk (%factor-list num var))
               (let* ((c (poly-coefficient-list (car fk) var)) (d (- (length c) 1)))
                 (dotimes (i (cdr fk))
                   (cond ((= d 1) (push (simplify (list '/ (list '- (first c)) (second c))) out))
                         ((= d 2) (dolist (r (%quad-roots (third c) (second c) (first c))) (push r out)))
                         (numeric (dolist (r (polynomial-roots (reverse (mapcar #'float c)))) (push r out)))
                         ((= d 3) (dolist (r (%cubic-roots c)) (push r out)))
                         ((= d 4) (dolist (r (%quartic-roots c)) (push r out)))
                         (t (error "No closed form for the roots of ~S (degree ~D, irreducible): use ROOTS for numeric values"
                                   (car fk) d))))))
             (nreverse out)))
          ((= (length cl) 2) (list (simplify (list '/ (list '- (first cl)) (second cl)))))
          ((= (length cl) 3) (%quad-roots (third cl) (second cl) (first cl)))
          (t (error "Cannot solve a symbolic polynomial of degree ~D" (- (length cl) 1))))))

(defun %invert (lhs rhs var)
  "Solutions of LHS = RHS for VAR where LHS contains VAR."
  (cond ((equal lhs var) (list rhs))
        ((atom lhs) nil)
        (t (let ((op (car lhs)) (args (cdr lhs)))
             (flet ((rec (l r) (%invert (simplify l) (simplify r) var)))
               (case op
                 (exp (if *solve-families*
                          (rec (car args) (list '+ (list 'log rhs) (list '* 2 'pi 'i (%family-param))))
                          (rec (car args) (list 'log rhs))))
                 (log (rec (car args) (list 'exp rhs)))
                 (sqrt (rec (car args) (list 'expt rhs 2)))
                 (sin (if *solve-families*
                          (let ((k (%family-param)))
                            (append (rec (car args) (list '+ (list 'asin rhs) (list '* 2 'pi k)))
                                    (rec (car args) (list '+ 'pi (list '- (list 'asin rhs)) (list '* 2 'pi k)))))
                          (rec (car args) (list 'asin rhs))))
                 (cos (if *solve-families*
                          (let ((k (%family-param)))
                            (append (rec (car args) (list '+ (list 'acos rhs) (list '* 2 'pi k)))
                                    (rec (car args) (list '+ (list '- (list 'acos rhs)) (list '* 2 'pi k)))))
                          (rec (car args) (list 'acos rhs))))
                 (tan (if *solve-families*
                          (rec (car args) (list '+ (list 'atan rhs) (list '* 'pi (%family-param))))
                          (rec (car args) (list 'atan rhs))))
                 (atan (rec (car args) (list 'tan rhs)))
                 (sinh (rec (car args) (list 'asinh rhs)))
                 (+ (let ((with (remove-if (lambda (x) (%free-of x var)) args)) (without (remove-if-not (lambda (x) (%free-of x var)) args)))
                      (and (= (length with) 1) (rec (car with) (list '- rhs (cons '+ without))))))
                 (* (let ((with (remove-if (lambda (x) (%free-of x var)) args)) (without (remove-if-not (lambda (x) (%free-of x var)) args)))
                      (and (= (length with) 1) (rec (car with) (list '/ rhs (cons '* without))))))
                 (expt (let ((b (car args)) (ex (cadr args)))
                         (cond ((%free-of ex var) (and (rationalp ex) (not (integerp ex)) (rec b (list 'expt rhs (/ 1 ex)))))
                               ((%free-of b var) (rec ex (list '/ (list 'log rhs) (list 'log b))))
                               (t nil))))
                 (t nil)))))))

(defun %solve-one (e var)
  "Values of VAR with E = 0 (E simplified)."
  (cond ((%free-of e var) (if (%sc-zero-p e) (error "Every value solves the equation") nil))
        ((let ((tg (handler-case (together e) (error () nil))))
           (and tg (let ((num (if (and (consp tg) (eq (car tg) '/)) (cadr tg) tg)))
                     (every (lambda (g) (or (equal g var) (%free-of g var))) (poly-variables num)))))
         (let ((tg (together e)))
           (let* ((num (if (and (consp tg) (eq (car tg) '/)) (cadr tg) tg)) (den (if (and (consp tg) (eq (car tg) '/)) (caddr tg) 1))
                  (rs (%uni-poly-roots num var)))
             (remove-if (lambda (r) (and (not (eql den 1)) (%sc-zero-p (substitute-expr den var r)))) rs))))
        (t (or (let ((terms (if (and (consp e) (eq (car e) '+)) (cdr e) (list e))))
                 (let ((with (remove-if (lambda (x) (%free-of x var)) terms)) (without (remove-if-not (lambda (x) (%free-of x var)) terms)))
                   (and (= (length with) 1) (%invert (car with) (simplify (list '- (cons '+ without))) var))))
               (error "Cannot solve ~S for ~S" e var)))))

(defun %dedupe (vals) (let ((out nil)) (dolist (v vals (nreverse out)) (unless (member v out :test #'equal) (push v out)))))

(defun %numeric-binds (solution)
  (and (every (lambda (s) (null (%expr-free-symbols (cdr s)))) solution)
       (handler-case (mapcar (lambda (s) (cons (car s) (evaluate-expr (cdr s) nil))) solution) (error () nil))))

(defun %solution-ok-p (sol exprs)
  (let ((params (and *family-params* (remove-duplicates (remove-if-not (lambda (s) (member s *family-params*)) (mapcan (lambda (b) (copy-list (%expr-free-symbols (cdr b)))) sol))))))
    (if params
        (every (lambda (k) (%solution-ok-1 (mapcar (lambda (b) (cons (car b) (let ((v (cdr b))) (dolist (p params v) (setq v (substitute-expr v p k)))))) sol) exprs))
               '(0 1 -2 3))
        (%solution-ok-1 sol exprs))))

(defun %solution-ok-1 (sol exprs)
  (let ((nb (%numeric-binds sol)))
    (every (lambda (e)
             (let ((r (if nb (%residual-small-p e nb)
                          (let ((s (simplify (let ((x e)) (dolist (b sol x) (setq x (substitute-expr x (car b) (cdr b))))))))
                            (if (%sc-zero-p s) t :unknown)))))
               (or (eq r t) (eq r :unknown))))
           exprs)))

(defun %solve-rec (polys vars)
  (let ((polys (remove-if #'%sc-zero-p polys)))
    (cond ((null vars) (if (null polys) (list nil) nil))
          (t (let* ((v (car (last vars))) (rest-vars (butlast vars))
                    (cands (remove-if-not (lambda (p) (and (not (%free-of p v)) (every (lambda (g) (not (member g rest-vars :test #'equal))) (poly-variables p)))) polys)))
               (if (null cands)
                   (%solve-rec polys rest-vars)
                   (let* ((p (car (sort (copy-list cands) #'< :key #'%tree-size))) (out nil))
                     (dolist (r (%dedupe (%solve-one p v)))
                       (dolist (s (%solve-rec (mapcar (lambda (q) (simplify (substitute-expr q v r))) polys) rest-vars))
                         (push (append s (list (cons v r))) out)))
                     (nreverse out))))))))

(defun solve (eqs vars &key families)
  "Solutions of the equation or equations EQS (each (= lhs rhs) or an expression equal to zero) for VARS (a symbol or a list).
Returns a list of solutions, each an alist ((var . value) ...); NIL when there is none. A single unknown handles polynomials (rational roots, then the quadratic
formula) and inverts exp, log, sqrt, sin, cos, tan and atan (principal branch); several unknowns use a Groebner basis, with free variables left as parameters.
Irreducible cubics and quartics are solved by the Cardano and Ferrari formulas (complex values through the symbol I); higher degrees are an error here, and ROOTS gives them numerically.
With :FAMILIES true, sin, cos, tan and exp are inverted to their whole families of solutions, with integer parameters K1, K2, ... (sin x = 1/2 gives pi/6 + 2 pi K1 and 5 pi/6 + 2 pi K1)."
  (let* ((vs (mapcar #'simplify (if (listp vars) vars (list vars)))) (es (mapcar #'%eq->expr (%eqs-list eqs)))
         (*solve-families* families) (*family-count* 0) (*family-params* nil))
    (let ((sols (if (and (null (cdr vs)) (null (cdr es)))
                    (mapcar (lambda (r) (list (cons (car vs) r))) (%dedupe (%solve-one (car es) (car vs))))
                    (let ((basis (groebner-basis es vs)))
                      (if (equal basis '(1))
                          nil
                          (mapcar (lambda (s) (mapcar (lambda (v) (or (assoc v s :test #'equal) (cons v v))) vs))
                                  (%solve-rec basis vs)))))))
      (mapcar (lambda (s) (remove-if (lambda (b) (equal (car b) (cdr b))) s))
              (remove-if-not (lambda (s) (%solution-ok-p (remove-if (lambda (b) (equal (car b) (cdr b))) s) es)) sols)))))

(defun roots (expr var)
  "All roots of the polynomial EXPR in VAR, repeated by multiplicity: exact where the factorisation gives rational or quadratic factors, floating point for
irreducible factors of degree 3 or more (which may be complex); SOLVE gives exact cubic and quartic roots."
  (%uni-poly-roots (%eq->expr expr) var t))

(defun find-root (expr var start &key (tolerance 1d-12) (max-iterations 100))
  "A root of EXPR (a function of VAR) as a float. START is a number (Newton's method with the symbolic derivative) or a list (LO HI) bracketing a sign change (bisection, then Newton)."
  (let* ((e (%eq->expr expr)) (d (differentiate e var))
         (f (lambda (x) (evaluate-expr e (list (cons var x))))) (df (lambda (x) (evaluate-expr d (list (cons var x))))))
    (flet ((newton (x)
             (dotimes (i max-iterations (error "FIND-ROOT did not converge"))
               (let ((dx (funcall df x)))
                 (when (zerop dx) (error "FIND-ROOT met a zero derivative at ~S" x))
                 (let ((nx (- x (/ (funcall f x) dx))))
                   (when (<= (abs (- nx x)) (* tolerance (max 1.0 (abs nx)))) (return nx))
                   (setq x nx))))))
      (if (consp start)
          (let ((lo (float (first start))) (hi (float (second start))))
            (when (> (* (funcall f lo) (funcall f hi)) 0) (error "FIND-ROOT: no sign change between ~S and ~S" lo hi))
            (dotimes (i 60) (let ((mid (/ (+ lo hi) 2))) (if (<= (* (funcall f lo) (funcall f mid)) 0) (setq hi mid) (setq lo mid))))
            (handler-case (newton (/ (+ lo hi) 2)) (error () (/ (+ lo hi) 2))))
          (newton (float start))))))
