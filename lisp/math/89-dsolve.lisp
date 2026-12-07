;;;; 90-dsolve.lisp -- DSOLVE, RSOLVE, RECURRENCE-TABLE (design: docs/design/symbolic.md, S4).
;;;;
;;;; The unknown function of an ODE is written (y x); its derivatives are (diff (y x) x) and (diff (y x) x n).  Initial conditions are equations
;;;; (= (y a) v) and (= (diff (y a) x n) v).  DSOLVE solves linear equations with constant rational coefficients of any order (characteristic
;;;; polynomial factored over the integers, with repeated and complex roots; forcing terms polynomial * exp(a x) * cos or sin (b x) by undetermined
;;;; coefficients, with resonance), first-order linear equations with variable coefficients (integrating factor), and first-order separable
;;;; equations.  RSOLVE does the same for linear recurrences with constant coefficients, a(n) written (a n), (a (+ n 1)), ...  Every solution is
;;;; checked against the equation numerically before it is returned.  Integration constants are C1, C2, ...  Roots of irreducible factors of degree 3
;;;; or more are not supported.

(in-package :cl)

(defvar *dsolve-d-symbols* '(%d0 %d1 %d2 %d3 %d4 %d5 %d6))

(defun %walk-replace (e fn)
  (cond ((atom e) e)
        (t (let ((r (funcall fn e))) (if r (car r) (cons (car e) (mapcar (lambda (x) (%walk-replace x fn)) (cdr e))))))))

(defun %fresh-sym (name i) (make-symbol (format nil "~A~D" name i)))

(defun %const-sym (i) (intern (format nil "C~D" i)))

(defun %gather-unknown-unknowns (unknowns eqs)
  "Solve the linear equations EQS for UNKNOWNS (a list of symbols) and return an alist, or an error if there is no solution."
  (let ((eqs (remove-if #'%sc-zero-p (mapcar #'simplify eqs))))
    (if (null unknowns)
        (if eqs (error "No solution of the form assumed") nil)
        (let ((s (solve eqs unknowns)))
          (unless s (error "No solution of the form assumed"))
          (let ((sol (car s))) (mapcar (lambda (u) (or (assoc u sol) (cons u 0))) unknowns))))))

(defun %apply-sol (e sol) (let ((x e)) (dolist (b sol (simplify x)) (setq x (substitute-expr x (car b) (cdr b))))))

;;; ---- the characteristic polynomial -------------------------------------------------------------------------------

(defun %char-roots (coefs)
  "COEFS are the rational coefficients c0, c1, ... of a polynomial in r.  Returns a list of (kind alpha beta multiplicity) with kind :real (BETA 0) or :complex (alpha + i beta, beta > 0)."
  (let* ((r (make-symbol "R")) (poly (simplify (cons '+ (let ((i -1)) (mapcar (lambda (c) (setq i (+ i 1)) (list '* c (list 'expt r i))) coefs))))) (out nil))
    (dolist (fk (%factor-list poly r))
      (let* ((c (poly-coefficient-list (car fk) r)) (d (- (length c) 1)) (m (cdr fk)))
        (cond ((= d 1) (push (list :real (simplify (list '/ (list '- (first c)) (second c))) 0 m) out))
              ((= d 2)
               (let* ((a (third c)) (b (second c)) (cc (first c)) (disc (- (* b b) (* 4 a cc))))
                 (if (> disc 0)
                     (dolist (s '(+ -)) (push (list :real (simplify (list '/ (list s (list '- b) (list 'sqrt disc)) (list '* 2 a))) 0 m) out))
                     (push (list :complex (simplify (list '/ (list '- b) (list '* 2 a))) (simplify (list '/ (list 'sqrt (- disc)) (list '* 2 (abs a)))) m) out))))
              (t (error "The characteristic polynomial has an irreducible factor of degree ~D: no closed form" d)))))
    (nreverse out)))

(defun %root-multiplicity (roots a b)
  (let ((r (find-if (lambda (rt) (and (equal (second rt) a) (equal (third rt) (if (eq (first rt) :real) 0 (abs b))))) roots)))
    (if r (fourth r) 0)))

;;; ---- forcing terms ------------------------------------------------------------------------------------------------

(defun %split-forcing-term (term x)
  "Returns (values a b kind poly) for TERM = poly(x) exp(a x) {cos|sin}(b x); NIL if TERM has another form."
  (let ((a 0) (b 0) (kind nil) (poly 1))
    (dolist (f (%factors-of term) (values a b kind (simplify poly)))
      (cond ((%free-of f x) (setq poly (list '* poly f)))
            ((and (consp f) (eq (car f) 'exp))
             (let ((c (%int-coef (cadr f) x))) (unless (and c (eql (simplify (list '- (cadr f) (list '* c x))) 0)) (return nil)) (setq a c)))
            ((and (consp f) (member (car f) '(sin cos)) (null kind))
             (let ((c (%int-coef (cadr f) x))) (unless (and c (eql (simplify (list '- (cadr f) (list '* c x))) 0)) (return nil)) (setq b c kind (car f))))
            ((%poly-in-p f x) (setq poly (list '* poly f)))
            (t (return nil))))))

(defun %forcing-groups (f x)
  "Group the additive terms of F by (a . b): returns a list of (a b cos-poly sin-poly)."
  (let ((groups nil))
    (dolist (term (let ((e (expand f))) (if (and (consp e) (eq (car e) '+)) (cdr e) (list e))))
      (unless (eql term 0)
        (multiple-value-bind (a b kind poly) (%split-forcing-term term x)
          (unless (and (or kind (eql b 0)) (numberp a) (numberp b) (or (not kind) (not (zerop b)))) (error "Cannot handle the forcing term ~S" term))
          (let* ((key (list a (if kind (abs b) 0))) (cell (assoc key groups :test #'equal)))
            (unless cell (setq cell (list key 0 0)) (push cell groups))
            (cond ((eq kind 'sin) (setf (third cell) (simplify (list '+ (third cell) (list '* (if (minusp b) -1 1) poly)))))
                  (t (setf (second cell) (simplify (list '+ (second cell) poly)))))))))
    (mapcar (lambda (g) (list (first (first g)) (second (first g)) (second g) (third g))) (nreverse groups))))

;;; ---- constant-coefficient linear ODEs -----------------------------------------------------------------------------

(defun %ode-homogeneous (roots x)
  "The homogeneous solution terms and the constants used."
  (let ((terms nil) (k 0))
    (dolist (rt roots)
      (destructuring-bind (kind al be m) rt
        (dotimes (j m)
          (if (eq kind :real)
              (push (list '* (%const-sym (incf k)) (list 'expt x j) (list 'exp (list '* al x))) terms)
              (push (list '* (list 'expt x j) (list 'exp (list '* al x))
                          (list '+ (list '* (%const-sym (incf k)) (list 'cos (list '* be x))) (list '* (%const-sym (incf k)) (list 'sin (list '* be x)))))
                    terms)))))
    (values (nreverse terms) k)))

(defun %ode-particular (cs f x roots)
  "A particular solution of sum c_k y^(k) = F by undetermined coefficients."
  (let ((total nil))
    (dolist (g (%forcing-groups f x))
      (destructuring-bind (a b pc ps) g
        (let* ((m (%root-multiplicity roots a b))
               (d (max (or (poly-exponent pc x) 0) (or (poly-exponent ps x) 0)))
               (unk nil) (cosg (simplify (list 'cos (list '* b x)))) (sing (simplify (list 'sin (list '* b x)))))
          (flet ((poly-unknowns (name) (simplify (cons '+ (loop for j from 0 to d collect (let ((s (%fresh-sym name j))) (push s unk) (list '* s (list 'expt x j))))))))
            (let* ((q1 (poly-unknowns "P")) (q2 (if (zerop b) 0 (poly-unknowns "S")))
                   (u (simplify (list '* (list 'expt x m) (if (zerop b) q1 (list '+ (list '* q1 cosg) (list '* q2 sing))))))
                   ;; q(D) = p(D + a) as a polynomial in D
                   (dv (make-symbol "D"))
                   (qd (poly-coefficient-list (expand (cons '+ (let ((i -1)) (mapcar (lambda (c) (setq i (+ i 1)) (list '* c (list 'expt (list '+ dv a) i))) cs)))) dv))
                   (lhs (let ((acc 0) (du u)) (dolist (qk qd) (setq acc (list '+ acc (list '* qk du)) du (differentiate du x))) (expand acc)))
                   (target (if (zerop b) pc (list '+ (list '* pc cosg) (list '* ps sing))))
                   (r (expand (list '- lhs target)))
                   (eqs (if (zerop b)
                            (poly-coefficient-list r x)
                            (let ((ec (poly-coefficient r cosg 1)) (es (poly-coefficient r sing 1)) (e0 (poly-coefficient (poly-coefficient r cosg 0) sing 0)))
                              (append (poly-coefficient-list ec x) (poly-coefficient-list es x) (poly-coefficient-list e0 x)))))
                   (sol (%gather-unknown-unknowns unk eqs)))
              (push (simplify (list '* (list 'exp (list '* a x)) (%apply-sol u sol))) total)))))
      nil)
    (simplify (cons '+ (nreverse total)))))

;;; ---- the driver ---------------------------------------------------------------------------------------------------

(defun %ode-order (e y x)
  (let ((m 0))
    (labels ((walk (z) (when (consp z)
                         (if (and (eq (car z) 'diff) (consp (cadr z)) (eq (car (cadr z)) y))
                             (setq m (max m (if (cdddr z) (fourth z) 1)))
                             (mapc #'walk (cdr z))))))
      (walk e))
    m))

(defun %ode-replace (e y x)
  (%walk-replace e (lambda (z)
                     (cond ((and (eq (car z) 'diff) (consp (cadr z)) (eq (car (cadr z)) y) (equal (cadr (cadr z)) x))
                            (list (nth (if (cdddr z) (fourth z) 1) *dsolve-d-symbols*)))
                           ((and (eq (car z) y) (equal (cdr z) (list x))) (list '%d0))
                           (t nil)))))

(defun %ode-residual (sol e y x binds)
  "E (the equation as an expression) with y replaced by SOL, evaluated at BINDS."
  (let ((r (%walk-replace e (lambda (z)
                              (cond ((and (eq (car z) 'diff) (consp (cadr z)) (eq (car (cadr z)) y))
                                     (let ((d sol)) (dotimes (i (if (cdddr z) (fourth z) 1)) (setq d (differentiate d x))) (list d)))
                                    ((and (eq (car z) y) (equal (cdr z) (list x))) (list sol))
                                    (t nil))))))
    (handler-case (evaluate-expr r binds) (error () nil))))

(defun %verify-ode (sol e y x)
  (let ((consts (remove x (%expr-free-symbols sol))) (checked 0))
    (dolist (xv '(0.31 0.77 1.2))
      (let* ((v 0.6) (binds (cons (cons x xv) (mapcar (lambda (c) (setq v (+ v 0.45)) (cons c v)) consts)))
             (r (%ode-residual sol e y x binds)))
        (when r
          (setq checked (+ checked 1))
          (when (> (abs r) (* 1e-6 (max 1.0 (abs (or (%ode-residual 0 e y x binds) 0))))) (return-from %verify-ode nil)))))
    (> checked 0)))

(defun %ode-ic-parse (ic y x)
  "Returns (values point order value) for (= (y a) v) or (= (diff (y a) x n) v)."
  (declare (ignorable x))
  (let ((l (cadr ic)) (v (caddr ic)))
    (cond ((and (consp l) (eq (car l) y)) (values (cadr l) 0 v))
          ((and (consp l) (eq (car l) 'diff) (consp (cadr l)) (eq (car (cadr l)) y)) (values (cadr (cadr l)) (if (cdddr l) (fourth l) 1) v))
          (t (error "Not an initial condition: ~S" ic)))))

(defun %combine-exps (e)
  "Multiply out E and merge the exp factors of each product: exp(a) exp(b) becomes exp(a+b)."
  (labels ((walk (z)
             (cond ((atom z) z)
                   ((eq (car z) '+) (simplify (cons '+ (mapcar #'walk (cdr z)))))
                   ((eq (car z) '*)
                    (let ((exps (remove-if-not (lambda (f) (and (consp f) (eq (car f) 'exp))) (cdr z)))
                          (others (remove-if (lambda (f) (and (consp f) (eq (car f) 'exp))) (cdr z))))
                      (simplify (cons '* (append (mapcar #'walk others)
                                                 (and exps (list (list 'exp (simplify (cons '+ (mapcar #'cadr exps)))))))))))
                   (t (simplify (cons (car z) (mapcar #'walk (cdr z))))))))
    (walk (expand e))))

(defun %dsolve-general (e y x)
  "The general solution (a simplified expression with constants C1, C2, ...) of the equation E = 0 for the function Y of X."
  (let* ((order (%ode-order e y x)) (ee (%ode-replace e y x)) (ds (subseq *dsolve-d-symbols* 0 (+ order 1))))
    (when (zerop order) (error "~S is not a differential equation in ~S" e y))
    (let* ((cs (mapcar (lambda (d) (simplify (differentiate ee d))) ds))
           (g (simplify (let ((z ee)) (dolist (d ds z) (setq z (substitute-expr z d 0))))))
           (linear (every (lambda (c) (every (lambda (d) (%free-of c d)) ds)) cs)))
      (cond ((and linear (every #'rationalp cs) (not (zerop (car (last cs)))))
             (let* ((roots (%char-roots cs)) (f (simplify (list '- g))))
               (multiple-value-bind (hom k) (%ode-homogeneous roots x)
                 (declare (ignore k))
                 (simplify (cons '+ (append hom (if (eql f 0) nil (list (%ode-particular cs f x roots)))))))))
            ((and linear (= order 1))
             (let* ((p (simplify (list '/ (first cs) (second cs)))) (q (simplify (list '/ (list '- g) (second cs))))
                    (pp (integrate p x)) (mu (simplify (list 'exp pp))))
               (%combine-exps (list '* (list 'exp (list '- pp)) (list '+ (if (eql q 0) 0 (integrate (simplify (list '* q mu)) x)) 'c1)))))
            ((= order 1)
             (let* ((yy (make-symbol "Y"))
                    (rhs (car (handler-case (%solve-one (simplify ee) '%d1) (error () (error "Cannot solve for the derivative")))))
                    (rhs (simplify (substitute-expr rhs '%d0 yy)))
                    (fx nil) (gy nil))
               (dolist (f (%factors-of (let ((fl (factor rhs))) fl)))
                 (cond ((%free-of f yy) (setq fx (if fx (list '* fx f) f)))
                       ((%free-of f x) (setq gy (if gy (list '* gy f) f)))
                       (t (error "The equation is not separable"))))
               (let* ((gint (integrate (simplify (list '/ 1 (or gy 1))) yy)) (fint (integrate (simplify (or fx 1)) x))
                      (sols (solve (list (list '= gint (list '+ fint 'c1))) yy)))
                 (unless sols (error "Cannot solve the separated equation for ~S" y))
                 (mapcar (lambda (s) (simplify (cdr (car s)))) sols))))
            (t (error "Cannot solve this differential equation (linear with constant coefficients, first-order linear and separable equations are supported)"))))))

(defun dsolve (eqs y x)
  "Solutions of the ordinary differential equation in EQS for the function Y of X. The function is written (y x) and derivatives (diff (y x) x) and (diff (y x) x n).
EQS is an equation (= lhs rhs) or an expression equal to zero, or a list of that equation followed by initial conditions (= (y a) v), (= (diff (y a) x n) v).
Returns a list of expressions for y(x), with integration constants C1, C2, ...; initial conditions determine the constants.
Handles linear equations with constant rational coefficients (any order, polynomial * exp * sin/cos forcing), first-order linear and first-order separable equations."
  (let* ((list (if (and (consp eqs) (consp (car eqs)) (not (symbolp (car eqs)))) eqs (list eqs)))
         (ode (car list)) (ics (cdr list)) (e (%eq->expr ode))
         (general (let ((g (%dsolve-general e y x))) (if (and (consp g) (listp (car g)) (not (symbolp (car g)))) g (list g))))
         (out nil))
    (dolist (gsol general)
      (unless (%verify-ode gsol e y x) (error "Internal check failed: the candidate solution ~S does not satisfy the equation" gsol))
      (let* ((consts (sort (remove-if-not (lambda (s) (and (symbolp s) (char= (char (symbol-name s) 0) #\C) (> (length (symbol-name s)) 1)
                                                            (every #'digit-char-p (subseq (symbol-name s) 1))))
                                          (%expr-free-symbols gsol))
                           #'string< :key #'symbol-name))
             (sols (if ics
                       (let ((eqs (mapcar (lambda (ic)
                                            (multiple-value-bind (pt ord v) (%ode-ic-parse ic y x)
                                              (let ((d gsol)) (dotimes (i ord) (setq d (differentiate d x)))
                                                (list '- (substitute-expr d x pt) v))))
                                          ics)))
                         (let ((s (if consts (solve eqs consts) (if (every (lambda (q) (%sc-zero-p q)) eqs) (list nil) nil))))
                           (mapcar (lambda (sol) (%apply-sol gsol sol)) s)))
                       (list gsol))))
        (dolist (s sols) (push s out))))
    (nreverse out)))

;;; ---- recurrences --------------------------------------------------------------------------------------------------

(defun %rec-shift (z a n)
  "K if Z is (A (+ N K)) or (A N), else NIL."
  (and (consp z) (eq (car z) a) (= (length z) 2)
       (let ((d (simplify (list '- (cadr z) n)))) (and (integerp d) d))))

(defun %rec-parse (e a n)
  "Returns (values coefficients forcing) for the linear recurrence E = 0: COEFFS c0, c1, ... multiplying a(n), a(n+1), ... after shifting so the lowest shift is 0."
  (let ((shifts nil))
    (labels ((walk (z) (when (consp z) (let ((s (%rec-shift z a n))) (if s (pushnew s shifts) (mapc #'walk (cdr z)))))))
      (walk e))
    (when (null shifts) (error "No ~S(~S) terms in the recurrence" a n))
    (let* ((lo (reduce #'min shifts)) (hi (reduce #'max shifts)) (syms (loop for k from 0 to (- hi lo) collect (%fresh-sym "E" k)))
           (ee (%walk-replace e (lambda (z) (let ((s (%rec-shift z a n))) (and s (list (nth (- s lo) syms)))))))
           (cs (mapcar (lambda (s) (simplify (differentiate ee s))) syms))
           (g (simplify (let ((zz ee)) (dolist (s syms zz) (setq zz (substitute-expr zz s 0)))))))
      (unless (and (every #'rationalp cs) (every (lambda (c) (every (lambda (s) (%free-of c s)) syms)) cs)
                   (every (lambda (s) (%free-of (differentiate ee s) s)) syms))
        (error "RSOLVE handles linear recurrences with constant rational coefficients"))
      (values cs (simplify (list '- g)) lo))))

(defun %rec-forcing-groups (f n)
  "Group F's additive terms as poly(n) * base^n: returns a list of (base poly)."
  (let ((groups nil))
    (dolist (term (let ((e (expand f))) (if (and (consp e) (eq (car e) '+)) (cdr e) (list e))))
      (unless (eql term 0)
        (let ((base 1) (poly 1))
          (dolist (fct (%factors-of term))
            (cond ((%free-of fct n) (setq poly (list '* poly fct)))
                  ((and (consp fct) (eq (car fct) 'expt) (equal (caddr fct) n) (%free-of (cadr fct) n)) (setq base (simplify (list '* base (cadr fct)))))
                  ((%poly-in-p fct n) (setq poly (list '* poly fct)))
                  (t (error "Cannot handle the forcing term ~S" term))))
          (let ((cell (assoc base groups :test #'equal)))
            (unless cell (setq cell (list base 0)) (push cell groups))
            (setf (second cell) (simplify (list '+ (second cell) poly)))))))
    (nreverse groups)))

(defun %rec-particular (cs f n roots)
  (let ((total nil))
    (dolist (g (%rec-forcing-groups f n))
      (destructuring-bind (base poly) g
        (unless (rationalp base) (error "RSOLVE needs a rational base in the forcing term"))
        (let* ((m (%root-multiplicity roots base 0)) (d (or (poly-exponent poly n) 0)) (unk nil)
               (q (simplify (cons '+ (loop for j from 0 to d collect (let ((s (%fresh-sym "P" j))) (push s unk) (list '* s (list 'expt n j)))))))
               (u (simplify (list '* (list 'expt n m) q)))
               (lhs (expand (cons '+ (let ((k -1)) (mapcar (lambda (c) (setq k (+ k 1)) (list '* c (list 'expt base k) (substitute-expr u n (list '+ n k)))) cs)))))
               (sol (%gather-unknown-unknowns unk (poly-coefficient-list (expand (list '- lhs poly)) n))))
          (push (simplify (list '* (list 'expt base n) (%apply-sol u sol))) total))))
    (simplify (cons '+ (nreverse total)))))

(defun %rec-homogeneous (roots n)
  (let ((terms nil) (k 0))
    (dolist (rt roots)
      (destructuring-bind (kind al be m) rt
        (dotimes (j m)
          (if (eq kind :real)
              (push (list '* (%const-sym (incf k)) (list 'expt n j) (list 'expt al n)) terms)
              (let* ((rho (simplify (list 'sqrt (list '+ (list 'expt al 2) (list 'expt be 2)))))
                     (theta (cond ((and (numberp al) (zerop al)) (list '* 1/2 'pi))
                                  ((and (numberp al) (> al 0)) (list 'atan (list '/ be al)))
                                  (t (list '+ 'pi (list 'atan (list '/ be al)))))))
                (push (list '* (list 'expt n j) (list 'expt rho n)
                            (list '+ (list '* (%const-sym (incf k)) (list 'cos (list '* n theta))) (list '* (%const-sym (incf k)) (list 'sin (list '* n theta)))))
                      terms))))))
    (nreverse terms)))

(defun %verify-rec (sol e a n)
  (let ((consts (remove n (%expr-free-symbols sol))) (checked 0))
    (dolist (nv '(3 5 7))
      (let* ((v 0.6) (binds (cons (cons n nv) (mapcar (lambda (c) (setq v (+ v 0.45)) (cons c v)) consts)))
             (r (handler-case
                    (evaluate-expr (%walk-replace e (lambda (z) (let ((s (%rec-shift z a n))) (and s (list (substitute-expr sol n (+ nv s))))))) binds)
                  (error () nil))))
        (when r (setq checked (+ checked 1)) (when (> (abs r) 1e-6) (return-from %verify-rec nil)))))
    (> checked 0)))

(defun rsolve (eqs a n)
  "Solutions of the linear recurrence with constant rational coefficients in EQS for the sequence A of N, written (a n), (a (+ n 1)), ...  EQS is an equation, or a list
of the recurrence followed by initial conditions (= (a 3) v). Returns a list of closed-form expressions in N, with constants C1, C2, ... determined by any initial conditions.
Handles repeated and complex characteristic roots and forcing terms polynomial(n) * r^n."
  (let* ((list (if (and (consp eqs) (consp (car eqs)) (not (symbolp (car eqs)))) eqs (list eqs)))
         (e (%eq->expr (car list))) (ics (cdr list)))
    (multiple-value-bind (cs f lo) (%rec-parse e a n)
      (declare (ignore lo))
      (let* ((roots (%char-roots cs)) (hom (%rec-homogeneous roots n))
             (gsol (simplify (cons '+ (append hom (if (eql f 0) nil (list (%rec-particular cs f n roots))))))))
        (unless (%verify-rec gsol e a n) (error "Internal check failed: the candidate solution ~S does not satisfy the recurrence" gsol))
        (let ((consts (sort (remove-if-not (lambda (s) (and (symbolp s) (char= (char (symbol-name s) 0) #\C) (> (length (symbol-name s)) 1)
                                                             (every #'digit-char-p (subseq (symbol-name s) 1))))
                                           (%expr-free-symbols gsol))
                            #'string< :key #'symbol-name)))
          (if ics
              (let ((eqs2 (mapcar (lambda (ic) (list '- (substitute-expr gsol n (cadr (cadr ic))) (caddr ic))) ics)))
                (mapcar (lambda (sol) (%apply-sol gsol sol)) (if consts (solve eqs2 consts) (list nil))))
              (list gsol)))))))

(defun recurrence-table (eqs a n nmin nmax)
  "The values A(NMIN) .. A(NMAX) of the sequence defined by the recurrence in EQS, a list of one equation (= (a (+ n k)) rhs) (the left side a single term) and initial conditions (= (a i) v).
Returns a list of numbers (or expressions)."
  (let* ((rec (find-if (lambda (q) (%rec-shift (cadr q) a n)) eqs))
         (ics (remove rec eqs)) (k (%rec-shift (cadr rec) a n)) (table (make-hash-table :test #'eql)))
    (unless rec (error "RECURRENCE-TABLE needs an equation of the form (= (a (+ n k)) ...)"))
    (dolist (ic ics) (setf (gethash (simplify (cadr (cadr ic))) table) (simplify (caddr ic))))
    (labels ((val (m)
               (multiple-value-bind (v found) (gethash m table)
                 (if found v
                     (progn
                       (when (< m 0) (error "No value for ~S(~D)" a m))
                       (let* ((nn (- m k)) (r (%walk-replace (caddr rec) (lambda (z) (let ((s (%rec-shift z a n))) (and s (list (val (+ nn s))))))))
                              (r (simplify (substitute-expr r n nn))))
                         (setf (gethash m table) r)))))))
      (loop for m from nmin to nmax collect (val m)))))
