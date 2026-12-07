;;;; 85-limit.lisp -- LIMIT (design: docs/design/symbolic.md, S3).
;;;;
;;;; Every limit is reduced to t -> 0+ of an expression in the variable: x -> a+ is x = a + t, x -> a- is x = a - t, x -> +infinity is
;;;; x = 1/t, x -> -infinity is x = -1/t.  The expression is first expanded as a series in t (the leading term decides).  If that is not
;;;; possible (logarithms, exp(1/t), ...), the limits of its parts are combined with infinity arithmetic, and the indeterminate forms
;;;; 0*inf, 0/0 and inf/inf are resolved with L'Hopital's rule.  Extended values: a finite expression, :INF, :-INF, :ZERO+, :ZERO- (a
;;;; zero approached from one side), :OSC (bounded and oscillating), :DNE, and :FAIL (undecided).

(in-package :cl)

(defvar *lim-hop* 0 "Depth of nested applications of L'Hopital's rule.")

(defun %ext-zero-p (v) (or (eq v :zero+) (eq v :zero-) (and (numberp v) (zerop v))))
(defun %ext-inf-p (v) (or (eq v :inf) (eq v :-inf)))
(defun %num-sign (v)
  (let ((x (cond ((realp v) v) ((keywordp v) nil) (t (handler-case (evaluate-expr v nil) (error () nil))))))
    (and (realp x) (cond ((> x 0) 1) ((< x 0) -1) (t 0)))))
(defun %ext-sign (v) (case v (:inf 1) (:-inf -1) (:zero+ 1) (:zero- -1) (t (and (not (keywordp v)) (%num-sign v)))))

(defun %ext+ (a b)
  (cond ((or (eq a :fail) (eq b :fail)) :fail)
        ((or (eq a :dne) (eq b :dne)) :dne)
        ((and (%ext-inf-p a) (%ext-inf-p b)) (if (eq a b) a :fail))
        ((%ext-inf-p a) a)
        ((%ext-inf-p b) b)
        ((or (eq a :osc) (eq b :osc)) :osc)
        ((and (%ext-zero-p a) (%ext-zero-p b)) (if (eq a b) a 0))
        ((%ext-zero-p a) b)
        ((%ext-zero-p b) a)
        (t (%sc+ a b))))

(defun %ext* (a b)
  (cond ((or (eq a :fail) (eq b :fail)) :fail)
        ((or (eq a :dne) (eq b :dne)) :dne)
        ((or (eq a :osc) (eq b :osc))
         (let ((o (if (eq a :osc) b a)))
           (cond ((%ext-zero-p o) 0) ((%ext-inf-p o) :dne) (t :osc))))
        ((or (and (%ext-zero-p a) (%ext-inf-p b)) (and (%ext-zero-p b) (%ext-inf-p a))) :fail)
        ((or (%ext-inf-p a) (%ext-inf-p b))
         (let ((sa (%ext-sign a)) (sb (%ext-sign b)))
           (if (and sa sb (not (zerop sa)) (not (zerop sb))) (if (> (* sa sb) 0) :inf :-inf) :fail)))
        ((or (%ext-zero-p a) (%ext-zero-p b))
         (let* ((z (if (%ext-zero-p a) a b)) (o (if (%ext-zero-p a) b a)) (so (%ext-sign o)) (sz (%ext-sign z)))
           (cond ((or (null so) (zerop so) (null sz) (zerop sz)) 0) ((> (* sz so) 0) :zero+) (t :zero-))))
        (t (%sc* a b))))

(defun %ext-pow (v p)
  "V raised to the power P (a number, or an expression free of the variable)."
  (cond ((member v '(:fail :dne)) v)
        ((eq v :osc) (if (and (realp p) (> p 0)) :osc :fail))
        ((not (realp p)) (if (and (not (keywordp v)) (eql (%num-sign v) 1)) (simplify (list 'expt v p)) :fail))
        ((= p 0) 1)
        ((integerp p)
         (case v
           (:inf (if (> p 0) :inf :zero+))
           (:-inf (if (> p 0) (if (evenp p) :inf :-inf) (if (evenp p) :zero+ :zero-)))
           (:zero+ (if (> p 0) :zero+ :inf))
           (:zero- (if (> p 0) (if (evenp p) :zero+ :zero-) (if (evenp p) :inf :-inf)))
           (t (cond ((%ext-zero-p v) (if (> p 0) 0 :fail)) (t (%sc-expt v p))))))
        (t (case v
             (:inf (if (> p 0) :inf :zero+))
             (:zero+ (if (> p 0) :zero+ :inf))
             ((:-inf :zero-) :fail)
             (t (cond ((%ext-zero-p v) (if (> p 0) 0 :fail))
                      ((eql (%num-sign v) 1) (simplify (list 'expt v p)))
                      (t :fail)))))))

(defun %ext-inv (v) (if (eq v :osc) :dne (%ext-pow v -1)))

(defun %ext-fn (fname v)
  (cond ((member v '(:fail :dne)) v)
        ((eq v :osc) :fail)
        (t (case fname
             (exp (case v (:inf :inf) (:-inf :zero+) ((:zero+ :zero-) 1) (t (simplify (list 'exp v)))))
             (log (case v (:inf :inf) (:zero+ :-inf) ((:-inf :zero-) :fail)
                    (t (cond ((%ext-zero-p v) :fail) ((eql (%num-sign v) 1) (simplify (list 'log v))) (t :fail)))))
             (atan (case v (:inf (list '* 1/2 'pi)) (:-inf (list '* -1/2 'pi)) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'atan v)))))
             (tanh (case v (:inf 1) (:-inf -1) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'tanh v)))))
             (sinh (case v (:inf :inf) (:-inf :-inf) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'sinh v)))))
             (cosh (case v ((:inf :-inf) :inf) ((:zero+ :zero-) 1) (t (simplify (list 'cosh v)))))
             (erf (case v (:inf 1) (:-inf -1) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'erf v)))))
             (erfc (case v (:inf :zero+) (:-inf 2) (t (simplify (list 'erfc v)))))
             (sin (case v ((:inf :-inf) :osc) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'sin v)))))
             (cos (case v ((:inf :-inf) :osc) ((:zero+ :zero-) 1) (t (simplify (list 'cos v)))))
             (tan (case v ((:inf :-inf) :osc) (:zero+ :zero+) (:zero- :zero-) (t (simplify (list 'tan v)))))
             ((asin acos) (cond ((not (keywordp v)) (simplify (list fname v)))
                                ((member v '(:zero+ :zero-)) (if (eq fname 'asin) v (simplify (list 'acos 0))))
                                (t :fail)))
             (t :fail)))))

;;; ---- series fast path ---------------------------------------------------------------------------------------------

(defun %lim-from-term (e c)
  (cond ((> e 0) (let ((s (%num-sign c))) (cond ((null s) 0) ((> s 0) :zero+) ((< s 0) :zero-) (t 0))))
        ((= e 0) (simplify c))
        (t (let ((s (%num-sign c))) (cond ((or (null s) (zerop s)) :fail) ((> s 0) :inf) (t :-inf))))))

(defun %lim-series (f var)
  (dolist (n '(1 3 6 10) :fail)
    (let ((p (handler-case (%series-ps f var n) (error () (return :fail)))))
      (let ((tm (first (pseries-terms p))))
        (when (and tm (%ord< (car tm) n)) (return (%lim-from-term (car tm) (cdr tm))))))))

;;; ---- structural evaluation with L'Hopital's rule ------------------------------------------------------------------

(defun %inverse-power-p (f)
  "True for a factor that is a denominator in disguise: x^-k or exp(-g)."
  (and (consp f)
       (or (and (eq (car f) 'expt) (realp (caddr f)) (< (caddr f) 0))
           (and (eq (car f) 'exp) (consp (cadr f)) (eq (car (cadr f)) '*) (realp (cadr (cadr f))) (< (cadr (cadr f)) 0)))))

(defun %lim-lhopital (factors vals var)
  "Resolve 0 * inf by rewriting the product as a quotient N/D and taking N'/D'."
  (let ((zs nil) (is nil) (fs nil))
    (loop for f in factors for v in vals
          do (cond ((%ext-zero-p v) (push f zs)) ((%ext-inf-p v) (push f is)) (t (push f fs))))
    (if (or (null zs) (null is) (> *lim-hop* 6))
        :fail
        (let* ((z (simplify (cons '* (reverse zs)))) (i (simplify (cons '* (reverse is))))
               (rest-val (if fs (%lim0 (simplify (cons '* (reverse fs))) var) 1))
               (a (cons i (simplify (list 'expt z -1)))) (b (cons z (simplify (list 'expt i -1))))
               (tries (if (some #'%inverse-power-p zs) (list a b) (if (some #'%inverse-power-p is) (list b a) (list a b)))))
          (dolist (nd tries :fail)
            (let ((r (handler-case
                         (let ((*lim-hop* (+ *lim-hop* 1)))
                           (%lim0 (simplify (list '/ (differentiate (car nd) var) (differentiate (cdr nd) var))) var))
                       (error () :fail))))
              (unless (member r '(:fail :dne :osc)) (return (%ext* r rest-val)))))))))

(defun %lim-combine-logs (terms)
  "Replace the logarithm terms c*log(a) of a sum by one logarithm (integer c only); NIL if there are fewer than two."
  (let ((logs nil) (others nil))
    (dolist (tm terms)
      (cond ((and (consp tm) (eq (car tm) 'log)) (push (cons 1 (cadr tm)) logs))
            ((and (consp tm) (eq (car tm) '*) (= (length tm) 3) (integerp (cadr tm)) (consp (caddr tm)) (eq (car (caddr tm)) 'log))
             (push (cons (cadr tm) (cadr (caddr tm))) logs))
            (t (push tm others))))
    (and (cdr logs)
         (cons '+ (cons (list 'log (simplify (cons '* (mapcar (lambda (c) (list 'expt (cdr c) (car c))) logs)))) (nreverse others))))))

(defun %lim-struct (f var)
  (if (atom f)
      (if (eq f var) :zero+ f)
      (case (car f)
        (+ (let ((r (reduce #'%ext+ (mapcar (lambda (x) (%lim0 x var)) (cdr f)))))
             (if (eq r :fail)
                 (let ((c (%lim-combine-logs (cdr f)))) (if c (%lim0 (simplify c) var) :fail))
                 r)))
        (* (let* ((vals (mapcar (lambda (x) (%lim0 x var)) (cdr f))) (r (reduce #'%ext* vals)))
             (if (eq r :fail) (or (%lim-lhopital (cdr f) vals var) :fail) r)))
        (/ (%lim0 (simplify f) var))
        (expt (if (%free-of (caddr f) var)
                  (%ext-pow (%lim0 (cadr f) var) (caddr f))
                  (%lim0 (simplify (list 'exp (list '* (caddr f) (list 'log (cadr f))))) var)))
        (sqrt (%ext-pow (%lim0 (cadr f) var) 1/2))
        ((exp log atan tanh sinh cosh sin cos tan asin acos erf erfc) (%ext-fn (car f) (%lim0 (cadr f) var)))
        (t :fail))))

(defun %lim0 (f var)
  "The extended limit of F as VAR -> 0+."
  (cond ((%free-of f var) (if (and (numberp f) (zerop f)) 0 f))
        (t (let ((s (%lim-series f var))) (if (eq s :fail) (%lim-struct f var) s)))))

(defun %lim-result (v expr)
  (case v
    (:inf 'infinity)
    (:-inf (list '- 'infinity))
    ((:zero+ :zero-) 0)
    ((:dne :osc) 'indeterminate)
    (:fail (error "Cannot determine the limit of ~S" expr))
    (t (simplify v))))

(defun limit (expr var point &key direction)
  "The limit of EXPR as VAR approaches POINT: a number or expression, INFINITY, (- INFINITY), or INDETERMINATE when there is no limit.
POINT may be INFINITY or (- INFINITY).  At a finite point DIRECTION :above, :below or NIL (both sides; they must agree) selects the side.
Series expansion decides most limits; logarithms, exponentials of divergent arguments and indeterminate forms use L'Hopital's rule."
  (let* ((e (simplify expr)) (p (simplify point))
         (side (lambda (sub) (%lim-result (let ((*lim-hop* 0)) (%lim0 (simplify (substitute-expr e var sub)) var)) e))))
    (cond ((%free-of e var) e)
          ((eq p 'infinity) (funcall side (list 'expt var -1)))
          ((or (eq p '-infinity) (equal p '(* -1 infinity))) (funcall side (list '- (list 'expt var -1))))
          ((eq direction :above) (funcall side (list '+ p var)))
          ((eq direction :below) (funcall side (list '- p var)))
          (t (let ((r1 (funcall side (list '+ p var))) (r2 (funcall side (list '- p var))))
               (if (equal r1 r2) r1 'indeterminate))))))
