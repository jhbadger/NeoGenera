;;;; 81-identities.lisp -- identity rules for the symbolic layer, written with the rewrite engine of 81-rewrite.lisp, and FULL-SIMPLIFY.
;;;;
;;;; SIMPLIFY stays purely algebraic.  FULL-SIMPLIFY applies the rule list *IDENTITY-RULES* (exp(a) exp(b) = exp(a+b), sin^2 + cos^2 = 1,
;;;; cosh^2 - sinh^2 = 1, parity of sin, tan and cos, ...) to the expression, to its expansion and to its combination over a common denominator, and
;;;; returns the smallest result.

(in-package :cl)

(defun %neg-number-p (b v) (let ((c (cdr (assoc v b)))) (and (realp c) (< c 0))))

(defun %odd-rule (fn)
  (make-rule (list fn (list '* '?c '??r)) (list :call (lambda (b) (list '* -1 (list fn (simplify (cons '* (cons (- (cdr (assoc '?c b))) (cdr (assoc '??r b)))))))))
             :when (lambda (b) (%neg-number-p b '?c))))

(defvar *identity-rules*
  (list
   ;; exponentials
   (make-rule '(* (exp ?a) (exp ?b) ??r) '(* (exp (+ ?a ?b)) ??r))
   (make-rule '(expt (exp ?a) ?n) '(exp (* ?n ?a)))
   ;; Pythagorean identities, with and without a common coefficient
   (make-rule '(+ (expt (sin ?x) 2) (expt (cos ?x) 2) ??r) '(+ 1 ??r))
   (make-rule '(+ (* ?c (expt (sin ?x) 2)) (* ?c (expt (cos ?x) 2)) ??r) '(+ ?c ??r))
   (make-rule '(+ (expt (cosh ?x) 2) (* -1 (expt (sinh ?x) 2)) ??r) '(+ 1 ??r))
   (make-rule '(+ 1 (* -1 (expt (sin ?x) 2)) ??r) '(+ (expt (cos ?x) 2) ??r))
   (make-rule '(+ 1 (* -1 (expt (cos ?x) 2)) ??r) '(+ (expt (sin ?x) 2) ??r))
   (make-rule '(+ (expt (cos ?x) 2) -1 ??r) '(+ (* -1 (expt (sin ?x) 2)) ??r))
   (make-rule '(+ (expt (sin ?x) 2) -1 ??r) '(+ (* -1 (expt (cos ?x) 2)) ??r))
   ;; parity
   (make-rule '(sin (* -1 ?x)) '(* -1 (sin ?x)))
   (make-rule '(tan (* -1 ?x)) '(* -1 (tan ?x)))
   (make-rule '(cos (* -1 ?x)) '(cos ?x))
   (make-rule '(cos (* ?c ??r)) (list :call (lambda (b) (list 'cos (simplify (cons '* (cons (- (cdr (assoc '?c b))) (cdr (assoc '??r b))))))))
              :when (lambda (b) (%neg-number-p b '?c)))
   (%odd-rule 'sin) (%odd-rule 'tan)
   ;; tan as a quotient is left alone; a ratio sin/cos folds back
   (make-rule '(* (sin ?x) (expt (cos ?x) -1) ??r) '(* (tan ?x) ??r))
   ;; log of a product of positives is not simplified (it needs assumptions)
   )
  "The rewrite rules of FULL-SIMPLIFY.")

(defun %apply-identities (e)
  (handler-case (replace-repeated e *identity-rules* :normalize #'simplify :limit 60) (error () e)))

(defun full-simplify (expr)
  "EXPR simplified with SIMPLIFY and the identity rules (exp(a) exp(b) = exp(a+b), sin^2 + cos^2 = 1, cosh^2 - sinh^2 = 1, 1 - sin^2 = cos^2, parity),
tried on the expression as it is, expanded, and combined over a common denominator; the smallest result is returned."
  (let* ((e (simplify expr))
         (cands (list e
                      (handler-case (expand e) (error () e))
                      (handler-case (let ((tg (together e))) (if (and (consp tg) (eq (car tg) '/)) tg e)) (error () e))))
         (best nil))
    (dolist (c cands)
      (let ((r (%apply-identities c)))
        (when (or (null best) (< (%tree-size r) (%tree-size best))) (setq best r))))
    best))

;;; ---- trig-expand and trig-reduce ----------------------------------------------------------------------------------

(defun %te-split (u)
  "Split the angle U into (values a b) with U = a + b: the first term of a sum, or x and (n-1) x for U = n x with an integer n > 1; NIL otherwise."
  (cond ((and (consp u) (eq (car u) '+) (cddr u)) (values (cadr u) (simplify (cons '+ (cddr u)))))
        ((and (consp u) (eq (car u) '*) (integerp (cadr u)) (> (cadr u) 1))
         (let ((x (simplify (cons '* (cddr u))))) (values x (simplify (list '* (- (cadr u) 1) x)))))
        (t nil)))

(defun %te-fn (fn u)
  (if (and (consp u) (eq (car u) '*) (realp (cadr u)) (< (cadr u) 0))
      (let ((pos (%te-fn fn (simplify (list '- u))))) (if (member fn '(cos cosh)) pos (list '* -1 pos)))
      (multiple-value-bind (a b) (%te-split u)
        (if (null a)
            (list fn u)
            (flet ((f (g x) (%te-fn g x)))
              (ecase fn
                (sin (list '+ (list '* (f 'sin a) (f 'cos b)) (list '* (f 'cos a) (f 'sin b))))
                (cos (list '- (list '* (f 'cos a) (f 'cos b)) (list '* (f 'sin a) (f 'sin b))))
                (tan (let ((ta (f 'tan a)) (tb (f 'tan b))) (list '/ (list '+ ta tb) (list '- 1 (list '* ta tb)))))
                (sinh (list '+ (list '* (f 'sinh a) (f 'cosh b)) (list '* (f 'cosh a) (f 'sinh b))))
                (cosh (list '+ (list '* (f 'cosh a) (f 'cosh b)) (list '* (f 'sinh a) (f 'sinh b))))))))))

(defun trig-expand (expr)
  "EXPR with sin, cos, tan, sinh and cosh of sums and of integer multiples expanded into functions of the single terms: sin(a+b) = sin a cos b + cos a sin b, cos(2x) = cos^2 x - sin^2 x, ... The result is multiplied out."
  (labels ((walk (e)
             (cond ((atom e) e)
                   ((member (car e) '(sin cos tan sinh cosh))
                    (%te-fn (car e) (simplify (walk (cadr e)))))
                   (t (cons (car e) (mapcar #'walk (cdr e)))))))
    (let ((r (expand (walk (simplify expr)))))
      (handler-case (expand (%apply-identities r)) (error () r)))))

(defun %tr-combine (a b)
  "The product of the trig calls A and B (sin or cos) as a list of (coefficient . call)."
  (let* ((fa (car a)) (fb (car b)) (u (cadr a)) (v (cadr b))
         (sum (simplify (list '+ u v))) (dif (simplify (list '- u v))))
    (cond ((and (eq fa 'sin) (eq fb 'sin)) (list (cons 1/2 (list 'cos dif)) (cons -1/2 (list 'cos sum))))
          ((and (eq fa 'cos) (eq fb 'cos)) (list (cons 1/2 (list 'cos dif)) (cons 1/2 (list 'cos sum))))
          ((and (eq fa 'sin) (eq fb 'cos)) (list (cons 1/2 (list 'sin sum)) (cons 1/2 (list 'sin dif))))
          (t (list (cons 1/2 (list 'sin sum)) (cons 1/2 (list 'sin (simplify (list '- dif)))))))))

(defun %tr-product (trigs)
  (cond ((null trigs) (list (cons 1 nil)))
        ((null (cdr trigs)) (list (cons 1 (car trigs))))
        (t (let ((out nil))
             (dolist (c (%tr-combine (car trigs) (cadr trigs)))
               (dolist (r (%tr-product (cons (cdr c) (cddr trigs)))) (push (cons (* (car c) (car r)) (cdr r)) out)))
             (nreverse out)))))

(defun trig-reduce (expr)
  "EXPR with products and integer powers of sin and cos turned into sums of sines and cosines of sums and differences of the angles: sin^2 x = 1/2 - cos(2x)/2, sin x cos x = sin(2x)/2."
  (let ((terms (%terms-of (simplify expr))) (out nil))
    (dolist (term terms)
      (let ((trigs nil) (rest nil))
        (dolist (f (%factors-of term))
          (cond ((and (consp f) (member (car f) '(sin cos)) (= (length f) 2)) (push f trigs))
                ((and (consp f) (eq (car f) 'expt) (integerp (caddr f)) (> (caddr f) 0) (consp (cadr f)) (member (car (cadr f)) '(sin cos)))
                 (dotimes (i (caddr f)) (push (cadr f) trigs)))
                (t (push f rest))))
        (let ((c (simplify (cons '* (reverse rest)))))
          (dolist (r (%tr-product (reverse trigs)))
            (push (list '* c (car r) (or (cdr r) 1)) out)))))
    (let ((r (simplify (cons '+ (nreverse out)))))
      (simplify (expand (handler-case (%apply-identities r) (error () r)))))))
