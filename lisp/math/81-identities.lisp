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
