;;;; rewrite-tests.lisp -- pattern matching and rewrite rules (phase S1 of the symbolic layer).

(in-package :cl)

(defun %rw-t-b (pattern expr) (multiple-value-bind (b ok) (pattern-match pattern expr) (and ok (or b :empty))))
(defun %rw-t-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))
(defun %rw-t-square (b) (let ((v (pattern-binding '?x b))) (list '* v v)))

(deftest rewrite-match-basics
  (is-equal :empty (%rw-t-b '(f 1 2) '(f 1 2)))
  (is-equal nil (%rw-t-b '(f 1 2) '(f 1 3)))
  (is-equal '(1 2) (let ((b (pattern-match '(f ?x ?y) '(f 1 2)))) (list (pattern-binding '?x b) (pattern-binding '?y b))))
  (is-equal :empty (%rw-t-b '(f ?_ ?_) '(f 1 2)))                      ; anonymous variables bind nothing
  (is (%rw-t-b '(f ?x ?x) '(f 7 7)))
  (is-equal nil (%rw-t-b '(f ?x ?x) '(f 7 8)))                          ; a repeated variable must match equal values
  (is-equal nil (%rw-t-b '(f ?x) '(g 1)))
  (is-equal nil (%rw-t-b '(f ?x) '(f 1 2)))                             ; arity matters
  (is-equal '(sin) (let ((b (pattern-match '(?h ?x) '(sin y)))) (list (pattern-binding '?h b))))   ; head variable
  (is (expr-match-p '(f 1) '(f ?x)))
  (is (not (expr-match-p 5 '(f ?x)))))

(deftest rewrite-match-constraints
  (is (%rw-t-b '(f (:test ?x numberp)) '(f 3)))
  (is-equal nil (%rw-t-b '(f (:test ?x numberp)) '(f y)))
  (is (%rw-t-b '(f (:or 1 2)) '(f 2)))
  (is-equal nil (%rw-t-b '(f (:or 1 2)) '(f 3)))
  (is (%rw-t-b '(f (:and ?x (:test ?_ symbolp))) '(f y)))
  (is (%rw-t-b '(f (:not 1)) '(f 2)))
  (is-equal nil (%rw-t-b '(f (:not 1)) '(f 1))))

(deftest rewrite-match-sequences
  (let ((b (pattern-match '(f ??a 3 ??b) '(f 1 2 3 4 5))))
    (is-equal '(1 2) (pattern-binding '??a b))
    (is-equal '(4 5) (pattern-binding '??b b)))
  (is-equal '(nil) (list (pattern-binding '??x (pattern-match '(f ??x) '(f)))))
  (is-equal '(1 2 3) (pattern-binding '??x (pattern-match '(f ??x) '(f 1 2 3))))
  (is-equal nil (%rw-t-b '(f ??a 9) '(f 1 2 3)))
  ;; backtracking: the first split that works wins
  (let ((b (pattern-match '(f ??a ?x ??b) '(f 1 2 3))))
    (is-equal '(nil 1 (2 3)) (list (pattern-binding '??a b) (pattern-binding '?x b) (pattern-binding '??b b)))))

(deftest rewrite-match-orderless
  (is-equal '(y) (list (pattern-binding '?a (pattern-match '(+ x ?a) '(+ y x)))))
  (is-equal '(y) (list (pattern-binding '?a (pattern-match '(+ x ?a) '(+ x y))))) ; x matches literally, y is left over
  (is-equal nil (%rw-t-b '(+ x ?a) '(+ y z)))
  ;; a flat head lets the last bare variable absorb several arguments
  (let ((b (pattern-match '(+ ?a ?b) '(+ x y z))))
    (is-equal 'x (pattern-binding '?a b))
    (is-equal '(+ y z) (pattern-binding '?b b)))
  (is-equal nil (%rw-t-b '(f ?a ?b) '(f 1 2 3)))                       ; f is not flat
  ;; one sequence variable takes whatever is left, in the original order
  (let ((b (pattern-match '(+ (sin ?x) ??rest) '(+ a (sin 3) b))))
    (is-equal 3 (pattern-binding '?x b))
    (is-equal '(a b) (pattern-binding '??rest b)))
  (is (search "At most one" (%rw-t-error (lambda () (pattern-match '(+ ??a ??b) '(+ 1 2))))))
  ;; constraints shared across terms
  (is (%rw-t-b '(+ (* ?c ?x) (* ?d ?x)) '(+ (* 2 x) (* 3 x))))
  (is-equal nil (%rw-t-b '(+ (* ?c ?x) (* ?d ?x)) '(+ (* 2 x) (* 3 y)))))

(deftest rewrite-attributes
  (set-expr-attributes 'rw-t-op :orderless)
  (is (%rw-t-b '(rw-t-op 1 ?x) '(rw-t-op 2 1)))
  (set-expr-attributes 'rw-t-op)
  (is-equal nil (%rw-t-b '(rw-t-op 1 ?x) '(rw-t-op 2 1))))

(deftest rewrite-replace-all
  ;; one pass, top-down, no rescanning of the result
  (is-equal '(* (+ x 1) (+ x 1)) (replace-all '(* x x) '((x (+ x 1)))))
  (is-equal '(g 1 2 3) (replace-all '(f 1 2 3) '(((f ??a) (g ??a)))))   ; ??a is spliced
  (is-equal '(h (g 1) (g 2)) (replace-all '(h (f 1) (f 2)) '(((f ?x) (g ?x)))))
  (is-equal '(f 1) (replace-all '(f 1) '(((g ?x) 0))))                 ; nothing matches
  (is-equal 5 (replace-all 'a '((a 5))))
  ;; rules are tried in order
  (is-equal '(first 1) (replace-all '(f 1) '(((f ?x) (first ?x)) ((f ?x) (second ?x)))))
  ;; a single rule object, and a guard
  (is-equal '(g 1) (replace-all '(f 1) (make-rule '(f ?n) '(g ?n))))
  (let ((pos (make-rule '(f ?n) '(g ?n) :when (lambda (b) (> (pattern-binding '?n b) 0)))))
    (is-equal '(g 1) (replace-all '(f 1) pos))
    (is-equal '(f -1) (replace-all '(f -1) pos)))
  ;; (:call fn) computes the right-hand side from the bindings
  (is-equal '(* y y) (replace-all '(sq y) (list (make-rule '(sq ?x) '(:call %rw-t-square)))))
  (is (search "not bound" (%rw-t-error (lambda () (replace-all '(f 1) '(((f ?x) ?y))))))))

(deftest rewrite-replace-repeated
  (is-equal '(+ (+ (+ a a) (+ a a)) (+ (+ a a) (+ a a)))
            (replace-repeated '(double (double (double a))) '(((double ?x) (+ ?x ?x)))) )
  (is-equal 'z (replace-repeated '(f (f (f z))) '(((f ?x) ?x))))
  (is (search "fixed point" (%rw-t-error (lambda () (replace-repeated 'x '((x (f x))) :limit 20)))))
  ;; NORMALIZE runs after each rewrite: collect like terms with the existing simplifier
  (is-equal '(* 5 x)
            (replace-repeated '(+ (* 2 x) (* 3 x)) '(((+ (* ?c ?x) (* ?d ?x)) (* (+ ?c ?d) ?x))) :normalize #'simplify))
  ;; double-angle identity applied inside a larger expression
  (is-equal '(+ 1 (* 2 (sin (+ a b)) (cos (+ a b))))
            (replace-repeated '(+ 1 (sin (* 2 (+ a b)))) '(((sin (* 2 ?x)) (* 2 (sin ?x) (cos ?x)))))))

(defrules rw-t-diff
  ((d ?x ?x) 1)
  ((d (+ ?u ?v) ?x) (+ (d ?u ?x) (d ?v ?x)))
  ((d (* ?u ?v) ?x) (+ (* (d ?u ?x) ?v) (* ?u (d ?v ?x))))
  ((d (expt ?x ?n) ?x) (* ?n (expt ?x (- ?n 1))) :when (lambda (b) (numberp (pattern-binding '?n b))))
  ((d (sin ?x) ?x) (cos ?x))
  ((d (cos ?x) ?x) (* -1 (sin ?x)))
  ((d ?c ?x) 0 :when (lambda (b) (%free-of (pattern-binding '?c b) (pattern-binding '?x b)))))

(deftest rewrite-rule-sets
  ;; derivatives as a rule set agree with the hand-written DIFFERENTIATE
  (dolist (e '((expt x 3) (+ (expt x 3) (sin x)) (* x (cos x)) (+ (* 3 (expt x 2)) 7) (* (sin x) (cos x))))
    (is-equal (differentiate e 'x) (simplify (apply-rules 'rw-t-diff (list 'd e 'x) :normalize #'simplify))))
  (is-equal '(* 3 (expt x 2)) (simplify (apply-rules 'rw-t-diff '(d (expt x 3) x))))
  (is-equal 'rw-t-diff (defrules rw-t-diff ((d ?x ?x) 1) ((d ?c ?x) 0 :when (lambda (b) (%free-of (pattern-binding '?c b) (pattern-binding '?x b))))))
  (is-equal 2 (length (rule-set 'rw-t-diff)))
  (is-equal 0 (apply-rules 'rw-t-diff '(d 5 x)))
  (is (rewrite-rule-p (first (rule-set 'rw-t-diff))))
  (is (search "No rule set" (%rw-t-error (lambda () (rule-set 'rw-t-nothing))))))

(deftest rewrite-queries
  (let ((e '(+ (sin x) (* 2 (sin y)) (cos z))))
    (is-equal '((sin x) (sin y)) (expr-cases e '(sin ?_)))
    (is-equal 2 (expr-count e '(sin ?_)))
    (is-equal 3 (expr-count e '(:test ?_ symbolp)))
    (is (expr-free-p e '(tan ?_)))
    (is (not (expr-free-p e '(cos ?_))))
    (is-equal '((1) (2 2)) (expr-position e '(sin ?_)))
    (is-equal '(()) (expr-position 'a 'a))
    (is-equal '((1 1)) (expr-position '(f (g a) b) 'a))))
