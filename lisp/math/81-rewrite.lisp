;;;; 81-rewrite.lisp -- pattern matching and rewrite rules for the symbolic layer (design: docs/design/symbolic.md, phase S1).
;;;;
;;;; Patterns are Lisp forms: ?x matches one expression, ??x matches a run of arguments, ?_ and ??_ do not bind,
;;;; (:test pat fn) (:and ...) (:or ...) (:not pat) constrain.  Heads + * and or are flat and orderless.
;;;; Matching is continuation-passing: a matcher calls its continuation K with the bindings so far and returns K's
;;;; value, or NIL to backtrack.

(in-package :cl)

(defvar *expr-attributes*
  (list (list '+ :flat :orderless) (list '* :flat :orderless) (list 'and :flat :orderless) (list 'or :flat :orderless))
  "Alist (head . attributes) giving the :flat and :orderless heads used by PATTERN-MATCH.")

(defun set-expr-attributes (op &rest attrs)
  "Declare the matching attributes (:flat, :orderless) of the head OP; with none, OP becomes an ordinary head."
  (let ((cell (assoc op *expr-attributes*)))
    (if cell (setf (cdr cell) attrs) (push (cons op attrs) *expr-attributes*))
    attrs))

(defun %expr-attr-p (op attr)
  (and (symbolp op) (member attr (cdr (assoc op *expr-attributes*))) t))

(defun %pvar-p (x)
  (and (symbolp x) (let ((n (symbol-name x))) (and (> (length n) 1) (char= (char n 0) #\?)))))
(defun %seq-var-p (x)
  (and (%pvar-p x) (let ((n (symbol-name x))) (and (> (length n) 2) (char= (char n 1) #\?)))))
(defun %anon-var-p (x)
  (let ((n (symbol-name x))) (or (string= n "?_") (string= n "??_"))))

(defun %bind-var (var val b k)
  (if (%anon-var-p var)
      (funcall k b)
      (let ((cell (assoc var b)))
        (cond ((null cell) (funcall k (acons var val b)))
              ((equal (cdr cell) val) (funcall k b))
              (t nil)))))

(defun %remove-nth (list i) (append (subseq list 0 i) (nthcdr (+ i 1) list)))

(defun %pm-and (pats expr b k)
  (if (null pats)
      (funcall k b)
      (%pm (car pats) expr b (lambda (b2) (%pm-and (cdr pats) expr b2 k)))))

(defun %pm (pat expr b k)
  (cond ((%pvar-p pat) (if (%seq-var-p pat) nil (%bind-var pat expr b k)))
        ((atom pat) (and (equal pat expr) (funcall k b)))
        (t (case (car pat)
             (:and (%pm-and (cdr pat) expr b k))
             (:or (some (lambda (p) (%pm p expr b k)) (cdr pat)))
             (:not (and (not (%pm (cadr pat) expr b (lambda (b2) (declare (ignore b2)) t))) (funcall k b)))
             (:test (%pm (cadr pat) expr b (lambda (b2) (and (funcall (caddr pat) expr) (funcall k b2)))))
             (t (and (consp expr) (%pm-list pat expr b k)))))))

(defun %pm-list (pat expr b k)
  (let ((op (car pat)))
    (%pm op (car expr) b
         (lambda (b2)
           (if (and (symbolp op) (not (%pvar-p op)) (%expr-attr-p op :orderless))
               (%pm-orderless (cdr pat) (cdr expr) op b2 k)
               (%pm-ordered (cdr pat) (cdr expr) b2 k))))))

(defun %pm-ordered (pats exprs b k)
  (cond ((null pats) (and (null exprs) (funcall k b)))
        ((%seq-var-p (car pats))
         (loop for n from 0 to (length exprs)
               do (let ((r (%bind-var (car pats) (subseq exprs 0 n) b
                                      (lambda (b2) (%pm-ordered (cdr pats) (nthcdr n exprs) b2 k)))))
                    (when r (return r)))))
        ((null exprs) nil)
        (t (%pm (car pats) (car exprs) b (lambda (b2) (%pm-ordered (cdr pats) (cdr exprs) b2 k))))))

(defun %pm-orderless (pats exprs op b k)
  (let ((seqs (remove-if-not #'%seq-var-p pats))
        (singles (remove-if #'%seq-var-p pats)))
    (when (cdr seqs) (error "At most one sequence pattern is allowed in an orderless pattern: ~S" pats))
    ;; structured patterns first: they constrain the search; bare variables last (the last may absorb a flat remainder)
    (%pm-orderless-1 (append (remove-if #'%pvar-p singles) (remove-if-not #'%pvar-p singles))
                     exprs op (car seqs) b k)))

(defun %pm-orderless-1 (singles exprs op seq b k)
  (cond ((null singles)
         (cond (seq (%bind-var seq exprs b k))
               ((null exprs) (funcall k b))
               (t nil)))
        ((and (null (cdr singles)) (null seq) (%pvar-p (car singles)) (%expr-attr-p op :flat) (cdr exprs))
         (%bind-var (car singles) (cons op exprs) b k))
        (t (loop for tail on exprs for i from 0
                 do (let ((r (%pm (car singles) (car tail) b
                                  (lambda (b2) (%pm-orderless-1 (cdr singles) (%remove-nth exprs i) op seq b2 k)))))
                      (when r (return r)))))))

(defun pattern-match (pattern expr &optional bindings)
  "Match PATTERN against EXPR.  Returns (values bindings t) on success, an alist of (?var . value), or (values nil nil)."
  (let ((r (%pm pattern expr bindings (lambda (b) (cons :ok b)))))
    (if r (values (cdr r) t) (values nil nil))))

(defun pattern-binding (var bindings)
  "The value bound to the pattern variable VAR in BINDINGS."
  (cdr (assoc var bindings)))

;;; ---- rules -------------------------------------------------------------------------------------------------------

(defstruct rewrite-rule lhs rhs guard)

(defun make-rule (lhs rhs &key when)
  "A rewrite rule LHS -> RHS.  RHS is a template, or (:call fn) to compute it from the bindings; WHEN is a guard function of the bindings."
  (make-rewrite-rule :lhs lhs :rhs rhs :guard when))

(defun %coerce-rule (r)
  (cond ((rewrite-rule-p r) r)
        ((and (consp r) (consp (cdr r))) (make-rule (first r) (second r) :when (getf (cddr r) :when)))
        (t (error "Not a rewrite rule: ~S" r))))

(defvar *rule-sets* (make-hash-table :test #'eq) "Named rule sets defined by DEFRULES.")

(defun rule-set (name)
  "The list of rewrite rules named NAME by DEFRULES."
  (or (gethash name *rule-sets*) (error "No rule set named ~S" name)))

(defmacro defrules (name &body rules)
  "Define the rule set NAME.  Each rule is (lhs rhs) or (lhs rhs :when guard); lhs and rhs are quoted, guard is evaluated."
  `(progn (setf (gethash ',name *rule-sets*)
                (list ,@(mapcar (lambda (r) `(make-rule ',(first r) ',(second r) ,@(let ((g (getf (cddr r) :when))) (and g (list :when g))))) rules)))
          ',name))

(defun %rule-list (rules)
  (cond ((rewrite-rule-p rules) (list rules))
        ((and rules (symbolp rules)) (rule-set rules))
        (t (mapcar #'%coerce-rule rules))))

(defun %instantiate (tmpl b)
  (cond ((%pvar-p tmpl)
         (let ((cell (assoc tmpl b)))
           (if cell (cdr cell) (error "Pattern variable ~S is not bound in the rule right-hand side" tmpl))))
        ((atom tmpl) tmpl)
        (t (let ((out nil))
             (dolist (x tmpl)
               (if (%seq-var-p x)
                   (let ((cell (assoc x b)))
                     (unless cell (error "Pattern variable ~S is not bound in the rule right-hand side" x))
                     (dolist (y (cdr cell)) (push y out)))
                   (push (%instantiate x b) out)))
             (nreverse out)))))

(defun %apply-rule (rule expr)
  (let* ((guard (rewrite-rule-guard rule))
         (r (%pm (rewrite-rule-lhs rule) expr nil
                 (lambda (b) (and (or (null guard) (funcall guard b)) (cons :ok b))))))
    (if r
        (let ((rhs (rewrite-rule-rhs rule)))
          (values (if (and (consp rhs) (eq (car rhs) :call)) (funcall (cadr rhs) (cdr r)) (%instantiate rhs (cdr r))) t))
        (values nil nil))))

(defun %replace-all (expr rules norm)
  (dolist (r rules (if (atom expr) expr (cons (car expr) (mapcar (lambda (x) (%replace-all x rules norm)) (cdr expr)))))
    (multiple-value-bind (v ok) (%apply-rule r expr)
      (when ok (return (if norm (funcall norm v) v))))))

(defun replace-all (expr rules &key normalize)
  "One top-down pass: each subexpression is rewritten by the first rule that matches it, and the result is not rescanned.
RULES is a list of rules, a rule set name or one rule; NORMALIZE, if given, is applied to every rewritten result."
  (%replace-all expr (%rule-list rules) normalize))

(defun replace-repeated (expr rules &key normalize (limit 1000))
  "Apply REPLACE-ALL until the expression stops changing; an error is signalled after LIMIT passes."
  (let ((rs (%rule-list rules)) (cur expr))
    (dotimes (i limit (error "REPLACE-REPEATED did not reach a fixed point in ~D passes" limit))
      (let ((new (%replace-all cur rs normalize)))
        (when (equal new cur) (return new))
        (setq cur new)))))

(defun apply-rules (name expr &key normalize)
  "Rewrite EXPR to a fixed point with the rule set NAME."
  (replace-repeated expr (rule-set name) :normalize normalize))

;;; ---- queries -----------------------------------------------------------------------------------------------------

(defun expr-match-p (expr pattern)
  "True if EXPR as a whole matches PATTERN."
  (multiple-value-bind (b ok) (pattern-match pattern expr) (declare (ignore b)) ok))

(defun expr-cases (expr pattern)
  "The subexpressions of EXPR (itself included, in pre-order) that match PATTERN."
  (let ((out nil))
    (labels ((walk (e) (when (expr-match-p e pattern) (push e out))
               (when (consp e) (mapc #'walk (cdr e)))))
      (walk expr))
    (nreverse out)))

(defun expr-count (expr pattern)
  "The number of subexpressions of EXPR that match PATTERN."
  (length (expr-cases expr pattern)))

(defun expr-free-p (expr pattern)
  "True if no subexpression of EXPR matches PATTERN."
  (null (expr-cases expr pattern)))

(defun expr-position (expr pattern)
  "The paths to the subexpressions matching PATTERN: lists of 1-based argument indices, () for EXPR itself."
  (let ((out nil))
    (labels ((walk (e path)
               (when (expr-match-p e pattern) (push (reverse path) out))
               (when (consp e) (loop for x in (cdr e) for i from 1 do (walk x (cons i path))))))
      (walk expr nil))
    (nreverse out)))
