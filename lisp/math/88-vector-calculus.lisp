;;;; 88-vector-calculus.lisp -- gradient, divergence, curl, Laplacian, Jacobian, Hessian and Wronskian (design: docs/design/symbolic.md, S3).
;;;; Fields and vectors are lists of expressions; matrices are lists of rows.

(in-package :cl)

(defun gradient (expr vars)
  "The list of partial derivatives of EXPR with respect to each of VARS."
  (mapcar (lambda (v) (differentiate expr v)) vars))

(defun divergence (field vars)
  "The divergence of the vector FIELD (a list of components) with respect to VARS."
  (unless (= (length field) (length vars)) (error "DIVERGENCE needs as many components as variables"))
  (simplify (cons '+ (mapcar #'differentiate field vars))))

(defun curl (field vars)
  "The curl of a three-component vector FIELD with respect to three variables."
  (unless (and (= (length field) 3) (= (length vars) 3)) (error "CURL needs three components and three variables"))
  (destructuring-bind (p q r) field
    (destructuring-bind (x y z) vars
      (list (simplify (list '- (differentiate r y) (differentiate q z)))
            (simplify (list '- (differentiate p z) (differentiate r x)))
            (simplify (list '- (differentiate q x) (differentiate p y)))))))

(defun laplacian (expr vars)
  "The sum of the second partial derivatives of EXPR with respect to each of VARS."
  (simplify (cons '+ (mapcar (lambda (v) (differentiate (differentiate expr v) v)) vars))))

(defun jacobian (functions vars)
  "The matrix (a list of rows) of the partial derivatives of each of FUNCTIONS with respect to each of VARS."
  (mapcar (lambda (f) (gradient f vars)) functions))

(defun hessian (expr vars)
  "The matrix of second partial derivatives of EXPR with respect to VARS."
  (jacobian (gradient expr vars) vars))

(defun %expr-det (m)
  "The determinant of a square matrix of expressions, by cofactor expansion along the first row."
  (if (null (cdr m))
      (simplify (caar m))
      (let ((terms nil) (j 0))
        (dolist (a (car m))
          (unless (eql (simplify a) 0)
            (let ((minor (mapcar (lambda (row) (append (subseq row 0 j) (nthcdr (+ j 1) row))) (cdr m))))
              (push (list '* (if (evenp j) 1 -1) a (%expr-det minor)) terms)))
          (setq j (+ j 1)))
        (expand (cons '+ (nreverse terms))))))

(defun wronskian (functions var)
  "The Wronskian determinant of FUNCTIONS with respect to VAR."
  (let ((rows nil) (row (copy-list functions)))
    (dotimes (i (length functions))
      (push row rows)
      (setq row (mapcar (lambda (f) (differentiate f var)) row)))
    (full-simplify (%expr-det (nreverse rows)))))
