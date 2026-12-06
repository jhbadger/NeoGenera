;;;; 86-sums.lisp -- closed forms for sums and products (design: docs/design/symbolic.md, S3).
;;;;
;;;; SYMBOLIC-SUM finds Sum over k from LO to HI of EXPR by: direct addition when both bounds are integers; Faulhaber's formulas for
;;;; polynomials; an antidifference q(k) r^k for polynomial * geometric terms; telescoping of partial fractions with linear denominators;
;;;; linearity; and, for HI = INFINITY, the p-series (zeta), the exponential series, or the limit of the finite closed form.
;;;; SYMBOLIC-PRODUCT handles factorials, linear factors with integer offsets, constants and powers.

(in-package :cl)

(defun %sum-binom (n k) (/ (%expr-factorial n) (* (%expr-factorial k) (%expr-factorial (- n k)))))

(defun %bernoulli (n)
  "The Bernoulli number B_n (B_1 = -1/2)."
  (let ((b (make-array (+ n 1) :initial-element 0)))
    (setf (aref b 0) 1)
    (loop for m from 1 to n
          do (let ((s 0))
               (loop for j from 0 below m do (setq s (+ s (* (%sum-binom (+ m 1) j) (aref b j)))))
               (setf (aref b m) (- (/ s (+ m 1))))))
    (aref b n)))

(defvar *faulhaber-cache* (make-hash-table) "Coefficient lists of the polynomials P_j(n) = sum of k^j for k below n.")

(defun %faulhaber (j)
  "The coefficient list (lowest degree first) of P_j(n), the sum of k^j for k = 0 .. n-1."
  (or (gethash j *faulhaber-cache*)
      (setf (gethash j *faulhaber-cache*)
            (let* ((ys (loop for m from 0 to (+ j 1) collect (let ((s 0)) (dotimes (k m) (setq s (+ s (expt k j)))) s)))
                   (diffs nil) (cur ys) (result nil))
              (dotimes (i (+ j 2))
                (push (car cur) diffs)
                (setq cur (let ((out nil)) (loop for tail on cur while (cdr tail) do (push (- (cadr tail) (car tail)) out)) (nreverse out))))
              (setq diffs (nreverse diffs))
              ;; Newton series: sum_i (delta^i y_0) * n(n-1)...(n-i+1)/i!
              (let ((falling (list 1)) (fact 1) (i 0))
                (dolist (d diffs)
                  (when (> i 0) (setq falling (poly* falling (list (- (- i 1)) 1)) fact (* fact i)))
                  (setq result (poly+ result (mapcar (lambda (c) (* c (/ d fact))) falling)))
                  (setq i (+ i 1))))
              result))))

(defun %poly-in-p (e k)
  "True if E is a polynomial in K whose other variables do not involve K."
  (every (lambda (g) (or (eq g k) (%free-of g k))) (poly-variables e)))

(defun %sum-count (lo hi) (simplify (list '+ (list '- hi lo) 1)))

(defun %sum-direct (e k lo hi)
  (if (< hi lo) 0 (simplify (cons '+ (loop for i from lo to hi collect (substitute-expr e k i))))))

(defun %sum-polynomial (e k lo hi)
  (when (%poly-in-p e k)
    (let ((coefs (handler-case (poly-coefficient-list e k) (error () :no))))
      (unless (eq coefs :no)
        (let ((total 0) (j 0))
          (dolist (c coefs)
            (unless (eql c 0)
              (let ((pj (poly->expr (%faulhaber j) '%sum-n)))
                (setq total (list '+ total (list '* c (list '- (substitute-expr pj '%sum-n (list '+ hi 1)) (substitute-expr pj '%sum-n lo)))))))
            (setq j (+ j 1)))
          (expand total))))))

(defun %geom-factor (f k)
  "For F = b^(a k + c) or exp(a k + c): returns (ratio . constant), else NIL."
  (flet ((linear (ex) (let ((a (differentiate ex k)))
                        (and (%free-of a k) (let ((c (simplify (list '- ex (list '* a k))))) (and (%free-of c k) (cons a c)))))))
    (cond ((and (consp f) (eq (car f) 'expt) (%free-of (cadr f) k))
           (let ((l (linear (caddr f)))) (and l (cons (simplify (list 'expt (cadr f) (car l))) (simplify (list 'expt (cadr f) (cdr l)))))))
          ((and (consp f) (eq (car f) 'exp))
           (let ((l (linear (cadr f)))) (and l (cons (simplify (list 'exp (car l))) (simplify (list 'exp (cdr l)))))))
          (t nil))))

(defun %geom-power (r n) (if (and (consp r) (eq (car r) 'exp)) (list 'exp (list '* (cadr r) n)) (list 'expt r n)))

(defun %sum-geometric (e k lo hi)
  "A polynomial times a geometric term: the antidifference is q(k) r^k with r q(k+1) - q(k) = p(k)."
  (let ((const 1) (ratio 1) (poly 1) (geo nil))
    (dolist (f (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))
      (cond ((%free-of f k) (setq const (list '* const f)))
            ((%poly-in-p f k) (setq poly (list '* poly f)))
            (t (let ((g (%geom-factor f k)))
                 (unless g (return-from %sum-geometric nil))
                 (setq geo t ratio (list '* ratio (car g)) const (list '* const (cdr g)))))))
    (let ((r (simplify ratio)))
      (when (and geo (not (%sc-zero-p (list '- r 1))))
        (let* ((pcoefs (poly-coefficient-list (expand poly) k)) (d (- (length pcoefs) 1))
               (q (make-list (+ d 1) :initial-element 0)) (rm1 (simplify (list '- r 1))))
          (loop for m from d downto 0
                do (let ((s 0))
                     (loop for j from (+ m 1) to d do (setq s (%sc+ s (%sc* (%sc* r (%sum-binom j m)) (nth j q)))))
                     (setf (nth m q) (simplify (list '* (list '- (nth m pcoefs) s) (list 'expt rm1 -1))))))
          (flet ((g-at (n) (list '* (cons '+ (let ((i -1)) (mapcar (lambda (c) (setq i (+ i 1)) (list '* c (list 'expt n i))) q))) (%geom-power r n))))
            (simplify (list '* const (list '- (g-at (simplify (list '+ hi 1))) (g-at lo))))))))))

(defun %sum-rational (e k lo hi)
  "Telescoping partial fractions c/(k + s) whose coefficients cancel within each class of shifts differing by integers."
  (let ((raw (handler-case (multiple-value-list (%apart-raw e k)) (error () nil))))
    (when raw
      (destructuring-bind (x q parts) raw
        (declare (ignore x))
        (let ((classes nil))
          (dolist (pt parts)
            (destructuring-bind (rem f m) pt
              (unless (and (= m 1) (= (length f) 2) (= (length rem) 1)) (return-from %sum-rational nil))
              (let* ((shift (/ (first f) (second f))) (cc (/ (first rem) (second f)))
                     (fr (- shift (floor shift))) (cell (assoc fr classes :test #'=)))
                (if cell (push (cons shift cc) (cdr cell)) (push (list fr (cons shift cc)) classes)))))
          (let ((total (if q (%sum-polynomial (poly->expr q k) k lo hi) 0)))
            (unless total (return-from %sum-rational nil))
            (dolist (cl classes)
              (let ((members (cdr cl)))
                (unless (zerop (reduce #'+ (mapcar #'cdr members))) (return-from %sum-rational nil))
                (let ((amin (reduce #'min (mapcar #'car members))))
                  (dolist (m members)
                    (let ((dj (- (car m) amin)))
                      (loop for i from 1 to dj
                            do (setq total (list '+ total
                                                 (list '* (cdr m) (list '- (list 'expt (list '+ hi amin i) -1)
                                                                        (list 'expt (list '+ lo -1 amin i) -1)))))))))))
            (simplify total)))))))

(defun %sum-finite (e k lo hi)
  (or (%sum-polynomial e k lo hi)
      (%sum-geometric e k lo hi)
      (%sum-rational e k lo hi)
      (and (consp e) (eq (car e) '+)
           (let ((parts (mapcar (lambda (term) (%sum-finite term k lo hi)) (cdr e))))
             (and (every #'identity parts) (simplify (cons '+ parts)))))))

(defun %sum-pseries (e k lo)
  "Sum of c / k^s from LO to infinity for an integer s >= 2 and integer LO >= 1: zeta(s) minus the first terms."
  (let ((const 1) (s nil))
    (dolist (f (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))
      (cond ((%free-of f k) (setq const (list '* const f)))
            ((and (consp f) (eq (car f) 'expt) (eq (cadr f) k) (integerp (caddr f)) (< (caddr f) -1) (null s)) (setq s (- (caddr f))))
            (t (return-from %sum-pseries nil))))
    (when (and s (integerp lo) (>= lo 1))
      (let ((z (if (evenp s)
                   (let ((m (/ s 2))) (list '* (/ (* (if (oddp m) 1 -1) (%bernoulli s) (expt 2 (- s 1))) (%expr-factorial s)) (list 'expt 'pi s)))
                   (list 'zeta s))))
        (simplify (list '* const (list '- z (cons '+ (loop for i from 1 below lo collect (/ 1 (expt i s)))))))))))

(defun %sum-exp-series (e k lo)
  "Sum of c r^k / k! from LO >= 0 to infinity: exp(r) minus the first terms."
  (let ((const 1) (ratio 1) (fact nil))
    (dolist (f (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))
      (cond ((%free-of f k) (setq const (list '* const f)))
            ((and (consp f) (eq (car f) 'expt) (equal (cadr f) (list 'factorial k)) (eql (caddr f) -1)) (setq fact t))
            (t (let ((g (%geom-factor f k)))
                 (unless g (return-from %sum-exp-series nil))
                 (setq ratio (list '* ratio (car g)) const (list '* const (cdr g)))))))
    (when (and fact (integerp lo) (>= lo 0))
      (let ((r (simplify ratio)))
        (simplify (list '* const (list '- (list 'exp r)
                                       (cons '+ (loop for i from 0 below lo collect (list '/ (list 'expt r i) (%expr-factorial i)))))))))))

(defun %sum-infinite (e k lo)
  (or (%sum-pseries e k lo)
      (%sum-exp-series e k lo)
      (let ((finite (%sum-finite e k lo '%sum-m)))
        (unless finite (error "No closed form found for the sum of ~S" e))
        (let ((r (limit finite '%sum-m 'infinity)))
          (when (eq r 'indeterminate) (error "The sum of ~S does not converge" e))
          r))))

(defun symbolic-sum (expr var lo hi)
  "The closed form of the sum of EXPR for VAR from LO to HI (HI may be INFINITY); an error if none is found.
Handles polynomials, polynomial times geometric terms, telescoping rational terms, p-series, the exponential series, and sums of these."
  (let ((e (simplify expr)) (lo (simplify lo)) (hi (simplify hi)))
    (cond ((%free-of e var) (if (eq hi 'infinity) (if (eql e 0) 0 'infinity) (simplify (list '* e (%sum-count lo hi)))))
          ((and (integerp lo) (integerp hi) (<= (- hi lo) 5000)) (%sum-direct e var lo hi))
          ((eq hi 'infinity) (%sum-infinite e var lo))
          (t (or (%sum-finite e var lo hi) (error "No closed form found for the sum of ~S" e))))))

;;; ---- products -----------------------------------------------------------------------------------------------------

(defun %prod-factor (f k lo hi)
  "The product of F for K from LO to HI, or NIL."
  (let ((count (%sum-count lo hi)))
    (cond ((%free-of f k) (simplify (list 'expt f count)))
          ((eq f k) (list '/ (list 'factorial hi) (list 'factorial (simplify (list '- lo 1)))))
          ((and (consp f) (eq (car f) 'expt) (integerp (caddr f))) (let ((p (%prod-factor (cadr f) k lo hi))) (and p (simplify (list 'expt p (caddr f))))))
          ((and (consp f) (eq (car f) 'expt) (%free-of (cadr f) k) (%poly-in-p (caddr f) k))
           (simplify (list 'expt (cadr f) (symbolic-sum (caddr f) k lo hi))))
          ((and (consp f) (eq (car f) 'exp) (%poly-in-p (cadr f) k))
           (simplify (list 'exp (symbolic-sum (cadr f) k lo hi))))
          ((%poly-in-p f k)
           (let ((c (poly-coefficient-list f k)))
             (when (= (length c) 2)
               (let ((shift (simplify (list '/ (first c) (second c)))))
                 (when (integerp shift)
                   (simplify (list '* (list 'expt (second c) count)
                                   (list '/ (list 'factorial (simplify (list '+ hi shift)))
                                         (list 'factorial (simplify (list '+ lo shift -1)))))))))))
          (t nil))))

(defun %factorial-ratios (e)
  "Cancel factorials whose arguments differ by an integer: (n+1)!/n! becomes n+1."
  (let ((nums nil) (dens nil) (rest nil))
    (dolist (f (if (and (consp e) (eq (car e) '*)) (cdr e) (list e)))
      (cond ((and (consp f) (eq (car f) 'factorial)) (push (cadr f) nums))
            ((and (consp f) (eq (car f) 'expt) (eql (caddr f) -1) (consp (cadr f)) (eq (car (cadr f)) 'factorial)) (push (cadr (cadr f)) dens))
            (t (push f rest))))
    (let ((out (nreverse rest)))
      (dolist (a (reverse nums))
        (let ((b (find-if (lambda (b) (integerp (simplify (list '- a b)))) dens)))
          (if b
              (let ((d (simplify (list '- a b))))
                (setq dens (remove b dens :test #'equal :count 1))
                (if (>= d 0)
                    (loop for i from 1 to d do (push (simplify (list '+ b i)) out))
                    (loop for i from 1 to (- d) do (push (list 'expt (simplify (list '+ a i)) -1) out))))
              (push (list 'factorial a) out))))
      (dolist (b dens) (push (list 'expt (list 'factorial b) -1) out))
      (simplify (cons '* (nreverse out))))))

(defun symbolic-product (expr var lo hi)
  "The closed form of the product of EXPR for VAR from LO to HI, in terms of factorials, powers and exponentials; an error if none is found."
  (let ((e (simplify expr)) (lo (simplify lo)) (hi (simplify hi)))
    (cond ((%free-of e var) (simplify (list 'expt e (%sum-count lo hi))))
          ((and (integerp lo) (integerp hi) (<= (- hi lo) 5000))
           (if (< hi lo) 1 (simplify (cons '* (loop for i from lo to hi collect (substitute-expr e var i))))))
          (t (let* ((fe (factor e)) (num (if (and (consp fe) (eq (car fe) '/)) (cadr fe) fe)) (den (if (and (consp fe) (eq (car fe) '/)) (caddr fe) 1)))
               (flet ((prod (x) (let ((parts (mapcar (lambda (f) (or (%prod-factor f var lo hi) (error "No closed form found for the product of ~S" e)))
                                                     (if (and (consp x) (eq (car x) '*)) (cdr x) (list x)))))
                                  (simplify (cons '* parts)))))
                 (%factorial-ratios (simplify (list '/ (prod num) (prod den))))))))))
