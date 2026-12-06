;;;; 82-polynomial.lisp -- multivariate polynomials and rational functions for the symbolic layer (design: docs/design/symbolic.md, S2).
;;;;
;;;; An MPOLY is a list of terms (mono . coef), sorted by MONO descending in lexicographic order, with no zero coefficients;
;;;; MONO is a list of exponents, one per variable of a variable list that every operand shares.  A "variable" (generator) is any
;;;; subexpression that is not a number, a sum, a product, a quotient or an integer power: a symbol, or a call such as (sin x).
;;;; Coefficients are exact rationals.  Everything here is internal (%mp-...) except the expression-level functions at the end.

(in-package :cl)

;;; ---- sparse polynomial arithmetic ---------------------------------------------------------------------------------

(defun %mono> (a b) (loop for x in a for y in b do (cond ((> x y) (return t)) ((< x y) (return nil)))))
(defun %mono+ (a b) (mapcar #'+ a b))
(defun %mono- (a b) (mapcar #'- a b))
(defun %set-nth (list i v) (let ((j -1)) (mapcar (lambda (x) (setq j (+ j 1)) (if (= j i) v x)) list)))

(defun %mp-const (c nv) (if (zerop c) nil (list (cons (make-list nv :initial-element 0) c))))
(defun %mp-var (i nv) (list (cons (let ((j -1)) (loop repeat nv collect (progn (setq j (+ j 1)) (if (= j i) 1 0)))) 1)))
(defun %mp-const-p (p) (or (null p) (and (null (cdr p)) (every #'zerop (caar p)))))
(defun %mp-const-value (p) (if (null p) 0 (and (%mp-const-p p) (cdar p))))

(defun %mp-add (a b)
  (let ((out nil))
    (loop while (and a b)
          do (let ((ma (caar a)) (mb (caar b)))
               (cond ((equal ma mb)
                      (let ((c (+ (cdar a) (cdar b)))) (unless (zerop c) (push (cons ma c) out)))
                      (setq a (cdr a) b (cdr b)))
                     ((%mono> ma mb) (push (car a) out) (setq a (cdr a)))
                     (t (push (car b) out) (setq b (cdr b))))))
    (append (nreverse out) (or a b))))

(defun %mp-scale (p c) (if (zerop c) nil (mapcar (lambda (tm) (cons (car tm) (* c (cdr tm)))) p)))
(defun %mp-neg (p) (%mp-scale p -1))
(defun %mp-sub (a b) (%mp-add a (%mp-neg b)))

(defun %mp-mul (a b)
  (if (or (null a) (null b))
      nil
      (let ((acc nil))
        (dolist (ta a)
          (setq acc (%mp-add acc (mapcar (lambda (tb) (cons (%mono+ (car ta) (car tb)) (* (cdr ta) (cdr tb)))) b))))
        acc)))

(defun %mp-pow (p n nv)
  (let ((r (%mp-const 1 nv)) (b p))
    (loop while (> n 0)
          do (when (oddp n) (setq r (%mp-mul r b)))
             (setq n (floor n 2))
             (when (> n 0) (setq b (%mp-mul b b))))
    r))

(defun %mp-deg (p i) (let ((d 0)) (dolist (tm p d) (when (> (nth i (car tm)) d) (setq d (nth i (car tm)))))))
(defun %mp-coeff (p i d)
  (let ((out nil))
    (dolist (tm p) (when (= (nth i (car tm)) d) (push (cons (%set-nth (car tm) i 0) (cdr tm)) out)))
    (nreverse out)))
(defun %mp-coeffs (p i) (loop for d from 0 to (%mp-deg p i) collect (%mp-coeff p i d)))
(defun %mp-lc (p i) (%mp-coeff p i (%mp-deg p i)))
(defun %mp-shift (p i k) (mapcar (lambda (tm) (cons (%set-nth (car tm) i (+ (nth i (car tm)) k)) (cdr tm))) p))
(defun %mp-derivative (p i)
  (let ((out nil))
    (dolist (tm p) (let ((e (nth i (car tm)))) (when (> e 0) (push (cons (%set-nth (car tm) i (- e 1)) (* e (cdr tm))) out))))
    (nreverse out)))

(defun %mp-divide (a b)
  "Lexicographic division: returns (values quotient remainder), A = Q B + R over the rationals."
  (when (null b) (error "Division by the zero polynomial"))
  (let ((q nil) (r a) (rem nil) (lb (car b)))
    (loop while r
          do (let ((lt (car r)))
               (if (every #'>= (car lt) (car lb))
                   (let ((term (list (cons (%mono- (car lt) (car lb)) (/ (cdr lt) (cdr lb))))))
                     (setq q (%mp-add q term) r (%mp-sub r (%mp-mul term b))))
                   (progn (push lt rem) (setq r (cdr r))))))
    (values q (nreverse rem))))

(defun %mp-exact-quot (a b)
  (multiple-value-bind (q r) (%mp-divide a b)
    (when r (error "Internal error: inexact polynomial division"))
    q))

(defun %mp-primitive (p)
  "Returns (values primitive content): P = content * primitive, the primitive part having coprime integer coefficients and a positive leading coefficient."
  (if (null p)
      (values nil 0)
      (let* ((den (reduce #'lcm (mapcar (lambda (tm) (denominator (cdr tm))) p)))
             (nums (mapcar (lambda (tm) (* (cdr tm) den)) p))
             (g (reduce #'gcd nums))
             (sign (if (minusp (car nums)) -1 1)))
        (values (mapcar (lambda (tm n) (cons (car tm) (* sign (/ n g)))) p nums) (* sign (/ g den))))))

(defun %rat-gcd (r s)
  (/ (gcd (* (numerator r) (denominator s)) (* (numerator s) (denominator r))) (* (denominator r) (denominator s))))

;;; ---- greatest common divisor (primitive pseudo-remainder sequence) ------------------------------------------------

(defun %mp-main-var (a b)
  (let ((nv (length (caar (or a b)))))
    (dotimes (i nv nil)
      (when (or (> (%mp-deg a i) 0) (> (%mp-deg b i) 0)) (return i)))))

(defun %mp-prem (a b i)
  (let ((r a) (db (%mp-deg b i)) (lb (%mp-lc b i)))
    (loop while (and r (>= (%mp-deg r i) db))
          do (let ((dr (%mp-deg r i)) (lr (%mp-lc r i)))
               (setq r (%mp-sub (%mp-mul lb r) (%mp-mul (%mp-shift lr i (- dr db)) b)))))
    r))

(defun %mp-content-var (p i)
  (let ((g nil))
    (dolist (c (%mp-coeffs p i) g)
      (when c (setq g (if g (%mp-gcd g c) (values (%mp-primitive c))))))))

(defun %mp-pp-var (p i) (values (%mp-primitive (%mp-exact-quot p (%mp-content-var p i)))))

(defun %mp-prs-gcd (a b i)
  (let ((nv (length (caar a))))
    (when (< (%mp-deg a i) (%mp-deg b i)) (let ((tmp a)) (setq a b b tmp)))
    (loop
      (when (zerop (%mp-deg b i)) (return (%mp-const 1 nv)))
      (let ((r (%mp-prem a b i)))
        (when (null r) (return (values (%mp-primitive b))))
        (setq a b b (%mp-pp-var r i))))))

(defun %mp-gcd (a b)
  "The primitive greatest common divisor of A and B (integer coefficients, positive leading coefficient); constants have gcd 1."
  (cond ((null a) (and b (values (%mp-primitive b))))
        ((null b) (values (%mp-primitive a)))
        (t (let* ((a (values (%mp-primitive a))) (b (values (%mp-primitive b))) (i (%mp-main-var a b)) (nv (length (caar a))))
             (if (null i)
                 (%mp-const 1 nv)
                 (let* ((ca (%mp-content-var a i)) (cb (%mp-content-var b i))
                        (cg (%mp-gcd ca cb))
                        (g (%mp-prs-gcd (%mp-exact-quot a ca) (%mp-exact-quot b cb) i)))
                   (values (%mp-primitive (%mp-mul cg g)))))))))

(defun %mp-gcd-full (a b)
  "Greatest common divisor including the rational content, with a positive leading coefficient."
  (cond ((and (null a) (null b)) nil)
        ((null a) (multiple-value-bind (q c) (%mp-primitive b) (%mp-scale q (abs c))))
        ((null b) (multiple-value-bind (q c) (%mp-primitive a) (%mp-scale q (abs c))))
        (t (multiple-value-bind (qa ca) (%mp-primitive a)
             (multiple-value-bind (qb cb) (%mp-primitive b)
               (%mp-scale (%mp-gcd qa qb) (%rat-gcd (abs ca) (abs cb))))))))

;;; ---- resultant and discriminant -----------------------------------------------------------------------------------

(defun %mp-det (rows nv)
  "Determinant of a square matrix of mpolys by fraction-free (Bareiss) elimination."
  (let* ((n (length rows)) (a (coerce (mapcar (lambda (r) (coerce r 'vector)) rows) 'vector)) (sign 1) (prev (%mp-const 1 nv)))
    (dotimes (k (- n 1))
      (let ((piv k))
        (loop while (and (< piv n) (null (aref (aref a piv) k))) do (setq piv (+ piv 1)))
        (when (>= piv n) (return-from %mp-det nil))
        (unless (= piv k)
          (let ((tmp (aref a k))) (setf (aref a k) (aref a piv)) (setf (aref a piv) tmp))
          (setq sign (- sign)))
        (loop for i from (+ k 1) below n
              do (loop for j from (+ k 1) below n
                       do (setf (aref (aref a i) j)
                                (%mp-exact-quot (%mp-sub (%mp-mul (aref (aref a i) j) (aref (aref a k) k))
                                                         (%mp-mul (aref (aref a i) k) (aref (aref a k) j)))
                                                prev))))
        (setq prev (aref (aref a k) k))))
    (let ((d (aref (aref a (- n 1)) (- n 1)))) (if (= sign 1) d (%mp-neg d)))))

(defun %sylv-row (coeffs shift size)
  (let ((row (make-list size :initial-element nil)) (j shift))
    (dolist (c coeffs) (setf (nth j row) c) (setq j (+ j 1)))
    row))

(defun %mp-resultant (a b i)
  (let ((m (%mp-deg a i)) (n (%mp-deg b i)) (nv (length (caar a))))
    (cond ((and (zerop m) (zerop n)) (%mp-const 1 nv))
          ((zerop m) (%mp-pow a n nv))
          ((zerop n) (%mp-pow b m nv))
          (t (let ((ca (reverse (%mp-coeffs a i))) (cb (reverse (%mp-coeffs b i))) (rows nil))
               (dotimes (r n) (push (%sylv-row ca r (+ m n)) rows))
               (dotimes (r m) (push (%sylv-row cb r (+ m n)) rows))
               (%mp-det (nreverse rows) nv))))))

(defun %mp-discriminant (f i)
  (let* ((n (%mp-deg f i)) (q (%mp-exact-quot (%mp-resultant f (%mp-derivative f i) i) (%mp-lc f i))))
    (if (oddp (floor (* n (- n 1)) 2)) (%mp-neg q) q)))

;;; ---- expressions <-> polynomials and rational functions -----------------------------------------------------------

(defun %poly-gens (e acc)
  "Add to ACC the generators of the simplified expression E."
  (cond ((numberp e) acc)
        ((atom e) (if (member e acc :test #'equal) acc (cons e acc)))
        (t (case (car e)
             ((+ * - /) (dolist (a (cdr e) acc) (setq acc (%poly-gens a acc))))
             (expt (if (integerp (caddr e)) (%poly-gens (cadr e) acc) (if (member e acc :test #'equal) acc (cons e acc))))
             (t (if (member e acc :test #'equal) acc (cons e acc)))))))

(defun %prep (exprs &optional extra)
  "Returns (values simplified-expressions variables count): the variables are the generators of all EXPRS (and EXTRA) in canonical order."
  (let* ((es (mapcar #'simplify exprs)) (acc nil))
    (dolist (e es) (setq acc (%poly-gens e acc)))
    (dolist (x extra) (let ((x (simplify x))) (unless (member x acc :test #'equal) (push x acc))))
    (let ((vars (sort (copy-list acc) #'%expr<)))
      (values es vars (length vars)))))

(defun %expr->rf (e vars nv)
  "Returns (values numerator denominator) as mpolys for the simplified expression E."
  (flet ((gen () (values (%mp-var (position e vars :test #'equal) nv) (%mp-const 1 nv))))
    (cond ((numberp e)
           (unless (rationalp e) (error "Polynomial functions need exact rational coefficients, not ~S" e))
           (values (%mp-const e nv) (%mp-const 1 nv)))
          ((atom e) (gen))
          (t (case (car e)
               (+ (let ((n nil) (d (%mp-const 1 nv)))
                    (dolist (a (cdr e))
                      (multiple-value-bind (an ad) (%expr->rf a vars nv)
                        (setq n (%mp-add (%mp-mul n ad) (%mp-mul an d)) d (%mp-mul d ad))))
                    (values n d)))
               (* (let ((n (%mp-const 1 nv)) (d (%mp-const 1 nv)))
                    (dolist (a (cdr e))
                      (multiple-value-bind (an ad) (%expr->rf a vars nv) (setq n (%mp-mul n an) d (%mp-mul d ad))))
                    (values n d)))
               (- (multiple-value-bind (n d) (%expr->rf (cadr e) vars nv)
                    (if (null (cddr e))
                        (values (%mp-neg n) d)
                        (dolist (x (cddr e) (values n d))
                          (multiple-value-bind (xn xd) (%expr->rf x vars nv)
                            (setq n (%mp-sub (%mp-mul n xd) (%mp-mul xn d)) d (%mp-mul d xd)))))))
               (/ (multiple-value-bind (n d) (%expr->rf (cadr e) vars nv)
                    (if (null (cddr e))
                        (progn (when (null n) (error "Division by zero")) (values d n))
                        (dolist (x (cddr e) (values n d))
                          (multiple-value-bind (xn xd) (%expr->rf x vars nv)
                            (when (null xn) (error "Division by zero"))
                            (setq n (%mp-mul n xd) d (%mp-mul d xn)))))))
               (expt (if (integerp (caddr e))
                         (multiple-value-bind (bn bd) (%expr->rf (cadr e) vars nv)
                           (let ((k (caddr e)))
                             (cond ((>= k 0) (values (%mp-pow bn k nv) (%mp-pow bd k nv)))
                                   ((null bn) (error "Division by zero"))
                                   (t (values (%mp-pow bd (- k) nv) (%mp-pow bn (- k) nv))))))
                         (gen)))
               (t (gen)))))))

(defun %mp->expr (p vars)
  "The simplified expression for the mpoly P over VARS."
  (if (null p)
      0
      (simplify (cons '+ (mapcar (lambda (tm)
                                   (cons '* (cons (cdr tm) (let ((out nil))
                                                             (loop for v in vars for e in (car tm)
                                                                   do (when (> e 0) (push (if (= e 1) v (list 'expt v e)) out)))
                                                             (nreverse out)))))
                                 p)))))

(defun %expr->mp (e vars nv)
  (multiple-value-bind (n d) (%expr->rf e vars nv)
    (let ((c (%mp-const-value d)))
      (unless c (error "~S is not a polynomial" e))
      (%mp-scale n (/ 1 c)))))

(defun %rf-normalize (n d nv)
  "Cancel common factors, clear denominators of fractions: returns (values N D) with integer coefficients and D with a positive leading coefficient."
  (cond ((null d) (error "Division by zero"))
        ((null n) (values nil (%mp-const 1 nv)))
        (t (let* ((g (%mp-gcd n d)) (n1 (%mp-exact-quot n g)) (d1 (%mp-exact-quot d g)))
             (multiple-value-bind (np cn) (%mp-primitive n1)
               (multiple-value-bind (dp cd) (%mp-primitive d1)
                 (let ((r (/ cn cd))) (values (%mp-scale np (numerator r)) (%mp-scale dp (denominator r))))))))))

;;; ---- expression-level functions -----------------------------------------------------------------------------------

(defun poly-variables (expr)
  "The variables of EXPR in canonical order: its symbols, and calls such as (sin x) that are not polynomial operations."
  (nth-value 1 (%prep (list expr))))

(defun %poly-setup (expr var)
  (multiple-value-bind (es vars nv) (%prep (list expr) (list var))
    (values (%expr->mp (car es) vars nv) vars (position (simplify var) vars :test #'equal))))

(defun poly-coefficient-list (expr var)
  "The coefficients of EXPR as a polynomial in VAR, from degree 0 up, as expressions in the other variables."
  (multiple-value-bind (p vars i) (%poly-setup expr var)
    (and p (mapcar (lambda (c) (%mp->expr c vars)) (%mp-coeffs p i)))))

(defun poly-coefficient (expr var &optional (n 1))
  "The coefficient of VAR^N in EXPR (an expression in the other variables)."
  (multiple-value-bind (p vars i) (%poly-setup expr var)
    (%mp->expr (%mp-coeff p i n) vars)))

(defun poly-exponent (expr var)
  "The degree of EXPR in VAR, or NIL for the zero polynomial."
  (multiple-value-bind (p vars i) (%poly-setup expr var)
    (declare (ignore vars))
    (and p (%mp-deg p i))))

(defun collect-terms (expr var)
  "EXPR grouped by powers of VAR: each power of VAR multiplied by its coefficient, left unexpanded."
  (multiple-value-bind (p vars i) (%poly-setup expr var)
    (let ((terms nil) (k 0) (v (simplify var)))
      (dolist (c (and p (%mp-coeffs p i)))
        (when c (push (list '* (%mp->expr c vars) (cond ((= k 0) 1) ((= k 1) v) (t (list 'expt v k)))) terms))
        (setq k (+ k 1)))
      (simplify (cons '+ (nreverse terms))))))

(defun polynomial-gcd (a b)
  "The greatest common divisor of two polynomials in any number of variables, with a positive leading coefficient."
  (multiple-value-bind (es vars nv) (%prep (list a b))
    (%mp->expr (%mp-gcd-full (%expr->mp (first es) vars nv) (%expr->mp (second es) vars nv)) vars)))

(defun polynomial-lcm (a b)
  "The least common multiple of two polynomials."
  (multiple-value-bind (es vars nv) (%prep (list a b))
    (let ((pa (%expr->mp (first es) vars nv)) (pb (%expr->mp (second es) vars nv)))
      (if (or (null pa) (null pb))
          0
          (%mp->expr (%mp-exact-quot (%mp-mul pa pb) (%mp-gcd-full pa pb)) vars)))))

(defun %poly-divide-in (a b var)
  (multiple-value-bind (es vars nv) (%prep (list a b) (list var))
    (let* ((v (simplify var)) (vars (cons v (remove v vars :test #'equal)))
           (pa (%expr->mp (first es) vars nv)) (pb (%expr->mp (second es) vars nv)))
      (when (null pb) (error "Division by the zero polynomial"))
      (unless (%mp-const-p (%mp-lc pb 0)) (error "The leading coefficient of the divisor in ~A must be a number" var))
      (multiple-value-bind (q r) (%mp-divide pa pb) (values (%mp->expr q vars) (%mp->expr r vars))))))

(defun poly-quotient (a b var)
  "The quotient of polynomial A by B as polynomials in VAR (the leading coefficient of B in VAR must be a number)."
  (values (%poly-divide-in a b var)))

(defun poly-remainder (a b var)
  "The remainder of polynomial A divided by B as polynomials in VAR (the leading coefficient of B in VAR must be a number)."
  (nth-value 1 (%poly-divide-in a b var)))

(defun poly-resultant (a b var)
  "The resultant of the polynomials A and B with respect to VAR."
  (multiple-value-bind (es vars nv) (%prep (list a b) (list var))
    (let ((pa (%expr->mp (first es) vars nv)) (pb (%expr->mp (second es) vars nv)) (i (position (simplify var) vars :test #'equal)))
      (if (or (null pa) (null pb)) 0 (%mp->expr (%mp-resultant pa pb i) vars)))))

(defun poly-discriminant (f var)
  "The discriminant of the polynomial F in VAR."
  (multiple-value-bind (p vars i) (%poly-setup f var)
    (when (or (null p) (< (%mp-deg p i) 1)) (error "The discriminant needs a polynomial of positive degree in ~A" var))
    (%mp->expr (%mp-discriminant p i) vars)))

(defun %rf-expr (n d vars)
  (let ((ne (%mp->expr n vars)) (de (%mp->expr d vars)))
    (if (eql de 1) ne (list '/ ne de))))

(defun together (expr)
  "EXPR over a common denominator with common factors cancelled, as (/ numerator denominator) with integer coefficients."
  (multiple-value-bind (es vars nv) (%prep (list expr))
    (multiple-value-bind (n d) (%expr->rf (car es) vars nv)
      (multiple-value-bind (n2 d2) (%rf-normalize n d nv) (%rf-expr n2 d2 vars)))))

(defun cancel (expr)
  "Cancel common factors between numerator and denominator; the terms of a sum are cancelled separately."
  (let ((e (simplify expr)))
    (if (and (consp e) (eq (car e) '+))
        (cons '+ (mapcar #'cancel (cdr e)))
        (together e))))
