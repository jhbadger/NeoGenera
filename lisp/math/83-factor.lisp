;;;; 83-factor.lisp -- factorization over the integers and partial fractions (design: docs/design/symbolic.md, S2).
;;;;
;;;; Univariate: squarefree decomposition (Yun), factorisation modulo a small prime (distinct- and equal-degree splitting),
;;;; Hensel lifting to a modulus beyond the Mignotte bound, and Zassenhaus recombination.  Several variables: content and
;;;; monomial factors are removed first, then Kronecker substitution reduces the problem to one variable.
;;;; Dense polynomials here are coefficient lists, lowest degree first; the modulus M is NIL for exact (rational) arithmetic.

(in-package :cl)

;;; ---- dense polynomials over Z, Q and GF(p) ------------------------------------------------------------------------

(defun %zp-trim (a) (let ((r (reverse a))) (loop while (and r (zerop (car r))) do (setq r (cdr r))) (nreverse r)))
(defun %zp-red (a m) (if m (%zp-trim (mapcar (lambda (c) (mod c m)) a)) (%zp-trim a)))
(defun %zp-add (a b m)
  (let ((out nil))
    (loop while (or a b) do (push (+ (or (car a) 0) (or (car b) 0)) out) (setq a (cdr a) b (cdr b)))
    (%zp-red (nreverse out) m)))
(defun %zp-sub (a b m) (%zp-add a (mapcar #'- b) m))
(defun %zp-mul (a b m)
  (if (or (null a) (null b))
      nil
      (let* ((la (length a)) (lb (length b)) (r (make-array (+ la lb -1) :initial-element 0))
             (va (coerce a 'vector)) (vb (coerce b 'vector)))
        (dotimes (i la)
          (let ((x (aref va i)))
            (unless (zerop x) (dotimes (j lb) (setf (aref r (+ i j)) (+ (aref r (+ i j)) (* x (aref vb j))))))))
        (%zp-red (coerce r 'list) m))))

(defun %mod-inv (a m)
  (let ((r0 m) (r1 (mod a m)) (s0 0) (s1 1))
    (loop while (not (zerop r1))
          do (let ((q (floor r0 r1))) (psetq r0 r1 r1 (- r0 (* q r1)) s0 s1 s1 (- s0 (* q s1)))))
    (unless (= r0 1) (error "~D has no inverse modulo ~D" a m))
    (mod s0 m)))
(defun %c-inv (c m) (if m (%mod-inv c m) (/ 1 c)))

(defun %zp-divmod (a b m)
  "Quotient and remainder of A by B, with coefficients modulo M (or rational when M is NIL)."
  (let ((b (%zp-red b m)))
    (when (null b) (error "Division by the zero polynomial"))
    (let* ((db (- (length b) 1)) (lc (car (last b))) (inv (and m (%mod-inv lc m)))
           (r (coerce (%zp-red a m) 'vector)) (n (length r))
           (q (make-array (max 0 (- n db)) :initial-element 0)))
      (loop for k from (- n 1 db) downto 0
            do (let ((c (aref r (+ k db))))
                 (unless (zerop c)
                   (let ((f (if m (mod (* c inv) m) (/ c lc))) (idx k))
                     (setf (aref q k) f)
                     (dolist (bj b)
                       (setf (aref r idx) (if m (mod (- (aref r idx) (* f bj)) m) (- (aref r idx) (* f bj))))
                       (setq idx (+ idx 1)))))))
      (values (%zp-red (coerce q 'list) m) (%zp-red (coerce r 'list) m)))))

(defun %zp-monic (a m)
  (if a (let ((inv (%c-inv (car (last a)) m))) (%zp-red (mapcar (lambda (c) (* c inv)) a) m)) a))
(defun %zp-gcd (a b m)
  (loop while b do (let ((r (nth-value 1 (%zp-divmod a b m)))) (setq a b b r)))
  (%zp-monic a m))
(defun %zp-deriv (a m) (let ((i 0)) (%zp-red (mapcar (lambda (c) (setq i (+ i 1)) (* c i)) (cdr a)) m)))

(defun %zp-xgcd (a b p)
  "Returns (values g s t) with s A + t B = g (monic) modulo P."
  (let ((r0 a) (r1 b) (s0 (list 1)) (s1 nil) (t0 nil) (t1 (list 1)))
    (loop while r1
          do (let ((q (%zp-divmod r0 r1 p)) (r (nth-value 1 (%zp-divmod r0 r1 p))))
               (let ((ns (%zp-sub s0 (%zp-mul q s1 p) p)) (nt (%zp-sub t0 (%zp-mul q t1 p) p)))
                 (setq r0 r1 r1 r s0 s1 s1 ns t0 t1 t1 nt))))
    (let ((inv (%c-inv (car (last r0)) p)))
      (values (%zp-monic r0 p) (%zp-red (mapcar (lambda (c) (* c inv)) s0) p) (%zp-red (mapcar (lambda (c) (* c inv)) t0) p)))))

(defun %zp-powmod (base e f p)
  (let ((r (list 1)) (b (nth-value 1 (%zp-divmod base f p))))
    (loop while (> e 0)
          do (when (oddp e) (setq r (nth-value 1 (%zp-divmod (%zp-mul r b p) f p))))
             (setq e (floor e 2))
             (when (> e 0) (setq b (nth-value 1 (%zp-divmod (%zp-mul b b p) f p)))))
    r))

(defun %dense-primitive (a)
  "Returns (values primitive content) for a nonzero rational dense polynomial: integer coprime coefficients, positive leading coefficient."
  (let* ((den (reduce #'lcm (mapcar #'denominator a))) (nums (mapcar (lambda (c) (* c den)) a))
         (g (reduce #'gcd nums)) (sign (if (minusp (car (last nums))) -1 1)))
    (values (mapcar (lambda (n) (* sign (/ n g))) nums) (* sign (/ g den)))))

(defun %dense-pow (f k) (let ((r (list 1))) (dotimes (i k) (setq r (%zp-mul r f nil))) r))

;;; ---- factorisation modulo an odd prime -----------------------------------------------------------------------------

(defvar *zp-seed* 1)
(defun %zp-rand (p)
  (setq *zp-seed* (mod (+ (* *zp-seed* 1103515245) 12345) 2147483648))
  (mod (floor *zp-seed* 65536) p))

(defun %zp-ddf (f p)
  "Distinct-degree factorisation of the monic squarefree F: a list of (product-of-factors . degree)."
  (let ((out nil) (h (list 0 1)) (i 0))
    (loop
      (setq i (+ i 1))
      (when (< (- (length f) 1) (* 2 i)) (return))
      (setq h (%zp-powmod h p f p))
      (let ((g (%zp-gcd (%zp-sub h (list 0 1) p) f p)))
        (when (> (length g) 1)
          (push (cons g i) out)
          (setq f (values (%zp-divmod f g p)))
          (setq h (nth-value 1 (%zp-divmod h f p))))))
    (when (> (length f) 1) (push (cons f (- (length f) 1)) out))
    (nreverse out)))

(defun %zp-edf (g d p)
  "Split G, a product of irreducible factors of degree D, into them (Cantor-Zassenhaus; P odd)."
  (let ((n (- (length g) 1)))
    (if (<= n d)
        (list g)
        (loop
          (let ((a (%zp-trim (let ((l nil)) (dotimes (i n) (push (%zp-rand p) l)) l))))
            (when (> (length a) 1)
              (let* ((b (%zp-powmod a (floor (- (expt p d) 1) 2) g p))
                     (c (%zp-gcd (%zp-sub b (list 1) p) g p)))
                (when (and (> (length c) 1) (< (length c) (length g)))
                  (return (append (%zp-edf c d p) (%zp-edf (values (%zp-divmod g c p)) d p)))))))))))

(defun %zp-factor (f p)
  "The monic irreducible factors modulo P of the monic squarefree F."
  (let ((out nil))
    (dolist (gd (%zp-ddf f p)) (dolist (fac (%zp-edf (car gd) (cdr gd) p)) (push fac out)))
    (nreverse out)))

;;; ---- Hensel lifting and recombination -----------------------------------------------------------------------------

(defun %hensel-pair (f g h p k)
  "F is monic over Z, G and H monic with F = G H modulo P.  Lift to modulus P^K: returns (values g h)."
  (multiple-value-bind (one s tt) (%zp-xgcd (%zp-red g p) (%zp-red h p) p)
    (declare (ignore one))
    (let ((pj p))
      (loop for j from 1 below k
            do (let ((e (mapcar (lambda (c) (let ((q (/ c pj))) (unless (integerp q) (error "Internal error: Hensel lift not exact")) q))
                                (%zp-sub f (%zp-mul g h nil) nil))))
                 (setq e (%zp-red e p))
                 (let* ((w (nth-value 1 (%zp-divmod (%zp-mul s e p) h p)))
                        (u (values (%zp-divmod (%zp-sub e (%zp-mul w g p) p) h p))))
                   (setq g (%zp-add g (mapcar (lambda (c) (* c pj)) u) nil)
                         h (%zp-add h (mapcar (lambda (c) (* c pj)) w) nil)
                         pj (* pj p)))))
      (values g h))))

(defun %hensel-lift (f factors p k)
  "Lift the factorisation modulo P of the monic F (FACTORS) to modulus P^K."
  (if (null (cdr factors))
      (list (%zp-red f (expt p k)))
      (let* ((n (floor (length factors) 2)) (l (subseq factors 0 n)) (r (nthcdr n factors))
             (g0 (reduce (lambda (a b) (%zp-mul a b p)) l)) (h0 (reduce (lambda (a b) (%zp-mul a b p)) r)))
        (multiple-value-bind (g h) (%hensel-pair f g0 h0 p k)
          (append (%hensel-lift g l p k) (%hensel-lift h r p k))))))

(defun %combinations (items s)
  (cond ((zerop s) (list nil))
        ((null items) nil)
        (t (append (mapcar (lambda (c) (cons (car items) c)) (%combinations (cdr items) (- s 1)))
                   (%combinations (cdr items) s)))))

(defun %zp-symmetric (a m) (mapcar (lambda (c) (if (> (* 2 c) m) (- c m) c)) a))

(defparameter *factor-primes* '(3 5 7 11 13 17 19 23 29 31 37 41 43 47 53 59 61 67 71 73 79 83 89 97 101 103 107 109 113 127 131 137 139 149 151))

(defun %zfactor-monic (f)
  "The irreducible factors (monic, dense) over Z of the monic squarefree integer polynomial F of degree at least 2."
  (let ((d (- (length f) 1)) (best nil) (bestp nil) (tries 0))
    (dolist (p *factor-primes*)
      (let ((fp (%zp-red f p)))
        (when (= (length (%zp-gcd fp (%zp-deriv fp p) p)) 1)
          (let ((facs (%zp-factor fp p)))
            (when (= (length facs) 1) (return-from %zfactor-monic (list f)))
            (when (or (null best) (< (length facs) (length best))) (setq best facs bestp p))
            (setq tries (+ tries 1))
            (when (>= tries 5) (return))))))
    (unless best (error "No suitable prime found to factor a polynomial of degree ~D" d))
    (let* ((sumsq (reduce #'+ (mapcar (lambda (c) (* c c)) f)))
           (h (floor d 2))
           (binom (let ((b 1)) (loop for i from 1 to h do (setq b (/ (* b (- d (- i 1))) i))) b))
           (bound (* binom (+ 1 (isqrt sumsq)))) (m 1) (k 0))
      (loop while (<= m (* 2 bound)) do (setq m (* m bestp) k (+ k 1)))
      (let ((pool (%hensel-lift f best bestp k)) (rem f) (out nil) (s 1))
        (loop while (and pool (<= (* 2 s) (length pool)))
              do (let ((found nil))
                   (dolist (subset (%combinations pool s))
                     (let* ((prod (%zp-symmetric (reduce (lambda (a b) (%zp-mul a b m)) subset) m)))
                       (multiple-value-bind (q r) (%zp-divmod rem prod nil)
                         (when (null r)
                           (push prod out)
                           (setq rem q
                                 pool (remove-if (lambda (x) (member x subset :test #'eq)) pool)
                                 found t)
                           (return)))))
                   (unless found (setq s (+ s 1)))))
        (when (> (length rem) 1) (push rem out))
        (nreverse out)))))

(defun %zfactor-uni (f)
  "The irreducible factors (dense, primitive, positive leading coefficient) of the squarefree primitive integer polynomial F."
  (let ((d (- (length f) 1)))
    (if (<= d 1)
        (list f)
        (let* ((l (car (last f)))
               (fm (if (= l 1) f (let ((i -1)) (mapcar (lambda (c) (setq i (+ i 1)) (if (= i d) 1 (* c (expt l (- d 1 i))))) f))))
               (gs (%zfactor-monic fm)))
          (if (= l 1)
              gs
              (mapcar (lambda (g) (let ((i -1)) (values (%dense-primitive (mapcar (lambda (c) (setq i (+ i 1)) (* c (expt l i))) g))))) gs))))))

;;; ---- polynomials in several variables -----------------------------------------------------------------------------

(defvar *factor-max-degree* 160
  "The largest degree of the one-variable image (Kronecker substitution) that FACTOR will attempt; beyond it the polynomial is returned unfactored.")

(defun %mp->dense (p i)
  (let ((v (make-list (+ (%mp-deg p i) 1) :initial-element 0)))
    (dolist (tm p) (setf (nth (nth i (car tm)) v) (cdr tm)))
    v))

(defun %dense->mp (a i nv)
  (let ((out nil) (e (length a)))
    (dolist (c (reverse a))
      (setq e (- e 1))
      (unless (zerop c) (push (cons (%set-nth (make-list nv :initial-element 0) i e) c) out)))
    (nreverse out)))

(defun %mp-squarefree (p i)
  "Yun's algorithm: a list of (part . multiplicity); P is a constant times the product of part^multiplicity."
  (let* ((dp (%mp-derivative p i)) (g (%mp-gcd p dp))
         (w (%mp-exact-quot p g)) (y (%mp-exact-quot dp g)) (z (%mp-sub y (%mp-derivative w i))) (k 1) (out nil))
    (loop while (> (%mp-deg w i) 0)
          do (let ((gi (%mp-gcd w z)))
               (when (> (%mp-deg gi i) 0) (push (cons gi k) out))
               (setq w (%mp-exact-quot w gi) y (%mp-exact-quot z gi) z (%mp-sub y (%mp-derivative w i)) k (+ k 1))))
    (nreverse out)))

(defun %kron-back (u spec nv)
  "The mpoly whose Kronecker image is the dense polynomial U; SPEC lists (variable-index weight radix) by increasing weight."
  (let ((terms nil) (e -1))
    (dolist (c u)
      (setq e (+ e 1))
      (unless (zerop c)
        (let ((mono (make-list nv :initial-element 0)))
          (do ((r spec (cdr r))) ((null r))
            (let ((q (floor e (second (car r)))))
              (setq mono (%set-nth mono (first (car r)) (if (cdr r) (mod q (third (car r))) q)))))
          (push (cons mono c) terms))))
    (sort terms (lambda (x y) (%mono> (car x) (car y))))))

(defun %mp-kronecker-factor (a)
  "The irreducible factors of the squarefree primitive integer mpoly A in two or more variables (A itself if the image is too big)."
  (let* ((nv (length (caar a))) (spec nil) (w 1))
    (dotimes (i nv)
      (when (> (%mp-deg a i) 0)
        (push (list i w (+ 1 (%mp-deg a i))) spec)
        (setq w (* w (+ 1 (%mp-deg a i))))))
    (setq spec (nreverse spec))
    (if (> (- w 1) *factor-max-degree*)
        (list a)
        (let ((u (make-list w :initial-element 0)))
          (dolist (tm a)
            (let ((e 0))
              (dolist (s spec) (setq e (+ e (* (nth (first s) (car tm)) (second s)))))
              (setf (nth e u) (+ (nth e u) (cdr tm)))))
          (multiple-value-bind (c facs) (%mp-factor (%dense->mp u 0 1))
            (declare (ignore c))
            (let ((pool nil) (f a) (out nil))
              (dolist (fk facs)
                ;; the factor T stays in the pool: a true factor without a constant term, such as x - y, has an image divisible by T
                (let ((dense (%mp->dense (car fk) 0)))
                  (dotimes (j (cdr fk)) (push (copy-list dense) pool))))
              (setq pool (nreverse pool))
              (loop while pool
                    do (let ((found nil))
                         (loop for s from 1 to (length pool)
                               do (dolist (subset (%combinations pool s))
                                    (let ((cand (%dense->mp-kron (reduce (lambda (x y) (%zp-mul x y nil)) subset) spec nv)))
                                      (when (and cand (not (%mp-const-p cand)) (null (nth-value 1 (%mp-divide f cand))))
                                        (let ((prim (values (%mp-primitive cand))))
                                          (push prim out)
                                          (setq f (values (%mp-primitive (%mp-exact-quot f cand)))
                                                pool (remove-if (lambda (x) (member x subset :test #'eq)) pool)
                                                found t)
                                          (return)))))
                                  (when found (return)))
                         (unless found (push f out) (setq pool nil f nil))))
              (when (and f (not (%mp-const-p f))) (push f out))
              (nreverse out)))))))

(defun %dense->mp-kron (u spec nv) (%kron-back u spec nv))

(defun %mp-factor-into (p add nv full)
  "Feed ADD with (factor multiplicity) for the factors of the primitive mpoly P: irreducible when FULL, else squarefree parts."
  (unless (%mp-const-p p)
    ;; monomial factors
    (dotimes (i nv)
      (let ((e (let ((mn nil)) (dolist (tm p mn) (when (or (null mn) (< (nth i (car tm)) mn)) (setq mn (nth i (car tm))))))))
        (when (and e (> e 0))
          (funcall add (%mp-var i nv) e)
          (setq p (%mp-shift p i (- e))))))
    (unless (%mp-const-p p)
      (let* ((i (dotimes (j nv nil) (when (> (%mp-deg p j) 0) (return j))))
             (cont (%mp-content-var p i)))
        (unless (%mp-const-p cont)
          (%mp-factor-into cont add nv full)
          (setq p (values (%mp-primitive (%mp-exact-quot p cont)))))
        (dolist (part (%mp-squarefree p i))
          (let ((a (values (%mp-primitive (car part)))) (k (cdr part)))
            (if (not full)
                (funcall add a k)
                (let ((nvars (let ((n 0)) (dotimes (j nv n) (when (> (%mp-deg a j) 0) (setq n (+ n 1)))))))
                  (if (= nvars 1)
                      (let ((vi (dotimes (j nv nil) (when (> (%mp-deg a j) 0) (return j)))))
                        (dolist (g (%zfactor-uni (%mp->dense a vi))) (funcall add (%dense->mp g vi nv) k)))
                      (dolist (g (%mp-kronecker-factor a)) (funcall add g k))))))))))
  nil)

(defun %mp-factor (p &optional (full t))
  "Returns (values constant factors): P = constant * product of factor^multiplicity, with factors (mpoly . multiplicity), primitive."
  (multiple-value-bind (prim c) (%mp-primitive p)
    (let* ((nv (length (caar prim))) (facs nil) (*zp-seed* 1))
      (%mp-factor-into prim (lambda (f k) (let ((cell (assoc f facs :test #'equal))) (if cell (setf (cdr cell) (+ (cdr cell) k)) (push (cons f k) facs)))) nv full)
      (setq facs (nreverse facs))
      (let ((product (%mp-const 1 nv)))
        (dolist (fk facs) (setq product (%mp-mul product (%mp-pow (car fk) (cdr fk) nv))))
        (values (* c (%mp-const-value (%mp-exact-quot prim product))) facs)))))

;;; ---- expression-level functions -----------------------------------------------------------------------------------

(defun %factor-product (c facs vars)
  (simplify (cons '* (cons c (mapcar (lambda (fk)
                                       (let ((e (%mp->expr (car fk) vars))) (if (= (cdr fk) 1) e (list 'expt e (cdr fk)))))
                                     facs)))))

(defun %factor-expr (expr full)
  (multiple-value-bind (es vars nv) (%prep (list expr))
    (multiple-value-bind (n d) (%expr->rf (car es) vars nv)
      (multiple-value-bind (n2 d2) (%rf-normalize n d nv)
        (flet ((fact (p) (if (null p) 0 (multiple-value-bind (c facs) (%mp-factor p full) (%factor-product c facs vars)))))
          (let ((ne (fact n2)))
            (if (and (%mp-const-p d2) (eql (%mp-const-value d2) 1))
                ne
                (list '/ ne (fact d2)))))))))

(defun factor (expr)
  "EXPR factored over the integers into irreducible factors, as a product (constant, factors, powers); a quotient is cancelled and its numerator and denominator factored."
  (%factor-expr expr t))

(defun factor-square-free (expr)
  "EXPR as a constant times a product of powers of pairwise coprime squarefree polynomials (no irreducible factorisation)."
  (%factor-expr expr nil))

(defun %apart-term (rem fexpr m x)
  "The fraction REM / F^M as an expression: REM is dense with rational coefficients."
  (multiple-value-bind (prim c) (%dense-primitive rem)
    (let ((num (simplify (list '* (numerator c) (poly->expr prim x))))
          (den (simplify (list '* (denominator c) (if (= m 1) fexpr (list 'expt fexpr m))))))
      (list '/ num den))))

(defun %apart-raw (expr var)
  "Partial fractions of EXPR as data: returns (values x polynomial-part parts), X the variable, POLYNOMIAL-PART a dense polynomial (or NIL), and PARTS
a list of (remainder f m) meaning remainder / f^m with dense rational REMAINDER of lower degree than the irreducible F.  Errors unless EXPR is a rational
function of one variable with rational coefficients and a non-constant denominator."
  (multiple-value-bind (es vars nv) (%prep (list expr) (and var (list var)))
    (multiple-value-bind (n0 d0) (%expr->rf (car es) vars nv)
      (multiple-value-bind (n d) (%rf-normalize n0 d0 nv)
        (when (or (/= nv 1) (null n) (%mp-const-p d)) (error "APART handles a rational function of one variable with rational coefficients"))
        (let ((x (car vars)) (nd (%mp->dense n 0)) (dd (%mp->dense d 0)))
          (multiple-value-bind (q r) (%zp-divmod nd dd nil)
            (multiple-value-bind (c facs) (%mp-factor d)
              (let* ((fs (mapcar (lambda (fk) (cons (%mp->dense (car fk) 0) (cdr fk))) facs))
                     (qs (mapcar (lambda (fk) (%dense-pow (car fk) (cdr fk))) fs))
                     (r (mapcar (lambda (a) (/ a c)) r))
                     (parts nil))
                (loop for fk in fs for qj in qs for j from 0
                      do (let* ((others (let ((pr (list 1)) (idx -1))
                                          (dolist (qo qs pr) (setq idx (+ idx 1)) (unless (= idx j) (setq pr (%zp-mul pr qo nil))))))
                                (a (if (cdr qs)
                                       (multiple-value-bind (g s tt) (%zp-xgcd others qj nil)
                                         (declare (ignore g tt))
                                         (nth-value 1 (%zp-divmod (%zp-mul r s nil) qj nil)))
                                       r))
                                (f (car fk)))
                           (dotimes (i (cdr fk))
                             (multiple-value-bind (a1 ri) (%zp-divmod a f nil)
                               (when ri (push (list ri f (- (cdr fk) i)) parts))
                               (setq a a1)))))
                (values x q (nreverse parts))))))))))

(defun apart (expr &optional var)
  "Partial fractions of a rational function of one variable with rational coefficients: a polynomial part plus fractions whose denominators are powers of irreducible polynomials."
  (multiple-value-bind (es vars nv) (%prep (list expr) (and var (list var)))
    (multiple-value-bind (n0 d0) (%expr->rf (car es) vars nv)
      (multiple-value-bind (n d) (%rf-normalize n0 d0 nv)
        (cond ((null n) 0)
              ((%mp-const-p d) (%mp->expr (%mp-scale n (/ 1 (%mp-const-value d))) vars))
              (t (multiple-value-bind (x q parts) (%apart-raw (car es) var)
                   (let ((terms nil))
                     (when q (push (poly->expr q x) terms))
                     (dolist (pt parts) (push (%apart-term (first pt) (poly->expr (second pt) x) (third pt) x) terms))
                     (let ((ts (nreverse terms))) (if (cdr ts) (cons '+ ts) (car ts)))))))))))
