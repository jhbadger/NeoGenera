;;;; 91-transforms.lisp -- Laplace, Fourier and Z transforms, and generating functions (design: docs/design/symbolic.md, S5).
;;;;
;;;; The forward transforms work on sums of terms c * t^n * exp(a t) * f(b t), f one of sin, cos, sinh, cosh (Laplace), c * n^k * r^n * f(b n)
;;;; (Z), or the three classical Fourier pairs.  The Laplace and Z transforms of t^n f and n^k f come from differentiating the transform of f.  The inverse
;;;; transforms take rational functions: partial fractions, then table entries (linear factors of any multiplicity; irreducible quadratics to the first power
;;;; for the Laplace transform).  Parameters are assumed positive wherever a sign matters.  Anything outside these forms is an error, not a guess.

(in-package :cl)

(defun %terms-of (e) (let ((x (expand e))) (cond ((eql x 0) nil) ((and (consp x) (eq (car x) '+)) (cdr x)) (t (list x)))))

(defun %linear-in-p (u var)
  "The coefficient c if U = c * VAR with c free of VAR, else NIL."
  (let ((c (handler-case (%int-coef u var) (error () nil))))
    (and c (eql (simplify (list '- u (list '* c var))) 0) c)))

(defun %decompose-term (term var trigs)
  "TERM = c * var^n * exp(a var) * f(b var): returns (values c n a kind b) with KIND NIL or one of TRIGS; NIL if TERM has another form."
  (let ((c 1) (n 0) (a 0) (kind nil) (b 0))
    (dolist (f (%factors-of term) (values (simplify c) n (simplify a) kind (simplify b)))
      (cond ((%free-of f var) (setq c (list '* c f)))
            ((eq f var) (setq n (+ n 1)))
            ((and (consp f) (eq (car f) 'expt) (eq (cadr f) var) (integerp (caddr f)) (> (caddr f) 0)) (setq n (+ n (caddr f))))
            ((and (consp f) (eq (car f) 'exp) (%linear-in-p (cadr f) var)) (setq a (list '+ a (%linear-in-p (cadr f) var))))
            ((and (consp f) (member (car f) trigs) (null kind) (%linear-in-p (cadr f) var)) (setq kind (car f) b (%linear-in-p (cadr f) var)))
            (t (return nil))))))

(defun %sum-terms (parts) (let ((e (simplify (cons '+ parts)))) (handler-case (together e) (error () e))))

(defun %nth-derivative (e var n) (dotimes (i n e) (setq e (differentiate e var))))

;;; ---- Laplace ------------------------------------------------------------------------------------------------------

(defun %laplace-base (kind a b s)
  (let ((sp (simplify (list '- s a))))
    (case kind
      ((nil) (list 'expt sp -1))
      (sin (list '/ b (list '+ (list 'expt sp 2) (list 'expt b 2))))
      (cos (list '/ sp (list '+ (list 'expt sp 2) (list 'expt b 2))))
      (sinh (list '/ b (list '- (list 'expt sp 2) (list 'expt b 2))))
      (cosh (list '/ sp (list '- (list 'expt sp 2) (list 'expt b 2)))))))

(defun laplace-transform (expr var s)
  "The Laplace transform of EXPR (a function of VAR) as a function of S: sums of constant * var^n * exp(a var) * (sin, cos, sinh or cosh of b var), by the table and
repeated differentiation in S for the powers of VAR; a rational function of S. Other forms are an error."
  (%sum-terms
   (mapcar (lambda (term)
             (multiple-value-bind (c n a kind b) (%decompose-term term var '(sin cos sinh cosh))
               (unless c (error "Cannot find the Laplace transform of ~S" term))
               (list '* c (if (evenp n) 1 -1) (%nth-derivative (%laplace-base kind a b s) s n))))
           (%terms-of expr))))

(defun %il-quad-i (m q var)
  "The inverse Laplace transform of 1/(s^2 + q)^m (rational q /= 0) as an expression in VAR, by the recurrence I_m = (I_(m-1) - J_m') / q, J_m = t I_(m-1) / (2 (m-1))."
  (if (= m 1)
      (if (> q 0) (simplify (list '/ (list 'sin (list '* (list 'sqrt q) var)) (list 'sqrt q)))
          (simplify (list '/ (list 'sinh (list '* (list 'sqrt (- q)) var)) (list 'sqrt (- q)))))
      (let* ((prev (%il-quad-i (- m 1) q var)) (j (simplify (list '/ (list '* var prev) (* 2 (- m 1))))))
        (simplify (list '/ (list '- prev (differentiate j var)) q)))))

(defun %il-quad-j (m q var)
  "The inverse Laplace transform of s/(s^2 + q)^m for m >= 2: t I_(m-1) / (2 (m-1)); for m = 1 cos or cosh."
  (if (= m 1)
      (if (> q 0) (simplify (list 'cos (list '* (list 'sqrt q) var))) (simplify (list 'cosh (list '* (list 'sqrt (- q)) var))))
      (simplify (list '/ (list '* var (%il-quad-i (- m 1) q var)) (* 2 (- m 1))))))

(defun inverse-laplace-transform (expr s var)
  "The inverse Laplace transform of EXPR, a rational function of S with rational coefficients and a proper fraction (the numerator of lower degree), as a function of VAR. Irreducible quadratic factors may be repeated."
  (multiple-value-bind (x q parts) (%apart-raw expr s)
    (declare (ignore x))
    (when q (error "The inverse Laplace transform of an improper rational function involves delta functions"))
    (simplify
     (cons '+
           (mapcar (lambda (pt)
                     (destructuring-bind (rem f m) pt
                       (case (- (length f) 1)
                         (1 (let ((a (/ (- (first f)) (second f))) (c (/ (first rem) (expt (second f) m))))
                              (list '* c (list '/ (list 'expt var (- m 1)) (%expr-factorial (- m 1))) (list 'exp (list '* a var)))))
                         (2 (let* ((aa (third f)) (p (/ (second f) (* 2 aa))) (qq (- (/ (first f) aa) (* p p))) (r1 (or (second rem) 0))
                                   (k1 (/ r1 aa)) (k2 (/ (- (first rem) (* r1 p)) aa)))
                              (declare (ignorable k1 k2))
                              (if (= m 1)
                                  (if (> qq 0)
                                      (let ((w (list 'sqrt qq)))
                                        (list '* (list 'exp (list '* (- p) var))
                                              (list '+ (list '* k1 (list 'cos (list '* w var))) (list '* (list '/ k2 w) (list 'sin (list '* w var))))))
                                      (let ((d (list 'sqrt (- qq))))
                                        (list '* (list 'exp (list '* (- p) var))
                                              (list '+ (list '* k1 (list 'cosh (list '* d var))) (list '* (list '/ k2 d) (list 'sinh (list '* d var)))))))
                                  ;; repeated quadratic: (r1 s + r0)/(A ((s+p)^2 + q))^m = e^(-p t) / A^m (r1 J_m + (r0 - r1 p) I_m)
                                  (list '* (list 'exp (list '* (- p) var)) (/ 1 (expt aa m))
                                        (list '+ (list '* r1 (%il-quad-j m qq var)) (list '* (- (first rem) (* r1 p)) (%il-quad-i m qq var)))))))
                         (t (error "An irreducible factor of degree ~D is not supported" (- (length f) 1))))))
                   parts)))))

;;; ---- Z transform and generating functions -------------------------------------------------------------------------

(defun %decompose-seq-term (term n)
  "TERM = c * n^k * r^n * f(b n): returns (values c k r kind b); R is 1 when there is no power of a constant."
  (let ((c 1) (k 0) (r 1) (kind nil) (b 0))
    (dolist (f (%factors-of term) (values (simplify c) k (simplify r) kind (simplify b)))
      (cond ((%free-of f n) (setq c (list '* c f)))
            ((eq f n) (setq k (+ k 1)))
            ((and (consp f) (eq (car f) 'expt) (eq (cadr f) n) (integerp (caddr f)) (> (caddr f) 0)) (setq k (+ k (caddr f))))
            ((and (consp f) (eq (car f) 'expt) (equal (caddr f) n) (%free-of (cadr f) n)) (setq r (list '* r (cadr f))))
            ((and (consp f) (eq (car f) 'exp) (%linear-in-p (cadr f) n)) (setq r (list '* r (list 'exp (%linear-in-p (cadr f) n)))))
            ((and (consp f) (member (car f) '(sin cos)) (null kind) (%linear-in-p (cadr f) n)) (setq kind (car f) b (%linear-in-p (cadr f) n)))
            (t (return nil))))))

(defun %z-base (r kind b z)
  (let ((den (list '+ (list 'expt z 2) (list '* -2 r z (list 'cos b)) (list 'expt r 2))))
    (case kind
      ((nil) (list '/ z (list '- z r)))
      (cos (list '/ (list '* z (list '- z (list '* r (list 'cos b)))) den))
      (sin (list '/ (list '* r z (list 'sin b)) den)))))

(defun z-transform (expr n z)
  "The Z transform (sum over n >= 0 of x(n) z^-n, where it converges) of EXPR as a function of Z: sums of constant * n^k * r^n * (sin or cos of b n), with r possibly exp(u).
Powers of n come from applying -z d/dz to the transform."
  (%sum-terms
   (mapcar (lambda (term)
             (multiple-value-bind (c k r kind b) (%decompose-seq-term term n)
               (unless c (error "Cannot find the Z transform of ~S" term))
               (let ((g (%z-base r kind b z)))
                 (dotimes (i k) (setq g (simplify (list '* -1 z (differentiate g z)))))
                 (list '* c g))))
           (%terms-of expr))))

(defun %falling (n k) (simplify (cons '* (loop for i from 0 below k collect (list '- n i)))))

(defun inverse-z-transform (expr z n)
  "The inverse Z transform of EXPR, a rational function of Z with rational coefficients and no poles at infinity beyond a constant: linear factors (any multiplicity) give
binomial(n, m-1) a^(n-m+1); a pole at 0 gives (kronecker-delta n k); an irreducible quadratic factor (to the first power) gives rho^n times cos and sin of n theta, or two real powers."
  (let* ((e (simplify (list '/ expr z))))
    (multiple-value-bind (x q parts) (%apart-raw e z)
      (declare (ignore x))
      (when q (error "The Z transform has a pole at infinity: the sequence is not causal"))
      (simplify
       (cons '+
             (mapcar (lambda (pt)
                       (destructuring-bind (rem f m) pt
                         (cond
                           ((= (length f) 2)
                            (let ((a (/ (- (first f)) (second f))) (c (/ (first rem) (expt (second f) m))))
                              (if (zerop a)
                                  (list '* c (list 'kronecker-delta n (- m 1)))
                                  (list '* c (list '/ (%falling n (- m 1)) (%expr-factorial (- m 1))) (list 'expt a (list '- n (- m 1)))))))
                           ((and (= (length f) 3) (= m 1))
                            ;; (r1 z + r0) / (A (z^2 + b z + c)): real irrational poles, or complex ones as rho^n (cos, sin)(n theta)
                            (let* ((aa (third f)) (b (/ (second f) aa)) (cc (/ (first f) aa)) (r1 (or (second rem) 0)) (r0 (first rem)) (disc (- (* b b) (* 4 cc))))
                              (if (> disc 0)
                                  (let* ((sd (list 'sqrt disc)) (z1 (list '/ (list '+ (- b) sd) 2)) (z2 (list '/ (list '- (- b) sd) 2)))
                                    (list '* (/ 1 aa)
                                          (list '+ (list '* (list '/ (list '+ (list '* r1 z1) r0) sd) (list 'expt z1 n))
                                                (list '* (list '/ (list '+ (list '* r1 z2) r0) (list '- sd)) (list 'expt z2 n)))))
                                  (let* ((rho (list 'sqrt cc)) (w (list 'sqrt (- cc (/ (* b b) 4)))) (cth (- (/ b 2)))
                                         (theta (cond ((zerop cth) (list '* 1/2 'pi)) ((> cth 0) (list 'atan (list '/ w cth))) (t (list '+ 'pi (list 'atan (list '/ w cth)))))))
                                    (list '* (/ 1 aa) (list 'expt rho n)
                                          (list '+ (list '* r1 (list 'cos (list '* n theta)))
                                                (list '* (list '/ (- r0 (/ (* r1 b) 2)) w) (list 'sin (list '* n theta)))))))))
                           ((= (length f) 3) (error "Repeated complex poles are not supported by the inverse Z transform"))
                           (t (error "A pole factor of degree ~D is not supported by the inverse Z transform" (- (length f) 1))))))
                     parts))))))

(defun generating-function (expr n x)
  "The generating function, the sum over n >= 0 of EXPR(n) x^n (where it converges), for the sequences ZTRANSFORM handles: the Z transform with z = 1/x."
  (let ((zt (z-transform expr n '%gz)))
    (%sum-terms (list (substitute-expr zt '%gz (list 'expt x -1))))))

;;; ---- Fourier ------------------------------------------------------------------------------------------------------
;;; FourierTransform[f, t, w] = 1/sqrt(2 pi) * integral of f(t) exp(i w t) dt, as in Mathematica's default convention.

(defun %fourier-match (term var)
  "TERM = c * g(var) for g one of exp(-a var^2), exp(-a abs(var)), 1/(var^2 + a2): returns (values c kind a)."
  (let ((c 1) (kind nil) (a nil))
    (dolist (f (%factors-of term) (and kind (values (simplify c) kind a)))
      (cond ((%free-of f var) (setq c (list '* c f)))
            (kind (return nil))
            ((and (consp f) (eq (car f) 'exp))
             (let* ((u (cadr f)) (k2 (handler-case (simplify (list '* 1/2 (differentiate (differentiate u var) var))) (error () nil))))
               (cond ((and k2 (%free-of k2 var) (not (eql k2 0)) (eql (simplify (list '- u (list '* k2 (list 'expt var 2)))) 0)) (setq kind :gauss a (simplify (list '- k2))))
                     ((and (consp u) (eq (car u) '*) (member (list 'abs var) (cdr u) :test #'equal)
                           (every (lambda (x) (or (equal x (list 'abs var)) (%free-of x var))) (cdr u)))
                      (setq kind :abs a (simplify (list '- (cons '* (remove (list 'abs var) (cdr u) :test #'equal :count 1))))))
                     ((equal u (list '* -1 (list 'abs var))) (setq kind :abs a 1))
                     (t (return nil)))))
            ((and (consp f) (eq (car f) 'expt) (eql (caddr f) -1) (consp (cadr f)) (eq (car (cadr f)) '+))
             (let ((cl (handler-case (poly-coefficient-list (cadr f) var) (error () nil))))
               (if (and cl (= (length cl) 3) (eql (second cl) 0) (eql (third cl) 1) (%free-of (first cl) var))
                   (setq kind :cauchy a (simplify (list 'sqrt (first cl))))
                   (return nil))))
            (t (return nil))))))

(defun %fourier-pair (kind a w forward)
  (let ((a a))
    (ecase kind
      (:gauss (if forward
                  (list '* (list 'expt (list '* 2 a) -1/2) (list 'exp (list '* -1/4 (list 'expt w 2) (list 'expt a -1))))
                  nil))
      (:abs (if forward (list '* (list 'sqrt (list '/ 2 'pi)) a (list 'expt (list '+ (list 'expt a 2) (list 'expt w 2)) -1)) nil))
      (:cauchy (if forward (list '* (list 'sqrt (list '/ 'pi 2)) (list 'expt a -1) (list 'exp (list '* -1 a (list 'abs w)))) nil)))))

(defun fourier-transform (expr var w)
  "The Fourier transform 1/sqrt(2 pi) * integral of EXPR exp(i W VAR) dVAR of constant multiples of exp(-a var^2), exp(-a abs(var)) and 1/(var^2 + a^2); the parameters a are assumed positive."
  (%sum-terms
   (mapcar (lambda (term)
             (multiple-value-bind (c kind a) (%fourier-match term var)
               (unless kind (error "Cannot find the Fourier transform of ~S" term))
               (list '* c (%fourier-pair kind a w t))))
           (%terms-of expr))))

(defun %inv-fourier-match (term w)
  (let ((c 1) (kind nil) (a nil))
    (dolist (f (%factors-of term) (and kind (values (simplify c) kind a)))
      (cond ((%free-of f w) (setq c (list '* c f)))
            (kind (return nil))
            ((and (consp f) (eq (car f) 'exp))
             (let* ((u (cadr f)) (k2 (handler-case (simplify (list '* 1/2 (differentiate (differentiate u w) w))) (error () nil))))
               (cond ((and k2 (%free-of k2 w) (not (eql k2 0)) (eql (simplify (list '- u (list '* k2 (list 'expt w 2)))) 0)) (setq kind :gauss a (simplify (list '- k2))))
                     ((equal u (list '* -1 (list 'abs w))) (setq kind :abs a 1))
                     ((and (consp u) (eq (car u) '*) (member (list 'abs w) (cdr u) :test #'equal))
                      (setq kind :abs a (simplify (list '- (cons '* (remove (list 'abs w) (cdr u) :test #'equal :count 1))))))
                     (t (return nil)))))
            ((and (consp f) (eq (car f) 'expt) (eql (caddr f) -1) (consp (cadr f)) (eq (car (cadr f)) '+))
             (let ((cl (handler-case (poly-coefficient-list (cadr f) w) (error () nil))))
               (if (and cl (= (length cl) 3) (eql (second cl) 0) (eql (third cl) 1) (%free-of (first cl) w))
                   (setq kind :cauchy a (simplify (list 'sqrt (first cl))))
                   (return nil))))
            (t (return nil))))))

(defun inverse-fourier-transform (expr w var)
  "The inverse Fourier transform (1/sqrt(2 pi) * integral of EXPR exp(-i W VAR) dW) of constant multiples of exp(-k w^2), exp(-a abs(w)) and 1/(w^2 + a^2); parameters assumed positive."
  (%sum-terms
   (mapcar (lambda (term)
             (multiple-value-bind (c kind a) (%inv-fourier-match term w)
               (unless kind (error "Cannot find the inverse Fourier transform of ~S" term))
               (list '* c
                     (ecase kind
                       ;; exp(-k w^2) = (2 a)^(1/2) FT[exp(-a t^2)] with a = 1/(4k)
                       (:gauss (list '* (list 'expt (list '* 2 a) -1/2) (list 'exp (list '* -1/4 (list 'expt var 2) (list 'expt a -1)))))
                       ;; exp(-a |w|) = a sqrt(pi/2) FT[1/(t^2 + a^2)] ... inverse is a sqrt(2/pi) / (t^2 + a^2)
                       (:abs (list '* (list 'sqrt (list '/ 2 'pi)) a (list 'expt (list '+ (list 'expt var 2) (list 'expt a 2)) -1)))
                       ;; 1/(w^2 + a^2) = sqrt(pi/2) / a * FT[exp(-a |t|)]
                       (:cauchy (list '* (list 'sqrt (list '/ 'pi 2)) (list 'expt a -1) (list 'exp (list '* -1 a (list 'abs var)))))))))
           (%terms-of expr))))
