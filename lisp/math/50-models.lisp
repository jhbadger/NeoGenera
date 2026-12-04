;;;; 50-models.lisp -- linear and generalized linear models.

(in-package :cl)

(defstruct (lm-fit (:copier nil) (:constructor %make-lm-fit))
  names coefficients std-errors t-values p-values residuals fitted r-squared adj-r-squared sigma
  df-residual df-model f-statistic f-p-value n design response intercept
  weights included xtxinv n-total)

(defun %design-matrix (predictors n intercept)
  "A design matrix from PREDICTORS (a matrix, a list of columns, or one column)."
  (let* ((cols (cond ((matrix-p predictors) (loop for j from 0 below (matrix-cols predictors) collect (matrix-col predictors j)))
                     ((and (listp predictors) (or (null predictors) (not (realp (car predictors))))) predictors)
                     (t (list predictors))))
         (cols (mapcar #'%seq->vec cols)) (p (+ (length cols) (if intercept 1 0))) (x (make-matrix n p)) (j 0))
    (when intercept (dotimes (i n) (setf (mref x i 0) 1.0)) (setq j 1))
    (dolist (c cols) (dotimes (i n) (setf (mref x i j) (float (aref c i)))) (setq j (+ j 1)))
    x))

(defun %coef-names (names ncols intercept)
  (append (if intercept (list "(Intercept)") nil)
          (or names (loop for i from 1 to (- ncols (if intercept 1 0)) collect (format nil "x~D" i)))))

(defun %inverse-xtx (x)
  "(X^T X)^-1 computed from the R factor of a QR decomposition."
  (let* ((r1 (%qr-reduce x nil)) (ri (matrix-inverse r1)))
    (mat* ri (matrix-transpose ri))))

;;; The fit is made from the cases that are INCLUDED, each weighted by its weight; FITTED and RESIDUALS are for all N-TOTAL cases
;;; (so an excluded outlier still shows its residual), N is the number of cases used.

(defun %lm-included (spec n)
  "A vector of N booleans from SPEC: NIL (every case), a list of case indices (from 0), or a list of N true/false values."
  (let ((v (make-array n :initial-element nil)))
    (if (null spec)
        (fill v t)
        (let ((items (%seq->list spec)))
          (cond ((every #'integerp items)
                 (dolist (i items) (unless (and (>= i 0) (< i n)) (error "Case ~D is out of range (the cases are numbered from 0 to ~D)" i (- n 1))) (setf (aref v i) t)))
                ((= (length items) n) (loop for it in items for i from 0 do (setf (aref v i) (and it t))))
                (t (error "INCLUDED must be a list of case indices, or one true/false value for each of the ~D cases" n)))))
    v))

(defun %lm-weights (spec n)
  "A vector of N non-negative weights from SPEC (NIL means all 1)."
  (if (null spec)
      (make-array n :initial-element 1.0)
      (let ((w (map 'vector #'float (%seq->list spec))))
        (unless (= (length w) n) (error "There must be one weight for each of the ~D cases, not ~D" n (length w)))
        (when (some (lambda (v) (< v 0.0)) w) (error "Weights must not be negative"))
        w)))

(defun %lm-fit-matrix (x yv names intercept weights included)
  "Weighted least squares of YV on the design matrix X over the INCLUDED cases (see LM)."
  (let* ((n (length yv)) (p (matrix-cols x)) (idx (loop for i from 0 below n when (aref included i) collect i)) (m (length idx))
         (xw (make-matrix m p)) (yw (make-array m)) (r 0))
    (when (<= m p) (error "Only ~D cases are included, but there are ~D coefficients to estimate" m p))
    (dolist (i idx)
      (let ((sw (sqrt (aref weights i))))
        (dotimes (j p) (setf (mref xw r j) (* sw (mref x i j))))
        (setf (aref yw r) (* sw (aref yv i))))
      (setq r (+ r 1)))
    (let* ((beta (least-squares xw yw)) (fitted (mat-vec x beta)) (resid (v- yv fitted))
           (rss (let ((s 0.0)) (dolist (i idx s) (setq s (+ s (* (aref weights i) (square (aref resid i))))))))
           (dfr (- m p)) (sigma2 (/ rss dfr)) (xtxinv (%inverse-xtx xw)) (cov (mat-scale xtxinv sigma2))
           (se (let ((v (make-array p :initial-element 0.0))) (dotimes (i p) (setf (aref v i) (sqrt (mref cov i i)))) v))
           (tv (map 'vector #'%sdiv beta se))
           (pv (map 'vector (lambda (tt) (if (float-infinity-p tt) 0.0 (* 2.0 (pt (- (abs tt)) dfr)))) tv))
           (sw (let ((s 0.0)) (dolist (i idx s) (setq s (+ s (aref weights i))))))
           (ybar (/ (let ((s 0.0)) (dolist (i idx s) (setq s (+ s (* (aref weights i) (aref yv i)))))) sw))
           (tss (let ((s 0.0))
                  (dolist (i idx s) (setq s (+ s (* (aref weights i) (square (if intercept (- (aref yv i) ybar) (aref yv i)))))))))
           (dfm (if intercept (- p 1) p))
           (r2 (- 1.0 (%sdiv rss tss)))
           (adj (- 1.0 (* (- 1.0 r2) (/ (if intercept (- m 1.0) (float m)) dfr))))
           (fstat (if (> dfm 0) (%sdiv (/ (- tss rss) dfm) sigma2) nil)))
      (%make-lm-fit :names names :coefficients beta :std-errors se :t-values tv :p-values pv
                    :residuals resid :fitted fitted :r-squared r2 :adj-r-squared adj :sigma (sqrt sigma2)
                    :df-residual dfr :df-model dfm :f-statistic fstat
                    :f-p-value (and fstat (if (float-infinity-p fstat) 0.0 (pf fstat dfm dfr :lower nil)))
                    :n m :design x :response yv :intercept intercept :weights weights :included included :xtxinv xtxinv :n-total n))))

(defun lm (y predictors &key (intercept t) names weights included)
  "Fit a linear model of the response Y on PREDICTORS (a column, a list of columns, or a matrix) by least squares.  WEIGHTS gives
one non-negative weight per case (weighted least squares: the error variances are taken to be inversely proportional to them).
INCLUDED restricts the fit to some cases: a list of case numbers (counting from 0) or one true/false value per case; the other
cases are left out of the fit but still get fitted values and residuals.  See LM-LEVERAGES, LM-COOKS-DISTANCES and the other
diagnostics, and LM-REFIT."
  (let* ((yv (map 'vector #'float (%seq->list y))) (n (length yv)) (x (%design-matrix predictors n intercept)))
    (%lm-fit-matrix x yv (%coef-names names (matrix-cols x) intercept) intercept (%lm-weights weights n) (%lm-included included n))))

(defun lm-refit (fit &key (weights nil weights-p) (included nil included-p))
  "Fit the model of FIT again with new WEIGHTS and/or a new INCLUDED set of cases (see LM); whatever is not given is kept."
  (%lm-fit-matrix (lm-fit-design fit) (lm-fit-response fit) (lm-fit-names fit) (lm-fit-intercept fit)
                  (if weights-p (%lm-weights weights (lm-fit-n-total fit)) (lm-fit-weights fit))
                  (if included-p (%lm-included included (lm-fit-n-total fit)) (lm-fit-included fit))))

(defun lm-exclude (fit &rest cases)
  "Fit the model of FIT again without the cases numbered CASES (counting from 0), on top of any already left out."
  (let ((inc (copy-seq (lm-fit-included fit))))
    (dolist (c cases) (unless (and (integerp c) (>= c 0) (< c (lm-fit-n-total fit))) (error "No case number ~S" c)) (setf (aref inc c) nil))
    (%lm-fit-matrix (lm-fit-design fit) (lm-fit-response fit) (lm-fit-names fit) (lm-fit-intercept fit) (lm-fit-weights fit) inc)))

;;; ---- regression diagnostics -----------------------------------------------------------------------------------------------

(defun lm-leverages (fit)
  "The leverage (diagonal of the hat matrix) of each case, a vector: w x'(X'WX)^-1 x.  Cases left out of the fit get the same
formula, which measures how far they sit from the cases used."
  (let* ((x (lm-fit-design fit)) (c (lm-fit-xtxinv fit)) (p (matrix-cols x)) (n (lm-fit-n-total fit)) (h (make-array n)))
    (dotimes (i n h)
      (let ((s 0.0))
        (dotimes (j p) (dotimes (k p) (setq s (+ s (* (mref x i j) (mref c j k) (mref x i k))))))
        (setf (aref h i) (* (aref (lm-fit-weights fit) i) s))))))

(defun lm-studentized-residuals (fit)
  "The internally studentized residuals, a vector: sqrt(w) e / (sigma sqrt(1 - h)).  A case left out of the fit has variance
sigma^2 (1/w + x'Cx), so its residual is divided by sigma sqrt(1 + h)."
  (let* ((h (lm-leverages fit)) (n (lm-fit-n-total fit)) (out (make-array n)))
    (dotimes (i n out)
      (let* ((inc (aref (lm-fit-included fit) i)) (den (* (lm-fit-sigma fit) (sqrt (if inc (- 1.0 (aref h i)) (+ 1.0 (aref h i)))))))
        (setf (aref out i) (if (< den 1e-12) nil (/ (* (sqrt (aref (lm-fit-weights fit) i)) (aref (lm-fit-residuals fit) i)) den)))))))

(defun lm-externally-studentized-residuals (fit)
  "The externally studentized (deleted, 'R-student') residuals, a vector: each residual divided by an estimate of sigma made
without that case.  Cases left out of the fit were not in the estimate anyway, so they get their internally studentized value."
  (let* ((h (lm-leverages fit)) (n (lm-fit-n-total fit)) (out (make-array n)) (dfr (lm-fit-df-residual fit))
         (rss (* (square (lm-fit-sigma fit)) dfr)) (internal (lm-studentized-residuals fit)))
    (dotimes (i n out)
      (let ((r (aref internal i)))
        (setf (aref out i)
              (cond ((null r) nil)
                    ((not (aref (lm-fit-included fit) i)) r)
                    ((< dfr 2) nil)
                    (t (let ((s2 (/ (- rss (* (square (aref (lm-fit-residuals fit) i)) (aref (lm-fit-weights fit) i) (/ 1.0 (- 1.0 (aref h i))))) (- dfr 1))))
                         (if (<= s2 0.0) nil (* r (sqrt (/ (lm-fit-sigma-squared fit) s2))))))))))))

(defun lm-fit-sigma-squared (fit)
  "The estimated error variance of FIT."
  (square (lm-fit-sigma fit)))

(defun lm-cooks-distances (fit)
  "Cook's distance of each case, a vector: r^2 h / (p (1 - h)) with r the internally studentized residual and h the leverage.
Cases left out of the fit have no Cook's distance (NIL)."
  (let* ((h (lm-leverages fit)) (r (lm-studentized-residuals fit)) (n (lm-fit-n-total fit)) (p (matrix-cols (lm-fit-design fit))) (out (make-array n)))
    (dotimes (i n out)
      (setf (aref out i) (and (aref (lm-fit-included fit) i) (aref r i) (< (aref h i) (- 1.0 1e-12))
                              (/ (* (square (aref r i)) (aref h i)) (* p (- 1.0 (aref h i)))))))))

(defun lm-diagnostics (fit)
  "A data frame with one row per case: its number, whether it was included, fitted value, residual, leverage, studentized
residual, externally studentized residual and Cook's distance."
  (let ((n (lm-fit-n-total fit)))
    (make-dframe '("case" "included" "fitted" "residual" "leverage" "studentized" "external" "cooks.d")
                 (list (loop for i from 0 below n collect i) (coerce (lm-fit-included fit) 'list)
                       (lm-fit-fitted fit) (lm-fit-residuals fit) (lm-leverages fit)
                       (lm-studentized-residuals fit) (lm-externally-studentized-residuals fit) (lm-cooks-distances fit)))))

(defun polyfit (x y degree)
  "Least squares polynomial fit of DEGREE; returns an LM-FIT whose coefficients run from the constant term upward."
  (lm y (loop for k from 1 to degree collect (map 'vector (lambda (v) (expt (float v) k)) (%seq->vec x)))
      :names (loop for k from 1 to degree collect (format nil "x^~D" k))))

(defun lm-predict (fit rows)
  "Predictions of FIT for ROWS, a list of lists of predictor values (without the intercept)."
  (mapcar (lambda (row)
            (let ((s 0.0) (j 0) (b (lm-fit-coefficients fit)))
              (when (lm-fit-intercept fit) (setq s (aref b 0) j 1))
              (dolist (v (%seq->list row)) (setq s (+ s (* v (aref b j)))) (setq j (+ j 1)))
              s))
          rows))

(defun lm-confint (fit &optional (level 0.95))
  "Confidence intervals for the coefficients of FIT: a list of (lower upper)."
  (let ((q (qt (- 1.0 (/ (- 1.0 level) 2.0)) (lm-fit-df-residual fit))))
    (loop for b across (lm-fit-coefficients fit) for s across (lm-fit-std-errors fit) collect (list (- b (* q s)) (+ b (* q s))))))

(defun %sig-stars (p) (cond ((< p 0.001) "***") ((< p 0.01) "**") ((< p 0.05) "*") ((< p 0.1) ".") (t "")))

(defmethod print-object ((f lm-fit) stream)
  (format stream "~%Coefficients:~%~16A ~12A ~12A ~9A ~12A~%" "" "Estimate" "Std. Error" "t value" "Pr(>|t|)")
  (loop for nm in (lm-fit-names f) for b across (lm-fit-coefficients f) for s across (lm-fit-std-errors f)
        for tv across (lm-fit-t-values f) for p across (lm-fit-p-values f)
        do (format stream "~16A ~12A ~12A ~9A ~12A ~A~%" nm (%fmt-num b) (%fmt-num s) (%fmt-num tv) (%fmt-num p) (%sig-stars p)))
  (format stream "~%Residual standard error: ~A on ~D degrees of freedom~%" (%fmt-num (lm-fit-sigma f)) (lm-fit-df-residual f))
  (format stream "Multiple R-squared: ~A, Adjusted R-squared: ~A~%" (%fmt-num (lm-fit-r-squared f)) (%fmt-num (lm-fit-adj-r-squared f)))
  (when (lm-fit-f-statistic f)
    (format stream "F-statistic: ~A on ~D and ~D DF, p-value: ~A~%" (%fmt-num (lm-fit-f-statistic f)) (lm-fit-df-model f) (lm-fit-df-residual f) (%fmt-num (lm-fit-f-p-value f)))))

;;; ---- generalized linear models (IRLS) ---------------------------------------------------------------------------

(defstruct (glm-fit (:copier nil) (:constructor %make-glm-fit))
  family names coefficients std-errors z-values p-values fitted deviance null-deviance df-residual df-null aic iterations converged design response)

(defun %family-parts (family)
  "Returns (values linkinv dmu/deta variance deviance-unit loglik-unit) for the family."
  (ecase family
    (:gaussian (values (lambda (e) e) (lambda (e) (declare (ignore e)) 1.0) (lambda (mu) (declare (ignore mu)) 1.0)
                       (lambda (y mu) (square (- y mu))) nil))
    (:binomial (values (lambda (e) (/ 1.0 (+ 1.0 (exp (- e)))))
                       (lambda (e) (let ((m (/ 1.0 (+ 1.0 (exp (- e)))))) (max 1e-12 (* m (- 1.0 m)))))
                       (lambda (mu) (* mu (- 1.0 mu)))
                       (lambda (y mu) (* 2.0 (+ (if (> y 0) (* y (log (/ y mu))) 0.0) (if (< y 1) (* (- 1.0 y) (log (/ (- 1.0 y) (- 1.0 mu)))) 0.0))))
                       (lambda (y mu) (+ (* y (log mu)) (* (- 1.0 y) (log (- 1.0 mu)))))))
    (:poisson (values (lambda (e) (exp e)) (lambda (e) (exp e)) (lambda (mu) mu)
                      (lambda (y mu) (* 2.0 (- (if (> y 0) (* y (log (/ y mu))) 0.0) (- y mu))))
                      (lambda (y mu) (- (* y (log mu)) mu (log-factorial (round y))))))))

(defun glm (y predictors &key (family :binomial) (intercept t) names (max-iterations 50))
  "Fit a generalized linear model by iteratively reweighted least squares.  FAMILY is :gaussian, :binomial (logit link,
Y in [0,1]) or :poisson (log link)."
  (let* ((yv (map 'vector #'float (%seq->vec y))) (n (length yv)) (x (%design-matrix predictors n intercept)) (p (matrix-cols x)))
    (multiple-value-bind (linkinv dmu var devunit llunit) (%family-parts family)
      (let* ((mu (map 'vector (lambda (v) (case family (:binomial (/ (+ v 0.5) 2.0)) (:poisson (+ v 0.1)) (t v))) yv))
             (eta (map 'vector (lambda (m) (case family (:binomial (log (/ m (- 1.0 m)))) (:poisson (log m)) (t m))) mu))
             (beta (make-array p :initial-element 0.0)) (dev-old 1e300) (dev 0.0) (iters 0) (converged nil))
        (dotimes (it max-iterations)
          (setq iters (+ it 1))
          (let* ((w (make-array n :initial-element 0.0)) (z (make-array n :initial-element 0.0)))
            (dotimes (i n)
              (let* ((d (funcall dmu (aref eta i))) (vv (funcall var (aref mu i))))
                (setf (aref w i) (sqrt (/ (* d d) vv)))
                (setf (aref z i) (* (aref w i) (+ (aref eta i) (/ (- (aref yv i) (aref mu i)) d))))))
            (let ((xw (make-matrix n p)))
              (dotimes (i n) (dotimes (j p) (setf (mref xw i j) (* (aref w i) (mref x i j)))))
              (setq beta (least-squares xw z))))
          (setq eta (mat-vec x beta))
          (setq mu (map 'vector linkinv eta))
          (when (eq family :binomial) (setq mu (map 'vector (lambda (m) (max 1e-14 (min (- 1.0 1e-14) m))) mu)))
          (setq dev (sum (loop for i from 0 below n collect (funcall devunit (aref yv i) (aref mu i)))))
          (when (< (abs (- dev dev-old)) (* 1e-10 (+ (abs dev) 0.1))) (setq converged t) (return))
          (setq dev-old dev))
        (let* ((ybar (mean yv)) (null-dev (sum (loop for i from 0 below n collect (funcall devunit (aref yv i) (case family (:gaussian ybar) (:poisson ybar) (t (max 1e-14 (min (- 1.0 1e-14) ybar)))))))))
          (let* ((w2 (make-matrix n p)) (disp (if (eq family :gaussian) (/ dev (- n p)) 1.0)))
            (dotimes (i n)
              (let* ((d (funcall dmu (aref eta i))) (wi (/ (* d d) (funcall var (aref mu i)))))
                (dotimes (j p) (setf (mref w2 i j) (* (sqrt wi) (mref x i j))))))
            (let* ((cov (mat-scale (%inverse-xtx w2) disp))
                   (se (let ((v (make-array p :initial-element 0.0))) (dotimes (i p) (setf (aref v i) (sqrt (mref cov i i)))) v))
                   (zv (map 'vector #'%sdiv beta se))
                   (pv (map 'vector (lambda (zz) (if (eq family :gaussian) (* 2.0 (pt (- (abs zz)) (- n p))) (* 2.0 (pnorm (- (abs zz)))))) zv))
                   (aic (if llunit (+ (* -2.0 (sum (loop for i from 0 below n collect (funcall llunit (aref yv i) (aref mu i))))) (* 2.0 p))
                            (+ (* n (+ (log (* 2.0 pi (/ dev n))) 1.0)) (* 2.0 (+ p 1))))))
              (%make-glm-fit :family family :names (%coef-names names p intercept) :coefficients beta :std-errors se :z-values zv :p-values pv
                             :fitted mu :deviance dev :null-deviance null-dev :df-residual (- n p) :df-null (- n (if intercept 1 0))
                             :aic aic :iterations iters :converged converged :design x :response yv))))))))

(defun glm-predict (fit rows &key (type :response))
  "Predictions of the GLM FIT for ROWS (lists of predictor values): :response (mean scale) or :link."
  (mapcar (lambda (row)
            (let* ((b (glm-fit-coefficients fit)) (s (aref b 0)) (j 1))
              (dolist (v (%seq->list row)) (setq s (+ s (* v (aref b j)))) (setq j (+ j 1)))
              (if (eq type :link) s
                  (ecase (glm-fit-family fit) (:gaussian s) (:binomial (/ 1.0 (+ 1.0 (exp (- s))))) (:poisson (exp s))))))
          rows))

(defmethod print-object ((f glm-fit) stream)
  (format stream "~%Family: ~A~%Coefficients:~%~16A ~12A ~12A ~9A ~12A~%" (string-downcase (symbol-name (glm-fit-family f))) "" "Estimate" "Std. Error" "z value" "Pr(>|z|)")
  (loop for nm in (glm-fit-names f) for b across (glm-fit-coefficients f) for s across (glm-fit-std-errors f)
        for z across (glm-fit-z-values f) for p across (glm-fit-p-values f)
        do (format stream "~16A ~12A ~12A ~9A ~12A ~A~%" nm (%fmt-num b) (%fmt-num s) (%fmt-num z) (%fmt-num p) (%sig-stars p)))
  (format stream "~%Null deviance: ~A on ~D degrees of freedom~%Residual deviance: ~A on ~D degrees of freedom~%AIC: ~A~%Fisher scoring iterations: ~D~%"
          (%fmt-num (glm-fit-null-deviance f)) (glm-fit-df-null f) (%fmt-num (glm-fit-deviance f)) (glm-fit-df-residual f)
          (%fmt-num (glm-fit-aic f)) (glm-fit-iterations f)))
