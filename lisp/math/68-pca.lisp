;;;; 68-pca.lisp -- principal component analysis, and principal coordinate analysis.
;;;;
;;;; (PCA data) takes the numeric columns of a data frame (or the columns of a matrix), standardises them (or only centres them),
;;;; finds the eigenvectors of their covariance matrix with EIGEN-SYMMETRIC and returns a PCA structure: the variance of each component,
;;;; the loadings (the weights of the variables) and the scores (the observations in the new coordinates).  PLOT-PCA and GRAPH-PCA
;;;; (70-plot.lisp, 75-graph.lisp) draw the scores of two components, coloured or marked by a categorical column.
;;;;
;;;; (PCOA data :method :bray-curtis) is principal coordinate analysis (classical multidimensional scaling): it places the
;;;; observations in a space where their Euclidean distances come as close as they can to the distances between them (from
;;;; DISTANCE-MATRIX, 67-distance.lisp).  Its result is a PCA structure too, so the same plots draw it (PLOT-PCOA, GRAPH-PCOA), and
;;;; their PERMANOVA uses the original distances.

(in-package :cl)

(defstruct (pca (:constructor %make-pca) (:copier nil))
  names means scales eigenvalues loadings scores rows nobs total scale)

(defun %pca-numeric-columns (d)
  "The names of the columns of D whose values are all numbers or missing, and not all missing."
  (%numeric-column-names d))

(defun pca (data &key columns (scale t))
  "Principal component analysis of the numeric COLUMNS (default: all of them) of the data frame DATA, or of the columns of a matrix.
Rows with a missing value are left out.  With SCALE (the default) the columns are standardised first, so the analysis is of their
correlations; with SCALE NIL they are only centred.  Returns a PCA structure: PCA-EIGENVALUES (the variance of each component),
PCA-EXPLAINED (its share of the total), PCA-LOADINGS (a matrix, a column per component) and PCA-SCORES (a matrix, a row per
observation).  The sign of a component is the one that makes its largest loading positive."
  (let (names cols)
    (cond ((dframe-p data)
           (setq names (if columns (mapcar (lambda (c) (%df-column-name data c)) columns) (%pca-numeric-columns data)))
           (setq cols (mapcar (lambda (n) (coerce (df-col data n) 'vector)) names)))
          ((matrix-p data)
           (setq names (loop for j from 0 below (matrix-cols data) collect (format nil "V~D" (+ j 1))))
           (setq cols (loop for j from 0 below (matrix-cols data) collect (matrix-col data j))))
          (t (error "PCA needs a data frame or a matrix, not ~S" data)))
    (when (null cols) (error "PCA needs at least one numeric column"))
    (let* ((total (length (car cols)))
           (kept (loop for i from 0 below total when (every (lambda (c) (realp (aref c i))) cols) collect i))
           (n (length kept)) (p (length cols)))
      (when (< n 2) (error "PCA needs at least two rows without missing values (there are ~D)" n))
      (let* ((used (mapcar (lambda (c) (mapcar (lambda (i) (aref c i)) kept)) cols))
             (means (mapcar #'mean used)) (sds (mapcar (lambda (u) (if scale (std-dev u) 1.0)) used)) (z (make-matrix n p)))
        (loop for sd in sds for nm in names
              do (when (and scale (zerop sd)) (error "The column ~A is constant, so it cannot be standardised (use :scale nil)" nm)))
        (loop for u in used for m in means for sd in sds for j from 0
              do (loop for x in u for i from 0 do (setf (mref z i j) (/ (- x m) sd))))
        (multiple-value-bind (vals vecs) (eigen-symmetric (mat-scale (mat* (matrix-transpose z) z) (/ 1.0 (- n 1))))
          (let ((vecs (matrix-copy vecs)))
            (dotimes (k p)
              (let ((best 0))
                (dotimes (j p) (when (> (abs (mref vecs j k)) (abs (mref vecs best k))) (setq best j)))
                (when (< (mref vecs best k) 0) (dotimes (j p) (setf (mref vecs j k) (- (mref vecs j k)))))))
            (%make-pca :names names :means (coerce means 'vector) :scales (coerce sds 'vector)
                       :eigenvalues (map 'vector (lambda (v) (max 0.0 v)) vals) :loadings vecs :scores (mat* z vecs)
                       :rows kept :nobs n :total total :scale (and scale t))))))))

(defun pca-explained (p)
  "The share of the total variance that each component of the PCA structure P holds, as a list of fractions."
  (let* ((ev (coerce (pca-eigenvalues p) 'list)) (tot (reduce #'+ ev)))
    (mapcar (lambda (v) (if (zerop tot) 0.0 (/ v tot))) ev)))

(defun pca-summary (p)
  "A table of the components of the PCA structure P (standard deviation, proportion and cumulative proportion of the variance)
and of the loadings of its variables on the first of them."
  (let* ((k (length (pca-eigenvalues p))) (shown (min k 5)) (prop (pca-explained p)) (cum 0.0) (out nil)
         (lw (reduce #'max (mapcar #'length (pca-names p)) :initial-value 10)))
    (push (format nil "PCA of ~D observations of ~D variables (~A)" (pca-nobs p) (length (pca-names p)) (if (pca-scale p) "standardised" "centred only")) out)
    (push (%string-concat (%pad-right "" (+ lw 1)) (apply #'%string-concat (loop for j from 1 to shown collect (%pad-left (format nil "PC~D" j) 8)))) out)
    (push (%string-concat (%pad-right "Std.dev" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (%pad-left (format nil "~,3F" (sqrt (aref (pca-eigenvalues p) j))) 8)))) out)
    (push (%string-concat (%pad-right "Proportion" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (%pad-left (format nil "~,3F" (nth j prop)) 8)))) out)
    (push (%string-concat (%pad-right "Cumulative" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (progn (setq cum (+ cum (nth j prop))) (%pad-left (format nil "~,3F" cum) 8))))) out)
    (push "" out)
    (push "Loadings" out)
    (loop for nm in (pca-names p) for i from 0
          do (push (%string-concat (%pad-right nm (+ lw 1))
                                   (apply #'%string-concat (loop for j from 0 below shown collect (%pad-left (format nil "~,3F" (mref (pca-loadings p) i j)) 8)))) out))
    (join-lines (reverse out))))

(defmethod print-object ((p pca) stream) (write-string (pca-summary p) stream))

(defun %pca-index (p k)
  "The zero-based index of component K (counted from 1) of P."
  (unless (and (integerp k) (>= k 1) (<= k (length (pca-eigenvalues p)))) (error "There is no component ~A (the analysis has ~D)" k (length (pca-eigenvalues p))))
  (- k 1))

(defun %pca-label (p k)
  "The name of component K for an axis: PC1 (73.0%), or PCoA1 (41.2%) for a principal coordinate analysis."
  (format nil "~A~D (~,1F%)" (if (pcoa-p p) "PCoA" "PC") k (* 100 (nth (%pca-index p k) (pca-explained p)))))

(defun %pca-resolve (data columns scale color-by)
  "(values pca labels groups) for the plots: the PCA of DATA (a data frame, matrix or PCA structure), and, if COLOR-BY is given, the
group of each analysed row as a string and the list of the different groups in order of appearance.  COLOR-BY is the name of a column
of the data frame, or a sequence with a value for every row of the data (or for every row that was analysed)."
  (let* ((p (if (pca-p data) data (pca data :columns columns :scale scale))) (labels nil) (groups nil))
    (when color-by
      (let* ((vals (cond ((or (stringp color-by) (symbolp color-by))
                          (unless (dframe-p data) (error "A column name to colour by needs the data frame itself: give a sequence of values instead"))
                          (coerce (df-col data (%df-column-name data color-by)) 'list))
                         (t (coerce color-by 'list))))
             (vec (coerce vals 'vector)))
        (cond ((= (length vec) (pca-total p)) (setq vals (mapcar (lambda (i) (aref vec i)) (pca-rows p))))
              ((= (length vec) (pca-nobs p)) nil)
              (t (error "COLOR-BY has ~D values but the data have ~D rows (~D analysed)" (length vec) (pca-total p) (pca-nobs p))))
        (setq labels (mapcar (lambda (v) (if (null v) "NA" (format nil "~A" v))) vals))
        (dolist (l labels) (unless (member l groups :test #'string=) (setq groups (append groups (list l)))))))
    (values p labels groups)))

(defun %pca-test (p labels groups p-value permutations seed)
  "The PERMANOVA the PCA plots show: of the groups LABELS (one per analysed row) in the space of all the components of P; NIL
when there are no groups, fewer than two, as many as observations, or P-VALUE is NIL.  P-VALUE may itself be a test result, which
is then used as it is."
  (cond ((htest-p p-value) p-value)
        ((and p-value labels (>= (length groups) 2) (> (pca-nobs p) (length groups)))
         (ignore-errors (if (pcoa-p p)
                            (permanova (pcoa-distances p) labels :distances t :permutations permutations :rng (make-rng seed))
                            (permanova (pca-scores p) labels :permutations permutations :rng (make-rng seed)))))))

;;; ---- principal coordinate analysis ----------------------------------------------------------------------------------------

(defstruct (pcoa (:include pca) (:constructor %make-pcoa) (:copier nil))
  distances method negative)
;;; A PCOA is a PCA whose EIGENVALUES are the positive eigenvalues of the doubly centred matrix, SCORES the coordinates of the
;;; observations on those axes, LOADINGS and NAMES NIL.  DISTANCES is the matrix analysed, METHOD the distance (NIL when the matrix
;;; was given) and NEGATIVE the eigenvalues below zero, which distances that are not Euclidean (Bray-Curtis, ...) leave.

(defun pcoa (data &key (method :euclidean) columns distances)
  "Principal coordinate analysis (classical multidimensional scaling, Gower 1966): place the observations of DATA on axes such that
their Euclidean distances come as close as possible to the distances between them.  DATA is a data frame (its numeric COLUMNS,
default all of them), a matrix with a row per observation, or with DISTANCES true a square matrix of distances; otherwise the
distances are those of METHOD (:euclidean, :bray-curtis, :jaccard, ...: see DISTANCE-MATRIX).  With Euclidean distances the result
is the same as PCA without scaling, up to the sign of each axis.  Returns a PCOA structure, which is also a PCA: PCA-SCORES (a row per
observation, a column per axis), PCA-EIGENVALUES and PCA-EXPLAINED (shares of the sum of the positive eigenvalues).  Distances that
are not Euclidean also give negative eigenvalues, PCOA-NEGATIVE, which no axis stands for.  PLOT-PCOA and GRAPH-PCOA draw it.
A DMATRIX (DISTANCE-MATRIX of DNA sequences) is taken as distances."
  (when (%named-distances-p data) (setq distances t))
  (multiple-value-bind (d kept total)
      (if distances
          (let ((m (%check-distances data "PCOA"))) (values m (loop for i below (matrix-rows m) collect i) (matrix-rows m)))
          (multiple-value-bind (m kept) (distance-matrix data :method method :columns columns)
            (values m kept (cond ((dframe-p data) (df-nrow data)) ((matrix-p data) (matrix-rows data)) (t (length data))))))
    (let* ((n (matrix-rows d)) (b (make-matrix n n)) (rowm (make-array n :initial-element 0.0)) (all 0.0))
      (when (< n 2) (error "PCOA needs at least two observations (there are ~D)" n))
      ;; B = -1/2 J D^2 J, J the centring matrix: subtract the row and column means of -1/2 D^2 and add back the grand mean
      (dotimes (i n) (dotimes (j n) (setf (mref b i j) (* -0.5 (square (mref d i j))))))
      (dotimes (i n) (setf (aref rowm i) (/ (loop for j below n sum (mref b i j)) n)) (incf all (aref rowm i)))
      (setq all (/ all n))
      (dotimes (i n) (dotimes (j n) (setf (mref b i j) (+ (- (mref b i j) (aref rowm i) (aref rowm j)) all))))
      (multiple-value-bind (vals vecs) (eigen-symmetric b)
        (let* ((top (if (> n 0) (abs (aref vals 0)) 0.0)) (tol (* 1e-9 (max top 1e-300)))
               (k (count-if (lambda (v) (> v tol)) vals))
               (scores (make-matrix n k)))
          (dotimes (j k) (let ((s (sqrt (aref vals j)))) (dotimes (i n) (setf (mref scores i j) (* s (mref vecs i j))))))
          (%make-pcoa :names nil :eigenvalues (subseq vals 0 k) :loadings nil :scores scores :rows kept :nobs n :total total
                      :scale nil :distances d :method (if distances nil method)
                      :negative (remove-if-not (lambda (v) (< v (- tol))) (coerce vals 'list))))))))

(defun pcoa-summary (p)
  "A table of the axes of the principal coordinate analysis P: eigenvalue, proportion and cumulative proportion."
  (let* ((k (length (pca-eigenvalues p))) (shown (min k 5)) (prop (pca-explained p)) (cum 0.0) (out nil) (lw 11))
    (push (format nil "PCoA of ~D observations (~A distances): ~D axes" (pca-nobs p) (%distance-name (pcoa-method p)) k) out)
    (push (%string-concat (%pad-right "" (+ lw 1)) (apply #'%string-concat (loop for j from 1 to shown collect (%pad-left (format nil "PCoA~D" j) 9)))) out)
    (push (%string-concat (%pad-right "Eigenvalue" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (%pad-left (%short-num (aref (pca-eigenvalues p) j)) 9)))) out)
    (push (%string-concat (%pad-right "Proportion" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (%pad-left (format nil "~,3F" (nth j prop)) 9)))) out)
    (push (%string-concat (%pad-right "Cumulative" (+ lw 1))
                          (apply #'%string-concat (loop for j from 0 below shown collect (progn (setq cum (+ cum (nth j prop))) (%pad-left (format nil "~,3F" cum) 9))))) out)
    (when (pcoa-negative p)
      (push (format nil "~D negative eigenvalues (sum ~A): the distances are not Euclidean, and the proportions are of the positive ones"
                    (length (pcoa-negative p)) (%short-num (reduce #'+ (pcoa-negative p)))) out))
    (join-lines (reverse out))))

(defmethod print-object ((p pcoa) stream) (write-string (pcoa-summary p) stream))

(defun %pcoa-for-plot (data columns method distances color-by)
  "(values pcoa color-by) for PLOT-PCOA and GRAPH-PCOA: the analysis of DATA (or DATA itself if it is one), and COLOR-BY with a column
name turned into that column's values, since the plots of a PCA only look a name up in a data frame they analysed themselves."
  (values (if (pcoa-p data) data (pcoa data :method method :columns columns :distances distances))
          (if (and color-by (or (stringp color-by) (symbolp color-by)))
              (if (dframe-p data)
                  (df-col data (%df-column-name data color-by))
                  (error "A column name to colour by needs the data frame itself: give a sequence of values instead"))
              color-by)))
