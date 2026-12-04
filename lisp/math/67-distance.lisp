;;;; 67-distance.lisp -- distances between observations, and hierarchical clustering.
;;;;
;;;; (DISTANCE-MATRIX data :method m) gives the square matrix of distances between the rows of a data frame (its numeric columns)
;;;; or a matrix: Euclidean, Manhattan, maximum, Canberra, Bray-Curtis, Jaccard (presence/absence) or one minus the correlation.
;;;; Given DNA sequences (BIOSEQs) it computes their evolutionary distances instead (lisp/bio/30-phylo.lisp), as a DMATRIX: a
;;;; matrix with the names of the sequences, which HCLUST, PCOA and PERMANOVA also take.  That matrix is what PERMANOVA takes with :DISTANCES T, PCOA (68-pca.lisp) lays out in a plane, and HCLUST joins step by
;;;; step into a tree: single, complete, average (UPGMA) or Ward linkage.  CUT-TREE cuts the tree into groups;
;;;; PLOT-DENDROGRAM and GRAPH-DENDROGRAM (70-plot.lisp, 75-graph.lisp) draw it.

(in-package :cl)

(defun %numeric-column-names (d)
  "The names of the columns of data frame D whose values are all numbers or missing, and not all missing."
  (remove-if-not (lambda (n) (let ((c (remove nil (coerce (df-col d n) 'list)))) (and c (every #'realp c)))) (dframe-names d)))

(defun %observation-rows (data columns who)
  "(values rows kept total) for the observations of DATA: a data frame (its numeric COLUMNS, default all of them), a matrix (its
rows) or a sequence of sequences (each an observation).  ROWS is a list of float vectors, one per observation without a missing
value; KEPT the indices (from 0) of those observations among all TOTAL of them.  WHO names the caller in errors."
  (let ((all (cond ((dframe-p data)
                    (let* ((names (if columns (mapcar (lambda (c) (%df-column-name data c)) columns) (%numeric-column-names data)))
                           (cols (mapcar (lambda (n) (coerce (df-col data n) 'vector)) names)))
                      (when (null cols) (error "~A needs at least one numeric column" who))
                      (loop for i from 0 below (df-nrow data) collect (map 'vector (lambda (c) (aref c i)) cols))))
                   ((matrix-p data) (loop for i from 0 below (matrix-rows data) collect (matrix-row data i)))
                   ((typep data 'sequence) (map 'list (lambda (r) (coerce r 'vector)) data))
                   (t (error "~A needs a data frame, a matrix or a list of observations, not ~S" who data))))
        (rows nil) (kept nil))
    (when (and all (/= 1 (length (remove-duplicates (mapcar #'length all)))))
      (error "~A: the observations do not all have the same number of values" who))
    (loop for r in all for i from 0
          do (when (every #'realp r) (push (map 'vector (lambda (x) (float x 1d0)) r) rows) (push i kept)))
    (values (nreverse rows) (nreverse kept) (length all))))

(defparameter *distance-methods* '(:euclidean :manhattan :maximum :canberra :bray-curtis :jaccard :correlation)
  "The distances DISTANCE-MATRIX knows by name.")

(defun %distance-name (method)
  "How a distance is named in summaries and on plots: Bray-Curtis."
  (case method
    (:euclidean "Euclidean") (:manhattan "Manhattan") (:maximum "maximum") (:canberra "Canberra") (:bray-curtis "Bray-Curtis")
    (:jaccard "Jaccard") (:correlation "correlation") ((nil) "given")
    (t (if (symbolp method) (string-downcase (symbol-name method)) "custom"))))

(defun %row-distance (a b method)
  "The distance between the float vectors A and B."
  (let ((n (length a)))
    (case method
      (:euclidean (let ((s 0d0)) (dotimes (i n) (let ((d (- (aref a i) (aref b i)))) (setq s (+ s (* d d))))) (sqrt s)))
      (:manhattan (let ((s 0d0)) (dotimes (i n) (setq s (+ s (abs (- (aref a i) (aref b i)))))) s))
      (:maximum (let ((s 0d0)) (dotimes (i n) (setq s (max s (abs (- (aref a i) (aref b i)))))) s))
      (:canberra (let ((s 0d0))
                   (dotimes (i n)
                     (let ((den (+ (abs (aref a i)) (abs (aref b i)))))
                       (when (> den 0d0) (setq s (+ s (/ (abs (- (aref a i) (aref b i))) den))))))
                   s))
      (:bray-curtis (let ((num 0d0) (den 0d0))
                      (dotimes (i n) (setq num (+ num (abs (- (aref a i) (aref b i)))) den (+ den (abs (aref a i)) (abs (aref b i)))))
                      (if (> den 0d0) (/ num den) 0d0)))
      (:jaccard (let ((both 0) (either 0))
                  (dotimes (i n)
                    (let ((x (/= (aref a i) 0d0)) (y (/= (aref b i) 0d0)))
                      (when (and x y) (incf both)) (when (or x y) (incf either))))
                  (if (> either 0) (- 1d0 (/ both (float either 1d0))) 0d0)))
      (:correlation (let ((r (correlation (coerce a 'list) (coerce b 'list))))
                      (when (or (not (realp r)) (float-nan-p (float r 1d0)))
                        (error "DISTANCE-MATRIX: the correlation distance needs observations whose values are not all the same"))
                      (- 1d0 r)))
      (t (if (functionp method)
             (float (funcall method a b) 1d0)
             (error "DISTANCE-MATRIX: unknown method ~S (one of ~{~S~^, ~}, or a function of two vectors)" method *distance-methods*))))))

(defun distance-matrix (data &key (method :euclidean) columns (model :jc69))
  "The square matrix of distances between the observations of DATA: the rows of a data frame (its numeric COLUMNS, default all of
them), of a matrix, or the elements of a list of sequences.  Observations with a missing value are left out; the second value is
the list of the indices (from 0) of those kept.  METHOD is
  :euclidean    the square root of the sum of the squared differences
  :manhattan    the sum of the absolute differences
  :maximum      the largest absolute difference
  :canberra     the sum of |x - y| / (|x| + |y|), terms where both are 0 left out
  :bray-curtis  the sum of |x - y| over the sum of x + y (for counts or abundances: 0 alike, 1 nothing in common)
  :jaccard      presence and absence (a value other than 0 is present): one minus the share of what either has that both have
  :correlation  one minus the correlation of the two observations' values
or a function of two vectors of floats that returns their distance.  The result is what PERMANOVA takes with :DISTANCES T, and what
PCOA and HCLUST take with :DISTANCES T (they also take the data and a METHOD themselves).
Given a list of DNA sequences (BIOSEQs) it returns instead a DMATRIX of their evolutionary distances, which knows the names of the
sequences: MODEL is :p (the share of sites that differ), :jc69 (Jukes-Cantor, the default) or :k2p (Kimura two-parameter), and
sequences of different lengths are aligned first.  UPGMA and NEIGHBOR-JOINING build trees from it; HCLUST, PCOA and PERMANOVA take
it as it is, the names labelling the observations."
  (when (and (consp data) (fboundp 'bioseq-p) (every (lambda (x) (funcall 'bioseq-p x)) data))
    (return-from distance-matrix (funcall '%sequence-distance-matrix data :model model)))
  (multiple-value-bind (rows kept) (%observation-rows data columns "DISTANCE-MATRIX")
    (let* ((n (length rows)) (v (coerce rows 'vector)) (m (make-matrix n n)))
      (dotimes (i n)
        (loop for j from (+ i 1) below n
              do (let ((d (%row-distance (aref v i) (aref v j) method))) (setf (mref m i j) d (mref m j i) d))))
      (values m kept))))

(defun %named-distances-p (x) (and (fboundp 'dmatrix-p) (funcall 'dmatrix-p x)))

(defun %check-distances (d who)
  "D as a matrix (a DMATRIX of the bio toolkit unwrapped), with an error unless it is square and symmetric."
  (when (%named-distances-p d) (setq d (funcall 'dmatrix-matrix d)))
  (unless (and (matrix-p d) (= (matrix-rows d) (matrix-cols d)))
    (error "~A: with :DISTANCES T the data must be a square matrix of distances" who))
  (dotimes (i (matrix-rows d))
    (dotimes (j i)
      (when (> (abs (- (mref d i j) (mref d j i))) (* 1e-9 (max 1.0 (abs (mref d i j)))))
        (error "~A: the matrix of distances is not symmetric (element ~D,~D is ~A but ~D,~D is ~A)" who i j (mref d i j) j i (mref d j i)))))
  d)

;;; ---- hierarchical clustering ----------------------------------------------------------------------------------------------

(defstruct (hclust (:constructor %make-hclust) (:copier nil))
  merges heights order labels linkage method nobs rows total)
;;; MERGES is a vector of the N - 1 joins in the order they were made, each a cons (A . B) of the two things joined: a number below
;;; N is an observation (from 0), N + K the cluster made by join K.  HEIGHTS the distance at each join.  ORDER the observations in the
;;; order the tree draws them.  ROWS the indices of the observations among all TOTAL of the data (rows with a missing value are left out).

(defparameter *linkages* '(:single :complete :average :ward)
  "The ways HCLUST knows of measuring the distance between two clusters.")

(defun %linkage-name (linkage) (if (eq linkage :ward) "Ward" (string-downcase (symbol-name linkage))))

(defun %linkage-update (linkage dik djk dij ni nj nk)
  "The Lance-Williams formula: the distance from cluster K to the union of clusters I and J.  For :WARD the distances are squared."
  (ecase linkage
    (:single (min dik djk))
    (:complete (max dik djk))
    (:average (/ (+ (* ni dik) (* nj djk)) (+ ni nj)))
    (:ward (/ (- (+ (* (+ ni nk) dik) (* (+ nj nk) djk)) (* nk dij)) (+ ni nj nk)))))

(defun %labels-for (data labels kept total who)
  "The label of each kept observation, as strings: LABELS is the name of a column of the data frame DATA, or a sequence with a
label for every observation (or for every one kept); without it, the number of the observation counted from 1."
  (let ((vals (cond ((null labels) (mapcar (lambda (i) (+ i 1)) kept))
                    ((and (or (stringp labels) (symbolp labels)) (dframe-p data))
                     (let ((col (coerce (df-col data (%df-column-name data labels)) 'vector))) (mapcar (lambda (i) (aref col i)) kept)))
                    ((or (stringp labels) (symbolp labels)) (error "~A: a column name for the labels needs the data frame itself" who))
                    (t (let ((v (coerce labels 'vector)))
                         (cond ((= (length v) total) (mapcar (lambda (i) (aref v i)) kept))
                               ((= (length v) (length kept)) (coerce v 'list))
                               (t (error "~A: ~D labels for ~D observations" who (length v) total))))))))
    (map 'vector (lambda (x) (if (null x) "NA" (format nil "~A" x))) vals)))

(defun hclust (data &key (linkage :average) (method :euclidean) columns distances labels)
  "Agglomerative hierarchical clustering: start with each observation in a cluster of its own and join the two nearest clusters
until one is left.  DATA is a data frame (its numeric COLUMNS, default all of them), a matrix with a row per observation, or with
DISTANCES true a square matrix of distances (such as DISTANCE-MATRIX returns); otherwise the distances are those of METHOD (see
DISTANCE-MATRIX).  A DMATRIX (DISTANCE-MATRIX of DNA sequences) is taken as distances, its names as the labels.
LINKAGE says how far apart two clusters are:
  :single    their nearest members
  :complete  their furthest members
  :average   the mean distance between their members (UPGMA)
  :ward      Ward's minimum-variance method: the join that least increases the spread within clusters (R's \"ward.D2\")
LABELS names the observations in the plots: the name of a column of the data frame (such as \"Species\") or a sequence.  Returns an
HCLUST structure: HCLUST-MERGES, HCLUST-HEIGHTS and HCLUST-ORDER; CUT-TREE divides it into groups, PLOT-DENDROGRAM and
GRAPH-DENDROGRAM draw it."
  (unless (member linkage *linkages*) (error "HCLUST: unknown linkage ~S (one of ~{~S~^, ~})" linkage *linkages*))
  (when (%named-distances-p data)
    (setq distances t labels (or labels (funcall 'dmatrix-names data))))
  (multiple-value-bind (d kept total)
      (if distances
          (let ((m (%check-distances data "HCLUST"))) (values m (loop for i below (matrix-rows m) collect i) (matrix-rows m)))
          (multiple-value-bind (m kept) (distance-matrix data :method method :columns columns)
            (values m kept (cond ((dframe-p data) (df-nrow data)) ((matrix-p data) (matrix-rows data)) (t (length data))))))
    (let ((n (matrix-rows d)))
      (when (< n 2) (error "HCLUST needs at least two observations (there are ~D)" n))
      (let ((dist (make-array (list n n) :element-type 'double-float :initial-element 0d0))
            (active (make-array n :initial-element t)) (size (make-array n :initial-element 1))
            (id (make-array n)) (merges (make-array (- n 1))) (heights (make-array (- n 1))))
        (dotimes (i n)
          (setf (aref id i) i)
          (dotimes (j n) (let ((x (float (mref d i j) 1d0))) (setf (aref dist i j) (if (eq linkage :ward) (* x x) x)))))
        (dotimes (step (- n 1))
          (let ((bi -1) (bj -1) (best 0d0))
            (dotimes (i n)
              (when (aref active i)
                (loop for j from (+ i 1) below n
                      do (when (and (aref active j) (or (< bi 0) (< (aref dist i j) best)))
                           (setq bi i bj j best (aref dist i j))))))
            (let ((ni (aref size bi)) (nj (aref size bj)))
              (dotimes (k n)
                (when (and (aref active k) (/= k bi) (/= k bj))
                  (let ((v (%linkage-update linkage (aref dist bi k) (aref dist bj k) best ni nj (aref size k))))
                    (setf (aref dist bi k) v (aref dist k bi) v))))
              (setf (aref merges step) (cons (aref id bi) (aref id bj))
                    (aref heights step) (if (eq linkage :ward) (sqrt (max 0d0 best)) best)
                    (aref active bj) nil (aref size bi) (+ ni nj) (aref id bi) (+ n step)))))
        (let ((order nil))
          (labels ((walk (x) (if (< x n) (push x order) (let ((m (aref merges (- x n)))) (walk (car m)) (walk (cdr m))))))
            (walk (+ n n -2)))
          (%make-hclust :merges merges :heights heights :order (coerce (nreverse order) 'vector)
                        :labels (%labels-for data labels kept total "HCLUST") :linkage linkage
                        :method (if distances nil method) :nobs n :rows kept :total total))))))

(defun %hclust-groups (h joins)
  "The cluster (from 0) of each observation after the first JOINS joins of the tree H, numbered in order of the first observation
of each.  Returns a vector."
  (let* ((n (hclust-nobs h)) (parent (make-array (+ n n -1))) (merges (hclust-merges h)))
    (dotimes (i (length parent)) (setf (aref parent i) i))
    (labels ((root (x) (if (= (aref parent x) x) x (setf (aref parent x) (root (aref parent x))))))
      (dotimes (k joins)
        (let ((m (aref merges k)))
          (setf (aref parent (root (car m))) (+ n k) (aref parent (root (cdr m))) (+ n k))))
      (let ((numbers (make-hash-table)) (out (make-array n)) (next 0))
        (dotimes (i n)
          (let ((r (root i)))
            (setf (aref out i) (or (gethash r numbers) (setf (gethash r numbers) (prog1 next (incf next)))))))
        out))))

(defun cut-tree (h &key k height)
  "Cut the tree H (from HCLUST) into groups: into K groups, or where it is HEIGHT high (every join at or below HEIGHT is kept).
Returns a vector with the group of each observation, numbered from 1 in the order of the first observation of each, as R's cutree
does.  (Observations HCLUST left out for a missing value are not in it: see HCLUST-ROWS.)"
  (let* ((n (hclust-nobs h))
         (joins (cond (k (unless (and (integerp k) (<= 1 k n)) (error "CUT-TREE: K must be a whole number from 1 to ~D, not ~S" n k))
                         (- n k))
                      (height (count-if (lambda (x) (<= x height)) (hclust-heights h)))
                      (t (error "CUT-TREE needs :K or :HEIGHT")))))
    (map 'vector #'1+ (%hclust-groups h joins))))

(defun %hclust-cut-height (h k)
  "A height at which to draw the cut of the tree H into K groups: midway between the joins on either side of it."
  (let* ((hs (hclust-heights h)) (n (hclust-nobs h)) (j (- n k)))
    (cond ((<= k 1) nil)
          ((= j 0) (* 0.5 (aref hs 0)))
          (t (* 0.5 (+ (aref hs (- j 1)) (aref hs j)))))))

(defun hclust-summary (h)
  "A few lines on the tree H: what was clustered and how, and the heights of the last joins."
  (let* ((n (hclust-nobs h)) (hs (hclust-heights h)) (last (min 5 (length hs))))
    (format nil "Hierarchical clustering of ~D observations (~A linkage, ~A distances)~%Heights of the last ~D joins: ~{~A~^, ~}"
            n (%linkage-name (hclust-linkage h)) (%distance-name (hclust-method h)) last
            (loop for i from (- (length hs) 1) downto (- (length hs) last) collect (format nil "~,4F" (aref hs i))))))

(defmethod print-object ((h hclust) stream) (write-string (hclust-summary h) stream))
