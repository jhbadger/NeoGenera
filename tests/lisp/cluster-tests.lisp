;;;; cluster-tests.lisp -- distances, principal coordinate analysis, hierarchical clustering and their plots.

(in-package :cl)

(defun %cl-close (a b &optional (tolerance 1e-9)) (< (abs (- a b)) tolerance))

(deftest eigen-symmetric-large
  ;; Householder and QL: a 60 x 60 random symmetric matrix is decomposed, A V = V diag(values), V orthonormal, values decreasing
  (let* ((n 60) (r (make-rng 7)) (a (make-matrix n n)))
    (dotimes (i n) (dotimes (j (+ i 1)) (let ((v (rand-normal 0.0 1.0 r))) (setf (mref a i j) v (mref a j i) v))))
    (multiple-value-bind (vals vecs) (eigen-symmetric a)
      (is (matrix-equal (mat* a vecs) (mat* vecs (diagonal-matrix vals)) 1e-8))
      (is (matrix-equal (mat* (matrix-transpose vecs) vecs) (identity-matrix n) 1e-10))
      (is (loop for i from 1 below n always (>= (aref vals (- i 1)) (aref vals i))))
      (is (%cl-close (matrix-trace a) (reduce #'+ (coerce vals 'list)) 1e-8))
      (dotimes (k n)                                                      ; the largest component of each vector is positive
        (let ((best 0)) (dotimes (i n) (when (> (abs (mref vecs i k)) (abs (mref vecs best k))) (setq best i)))
          (is (> (mref vecs best k) 0))))))
  ;; small cases
  (is (equalp #(5.0) (eigen-symmetric (mat '((5))))))
  (is (every #'%cl-close (coerce (eigen-symmetric (mat '((2 -1 0) (-1 2 -1) (0 -1 2)))) 'list) (list (+ 2 (sqrt 2.0)) 2.0 (- 2 (sqrt 2.0)))))
  (is-equal :error (handler-case (eigen-symmetric (make-matrix 2 3)) (error () :error))))

(deftest distance-matrix-methods
  (let ((d (distance-matrix (mat '((0 0) (3 4) (1 1))))))
    (is-equal 3 (matrix-rows d)) (is-equal 3 (matrix-cols d))
    (is (%cl-close 5.0 (mref d 0 1))) (is (%cl-close 5.0 (mref d 1 0))) (is (%cl-close (sqrt 2.0) (mref d 0 2))) (is (%cl-close 0.0 (mref d 1 1))))
  (flet ((d01 (method rows) (mref (distance-matrix rows :method method) 0 1)))
    (is (%cl-close 7.0 (d01 :manhattan '((0 0) (3 4)))))
    (is (%cl-close 4.0 (d01 :maximum '((0 0) (3 4)))))
    (is (%cl-close (+ 1.0 1.0 0.2) (d01 :canberra '((1 0 2) (0 1 3)))))            ; 1/1 + 1/1 + 1/5
    (is (%cl-close (/ 3.0 7.0) (d01 :bray-curtis '((1 0 2) (0 1 3)))))
    (is (%cl-close 0.0 (d01 :bray-curtis '((0 0) (0 0)))))                          ; two empty samples are alike
    (is (%cl-close (/ 2.0 3.0) (d01 :jaccard '((1 0 2) (0 1 3)))))                  ; present in both: 1 of the 3 present in either
    (is (%cl-close 0.0 (d01 :correlation '((1 2 3) (2 4 6)))))
    (is (%cl-close 2.0 (d01 :correlation '((1 2 3) (3 2 1)))))
    (is (%cl-close 3.0 (d01 (lambda (a b) (abs (- (aref a 0) (aref b 0)))) '((1 9) (4 9)))))     ; a function of two vectors
    (is-equal :error (handler-case (d01 :correlation '((1 1 1) (1 2 3))) (error () :error)))
    (is-equal :error (handler-case (d01 :nonsense '((1) (2))) (error () :error)))
    (is-equal :error (handler-case (d01 :euclidean '((1 2) (2))) (error () :error))))
  ;; a data frame: the numeric columns, rows with a missing value left out and reported
  (let ((d (make-dframe '("a" "b" "g") (list (vector 0 3 nil 1) (vector 0 4 1 1) (vector "x" "y" "x" "y")))))
    (multiple-value-bind (m kept) (distance-matrix d)
      (is-equal 3 (matrix-rows m)) (is-equal '(0 1 3) kept) (is (%cl-close 5.0 (mref m 0 1))))
    (is (%cl-close 4.0 (mref (distance-matrix d :columns '("b")) 0 1))))
  ;; PERMANOVA on the matrix of Euclidean distances is the PERMANOVA of the data
  (let* ((iris (load-dataset "iris")) (species (df-col iris "Species"))
         (a (permanova (pca-scores (pca iris :scale nil)) species :permutations 9))
         (b (permanova (distance-matrix iris) species :distances t :permutations 9)))
    (is (%cl-close (htest-statistic a) (htest-statistic b) 1e-6))))

(deftest pcoa-analysis
  (let* ((iris (load-dataset "iris")) (p (pcoa iris)) (q (pca iris :scale nil)))
    (is (pcoa-p p)) (is (pca-p p))
    (is-equal 150 (pca-nobs p)) (is-equal 4 (length (pca-eigenvalues p))) (is-equal nil (pcoa-negative p))
    ;; Euclidean distances: the same as PCA of the centred data, eigenvalues (n - 1) times its variances, scores up to sign
    (is (every (lambda (a b) (%cl-close a b 1e-4)) (pca-explained p) (pca-explained q)))
    (is (every (lambda (a b) (%cl-close a (* 149 b) 1e-6)) (coerce (pca-eigenvalues p) 'list) (coerce (pca-eigenvalues q) 'list)))
    (dotimes (k 2)
      (dotimes (i 150) (is (%cl-close (abs (mref (pca-scores p) i k)) (abs (mref (pca-scores q) i k)) 1e-6))))
    ;; the scores reproduce the distances
    (let ((d (distance-matrix iris)) (sc (pca-scores p)))
      (dolist (ij '((0 1) (0 100) (42 149)))
        (let ((i (first ij)) (j (second ij)))
          (is (%cl-close (mref d i j) (sqrt (loop for k below 4 sum (square (- (mref sc i k) (mref sc j k))))) 1e-8)))))
    (let ((text (pcoa-summary p)))
      (is (search "PCoA of 150 observations (Euclidean distances): 4 axes" text)) (is (search "PCoA1" text)) (is (search "0.925" text))
      (is (string= text (prin1-to-string p)))))
  ;; Bray-Curtis: not Euclidean, so negative eigenvalues, reported
  (let ((p (pcoa (load-dataset "iris") :method :bray-curtis)))
    (is (pcoa-negative p)) (is (every #'minusp (pcoa-negative p)))
    (is (%cl-close 1.0 (reduce #'+ (pca-explained p)) 1e-9))
    (is (search "negative eigenvalues" (pcoa-summary p))) (is (search "Bray-Curtis" (pcoa-summary p))))
  ;; a matrix of distances given directly: three points on a line
  (let ((p (pcoa (mat '((0 1 3) (1 0 2) (3 2 0))) :distances t)))
    (is-equal 1 (length (pca-eigenvalues p)))
    (is (%cl-close 3.0 (abs (- (mref (pca-scores p) 0 0) (mref (pca-scores p) 2 0))) 1e-9)))
  (is-equal :error (handler-case (pcoa (mat '((0 1) (2 0))) :distances t) (error () :error)))     ; not symmetric
  (is-equal :error (handler-case (pcoa (mat '((0 1 2))) :distances t) (error () :error))))         ; not square

(deftest hclust-joins
  ;; five points on a line: 0 1 3 7 15
  (let ((x (mat '((0) (1) (3) (7) (15)))))
    (let ((h (hclust x :linkage :single)))
      (is-equal 5 (hclust-nobs h))
      (is (equalp #(1.0 2.0 4.0 8.0) (hclust-heights h)))
      (is (equalp (vector (cons 0 1) (cons 5 2) (cons 6 3) (cons 7 4)) (hclust-merges h)))
      (is (equalp #(0 1 2 3 4) (hclust-order h))))
    (is (equalp #(1.0 3.0 7.0 15.0) (hclust-heights (hclust x :linkage :complete))))
    (is (every #'%cl-close (coerce (hclust-heights (hclust x :linkage :average)) 'list) (list 1.0 2.5 (/ 17.0 3.0) 12.25)))
    ;; Ward (R's ward.D2): {0,1} then 3 joins at sqrt(25/3)
    (is (every #'%cl-close (coerce (subseq (hclust-heights (hclust x :linkage :ward)) 0 2) 'list) (list 1.0 (sqrt (/ 25.0 3.0))))))
  ;; cutting the tree
  (let ((h (hclust (mat '((0 0) (0 1) (5 5) (5 6) (12 0) (13 1))))))
    (is (equalp #(1 1 2 2 3 3) (cut-tree h :k 3)))
    (is (equalp #(1 1 1 1 1 1) (cut-tree h :k 1)))
    (is (equalp #(1 2 3 4 5 6) (cut-tree h :k 6)))
    (is (equalp #(1 1 2 2 3 3) (cut-tree h :height 2)))
    (is-equal :error (handler-case (cut-tree h :k 7) (error () :error)))
    (is-equal :error (handler-case (cut-tree h) (error () :error))))
  ;; iris, average linkage: R's hclust gives groups of 50, 64 and 36; setosa is a group of its own
  (let* ((iris (load-dataset "iris")) (h (hclust iris :labels "Species")) (g (cut-tree h :k 3)) (species (df-col iris "Species")))
    (is-equal '(36 50 64) (sort (loop for k from 1 to 3 collect (count k g)) #'<))
    (is-equal 1 (length (remove-duplicates (loop for i below 150 when (string= (aref species i) "setosa") collect (aref g i)))))
    (is-equal "setosa" (aref (hclust-labels h) 0))
    (is (search "average linkage, Euclidean distances" (hclust-summary h)))
    (is (string= (hclust-summary h) (prin1-to-string h))))
  ;; labels, a matrix of distances, mistakes
  (let ((h (hclust (mat '((0 2 6) (2 0 5) (6 5 0))) :distances t :labels '("a" "b" "c") :linkage :complete)))
    (is (equalp #(2.0 6.0) (hclust-heights h))) (is (equalp #("a" "b" "c") (hclust-labels h))) (is (search "given distances" (hclust-summary h))))
  ;; the bio toolkit's named distances: labels from the names; DISTANCE-MATRIX of sequences is still its own
  (let* ((dm (make-dmatrix '("A" "B" "C") '((0 2 6) (2 0 5) (6 5 0)))) (h (hclust dm :linkage :complete)))
    (is (equalp #("A" "B" "C") (hclust-labels h))) (is (equalp #(2.0 6.0) (hclust-heights h)))
    (is-equal 2 (length (pca-eigenvalues (pcoa dm))))
    (let ((seqs (list (make-bioseq "ACGTACGTAC" :id "x") (make-bioseq "ACGTACGTAA" :id "y") (make-bioseq "TTGTACCTAA" :id "z"))))
      (is (dmatrix-p (distance-matrix seqs)))
      (is (equalp #("x" "y" "z") (hclust-labels (hclust (distance-matrix seqs :model :p)))))))
  (is-equal :error (handler-case (hclust (mat '((1 2))) ) (error () :error)))
  (is-equal :error (handler-case (hclust (mat '((1) (2))) :linkage :centroid) (error () :error)))
  (is-equal :error (handler-case (hclust (mat '((1) (2))) :labels '("a")) (error () :error))))

(deftest cluster-plots
  (let* ((pts (mat '((0 0) (0 1) (5 5) (5 6) (12 0) (13 1)))) (labels '("a" "b" "c" "d" "e" "f"))
         (text (plot-dendrogram pts :labels labels :k 3 :width 40 :title "toy")) (lines (split-lines text)))
    (is-equal "toy" (first lines))
    (is (eql 0 (search "1 a " (second lines)))) (is (eql 0 (search "3 f " (nth 6 lines))))
    (is (search (%cp-string 8942) text))                                        ; the cut
    (is (search "Average linkage, Euclidean distances; cut into 3 groups" text))
    (is (search "10.8" (nth 7 lines)))
    (is (string= (plot-dendrogram (hclust pts :labels labels)) (plot-dendrogram pts :labels labels))))
  (let ((g (graph-dendrogram (mat '((0 0) (0 1) (5 5) (5 6))) :k 2)))
    (is (graph-p g)) (is-equal :dendrogram (graph-kind g)) (is (search "group" (graph-text g))) (is (> (image-width (graph-image g)) 100)))
  (is-equal :error (handler-case (plot-dendrogram (mat '((0) (1))) :k 5) (error () :error)))
  ;; PCoA plots: the axes are named PCoA, the PERMANOVA is on the distances analysed
  (let* ((iris (load-dataset "iris")) (text (plot-pcoa iris :color-by "Species" :method :bray-curtis :permutations 99)))
    (is (search "PCoA1 (80.6%)" text)) (is (search "PCoA2" text)) (is (search "setosa" text)) (is (search "PERMANOVA F = 532.74" text))
    (let ((g (graph-pcoa iris :color-by "Species" :permutations 9)))
      (is (graph-p g)) (is (search "PERMANOVA" (htest-method (graph-test g)))) (is (search "PCoA1" (graph-xlabel g))))
    (is (search "PCoA1" (plot-pcoa (pcoa iris) :color-by (df-col iris "Species") :p-value nil)))))
