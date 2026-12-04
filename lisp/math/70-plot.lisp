;;;; 70-plot.lisp -- text-mode plots (Unicode braille and block characters) and SVG export.
;;;;
;;;; Every plot function returns a string of lines; PRINT-PLOT writes it and SHOW-PLOT opens it in a window.
;;;; SVG-* functions return an SVG document as a string; WRITE-SVG saves one.

(in-package :cl)

(defun %short-num (x)
  (cond ((integerp x) (format nil "~D" x))
        ((and (/= x 0.0) (or (< (abs x) 1e-3) (>= (abs x) 1e6))) (format nil "~E" x))
        ((>= (abs x) 100.0) (format nil "~,0F" x))
        ((>= (abs x) 10.0) (format nil "~,1F" x))
        (t (format nil "~,2F" x))))

(defun %pad-left (s w) (if (>= (length s) w) s (%string-concat (make-string (- w (length s)) :initial-element #\Space) s)))
(defun %pad-right (s w) (if (>= (length s) w) s (%string-concat s (make-string (- w (length s)) :initial-element #\Space))))
(defun %repeat-string (s n) (let ((parts nil)) (dotimes (i n) (setq parts (cons s parts))) (apply #'%string-concat parts)))
(defun %cp-string (cp) (string (code-char cp)))

;;; ---- braille canvas ------------------------------------------------------------------------------------------------

(defstruct (canvas (:copier nil) (:constructor %make-canvas (cols rows bits))) cols rows bits)

(defun make-canvas (cols rows)
  "A braille canvas COLS x ROWS characters (2 x 4 dots per character)."
  (%make-canvas cols rows (make-array (* cols rows) :initial-element 0)))

(defun canvas-width (c) "Width in dots." (* 2 (canvas-cols c)))
(defun canvas-height (c) "Height in dots." (* 4 (canvas-rows c)))

(defun canvas-set (c x y)
  "Set the dot at (X, Y); the origin is the top left."
  (when (and (>= x 0) (>= y 0) (< x (canvas-width c)) (< y (canvas-height c)))
    (let* ((cx (floor x 2)) (cy (floor y 4)) (dx (mod x 2)) (dy (mod y 4))
           (bit (if (< dy 3) (ash 1 (+ dy (* 3 dx))) (if (= dx 0) 64 128))))
      (setf (aref (canvas-bits c) (+ (* cy (canvas-cols c)) cx)) (logior bit (aref (canvas-bits c) (+ (* cy (canvas-cols c)) cx)))))))

(defun canvas-line (c x0 y0 x1 y1)
  "Draw a line between two dots (Bresenham)."
  (let* ((dx (abs (- x1 x0))) (dy (- (abs (- y1 y0)))) (sx (if (< x0 x1) 1 -1)) (sy (if (< y0 y1) 1 -1)) (err (+ dx dy)))
    (loop (canvas-set c x0 y0)
          (when (and (= x0 x1) (= y0 y1)) (return))
          (let ((e2 (* 2 err)))
            (when (>= e2 dy) (setq err (+ err dy) x0 (+ x0 sx)))
            (when (<= e2 dx) (setq err (+ err dx) y0 (+ y0 sy)))))))

(defun canvas-rows-strings (c)
  "The canvas as a list of strings, one per character row."
  (loop for r from 0 below (canvas-rows c)
        collect (apply #'%string-concat (loop for k from 0 below (canvas-cols c) collect (%cp-string (+ 10240 (aref (canvas-bits c) (+ (* r (canvas-cols c)) k))))))))

(defun %canvas-width-chars (lines) (length (car lines)))

(defun %data-range (v)
  (let ((lo (minimum v)) (hi (maximum v))) (if (= lo hi) (values (- lo 0.5) (+ hi 0.5)) (values lo hi))))

(defun plot-scatter (x y &key (width 60) (height 16) title xlabel ylabel)
  "A braille scatter plot of Y against X."
  (let ((c (make-canvas width height)) (xs (%seq->list x)) (ys (%seq->list y)))
    (multiple-value-bind (xmin xmax) (%data-range xs)
      (multiple-value-bind (ymin ymax) (%data-range ys)
        (loop for a in xs for b in ys
              do (canvas-set c (round (* (/ (- a xmin) (- xmax xmin)) (- (canvas-width c) 1)))
                             (- (canvas-height c) 1 (round (* (/ (- b ymin) (- ymax ymin)) (- (canvas-height c) 1))))))
        (%frame-plot-fixed (canvas-rows-strings c) width ymin ymax xmin xmax title xlabel ylabel)))))

(defun plot-line (x y &key (width 60) (height 16) title xlabel ylabel)
  "A braille line plot of Y against X (points are joined in the order given)."
  (let ((c (make-canvas width height)) (xs (%seq->list x)) (ys (%seq->list y)) (px nil) (py nil))
    (multiple-value-bind (xmin xmax) (%data-range xs)
      (multiple-value-bind (ymin ymax) (%data-range ys)
        (loop for a in xs for b in ys
              do (let ((cx (round (* (/ (- a xmin) (- xmax xmin)) (- (canvas-width c) 1))))
                       (cy (- (canvas-height c) 1 (round (* (/ (- b ymin) (- ymax ymin)) (- (canvas-height c) 1))))))
                   (if px (canvas-line c px py cx cy) (canvas-set c cx cy))
                   (setq px cx py cy)))
        (%frame-plot-fixed (canvas-rows-strings c) width ymin ymax xmin xmax title xlabel ylabel)))))

(defun plot-function (f lo hi &key (points 120) (width 60) (height 16) title)
  "A line plot of the function F over [LO, HI]."
  (let* ((xs (loop for i from 0 below points collect (+ lo (* (- hi lo) (/ i (- points 1.0)))))) (ys (mapcar f xs)))
    (plot-line xs ys :width width :height height :title title)))

(defun %frame-plot-fixed (canvas-lines char-width ymin ymax xmin xmax title xlabel ylabel)
  (let* ((labw (max (length (%short-num ymin)) (length (%short-num ymax)))) (rows (length canvas-lines)) (out nil))
    (when title (push (%string-concat (%repeat-string " " (+ labw 1)) title) out))
    (loop for line in canvas-lines for r from 0
          do (push (%string-concat (%pad-left (cond ((= r 0) (%short-num ymax)) ((= r (- rows 1)) (%short-num ymin)) (t "")) labw) "|" line) out))
    (let ((lo (%short-num xmin)) (hi (%short-num xmax)))
      (push (%string-concat (%repeat-string " " labw) "+" (%repeat-string "-" char-width)) out)
      (push (%string-concat (%repeat-string " " (+ labw 1)) lo (%repeat-string " " (max 1 (- char-width (length lo) (length hi)))) hi) out))
    (when (or xlabel ylabel) (push (%string-concat (%repeat-string " " (+ labw 1)) (or xlabel "") (if ylabel (%string-concat "   (y: " ylabel ")") "")) out))
    (join-lines (reverse out))))

;;; ---- histogram, bar chart, boxplot, heatmap --------------------------------------------------------------------

(defun plot-histogram (data &key (bins 10) (width 50) title)
  "A horizontal text histogram of DATA."
  (multiple-value-bind (counts edges) (histogram-counts data bins)
    (let* ((mx (reduce #'max (coerce counts 'list))) (labels (loop for i from 0 below bins collect (format nil "[~A, ~A)" (%short-num (aref edges i)) (%short-num (aref edges (+ i 1))))))
           (lw (reduce #'max (mapcar #'length labels))) (out nil))
      (when title (push title out))
      (loop for i from 0 below bins for lab in labels
            do (let* ((n (aref counts i)) (len (if (zerop mx) 0 (round (* width (/ n (float mx)))))))
                 (push (%string-concat (%pad-right lab lw) " " (%repeat-string (%cp-string 9608) len) (if (> n 0) (format nil " ~D" n) "")) out)))
      (join-lines (reverse out)))))

(defun plot-bars (labels values &key (width 50) title)
  "A horizontal bar chart of VALUES with LABELS."
  (let* ((ls (mapcar (lambda (l) (format nil "~A" l)) (%seq->list labels))) (vs (%seq->list values)) (lw (reduce #'max (mapcar #'length ls)))
         (mx (reduce #'max vs)) (out nil))
    (when title (push title out))
    (loop for l in ls for v in vs
          do (push (%string-concat (%pad-right l lw) " " (%repeat-string (%cp-string 9608) (if (zerop mx) 0 (max 0 (round (* width (/ v (float mx))))))) " " (%short-num v)) out))
    (join-lines (reverse out))))

(defun %format-p (p) (if (< p 0.001) "p < 0.001" (format nil "p = ~,3F" p)))

(defun %test-note (h)
  "A short line for the result H of a test, as the plots show it: Mann-Whitney U = 120, p = 0.032."
  (let ((method (htest-method h)) (ps (%format-p (htest-p-value h))) (f (htest-statistic h)))
    (cond ((search "PERMANOVA" method)
           (format nil "PERMANOVA F = ~A, R2 = ~,2F, ~A" (if (> f 1e12) "inf" (format nil "~,2F" f)) (getf (htest-details h) :r-squared) ps))
          ((search "analysis of variance" method)
           (format nil "ANOVA F(~D, ~D) = ~,2F, ~A" (first (htest-df h)) (second (htest-df h)) f ps))
          ((search "Wilcoxon rank sum" method) (format nil "Mann-Whitney U = ~D, ~A" (round f) ps))
          (t (format nil "~A: ~A" method ps)))))

(defun %boxplot-test (groups)
  "The test a box plot of GROUPS (lists of numbers) shows: Mann-Whitney for two groups, one-way ANOVA for more; NIL for one group
or when the data do not allow a test."
  (cond ((< (length groups) 2) nil)
        ((= (length groups) 2) (ignore-errors (mann-whitney (first groups) (second groups))))
        (t (ignore-errors (anova-oneway groups)))))

(defun plot-boxplot (groups &key labels (width 50) title (p-value t))
  "Horizontal text box plots of GROUPS (a list of data sequences) on a common axis.  With several groups a last line gives the
p-value of a test that they differ: Mann-Whitney for two groups, one-way ANOVA for more.  P-VALUE NIL leaves it out; it may also
be the result of such a test, to show that one."
  (let* ((gs (mapcar (lambda (g) (remove nil (%seq->list g))) groups)) (all (apply #'append gs)) (lo (minimum all)) (hi (maximum all)) (span (if (= lo hi) 1.0 (- hi lo)))
         (names (or labels (loop for i from 1 to (length gs) collect (format nil "~D" i)))) (lw (reduce #'max (mapcar (lambda (n) (length (format nil "~A" n))) names))) (out nil))
    (flet ((pos (v) (round (* (- width 1) (/ (- v lo) span)))))
      (when title (push title out))
      (loop for g in gs for nm in names
            do (let* ((f (five-number-summary g)) (line (make-string width :initial-element #\Space)))
                 (loop for k from (pos (first f)) to (pos (fifth f)) do (setf (char line k) #\-))
                 (loop for k from (pos (second f)) to (pos (fourth f)) do (setf (char line k) #\=))
                 (setf (char line (pos (first f))) #\|) (setf (char line (pos (fifth f))) #\|) (setf (char line (pos (third f))) #\#)
                 (push (%string-concat (%pad-right (format nil "~A" nm) lw) " " line) out)))
      (push (%string-concat (%repeat-string " " (+ lw 1)) (%short-num lo) (%repeat-string " " (max 1 (- width (length (%short-num lo)) (length (%short-num hi))))) (%short-num hi)) out))
    (let ((h (cond ((htest-p p-value) p-value) (p-value (%boxplot-test (mapcar (lambda (g) (remove nil g)) gs))))))
      (when h (push (%string-concat (%repeat-string " " (+ lw 1)) (%test-note h)) out)))
    (join-lines (reverse out))))

(defvar *plot-markers* '(#\o #\+ #\x #\* #\@ #\% #\& #\$ #\=)
  "The characters that mark the groups of a text scatter plot with groups, in order; # marks places where several groups meet.")

(defun plot-pca (data &key color-by columns (scale t) (x 1) (y 2) title (width 60) (height 16) (p-value t) (permutations 999) (seed 1))
  "A text scatter plot of the scores of principal components X and Y (counted from 1) of DATA, a data frame, a matrix or the result of
PCA.  The axes say how much of the variance each component holds.  COLOR-BY, the name of a column of the data frame (such as
\"Species\") or a sequence with a value for every row, marks the points of each group with a character of its own, listed under the
plot.  Then a last line gives the p-value of a PERMANOVA of the groups (see PERMANOVA; all the components are used, not just the
two shown, and PERMUTATIONS and SEED make it repeatable); P-VALUE NIL leaves it out.  COLUMNS and SCALE are those of PCA."
  (multiple-value-bind (p labels groups) (%pca-resolve data columns scale color-by)
    (let* ((sc (pca-scores p)) (xs (coerce (matrix-col sc (%pca-index p x)) 'list)) (ys (coerce (matrix-col sc (%pca-index p y)) 'list))
           (xlabel (%pca-label p x)) (ylabel (%pca-label p y)))
      (if (null labels)
          (plot-scatter xs ys :width width :height height :title title :xlabel xlabel :ylabel ylabel)
          (%plot-pca-groups p labels groups xs ys xlabel ylabel width height title
                            (%pca-test p labels groups p-value permutations seed))))))

(defun %plot-pca-groups (p labels groups xs ys xlabel ylabel width height title test)
  "The text scatter plot of the scores XS, YS of PCA P with a mark per group, the key of the marks and the line for TEST (or none)."
  (declare (ignorable p))
  (multiple-value-bind (xmin xmax) (%data-range xs)
    (multiple-value-bind (ymin ymax) (%data-range ys)
      (let ((grid (make-array (* width height) :initial-element nil)) (mixed nil) (markers (length *plot-markers*)))
        (loop for a in xs for b in ys for l in labels
              do (let* ((col (round (* (/ (- a xmin) (- xmax xmin)) (- width 1))))
                        (row (- height 1 (round (* (/ (- b ymin) (- ymax ymin)) (- height 1)))))
                        (gi (position l groups :test #'string=)) (cell (+ (* row width) col)) (old (aref grid cell)))
                   (cond ((null old) (setf (aref grid cell) gi))
                         ((eql old gi) nil)
                         (t (setf (aref grid cell) :mixed mixed t)))))
        (let* ((lines (loop for r from 0 below height
                            collect (let ((line (make-string width :initial-element #\Space)))
                                      (dotimes (c width)
                                        (let ((g (aref grid (+ (* r width) c))))
                                          (when g (setf (char line c) (if (eq g :mixed) #\# (nth (mod g markers) *plot-markers*))))))
                                      line)))
               (key (loop for g in groups for i from 0 collect (format nil "~A ~A" (nth (mod i markers) *plot-markers*) g)))
               (key (if mixed (append key (list "# several groups")) key))
               (key-lines (let ((out nil) (cur ""))             ; the key, wrapped to the width of the plot
                            (dolist (k key)
                              (if (and (> (length cur) 0) (> (+ (length cur) 3 (length k)) (+ width 8)))
                                  (setq out (cons cur out) cur k)
                                  (setq cur (if (string= cur "") k (%string-concat cur "   " k)))))
                            (reverse (cons cur out)))))
          (join-lines (cons (%frame-plot-fixed lines width ymin ymax xmin xmax title xlabel ylabel)
                            (append key-lines (when test (list (%test-note test)))))))))))

(defun plot-pcoa (data &key color-by columns (method :euclidean) distances (x 1) (y 2) title (width 60) (height 16) (p-value t)
                        (permutations 999) (seed 1))
  "A text scatter plot of axes X and Y (counted from 1) of the principal coordinate analysis of DATA (see PCOA: a data frame, a matrix,
with DISTANCES true a matrix of distances, or the result of PCOA), with the share of the variation on each axis.  METHOD and COLUMNS
are those of PCOA.  COLOR-BY marks the groups and adds the p-value of a PERMANOVA of them on the same distances, as in PLOT-PCA."
  (multiple-value-bind (p colors) (%pcoa-for-plot data columns method distances color-by)
    (plot-pca p :color-by colors :x x :y y :title title :width width :height height :p-value p-value :permutations permutations :seed seed)))

;;; ---- dendrograms ----------------------------------------------------------------------------------------------------------

(defun %dendrogram-tree (data k linkage method columns distances labels who)
  "The HCLUST of DATA (or DATA itself if it is one), checking K."
  (let ((h (if (hclust-p data) data (hclust data :linkage linkage :method method :columns columns :distances distances :labels labels))))
    (when (and k (not (and (integerp k) (<= 1 k (hclust-nobs h)))))
      (error "~A: K must be a whole number from 1 to ~D, not ~S" who (hclust-nobs h) k))
    h))

(defun %dendrogram-layout (h)
  "(values position height) for the tree H: vectors indexed by node (an observation below N, join K at N + K) with its place across
the leaves (the leaves at 0, 1, ... in drawing order, a join midway between its two branches) and its height (0 for a leaf)."
  (let* ((n (hclust-nobs h)) (pos (make-array (+ n n -1) :initial-element 0.0)) (ht (make-array (+ n n -1) :initial-element 0.0)))
    (loop for leaf across (hclust-order h) for i from 0 do (setf (aref pos leaf) (float i)))
    (loop for m across (hclust-merges h) for k from 0
          do (setf (aref pos (+ n k)) (* 0.5 (+ (aref pos (car m)) (aref pos (cdr m))))
                   (aref ht (+ n k)) (aref (hclust-heights h) k)))
    (values pos ht)))

(defun plot-dendrogram (data &key k (linkage :average) (method :euclidean) columns distances labels title (width 60))
  "A text dendrogram of the hierarchical clustering of DATA (the result of HCLUST, or data to cluster with LINKAGE, METHOD, COLUMNS,
DISTANCES and LABELS: see HCLUST), on its side: an observation on each row, labelled, and the joins further to the right the
higher they are, across WIDTH characters.  With K the tree is cut into K groups: a dotted line marks the cut, and the group of each
observation (as CUT-TREE numbers them) comes before its label."
  (let* ((h (%dendrogram-tree data k linkage method columns distances labels "PLOT-DENDROGRAM"))
         (n (hclust-nobs h)) (order (hclust-order h)) (merges (hclust-merges h))
         (hmax (let ((m (reduce #'max (hclust-heights h)))) (if (> m 0) m 1.0)))
         (col-of (lambda (height) (round (* (/ height hmax) (- width 1)))))
         (cells (make-array (* n width) :initial-element 0))     ; directions of the lines through each cell: 1 left 2 right 4 up 8 down
         (groups (and k (cut-tree h :k k)))
         (lab (lambda (i) (let ((s (aref (hclust-labels h) i))) (if (> (length s) 20) (subseq s 0 20) s))))
         (labw (reduce #'max (map 'list (lambda (i) (length (funcall lab i))) order)))
         (gw (if k (length (format nil "~D" k)) 0)))
    (multiple-value-bind (pos ht) (%dendrogram-layout h)
      (flet ((mark (r c bits) (setf (aref cells (+ (* r width) c)) (logior (aref cells (+ (* r width) c)) bits)))
             (row-of (node) (floor (aref pos node))))
        (loop for m across merges for j from 0
              do (let* ((node (+ n j)) (c (funcall col-of (aref ht node))) (r (row-of node))
                        (ra (row-of (car m))) (rb (row-of (cdr m))))
                   (dolist (child (list (car m) (cdr m)))
                     (let ((rc (row-of child)) (cc (funcall col-of (aref ht child))))
                       (when (< child n) (mark rc 0 1))
                       (loop for x from cc below c do (mark rc x 2) (mark rc (+ x 1) 1))))
                   (loop for y from (min ra rb) below (max ra rb) do (mark y c 8) (mark (+ y 1) c 4))
                   (when (= j (- n 2)) (mark r c 2))))
        (let* ((cut (and k (%hclust-cut-height h k))) (cutc (and cut (funcall col-of cut)))
               (chars (let ((v (make-array 16 :initial-element " ")))
                        (loop for (bits cp) in '((1 9472) (2 9472) (3 9472) (4 9474) (8 9474) (12 9474) (9 9488) (5 9496) (10 9484) (6 9492)
                                                 (13 9508) (14 9500) (11 9516) (7 9524) (15 9532))
                              do (setf (aref v bits) (%cp-string cp)))
                        v))
               (dotted (%cp-string 8942))
               (lines (loop for leaf across order for r from 0
                            collect (%string-concat
                                     (if k (%string-concat (%pad-left (format nil "~D" (aref groups leaf)) gw) " ") "")
                                     (%pad-left (funcall lab leaf) labw) " "
                                     (apply #'%string-concat
                                            (loop for c from 0 below width
                                                  collect (let ((bits (aref cells (+ (* r width) c))))
                                                            (if (and (= bits 0) cutc (= c cutc)) dotted (aref chars bits)))))))))
          (join-lines
           (append (when title (list title))
                   lines
                   (list (%string-concat (make-string (+ labw 1 (if k (+ gw 1) 0)) :initial-element #\Space)
                                         (%pad-right "0" (- width (length (%short-num hmax)))) (%short-num hmax))
                         (format nil "~A~A linkage, ~A distances~@[; cut into ~D groups~]" (make-string (+ labw 1 (if k (+ gw 1) 0)) :initial-element #\Space)
                                 (string-capitalize (%linkage-name (hclust-linkage h))) (%distance-name (hclust-method h)) k)))))))))

(defun plot-heatmap (m &key title)
  "A shaded text heatmap of the matrix M (two characters per cell)."
  (let* ((lo (reduce #'min (coerce (matrix-data m) 'list))) (hi (reduce #'max (coerce (matrix-data m) 'list))) (span (if (= lo hi) 1.0 (- hi lo)))
         (shades (list " " (%cp-string 9617) (%cp-string 9618) (%cp-string 9619) (%cp-string 9608))) (out nil))
    (when title (push title out))
    (dotimes (i (matrix-rows m))
      (push (apply #'%string-concat (loop for j from 0 below (matrix-cols m)
                                          collect (let ((s (nth (min 4 (floor (* 5 (/ (- (mref m i j) lo) span)))) shades))) (%string-concat s s))))
            out))
    (push (format nil "scale: ~A (light) to ~A (dark)" (%short-num lo) (%short-num hi)) out)
    (join-lines (reverse out))))

;;; ---- output ----------------------------------------------------------------------------------------------------------------

(defun print-plot (plot &optional (stream *standard-output*))
  "Write the plot string PLOT to STREAM."
  (write-string plot stream) (terpri stream) (values))

(defun show-plot (plot &key (title "Plot"))
  "Show PLOT (a plot string, or a graph from GRAPH-SCATTER and friends) in a window when the window system is
running, otherwise print it."
  (let ((text (if (stringp plot) plot (graph-text plot))))
    (if (and (boundp '*wm*) (symbol-value '*wm*))
        (open-report (symbol-value '*wm*) title
                     (lambda (w out) (declare (ignore w)) (if (stringp plot) (write-string plot out) (present plot :stream out)) (terpri out))
                     :w (if (stringp plot) 76 (min 120 (+ (graph-cols plot) 4)))
                     :h (min 40 (+ 4 (if (stringp plot) (length (split-lines plot)) (+ 1 (graph-rows plot))))))
        (if (stringp plot) (print-plot plot) (progn (prin1 plot) (terpri)))))
  (values))

(define-command (histogram :documentation "Show a histogram of the data a Lisp expression returns") ((expr string :prompt "Expression"))
  (show-plot (plot-histogram (eval (read-from-string expr))) :title "Histogram"))

;;; ---- SVG ---------------------------------------------------------------------------------------------------------------------

(defun %svg-escape (s) (let ((o (make-string-output-stream))) (loop for c across s do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o)) (#\> (write-string "&gt;" o)) (t (write-char c o)))) (get-output-stream-string o)))

(defun %svg-frame (width height title body xmin xmax ymin ymax)
  (with-output-to-string (s)
    (format s "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~D\" font-family=\"sans-serif\" font-size=\"11\">~%" width height width height)
    (format s "<rect width=\"~D\" height=\"~D\" fill=\"white\"/>~%" width height)
    (when title (format s "<text x=\"~D\" y=\"16\" text-anchor=\"middle\" font-size=\"13\">~A</text>~%" (floor width 2) (%svg-escape title)))
    (format s "<line x1=\"40\" y1=\"~D\" x2=\"~D\" y2=\"~D\" stroke=\"black\"/><line x1=\"40\" y1=\"24\" x2=\"40\" y2=\"~D\" stroke=\"black\"/>~%" (- height 30) (- width 10) (- height 30) (- height 30))
    (format s "<text x=\"40\" y=\"~D\">~A</text><text x=\"~D\" y=\"~D\" text-anchor=\"end\">~A</text>~%" (- height 14) (%short-num xmin) (- width 10) (- height 14) (%short-num xmax))
    (format s "<text x=\"36\" y=\"~D\" text-anchor=\"end\">~A</text><text x=\"36\" y=\"32\" text-anchor=\"end\">~A</text>~%" (- height 30) (%short-num ymin) (%short-num ymax))
    (write-string body s)
    (format s "</svg>~%")))

(defun %svg-scale (v lo hi a b) (+ a (* (- b a) (/ (- v lo) (if (= hi lo) 1.0 (- hi lo))))))

(defun svg-scatter (x y &key (width 480) (height 320) title (radius 3))
  "An SVG scatter plot of Y against X."
  (let ((xs (%seq->list x)) (ys (%seq->list y)))
    (multiple-value-bind (xmin xmax) (%data-range xs)
      (multiple-value-bind (ymin ymax) (%data-range ys)
        (%svg-frame width height title
                    (with-output-to-string (s)
                      (loop for a in xs for b in ys
                            do (format s "<circle cx=\"~,2F\" cy=\"~,2F\" r=\"~D\" fill=\"#3366cc\" fill-opacity=\"0.7\"/>~%"
                                       (%svg-scale a xmin xmax 40 (- width 10)) (%svg-scale b ymin ymax (- height 30) 24) radius)))
                    xmin xmax ymin ymax)))))

(defun svg-line (x y &key (width 480) (height 320) title)
  "An SVG line plot of Y against X."
  (let ((xs (%seq->list x)) (ys (%seq->list y)))
    (multiple-value-bind (xmin xmax) (%data-range xs)
      (multiple-value-bind (ymin ymax) (%data-range ys)
        (%svg-frame width height title
                    (format nil "<polyline fill=\"none\" stroke=\"#cc3333\" stroke-width=\"1.5\" points=\"~{~A~^ ~}\"/>~%"
                            (loop for a in xs for b in ys collect (format nil "~,2F,~,2F" (%svg-scale a xmin xmax 40 (- width 10)) (%svg-scale b ymin ymax (- height 30) 24))))
                    xmin xmax ymin ymax)))))

(defun svg-histogram (data &key (bins 10) (width 480) (height 320) title)
  "An SVG histogram of DATA."
  (multiple-value-bind (counts edges) (histogram-counts data bins)
    (let* ((mx (reduce #'max (coerce counts 'list))) (xmin (aref edges 0)) (xmax (aref edges bins)))
      (%svg-frame width height title
                  (with-output-to-string (s)
                    (dotimes (i bins)
                      (let* ((x0 (%svg-scale (aref edges i) xmin xmax 40 (- width 10))) (x1 (%svg-scale (aref edges (+ i 1)) xmin xmax 40 (- width 10)))
                             (h (* (- height 54) (/ (aref counts i) (float (max 1 mx))))))
                        (format s "<rect x=\"~,2F\" y=\"~,2F\" width=\"~,2F\" height=\"~,2F\" fill=\"#3366cc\" stroke=\"white\"/>~%" x0 (- height 30 h) (- x1 x0) h))))
                  xmin xmax 0 mx))))

(defun svg-heatmap (m &key (cell 20) title)
  "An SVG heatmap of the matrix M."
  (let* ((lo (reduce #'min (coerce (matrix-data m) 'list))) (hi (reduce #'max (coerce (matrix-data m) 'list)))
         (w (+ 20 (* cell (matrix-cols m)))) (h (+ 40 (* cell (matrix-rows m)))))
    (with-output-to-string (s)
      (format s "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" font-family=\"sans-serif\" font-size=\"12\">~%<rect width=\"~D\" height=\"~D\" fill=\"white\"/>~%" w h w h)
      (when title (format s "<text x=\"10\" y=\"16\">~A</text>~%" (%svg-escape title)))
      (dotimes (i (matrix-rows m))
        (dotimes (j (matrix-cols m))
          (let ((f (%svg-scale (mref m i j) lo hi 0.0 1.0)))
            (format s "<rect x=\"~D\" y=\"~D\" width=\"~D\" height=\"~D\" fill=\"rgb(~D,~D,~D)\"/>~%" (+ 10 (* j cell)) (+ 30 (* i cell)) cell cell
                    (round (- 255 (* 200 f))) (round (- 255 (* 150 f))) 255))))
      (format s "</svg>~%"))))

(defun write-svg (svg path)
  "Write the SVG document string SVG to PATH."
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string svg s))
  path)
