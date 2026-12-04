;;;; 79-gg-volcano.lisp -- volcano plots: one point per feature (gene, protein, marker), effect size against significance.
;;;;
;;;; GG-VOLCANO takes a table of test results and returns an ordinary GGPLOT (so it can be extended with GG+, saved with GGSAVE, shown
;;;; in a notebook).  Points are coloured by direction when p is below the p threshold, large when the false discovery rate is below its
;;;; threshold; a dashed line marks the p threshold and a dotted one the largest p that still has an FDR under the threshold; the most
;;;; significant features are labelled, kept apart by GEOM-TEXT-REPEL.

(in-package :gg)

(defun gg-volcano (data &key (effect "log2fc") (p "p") fdr (label nil label-p) (p-cut 0.05) (fdr-cut 0.10) (n-labels 15)
                          (up "Higher") (down "Lower") (title nil) (x-label nil) (y-label "-log10(p)") (size '(800 520)))
  "A volcano plot of the data frame DATA, one row per feature.  EFFECT names the column on the horizontal axis (a log2 fold change, or a
correlation), P the column of p-values, FDR the column of adjusted p-values (default: Benjamini-Hochberg over P, see P-ADJUST), LABEL the
column of names for the labels (default: the first text column; NIL for no labels).  Rows without a p-value are left out.  A point is
red (named by UP) when its effect is above 0 and blue (DOWN) when below, if p < P-CUT, otherwise grey; it is large when its FDR is
below FDR-CUT.  The N-LABELS most significant features are labelled (all those under FDR-CUT first).  TITLE and X-LABEL are the titles,
SIZE the size in pixels (see GG-SIZE).  Returns a GGPLOT."
  (let* ((ecol (cl::%df-column-name data effect)) (pcol (cl::%df-column-name data p))
         (lcol (cond (label-p (and label (cl::%df-column-name data label)))
                     (t (find-if (lambda (n) (some #'stringp (coerce (df-col data n) 'list))) (dframe-names data)))))
         (keep (loop for i from 0 below (df-nrow data)
                     when (let ((pv (aref (df-col data pcol) i)) (ev (aref (df-col data ecol) i))) (and (realp pv) (> pv 0) (realp ev)))
                       collect i))
         (v (df-take-rows data keep))
         (fdrs (if fdr
                   (coerce (df-col v (cl::%df-column-name v fdr)) 'list)
                   (p-adjust (coerce (df-col v pcol) 'list) :bh)))
         (v (df-set-column v ".fdr" fdrs))
         (v (df-set-column v ".x" (lambda (r) (funcall r ecol))))
         (v (df-set-column v ".y" (lambda (r) (- (/ (log (funcall r pcol)) (log 10.0))))))
         (v (df-set-column v ".class" (lambda (r) (cond ((>= (funcall r pcol) p-cut) "Not significant") ((> (funcall r ecol) 0) up) (t down)))))
         (v (df-set-column v ".pass" (lambda (r) (let ((f (funcall r ".fdr")) ) (if (and f (< f fdr-cut)) "TRUE" "FALSE")))))
         (n (df-nrow v))
         (pass (loop for i from 0 below n when (string= (aref (df-col v ".pass") i) "TRUE") collect i))
         (p-fdr (and pass (reduce #'max (mapcar (lambda (i) (aref (df-col v pcol) i)) pass))))
         (order (sort (loop for i from 0 below n
                            when (or (member i pass) (< (aref (df-col v pcol) i) p-cut)) collect i)
                      (lambda (a b) (let ((pa (and (member a pass) t)) (pb (and (member b pass) t)))
                                      (if (eq pa pb) (< (aref (df-col v pcol) a) (aref (df-col v pcol) b)) pa)))))
         (lab (and lcol (df-take-rows v (subseq order 0 (min n-labels (length order))))))
         (h (lambda (y &rest keys) (apply #'geom-hline :yintercept y keys))))
    (gg+ (ggplot v (aes :x ".x" :y ".y" :fill ".class" :size ".pass"))
         (funcall h (- (/ (log p-cut) (log 10.0))) :linetype :dashed :colour "grey45")
         (and p-fdr (funcall h (- (/ (log p-fdr) (log 10.0))) :linetype :dotted :colour "black"))
         (geom-vline :xintercept 0 :colour "grey80")
         (geom-point :shape 21 :colour "black" :alpha 0.9)
         (and lab (> (df-nrow lab) 0) (geom-text-repel (aes :label lcol) :data lab :size 2.9 :bg-colour "white"))
         (scale-fill-manual :values (list (cons up "#B2182B") (cons down "#2166AC") (cons "Not significant" "grey80")) :name nil)
         (scale-size-manual :values '(("FALSE" . 2.4) ("TRUE" . 4.4)))
         (guides :size :none)
         (labs :title title :x (or x-label ecol) :y y-label)
         (gg-size (first size) (second size))
         (theme :legend-position :bottom))))

;;; ---- the public functions are general-use: make them visible everywhere ---------------------------------------------------------------
(in-package :cl)
(let ((gg (find-package "GG")) (cl (find-package "COMMON-LISP")))
  (do-external-symbols (s gg)
    (import s cl)
    (export s cl)))
