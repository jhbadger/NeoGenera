;;;; 77-gg-scales.lisp -- scales of the grammar of graphics: from data values to positions, colours, sizes and shapes.
;;;;
;;;; A scale is trained on the values of an aesthetic (the range of a number, the levels of text) and then maps a value to a
;;;; place on an axis or to a visual property.  Position scales are continuous (with an optional transformation: log10, log2,
;;;; sqrt, reverse) or discrete (levels at 1, 2, 3, ...).  Colour and fill scales are discrete (a palette, or MANUAL values),
;;;; or continuous (a gradient between two or three colours, or viridis).  Size scales map numbers to a symbol size; shape
;;;; scales levels to symbol shapes.  The constructors (SCALE-X-CONTINUOUS, SCALE-COLOUR-MANUAL, ...) are what a plot
;;;; specification adds with GGPLOT or GG+; plots make default scales for aesthetics that have none.

(in-package :gg)

;;; ---- numbers: nice breaks and labels ----------------------------------------------------------------------------------------

(defun %gg-log10 (x) (/ (log x) (log 10.0)))
(defun %gg-finite-p (x) (and (realp x) (< (abs x) 1e300)))

(defun gg-nice-breaks (lo hi &optional (target 5))
  "About TARGET round numbers (steps of 1, 2 or 5 times a power of ten) that cover [LO, HI], all inside it."
  (cond ((or (not (%gg-finite-p lo)) (not (%gg-finite-p hi))) nil)
        ((<= hi lo) (list lo))
        (t (let* ((raw (/ (- hi lo) target)) (mag (expt 10.0 (floor (%gg-log10 raw)))) (res (/ raw mag))
                  (step (* mag (cond ((< res 1.5) 1) ((< res 3.0) 2) ((< res 7.0) 5) (t 10))))
                  (start (ceiling (- (/ lo step) 1e-9))) (out nil))
             (loop for k from start
                   while (<= (* k step) (+ hi (* 1e-9 step)))
                   do (setq out (cons (* k step) out)))
             (reverse out)))))

(defun %gg-fixed (x d)
  "X written with D decimals (D >= 0), by integer arithmetic: exact, with no exponent."
  (let* ((scale (expt 10 d)) (n (round (* (abs x) scale))) (neg (and (< x 0) (> n 0)))
         (int (floor n scale)) (frac (mod n scale)))
    (format nil "~A~D~A" (if neg "-" "") int (if (> d 0) (format nil ".~A" (let ((s (format nil "~D" frac))) (concatenate 'string (make-string (- d (length s)) :initial-element #\0) s))) ""))))

(defun gg-format-numbers (values)
  "VALUES (numbers) as text with the same number of decimals: as few as show every one exactly."
  (let ((vs (remove-if-not #'%gg-finite-p values)))
    (if (null vs)
        (mapcar (lambda (v) (format nil "~A" v)) values)
        (let ((mx (reduce #'max (mapcar #'abs vs))) (d 0))
          (if (and (> mx 0) (or (>= mx 1e15) (< mx 1e-5)))
              (mapcar (lambda (v) (cl::%fmt-num (float v))) values)
              (progn
                (loop while (and (< d 9) (some (lambda (v) (> (abs (- v (/ (round (* v (expt 10 d))) (expt 10.0 d)))) (* 1e-9 (max 1.0 mx)))) vs))
                      do (setq d (+ d 1)))
                (mapcar (lambda (v) (if (%gg-finite-p v) (%gg-fixed v d) (format nil "~A" v))) values)))))))

;;; ---- transformations ------------------------------------------------------------------------------------------------------------

(defun gg-trans (trans)
  "The transformation named TRANS (:identity :log10 :log2 :sqrt :reverse) as (values forward inverse)."
  (ecase trans
    ((nil :identity) (values #'identity #'identity))
    (:log10 (values (lambda (x) (%gg-log10 x)) (lambda (x) (expt 10.0 x))))
    (:log2 (values (lambda (x) (/ (log x) (log 2.0))) (lambda (x) (expt 2.0 x))))
    (:sqrt (values (lambda (x) (sqrt x)) (lambda (x) (* x x))))
    (:reverse (values (lambda (x) (- x)) (lambda (x) (- x))))))

(defun %gg-trans-ok (trans x)
  (and (%gg-finite-p x) (case trans (:log10 (> x 0)) (:log2 (> x 0)) (:sqrt (>= x 0)) (t t))))

;;; ---- the scale object -----------------------------------------------------------------------------------------------------------

(defstruct (gscale (:constructor %make-gscale) (:copier nil))
  aes kind name trans limits breaks labels expand values low mid high midpoint palette range na-value
  (dmin nil) (dmax nil) (levels nil) (trained nil))
;;; AES: "x" "y" "colour" "fill" "size" "shape".  KIND: :continuous, :discrete or NIL (decided when trained).
;;; LIMITS: continuous (lo hi) in data space or NIL; discrete the levels to show.  EXPAND: (multiplier addition) around the range.

(defun %gg-aes-name (a) (let ((s (if (stringp a) a (string-downcase (symbol-name a))))) (if (string= s "color") "colour" s)))

(defun %gg-copy-scale (s)
  (%make-gscale :aes (gscale-aes s) :kind (gscale-kind s) :name (gscale-name s) :trans (gscale-trans s) :limits (gscale-limits s)
                :breaks (gscale-breaks s) :labels (gscale-labels s) :expand (gscale-expand s) :values (gscale-values s)
                :low (gscale-low s) :mid (gscale-mid s) :high (gscale-high s) :midpoint (gscale-midpoint s) :palette (gscale-palette s)
                :range (gscale-range s) :na-value (gscale-na-value s) :dmin (gscale-dmin s) :dmax (gscale-dmax s)
                :levels (gscale-levels s) :trained (gscale-trained s)))

(defun gg-discrete-p (values)
  "True when VALUES (a list) holds something that is not a number (text, symbols), so a plot treats them as categories."
  (some (lambda (v) (and v (not (realp v)))) values))

(defun %gg-level< (a b)
  (cond ((and (realp a) (realp b)) (< a b)) ((realp a) t) ((realp b) nil)
        (t (string< (if (stringp a) a (princ-to-string a)) (if (stringp b) b (princ-to-string b))))))

(defun %gg-unique (values)
  (let ((seen (make-hash-table :test 'equal)) (out nil))
    (dolist (v values) (when (and v (not (gethash v seen))) (setf (gethash v seen) t) (setq out (cons v out))))
    (reverse out)))

(defun gg-scale-train (scale values)
  "Train SCALE on VALUES (a list): widen its range, or add the levels it has not met."
  (let ((vals (remove nil values)))
    (unless (gscale-kind scale) (setf (gscale-kind scale) (if (gg-discrete-p vals) :discrete :continuous)))
    (if (eq (gscale-kind scale) :discrete)
        (setf (gscale-levels scale) (%gg-unique (append (gscale-levels scale) vals)))
        (let ((tr (gscale-trans scale)))
          (dolist (v vals)
            (when (and (realp v) (%gg-trans-ok tr v))
              (let ((tv (funcall (gg-trans tr) v)))
                (when (or (null (gscale-dmin scale)) (< tv (gscale-dmin scale))) (setf (gscale-dmin scale) tv))
                (when (or (null (gscale-dmax scale)) (> tv (gscale-dmax scale))) (setf (gscale-dmax scale) tv)))))))
    (setf (gscale-trained scale) t)
    scale))

(defun gg-scale-levels (scale)
  "The levels of a discrete SCALE in display order: its LIMITS if given, else numbers ascending then text alphabetically."
  (or (and (gscale-limits scale) (copy-list (gscale-limits scale)))
      (sort (copy-list (gscale-levels scale)) #'%gg-level<)))

(defun gg-scale-domain (scale)
  "The (lo hi) a continuous SCALE covers, in transformed space: its limits (transformed), else the trained range, else (0 1)."
  (let ((tr (gscale-trans scale)))
    (if (gscale-limits scale)
        (let ((f (gg-trans tr)) (l (gscale-limits scale)))
          (let ((a (funcall f (first l))) (b (funcall f (second l)))) (list (min a b) (max a b))))
        (if (gscale-dmin scale) (list (gscale-dmin scale) (gscale-dmax scale)) (list 0.0 1.0)))))

(defun gg-scale-range (scale)
  "The (lo hi) of the axis of a position SCALE after expansion, in transformed space (discrete: levels at 1 ... n)."
  (if (eq (gscale-kind scale) :discrete)
      (let ((n (length (gg-scale-levels scale)))) (list 0.4 (+ n 0.6)))
      (let* ((d (gg-scale-domain scale)) (lo (first d)) (hi (second d))
             (ex (or (gscale-expand scale) '(0.05 0))) (r (- hi lo)))
        (if (<= r 0)
            (let ((pad (max 0.5 (* 0.1 (abs lo))))) (list (- lo pad) (+ hi pad)))
            (list (- lo (+ (* (first ex) r) (second ex))) (+ hi (* (first ex) r) (second ex)))))))

(defun gg-scale-position (scale value)
  "Where VALUE (already transformed, or a level's number for discrete scales) lies on the axis of SCALE: 0 at the low end, 1 at the high."
  (let* ((r (gg-scale-range scale)) (span (- (second r) (first r))))
    (/ (- value (first r)) (if (= span 0) 1.0 span))))

(defun gg-scale-ticks (scale)
  "The ticks of a position SCALE: a list of (position . label) with the position in transformed space."
  (if (eq (gscale-kind scale) :discrete)
      (let* ((levels (gg-scale-levels scale)) (shown (or (gscale-breaks scale) levels)) (labs (gscale-labels scale)))
        (loop for lv in levels for i from 1
              when (member lv shown :test #'equal)
                collect (cons (float i) (cond ((functionp labs) (funcall labs lv))
                                              ((consp labs) (or (nth (or (position lv levels :test #'equal) 0) labs) ""))
                                              (t (if (stringp lv) lv (princ-to-string lv)))))))
      (let* ((tr (gscale-trans scale)) (r (gg-scale-range scale)) (f (gg-trans tr))
             (data-breaks
               (cond ((gscale-breaks scale) (gscale-breaks scale))
                     ((member tr '(:log10 :log2))
                      (let* ((base (if (eq tr :log10) 10.0 2.0)) (a (ceiling (- (first r) 1e-9))) (b (floor (+ (second r) 1e-9))))
                        (if (>= (- b a) 1)
                            (loop for k from a to b collect (expt base k))
                            (mapcar (lambda (v) (funcall (nth-value 1 (gg-trans tr)) v)) (gg-nice-breaks (first r) (second r))))))
                     ((eq tr :identity) (gg-nice-breaks (first r) (second r)))
                     (t (mapcar (lambda (v) (funcall (nth-value 1 (gg-trans tr)) v)) (gg-nice-breaks (first r) (second r))))))
             (data-breaks (remove-if-not (lambda (v) (and (%gg-trans-ok tr v) (let ((p (funcall f v))) (and (>= p (- (first r) 1e-9)) (<= p (+ (second r) 1e-9)))))) data-breaks))
             (labs (gscale-labels scale)))
        (let ((texts (cond ((functionp labs) (mapcar labs data-breaks))
                           ((consp labs) labs)
                           (t (gg-format-numbers data-breaks)))))
          (loop for v in data-breaks for tx in texts collect (cons (funcall f v) tx))))))

;;; ---- colours, sizes, shapes -------------------------------------------------------------------------------------------------

(defparameter *gg-default-shapes* '(16 17 15 3 4 18 8 1) "Shapes of a discrete shape scale, in order (R's numbers: 16 disc, 17 triangle, 15 square, 3 plus, 4 cross, 18 diamond).")

(defun gg-scale-fraction (scale value)
  "Where VALUE falls between the low (0) and high (1) end of a continuous SCALE (outside: clamped)."
  (let* ((tr (gscale-trans scale)) (d (gg-scale-domain scale)) (tv (funcall (gg-trans tr) value)) (span (- (second d) (first d))))
    (max 0.0 (min 1.0 (/ (- tv (first d)) (if (= span 0) 1.0 span))))))

(defun gg-scale-map (scale value)
  "The colour, size or shape that SCALE gives VALUE; for a missing value, the scale's NA value."
  (if (or (null value) (and (realp value) (not (%gg-finite-p value))))
      (gscale-na-value scale)
      (let ((aes (gscale-aes scale)))
        (if (eq (gscale-kind scale) :discrete)
            (let* ((levels (gg-scale-levels scale)) (i (position value levels :test #'equal)) (vals (gscale-values scale)))
              (cond ((null i) (gscale-na-value scale))
                    ((and vals (consp (car vals)) (not (keywordp (car vals)))) (let ((e (assoc value vals :test #'equal))) (if e (cdr e) (gscale-na-value scale))))
                    ((string= aes "shape") (nth (mod i (length (or vals *gg-default-shapes*))) (or vals *gg-default-shapes*)))
                    ((string= aes "size") (+ 1.5 (* 0.75 i)))
                    (t (let ((pal (or vals *graph-category-colors*))) (gg-color (nth (mod i (length pal)) pal))))))
            (let ((f (gg-scale-fraction scale value)))
              (cond ((string= aes "size") (let ((r (or (gscale-range scale) '(1 6)))) (+ (first r) (* (- (second r) (first r)) (sqrt f)))))
                    ((gscale-palette scale) (funcall (gscale-palette scale) f))
                    ((gscale-mid scale)
                     (let* ((d (gg-scale-domain scale)) (mp (or (gscale-midpoint scale) 0.0)) (tv (funcall (gg-trans (gscale-trans scale)) value))
                            (half (max (abs (- (first d) mp)) (abs (- (second d) mp)) 1e-12)) (g (/ (- tv mp) half)))
                       (if (< g 0) (gg-mix (gscale-mid scale) (gscale-low scale) (min 1.0 (- g))) (gg-mix (gscale-mid scale) (gscale-high scale) (min 1.0 g)))))
                    (t (gg-mix (or (gscale-low scale) "#132B43") (or (gscale-high scale) "#56B1F7") f))))))))

;;; ---- constructors --------------------------------------------------------------------------------------------------------------

(defun %gg-pos-scale (aes kind keys)
  (%make-gscale :aes aes :kind kind :name (getf keys :name :default) :trans (getf keys :trans :identity) :limits (getf keys :limits)
                :breaks (getf keys :breaks) :labels (getf keys :labels) :expand (getf keys :expand)))

(defun scale-x-continuous (&rest keys)
  "A continuous x axis.  Keys: :name titles it; :limits is (lo hi); :trans is :identity, :log10, :log2, :sqrt or :reverse; :breaks lists
the tick positions (data values); :labels is a list of texts or a function of a break; :expand is (multiplier addition), default (0.05 0)."
  (%gg-pos-scale "x" :continuous keys))
(defun scale-y-continuous (&rest keys)
  "A continuous y axis; the keys are those of SCALE-X-CONTINUOUS."
  (%gg-pos-scale "y" :continuous keys))
(defun scale-x-discrete (&rest keys)
  "A discrete x axis.  Keys: :limits lists the levels to show, in order (default: numbers ascending, then text alphabetically);
:labels a list of texts, or a function of the level, to show instead of the levels; :name, :breaks, :expand."
  (%gg-pos-scale "x" :discrete keys))
(defun scale-y-discrete (&rest keys)
  "A discrete y axis; the keys are those of SCALE-X-DISCRETE."
  (%gg-pos-scale "y" :discrete keys))
(defun scale-x-log10 (&rest keys) "A continuous x axis on a log10 scale (keys as SCALE-X-CONTINUOUS)." (apply #'scale-x-continuous :trans :log10 keys))
(defun scale-y-log10 (&rest keys) "A continuous y axis on a log10 scale (keys as SCALE-X-CONTINUOUS)." (apply #'scale-y-continuous :trans :log10 keys))
(defun scale-x-reverse (&rest keys) "A continuous x axis running from high to low." (apply #'scale-x-continuous :trans :reverse keys))
(defun scale-y-reverse (&rest keys) "A continuous y axis running from high to low." (apply #'scale-y-continuous :trans :reverse keys))

(defun xlim (a b)
  "An x scale limited to A, B: two numbers give a continuous axis between them, anything else the levels A and B of a discrete one."
  (if (and (realp a) (realp b)) (scale-x-continuous :limits (list a b)) (scale-x-discrete :limits (list a b))))
(defun ylim (a b)
  "A y scale limited to A, B (see XLIM)."
  (if (and (realp a) (realp b)) (scale-y-continuous :limits (list a b)) (scale-y-discrete :limits (list a b))))

(defun %gg-color-scale (aes kind keys)
  (%make-gscale :aes aes :kind kind :name (getf keys :name :default) :limits (getf keys :limits) :breaks (getf keys :breaks)
                :labels (getf keys :labels) :values (getf keys :values) :low (getf keys :low) :mid (getf keys :mid) :high (getf keys :high)
                :midpoint (getf keys :midpoint) :palette (getf keys :palette) :trans (getf keys :trans :identity)
                :na-value (if (member :na-value keys) (gg-color (getf keys :na-value)) (gg-color "grey50"))))

(defun %gg-as-fill (s) (setf (gscale-aes s) "fill") s)

(defun scale-colour-manual (&rest keys)
  "A discrete colour scale with :values, a list of colours used in level order, or an alist ((level . colour) ...).
Other keys: :name :limits (the levels, in order) :breaks :labels :na-value."
  (%gg-color-scale "colour" :discrete keys))
(defun scale-color-manual (&rest keys) "Same as SCALE-COLOUR-MANUAL." (apply #'scale-colour-manual keys))
(defun scale-fill-manual (&rest keys) "Like SCALE-COLOUR-MANUAL, for the fill colour." (%gg-as-fill (apply #'scale-colour-manual keys)))

(defun scale-colour-discrete (&rest keys)
  "A discrete colour scale with the default palette (ten colours, repeating); keys as SCALE-COLOUR-MANUAL."
  (%gg-color-scale "colour" :discrete keys))
(defun scale-color-discrete (&rest keys) "Same as SCALE-COLOUR-DISCRETE." (apply #'scale-colour-discrete keys))
(defun scale-fill-discrete (&rest keys) "Like SCALE-COLOUR-DISCRETE, for the fill colour." (%gg-as-fill (apply #'scale-colour-discrete keys)))

(defun scale-colour-gradient (&rest keys)
  "A continuous colour scale from :low to :high (defaults dark and light blue).  Other keys: :name :limits :trans."
  (%gg-color-scale "colour" :continuous keys))
(defun scale-color-gradient (&rest keys) "Same as SCALE-COLOUR-GRADIENT." (apply #'scale-colour-gradient keys))
(defun scale-fill-gradient (&rest keys) "Like SCALE-COLOUR-GRADIENT, for the fill colour." (%gg-as-fill (apply #'scale-colour-gradient keys)))

(defun scale-colour-gradient2 (&rest keys)
  "A diverging continuous colour scale: :low below :midpoint (default 0), :mid at it, :high above (defaults blue, white, red)."
  (let ((s (%gg-color-scale "colour" :continuous keys)))
    (unless (gscale-low s) (setf (gscale-low s) "#2166AC"))
    (unless (gscale-mid s) (setf (gscale-mid s) "white"))
    (unless (gscale-high s) (setf (gscale-high s) "#B2182B"))
    s))
(defun scale-color-gradient2 (&rest keys) "Same as SCALE-COLOUR-GRADIENT2." (apply #'scale-colour-gradient2 keys))
(defun scale-fill-gradient2 (&rest keys) "Like SCALE-COLOUR-GRADIENT2, for the fill colour." (%gg-as-fill (apply #'scale-colour-gradient2 keys)))

(defun scale-colour-viridis (&rest keys)
  "A continuous colour scale from dark blue through green to yellow (viridis).  Keys: :name :limits :trans."
  (let ((s (%gg-color-scale "colour" :continuous keys))) (setf (gscale-palette s) #'cl::%viridis) s))
(defun scale-color-viridis (&rest keys) "Same as SCALE-COLOUR-VIRIDIS." (apply #'scale-colour-viridis keys))
(defun scale-fill-viridis (&rest keys) "Like SCALE-COLOUR-VIRIDIS, for the fill colour." (%gg-as-fill (apply #'scale-colour-viridis keys)))

(defun scale-size (&key (range '(1 6)) name limits trans)
  "A continuous size scale: numbers map to symbol sizes between RANGE (default 1 to 6) so that the area follows the value."
  (%make-gscale :aes "size" :kind :continuous :name (or name :default) :limits limits :trans (or trans :identity) :range range))
(defun scale-size-manual (&key values name limits)
  "A discrete size scale with VALUES (a list of sizes in level order, or an alist)."
  (%make-gscale :aes "size" :kind :discrete :name (or name :default) :limits limits :values values))
(defun scale-shape-manual (&key values name limits)
  "A discrete shape scale with VALUES, shapes in level order (or an alist): R's numbers 16 (disc) 17 (triangle) 15 (square) 3 (plus)
4 (cross) 18 (diamond) 1 (open circle) 21 (disc with an outline), or the keywords :circle :triangle :square :plus :cross :diamond."
  (%make-gscale :aes "shape" :kind :discrete :name (or name :default) :limits limits :values values))
