;;;; 78-gg-plot.lisp -- a grammar of graphics: plot specification, layers, statistics, positions and the build step.
;;;;
;;;; A plot is DATA (a data frame) + AESTHETIC MAPPINGS (which column or expression drives x, y, colour, ...) + LAYERS (a geom such
;;;; as points or bars, a statistic that transforms the data first such as counting or fitting a line, and a position adjustment
;;;; such as dodging or jittering) + SCALES + a FACET specification + LABS and a THEME.  The pieces are made by functions and
;;;; combined with GGPLOT (or GG+); nothing is drawn until the plot is rendered (79-gg-render.lisp), so a plot is a value that can be
;;;; kept, extended and drawn on any canvas.  For instance
;;;;
;;;;   (ggplot iris (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species")
;;;;           (geom-point) (geom-smooth :method :lm) (facet-wrap "Species") (labs :title "Iris"))
;;;;
;;;; The build step turns each layer's data into a frame of aesthetic columns ("x" "y" "colour" ...) plus "PANEL" and "group",
;;;; trains the scales, computes the statistics and applies the positions.  Column names of those frames are aesthetic names.

(in-package :gg)

;;; ---- the specification objects --------------------------------------------------------------------------------------------

(defstruct (gaes (:constructor %make-gaes (plist)) (:copier nil)) plist)
(defstruct (ggplot (:constructor %make-ggplot) (:copier nil)) data mapping layers scales facet labs theme)
(defstruct (gglayer (:constructor %make-gglayer) (:copier nil)) geom stat position mapping data params (inherit t) (show-legend t))
(defstruct (ggfacet (:constructor %make-ggfacet) (:copier nil)) kind vars row-vars col-vars nrow ncol scales labeller)
(defstruct (gglabs (:constructor %make-gglabs (plist)) (:copier nil)) plist)
(defstruct (ggtheme (:constructor %make-ggtheme (plist)) (:copier nil)) plist)

(defun %gg-norm-key (k)
  (let ((n (%gg-aes-name k))) (intern (string-upcase n) :keyword)))

(defun aes (&rest mappings)
  "Aesthetic mappings, as keyword and specification pairs: (aes :x \"weight\" :y \"height\" :colour \"group\").  A specification is
the name of a column (a string), a function of a row accessor (lambda (row) (log (funcall row \"p\")))), a sequence with a value
for every row, or (:value v) for a constant.  The aesthetics are :x :y :colour :fill :size :shape :alpha :group :label :linetype
:ymin :ymax :xmin :xmax :xend :yend :xintercept :yintercept :slope."
  (%make-gaes (loop for (k v) on mappings by #'cddr append (list (%gg-norm-key k) v))))

(defun %gg-copy-plot (p)
  (%make-ggplot :data (ggplot-data p) :mapping (ggplot-mapping p) :layers (ggplot-layers p) :scales (ggplot-scales p)
                :facet (ggplot-facet p) :labs (ggplot-labs p) :theme (ggplot-theme p)))

(defun %gg-merge-plist (old new)
  (let ((out (copy-list old)))
    (loop for (k v) on new by #'cddr do (setq out (append (loop for (ok ov) on out by #'cddr unless (eq ok k) append (list ok ov)) (list k v))))
    out))

(defun gg+ (plot &rest components)
  "PLOT with COMPONENTS added: aesthetic mappings (AES), layers (GEOM-...), scales (SCALE-...), a facet (FACET-WRAP, FACET-GRID),
LABS, a theme (THEME-MINIMAL, THEME ...), or a list of them.  Returns a new plot; PLOT itself is unchanged."
  (let ((p (%gg-copy-plot plot)))
    (labels ((add (c)
               (cond ((null c) nil)
                     ((gaes-p c) (setf (ggplot-mapping p) (%gg-merge-plist (ggplot-mapping p) (gaes-plist c))))
                     ((gglayer-p c) (setf (ggplot-layers p) (append (ggplot-layers p) (list c))))
                     ((gscale-p c) (setf (ggplot-scales p) (append (remove-if (lambda (s) (string= (gscale-aes s) (gscale-aes c))) (ggplot-scales p)) (list c))))
                     ((ggfacet-p c) (setf (ggplot-facet p) c))
                     ((gglabs-p c) (setf (ggplot-labs p) (%gg-merge-plist (ggplot-labs p) (gglabs-plist c))))
                     ((ggtheme-p c) (setf (ggplot-theme p) (if (getf (ggtheme-plist c) :base)
                                                               (%gg-merge-plist (list :base (getf (ggtheme-plist c) :base)) (ggtheme-plist c))
                                                               (%gg-merge-plist (ggplot-theme p) (ggtheme-plist c)))))
                     ((dframe-p c) (setf (ggplot-data p) c))
                     ((listp c) (mapc #'add c))
                     (t (error "GG+: cannot add ~S to a plot" c)))))
      (mapc #'add components))
    p))

(defun ggplot (&optional data &rest args)
  "A new plot of DATA (a data frame, or NIL when each layer has its own).  The optional next argument is the default aesthetic
mapping (AES ...), then any components as GG+ takes them: (ggplot df (aes :x \"a\" :y \"b\") (geom-point) (labs :title \"T\"))."
  (let ((p (%make-ggplot :data data)))
    (apply #'gg+ p args)))

;;; ---- layers ---------------------------------------------------------------------------------------------------------------------

(defun %gg-layer (geom stat position args)
  "Make a layer from the arguments of a GEOM- function: an optional leading AES, then keys.  :data, :stat, :position, :inherit-aes,
:show-legend and :mapping are for the layer; everything else is a parameter (or a constant aesthetic such as :colour \"red\")."
  (let ((mapping nil) (rest args))
    (when (and rest (gaes-p (car rest))) (setq mapping (gaes-plist (car rest)) rest (cdr rest)))
    (when (and (getf rest :mapping)) (setq mapping (gaes-plist (getf rest :mapping))))
    (let ((params nil))
      (loop for (k v) on rest by #'cddr
            do (unless (member k '(:data :stat :position :inherit-aes :show-legend :mapping)) (setq params (append params (list (%gg-norm-key k) v)))))
      (%make-gglayer :geom geom :stat (getf rest :stat stat) :position (getf rest :position position) :mapping mapping :data (getf rest :data)
                     :params params :inherit (getf rest :inherit-aes t) :show-legend (getf rest :show-legend t)))))

(defun geom-point (&rest args)
  "A layer of points.  Aesthetics: x y colour fill size shape alpha.  Parameters (constants): :colour :fill :size :shape :alpha.
Shapes: 16 disc, 21 disc with outline (fill and colour), 17 triangle, 15 square, 18 diamond, 3 plus, 4 cross, 1 open circle."
  (%gg-layer :point :identity :identity args))
(defun geom-jitter (&rest args)
  "Points moved at random by :width and :height (default 40% of the spacing of the data; :seed 1) so that they do not overlap."
  (%gg-layer :point :identity :jitter args))
(defun geom-line (&rest args)
  "A line through the points of each group, in order of x.  Aesthetics: x y colour linetype group.  Parameters :colour :linewidth :linetype."
  (%gg-layer :line :identity :identity args))
(defun geom-path (&rest args) "A line through the points of each group in the order of the data (see GEOM-LINE)." (%gg-layer :path :identity :identity args))
(defun geom-col (&rest args)
  "Bars from 0 to y at each x.  Aesthetics: x y fill colour.  Parameters :width (0.9) :fill :colour.  Bars of one x stack by default; :position :dodge puts them side by side."
  (%gg-layer :col :identity :stack args))
(defun geom-bar (&rest args) "Bars whose height counts the rows at each x (see GEOM-COL for the parameters)." (%gg-layer :col :count :stack args))
(defun geom-histogram (&rest args)
  "A histogram of x: bars over bins of :bins (30) or :binwidth.  :y-stat is :count (default) or :density."
  (%gg-layer :col :bin :stack args))
(defun geom-density (&rest args) "A smoothed density estimate of x (Gaussian kernel, bandwidth nrd0), drawn as a filled area with an outline." (%gg-layer :area :density :identity args))
(defun geom-boxplot (&rest args)
  "A box plot of y at each x: box from the first to the third quartile, median line, whiskers to the furthest value within 1.5 times
the interquartile range, and the points beyond as dots.  Parameters :width (0.75) :fill (white) :colour :outliers (true)."
  (%gg-layer :boxplot :boxplot :dodge args))
(defun geom-errorbar (&rest args) "Error bars from ymin to ymax at x, :width wide (0.5)." (%gg-layer :errorbar :identity :identity args))
(defun geom-smooth (&rest args)
  "A fitted line: :method :lm (a straight line by least squares) with a confidence band (:se, default true; :level 0.95).  Aesthetics x y colour fill."
  (%gg-layer :smooth :smooth :identity args))
(defun geom-hline (&rest args) "Horizontal lines at :yintercept (a number or list) or the yintercept aesthetic.  Parameters :colour :linetype (:dashed :dotted :solid) :linewidth." (%gg-layer :hline :identity :identity args))
(defun geom-vline (&rest args) "Vertical lines at :xintercept (see GEOM-HLINE)." (%gg-layer :vline :identity :identity args))
(defun geom-abline (&rest args) "Lines y = :intercept + :slope * x across the panel (see GEOM-HLINE)." (%gg-layer :abline :identity :identity args))
(defun geom-text (&rest args)
  "Text at x, y: the label aesthetic.  Parameters :size (3.9) :colour :hjust :vjust (0.5) :nudge-x :nudge-y."
  (%gg-layer :text :identity :identity args))
(defun geom-text-repel (&rest args)
  "Labels placed near their points without overlapping each other or the points, joined to them by short lines when moved (as the ggrepel package).  Parameters as GEOM-TEXT, and :max-overlaps (default: label all)."
  (let ((l (%gg-layer :text-repel :identity :identity args)))
    (unless (member :show-legend args) (setf (gglayer-show-legend l) nil))
    l))
(defun geom-segment (&rest args) "Line segments from (x, y) to (xend, yend)." (%gg-layer :segment :identity :identity args))
(defun geom-tile (&rest args) "Filled rectangles centred on x, y of size :width and :height (default one data step): a heat map with the fill aesthetic." (%gg-layer :tile :identity :identity args))
(defun geom-ribbon (&rest args) "A filled band between ymin and ymax along x." (%gg-layer :ribbon :identity :identity args))
(defun geom-area (&rest args) "A filled area from 0 to y along x." (%gg-layer :area :identity :identity args))

(defun stat-summary (&rest args)
  "A summary of y at each x (per group): the mean (:fun :mean, :median, or a function of the list of values) with an error:
:error :se (standard error, default), :sd, :ci (95% t interval) or NIL.  :geom is :col (default; a bar to the summary), :errorbar,
:point or :pointrange (point with a line from ymin to ymax)."
  (let* ((geom (getf args :geom :col)) (geom (if (eq geom :pointrange) :pointrange geom)))
    (let ((l (%gg-layer geom :summary :identity (let ((r nil)) (loop for (k v) on args by #'cddr do (unless (eq k :geom) (setq r (append r (list k v))))) r))))
      (when (eq geom :col) (setf (gglayer-position l) :dodge))
      l)))

;;; ---- facets, labels, themes -----------------------------------------------------------------------------------------------

(defun %gg-names-list (x) (cond ((null x) nil) ((stringp x) (list x)) ((symbolp x) (list (%gg-aes-name x))) (t (mapcar (lambda (e) (if (stringp e) e (symbol-name e))) x))))

(defun facet-wrap (vars &key nrow ncol (scales :fixed) labeller)
  "Split the plot into panels by the values of the column(s) VARS (a name or a list), laid out in a wrapped grid of :nrow x :ncol.
:scales is :fixed, :free, :free-x or :free-y.  :labeller is a function of the panel's label text."
  (%make-ggfacet :kind :wrap :vars (%gg-names-list vars) :nrow nrow :ncol ncol :scales scales :labeller labeller))
(defun facet-grid (rows &optional cols &key (scales :fixed) labeller)
  "Panels in a grid: one row for each value of the column(s) ROWS and one column for each value of COLS (either may be NIL)."
  (%make-ggfacet :kind :grid :row-vars (%gg-names-list rows) :col-vars (%gg-names-list cols)
                 :vars (append (%gg-names-list rows) (%gg-names-list cols)) :scales scales :labeller labeller))

(defun labs (&rest keys)
  "Titles: :title :subtitle :caption, the axis titles :x :y, and legend titles for :colour :fill :size :shape.  NIL removes a title."
  (%make-gglabs (loop for (k v) on keys by #'cddr append (list (%gg-norm-key k) (if (null v) :none v)))))
(defun xlab (text) "Set the x axis title." (labs :x text))
(defun ylab (text) "Set the y axis title." (labs :y text))
(defun ggtitle (title &optional subtitle) "Set the plot title (and subtitle)." (if subtitle (labs :title title :subtitle subtitle) (labs :title title)))

(defun theme (&rest keys)
  "Adjust the theme: :base-size (text size, 15) :legend-position (:right :bottom :top :none) :panel-background :panel-border
:grid-major :grid-minor :axis-line :background :text-colour :strip-background (colours or NIL for none)."
  (%make-ggtheme (loop for (k v) on keys by #'cddr append (list k v))))
(defun guides (&rest keys)
  "Switch legends off: (guides :size :none) leaves out the legend of the size scale, and likewise for :colour, :fill and :shape."
  (%make-ggtheme (list :hide-legends (loop for (k v) on keys by #'cddr when (member v '(:none nil)) collect (%gg-norm-key k)))))
(defun gg-size (width height)
  "A component to add to a plot: the size in pixels at which it is drawn when shown or saved without a size given (default 640 x 420),
as (gg+ p (gg-size 760 480)) or inside GGPLOT.  Called on its own it changes nothing; GG-DEFAULT-SIZE sets the size of every later plot."
  (%make-ggtheme (list :size (list width height))))
(defvar *gg-default-size* nil
  "The size (width height) in pixels of a plot that has no GG-SIZE of its own, or NIL for 640 x 420.  Set it with GG-DEFAULT-SIZE.")
(defun gg-default-size (&optional width height)
  "Make WIDTH x HEIGHT pixels the size of every plot drawn from now on that has no GG-SIZE of its own, as R's fig.width and fig.height
(or knitr's opts_chunk$set) do for the chunks that follow; with no arguments go back to 640 x 420.  Returns the size now in force.
A notebook run from the top (C-c C-r, RUN-NOTEBOOK) starts from the default and puts the setting back when it ends."
  (setq *gg-default-size* (and width (list width (or height (round (* width 420) 640)))))
  (or *gg-default-size* (list 640 420)))
(defun theme-minimal () "A clean theme: no panel background, light grid lines, no axis lines (the default)." (%make-ggtheme (list :base :minimal)))
(defun theme-gray () "ggplot's default look: grey panel with white grid lines." (%make-ggtheme (list :base :gray)))
(defun theme-bw () "White panel with a thin border and light grid lines." (%make-ggtheme (list :base :bw)))
(defun theme-classic () "Axis lines, no grid." (%make-ggtheme (list :base :classic)))
(defun theme-dark () "Light marks on a dark background." (%make-ggtheme (list :base :dark)))

(defun gg-theme-settings (plist)
  "The full theme settings (a plist) for the theme PLIST of a plot: the base theme's values with the overrides on top."
  (let* ((base (or (getf plist :base) :minimal))
         (d (ecase base
              (:minimal (list :background "white" :panel-background nil :panel-border nil :grid-major "grey90" :grid-minor nil :axis-line nil :axis-ticks "grey40" :text-colour "grey20" :strip-background nil :strip-text "grey20"))
              (:gray (list :background "white" :panel-background "grey92" :panel-border nil :grid-major "white" :grid-minor nil :axis-line nil :axis-ticks "grey20" :text-colour "grey30" :strip-background "grey85" :strip-text "grey10"))
              (:bw (list :background "white" :panel-background "white" :panel-border "grey20" :grid-major "grey92" :grid-minor nil :axis-line nil :axis-ticks "grey20" :text-colour "grey30" :strip-background "grey85" :strip-text "grey10"))
              (:classic (list :background "white" :panel-background "white" :panel-border nil :grid-major nil :grid-minor nil :axis-line "black" :axis-ticks "black" :text-colour "grey20" :strip-background nil :strip-text "black"))
              (:dark (list :background "grey15" :panel-background "grey20" :panel-border nil :grid-major "grey30" :grid-minor nil :axis-line nil :axis-ticks "grey70" :text-colour "grey85" :strip-background "grey35" :strip-text "grey90")))))
    (%gg-merge-plist (append (list :base-size 15 :legend-position :right) d) plist)))

;;; ---- evaluating aesthetics ------------------------------------------------------------------------------------------------

(defun %gg-resolve-column (data name)
  (let ((n (or (find name (dframe-names data) :test #'string=) (find name (dframe-names data) :test #'string-equal)))) (and n (df-col data n))))

(defun %gg-eval-aes (data spec n)
  "The values of the aesthetic SPEC over the N rows of DATA, as a vector of length N."
  (cond ((and (consp spec) (eq (car spec) :value)) (make-array n :initial-element (second spec)))
        ((functionp spec)
         (let ((out (make-array n :initial-element nil)))
           (dotimes (i n) (setf (aref out i) (funcall spec (lambda (nm) (let ((c (%gg-resolve-column data nm))) (unless c (error "No column named ~A" nm)) (aref c i))))))
           out))
        ((or (stringp spec) (and (symbolp spec) spec))
         (let ((c (and data (%gg-resolve-column data (if (stringp spec) spec (%gg-aes-name spec))))))
           (unless c (error "No column named ~A in the data" (if (stringp spec) spec (symbol-name spec))))
           c))
        ((or (listp spec) (vectorp spec))
         (let ((v (coerce spec 'vector))) (unless (= (length v) n) (error "An aesthetic with ~D values does not fit data of ~D rows" (length v) n)) v))
        (t (error "Cannot use ~S as an aesthetic" spec))))

(defun %gg-aes-title (spec) (and (stringp spec) spec))

(defparameter *gg-x-family* '("x" "xmin" "xmax" "xend" "xintercept" "dx"))
(defparameter *gg-y-family* '("y" "ymin" "ymax" "yend" "yintercept" "lower" "middle" "upper"))

(defun %gg-records->frame (records)
  "A data frame from RECORDS, a list of alists (name . value); the columns are the union of the names."
  (let ((names nil))
    (dolist (r records) (dolist (e r) (unless (member (car e) names :test #'string=) (setq names (cons (car e) names)))))
    (setq names (reverse names))
    (make-dframe names (mapcar (lambda (nm) (mapcar (lambda (r) (cdr (assoc nm r :test #'string=))) records)) names))))

(defun %gg-has (frame name) (and (member name (dframe-names frame) :test #'string=) t))
(defun %gg-col (frame name) (and (%gg-has frame name) (df-col frame name)))

(defun %gg-set (frame name values) (df-set-column frame name values))

;;; ---- the build state -------------------------------------------------------------------------------------------------------

(defstruct (gbuilt (:constructor %make-gbuilt) (:copier nil))
  plot layers frames panels xscales yscales scales theme facet labs)
;;; LAYERS: the layer objects; FRAMES: their computed frames.  PANELS: list of (index key row col) ; XSCALES / YSCALES: vectors by panel.
;;; SCALES: alist aes-name -> non-position scale.

(defun %gg-find-scale (plot aes) (find aes (ggplot-scales plot) :key #'gscale-aes :test #'string=))

(defun %gg-layer-mapping (plot layer)
  "The aesthetic mapping of LAYER: the plot's (unless the layer does not inherit) with the layer's own on top; an aesthetic the
layer sets as a constant parameter (:size 2.9) is no longer mapped."
  (let ((m (if (gglayer-inherit layer) (%gg-merge-plist (ggplot-mapping plot) (gglayer-mapping layer)) (gglayer-mapping layer))))
    (loop for (k v) on m by #'cddr
          unless (and (member k '(:colour :fill :size :shape :alpha :linetype))
                      (not (eq (getf (gglayer-params layer) k :unset) :unset)))
            append (list k v))))

(defun %gg-layer-data (plot layer)
  (let ((d (gglayer-data layer)))
    (cond ((functionp d) (funcall d (ggplot-data plot))) (d d) (t (ggplot-data plot)))))

(defun %gg-initial-frame (plot layer facet-vars)
  "The aesthetic columns of LAYER evaluated over its data, plus a column \"FACET:var\" for each facet variable the data has."
  (let* ((data (%gg-layer-data plot layer)) (mapping (%gg-layer-mapping plot layer))
         (n (if data (df-nrow data) nil)) (names nil) (cols nil))
    ;; constants given as parameters for the position aesthetics of the reference layers (hline ...)
    (loop for (k spec) on mapping by #'cddr
          do (let* ((nm (string-downcase (symbol-name k))))
               (unless n (setq n (cond ((or (listp spec) (vectorp spec)) (if (and (consp spec) (eq (car spec) :value)) 1 (length spec))) (t 0))))
               (setq names (append names (list nm)) cols (append cols (list (%gg-eval-aes data spec (or n 0)))))))
    (let ((n (or n 0)))
      (when data
        (dolist (v facet-vars)
          (let ((c (%gg-resolve-column data v))) (when c (setq names (append names (list (concatenate 'string "FACET:" v))) cols (append cols (list c)))))))
      (let ((f (if names (make-dframe names cols) nil)))
        (values (or f (make-dframe nil nil)) n (and f (> (df-nrow f) 0)))))))

;;; ---- facet panels -----------------------------------------------------------------------------------------------------------

(defun %gg-facet-levels (frames var)
  (let ((vals nil) (nm (concatenate 'string "FACET:" var)))
    (dolist (f frames) (when (and f (%gg-has f nm)) (setq vals (append vals (coerce (df-col f nm) 'list)))))
    (sort (copy-list (%gg-unique vals)) #'%gg-level<)))

(defun %gg-cartesian (lists)
  (if (null lists) (list nil)
      (let ((rest (%gg-cartesian (cdr lists)))) (loop for a in (car lists) append (mapcar (lambda (r) (cons a r)) rest)))))

(defun %gg-make-panels (facet frames)
  "The panels of FACET given the frames' data: a list of (index key row col), key being the list of the values of the facet variables."
  (cond ((null facet) (list (list 0 nil 0 0)))
        ((eq (ggfacet-kind facet) :wrap)
         (let* ((vars (ggfacet-vars facet)) (keys (let ((present nil))
                                                    ;; combinations that occur in the data, sorted
                                                    (dolist (f frames)
                                                      (when (and f (every (lambda (v) (%gg-has f (concatenate 'string "FACET:" v))) vars))
                                                        (dotimes (i (df-nrow f))
                                                          (let ((k (mapcar (lambda (v) (aref (df-col f (concatenate 'string "FACET:" v)) i)) vars)))
                                                            (unless (member k present :test #'equal) (setq present (cons k present)))))))
                                                    (sort present (lambda (a b) (loop for x in a for y in b do (cond ((%gg-level< x y) (return t)) ((%gg-level< y x) (return nil))) finally (return nil))))))
                (n (max 1 (length keys)))
                (nc (or (ggfacet-ncol facet) (if (ggfacet-nrow facet) (ceiling n (ggfacet-nrow facet)) (ceiling (sqrt n)))))
                (nc (max 1 nc)))
           (loop for k in (or keys (list nil)) for i from 0 collect (list i k (floor i nc) (mod i nc)))))
        (t (let* ((rl (mapcar (lambda (v) (%gg-facet-levels frames v)) (ggfacet-row-vars facet)))
                  (cl (mapcar (lambda (v) (%gg-facet-levels frames v)) (ggfacet-col-vars facet)))
                  (rkeys (%gg-cartesian rl)) (ckeys (%gg-cartesian cl)) (i -1))
             (loop for rk in rkeys for r from 0
                   append (loop for ck in ckeys for c from 0 collect (list (setq i (+ i 1)) (append rk ck) r c)))))))

(defun %gg-assign-panel (frame facet panels)
  "FRAME with a \"PANEL\" column: the index of each row's panel; rows of a frame without the facet variables are repeated in every panel."
  (let* ((vars (and facet (ggfacet-vars facet))) (n (df-nrow frame)))
    (cond ((or (null facet) (null panels)) (%gg-set frame "PANEL" (make-array n :initial-element 0)))
          ((every (lambda (v) (%gg-has frame (concatenate 'string "FACET:" v))) vars)
           (let ((idx (make-hash-table :test 'equal)))
             (dolist (p panels) (setf (gethash (second p) idx) (first p)))
             (%gg-set frame "PANEL" (let ((out (make-array n :initial-element nil)))
                                      (dotimes (i n) (setf (aref out i) (gethash (mapcar (lambda (v) (aref (df-col frame (concatenate 'string "FACET:" v)) i)) vars) idx)))
                                      out))))
          (t (let ((rows (loop for p in panels append (loop for i from 0 below (max n 1) collect (cons i (first p))))))
               (if (= n 0)
                   (%gg-set (make-dframe nil nil) "PANEL" (mapcar #'first panels))
                   (let ((f (df-take-rows frame (mapcar #'car rows)))) (%gg-set f "PANEL" (mapcar #'cdr rows)))))))))

;;; ---- the build --------------------------------------------------------------------------------------------------------------------

(defun %gg-family-columns (frame family) (remove-if-not (lambda (n) (member n family :test #'string=)) (dframe-names frame)))

(defun %gg-frame-map-columns (frame names fn)
  "FRAME with the columns NAMES replaced by FN applied to every value."
  (let ((f frame))
    (dolist (nm names f) (setq f (%gg-set f nm (map 'vector fn (df-col f nm)))))))

(defun %gg-position-values (frames family)
  (let ((vals nil)) (dolist (f frames) (dolist (nm (%gg-family-columns f family)) (setq vals (append vals (coerce (df-col f nm) 'list))))) vals))

(defun %gg-train-range (scale tvalues)
  "Train the continuous SCALE on TVALUES, numbers already in transformed space."
  (dolist (v tvalues)
    (when (%gg-finite-p v)
      (when (or (null (gscale-dmin scale)) (< v (gscale-dmin scale))) (setf (gscale-dmin scale) v))
      (when (or (null (gscale-dmax scale)) (> v (gscale-dmax scale))) (setf (gscale-dmax scale) v))))
  (setf (gscale-trained scale) t) scale)

(defun %gg-split (frame cols) (df-group-by frame cols))

(defun %gg-add-group (frame scales)
  "FRAME with an integer \"group\" column: the \"group\" aesthetic if mapped, else one number per combination of the values of the
discrete colour, fill, shape, size and linetype aesthetics (all rows in group 0 when there are none)."
  (let* ((n (df-nrow frame)))
    (if (%gg-has frame "group")
        (let ((u (%gg-unique (coerce (df-col frame "group") 'list))))
          (%gg-set frame "group" (map 'vector (lambda (v) (or (position v u :test #'equal) 0)) (df-col frame "group"))))
        (let ((cols (remove-if-not (lambda (nm) (and (%gg-has frame nm)
                                                      (let ((s (cdr (assoc nm scales :test #'string=)))) (if s (eq (gscale-kind s) :discrete) (gg-discrete-p (coerce (df-col frame nm) 'list))))))
                                   '("colour" "fill" "shape" "size" "linetype"))))
          (if (null cols)
              (%gg-set frame "group" (make-array n :initial-element 0))
              (let ((seen nil) (out (make-array n :initial-element 0)))
                (dotimes (i n)
                  (let* ((key (mapcar (lambda (c) (aref (df-col frame c) i)) cols)) (pos (position key seen :test #'equal)))
                    (unless pos (setq seen (append seen (list key)) pos (- (length seen) 1)))
                    (setf (aref out i) pos)))
                (%gg-set frame "group" out)))))))

;;; ---- statistics -------------------------------------------------------------------------------------------------------------------

(defparameter *gg-carry* '("PANEL" "group" "colour" "fill" "shape" "size" "alpha" "linetype"))

(defun %gg-carried (frame i)
  (loop for nm in *gg-carry* when (%gg-has frame nm) collect (cons nm (aref (df-col frame nm) i))))

(defun %gg-numbers (frame name idx)
  (let ((c (df-col frame name))) (remove-if-not #'%gg-finite-p (mapcar (lambda (i) (aref c i)) idx))))

(defun %gg-resolution (values)
  (let ((u (sort (remove-duplicates (remove-if-not #'%gg-finite-p values)) #'<)))
    (if (< (length u) 2) 1.0
        (let ((m (loop for (a b) on u while b minimize (- b a)))) (if (> m 1e-9) m 1.0)))))

(defun %gg-stat-count (frame layer)
  (declare (ignore layer))
  (%gg-records->frame
   (loop for (key . idx) in (%gg-split frame '("PANEL" "group" "x"))
         collect (append (list (cons "x" (third key)) (cons "y" (float (length idx))) (cons "count" (length idx))) (%gg-carried frame (car idx))))))

(defvar *gg-free-x* nil
  "True while the statistics of a plot whose facets have free x scales are computed: bins and density grids then span each panel's
own range, as in ggplot2, instead of the range of all the data.")

(defun %gg-x-range (frame idx)
  "(values lo hi): the range of the finite x values the statistic of the rows IDX works over: those of IDX's panel when the facets'
x scales are free (*GG-FREE-X*), else those of the whole FRAME."
  (let* ((xc (df-col frame "x"))
         (rows (if (and *gg-free-x* (%gg-has frame "PANEL"))
                   (let* ((pc (df-col frame "PANEL")) (p (aref pc (car idx))))
                     (loop for i from 0 below (df-nrow frame) when (eql (aref pc i) p) collect i))
                   (loop for i from 0 below (df-nrow frame) collect i)))
         (xs (loop for i in rows for v = (aref xc i) when (%gg-finite-p v) collect v)))
    (if xs (values (reduce #'min xs) (reduce #'max xs)) (values 0.0 1.0))))

(defun %gg-stat-bin (frame layer)
  (let* ((params (gglayer-params layer)) (bins (getf params :bins 30)) (bw (getf params :binwidth))
         (ystat (getf params :y-stat :count)) (recs nil))
    (dolist (g (%gg-split frame '("PANEL" "group")))
      (multiple-value-bind (lo hi) (%gg-x-range frame (cdr g))
        (let* ((width (cond (bw bw) ((> hi lo) (/ (- hi lo) bins)) (t 1.0)))
               (start (if bw (* width (floor (/ lo width))) lo))
               (nb (max 1 (if bw (ceiling (- (/ (- hi start) width) 1e-9)) bins)))
               (idx (cdr g)) (counts (make-array nb :initial-element 0)) (vals (%gg-numbers frame "x" idx)) (tot (max 1 (length vals))))
          (dolist (v vals) (let ((b (min (- nb 1) (max 0 (floor (/ (- v start) width)))))) (incf (aref counts b))))
          (dotimes (b nb)
            (let ((xmin (+ start (* b width))) (c (aref counts b)))
              (setq recs (cons (append (list (cons "x" (+ xmin (/ width 2))) (cons "xmin" xmin) (cons "xmax" (+ xmin width))
                                             (cons "y" (float (if (eq ystat :density) (/ c (* tot width)) c))) (cons "count" c) (cons "width" width))
                                       (%gg-carried frame (car idx)))
                               recs)))))))
    (%gg-records->frame (reverse recs))))

(defun %gg-bw-nrd0 (xs)
  (let* ((n (length xs)) (sd (if (> n 1) (std-dev xs) 0.0)) (iqr (- (quantile xs 0.75) (quantile xs 0.25)))
         (lo (min sd (/ iqr 1.34))) (lo (if (> lo 0) lo (if (> sd 0) sd (if (> (abs (car xs)) 0) (abs (car xs)) 1.0)))))
    (* 0.9 lo (expt (float n) -0.2))))

(defun %gg-stat-density (frame layer)
  (let* ((params (gglayer-params layer)) (npts (getf params :n 200)) (recs nil))
    (dolist (g (%gg-split frame '("PANEL" "group")))
      (multiple-value-bind (lo hi) (%gg-x-range frame (cdr g))
        (let* ((idx (cdr g)) (xs (%gg-numbers frame "x" idx)) (n (length xs)))
          (when (> n 1)
            (let ((bw (or (getf params :bw) (%gg-bw-nrd0 xs))))
              (dotimes (k npts)
                (let* ((x (+ lo (* (- hi lo) (/ k (- npts 1.0))))) (s 0.0))
                  (dolist (v xs) (let ((z (/ (- x v) bw))) (setq s (+ s (exp (* -0.5 z z))))))
                  (setq recs (cons (append (list (cons "x" x) (cons "y" (/ s (* n bw (sqrt (* 2 3.141592653589793)))))) (%gg-carried frame (car idx))) recs)))))))))
    (%gg-records->frame (reverse recs))))

(defun %gg-stat-smooth (frame layer)
  (let* ((params (gglayer-params layer)) (se (getf params :se t)) (level (getf params :level 0.95)) (npts (getf params :n 80)) (recs nil))
    (dolist (g (%gg-split frame '("PANEL" "group")))
      (let* ((idx (cdr g)) (xc (df-col frame "x")) (yc (df-col frame "y"))
             (pts (loop for i in idx when (and (%gg-finite-p (aref xc i)) (%gg-finite-p (aref yc i))) collect (cons (aref xc i) (aref yc i))))
             (n (length pts)))
        (when (>= n 3)
          (let* ((mx (/ (reduce #'+ (mapcar #'car pts)) n)) (my (/ (reduce #'+ (mapcar #'cdr pts)) n))
                 (sxx (reduce #'+ (mapcar (lambda (p) (expt (- (car p) mx) 2)) pts)))
                 (sxy (reduce #'+ (mapcar (lambda (p) (* (- (car p) mx) (- (cdr p) my))) pts))))
            (when (> sxx 0)
              (let* ((b (/ sxy sxx)) (a (- my (* b mx)))
                     (rss (reduce #'+ (mapcar (lambda (p) (expt (- (cdr p) a (* b (car p))) 2)) pts))) (sigma (sqrt (/ rss (- n 2.0))))
                     (q (qt (- 1.0 (/ (- 1.0 level) 2.0)) (- n 2))) (xlo (reduce #'min (mapcar #'car pts))) (xhi (reduce #'max (mapcar #'car pts))))
                (dotimes (k npts)
                  (let* ((x (+ xlo (* (- xhi xlo) (/ k (- npts 1.0))))) (y (+ a (* b x)))
                         (sef (* sigma (sqrt (+ (/ 1.0 n) (/ (expt (- x mx) 2) sxx))))))
                    (setq recs (cons (append (list (cons "x" x) (cons "y" y))
                                             (if se (list (cons "ymin" (- y (* q sef))) (cons "ymax" (+ y (* q sef))) (cons "se" sef)))
                                             (%gg-carried frame (car idx)))
                                     recs))))))))))
    (%gg-records->frame (reverse recs))))

(defun %gg-stat-boxplot (frame layer)
  (let ((width (getf (gglayer-params layer) :width 0.75)) (recs nil))
    (dolist (g (%gg-split frame '("PANEL" "group" "x")))
      (let ((ys (%gg-numbers frame "y" (cdr g))))
        (when ys
          (multiple-value-bind (q1 med q3 low high outliers) (cl::%boxplot-stats ys 1.5)
            (setq recs (cons (append (list (cons "x" (third (car g))) (cons "ymin" low) (cons "lower" q1) (cons "middle" med) (cons "upper" q3) (cons "ymax" high)
                                           (cons "outliers" outliers) (cons "width" width) (cons "n" (length ys)))
                                     (%gg-carried frame (cadr g)))
                             recs))))))
    (%gg-records->frame (reverse recs))))

(defun %gg-stat-summary (frame layer)
  (let* ((params (gglayer-params layer)) (fun (getf params :fun :mean)) (err (getf params :error :se)) (recs nil))
    (dolist (g (%gg-split frame '("PANEL" "group" "x")))
      (let ((ys (%gg-numbers frame "y" (cdr g))))
        (when ys
          (let* ((n (length ys)) (m (cond ((functionp fun) (funcall fun ys)) ((eq fun :median) (median ys)) (t (mean ys))))
                 (sd (if (> n 1) (std-dev ys) 0.0))
                 (half (case err (:se (/ sd (sqrt (float n)))) (:sd sd) (:ci (if (> n 1) (* (qt 0.975 (- n 1)) (/ sd (sqrt (float n)))) 0.0)) (t nil))))
            (setq recs (cons (append (list (cons "x" (third (car g))) (cons "y" m) (cons "n" n))
                                     (and half (list (cons "ymin" (- m half)) (cons "ymax" (+ m half))))
                                     (%gg-carried frame (cadr g)))
                             recs))))))
    (%gg-records->frame (reverse recs))))

(defun %gg-apply-stat (frame layer)
  (case (gglayer-stat layer)
    ((nil :identity) frame)
    (:count (%gg-stat-count frame layer))
    (:bin (%gg-stat-bin frame layer))
    (:density (%gg-stat-density frame layer))
    (:smooth (%gg-stat-smooth frame layer))
    (:boxplot (%gg-stat-boxplot frame layer))
    (:summary (%gg-stat-summary frame layer))
    (t (error "Unknown statistic ~S" (gglayer-stat layer)))))

;;; ---- positions --------------------------------------------------------------------------------------------------------------------

(defun %gg-default-width (layer)
  (getf (gglayer-params layer) :width (case (gglayer-geom layer) (:boxplot 0.75) (:errorbar 0.5) (t 0.9))))

(defun %gg-position-dodge (frame layer)
  (let* ((w (%gg-default-width layer)) (n (df-nrow frame)) (xs (df-col frame "x")) (newx (make-array n :initial-element nil))
         (dw (make-array n :initial-element w)))
    (dolist (g (%gg-split frame '("PANEL" "x")))
      (let* ((idx (cdr g)) (groups (sort (remove-duplicates (mapcar (lambda (i) (aref (df-col frame "group") i)) idx)) #'<)) (k (length groups)))
        (dolist (i idx)
          (let ((j (position (aref (df-col frame "group") i) groups)))
            (setf (aref newx i) (+ (aref xs i) (* (- (/ (+ j 0.5) k) 0.5) w)) (aref dw i) (/ w k))))))
    (%gg-set (%gg-set frame "x" newx) "dwidth" dw)))

(defun %gg-position-stack (frame layer)
  (declare (ignore layer))
  (let* ((n (df-nrow frame)) (ymin (make-array n :initial-element 0.0)) (ymax (make-array n :initial-element nil)) (ys (df-col frame "y"))
         (xcol (if (%gg-has frame "x") "x" nil)))
    (if (null xcol)
        frame
        (progn
          (dolist (g (%gg-split frame '("PANEL" "x")))
            (let ((acc 0.0))
              (dolist (i (sort (copy-list (cdr g)) #'> :key (lambda (i) (aref (df-col frame "group") i))))
                (let ((y (aref ys i)))
                  (if (%gg-finite-p y)
                      (progn (setf (aref ymin i) acc (aref ymax i) (+ acc y)) (setq acc (+ acc y)))
                      (setf (aref ymax i) y))))))
          (%gg-set (%gg-set frame "ymin" ymin) "ymax" ymax)))))

(defun %gg-position-jitter (frame layer)
  (let* ((params (gglayer-params layer)) (n (df-nrow frame)) (rng (make-rng (getf params :seed 1)))
         (jw (or (getf params :width) (* 0.4 (%gg-resolution (coerce (df-col frame "x") 'list)))))
         (jh (or (getf params :height) (* 0.4 (%gg-resolution (coerce (df-col frame "y") 'list)))))
         (xs (make-array n)) (ys (make-array n)))
    (dotimes (i n)
      (setf (aref xs i) (let ((x (aref (df-col frame "x") i))) (if (%gg-finite-p x) (+ x (* jw (- (* 2 (rand-uniform rng)) 1))) x))
            (aref ys i) (let ((y (aref (df-col frame "y") i))) (if (and (%gg-finite-p y) (> jh 0)) (+ y (* jh (- (* 2 (rand-uniform rng)) 1))) y))))
    (%gg-set (%gg-set frame "x" xs) "y" ys)))

(defun %gg-apply-position (frame layer)
  (case (gglayer-position layer)
    ((nil :identity) frame)
    (:dodge (if (%gg-has frame "x") (%gg-position-dodge frame layer) frame))
    (:stack (%gg-position-stack frame layer))
    (:jitter (if (and (%gg-has frame "x") (%gg-has frame "y")) (%gg-position-jitter frame layer) frame))
    (t (error "Unknown position ~S" (gglayer-position layer)))))

;;; ---- the build proper -------------------------------------------------------------------------------------------------------------

(defun %gg-new-scale (aes kind) (%make-gscale :aes aes :kind kind :name :default :trans :identity :na-value (gg-color "grey50")))

(defun gg-build (plot)
  "Compute everything a renderer needs from PLOT: a GBUILT with the layers' computed frames, the panels and the trained scales."
  (let* ((facet (ggplot-facet plot)) (fvars (and facet (ggfacet-vars facet))) (layers (ggplot-layers plot)) (frames nil))
    (when (null layers) (error "A plot needs at least one layer (GEOM-POINT, GEOM-LINE, ...)"))
    ;; 1. aesthetic frames
    (dolist (l layers)
      (multiple-value-bind (f n has) (%gg-initial-frame plot l fvars)
        (declare (ignore n has))
        (setq frames (append frames (list f)))))
    ;; 2. panels
    (let* ((panels (%gg-make-panels facet frames)))
      (setq frames (mapcar (lambda (f) (%gg-assign-panel f facet panels)) frames))
      ;; 3. position scales: kind and transformation, applied to the data
      (let ((scales-by (make-hash-table :test 'equal)) (pos-aes '("x" "y")) (np (length panels)) (nonpos nil))
        (dolist (a pos-aes)
          (let* ((family (if (string= a "x") *gg-x-family* *gg-y-family*)) (user (%gg-find-scale plot a))
                 (s (if user (%gg-copy-scale user) (%gg-new-scale a nil)))
                 (raw (%gg-position-values frames family)))
            (setf (gscale-aes s) a (gscale-levels s) nil (gscale-dmin s) nil (gscale-dmax s) nil)
            (unless (gscale-kind s) (setf (gscale-kind s) (if (gg-discrete-p raw) :discrete :continuous)))
            (if (eq (gscale-kind s) :discrete)
                (progn (gg-scale-train s (remove-if #'realp raw))
                       (let* ((levels (gg-scale-levels s)) (text-levels (notany #'realp levels)))
                         ;; text levels sit at 1, 2, ...; a column of numbers on such an axis (a label at x = 1.5) is already a position
                         (when (and (null levels) raw) (gg-scale-train s raw) (setq levels (gg-scale-levels s) text-levels nil))
                         (setq frames (mapcar (lambda (f)
                                                (let ((out f))
                                                  (dolist (nm (%gg-family-columns f family) out)
                                                    (let ((numeric (every #'realp (remove nil (coerce (df-col f nm) 'list)))))
                                                      (setq out (%gg-set out nm (map 'vector (lambda (v)
                                                                                               (if (and numeric text-levels (realp v)) (float v)
                                                                                                   (let ((p (position v levels :test #'equal))) (and p (float (+ p 1))))))
                                                                                     (df-col out nm))))))))
                                              frames))))
                (let ((fw (gg-trans (gscale-trans s))) (tr (gscale-trans s)))
                  (setq frames (mapcar (lambda (f) (%gg-frame-map-columns f (%gg-family-columns f family)
                                                                          (lambda (v) (if (and (realp v) (%gg-trans-ok tr v)) (float (funcall fw v)) nil))))
                                       frames))))
            (setf (gethash a scales-by) s)))
        ;; 4. non-position scales, trained on the aesthetics of all layers
        (dolist (a '("colour" "fill" "size" "shape"))
          (let ((vals nil))
            (dolist (f frames) (when (%gg-has f a) (setq vals (append vals (coerce (df-col f a) 'list)))))
            (when vals
              (let* ((user (%gg-find-scale plot a)) (s (if user (%gg-copy-scale user) (%gg-new-scale a nil))))
                (setf (gscale-levels s) nil (gscale-dmin s) nil (gscale-dmax s) nil (gscale-aes s) a)
                (when (and (null (gscale-kind s)) (string= a "shape")) (setf (gscale-kind s) :discrete))
                (gg-scale-train s vals)
                (setq nonpos (append nonpos (list (cons a s))))))))
        ;; 5. group, statistics, positions
        (setq frames (mapcar (lambda (f) (if (> (df-nrow f) 0) (%gg-add-group f nonpos) f)) frames))
        (let ((*gg-free-x* (and facet (member (ggfacet-scales facet) '(:free :free-x)) t)))
          (setq frames (loop for f in frames for l in layers
                             collect (if (> (df-nrow f) 0) (%gg-apply-position (%gg-apply-stat f l) l) f))))
        ;; 6. continuous position scales on the final data (per panel when free), discrete ones are shared
        (let ((xscales (make-array np)) (yscales (make-array np))
              (fx (and facet (member (ggfacet-scales facet) '(:free :free-x)))) (fy (and facet (member (ggfacet-scales facet) '(:free :free-y)))))
          (flet ((train (a free vec)
                   (let ((base (gethash a scales-by)) (family (if (string= a "x") *gg-x-family* *gg-y-family*)))
                     (dotimes (p np)
                       (setf (aref vec p) (if (and free (eq (gscale-kind base) :continuous)) (let ((c (%gg-copy-scale base))) (setf (gscale-dmin c) nil (gscale-dmax c) nil) c) base)))
                     (when (eq (gscale-kind base) :continuous)
                       (dolist (f frames)
                         (dolist (nm (%gg-family-columns f family))
                           (dotimes (i (df-nrow f))
                             (let ((v (aref (df-col f nm) i)) (pnl (if (%gg-has f "PANEL") (aref (df-col f "PANEL") i) 0)))
                               (when (and pnl (%gg-finite-p v)) (%gg-train-range (aref vec (if free pnl 0)) (list v)))))))
                       (when (and (string= a "y") (not free))
                         (dolist (f frames) (when (%gg-has f "outliers")
                                              (dotimes (i (df-nrow f)) (%gg-train-range base (aref (df-col f "outliers") i))))))
                       (when (and (string= a "y") free)
                         (dolist (f frames) (when (%gg-has f "outliers")
                                              (dotimes (i (df-nrow f)) (%gg-train-range (aref vec (aref (df-col f "PANEL") i)) (aref (df-col f "outliers") i))))))
                       ;; geoms that draw from 0 (bars) or between limits make the scale include them
                       (loop for f in frames for l in layers
                             do (when (and (member (gglayer-geom l) '(:col :area)) (string= a "y"))
                                  (dotimes (p np) (%gg-train-range (aref vec (if free p 0)) (list 0.0)))))))))
            (train "x" fx xscales) (train "y" fy yscales))
          (%make-gbuilt :plot plot :layers layers :frames frames :panels panels :xscales xscales :yscales yscales :scales nonpos
                        :theme (gg-theme-settings (ggplot-theme plot)) :facet facet :labs (ggplot-labs plot)))))))
