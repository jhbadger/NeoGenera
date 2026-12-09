# Data Frames, Plotting, and Data Analysis

This manual covers working with tabular data in NeoGenera: **data frames** (reading CSV, TSV and Excel files, SQL queries, reshaping and
per-group functions), **plotting** (text plots, pixel graphs and a ggplot2-style grammar of graphics, with PNG and SVG output),
**multivariate analysis** (distances, ordination and clustering) and a **walkthrough** that takes a small analysis from the first look at
the data to a saved result. Everything is in the one `COMMON-LISP` package, so the functions are available at the Listener without any import,
and `(doc 'name)` shows the docstring of any of them.

The numerical library underneath, which this manual uses but does not describe, is in the
[Mathematics and Statistics](topic:math-manual) manual: numbers, random numbers, matrices and linear algebra, descriptive statistics and
distributions, hypothesis tests, models, optimization, symbolic mathematics and XLISP-STAT compatibility. The two manuals are meant to be read
together: the walkthrough here calls `t-test`, `lm`, `cor-test` and `permanova`, and each of those is documented there.

## Data frames

A data frame ([make-dframe](fn:make-dframe)) holds named columns. [read-csv](fn:read-csv) and [read-tsv](fn:read-tsv) infer integer, float and string columns and treat empty cells and `NA` as missing.
[df-filter](fn:df-filter), [df-select](fn:df-select), [df-sort](fn:df-sort), [df-add-column](fn:df-add-column), [df-group-by](fn:df-group-by), [df-summarize](fn:df-summarize), [df-join](fn:df-join), [define-df-subset](fn:define-df-subset) and [write-csv](fn:write-csv) cover everyday work.
[table](fn:table) counts how often each value of a column occurs, returning a data frame of values and counts (`(table iris "Species")`),
and [df-typical](fn:df-typical) finds the most typical case, the row nearest the median of every numeric column.
`(inspect df)`, or a click on a printed data frame, opens the **Data Frame Inspector**, a scrollable spreadsheet view with
sorting and column summaries ([inspect-dframe](fn:inspect-dframe)).

```
(let ((d (read-csv "trial.csv")))
  (lm (df-col d "response") (df-col d "dose")))
```

**Excel workbooks.** [read-xlsx](fn:read-xlsx) reads a table from an `.xlsx` file into a data frame, with no outside help (the ZIP
container, the compression and the XML are all handled in Lisp). It reads the first sheet unless you say otherwise, and
[xlsx-sheet-names](fn:xlsx-sheet-names) lists the sheets. Keywords pick out one table when a sheet holds several: `:sheet` is a number
(1 is the first sheet) or a name; `:start-row` and `:end-row` are the row numbers Excel shows, both included; `:start-column` and
`:end-column` are numbers or letters. By default the first row read gives the column names (`:header nil` names them `V1`, `V2`, ...),
rows without values are skipped, and the columns are those that hold data.

```
(read-xlsx "survey.xlsx")                                   ; the first sheet, all of it
(read-xlsx "survey.xlsx" :sheet 2 :start-row 5 :end-row 40) ; rows 5-40 of the second sheet; row 5 has the names
(read-xlsx "survey.xlsx" :sheet "Counts" :start-row 3
                         :start-column "B" :end-column "F") ; a table that does not start in column A
```

Numbers become integers or floats (a column with a float in it is all floats, as with `read-csv`), text stays text, and empty cells and
errors such as `#N/A` become `NIL`. Booleans arrive as `"TRUE"` and `"FALSE"`; formulas give their last calculated value; dates are
Excel's day numbers. Old `.xls` files are not supported: save them as `.xlsx`.

**Built-in datasets.** Four classic datasets are part of the world, for learning, examples and tests: `iris` (Fisher's and
Anderson's iris measurements), `mtcars` (the 1974 Motor Trend road tests), `airquality` (New York, 1973, with missing values)
and `toothgrowth` (vitamin C and guinea-pig teeth). [load-dataset](fn:load-dataset) returns a fresh data frame,
[list-datasets](fn:list-datasets) names them, [show-datasets](fn:show-datasets) (or `:Show Datasets`) lists them with their sizes, and
[describe-dataset](fn:describe-dataset) (or `:Describe Dataset iris`) explains the columns and gives the source. The values are those
of R's `datasets` package. The walkthrough below uses all four.

**SQL queries.** [sqldf](fn:sqldf) runs a SQL query on data frames and returns a new data frame, as R's `sqldf` package does. A table
named in `FROM` is a variable that holds a data frame (in any case, and `my_data` finds `my-data`), or else a built-in dataset, so with
`iris` in memory, or not:

```
(sqldf "SELECT * FROM iris WHERE Species = 'virginica' AND Petal.Length < 5")
; 6 rows: the virginica flowers with short petals

(sqldf "SELECT Species, COUNT(*) AS n, ROUND(AVG(Petal.Length), 2) AS mean_petal
        FROM iris GROUP BY Species ORDER BY mean_petal DESC")
;    Species  n mean_petal
;  virginica 50       5.55
; versicolor 50       4.26
;     setosa 50       1.46

(sqldf "SELECT model, mpg FROM mtcars WHERE mpg > (SELECT AVG(mpg) FROM mtcars) ORDER BY mpg DESC LIMIT 3")
(sqldf "SELECT m.model, s.avg_mpg FROM mtcars m
        JOIN (SELECT cyl, AVG(mpg) AS avg_mpg FROM mtcars GROUP BY cyl) s ON m.cyl = s.cyl
        WHERE m.mpg > s.avg_mpg + 5")
(sqldf "SELECT * FROM t WHERE x > 1" :tables (list (cons "t" some-frame)))   ; tables by name, whatever the variables
```

The dialect is SQLite's, which is what R's `sqldf` uses: `SELECT [DISTINCT]` with expressions, aliases and `*`; joins (`JOIN`, `INNER`,
`LEFT`, `CROSS`, comma, with `ON` or `USING`) and subqueries in `FROM`; `WHERE` with `AND OR NOT IN BETWEEN LIKE IS NULL EXISTS` and
`CASE`; `GROUP BY` and `HAVING` with `COUNT SUM TOTAL AVG MIN MAX GROUP_CONCAT MEDIAN STDDEV VARIANCE` (and `COUNT(DISTINCT x)`);
`ORDER BY` a name, an alias, a position or an expression, with `DESC` and `NULLS FIRST/LAST`; `LIMIT` and `OFFSET`; `UNION [ALL]`,
`INTERSECT`, `EXCEPT`; `WITH`; `CAST`; and scalar functions such as `ROUND ABS SQRT LN POWER UPPER LOWER SUBSTR TRIM REPLACE COALESCE
IFNULL NULLIF IIF TYPEOF`. Names are not case sensitive. A name with dots, like `Petal.Length`, is an ordinary column name; a name with
spaces or other awkward characters is quoted as `"Name"`, `` `Name` `` or `[Name]`. Missing values are SQL's `NULL`, so a comparison with
one is neither true nor false and `WHERE` drops the row; `IS NULL` finds them, `COUNT(x)` skips them and `COUNT(*)` does not. As in
SQLite, `7 / 2` is `3` (write `7 / 2.0` for `3.5`), text compares by its characters, `LIKE` ignores case, and a column that is neither
grouped nor aggregated takes its value from the group's first row. A mistake is an error that says what and where:
`syntax error near "FROM iris": unexpected FROM`. Subqueries cannot refer to columns of the query around them, and `RIGHT` and `FULL`
joins and statements that change data (`INSERT`, `UPDATE`) are not there; use [df-add-column](fn:df-add-column) and the other `df-`
functions for those. Equality joins run in time proportional to the table sizes; a comma join or `CROSS JOIN` builds every pair of rows
before `WHERE` looks at them, so give a large join an `ON`.

### Reshaping, binding and per-group functions

A table of results is often built by doing the same thing to every group of a long table. [df-pivot-longer](fn:df-pivot-longer) stacks
columns (`(df-pivot-longer d '("W1" "W3") :names-to "time" :values-to "npx")` turns one column per time point into a time column and a value
column) and [df-pivot-wider](fn:df-pivot-wider) does the reverse (`:names-from`, `:values-from`, and `:id-cols` for the columns that identify a
row; a missing combination is `NIL`, and two rows with the same id and name are an error). [df-group-modify](fn:df-group-modify) calls a
function on every group of rows that agree in some columns and binds the results: the function receives the group as a data frame and its key,
and returns a data frame, an association list `((name . value) ...)` for one row, or `NIL` to leave the group out. [df-group-transform](fn:df-group-transform)
replaces a column group by group, for instance centring each batch on its median. [df-bind-rows](fn:df-bind-rows) puts frames one under the
other (columns are matched by name, a missing one is `NIL`), [df-from-rows](fn:df-from-rows) makes a frame from a list of rows,
[df->markdown](fn:df->markdown) writes a frame as a Markdown table for a report and [format-number](fn:format-number) writes one number the way reports do (see the notebook manual), [df-set-column](fn:df-set-column) replaces or adds a column, [df-rename](fn:df-rename), [df-drop](fn:df-drop) and [df-distinct](fn:df-distinct) do what
their names say, and [coalesce](fn:coalesce) is the first value that is not missing. [df-join](fn:df-join) takes a list of columns as its key.

The rank tests and corrections take missing values the way R does. [mann-whitney](fn:mann-whitney), [wilcoxon-signed-rank](fn:wilcoxon-signed-rank) and
[cor-test](fn:cor-test) take `:ignore-nil t` (for paired data, pairs with a missing value are dropped) and give R's numbers: the Wilcoxon
tests use the exact distribution for fewer than 50 values without ties (and, for the signed rank test, without zero differences) and the normal
approximation with continuity and tie corrections otherwise; `cor-test :method :spearman` is R's `exact = FALSE` (a t distribution, ties
ranked by their average). A correlation that cannot be computed, because a variable is constant or there are fewer than three pairs, is a result
whose estimate and p-value are `NIL`, as R's `NA`, and [p-adjust](fn:p-adjust) leaves such `NIL`s out of the count and returns them as `NIL`, as R's
`p.adjust` does. This is what makes a screen of many markers possible with one expression:

```
(setq mtcars (load-dataset "mtcars"))
(defparameter long
  (df-pivot-longer mtcars '("mpg" "disp" "hp" "drat" "wt" "qsec") :names-to "variable" :values-to "value"))
(defparameter screen
  (df-group-modify long '("variable")
    (lambda (g key)
      (let* ((v (coerce (df-col g "value") 'list)) (am (coerce (df-col g "am") 'list))
             (auto (loop for x in v for m in am when (= m 0) collect x))
             (manual (loop for x in v for m in am when (= m 1) collect x)))
        (list (cons "log2fc" (/ (log (/ (mean manual) (mean auto))) (log 2.0)))
              (cons "p" (htest-p-value (mann-whitney manual auto))))))))
(setq screen (df-set-column screen "FDR" (p-adjust (coerce (df-col screen "p") 'list) :bh)))
screen                                       ; one row per variable; wt: p = 4.347e-05, as R's wilcox.test
```

## Distances, ordination and clustering

[distance-matrix](fn:distance-matrix) gives the square matrix of distances between the rows of a data frame (its numeric columns, or
`:columns`) or of a matrix: `:method` is `:euclidean` (the default), `:manhattan`, `:maximum`, `:canberra`, `:bray-curtis` (for counts
and abundances), `:jaccard` (presence and absence), `:correlation` (one minus the correlation), or a function of two vectors. Rows
with a missing value are left out, and the second value lists those kept. Given DNA sequences it computes their evolutionary
distances instead (see the biology manual). [permanova](fn:permanova) takes the result with `:distances t`.

[pcoa](fn:pcoa) is principal coordinate analysis (classical multidimensional scaling): it lays the observations out on axes so that
their distances on the page come as close as they can to the distances between them, which makes it the picture that goes with a
PERMANOVA on any distance. With Euclidean distances it is PCA without scaling; with others, such as Bray-Curtis, some eigenvalues are
negative, and the summary says how much. [plot-pcoa](fn:plot-pcoa) and [graph-pcoa](fn:graph-pcoa) draw it as the PCA plots do, and
their PERMANOVA uses the same distances.

[hclust](fn:hclust) clusters hierarchically: each observation starts as a cluster of its own and the two nearest clusters are joined
until one is left. `:linkage` is `:single`, `:complete`, `:average` (UPGMA, the default) or `:ward` (R's `ward.D2`). [cut-tree](fn:cut-tree)
cuts the tree into `:k` groups or at a `:height`; [plot-dendrogram](fn:plot-dendrogram) and [graph-dendrogram](fn:graph-dendrogram) draw it,
with `:k` colouring the groups and marking the cut. All three take a matrix of distances with `:distances t`, and `hclust` and `pcoa`
also take the data and a `:method` directly.

```
(defparameter tree (hclust iris :linkage :ward :labels "Species"))
(table (cut-tree tree :k 3))
(graph-dendrogram tree :k 3 :title "Iris, Ward linkage")
(pcoa iris :method :bray-curtis)
(graph-pcoa iris :method :bray-curtis :color-by "Species")
(permanova (distance-matrix iris :method :bray-curtis) (df-col iris "Species") :distances t)
```

## Plots

Text plots use Unicode braille and block characters: [plot-scatter](fn:plot-scatter), [plot-line](fn:plot-line), [plot-function](fn:plot-function), [plot-histogram](fn:plot-histogram), [plot-bars](fn:plot-bars),
[plot-boxplot](fn:plot-boxplot), [plot-pca](fn:plot-pca), [plot-pcoa](fn:plot-pcoa), [plot-dendrogram](fn:plot-dendrogram) and [plot-heatmap](fn:plot-heatmap) return strings; [show-plot](fn:show-plot) puts one in a window and `:histogram expr` plots a histogram from the Listener.
[svg-scatter](fn:svg-scatter), [svg-line](fn:svg-line), [svg-histogram](fn:svg-histogram) and [svg-heatmap](fn:svg-heatmap) produce SVG documents that [write-svg](fn:write-svg) saves.

**Graphs in pixels.** [graph-scatter](fn:graph-scatter), [graph-line](fn:graph-line), [graph-function](fn:graph-function),
[graph-histogram](fn:graph-histogram), [graph-boxplot](fn:graph-boxplot), [graph-pca](fn:graph-pca), [graph-pcoa](fn:graph-pcoa),
[graph-dendrogram](fn:graph-dendrogram) and [graph-heatmap](fn:graph-heatmap) draw the same kinds of plot as real images (anti-aliased
lines and points, filled bars, colour scales) and return a graph. In the window system on a terminal that shows images (kitty or
Ghostty) a graph returned to the Listener, or given to [show-plot](fn:show-plot), appears as one picture: the title, the numbers
of the axes and their labels are drawn into its margins, so it stays whole when it is saved in a notebook or exported to HTML or PDF.
Anywhere else it prints as the matching text plot, so code that makes graphs works on every terminal.
`(graph-function #'sin 0 10 :title "sine")` is a quick try. `graph-image` is the whole picture, margins included, an image you can
also draw on; `graph-pcols` and `graph-prows` are the size of the plot inside it in cells, `graph-cols` and `graph-rows` that of the picture.

**3-D graphs.** [graph-function3d](fn:graph-function3d) draws a surface `z = f(x, y)`, [graph-surface](fn:graph-surface) one from a matrix (or list of rows) of heights, [graph-scatter3d](fn:graph-scatter3d)
points, [graph-line3d](fn:graph-line3d) a curve in space, and [graph-pca3d](fn:graph-pca3d) the scores of three principal components, coloured by group with the PERMANOVA p-value as
[graph-pca](fn:graph-pca) does. They return graphs like the others (a picture on a terminal that shows images, a braille projection elsewhere, `write-png-file` of `(graph-image g)` to save one), but each is a
single fixed view when it is printed; click the picture (or call [view-graph](fn:view-graph)) to open it in a Graph window and turn it with the arrow keys or the mouse. The default camera looks from the front right and a little above, with z up (`*graph3d-default-view*`, azimuth -40 and elevation 25 degrees). To see the data from
elsewhere, give `:rotate-x`, `:rotate-y` and `:rotate-z`: degrees by which the data are turned about the x, y and z axes of the plot before that camera looks at them (counter-clockwise looking from the positive
end of the axis towards the origin, applied in the order x, y, z; negative and fractional angles are fine). `:rotate-z 90` shows the plot as if you had walked a quarter of the way round it; `:rotate-x -60`
tips the near edge up for a view from higher above. The scene is a box with a panel and grid on each of the three faces behind the data, which follow the rotation, round tick values along one edge per axis
and axis names; `:aspect '(1 1 0.8)` sets the relative lengths of the box's sides, `:xlabel`, `:ylabel` and `:zlabel` name the axes, and `:width` and `:height` are in terminal cells.

Surfaces are painted from the far quads to the near ones and shaded by how squarely each faces the camera; they are coloured by height with a colour bar (`:color` gives one colour, `:mesh nil` hides the
mesh lines, `:grid` is the number of samples per side of a function). Points are drawn far to near, nearer ones larger and stronger; `:color-by` takes one value per point and colours each group with a
legend (or `:z` to colour by height), and `:stems t` drops a line from every point to the floor of the box to help the eye find its place.

```
(graph-function3d (lambda (x y) (* (sin x) (cos y))) -3 3 -3 3 :title "sin x cos y")
(graph-function3d #'f -2 2 -2 2 :rotate-z 90 :rotate-y 25)            ; the same surface from another side
(graph-surface heights :x xs :y ys :zlabel "elevation (m)")
(graph-scatter3d x y z :color-by species :stems t)
(graph-pca3d iris :color-by "Species" :rotate-z -60 :rotate-x -15)    ; PC1, PC2, PC3; :x 2 :y 3 :z 4 for others
```

**Turning a 3-D graph.** A left click on a graph, in the Listener or in a notebook, opens it in a Graph window (any graph opens there,
as a larger picture; `(view-graph g)` does the same from code). A 3-D graph remembers how to draw its scene again, so the window turns it
live: the left and right arrows turn it about the z axis and the up and down arrows about the x axis, `x`, `y` and `z` turn it about
that axis (the shifted letter the other way), dragging across the picture turns it with the mouse (sideways about z, up and down
about x), `+` and `-` change the step (10 degrees to begin with, from 5 to 45), `r` goes back to the rotation the graph came with and
`q` closes the window. The bottom line names the rotation shown as the keywords that draw it again, `:rotate-x 20 :rotate-y 0 :rotate-z -50`.
[rotate-graph](fn:rotate-graph) does it from code: `(rotate-graph g 20 0 -50)` is the graph `g` drawn with that rotation, and
[graph-rotation](fn:graph-rotation) and [graph-rotatable-p](fn:graph-rotatable-p) ask what a graph has. F9 then `V` selects the viewer.

**Several curves.** [graph-curves](fn:graph-curves) draws any number of curves on shared axes: `(graph-curves (list (cons xs ys1) (cons xs ys2)) :names '("a" "b") :yrange '(-1 1) :title "Waves")`.
Each curve is a pair of sequences, drawn in the colours of `*graph-colors*` in turn; `:joined nil` draws points; `:xrange` and `:yrange` fix what the axes cover; `:names` adds a legend.
A value that is not a finite real number (`nil`, infinity, a complex number), or that lies outside the range, is a gap: the line is broken there, as `Plot` of the Wolfram reader does
(`topic:wolfram-manual` has `Plot`, `ListPlot`, `Plot3D` and the rest).

## Grammar of graphics

[ggplot](fn:ggplot) builds a plot the way R's ggplot2 does: from data, **mappings** that say which column drives which aesthetic ([aes](fn:aes)),
**layers** that draw it, **scales**, **facets** and a **theme**, added in any order. Nothing is drawn until the plot is shown, so a plot is a
value you can keep, extend with [gg+](fn:gg+) and draw several ways. Returned to the Listener, or put in a notebook cell, a plot appears as an
image (in kitty and Ghostty as a real picture, elsewhere in half blocks); [ggsave](fn:ggsave) writes it to a PNG or, if the name ends in
`.svg`, to an SVG drawing with real text, and [gg-render](fn:gg-render) gives the picture as a graph (the size is `:width` and `:height` in pixels, default 640 x 420; shown on screen with no size given, the plot is enlarged to about 76 terminal cells wide so it matches the `graph-*` plots, and `:scale` multiplies the size).

```
(setq iris (load-dataset "iris"))
(ggplot iris (aes :x "Sepal.Length" :y "Petal.Length" :colour "Species")
        (geom-point)
        (geom-smooth :method :lm)
        (labs :title "Iris" :x "sepal length"))
```

**Mappings.** An aesthetic is `:x :y :colour :fill :size :shape :alpha :group :label :linetype`, or one of the position helpers `:ymin :ymax :xmin
:xmax :xend :yend :xintercept :yintercept`. Its value is the name of a column, a function of a row accessor to compute a value
(`(lambda (r) (- (log (funcall r "p"))))`), a sequence with a value per row, or `(:value v)`. Mappings given to `ggplot` are inherited by
every layer, a layer can add its own, and a constant parameter such as `(geom-point :colour "red")` overrides a mapped aesthetic of that name.

**Layers.** [geom-point](fn:geom-point), [geom-jitter](fn:geom-jitter), [geom-line](fn:geom-line), [geom-path](fn:geom-path), [geom-col](fn:geom-col),
[geom-bar](fn:geom-bar) (counts), [geom-histogram](fn:geom-histogram), [geom-density](fn:geom-density), [geom-boxplot](fn:geom-boxplot), [geom-errorbar](fn:geom-errorbar),
[geom-smooth](fn:geom-smooth) (a least squares line with its confidence band), [geom-hline](fn:geom-hline), [geom-vline](fn:geom-vline), [geom-abline](fn:geom-abline),
[geom-text](fn:geom-text), [geom-text-repel](fn:geom-text-repel) (labels kept apart from each other and from the points), [geom-segment](fn:geom-segment),
[geom-tile](fn:geom-tile), [geom-ribbon](fn:geom-ribbon) and [geom-area](fn:geom-area). A layer is a geom, a *statistic* that first transforms the data (counting, binning,
fitting, summarising; `:stat` names it) and a *position* (`:identity`, `:stack`, `:dodge`, `:jitter`; `:position` names it). [stat-summary](fn:stat-summary) computes the mean
of y at each x with its standard error, standard deviation or t interval, and draws it as bars, an error bar, a point or a point range;
the usual bar plot with error bars and the individual points is three layers: `(stat-summary :geom :col)`, `(stat-summary :geom :errorbar)` and
`(geom-jitter)`. A layer can have its own `:data`, a data frame or a function of the plot's data, which is how a few points get labels.

**Scales.** The default scales make an x or y axis continuous for numbers and discrete for text (levels in alphabetical order; give the
order with `:limits`), and colours from a ten colour palette. Replace them with [scale-x-continuous](fn:scale-x-continuous), [scale-y-continuous](fn:scale-y-continuous),
[scale-x-discrete](fn:scale-x-discrete), [scale-y-discrete](fn:scale-y-discrete), [scale-x-log10](fn:scale-x-log10), [scale-y-log10](fn:scale-y-log10), [scale-x-reverse](fn:scale-x-reverse) and [scale-y-reverse](fn:scale-y-reverse) (keys `:name :limits :trans :breaks :labels :expand`),
[xlim](fn:xlim) and [ylim](fn:ylim); for colour and fill by [scale-colour-manual](fn:scale-colour-manual) (`:values` a list of colours or an alist `(("MPR" . "#B2182B") ...)`), [scale-colour-discrete](fn:scale-colour-discrete),
[scale-colour-gradient](fn:scale-colour-gradient), [scale-colour-gradient2](fn:scale-colour-gradient2) (diverging, around `:midpoint`) and [scale-colour-viridis](fn:scale-colour-viridis), each also as `scale-color-...`
and `scale-fill-...`; for size and shape by [scale-size](fn:scale-size), [scale-size-manual](fn:scale-size-manual) and [scale-shape-manual](fn:scale-shape-manual). Colours are `"#RRGGBB"`, `"#RGB"`, names such as `"steelblue"`
and `"grey80"`, or what `rgb` makes ([gg-color](fn:gg-color)). A discrete variable that is a number (a dose) is made discrete by giving its scale: `(scale-colour-discrete)`.

**Facets and labels.** [facet-wrap](fn:facet-wrap) splits the plot into panels by the values of one or more columns (`:nrow`, `:ncol`, `:scales :free`, `:free-x` or `:free-y`, and a `:labeller` function) and [facet-grid](fn:facet-grid) lays
the panels out with a column for rows and another for columns. With free x scales (`:free` or `:free-x`) histograms and densities are computed over each panel's own range,
as in ggplot2, so every panel gets its full set of bins; with fixed scales the bins are the same in every panel. [labs](fn:labs) sets `:title :subtitle :caption :x :y` and the legend titles (`(labs :colour nil)` removes one; long titles and panel labels are wrapped to fit); [guides](fn:guides) switches a legend off (`(guides :size :none)`); [gg-size](fn:gg-size), added to a plot like any other component, sets the size in pixels it is drawn at (`(gg+ p (gg-size 760 480))`; called on its own it does nothing), and
[gg-default-size](fn:gg-default-size) sets it for every later plot that has no size of its own, as R's `fig.width`/`fig.height` do for the chunks that follow (`(gg-default-size 760 480)`;
with no arguments back to 640 x 420; a notebook run from the top starts from the default and leaves it as it was);
[theme-minimal](fn:theme-minimal) (the default), [theme-gray](fn:theme-gray), [theme-bw](fn:theme-bw), [theme-classic](fn:theme-classic) and [theme-dark](fn:theme-dark) set the look and [theme](fn:theme) adjusts it
(`:legend-position :bottom`, `:base-size 9`).

**Volcano plots.** [gg-volcano](fn:gg-volcano) draws the standard picture of a screen that tests many features, one row each: effect size
against -log10 p. `(gg-volcano results :effect "log2fc" :p "p" :label "marker")` colours a point red or blue by the sign of its effect when p is
under `:p-cut` (0.05; a dashed line marks it), makes it large when its false discovery rate is under `:fdr-cut` (0.10; a dotted line marks the
largest p that still passes), and labels the most significant features without overlap. The FDR is Benjamini-Hochberg over the p column unless
`:fdr` names a column; `:up` and `:down` name the two directions in the legend, `:n-labels` how many are labelled, `:title` and `:x-label` the titles.
It returns an ordinary plot, so `gg+` can add to it and `ggsave` can write it. Together with `df-group-modify`, one test per marker and the plot
are a few lines: see "Reshaping, binding and per-group functions".

The same plot, laid out once, is drawn on two backends, so the PNG and the SVG agree: [gg-draw](fn:gg-draw) returns the display list
(rectangles, lines, circles, polygons and text), which [gg-raster](fn:gg-raster) turns into an image and [gg-svg](fn:gg-svg) into SVG text. The plotting code lives in the package `GG`; the functions above are exported from it and are also visible everywhere without a prefix, while its internals are reached
as `gg::name`.

Text in the PNG is drawn from the outlines of Liberation Sans (regular and bold; Latin-1, Greek and common symbols), anti-aliased and proportionally spaced. Liberation Sans has the metrics of Helvetica and Arial, which the SVG asks for, so labels
take the same room in both forms and the layout agrees. Text can be turned (`gc-text ... :angle 90`); the y axis title reads upwards, left of the axis, as in R. The glyph data is generated
by `tools/gen-gg-font.py` into `lisp/math/75-gg-font.lisp` (Liberation Fonts are under the SIL Open Font License 1.1).

Not done: `coord_flip`, loess smoothing, violins, and mapped transparency (a constant `:alpha` is mixed
with the background).

```
(setq screen (df-set-column screen "mlog10p" (lambda (r) (- (/ (log (funcall r "p")) (log 10.0))))))
(setq screen (df-set-column screen "significant" (lambda (r) (if (< (funcall r "FDR") 0.05) "FDR < 0.05" "not significant"))))
(ggplot screen (aes :x "log2fc" :y "mlog10p" :colour "significant" :label "variable")
        (geom-vline :xintercept 0 :colour "grey70")
        (geom-point :size 3)
        (geom-text-repel :size 3)
        (scale-colour-manual :values '(("FDR < 0.05" . "#B2182B") ("not significant" . "grey55")) :name nil)
        (labs :title "mtcars: manual vs automatic" :x "log2 fold-change (manual / automatic)" :y "-log10 p")
        (theme :legend-position :bottom))
```

## Walkthrough: data analysis in Lisp

This section works through a small analysis from start to finish, using the built-in datasets. Each code block can be
pasted into the Listener as it stands: what NeoGenera prints is shown in comments (lines starting with `;`), and the
blocks build on each other, so paste them in order. Nothing here is special syntax: a data frame
column is an ordinary vector, a row is seen through an ordinary function, and every step is a function call whose
result you can keep in a variable, pass to another function or take apart. When the library lacks something, you
write it — the last part of the walkthrough builds a correlation table, a principal component analysis and k-means
clustering in a few lines each. The numbers agree with R on the same data.

### Loading and looking

```
(show-datasets)
;   iris          150 x  5  Edgar Anderson's iris data (Fisher 1936)
;   mtcars         32 x 12  Motor Trend car road tests (1974)
;   airquality    153 x  6  New York air quality measurements (1973)
;   toothgrowth    60 x  3  Vitamin C and tooth growth in guinea pigs

(setq iris (load-dataset "iris"))
(df-names iris)       ; => ("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width" "Species")
(df-nrow iris)        ; => 150
(df-head iris 3)
; #<DFRAME 3 rows x 5 columns>
; Sepal.Length Sepal.Width Petal.Length Petal.Width Species
;      5.10000     3.50000      1.40000     0.20000  setosa
;      4.90000     3.00000      1.40000     0.20000  setosa
;      4.70000     3.20000      1.30000     0.20000  setosa
```

`(describe-dataset "iris")` tells what each column measures. Printing a data frame shows its first ten rows; [df-head](fn:df-head)
takes a different number, and [df-string](fn:df-string) renders it as text. To look through all of it, click the printed
frame or give `(inspect iris)`: the Data Frame Inspector shows it as a spreadsheet you can scroll in both directions,
sort by any column (`s`, or click a column name), and read a summary of the current column in its status line (see
[Developer Tools](topic:tools-manual)). Columns are vectors and rows count from zero:

```
(df-col iris "Petal.Length")              ; a vector of 150 floats
(aref (df-col iris "Petal.Length") 0)     ; => 1.4
(df-ref iris 120 "Species")               ; => "virginica"
(df-row iris 120)                         ; => (6.9 3.2 5.7 2.3 "virginica")
```

### One variable at a time

[describe-data](fn:describe-data) summarises a column; the individual statistics ([mean](fn:mean), [median](fn:median), [std-dev](fn:std-dev),
[quantile](fn:quantile) ...) are there when you want one number. A histogram shows the shape:

```
(describe-data (df-col iris "Sepal.Length"))
; => (:N 150 :MEAN 5.843333333333335 :SD 0.8280661279778629 :MIN 4.3 :Q1 5.1 :MEDIAN 5.8 :Q3 6.4 :MAX 7.9)

(plot-histogram (df-col iris "Petal.Length") :bins 12 :title "Petal length (cm)")
; Petal length (cm)
; [1.00, 1.49) ██████████████████████████████████████████████ 24
; [1.49, 1.98) ██████████████████████████████████████████████████ 26
; [1.98, 2.48)
; [2.48, 2.97)
; [2.97, 3.46) ██████ 3
; [3.46, 3.95) ███████████████ 8
; [3.95, 4.44) ███████████████████████████████████ 18
; [4.44, 4.93) ████████████████████████████████████████████████ 25
; [4.93, 5.43) ███████████████████████████████████ 18
; [5.43, 5.92) █████████████████████████████████ 17
; [5.92, 6.41) █████████████ 7
; [6.41, 6.90) ████████ 4
```

The gap says the flowers fall into two groups by petal length. The species column explains it.

### Summaries by group

[df-summarize](fn:df-summarize) groups the rows by one or more columns and applies functions to a column of each group. Each spec
is `(output-name function column)`, and the function receives the group's values as a list — so any function of a list
will do, including one you write:

```
(df-summarize iris '("Species")
              (list "n" #'length "Petal.Length")
              (list "mean" #'mean "Petal.Length")
              (list "sd" #'std-dev "Petal.Length"))
; #<DFRAME 3 rows x 4 columns>
;    Species  n    mean      sd
;     setosa 50 1.46200 0.17366
; versicolor 50 4.26000 0.46991
;  virginica 50 5.55200 0.55189
```

[df-column-stats](fn:df-column-stats) gives n, mean, sd, minimum, median and maximum of every numeric column at once, and
[df-group-by](fn:df-group-by) returns the groups themselves (each key with its row numbers) for anything more unusual.

### Choosing rows and adding columns

[df-filter](fn:df-filter) keeps the rows for which a predicate is true. The predicate receives a function that maps a column name
to the row's value. Picking rows by the value of one column is so common that [define-df-subset](fn:define-df-subset) writes the
function for you: `(define-df-subset species iris "Species")` defines `species`, which, given a value, returns the rows that have it, given
several the rows that have any of them, and given none lists the values of the column in order of appearance. It is used for the rest
of the walkthrough. ([df-subsetter](fn:df-subsetter) makes such a function without naming it, and [df-levels](fn:df-levels) is the list of values.)
`df-filter` stays for anything less simple.

```
(define-df-subset species iris "Species")

(species)                                                         ; => ("setosa" "versicolor" "virginica")
(df-nrow (species "virginica"))                                   ; => 50
(df-nrow (species "setosa" "virginica"))                          ; => 100
(df-head (df-sort (species "setosa") "Sepal.Width" :descending t) 3)
; Sepal.Length Sepal.Width Petal.Length Petal.Width Species
;      5.70000     4.40000      1.50000     0.40000  setosa
;      5.50000     4.20000      1.40000     0.20000  setosa
;      5.20000     4.10000      1.50000     0.10000  setosa
```

[df-add-column](fn:df-add-column) takes either a sequence of values or a function of the row, and [df-select](fn:df-select) keeps chosen
columns. Data frames are not changed in place — each function returns a new one — so keep the result:

```
(setq iris (df-add-column iris "Petal.Ratio"
             (lambda (row) (/ (funcall row "Petal.Length") (funcall row "Petal.Width")))))
(df-summarize iris '("Species") (list "median ratio" #'median "Petal.Ratio"))
;    Species median ratio
;     setosa      7.00000
; versicolor      3.24038
;  virginica      2.66667
```

### Pictures

`(plot-scatter (df-col iris "Petal.Length") (df-col iris "Petal.Width") :xlabel "length" :ylabel "width")` draws the two petal
measurements against each other in braille dots: setosa is a tight cluster in the corner, and the other two species
overlap along a line. In a window on a terminal that shows images, [graph-scatter](fn:graph-scatter) with the same arguments draws
it in pixels, and [svg-scatter](fn:svg-scatter) with [write-svg](fn:write-svg) makes a file for a paper. Box plots compare groups;
another small function collects one column for each species:

```
(defun by-species (column)
  (mapcar (lambda (s) (df-col (species s) column)) (species)))

(plot-boxplot (by-species "Sepal.Width") :labels (species) :title "Sepal width (cm)")
; Sepal width (cm)
; setosa           |-----------------=====#=====--------------|
; versicolor |----------=====#====--------|
; virginica      |-----------====#====------------|
;            2.00                                          4.40
; ANOVA F(2, 147) = 49.16, p < 0.001
```

Each line runs from the minimum to the maximum (`|`), the `=` box covers the middle half of the data and `#` marks the median. With
two or more groups the last line is the p-value of a test that they differ: [mann-whitney](fn:mann-whitney) for two groups,
[anova-oneway](fn:anova-oneway) for more. `:p-value nil` leaves it out.

In a window on a terminal that shows images, [graph-boxplot](fn:graph-boxplot) draws the same data as upright boxes, side by side,
the usual way round: `(graph-boxplot (by-species "Sepal.Width") :labels (species) :title "Sepal width (cm)" :ylabel "cm")`. Each box
spans the quartiles with a line at the median; the whiskers reach the furthest value within 1.5 times the interquartile range
(`:whisker` changes the 1.5, and `:whisker nil` runs them to the extremes, as the text plot does) and values beyond them are dots.
The p-value of the same test is written at the top right (`:p-value nil` leaves it out, and `graph-test` returns the test result).
Elsewhere it prints as the horizontal text plot above.

### Comparing groups

Tests return objects that print a report and have accessors such as [htest-p-value](fn:htest-p-value). Versicolor and
virginica sepals look alike in the box plot; a Welch t test says how alike:

```
(t-test (df-col (species "versicolor") "Sepal.Width")
        :y (df-col (species "virginica") "Sepal.Width"))

; Welch Two Sample t-test
; data: means
; statistic = -3.20576, df = 97.92683, p-value = 0.00182
; alternative hypothesis: two-sided
; 95 percent confidence interval: -0.33028 -0.07772
; estimate: 2.77000 2.97400
```

For all three species at once there is the one-way analysis of variance, or the Kruskal-Wallis test when you would
rather not assume normal distributions. Both take a list of groups — exactly what `by-species` returns:

```
(anova-oneway (by-species "Sepal.Width"))      ; statistic = 49.16004, df = 2, 147, p-value = 4.492e-17
(kruskal-wallis (by-species "Sepal.Width"))    ; statistic = 63.57115, df = 2, p-value = 1.569e-14
```

Comparing every pair is a loop over the pairs, and [p-adjust](fn:p-adjust) corrects the p-values for the number of comparisons:

```
(let* ((pairs '(("setosa" "versicolor") ("setosa" "virginica") ("versicolor" "virginica")))
       (p (mapcar (lambda (pair)
                    (htest-p-value (t-test (df-col (species (first pair)) "Sepal.Width")
                                           :y (df-col (species (second pair)) "Sepal.Width"))))
                  pairs)))
  (loop for pair in pairs for raw in p for adjusted in (p-adjust p :holm)
        do (format t "~22A p = ~9,2E  Holm-adjusted ~9,2E~%" (format nil "~{~A~^ - ~}" pair) raw adjusted)))
; setosa - versicolor    p =  2.48e-15  Holm-adjusted  7.45e-15
; setosa - virginica     p =   4.57e-9  Holm-adjusted   9.14e-9
; versicolor - virginica p =   1.82e-3  Holm-adjusted   1.82e-3
```

### Correlation and regression

The `mtcars` data relate fuel consumption to the design of 32 cars. Heavier cars use more fuel:

```
(setq cars (load-dataset "mtcars"))
(cor-test (df-col cars "wt") (df-col cars "mpg"))
; statistic = -9.55904, df = 30, p-value = 1.294e-10
; 95 percent confidence interval: -0.93383 -0.74409   estimate: -0.86766

(setq fit (lm (df-col cars "mpg") (df-col cars "wt") :names '("wt")))

; Coefficients:
;                  Estimate     Std. Error   t value   Pr(>|t|)
; (Intercept)      37.28513     1.87763      19.85758  8.242e-19    ***
; wt               -5.34447     0.55910      -9.55904  1.294e-10    ***

; Residual standard error: 3.04588 on 30 degrees of freedom
; Multiple R-squared: 0.75283, Adjusted R-squared: 0.74459
; F-statistic: 91.37533 on 1 and 30 DF, p-value: 1.294e-10
```

Each 1000 lb costs about 5.3 miles per gallon. The fit is a structure: [lm-predict](fn:lm-predict) uses it, [lm-confint](fn:lm-confint)
gives confidence intervals, and accessors such as `lm-fit-residuals` and `lm-fit-fitted` take it apart — plotting one
against the other is the usual check for a pattern the line has missed:

```
(lm-predict fit '((3.0) (4.5)))     ; => (21.251711449173992 13.23500409008998)
(lm-confint fit)                    ; => ((33.45 41.12) (-6.486 -4.203))  (shown rounded)
(plot-scatter (lm-fit-fitted fit) (lm-fit-residuals fit) :title "Residuals against fitted values")
```

More predictors are a list of columns; a 0/1 response calls for logistic regression with [glm](fn:glm):

```
(lm (df-col cars "mpg") (list (df-col cars "wt") (df-col cars "hp")) :names '("wt" "hp"))
; (Intercept) 37.22727   wt -3.87783 (p = 1.120e-6)   hp -0.03177 (p = 0.00145)   R-squared 0.82679

(glm (df-col cars "am") (df-col cars "wt") :family :binomial :names '("wt"))
; (Intercept) 12.04037   wt -4.02397 (p = 0.00509)   residual deviance 19.17608 on 30 df, AIC 23.17608
```

Heavier cars were much less likely to have a manual gearbox (`am` = 1).

### Missing values

The `airquality` data have gaps: 37 of the 153 ozone readings are missing. [read-csv](fn:read-csv) and `load-dataset` make
missing cells `NIL`, and the statistics refuse them unless told what to do:

```
(setq air (load-dataset "airquality"))
(mean (df-col air "Ozone"))
; Error: The data contain missing values (NIL); pass :ignore-nil t to leave them out
```

`:ignore-nil t` leaves them out, as R's `na.rm = TRUE` does:

```
(mean (df-col air "Ozone") :ignore-nil t)                  ; => 42.12931034482759
(describe-data (df-col air "Ozone") :ignore-nil t)
; => (:N 116 :MEAN 42.12931034482759 :SD 32.987884514433944 :MIN 1 :Q1 18.0 :MEDIAN 31.5 :Q3 63.25 :MAX 168 :MISSING 37)
(correlation (df-col air "Ozone") (df-col air "Temp") :ignore-nil t)     ; => 0.6983603421509319
```

`df-summarize` already leaves missing values out of each group:

```
(df-summarize air '("Month") (list "days" #'length "Temp") (list "ozone" #'mean "Ozone") (list "temp" #'mean "Temp"))
; Month days    ozone     temp
;     5   31 23.61538 65.54839
;     6   30 29.44444 79.10000
;     7   31 59.11538 83.90323
;     8   31 59.96154 83.96774
;     9   30 31.44828 76.90000
```

A regression needs complete rows. Keeping only the rows where every variable in the model is present is one `df-filter`:

```
(setq complete (df-filter air (lambda (row) (and (funcall row "Ozone") (funcall row "Solar.R")))))
(df-nrow complete)                                         ; => 111
(lm (df-col complete "Ozone")
    (mapcar (lambda (n) (df-col complete n)) '("Solar.R" "Wind" "Temp"))
    :names '("Solar.R" "Wind" "Temp"))

; Coefficients:
;                  Estimate     Std. Error   t value   Pr(>|t|)
; (Intercept)      -64.34208    23.05472     -2.79084  0.00623      **
; Solar.R          0.05982      0.02319      2.57998   0.01124      *
; Wind             -3.33359     0.65441      -5.09406  1.516e-6     ***
; Temp             1.65209      0.25353      6.51637   2.424e-9     ***

; Residual standard error: 21.18075 on 107 degrees of freedom
; Multiple R-squared: 0.60589, Adjusted R-squared: 0.59484
```

### A designed experiment

In `toothgrowth`, ten guinea pigs received each combination of three doses of vitamin C and two ways of giving it
(`OJ`, orange juice, or `VC`, ascorbic acid). Grouping by two columns gives the table of cell means:

```
(setq tooth (load-dataset "toothgrowth"))
(df-summarize tooth '("supp" "dose") (list "mean" #'mean "len") (list "sd" #'std-dev "len"))
; supp    dose     mean      sd
;   VC 0.50000  7.98000 2.74663
;   VC 1.00000 16.77000 2.51531
;   VC 2.00000 26.14000 4.79773
;   OJ 0.50000 13.23000 4.45971
;   OJ 1.00000 22.70000 3.91095
;   OJ 2.00000 26.06000 2.65506
```

A function with an optional argument picks out the lengths for a supplement, at one dose or all of them:

```
(defun tooth-len (supp &optional dose)
  (df-col (df-filter tooth (lambda (row) (and (string= (funcall row "supp") supp)
                                               (or (null dose) (= (funcall row "dose") dose)))))
          "len"))

(t-test (tooth-len "OJ") :y (tooth-len "VC"))
; statistic = 1.91527, df = 55.30943, p-value = 0.06063

(mapcar (lambda (dose) (list dose (htest-p-value (t-test (tooth-len "OJ" dose) :y (tooth-len "VC" dose)))))
        '(0.5 1.0 2.0))
; => ((0.5 0.006358606764096839) (1.0 0.001038375872299877) (2.0 0.9638515887233726))
```

Taken over all doses the supplements barely differ, but dose by dose orange juice does better at the two low doses and
makes no difference at the highest — the kind of interaction a table of cell means shows at once. A rank test
([mann-whitney](fn:mann-whitney)) gives the same answer at the lowest dose: `(mann-whitney (tooth-len "OJ" 0.5) (tooth-len "VC" 0.5))`
reports p = 0.02319.

### Writing your own analysis

The library is meant to be extended in the Listener. Three examples, each a few lines.

**A correlation table.** [correlation-matrix](fn:correlation-matrix) returns a matrix; a function to print it with names is
a single `format` loop:

```
(defun print-matrix (m names &optional (stream *standard-output*))
  (format stream "~&~8A~{~8@A~}~%" "" names)
  (loop for i from 0 for row-name in names
        do (format stream "~8A~{~8,3F~}~%" row-name
                   (loop for j from 0 below (length names) collect (mref m i j)))))

(let ((names '("mpg" "wt" "hp" "disp" "qsec")))
  (print-matrix (correlation-matrix (mapcar (lambda (n) (df-col cars n)) names)) names))
;              mpg      wt      hp    disp    qsec
; mpg        1.000  -0.868  -0.776  -0.848   0.419
; wt        -0.868   1.000   0.659   0.888  -0.175
; hp        -0.776   0.659   1.000   0.791  -0.708
; disp      -0.848   0.888   0.791   1.000  -0.434
; qsec       0.419  -0.175  -0.708  -0.434   1.000
```

**Principal components.** The principal components of standardised data are the eigenvectors of their correlation
matrix, and the eigenvalues are the variances along them. [eigen-symmetric](fn:eigen-symmetric) returns both, largest first:

```
(defparameter *measurements* '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width"))
(defvar *directions*)

(multiple-value-bind (variances directions)
    (eigen-symmetric (correlation-matrix (mapcar (lambda (n) (df-col iris n)) *measurements*)))
  (setq *directions* directions)
  (let ((total (reduce #'+ variances)))
    (loop for v across variances for k from 1
          do (format t "PC~D  variance ~6,3F  share ~5,1F%~%" k v (* 100 (/ v total))))))
; PC1  variance  2.918  share  73.0%
; PC2  variance  0.914  share  22.9%
; PC3  variance  0.147  share   3.7%
; PC4  variance  0.021  share   0.5%
```

Two components hold 96% of the variation. The score of each flower on component K is its standardised measurements
weighted by that eigenvector:

```
(defun pc-scores (d k)
  (let ((z (mapcar (lambda (n) (standardize (df-col d n))) *measurements*)))
    (apply #'mapcar (lambda (&rest xs) (loop for x in xs for j from 0 sum (* x (mref *directions* j k)))) z)))

(plot-scatter (pc-scores iris 0) (pc-scores iris 1) :title "Iris: first two principal components")
```

The plot shows setosa well apart from the other two species along the first component.

**The same in one call.** [pca](fn:pca) does all of that: it standardises the numeric columns (or the ones you name with `:columns`),
finds the components and returns a structure that prints as a table of the variance each component holds and the loadings of
the variables on it. `(pca-scores p)` is the matrix of scores (a row per flower), `(pca-loadings p)` the loadings (a column per
component), `(pca-eigenvalues p)` the variances and `(pca-explained p)` their shares. Rows with a missing value are left out, and the
sign of each component is the one that makes its largest loading positive (so PC1 of the iris data runs from small flowers to large).
`:scale nil` only centres the columns, for data in common units.

```
(defparameter p (pca iris))
p
; PCA of 150 observations of 4 variables (standardised)
;                   PC1     PC2     PC3     PC4
; Std.dev         1.708   0.956   0.383   0.144
; Proportion      0.730   0.229   0.037   0.005
; Cumulative      0.730   0.958   0.995   1.000
```

[plot-pca](fn:plot-pca) and [graph-pca](fn:graph-pca) draw the scores of two components against each other, the axes saying how much of
the variance each holds. `:color-by` names a categorical column, or is a sequence with a value for every row, and marks the points
of each group: with a character of its own in the text plot, with a colour of its own, and a legend, in the picture. `:x` and `:y`
choose the components (counted from 1), and `:columns` and `:scale` are those of `pca`; the first argument may also be the result of
`pca`, which saves repeating the analysis.

With groups, the plot also shows the p-value of a [permanova](fn:permanova): a permutational multivariate analysis of variance, which asks
whether the groups differ in where their observations lie, using the distances between the observations in the space of *all* the
components, not just the two drawn. It is the line `PERMANOVA F = 191.30, R2 = 0.72, p = 0.001` under the text plot and at the top right
of the picture; R2 is the share of the variation that lies between the groups. The p-value comes from shuffling the group labels
(`:permutations`, 999 by default, so it cannot be below 0.001; `:seed` makes it repeatable) and `:p-value nil` leaves it out.

```
(plot-pca iris :color-by "Species" :title "Iris")
(graph-pca iris :color-by "Species" :title "Iris: first two principal components")
(graph-pca p :x 3 :y 4)                 ; the minor components, from the analysis above
```

**k-means clustering.** Lloyd's algorithm alternates two steps — give each point to its nearest centre, then move each
centre to the mean of its points — and fits in a dozen lines of ordinary Lisp:

```
(defun distance2 (a b) (loop for x across a for y across b sum (square (- x y))))

(defun nearest (point centres)
  (let ((best 0))
    (loop for c in centres for i from 0
          when (< (distance2 point c) (distance2 point (nth best centres))) do (setq best i))
    best))

(defun centroid (points)
  (let ((n (length points)))
    (apply #'map 'vector (lambda (&rest xs) (/ (reduce #'+ xs) n)) points)))

(defun k-means (points k &key (iterations 25) (rng (make-rng 1)))
  "Lloyd's algorithm: returns the cluster number of each point."
  (let ((centres (coerce (sample points k rng) 'list)) (assignment nil))
    (dotimes (i iterations assignment)
      (setq assignment (mapcar (lambda (p) (nearest p centres)) points))
      (setq centres (loop for c from 0 below k
                          collect (centroid (loop for p in points for a in assignment
                                                  when (= a c) collect p)))))))
```

Cluster the flowers by their petals, without telling the algorithm the species, then count how the clusters and the
species line up — a data frame of two columns grouped by both is a cross-tabulation:

```
(setq points (loop for i from 0 below (df-nrow iris)
                   collect (vector (df-ref iris i "Petal.Length") (df-ref iris i "Petal.Width"))))
(setq clusters (k-means points 3))
(df-summarize (make-dframe '("Species" "cluster") (list (df-col iris "Species") clusters))
              '("Species" "cluster") (list "flowers" #'length "cluster"))
;    Species cluster flowers
;     setosa       1      50
; versicolor       0      48
; versicolor       2       2
;  virginica       2      46
;  virginica       0       4
```

Petal size alone recovers the species for 144 of the 150 flowers. The seeded generator ([make-rng](fn:make-rng)) makes the
result the same on every run and every machine.

**Hierarchical clustering.** For comparison, [hclust](fn:hclust) clusters the same two columns without any random start, and
[cut-tree](fn:cut-tree) cuts its tree into three groups:

```
(setq tree (hclust iris :columns '("Petal.Length" "Petal.Width") :linkage :ward :labels "Species"))
; Hierarchical clustering of 150 observations (Ward linkage, Euclidean distances)
; Heights of the last 5 joins: 30.4478, 10.5277, 4.6744, 3.4884, 2.4093
(df-summarize (make-dframe '("Species" "group") (list (df-col iris "Species") (cut-tree tree :k 3)))
              '("Species" "group") (list "flowers" #'length "group"))
;    Species group flowers
;     setosa     1      50
; versicolor     2      45
; versicolor     3       5
;  virginica     3      49
;  virginica     2       1
(graph-dendrogram tree :k 3)
```

The last join is three times as high as the one before it: the flowers fall most clearly into two groups, setosa and the rest.

### Saving results

[write-csv](fn:write-csv) writes any data frame, including a summary, for a spreadsheet or another program; `:separator #\Tab`
writes TSV. [write-svg](fn:write-svg) saves an SVG plot.

```
(write-csv (df-summarize iris '("Species") (list "mean.petal" #'mean "Petal.Length")) "iris-summary.csv")
```

To repeat an analysis later, put the forms in a file and `load` it, or keep the functions you wrote in your init file
(see [The User's Guide](topic:user-guide)). A good next step is to try the same steps on your own data with
`(setq df (read-tsv "my-data.tsv"))`.

See also [The User's Guide](topic:user-guide) and [The Documentation System](topic:documentation-system).
