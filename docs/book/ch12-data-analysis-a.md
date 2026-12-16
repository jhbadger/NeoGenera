# Data Analysis and Statistics

*In this chapter you will learn to do real data analysis in NeoGenera: read tables from CSV, TSV and Excel files; reshape and summarise them as data frames; query them with SQL; describe them, test hypotheses about them and fit linear, logistic and nonlinear models; use the XLISP-STAT compatibility package; and carry one analysis from raw file to conclusions. Plots have their own chapter, the Graphics chapter, so only brief plot calls appear here.*

## The shape of the toolkit

Statistics in NeoGenera is not a separate application. It is a library written in Lisp, living in the one `COMMON-LISP` package, so every function in this chapter is available at the Listener, in a notebook cell, and in your own programs without an import. Three conventions will help you read everything that follows.

1. **A data frame is a value.** A data frame ([make-dframe](fn:make-dframe)) holds named columns. The functions that "change" one return a *new* frame and leave the old one alone, so you keep the result: `(setq d (df-add-column d "x" ...))`.
2. **A missing value is `NIL`.** `read-csv` makes empty cells and `NA` into `NIL`; printing shows `NA`. The descriptive statistics refuse `NIL` unless you say `:ignore-nil t`, the analogue of R's `na.rm = TRUE`.
3. **Tests and fits are objects that print.** A hypothesis test returns an `htest` that prints a report and has accessors ([htest-p-value](fn:htest-p-value), `htest-statistic`, `htest-df`, `htest-estimate`, `htest-conf-int`). A regression returns a structure that prints the familiar coefficient table and can be taken apart. Because they are values, you can put them in variables, pass them to functions, and collect them in loops.

The numbers agree with R on the same data, and that is a design goal: the rank tests reproduce R's exact and approximate p-values, and the regression output has R's layout. The reference manuals are `:doc data-analysis-manual` and `:doc math-manual`; `(doc 'name)` shows the docstring of any function.

> **Tip** Everything in the chapter can be run in a notebook (see the previous chapter). A report that needs a number should say `` `r (format-number p)` `` rather than quoting it, and then it cannot disagree with the analysis.

## Getting data in

### Built-in datasets

Four classic datasets are part of the system, for learning, examples and tests: `iris`, `mtcars`, `airquality` and `toothgrowth`. Their values are those of R's `datasets` package.

```lisp
(show-datasets)
```

```text
  iris          150 x  5  Edgar Anderson's iris data (Fisher 1936)
  mtcars         32 x 12  Motor Trend car road tests (1974)
  airquality    153 x  6  New York air quality measurements (1973)
  toothgrowth    60 x  3  Vitamin C and tooth growth in guinea pigs
```

[load-dataset](fn:load-dataset) returns a fresh data frame, [list-datasets](fn:list-datasets) the names, and [describe-dataset](fn:describe-dataset) (or the Listener command `:Describe Dataset iris`) explains the columns and cites the source:

```lisp
(describe-dataset "toothgrowth")
```

```text
toothgrowth -- Vitamin C and tooth growth in guinea pigs
60 rows x 3 columns

Length of odontoblasts in 60 guinea pigs, each given one of three doses of vitamin C by one of
two delivery methods (10 animals per combination).

  len     odontoblast length
  supp    supplement: VC = ascorbic acid, OJ = orange juice
  dose    dose (mg/day): 0.5, 1 or 2

Source: C. I. Bliss (1952), The Statistics of Bioassay, Academic Press; ...
```

(One long paragraph was wrapped here, and the source line shortened.)

### Delimited text: CSV and TSV

[read-csv](fn:read-csv) and [read-tsv](fn:read-tsv) infer integer, float and string columns and treat empty cells and `NA` as missing. [write-csv](fn:write-csv) goes the other way; `:separator #\Tab` writes TSV. The first sections below build a small data frame by hand and round-trip it, so you can see exactly what the files look like. First, a frame from rows:

```lisp
(defparameter pat
  (df-from-rows '("id" "group" "age" "ldh")
                '((1 "ctrl" 54 212.5) (2 "ctrl" 61 198.0) (3 "ctrl" 47 nil) (4 "trt" 58 305.2))))
(write-csv pat "pat.csv")
(with-open-file (s "pat.csv") (loop for l = (read-line s nil) while l do (write-line l)))
```

```text
id,group,age,ldh
1,ctrl,54,212.5
2,ctrl,61,198.0
3,ctrl,47,NA
4,trt,58,305.2
```

The `NIL` was written as `NA`, so it will read back as missing. Reading is `(read-csv "pat.csv")`; `(read-csv path :header nil)` treats the first row as data (columns are then named `V1`, `V2`, ..., and here the header words `id`, `group`... become the first data row). The cell that was `NA` comes back as `NIL` (`(df-ref (read-csv "pat.csv") 2 "ldh")` is `NIL`).

### Excel workbooks

[read-xlsx](fn:read-xlsx) reads a table from an `.xlsx` file into a data frame, with no outside help (the ZIP container, the compression and the XML are all handled in Lisp). [xlsx-sheet-names](fn:xlsx-sheet-names) lists the sheets. Keywords pick out one table when a sheet holds several:

| Keyword | Meaning |
|---------|---------|
| `:sheet` | a number (1 is the first) or a name; the default is the first sheet |
| `:start-row`, `:end-row` | the row numbers Excel shows, both included |
| `:start-column`, `:end-column` | numbers or letters (`"B"`) |
| `:header` | true by default: the first row read gives the column names; `nil` names them `V1`, `V2`, ... |

I made a small workbook to try these on, `trial.xlsx`, whose first sheet `Patients` has a title line in row 1, a blank row 2, and the table starting in row 3 (with two missing `ldh` values), and whose second sheet `Visits` holds C-reactive protein readings at two visits.

```lisp
(xlsx-sheet-names "trial.xlsx")
```

```text
("Patients" "Visits")
```

If you read the first sheet with no hints, the title row is taken for the header, which is the usual mistake:

```lisp
(read-xlsx "trial.xlsx")
```

```text
Clinic export, 2026    V2  V3        V4 
                 id group age       ldh 
                  1  ctrl  54 212.50000 
                  2  ctrl  61       198 
                  3  ctrl  47        NA 
...
```

The column names are `Clinic export, 2026`, `V2`, `V3`, `V4`, and every column holds text, because a header word is in it. Tell it where the table starts:

```lisp
(defparameter pat (read-xlsx "trial.xlsx" :sheet "Patients" :start-row 3))
(defparameter vis (read-xlsx "trial.xlsx" :sheet 2))
(princ (df-string pat))
```

```text
id group age       ldh 
 1  ctrl  54 212.50000 
 2  ctrl  61 198.00000 
 3  ctrl  47        NA 
 4   trt  58 305.20000 
 5   trt  66 288.90000 
 6   trt  52 317.40000 
 7  ctrl  49 205.10000 
 8   trt  63        NA 
```

Rows and columns can also be cut: `(read-xlsx "trial.xlsx" :sheet "Patients" :start-row 3 :end-row 6 :start-column "B" :end-column "D")` gave the first three patients' `group`, `age` and `ldh`.

Details worth knowing: numbers become integers or floats (a column with a float in it is all floats), text stays text, empty cells and errors such as `#N/A` become `NIL`, booleans arrive as the strings `"TRUE"` and `"FALSE"`, formulas give their last calculated value, and dates are Excel's day numbers. Old `.xls` files are not supported: save them as `.xlsx`.

> **Gotcha** In a notebook, a relative path like `"trial.xlsx"` is looked up beside the notebook, not in the directory you started NeoGenera in. See "Where relative files are found" in the previous chapter.

## Looking at a data frame

Printing a data frame shows its first ten rows; [df-string](fn:df-string) returns the text of a frame (with an optional row limit), and [df-head](fn:df-head) takes the first rows as a new frame. These accessors take it apart:

```lisp
(setq iris (load-dataset "iris"))
(df-names iris)                       ; => ("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width" "Species")
(df-nrow iris)                        ; => 150
(aref (df-col iris "Petal.Length") 0) ; => 1.4
(df-ref iris 120 "Species")           ; => "virginica"
(df-row iris 120)                     ; => (6.9 3.2 5.7 2.3 "virginica")
```

A column is an ordinary vector, rows count from zero, and a row is a list of values. [df-column-stats](fn:df-column-stats) gives n, mean, standard deviation, minimum, median and maximum of every numeric column, and it counts only the non-missing values, so you see missing data at once. For the patients:

```lisp
(princ (df-string (df-column-stats pat)))
```

```text
column n      mean       sd       min    median       max 
    id 8   4.50000  2.44949         1   4.50000         8 
   age 8  56.25000  6.84001        47  56.00000        66 
   ldh 6 254.51667 54.96702 198.00000 250.70000 317.40000 
```

Eight patients, but `ldh` has n = 6. [table](fn:table) counts the values of a column:

```lisp
(princ (df-string (table (load-dataset "mtcars") "cyl")))
```

```text
cyl Freq 
  4   11 
  6    7 
  8   14 
```

### The Data Frame Inspector

For anything bigger than a screenful, `(inspect df)`, `:inspect df`, [inspect-dframe](fn:inspect-dframe), or a click on a printed data frame opens the **Data Frame Inspector**, a spreadsheet you can scroll in both directions. The header row and row numbers stay in place; missing values show as a dim `NA`; the status line shows the cell under the cursor in full and a summary of its column (count, missing values, mean, standard deviation and range for numbers; the number of distinct values and the commonest ones for text). Because I cannot run a window headless, the keys below are from the manual:

| Key | Action |
|-----|--------|
| arrows, `C-f` `C-b` `C-n` `C-p` | move one cell |
| PgUp / PgDn (`M-v` / `C-v`) | move a page |
| Home / End | first / last column |
| `<` / `>` | first / last row |
| Tab | next column |
| `s` | sort by this column: ascending, again descending, a third time the original order (missing last) |
| `/` or `C-s` (`C-r` upward) | search every cell for text, ignoring case |
| `n` / `N` | next / previous match; Escape stops marking matches |
| `j` | jump to a row by number, or a column by (part of) its name |
| Return | inspect the value in this cell; `c` inspects the whole column as a vector |
| `g` | recompute widths and summaries after the frame changed |
| `q` | close |

With the mouse, click a cell to select it and click a column name to sort by it. A search looks at the text each cell shows and at the full digits of a number, and a missing value is the text `NA`, so searching for `na` visits the missing values in turn. The inspector is a *viewer*: it does not edit the data.

## Wrangling

Most of an analysis is getting the table into the right shape. The tools fall into groups: choosing, adding, summarising, combining and reshaping.

### Choosing and adding

[df-filter](fn:df-filter) keeps the rows for which a predicate is true; the predicate receives a function mapping a column name to the row's value. [df-select](fn:df-select) keeps columns, [df-sort](fn:df-sort) orders by a column, and [df-add-column](fn:df-add-column) takes a sequence of values or a function of the row:

```lisp
(setq cars (load-dataset "mtcars"))
(princ (df-string (df-filter cars (lambda (r) (and (> (funcall r "mpg") 28) (= (funcall r "am") 1))))))
```

```text
         model      mpg cyl     disp  hp    drat      wt     qsec vs am gear carb 
      Fiat 128 32.40000   4 78.70000  66 4.08000 2.20000 19.47000  1  1    4    1 
   Honda Civic 30.40000   4 75.70000  52 4.93000 1.61500 18.52000  1  1    4    2 
Toyota Corolla 33.90000   4 71.10000  65 4.22000 1.83500 19.90000  1  1    4    1 
  Lotus Europa 30.40000   4 95.10000 113 3.77000 1.51300 16.90000  1  1    5    2 
```

```lisp
(princ (df-string (df-sort (df-select cars '("model" "mpg" "wt")) "mpg" :descending t) 5))
```

```text
         model      mpg      wt 
Toyota Corolla 33.90000 1.83500 
      Fiat 128 32.40000 2.20000 
   Honda Civic 30.40000 1.61500 
  Lotus Europa 30.40000 1.51300 
     Fiat X1-9 27.30000 1.93500 
... 27 more rows
```

Picking rows by the value of one column is so common that [define-df-subset](fn:define-df-subset) writes the function for you. After `(define-df-subset species iris "Species")`, `(species)` lists the values, `(species "setosa")` returns the rows with that value, and several arguments return the rows having any of them:

```lisp
(define-df-subset species iris "Species")
(species)                                   ; => ("setosa" "versicolor" "virginica")
(df-nrow (species "setosa" "virginica"))    ; => 100
```

Other small helpers: [df-rename](fn:df-rename), [df-drop](fn:df-drop), [df-distinct](fn:df-distinct), [df-set-column](fn:df-set-column) (replace or add a column), and [coalesce](fn:coalesce) (the first value that is not missing). [df-typical](fn:df-typical) finds the most typical case, the row nearest the median of every numeric column.

### Summarising by group

[df-summarize](fn:df-summarize) groups by one or more columns and applies functions to a column of each group. Each spec is `(output-name function column)`, and the function receives the group's values as a list, so any function of a list will do, including one you write. Missing values are left out of each group.

```lisp
(setq iris (df-add-column iris "Petal.Ratio"
              (lambda (row) (/ (funcall row "Petal.Length") (funcall row "Petal.Width")))))
(princ (df-string (df-summarize iris '("Species") (list "median ratio" #'median "Petal.Ratio"))))
```

```text
   Species median ratio 
    setosa      7.00000 
versicolor      3.24038 
 virginica      2.66667 
```

[df-group-by](fn:df-group-by) returns the groups themselves (each key with its row numbers) for anything unusual.

### Joining

[df-join](fn:df-join) combines two frames on a key, given as a list of columns. The default `:type` is an inner join: only the keys present in both. `:type :left` keeps every row of the first frame. With the patient and visit tables above (patients 3, 5, 6, 7 and 8 have no visit, and visit data exists for a patient 9 who is not in the patient table):

```lisp
(princ (df-string (df-join pat vis '("id"))))
```

```text
id group age       ldh visit     crp 
 1  ctrl  54 212.50000    W1 4.10000 
 1  ctrl  54 212.50000    W3 3.20000 
 2  ctrl  61 198.00000    W1 5.00000 
 2  ctrl  61 198.00000    W3 4.40000 
 4   trt  58 305.20000    W1 9.80000 
 4   trt  58 305.20000    W3 7.10000 
```

```lisp
(princ (df-string (df-join pat vis '("id") :type :left)))
```

```text
id group age       ldh visit     crp 
 1  ctrl  54 212.50000    W1 4.10000 
 1  ctrl  54 212.50000    W3 3.20000 
 2  ctrl  61 198.00000    W1 5.00000 
 2  ctrl  61 198.00000    W3 4.40000 
 3  ctrl  47        NA    NA      NA 
 4   trt  58 305.20000    W1 9.80000 
 4   trt  58 305.20000    W3 7.10000 
 5   trt  66 288.90000    NA      NA 
 6   trt  52 317.40000    NA      NA 
 7  ctrl  49 205.10000    NA      NA 
 8   trt  63        NA    NA      NA 
```

Patient 1 appears twice because there are two visits: a join is a many-to-many product of matching rows, which is exactly what you want and exactly what causes surprise if you forget it. The inner join silently dropped five patients; the left join kept them with missing visit data. Which is right depends on the question, so choose deliberately.

[df-bind-rows](fn:df-bind-rows) puts frames one under another, matching columns by name (a missing one becomes `NIL`), and [df-from-rows](fn:df-from-rows) builds a frame from a list of rows:

```lisp
(princ (df-string (df-bind-rows (df-from-rows '("a" "b") '((1 2) (3 4)))
                                (df-from-rows '("a" "c") '((5 6))))))
```

```text
a  b  c 
1  2 NA 
3  4 NA 
5 NA  6 
```

### Reshaping

A table of results is often built by doing the same thing to every group of a long table. [df-pivot-wider](fn:df-pivot-wider) turns the visit table into one row per patient, with `:names-from` giving the new column names, `:values-from` the cells and `:id-cols` the columns that identify a row. A missing combination is `NIL`; two rows with the same id and name are an error.

```lisp
(princ (df-string (df-pivot-wider vis :names-from "visit" :values-from "crp" :id-cols '("id"))))
```

```text
id      W1      W3 
 1 4.10000 3.20000 
 2 5.00000 4.40000 
 4 9.80000 7.10000 
 9 1.00000      NA 
```

[df-pivot-longer](fn:df-pivot-longer) does the reverse, stacking columns: `(df-pivot-longer d '("W1" "W3") :names-to "time" :values-to "crp")`. The other columns of the frame are carried along, repeated for each stacked column: pivoting `mtcars` on six numeric columns gave 192 rows (6 x 32) with the remaining columns `model cyl vs am gear carb` plus `variable` and `value`.

Long form is what makes **per-group functions** possible. [df-group-modify](fn:df-group-modify) calls a function on every group of rows that agree in some columns and binds the results. The function receives the group as a data frame and its key, and returns a data frame, an association list `((name . value) ...)` for one row, or `NIL` to leave the group out. Here is a screen of six `mtcars` variables for a difference between manual and automatic gearboxes: one rank test per variable, the false discovery rate corrected, in one expression:

```lisp
(defparameter long
  (df-pivot-longer cars '("mpg" "disp" "hp" "drat" "wt" "qsec") :names-to "variable" :values-to "value"))
(defparameter screen
  (df-group-modify long '("variable")
    (lambda (g key)
      (declare (ignorable key))
      (let* ((v (coerce (df-col g "value") 'list)) (am (coerce (df-col g "am") 'list))
             (auto (loop for x in v for m in am when (= m 0) collect x))
             (manual (loop for x in v for m in am when (= m 1) collect x)))
        (list (cons "log2fc" (/ (log (/ (mean manual) (mean auto))) (log 2.0)))
              (cons "p" (htest-p-value (mann-whitney manual auto))))))))
(setq screen (df-set-column screen "FDR" (p-adjust (coerce (df-col screen "p") 'list) :bh)))
(princ (df-string screen))
```

```text
variable   log2fc        p     FDR 
     mpg  0.50844  0.00187 0.00281 
    disp -1.01658  0.00055 0.00110 
      hp -0.33736  0.04570 0.05484 
    drat  0.30145  0.00014 0.00043 
      wt -0.64451 4.347e-5 0.00026 
    qsec -0.06684  0.26574 0.26574 
```

(The wt p-value, 4.347e-5, is the one R's `wilcox.test` reports.) The same screen drawn as a volcano plot, with `gg-volcano`, is in the Graphics chapter. [df-group-transform](fn:df-group-transform) replaces or adds a column group by group; centring each cylinder group's mileage on its median:

```lisp
(df-group-transform cars '("cyl") "mpg"
   (lambda (xs) (let ((m (median xs))) (mapcar (lambda (x) (- x m)) xs)))
   :name "mpg.centred")
```

adds a column `mpg.centred` (the first rows are 1.3, 1.3, -3.2, 1.7 and 3.5), computed within `cyl = 4, 6, 8` separately.

## SQL on data frames

If you think in SQL, [sqldf](fn:sqldf) runs a query on data frames and returns a new data frame, as R's `sqldf` package does. A table named in `FROM` is a *variable holding a data frame* (in any case; `my_data` finds `my-data`), or else a built-in dataset. So you can query the datasets without loading them:

```lisp
(princ (df-string (sqldf "SELECT Species, COUNT(*) AS n, ROUND(AVG(Petal.Length), 2) AS mean_petal
                          FROM iris GROUP BY Species ORDER BY mean_petal DESC")))
```

```text
   Species  n mean_petal 
 virginica 50    5.55000 
versicolor 50    4.26000 
    setosa 50    1.46000 
```

Subqueries, joins, `WITH`, `CASE` and the usual aggregates all work:

```lisp
(sqldf "SELECT model, mpg FROM mtcars WHERE mpg > (SELECT AVG(mpg) FROM mtcars) ORDER BY mpg DESC LIMIT 3")
```

```text
         model      mpg 
Toyota Corolla 33.90000 
      Fiat 128 32.40000 
   Honda Civic 30.40000 
```

```lisp
(sqldf "SELECT cyl, CASE WHEN mpg >= 25 THEN 'efficient' WHEN mpg >= 18 THEN 'ok' ELSE 'thirsty' END AS band,
               COUNT(*) AS n
        FROM mtcars GROUP BY cyl, band ORDER BY cyl, n DESC")
```

```text
cyl      band  n 
  4 efficient  6 
  4        ok  5 
  6        ok  6 
  6   thirsty  1 
  8   thirsty 12 
  8        ok  2 
```

Our patient frames, held in the variables `pat` and `vis`, are queried by variable name. A left join that asks for the patients with a high CRP *or* no visit at all:

```lisp
(sqldf "SELECT p.id, p.\"group\", v.visit, v.crp FROM pat p LEFT JOIN vis v ON p.id = v.id
        WHERE v.crp IS NULL OR v.crp > 4 ORDER BY p.id, v.visit")
```

```text
id group visit     crp 
 1  ctrl    W1 4.10000 
 2  ctrl    W1 5.00000 
 2  ctrl    W3 4.40000 
 3  ctrl    NA      NA 
 4   trt    W1 9.80000 
 4   trt    W3 7.10000 
 5   trt    NA      NA 
 6   trt    NA      NA 
 7  ctrl    NA      NA 
 8   trt    NA      NA 
```

(`"group"` is quoted because `GROUP` is a SQL keyword.) Missing values behave as SQL `NULL`: `COUNT(x)` skips them and `COUNT(*)` does not, so

```lisp
(sqldf "SELECT p.\"group\" AS arm, COUNT(*) AS n, COUNT(p.ldh) AS n_ldh, ROUND(AVG(p.ldh),1) AS mean_ldh
        FROM pat p GROUP BY p.\"group\"")
```

```text
 arm n n_ldh  mean_ldh 
ctrl 4     3 205.20000 
 trt 4     3 303.80000 
```

shows four patients per arm but three `ldh` values each. To query frames that are not in variables, or to name them yourself, pass `:tables`:

```lisp
(sqldf "SELECT * FROM t WHERE x > 1"
       :tables (list (cons "t" (make-dframe '("x" "y") (list '(1 2 3) '("a" "b" "c"))))))
```

```text
x y 
2 b 
3 c 
```

The dialect is SQLite's, which is what R's `sqldf` uses, with `MEDIAN`, `STDDEV` and `VARIANCE` added to the aggregates. Names are not case-sensitive; a name with dots like `Petal.Length` is an ordinary column name; awkward names are quoted as `"Name"`, `` `Name` `` or `[Name]`. A few SQLite behaviours bite people who know other databases:

> **Gotcha** Integer division truncates, as in SQLite: `SELECT 7 / 2` is `3`, and you must write `7 / 2.0` for `3.5` (a test returned `3` and `3.5`). A comparison with `NULL` is neither true nor false, so `WHERE` drops the row; use `IS NULL`. A column that is neither grouped nor aggregated takes its value from the group's first row rather than raising an error.

Errors say what and where: `SELECT * mtcars` gives `sqldf: syntax error near "mtcars": unexpected text after the end of the query`. Not available: `RIGHT` and `FULL` joins, statements that change data (`INSERT`, `UPDATE`; use the `df-` functions), and subqueries that refer to columns of the query around them. A comma join or `CROSS JOIN` builds every pair of rows before `WHERE` looks at them, so give a large join an `ON`.

> **Tip** `sqldf` and the `df-` functions are two spellings of one data model. Use SQL for joins, grouping and ranking where it reads well; use the `df-` functions and Lisp when a step needs arbitrary computation (a rank test per group, say) that SQL cannot express.
