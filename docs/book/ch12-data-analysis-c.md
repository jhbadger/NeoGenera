
## An end-to-end analysis

Now we put it together. The scenario: a small two-arm study of 60 patients, 30 on a control arm and 30 on a treatment. For each patient we have age, sex, two blood markers (`ldh` and `crp`, where `ldh` is sometimes missing) and a yes/no response. We want to know whether the arms differ in the markers, whether the treatment effect survives adjustment for age, and whether the marker predicts response.

The data are *simulated*, with a seeded generator, so that you can reproduce every number here and so that we know the truth (the treatment raises LDH by about 55 units and CRP by about 2, and CRP drives the chance of response). That is a useful habit: before you trust a pipeline on real data, run it on data whose answer you know.

### 1. Making and saving the data

```lisp
(rng-seed 2026)
(defparameter rows
  (loop for i from 1 to 60
        for arm = (if (oddp i) "ctrl" "trt")
        for age = (round (rand-normal 58 8))
        for sex = (if (< (rand-uniform) 0.45) "F" "M")
        for ldh0 = (rand-normal 230 40)
        for ldh = (if (< (rand-uniform) 0.1)
                      nil
                      (+ ldh0 (if (string= arm "trt") 55 0) (* 1.5 (- age 58))))
        for crp = (max 0.2 (+ 3 (rand-normal 0 1.2) (* 0.01 (- ldh0 230))
                              (if (string= arm "trt") 2.0 0)))
        for resp = (if (< (rand-uniform) (/ 1 (+ 1 (exp (- (* 0.8 (- crp 4))))))) 1 0)
        collect (list i arm age sex
                      (and ldh (/ (round (* ldh 10)) 10.0))
                      (/ (round (* crp 100)) 100.0)
                      resp)))
(defparameter trial (df-from-rows '("id" "arm" "age" "sex" "ldh" "crp" "resp") rows))
(write-csv trial "trial.csv")
(princ (df-string (df-head trial 5)))
```

```text
id  arm age sex       ldh     crp resp 
 1 ctrl  67   F 223.50000 3.87000    0 
 2  trt  63   M 324.70000 5.52000    1 
 3 ctrl  40   M 150.30000 2.44000    0 
 4  trt  54   F 312.00000 5.51000    0 
 5 ctrl  62   F 314.20000 4.15000    1 
```

From here on we pretend the file arrived from somewhere else, and read it back. (In a real project this is where the analysis starts, and the simulation above is not part of it.)

### 2. First look

```lisp
(defparameter d (read-csv "trial.csv"))
(list (df-nrow d) (df-names d))
(princ (df-string (df-column-stats d)))
```

```text
(60 ("id" "arm" "age" "sex" "ldh" "crp" "resp"))
column  n      mean       sd       min    median       max 
    id 60  30.50000 17.46425         1  30.50000        60 
   age 60  57.80000  7.40087        39  58.00000        72 
   ldh 52 242.60192 53.38822 109.50000 239.85000 364.70000 
   crp 60   4.01267  1.70437   0.20000   4.03500   8.48000 
  resp 60   0.48333  0.50394         0   0.00000         1 
```

Sixty rows, and `ldh` has only 52 values: eight are missing. Which ones? One line of SQL:

```lisp
(princ (df-string (sqldf "SELECT id, arm, crp FROM d WHERE ldh IS NULL")))
```

```text
id  arm     crp 
16  trt 6.01000 
19 ctrl 3.27000 
27 ctrl 1.19000 
38  trt 5.09000 
40  trt 6.84000 
52  trt 6.55000 
54  trt 5.29000 
56  trt 3.62000 
```

Six of the eight missing `ldh` values are in the treatment arm. That is worth noting: if missingness depended on the outcome, dropping those patients would bias the arm comparison. In this simulation it does not (it was random), but you should always ask.

Now summarise by arm. Because `df-summarize` leaves missing values out of each group, the `ldh` mean is over the values that exist:

```lisp
(princ (df-string
  (df-summarize d '("arm")
    (list "n" #'length "id") (list "mean age" #'mean "age") (list "mean ldh" #'mean "ldh")
    (list "mean crp" #'mean "crp") (list "responders" (lambda (xs) (reduce #'+ xs)) "resp"))))
```

```text
 arm  n mean age  mean ldh mean crp responders 
ctrl 30 57.90000 214.70000  2.77933    8.00000 
 trt 30 57.70000 275.15417  5.24600   21.00000 
```

The arms are well balanced on age (57.9 against 57.7), which is what randomisation is for, and differ on both markers and on response: 21 of 30 against 8 of 30.

For a quick visual, a text box plot of CRP by arm (the picture version, `graph-boxplot`, is in the Graphics chapter):

```lisp
(defun arm-col (arm col)
  (remove nil (coerce (df-col (df-filter d (lambda (r) (string= (funcall r "arm") arm))) col) 'list)))
(princ (plot-boxplot (list (arm-col "ctrl" "crp") (arm-col "trt" "crp"))
                     :labels '("ctrl" "trt") :title "CRP by arm"))
```

```text
CRP by arm
ctrl |----------====#=====-------|                     
trt              |-------------====#===---------------|
     0.20                                          8.48
     Mann-Whitney U = 56, p < 0.001
```

The boxes barely overlap.

### 3. Testing the arms

The helper `arm-col` we just defined drops missing values (that is the `(remove nil ...)`), which is exactly what the `t-test`, lacking an `:ignore-nil` option, requires:

```lisp
(t-test (arm-col "trt" "ldh") :y (arm-col "ctrl" "ldh"))
(mann-whitney (arm-col "trt" "ldh") (arm-col "ctrl" "ldh"))
(t-test (arm-col "trt" "crp") :y (arm-col "ctrl" "crp"))
```

```text
Welch Two Sample t-test
data: means
statistic = 4.92916, df = 49.54418, p-value = 9.655e-6
alternative hypothesis: two-sided
95 percent confidence interval: 35.81438 85.09395
estimate: 275.15417 214.70000

Wilcoxon rank sum test with continuity correction
data: difference in location
statistic = 562.00000, p-value = 3.483e-5
alternative hypothesis: two-sided

Welch Two Sample t-test
data: means
statistic = 8.12823, df = 57.91258, p-value = 3.774e-11
alternative hypothesis: two-sided
95 percent confidence interval: 1.85919 3.07415
estimate: 5.24600 2.77933
```

LDH is higher on treatment by 60 units (95% interval 36 to 85), and CRP by 2.5 (1.9 to 3.1). The rank test agrees with the t-test, which is reassuring when n is small and you cannot check normality. The response rate, as a 2 by 2 table of responders and non-responders by arm:

```lisp
(chisq-independence '((21 9) (8 22)))
(fisher-exact 21 9 8 22)
```

```text
Pearson's Chi-squared test
data: table
statistic = 11.27920, df = 1, p-value = 0.00078

Fisher's Exact Test for Count Data
data: odds ratio
, p-value = 0.00169
alternative hypothesis: two-sided
estimate: 6.41667
```

The exact test is the more careful one (the expected counts here are about 14.5 and 15.5, so either is defensible). The odds of response are about 6 times higher on treatment.

### 4. Screening all the markers at once

With three variables the one-by-one approach is tolerable; with three hundred it is not. The pattern scales: pivot to long form, run one test per variable with `df-group-modify`, and adjust the p-values.

```lisp
(defparameter long (df-pivot-longer d '("age" "ldh" "crp") :names-to "marker" :values-to "value"))
(defparameter screen
  (df-group-modify long '("marker")
    (lambda (g key)
      (declare (ignore key))
      (flet ((vals (arm)
               (coerce (df-col (df-filter g (lambda (r) (string= (funcall r "arm") arm))) "value") 'list)))
        (let ((trt (vals "trt")) (ctrl (vals "ctrl")))
          (list (cons "n" (length (remove nil (append trt ctrl))))
                (cons "median.trt" (median trt :ignore-nil t))
                (cons "median.ctrl" (median ctrl :ignore-nil t))
                (cons "p" (htest-p-value (mann-whitney trt ctrl :ignore-nil t)))))))))
(setq screen (df-set-column screen "FDR" (p-adjust (coerce (df-col screen "p") 'list) :bh)))
(princ (df-string screen))
```

```text
marker  n median.trt median.ctrl        p      FDR 
   age 60   59.50000    57.50000  0.98228  0.98228 
   ldh 52  275.50000   214.75000 3.483e-5 5.224e-5 
   crp 60    5.25500     2.81500 5.964e-9 1.789e-8 
```

Age is a control (it should not differ, and it does not: p = 0.98) and the two markers do. The `n` column shows 52 for `ldh`, because we counted the values that are not `NIL`, and `mann-whitney` was given `:ignore-nil t` so that it used the same 52. This is also the shape of the table you would hand to `gg-volcano` for a volcano plot.

### 5. Adjusting for age: a regression

Is the LDH difference still there after allowing for age? Regression needs complete cases, and predictors must be numbers, so we filter to the rows with `ldh` and turn the arm into a 0/1 column:

```lisp
(defparameter cc (df-filter d (lambda (r) (funcall r "ldh"))))
(df-nrow cc)                                                       ; => 52
(defparameter trt01 (map 'list (lambda (a) (if (string= a "trt") 1 0)) (df-col cc "arm")))
(defparameter fit (lm (df-col cc "ldh") (list trt01 (df-col cc "age")) :names '("trt" "age")))
fit
```

```text
Coefficients:
                 Estimate     Std. Error   t value   Pr(>|t|)    
(Intercept)      163.78030    48.67736     3.36461   0.00150      **
trt              61.54219     12.35070     4.98289   8.203e-6     ***
age              0.87042      0.81972      1.06185   0.29351      

Residual standard error: 44.24607 on 49 degrees of freedom
Multiple R-squared: 0.34009, Adjusted R-squared: 0.31316
F-statistic: 12.62631 on 2 and 49 DF, p-value: 3.779e-5
```

Adjusted for age, treatment raises LDH by 61.5 units (standard error 12.4; the simulation's truth was 55), and age is not significant. Confidence intervals:

```lisp
(lm-confint fit)
```

```text
((65.95948560743254 261.6011201931512) (36.72253855471595 86.36185021022868)
 (-0.7768730485181298 2.5177173938072976))
```

the treatment interval is 36.7 to 86.4 and the age interval runs from -0.78 to 2.52, comfortably including zero. We should check the fit has no single patient dominating it:

```lisp
(princ (df-string (df-sort (lm-diagnostics fit) "cooks.d" :descending t) 3))
```

```text
case included    fitted   residual leverage studentized external cooks.d 
  10        T 223.83943 -114.33943  0.07356    -2.68480 -2.87731 0.19076 
  26        T 259.26896  -48.46896  0.15598    -1.19238 -1.19765 0.08759 
   2        T 198.59719  -48.29719  0.15318    -1.18619 -1.19125 0.08484 
... 49 more rows
```

Case 10 stands out a little (studentized residual -2.7; the patient's LDH is 114 below the fit) but a Cook's distance of 0.19 is well below the usual alarm level of 1, and no one else is close. We keep everyone, and make a note.

### 6. Does the marker predict response?

A 0/1 response with a continuous marker is a logistic regression. CRP and arm together:

```lisp
(defparameter g
  (glm (df-col d "resp")
       (list (df-col d "crp") (map 'list (lambda (a) (if (string= a "trt") 1 0)) (df-col d "arm")))
       :family :binomial :names '("crp" "trt")))
g
```

```text
Family: binomial
Coefficients:
                 Estimate     Std. Error   z value   Pr(>|z|)    
(Intercept)      -2.75899     0.99641      -2.76893  0.00562      **
crp              0.59241      0.28964      2.04533   0.04082      *
trt              0.58502      0.80870      0.72341   0.46943      

Null deviance: 83.11098 on 59 degrees of freedom
Residual deviance: 66.61236 on 57 degrees of freedom
AIC: 72.61236
Fisher scoring iterations: 4
```

The interesting result is the pair of p-values. Alone, treatment predicted response strongly (the Fisher test above, p = 0.002). With CRP in the model, treatment is no longer significant (p = 0.47) and CRP is (p = 0.041): in this simulation, treatment raises CRP, and CRP drives response. The treatment's effect on response flows *through* the marker. That is just what we built into the data, and the regression found it; a real analysis would need subject-matter reasoning to say the same thing, because regression cannot distinguish a mediator from a confounder. Each unit of CRP multiplies the odds of response by e^0.592 = 1.81.

### 7. Summaries by group, in SQL

A final table for a report: means by arm and sex, with the counts, as one query.

```lisp
(princ (df-string
  (sqldf "SELECT arm, sex, COUNT(*) AS n, ROUND(AVG(crp), 2) AS crp, ROUND(AVG(ldh), 1) AS ldh
          FROM d GROUP BY arm, sex ORDER BY arm, sex")))
```

```text
 arm sex  n     crp       ldh 
ctrl   F 12 2.83000 240.90000 
ctrl   M 18 2.74000 197.70000 
 trt   F 15 5.19000 277.40000 
 trt   M 15 5.30000 272.50000 
```

Note the sex split: females on control have a higher mean LDH than males on control (241 against 198) but the groups are 12 and 18 patients, and sex was not in the simulation, so this is noise. A good analyst notices such patterns and asks whether they are worth a test or not, before the report does it for them.

### As a notebook

All of the above is a natural notebook. Put the simulation in a cell with `echo=false`, name the cell that reads the CSV (`name=data`), put each test in its own cell, write the headline numbers in the commentary as inline expressions, such as `` `r (format-number (htest-p-value (t-test (arm-col "trt" "crp") :y (arm-col "ctrl" "crp"))))` ``, print the final table with `df->markdown` in a `results=asis` cell, and run it with `run-notebook`. Re-running it on a new data file is then a one-line command, and the conclusions in the text cannot drift from the numbers.

## Where this chapter's tools stop

Be clear about what is not here, so that you do not look for it:

* **Nonlinear regression** is not a single command (see the exponential decay above for the pattern).
* **No model formulas.** Predictors are columns you build and pass in; factors become 0/1 columns by hand. There is no `y ~ a + b * c` syntax and no automatic interactions.
* **`t-test` has no `:ignore-nil`**, though the rank tests and `cor-test` do.
* **Old `.xls` files** are not read; save them as `.xlsx`.
* **SQL**: no `RIGHT` or `FULL` joins, and no data-changing statements.
* **XLISP-STAT**: no dynamic plots, prototype objects, menus or dialogs; `send` understands only regression models.

## Exercises

1. **Read and reshape.** Build a small workbook (or use `tests/data/tiny.xlsx` from the source tree, which has three sheets), list its sheets with `xlsx-sheet-names`, read one sheet with a title row above the table using `:start-row`, and write it out with `write-csv`. Then read the CSV back and check with `df-column-stats` that the missing values survived as `NIL`.
2. **A screen of your own.** For `iris`, use `df-pivot-longer` on the four measurement columns, then `df-group-modify` to run a Kruskal-Wallis test of each measurement across species (give `kruskal-wallis` a list of three groups). Adjust the four p-values with `p-adjust` and compare Bonferroni, Holm and BH.
3. **Diagnostics.** Fit `mpg` on `wt` and `hp` for `mtcars` with `lm`, find the case with the largest Cook's distance using `lm-diagnostics`, refit without it with `lm-exclude`, and report how each coefficient moved. Is the change large compared to the standard errors?
4. **Fit a curve.** Simulate 20 points from y = 2 + 3 x^2 with Gaussian noise of standard deviation 0.5 (seed the generator), and recover the parameters with `polyfit` of degree 2. Then recover them with `nelmeadmax` by writing the negative sum of squares as a function of the three parameters. Compare the two results.
5. **SQL or Lisp?** Compute, for each `cyl` in `mtcars`, the number of cars and their median mileage, once with `df-summarize` and once with `sqldf` (use the aggregate `MEDIAN`). Then explain why a per-group Mann-Whitney test is easy with `df-group-modify` but not expressible in SQL.

## Where next

You now have the tools to take a table from a file to a defensible result. The Graphics chapter shows how to look at what you have computed: histograms, scatter plots, the ggplot2-style grammar, volcano plots and 3-D graphs. For the reference form, `:doc data-analysis-manual` covers data frames, distances, clustering (`hclust`, `cut-tree`), principal components (`pca`) and a longer walkthrough, and `:doc math-manual` covers matrices, special functions, the symbolic mathematics layer and the XLISP-STAT package in full.
