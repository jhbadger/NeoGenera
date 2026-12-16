
## Describing one variable

[describe-data](fn:describe-data) summarises a column; the individual statistics ([mean](fn:mean), [median](fn:median), [variance](fn:variance), [std-dev](fn:std-dev), [quantile](fn:quantile), [skewness](fn:skewness), [kurtosis](fn:kurtosis)) are there when you want one number. All work on lists or vectors.

```lisp
(describe-data (df-col iris "Sepal.Length"))
```

```text
(:N 150 :MEAN 5.843333333333335 :SD 0.8280661279778629 :MIN 4.3 :Q1 5.1 :MEDIAN 5.8 :Q3 6.4 :MAX 7.9)
```

```lisp
(list (mean '(1 2 3 4 10)) (median '(1 2 3 4 10)) (variance '(1 2 3 4 10))
      (std-dev '(1 2 3 4 10)) (quantile '(1 2 3 4 10) 0.9)
      (skewness '(1 2 3 4 10)) (kurtosis '(1 2 3 4 10)))
```

```text
(4.0 3.0 12.5 3.5355339059327378 7.6000000000000005 1.1384199576606167 -0.21199999999999974)
```

The mean 4 is pulled above the median 3 by the 10, and the positive skewness says the same thing in one number. The variance and standard deviation divide by n - 1, as R does. For a quick look at a distribution, `(plot-histogram (df-col iris "Petal.Length") :bins 12)` draws a text histogram, and the Graphics chapter has the picture versions.

### Missing values

`airquality` has gaps: 37 of 153 ozone readings are missing. The statistics refuse them unless told what to do:

```lisp
(setq air (load-dataset "airquality"))
(mean (df-col air "Ozone"))
```

```text
The data contain missing values (NIL); pass :ignore-nil t to leave them out
```

That is an error, and it is the right default: silently dropping data is how analyses go quietly wrong. Say what you mean:

```lisp
(mean (df-col air "Ozone") :ignore-nil t)
(describe-data (df-col air "Ozone") :ignore-nil t)
```

```text
42.12931034482759
(:N 116 :MEAN 42.12931034482759 :SD 32.987884514433944 :MIN 1 :Q1 18.0 :MEDIAN 31.5 :Q3 63.25 :MAX 168 :MISSING 37)
```

`describe-data` adds `:MISSING`, so the number left out is on the record. The two-variable functions (`correlation`, `covariance`, `spearman`, `weighted-mean`) drop pairs in which either value is `NIL` when you pass `:ignore-nil t`; `ranks` and `standardize` keep `NIL` in place. A regression needs complete rows, and getting them is one `df-filter`:

```lisp
(setq complete (df-filter air (lambda (row) (and (funcall row "Ozone") (funcall row "Solar.R")))))
(df-nrow complete)    ; => 111
```

> **Gotcha** Not every test accepts `:ignore-nil`. In this release the rank tests (`mann-whitney`, `wilcoxon-signed-rank`) and `cor-test` do, but `t-test` does not: `(t-test x :y y :ignore-nil t)` is an "Unknown &KEY argument" error. Remove the missing values yourself first, `(remove nil values)`, and for *paired* data remove them as pairs.

## Distributions and random numbers

Distribution functions follow R's naming: for normal, t, chi-square, F, gamma, beta, binomial, Poisson, exponential, uniform and hypergeometric there is a density (`dnorm`), a cumulative probability (`pnorm`, with `:lower nil` for the upper tail) and a quantile function (`qnorm`).

```lisp
(list (pnorm 1.96) (qnorm 0.975) (dnorm 0) (qt 0.975 10)
      (pchisq 3.84 1) (pchisq 3.84 1 :lower nil) (pbinom 3 10 0.5))
```

```text
(0.9750021048517794 1.9599639845400558 0.3989422804014327 2.228138851986274
 0.9499564787512949 0.05004352124870513 0.17187500000000017)
```

(That is a single line in the real output, wrapped here.) The 97.5th percentile of the standard normal is the familiar 1.96, 3.84 is the 5% critical value of chi-square on one degree of freedom, and the chance of three or fewer heads in ten tosses is 17%. Quantile functions are how you build confidence intervals by hand: `(qt 0.975 10)` is the multiplier for a 95% interval from ten degrees of freedom.

The random generator is xoshiro128** seeded through splitmix64, so **a seed gives the same stream on every platform**. [rng-seed](fn:rng-seed) reseeds the default generator, [make-rng](fn:make-rng) makes independent ones, and [rand-normal](fn:rand-normal), [rand-uniform](fn:rand-uniform), [rand-int](fn:rand-int), [rand-poisson](fn:rand-poisson), [rand-binomial](fn:rand-binomial), [rand-gamma](fn:rand-gamma) draw from it.

```lisp
(rng-seed 2024)
(loop repeat 3 collect (rand-normal 10.0 2.0))
(rng-seed 2024)
(loop repeat 3 collect (rand-normal 10.0 2.0))
```

```text
(9.174810866216585 10.634128650072055 11.025273743549583)
(9.174810866216585 10.634128650072055 11.025273743549583)
```

The same three numbers twice. That is the foundation of reproducible simulation: seed at the top of a notebook, and a colleague who reruns it gets your numbers. A generator made with `(make-rng 7)` is passed explicitly (`(rand-normal 0 1 rng)`) and does not disturb the default stream, which is useful inside functions.

## Hypothesis tests

Every test returns an `htest`. Printed, it shows the test name, the statistic, degrees of freedom, p-value, and where meaningful the confidence interval and estimates. Take the `toothgrowth` data, and compare two groups of ten guinea pigs: orange juice (OJ) and ascorbic acid (VC) at the lowest dose.

```lisp
(setq tooth (load-dataset "toothgrowth"))
(defun len (supp dose)
  (coerce (df-col (df-filter tooth (lambda (r) (and (string= (funcall r "supp") supp)
                                                     (= (funcall r "dose") dose))))
                  "len")
          'list))
```

### Comparing means

[t-test](fn:t-test) does one-sample (`:mu`), Welch's two-sample test (the default), the pooled test, and the paired test (`:paired t`). Its first argument is the sample and `:y` the second:

```lisp
(t-test '(0.7 -1.6 -0.2 -1.2 -0.1 3.4 3.7 0.8 0.0 2.0)
        :y '(1.9 0.8 1.1 0.1 -0.1 4.4 5.5 1.6 4.6 3.4))
```

```text
Welch Two Sample t-test
data: means
statistic = -1.86081, df = 17.77647, p-value = 0.07939
alternative hypothesis: two-sided
95 percent confidence interval: -3.36548 0.20548
estimate: 0.75000 2.33000
```

These are the classic Student sleep data (two drugs, ten patients). Because the same ten patients took both drugs, the right test is the paired one, which removes the between-patient variation:

```lisp
(t-test '(0.7 -1.6 -0.2 -1.2 -0.1 3.4 3.7 0.8 0.0 2.0)
        :y '(1.9 0.8 1.1 0.1 -0.1 4.4 5.5 1.6 4.6 3.4) :paired t)
```

```text
Paired t-test
data: mean difference
statistic = -4.06213, df = 9, p-value = 0.00283
alternative hypothesis: two-sided
95 percent confidence interval: -2.45989 -0.70011
estimate: -1.58000
```

The p-value moved from 0.079 to 0.003 simply by using the pairing the design allowed. Choosing the test from the design, not from the answer you hope for, is the whole discipline.

A one-sample test against a reference value, on the `mtcars` mileages (is the mean 20 mpg?), and the accessors on the result:

```lisp
(setq cars (load-dataset "mtcars"))
(let ((tt (t-test (df-col cars "mpg") :mu 20)))
  (list (htest-statistic tt) (htest-df tt) (htest-p-value tt) (htest-conf-int tt) (htest-estimate tt)))
```

```text
(0.08506003568133022 31 0.9327606409093832 (17.917678508746242 22.26357149125375) 20.090624999999996)
```

For several groups, [anova-oneway](fn:anova-oneway) takes a *list of groups*. At the three doses with orange juice:

```lisp
(anova-oneway (mapcar (lambda (d) (len "OJ" d)) '(0.5 1.0 2.0)))
```

```text
One-way analysis of variance
data: groups
statistic = 31.44150, df = 2, 27, p-value = 8.887e-8
```

[var-test](fn:var-test) compares two variances (F = 2.636, df 9 and 9, p = 0.165 for OJ against VC at 0.5 mg).

### Rank tests

When you would rather not assume normal distributions, use ranks. [mann-whitney](fn:mann-whitney) (two groups), [wilcoxon-signed-rank](fn:wilcoxon-signed-rank) (one sample or paired) and [kruskal-wallis](fn:kruskal-wallis) (several groups) are there:

```lisp
(mann-whitney (len "OJ" 0.5) (len "VC" 0.5))
(kruskal-wallis (mapcar (lambda (d) (len "OJ" d)) '(0.5 1.0 2.0)))
```

```text
Wilcoxon rank sum test with continuity correction
data: difference in location
statistic = 80.50000, p-value = 0.02319
alternative hypothesis: two-sided

Kruskal-Wallis rank sum test
data: groups
statistic = 18.50559, df = 2, p-value = 9.584e-5
```

The two tests agree with the *t*-test in direction; the rank-sum p of 0.023 is the figure R's `wilcox.test` prints on the same data. The "continuity correction" in the title is there because the data have ties (so the exact distribution cannot be used). The rules match R's: the Wilcoxon tests use the *exact* distribution for fewer than 50 values with no ties (and, for the signed-rank test, no zero differences) and the normal approximation, with continuity and tie corrections, otherwise. For example, R's documentation example for the signed-rank test (depression scores before and after treatment) gives the exact result:

```lisp
(wilcoxon-signed-rank '(1.83 0.50 1.62 2.48 1.68 1.88 1.55 3.06 1.30)
                      :y '(0.878 0.647 0.598 2.05 1.06 1.29 1.06 3.14 1.29))
```

```text
Wilcoxon signed rank test
data: location
statistic = 40.00000, p-value = 0.03906
alternative hypothesis: two-sided
```

with V = 40 and p = 0.03906, the same as R. `mann-whitney`, `wilcoxon-signed-rank` and `cor-test` take `:ignore-nil t` (for paired data, pairs with a missing value are dropped), and `cor-test :method :spearman` is R's `exact = FALSE` (a t distribution, ties ranked by their average). A correlation that cannot be computed (a constant variable, fewer than three pairs) is a result whose estimate and p-value are `NIL`, as R's `NA`.

### Tables, proportions and correlation

For counts, [chisq-independence](fn:chisq-independence) takes a table as a list of rows (with `:correct t` for Yates' continuity correction), [fisher-exact](fn:fisher-exact) takes the four cells `a b c d` of a 2 by 2 table, [chisq-gof](fn:chisq-gof) compares counts to expected probabilities, and [binom-test](fn:binom-test) tests a proportion. Suppose 12 of 17 treated and 7 of 22 untreated patients respond:

```lisp
(chisq-independence '((12 5) (7 15)))
(chisq-independence '((12 5) (7 15)) :correct t)
(fisher-exact 12 5 7 15)
```

```text
Pearson's Chi-squared test
data: table
statistic = 5.76960, df = 1, p-value = 0.01631

Pearson's Chi-squared test with Yates' continuity correction
data: table
statistic = 4.32212, df = 1, p-value = 0.03762

Fisher's Exact Test for Count Data
data: odds ratio
, p-value = 0.02484
alternative hypothesis: two-sided
estimate: 5.14286
```

(The stray newline before `, p-value` in the Fisher output is how this release prints it.) Three tests, three p-values: 0.016, 0.038 and 0.025. The correction makes the chi-square test more conservative, and Fisher's test is exact and appropriate here because the counts are small. The odds ratio estimate is 5.14.

`(chisq-gof '(18 22 31 29))` tests whether four counts are equal (chi-square 4.4 on 3 df, p = 0.221); `(binom-test 7 20 :p 0.5)` gives p = 0.263 with estimate 0.35.

Correlation has its own test. On the `mtcars` weight and mileage:

```lisp
(cor-test (df-col cars "wt") (df-col cars "mpg"))
```

```text
Pearson's product-moment correlation
data: correlation
statistic = -9.55904, df = 30, p-value = 1.294e-10
alternative hypothesis: two-sided
95 percent confidence interval: -0.93383 -0.74409
estimate: -0.86766
```

[correlation](fn:correlation) and [spearman](fn:spearman) give the coefficients alone; [correlation-matrix](fn:correlation-matrix) takes a list of columns and returns a matrix.

### Many tests at once: p-value adjustment

Test enough things and some will be "significant" by chance. [p-adjust](fn:p-adjust) corrects a list of p-values: `:bonferroni`, `:holm` (the default), `:hochberg`, `:bh` (Benjamini-Hochberg false discovery rate) and `:by` (Benjamini-Yekutieli).

```lisp
(p-adjust '(0.01 0.02 0.03 0.04 0.5) :bonferroni)
(p-adjust '(0.01 0.02 0.03 0.04 0.5) :holm)
(p-adjust '(0.01 0.02 0.03 0.04 0.5) :bh)
```

```text
(0.05 0.1 0.15 0.2 1.0)
(0.05 0.08 0.09 0.09 0.5)
(0.049999999999999996 0.049999999999999996 0.049999999999999996 0.05 0.5)
```

Bonferroni multiplies by the number of tests and so is the harshest; Holm is never worse and controls the same error; Benjamini-Hochberg controls the *proportion of false discoveries* instead, which is what a screen of many features usually wants (that is what the `FDR` column in the `df-group-modify` screen above used). `NIL` p-values (from correlations that could not be computed) are left out of the count and returned as `NIL`, as R's `p.adjust` does.

### Resampling

When no formula fits your statistic, resample. [bootstrap-ci](fn:bootstrap-ci) takes the data and a statistic (a function of a sample), and returns a percentile interval; [bootstrap](fn:bootstrap) returns the resampled statistics themselves; [permutation-test](fn:permutation-test) shuffles group labels. Seed the generator first, so you can repeat the result:

```lisp
(rng-seed 99)
(bootstrap-ci '(5.5 6.0 4.9 7.2 5.1 6.6 5.8 6.1 5.0 5.9) #'mean :replicates 2000)
(bootstrap-ci '(5.5 6.0 4.9 7.2 5.1 6.6 5.8 6.1 5.0 5.9) #'median :replicates 2000)
```

```text
(5.39 6.270249999999998)
(5.1 6.3)
```

A 95% interval for the mean of ten values, and for the median, by resampling with replacement 2000 times. (The sample mean is 5.81; the median's interval is wide because a median of ten values is a coarse thing.) A permutation test of the same two dose groups as above:

```lisp
(rng-seed 11)
(permutation-test (len "OJ" 0.5) (len "VC" 0.5) :replicates 4000)
```

```text
Permutation test
data: permutation
statistic = 5.25000, p-value = 0.00400
```

The statistic is the difference in means (13.23 minus 7.98), and the permutation p-value of 0.004 is far from the 0.023 of the rank test, because it tests a different thing: it asks how often a shuffled labelling gives so large a *mean* difference. Run it with the generator seeded and it gives the same answer next time.

[permanova](fn:permanova) asks the question for several variables at once: do the groups differ in where their observations lie? Give it a matrix (`df->matrix` takes the columns you name), the group labels, and a number of permutations; the default generator is seeded, so the answer is repeatable:

```lisp
(permanova (df->matrix iris '("Sepal.Length" "Sepal.Width" "Petal.Length" "Petal.Width"))
           (df-col iris "Species") :permutations 499)
```

```text
Permutational multivariate analysis of variance (PERMANOVA)
data: groups
statistic = 487.33088, df = 2, 147, p-value = 0.00200
```

With 499 permutations the smallest possible p-value is 1/500 = 0.002, which is what it reports. A permutation p-value is never zero.

## Linear and logistic regression

[lm](fn:lm) fits ordinary least squares by Householder QR. Its arguments are the response and the predictors: a single column, or a list of columns, with `:names` to label them. On `mtcars`, fuel consumption against weight:

```lisp
(setq fit (lm (df-col cars "mpg") (df-col cars "wt") :names '("wt")))
fit
```

```text
Coefficients:
                 Estimate     Std. Error   t value   Pr(>|t|)    
(Intercept)      37.28513     1.87763      19.85758  8.242e-19    ***
wt               -5.34447     0.55910      -9.55904  1.294e-10    ***

Residual standard error: 3.04588 on 30 degrees of freedom
Multiple R-squared: 0.75283, Adjusted R-squared: 0.74459
F-statistic: 91.37533 on 1 and 30 DF, p-value: 1.294e-10
```

Each additional 1000 lb costs about 5.3 miles per gallon, and weight alone explains 75% of the variation. The fit is a structure that you can use: [lm-predict](fn:lm-predict) takes rows of predictor values, [lm-confint](fn:lm-confint) gives confidence intervals.

```lisp
(lm-predict fit '((3.0) (4.5)))
(lm-confint fit)
```

```text
(21.251711449173992 13.23500409008998)
((33.45049957326607 41.11975276141797) (-6.486308237418261 -4.202634908027091))
```

More predictors are a list of columns:

```lisp
(lm (df-col cars "mpg") (list (df-col cars "wt") (df-col cars "hp")) :names '("wt" "hp"))
```

```text
Coefficients:
                 Estimate     Std. Error   t value   Pr(>|t|)    
(Intercept)      37.22727     1.59879      23.28469  2.565e-20    ***
wt               -3.87783     0.63273      -6.12870  1.120e-6     ***
hp               -0.03177     0.00903      -3.51871  0.00145      **

Residual standard error: 2.59341 on 29 degrees of freedom
Multiple R-squared: 0.82679, Adjusted R-squared: 0.81484
F-statistic: 69.21121 on 2 and 29 DF, p-value: 9.109e-12
```

Predictors are numbers; to use a two-level factor, build a 0/1 column (a `map` over the factor column does it, as in the end-to-end example below).

### Diagnostics: leverage, residuals, Cook's distance

A good fit is not the same as a trustworthy one. [lm-diagnostics](fn:lm-diagnostics) returns a data frame with one row per case:

```lisp
(df-names (lm-diagnostics fit))
```

```text
("case" "included" "fitted" "residual" "leverage" "studentized" "external" "cooks.d")
```

Sort it by Cook's distance to see which cars most influence the line (cases count from 0):

```lisp
(princ (df-string (df-sort (lm-diagnostics fit) "cooks.d" :descending t) 4))
```

```text
case included   fitted residual leverage studentized external cooks.d 
  16        T  8.71893  5.98107  0.18379     2.17353  2.32816 0.53191 
  19        T 27.47802  6.42198  0.09563     2.21708  2.38384 0.25987 
  17        T 25.52729  6.87271  0.06612     2.33490  2.53780 0.19299 
  15        T  8.29671  2.10329  0.19533     0.76980  0.76445 0.07193 
... 28 more rows
```

Case 16 is the Chrysler Imperial: heavy, with high leverage (0.18, well above the average 2/32 = 0.0625), and it sits far above the line (residual +6 mpg), giving the largest Cook's distance, 0.53. [lm-exclude](fn:lm-exclude) refits without cases; the excluded case still gets a fitted value and residual, so you can see how far off it is:

```lisp
(setq fit2 (lm-exclude fit 16))
fit2
(princ (df-string (df-take-rows (lm-diagnostics fit2) '(15 16 17))))
```

```text
Coefficients:
                 Estimate     Std. Error   t value   Pr(>|t|)    
(Intercept)      38.74633     1.86189      20.81019  5.581e-19    ***
wt               -5.86983     0.56866      -10.32229 3.198e-11    ***

Residual standard error: 2.84358 on 29 degrees of freedom
Multiple R-squared: 0.78606, Adjusted R-squared: 0.77868
F-statistic: 106.54967 on 1 and 29 DF, p-value: 3.198e-11
 case included   fitted residual leverage studentized external cooks.d 
  15        T  6.90838  3.49162  0.23931     1.40785  1.43321 0.31177 
  16       NA  7.37210  7.32790  0.22518     2.32816  2.32816      NA 
  17        T 25.83271  6.56729  0.06824     2.39259  2.62421 0.20964 
```

The slope moves from -5.34 to -5.87 and R-squared from 0.753 to 0.786. The `included` column shows `NA` (that is, `NIL`) for case 16, and it has no Cook's distance, since it did not help estimate the line. The individual diagnostics are also separate functions: [lm-leverages](fn:lm-leverages), [lm-studentized-residuals](fn:lm-studentized-residuals), [lm-externally-studentized-residuals](fn:lm-externally-studentized-residuals) and [lm-cooks-distances](fn:lm-cooks-distances), each returning a vector. `lm` also takes `:weights` (one non-negative weight per case) and `:included` (case numbers, or a true/false value per case), and [lm-refit](fn:lm-refit) refits an existing model with other weights or cases.

> **Tip** Removing a point because it is inconvenient is not analysis; removing it *and saying so, with the before and after* is. Cook's distance tells you which points to look at, not which to delete.

### Logistic and other generalised models

[glm](fn:glm) fits Gaussian, binomial (logit) and Poisson (log) models by iteratively reweighted least squares. A 0/1 response calls for the binomial family: were heavier cars less likely to have a manual gearbox (`am` = 1)?

```lisp
(glm (df-col cars "am") (df-col cars "wt") :family :binomial :names '("wt"))
```

```text
Family: binomial
Coefficients:
                 Estimate     Std. Error   z value   Pr(>|z|)    
(Intercept)      12.04037     4.51007      2.66967   0.00759      **
wt               -4.02397     1.43653      -2.80118  0.00509      **

Null deviance: 43.22973 on 31 degrees of freedom
Residual deviance: 19.17608 on 30 degrees of freedom
AIC: 23.17608
Fisher scoring iterations: 7
```

Yes: each extra 1000 lb multiplies the odds of a manual gearbox by e^-4.02, about 0.018. [glm-predict](fn:glm-predict) returns probabilities by default: for cars of 2, 3 and 4 thousand pounds,

```text
(0.9818795908517577 0.49211561412706567 0.017031539914664637)
```

a 98% chance, a coin toss, and a 1.7% chance. [polyfit](fn:polyfit) fits a polynomial by the same machinery and reports it in the same layout: `(polyfit weights mpgs 2)` on `mtcars` gives the quadratic with coefficients 49.93, -13.38 and 1.17, labelled `x^1` and `x^2`, and R-squared 0.819.

## Optimisation and nonlinear fitting

NeoGenera has no single command for nonlinear least squares, but it has what you need to write one in a few lines: a Newton maximiser, a simplex maximiser, and numerical derivatives. The calling conventions are those of XLISP-STAT.

* [newtonmax](fn:newtonmax) is Newton's method with backtracking. The Hessian is made safe, so it climbs out of regions where the function is not concave. The function may return just a number, or `(value gradient)`, or `(value gradient hessian)` when you have analytic derivatives.
* [nelmeadmax](fn:nelmeadmax) is the derivative-free Nelder-Mead simplex, for functions that are not smooth.
* [numgrad](fn:numgrad) and [numhess](fn:numhess) differentiate numerically.

All of them **maximise**; to minimise, maximise the negative. The function takes the parameters as one list.

Let us fit an exponential decay, y = a e^(-bx), to simulated data with known truth (a = 5, b = 0.7) and Gaussian noise of standard deviation 0.1, with a seeded generator so you can reproduce it:

```lisp
(rng-seed 42)
(defparameter xs (loop for i from 0 below 12 collect (* 0.5 i)))
(defparameter ys (mapcar (lambda (x) (+ (* 5.0 (exp (* -0.7 x))) (rand-normal 0.0 0.1))) xs))
(format t "~{~6,3F~^ ~}~%" ys)
```

```text
 5.109  3.657  2.557  1.803  1.276  0.822  0.639  0.675  0.171  0.138  0.218  0.129
```

The criterion is the *negative* sum of squared errors:

```lisp
(defun sse (theta)
  (destructuring-bind (a b) theta
    (- (loop for x in xs for y in ys sum (expt (- y (* a (exp (- (* b x))))) 2)))))

(nelmeadmax #'sse (list 4.0 0.5) :size '(1.0 0.2) :verbose nil)
```

```text
(5.125933139532868 0.6948143773508384)
```

The simplex gets a = 5.126 and b = 0.695 from a rough start of (4, 0.5). `:size` is the size of the initial simplex in each parameter. Newton's method refines it, and with `:return-derivs t` returns the location, the value, the gradient and the Hessian:

```lisp
(defparameter nt (newtonmax #'sse (list 4.0 0.5) :verbose nil :return-derivs t))
(first nt)                       ; location
(second nt)                      ; value (minus the SSE)
(numgrad #'sse (first nt))       ; gradient: ~ 0 at a maximum
```

```text
(5.125910923183233 0.6948102534929533)
-0.09137196549234247
(-2.4903342486730283e-9 2.6688959381270542e-8)
```

The gradient is zero to eight places: we are at the minimum of the SSE. Standard errors come from the Hessian. For least squares, the covariance matrix of the estimates is approximately 2 * sigma^2 * (-H)^-1, where H is the Hessian of the negative SSE and sigma^2 = SSE / (n - 2):

```lisp
(let* ((h (numhess #'sse (first nt)))
       (n (length xs))
       (s2 (/ (- (second nt)) (- n 2)))
       (cov (mat-scale (matrix-inverse (mat-scale h -1.0)) (* 2 s2))))
  (format t "sigma-hat ~,4F~%a = ~,4F  (se ~,4F)~%b = ~,4F  (se ~,4F)~%"
          (sqrt s2) (first (first nt)) (sqrt (mref cov 0 0)) (second (first nt)) (sqrt (mref cov 1 1))))
```

```text
sigma-hat 0.0956
a = 5.1259  (se 0.0830)
b = 0.6948  (se 0.0189)
```

The estimate of sigma, 0.0956, is close to the true 0.1; the truth (a = 5, b = 0.7) lies within two standard errors of the estimates. Compare the tempting shortcut of taking logs and using `lm`: `(lm (mapcar #'log ys) (list xs) :names '("x"))` gives a slope of -0.701 and an intercept of 1.623 (so a = e^1.623 = 5.07). Close here, but the log transform changes the error structure (small values get relatively more weight), which is why it is a shortcut and not a substitute.

The same two functions do maximum likelihood. Given a log-likelihood function of the parameters, `newtonmax` finds the estimates and `numhess` the standard errors; the XLISP-STAT section below does exactly that.

## The XLISP-STAT compatibility package

XLISP-STAT (Luke Tierney's *Lisp-Stat*) was a statistical environment in Lisp whose central idea was that arithmetic should work on whole data sets: `(+ x y)`, `(sqrt x)` and `(normal-cdf x)` accept lists and vectors and return lists and vectors. NeoGenera has the same idioms in the package `XLISP-STAT` (nickname `XLS`), which uses `COMMON-LISP` but shadows the arithmetic functions. Switch to it with `(in-package :xlisp-stat)` or the Listener command **Set Lisp Context XLisp-Stat**, and the examples in Tierney's book run as written. Not included are the interactive parts: dynamic plots, prototype objects, menus and dialogs.

A vectorized function applied to compound data (lists, vectors, matrices and two-dimensional arrays, nested to any depth) applies to corresponding elements; a scalar stands for itself everywhere; the result is a list if the first compound argument is a list, a vector if it is a vector. Compound arguments must have the same length. A short session (`x` is a sample of 29 values, the data the manual's examples use; `def` is the book's global-variable definer):

```lisp
(in-package :xlisp-stat)
(def x '(90 10 60 186 61 49 14 24 56 20 79 84 44 59 29 118 25 156 310 76 26 44 23 62 130 208 70 101 208))
(list (mean x) (standard-deviation x) (median x))
(subseq (/ (- x (mean x)) (standard-deviation x)) 0 4)
(^ (/ (mean x) (standard-deviation x)) 2)
(+ '(1 2 3) 10)
(* '(1 2 3) '(4 5 6))
(sqrt #(1 4 9))
(fivnum x)
(normal-cdf '(-1.96 0 1.96))
(which (> x 150))
(sum (^ (iseq 1 10) 2))
```

```text
(83.51724137931035 70.80588186304821 61.0)
(0.09155678102037505 -1.038292857103403 -0.3321368332760417 1.4473763467689087)
1.3912770125276501
(11 12 13)
(4 10 18)
#(1.0 2.0 3.0)
(10 29.0 61.0 101.0 310)
(0.02499789514822065 0.5 0.9750021048517794)
(3 17 18 25 28)
385
```

Notice that `(/ (- x (mean x)) (standard-deviation x))` standardises a whole list with no loop; `(> x 150)` is a vector of truth values, and `which` returns the indices (counted from 0) where it holds; `(* '(1 2 3) '(4 5 6))` multiplies element by element, not as vectors. Everything else is in the package with the book's meanings:

| Group | Names |
|-------|-------|
| data | `iseq rseq repeat select which if-else order rank sort-data difference copy-vector`, `def`, `undef`, `variables`, `*variables*`, `read-data-file`, `read-data-columns` |
| statistics | `standard-deviation interquartile-range fivnum quantile covariance-matrix` (`mean` and `median` are the usual ones) |
| distributions | `normal- t- chisq- f- gamma- beta- cauchy-` with `-cdf -dens -quant -rand`; `binomial-` and `poisson-` with `-cdf -pmf -quant -rand`; `uniform-rand`; `bivnorm-cdf` |
| matrices | `matrix matrixp transpose inverse determinant solve matmult diagonal inner-product outer-product cross-product bind-columns bind-rows column-list row-list` |
| regression | `regression-model`, and `send` for the model's messages |
| static plots | `plot-points plot-lines histogram boxplot quantile-plot plot-function` |

Matrices are NeoGenera `matrix` structures, built with `(matrix dimensions data)`, where the dimensions are a list `(rows columns)` or one number for a square matrix, and the data fill by rows:

```lisp
(matmult (matrix '(2 2) '(1 2 3 4)) (matrix '(2 2) '(0 1 1 0)))
(inverse (matrix 2 '(4 3 3 5)))
```

```text
#<MATRIX 2x2 ((2.0 1.0) (4.0 3.0))>
#<MATRIX 2x2 ((0.45454545454545453 -0.2727272727272727) (-0.2727272727272727 0.36363636363636365))>
```

### Regression the XLISP-STAT way

`(regression-model x y :predictor-names ...)` prints the book's summary and returns an `lm` fit, and `send` passes it messages:

```lisp
(def wt  '(2.62 2.875 2.32 3.215 3.44 3.46 3.57 3.19 3.15 3.44))
(def mpg '(21 21 22.8 21.4 18.7 18.1 14.3 24.4 22.8 19.2))
(def m (regression-model wt mpg :predictor-names '("wt")))
```

```text
Least Squares Estimates:

Constant            33.77418       (6.38008)
wt                  -4.28522       (2.02434)
R Squared:           0.35903
Sigma hat:           2.46863
Number of cases:     10
Degrees of freedom:  8
```

```lisp
(send m :coef-estimates)
(send m :r-squared)
```

```text
(33.77418180228765 -4.285224361345157)
0.3590278955720825
```

`(send m :help)` lists the messages: `:coef-estimates`, `:coef-standard-errors`, `:residuals`, `:fit-values`, `:leverages`, `:cooks-distances`, `:studentized-residuals`, `:externally-studentized-residuals`, `:sigma-hat`, `:df`, `:x-matrix`, `:sum-of-squares`, `:display`, `:weights` and `:included` (which, with an argument, *changes the cases in the model in place*) and others. `send` understands only regression models.

### Maximum likelihood, as in the book

The standard worked example of the book fits a gamma distribution, parametrised by its mean `mu` and shape `beta`, to the data `x` above, by maximum likelihood. Define the log likelihood and let `newtonmax` climb:

```lisp
(defun gllik (theta)
  (let* ((mu (first theta)) (b (second theta)) (n (length x)))
    (+ (* n (- (* b (log (/ b mu))) (log-gamma b)))
       (* (- b 1) (sum (log x)))
       (- (* (/ b mu) (sum x))))))
(def best (newtonmax #'gllik (list 83.6 1.4)))
```

```text
maximizing ...
Iteration 0.
Criterion value = -155.60341777792948
Iteration 1.
Criterion value = -155.35370115006504
Iteration 2.
Criterion value = -155.34679526669336
Iteration 3.
Criterion value = -155.34678916366158

Reason for termination: gradient size is less than gradient tolerance.
```

```lisp
best
(gllik best)
(sqrt (diagonal (inverse (- (numhess #'gllik best)))))
(nelmeadmax #'gllik (list 83.6 1.4) :size '(6 .2) :verbose nil)
```

```text
(83.51724105983524 1.6709865918793807)
-155.34678916366158
(11.99749705569809 0.4026469496959712)
(83.51940217219962 1.6710253217213906)
```

The maximum is at mu = 83.517, beta = 1.671, with standard errors 11.997 and 0.403, taken from the square roots of the diagonal of the inverse of minus the Hessian. The simplex method, which uses no derivatives, agrees to three figures. Two honest differences from the book: `(/ 1 3)` is the exact ratio `1/3` as in Common Lisp, and the book's own printed numbers for the bicycle regression and the aircraft example contain digit typos in the text; the true values, which NeoGenera reproduces, are 0.5821, 1.0567, 83.5172 and -155.347.

> **Note** In a notebook, a Lisp cell that evaluates `(in-package :xlisp-stat)` changes the package for the cells after it, because all Lisp cells of a notebook share one package. A test notebook whose first cell was `(in-package :xlisp-stat)` returned `(#<PACKAGE XLISP-STAT> (2 3))` from `(list *package* (+ '(1 2) 1))` in the second. Run All starts from a fresh package, so keep the `in-package` cell first.
