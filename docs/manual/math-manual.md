# Mathematics and Statistics

NeoGenera ships a numerical library written in Lisp: numerics, linear algebra, probability, statistics, models,
optimization and a small computer-algebra system. Everything lives in the one `COMMON-LISP` package, so the
functions are available at the Listener without any import. `(doc 'name)` shows the docstring of any of them.
Data frames, plotting and worked data analysis are in the separate manual
[Data Frames, Plotting, and Data Analysis](topic:data-analysis-manual).

## Numbers

Integers and exact ratios never overflow, and large products use Karatsuba multiplication, so `(* (expt 3 100000) (expt 7 50000))`
is fast. Floats are IEEE doubles with real infinities and NaNs: `+infinity+`, `-infinity+`, `+nan+`, and the predicates
[float-nan-p](fn:float-nan-p), [float-infinity-p](fn:float-infinity-p) and [finite-p](fn:finite-p).

Complex numbers are built in: [complex](fn:complex) makes one, `#C(1 2)` reads one, and `+ - * /`, `expt`, `sqrt`, `exp`, `log` and
the trigonometric functions accept them. [sqrt](fn:sqrt) and [log](fn:log) of a negative real return a complex result.
[realpart](fn:realpart), [imagpart](fn:imagpart), [conjugate](fn:conjugate), [phase](fn:phase) and `abs` take them apart. The older names
[c+](fn:c+), [c*](fn:c*), [cexp](fn:cexp), [csqrt](fn:csqrt) and so on still work. [polynomial-roots](fn:polynomial-roots) finds all roots of a polynomial.

```
(sqrt -4)                        ; => #C(0.0 2.0)
(* #C(1 2) #C(3 4))              ; => #C(-5 10)
(polynomial-roots '(1 -6 11 -6)) ; => (1.0 2.0 3.0)
```

Special functions: [log-gamma](fn:log-gamma), [gamma-function](fn:gamma-function), [erf](fn:erf), [erfc](fn:erfc), [beta-inc](fn:beta-inc), [gamma-p](fn:gamma-p), [choose](fn:choose),
and the hyperbolic functions.

## Random numbers

The generator is xoshiro128** seeded through splitmix64, so a seed gives the same stream on every platform.
[rng-seed](fn:rng-seed) reseeds the default generator `*rng*`; [make-rng](fn:make-rng) makes independent ones. Draw with [rand-uniform](fn:rand-uniform),
[rand-int](fn:rand-int), [rand-normal](fn:rand-normal), [rand-gamma](fn:rand-gamma), [rand-poisson](fn:rand-poisson), [rand-binomial](fn:rand-binomial) and friends; [shuffle](fn:shuffle) and
[sample](fn:sample) permute and subsample.

```
(rng-seed 2024)
(loop repeat 3 collect (rand-normal 10.0 2.0))
```

## Matrices and linear algebra

A matrix is a row-major array of floats. Build one with [mat](fn:mat) from a list of rows, read and write with [mref](fn:mref), and combine with
[mat*](fn:mat*), [mat+](fn:mat+), [matrix-transpose](fn:matrix-transpose). Solve and factor with [matrix-solve](fn:matrix-solve), [matrix-inverse](fn:matrix-inverse), [matrix-det](fn:matrix-det),
[lu-decompose](fn:lu-decompose), [qr-decompose](fn:qr-decompose) (Householder), [least-squares](fn:least-squares), [cholesky](fn:cholesky), [eigen-symmetric](fn:eigen-symmetric) (Householder and QL), [eigenvalues](fn:eigenvalues)
(general, with complex pairs), [svd](fn:svd), [pseudo-inverse](fn:pseudo-inverse), [matrix-rank](fn:matrix-rank) and [condition-number](fn:condition-number).

```
(matrix-solve (mat '((4 3) (3 5))) #(1 2))
(eigenvalues (mat '((0 -1) (1 0))))   ; => (#C(0.0 -1.0) #C(0.0 1.0))
```

## Descriptive statistics and distributions

[mean](fn:mean), [variance](fn:variance), [std-dev](fn:std-dev), [median](fn:median), [quantile](fn:quantile), [skewness](fn:skewness), [kurtosis](fn:kurtosis), [correlation](fn:correlation), [spearman](fn:spearman),
[ranks](fn:ranks) and [describe-data](fn:describe-data) work on lists or vectors. Missing values are `NIL` (as [read-csv](fn:read-csv) produces them; see [Data Frames, Plotting, and Data Analysis](topic:data-analysis-manual)):
every descriptive statistic takes `:ignore-nil t` to leave them out, like R's `na.rm = TRUE` — `(mean (df-col df "LDH") :ignore-nil t)`.
Without it a `NIL` signals an error saying so. The two-variable functions (`covariance`, `correlation`, `spearman`, `weighted-mean`) drop the pairs in
which either value is `NIL`; `ranks` and `standardize` keep `NIL` in place; `(describe-data x :ignore-nil t)` adds `:missing`, the number left out.
Distributions follow R's naming: for each of normal, t, chi-square, F, gamma, beta,
binomial, Poisson, exponential, uniform and hypergeometric there is a density (`dnorm`), a cumulative function (`pnorm`, with `:lower nil` for the upper tail) and a quantile function (`qnorm`).
Examples: [pnorm](fn:pnorm), [qt](fn:qt), [pchisq](fn:pchisq), [pbinom](fn:pbinom).

## Hypothesis tests

Tests return an `htest` object that prints like R's output and has accessors `htest-statistic`, `htest-df`, `htest-p-value`,
`htest-estimate` and `htest-conf-int`. Available: [t-test](fn:t-test) (one sample, Welch, pooled, paired), [var-test](fn:var-test), [chisq-gof](fn:chisq-gof), [chisq-independence](fn:chisq-independence),
[anova-oneway](fn:anova-oneway), [kruskal-wallis](fn:kruskal-wallis), [mann-whitney](fn:mann-whitney) and [wilcoxon-signed-rank](fn:wilcoxon-signed-rank) (exact for small samples),
[fisher-exact](fn:fisher-exact), [binom-test](fn:binom-test), [cor-test](fn:cor-test) and [ks-test](fn:ks-test). [p-adjust](fn:p-adjust) corrects a list of p-values (Bonferroni, Holm, Hochberg, Benjamini-Hochberg,
Benjamini-Yekutieli). [bootstrap](fn:bootstrap), [bootstrap-ci](fn:bootstrap-ci) and [permutation-test](fn:permutation-test) resample. [permanova](fn:permanova) tests
whether groups differ in several variables at once.

```
(t-test '(0.7 -1.6 -0.2 -1.2 -0.1 3.4 3.7 0.8 0.0 2.0)
        :y '(1.9 0.8 1.1 0.1 -0.1 4.4 5.5 1.6 4.6 3.4))
```

## Models

[lm](fn:lm) fits ordinary least squares by Householder QR and reports coefficients, standard errors, t and p values, R-squared and the F test.
[glm](fn:glm) fits Gaussian, binomial (logit) and Poisson (log) models by iteratively reweighted least squares. [polyfit](fn:polyfit), [lm-predict](fn:lm-predict),
[lm-confint](fn:lm-confint) and [glm-predict](fn:glm-predict) round it out. The results match R on the reference problems in the test suite
(the `women` regression, Dobson's Poisson example, NIST Wampler 1).

### Weights, left-out cases and diagnostics

[lm](fn:lm) takes `:weights` (one non-negative weight per case; the error variances are taken to be inversely proportional to them) and
`:included` (a list of case numbers, counting from 0, or one true/false value per case). The cases left out are not used in the fit but still
get fitted values and residuals, so an outlier you removed shows you how far off the line it sits. [lm-refit](fn:lm-refit) and
[lm-exclude](fn:lm-exclude) refit an existing model with other weights or fewer cases.

The usual case diagnostics are functions of the fit, each returning a vector with one entry per case:
[lm-leverages](fn:lm-leverages) (the diagonal of the hat matrix), [lm-studentized-residuals](fn:lm-studentized-residuals),
[lm-externally-studentized-residuals](fn:lm-externally-studentized-residuals) and [lm-cooks-distances](fn:lm-cooks-distances).
[lm-diagnostics](fn:lm-diagnostics) puts them all in a data frame. A case that was left out has no Cook's distance (`NIL`), and its
studentized residual is divided by sigma times the square root of 1 + leverage, since the case did not help estimate sigma.

```
(def fit (lm separation travel-space))
(lm-cooks-distances fit)                     ; the 10th case, 0.84, stands out
(def fit2 (lm-exclude fit 9))                ; refit without it
(lm-diagnostics fit2)                        ; a data frame; case 9 now has included = NIL and cooks.d = NIL
```

## Optimization

[newtonmax](fn:newtonmax) and [nelmeadmax](fn:nelmeadmax) maximize a function of several variables, and [numgrad](fn:numgrad) and [numhess](fn:numhess)
differentiate one numerically. The function takes the parameters as one list (or vector, whichever you start from) and returns a number; to
minimize, maximize its negative. The calling conventions are XLISP-STAT's.

`newtonmax` is Newton's method with backtracking, after Dennis and Schnabel. The Hessian is made safe (the step is computed from -H plus
a multiple of the identity when -H is not positive definite), so it also climbs out of regions where the function is not concave.
The function may instead return `(value gradient)` or `(value gradient hessian)` when you have analytic derivatives. `:return-derivs t`
returns `(location value gradient hessian)`, and the standard errors of a maximum likelihood estimate are the square roots of the diagonal of
the inverse of the negative Hessian. `nelmeadmax` is the derivative-free Nelder-Mead simplex method, for functions that are not smooth.

```
(defun gllik (theta) ...)                     ; the log likelihood of a gamma sample, parameters (mu beta)
(newtonmax #'gllik (list 83.6 1.4))           ; prints the iterations; => (83.5172 1.67099)
(numgrad #'gllik '(83.5172 1.67099))          ; ~ (0 0): it is a maximum
(let ((h (numhess #'gllik '(83.5172 1.67099)))) ; standard errors (11.9976 0.402648)
  (mapcar #'sqrt (list (mref (matrix-inverse (mat-scale h -1.0)) 0 0) (mref (matrix-inverse (mat-scale h -1.0)) 1 1))))
(nelmeadmax #'gllik (list 83.6 1.4) :size '(6 .2) :verbose nil)
```

## Data frames, plotting and data analysis

Everything that works on tabular data has its own manual, [Data Frames, Plotting, and Data Analysis](topic:data-analysis-manual): data frames
([make-dframe](fn:make-dframe), [read-csv](fn:read-csv), [read-xlsx](fn:read-xlsx), [sqldf](fn:sqldf), reshaping and per-group functions), the built-in
datasets, distances, ordination and clustering, text, pixel and ggplot2-style plots, and a worked data-analysis walkthrough. The tests, models and
distributions in this manual are what that manual's analyses call.

## Symbolic mathematics

Expressions are ordinary Lisp lists such as `(+ (expt x 2) (* 3 x))`. [simplify](fn:simplify), [expand](fn:expand), [differentiate](fn:differentiate), [integrate](fn:integrate), [definite-integral](fn:definite-integral),
[taylor-series](fn:taylor-series), [substitute-expr](fn:substitute-expr), [evaluate-expr](fn:evaluate-expr) and [expr->string](fn:expr->string) form a small Macsyma-style layer; polynomials as coefficient lists have
[poly*](fn:poly*), [poly-divide](fn:poly-divide), [poly-gcd](fn:poly-gcd) and friends.

```
(differentiate '(* (sin x) (exp x)) 'x)
(integrate '(+ (expt x 2) 2) 'x)
```

## XLISP-STAT compatibility

XLISP-STAT (Tierney's *Lisp-Stat*) made arithmetic work on whole data sets: `(+ x y)`, `(sqrt x)` and `(normal-cdf x)` accept lists and
vectors and return lists and vectors. NeoGenera has the same idioms in the package `XLISP-STAT` (nickname `XLS`), which uses `COMMON-LISP` but
shadows the arithmetic functions. Type `(in-package :xlisp-stat)` or run the listener command **Set Lisp Context XLisp-Stat**, and the examples in the book
run as written (except that the interactive plots, prototype objects and menus and dialogs are not there).

```
(in-package :xlisp-stat)
(def x '(90 10 60 186 61 49 14 24 56 20 79 84 44 59 29 118 25 156 310 76 26 44 23 62 130 208 70 101 208))
(/ (- x (mean x)) (standard-deviation x))      ; standardised: a list
(^ (/ (mean x) (standard-deviation x)) 2)      ; 1.39128
(newtonmax #'gllik (list 83.6 1.4))            ; Chapter 12 of the book, unchanged
(sqrt (diagonal (inverse (- (numhess #'gllik '(83.5172 1.67099))))))
```

A vectorized function applied to compound data (lists, vectors, matrices and two-dimensional arrays, nested to any depth) applies to
corresponding elements; a scalar stands for itself everywhere; the result is a list if the first compound argument is a list, a vector if it
is a vector. Compound arguments must have the same length. The vectorized functions are `+ - * / ^ ** expt`, the comparisons
`< <= = /= >= >`, `abs sqrt exp log sin cos tan asin acos atan floor ceiling round truncate rem mod float random log-gamma pmax pmin map-elements`;
`sum prod max min count-elements` reduce over every element of every argument.

Also in the package, with the book's meanings:

* data: `iseq rseq repeat select which if-else order rank sort-data difference copy-vector`, and `def`, `undef`, `variables`, `*variables*`;
  `read-data-file` and `read-data-columns` read text files of numbers;
* statistics: `standard-deviation interquartile-range fivnum quantile covariance-matrix` (`mean` and `median` are the usual ones);
* distributions, all vectorized in their parameters: `normal- t- chisq- f- gamma- beta- cauchy-` with `-cdf -dens -quant -rand`,
  `binomial-` and `poisson-` with `-cdf -pmf -quant -rand`, `uniform-rand`, and `bivnorm-cdf` (the standard bivariate normal distribution
  function, computed by Plackett's identity and Gauss-Legendre quadrature; accurate to about 1e-10);
* matrices (the results are NeoGenera `matrix` structures; lists of rows and two-dimensional arrays are accepted as arguments):
  `matrix matrixp transpose inverse determinant solve matmult diagonal inner-product outer-product cross-product bind-columns bind-rows
  column-list row-list`;
* regression: `(regression-model x y :intercept :print :weights :included :predictor-names)` prints the book's summary and returns an `lm` fit,
  and `(send model :coef-estimates)`, `:residuals`, `:leverages`, `:cooks-distances`, `:studentized-residuals`, `:included` (which changes the
  cases in the model, in place) and the other regression messages work on it; `(send model :help)` lists them. `send` understands only
  regression models;
* static plots: `plot-points plot-lines histogram boxplot quantile-plot plot-function` draw once, as the rest of NeoGenera's plots do.

Two honest differences: `(/ 1 3)` is the exact ratio 1/3, as in Common Lisp, and the book's own numbers for the bicycle regression
(sigma-hat 0.6821, a standard error of 1.0667) and the aircraft example (maximum at 83.6173, criterion -166.347) contain digit typos in the text:
the true values, which NeoGenera reproduces, are 0.5821, 1.0567, 83.5172 and -155.347.
