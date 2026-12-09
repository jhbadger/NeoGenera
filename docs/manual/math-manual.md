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

### Patterns and rewrite rules

Rules rewrite expressions by pattern, in the manner of Mathematica's `ReplaceAll`. In a pattern, `?x` matches any one expression, `??x` matches a run of arguments, and `?_`
matches without binding; `(:test pat fn)`, `(:and ..)`, `(:or ..)` and `(:not pat)` constrain a match. The heads `+`, `*`, `and` and `or` match their arguments in any order.
[pattern-match](fn:pattern-match) returns the bindings, and [pattern-binding](fn:pattern-binding) reads one.

```
(pattern-match '(+ (sin ?x) ??rest) '(+ a (sin 3) b))     ; ?x = 3, ??rest = (a b)
(replace-all '(f 1 2 3) '(((f ??a) (g ??a))))              ; (g 1 2 3)
(replace-repeated '(+ (* 2 x) (* 3 x))
                  '(((+ (* ?c ?x) (* ?d ?x)) (* (+ ?c ?d) ?x)))
                  :normalize #'simplify)                    ; (* 5 x)
```

[replace-all](fn:replace-all) makes one top-down pass and does not rescan its results; [replace-repeated](fn:replace-repeated) repeats to a fixed point and signals an error after
`:limit` passes. A rule is `(lhs rhs)` or `(lhs rhs :when guard)` in a list, or a [make-rule](fn:make-rule) object; the right-hand side may be `(:call fn)` to compute it from the
bindings. [defrules](fn:defrules) names a rule set for [apply-rules](fn:apply-rules). The queries [expr-cases](fn:expr-cases), [expr-count](fn:expr-count), [expr-free-p](fn:expr-free-p),
[expr-match-p](fn:expr-match-p) and [expr-position](fn:expr-position) search an expression for a pattern. [set-expr-attributes](fn:set-expr-attributes) declares other flat or orderless heads.
There is no `Optional`: write `(:or (* ?c ?x) ?x)`. See `docs/design/symbolic.md` for the plan to build limits, equation solving and more on this engine.

### Polynomials, rational functions and factoring

Polynomials in any number of variables work directly on expressions. A variable is a symbol or any subexpression that is not a sum, product or integer power, such as `(sin x)`;
coefficients are exact rationals. [poly-variables](fn:poly-variables), [poly-coefficient](fn:poly-coefficient), [poly-coefficient-list](fn:poly-coefficient-list),
[poly-exponent](fn:poly-exponent) and [collect-terms](fn:collect-terms) look at the structure in one variable; [poly-quotient](fn:poly-quotient) and [poly-remainder](fn:poly-remainder)
divide; [polynomial-gcd](fn:polynomial-gcd), [polynomial-lcm](fn:polynomial-lcm), [poly-resultant](fn:poly-resultant) and [poly-discriminant](fn:poly-discriminant) work with symbolic coefficients.

```
(polynomial-gcd '(- (expt x 2) (expt y 2)) '(+ (expt x 2) (* 2 x y) (expt y 2)))   ; (+ x y)
(poly-discriminant '(+ (* a (expt x 2)) (* b x) c) 'x)                              ; b^2 - 4ac
(together '(+ (/ 1 x) (/ 1 y)))                                                      ; (/ (+ x y) (* x y))
(cancel '(/ (- (expt x 2) 1) (- x 1)))                                               ; (+ 1 x)
(factor '(+ (expt x 4) 4))                                                           ; (x^2 - 2x + 2)(x^2 + 2x + 2)
(factor '(- (expt x 4) (expt y 4)))                                                  ; (x - y)(x + y)(x^2 + y^2)
(apart '(/ 1 (- (expt x 2) 1)))                                                      ; 1/(2(x-1)) - 1/(2(x+1))
```

[together](fn:together) and [cancel](fn:cancel) return `(/ numerator denominator)` with integer coefficients. [factor](fn:factor) factors over the integers (a quotient is cancelled first);
[factor-square-free](fn:factor-square-free) only separates repeated factors; [apart](fn:apart) takes a rational function of one variable with rational coefficients.
Factoring several variables works by Kronecker substitution, so it suits modest degrees: if the one-variable image would have a degree above `*factor-max-degree*` (160), the polynomial
is returned unfactored. Floating-point coefficients are an error: convert with `rational` first.

### Series, limits, sums and integrals

[series](fn:series) expands an expression about a point as Mathematica's `SeriesData` does, as `(series-data x x0 (c0 c1 ...) nmin nmax den)`: the terms are `c_k (x - x0)^((nmin+k)/den)`
up to an error of order `nmax/den`. The point may be `infinity` (a series in `1/x`), poles give negative powers, and `sqrt` gives fractional ones. An exact polynomial or Laurent expression
comes back as an ordinary expression. Logarithmic and essential singularities (`log x` at 0, `exp(1/x)`) are errors. [series-normal](fn:series-normal) turns series data back into an
expression, [series-coefficient](fn:series-coefficient) reads one coefficient, and [residue](fn:residue) is the coefficient of `(x - x0)^-1`.

[limit](fn:limit) decides most limits by series, then falls back on infinity arithmetic and L'Hopital's rule for the rest. It returns a value, `infinity`, `(- infinity)`, or `indeterminate`
(the sides differ, or the function oscillates); an undecidable limit is an error. `:direction :above` or `:below` selects a side.

```
(series '(/ (sin x) x) 'x 0 4)                  ; (series-data x 0 (1 0 -1/6 0 1/120) 0 5 1)
(residue '(/ 1 (- (expt x 2) 1)) 'x 1)          ; 1/2
(limit '(expt (+ 1 (/ 1 x)) x) 'x 'infinity)    ; (exp 1)
(limit '(/ 1 x) 'x 0 :direction :below)         ; (- infinity)
(limit '(* x (log x)) 'x 0 :direction :above)   ; 0
```

[symbolic-sum](fn:symbolic-sum) and [symbolic-product](fn:symbolic-product) give closed forms: polynomials (Faulhaber), polynomial times geometric terms, telescoping rational terms, the p-series
(`pi^2/6` and `(zeta 3)`), the exponential series, and, for sums to `infinity`, the limit of the finite closed form. Products come out in factorials, powers and exponentials. With integer
bounds the terms are simply added. [integrate](fn:integrate) tries the basic table and then rational functions by partial fractions, `log`, `atan`, `asin`, `acos`, `sinh`, `cosh`, `tan`, `tanh`,
powers of `sin`, `cos` and `tan`, products `sin^m cos^n` (an odd power by substitution, two even ones by the double angle), square roots of quadratics, `exp` times `sin` or `cos`, polynomials times `exp`, `sin`, `cos`, `log` or `atan` (by parts), and u-substitution. Every antiderivative found
by these later methods is verified by differentiating it at sample points, so an integral with no elementary antiderivative (`sin(x^2)`) is an error, never a wrong answer.
[definite-integral](fn:definite-integral) takes `infinity` as a bound.

```
(symbolic-sum '(expt k 2) 'k 1 'n)              ; n/6 + n^2/2 + n^3/3
(symbolic-sum '(/ 1 (* k (+ k 1))) 'k 1 'infinity)   ; 1
(symbolic-product 'k 'k 1 'n)                   ; n!
(integrate '(* x (exp x)) 'x)                   ; x e^x - e^x
(definite-integral '(exp (* -1 x)) 'x 0 'infinity)   ; 1
```

Vector calculus works on lists of expressions: [gradient](fn:gradient), [divergence](fn:divergence), [curl](fn:curl) (three components), [laplacian](fn:laplacian), [jacobian](fn:jacobian)
and [hessian](fn:hessian) (lists of rows), and [wronskian](fn:wronskian). The elementary functions known to `simplify`, `differentiate` and `evaluate-expr` now include `atan`, `asin`, `acos`, `sinh`,
`cosh`, `tanh` and `factorial`, and `sin`, `cos` and `tan` are exact at multiples of `pi/6` and `pi/4`.

### Identities and transforms

[simplify](fn:simplify) is purely algebraic. [full-simplify](fn:full-simplify) also applies identity rules written with the rewrite engine (the list `*identity-rules*`): `exp(a) exp(b) = exp(a+b)`,
`sin^2 + cos^2 = 1`, `1 - sin^2 = cos^2`, `cosh^2 - sinh^2 = 1`, and the parity of `sin`, `tan` and `cos`. It tries the expression as it is, expanded and combined over a common denominator, and returns
the smallest result; [trig-expand](fn:trig-expand) expands `sin`, `cos`, `tan`, `sinh` and `cosh` of sums and integer multiples (`cos 2x = cos^2 x - sin^2 x`) and [trig-reduce](fn:trig-reduce) goes the other way, turning products and powers of `sin` and `cos` into sums of multiple angles (`sin^2 x = 1/2 - cos(2x)/2`); [wronskian](fn:wronskian) uses `full-simplify`, so the Wronskian of `sin` and `cos` is `-1`. Add rules by pushing `make-rule` objects onto `*identity-rules*`.

[laplace-transform](fn:laplace-transform) handles sums of terms constant times `t^n` times `exp(a t)` times `sin`, `cos`, `sinh` or `cosh` of `b t` (powers of `t` by differentiating in `s`), and returns
a rational function; [inverse-laplace-transform](fn:inverse-laplace-transform) takes a proper rational function of `s` with rational coefficients (partial fractions: exponentials times powers of `t` for
linear factors, damped sines and cosines or hyperbolic functions for irreducible quadratics, repeated to any power). [z-transform](fn:z-transform) and [inverse-z-transform](fn:inverse-z-transform) do the same for
sequences `n^k r^n` times `sin` or `cos` of `b n` (a pole at 0 gives `(kronecker-delta n k)`; complex poles give `rho^n` times cosines and sines, irrational real ones two real powers), and [generating-function](fn:generating-function) is the Z transform with `z = 1/x`.
[fourier-transform](fn:fourier-transform) and [inverse-fourier-transform](fn:inverse-fourier-transform) use Mathematica's convention `1/sqrt(2 pi) integral f(t) exp(i w t) dt` and know the Gaussian
`exp(-a t^2)`, `exp(-a abs(t))` and `1/(t^2 + a^2)`, with `a` taken as positive. Anything else is an error.

```
(laplace-transform '(* t (exp (* -2 t))) 't 's)           ; 1/(s+2)^2, as (/ 1 (+ 4 (* 4 s) (expt s 2)))
(inverse-laplace-transform '(/ (+ s 3) (+ (expt s 2) (* 2 s) 5)) 's 't)   ; e^-t (cos 2t + sin 2t)
(generating-function '(expt n 2) 'n 'x)                    ; (x + x^2)/(1 - x)^3
(fourier-transform '(exp (* -1 (expt t 2))) 't 'w)         ; exp(-w^2/4) / sqrt 2
(full-simplify '(+ (expt (sin x) 2) (expt (cos x) 2)))      ; 1
```

### Special functions and symbolic probability

The symbolic layer knows `(gamma x)`, `(loggamma x)`, `(digamma x)`, `(polygamma n x)`, `(beta a b)`, `(erf x)`, `(erfc x)`, `(zeta s)`, `(lambert-w x)`, `(bessel-j n x)` and `(bessel-i n x)` (integer order), the
constants `euler-gamma` and `pi`, and the imaginary unit `i`. `evaluate-expr` computes them numerically (real arguments); `simplify` gives exact values at integer and half-integer points (`(gamma 7/2)` is
`15/8 sqrt(pi)`, `(zeta 4)` is `pi^4/90`, `(digamma 4)` is `11/6 - euler-gamma`, `(beta 1/2 1/2)` is `pi`) and leaves poles alone; `differentiate` has the rules (`gamma' = gamma digamma`,
`erf' = 2/sqrt(pi) exp(-x^2)`, `W' = W/(x(1+W))`, `J_n' = (J_(n-1) - J_(n+1))/2`, ...); `integrate` knows `exp` of a quadratic with negative leading coefficient (as `erf`), `erf`, `erfc` and `digamma`;
`series` and `limit` work through them (`(series '(lambert-w x) 'x 0 4)` is `x - x^2 + 3/2 x^3 - 8/3 x^4`, and the Gaussian integral over the real line is `sqrt(pi)`).

A distribution is a list: `(normal mu sigma)`, `(uniform a b)`, `(exponential rate)`, `(gamma shape scale)`, `(chi-square k)`, `(cauchy x0 g)`, `(poisson rate)`, `(binomial n p)`, `(bernoulli p)`,
`(geometric p)`; parameters may be symbols. [distribution-pdf](fn:distribution-pdf), [distribution-cdf](fn:distribution-cdf), [distribution-mean](fn:distribution-mean) and
[distribution-variance](fn:distribution-variance) give the formulas; [moment-generating-function](fn:moment-generating-function) and [characteristic-function](fn:characteristic-function) (the same at `i t`);
[distribution-moment](fn:distribution-moment) reads `E[X^k]` from the series of the generating function; [expectation](fn:expectation) of a polynomial times `exp(a x)` comes from it too, and anything else is
integrated or summed against the density; [probability](fn:probability) takes conditions such as `(< x 1)`, `(and (> x 1) (< x 3))` and `(= x 2)`. The gamma and chi-square distribution functions use the regularized incomplete gamma function `(gamma-p k x)` (closed forms for integer and half-integer `k`), and `(beta-distribution a b)` uses `(beta-inc a b x)`; the
Poisson and binomial ones need an integer argument. The heads `gamma-p`, `gamma-q` (regularized lower and upper incomplete gamma) and `beta-inc` are numeric, simplify to elementary functions where `a` is an integer (or `1/2`),
and differentiate with respect to `x`.

```
(distribution-moment '(exponential lam) 3)                  ; 6/lam^3
(expectation '(exp (* 2 x)) 'x '(normal 0 1))               ; e^2
(characteristic-function '(normal mu sigma) 't)             ; exp(i mu t - sigma^2 t^2 / 2)
(probability '(and (> x -1) (< x 1)) 'x '(normal 0 1))      ; erf(1/sqrt 2)
(expectation '(/ 1 (+ x 1)) 'x '(uniform 0 1))              ; log 2
(definite-integral '(exp (* -1 (expt x 2))) 'x '(- infinity) 'infinity)   ; sqrt(pi)
```

### Solving equations

An equation is `(= lhs rhs)` or an expression taken to equal zero. [solve](fn:solve) returns a list of solutions, each an alist `((var . value) ...)`; none gives `nil`. With one unknown it factors
polynomials (rational roots, then the quadratic formula for irreducible quadratics, also with symbolic coefficients), cancels rational functions, and inverts `exp`, `log`, `sqrt`, `sin`, `cos`, `tan`
and `atan` (principal branch). With several unknowns it computes a [groebner-basis](fn:groebner-basis) and solves from the last variable up; a free variable stays as a parameter. Every solution is
checked against the original equations, so a root introduced by squaring is dropped. Complex roots appear as square roots of negative numbers, `(expt -4 1/2)`, or through the symbol `i`. Irreducible cubics and quartics are solved by the Cardano and Ferrari formulas (an exact
but unwieldy expression, correct to rounding error even when the roots are real and the formula passes through complex numbers); a quintic or higher irreducible factor is an error. With `:families t`, `sin`, `cos`,
`tan` and `exp` equations return all their solutions with integer parameters `k1`, `k2`, ...: `(solve '(= (sin x) 1/2) 'x :families t)` gives `pi/6 + 2 pi k1` and `5 pi/6 + 2 pi k1`. [roots](fn:roots) gives all roots of a
polynomial with multiplicity, as floating point numbers for irreducible factors of degree 3 or more; [find-root](fn:find-root) is Newton's method with the symbolic derivative, or
bisection on a bracket `(lo hi)`; [eliminate](fn:eliminate) removes variables from a set of polynomials.

```
(solve '((+ (* x y) -6) (+ x y -5)) '(x y))     ; (((x . 3) (y . 2)) ((x . 2) (y . 3)))
(solve '(= (log (+ x 1)) 3) 'x)                  ; x = e^3 - 1
(eliminate '((- x (expt t 2)) (- y (expt t 3))) '(t))   ; x^3 - y^2: the cusp
(find-root '(- (cos x) x) 'x 1)                  ; 0.7390851332151607
```

[dsolve](fn:dsolve) solves ordinary differential equations. The unknown is written `(y x)` and its derivatives `(diff (y x) x)` and `(diff (y x) x n)`; initial conditions are `(= (y 0) 1)` and
`(= (diff (y 0) x) 0)`. It returns a list of expressions for `y(x)` with constants `c1`, `c2`, ... It handles linear equations with constant rational coefficients of any order (repeated and complex
characteristic roots; forcing terms polynomial times `exp(a x)` times `cos` or `sin(b x)`, with resonance), first-order linear equations with variable coefficients, and first-order separable
equations. [rsolve](fn:rsolve) does the same for linear recurrences with constant coefficients, written `(a n)`, `(a (+ n 1))`, with forcing terms polynomial(n) times `r^n`;
[recurrence-table](fn:recurrence-table) lists the values of a recurrence from its initial conditions. Each solution is verified against the equation before it is returned.

```
(dsolve '((= (diff (y x) x) (* -1 x (expt (y x) 2))) (= (y 0) 1)) 'y 'x)    ; (2/(2 + x^2))
(dsolve '(= (+ (diff (y x) x 2) (y x)) (cos x)) 'y 'x)                       ; c1 cos x + c2 sin x + (x/2) sin x
(rsolve '((= (a (+ n 2)) (+ (a (+ n 1)) (a n))) (= (a 0) 0) (= (a 1) 1)) 'a 'n)   ; Binet's formula
(recurrence-table '((= (a (+ n 2)) (+ (a (+ n 1)) (a n))) (= (a 0) 0) (= (a 1) 1)) 'a 'n 0 10)
```

### Wolfram syntax

The symbolic layer can be driven in the notation of the Wolfram Language, which is how most people write mathematics for a computer
algebra system. This is a reader for that syntax and a table of the functions of the layer under their Wolfram names, not an
implementation of the Wolfram Language: there is no `Module`, `Block` or `With`, no rule-based pattern matching beyond the arguments of a
definition, no `Plot`, and a name the tables do not know is an ordinary symbol.

```
(wl "Integrate[x^2, x]")                     ; => (* 1/3 (EXPT X 3)): parse, evaluate, return a Lisp expression
(wl-string "Solve[x^2 == 1, x]")             ; => "{{x -> 1}, {x -> -1}}": the same, written as Wolfram text
(wl-form "Sin[x]^2 + 1")                     ; => (+ (EXPT (SIN X) 2) 1): parse only, nothing evaluated
(wl-format '(+ x (expt y 2)))                ; => "x + y^2": a Lisp expression as Wolfram text
```

and in the Listener `:wl Integrate[x^2, x]` evaluates the rest of the line and prints Wolfram text. [wl](fn:wl) returns Lisp data,
so its results go straight into the other functions of the layer; [wl-string](fn:wl-string), [wl-form](fn:wl-form) and
[wl-format](fn:wl-format) are the others.

**Syntax.** Calls `f[x, y]`, lists `{a, b}`, numbers (`1.5` is a double float, `1/2` a rational), strings, `(* comments *)`; the operators
`+ - * / ^ !` (factorial), implicit multiplication (`2 x`, `x y`, `2(x + 1)`), `== != < > <= >=`, `&& || !`, rules `x -> v`, replacement
`expr /. rules`, `f @ x`, `x // f`, `f /@ list` (Map), `f @@ list` (Apply), `;` between statements, `=` and `:=`, pure functions `body &` with
the slots `#`, `#1`, `#2`, parts `list[[i]]`, derivatives `y'[x]` and `y''[x]`, and `x ~ dist` for a random variable with a distribution. They bind as in Wolfram:
`-x^2` is minus x squared, `a/b/c` is `(a/b)/c`, `2^3^2` is `2^(3^2)`. Wolfram names are written with a capital (`Sin`, `Integrate`, `Pi`, `E`, `I`,
`Infinity`); `Sqrt`, `Cot`, `Sec`, `Csc`, `ArcSinh` and the like are rewritten in terms of what the layer has. A syntax error names the place.

**Programming.** The reader keeps a *session*: `x = 3` gives `x` a value, `x := expr` one that is worked out each time it is used, and
`f[x_] := x^2 + 1` defines a function (`f[x_, y_]` has two arguments; `x_Integer`, `x_Real`, `x_Rational`, `x_Number`, `x_Symbol`, `x_String`
and `x_List` only match what they name; `_` matches anything without naming it). Definitions with literal arguments (`fib[0] = 0`) are tried
before the general ones, whatever the order they were made in, so `fib[n_] := fib[n - 1] + fib[n - 2]` works; a definition with the same
pattern replaces the old one; nested calls are limited to 250 so that runaway recursion is an error, not a hang. `Clear[x, f]` forgets
names, and `(wl-reset)` forgets everything; the built-in names (`Pi`, `Sin`, `Integrate`, ...) cannot be assigned to. The session is the value
of `*wl-session*`: a program can bind its own, and a notebook has one for itself. A pattern variable that holds a function can be called
(`twice[f_, x_] := f[f[x]]`), and so can a variable that holds a pure function (`sq = #^2 &; sq[7]`).

Lists are values: `{1, 2, 3} + 10`, `2 {a, b}`, `{1, 2} {3, 4}`, `Sin[{0, Pi/2}]` and the like work on each element, and lists of unequal length are
an error. `Table[expr, {i, n}]` (also `{i, a, b}`, `{i, a, b, step}`, `{i, {v1, v2}}`, a count `n`, and several iterators for a nested
table), `Range`, `Map`, `Apply`, `Select`, `Fold`, `Nest`, `NestList`, `Length`, `First`, `Last`, `Rest`, `Most`, `Reverse`, `Join`, `Append`,
`Prepend`, `Total`, `Max`, `Min`, `Sort`, `Flatten`, `Part`, `Take`, `Drop`, `MemberQ` and `Mean` of a list work on them. Numbers are
worked out at once (`2 + 5` is 7, `2^3` is 8, `3!` is 6) and comparisons of numbers are `True` or `False`, which `If[cond, a, b]` and
`Select` use, with `And`, `Or`, `Not`; `Mod`, `Quotient`, `Floor`, `Ceiling`, `Round`, `GCD`, `LCM`, `EvenQ`, `OddQ`, `PrimeQ`, `Factorial`
and `Abs` work on numbers and leave a call with symbols in it as it is. A comparison with symbols in it stays an equation, for `Solve`.
`Roots[eq, x]` and `Reduce[eqs, vars]` give the solutions as a condition (`x == 1 || x == -1`, `x == 2 && y == 1`; `Reduce` does equations, not
inequalities), `NSolve` gives them as numbers, and `Eliminate[eqs, vars]` removes variables from equations. [wl-statements](fn:wl-statements) cuts a
text into the statements a notebook cell has: a line that completes an expression ends one. Lists that the Lisp functions return are plain
lists; inside the evaluator they carry a tag, which `wl` takes off.

**Variables.** A name that is not a Wolfram name is a variable, and becomes a Lisp symbol by upper-casing it, so `x` and `X` are the same variable and
results are written back in lower case. The exceptions are `i`, `pi`, `infinity` and `euler-gamma` written in lower case, which stay different from the
constants `I`, `Pi`, `Infinity` and `EulerGamma`, so `Sum[i, {i, 1, n}]` sums over a variable called `i`. Variables are interned in the current package.
A function the tables do not know, such as `Foo[1, 2]` or the `y[x]` of an equation, becomes a list headed by its upper-cased name, `(foo 1 2)`.

**Functions.** Calculus: `Integrate` (indefinite, `{x, a, b}`, several iterators), `D` (`D[f, x]`, `D[f, {x, n}]`, `D[f, x, y]`), `Limit` (with `Direction -> 1` or `-1`),
`Series`, `Normal`, `Residue`, `Sum`, `Product`, `Grad`, `Div`, `Curl`, `Laplacian`, `Wronskian`. Algebra: `Simplify`, `FullSimplify`, `Expand`, `Factor`,
`Together`, `Cancel`, `Apart`, `Collect`, `TrigExpand`, `TrigReduce`, `Solve` (a rule list comes back), `FindRoot`, `PolynomialGCD`, `PolynomialLCM`,
`PolynomialQuotient`, `PolynomialRemainder`, `Resultant`, `Discriminant`, `Coefficient`, `CoefficientList`, `Exponent`, `GroebnerBasis`. Equations of change: `DSolve`,
`RSolve` (initial conditions as `y[0] == 1` and `y'[0] == 0`). Transforms: `LaplaceTransform`, `InverseLaplaceTransform`, `ZTransform`, `InverseZTransform`,
`FourierTransform`, `InverseFourierTransform`, `GeneratingFunction`. Probability: `NormalDistribution`, `UniformDistribution[{a, b}]`, `ExponentialDistribution`,
`GammaDistribution`, `ChiSquareDistribution`, `CauchyDistribution`, `PoissonDistribution`, `BinomialDistribution`, `BernoulliDistribution`, `GeometricDistribution`
with `PDF`, `CDF`, `Mean`, `Variance`, `Moment`, `MomentGeneratingFunction`, `CharacteristicFunction`, `Expectation[f, x ~ d]` and `Probability[cond, x ~ d]`.
Also `N` and `/.`. Elementary and special functions (`Sin`, `Exp`, `Log`, `Gamma`, `Erf`, `Zeta`, `BesselJ`, `ProductLog`, ...) are values in expressions; an
expression that is not itself a command is simplified, so `Sin[Pi/6]` is `1/2` and `Gamma[5]` is `24`. Each function does what its Lisp counterpart does, with
the same limits: where the layer signals an error, so does `wl`. The conventions of the layer carry over unchanged (the Fourier transform's constants, the
parameters of the distributions); `Series` returns a `SeriesData[x, x0, {coefficients}, nmin, nmax, den]` as Wolfram does, and `Normal` turns it into a polynomial.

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
