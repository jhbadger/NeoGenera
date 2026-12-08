# Symbolic mathematics: Mathematica-inspired extensions

Status: design (2026-12-05). Phases S1 (the rewrite engine, `lisp/math/81-rewrite.lisp`), S2 (polynomials,
`82-polynomial.lisp` and `83-factor.lisp`) and S3 (calculus: `84-series.lisp`, `85-limit.lisp`, `86-sums.lisp`,
`87-integrate.lisp`, `88-vector-calculus.lisp`) S4 (solving: `89-groebner.lisp`, `89-solve.lisp`, `89-dsolve.lisp`) and S5 (transforms: `91-transforms.lisp`, plus the identity rules in `81-identities.lisp`) and S6 (special functions and probability: `92-special.lisp`, `93-probability.lisp`) and S7 (the Wolfram syntax reader and printer, `94-wolfram.lisp`) are implemented.

## Motivation

`lisp/math/80-symbolic.lisp` is a 259-line Macsyma-style layer: `simplify`, `expand`, `differentiate`,
`integrate` (polynomials, powers, `exp`, `sin`, `cos`, linear arguments), `taylor-series`, single-variable
polynomials as coefficient lists, and `solve-linear` / `solve-quadratic`. It has no limits, no equation
systems, no pattern matching, and no multivariate polynomials.

The Woxi project (a Wolfram Language interpreter in Rust) tracks every Wolfram Language function in
`functions.csv`. Of 6,481 entries, 3,579 are implemented, and its symbolic core is largely covered. We use
that list as a menu of what is worth having, not as a specification. The Wolfram language is the
inspiration; we do not aim for compatibility.

## Goals and non-goals

Goals:

* Keep expressions as ordinary Lisp lists so that the existing functions, the Prolog and Joshua tools and
  the notebook keep working on them.
* Make rules the unit of extension: a new identity should be one line in a rule set, not a new Lisp function.
* Return an expression unevaluated (or signal a clear error) when a method does not apply. Never return a
  wrong answer silently.
* Validate every result numerically or against a known closed form.

Non-goals: full Risch integration, a Wolfram Language reader as a first step (see Open questions), symbolic
assumptions beyond simple type facts, and compatibility with Mathematica output forms.

## Representation

Expressions stay as prefix lists: `(+ (expt x 2) (* 3 x))`. Heads are lower-case Lisp symbols. Wolfram
names map as follows:

| Wolfram | NeoGenera |
|---|---|
| `Plus`, `Times`, `Power` | `+`, `*`, `expt` |
| `Sin[x]`, `Exp[x]`, `Log[x]` | `(sin x)`, `(exp x)`, `(log x)` |
| `x_`, `x__`, `_` | `?x`, `??x`, `?_` |
| `lhs -> rhs` | `(lhs rhs)` in a rule list, or `(make-rule lhs rhs)` |
| `/;` condition | `:when` guard function |
| `ReplaceAll`, `ReplaceRepeated` | `replace-all`, `replace-repeated` |
| `Cases`, `Count`, `Position`, `FreeQ`, `MatchQ` | `expr-cases`, `expr-count`, `expr-position`, `expr-free-p`, `expr-match-p` |

Canonical order comes from the existing `simplify`. The rewrite engine does not simplify by itself; callers
pass `:normalize #'simplify` when they want normalisation after each rewrite.

Multivariate polynomials (S2) will be sparse: a sorted list of `(exponent-vector . coefficient)` over an
explicit variable list. The univariate coefficient lists in `80-symbolic.lisp` stay as they are.

## S1: the rewrite engine

### Pattern grammar

* `?x` matches any one expression and binds it. A repeated `?x` must match `equal` values.
* `??x` matches zero or more arguments in an argument list and binds them as a list.
* `?_` and `??_` match without binding.
* `(:test pattern fn)` matches `pattern`, then requires `(fn matched-expression)`.
* `(:and p ...)`, `(:or p ...)`, `(:not p)`.
* Any other atom matches by `equal`. A list matches a list whose head matches and whose arguments match.
  The head may itself be a variable: `(?h ?x)`.

### Attributes

Heads can be `:flat`, `:orderless`, or both. `+`, `*`, `and` and `or` are both. For an orderless head the
arguments match in any order, found by backtracking. For a flat head, the last bare variable in the
pattern may absorb several leftover arguments: `(+ ?a ?b)` against `(+ x y z)` gives `?a` = `x` and
`?b` = `(+ y z)`. An orderless pattern may contain at most one `??` variable, which takes everything left.
`set-expr-attributes` changes the table.

Deviations from Mathematica: there is no `Optional` (write `(:or (* ?c ?x) ?x)`), no `Default`, and no
automatic flattening of nested sums in the expression being matched. Call `simplify` first if the input
may be unflattened.

### Matching algorithm

Matching is written in continuation-passing style: a matcher takes the bindings so far and a continuation,
and returns the continuation's result, or `nil` to backtrack. This gives backtracking over sequence
variables and orderless arguments with no explicit search stack. The worst case for an orderless pattern
with n arguments is factorial in n; real rules have two or three, and `replace-repeated` has a pass limit.

### Rules and replacement

* A rule is `(make-rule lhs rhs :when guard)`. The right-hand side is a template (pattern variables are
  substituted, `??x` is spliced) or `(:call fn)`, where `fn` is called with the binding alist.
* `replace-all` works top-down and tries the rules in order at each node. When a rule fires, the result is
  not rescanned in that pass. It never rewrites heads.
* `replace-repeated` repeats `replace-all` to a fixed point and signals an error after `:limit` passes
  (default 1000).
* `defrules` names a rule set; `apply-rules` is `replace-repeated` with that set.

## S2: polynomials and factorisation (as built)

Files: `82-polynomial.lisp` (sparse polynomials, gcd, resultants, rational functions) and `83-factor.lisp`
(factorisation, partial fractions). The names differ a little from the plan above, to stay clear of Common
Lisp and `loop` symbols: `collect-terms` (not `collect`), `polynomial-gcd`, `polynomial-lcm`, and `poly-` prefixes
for the rest.

| Function | Meaning |
|---|---|
| `poly-variables`, `poly-coefficient`, `poly-coefficient-list`, `poly-exponent`, `collect-terms` | structure of an expression as a polynomial in a chosen variable |
| `poly-quotient`, `poly-remainder` | division in one variable (the divisor's leading coefficient must be a number) |
| `polynomial-gcd`, `polynomial-lcm`, `poly-resultant`, `poly-discriminant` | in any number of variables, with symbolic coefficients |
| `together`, `cancel` | rational functions as `(/ numerator denominator)`, integer coefficients, positive denominator |
| `factor`, `factor-square-free` | factorisation over the integers; a quotient is cancelled and both sides factored |
| `apart` | partial fractions of a rational function of one variable with rational coefficients |

Representation. An `mpoly` is a list of `(exponent-list . coefficient)` terms in descending lexicographic order over
a variable list that all operands share. A variable is any *generator*: a symbol, or a subexpression that is not a
sum, product, quotient or integer power, so `(sin x)` and `(expt x 1/2)` are variables like any other. Coefficients
are exact rationals; a float is rejected with an error. Expressions go through `simplify` first, so equivalent
inputs give the same variables.

Algorithms.

* **gcd:** primitive pseudo-remainder sequences, recursing on the content with respect to the main variable.
  Resultants use fraction-free (Bareiss) elimination on the Sylvester matrix; the discriminant is
  `(-1)^(n(n-1)/2) Res(f, f') / lc`.
* **Squarefree decomposition:** Yun's algorithm with respect to the main variable.
* **Univariate factoring:** the polynomial is made monic by the substitution `y = lc x`, factored modulo a small odd
  prime (distinct-degree, then Cantor-Zassenhaus equal-degree splitting; the best of the first five good primes), lifted by
  linear Hensel lifting past twice the Landau-Mignotte bound, and recombined by Zassenhaus subset search. A prime that gives
  one factor proves irreducibility at once.
* **Several variables:** monomial and content factors come off first; what remains is mapped to one variable by Kronecker
  substitution (`x_k -> t^(w_k)` with mixed-radix weights), factored, and the univariate factors are recombined by trying
  the smallest subsets whose back-substitution divides the polynomial. The smallest such subset is irreducible, so no
  factor is reported that could be split.
* **`apart`:** polynomial division, then Chinese-remaindering over the coprime prime powers of the denominator, then an
  expansion of each numerator in powers of its irreducible factor.

Limits. Kronecker substitution makes the one-variable degree the product of the variables' degrees plus one, so
`*factor-max-degree*` (160) caps it: beyond that `factor` returns the polynomial unfactored rather than guess, and
the unfactored piece is still correct. Several-variable factoring is meant for polynomials of modest degree
(three variables of degree 3 take about half a second). `apart` takes one variable and numeric coefficients;
other generators raise an error. There is no factoring over extensions or finite fields.

## S3: calculus (as built)

Files: `84-series.lisp`, `85-limit.lisp`, `86-sums.lisp`, `87-integrate.lisp`, `88-vector-calculus.lisp`, plus additions to `80-symbolic.lisp`
(`atan`, `asin`, `acos`, `sinh`, `cosh`, `tanh`, `factorial`; exact `sin`, `cos`, `tan` at multiples of `pi/6` and `pi/4`; the old `integrate`
became `%integrate-basic`, the first method tried; `definite-integral` takes `infinity` as a bound).

| Function | Meaning |
|---|---|
| `series`, `series-normal`, `series-coefficient`, `residue` | Laurent and Puiseux series as `(series-data var point coeffs nmin nmax den)` |
| `limit` | two-sided and one-sided limits, at finite points and at plus or minus `infinity` |
| `symbolic-sum`, `symbolic-product` | closed forms, finite and infinite |
| `integrate` | the table of S0 plus the methods below, each verified |
| `gradient`, `divergence`, `curl`, `laplacian`, `jacobian`, `hessian`, `wronskian` | vector calculus on lists of expressions |

Series. A `pseries` is an ascending alist of `(exponent . coefficient)` terms with rational exponents, plus an order: every term of exponent
below the order is present, and `:inf` means the series is exact. Sums, products, inverses, powers (binomial series, so `sqrt` gives half-integer
exponents), and the elementary functions of a series with no negative powers are computed to a working order `*ps-trunc*`; if cancellation loses
precision (`sin x / x^3`) the working order is raised and the computation repeated. Functions are expanded about the constant term of the argument,
from closed forms for `exp`, `sin`, `cos`, `sinh`, `cosh`, `log` and from repeated differentiation for the rest. `x -> x0 + t` and `x -> 1/t` move the
expansion point to 0. Logarithmic singularities (`log x` at 0) and essential singularities (`exp(1/x)`) signal errors rather than invent terms.

Limits. Every limit is reduced to `t -> 0+`: `x -> a+` is `x = a + t`, `x -> a-` is `a - t`, `x -> +inf` is `1/t`, `x -> -inf` is `-1/t`. The leading term of the series
decides it. When the series is not available, the limits of the parts are combined with infinity arithmetic over the values
finite, `+inf`, `-inf`, zero from above, zero from below, oscillating, undefined and undecided; the indeterminate forms `0 * inf`, `0/0`, `inf/inf` go
through L'Hopital's rule (the product is rewritten as a quotient in whichever orientation has a denominator in disguise first, to a depth of 6), `1^inf`, `0^0` and `inf^0` through
`exp(e log b)`, and `inf - inf` first through a combination of logarithms. Two-sided limits compare the two sides; if they differ the answer is `indeterminate`.

Sums and products. Methods in order: direct addition for integer bounds (up to 5000 terms); Faulhaber polynomials (computed once from Newton differences); an antidifference
`q(k) r^k` for polynomial times geometric terms (a triangular linear solve for the coefficients of `q`); telescoping partial fractions whose linear factors differ by integers, in which the
harmonic-number parts cancel exactly; linearity. To infinity: the p-series (the Bernoulli-number formula for even exponents, `(zeta s)` for odd), the exponential series, or the limit of the
finite closed form. Products factor the term and use factorials for linear factors with integer offsets, powers for constants and exponentials, and cancel factorial ratios.

Integration. After the basic table: linearity; rational functions by partial fractions (logarithms for linear factors, `log` plus `atan` for irreducible quadratics, the standard reduction formula for
their powers, and a logarithm of a ratio for quadratics with irrational real roots); `1/(A x^2 + C)` with symbolic coefficients; the table for `log`, `atan`, `asin`, `acos`, `sinh`, `cosh`, `tan`, `tanh` of a linear
argument; reduction formulas for powers of `sin`, `cos`, `tan`; square roots of quadratics; `exp` times `sin` or `cos`; tabular integration by parts for a polynomial times `exp`, `sin`, `cos`, `sinh`, `cosh`;
by parts for a polynomial times `log`, `atan`, `asin`, `acos`; and u-substitution over the subexpressions in order of size. Every antiderivative from the later methods is differentiated and compared with the
integrand at five sample points (symbolic parameters get sample values); one that disagrees is discarded, so the failure mode is "Cannot integrate", never a wrong answer.

Limits of S3. No Risch algorithm: integrals that need special functions (`erf`, `Si`, `Li`) are errors. Products of sine and cosine powers `sin^m cos^n` are handled by `%int-trig-product` (substitution for an odd power, the double angle for two even ones); other trigonometric products (different angles, `tan` with `sec`) are not.
`simplify` does not know trigonometric identities, so a Wronskian of `sin` and `cos` is `-(sin^2 + cos^2)` rather than `-1`, and `exp(a) exp(b)` is not combined into `exp(a+b)`. Series with logarithmic terms,
two-variable limits, and limits at complex points are not supported. `symbolic-sum` has no closed forms with harmonic numbers or polygamma functions.

## S4: solving (as built)

Files: `89-groebner.lisp`, `89-solve.lisp`, `89-dsolve.lisp`.

* **`groebner-basis`, `eliminate`.** Buchberger's algorithm over the rationals on the sparse polynomials of S2, lexicographic order with the variables ranked as listed, with the coprime-leading-monomial
  criterion, then a minimal, reduced, monic basis. `eliminate` ranks the eliminated variables first and keeps the basis elements free of them. Other symbols are treated as variables ranked after the
  listed ones, so parameters inside a system give the generic answer, not a parametric one.
* **`solve`.** A solution is an alist; the result is a list of solutions. One unknown: rational functions are put over a common denominator, the numerator is factored over the integers and its irreducible
  factors of degree 1 and 2 solved (formula, also with symbolic coefficients of degree up to 2); poles are removed; non-polynomial equations in which the unknown occurs once are peeled by inverting the outer
  function (principal branches only: `sin x = 1/2` gives `pi/6`, not the family of solutions). Systems: Groebner basis, then from the last variable up take the smallest basis element involving only that
  variable, solve it, substitute, and recurse; a variable with no such element stays free. Every candidate is substituted into the original equations, numerically when no symbols remain, and dropped if it
  fails, which removes the spurious roots of squaring (`sqrt x = -3`).
* **`dsolve`.** The equation is made linear in placeholder symbols for `y`, `y'`, ... If the coefficients are rational constants: factor the characteristic polynomial (irreducible factors of degree 3 or more
  are an error), write the homogeneous solution from real roots `x^j e^(r x)` and complex roots `x^j e^(a x) (c cos b x + c sin b x)`, and add a particular solution by undetermined coefficients: each forcing term
  `P(x) e^(a x) cos|sin (b x)` is matched by `x^m e^(a x) (Q1 cos b x + Q2 sin b x)` where `m` is the multiplicity of the root `a + i b`, computed through the shift `p(D + a)` so that no exponentials need
  cancelling, and the coefficients come from a linear system solved by `solve`. First-order linear equations with variable coefficients use the integrating factor and `integrate`; first-order separable ones
  integrate both sides and solve for `y` by `solve`. Initial conditions give equations for the constants, again by `solve`. Every solution is checked numerically against the equation (with the constants
  set to arbitrary values) before it is returned, so a wrong candidate is an error.
* **`rsolve`, `recurrence-table`.** The same scheme for linear recurrences with constant rational coefficients: roots `r^n n^j`, complex roots as `rho^n (c cos n theta + c sin n theta)`, forcing
  `poly(n) r^n` by `n^m` times an unknown polynomial, verified at three values of `n`. `recurrence-table` simply iterates.

Limits of S4. Irreducible factors of degree 5 or more are numeric in `roots` and an error in `solve` (cubics and quartics have formulas, see batch B); trigonometric families only for a single inversion chain; no inequalities, assumptions or `reduce`; transcendental equations that need
more than one inversion or have the unknown in several places are errors; Groebner bases use only lexicographic order and can be slow beyond a handful of variables; `dsolve` has no variable-coefficient
equations of order 2 or more, no systems, no exact or Bernoulli equations; initial conditions at a point must be numbers. Solutions of ODEs use `c1`, `c2` as constants and are not simplified beyond `simplify`.

## S5: identities and transforms (as built)

Identity rules (`81-identities.lisp`). `simplify` is unchanged: it stays fast and purely algebraic, so nothing that worked before can move. `full-simplify` applies the rule list `*identity-rules*` (a list of
`make-rule` objects, written with the S1 engine and flat-orderless patterns such as `(+ (expt (sin ?x) 2) (expt (cos ?x) 2) ??r) -> (+ 1 ??r)`) with `simplify` as the normaliser, to three candidates (the expression,
its expansion, its `together`), and returns the smallest by tree size. Rules that only shrink an expression are safe in a fixed-point loop; direction-ambiguous identities (double angle, product to sum) are deliberately
not included, because either direction can grow an expression. The rewrite engine therefore earns its place here: a new identity is one line.

Transforms (`91-transforms.lisp`). Every forward transform decomposes each expanded term into `c * t^n * exp(a t) * f(b t)` (or the sequence analogue) and applies a table entry for the `n = 0` case, then
gets powers of `t` from `L{t^n f} = (-1)^n d^n F / ds^n` and powers of `n` from `Z{n x} = -z dX/dz`. Results are put over a common denominator with `together`. The inverse Laplace and Z transforms use the
`%apart-raw` data of S2 (so denominators must have rational coefficients): linear factors `1/(s-a)^m` give `t^(m-1)/(m-1)! e^(at)`, irreducible quadratics to the first power complete the square into
`e^(-pt)(K1 cos wt + K2/w sin wt)` or the hyperbolic form; for Z the quotient `X/z` is expanded and `c/(z-a)^m` gives `c binomial(n, m-1) a^(n-m+1)`, a pole at zero a Kronecker delta.
`generating-function` is the Z transform at `z = 1/x`. Fourier uses Mathematica's convention and a three-entry table of mutually dual pairs.

Limits of S5. Repeated complex poles are not supported by the inverse Z transform; no transforms of derivatives or
convolutions, no Heaviside or delta input, no `t^(1/2)` or `1/t`, no Mellin or Hankel transforms; Fourier knows only three pairs (no time shift or scaling); no region of convergence is tracked, so a generating
function is formal. Parameters in Gaussian-type Fourier entries are assumed positive.

## S6: special functions and probability (as built)

Special functions (`92-special.lisp`). Four hooks connect the new heads to the existing layer without touching its structure: `simplify` calls `%simp-special` for heads it does not know, `evaluate-expr` calls
`%eval-special`, `differentiate` calls `%special-derivative` (passing its own derivative function so the chain rule stays in one place), and `integrate` has one more method, `%int-special`. The numerics are new
for digamma (shift to x >= 12, asymptotic series with Bernoulli numbers, reflection below 1/2), polygamma (shift to 20, asymptotic tail), zeta (Euler-Maclaurin with N = 24 and eight Bernoulli terms), Lambert W
(Halley iteration from a branch-aware start) and Bessel functions of integer order (the trapezoidal rule on the periodic integral representation, which converges exponentially); gamma, log-gamma and erf were
already in `00-numeric.lisp`. Exact values come from `%exact-gamma` (factorials and `sqrt(pi)` times a rational), the Bernoulli-number formulas for `zeta` at integers, and `digamma` at integers as harmonic numbers
minus `euler-gamma`. `i` is a symbol with `i^2 = -1` built into `%simp-expt`, and `evaluate-expr` binds it to the complex unit when the caller has not.

Probability (`93-probability.lisp`). A distribution is a plain list. For each one a table gives the density, distribution function, generating function, mean and variance; the characteristic function is the
generating function at `i t`, so no separate table is needed, except for the Cauchy distribution whose generating function does not exist. Moments are not tabulated either: `E[X^k]` is `k!` times the coefficient
of `t^k` in the series of the generating function, which reuses the S3 series engine (it divides by `t` for the uniform distribution and composes `exp` for the Poisson without special cases). An expectation
of a sum of terms `c x^n exp(a x)` is read from the generating function (a derivative at `t = a`, or the moment series when `a = 0`); other terms are integrated or summed against the density by S3. A probability is
a difference or complement of distribution functions, with the discrete case stepping strict bounds down by one.

Limits of S6. Real arguments only (no complex gamma or zeta, and zeta is numeric for `s > 1` only); Bessel functions only of integer order and no `Y` or `K`; no hypergeometric functions or `Si`/`Ci`; the incomplete gamma and beta heads (`gamma-p`, `gamma-q`, `beta-inc`) are differentiable in `x` only; no multivariate or conditional distributions; no assumptions mechanism, so parameters are taken to be admissible.

## Follow-up batch B (limits removed after S6)

* **Inverse Laplace, repeated irreducible quadratics.** `1/(s^2+q)^m` is inverted by the recurrence `I_m = (I_(m-1) - J_m') / q` with `J_m = t I_(m-1) / (2 (m-1))`, which follows from `s/(s^2+q)^m = -(1/(2(m-1))) d/ds (s^2+q)^-(m-1)` and `L{f'} = s F` for `f(0) = 0`; the shift `s + p` becomes a factor `exp(-p t)`. Checked by transforming the result back by numerical integration.
* **Inverse Z, quadratic factors.** Complex poles `rho e^(+-i theta)` give `rho^n (r1 cos n theta + c sin n theta)`, with theta from `atan` of the imaginary part over the real part (shifted by `pi` for a negative real part); two irrational real poles give two real powers. Repeated complex poles still raise an error.
* **`sin^m cos^n`.** An odd power of one function becomes a polynomial in the other (substitution `v = sin u` or `cos u`); two even powers are reduced with `sin^2 = (1 - cos 2u)/2`, `cos^2 = (1 + cos 2u)/2` and handed back to `integrate`.
* **`trig-expand`, `trig-reduce`.** Separate functions rather than rules in `full-simplify`, because expansion and reduction are opposite directions and each can grow an expression. `trig-expand` splits `f(a + b)` and `f(n x)` recursively (parity for negative multiples); `trig-reduce` folds every product of two trigonometric factors with the product-to-sum formulas until each term has one.
* **`gamma-p`, `gamma-q`, `beta-inc`.** The regularized incomplete gamma and beta functions as heads: numerics from `00-numeric.lisp`, elementary closed forms where the first argument is an integer (and `erf`/`erfc` of `sqrt x` for `a = 1/2`), derivative in `x` as the density. They make the gamma, chi-square and new `beta-distribution` distribution functions work for any parameters.
* **Cubic and quartic roots.** Irreducible factors of degree 3 and 4 are solved by Cardano's formula (depressed cubic `t^3 + P t + Q`, `u^3 = -Q/2 + sqrt Delta`, `v = -P/(3u)`, the other two roots with the cube roots of unity written through the symbol `i`) and Ferrari's method (depressed quartic, the biquadratic shortcut when the linear term vanishes, otherwise a nonzero root `m` of the resolvent cubic `8m^3 + 8P m^2 + (2P^2 - 8R) m - Q^2` and two quadratics). The resolvent is solved by the same exact root finder, so a rational resolvent root costs nothing. With three real roots (casus irreducibilis) the expressions go through complex numbers and evaluate real to rounding error, which the numeric solution check accepts.
* **Solution families.** `solve` with `:families t` makes `%invert` return every branch: `sin u = r` gives `asin r + 2 pi k` and `pi - asin r + 2 pi k`, `cos` gives `+-acos r + 2 pi k`, `tan` gives `atan r + pi k`, `exp` gives `log r + 2 pi i k`. Each inversion draws a fresh integer parameter `k1`, `k2`, ...; the solution check substitutes several integers for the parameters. Principal values remain the default.

## Later phases

Each phase lists functions in the order to build them, and what must pass before moving on.

| Phase | Contents | Depends on | Done when |
|---|---|---|---|
| S2 (done) | Multivariate polynomials: `poly-coefficient`, `poly-coefficient-list`, `poly-exponent`, `poly-variables`; `factor`, `together`, `apart`, `cancel`, `collect-terms`, quotient / remainder / gcd, `poly-resultant`, `poly-discriminant` | S1 | `expand(factor(p)) = p` on random polynomials |
| S3 (done) | Calculus: `limit`, general `series`, closed-form `symbolic-sum` / `symbolic-product`, rational and log / arctan integration, integration by parts, substitution, `gradient`, `divergence`, `curl`, `laplacian`, `jacobian`, `hessian`, `wronskian`, `residue` | S1, S2 | derivative of every integral equals the integrand numerically |
| S4 (done) | Solving: `solve` for polynomial systems, `roots`, `eliminate`, `reduce`, `find-root`, `dsolve` (linear constant coefficient, separable), `rsolve`, `recurrence-table`, `groebner-basis` | S2, S3 | every solution substituted back gives zero |
| S5 (done) | Transforms: Laplace, Fourier, Z and their inverses; `generating-function` | S3 | round trips and a table of known pairs |
| S6 (done) | Special functions in symbolic form (`gamma`, `beta`, `zeta`, `lambert-w`, Bessel) with derivative rules; symbolic `expectation`, `probability`, `characteristic-function` | S1, S3 | agrees with `lisp/math/30-stats.lisp` numerics |
| S7 (done) | A Wolfram Language syntax reader and printer, `(wl "Integrate[x^2, x]")`, `wl-string`, `wl-form`, `wl-format`, and `:wl` | S1 | the S1 to S6 test cases also pass when written in Wolfram syntax (`tests/lisp/wolfram-tests.lisp`) |

Deliberately not planned: Fourier series, holonomic functions, `DifferentialRoot`, the `Function*`
property-test family, and number-field functions. Woxi does not implement them either.

## Validation

* Each function is checked against closed forms and, for calculus, numerically: differentiate the
  antiderivative and compare with the integrand at sample points with a stated tolerance.
* Existing tests for the symbolic layer in `tests/lisp/math-tests.lisp` must keep passing unchanged.
* Woxi's CLI tests assert agreement with WolframScript and make a good conformance corpus. Check its
  licence before copying any of them into this repository; until then, write our own cases.

## Risks

* Expression swell: `expand` and `apart` can grow quickly. Mitigation: size guards that return the input.
* Incompleteness: `integrate` and `solve` are heuristic. A failure signals an error naming the method
  tried; it does not return a partial result.
* Non-termination of user rules: `replace-repeated` has a pass limit and signals an error.
* Scope creep: the ROADMAP already names symbolic math as the first thing to cut. Phases are independent
  so any of them can stop.

## Open questions

* S7 (Wolfram syntax) went in the math layer, as a function and a Listener command. A notebook language (`wolfram` cells) would be a small addition on top of `wl-string`; not done.
* Whether assumptions (`x > 0`, `n` integer) should be a dynamic variable consulted by `simplify`, or
  rule guards only.
* Whether a rule file format (a `.rules` text file loaded at boot) is worth it, or `defrules` forms in Lisp
  files are enough.
