# Mathematics and statistics (Phase 8)

All of Phase 8 is Lisp (`lisp/math/`) on top of three kernel changes: Karatsuba multiplication in `src/bignum.c`,
`make-string` accepting `:initial-element`, and the existing IEEE double support (the kernel produces real infinities
and NaNs; `/` by zero still signals, `%sdiv` gives the IEEE result where a library needs it).

## Layout

| File | Contents |
|---|---|
| `00-numeric.lisp` | hyperbolic functions, IEEE helpers, the old complex-number names (`c+`, `cexp`, ... now plain calls), polynomial roots, gamma/erf/incomplete gamma and beta |
| `10-random.lisp` | xoshiro128** generator seeded with splitmix64, uniform/normal/gamma/beta/binomial/Poisson sampling, shuffle, sample |
| `20-matrix.lisp` | row-major `matrix` struct, LU, Householder QR, least squares, Cholesky, Jacobi eigen, one-sided Jacobi SVD, shifted-QR eigenvalues |
| `30-stats.lisp` | descriptive statistics, eleven distribution families (d/p/q functions) |
| `40-tests.lisp` | `htest` results; t, F, chi-square, ANOVA, Kruskal-Wallis, Mann-Whitney, Wilcoxon, Fisher, binomial, correlation, KS tests; p-value adjustment; bootstrap and permutation |
| `50-models.lisp` | `lm` (QR) and `glm` (IRLS: gaussian, binomial, Poisson) with R-style summaries |
| `60-dataframe.lisp` | `dframe`, CSV/TSV reader with type inference, filter/sort/group/summarise/join |
| `70-plot.lisp` | braille canvas and block-character plots, SVG writers, `show-plot` |
| `79-graph3d.lisp` | static 3-D graphs: surfaces, scatter and line graphs, 3-D PCA, with rotation about each axis |
| `80-symbolic.lisp` | simplifier, expansion, differentiation, integration, Taylor series, polynomial arithmetic |
| `81-rewrite.lisp` | pattern matching and rewrite rules (see `symbolic.md`) |
| `81-identities.lisp` | `full-simplify` and the identity rule list `*identity-rules*` |
| `82-polynomial.lisp` | sparse multivariate polynomials, gcd, resultants, discriminants, `together`, `cancel` |
| `83-factor.lisp` | `factor`, `factor-square-free`, `apart` (Hensel lifting, Zassenhaus, Kronecker substitution) |
| `84-series.lisp` | `series`, `residue`: Laurent and Puiseux series with rational exponents |
| `85-limit.lisp` | `limit`: series, infinity arithmetic and L'Hopital's rule |
| `86-sums.lisp` | `symbolic-sum`, `symbolic-product`: Faulhaber, geometric, telescoping, p-series |
| `87-integrate.lisp` | `integrate`: partial fractions, standard forms, by parts, substitution, each verified |
| `88-vector-calculus.lisp` | `gradient`, `divergence`, `curl`, `laplacian`, `jacobian`, `hessian`, `wronskian` |
| `89-groebner.lisp` | `groebner-basis`, `eliminate` (Buchberger over the rationals, lexicographic order) |
| `89-solve.lisp` | `solve`, `roots`, `find-root` |
| `89-dsolve.lisp` | `dsolve`, `rsolve`, `recurrence-table` |
| `92-special.lisp` | gamma, digamma, polygamma, beta, erf, zeta, Lambert W, Bessel: numerics, exact values, derivatives, integrals |
| `93-probability.lisp` | symbolic distributions: pdf, cdf, moments, generating functions, `expectation`, `probability` |
| `91-transforms.lisp` | Laplace, Z and Fourier transforms and their inverses, `generating-function` |

## Design decisions

* **Complex numbers are part of the kernel tower** (they were a library type before). The VM's fixnum fast paths
  are unchanged, so only non-fixnum arithmetic pays for the extra case. `c+ c- c* c/` remain as plain calls.
* **Reproducible random streams.** A seed is expanded with splitmix64 into four 32-bit words, and the generator
  is xoshiro128**, which needs only 32-bit arithmetic (fixnums). `rand-uniform` uses 53 bits. The first outputs for seed 42 are
  pinned by a test, so any change to the stream is a visible, deliberate act.
* **Numerically careful kernels.** Variance uses a two-pass algorithm with a correction term; `lm` solves by Householder
  QR rather than the normal equations (the NIST Wampler 1 problem, which defeats the normal equations, is a test);
  the covariance of the coefficients comes from the R factor; p-values come from the regularised incomplete beta and gamma
  functions evaluated with continued fractions; `qnorm` is Acklam's rational approximation polished by two Halley steps and
  the other quantile functions bracket and bisect the cdf.
* **Exact rank tests.** `mann-whitney` and `wilcoxon-signed-rank` use exact null distributions for samples under 50
  without ties and the tie-corrected normal approximation otherwise, as R does.

## Validation

`tests/lisp/math-tests.lisp` checks against R output (Welch, paired and pooled t tests on the `sleep` data, one-way ANOVA
and Kruskal-Wallis on `PlantGrowth`, Fisher's tea-tasting table, the Hollander-Wolfe signed-rank example, the `women` regression,
Dobson's Poisson `glm`), NIST StRD Wampler 1, closed forms (binomial, Poisson, gamma, beta, hypergeometric), identities
(`pt(qt(p)) = p`, `A A^-1 = I`, `U S V^T = A`, `Q R = A`) and statistical properties of the random generators. Tolerances are given in each check:
about 1e-12 for special functions and 1e-6 for values quoted from R with seven significant digits.

## Deviations from the roadmap

* No BLAS/LAPACK binding; the inner loops are Lisp. Matrices are
  practical up to a few hundred rows.
* Toom-Cook is not implemented; Karatsuba switches on at 32 limbs.
* `eigenvalues` returns eigenvalues only (no eigenvectors for non-symmetric matrices).
* GLMs: gaussian, binomial and Poisson families with canonical links; no quasi-families, offsets or weights.
* The symbolic layer integrates polynomials, powers, `exp`, `sin`, `cos` and linear arguments only, and has no limits or equation systems.
* Exact distribution of `ks-test` and Shapiro-Wilk are not implemented; the KS p-value is asymptotic.
