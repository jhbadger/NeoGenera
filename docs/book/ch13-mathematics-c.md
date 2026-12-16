
## The symbolic engine

Numbers tell you what a formula gives at one point. Symbolic computation tells you what the formula *is*. NeoGenera has a Macsyma-style computer-algebra layer that works on expressions written as ordinary Lisp lists, in prefix form:

| Mathematics | NeoGenera expression |
|---|---|
| x^2 + 3x | `(+ (expt x 2) (* 3 x))` |
| sin(x) e^x | `(* (sin x) (exp x))` |
| 1/(1 + x^2) | `(/ 1 (+ 1 (expt x 2)))` |
| the square root of x | `(sqrt x)` or `(expt x 1/2)` |

A symbol that is not an operator is a variable. Numbers are exact where they can be: `1/3` stays a ratio. Because an expression is a list, you can build one with backquote, take it apart with `car` and `cdr`, and pass it to any function, which is what makes the engine pleasant to program with. The elementary functions it knows are `sin`, `cos`, `tan`, `exp`, `log`, `sqrt`, `atan`, `asin`, `acos`, `sinh`, `cosh`, `tanh` and `factorial`, plus the special functions listed below. The constants are `pi`, `i` (the imaginary unit), `euler-gamma` and `infinity`.

> **Note**: quote your expressions. `(simplify '(+ x x))` simplifies the list `(+ x x)`. Without the quote Lisp tries to add the variable `x` to itself first and complains that `x` is unbound.

The engine is written in Lisp and built on a rewrite system, described later in the chapter, which is also available to you. A guiding rule throughout is that when it has no method it tells you so with an error rather than returning something wrong.

### Simplify, expand and print

`simplify` is purely algebraic: it collects like terms, folds numerical constants, removes identities such as `x^1` and `x * 1`, and puts the result in a canonical order. `expand` multiplies out products and integer powers. `expr->string` writes an expression in infix form for people.

```lisp
(simplify '(+ x x (* 2 x) 0))               ; (* 4 x)
(simplify '(+ (* 2 3) (* x 0) y))           ; (+ 6 y)
(simplify '(* (/ 1 3) (+ x x)))             ; (* 2/3 x)
(expand '(expt (+ x 1) 3))                  ; (+ 1 (* 3 x) (* 3 (expt x 2)) (expt x 3))
(expand '(* (+ x 1) (- x 1)))               ; (+ -1 (expt x 2))
(expr->string (expand '(expt (+ x 1) 3)))   ; "1 + 3*x + 3*x^2 + x^3"
```

Notice what `simplify` does *not* do: `sin^2 x + cos^2 x` comes back reordered but not reduced to 1, because that needs an identity, not just algebra.

```lisp
(simplify '(+ (expt (sin x) 2) (expt (cos x) 2)))
```

```text
(+ (expt (cos x) 2) (expt (sin x) 2))
```

`full-simplify` is the version that also applies identities, covered under "Identities" below.

To evaluate numerically, give `evaluate-expr` the expression and an alist of values; `substitute-expr` replaces a variable by an expression (note the argument order: expression, variable, value).

```lisp
(evaluate-expr '(+ (* 2 x) 1) '((x . 3)))      ; 7
(evaluate-expr '(sin x) '((x . 0.5)))          ; 0.479425538604203
(substitute-expr '(+ (* 2 x) y) 'x 5)          ; (+ 10 y)
```

### Differentiation

`differentiate` takes an expression and a variable. It knows the product, quotient and chain rules and the derivatives of every function in the list above. The answer is simplified but not factored.

```lisp
(differentiate '(* (sin x) (exp x)) 'x)
(differentiate '(/ 1 (+ 1 (expt x 2))) 'x)
(differentiate '(expt x x) 'x)
(differentiate '(sin (* x y)) 'y)
(differentiate '(atan x) 'x)
```

```text
(+ (* (cos x) (exp x)) (* (exp x) (sin x)))
(* -2 x (expt (+ 1 (expt x 2)) -2))
(* (+ 1 (log x)) (expt x x))
(* x (cos (* x y)))
(expt (+ 1 (expt x 2)) -1)
```

Three points. A symbol other than the variable of differentiation is a constant, which is how partial derivatives work (`y` in the fourth line). Powers with a variable exponent work by logarithmic differentiation (`x^x`). And the answers are in `simplify`'s canonical form, which prefers negative exponents to quotients; if you would rather read them, use `expr->string`, or the Wolfram notation described later.

### Integration

`integrate` returns an antiderivative, without the constant. Its repertoire is broader than a basic table: the standard forms, rational functions by partial fractions, powers and products of sines and cosines, square roots of quadratics, polynomials times `exp`, `sin`, `cos`, `log` or `atan` by integration by parts, and u-substitution.

```lisp
(integrate '(+ (expt x 2) 2) 'x)
(integrate '(* x (exp x)) 'x)
(integrate '(/ 1 (- (expt x 2) 1)) 'x)
(integrate '(expt (sin x) 2) 'x)
(integrate '(* x (log x)) 'x)
(integrate '(/ (+ x 1) (* x (+ x 2))) 'x)
(integrate '(expt (cos x) 3) 'x)
```

```text
(+ (* 2 x) (* 1/3 (expt x 3)))
(+ (* x (exp x)) (* -1 (exp x)))
(+ (* 1/2 (log (+ -1 x))) (* -1/2 (log (+ 1 x))))
(+ (* 1/2 x) (* -1/2 (cos x) (sin x)))
(+ (* 1/2 (expt x 2) (log x)) (* -1/4 (expt x 2)))
(+ (* 1/2 (log (+ 2 x))) (* 1/2 (log x)))
(+ (* 1/3 (expt (cos x) 2) (sin x)) (* 2/3 (sin x)))
```

The remarkable part is not that it finds these but that it never returns a wrong one. After finding an antiderivative by any of the later methods the integrator differentiates it and compares at sample points. If the check fails, or no method applies, you get an error:

```lisp
(integrate '(sin (expt x 2)) 'x)
; Error: Cannot integrate (sin (expt x 2))
```

That is correct behaviour, since `sin(x^2)` has no elementary antiderivative. (It is a Fresnel integral; the engine's special-function list does not include one.) For a definite integral use `definite-integral`; `infinity` is accepted as a bound.

```lisp
(definite-integral '(sin x) 'x 0 'pi)                          ; 2
(definite-integral '(expt x 2) 'x 0 1)                         ; 1/3
(definite-integral '(exp (* -1 x)) 'x 0 'infinity)             ; 1
(definite-integral '(/ 1 (+ 1 (expt x 2))) 'x 0 'infinity)     ; (* 1/2 pi)
(definite-integral '(exp (* -1 (expt x 2))) 'x '(- infinity) 'infinity)   ; (expt pi 1/2)
```

The last result is the Gaussian integral, root pi. The indefinite integral of exp(-x^2) is also available, in terms of the error function: `(integrate '(exp (* -1 (expt x 2))) 'x)` is `(* 1/2 (erf x) (expt pi 1/2))`.

A cheap and wise habit is to differentiate the answer you got, to see that you get your integrand back:

```lisp
(differentiate (integrate '(* (expt x 2) (exp x)) 'x) 'x)
```

```text
(* (exp x) (expt x 2))
```

### Taylor series, series and limits

`taylor-series` gives the polynomial; `series` is the more capable function and is the engine behind `limit`.

```lisp
(taylor-series '(exp x) 'x 0 4)
(taylor-series '(cos x) 'x 0 6)
```

```text
(+ 1 x (* 1/2 (expt x 2)) (* 1/6 (expt x 3)) (* 1/24 (expt x 4)))
(+ 1 (* -1/2 (expt x 2)) (* 1/24 (expt x 4)) (* -1/720 (expt x 6)))
```

`series` returns a data structure modelled on Mathematica's `SeriesData`:
`(series-data x x0 (c0 c1 ...) nmin nmax den)`. The terms are `c_k (x - x0)^((nmin + k)/den)`, up to an error of order `nmax/den`. Poles produce negative powers, square roots produce fractional ones, and the expansion point may be `infinity`.

```lisp
(series '(/ (sin x) x) 'x 0 4)
(series '(/ 1 (sin x)) 'x 0 4)
(series '(sqrt (+ 1 x)) 'x 0 3)
(series '(tan x) 'x 0 7)
(series '(/ x (- (exp x) 1)) 'x 0 6)
```

```text
(series-data x 0 (1 0 -1/6 0 1/120) 0 5 1)
(series-data x 0 (1 0 1/6 0 7/360 0) -1 5 1)
(series-data x 0 (1 1/2 -1/8 1/16) 0 4 1)
(series-data x 0 (1 0 1/3 0 2/15 0 17/315) 1 8 1)
(series-data x 0 (1 -1/2 1/12 0 -1/720 0 1/30240) 0 7 1)
```

Read the second line as `1/x + x/6 + 7 x^3/360 + O(x^5)`: `nmin` is -1, so the first coefficient belongs to `x^-1`, the second to `x^0` (it is zero), and so on. The last line is the generating function of the Bernoulli numbers (1, -1/2, 1/6, 0, -1/30, ...) divided by factorials; you can see 1/12 = (1/6)/2! and -1/720 = (-1/30)/4!. Exact rational arithmetic is why these are readable.

`series-normal` turns the structure back into an ordinary expression, `series-coefficient` reads one coefficient, and `residue` is the coefficient of `(x - x0)^-1`:

```lisp
(series-normal (series '(exp x) 'x 0 3))        ; (+ 1 x (* 1/2 (expt x 2)) (* 1/6 (expt x 3)))
(series-coefficient (series '(exp x) 'x 0 5) 4) ; 1/24
(residue '(/ 1 (- (expt x 2) 1)) 'x 1)          ; 1/2
```

Series at a logarithmic or essential singularity are errors: `(series '(log x) 'x 0 3)` signals "Cannot expand: logarithmic singularity at the expansion point".

`limit` takes the function, the variable and the point, and optionally `:direction :above` or `:below`. It decides most limits by series, then by infinity arithmetic, then by L'Hopital's rule. It returns a value, `infinity`, `(- infinity)`, or `indeterminate`.

```lisp
(limit '(/ (sin x) x) 'x 0)                           ; 1
(limit '(/ (- (tan x) x) (expt x 3)) 'x 0)            ; 1/3
(limit '(/ (- (exp x) 1 x) (expt x 2)) 'x 0)          ; 1/2
(limit '(expt (+ 1 (/ 1 x)) x) 'x 'infinity)          ; (exp 1)
(limit '(expt (+ 1 (* 2 x)) (/ 1 x)) 'x 0)            ; (exp 2)
(limit '(/ (+ (* 3 (expt x 2)) x) (- (expt x 2) 5)) 'x 'infinity)   ; 3
(limit '(* x (log x)) 'x 0 :direction :above)         ; 0
(limit '(/ 1 x) 'x 0 :direction :below)               ; (- infinity)
(limit '(/ 1 x) 'x 0)                                 ; indeterminate
(limit '(sin x) 'x 'infinity)                         ; indeterminate
```

`(limit '(/ 1 x) 'x 0)` is `indeterminate` because the two sides disagree, and `sin x` at infinity oscillates. Both are answers, not failures; a limit the engine cannot decide at all raises an error.

### Sums and products

`symbolic-sum` and `symbolic-product` find closed forms: polynomials (Faulhaber's formulas), polynomial times geometric terms, telescoping rational terms, p-series, the exponential series, and for sums to `infinity`, the limit of the finite closed form. With integer bounds it just adds.

```lisp
(symbolic-sum '(expt k 2) 'k 1 'n)                 ; (+ (* 1/6 n) (* 1/2 (expt n 2)) (* 1/3 (expt n 3)))
(symbolic-sum '(expt k 3) 'k 1 'n)                 ; (+ (* 1/4 (expt n 2)) (* 1/2 (expt n 3)) (* 1/4 (expt n 4)))
(factor (symbolic-sum '(expt k 3) 'k 1 'n))        ; (/ (* (expt (+ 1 n) 2) (expt n 2)) 4)
(symbolic-sum '(/ 1 (* k (+ k 1))) 'k 1 'infinity) ; 1
(symbolic-sum '(/ 1 (expt k 2)) 'k 1 'infinity)    ; (* 1/6 (expt pi 2))
(symbolic-sum '(expt 1/2 k) 'k 0 'infinity)        ; 2
(symbolic-sum '(expt k 2) 'k 1 10)                 ; 385
(symbolic-product 'k 'k 1 'n)                      ; (factorial n)
```

The third line recovers the classical result that the sum of the first n cubes is the square of the nth triangular number, n^2 (n+1)^2 / 4. This is the kind of thing a symbolic engine is for: not computing a number, but discovering a formula you could then prove.

### Polynomials, rational functions and factoring

Polynomials can be handled in two ways. For single-variable numerics there are coefficient-list functions (lowest degree first): `poly*`, `poly-divide`, `poly-gcd`.

```lisp
(poly* '(1 1) '(1 -1))                                 ; (1 0 -1), that is 1 - x^2
(multiple-value-list (poly-divide '(-1 0 0 1) '(-1 1)))  ; ((1 1 1) nil): x^3 - 1 = (x - 1)(1 + x + x^2), remainder 0
(poly-gcd '(-1 0 1) '(-1 1))                           ; (-1 1)
```

For anything with symbols in it, work directly on expressions; any number of variables is allowed, and coefficients are exact rationals.

```lisp
(factor '(+ (expt x 2) (* 5 x) 6))                     ; (* (+ 2 x) (+ 3 x))
(factor '(- (expt x 3) 1))                             ; (* (+ -1 x) (+ 1 x (expt x 2)))
(factor '(+ (expt x 4) 4))                             ; (* (+ 2 (* -2 x) (expt x 2)) (+ 2 (* 2 x) (expt x 2)))
(factor '(- (expt x 4) (expt y 4)))                    ; (* (+ (expt x 2) (expt y 2)) (+ x (* -1 y)) (+ x y))
(factor '(- (expt x 2) 5))                             ; (+ -5 (expt x 2)), irreducible over the integers
(together '(+ (/ 1 x) (/ 1 y)))                        ; (/ (+ x y) (* x y))
(cancel '(/ (- (expt x 2) 1) (- x 1)))                 ; (+ 1 x)
(apart '(/ 1 (- (expt x 2) 1)))                        ; (+ (/ -1 (* 2 (+ 1 x))) (/ 1 (* 2 (+ -1 x))))
(apart '(/ (+ x 1) (* x (+ x 2) (+ x 3))))             ; three simple fractions, 1/(6x), 1/(2(x+2)), -2/(3(x+3))
(polynomial-gcd '(- (expt x 2) (expt y 2)) '(+ (expt x 2) (* 2 x y) (expt y 2)))   ; (+ x y)
(poly-discriminant '(+ (* a (expt x 2)) (* b x) c) 'x) ; (+ (* -4 a c) (expt b 2))
```

`factor` works over the integers, so `x^2 - 5` stays whole. `x^4 + 4` is the famous Sophie Germain example and factors into two quadratics. The last line recovers the discriminant of a general quadratic, b^2 - 4ac, symbolically. The structural functions `poly-coefficient`, `poly-coefficient-list` (lowest degree first), `poly-exponent`, `poly-variables`, `collect-terms`, `poly-quotient`, `poly-remainder`, `polynomial-lcm` and `poly-resultant` complete the set.

```lisp
(poly-coefficient-list '(+ (* 3 (expt x 2)) x 5) 'x)   ; (5 1 3)
(poly-exponent '(+ (* 3 (expt x 2)) x 5) 'x)           ; 2
(collect-terms '(+ (* a x) (* b x) c) 'x)              ; (+ c (* x (+ a b)))
```

> **Gotcha**: floating-point coefficients are an error in `factor`, `cancel` and friends, because factoring needs exact arithmetic. Convert with `rational` first. Multivariate factoring is by Kronecker substitution, which suits modest degrees; past degree 160 in the substituted variable (`*factor-max-degree*`) the polynomial is returned unfactored.

### Identities and trigonometry

Because `simplify` is only algebraic, identities need `full-simplify`, which tries the expression as given, expanded, and over a common denominator, applying a list of identity rules (`*identity-rules*`) in each, and returns the smallest result.

```lisp
(full-simplify '(+ (expt (sin x) 2) (expt (cos x) 2)))    ; 1
(trig-expand '(cos (* 2 x)))
(trig-expand '(sin (+ a b)))
(trig-reduce '(expt (sin x) 2))
```

```text
1
(+ (expt (cos x) 2) (* -1 (expt (sin x) 2)))
(+ (* (cos a) (sin b)) (* (cos b) (sin a)))
(+ 1/2 (* -1/2 (cos (* 2 x))))
```

`trig-expand` opens up sums and integer multiples of angles; `trig-reduce` goes the other way, turning powers and products of sines and cosines into multiple-angle sums, which is the form you want for integrating. The functions `sin`, `cos` and `tan` are also exact at multiples of pi/6 and pi/4 inside the symbolic layer: `(simplify '(sin (/ pi 6)))` is exactly `1/2`, whereas the numeric `(sin (/ pi 6))` gives `0.49999999999999994`. The symbol `pi` in an expression is the exact constant; the Lisp variable `pi` is a double. Quote your expressions and you get the former.

### Vector calculus

Vectors are lists of expressions, matrices are lists of rows:

```lisp
(gradient '(+ (expt x 2) (* x y)) '(x y))        ; ((+ (* 2 x) y) x)
(jacobian '((* x y) (+ x y)) '(x y))             ; ((y x) (1 1))
(hessian '(+ (expt x 3) (* x y)) '(x y))         ; (((* 6 x) 1) (1 0))
(divergence '(x (* 2 y) z) '(x y z))             ; 4
(curl '((* -1 y) x 0) '(x y z))                  ; (0 0 2)
(laplacian '(+ (expt x 2) (expt y 2)) '(x y))    ; 4
(wronskian '((sin x) (cos x)) 'x)                ; -1
```

The curl of the rotation field (-y, x, 0) is the constant (0, 0, 2), as in textbook fluid mechanics.

### Worked problem: critical points of a surface

Find and classify the stationary points of f(x, y) = x^3 - 3xy + y^3. First the gradient, then solve for where it vanishes, then the Hessian:

```lisp
(defvar *f* '(+ (expt x 3) (* -3 x y) (expt y 3)))
(gradient *f* '(x y))
(solve (gradient *f* '(x y)) '(x y))
(hessian *f* '(x y))
```

```text
((+ (* -3 y) (* 3 (expt x 2))) (+ (* -3 x) (* 3 (expt y 2))))
(((x . 0) (y . 0)) ((x . 1) (y . 1)) <two complex solutions, trimmed>)
(((* 6 x) -3) (-3 (* 6 y)))
```

The solver computes a Groebner basis for the system and finds four solutions: two real, `(0, 0)` and `(1, 1)`, and a complex pair (shown with `(expt -3 1/2)`; the output was long and I have trimmed it). The real points are the ones that matter for a real surface. The Hessian determinant is 36xy - 9. At (0, 0) it is -9, negative, so the origin is a saddle. At (1, 1) it is 27 with f_xx = 6 positive, so (1, 1) is a local minimum, where f = -1. You can let the engine do the arithmetic as well (this printed `-1`):

```lisp
(evaluate-expr *f* '((x . 1) (y . 1)))    ; -1
```

Notice the division of labour: the engine produces exact derivatives and solutions, and you supply the classification logic, which is two lines of Lisp.

## Solving equations

`solve` takes an equation (or a list of equations) and the unknown (or a list of unknowns). An equation is `(= lhs rhs)`, or any expression, which is then taken to equal zero. The result is a list of solutions, each an alist of `(variable . value)` pairs; no solution gives `nil`.

```lisp
(solve '(= (* x x) 1) 'x)                  ; (((x . 1)) ((x . -1)))
(solve '(+ (expt x 2) (* 3 x) 2) 'x)       ; (((x . -1)) ((x . -2)))
(solve '(= (log (+ x 1)) 3) 'x)            ; (((x + -1 (exp 3))))
(solve '(= (sqrt x) -1) 'x)                ; nil
```

In the third result the solution looks odd, `(x + -1 (exp 3))`, because an alist entry `(x . (+ -1 (exp 3)))` is printed in dotted-pair notation: it is the pair of `x` and the expression `e^3 - 1`. To get the value, take the `cdr`: `(cdr (assoc 'x (first solutions)))` is `(+ -1 (exp 3))`, and `evaluate-expr` on that gives `19.085536923187668`. The fourth result is `nil` because squaring to get rid of the root would introduce a false solution at x = 1, and the solver checks every candidate against the original equation and drops the intruder.

With one unknown the solver factors polynomials (rational roots first, then the quadratic formula, with symbolic coefficients if need be), cancels rational functions, and inverts `exp`, `log`, `sqrt`, `sin`, `cos`, `tan` and `atan` on the principal branch. Complex roots appear as square roots of negative numbers or through the symbol `i`:

```lisp
(solve '(+ (expt x 2) 1) 'x)
(solve '(= (+ (* a (expt x 2)) (* b x) c) 0) 'x)
```

```text
(((x * 1/2 (expt -4 1/2))) ((x * -1/2 (expt -4 1/2))))
(((x * 1/2 (+ (* -1 b) (expt (+ (* -4 a c) (expt b 2)) 1/2)) (expt a -1)))
 ((x * 1/2 (+ (* -1 b) (* -1 (expt (+ (* -4 a c) (expt b 2)) 1/2))) (expt a -1))))
```

(Each entry reads `(x . (* 1/2 ...))`.) The second is the quadratic formula, derived. Irreducible cubics and quartics are solved by the Cardano and Ferrari formulas, which give exact but unwieldy answers; an irreducible factor of degree five or more is an error, though `roots` will give you numerical values. For `x^5 + x + 1` the solver factors out the quadratic `x^2 + x + 1` and then solves the cubic `x^3 - x^2 + 1` by Cardano's formula; a lucky case of a quintic that does factor.

Systems of equations are solved through a Groebner basis, eliminating variables from the last up:

```lisp
(solve '((= (+ x y) 3) (= (- x y) 1)) '(x y))          ; (((x . 2) (y . 1)))
(solve '((+ (* x y) -6) (+ x y -5)) '(x y))            ; (((x . 3) (y . 2)) ((x . 2) (y . 3)))
```

For trigonometric equations, `:families t` returns *all* solutions with integer parameters `k1`, `k2`:

```lisp
(solve '(= (sin x) 1/2) 'x)                 ; one principal solution: x = pi/6
(solve '(= (sin x) 1/2) 'x :families t)     ; x = pi/6 + 2 pi k1  and  x = 5 pi/6 + 2 pi k1
```

Other solving tools:

| Function | Does |
|---|---|
| `(roots poly x)` | all roots of a polynomial with multiplicity: `(roots '(- (expt x 3) (* 3 x) 2) 'x)` is `(2 -1 -1)` |
| `(find-root expr x start)` | Newton's method with the symbolic derivative: `(find-root '(- (cos x) x) 'x 1)` is `0.7390851332151607` |
| `(find-root expr x '(lo hi))` | bisection on a bracket: `(find-root '(- (expt x 2) 2) 'x '(0 2))` is `1.4142135623730951` |
| `(eliminate eqs vars)` | removes variables: `(eliminate '((- x (expt t 2)) (- y (expt t 3))) '(t))` gives `x^3 - y^2`, the implicit equation of the cusp |
| `(groebner-basis polys vars)` | a Groebner basis, lexicographic order, over the rationals |

`groebner-basis` of the system x^2 - y = 0, xy - 1 = 0 returns `((+ -1 (expt y 3)) (+ x (* -1 (expt y 2))))`: the last variable alone satisfies y^3 = 1, and x = y^2. That triangular form is what `solve` uses.

### Differential equations and recurrences

`dsolve` solves ordinary differential equations. The unknown function is written `(y x)`, its derivatives `(diff (y x) x)` and `(diff (y x) x 2)`, and initial conditions `(= (y 0) 1)` and `(= (diff (y 0) x) 0)`. The answer is a list of expressions for y(x), with arbitrary constants `c1`, `c2`, ... when the problem has no initial conditions. It handles linear equations with constant rational coefficients of any order (repeated and complex characteristic roots; forcing terms polynomial times exponential times sine or cosine, including resonance), first-order linear equations with variable coefficients, and separable first-order equations. Every answer is verified against the equation before it is returned.

```lisp
;; y' = y
(dsolve '(= (diff (y x) x) (y x)) 'y 'x)
;; y'' + y = cos x: resonance
(dsolve '(= (+ (diff (y x) x 2) (y x)) (cos x)) 'y 'x)
;; y'' + 3y' + 2y = 0, y(0) = 1, y'(0) = 0: overdamped
(dsolve '((= (+ (diff (y x) x 2) (* 3 (diff (y x) x)) (* 2 (y x))) 0)
          (= (y 0) 1) (= (diff (y 0) x) 0))
        'y 'x)
;; y'' + 2y' + 5y = 0, y(0) = 1, y'(0) = 0: underdamped
(dsolve '((= (+ (diff (y x) x 2) (* 2 (diff (y x) x)) (* 5 (y x))) 0)
          (= (y 0) 1) (= (diff (y 0) x) 0))
        'y 'x)
;; y' + y = x
(dsolve '(= (+ (diff (y x) x) (y x)) x) 'y 'x)
```

```text
((* c1 (exp x)))
((+ (* c1 (cos x)) (* c2 (sin x)) (* 1/2 x (sin x))))
((+ (* 2 (exp (* -1 x))) (* -1 (exp (* -2 x)))))
((* (+ (cos (* 2 x)) (* 1/2 (sin (* 2 x)))) (exp (* -1 x))))
((+ -1 x (* c1 (exp (* -1 x)))))
```

The second answer has the secular term `(x/2) sin x`, whose amplitude grows linearly: forcing a harmonic oscillator at its natural frequency. In the underdamped case you can read off the physics: a decay envelope `e^-x` and an oscillation at frequency 2, from the roots -1 plus or minus 2i of the characteristic polynomial.

`rsolve` does the same for linear recurrences with constant coefficients, and `recurrence-table` lists values. The Fibonacci recurrence gives Binet's formula and the sequence:

```lisp
(defvar *fib* '((= (a (+ n 2)) (+ (a (+ n 1)) (a n))) (= (a 0) 0) (= (a 1) 1)))
(rsolve *fib* 'a 'n)
(recurrence-table *fib* 'a 'n 0 10)
```

```text
((+ (* -1 (expt (* 1/2 (+ 1 (* -1 (expt 5 1/2)))) n) (expt 5 -1/2))
    (* (expt (* 1/2 (+ 1 (expt 5 1/2))) n) (expt 5 -1/2))))
(0 1 1 2 3 5 8 13 21 34 55)
```

That is F(n) = (phi^n - psi^n)/sqrt 5 with phi = (1 + sqrt 5)/2 and psi = (1 - sqrt 5)/2.

### Transforms and generating functions

The Laplace, Z and Fourier transforms and their inverses are implemented for the standard families (sums of constants times `t^n`, exponentials, sines and cosines and their hyperbolic cousins, and proper rational functions on the way back).

```lisp
(laplace-transform '(* t (exp (* -2 t))) 't 's)
(laplace-transform '(sin (* 3 t)) 't 's)
(inverse-laplace-transform '(/ (+ s 3) (+ (expt s 2) (* 2 s) 5)) 's 't)
(inverse-laplace-transform '(/ 1 (* s (+ s 1))) 's 't)
(z-transform '(expt 2 n) 'n 'z)
(fourier-transform '(exp (* -1 (expt t 2))) 't 'w)
```

```text
(/ 1 (+ 4 (* 4 s) (expt s 2)))
(/ 3 (+ 9 (expt s 2)))
(* (+ (cos (* 2 t)) (sin (* 2 t))) (exp (* -1 t)))
(+ 1 (* -1 (exp (* -1 t))))
(/ z (+ -2 z))
(* (exp (* -1/4 (expt w 2))) (expt 2 -1/2))
```

Read the first as 1/(s + 2)^2, the second as 3/(s^2 + 9), and the third as e^-t (cos 2t + sin 2t). `generating-function` is the Z transform with z = 1/x. The Fourier transform uses the symmetric convention `1/sqrt(2 pi) integral f(t) exp(i w t) dt`, so the transform of a Gaussian exp(-t^2) is exp(-w^2/4)/sqrt 2.

> **Tip**: the Laplace transform turns a linear ODE with constant coefficients into algebra. To solve y' + 2y = 1 with y(0) = 0, transform to `(s + 2) Y = 1/s`, so `Y = 1/(s (s + 2))`; then `(inverse-laplace-transform '(/ 1 (* s (+ s 2))) 's 't)` gives the answer. The answer is `(+ 1/2 (* -1/2 (exp (* -2 t))))`, the same one `dsolve` finds directly, and a cross-check between two independent routes is the best test a symbolic result can have.

### Special functions and symbolic probability

The symbolic layer knows `gamma`, `loggamma`, `digamma`, `polygamma`, `beta`, `erf`, `erfc`, `zeta`, `lambert-w`, `bessel-j` and `bessel-i` (integer order) as function heads. `evaluate-expr` computes them numerically; `simplify` gives exact values at integer and half-integer points and leaves poles alone; `differentiate`, `integrate`, `series` and `limit` have rules for them.

```lisp
(simplify '(gamma 7/2))             ; (* 15/8 (expt pi 1/2))
(simplify '(zeta 4))                ; (* 1/90 (expt pi 4))
(simplify '(digamma 4))             ; (+ 11/6 (* -1 euler-gamma))
(simplify '(beta 1/2 1/2))          ; pi
(evaluate-expr '(gamma x) '((x . 4.5)))   ; 11.63172839656745
(series '(lambert-w x) 'x 0 4)      ; (series-data x 0 (1 -1 3/2 -8/3) 1 5 1)
(differentiate '(erf x) 'x)         ; (* 2 (exp (* -1 (expt x 2))) (expt pi -1/2))
```

Distributions are lists such as `(normal mu sigma)`, `(uniform a b)`, `(exponential rate)`, `(gamma shape scale)`, `(chi-square k)`, `(cauchy x0 g)`, `(poisson rate)`, `(binomial n p)`, `(bernoulli p)` and `(geometric p)`; parameters can be symbols. With them you get formulas rather than numbers:

```lisp
(distribution-mean '(exponential lam))                       ; (expt lam -1)
(distribution-variance '(gamma k th))                        ; (* k (expt th 2))
(distribution-cdf '(exponential 2) 'x)                       ; (+ 1 (* -1 (exp (* -2 x))))
(distribution-moment '(exponential lam) 3)                   ; (* 6 (expt lam -3))
(moment-generating-function '(poisson lam) 't)               ; (exp (* lam (+ -1 (exp t))))
(characteristic-function '(normal mu sigma) 't)
(expectation '(exp (* 2 x)) 'x '(normal 0 1))                ; (exp 2)
(expectation '(/ 1 (+ x 1)) 'x '(uniform 0 1))               ; (log 2)
(probability '(and (> x -1) (< x 1)) 'x '(normal 0 1))
(probability '(= x 2) 'x '(poisson 3))                       ; (* 9/2 (exp -3))
```

The two lines without printed results give `(exp (+ (* -1/2 (expt sigma 2) (expt t 2)) (* i mu t)))` for the characteristic function and `(+ (* -1/2 (erf (* -1 (expt 2 -1/2)))) (* 1/2 (erf (expt 2 -1/2))))` for the probability, which is erf(1/sqrt 2), about 0.6827: the familiar fact that 68 percent of a normal lies within one standard deviation. You can get the number with `(evaluate-expr '(erf (/ 1 (sqrt 2))) nil)`, which prints `0.6826894921370857`.

`expectation` of a polynomial times an exponential is read off the moment generating function; anything else it integrates (or sums, for discrete distributions) against the density. This is the exact counterpart to the Monte Carlo experiments earlier in the chapter, and an excellent way to check a simulation.
