# The Wolfram Language Reader

NeoGenera's symbolic mathematics (differentiation, integration, solving, series, transforms, probability, polynomial algebra) is a set
of Lisp functions that work on expressions written as Lisp lists. Most people write mathematics for a computer algebra system in the notation of
the **Wolfram Language** (`Integrate[x^2, x]`, `Solve[x^2 == 1, x]`), so there is a reader for that notation: it parses Wolfram syntax, calls the
functions of the symbolic layer under their Wolfram names, runs a small language of assignments, definitions with patterns, pure functions and lists
around them, draws plots, and writes the results back as Wolfram text.

It is a **reader for the notation, not an implementation of the Wolfram Language.** Each function does what its Lisp counterpart does, with the same limits;
where the layer signals an error, so does the reader. What is not here is listed at the end ("What is not here"). Everything in this manual is in
`lisp/math/94-wolfram.lisp`; the symbolic functions themselves are described in `topic:math-manual`.

## Getting started

In the Listener, `:wl` evaluates the rest of the line and prints the result as Wolfram text:

```
:wl Integrate[x^2, x]
x^3/3
:wl Solve[{x + y == 3, x - y == 1}, {x, y}]
{{x -> 2, y -> 1}}
:wl DSolve[{y''[x] + y[x] == 0, y[0] == 1, y'[0] == 0}, y[x], x]
{{y[x] -> Cos[x]}}
:wl Plot[Sin[x], {x, 0, 2 Pi}]
```

(the last shows a picture, on a terminal that can, and a text plot otherwise; click it to open it in a window). From Lisp there are four functions:

```
(wl "Integrate[x^2, x]")             ; => (* 1/3 (EXPT X 3)): parse, evaluate, return a Lisp expression
(wl-string "Solve[x^2 == 1, x]")     ; => "{{x -> 1}, {x -> -1}}": the same, written as Wolfram text
(wl-form "Sin[x]^2 + 1")             ; => (+ (EXPT (SIN X) 2) 1): parse only, nothing evaluated
(wl-format '(+ x (expt y 2)))        ; => "x + y^2": a Lisp expression as Wolfram text
```

[wl](fn:wl) returns Lisp data, so its results go straight into the other functions of the layer; [wl-string](fn:wl-string) is for showing
a result; [wl-form](fn:wl-form) only reads, which is useful to see how something is understood (a call of a command stays a list headed by its
name: `(wl-form "Integrate[x^2, x]")` is `(INTEGRATE (EXPT X 2) X)`); [wl-format](fn:wl-format) writes any expression of the layer, including
the results of the Lisp functions, as Wolfram text.

A notebook cell can be written in Wolfram too; see "In notebooks" below.

## Syntax

The syntax understood is that of the Wolfram Language's input form, a useful subset of it:

* **Calls and lists:** `f[x, y]`, `{a, b, c}`, parts `list[[i]]` (`list[[-1]]` is the last, `m[[i, j]]` or `m[[i]][[j]]` for nested lists), and derivatives
  `y'[x]`, `y''[x]`.
* **Numbers, strings, comments:** `42`, `1.5` (a double float), `2.` (the real 2.0), `.5`, `1/2` (a rational); strings in double quotes with `\"` and `\\`;
  `(* comments *)`, which may span lines.
* **Operators**, from the tightest binding: `[[ ]]` and `[ ]` (application); `'`; `!` (factorial); `^` (right associative: `2^3^2` is `2^(3^2)`); `@` (prefix
  application); `/@` (Map) and `@@` (Apply); unary minus (so `-x^2` is minus the square); `*`, `/` and juxtaposition (`2 x`, `x y`, `2(x + 1)`); `+` and `-`;
  `== != < > <= >=`; `!`; `&&`; `||`; `~` (`x ~ dist`, a random variable with a distribution); `->` (a rule); `/.` (replacement); `//` (postfix application,
  `expr // Simplify`); `&` (a pure function); `=` and `:=`; and `;` between statements.
* **Patterns:** `x_`, `x_Integer`, `_`, only in the arguments of a definition (see below).
* **Slots:** `#` and `#1`, `#2`, ... in pure functions.

Things that are a syntax error: `x__` and `x___` (patterns that match several arguments), `?` tests and `/;` conditions. A syntax error
says what was expected and where: `Wolfram syntax: expected ] but found , (at character 12)`. An error at the very end of the text, such as an unclosed bracket or a
trailing operator, is the condition `wl-incomplete` (a `wl-syntax-error` too): more text could make it right. The notebook uses that to see where a statement ends.

### Statements

A text with several statements, `a = 1; b = a + 1; b * 10`, has the value of the last (and `a;` with a trailing semicolon has no value: it is `Null`, which prints as
nothing). A notebook cell is cut into statements as a Wolfram notebook cuts it: a line that completes an expression ends a statement, and one that does not (an open
bracket, a trailing `+`) goes on to the next line. [wl-statements](fn:wl-statements) does the cutting:

```
(wl-statements "f[x_] := x^2
f[3]")           ; => ("f[x_] := x^2" "f[3]")
```

## Names and variables

A name that is not one of the Wolfram names the tables know is an ordinary symbol, a **variable**. It becomes a Lisp symbol by upper-casing the name, so `x` and `X` are the
same variable, and results are written back in lower case. Wolfram names are written with a capital: `Sin`, `Integrate`, `Pi`, `E`, `I`, `Infinity`, `EulerGamma`, `Degree`, `True`,
`False`, `Null`. These stand for the values the symbolic layer uses for them: `Pi` is `pi`, `I` the imaginary unit, `E^x` is `(exp x)`, `Infinity` is `infinity`.

The Lisp symbols `i`, `pi`, `infinity` and `euler-gamma` are the layer's constants, and `symbolic-sum` over a variable called `I` would be wrong (it takes it for the imaginary unit). So a variable
written `i`, `pi`, `infinity` or `euler-gamma` *in lower case* is kept distinct from the constant: it is a different symbol with the lower-case name. That is why
`Sum[i, {i, 1, n}]` sums over a variable called `i` and gives `n/2 + n^2/2`. Variables are interned in the current package (`*package*`) when the reader runs.

A function the tables do not know, such as `Foo[1, 2]` or the `y[x]` of a differential equation, becomes a list headed by its upper-cased name, `(foo 1 2)`, and is written back in
lower case: `foo[1, 2]`.

`True` and `False` are the symbols `wl-true` and `wl-false` (not `t` and `nil`: `t` is also an ordinary variable, the time of `LaplaceTransform[..., t, s]`), and `Null` is `wl-null`.

## Assignments, definitions and patterns

The reader keeps a **session**: what has been assigned and defined, for the expressions evaluated afterwards.

```
x = 3                       (* x has the value 3 *)
b := a + 10                 (* b is worked out each time it is used *)
f[x_] := x^2 + 1            (* a function *)
fib[0] = 0; fib[1] = 1; fib[n_] := fib[n - 1] + fib[n - 2]; fib[20]     (* 6765 *)
```

* `x = value` evaluates the right side now; `x := expr` keeps it and evaluates it at each use (it is `Null`, which prints as nothing). `Set` of a call, `f[x_] = x^2`, defines a function too.
* `f[x_, y_]` has two arguments. A pattern may name a **head** that the argument must have: `x_Integer`, `x_Real` (a float), `x_Rational`, `x_Number`, `x_Symbol`, `x_String`, `x_List`. `_` matches anything
  without naming it. A definition may have literal arguments: `fib[0] = 0`.
* Definitions with literal arguments are tried before the general ones, whatever the order they were made in, so the recursive `fib` above works; a definition with the same pattern as an earlier one
  replaces it. If no definition matches, the call is left as it is: `f[1, 2]` stays `f[1, 2]`.
* Pattern variables are local to the definition's body: the caller's variables are not visible in it, and the pattern variable does not leak out. Nested calls are limited to 250, so that runaway recursion
  is an error (`recursion limit of 250 nested calls exceeded`), not a hang.
* `Clear[x, f]` (or `ClearAll`) forgets values and definitions, and [wl-reset](fn:wl-reset) forgets everything. The built-in names (`Pi`, `Sin`, `Integrate`, `Plot`, ...) cannot be assigned to.
* A variable that holds a function can be called: a pattern variable (`twice[f_, x_] := f[f[x]]; twice[Sin, a]` is `Sin[Sin[a]]`) or a pure function (`sq = #^2 &; sq[7]` is 49).

The session is the value of `*wl-session*`, a structure made by `make-wl-session`; a program can bind its own, and each notebook has one of its own.

`Module`, `Block` and `With` do not exist; use ordinary names, and `Clear`.

## Pure functions

`body &` is a function whose slots are `#` (the first argument), `#1`, `#2`, ...:

```
Map[#^2 &, {1, 2, 3}]               (* {1, 4, 9} *)
(#^2 + 1) & /@ {1, 2, 3}            (* {2, 5, 10}: f /@ list is Map *)
Plus @@ {a, b, c}                   (* a + b + c: f @@ list is Apply *)
Select[Range[20], Mod[#, 3] == 0 &] (* {3, 6, 9, 12, 15, 18} *)
Fold[#2 - #1 &, 0, {1, 2, 3}]       (* 2 *)
adder[n_] := n + # &; Map[adder[10], {1, 2}]    (* {11, 12} *)
```

A pure function remembers the local variables where it was made. `#` outside a pure function is an error.

## Lists

A list `{a, b, c}` is a value. Inside the evaluator lists carry a tag, because a plain Lisp list such as `(a b)` could not be told from a call `a[b]`; the tag is taken off in what
[wl](fn:wl) returns, and the commands that come from the symbolic layer get plain lists. You only meet the tag if you call the evaluator's functions directly.

Arithmetic and the elementary functions work on each element of a list (they are *listable*): `{1, 2, 3} + 10` is `{11, 12, 13}`, `2 {a, b}` is `{2*a, 2*b}`, `{1, 2} {3, 4}` is `{3, 8}`, `Sin[{0, Pi/2}]`
is `{0, 1}`. Lists of unequal length are an error.

| Function | Gives |
|---|---|
| `Table[expr, {i, n}]` | the values of `expr` for i = 1..n; also `{i, a, b}`, `{i, a, b, step}`, `{i, {v1, v2, ...}}`, a plain count `Table[expr, 3]`, and several iterators for nested tables (the first is the outer) |
| `Range[n]`, `Range[a, b]`, `Range[a, b, step]` | the numbers (exact when the arguments are) |
| `Map[f, list]`, `f /@ list` | `f` applied to each element |
| `Apply[f, list]`, `f @@ list` | `f` with the elements as its arguments |
| `Select[list, test]` | the elements for which the pure function or function `test` gives `True` |
| `Fold[f, x, list]`, `Nest[f, x, n]`, `NestList[f, x, n]` | repeated application |
| `Length`, `First`, `Last`, `Rest`, `Most`, `Reverse`, `Sort`, `Flatten`, `Total`, `Max`, `Min`, `Mean` | as in Wolfram (`Mean` of a list is the arithmetic mean, of a distribution its mean) |
| `Join`, `Append`, `Prepend`, `MemberQ` | |
| `Part`, `list[[i]]`, `Take[list, n]`, `Take[list, -n]`, `Take[list, {a, b}]`, `Drop[list, ...]` | parts (indices count from 1; negative from the end) |

`Table` holds its body and evaluates it once for each value of the iterator variable, which is local; the elements that are symbolic expressions are simplified, as Wolfram evaluates them.

## Numbers, comparisons and conditions

Arithmetic on numbers is done at once: `2 + 5` is 7, `2^3` is 8, `3!` is 6, `1/2` is the rational 1/2, `1/2.` is 0.5. A comparison of numbers is `True` or `False`:

| Function | |
|---|---|
| `==  !=  <  >  <=  >=`, `And` (`&&`), `Or` (`\|\|`), `Not` (`!`) | `True` or `False` for numbers (and truth values); with symbols in them a comparison stays an equation or an inequality, which is what `Solve`, `Probability` and the like want |
| `If[cond, a, b]` | evaluates only the branch taken; `If[cond, a]` is `Null` when false; a condition that is neither `True` nor `False` is an error |
| `Mod`, `Quotient`, `Floor`, `Ceiling`, `Round`, `GCD`, `LCM`, `Factorial`, `Abs` | on numbers; with symbols in them the call is left as it is (`Mod[n, 3]`) |
| `EvenQ`, `OddQ`, `PrimeQ` | on whole numbers |
| `N[expr]` | the value as a number (lists too: `N[{1/2, Pi}]` is `{0.5, 3.14159...}`) |

An expression that is not a command (`Sin[Pi/6]`, `2 + 3 x`) is **simplified** when it is the whole thing evaluated, as Wolfram evaluates it: `Sin[Pi/6]` is `1/2` and `Gamma[5]` is `24`.

## Calculus

| Wolfram | Does | Lisp counterpart |
|---|---|---|
| `Integrate[f, x]` | indefinite integral | `integrate` |
| `Integrate[f, {x, a, b}]` | definite integral; `b` may be `Infinity`; several iterators nest (the last is the innermost) | `definite-integral` |
| `D[f, x]`, `D[f, {x, n}]`, `D[f, x, y]` | derivatives (several variables one after the other) | `differentiate` |
| `Limit[f, x -> a]` | limit; `Direction -> 1` from below, `-1` from above (or `"FromBelow"`, `"FromAbove"`) | `limit` |
| `Series[f, {x, a, n}]` | `SeriesData[x, a, {coefficients}, nmin, nmax, 1]`, as Wolfram's InputForm | `series` |
| `Normal[series]` | the polynomial of a series | `series-normal` |
| `Residue[f, {x, a}]` | residue | `residue` |
| `Sum[f, {i, a, b}]`, `Product[f, {i, a, b}]` | symbolic sums and products; `b` may be `n` or `Infinity` | `symbolic-sum`, `symbolic-product` |
| `Grad[f, {x, y}]`, `Div[F, vars]`, `Curl[F, vars]`, `Laplacian[f, vars]` | vector calculus | `gradient`, `divergence`, `curl`, `laplacian` |
| `Wronskian[{f, g}, x]` | Wronskian | `wronskian` |

## Algebra and solving

| Wolfram | Does | Lisp counterpart |
|---|---|---|
| `Simplify`, `FullSimplify` | algebraic simplification; with the identities (`Sin[x]^2 + Cos[x]^2` is 1) | `simplify`, `full-simplify` |
| `Expand`, `Factor`, `Together`, `Cancel`, `Apart[f]`, `Apart[f, x]`, `Collect[f, x]` | polynomial and rational function algebra | `expand`, `factor`, `together`, `cancel`, `apart`, `collect-terms` |
| `TrigExpand`, `TrigReduce` | `Cos[2 x]` into `Cos[x]^2 - Sin[x]^2` and back | `trig-expand`, `trig-reduce` |
| `PolynomialGCD`, `PolynomialLCM`, `PolynomialQuotient[p, q, x]`, `PolynomialRemainder[p, q, x]` | | `polynomial-gcd`, `polynomial-lcm`, `poly-quotient`, `poly-remainder` |
| `Resultant[p, q, x]`, `Discriminant[p, x]` | | `poly-resultant`, `poly-discriminant` |
| `Coefficient[f, x]`, `Coefficient[f, x, n]`, `CoefficientList[f, x]`, `Exponent[f, x]` | | `poly-coefficient`, `poly-coefficient-list`, `poly-exponent` |
| `GroebnerBasis[{p1, ...}, {x, ...}]` | | `groebner-basis` |
| `Solve[eqs, vars]` | solutions as a list of rule lists, `{{x -> 1}, {x -> -1}}`; one equation or a list, one variable or a list | `solve` |
| `NSolve[eqs, vars]` | the same with numbers | `solve`, then numeric |
| `Roots[eq, x]` | the solutions as a condition, `x == 1 \|\| x == -1` | `roots` |
| `Reduce[eqs, vars]` | `x == 2 && y == 1`; equations only, no inequalities | `solve` |
| `Eliminate[eqs, {a}]` | the equations with the variables `a` removed | `eliminate` |
| `FindRoot[f, {x, x0}]` | a numerical root, `{x -> 1.41421}` | `find-root` |
| `DSolve[eqn, y[x], x]` | ordinary differential equations, with initial conditions in a list: `{y'[x] == y[x], y[0] == 1}`; the result is `{{y[x] -> ...}}` | `dsolve` |
| `RSolve[eqn, a[n], n]` | recurrences, `{a[n + 1] == 2 a[n], a[0] == 1}` | `rsolve` |
| `expr /. x -> v`, `expr /. {x -> a, y -> b}` | replacement; the rules of a list apply at once (`x + y /. {x -> y, y -> 7}` is `7 + y`) | `substitute-expr` |

Derivative conditions such as `y'[0] == 1` do not name the variable; `DSolve` and `RSolve` supply theirs.

## Transforms and generating functions

| Wolfram | Lisp counterpart |
|---|---|
| `LaplaceTransform[f, t, s]`, `InverseLaplaceTransform[F, s, t]` | `laplace-transform`, `inverse-laplace-transform` |
| `ZTransform[f, n, z]`, `InverseZTransform[F, z, n]` | `z-transform`, `inverse-z-transform` |
| `FourierTransform[f, t, w]`, `InverseFourierTransform[F, w, t]` | `fourier-transform`, `inverse-fourier-transform` |
| `GeneratingFunction[f, n, x]` | `generating-function` |

The conventions are those of the Lisp functions (for example the constants of the Fourier transform), not necessarily Wolfram's defaults.

## Probability

The distributions are `NormalDistribution[m, s]` (`NormalDistribution[]` is the standard normal), `UniformDistribution[{a, b}]` (or `[]`), `ExponentialDistribution`, `GammaDistribution`,
`ChiSquareDistribution`, `CauchyDistribution`, `PoissonDistribution`, `BinomialDistribution`, `BernoulliDistribution` and `GeometricDistribution`; their parameters are those of the
distributions of the symbolic layer. With them: `PDF[d, x]`, `CDF[d, x]`, `Mean[d]`, `Variance[d]`, `Moment[d, k]`, `MomentGeneratingFunction[d, t]`, `CharacteristicFunction[d, t]`,
`Expectation[f, x ~ d]` and `Probability[cond, x ~ d]`:

```
:wl Expectation[x^2, x ~ NormalDistribution[0, 1]]
1
:wl Probability[x > 0, x ~ NormalDistribution[]]
1/2
```

## Plots

The plot functions draw with the graph functions of the system (`graph-curves`, `graph-function3d`, `graph-surface`, `graph-histogram`, ...), so a plot is a picture where the terminal
shows pictures and a text plot elsewhere; clicking it opens it in a Graph window, and a 3-D plot can be turned there with the arrow keys or the mouse (see `topic:data-analysis-manual`). The result of a
plot function is the graph object, written `-Graphics-` (or `-Graphics3D-`) as text.

| Wolfram | Draws | Lisp function |
|---|---|---|
| `Plot[f, {x, a, b}]`, `Plot[{f, g}, {x, a, b}]` | curves of one or more expressions | `graph-curves` |
| `ParametricPlot[{fx, fy}, {t, a, b}]` | a curve; a list of `{fx, fy}` pairs is several | `graph-curves` |
| `ListPlot[data]`, `ListLinePlot[data]` | points, or points joined by lines | `graph-curves` |
| `Plot3D[f, {x, a, b}, {y, c, d}]` | a surface | `graph-function3d` |
| `ListPlot3D[matrix]`, `ListPointPlot3D[{{x, y, z}, ...}]` | a surface from a grid of heights, points in space | `graph-surface`, `graph-scatter3d` |
| `DensityPlot[f, {x, a, b}, {y, c, d}]`, `MatrixPlot[matrix]` | a colour map | `graph-heatmap` |
| `Histogram[data]`, `Histogram[data, bins]` | a histogram | `graph-histogram` |
| `BoxWhiskerChart[{data1, data2}]` | box plots | `graph-boxplot` |

`ListPlot` takes `{y1, y2, ...}` (the x values are 1, 2, 3, ...), `{{x1, y1}, {x2, y2}, ...}`, or a list of several of those, one curve each. `Plot`, `ParametricPlot`, `Plot3D` and `DensityPlot` **hold**
their expression: it is worked out with the plot variables standing for themselves (so an `x` assigned earlier does not get in) and then evaluated at each sample point; a point where the value is not a
real number (a division by zero, the square root of a negative number) is a gap in the curve, and so is one outside `PlotRange`. If no `PlotRange` is given, `Plot` shows the whole curve, unless a few huge values
(the sides of `Tan[x]`) would flatten the rest, in which case it shows the middle of the data. Expressions with other variables in them work if those have values: `a = 3; Plot[a x, {x, 0, 1}]`.

| Option | Effect |
|---|---|
| `PlotRange -> {ymin, ymax}` or `{{xmin, xmax}, {ymin, ymax}}` | what the axes cover (`All` and `Automatic`: the data) |
| `PlotLabel -> "text"` | the title (an expression is written as Wolfram text) |
| `AxesLabel -> {"x", "y"}` (and a third for 3-D plots) | the axis labels |
| `PlotLegends -> {"name1", "name2"}` or `"Expressions"` | a legend to the right of a plot of several curves |
| `ImageSize -> n`, `Tiny`, `Small`, `Medium`, `Large` | the size (about eight pixels to a column of text; 40, 60 or 80 columns for the names) |
| `PlotPoints -> n` | the number of samples (200 for a curve, 300 for a parametric curve, 30 for a surface, 40 for a density plot) |
| `Joined -> True` | `ListPlot` with the points joined |

The other options of Wolfram's plot functions (`PlotStyle`, `Axes`, `Frame`, `GridLines`, `AspectRatio`, `Mesh`, `Filling`, `PlotMarkers`, `ColorFunction`, ...) are accepted and ignored. The Lisp functions have their own keywords
(`:title`, `:xlabel`, `:rotate-z`, ...), which `topic:data-analysis-manual` describes.

## In notebooks

A code cell can be written in `wolfram` (`C-c C-g` sets the language; the fence is ` ```wolfram `). It is run like the cells of the other languages (`topic:notebook-manual`), with these specifics:

* Each notebook has a Wolfram session of its own: what one cell assigns or defines is there for the cells after it. Running every cell (`C-c C-r`) starts again from nothing; running one cell does not.
* The cell is cut into statements as a Wolfram notebook cuts it (see "Statements"), and run in order. The value of the last statement is shown as `=> value` in Wolfram syntax, unless that statement ends with a
  semicolon. A plot is shown as a picture, and can be clicked.
* `CellValue[3]` and `CellValue["name"]` give a Lisp cell's value (named with `C-c C-s`) to a Wolfram cell, and `(cell-value 3)` or `(cell-value :name)` in a Lisp cell gives a Wolfram cell's value as a Lisp expression.
* A cell that makes a 3-D plot can show it from several sides with the cell option `fig.views=4` (see `topic:notebook-manual`).
* Errors appear in the cell as `Error: ...`; `C-g` stops a cell that runs too long.
* The file type of tangled Wolfram cells is `.wl`, with `(* comments *)`. An R Markdown or Jupyter file with Wolfram chunks, cells or kernels (`wolfram`, `mathematica`) is read as Wolfram cells.

## What is not here

The reader is a notation for the symbolic layer, and the layer does not do everything Wolfram does. Not supported: `Module`, `Block`, `With`, `Do`, `While`, `For`; patterns that match sequences (`x__`), `?` tests and `/;` conditions;
rule-based pattern matching other than in the arguments of a definition; `Function[...]` written out (use `&`); `Print` and other output functions; strings as values beyond labels; most of the structural functions (`Position`, `Cases`, `Union`, `Partition`, ...);
inequalities in `Reduce`; `Show` and combined graphics; interactive `Manipulate`. Symbolic results are the layer's: where it has no method (a non-elementary integral, an unsolvable equation), you get its error, not an unevaluated expression. Results are
numbers as double floats; there are no arbitrary-precision reals (`N[x, 30]` ignores the precision).

## From Lisp

| Function | |
|---|---|
| [wl](fn:wl) `text` | read, evaluate, return a Lisp expression (lists plain) |
| [wl-string](fn:wl-string) `text` | read, evaluate, return Wolfram text |
| [wl-form](fn:wl-form) `text` | read only; patterns, slots and pure functions appear as `(pattern x head)`, `(slot n)`, `(function body)` |
| [wl-format](fn:wl-format) `expr` | write an expression of the symbolic layer as Wolfram text |
| [wl-statements](fn:wl-statements) `text` | cut a text into statements |
| [wl-reset](fn:wl-reset) | forget the session; `*wl-session*` holds it |
| [wl-apply](fn:wl-apply) `f args` | apply a Wolfram function value (a pure function or a symbol) to argument values |
| `defwl`, `defwl-raw`, `defwl-hold` | define a Wolfram function: from plain-list arguments, from tagged-list arguments, or from unevaluated syntax trees |
| [graph-curves](fn:graph-curves) | the multi-curve graph that `Plot` and `ListPlot` draw |

To add a function to the reader, define it with `defwl` (the arguments arrive as translated Lisp expressions, lists plain; a second value may be a function that prints the result):

```
(defwl "Cube" (args) (list 'expt (first args) 3))
```
