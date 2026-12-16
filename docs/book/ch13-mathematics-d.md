
## Patterns and rewrite rules

Underneath `simplify`, `full-simplify` and `solve` there is a general **rewrite engine** in the manner of Mathematica's `ReplaceAll`, and it is yours to use. You can teach the system new identities, transform expressions into the shape you need, or query an expression for the pieces of a certain form.

### The pattern language

A pattern is an expression with pattern variables in it:

| Pattern | Matches |
|---|---|
| `?x` | any one expression, binding it to `?x` (a repeated `?x` must match equal values) |
| `??x` | zero or more arguments in an argument list, binding them as a list |
| `?_` and `??_` | the same, without binding |
| `(:test pat fn)` | `pat`, provided `(fn matched-expression)` is true |
| `(:and p ...)`, `(:or p ...)`, `(:not p)` | combinations |
| any other atom | itself, by `equal` |

The heads `+`, `*`, `and` and `or` are **orderless and flat**: their arguments match in any order, and a bare trailing variable may absorb the leftover arguments. `pattern-match` returns the bindings (an alist) as its first value and a success flag as the second; `pattern-binding` reads a variable from the bindings. Note the argument order, the variable first:

```lisp
(pattern-match '(+ (sin ?x) ??rest) '(+ a (sin 3) b))
(pattern-binding '?x (pattern-match '(+ (sin ?x) ??rest) '(+ a (sin 3) b)))
(pattern-match '(f ?x ?x) '(f 1 2))        ; no match: the two ?x must be equal
(pattern-match '(f ?x ?x) '(f 1 1))
(pattern-match '(:or (* ?c ?x) ?x) '(* 3 y))
(pattern-match '(+ ?a ?b) '(+ x y z))      ; flat: ?b absorbs the leftover arguments
```

```text
((??rest a b) (?x . 3))
3
nil
((?x . 1))
((?x . y) (?c . 3))
((?b + y z) (?a . x))
```

In the first result the sequence variable `??rest` is bound to `(a b)`, shown in dotted form as `(??rest a b)`. Observe that `(+ a (sin 3) b)` matched with `(sin 3)` in the middle: the order of the arguments does not matter for `+`. In the last result, `?b` is bound to `(+ y z)`.

There is no `Optional` in this pattern language: where Mathematica would write `c_. x_`, you write `(:or (* ?c ?x) ?x)` and handle the two cases yourself.

### Rules and replacement

A rule is `(lhs rhs)` in a list, or a `make-rule` object, optionally with a guard. The right-hand side is a template in which pattern variables are substituted and `??x` is spliced in; or `(:call fn)`, where `fn` receives the bindings and computes the result.

`replace-all` makes one top-down pass, rewriting each subexpression by the first rule that matches and *not* rescanning the result. `replace-repeated` repeats until nothing changes, and signals an error after `:limit` passes (default 1000). Both accept `:normalize`, a function (typically `#'simplify`) applied to every rewritten result.

```lisp
(replace-all '(f 1 2 3) '(((f ??a) (g ??a))))                  ; (g 1 2 3)
(replace-all '(sin (+ a b)) '(((sin (+ ?x ?y)) (+ (* (sin ?x) (cos ?y)) (* (cos ?x) (sin ?y))))))
(replace-repeated '(f (g (g (g (h 1))))) '(((g (g ?x)) ?x)))  ; (f (g (h 1)))
(replace-repeated '(+ (* 2 x) (* 3 x))
                  '(((+ (* ?c ?x) (* ?d ?x)) (* (+ ?c ?d) ?x)))
                  :normalize #'simplify)                       ; (* 5 x)
```

The second of these printed `(+ (* (sin a) (cos b)) (* (cos a) (sin b)))`. In the third, a pair of `g` is cancelled wherever possible, leaving one.

A rule sees the *shape* you wrote and nothing else, and here is a case that catches everybody once. The rule `(+ (* ?c ?x) (* ?d ?x))` has exactly two terms, and `(+ (* 2 x) (* 3 x) (* 4 x))` has three. Because neither argument pattern is a *bare* variable, nothing absorbs the third term, and the rule never fires:

```lisp
(replace-repeated '(+ (* 2 x) (* 3 x) (* 4 x))
                  '(((+ (* ?c ?x) (* ?d ?x)) (* (+ ?c ?d) ?x)))
                  :normalize #'simplify)
; => (+ (* 2 x) (* 3 x) (* 4 x))        unchanged

(replace-repeated '(+ (* 2 x) (* 3 x) (* 4 x) y)
                  '(((+ (* ?c ?x) (* ?d ?x) ??r) (+ (* (+ ?c ?d) ?x) ??r)))
                  :normalize #'simplify)
; => (+ (* 9 x) y)
```

Adding `??r` to the pattern and the template fixes it. (Of course `simplify` itself already collects like terms, `(simplify '(+ (* 2 x) (* 3 x) (* 4 x)))` is `(* 9 x)`; the point is how patterns see the world.)

Guards and computed right-hand sides need real functions, so build the rule with `make-rule`:

```lisp
(defvar *numeric-f*
  (make-rule '(f ?a) '(g ?a)
             :when (lambda (b) (numberp (pattern-binding '?a b)))))
(replace-all '(+ 1 (f 3) (f x)) (list *numeric-f*))     ; (+ 1 (g 3) (f x))

(defvar *times*
  (make-rule '(f ?a ?b)
             (list :call (lambda (b) (* (pattern-binding '?a b) (pattern-binding '?b b))))))
(replace-all '(f 2 3) (list *times*))                   ; 6
```

> **Gotcha**: inside a quoted rule list such as `'(((f ?a) (g ?a) :when ...))` the guard is just quoted data, not a function, so it will not work. Use `make-rule` (or `defrules`, which evaluates the guard) whenever a rule needs `:when` or `(:call fn)` with a lambda. The same goes for any rule variable that appears on the right and not on the left: the engine signals "Pattern variable ?x is not bound in the rule right-hand side".

### Named rule sets

`defrules` names a set of rules; `apply-rules` runs a set to a fixed point. As an example, here are the logarithm expansion laws. (They are not valid for all complex numbers, which is why `simplify` does not apply them unasked.)

```lisp
(defrules expand-logs
  ((log (* ?a ?b))      (+ (log ?a) (log ?b)))
  ((log (expt ?a ?n))   (* ?n (log ?a))))

(apply-rules 'expand-logs '(log (* x (expt y 3))))
(apply-rules 'expand-logs '(log (* x (expt y 3) z)))
```

```text
(+ (log x) (* 3 (log y)))
(+ (log x) (+ (* 3 (log y)) (log z)))
```

In the second result the nesting `(+ (log x) (+ ...))` appears because the rule applied to a three-way product splits one factor off at a time; apply `simplify` to flatten it, or pass `:normalize #'simplify`. A rule set whose rules chase each other loops, and the limit catches it:

```lisp
(replace-repeated '(a) '(((a) (b)) ((b) (a))) :limit 20)
; Error: REPLACE-REPEATED did not reach a fixed point in 20 passes
```

### Querying expressions

The query functions use the same patterns to search an expression without rewriting it:

```lisp
(expr-cases '(+ (sin x) (* 2 (cos x)) (sin (* 2 x))) '(sin ?_))   ; ((sin x) (sin (* 2 x)))
(expr-count '(+ (sin x) (sin (* 2 x)) (cos x)) '(sin ?_))         ; 2
(expr-free-p '(* 2 (cos x)) '(sin ?_))                            ; t
(expr-match-p '(* 3 x) '(* ?c ?x))                                ; t
(expr-position '(+ (sin x) (* 2 (sin y))) '(sin ?_))              ; ((1) (2 2))
```

`expr-position` returns paths as lists of 1-based argument indices: the second `sin` is the second argument of the sum, whose own second argument is `(sin y)`. `set-expr-attributes` declares other heads flat or orderless if you introduce your own commutative operators.

> **Note**: the rewrite engine rewrites *arguments*, never heads, and it does not flatten nested sums in the expression being matched. If your input may contain `(+ a (+ b c))`, run `simplify` over it first.

## The Wolfram Language reader

Most people who write mathematics for a computer algebra system write it in the notation of the Wolfram Language: `Integrate[x^2, x]`, `Solve[x^2 == 1, x]`. NeoGenera has a reader for that notation. It parses Wolfram syntax, calls the functions of the symbolic layer under their Wolfram names, runs a small language of assignments, pattern definitions, pure functions and lists around them, draws plots, and writes the results back as Wolfram text.

It is a **reader for the notation, not an implementation of the Wolfram Language.** Every function does what its Lisp counterpart does, with the same limits, and where the layer signals an error, so does the reader. It is useful for three things: typing mathematics the way you learned it; porting snippets from books and courses; and writing notebook cells (the Notebook chapter's `wolfram` language).

### Four functions and a command

In the interactive Listener, `:wl` evaluates the rest of the line and prints a Wolfram-text result:

```text
:wl Integrate[x^2, x]
x^3/3
:wl Solve[{x + y == 3, x - y == 1}, {x, y}]
{{x -> 2, y -> 1}}
:wl DSolve[{y''[x] + y[x] == 0, y[0] == 1, y'[0] == 0}, y[x], x]
{{y[x] -> Cos[x]}}
```

(These transcripts are from the manual; the commands run only in the interactive window system. The same expressions through `wl-string` produced identical text when I ran them headless.) From Lisp there are four functions:

| Function | Result |
|---|---|
| `(wl "text")` | parse, evaluate, return a Lisp expression, ready for the other symbolic functions |
| `(wl-string "text")` | the same, written as Wolfram text |
| `(wl-form "text")` | parse only; shows how the text is understood |
| `(wl-format expr)` | a Lisp expression written as Wolfram text |

```lisp
(wl "Integrate[x^2, x]")                  ; (* 1/3 (expt x 3))
(wl-form "Integrate[x^2, x]")             ; (integrate (expt x 2) x)
(wl-form "Sin[x]^2 + 1")                  ; (+ (expt (sin x) 2) 1)
(wl-form "f[x_Integer] := x^2")           ; (setdelayed (f (pattern x "Integer")) (expt x 2))
(wl-form "#^2 + #2 &")                    ; #'(+ (expt (slot 1) 2) (slot 2))
(wl-format '(+ x (expt y 2)))             ; "x + y^2"
(wl-string "Solve[x^2 == 1, x]")          ; "{{x -> 1}, {x -> -1}}"
```

Because `wl` returns Lisp data, a Wolfram expression feeds straight into everything earlier in the chapter, in either direction:

```lisp
(differentiate (wl "Sin[x]^2") 'x)         ; the Lisp function, on a Wolfram-read expression
(wl-format (integrate '(* x (exp x)) 'x))  ; "x*E^x - E^x"
```

### Names, variables and syntax

Wolfram names are capitalised: `Sin`, `Integrate`, `Pi`, `E`, `I`, `Infinity`, `EulerGamma`, `True`. Anything the tables do not know is an ordinary variable, upper-cased into a Lisp symbol, so `x` and `X` are the same variable, and results are written back in lower case. A function the tables do not know, such as `Foo[1, 2]` or the `y[x]` of a differential equation, becomes a list headed by its name: `(foo 1 2)`, and is written back as `foo[1, 2]` (so `Module[{a}, a]` just comes back as `module[{a}, a]`; it does not work, see the end of this section).

The input syntax is a useful subset of the Wolfram input form: calls `f[x, y]`, lists `{a, b}`, parts `list[[i]]` (negative indices count from the end), derivatives `y'[x]`, numbers (`1.5`, `1/2` is a rational), strings, `(* comments *)`, and the usual operators including juxtaposition for multiplication (`2 x`), `^`, `!`, `/@`, `@@`, `//`, `/.`, `->`, `&` for pure functions, `=`, `:=` and `;`. `2^3^2` is `2^(3^2)`, 512, as in Wolfram. Syntax errors tell you what was expected and where: `Wolfram syntax: expected , or ] (at character 17)`. An error at the very end of the text, such as an unclosed bracket, is a condition of type `wl-incomplete` (a subtype of `wl-syntax-error`), because more text could cure it; the notebook uses that to find where a statement ends.

### Calculus and algebra by their Wolfram names

The table of names is large (more than a hundred). I ran each of these:

```lisp
(wl-string "D[Sin[x] Exp[x], x]")                    ; "Cos[x]*E^x + E^x*Sin[x]"
(wl-string "D[x^5, {x, 2}]")                         ; "20*x^3"
(wl-string "Integrate[Sin[x]^2, {x, 0, Pi}]")        ; "Pi/2"
(wl-string "Integrate[1/(1 + x^2), {x, 0, Infinity}]") ; "Pi/2"
(wl-string "Integrate[x y, {x, 0, 1}, {y, 0, x}]")   ; "1/8"
(wl-string "Limit[Sin[x]/x, x -> 0]")                ; "1"
(wl-string "Series[Exp[x], {x, 0, 4}]")              ; "SeriesData[x, 0, {1, 1, 1/2, 1/6, 1/24}, 0, 5, 1]"
(wl-string "Normal[Series[Cos[x], {x, 0, 6}]]")      ; "1 - x^2/2 + x^4/24 - x^6/720"
(wl-string "Sum[i, {i, 1, n}]")                      ; "n/2 + n^2/2"
(wl-string "Sum[1/k^2, {k, 1, Infinity}]")           ; "Pi^2/6"
(wl-string "Factor[x^4 - y^4]")                      ; "(x^2 + y^2)*(x - y)*(x + y)"
(wl-string "Apart[1/(x^2 - 1)]")                     ; "-1/(2*(1 + x)) + 1/(2*(-1 + x))"
(wl-string "FullSimplify[Sin[x]^2 + Cos[x]^2]")      ; "1"
(wl-string "Solve[x^3 - 6 x^2 + 11 x - 6 == 0, x]")  ; "{{x -> 1}, {x -> 2}, {x -> 3}}"
(wl-string "Roots[x^2 == 1, x]")                     ; "x == 1 || x == -1"
(wl-string "Eliminate[{x == t^2, y == t^3}, {t}]")   ; "x^3 - y^2 == 0"
(wl-string "FindRoot[Cos[x] - x, {x, 1}]")           ; "{{x -> 0.7390851332151607}}"
(wl-string "DSolve[{y'[x] == y[x] + x, y[0] == 1}, y[x], x]")   ; "{{y[x] -> -1 - x + 2*E^x}}"
(wl-string "RSolve[{a[n + 1] == 2 a[n], a[0] == 1}, a[n], n]")  ; "{{a[n] -> 2^n}}"
(wl-string "LaplaceTransform[t Exp[-2 t], t, s]")    ; "1/(4 + 4*s + s^2)"
(wl-string "Grad[x^2 y, {x, y}]")                    ; "{2*x*y, x^2}"
```

Two small differences from Wolfram are worth knowing. `Series` prints the `SeriesData` form (apply `Normal` for the polynomial). And the transform conventions and the forms of the results are the Lisp functions', not necessarily those of Wolfram: the Laplace transform above is expanded as `1/(4 + 4 s + s^2)` where Wolfram would give `1/(2 + s)^2`. Solutions to `Solve` come out as lists of rules; `Limit` takes `Direction -> 1` (from below) or `Direction -> -1` (from above).

Nothing is evaluated for you that the Lisp layer cannot do. `Integrate[Sin[x^2], x]` gives the same error as in Lisp, "Cannot integrate (sin (expt x 2))"; the reader does not return the unevaluated expression as Wolfram would.

### Sessions, assignments and definitions

The reader keeps a **session**: what has been assigned and defined stays for the expressions evaluated afterwards (until `wl-reset`).

```lisp
(wl-reset)
(wl-string "x = 3; x^2 + 1")                    ; "10"
(wl-string "Clear[x]; x^2 + 1")                 ; "1 + x^2"
(wl-string "a = 5; b := a + 10; a = 7; b")      ; "17"
(wl-string "f[x_] := x^2 + 1")                  ; ""    (Null prints as nothing)
(wl-string "f[3]")                              ; "10"
(wl-string "f[a + b]")                          ; "1 + (a + b)^2"
(wl-string "g[x_Integer] := x + 1; g[a]")       ; "g[a]": a is not an Integer, so g stays unevaluated
(wl-string "fib[0] = 0; fib[1] = 1; fib[n_] := fib[n - 1] + fib[n - 2]; fib[20]")   ; "6765"
```

The difference between `=` and `:=` is the usual one: `=` evaluates its right side now, `:=` keeps it and evaluates it at each use. That is why `b` came out 17, not 15. A pattern may require a **head**: `x_Integer`, `x_Real`, `x_Rational`, `x_Number`, `x_Symbol`, `x_String`, `x_List`. Definitions with literal arguments such as `fib[0] = 0` are tried before general ones, whatever the order of definition. If nothing matches, the call is left alone, `f[1, 2]` stays `f[1, 2]`. Runaway recursion is caught at 250 nested calls with an error instead of hanging:

```lisp
(wl-string "g[n_] := g[n + 1]; g[1]")
; Error: Wolfram syntax: recursion limit of 250 nested calls exceeded
```

> **Gotcha**: only the arguments of a definition can be patterns. Patterns that match sequences (`x__`), `?` tests, and `/;` conditions are syntax errors, and there is no general rule-based pattern matching like `Cases`. For that, use the Lisp rewrite engine of the previous section, which is more general in some ways (orderless matching, sequence variables).

The names of built-ins cannot be reassigned: `Pi = 3` is the error "Pi is a built-in name and cannot be assigned to".

### Pure functions, lists and Table

`body &` is a function with slots `#`, `#1`, `#2`. Lists are values, and arithmetic is *listable*: it works on each element.

```lisp
(wl-string "Table[i^2, {i, 5}]")                      ; "{1, 4, 9, 16, 25}"
(wl-string "Table[i j, {i, 3}, {j, 3}]")              ; "{{1, 2, 3}, {2, 4, 6}, {3, 6, 9}}"
(wl-string "Table[Sin[k Pi/6], {k, 0, 6}]")           ; "{0, 1/2, Sqrt[3]/2, 1, Sqrt[3]/2, 1/2, 0}"
(wl-string "Table[k, {k, 1, 10, 3}]")                 ; "{1, 4, 7, 10}"
(wl-string "Map[#^2 &, {1, 2, 3}]")                   ; "{1, 4, 9}"
(wl-string "(#^2 + 1) & /@ {1, 2, 3}")                ; "{2, 5, 10}"
(wl-string "Plus @@ {a, b, c}")                       ; "a + b + c"
(wl-string "Select[Range[20], Mod[#, 3] == 0 &]")     ; "{3, 6, 9, 12, 15, 18}"
(wl-string "NestList[2 # &, 1, 5]")                   ; "{1, 2, 4, 8, 16, 32}"
(wl-string "Fold[#2 - #1 &, 0, {1, 2, 3}]")           ; "2"
(wl-string "{1, 2, 3} + 10")                          ; "{11, 12, 13}"
(wl-string "Total[Range[100]]")                       ; "5050"
(wl-string "Total[Table[1/k, {k, 1, 5}]]")            ; "137/60"
(wl-string "N[Total[Table[1/k, {k, 1, 5}]]]")         ; "2.283333333333333"
(wl-string "Take[Range[10], -3]")                     ; "{8, 9, 10}"
(wl-string "twice[f_, x_] := f[f[x]]; twice[Sin, a]") ; "Sin[Sin[a]]"
(wl-string "adder[n_] := n + # &; Map[adder[10], {1, 2}]")   ; "{11, 12}"
```

Notice that `Table[Sin[k Pi/6], ...]` returns exact values (`1/2`, `Sqrt[3]/2`), because the elements are simplified as they are produced and the symbolic `Sin` is exact at multiples of pi/6; wrap in `N[...]` for floats. The list functions known are `Range`, `Map`, `Apply`, `Select`, `Fold`, `Nest`, `NestList`, `Length`, `First`, `Last`, `Rest`, `Most`, `Reverse`, `Sort`, `Flatten`, `Total`, `Max`, `Min`, `Mean`, `Join`, `Append`, `Prepend`, `MemberQ`, `Part`, `Take` and `Drop`; and for numbers `Mod`, `Quotient`, `Floor`, `Ceiling`, `Round`, `GCD`, `LCM`, `Factorial`, `Abs`, `EvenQ`, `OddQ`, `PrimeQ` and `N`. `If` evaluates only the branch it takes.

Rules and replacement work as in Wolfram. `expr /. x -> v` substitutes, and a list of rules applies at once:

```lisp
(wl-string "x + y /. {x -> y, y -> 7}")      ; "7 + y"
(wl-string "Sin[x] /. x -> Pi/2")            ; "1"
(wl-string "Sin[a]^2 + Cos[a]^2 // FullSimplify")   ; "1"
```

The first shows the simultaneous substitution: `x` became `y` and `y` became 7, but the new `y` was not replaced again.

### Probability in Wolfram notation

The distributions are `NormalDistribution`, `UniformDistribution`, `ExponentialDistribution`, `GammaDistribution`, `ChiSquareDistribution`, `CauchyDistribution`, `PoissonDistribution`, `BinomialDistribution`, `BernoulliDistribution` and `GeometricDistribution`, with `PDF`, `CDF`, `Mean`, `Variance`, `Moment`, `MomentGeneratingFunction`, `CharacteristicFunction`, `Expectation` and `Probability`. A random variable with a distribution is written `x ~ dist`:

```lisp
(wl-string "Expectation[x^2, x ~ NormalDistribution[0, 1]]")   ; "1"
(wl-string "Probability[x > 0, x ~ NormalDistribution[]]")      ; "1/2"
(wl-string "Mean[ExponentialDistribution[lam]]")                ; "1/lam"
(wl-string "Variance[NormalDistribution[mu, s]]")               ; "s^2"
(wl-string "CDF[ExponentialDistribution[2], x]")                ; "1 - E^(-2*x)"
(wl-string "PDF[NormalDistribution[0, 1], x]")                  ; "E^(-x^2/2)/Sqrt[2*Pi]"
```

### Plots

`Plot`, `ParametricPlot`, `ListPlot`, `ListLinePlot`, `Plot3D`, `ListPlot3D`, `ListPointPlot3D`, `DensityPlot`, `MatrixPlot`, `Histogram` and `BoxWhiskerChart` draw with the system's graph functions. In a window-system terminal that can show pictures you get a picture, which you can click to open in a Graph window (a 3-D plot can be turned there with the arrow keys or the mouse); elsewhere you get a text plot made of Unicode braille dots. The *value* of a plot expression is the graph object, written `-Graphics-` or `-Graphics3D-` as text:

```lisp
(wl-string "Plot[Sin[x], {x, 0, 2 Pi}]")           ; "-Graphics-"
(wl-string "Plot3D[Sin[x] Cos[y], {x, 0, Pi}, {y, 0, Pi}]")   ; "-Graphics3D-"
```

To see the text plot headlessly, take the text of the graph with `graph-text`. Here is the plot Lisp code draws with `graph-curves`, which is what `Plot` and `ListPlot` use underneath; I trimmed the width to 50 columns:

```lisp
(let* ((xs (loop for i from 0 to 100 collect (* i 0.0628)))
       (g (graph-curves (list (cons xs (mapcar #'sin xs))) :title "sin" :width 50 :height 10)))
  (format t "~A~%" (graph-text g)))
```

```text
      sin
 1.00|⠀⠀⠀⠀⠀⠀⠀⠀⡠⠔⠒⠉⠉⠉⠑⠒⠤⡀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
     |⠀⠀⠀⠀⠀⢀⠔⠉⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⠑⢄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
     |⠀⠀⠀⢀⠔⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠑⢄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
     |⠀⠀⡰⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠑⡄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
     |⢠⠊⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⠢⡀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
     |⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠣⡀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡠⠊
     |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⢢⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⠜⠀⠀
     |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠑⢄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⠔⠁⠀⠀⠀
     |⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠑⠤⡀⠀⠀⠀⠀⠀⠀⠀⠀⠀⣀⠔⠁⠀⠀⠀⠀⠀
-1.00|⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠈⠒⠤⢄⣀⣀⣀⠤⠔⠒⠊⠀⠀⠀⠀⠀⠀⠀
     +--------------------------------------------------
      0.00                                          6.28
```

`Plot` *holds* its expression, then evaluates it at each sample point with the plot variable standing for itself, so `x = 5; Plot[x^2, {x, 0, 1}]` plots x^2 on [0, 1] and is not spoiled by the earlier assignment. A point where the value is not a real number (a division by zero, a negative square root) leaves a gap in the curve rather than an error. The options that matter are `PlotRange`, `PlotLabel`, `AxesLabel`, `PlotLegends` (a list of names, or `"Expressions"`), `ImageSize`, `PlotPoints` and `Joined -> True` for `ListPlot`; other Wolfram options are accepted and ignored.

### What is not there, and extending the reader

`Module`, `Block`, `With`, `Do`, `While` and `For` do not exist, nor does `Print`, nor `Function[...]` written out (use `&`), nor `Cases`, `Position` or `Partition`, nor `Manipulate`, nor arbitrary-precision reals (`N[x, 30]` ignores the precision). Use ordinary names and `Clear`; for loops, use `Table` and `Fold`, or switch to Lisp, which is always one function call away because `wl` returns Lisp data.

To add a function, define it with `defwl`; the arguments arrive as Lisp expressions:

```lisp
(defwl "Cube" (args) (list 'expt (first args) 3))
(wl-string "Cube[a + 1]")                 ; "(a + 1)^3"
(wl-string "Expand[Cube[a + 1]]")         ; "1 + 3*a + 3*a^2 + a^3"
(wl-string "D[Cube[x], x]")               ; "3*x^2"
```

`Cube` composes with the built-ins, because `defwl` produced an ordinary expression. Related: `wl-statements` cuts a multi-line text into statements the way a notebook does (a line that completes an expression ends a statement; an open bracket or a trailing `+` continues onto the next line), `wl-apply` applies a Wolfram function value to arguments, and `*wl-session*` holds the session, which you can rebind to keep experiments apart.

### In notebooks

A notebook code cell can be written in `wolfram`; each notebook has a session of its own, so what one cell defines is there for the next. The value of the last statement is shown, in Wolfram syntax, unless it ends in a semicolon. `CellValue["name"]` brings the value of a Lisp cell into a Wolfram cell. The Notebook chapter covers cells and options; the point here is that everything above works in a cell, plots included.

## Worked problems

The rest of the chapter combines the pieces.

### Problem 1: an independent check of a symbolic result

You derive an identity and want to be sure it is right. Two checks are cheap: a numerical test at random points, and a second symbolic route. Take the triple-angle formula. First ask the engine to expand `sin 3x`:

```lisp
(trig-expand '(sin (* 3 x)))
```

```text
(+ (* 3 (expt (cos x) 2) (sin x)) (* -1 (expt (sin x) 3)))
```

That is 3 cos^2 x sin x - sin^3 x. Test it numerically against the left side at a few points:

```lisp
(let ((lhs '(sin (* 3 x)))
      (rhs (trig-expand '(sin (* 3 x)))))
  (dolist (v '(0.3 1.7 -2.2))
    (format t "x=~A  ~A  ~A~%" v
            (evaluate-expr lhs `((x . ,v)))
            (evaluate-expr rhs `((x . ,v))))))
```

```text
x=0.3  0.7833269096274833  0.7833269096274833
x=1.7  -0.9258146823277325  -0.9258146823277322
x=-2.2  -0.3115413635133787  -0.3115413635133786
```

They agree to rounding error. And the route back, `(trig-reduce (trig-expand '(sin (* 3 x))))`, gives `(sin (* 3 x))`, closing the loop symbolically. Three independent kinds of evidence for one result.

### Problem 2: exact versus simulated expectation

For X uniform on (0, 1), what is E[1/(1 + X)]? The symbolic layer integrates the density against the function; Monte Carlo averages it over draws:

```lisp
(expectation '(/ 1 (+ x 1)) 'x '(uniform 0 1))        ; (log 2)

(rng-seed 21)
(let ((s 0.0) (n 200000))
  (dotimes (i n) (incf s (/ 1.0 (+ 1.0 (rand-uniform)))))
  (format t "MC ~,4F  exact ~,4F~%" (/ s n) (log 2.0)))
```

```text
MC 0.6931  exact 0.6931
```

Similarly, for the exponential distribution with rate 2, `(expectation '(expt x 2) 'x '(exponential 2))` is `1/2` (exactly 2/lambda^2), and a simulation with 100,000 draws of `(rand-exponential 2.0)` averaged `0.5093`; the squares of exponential draws have a heavy tail, so the Monte Carlo error here is visibly larger than in the previous case. The exact route has no error at all; the simulation is what you reach for when `expectation` has no method.

### Problem 3: a damped oscillator, end to end

A mass on a spring with damping obeys y'' + 2y' + 5y = 0, with y(0) = 1 and y'(0) = 0. Solve it exactly, check the solution against the equation, then locate numerically the first time the displacement crosses zero.

```lisp
(defvar *sol*
  (first (dsolve '((= (+ (diff (y x) x 2) (* 2 (diff (y x) x)) (* 5 (y x))) 0)
                   (= (y 0) 1) (= (diff (y 0) x) 0))
                 'y 'x)))
(expr->string *sol*)
```

```text
"(cos(2*x) + 1/2*sin(2*x))*exp(-x)"
```

Substituting back is the check: differentiate twice and form y'' + 2y' + 5y. I used the same symbolic engine for this; evaluating the residual at a point shows that it is zero to rounding:

```lisp
(let* ((d1 (differentiate *sol* 'x))
       (d2 (differentiate d1 'x))
       (residual `(+ ,d2 (* 2 ,d1) (* 5 ,*sol*))))
  (evaluate-expr residual '((x . 0.7))))
```

```text
2.220446049250313e-16
```

The residual is zero to within one unit in the last place. To find the first zero crossing, which must be where cos 2x + (1/2) sin 2x = 0, use `find-root` on a bracket. The sign is positive at 0 and, at x = 1.5, negative (cos 3 is about -0.99 and sin 3 about 0.14), so the root is bracketed by (0 1.5):

```lisp
(find-root '(+ (cos (* 2 x)) (* 1/2 (sin (* 2 x)))) 'x '(0 1.5))
```

```text
1.0172219678978514
```

That agrees to the last digit with the closed form (pi - arctan 2)/2, which `(/ (- pi (atan 2.0)) 2)` also gives as `1.0172219678978514`: cos 2x + (1/2) sin 2x = 0 means tan 2x = -2, so 2x = pi - arctan 2 on the first branch. The exact solution, the verification and the numeric root all came from the same few lines of Lisp.

### Problem 4: how many terms of a series do you need?

How good is the Maclaurin polynomial of exp(x) at x = 1? `taylor-series` gives the polynomial of any order, `evaluate-expr` evaluates it, and `exp` is the reference:

```lisp
(dolist (n '(2 4 6 8))
  (let ((p (taylor-series '(exp x) 'x 0 n)))
    (format t "order ~D: ~,10F  error ~,2E~%" n
            (evaluate-expr p '((x . 1.0)))
            (- (exp 1.0) (evaluate-expr p '((x . 1.0)))))))
```

```text
order 2: 2.5000000000  error 2.18e-1
order 4: 2.7083333333  error 9.95e-3
order 6: 2.7180555556  error 2.26e-4
order 8: 2.7182787698  error 3.06e-6
```

The error falls by two to three orders of magnitude for every two extra terms, and at order 8 it is 3.06e-6, consistent with the next term 1/9! = 2.76e-6 plus the tail. That is how you would pick a truncation order without being told one.

## Summary

| Task | Tool |
|---|---|
| Exact arithmetic, big integers, complex numbers | the numeric tower, `#C(re im)`, `polynomial-roots` |
| Reproducible random data | `rng-seed`, `rand-*`, `make-rng`, `shuffle`, `sample` |
| Linear systems, decompositions | `matrix-solve`, `lu-decompose`, `qr-decompose`, `cholesky`, `eigen-symmetric`, `eigenvalues`, `svd` |
| Least squares | `least-squares` (QR; avoid the normal equations) |
| Maximum likelihood, optimisation | `newtonmax`, `nelmeadmax`, `numgrad`, `numhess` |
| Algebra | `simplify`, `expand`, `factor`, `cancel`, `together`, `apart` |
| Calculus | `differentiate`, `integrate`, `definite-integral`, `limit`, `series`, `symbolic-sum` |
| Equations | `solve`, `roots`, `find-root`, `eliminate`, `groebner-basis`, `dsolve`, `rsolve` |
| Transforms | `laplace-transform`, `z-transform`, `fourier-transform` and their inverses |
| Probability | `distribution-*`, `expectation`, `probability` |
| Your own identities | `make-rule`, `defrules`, `replace-all`, `replace-repeated`, `apply-rules` |
| Wolfram notation | `wl`, `wl-string`, `:wl`, `defwl`, the `wolfram` notebook cell |

## Exercises

1. **Condition and accuracy.** Build the 8 by 8 Hilbert matrix with the `hilbert` function from this chapter and solve `H x = b` for `b = H (1, 1, ..., 1)`. Print the condition number and the largest error. Then multiply the right-hand side by a tiny random perturbation (use `rand-normal` with a standard deviation of 1e-10 and a seeded generator) and see how much the solution moves. How does the movement compare to the condition number times the size of the perturbation? (For reference, I measured a condition number of 1.5e10 and an unperturbed error of 4e-7; the perturbed solution moved by about 0.25.)

2. **A linear system, three ways.** Solve `2x + y - z = 8`, `-3x - y + 2z = -11`, `-2x + y + 2z = -3` with `matrix-solve` (the answer is x = 2, y = 3, z = -1), then with `lu-decompose` plus `lu-solve`, then by `(mat-vec (matrix-inverse a) b)`. Confirm each by multiplying back with `mat-vec`. (When I ran it, the residuals were 8.9e-16 for the first two, which are the same computation, and 1.8e-15 for the inverse.) Which would you trust for a badly conditioned matrix, and why?

3. **Limits and series.** Use `limit` to find the limit as x goes to 0 of `(1 - cos x)/x^2` (it is 1/2) and of `(tan x - x)/x^3` (it is 1/3), and use `series` on `(* (exp x) (sin x))` to order 5. From the output, read off the coefficient of x^3 and explain it as the product of two known series.

4. **A differential equation and its check.** Solve y'' + 4y = 0 with y(0) = 0 and y'(0) = 2 using `dsolve` (the answer is `(sin (* 2 x))`). Verify it by hand-written substitution, as in Problem 3. Then add a forcing term `(cos (* 2 x))` on the right-hand side and observe what `dsolve` does with a resonant forcing frequency. (You should see a term `(* 1/4 x (sin (* 2 x)))`, which grows without bound.)

5. **A rewrite rule of your own.** Using `defrules`, write a rule set that expands `(sqr ?x)` into `(* ?x ?x)` and applies it with `apply-rules` to `(+ (sqr a) (sqr (+ b 1)))`. Then pipe the result through `expand`. Explain why `(differentiate '(sqr x) 'x)` signals an error unless you rewrite first.

6. **The same thing in Wolfram.** Define `h[x_] := x^3 - 2 x` in the Wolfram reader, then compute `D[h[x], x]`, `Integrate[h[x], {x, 0, 2}]` and `Solve[h[x] == 0, x]` through `wl-string`. Add a `Table` of `h[k]` for k from -2 to 2.

The next chapter turns from mathematics to biology: the sequence, alignment and annotation tools of the bioinformatics toolkit, which are written in C and Lisp and make heavy use of the dataframes and statistics from the Data Analysis chapter. For the complete reference to the functions in this chapter, see the built-in manuals: `:doc math-manual` for the numerical and symbolic layers, `:doc wolfram-manual` for the Wolfram-language reader, and the design notes `docs/design/math.md` and `docs/design/symbolic.md` for how they are built.
