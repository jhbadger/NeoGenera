# Mathematics and Symbolic Computation

*NeoGenera carries a numerical library and a small computer-algebra system, both written in Lisp and both loaded into the one `COMMON-LISP` package, so every function in this chapter is available at the Listener the moment you start. You will learn to work with exact and complex numbers, draw reproducible random numbers, solve and factor matrices, maximise functions numerically, and then switch to the symbolic side: simplifying, differentiating, integrating, solving equations, taking limits and series, and rewriting expressions by pattern. The chapter ends with the Wolfram-language reader, which lets you drive the same engine in Mathematica notation, and with a handful of complete worked problems.*

Statistics, hypothesis tests, models and data frames have their own chapter (the Data Analysis chapter). This chapter is about the mathematics underneath them, and about the symbolic engine that has nothing to do with data at all.

A word about how the examples are printed. Every code block below was run in the built system, and the output shown is what came back. Lisp prints symbols in upper case by default; to make the transcripts easier to read I evaluated `(setf *print-case* :downcase)` first in the sessions that print symbolic expressions, so you will see `(expt x 2)` where your own Listener may print `(EXPT X 2)`. Nothing else is different. Where an output was long I have trimmed it and said so.

## Numbers: exact, floating and complex

NeoGenera's numeric tower is the Common Lisp one. Integers never overflow, ratios are exact, and floats are IEEE doubles.

```lisp
(* 3 4)                     ; 12
(/ 1 3)                     ; 1/3, an exact ratio
(+ 1/3 1/6)                 ; 1/2
(expt 2 200)                ; a 61-digit integer, exactly
```

Large products use Karatsuba multiplication, so you do not have to be afraid of big numbers. The product `(* (expt 3 100000) (expt 7 50000))` has 89,968 decimal digits and comes back at once. The check I ran was `(length (format nil "~D" (* (expt 3 100000) (expt 7 50000))))`, which printed `89968`.

Floats follow IEEE 754 including the special values. There are named constants for infinity and not-a-number, and three predicates for them:

```lisp
(format t "~A ~A ~A~%" +infinity+ -infinity+ +nan+)
(format t "~A ~A ~A~%" (float-nan-p +nan+) (float-infinity-p +infinity+) (finite-p 1.0))
```

```text
#<+Infinity> #<-Infinity> #<NaN>
T T T
```

> **Gotcha**: the symbolic layer, described later, has its own symbol `infinity`. It is an expression used by `limit`, `symbolic-sum` and `definite-integral`, and is unrelated to the float values `+infinity+` and `-infinity+`.

The infinities and NaN come out of arithmetic that overflows or is undefined, but `/` itself signals `Division by zero` for a zero divisor, whether the zero is exact or `0.0`, so at the Listener you should test for zero yourself.

### Complex numbers

Complex numbers are part of the kernel's numeric tower, not an add-on library. You can write them with the `#C(re im)` reader syntax or build them with `complex`; the arithmetic operators, `expt`, `sqrt`, `exp`, `log` and the trigonometric functions all accept them.

```lisp
(sqrt -4)                       ; #C(0.0 2.0)
(* #C(1 2) #C(3 4))             ; #C(-5 10)
(sqrt #C(3 4))                  ; #C(2.0 1.0)
(log -1)                        ; #C(0.0 3.141592653589793)
(exp (* #C(0 1) pi))            ; #C(-1.0 1.2246467991473532e-16)
(expt #C(0 1) 2)                ; -1
```

All six lines are real output. Two details deserve a comment. First, `(* #C(1 2) #C(3 4))` stays exact, `#C(-5 10)`, because both parts are integers; `sqrt` of a negative integer, on the other hand, goes through floating point and gives `#C(0.0 2.0)`. Second, Euler's identity does not come out as exactly -1: the imaginary part is the 1.22e-16 of double-precision rounding in `sin(pi)`. That is the right answer to the question the computer was actually asked, and it is also a nice reminder that `pi` here is a double, not the symbol `pi` of the symbolic layer.

Taking a complex number apart uses the standard accessors:

```lisp
(realpart #C(3 4))    ; 3
(imagpart #C(3 4))    ; 4
(abs #C(3 4))         ; 5.0
(conjugate #C(3 4))   ; #C(3 -4)
(phase #C(0 1))       ; 1.5707963267948966
```

The older names `c+`, `c*`, `c/`, `c-`, `cexp`, `clog`, `csqrt`, `cexpt`, `csin`, `ccos` and `cabs` survive from the days when complex numbers were a library type. They are now plain calls to the generic operations and exist so that old code keeps working. New code should use `+`, `*`, `exp` and the rest.

### Polynomial roots

`polynomial-roots` takes the coefficients **highest power first** and returns all the roots, real and complex:

```lisp
(polynomial-roots '(1 -6 11 -6))    ; x^3 - 6x^2 + 11x - 6
(polynomial-roots '(1 2 5))         ; x^2 + 2x + 5
(polynomial-roots '(1 0 0 0 -1))    ; x^4 - 1
```

```text
(1.0 2.0 3.0)
(#C(-1.0 -2.0) #C(-1.0 2.0))
(1.0 #C(0.0 1.0) #C(0.0 -1.0) -1.0)
```

> **Gotcha**: the coefficient order is easy to get backwards. `polynomial-roots` wants highest power first, as you would write the polynomial on paper. The coefficient-list polynomials of the symbolic layer (`poly*`, `poly-divide`, `poly-gcd`) are the other way round, lowest power first: `(1 0 -1)` there means `1 - x^2`. Check the docstring with `(doc 'polynomial-roots)` when in doubt.

Roots are found numerically, so a repeated root loses accuracy. For `(x - 1)^3`, that is `'(1 -3 3 -1)`, the three roots come back as `1.0`, `#C(0.99997927 -2.77e-5)` and `#C(1.00000066 -5.6e-7)`. A triple root is an ill-conditioned problem: a perturbation of size epsilon in the coefficients moves the roots by about the cube root of epsilon. If you need exact roots of an integer polynomial, use the symbolic `solve` or `roots`, which factor first; both appear later in this chapter.

### Special functions

The numeric special functions are `log-gamma`, `gamma-function`, `erf`, `erfc`, `beta-inc` (the regularised incomplete beta function), `gamma-p` and `gamma-q` (the regularised lower and upper incomplete gamma functions), `choose` for exact binomial coefficients, and the hyperbolic functions.

```lisp
(log-gamma 5.0)       ; 3.178053830347944   (log 24)
(gamma-function 5.0)  ; 23.99999999999996
(erf 1.0)             ; 0.8427007929497148
(erfc 1.0)            ; 0.15729920705028522
(choose 10 3)         ; 120, an exact integer
(gamma-p 2.0 1.0)     ; 0.2642411176571153
(beta-inc 2.0 3.0 0.5); 0.6875000000000008
(sinh 1.0)            ; 1.1752011936438014
```

Observe that `(gamma-function 5.0)` is 23.99999999999996, not 24: it is computed by exponentiating `log-gamma`. For an exact factorial use an integer product such as `(apply #'* (loop for i from 1 to 20 collect i))`, which gives `2432902008176640000`, and for an exact binomial coefficient use `choose`. (`factorial` exists only as a head in symbolic expressions, not as a function.) These functions are the building blocks of the distribution functions (`pnorm`, `pt`, `pchisq`, ...) described in the Data Analysis chapter.

## Random numbers

All the randomness in NeoGenera comes from one generator family: xoshiro128\*\*, a small and fast generator that needs only 32-bit integer arithmetic, seeded through splitmix64. The practical consequence is the property you want most when doing numerical experiments: **a seed gives the same stream on every platform**. The first outputs for a seed are pinned by a test in the repository, so the stream cannot change by accident.

The default generator is the variable `*rng*`. `rng-seed` reseeds it, and `make-rng` makes a fresh independent generator that you pass as the last optional argument to any of the drawing functions.

```lisp
(rng-seed 2024)
(loop repeat 3 collect (rand-normal 10.0 2.0))
```

```text
(9.174810866216585 10.634128650072055 11.025273743549583)
```

Run that on any machine and you get those three numbers. Reseed with the same value and you get them again:

```lisp
(rng-seed 1)
(let ((a (loop repeat 3 collect (rand-int 100))))
  (rng-seed 1)
  (list a (loop repeat 3 collect (rand-int 100))))
```

```text
((66 9 93) (66 9 93))
```

The drawing functions are these. All take an optional generator as their last argument; `rand-uniform`, for example, takes *only* the generator, so a range goes through `rand-range`.

| Function | Draws |
|---|---|
| `(rand-uniform)` | a float in [0, 1), 53 random bits |
| `(rand-range lo hi)` | a float in [lo, hi) |
| `(rand-int n)` | an integer in 0..n-1 |
| `(rand-bool p)` | true with probability p (default 0.5) |
| `(rand-normal mean sd)` | a normal deviate |
| `(rand-exponential rate)` | exponential with the given rate |
| `(rand-gamma shape scale)`, `(rand-beta a b)` | gamma and beta deviates |
| `(rand-chisq df)`, `(rand-t df)` | chi-square and Student t |
| `(rand-binomial n p)`, `(rand-poisson lambda)`, `(rand-geometric p)` | integer-valued draws |
| `(shuffle seq)`, `(sample seq k)`, `(sample-with-replacement seq k)`, `(rand-choice seq)` | permuting and sampling |

`shuffle` and `sample` return a vector, as the following session shows, even if you hand them a list.

```lisp
(rng-seed 42)
(shuffle (list 1 2 3 4 5))                   ; #(2 4 3 1 5)
(sample (list 1 2 3 4 5 6 7 8) 3)            ; #(1 7 4)
(rand-choice '(a b c))                       ; c
(sample-with-replacement '(a b c) 5)         ; #(a b b a b)
```

These are the values after `(rng-seed 42)`; with only one stream, they depend on how many draws came before, and the point to notice is the types. When you need independent streams, for example one per simulation run, make several generators:

```lisp
(let ((r (make-rng 7)))
  (list (rand-uniform r) (rand-normal 0.0 1.0 r)))
```

```text
(0.4193505224726699 1.9209147380318943)
```

### A first experiment: do the random numbers behave?

Never trust a generator you have not poked. Twenty thousand normal deviates ought to have a mean near 0 and a standard deviation near 1:

```lisp
(rng-seed 9)
(let ((xs (loop repeat 20000 collect (rand-normal 0.0 1.0))))
  (format t "mean ~,3F  sd ~,3F~%" (mean xs) (std-dev xs)))
```

```text
mean 0.001  sd 0.999
```

### Monte Carlo estimation

Monte Carlo is the standard first use of a random number generator: estimate a quantity by simulation. The classic example estimates pi from the fraction of random points in the unit square that fall inside the quarter circle.

```lisp
(rng-seed 5)
(let ((hits 0) (n 100000))
  (dotimes (i n)
    (let ((x (rand-uniform)) (y (rand-uniform)))
      (when (<= (+ (* x x) (* y y)) 1.0) (incf hits))))
  (format t "pi ~~ ~,4F~%" (/ (* 4.0 hits) n)))
```

```text
pi ~ 3.1423
```

The error of a Monte Carlo estimate shrinks like one over the square root of the number of samples, so a hundred thousand samples buys about two to three correct digits, which is what we see. This is why Monte Carlo is a tool for problems where nothing better exists, such as the birthday problem:

```lisp
(rng-seed 77)
(let ((hits 0) (n 5000))
  (dotimes (i n)
    (let ((days (loop repeat 23 collect (rand-int 365))))
      (when (/= (length days) (length (remove-duplicates days)))
        (incf hits))))
  (format t "P(shared birthday, 23 people) ~~ ~,3F~%" (/ hits (float n))))
```

```text
P(shared birthday, 23 people) ~ 0.499
```

The exact answer is 0.5073, and our estimate with 5,000 trials is within the roughly 0.007 standard error of it. (Later in this chapter you will see how the symbolic probability functions give exact answers for continuous problems.)

A random walk is just as short. Start at zero, step plus or minus one with equal probability, and keep track of the farthest point reached:

```lisp
(rng-seed 10)
(let ((pos 0) (maxp 0))
  (dotimes (i 1000)
    (incf pos (if (< (rand-uniform) 0.5) -1 1))
    (setf maxp (max maxp pos)))
  (format t "end ~D  max ~D~%" pos maxp))
```

```text
end 20  max 38
```

Resampling methods (the bootstrap and the permutation test) build on the same generator; they appear in the Data Analysis chapter, but a taste is worth having here. `bootstrap-ci` takes the data and a statistic function:

```lisp
(rng-seed 3)
(bootstrap-ci '(2.1 3.4 1.9 5.6 4.4 3.8 2.7 4.9 3.3 6.1) #'mean)
```

```text
(3.01975 4.6605)
```

A 95 percent percentile interval for the mean of those ten numbers is 3.02 to 4.66. Compare the interval from the classical t test on the same data, 2.80 to 4.84, which is wider; with ten observations the bootstrap interval is known to be a little optimistic.

> **Tip**: always call `rng-seed` at the top of any script whose output you want to reproduce, and always give a *different* seed to separate experiments. If you forget, the generator starts from seed 42 each time the system boots, so even then a fresh image is repeatable, but a long session is not.
