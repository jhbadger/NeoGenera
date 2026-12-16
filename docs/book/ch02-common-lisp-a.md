# Common Lisp in NeoGenera

*In this chapter you will learn the Common Lisp that NeoGenera implements, by using it. We work through the number tower (with exact integers, ratios, floats and complex numbers), lists, strings, sequences, hash tables, arrays, structures, `loop`, `format`, the printer's control variables, packages and the reader. We note where NeoGenera deliberately differs from the standard, and finish by writing three complete programs: a word-frequency counter, a prime sieve and a small interpreter.*

This is not a Lisp primer from scratch. If you have never seen Lisp, the interactive lessons (`:tutorial`) and the first chapters of any Common Lisp book will help, and you can read this chapter alongside them. If you have written Lisp before, you will find here the things that matter in this particular system: what is exact, what is limited, what is faster than you would guess, and where to expect surprises.

Everything in this chapter was run in NeoGenera 1.1.0. The outputs are the real outputs, sometimes trimmed (and then I say so).

## Running the examples

There are three convenient ways to try a piece of code, and you will want all of them.

1. **Type it at the Listener**, in `bin/neogenera` or `bin/neogenera --ui`. Best for one-liners. The window Listener shows results after `=>`; the line-mode Listener prints the value alone.
2. **Put it in a file and load it**: `bin/neogenera --no-toplevel --load file.lisp`. Best for programs. Output is whatever the file prints.
3. **Edit it in the editor** and evaluate with `C-x C-e` (the expression before point) or `C-M-x` (the definition at point). Best when you are developing.

In this chapter, an example written like this

```lisp
(+ 1 2)        ; => 3
```

means "evaluate the form; the value is 3". An example that prints something shows the printed text in a `text` block.

> **Gotcha** Almost all of the library, including the mathematics and statistics functions, lives in the `COMMON-LISP` package, and `COMMON-LISP-USER` uses only that package. So `(symbol-package 'mean)` is `COMMON-LISP`, and so are `square`, `sum`, `variance`, `median`, `iota` and `hash-table-keys`. If you write `(defun mean ...)` in `CL-USER` you redefine the library's `mean`, for everything in the image. Before you name a function, ask `(fboundp 'name)`. Later in this chapter we see how to put your code in a package of its own. Every example in this book avoids those names.

> **Gotcha** A file loaded with `--load` on the command line is *evaluated*, not compiled. For most code that does not matter, but for a tight numeric loop it does. The sieve program later in this chapter takes 1.3 seconds under `--load` and 0.1 seconds after `(compile 'count-primes-below)`. Functions defined at the Listener are compiled, and so is anything loaded with `(load "file.lisp")` from Lisp code, including `--eval '(load "file.lisp")'`. `(compile-file "file.lisp")` writes a `.nfasl` file that `load` reads back.

## Numbers

### Integers never overflow

Integers are exact and unbounded. Small ones (up to 61 bits, `most-positive-fixnum` is 1152921504606846975) are *fixnums* held directly in a tagged word; larger ones are *bignums*, with multiplication by Karatsuba's algorithm for large operands. Arithmetic switches between them transparently:

```lisp
(expt 2 100)                 ; => 1267650600228229401496703205376
(type-of (expt 2 100))       ; => BIGNUM
(type-of (expt 2 60))        ; => BIGNUM
most-positive-fixnum         ; => 1152921504606846975
(* most-positive-fixnum 2)   ; => 2305843009213693950
(ash 1 70)                   ; => 1180591620717411303424
(integer-length (expt 3 1000))  ; => 1585
```

`(type-of 5)` is `FIXNUM`. The practical consequence is that you can write a naive definition and get the right answer for any size: factorials, binomial coefficients, Fibonacci numbers, modular exponentiation. You never write overflow checks.

Here is modular exponentiation, the core of RSA and primality testing, in five lines. It reduces after each multiplication so intermediate values stay small, but it would be correct even if they did not:

```lisp
(defun modexp (b e m)
  (let ((r 1))
    (loop while (> e 0)
          do (when (oddp e) (setf r (mod (* r b) m)))
             (setf b (mod (* b b) m)
                   e (ash e -1)))
    r))

(modexp 7 222 1000)                     ; => 49
(mod (expt 7 222) 1000)                 ; => 49   (the slow way gives the same)
(modexp 2 (1- (expt 2 61)) (1- (expt 2 61)))   ; => 2   (2^61-1 is prime, Fermat)
```

The integer functions you will use most:

| Function | Result |
|---|---|
| `(floor 17 5)` | `3` and `2` (two values: quotient rounded down, remainder) |
| `(floor -17 5)` | `-4` and `3` |
| `(ceiling 17 5)`, `(truncate -17 5)`, `(round 17 5)` | `4`/`-3`, `-3`/`-2`, `3`/`2` |
| `(mod -17 5)`, `(rem -17 5)` | `3` (sign of divisor), `-2` (sign of dividend) |
| `(gcd 48 18)`, `(lcm 4 6)` | `6`, `12` |
| `(isqrt 1000000)` | `1000`, exact integer square root, fine for bignums |
| `(logand 12 10)`, `(logior 12 10)`, `(logxor 12 10)`, `(lognot 5)` | `8`, `14`, `6`, `-6` |
| `(ash 1024 -3)` | `128` (shift; negative shifts right) |
| `(integer-length 255)`, `(logcount 255)` | `8`, `8` |
| `(parse-integer "ff" :radix 16)` | `255` and `2` (the index where parsing stopped) |

`round` goes to the nearest even integer on ties, so `(round 5/2)` is `2` and `(round 7/2)` is `4`, and also `(round 2.5)` is `2`. That is the standard's rule and it is a classic source of "off by one half" surprises.

### Ratios are exact

Dividing two integers gives a ratio unless the division is exact:

```lisp
(/ 1 3)                ; => 1/3
(/ 6 4)                ; => 3/2
(/ 6 3)                ; => 2
(+ 1/3 1/6)            ; => 1/2
(numerator 6/4)        ; => 3
(type-of 1/3)          ; => RATIO
(expt 2 -3)            ; => 1/8
```

This is not a curiosity: it is a tool. Many numerical questions have exact answers if you refuse to use floats until the end. The 20th harmonic number, summed exactly, is a ratio of two integers that no floating-point sum would match:

```lisp
(defun harmonic (n)
  (loop for k from 1 to n sum (/ 1 k)))

(harmonic 10)          ; => 7381/2520
(harmonic 20)          ; => 55835135/15519504
(float (harmonic 20))  ; => 3.597739657143682
```

Or approximate `e` by its Taylor series using exact rationals and see how far it is from the float value:

```lisp
(defun e-approx (terms)
  (let ((sum 0) (fact 1))
    (dotimes (k terms sum)
      (when (> k 0) (setf fact (* fact k)))
      (incf sum (/ 1 fact)))))

(e-approx 15)                  ; => 47395032961/17435658240
(float (e-approx 15))          ; => 2.7182818284582297
(float (- (e-approx 15) (rational (exp 1))))   ; => -8.153428833107036e-13
```

Note `rational`: it converts a float to the exact ratio it represents, so `(rational 0.25)` is `1/4` but `(rational 0.1)` is `3602879701896397/36028797018963968`, the float's true value. `rationalize` gives the simplest ratio that rounds to the float: `(rationalize 0.1)` is `1/10`.

Here is Newton's method for the square root of 2, carried out exactly. Each step is an exact ratio, and the number of digits roughly doubles:

```lisp
(defun newton-sqrt (x &optional (steps 6))
  (let ((g 1))
    (dotimes (i steps g)
      (setf g (/ (+ g (/ x g)) 2)))))

(newton-sqrt 2)
; => 1572584048032918633353217/1111984844349868137938112
(float (newton-sqrt 2))
; => 1.414213562373095
```

> **Gotcha** `float` on a ratio converts the numerator and the denominator to floats separately and divides, so a ratio whose parts are larger than about `1.8e308` comes out wrong, not merely inexact. `(float (newton-sqrt 2 10))` is `1.0` rather than `1.4142135623730951`, and `(float (/ (expt 10 400) (1+ (expt 10 400))))` is `0.0`. A ratio with parts of a few dozen digits can also be one unit in the last place off, as the `1.414213562373095` above (the correctly rounded value prints as `1.4142135623730951`). When you carry exact ratios to a large size, scale before converting: `(float (/ (round (* r (expt 10 30))) (expt 10 30)))` is safe, because the parts stay small.

### Floats are doubles

NeoGenera has one kind of float: IEEE 754 double precision. `single-float`, `double-float`, `short-float` and `long-float` are all the same type, and `float` takes no prototype argument:

```lisp
(type-of 1.5)                 ; => FLOAT
(typep 1.5 'single-float)     ; => T
(typep 1.5 'double-float)     ; => T
(coerce 1 'single-float)      ; => 1.0
1.0e10                        ; => 1.0e10
(+ 0.1 0.2)                   ; => 0.30000000000000004
(float 1/3)                   ; => 0.3333333333333333
```

The printer prints the shortest digit string that reads back as the same double, so `(+ 0.1 0.2)` shows its true nature. Contagion works as you expect: a float anywhere in an operation makes the result a float (`(+ 1/2 0.5)` is `1.0`, `(max 1 2.0)` is `2.0`, `(/ 7 2.0)` is `3.5`). `(= 1 1.0)` is true; `(eql 1 1.0)` is false.

> **Note** `*read-default-float-format*` is `single-float`, which here is the same type as `double-float`, so `1.5`, `1.5f0` and `1.5d0` all read as the same kind of number.

The mathematical functions return floats for integer arguments, and complex numbers when the real result does not exist:

```lisp
(sqrt 16)           ; => 4.0
(sqrt 2)            ; => 1.4142135623730951
(sqrt -4)           ; => #C(0.0 2.0)
(exp 1)             ; => 2.718281828459045
(log 100 10)        ; => 2.0
(log 8 2)           ; => 3.0
(atan 1 1)          ; => 0.7853981633974483
(sin (/ pi 6))      ; => 0.49999999999999994
(expt 2.0 0.5)      ; => 1.4142135623730951
(floor 1e20)        ; => 100000000000000000000
```

`(floor 1e20)` is worth a look: floats convert to exact integers with no overflow, so `(floor 1e20)` yields the bignum `100000000000000000000`.

Overflow produces infinities rather than an error, and `+infinity+` and `+nan+` are available as constants:

```lisp
(* 1d200 1d200)       ; => #<+Infinity>
(exp 1000)            ; => #<+Infinity>
(list +infinity+ (- +infinity+) +nan+)    ; => (#<+Infinity> #<-Infinity> #<NaN>)
(> +infinity+ 1d300)  ; => T
```

Dividing by zero is different: `/` signals `division-by-zero`, for floats as well as integers:

```lisp
(handler-case (/ 1 0)   (division-by-zero () :div0))   ; => :DIV0
(handler-case (/ 1.0 0) (division-by-zero () :div0))   ; => :DIV0
```

> **Gotcha** A NaN compares equal to itself under `=` (`(let ((n (- +infinity+ +infinity+))) (= n n))` is `T`), unlike IEEE 754 where NaN is unequal to everything. Do not use `=` to detect NaNs. Also, `most-positive-double-float` is `1.7976931348623157e308`, `least-positive-double-float` is `4.94065645841247e-324`, and `double-float-epsilon` is `1.1102230246251568e-16`.

Formatting floats is the job of `format`, covered below: `(format nil "~,3F" 3.14159)` is `"3.142"`.

### Complex numbers

Complex numbers are part of the tower and have rational or float parts. They read and print as `#C(re im)`:

```lisp
(complex 1 2)                 ; => #C(1 2)
(* #C(1 2) #C(3 4))           ; => #C(-5 10)
(abs #C(3 4))                 ; => 5.0
(realpart #C(3 4))            ; => 3
(conjugate #C(3 4))           ; => #C(3 -4)
(phase #C(0 1))               ; => 1.5707963267948966
(exp (* #C(0 1) pi))          ; => #C(-1.0 1.2246467991473532e-16)
(cis 0)                       ; => #C(1.0 0.0)
(sqrt -2.0)                   ; => #C(0.0 1.4142135623730951)
```

The last pair of lines show Euler's identity as a float computation: `e^(i*pi)` is `-1` plus a rounding residue of about `1.2e-16`. Complex numbers with integer parts stay exact: `(* #C(1 2) #C(3 4))` is exactly `#C(-5 10)`. Note that `abs` of a complex number is always a float.

### Reading and writing numbers in other bases

The reader accepts `#x`, `#b`, `#o` and `#NNr` prefixes:

```lisp
#xff       ; => 255
#b1010     ; => 10
#o17       ; => 15
#36rZZ     ; => 1295
```

Printing in another base uses `*print-base*` and `*print-radix*`, covered in the section on printing variables below.

### Random numbers

`(random 100)` gives an integer in `[0, 100)` and `(random 1.0)` a float in `[0, 1)`. A random state is an object: `(make-random-state nil)` makes a copy of the current state, so two draws from separate copies of the same state repeat each other. The statistics library has its own seedable generators, described in the mathematics chapters.

### Exercises in miniature

Try each of these before moving on; each takes one line:

* How many decimal digits does `(expt 2 1000)` have? (`(length (prin1-to-string (expt 2 1000)))`, which gives 302.)
* What is the sum of the digits of `2^1000`? Use `(loop for c across (prin1-to-string n) sum (digit-char-p c))`; the answer is 1366.
* What is the sum of the digits of 100!? It is 648.

## Lists

A list is a chain of conses. `(cons 1 2)` makes the pair `(1 . 2)`, and a list is a chain of pairs ending in `nil`. The Lisp you will write most is list code, and NeoGenera's list library is the standard one:

```lisp
(cons 1 '(2 3))             ; => (1 2 3)
(list 1 2 3)                ; => (1 2 3)
'(1 . (2 . (3 . nil)))      ; => (1 2 3)
(car '(a b c))              ; => A
(cdr '(a b c))              ; => (B C)
(cadr '(a b c))             ; => B
(first '(a b c))            ; => A
(third '(a b c))            ; => C
(last '(a b c))             ; => (C)
(nth 2 '(a b c))            ; => C
(nthcdr 2 '(a b c))         ; => (C)
(length '(a b c))           ; => 3
(reverse '(1 2 3))          ; => (3 2 1)
(append '(1 2) '(3) '(4 5)) ; => (1 2 3 4 5)
(butlast '(1 2 3))          ; => (1 2)
(subseq '(a b c d e) 1 3)   ; => (B C)
(list* 1 2 '(3 4))          ; => (1 2 3 4)
(iota 5)                    ; => (0 1 2 3 4)
(iota 5 1)                  ; => (1 2 3 4 5)
(iota 5 0 2)                ; => (0 2 4 6 8)
```

> **Note** `iota` is not in the standard; NeoGenera has it, as many Lisps do. It is a library function in `COMMON-LISP`, along with `hash-table-keys`, `hash-table-values` and a few others that this chapter mentions when it uses them.

### Mapping, filtering, folding

```lisp
(mapcar #'1+ '(1 2 3))                        ; => (2 3 4)
(mapcar #'+ '(1 2 3) '(10 20 30))             ; => (11 22 33)
(mapcan (lambda (x) (list x x)) '(1 2))       ; => (1 1 2 2)
(maplist #'identity '(1 2 3))                 ; => ((1 2 3) (2 3) (3))
(remove-if #'oddp '(1 2 3 4 5))               ; => (2 4)
(remove 3 '(1 3 2 3))                         ; => (1 2)
(remove-duplicates '(1 2 1 3 2))              ; => (1 3 2)
(reduce #'+ '(1 2 3 4))                       ; => 10
(reduce #'+ '(1 2 3) :initial-value 100)      ; => 106
(reduce #'list '(1 2 3 4))                    ; => (((1 2) 3) 4)
(reduce #'list '(1 2 3) :from-end t)          ; => (1 (2 3))
(find-if #'evenp '(1 3 4 5))                  ; => 4
(position 3 '(1 2 3))                         ; => 2
(count-if #'evenp '(1 2 3 4))                 ; => 2
(some #'evenp '(1 3 5))                       ; => NIL
(every #'oddp '(1 3 5))                       ; => T
```

The `(reduce #'list ...)` pair is the best way to remember what the fold direction does: from the left, `(((1 2) 3) 4)`, from the right, `(1 (2 3))`.

### Sorting

`sort` takes a predicate and an optional `:key`. It is destructive for lists (use the result, not the argument) and works on vectors as well. `stable-sort` preserves the order of equal elements:

```lisp
(sort (list 3 1 2) #'<)                              ; => (1 2 3)
(sort (list "pear" "fig" "apple") #'string<)         ; => ("apple" "fig" "pear")
(sort (list '(b 2) '(a 3) '(c 1)) #'< :key #'second) ; => ((C 1) (B 2) (A 3))
(stable-sort (list '(1 . a) '(0 . b) '(1 . c) '(0 . d)) #'< :key #'car)
                                                     ; => ((0 . B) (0 . D) (1 . A) (1 . C))
(sort (vector 5 3 1) #'<)                            ; => #(1 3 5)
```

> **Tip** `(sort (copy-list data) #'<)` is the safe idiom when you still need `data`. Sorting a literal list `'(3 1 2)` is undefined in Common Lisp, since you are modifying a constant.

### Sets, association lists and property lists

The set operations treat lists as sets, and do not promise an order of the result (we sort before showing):

```lisp
(sort (union '(1 2 3) '(2 3 4)) #'<)   ; => (1 2 3 4)
(intersection '(1 2 3) '(2 3 4))       ; => (2 3)
(set-difference '(1 2 3) '(2 3 4))     ; => (1)
(subsetp '(1 2) '(1 2 3))              ; => T
(adjoin 4 '(1 2 3))                    ; => (4 1 2 3)
```

An *association list* is a list of pairs, looked up with `assoc` (and `rassoc` for the other direction). Give a `:test` when keys are strings:

```lisp
(assoc 'b '((a . 1) (b . 2)))                           ; => (B . 2)
(cdr (assoc :y '((:x . 1) (:y . 2))))                   ; => 2
(assoc "b" '(("a" . 1) ("b" . 2)) :test #'string=)      ; => ("b" . 2)
(acons 'c 3 '((a . 1)))                                 ; => ((C . 3) (A . 1))
(pairlis '(a b) '(1 2))                                 ; => ((B . 2) (A . 1))
```

A *property list* alternates keys and values, and `getf` is also a `setf` place:

```lisp
(getf '(:a 1 :b 2) :b)                     ; => 2
(getf '(:a 1) :zzz :default)               ; => :DEFAULT
(let ((plist (list :a 1)))
  (setf (getf plist :b) 2)
  plist)                                   ; => (:B 2 :A 1)
```

Association lists and plists are fine for a dozen entries and awkward beyond that. For more, use a hash table (below).

### Places and destructive operations

Lisp's `setf` generalises assignment to *places*: variables, list elements, array elements, struct slots, hash table entries, property lists. `push`, `pop`, `incf`, `decf`, `rotatef` and others work on any place:

```lisp
(let ((l (list 1 2 3)))
  (push 0 l)                 ; l is (0 1 2 3)
  (pop l)                    ; back to (1 2 3)
  (incf (car l) 10)          ; the first element becomes 11
  l)                         ; => (11 2 3)

(let ((x (list 1 2 3)))
  (setf (second x) 'two)
  x)                         ; => (1 TWO 3)
```

Lists share structure, which is the reason `eq` and `equal` differ and the reason destructive operations need care:

```lisp
(let ((a (list 1 2)) (b nil))
  (setf b a)                 ; b and a are the same list
  (setf (car a) 99)
  b)                         ; => (99 2)

(equal '(1 (2)) '(1 (2)))    ; => T
(eq '(1) '(1))               ; => NIL
(tree-equal '(1 (2)) '(1 (2)))  ; => T
```

`destructuring-bind` takes a list apart according to a lambda list, including nested lists, `&optional`, `&key` and `&rest`:

```lisp
(destructuring-bind (a (b c) &rest d) '(1 (2 3) 4 5)
  (list a b c d))            ; => (1 2 3 (4 5))
```

and `multiple-value-bind` takes the values of a form apart:

```lisp
(multiple-value-bind (q r) (floor 17 5) (list q r))   ; => (3 2)
```
