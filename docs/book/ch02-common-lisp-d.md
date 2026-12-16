
## The dialect's limits

NeoGenera implements a large, practical subset of Common Lisp, "written to be read and changed rather than to be a drop-in replacement for SBCL or CCL", in the words of its compatibility document. Two test suites measure it. `make conformance` runs about 600 cases written against the specification, grouped by chapter of the standard (numbers, lists, sequences and strings, control, hash tables and structures, conditions, CLOS, format and printing), and `docs/CONFORMANCE.md` currently reports 598 of 598 passing. `make ansi-test` runs the much larger ANSI `ansi-test` suite: 19,293 of 21,920 tests pass (88.0%) as of the last recorded run (2026-11-28), and every one of the 978 standard symbols has a definition. The failures are operators that behave differently from the standard, ranked by operator in `docs/ANSI-TEST.md`.

The deliberate deviations are listed in `docs/COMPATIBILITY.md`. The ones that will matter in practice:

| Area | What is different |
|---|---|
| Floats | one type, IEEE double. `single-float`, `short-float` and `long-float` are the same type; `float` ignores a prototype argument. `/` by zero signals `division-by-zero` for floats too. Overflow gives infinities; NaN compares `=` to itself. |
| Float printing | `*print-base*` and `*print-radix*` affect integers and ratios, not floats. |
| Strings | characters are code points; UTF-8 is the only external format; a case mapping that changes length (`ß` to `SS`) is not made; `base-char` is the same type as `character`. |
| Arrays | specialised element types are checked but **not packed**: each element takes a word. A specialised vector is not a `simple-vector`. A displaced array inherits its target's element type. |
| Structures | `:type` and `:read-only` slot options are not enforced; `equalp` does not compare structure slots. |
| Compiler | `speed` and `space` qualities do nothing; only `notinline` is acted on; types outside a small lattice (`string`, `vector`, `deftype` names, `member`) in declarations are ignored; `define-compiler-macro` records the macro but the compiler does not expand it. |
| CLOS | complete for ordinary use, with a large MOP, but generic functions are not instances (you cannot subclass `standard-generic-function`), and `:argument-precedence-order` is ignored in dispatch. |
| Streams and files | `stream-element-type` is always `character`; `with-open-file` supports `:direction`, `:if-exists` and `:if-does-not-exist` for text files only (`read-byte` and `write-byte` work on any file stream). |
| Printing | `*print-lines*` is not acted on; `*print-pretty*` is off by default; with it on, `prin1` and friends lay out lists but not vectors or `print-object` methods. |
| Packages | the standard API with SBCL-style locks; `COMMON-LISP` is **not** locked in the shipped image because the library lives in it. |
| Evaluation | `defmacro` expansion is memoised in place, so a macro with side effects at expansion time runs once per source form. |

Some of the surprises I found are not in the list because they are bugs rather than decisions: `(float huge-ratio)` for components beyond the double range, and the `|1+|` printing. Treat what you find as a report to be filed, not as a rule.

> **Note** One consequence of "every standard symbol exists" is that a symbol being *defined* does not mean the operator is complete. If something you expect from another Lisp behaves oddly, consult `docs/ANSI-TEST.md`, which says which operators have the most failing tests, and look at `:doc` for the function: the docstring and the manual say what this system actually does.

## Program 1: a word-frequency counter

The first program reads text, splits it into words, counts them in a hash table, and prints the most frequent. It exercises strings, hash tables, sorting, `format` and file I/O, and it puts the code in a package of its own, as a real program should.

```lisp
;;; word-frequency counter
(defpackage :wordfreq
  (:use :common-lisp)
  (:export #:word-frequencies #:top-words #:report))
(in-package :wordfreq)

(defun word-char-p (ch)
  "True for characters that can be part of a word."
  (or (alpha-char-p ch) (char= ch #\')))

(defun tokenize (text)
  "Split TEXT into a list of lower-case words."
  (let ((words '()) (start nil))
    (dotimes (i (length text))
      (if (word-char-p (char text i))
          (unless start (setf start i))
          (when start
            (push (string-downcase (subseq text start i)) words)
            (setf start nil))))
    (when start (push (string-downcase (subseq text start)) words))
    (nreverse words)))

(defun word-frequencies (text)
  "Return a hash table from word to count."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (w (tokenize text) table)
      (incf (gethash w table 0)))))

(defun top-words (table n)
  "The N most frequent (word . count) pairs, ties broken alphabetically."
  (let ((pairs '()))
    (maphash (lambda (w c) (push (cons w c) pairs)) table)
    (setf pairs (sort pairs (lambda (a b)
                              (or (> (cdr a) (cdr b))
                                  (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
    (subseq pairs 0 (min n (length pairs)))))

(defun read-file (path)
  (with-open-file (in path)
    (with-output-to-string (out)
      (loop for line = (read-line in nil)
            while line do (write-line line out)))))

(defun report (text &optional (n 5))
  (let ((table (word-frequencies text)))
    (format t "~D distinct words, ~D total~%"
            (hash-table-count table)
            (loop for c being the hash-values of table sum c))
    (format t "~{~{~12A ~3D ~A~}~%~}"
            (mapcar (lambda (p) (list (car p) (cdr p) (make-string (cdr p) :initial-element #\*)))
                    (top-words table n)))))

(defparameter *sample*
  "It was the best of times, it was the worst of times, it was the age of wisdom,
it was the age of foolishness, it was the epoch of belief, it was the epoch of incredulity.")

(report *sample* 6)
(print (tokenize "Don't panic -- it's déjà vu, λ!"))
(with-open-file (o "/tmp/ngwork/ch123/b/sample.txt" :direction :output :if-exists :supersede)
  (write-string *sample* o))
(terpri)
(report (read-file "/tmp/ngwork/ch123/b/sample.txt") 3)
```

Run it:

```text
13 distinct words, 36 total
it             6 ******
of             6 ******
the            6 ******
was            6 ******
age            2 **
epoch          2 **

("don't" "panic" "it's" "déjà" "vu" "λ")
13 distinct words, 36 total
it             6 ******
of             6 ******
the            6 ******
```

Walk through the pieces, because each one illustrates something from this chapter.

* **The package.** `defpackage` names the exports (`word-frequencies`, `top-words`, `report`); everything else (`tokenize`, `read-file`, `word-char-p`) is private. The names `tokenize`, `read-file`, `word-char-p` and `top-words` are not defined in the library (I checked with `fboundp`), but if a later release added one with the same name, the package would protect you only partly: a `defun` of `tokenize` in a package that *uses* `COMMON-LISP` would find and redefine the library's symbol if one existed, so the safe habit is still to check, or to `:shadow` the names you define.
* **`tokenize`** scans the string by index and pushes each word as it ends. `char`, `subseq`, `alpha-char-p` and `string-downcase` all work on characters, so `"déjà"` and `"λ"` are words (`(tokenize "Don't panic -- it's déjà vu, λ!")` returns `("don't" "panic" "it's" "déjà" "vu" "λ")`). The final `(when start ...)` handles a word that ends the text, a classic off-by-one.
* **`word-frequencies`** is the heart: `(incf (gethash w table 0))`. The `equal` test is needed because the keys are strings. `dolist` returns `table` as its result form.
* **`top-words`** collects `(word . count)` pairs with `maphash`, then sorts with a predicate that orders by count descending and, for ties, by word. Without the tie-break the order of equal counts would depend on the hash table's iteration order, and the output would be unstable.
* **`report`** formats a histogram with `~{~{...~}~%~}`: an outer list of rows, each row a list of three arguments. The loop `(loop for c being the hash-values of table sum c)` totals the counts.
* **`read-file`** collects a file into a string with `with-output-to-string` over a `read-line` loop. For a very large file you would process line by line instead, passing each line to a counting function.

Try it on a real file: `(wordfreq:report (wordfreq::read-file "/path/to/book.txt") 20)`. A modest improvement is a stop-word list; another is to make the tokenizer pluggable (a function argument) so the same counter can count characters, bigrams or DNA k-mers, a use you will see in the bioinformatics chapters.

## Program 2: a prime sieve

The Sieve of Eratosthenes with a bit vector. A bit vector holds one bit per number, and `loop` with `collect ... into` and `and do` builds the list of primes while it marks composites:

```lisp
;;; Sieve of Eratosthenes with a bit vector
(defun sieve (n)
  "Return a list of the primes up to and including N."
  (let ((composite (make-array (1+ n) :element-type 'bit :initial-element 0)))
    (loop for i from 2 to n
          when (zerop (bit composite i))
            collect i into primes
            and do (loop for j from (* i i) to n by i
                         do (setf (bit composite j) 1))
          finally (return primes))))

(print (sieve 50))
(print (length (sieve 100000)))
(print (car (last (sieve 100000))))

(defun count-primes-below (n)
  (let ((flags (make-array n :element-type '(unsigned-byte 8) :initial-element 1))
        (count 0))
    (loop for i from 2 below n
          do (when (= 1 (aref flags i))
               (incf count)
               (loop for j from (* i i) below n by i do (setf (aref flags j) 0))))
    count))
(print (count-primes-below 1000000))

;; prime factorisation using the sieve + bignums
(defun factorize (n)
  (let ((factors '()))
    (loop for p in (sieve (isqrt n))
          while (> n 1)
          do (loop while (zerop (mod n p))
                   do (push p factors) (setf n (floor n p))))
    (when (> n 1) (push n factors))
    (nreverse factors)))
(print (factorize 360))
(print (factorize 600851475143))
(print (factorize (* 1000003 1000033)))
```

```text
(2 3 5 7 11 13 17 19 23 29 31 37 41 43 47)
9592
99991
78498
(2 2 2 3 3 5)
(71 839 1471 6857)
(1000003 1000033)
```

* The first function uses `(make-array (1+ n) :element-type 'bit :initial-element 0)` and the `bit` accessor, which is `setf`-able. `(loop ... when (zerop (bit composite i)) collect i into primes and do (...) finally (return primes))` shows `and` joining two clauses under one `when`.
* The second, `count-primes-below`, uses an `(unsigned-byte 8)` array of flags and counts instead of collecting, which is what you want when you only need the number: there are 78,498 primes below one million. It is checked: storing 256 into an element would signal a `type-error`.
* `factorize` uses the sieve and bignum-aware arithmetic: `(factorize 600851475143)` returns `(71 839 1471 6857)`, and `(factorize (* 1000003 1000033))` finds the two six-digit primes. It tries primes up to `(isqrt n)`, which is exact for any integer size.

Now the point about speed. Time the function from a file loaded by `--load`, and then again after compiling it:

```lisp
(defmacro timed (form)
  `(let ((t0 (get-internal-real-time)) (v ,form))
     (format t "~S: ~,2F s~%" v
             (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1.0))))

(timed (count-primes-below 2000000))
(compile 'count-primes-below)
(timed (count-primes-below 2000000))
(timed (count-primes-below 2000000))
(compiled-function-p #'count-primes-below)
```

```text
148933: 1.31 s
148933: 0.11 s
148933: 0.10 s
T
```

(Times are from the machine this book was written on, an aarch64 machine with the native-code compiler on; yours will differ, but the ratio will be similar.) The first call ran in the evaluator because the file was loaded from the command line; after `compile`, the same definition runs in compiled code, more than ten times faster. At the Listener, or with `(load "file.lisp")`, you get compiled code without asking. Keep this in mind whenever a measurement of an example in this book looks slow.

## Program 3: a small interpreter

The third program is a Scheme-like interpreter in about 100 lines: numbers, booleans, `quote`, `if`, `define`, `set!`, `lambda`, `begin`, `let`, closures, and a handful of primitives. It uses structures, hash tables, `case`, `etypecase`, `loop`, the reader and `handler-case`. It runs as a file; the last block evaluates sample programs written in the language it implements.

```lisp
;;; A small Scheme-like interpreter
(defpackage :mini
  (:use :common-lisp)
  (:export #:run #:eval-in-global))
(in-package :mini)

;; Environments are structures with a hash table and a parent.
(defstruct (env (:constructor make-env (&optional parent)))
  (vars (make-hash-table :test 'eq))
  parent)

(defun lookup (sym env)
  (loop for e = env then (env-parent e)
        while e
        do (multiple-value-bind (v found) (gethash sym (env-vars e))
             (when found (return-from lookup v))))
  (error "Unbound variable: ~A" sym))

(defun define-var (sym val env) (setf (gethash sym (env-vars env)) val))

(defun set-var (sym val env)
  (loop for e = env then (env-parent e)
        while e
        do (when (nth-value 1 (gethash sym (env-vars e)))
             (return-from set-var (setf (gethash sym (env-vars e)) val))))
  (error "Cannot set! unbound variable: ~A" sym))

;; Closures carry their parameter list, body and defining environment.
(defstruct closure params body env)

(defun truthy (x) (not (eq x :false)))
(defun scheme-bool (x) (if x :true :false))

(defun make-global ()
  (let ((g (make-env)))
    (flet ((prim (name fn) (define-var name fn g)))
      (prim '+ #'+) (prim '- #'-) (prim '* #'*) (prim '/ #'/)
      (prim '< (lambda (a b) (scheme-bool (< a b))))
      (prim '> (lambda (a b) (scheme-bool (> a b))))
      (prim '= (lambda (a b) (scheme-bool (= a b))))
      (prim 'cons #'cons) (prim 'car #'car) (prim 'cdr #'cdr)
      (prim 'list #'list)
      (prim 'null? (lambda (x) (scheme-bool (null x))))
      (prim 'display (lambda (x) (format t "~A" x) x)))
    g))

(defun evaluate (x env)
  (cond ((symbolp x)
         (cond ((eq x 'nil) nil)
               (t (lookup x env))))
        ((atom x) x)
        (t (case (car x)
             (quote (cadr x))
             (if (if (truthy (evaluate (cadr x) env))
                     (evaluate (caddr x) env)
                     (when (cdddr x) (evaluate (cadddr x) env))))
             (define
              (if (consp (cadr x))              ; (define (f a b) body...)
                  (define-var (car (cadr x))
                    (make-closure :params (cdr (cadr x)) :body (cddr x) :env env) env)
                  (define-var (cadr x) (evaluate (caddr x) env) env)))
             (set! (set-var (cadr x) (evaluate (caddr x) env) env))
             (lambda (make-closure :params (cadr x) :body (cddr x) :env env))
             (begin (eval-body (cdr x) env))
             (let (let ((names (mapcar #'car (cadr x)))
                        (vals (mapcar (lambda (b) (evaluate (cadr b) env)) (cadr x))))
                    (eval-body (cddr x) (extend env names vals))))
             (t (apply-proc (evaluate (car x) env)
                            (mapcar (lambda (a) (evaluate a env)) (cdr x))))))))

(defun eval-body (forms env)
  (let ((result nil))
    (dolist (f forms result) (setf result (evaluate f env)))))

(defun extend (env names vals)
  (let ((e (make-env env)))
    (loop for n in names for v in vals do (define-var n v e))
    e))

(defun apply-proc (f args)
  (etypecase f
    (function (apply f args))
    (closure (eval-body (closure-body f)
                        (extend (closure-env f) (closure-params f) args)))))

(defvar *global* (make-global))

(defun eval-in-global (x) (evaluate x *global*))

(defun run (source)
  "Evaluate every form in the string SOURCE; return the last value."
  (let ((result nil) (pos 0) (*package* (find-package :mini)))
    (loop
      (multiple-value-bind (form next) (read-from-string source nil :eof :start pos)
        (when (eq form :eof) (return result))
        (setf result (eval-in-global form) pos next)))))

(in-package :cl-user)
(print (mini:run "(+ 1 (* 2 3))"))
(print (mini:run "
  (define (fact n) (if (< n 2) 1 (* n (fact (- n 1)))))
  (fact 20)"))
(print (mini:run "(fact 40)"))
(print (mini:run "
  (define (make-counter)
    (let ((n 0))
      (lambda () (set! n (+ n 1)) n)))
  (define c (make-counter))
  (c) (c) (c)"))
(print (mini:run "
  (define (map f l) (if (null? l) '() (cons (f (car l)) (map f (cdr l)))))
  (map (lambda (x) (* x x)) '(1 2 3 4 5))"))
(print (mini:run "(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 15)"))
(print (handler-case (mini:run "(undefined-thing 1)") (error (e) (format nil "~A" e))))
```

```text
7
2432902008176640000
815915283247897734345611269596115894272000000000
3
(1 4 9 16 25)
610
"Unbound variable: UNDEFINED-THING"
```

A few things to notice.

**Environments** are structures with a hash table and a parent pointer; `lookup` walks the chain. Closures are structures that capture the environment they were created in, which is what makes `make-counter` work: `(c) (c) (c)` returned `3` because each call incremented the `n` in the closure's captured frame.

**`evaluate`** is the classic eval: atoms evaluate to themselves or are looked up, and a list dispatches on its head symbol with `case`. `case` compares with `eql`, so the heads must be the *same symbols* as in the code, which brings us to the bug that this program originally had. The first version of `run` did not bind `*package*`, and failed like this:

```text
7
Error while loading interp.lisp: Unbound variable: DEFINE
```

The first form, `(+ 1 (* 2 3))`, worked, so the reader and the evaluator were fine. The second, `(define ...)`, did not. The reason is that `read-from-string` reads symbols in the *current package at run time*. In the file the `in-package :cl-user` form had set it back to `CL-USER` before the calls, so the reader produced `CL-USER::DEFINE`, while the `case` in `evaluate` was compiled in package `MINI` and compares against `MINI::DEFINE`. Different symbols, no match, and the `define` form fell through to "apply the value of the variable `define`". The `+` worked only because `+` is the same symbol, `COMMON-LISP:+`, in both packages.

The fix is one binding in `run`: `(*package* (find-package :mini))`. It is the right fix for any program that reads code or data of its own and then compares symbols. It is also a reminder of a general rule: *symbols are interned by the reader*, and a symbol's identity depends on the package that was current when it was read.

**Errors from the language surface as Lisp errors.** `(mini:run "(undefined-thing 1)")` signalled `Unbound variable: UNDEFINED-THING` from our own `lookup`, and the last line of the driver caught it with `handler-case` and printed the message. Making this a proper `condition` class is a good exercise for chapter 3.

**Extensions and limits.** `etypecase` in `apply-proc` distinguishes Lisp functions from closures. Adding a primitive is one line in `make-global`. Our interpreter recurses on the Lisp stack, so a Scheme program that recurses deeply uses a deep Lisp stack. A non-tail-recursive program is fine to a surprising depth: with `(define (sum n) (if (= n 0) 0 (+ n (sum (- n 1)))))`, `(sum 100000)` returned `5000050000`. At `(sum 1000000)` the stack ran out, and the failure was a *condition*, not a crash:

```text
(:ERROR SIMPLE-ERROR "Control stack exhausted (VM)")
```

which `handler-case` caught, and the interpreter went on to evaluate `(+ 1 2)` normally afterwards. Memory and stack exhaustion are recoverable errors in NeoGenera; the manuals describe this as a design goal. The depth you reach depends on how many Lisp frames each interpreted call uses: the tail-recursive `(define (count n) (if (= n 0) 0 (count (- n 1))))` completed `(count 1000000)` in the same interpreter, while the `sum` above did not. Do not rely on a particular limit; rely on being able to catch the error.

## Reading the system's own source

The best Lisp tutorial available to you is the system itself. Everything in `lisp/core/` is written in the dialect you are learning, and `:edit mapcar` takes you to the definition of a function you just used. A few good first files to read are:

| File | What you will find |
|---|---|
| `lisp/core/00-base.lisp` | the list functions, including `mapcar` |
| `lisp/core/60-listener.lisp` | the line-mode Listener, in about 130 lines |
| `lisp/core/67-genera-idioms.lisp` | `defresource`, `letf`, `defselect`, `catch-error` |
| `lisp/compiler/` | the bytecode compiler, which compiles itself |

You can also look up where anything is defined: `(definition-locations 'mapcar)` returns `((:FUNCTION "lisp/core/00-base.lisp" 5713))`.

## Exercises

1. **Exact arithmetic.** Compute the sum `1/1! + 1/2! + ... + 1/n!` exactly for `n = 20` and report it as a ratio and as a float. How many digits does the denominator have? Then write `(defun rational-pi (terms) ...)` using the Leibniz series `4 * (1 - 1/3 + 1/5 - ...)` and show that the exact ratio after 100 terms converts to a float close to `pi`. (Beware the float-conversion gotcha in this chapter if you go to thousands of terms.)
2. **Strings and sequences.** Write `(split-string string char)` returning a list of substrings, and `(join-strings list separator)` the opposite, using only `position`, `subseq` and `format`. Check that `(join-strings (split-string s #\,) ",")` returns `s` for several inputs, including ones with empty fields and a trailing separator.
3. **Hash tables and sorting.** Extend the word counter to count *bigrams* (pairs of adjacent words). Print the ten most frequent bigrams of a text of your choice. Which `:test` does the hash table need, and why would `eql` not work?
4. **Arrays.** Represent a 5 by 5 grid as a 2-D array of the characters `.` and `#`. Write `(neighbours grid i j)` counting live neighbours, and `(step-life grid)` returning the next generation of Conway's Life. Print a glider for four generations, using `format` with `~{~}` over each row (`(loop for j below 5 collect (aref grid i j))`). The Program Development Tutorial (`:doc program-development-tutorial`) builds the same game in a window.
5. **Packages and the reader.** Put the interpreter in a file of its own, with a `defpackage` that exports `run`. Add a `while` special form and a `string` literal type. Then, without `*package*` bound inside `run`, reproduce the `Unbound variable: DEFINE` error on purpose and fix it two different ways: by binding `*package*`, and by using `intern` with an explicit package to build the symbols you compare against.

## Where to go next

Chapter 3 continues with the object system, the condition system, macros, package locks and processes, which together make Common Lisp a language for building large, robust programs. For the details of everything in this chapter, `:doc language-reference` is the manual's short version, `docs/COMPATIBILITY.md` is the long list of deviations, and `(describe 'name)`, `:doc name` and `:search-doc words` answer questions about individual functions. The numeric chapters later in the book return to the number tower for linear algebra and statistics, and the data chapters use hash tables and arrays heavily.
