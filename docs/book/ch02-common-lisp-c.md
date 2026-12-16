
## Functions, binding and control

Common Lisp's control structures are the ones you know, with a few Lisp-specific habits. The special forms are implemented by the compiler (`quote function if progn let let* setq flet labels macrolet symbol-macrolet block return-from tagbody go catch unwind-protect multiple-value-call progv`), and everything else (`loop`, `case`, `do`, `dolist`, `destructuring-bind` and so on) is a macro written in Lisp. Tail calls are proper, except inside dynamic (special-variable) bindings, so a recursive function written in tail position runs in constant stack.

### Lambda lists

```lisp
(let ((f (lambda (x &optional (y 10) &key (z 1) &rest r)
           (list x y z r))))
  (funcall f 1 2 :z 3))                    ; => (1 2 3 (:Z 3))
```

`&optional` parameters take defaults, `&key` parameters are named, and `&rest` collects what is left over (here the unused `:z 3`; it contains the keyword arguments too).

### Closures

A function remembers the variables it was created in:

```lisp
(defun adder (n) (lambda (x) (+ x n)))
(funcall (adder 5) 10)                     ; => 15

(let ((counter (let ((n 0))
                 (lambda () (incf n)))))
  (funcall counter)
  (funcall counter))                       ; => 2
```

`flet` and `labels` define local functions; `labels` lets them call each other and themselves:

```lisp
(flet ((sq (x) (* x x)))
  (mapcar #'sq '(1 2 3)))                  ; => (1 4 9)

(labels ((ev (n) (if (= n 0) t   (od (1- n))))
         (od (n) (if (= n 0) nil (ev (1- n)))))
  (ev 10))                                 ; => T
```

### Conditionals

```lisp
(cond ((> 1 2) :a) ((= 1 1) :b))           ; => :B
(case 3 (1 :one) ((2 3) :two-or-three) (t :other))   ; => :TWO-OR-THREE
(typecase 3.5 (integer :int) (float :float) (t :other)) ; => :FLOAT
(and 1 2 3)                                ; => 3
(or nil nil 3)                             ; => 3
(when (> 5 3) :big)                        ; => :BIG
(unless nil :ok)                           ; => :OK
```

`case` compares with `eql` and does not evaluate its keys, so strings never match: use `cond` with `string=`, or `cond` with `member :test`. `ecase` and `etypecase` signal an error when no clause matches (`(ecase 5 (1 :a))` signals `5 fell through an ECASE expression`).

### Non-local exits

`block` and `return-from`, `catch` and `throw`, and `unwind-protect` give exits with cleanups:

```lisp
(block b (return-from b 5) 6)              ; => 5
(catch 'done (throw 'done 42))             ; => 42
(unwind-protect 1 (princ "cleanup "))      ; prints "cleanup " and returns 1
```

The cleanup runs however the protected form exits: normally, by `return-from`, by `throw`, or by an error. Chapter 3 builds the condition system on top of these.

### Declarations and assertions

`check-type` and `assert` check things at run time, and `deftype` names a type:

```lisp
(deftype small-int () '(integer 0 9))
(typep 5 'small-int)                       ; => T
(typep 50 'small-int)                      ; => NIL
(typep 3 '(and integer (satisfies oddp)))  ; => T
(typep 3 '(member 1 2 3))                  ; => T
```

`(assert (= 1 2) () "Bad: ~A" 42)` signals an error whose message starts `Assertion failed: (= 1 2)`. `check-type` takes a place (a variable), not a literal: `(check-type "a" integer)` complains `Bad SETF place`.

`(declare (type fixnum x))` and `the` are acted on by the compiler: at the default safety, declared types are checked and a violation signals a `type-error`; at `(safety 0)` they are trusted. Types outside the compiler's lattice (`string`, `vector`, user `deftype`s, `member`) are accepted and ignored. Other `optimize` qualities (`speed`, `space`) are accepted without effect, and only `notinline` does anything among the inline declarations.

## The `loop` macro

`loop` is Common Lisp's mini-language for iteration. Its keywords are the clauses, and a clause list reads almost like English. NeoGenera implements the standard `loop`, including named loops, destructuring, `into`, `initially`, `finally` and the hash-table and symbol iterators. The categories:

| Kind | Clauses |
|---|---|
| iterate | `for x in LIST`, `for x on LIST`, `for x across VECTOR`, `for i from A to B by C`, `below`, `downto`, `for x = INIT then STEP`, `for k being the hash-keys of H using (hash-value v)`, `repeat N` |
| accumulate | `collect`, `append`, `nconc`, `sum`, `count`, `maximize`, `minimize`, each with an optional `into VAR` |
| test and exit | `while`, `until`, `always`, `never`, `thereis`, `when`, `unless`, `if` ... `else` |
| bracket | `with VAR = INIT`, `initially`, `finally`, `named NAME` and `(return ...)` |

All of these were run:

```lisp
(loop for x in '(1 2 3 4 5 6) when (evenp x) collect x)          ; => (2 4 6)
(loop for i from 0 below 10 by 3 collect i)                      ; => (0 3 6 9)
(loop for i from 10 downto 7 collect i)                          ; => (10 9 8 7)
(loop for x in '(3 1 2) maximize x)                              ; => 3
(loop for x across #(1 2 3) collect (* x x))                     ; => (1 4 9)
(loop for (k . v) in '((a . 1) (b . 2)) collect (list v k))      ; => ((1 A) (2 B))
(loop for x on '(1 2 3) collect x)                               ; => ((1 2 3) (2 3) (3))
(loop for i from 1 to 3 for c across "abc" collect (cons i c))   ; => ((1 . #\a) (2 . #\b) (3 . #\c))
(loop for x = 1 then (* x 2) while (< x 100) collect x)          ; => (1 2 4 8 16 32 64)
(loop for x in '(1 2 3 4) count (evenp x))                       ; => 2
(loop for x in '(2 4 6) always (evenp x))                        ; => T
(loop for x in '(1 nil 3) thereis (null x))                      ; => T
(loop for i below 3 collect (loop for j below i collect j))      ; => (NIL (0) (0 1))
(loop with total = 0
      for x in '(1 2 3)
      do (incf total x)
      finally (return total))                                    ; => 6
(loop for i from 1 to 10
      when (evenp i) sum i into evens
      else sum i into odds
      finally (return (list evens odds)))                        ; => (30 25)
(loop named outer
      for i from 1 to 3
      do (loop for j from 1 to 3
               when (= (* i j) 6) do (return-from outer (list i j))))   ; => (2 3)
```

Two things deserve a comment. First, `(loop for i from 1 to 3 for c across "abc" ...)` steps both iterators together and stops at the shorter. Second, `loop` is a convenience, not an obligation: `dolist`, `dotimes`, `do` and plain recursion are all fine, and often clearer for small jobs:

```lisp
(let (r) (dolist (x '(1 2 3) (nreverse r)) (push (* x x) r)))    ; => (1 4 9)
(do ((i 0 (1+ i)) (acc nil (cons i acc)))
    ((= i 4) (nreverse acc)))                                    ; => (0 1 2 3)
(dotimes (i 3 :done) (princ i))                                  ; prints 012, returns :DONE
```

## `format`

`format` is a language of its own, and a great deal of Lisp output is written in it. The destination is `nil` (return a string), `t` (standard output) or a stream. The directives are introduced by `~`, can have numeric and character parameters, and take the `:` and `@` modifiers.

NeoGenera has the standard directives: `~A ~S ~D ~B ~O ~X ~R ~C ~F ~E ~G ~$ ~% ~& ~| ~~ ~T ~* ~? ~( ~) ~[ ~] ~{ ~} ~< ~> ~^ ~P ~/name/ ~_ ~I ~W`, with all their parameters.

### Printing values

`~A` prints like `princ` (no quoting), `~S` like `prin1`:

```lisp
(format nil "~A and ~S" "x" "x")           ; => "x and \"x\""
(format nil "~A" '(a "b" #\c 1.5))         ; => "(A b c 1.5)"
(format nil "~S" '(a "b" #\c 1.5))         ; => "(A \"b\" #\\c 1.5)"
(format nil "~10A|~10@A|" "ab" "ab")       ; => "ab        |        ab|"
```

A column width pads on the right (or on the left with `@`).

### Integers and other bases

```lisp
(format nil "~5D|~5,'0D|~:D|~@D" 42 42 1234567 5)   ; => "   42|00042|1,234,567|+5"
(format nil "~B ~O ~X ~8,'0B" 10 64 255 5)          ; => "1010 100 FF 00000101"
(format nil "~8,'0X" 48879)                         ; => "0000BEEF"
(format nil "~,,'.,4:D" 123456789)                  ; => "1.2345.6789"
(format nil "~R" 1234)           ; => "one thousand two hundred thirty-four"
(format nil "~:R" 21)            ; => "twenty-first"
(format nil "~@R" 1994)          ; => "MCMXCIV"
```

`~R` spells numbers in English up to the quintillions, with `:` for ordinals and `@` for Roman numerals.

### Floating point

```lisp
(format nil "~F" 3.14159)          ; => "3.14159"
(format nil "~,2F" 3.14159)        ; => "3.14"
(format nil "~8,3F" 3.14159)       ; => "   3.142"
(format nil "~,2F" 2/3)            ; => "0.67"
(format nil "~5,1F" 99.96)         ; => "100.0"
(format nil "~E" 12345.678)        ; => "1.2345678e+4"
(format nil "~,2E" 1234.5)         ; => "1.23e+3"
(format nil "~$" 2.5)              ; => "2.50"
```

Here `~F` and friends round the exact binary value of the double, so a value that is a tie in decimal but not in binary rounds the way the binary value dictates (`~5,1F` of `1.25`, which is exact in binary, gives `1.2`, round-half-even).

### Lists, conditionals, plurals

`~{ ... ~}` iterates over a list argument, `~^` leaves the iteration when there are no more items (so separators do not trail), and `~[ ... ~]` selects by a number, a flag, or a boolean:

```lisp
(format nil "~{~A~^, ~}" '(1 2 3))             ; => "1, 2, 3"
(format nil "~{(~A ~A)~^ ~}" '(a 1 b 2))       ; => "(A 1) (B 2)"
(format nil "~:{(~A ~A)~^ ~}" '((a 1) (b 2)))  ; => "(A 1)(B 2)"
(format nil "~@{~A~^-~}" 1 2 3)                ; => "1-2-3"
(format nil "~[zero~;one~;two~:;many~]" 7)     ; => "many"
(format nil "~:[no~;yes~]" t)                  ; => "yes"
(format nil "~@[x=~A~]" 5)                     ; => "x=5"
(format nil "~@[x=~A~]" nil)                   ; => ""
(format nil "~D file~:P" 3)                    ; => "3 files"
(format nil "~D istor~:@P" 1)                  ; => "1 istory"
```

### Case, columns and justification

```lisp
(format nil "~(~A~) ~:(~A~) ~@(~A~) ~:@(~A~)" "HeLLo wORLD" "HeLLo wORLD" "HeLLo wORLD" "HeLLo wORLD")
                           ; => "hello world Hello World Hello world HELLO WORLD"
(format nil "~20<~A~;~A~>" "left" "right")     ; => "left           right"
(format nil "~30:@<~A~>" "centred")            ; => "           centred            "
(format nil "~~ ~5T|x ~10Ty")                  ; => "~    |x   y"
```

### Tables

Put it together, and `format` writes neat tables. The loop directive takes one *pair* per iteration here, because the body uses two arguments:

```lisp
(format t "~{~12A~8D~%~}" '("apple" 3 "kiwi" 12))
```

```text
apple              3
kiwi              12
```

`~T` tabulates to a column (`(format t "~a~20t~a~%" "name" "value")` puts `value` in column 20) and `~%` and `~&` start lines (`~&` only if not already at the start of one, which is why output helpers begin with `~&`).

### Calling your own function: `~/name/`

`~/name/` calls a function with the stream, the argument, the colon and at-sign flags and any parameters. This is the clean way to teach `format` about your own types:

```lisp
(defun money (stream arg &optional colon at &rest params)
  (declare (ignore colon at params))
  (format stream "$~,2F" arg))

(format nil "Total: ~/money/ due" 12.5)    ; => "Total: $12.50 due"
```

(The function must exist, in the package you read the string in: `~/format-hex/` with no such function is an error.)

### Pretty printing

The pretty printer lays out structures in *logical blocks*, with conditional newlines that break when a line would be too long. It is off by default (`*print-pretty*` is `nil`); turn it on and `pprint` makes code readable:

```lisp
(let ((*print-pretty* t) (*print-right-margin* 40))
  (pprint '(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))))
```

```text
(DEFUN FIB (N)
  (IF (< N 2)
      N
      (+ (FIB (- N 1)) (FIB (- N 2)))))
```

In a `format` string, `~:<...~:>` makes a logical block, `~_` is a conditional newline, `~I` sets the indentation and `~:@<...~:>` fills. With the pretty printer on and a narrow margin, this prints a list as many items per line as fit:

```lisp
(let ((*print-right-margin* 20) (*print-miser-width* nil) (*print-pretty* t))
  (format t "~:<~@{~A~^ ~:_~}~:>~%" '(aaaa bbbb cccc dddd eeee ffff)))
```

```text
(AAAA BBBB CCCC
 DDDD EEEE FFFF)
```

The functions underneath are `pprint-logical-block`, `pprint-pop`, `pprint-exit-if-list-exhausted`, `pprint-newline` (`:linear`, `:fill`, `:miser`, `:mandatory`), `pprint-indent`, `pprint-tab`, `pprint-fill`, `pprint-linear` and `pprint-tabular`; `set-pprint-dispatch` customises how types print.

> **Gotcha** The language reference's logical-block example, `(format nil "~<~@{~A~^ ~:_~}~:>" ...)`, does not break lines when you try it with the default `*print-pretty*` of `nil`; bind `*print-pretty*` to `t` and use the `~:<` form as above. In this build, `*print-pretty*` true makes `prin1`, `princ`, `print` and `write` lay out lists with the pprint algorithm, but not vectors or `print-object` methods.

## Printing variables

The printer is controlled by special variables, and `write` takes the same options as keywords. Binding them with `let` is the way to change the output of a piece of code without affecting the rest.

| Variable | Default | Effect |
|---|---|---|
| `*print-base*` | 10 | radix for integers and ratios (not floats) |
| `*print-radix*` | `nil` | print a radix marker: `#xFF`, `10.` |
| `*print-length*` | `nil` | cut a list or vector after this many elements |
| `*print-level*` | `nil` | print nesting deeper than this as `#` |
| `*print-circle*` | `nil` | label shared and circular structure `#1=`, `#1#` |
| `*print-case*` | `:upcase` | `:upcase`, `:downcase` or `:capitalize` for symbols |
| `*print-escape*` | `t` | slashes and quotes (`princ` binds it to `nil`) |
| `*print-readably*` | `nil` | signal `print-not-readable` for objects that cannot be read back |
| `*print-array*` | `t` | when `nil`, print arrays as `#<...>` |
| `*print-pretty*` | `nil` | use the pretty printer |
| `*print-right-margin*`, `*print-miser-width*` | `nil` | pretty printer layout |
| `*read-base*` | 10 | radix for reading integers |
| `*read-eval*` | `t` | allow `#.` |

```lisp
(let ((*print-base* 16)) (prin1-to-string 255))               ; => "FF"
(let ((*print-base* 2)) (prin1-to-string '(5 6 1/3)))         ; => "(101 110 1/11)"
(let ((*print-base* 16) (*print-radix* t)) (prin1-to-string 255))  ; => "#xFF"
(let ((*print-radix* t)) (prin1-to-string '(10 1/2)))         ; => "(10. #10r1/2)"
(let ((*print-base* 16)) (prin1-to-string 1.5))               ; => "1.5"
(let ((*read-base* 16)) (read-from-string "ff"))              ; => 255
(write-to-string 255 :base 8 :radix t)                        ; => "#o377"
(let ((*print-length* 3)) (prin1-to-string '(1 2 3 4 5)))     ; => "(1 2 3 ...)"
(let ((*print-level* 2)) (prin1-to-string '(1 (2 (3 (4))))))  ; => "(1 (2 #))"
(let ((*print-case* :downcase)) (prin1-to-string '(Foo Bar))) ; => "(foo bar)"
(let ((*print-circle* t) (x (list 1 2)))
  (setf (cdr (cdr x)) x)
  (prin1-to-string x))                                        ; => "#1=(1 2 . #1#)"
(let ((*print-array* nil)) (prin1-to-string #(1 2)))          ; => "#<SIMPLE-VECTOR 2>"
```

`*print-circle*` is the setting to use when a structure might loop: without it, printing a circular list never ends. `*print-lines*` exists but is not acted on; the `#<...>` printed form of objects such as functions and hash tables is not readable, so `*print-readably*` signals for them.

> **Tip** Wrap an expression you want to print in hexadecimal with the `let`, as above, rather than setting the variable globally in your init file: setting `*print-base*` globally makes every number everywhere print in hex, including those in error messages and the debugger.

## The reader

`read` turns text into objects, and it is what `read-from-string`, the Listener and `load` use. The reader recognises integers, ratios, floats, strings, characters (`#\a`, `#\Space`, `#\λ`), symbols (with package prefixes), lists with dotted tails, vectors `#(1 2 3)`, bit vectors `#*101`, arrays `#2A((1 2)(3 4))`, complex numbers `#C(1 2)`, pathnames `#P"/tmp/x"`, quote forms `'x`, backquote, and comments (`;` to the end of the line, `#| ... |#` nested). The feature conditionals `#+` and `#-` test `*features*`, which in this build is `(:NEOGENERA :COMMON-LISP :BYTECODE)`:

```lisp
(read-from-string "#+neogenera 1 #-neogenera 2")   ; => 1
(read-from-string "'(a . b)")                      ; => '(A . B)
(read-from-string "|Hello World|")                 ; => |Hello World|
(read-from-string "Hello")                         ; => HELLO
(read-from-string "foo:bar")                       ; error: no package named FOO
(read-from-string "#.(+ 1 2)")                     ; => 3
```

The reader upcases symbol names (`Hello` is `HELLO`), and vertical bars preserve case. `#.` evaluates at read time, which is a hazard for untrusted input: bind `*read-eval*` to `nil` before reading data you did not write, and `#.` then signals `#. disabled`.

### Extending the reader

The reader consults `*readtable*`. Make a character call your function, add dispatch characters (`#?`), or change how names are cased. Always work on a copy of the readtable so you do not break the system's own reading:

```lisp
(let ((*readtable* (copy-readtable)))
  (set-macro-character #\[
    (lambda (stream char)
      (declare (ignore char))
      (coerce (read-delimited-list #\] stream t) 'vector)))
  (set-macro-character #\] (get-macro-character #\)))
  (read-from-string "[1 2 (+ 1 2)]"))
```

The result is the vector `#(1 2 (+ 1 2))`: the reader produced a vector, and the `(+ 1 2)` inside is an unevaluated list because the reader does not evaluate. Dispatch macro characters work similarly:

```lisp
(let ((*readtable* (copy-readtable)))
  (set-dispatch-macro-character #\# #\?
    (lambda (s c n) (declare (ignore c n)) (list 'quote (read s t nil t))))
  (read-from-string "#?foo"))               ; => 'FOO
```

Only characters below 128 can be macro characters. `(setf (readtable-case rt) :invert)` and `set-syntax-from-char` are available. The editor's `*auto-mode-alist*` and the other tool kits (Prolog, Forth, ZIL, Wolfram) use readers of their own; the Wolfram reader, for example, is what `:wl` runs.

## Packages

A package is a namespace for symbols. You met the gotcha at the start of the chapter: `CL-USER` inherits all of `COMMON-LISP`, which here holds nearly 20,000 symbols. For anything bigger than a script, give your code its own package. NeoGenera implements the standard package API: `defpackage` (with `:nicknames :use :shadow :shadowing-import-from :import-from :export :intern :documentation` and the SBCL-style `:lock`), `in-package`, `make-package`, `use-package`, `export`, `import`, `shadow`, `find-symbol`, `do-symbols`, `do-external-symbols`, `rename-package`, `delete-package` and the rest.

```lisp
(defpackage :geometry
  (:use :common-lisp)
  (:export #:area #:make-circle #:circle-radius))
(in-package :geometry)
(defstruct circle radius)
(defun area (c) (* pi (expt (circle-radius c) 2)))
(defun helper () :private)
(in-package :cl-user)

(geometry:area (geometry:make-circle :radius 2))     ; => 12.566370614359172
(find-symbol "AREA" :geometry)                       ; => AREA, :EXTERNAL
(find-symbol "HELPER" :geometry)                     ; => GEOMETRY::HELPER, :INTERNAL
(geometry::helper)                                   ; => :PRIVATE
```

A single colon reaches an *external* symbol, a double colon reaches any symbol. The reader enforces this: reading `geometry:helper` signals `READ error: HELPER is not an external symbol of package GEOMETRY`, which is also the error you get when you forget to export. `(package-name :geometry)` is `"GEOMETRY"`, `(package-use-list :geometry)` is `(#<PACKAGE COMMON-LISP>)`, and `do-external-symbols` lists the exports:

```lisp
(let (r)
  (do-external-symbols (s :geometry) (push s r))
  (sort (mapcar #'symbol-name r) #'string<))         ; => ("AREA" "CIRCLE-RADIUS" "MAKE-CIRCLE")
```

Shadowing and importing control which names a package sees:

```lisp
(defpackage :app
  (:use :cl)
  (:shadow #:first)
  (:import-from :geometry #:area)
  (:nicknames :a))
(in-package :app)
(defun first (x) (list :my-first x))
(first '(1 2))                    ; => (:MY-FIRST (1 2))
(cl:first '(1 2))                 ; => 1
(area (geometry:make-circle :radius 1))   ; => 3.141592653589793
```

`app::first` is a different symbol from `cl:first`; `(symbol-package 'first)` evaluates to `#<PACKAGE APP>`. `(find-package :a)` finds the package by its nickname.

### Package conflicts and the standard `package-error`

`use-package`, `export` and `import` signal a `package-error` on a name conflict, and shadowing resolves it. The conflict errors in this implementation do not offer restarts such as "unintern the old symbol". Package locks, the SBCL-style protection against redefining system symbols, are the subject of the next chapter.

> **Tip** When a symbol is "unbound" or "undefined" but you are sure you defined it, the cause is nearly always a package mismatch: the reader interned the name in a different package than the one where you defined it. `(symbol-package 'name)` and `(apropos "NAME")` show the culprits. We will see this go wrong, instructively, in the interpreter below.
