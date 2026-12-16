
## Part 4: Macros and the compiler

A macro is a function that runs at compile time. It receives *unevaluated source code* as list structure and returns new source code, which the compiler then compiles in its place. Lisp can do this cleanly because code is data: the same lists you manipulate everywhere else.

### The first macro

```lisp
(defmacro my-when (test &body body)
  `(if ,test (progn ,@body) nil))

(macroexpand-1 '(my-when (> x 1) (print x) (* x 2)))
; => (IF (> X 1) (PROGN (PRINT X) (* X 2)) NIL)
```

`defmacro` looks like `defun`, but the parameters bind to *forms*, not values, and the body builds a form. The backquote `` ` `` makes a template, a comma `,` inserts a value, and `,@` splices a list into the list around it. `macroexpand-1` expands one step and shows the result, which is the first tool you reach for when a macro does not do what you meant. (In the editor, put point after the form and press `C-c RET`: it macroexpands once, and `C-c M-RET` expands until the head is not a macro.)

Backquote details, evaluated with `x` = 5 and `l` = `(1 2 3)`:

| Template | Value |
|---|---|
| `` `(a ,x) `` | `(A 5)` |
| `` `(a ,@l) `` | `(A 1 2 3)` |
| `` `(a . ,x) `` | `(A . 5)` |
| `` `(a ,@l b) `` | `(A 1 2 3 B)` |
| `` `(,x . ,l) `` | `(5 1 2 3)` |
| `` `#(1 ,x) `` | `#(1 5)` |

A new control construct is the standard first macro. This is a `while` loop, built from `loop`:

```lisp
(defmacro while (test &body body)
  `(loop (unless ,test (return)) ,@body))

(defun count-down (n)
  (let ((acc nil))
    (while (> n 0) (push n acc) (decf n))
    (nreverse acc)))

(count-down 5)                              ; => (5 4 3 2 1)
(macroexpand-1 '(while (< i 3) (incf i)))   ; => (LOOP (UNLESS (< I 3) (RETURN)) (INCF I))
```

Existing macros expand the same way. `(macroexpand '(when a b))` is `(IF A (PROGN B) NIL)`, and `(macroexpand-1 '(push x l))` is `(LET* ((#:G2434 X)) (SETQ L (CONS #:G2434 L)))`, where the `#:G2434` is an uninterned *gensym*, as explained next.

### The two classic bugs: capture and double evaluation

Macros have two characteristic failure modes, and both come from the same fact: the expansion is pasted into the caller's code.

**Variable capture.** A macro that introduces a variable can clash with the caller's variables. Here is a naive `swap`:

```lisp
(defmacro bad-swap (a b)
  `(let ((tmp ,a)) (setf ,a ,b ,b tmp)))

(let ((tmp 1) (other 2))
  (bad-swap tmp other)
  (list tmp other))                         ; => (1 2)     nothing was swapped
```

The expansion is `(let ((tmp tmp)) (setf tmp other other tmp))`: the caller's `tmp` is hidden by the macro's own, and the swap affected the inner one. The cure is `gensym`, which makes a fresh uninterned symbol that cannot clash:

```lisp
(defmacro swap (a b)
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp ,a)) (setf ,a ,b ,b ,tmp))))

(let ((tmp 1) (other 2))
  (swap tmp other)
  (list tmp other))                         ; => (2 1)

(macroexpand-1 '(swap x y))
; => (LET ((#:TMP2385 X)) (SETF X Y Y #:TMP2385))
```

**Double evaluation.** A macro that inserts an argument form twice evaluates it twice:

```lisp
(defmacro bad-square (x) `(* ,x ,x))
(let ((n 0)) (list (bad-square (incf n)) n))     ; => (2 2)     (incf n) ran twice: 1 * 2

(defmacro square-once (x)
  (let ((v (gensym)))
    `(let ((,v ,x)) (* ,v ,v))))
(let ((n 0)) (list (square-once (incf n)) n))    ; => (1 1)
```

The rule of thumb: bind each argument form to a gensym once, then use the gensym. The `expect` macro in the capstone does exactly that.

> **Gotcha** `gensym`'d symbols print as `#:G2434` and the numbers are different in every session, so never write them into a test's expected output. Compare the *shape* of an expansion, not the exact text.

### Macros that define things

Macros earn their keep when they remove repetition at the *definition* level, which no function can do because a function cannot define a function:

```lisp
(defmacro defconverter (name factor)
  `(defun ,name (x) (* x ,factor)))
(defconverter miles->km 1.609344)
(miles->km 10)                                ; => 16.09344

(defmacro define-getters (class &rest slots)
  `(progn
     ,@(loop for s in slots
             collect `(defun ,(intern (format nil "~A-~A" class s)) (obj)
                        (getf obj ,(intern (symbol-name s) :keyword))))))

(define-getters cfg host port)
(list (cfg-host '(:host "h" :port 80)) (cfg-port '(:host "h" :port 80)))   ; => ("h" 80)
(macroexpand-1 '(define-getters cfg host))
; => (PROGN (DEFUN CFG-HOST (OBJ) (GETF OBJ :HOST)))
```

The second one computes names with `intern` at expansion time. `(defmacro ...)` body runs as ordinary Lisp, with `loop`, `format` and `intern` available, which makes macros a small compiler of their own.

### `with-` macros and anaphora

A very common pattern wraps a body with setup and cleanup. A timing macro:

```lisp
(defmacro with-timing ((&optional (label "elapsed")) &body body)
  (let ((start (gensym "START")) (vals (gensym "VALS")))
    `(let* ((,start (get-internal-real-time))
            (,vals (multiple-value-list (progn ,@body))))
       (format t "~&~A: ~D ticks~%" ,label (- (get-internal-real-time) ,start))
       (values-list ,vals))))

(with-timing ("sum") (loop for i below 1000 sum i))
; prints   sum: 12 ticks
; returns  499500
```

(A tick is a microsecond here: `internal-time-units-per-second` is 1,000,000. The 12 is just what this run measured.) The macro uses `multiple-value-list` and `values-list` so that the body's multiple values pass through. The standard `with-open-file`, `with-output-to-string`, `with-slots`, `with-lock-held` and `using-resource` all have this shape, usually with an `unwind-protect` inside.

An *anaphoric* macro deliberately captures a name, `it`, for the caller's convenience:

```lisp
(defmacro aif (test then &optional else)
  `(let ((it ,test)) (if it ,then ,else)))
(aif (assoc 'b '((a . 1) (b . 2))) (cdr it) :none)      ; => 2
```

Use sparingly; it is a conscious decision to break hygiene, and the name should be documented.

### Local macros and symbol macros

`macrolet` defines macros for a region of code, and `symbol-macrolet` makes a *symbol* expand into a form, so a variable name can stand for a place:

```lisp
(macrolet ((twice (x) `(progn ,x ,x)))
  (let ((n 0)) (twice (incf n)) n))                      ; => 2

(symbol-macrolet ((first-elt (car lst)))
  (let ((lst (list 1 2 3)))
    (setf first-elt 99)
    lst))                                                ; => (99 2 3)
```

`with-slots` and `with-accessors` are built on `symbol-macrolet`.

> **Gotcha** NeoGenera's evaluator (the one `--load` uses for command-line files) *memoises macro expansion in place*: after a macro call has been evaluated once, the source list itself holds its expansion. Two consequences. First, a macro with side effects at expansion time runs once per source form, not once per evaluation. Second, a form you both quote and evaluate can print differently afterwards. A macro like `(defmacro show-after (form) `(let ((v ,form)) (format t "~S => ~S~%" ',form v)))` shows the original text when the file is `load`ed compiled (`(LOOP FOR I BELOW 2 COLLECT I) => (0 1)`), but under `--load` it printed the *expanded* `(PROGN (BLOCK NIL (LET ((I 0)) ...` for the same form. Compiled code never does that.

### The compiler

Every form is compiled to bytecode before it runs, except in the bootstrap evaluator used for command-line `--load` files (which is why `with-slots` does not work there). The compiler is written in NeoGenera Lisp and compiles itself to a byte-identical fixed point. It has three passes: *analysis* (macroexpansion, scope, closures and the choice of boxed variables), *specialisation* (type inference and typed instructions) and *code generation*. On aarch64 and x86-64 hot bytecode is further turned into native code by a JIT, which is why the banner says `[JIT on]`.

`disassemble` shows what the compiler produced:

```lisp
(defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1)))))
(disassemble 'fact)
```

```text
; code FACT  nreq=1 nopt=0 rest=NIL
   0  lref 0
   2  const 0    ; 1
   4  le
   5  jnil 10
   7  const 0    ; 1
   9  ret
  10  lref 0
  12  gfun 1    ; FACT
  14  lref 0
  16  const 0    ; 1
  18  sub
  19  call 1
  21  mul
  22  ret
  23  ret
```

It is a stack machine. `lref 0` pushes the first parameter, `const 0` the constant `1`, `le` compares, `jnil` jumps if false; `gfun` pushes the function named `FACT` and `call 1` calls it with one argument. Because `call` goes through the symbol, redefining `fact` takes effect everywhere at once, including inside already-compiled callers. (`docs/manual/bytecode-manual.md` documents every instruction, and `defasm` lets you write them by hand.)

**Declarations help the compiler.** With type information the compiler emits specialised instructions. Compare an untyped and a typed version of a summing loop:

```lisp
(defun sum-to (n)
  (let ((s 0)) (dotimes (i n s) (incf s i))))
(defun sum-to-typed (n)
  (declare (fixnum n) (optimize (safety 0)))
  (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (incf s i))))
(disassemble 'sum-to-typed)
```

```text
; code SUM-TO-TYPED  nreq=1 nopt=0 rest=NIL
   0  const 0    ; 0
   2  lref 0
   4  const 0    ; 0
   6  lref 3
   8  lref 2
  10  gefx
  11  jnil 17
  13  lref 1
  15  ret
  16  pop
  17  lref 3
  19  lref 1
  21  lref 4
  23  addfx
  24  lset 1
  26  pop
  27  lref 3
  29  incfx
  30  lset 3
  32  jmp 6
  34  const 1
  36  ret
  37  ret
  38  ret
```

In the typed version the comparison is `gefx` and the additions are `addfx` and `incfx`, instructions for fixnums that skip the generic dispatch and bignum fallbacks. The untyped function is the same listing with the generic `ge` and `add`. Measured on the machine where this book was written, summing to ten million took:

| | time |
|---|---|
| `sum-to` in the evaluator (`--load`) | 2.06 s |
| `sum-to` compiled | 0.011 s |
| `sum-to-typed` compiled | 0.009 s |

Two lessons. The difference between evaluated and compiled code is about two hundred times, so compile anything that matters (at the Listener or through `load`, you already did). And the declarations matter far less than the compilation: the JIT already does well on untyped code, so add declarations when a profile says so, not by reflex. The policy qualities are `(optimize (safety n))`: at safety 1 to 3 declared types are *checked* (`(defun safe-typed (n) (declare (fixnum n)) (1+ n))` called with `"x"` signals `The value "x" is not of type FIXNUM`), and at safety 0 they are trusted.

> **Gotcha** At `(safety 0)` a false declaration is undefined behaviour, as in other Lisps. Passing a float to `sum-to-typed` above ended my test run silently, with no output and no error message. Reserve `safety 0` for inner loops whose callers you control.

`compile` turns a lambda expression or an existing function into compiled code (`(funcall (compile nil '(lambda (x) (* x 2))) 21)` is 42, and `(compile 'name)` recompiles a definition), and `compile-file` writes a binary `.nfasl`, which `load` reads back faster than it compiles. The fasl format is specific to this version of the system, and a file from another version is refused with a message that says to recompile it. `*policy*` and `declaim` are scoped to a file.

### How this fits the environment

The editor evaluates a definition into the running image (`C-M-x`), the Listener keeps its source so the stepper can step into it, `:who-calls` answers from compiled bytecode, and the warnings keep track of undefined functions and wrong argument counts. Macros are expanded when a function is compiled, so after you change a macro you must re-evaluate the functions that use it; the old expansion stays in their compiled code.

## Part 5: A capstone, a miniature test framework

Let us put CLOS, conditions, restarts and macros together in a program of about 80 lines: a test framework like the ones you will meet in every Lisp project. It has a registry of checks, a macro `define-check` to register one, an `expect` macro that compares values and *offers a `continue` restart on failure*, and a runner that classifies each check as pass, fail or error and reports.

```lisp
;;; A miniature test framework: macros + conditions + restarts + CLOS
(defpackage :minitest
  (:use :common-lisp)
  (:export #:define-check #:expect #:expect-error #:run-checks #:*checks*
           #:expectation-failed #:failed-actual #:failed-form #:failed-expected))
(in-package :minitest)

(defvar *checks* '() "Registered checks, in definition order: a list of (name . function).")
(defvar *current-check* nil)

(define-condition expectation-failed (error)
  ((form :initarg :form :reader failed-form)
   (expected :initarg :expected :reader failed-expected)
   (actual :initarg :actual :reader failed-actual))
  (:report (lambda (c s)
             (format s "~S: expected ~S but got ~S"
                     (failed-form c) (failed-expected c) (failed-actual c)))))

(defclass check-result ()
  ((name :initarg :name :reader result-name)
   (status :initarg :status :reader result-status)
   (detail :initarg :detail :initform nil :reader result-detail)))

(defmethod print-object ((r check-result) stream)
  (print-unreadable-object (r stream)
    (format stream "~A ~A" (result-name r) (result-status r))))

(defmacro define-check (name &body body)
  "Define and register a check called NAME."
  `(progn
     (setf *checks*
           (append (remove ',name *checks* :key #'car)
                   (list (cons ',name (lambda () ,@body)))))
     ',name))

(defmacro expect (form expected)
  "Signal EXPECTATION-FAILED unless FORM is EQUAL to EXPECTED.  Evaluates each once."
  (let ((actual (gensym "ACTUAL")) (wanted (gensym "WANTED")))
    `(let ((,actual ,form) (,wanted ,expected))
       (unless (equal ,actual ,wanted)
         (restart-case (error 'expectation-failed :form ',form :expected ,wanted :actual ,actual)
           (continue () :report "Ignore this failure and go on." nil)))
       ,actual)))

(defmacro expect-error (condition-type form)
  `(handler-case (progn ,form
                        (error 'expectation-failed :form ',form
                                                   :expected ',condition-type :actual :no-error))
     (,condition-type () t)))

(defun run-one (name fn)
  (handler-case (progn (funcall fn) (make-instance 'check-result :name name :status :pass))
    (expectation-failed (c)
      (make-instance 'check-result :name name :status :fail :detail (princ-to-string c)))
    (error (c)
      (make-instance 'check-result :name name :status :error :detail (princ-to-string c)))))

(defun run-checks (&optional (checks *checks*))
  (let ((results (loop for (name . fn) in checks collect (run-one name fn))))
    (dolist (r results)
      (format t "~&~8A ~A~@[  -- ~A~]~%" (result-status r) (result-name r) (result-detail r)))
    (format t "~&~D passed, ~D failed, ~D errors~%"
            (count :pass results :key #'result-status)
            (count :fail results :key #'result-status)
            (count :error results :key #'result-status))
    results))

(in-package :cl-user)
(use-package :minitest)

(define-check addition (expect (+ 1 2) 3) (expect (+ 1/2 1/2) 1))
(define-check strings (expect (string-upcase "abc") "ABC") (expect (subseq "hello" 1 3) "el"))
(define-check wrong-answer (expect (* 6 7) 41))
(define-check raises (expect-error division-by-zero (/ 1 0)) (expect-error type-error (+ 1 "a")))
(define-check crash (car 5))
(define-check no-error-expected (expect-error division-by-zero (/ 4 2)))

(print (mapcar #'car *checks*))
(terpri)
(run-checks)
(terpri)
;; policy via handler-bind + the CONTINUE restart: keep going after a failure inside one check
(define-check many-failures (expect 1 2) (expect 3 4) (expect 5 5))
(let ((failures '()))
  (handler-bind ((expectation-failed (lambda (c) (push (failed-actual c) failures) (invoke-restart 'continue))))
    (funcall (cdr (assoc 'many-failures *checks*))))
  (print (nreverse failures)))
```

```text
(ADDITION STRINGS WRONG-ANSWER RAISES CRASH NO-ERROR-EXPECTED)
PASS     ADDITION
PASS     STRINGS
FAIL     WRONG-ANSWER  -- (* 6 7): expected 41 but got 42
PASS     RAISES
ERROR    CRASH  -- The value 5 is not of type LIST
FAIL     NO-ERROR-EXPECTED  -- (/ 4 2): expected DIVISION-BY-ZERO but got :NO-ERROR
3 passed, 2 failed, 1 errors


(1 3)
```

What is in this program:

* **A package with deliberate exports.** The conditions and macros are exported; `run-one` and `*current-check*` are not. The user file calls `(use-package :minitest)` to see the exports. When I first ran this I forgot to export `expectation-failed`, and the code in `CL-USER` failed with `Unknown type specifier: EXPECTATION-FAILED`: the symbol it read was `CL-USER::EXPECTATION-FAILED`, a different symbol from `MINITEST::EXPECTATION-FAILED`. That is the same package lesson as the interpreter in chapter 2, from the other side.
* **`define-check` is a macro** because it must not evaluate its body: it wraps the body in a `lambda` and stores it. The body becomes a function, executed later by the runner. Writing this as a function would force the caller to write the `lambda` by hand.
* **`expect` is a macro** so that it can quote the form it received (`',form`) for the failure message: `(* 6 7): expected 41 but got 42`. It evaluates `form` and `expected` exactly once, into gensyms (`actual` and `wanted`), which avoids both accidental capture and double evaluation. This is the standard macro hygiene discipline, discussed in the previous part.
* **`expect-error`** wraps the form in a `handler-case` on the condition type the caller names, and reports failure if no error occurred (`(/ 4 2)` expected a `division-by-zero` and got none).
* **The runner** uses `handler-case` clauses ordered from the specific (`expectation-failed`) to the general (`error`), so a failed expectation is `:fail` and anything else, such as the `(car 5)` type error, is `:error`. Results are instances of `check-result`, with a `print-object`.
* **Restarts as an extra interface.** `expect` established a `continue` restart. The runner does not use it, but a caller who wants *all* the failures in one check, not just the first, can: the last part of the file runs `many-failures` under a `handler-bind` that records each failure and invokes `continue`, and gets `(1 3)`, the two actual values that failed. The framework did not have to be designed for that.


## Part 6: Packages and package locks

Chapter 2 introduced packages as namespaces. This part is about the *protection* that goes with them: package locks, which follow SBCL's model. A locked package cannot be modified, and its symbols cannot be redefined, by accident. This is the feature that stops you from overwriting a system function while debugging.

A locked package refuses:

* creating a new symbol in it (`intern`, and therefore *reading* an unknown name with that package prefix),
* `import`, `export`, `unexport`, `unintern`, `shadow`, `shadowing-import`, `use-package` and `unuse-package` *by* it, `rename-package`, `delete-package`;
* giving one of its symbols a function, macro, special-variable or constant definition, or removing one (`defun`, `defmacro`, `defgeneric`, `defvar`, `defparameter`, `defconstant`, `(setf symbol-function)`, `fmakunbound`, `makunbound`); `defstruct`, `defclass`, `define-condition` and `deftype` are checked too, when the form is macroexpanded.

Reading a value, calling a function, binding a variable lexically, `setf` of the value, and property lists are never restricted.

```lisp
(defpackage :locked-demo (:use :cl) (:export #:area-of))
(in-package :locked-demo)
(defun area-of (r) (* 3 r r))
(in-package :cl-user)
(print (package-locked-p :locked-demo))
(lock-package :locked-demo)
(print (package-locked-p :locked-demo))
(defmacro try (form) `(print (handler-case (progn ,form :no-error) (error (e) (list (type-of e) (format nil "~A" e))))))
(try (eval '(defun locked-demo::area-of (r) r)))
(try (eval (list 'defun (intern "OTHER-FN" :locked-demo) '() 1)))
(try (intern "BRAND-NEW" :locked-demo))
(try (eval '(setf (symbol-function 'locked-demo::area-of) (lambda (r) r))))
(try (export 'cl-user::foo :locked-demo))
(try (read-from-string "locked-demo::never-seen"))
(print (locked-demo::area-of 2))
(print (setf (get 'locked-demo::area-of 'color) :red))
(try (eval '(let ((locked-demo::area-of 1)) locked-demo::area-of)))
(print (without-package-locks (eval '(defun locked-demo::area-of (r) (* 4 r r))) (locked-demo::area-of 2)))
(print (with-unlocked-packages (:locked-demo) (eval '(defun locked-demo::area-of (r) (+ r 100))) (locked-demo::area-of 1)))
(print (package-locked-p :locked-demo))
(unlock-package :locked-demo)
(try (eval '(defun locked-demo::area-of (r) 3)))
(print (package-locked-p :cl))
```

```text
NIL
T
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot define a function on AREA-OF, a symbol of the locked package LOCKED-DEMO")
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot intern OTHER-FN in the locked package LOCKED-DEMO")
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot intern BRAND-NEW in the locked package LOCKED-DEMO")
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot define a function on AREA-OF, a symbol of the locked package LOCKED-DEMO")
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot export a symbol from the locked package LOCKED-DEMO")
(PACKAGE-LOCK-VIOLATION "Package lock violation: cannot intern NEVER-SEEN in the locked package LOCKED-DEMO")
12
:RED
:NO-ERROR
16
101
T
:NO-ERROR
NIL
```

Go through the lines. The violation is a `package-lock-violation`, a kind of `package-error`, with a message that names the operation and the symbol. A *redefinition* is refused, and so is *creating* a symbol, `OTHER-FN`, `BRAND-NEW`, `NEVER-SEEN`, and exporting one. Reading and calling work (`(locked-demo::area-of 2)` gave 12), so do property lists (`(setf (get ...))` returned `:RED`), and so does a lexical binding of a locked symbol (`:NO-ERROR`).

`without-package-locks` ignores every lock around its body, and `with-unlocked-packages` unlocks just the listed packages and restores their state afterwards, even on a non-local exit. After `unlock-package`, definitions work normally. Both macros are the "I know what I am doing" switches, so use them in code that deliberately patches a system.

Two practical notes:

> **Gotcha** *`COMMON-LISP` is not locked in the shipped image.* The library, the tests and the examples all live in it, so the lock would stop the system from loading itself. `(package-locked-p :cl)` is `NIL`, and a `defun` of `car` in `CL-USER` would go through and break the system. Run `(lock-package :cl)` in your init file if you want the protection (afterwards, anything you define in `COMMON-LISP` needs `without-package-locks`). This is also why we advised in chapter 1 to check names with `fboundp`.

> **Gotcha** That `COMMON-LISP` holds some 19,000 symbols means that a short name is probably taken, and `intern` in your own package will return the inherited symbol rather than a new one when your package uses `COMMON-LISP`. In my first draft of the lock experiment I named the function `f`, and the lock appeared not to work at all. The reason was that `f`, `g`, `h`, `k`, `z` and `x` are all symbols of `COMMON-LISP` (`(symbol-package (find-symbol "F" :cl))` is `COMMON-LISP`), so `(intern "F" my-package)` found `COMMON-LISP::F`, which is in an unlocked package. With a name of your own, `area-of`, the lock behaved as documented.

You can also create a locked package in one step: `(defpackage :my-lib (:use :cl) (:export ...) (:lock t))`. Re-evaluating an *identical* definition of a locked package is fine; changing it is a violation.
