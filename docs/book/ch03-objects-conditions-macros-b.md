
## Part 3: Conditions and restarts

Most languages give you one mechanism for errors: unwind the stack until someone catches. Common Lisp's condition system gives you three things, and separating them is the point:

1. **Signalling.** Code that detects a problem *signals a condition* (`error`, `warn`, `signal`). It does not decide what happens next.
2. **Handlers.** Code anywhere up the call chain can say "if this kind of condition is signalled, run this function". The handler can decide to unwind (that is `handler-case`), or look at the condition, do something, and *decline*, letting other handlers and finally the debugger see it (that is `handler-bind`).
3. **Restarts.** Code that knows how to recover establishes named ways to continue (`restart-case`). A handler, which knows *policy*, picks one by name, and the stack is unwound only as far as the restart's owner.

The result is that the *low-level* code supplies the mechanism ("I can skip this line, or use another value"), the *high-level* code supplies the policy ("in batch mode skip, in interactive mode ask"), and neither has to know about the other.

### Handlers

`handler-case` is the simple form. Its clauses name condition types, and when a matching condition is signalled the stack unwinds to the `handler-case` and the clause body runs:

```lisp
(handler-case (/ 1 0) (division-by-zero (e) (list :caught (type-of e))))
(handler-case (car 5) (type-error () :type-error))
(handler-case (error "Custom ~A ~D" "message" 42) (error (e) (format nil "~A" e)))
                                              ; => "Custom message 42"
(handler-case (undefined-fn 1) (undefined-function (e) (cell-error-name e)))
                                              ; => "UNDEFINED-FN"
(handler-case 42 (error () :error) (:no-error (v) (list :fine v)))
                                              ; => (:FINE 42)
(ignore-errors (error "x"))                   ; => NIL  (and a second value: the condition)
```

The `:no-error` clause runs when the form returns normally; `ignore-errors` is the "just give me nil" form, returning `nil` and the condition as its two values.

Errors raised by the kernel are typed conditions with the standard names: `type-error`, `division-by-zero`, `undefined-function`, `unbound-variable`, `program-error`, `file-error`, `simple-error`, and so on. Here are the class precedence lists for three of them:

```text
DIVISION-BY-ZERO  ARITHMETIC-ERROR  ERROR  SERIOUS-CONDITION  CONDITION  STANDARD-OBJECT  T
TYPE-ERROR        ERROR  SERIOUS-CONDITION  CONDITION  STANDARD-OBJECT  T
SIMPLE-ERROR      SIMPLE-CONDITION  ERROR  SERIOUS-CONDITION  CONDITION  STANDARD-OBJECT  T
```

`error` is a subtype of `serious-condition`, which is a `condition`; `warning` is a `condition` too but not an `error`.

> **Gotcha** Conditions raised by the *kernel* have internal subclass names: `(type-of e)` of a division error is `CL::%DIVISION-BY-ZERO`, and similar for undefined functions (`%UNDEFINED-FUNCTION`), unbound variables and program errors. They are subclasses of the standard names, so `handler-case` clauses written with the standard names match, and the Listener's debugger shows `[%division-by-zero]`. Always write your handlers with the standard names. Also, the accessors on kernel type errors are not always filled in: for `(car 5)` the `type-error-datum` is `NIL` and `type-error-expected-type` is `T`, so use the message (`(format nil "~A" e)`, which says `The value 5 is not of type LIST`) when you need to report one.

### Your own conditions

`define-condition` defines a class of condition, with slots, readers and a `:report` that gives the message:

```lisp
(define-condition config-error (error)
  ((file :initarg :file :reader config-error-file)
   (line :initarg :line :initform nil :reader config-error-line))
  (:report (lambda (c stream)
             (format stream "Bad configuration in ~A~@[ at line ~D~]"
                     (config-error-file c) (config-error-line c)))))

(handler-case (error 'config-error :file "app.cfg" :line 12)
  (config-error (e) (format nil "~A" e)))   ; => "Bad configuration in app.cfg at line 12"
(handler-case (error 'config-error :file "app.cfg")
  (config-error (e) (format nil "~A" e)))   ; => "Bad configuration in app.cfg"
```

`error` takes either a format string with arguments, which makes a `simple-error`, or a condition type with initargs, or an existing condition object. If you do not handle it, you land in the debugger with your report as the message, and the condition object is available to inspect.

### Warnings, `signal` and `cerror`

`warn` signals a `warning` and, if unhandled, prints `WARNING: ...` and continues. `signal` signals any condition and returns `nil` if nobody handles it, which makes it the right way to say "something interesting happened" without forcing a decision. `cerror` is an error with a built-in "continue" restart:

```lisp
(define-condition deprecated-option (warning)
  ((name :initarg :name :reader option-name))
  (:report (lambda (c s) (format s "Option ~A is deprecated" (option-name c)))))

(warn "plain warning ~D" 1)                  ; prints "WARNING: plain warning 1", continues
(handler-case (warn 'deprecated-option :name "--old")
  (warning (w) (format nil "caught: ~A" w)))        ; => "caught: Option --old is deprecated"

(let ((seen nil))
  (handler-bind ((warning (lambda (w)
                            (push (format nil "~A" w) seen)
                            (muffle-warning w))))
    (warn "w1")
    (warn 'deprecated-option :name "x"))
  (nreverse seen))                           ; => ("w1" "Option x is deprecated")

(signal 'config-error :file "f")              ; => NIL, nobody handled it
(handler-bind ((error (lambda (e) (declare (ignore e)) (continue))))
  (cerror "Continue anyway" "Something odd ~A" 7)
  :continued)                                ; => :CONTINUED
```

`muffle-warning` is a restart that `warn` provides, which a handler invokes to say "I have recorded this, do not print it". This is the pattern behind every "collect all the warnings" tool: `handler-bind` to record, a restart to suppress.

### `handler-bind` does not unwind

`handler-case` unwinds *first*, then runs its clause. `handler-bind` runs your function *at the point of the signal*, with the stack still intact below it, and if the function returns, the condition is passed on to the next handler. Two small experiments show the difference:

```lisp
(let ((log nil))
  (handler-case
      (handler-bind ((error (lambda (e) (push (list :saw (format nil "~A" e)) log))))
        (error "boom"))
    (error () (push :unwound log)))
  (nreverse log))                            ; => ((:SAW "boom") :UNWOUND)

(let ((trace nil))
  (handler-case
      (handler-bind ((error (lambda (e) (declare (ignore e)) (push :outer trace))))
        (handler-bind ((error (lambda (e) (declare (ignore e)) (push :inner trace))))
          (error "x")))
    (error () (push :handler-case trace)))
  (nreverse trace))                          ; => (:INNER :OUTER :HANDLER-CASE)
```

The first shows that the `handler-bind` ran first, before the stack unwound. The second shows the search order: the innermost handler first, each declining by returning, then outward. A handler that wants the signal to *stop* must transfer control: a `return-from`, a `throw`, or invoking a restart. This is also why `unwind-protect` matters: the cleanup runs when control leaves, whether by an error or a restart.

```lisp
(let ((log nil))
  (ignore-errors (unwind-protect (error "x") (push :cleanup log)))
  log)                                       ; => (:CLEANUP)
```

### Restarts: separating mechanism from policy

Now the real power. We write a parser for lines of the form `key=value`. The low-level function `parse-entry` does not know what to do about a malformed line, but it knows *two ways to recover*: skip the line, or use a substitute entry. It offers them as restarts. Callers choose.

```lisp
;;; a log-line parser with restarts: mechanism in the low level, policy in the caller
(define-condition malformed-line (error)
  ((line-number :initarg :line-number :reader line-number)
   (text :initarg :text :reader line-text))
  (:report (lambda (c s) (format s "Line ~D is malformed: ~S" (line-number c) (line-text c)))))

(defun parse-entry (text n)
  "Parse \"key=value\" into (key . integer)."
  (let ((eq-pos (position #\= text)))
    (restart-case
        (progn
          (unless eq-pos (error 'malformed-line :line-number n :text text))
          (let ((v (parse-integer text :start (1+ eq-pos) :junk-allowed t)))
            (unless v (error 'malformed-line :line-number n :text text))
            (cons (subseq text 0 eq-pos) v)))
      (skip-entry () :report "Skip this line." nil)
      (use-value (v) :report "Supply an entry to use instead."
        :interactive (lambda () (list (read)))
        v))))

(defun parse-lines (lines)
  (let ((n 0) (result '()))
    (dolist (line lines (nreverse result))
      (incf n)
      (let ((entry (parse-entry line n)))
        (when entry (push entry result))))))

(defparameter *input* '("a=1" "b=2" "oops" "c=x" "d=4"))

;; policy 1: skip bad lines
(print (handler-bind ((malformed-line (lambda (c) (declare (ignore c)) (invoke-restart 'skip-entry))))
         (parse-lines *input*)))

;; policy 2: substitute a default, and log what happened
(print (let ((log '()))
         (list
          (handler-bind ((malformed-line
                           (lambda (c)
                             (push (line-number c) log)
                             (invoke-restart 'use-value (cons "default" 0)))))
            (parse-lines *input*))
          (nreverse log))))

;; policy 3: give up (handler-case unwinds)
(print (handler-case (parse-lines *input*)
         (malformed-line (c) (format nil "gave up: ~A" c))))

;; inspecting restarts
(print (block nil (handler-bind ((malformed-line (lambda (c) (declare (ignore c))
                                  (return (mapcar #'restart-name (compute-restarts))))))
         (parse-entry "bad" 1))))
(print (block nil (handler-bind ((malformed-line (lambda (c) (declare (ignore c))
                                  (return (mapcar #'princ-to-string (compute-restarts))))))
         (parse-entry "bad" 1))))
(print (find-restart 'skip-entry))
```

```text
(("a" . 1) ("b" . 2) ("d" . 4))
((("a" . 1) ("b" . 2) ("default" . 0) ("default" . 0) ("d" . 4)) (3 4))
"gave up: Line 3 is malformed: \"oops\""
(SKIP-ENTRY USE-VALUE)
("Skip this line." "Supply an entry to use instead.")
NIL
```

Read the pieces in order.

* **`restart-case`** wraps the code that can fail and names the restarts. `skip-entry` takes no arguments and makes `parse-entry` return `nil`; `use-value` takes one and returns it. The `:report` strings are what the debugger shows; the `:interactive` function says how to prompt for the value interactively.
* **Policy 1** is a `handler-bind` whose handler invokes `skip-entry` with `invoke-restart`. The stack is unwound exactly to the `restart-case` inside `parse-entry`, and `parse-lines` carries on with the next line. The result drops `oops` and `c=x`, the two bad lines.
* **Policy 2** is another handler for the same condition that logs the line number and invokes `use-value` with a default entry. The two bad lines are replaced by `("default" . 0)` and the log, returned as a second element, is `(3 4)`.
* **Policy 3** is `handler-case`: no restart, just unwind and report: `gave up: Line 3 is malformed: "oops"`.
* **`compute-restarts`** lists the restarts that are active where it is called, and each restart prints as its report string. Inside the handler they were `SKIP-ENTRY` and `USE-VALUE`. In the window system's debugger, if no handler took the decision, those same two appear in the restart list and you pick one by number or click. `find-restart` looks one up by name and returns `nil` where it is not active.

All three policies used the *same* `parse-entry` and `parse-lines`. That is the payoff: you did not have to add a "skip errors" flag to the parser, thread it through the call chain, or decide in advance what callers would want.

### More restart forms

Quick reference for the rest of the vocabulary:

| Form | Use |
|---|---|
| `(with-simple-restart (name "report ~A" arg) body...)` | establish a restart that returns `nil` and `t` from the form when invoked |
| `(restart-bind ((name function :report-function ...)) body...)` | the low-level form under `restart-case`; the function runs without unwinding |
| `(invoke-restart 'name args...)`, `(invoke-restart-interactively ...)` | take a restart |
| `(find-restart 'name)`, `(compute-restarts)` | look |
| `continue`, `abort`, `muffle-warning`, `use-value`, `store-value`, `retry` | standard restart names; the function `(continue)`, `(abort)`, etc. invoke the restart of that name if there is one |
| `(check-type place type)`, `(assert test (places) "message")` | signal with `store-value` and `continue` restarts |
| `(with-condition-restarts condition restarts body...)` | associate restarts with a condition so that `compute-restarts` given that condition leaves out unrelated ones |

```lisp
(multiple-value-list
  (handler-bind ((error (lambda (e) (declare (ignore e)) (invoke-restart 'retry-it))))
    (with-simple-restart (retry-it "Retry the operation")
      (error "fail"))))                       ; => (NIL T)

(handler-bind ((error (lambda (e) (declare (ignore e)) (invoke-restart 'use-value 99))))
  (restart-case (error "x") (use-value (v) v)))      ; => 99

(handler-bind ((type-error (lambda (e) (declare (ignore e)) (invoke-restart 'store-value 42))))
  (let ((y "oops")) (check-type y integer) y))        ; => 42
```

The last one is `check-type` offering a `store-value` restart: the handler repaired the variable and the code went on. `check-type` takes a *place*, a variable, not an expression, which is why its argument here is `y`; `(check-type "a" integer)` complains `Bad SETF place`.

A retry loop is a restart without any special syntax, just a loop around `handler-case`:

```lisp
(defun flaky-call (state)
  (if (< (incf (car state)) 3) (error "flaky ~D" (car state)) (list :done (car state))))

(let ((state (list 0)))
  (loop
    (handler-case (return (flaky-call state))
      (error (e) (format t "~&attempt failed: ~A~%" e)))))
```

```text
attempt failed: flaky 1
attempt failed: flaky 2
```

and the form returns `(:DONE 3)`.

### Genera's condition forms

Old Lisp Machine code uses a different vocabulary, which NeoGenera also provides, in the `COMMON-LISP` package (`:doc genera-idioms`):

```lisp
(catch-error (/ 1 0) nil)                     ; => NIL, T       (silent; returns nil and t on error)
(catch-error (+ 1 2))                         ; => 3, NIL
(condition-case (e) (/ 1 0)
  (division-by-zero (format nil "div: ~A" e))
  (error :other))                             ; => "div: Division by zero"
(condition-case (v) (+ 1 2) (error :err) (:no-error (list :ok v)))   ; => (:OK 3)
(condition-bind ((error (lambda (c) (declare (ignore c)) (throw 'out :thrown))))
  (catch 'out (error "x")))                   ; => :THROWN
```

`catch-error` evaluates a form and traps every error (printing the message unless its second argument is `nil`); `condition-case` is `handler-case` with a `case`-like layout and a `:no-error` clause; `condition-bind` binds handlers that run in place, like `handler-bind`, and has a `-default` variant whose handlers are examined only after every other has declined. The restart forms `error-restart`, `error-restart-loop`, `catch-error-restart` and `catch-error-restart-if` put a way back into the debugger's list of restarts, and each is documented in the idioms manual.

### Conditions and the debugger

An unhandled `error` enters the debugger, which in NeoGenera presents the condition, the restarts and the backtrace (see chapter 1). Everything the debugger shows comes from the condition system: the restart list is `compute-restarts`, and "return from frame" and "retry frame" are implemented with the mechanisms in this chapter. `*debugger-hook*` replaces the debugger; `(break)` enters it deliberately with a *Return from BREAK* restart. A process that gets an unhandled error does not enter the debugger of the Listener at all; it ends in state `:error` and keeps the condition and a backtrace for you to read (see Part 7).
