# Genera idioms

Old Lisp Machine code leans on a handful of Symbolics forms that Common Lisp does not have. NeoGenera provides them,
following the Symbolics Common Lisp documentation, so that code written for Genera loads and reads naturally.
Everything here is in the `common-lisp` package (`lisp/core/67-genera-idioms.lisp`).

## Resources

A *resource* (an object of type `resource`) is a pool of reusable objects, for programs that would otherwise allocate and drop large objects at
a high rate. [defresource](fn:defresource) defines one; [using-resource](fn:using-resource) takes an object for the
extent of its body and gives it back however the body exits.

```lisp
(defresource two-dimensional-array (rows columns)
  :constructor (make-array (list rows columns)))

(using-resource (a two-dimensional-array 100 100)
  (fill-and-sum a))            ; the array goes back to the pool afterwards

(using-resource ((r1 foo-resource foo-parameters) (r2 bar-resource bar-parameters)) ...)   ; several at once
```

The parameters are a lambda list (`&optional` with defaults is fine). The options are each a form that sees the
parameters as variables, or the name of a function (which receives the resource and then the parameters):

| Option | Meaning |
|---|---|
| `:constructor` | makes an object when no free one matches; required unless there is a `:finder` |
| `:initial-copies` | a number of objects to make when the definition is evaluated (all parameters must then be optional) |
| `:finder` | the resource does not track objects; this finds or makes one itself |
| `:matcher` | decides whether a free `object` fits the parameters (default: the same parameter values, compared with `equal`) |
| `:checker` | decides whether `object` can be allocated, seeing `in-use-p` too (default: it is not in use) |
| `:initializer` | runs on `object` each time it is allocated, new or reused |
| `:deinitializer` | runs on `object` when it is freed; use it to drop references the garbage collector should reclaim |
| `:free-list-size` | accepted and ignored |

`object` and `in-use-p` are the symbols in the package current at the `defresource`. The functions underneath:
[allocate-resource](fn:allocate-resource) returns the object and a handle that makes
[deallocate-resource](fn:deallocate-resource) faster; [deallocate-whole-resource](fn:deallocate-whole-resource) frees everything
(running deinitializers, so use it with care); [clear-resource](fn:clear-resource) forgets every object;
[map-resource](fn:map-resource) calls a function with each object, whether it is in use, the resource and extra arguments;
[describe-resource](fn:describe-resource) prints the pool; [repair-resource](fn:repair-resource) frees objects left marked
busy by an aborted allocation. Freeing an object that is not allocated is an error. Resources work with
[stack groups](topic:processes): the Genera manual's samefringe example pools its coroutines this way.

## Binding places: letf

[letf](fn:letf) is `let` for any place `setf` understands: the places get the new values for the extent of the body, and
the old values come back however the body exits. Binding is parallel; [letf*](fn:letf*) binds one after another.

```lisp
(letf (((ship-position-x qe2) 0)) (do-something-to qe2))
(letf (((car l) :a) ((aref v 1) :b) ((gethash 'k h) :new) (n 6)) ...)   ; places and ordinary variables mix
```

A plain variable is bound as by `let` (a special variable gets a real dynamic binding); anything else is stored
into and restored with `unwind-protect`. The subforms of each place are evaluated once.

## Locatives

A *locative* (type `locative`) points at one storage cell. [locf](fn:locf) turns a place into a locative; the cell is read and written
through [location-contents](fn:location-contents), which is `setf`-able.

```lisp
(let* ((c (list 1 2)) (loc (locf (car c))))
  (setf (location-contents loc) :x)
  c)                           ; => (:x 2)
```

Also: [locativep](fn:locativep), [location-boundp](fn:location-boundp), [location-makunbound](fn:location-makunbound) (value
and function cells only), [car-location](fn:car-location), [cdr-location](fn:cdr-location), [value-cell-location](fn:value-cell-location),
[function-cell-location](fn:function-cell-location) and [aloc](fn:aloc) (an array element). A locative here is a pair of closures, not a
machine pointer, so there is no pointer arithmetic, and it can be used wherever a place is expected with `letf`:
`(letf (((location-contents loc) 99)) ...)`.

## Defining functions

[defsubst](fn:defsubst) is `defun` plus an `inline` declaration. [named-lambda](fn:named-lambda) is `lambda` with a name for humans
(ignored here). [defun-in-flavor](fn:defun-in-flavor) and [defsubst-in-flavor](fn:defsubst-in-flavor) define a function whose body sees
a flavor's instance variables as variables; it works on `self`, so call it from a method or under
`with-self-variables-bound`:

```lisp
(defflavor counter ((n 0) (step 2)) () :inittable-instance-variables)
(defun-in-flavor (bump counter) (by) (setq n (+ n by step)) n)
(defmethod (counter :bump) (by) (bump by))
```

A *select-method* is a function that dispatches on its first argument, a message keyword. [defselect](fn:defselect) defines
one:

```lisp
(defselect shape-ops
  (:area (w h) (* w h))
  ((:perimeter :boundary) (w h) (* 2 (+ w h)))
  (:describe . describe-shape))          ; a function that gets the message too
(shape-ops :area 3 4)                    ; => 12
```

The head can be `(name default-handler no-which-operations)`: an unknown message goes to `default-handler`
(else it is an error), and a true third element leaves out the automatic `:which-operations` method. Select-methods
also answer `:operation-handled-p` and `:send-if-handles`. [selectq](fn:selectq) is `case`; [select](fn:select) is the same but its
tests are evaluated forms.

## Stack allocation

[with-stack-list](fn:with-stack-list), [with-stack-list*](fn:with-stack-list*), [stack-let](fn:stack-let) and [stack-let*](fn:stack-let*)
exist so old code runs; they allocate on the heap, because the garbage collector makes stack allocation unnecessary.

## Conditions

[catch-error](fn:catch-error) evaluates a form and traps every error: it returns the value and `nil`, or (after printing the message
unless the second argument is `nil`) `nil` and `t`.

The *restart* forms put a way back into the debugger's list of restarts. Their first subform is
`(flavors description args...)`: the condition types the restart serves (one, or a list) and a `format` control
string with its arguments, which describes the restart to the user.

| Form | When the restart is invoked |
|---|---|
| [catch-error-restart](fn:catch-error-restart) | the form returns `nil` and `t` |
| [error-restart](fn:error-restart) | the body starts over from the beginning |
| [error-restart-loop](fn:error-restart-loop) | the body starts over; without a restart it repeats forever (leave with `return`) |
| [catch-error-restart-if](fn:catch-error-restart-if) | as `catch-error-restart`, established only if the condition form is true |

A restart whose types include a condition named `abort` is the `abort` restart, so `(abort)` returns to it; the others
are named `error-restart`.

[condition-bind](fn:condition-bind) binds *handlers*, written `((types handler-form)...)`. A handler is a function of the condition
(bound dynamically in `*default-handler-clusters*` for the default kind) that runs where the condition was signalled, with no unwinding: it can return `nil` to decline, throw, or invoke a
restart. [condition-bind-default](fn:condition-bind-default) puts its handlers on a list that is examined only after every bound
handler has declined, so an outer `condition-bind` takes precedence over an inner default. Each has an `-if` variant
([condition-bind-if](fn:condition-bind-if), [condition-bind-default-if](fn:condition-bind-default-if)) with a leading condition form.

[condition-case](fn:condition-case) is the case-like form: `(condition-case (var) form (types body...)... (:no-error body...))`
unwinds to itself and runs the first clause whose types match, with `var` bound to the condition; a `:no-error`
clause receives the values of `form` in the variables of the first list. [condition-call](fn:condition-call) is the same with
predicates (functions of the condition) in place of types. Their `-if` variants are [condition-case-if](fn:condition-case-if) and
[condition-call-if](fn:condition-call-if).

## Named structures

Every structure here is named, so [named-structure-p](fn:named-structure-p) is true of any structure instance and
[named-structure-symbol](fn:named-structure-symbol) returns its type symbol. [named-structure-invoke](fn:named-structure-invoke) sends an
operation to a structure by calling the function definition of its type symbol with the operation and the structure:

```lisp
(defstruct point (x 0))
(defselect point (:describe (p) (list :point (point-x p))))
(named-structure-invoke :describe (make-point :x 4))     ; => (:point 4)
```

## Not provided

`defstruct-define-type` (user-defined structure storage types), `defmacro-in-flavor`, and the stack-group subprimitives are
not implemented. Genera's Zetalisp conversion tools and the zl: package names are not provided either; the names here are
the Symbolics Common Lisp ones, in the `common-lisp` package.
