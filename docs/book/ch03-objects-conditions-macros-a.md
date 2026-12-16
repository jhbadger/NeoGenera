# Objects, Conditions, Macros and Processes

*In this chapter you will learn the four mechanisms that turn Common Lisp from a good language into a good system for building large programs. CLOS, with generic functions and method combination, organises behaviour; Flavors, the Lisp Machine's older object system, sits beside it and is worth knowing because Genera code uses it; the condition system separates detecting a problem from deciding what to do about it; macros let you extend the language and are fed to a compiler you can inspect. Then we look at packages and package locks, processes and stack groups for concurrency, and the Genera idioms (resources, `letf`, select-methods) that old Lisp Machine code uses. Every section is built around an example that runs.*

A word on how to run the examples. Several of them (`with-slots`, for instance) use macros that the compiler implements, and the fastest results come from compiled code. So the simplest way to run a file from the command line in this chapter is

```sh
bin/neogenera --no-toplevel --eval '(load "file.lisp")'
```

which compiles each form as it loads, instead of `--load file.lisp`, which uses the bootstrap evaluator. At the Listener everything you type is compiled anyway. Where the difference matters I say so.

## Part 1: CLOS

CLOS, the Common Lisp Object System, is built around three ideas. *Classes* describe the structure of objects (slots and inheritance). *Generic functions* are functions whose behaviour is chosen from the classes of *all* their arguments. *Methods* are the individual pieces of behaviour, attached to generic functions, not to classes. This is different from the single-dispatch, "methods live in classes" model of most mainstream languages, and it is the main thing to unlearn if you come from one.

NeoGenera's CLOS has multiple dispatch, `eql` specializers, the standard method combination with `:before`, `:after` and `:around`, `call-next-method` and `next-method-p`, class slots, redefinition that updates live instances, `change-class`, user-defined method combinations (the short and long forms), metaclasses, and a good part of the Metaobject Protocol. Everything that is a value has a class: `(class-of 1)` is `#<CLASS FIXNUM>`. What it does not have is described at the end of the section.

### A worked example: bank accounts

Here is a complete example. We define accounts and savings accounts, an audit trail with `:before` and `:after` methods, and an `:around` method that guards large withdrawals. Run it as a file:

```lisp
(defclass account ()
  ((id      :initarg :id      :reader account-id)
   (owner   :initarg :owner   :accessor account-owner :initform "nobody")
   (balance :initarg :balance :accessor account-balance :initform 0)
   (count   :allocation :class :initform 0 :accessor account-count))
  (:documentation "A bank account."))

(defmethod initialize-instance :after ((a account) &rest initargs)
  (declare (ignore initargs))
  (incf (account-count a)))

(defmethod print-object ((a account) stream)
  (print-unreadable-object (a stream :type t)
    (format stream "#~A ~A ~D" (account-id a) (account-owner a) (account-balance a))))

(defclass savings (account)
  ((rate :initarg :rate :initform 1/100 :accessor savings-rate)))

(defgeneric deposit (account amount))
(defgeneric withdraw (account amount))

(defmethod deposit ((a account) amount)
  (incf (account-balance a) amount))

(defmethod withdraw ((a account) amount)
  (if (> amount (account-balance a))
      (error "Insufficient funds: balance ~D, requested ~D" (account-balance a) amount)
      (decf (account-balance a) amount)))

;; :before and :after methods
(defmethod deposit :before ((a account) amount)
  (format t "~&[audit] deposit ~D to ~A~%" amount (account-id a)))
(defmethod deposit :after ((a savings) amount)
  (format t "~&[savings] new balance ~D~%" (account-balance a)))

;; :around
(defmethod withdraw :around ((a savings) amount)
  (if (> amount 500)
      (progn (format t "~&[savings] large withdrawal refused~%") nil)
      (call-next-method)))

(let ((a (make-instance 'account :id 1 :owner "Ann" :balance 100))
      (s (make-instance 'savings :id 2 :owner "Bob" :balance 1000)))
  (print (list a s))
  (deposit a 50)
  (deposit s 25)
  (print (withdraw s 600))
  (print (withdraw s 100))
  (print (handler-case (withdraw a 1000) (error (e) (format nil "~A" e))))
  (print (account-count a))
  (print (list (class-of s) (type-of s) (typep s 'account) (subtypep 'savings 'account)))
  (print (mapcar #'class-name (class-precedence-list (find-class 'savings))))
  (print (slot-value s 'rate))
  (setf (slot-value s 'rate) 1/50)
  (print (savings-rate s))
  (print (slot-boundp s 'rate))
  (print (with-slots (owner balance) s (list owner balance)))
  (print (with-accessors ((b account-balance)) s b))
  (describe s))
(terpri)
```

```text
(#<ACCOUNT #1 Ann 100> #<SAVINGS #2 Bob 1000>)
[audit] deposit 50 to 1
[audit] deposit 25 to 2
[savings] new balance 1025
[savings] large withdrawal refused

NIL
925
"Insufficient funds: balance 150, requested 1000"
2
(#<CLASS SAVINGS> SAVINGS T T)
(SAVINGS ACCOUNT STANDARD-OBJECT T)
1/100
1/50
T
("Bob" 925)
925
#<SAVINGS #2 Bob 925>
  is of type savings
  ID: 2
  OWNER: "Bob"
  BALANCE: 925
  COUNT: 2
  RATE: 1/50
```

Walk through it, because nearly every feature of CLOS appears.

**Classes and slots.** A slot has a name and options: `:initarg` (the keyword to give `make-instance`), `:reader` and `:accessor` (the generic function that reads, and for `:accessor` also `setf`s, the slot), `:initform` (default value) and `:allocation`. The `count` slot is `:allocation :class`: one value shared by the class and its subclasses. That is why both accounts see `COUNT: 2` in the `describe` output. A class may name superclasses in its second argument: `savings` inherits everything from `account` and adds `rate`.

**Generic functions and methods.** `defgeneric` declares a generic function (optional: `defmethod` creates one implicitly), and `defmethod` adds a method specialised on the class of the first argument. `deposit` and `withdraw` have a primary method on `account`.

**Auxiliary methods and the standard combination.** When `deposit` is called on a savings account, *all* the applicable methods participate, in a fixed order. The effective method is built like this:

1. the `:around` methods, most specific first; each can call `call-next-method` to continue inward;
2. then the `:before` methods, most specific first;
3. then the most specific *primary* method (which may call `call-next-method` to reach the next one);
4. then the `:after` methods, *least* specific first;
5. the value returned is that of the primary method.

In the transcript, depositing 25 into the savings account printed `[audit]` (the `account` `:before` method), then ran the primary method, then printed `[savings] new balance 1025` (the `savings` `:after` method). Withdrawing 600 from the savings account went through the `:around` method, which printed `large withdrawal refused` and returned `NIL` *without calling `call-next-method`*: the primary method never ran, and the balance stayed 925 after the later successful withdrawal of 100.

**Initialization.** `make-instance` calls `initialize-instance`, which fills slots from the initargs and initforms. The standard way to hook in is an `:after` method, as here to increment the class slot. `print-object` customises how an instance prints; `print-unreadable-object` writes the `#<...>` syntax correctly, with `:type t` printing the class name.

> **Gotcha** In this build, an `initialize-instance` method whose lambda list ends in a *bare* `&key` (`(a account) &key`) or `&key &allow-other-keys` works when evaluated but fails when compiled, with `Wrong number of arguments to NIL: got 3 (takes 1 to 1)` as soon as you call `make-instance`. The example uses `&rest initargs` with `(declare (ignore initargs))`, which works in both. `&key id` and `&key (id 0)` work too. If you see that error, that is the cause.

**Slot access.** Besides readers and accessors there are `slot-value`, `slot-boundp`, `with-slots` (slots as variables, including `setf`) and `with-accessors`. Both macros are implemented with `symbol-macrolet`, so they work in compiled code and through `load`, but not in code run by `--load`.

**Introspection.** `(class-of s)` is the class object, `(type-of s)` its name, `typep` and `subtypep` test, and `class-precedence-list` returns the order in which classes are searched for methods: `(SAVINGS ACCOUNT STANDARD-OBJECT T)`.

### Multiple dispatch and `eql` specializers

A method can specialize *any* of its required arguments, which is what makes generic functions more than method calls with a different spelling. Here is the classic example, collisions in a game:

```lisp
;; multiple dispatch and eql specializers
(defgeneric collide (a b))
(defclass asteroid () ())
(defclass ship () ())
(defmethod collide ((a asteroid) (b asteroid)) :bounce)
(defmethod collide ((a asteroid) (b ship)) :ship-destroyed)
(defmethod collide ((a ship) (b asteroid)) :ship-destroyed)
(defmethod collide ((a ship) (b ship)) :both-destroyed)
(print (list (collide (make-instance 'asteroid) (make-instance 'ship)) (collide (make-instance 'ship) (make-instance 'ship))))
(defgeneric color-of (x))
(defmethod color-of ((x (eql :sky))) "blue")
(defmethod color-of ((x (eql :grass))) "green")
(defmethod color-of ((x integer)) "number")
(defmethod color-of ((x t)) "unknown")
(print (list (color-of :sky) (color-of 3) (color-of "s") (color-of 3.5)))
(print (handler-case (collide 1 2) (error (e) (format nil "~A" e))))
(print (compute-applicable-methods #'color-of (list 3)))
(print (generic-function-name #'collide))
(print (length (generic-function-methods #'collide)))
```

```text
(:SHIP-DESTROYED :BOTH-DESTROYED)
("blue" "number" "unknown" "unknown")
"No applicable method for generic function COLLIDE with arguments (1 2)"
(#<METHOD COLOR-OF (INTEGER)> #<METHOD COLOR-OF (T)>)
COLLIDE
4
```

`collide` selects among four methods by the classes of *both* arguments, with no `typecase` anywhere and no asymmetry between "receiver" and "argument". The `eql` specializer `(eql :sky)` matches one specific object, which is a convenient way to write a dispatch on keywords. When no method applies, the error says so: `No applicable method for generic function COLLIDE with arguments (1 2)`. `compute-applicable-methods` shows the applicable methods in order, most specific first.

Built-in types are classes too, so you can add methods to existing types without touching them:

```lisp
(defgeneric kind (x))
(defmethod kind ((x number)) :number)
(defmethod kind ((x string)) :string)
(defmethod kind ((x list))   :list)
(defmethod kind ((x symbol)) :symbol)
(defmethod kind ((x null))   :null)
(defmethod kind ((x sequence)) :sequence)

(mapcar #'kind (list 1 "a" '(1) 'a nil #(1) 1/2))
; => (:NUMBER :STRING :LIST :SYMBOL :NULL :SEQUENCE :NUMBER)
```

`nil` is both a `list` and a `symbol`, but `null` is more specific than either, so `:null` wins; a vector is a `sequence` but not a `list`. Structures define classes as well: after `(defstruct pnt x y)`, `(defmethod kind ((x pnt)) :point-struct)` works.

### Other method combinations

The standard combination is not the only one. A generic function can be declared with a different combination, and its methods are then qualified by the combination's name. The built-in ones are `+`, `and`, `append`, `list`, `max`, `min`, `nconc`, `or` and `progn`. Each calls *all* applicable methods and combines their values:

```lisp
(defgeneric total-cost (item) (:method-combination +))
(defclass item () ((price :initarg :price :initform 10)))
(defclass taxed-item (item) ())
(defmethod total-cost + ((i item))       (slot-value i 'price))
(defmethod total-cost + ((i taxed-item)) (* 1/5 (slot-value i 'price)))
(total-cost (make-instance 'taxed-item :price 100))      ; => 120

(defgeneric tags (x) (:method-combination append))
(defclass animal () ())
(defclass dog (animal) ())
(defmethod tags append ((x animal)) '(animal))
(defmethod tags append ((x dog))    '(dog pet))
(tags (make-instance 'dog))                              ; => (DOG PET ANIMAL)
```

A `taxed-item` costs the base price from the `item` method *plus* the tax from its own method (100 + 20 = 120); a dog's tags are those of dog *and* animal, most specific first. With `and`, evaluation stops at the first method that returns `nil`, so `(valid-p dog)` can be a conjunction of checks along the inheritance chain, and you could write a validation protocol that way.

`define-method-combination` defines your own. The short form names an operator:

```lisp
(define-method-combination comma-list :operator list)
(defgeneric parts (x) (:method-combination comma-list))
(defmethod parts comma-list ((x animal)) :a)
(defmethod parts comma-list ((x dog))    :d)
(parts (make-instance 'dog))                             ; => (:D :A)
```

The long form (method groups, `call-method`, `make-method`) is supported as well.

### `call-next-method`, `next-method-p`

`call-next-method` with no arguments passes the same arguments on; with arguments it passes new ones. `next-method-p` tells whether there is a next method:

```lisp
(defgeneric greet (x &optional greeting))
(defmethod greet ((x animal) &optional (greeting "Hello")) (format nil "~A, animal" greeting))
(defmethod greet ((x dog) &optional (greeting "Hello"))
  (format nil "~A / ~A" (call-next-method x "Woof") greeting))
(greet (make-instance 'dog))        ; => "Woof, animal / Hello"
```

### Redefining and changing classes while the system runs

This is where an image-based Lisp differs from a batch-compiled one. Redefine a class, and existing instances are updated the next time they are used:

```lisp
(defclass pt () ((x :initarg :x :initform 0) (y :initarg :y :initform 0)))
(defvar *p* (make-instance 'pt :x 3 :y 4))

;; add a slot
(defclass pt () ((x :initarg :x :initform 0) (y :initarg :y :initform 0) (z :initform :new-z)))
(list (slot-value *p* 'x) (slot-value *p* 'z))     ; => (3 :NEW-Z)

;; remove a slot, with a hook that sees what was added and discarded
(defmethod update-instance-for-redefined-class :after ((p pt) added discarded plist &rest r)
  (declare (ignore r))
  (format t "~&updated: added ~S discarded ~S plist ~S~%" added discarded plist))
(defclass pt () ((x :initarg :x :initform 0) (z :initform :newer)))
(list (slot-value *p* 'x) (slot-value *p* 'z))
```

The old instance keeps `x`, keeps `z` (a slot that already existed keeps its value, not the new initform), and, when it is next touched, the hook prints `updated: added NIL discarded (Y) plist (Y 4)`: the discarded slot `y` and its old value 4 come to you as a property list, which is what you need to convert data from an old representation. `make-instances-obsolete` forces the update.

`change-class` turns an instance into an instance of another class in place, keeping the slots they share (`update-instance-for-different-class` is the hook):

```lisp
(defclass cat (animal) ((lives :initform 9)))
(defvar *d* (make-instance 'dog))
(change-class *d* 'cat)
(list (type-of *d*) (slot-value *d* 'lives))        ; => (CAT 9)
```

### Initargs, defaults and errors

```lisp
(defclass widget () ((label :initarg :label :reader label))
  (:default-initargs :label "untitled"))
(label (make-instance 'widget))                     ; => "untitled"
(label (make-instance 'widget :label "ok"))         ; => "ok"
```

Mistakes in CLOS code give plain messages. Asking for a missing slot gives `The slot NOSUCH is missing from the object #<WIDGET> of class WIDGET (during SLOT-VALUE)`, and calling a reader on the wrong kind of object gives `No applicable method for generic function LABEL with arguments (5)`.

> **Gotcha** An unknown initarg is silently accepted here: `(make-instance 'widget :bogus 1)` simply returns a widget. (Other implementations signal an error.) Misspelling an initarg therefore does not tell you; the slot just keeps its default.

### Metaclasses and the MOP

Each class has a metaclass: `standard-class` for yours, `built-in-class` for built-in types (`(class-name (class-of (class-of 1)))` is `BUILT-IN-CLASS`) and `structure-class` for structures. `(:metaclass m)` in a `defclass` uses another subclass of `standard-class`, whose slots then belong to the class object. A good part of the Metaobject Protocol is available: readers such as `class-default-initargs`, `slot-definition-initform`, `slot-definition-location`; `compute-class-precedence-list`, `compute-slots`; `slot-value-using-class` and its relatives; `compute-effective-method`, `add-method`, `specializer-direct-methods`; funcallable instances (`funcallable-standard-class`); and the dependents protocol. The limits are listed in `docs/COMPATIBILITY.md`: generic functions are not instances, so you cannot subclass `standard-generic-function` or customize `compute-discriminating-function`; `ensure-class-using-class` and `make-method-lambda` are missing; a metaclass is not inherited by subclasses (each class names its own); and `:argument-precedence-order` is ignored. For application programming you will rarely meet these limits.

### Looking at classes in the environment

In the window system the *Class Examiner* shows a class with its superclasses, slots and methods (`:browse-class name`), and the commands `:Show Flavor Components`, `:Show Flavor Handler`, `Edit Methods` and `Edit Combined Methods` work for CLOS classes and flavors alike (`:doc class-examiner-manual`). From Lisp, `describe` on an instance lists its slots, as in the transcript above, and `(generic-function-methods #'collide)` gives the methods (the example has 4).

## Part 2: Flavors

Flavors is the object system of the Lisp Machine, and Genera programs, old and new, are written in it. In NeoGenera it is a layer over CLOS: a flavor *is* a CLOS class, and an instance is an ordinary instance, so `typep`, `make-instance`, `describe`, the Inspector, `print-object` and generic functions specialized on the flavor all work. Flavors is for two groups of readers: those who want to load Lisp Machine code, and those who like its style, in which objects respond to *messages*.

The vocabulary maps like this:

| Flavors | CLOS |
|---|---|
| `defflavor` | `defclass` |
| instance variable | slot |
| component flavors (mixins) | superclasses |
| `(defmethod (flavor message) ...)` | `defmethod` on a generic function |
| `(send object :message args...)` | `(generic-function object args...)` |
| daemons (`:before`, `:after`), `:around`, whoppers | method combination |
| `:init` message | `initialize-instance` |

Two differences are important. A method in a flavor *sees the instance variables as ordinary variables* (no `slot-value`, no `with-slots`). And in Flavors **only the most specific primary method runs**: a method does not call the one it overrides, and there is no `call-next-method`. Behaviour is combined by *daemons* instead.

### A flavor and its messages

```lisp
(defflavor ship ((x-position 0.0) (y-position 0.0) (x-velocity 2.0) (y-velocity 3.0) mass)
  ()
  :gettable-instance-variables :settable-instance-variables :inittable-instance-variables)

(defmethod (ship :speed) ()
  (sqrt (+ (* x-velocity x-velocity) (* y-velocity y-velocity))))

(defmethod (ship :advance) (dt)
  (incf x-position (* x-velocity dt))
  (incf y-position (* y-velocity dt)))

(defvar *s* (make-instance 'ship :x-position 3.4 :mass 5))
(print (send *s* :speed))
(send *s* :set-mass 10)
(print (send *s* :x-position))
(print (send *s* :mass))
(send *s* :advance 2)
(print (list (send *s* :x-position) (send *s* :y-position)))
(print *s*)
(print (typep *s* 'ship))
(print (operation-handled-p *s* :speed))
(print (send-if-handles *s* :nonsense))
(print (handler-case (send *s* :nonsense) (error (e) (format nil "~A: ~A" (type-of e) e))))

;; mixins and daemons
(defflavor named-mixin ((name "anon")) () :gettable-instance-variables :inittable-instance-variables)
(defflavor logging-mixin () ())
(defmethod (logging-mixin :before :advance) (dt) (format t "~&[log] advancing ~A~%" dt))
(defmethod (logging-mixin :after :advance) (dt) (declare (ignore dt)) (format t "~&[log] advanced~%"))
(defflavor cargo-ship () (logging-mixin named-mixin ship) :inittable-instance-variables)
(defmethod (cargo-ship :after :init) (plist) (declare (ignore plist)) (format t "~&[init] cargo ship ~A ready~%" name))
(defvar *c* (make-instance 'cargo-ship :name "Maria" :x-velocity 1.0 :y-velocity 0.0 :mass 50))
(send *c* :advance 5)
(print (send *c* :x-position))
(print (flavor-components 'cargo-ship))
;; whopper
(defwhopper (ship :speed) ()
  (let ((s (continue-whopper)))
    (format t "~&[whopper] speed computed: ~A~%" s)
    (* 2 s)))
(print (send *c* :speed))
;; combination: :or
(defflavor a-flavor () () (:method-combination (:or :base-flavor-last :ready-p)))
(defflavor b-flavor () (a-flavor))
(defmethod (a-flavor :or :ready-p) () nil)
(defmethod (b-flavor :or :ready-p) () :yes)
(print (send (make-instance 'b-flavor) :ready-p))
;; printing
(defmethod (ship :print-self) (stream depth slashify) (declare (ignore depth slashify)) (format stream "#<SHIP mass=~A>" mass))
(print (make-instance 'ship :mass 7))
(print *s*)
;; property-list-mixin
(defflavor thing () (property-list-mixin))
(let ((th (make-instance 'thing)))
  (send th :putprop 42 :answer)
  (print (send th :get :answer)))
;; funcall of instance
(print (funcall *c* :x-position))
;; defselect
(defselect shape-ops
  (:area (w h) (* w h))
  ((:perimeter :boundary) (w h) (* 2 (+ w h))))
(print (list (shape-ops :area 3 4) (shape-ops :boundary 3 4)))
;; flavors and CLOS interplay
(defgeneric info (x))
(defmethod info ((x ship)) (format nil "ship with mass ~A" (send x :mass)))
(print (info *c*))
```

```text
3.605551275463989
3.4
10
(7.4 6.0)
#<SHIP>
T
T
NIL
"UNCLAIMED-MESSAGE: The object #<SHIP> received a :NONSENSE message, which went unhandled."
[init] cargo ship Maria ready
[log] advancing 5
[log] advanced

5.0
(CARGO-SHIP LOGGING-MIXIN NAMED-MIXIN SHIP VANILLA-FLAVOR)
[whopper] speed computed: 1.0

2.0
:YES
#<SHIP mass=7>
#<SHIP mass=10>
42
5.0
(12 14)
"ship with mass 50"
```

Notice:

* `defflavor` takes the name, the instance variables (a symbol or `(symbol default)`), the component flavors (here none) and options. The options `:gettable-instance-variables`, `:settable-instance-variables` and `:inittable-instance-variables` produce messages named for the variables (`:x-position`, `:set-mass`) and the keywords for `make-instance`.
* `defmethod` with a list name `(ship :speed)` defines a method for the message `:speed`. Inside, `x-velocity` and `y-velocity` are ordinary variables, and `incf` on `x-position` changes the instance.
* `(send obj :message args...)` calls it. A message nobody handles signals `unclaimed-message`, which is why the last line of the first block shows the condition type and the report. `(send-if-handles obj :nonsense)` returns `nil` instead, and `operation-handled-p` asks beforehand.
* `describe` of a flavor shows the order of components. `cargo-ship` is built from `logging-mixin`, `named-mixin` and `ship`, and the list `(CARGO-SHIP LOGGING-MIXIN NAMED-MIXIN SHIP VANILLA-FLAVOR)` is also the class precedence list. `vanilla-flavor` is added to every flavor and supplies the standard messages (`:init`, `:print-self`, `:describe`, `:which-operations` and others).
* **Daemons.** `(defmethod (logging-mixin :before :advance) ...)` is a daemon that runs before the primary `:advance` method of `ship`, and the `:after` daemon runs after it. The transcript shows the order `[log] advancing 5`, then the primary method moved the ship, then `[log] advanced`. The mixin knows nothing about ships: it only needs the message name. This is the Flavors way of building features as mixins.
* **`:init`.** After the instance variables are set from the init plist or their defaults, the `:init` message is sent; an `:after :init` method is where to do the rest of initialisation (`[init] cargo ship Maria ready`).
* **Whoppers.** `defwhopper` wraps a message: its body calls `(continue-whopper args...)` to run the rest, and can change the value or skip it. Ours printed the original speed and doubled it, so `(send *c* :speed)` returned `2.0` where `1.0` is the real speed. `defwrapper` is the older, code-transforming form.
* **Other combinations.** `(:method-combination (:or :base-flavor-last :ready-p))` makes the message `:ready-p` combine all its `:or` methods and stop at the first non-`nil`: `b-flavor`'s `:yes` beats the `nil` of `a-flavor`. `:progn`, `:and`, `:append`, `:list`, `:max`, `:min`, `:+`, `:case`, `:daemon-with-or`, `:pass-on` and `:inverse-list` also exist.
* **Printing.** `:print-self` takes the stream, the depth and whether to slashify; defining it changes how instances print.
* **`property-list-mixin`** gives an instance a property list with the messages `:get`, `:putprop` and friends.
* **Instances as functions.** `(funcall *c* :x-position)` is `(send *c* :x-position)`, and an instance can be passed where a function is wanted.
* Because flavors are classes, an ordinary generic function can specialise on one (`(defmethod info ((x ship)) ...)` above), and a flavor can be used with CLOS code that never heard of Flavors.

> **Gotcha** `defflavor` must be evaluated before the methods that use it, because methods are compiled against its instance variables. And a `:print-self` method that touches an unbound instance variable can recurse without end: the error report prints the object, which calls `:print-self`, which fails again, until the stack is exhausted (`Control stack exhausted (nested VM)`). Give every variable a default or make `:print-self` defensive.

The options not covered here (`:required-instance-variables`, `:required-methods`, `:alias-flavor`, `:run-time-alternatives`, `:special-instance-variables` and others) are described in `:doc flavors-manual`, as are the limits: `(declare (:self-flavor ..))`, `si:print-readably-mixin` and the `:break` message are not implemented, and `compile-flavor-methods` is accepted and does nothing. The compatibility notes are candid that some of the more exotic parts (`:run-time-alternatives`, `:inverse-list`, special instance variables) were written from memory of the Lisp Machine manual, so they are this system's reading of it rather than a checked copy.

> **Tip** Choose CLOS for new code unless you are working with Flavors code. You get multiple dispatch, a standard that other Lisps share, and your code will read the same in any Common Lisp. Choose Flavors when porting or reading Genera programs, or when you really want message passing with mixins and daemons.
