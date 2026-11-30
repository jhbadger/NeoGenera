# The Flavor and Class Examiner

The Flavor Examiner is how Genera answers *what is this flavor made of, what does it handle, and what happens when I
send it a message?* NeoGenera has it for **flavors and for CLOS classes alike**: a flavor is a class, so every command
works on either, and shows the flavor view (components, messages, daemons) or the class view (superclasses, slots,
generic functions) as the name calls for. The commands are written as in Genera: `:Show Flavor Components`,
`:Show Flavor Initializations`, `:Show Flavor Handler` ..., and their CLOS counterparts `:Show Class Superclasses`,
`:Show Class Slots` ...; the editor has `Edit Methods` and `Edit Combined Methods`.

All the examples below use these definitions:

```lisp
(defflavor base ((x 0)) () :gettable-instance-variables :settable-instance-variables)
(defflavor mixin ((count 1)) () (:init-keywords :verbose) (:default-init-plist :count (+ 1 2)) :inittable-instance-variables)
(defflavor box ((side *size*)) (mixin base) (:included-flavors property-list-mixin) :inittable-instance-variables)
(defflavor fancy () (box mixin))

(defmethod (base :step) (n) (incf x n))
(defmethod (mixin :before :step) (n) ...)
(defmethod (box :step) (n) (* 2 n))
(defmethod (box :after :step) (n) ...)
(defmethod (fancy :around :step) (cont mt orig &rest args) (funcall cont :step (car args)))

(defclass a () ((p :initarg :p :initform 3 :accessor p-of) (q :initarg :q :reader q-of)))
(defclass b (a) ((r :initarg :r :allocation :class)))
(defclass c (b) ())
```

## Commands

Every command takes the name of a flavor or class, then options written as keywords. A keyword may be abbreviated to a
unique prefix (`:dup yes`, `:det yes`), a yes/no option takes `yes` or `no` (`:brief` alone means yes), and a two-word
keyword may be written with a space or a hyphen (`:instance variables`, `:instance-variables`). Every command that takes options also takes
`:output-destination window`, which puts the output in a window of its own.

| Flavor command | Class command | Shows |
| --- | --- | --- |
| `:Show Flavor NAME` | `:Show Class NAME` | a summary of everything below |
| `:Show Flavor Components` | `:Show Class Superclasses` | what it is made of, in order |
| `:Show Flavor Dependents` | `:Show Class Subclasses` | what is built on it |
| `:Show Flavor Instance Variables` | `:Show Class Slots` | its state |
| `:Show Flavor Initializations` | `:Show Class Initargs` | how to make one |
| `:Show Flavor Methods` | `:Show Class Methods` | its methods |
| `:Show Flavor Operations` | `:Show Class Generic Functions` | what it can be asked to do |
| `:Show Flavor Handler NAME OP` | | how an operation is carried out |
| `:Show Flavor Differences A B` | | what two flavors (or classes) share, and where they differ |
| `:Show Generic Function NAME` | | a generic function: lambda list, combination, methods |
| `:Flavor Examiner [NAME]` | `:Class Examiner [NAME]` | a window with all of this, every name clickable |

The two columns are interchangeable. `:Show Flavor Components c` on a class lists its superclasses, and
`:Show Class Superclasses box` on a flavor lists its components, in the Flavors order.

### Components and superclasses

```
Command: Show Flavor Components fancy
fancy
  box
    property-list-mixin  (included)
    mixin
    base
  vanilla-flavor
```

The outline is indented to show which flavor is a component of which. Read the names top to bottom and you have the
order in which the flavors are searched for methods; `property-list-mixin` is there because `box` includes it, and is
marked as such. A flavor that is a component of more than one flavor is shown where it sits in the order. With
`:duplicates yes` the other places it is a component of show in brackets with `^` (it appears above):

```
Command: Show Flavor Components fancy :duplicates yes
fancy
  box
    property-list-mixin  (included)
    mixin
    base
  [mixin] ^
  vanilla-flavor
```

For a class the outline follows the direct superclasses and the class precedence list is printed last:

```
Command: Show Class Superclasses c
c
  b
    a
      standard-object
        t

Class precedence list: c b a standard-object t
```

Options: `:brief yes` (just the names in order, not indented), `:duplicates yes`, `:match STRING` (only names containing
it), and, to show beside each name what *it* contributes, `:methods [STRING]`, `:instance-variables [STRING]`,
`:initializations [STRING]` (flavors) and `:slots [STRING]`, `:initargs [STRING]` (classes). For example
`:Show Class Superclasses c :slots :methods go` puts `slots: r` beside `b` and the methods of any generic function whose
name contains `go` beside each class that defines one.

### Dependents and subclasses

`:Show Flavor Dependents NAME` answers "what is affected if I change this flavor?" It is the inverse of Components:

```
Command: Show Flavor Dependents base
base
  box
    fancy
```

A flavor that includes it with `:included-flavors` is marked `(included)`. `:levels N` limits the depth (`...` marks what
is cut off); `:brief`, `:duplicates`, `:match` and the annotation options work as for Components.

### Instance variables and slots

`:Show Flavor Instance Variables box` lists the names; `:detailed yes` adds each variable's attributes and defaults, `:locally yes` only
those the flavor itself defines, `:sort flavor` shows the flavor that provides each, and `:match` filters.

```
Command: Show Flavor Instance Variables box :detailed yes
  count  initable  default 1
  property-list  gettable settable initable  has a default
  side  initable  default *size*
  x  gettable settable initable  default 0
```

The default shown is the form you wrote in the `defflavor`. For a class, `:Show Class Slots c :detailed yes` shows each
slot's allocation, readers, writers, initargs, initform and type; `:direct yes` (same as `:locally`) shows only the slots the
class itself defines, and `:sort class` shows which class provides each.

### Initializations

This is the external view: what you can give `make-instance`.

```
Command: Show Flavor Initializations box
Instances of box are made by (make-instance 'box ...) or (instantiate-flavor 'box plist).
Init keywords that initialize instance variables:
  :count  count, default init plist value is (+ 1 2)
  :property-list  property-list, has a default
  :side  side, default is *size*
  :x  x, default is 0
Other init keywords:
  :verbose
```

`:detailed yes` adds the internal view: the instance variables that cannot be initialized by keyword and the `:init`
methods. For a class (`:Show Class Initargs c`) it lists the initargs of the slots and also the keywords of the
`&key` lists of applicable `initialize-instance` and `shared-initialize` methods, which are initargs too:

```
Command: Show Class Initargs c
Instances of c are made by (make-instance 'c ...).
Initialization arguments:
  :p  slot p, initform 3
  :q  slot q
  :r  slot r
  :zed  keyword of a method on b
```

### Methods and operations

```
Command: Show Flavor Methods fancy :match step
Flavor methods (messages):
  :step methods: fancy :around, box :after, box, mixin :before, base
```

Each name on the line is a method (click it to edit it). Methods are listed most specific flavor first, and a method that
is not primary shows its type. A flavor is also a CLOS class, so the CLOS methods applicable to it (`print-object`,
`initialize-instance` ...) follow. For a class the methods are those applicable to its instances, grouped by generic function:

```
Command: Show Class Methods c :match go
Methods:
  go
    :around (c t)  [c]
    :before (b t)  [b]
    (b t)  [b]
    (a t)  [a]
    :after (a t)  [a]
```

`:direct yes` (or `:locally yes`) shows only methods specialized on the class itself, `:stop-at CLASS` looks no higher
up than that superclass, and `:sort class` groups by class instead of by generic function.

`:Show Flavor Operations` lists what instances can be asked to do: the messages of a flavor and the generic functions
applicable to a class. `:detailed yes` shows each generic function's arguments and marks with `<!>` the ones that can
be specialized for this class: `go (obj <!> n)`.

### The handler: what runs for an operation

`:Show Flavor Handler fancy :step` shows how the operation is carried out and in what order the methods run:

```
Command: Show Flavor Handler fancy :step
The handler for :step of an instance of fancy is a combined method, with method-combination type :daemon.
The methods in the combined method, in order of execution, are:
  around       fancy :around
  before       mixin :before
  primary      box
  after        box :after
```

If the handler is a single method, that method is named. With `:code yes` a template of the combined method follows:

```
(defun (flavor:combined :step fancy) (self &rest args)
  (around
    (flavor:method :step :around fancy)
    (lambda (&rest more)
      (progn
        (apply (flavor:method :step :before mixin) self args)
        (multiple-value-prog1
          (apply (flavor:method :step box) self args)
          (apply (flavor:method :step :after box) self args))))))
```

It is a template, not the code the system runs; it shows the structure the order comes from (wrappers and arounds
outermost, then `:before` methods most specific first, the primary, `:after` methods least specific first; other
method combinations such as `:progn` or `:+` show as the operator over the methods).

For a class the operation is a generic function: `:Show Flavor Handler c go` lists the applicable methods in the order
the method combination runs them (`:around`, `:before`, primary methods most specific first, `:after` least specific first).

### Differences

`:Show Flavor Differences box fancy` shows the common components, the components only one of them has, state that
differs, and every operation they handle differently; "added" and "deleted" are from the first flavor to the second.
`:match STRING` limits the operations. It works on two classes as well.

```
box and fancy have common components:
  box
  property-list-mixin
  mixin
  base
  vanilla-flavor

fancy has other components:
  fancy

Differences in handling of :step
  from box to fancy:
    fancy around  [added]
```

## The window

`:Flavor Examiner NAME` (or `F9 X`) opens a window on a flavor or class with its summary, components, dependents,
state, initializations, methods and operations. Click a flavor or class name to examine that one (BACKSPACE goes back), click a method to edit it
in the editor, click an operation to edit every method for it. With no name the window lists all the flavors and
classes. The right button on any name in the Listener offers the individual commands (`Show components`,
`Show methods` ...).

## Edit Methods and Edit Combined Methods

These are editor commands (`M-x`), also available from the Listener as `:Edit Methods`, `:List Methods`,
`:Edit Combined Methods` and `:List Combined Methods`.

* **Edit Methods** asks for an operation, a message such as `:step` or a generic function such as `print-object`, finds
  every method for it on any flavor and on any class, and visits the source of the first. **Next Possibility** (`C-.`)
  moves to the next, and `C-x C-.` lists them all.
* **Edit Combined Methods** asks for an operation and then a flavor or class, and visits the methods that make up that
  flavor's (or class's) handler *in the order they run*.
* **List Methods** and **List Combined Methods** put the methods in a `*Possibilities*` buffer without going to the first.

A method is found in its file by the source positions NeoGenera records when a definition is loaded or evaluated, and
the form there is checked against the method (a flavor method's flavor, type and message; a CLOS method's qualifiers
and specializers), so several methods on one flavor or generic function are told apart. A method the system makes
itself (the reader of a `:gettable-instance-variables` variable, a slot accessor) has no definition of its own; its
possibility is marked `(made by defflavor)` or `(made by defclass)` and goes to the `defflavor` or `defclass`. Methods
defined at the Listener or in a buffer that was never saved have no file and report "No source recorded".

Two more editor commands show the Examiner's text in a buffer: **Show Documentation Flavor** (the summary) and
**Show Flavor Initializations** (the detailed form).

## From Lisp

The commands are thin layers over functions that print to a stream (`:stream`, default `*standard-output*`) and over
functions that return data:

| Function | Result |
| --- | --- |
| `examine-class`, `examine-components`, `examine-dependents` | the summary, outline and dependents |
| `examine-instance-variables`, `examine-initializations` | state and init keywords |
| `examine-methods`, `examine-operations`, `examine-handler` | methods, operations, one handler |
| `examine-differences`, `examine-generic-function` | a comparison; a generic function |
| `examinable-kind` | `:flavor`, `:class` or `nil` for a name, class or instance |
| `operation-methods` | every method for an operation, as `examined-method` records |
| `flavor-combined-methods`, `flavor-combined-method-roles` | the methods of a flavor's handler in running order (with their roles) |
| `class-combined-methods` | the methods of a generic function applicable to a class, in running order |
| `method-source-location` | where a method's source is (needs an editor) |

An `examined-method` has a kind (`:flavor` or `:clos`), the operation, the owner, the qualifiers and the specializers;
`examined-method-spec` gives its name as `defmethod` writes it, and `examined-method-label` a short description.

## Limits

Flavor methods keep no lambda list, so `:detailed` on flavor operations does not show message arguments (generic
functions do). Which instance variables a method *uses* is not recorded, so Genera's `:Using Instance Variable` is not
supported; nor are Genera's `:Functions` (internal flavor functions) and `Show Flavor Functions`, which have no
counterpart here. The default values shown for instance variables and slots are the forms as written, kept from the
`defflavor` or `defclass`; a class made with `ensure-class` has none to show. The default initargs of a class
(`:default-initargs`) are listed by name only: their value forms are not kept. For classes with several dispatch
arguments, Edit Combined Methods looks at the first argument position on which any method specializes the class
or one of its superclasses.
