# Joshua

Joshua is the expert-system shell that Symbolics sold for Genera: a database of **predications**, **forward** and **backward
rules**, **questions** that ask the user, and a **truth maintenance system** that remembers why things are believed. NeoGenera's
Joshua is a re-implementation of the language described in the *User's Guide to Basic Joshua* and the rule, question and TMS parts
of the *Joshua Reference Manual*. Programs written for the manual's examples run here unchanged, apart from the few differences
listed at the end.

Like Prolog in the Prolog Tool Kit, Joshua here is part of the running world: predications are Lisp objects, a rule's Lisp code
runs in your Lisp, and everything can be called from and mixed with ordinary Lisp.

The parts are:

* **predications** such as `[has-condition John measles today]`, defined by `define-predicate`, with logic variables (`?x`), and
  stored in a **database** by `tell`, found by `ask`, removed by `untell` and `clear`;
* **forward rules** (`defrule ... (:forward)`), which run when a `tell` makes their conditions true, and **backward rules**,
  which `ask` uses to derive answers that are not in the database;
* **questions** (`defquestion`), which let `ask` consult the user;
* **unification** (`unify`, `with-unification`, `variant`) for Lisp code inside rules;
* the **LTMS** truth maintenance model, with `explain`, `support`, `unjustify` and automatic handling of contradictions;
* the **Object Facility**: object types with slots, parts and equalities, whose values are `[value-of (object slot) value]`
  predications that rules and queries use like any other;
* `say` methods, tracing, and the Listener commands **`:Show Joshua Database`**, **`:Show Joshua Rules`** and friends.

## A first session

Joshua has its own syntax: a predication is written in square brackets and a logic variable begins with `?`. The syntax is
switched on by the command `:Set Lisp Context Joshua`, which also makes `JOSHUA-USER` the current package. (In a file, begin with
`(in-package :joshua-user)` and `(joshua:enable-syntax)`; the syntax then lasts to the end of the file.)

Start with the context command, on a line of its own, before anything else; without it `define-predicate`, `tell` and `ask` are not
visible from `CL-USER` and `[` is not read as a predication:

```
:Set Lisp Context Joshua
```

The Listener answers `Joshua context: package JOSHUA-USER` and its prompt becomes `JOSHUA-USER>`. Then, at that prompt:

```lisp
(define-predicate has-eye-color (person color))
(define-predicate adult (person))

(tell [has-eye-color Fred green])       ; => [HAS-EYE-COLOR FRED GREEN], T
(tell [not [has-eye-color Jane green]]) ; a predication known to be false
(tell [adult Fred]) (tell [adult John]) (tell [adult Rose])

(ask [adult ?person] #'print-query)
[ADULT ROSE]
[ADULT JOHN]
[ADULT FRED]
```

`:Show Joshua Database` lists what is known:

```
True things
   [HAS-EYE-COLOR FRED GREEN]
   [ADULT FRED]
   ...
False things
   [HAS-EYE-COLOR JANE GREEN]
```

`ask` takes a query and a **continuation**, a function called once for each answer, and the logic variables of the query can be
used in the continuation as if they were Lisp variables:

```lisp
(ask [adult ?p] #'(lambda (ignore) (format t "~%  ~A is an adult." ?p)))
```

Now a rule. A backward rule gives `ask` a way to derive what is not in the database, a forward rule adds what follows from every
new fact:

```lisp
(define-predicate father (person dad))
(define-predicate grandfather (person gramps))
(defrule paternal-grandfather (:backward)
  if [and [father ?person ?dad] [father ?dad ?gramps]]
  then [grandfather ?person ?gramps])

(tell [and [father tom bob] [father bob sam]])
(ask [grandfather ?x ?y] #'print-query)       ; [GRANDFATHER TOM SAM]
```

## Syntax

| You write | It means |
|-----------|----------|
| `[adult John]` | a predication: the predicate `adult` with the argument `john`. Symbols and numbers in brackets are constants, not forms to evaluate |
| `[not [adult John]]` | the predication known to be **false** |
| `[and p1 p2 ...]`, `[or p1 p2 ...]` | compound predications for `ask`, rules and (and only) `tell` |
| `?x`, `?person` | a logic variable. Names are not case sensitive |
| `?` | an anonymous variable: each one is different, so `[foo ? ?]` matches `[foo 1 2]` |
| `[healthy ,(find-one)]` | `,form` inside brackets is evaluated, as in a backquote |
| `[things a b . ?rest]` | a tail variable, for predicates defined with `&rest` |
| `(ask [adult ?x] #'k)` | `?x` is also an ordinary Lisp variable inside the `ask` form |

Brackets and `?` are only special while Joshua syntax is on; `where-is-it?` is an ordinary symbol, and everything else reads as
usual. `joshua:read-joshua-form` reads one form with Joshua syntax from a string, which is how a program in another package can
use it: `(eval (joshua:read-joshua-form "[adult ?x]"))`.

## Predicates

A predicate must be defined before it is used:

```lisp
(define-predicate has-condition (person condition when))
(define-predicate things-to-pack (traveller &rest objects))
(define-predicate temperature-of (object temperature) (ltms:ltms-predicate-model))
```

The lambda list names the arguments; `&optional` and `&rest` are allowed and the number of arguments is checked each time a
predication is made. The optional models after it say how the predicate behaves:

* `(ltms:ltms-predicate-model)` gives the predicate a truth maintenance system (below);
* `ask-data-only-mixin`, `ask-rules-only-mixin`, `ask-questions-only-mixin`, `ask-data-and-rules-only-mixin`,
  `ask-data-and-questions-only-mixin` and `ask-rules-and-questions-only-mixin` restrict what `ask` consults for goals on the
  predicate (the database, the backward rules, the questions), as in the Reference Manual. Models are listed together:
  `(ltms:ltms-predicate-model ask-data-only-mixin)`.

`undefine-predicate` removes a definition; predications already built stay in the database. `:Show Joshua Predicates` lists the
definitions. A rule that uses an undefined predicate is rejected when it is defined, not when it first runs.

## The database

`tell` enters a predication and returns the object stored in the database and **T** when it is new. The stored object is not the
one you passed (it is the canonical copy, so a variant of an existing predication gives you that one, and **NIL**):

```lisp
(tell [has-eye-color Fred green])   ; [HAS-EYE-COLOR FRED GREEN], T
(tell [has-eye-color Fred green])   ; the same object, NIL
```

`[and ...]` enters each part; `[or ...]` cannot be told. A predication has one of four **truth values**:

| Value | Meaning |
|-------|---------|
| `joshua:*true*` | known to be true; listed under "True things" |
| `joshua:*false*` | known to be false ("False things") |
| `joshua:*unknown*` | in the database but without a reason to be believed; not seen by queries |
| `joshua:*contradictory*` | believed both true and false: transient, handled by the TMS |

Joshua does **not** assume that what it cannot prove is false: `[not [adult Mary]]` is a statement that you have to make, and
`ask` for it finds only what is known false.

Without a TMS the latest `tell` simply wins: telling `[not [loves Medea Jason]]` after `[loves Medea Jason]` changes the one
database object to false, and nothing that was deduced from the old truth value is revisited. With the LTMS model it is a
contradiction (below).

* `(untell object)` removes the stored predication. It takes the stored object (from `tell`, `ask`, `map-over-database-predications`),
  not a copy you type in. Telling it again is new, and forward rules run again.
* `(unjustify object)` without a TMS sets the truth value to unknown and leaves the object in the database; telling it again is
  not new.
* `(clear)` removes every predication; `(clear t t)` removes the rules and questions too.
* `(map-over-database-predications pattern #'fn)` calls `fn` on each stored predication that matches `pattern`:
  `(map-over-database-predications [has-condition ?p measles ?w] #'untell)`.
* `(show-database [pattern] [opposite-too])` prints the database or the part that matches.

## Asking

```lisp
(ask query continuation &key do-backward-rules do-questions)
```

`ask` finds the answers to `query` in the database first, then with backward rules (unless `:do-backward-rules nil`), then with
questions (only if `:do-questions t`). For each answer it calls `continuation` with one argument, the **backward support**:
a list whose first element is the instantiated query, the second its truth value, and the rest the derivation. The bindings of
the logic variables last until the continuation returns, so copy what you want to keep:

```lisp
(defun collect-answers ()
  (let ((answers nil))
    (ask [favorite-meal ?eater ?food]
         #'(lambda (s) (push (copy-object-if-necessary (ask-query s)) answers)))
    answers))
```

The accessors are `ask-query`, `ask-query-truth-value`, `ask-derivation` and `ask-database-predication` (valid when the answer came from
the database). Four ready-made continuations print answers:

| Continuation | Prints |
|--------------|--------|
| `print-query` | the instantiated query |
| `say-query` | the query through its `say` method |
| `print-query-results` | the answer and why it succeeded |
| `graph-query-results` | the same as an indented tree |

```
(ask [appropriate-treatment ?drug ?person sore-throat] #'print-query-results)
[APPROPRIATE-TREATMENT GARGLE-WITH-AMMONIA PRIMADONNA SORE-THROAT] succeeded
 It was derived from rule FIND-CURE
 [HAS-CONDITION PRIMADONNA SORE-THROAT TODAY] succeeded
 [HAS-CONDITION PRIMADONNA SORE-THROAT TODAY] was true in the database
 [EFFECTIVE-TREATMENT GARGLE-WITH-AMMONIA SORE-THROAT] succeeded
 [EFFECTIVE-TREATMENT GARGLE-WITH-AMMONIA SORE-THROAT] was true in the database
 [ALLERGIC PRIMADONNA GARGLE-WITH-AMMONIA] succeeded
 [ALLERGIC PRIMADONNA GARGLE-WITH-AMMONIA] was false in the database
```

The derivation is one of `(database-object)`, `(and support ...)`, `(or support)`, `((rule name) support ...)`,
`((question name) argument)` or `(known support)`, where each `support` is again `(query truth . derivation)`.

Queries can be compound. In `[and ...]` a variable shared by the parts must have the same value in all of them; `[or ...]`
treats each part on its own:

```lisp
(ask [and [author-of "Art of Love" ?author] [lived ?author ?century] [profession-of ?author ?profession]]
     #'(lambda (ignore) (format t "~%~A, a ~A ~A" ?author ?century ?profession)))
```

### Logic variables as Lisp variables

`ask`, `defrule`, `defquestion`, `with-unification`, `with-unbound-logic-variables` and `with-atomic-action` bind the logic
variables that appear in them, and inside such a form `?x` evaluates to the variable's value, or to the variable itself while it is
unbound (which you can test with `(typep ?x 'joshua:unbound-logic-variable)`). The scope is **lexical**: a nested `ask` that
mentions a variable of an enclosing one shares it, and a recursive function gets fresh variables on each call:

```lisp
(defun descendants (x)
  (let ((r nil))
    (ask [father ?c ,x] #'(lambda (s) (push ?c r) (setq r (append (descendants ?c) r))) :do-backward-rules nil)
    r))
```

Using `?x` outside every such form is an error. Quoted lists are not searched for variables: write `(list 'f ?x)`, not `'(f ?x)`.

### known and provable

`[known p]` succeeds when `p` or `[not p]` is known; `[provable p]` when `p` can be derived (and `[provable [not p]]` when its
falsity can). Their negations are the useful forms: `[not [known p]]` succeeds when neither `p` nor `[not p]` can be found, and
`[not [provable p]]` when `p` cannot be derived. They can be used in the conditions of backward rules.

## Rules

```lisp
(defrule name (:forward|:backward [:importance n] [:documentation "..."])
  if condition
  then conclusion)
```

`if` and `then` can come in either order. A rule's variables are fresh each time it runs. Redefining a rule with the same name
replaces it; `(undefrule name)` removes it (what it deduced stays); `:Show Joshua Rules` and `:Show Rule Definition name`
display rules.

### Forward rules

The `if` part is the trigger: a predication, or `[and ...]` / `[or ...]` of predications and Lisp forms. It is matched against the
database whenever a predication **becomes true or false** (a new fact, a changed truth value, or belief restored by the TMS).
When every part is satisfied the rule fires and its `then` part runs: each predication in it is told (with the rule and the facts that
caused it as justification), each Lisp form is evaluated.

```lisp
(defrule danger-sign (:forward)
  if [and [smoker ?person] [has-condition ?person hypertension today]]
  then [and [at-risk ?person]
            (format t "Suggest to ~S that smoking is dangerous to hypertensive persons" ?person)])
```

The order in which rules and facts are entered does not matter: a forward rule defined after the facts it needs fires for them at
once, and a fact told again that is already in the database is not new, so nothing fires. A rule can trigger other rules through the
facts it tells. Forward rules do not use backward rules to satisfy their triggers; a Lisp form in the trigger can `ask`.

A **procedural node** is a Lisp form among the conditions. It is evaluated when the patterns before it are matched; a non-NIL value
lets the match go on, NIL stops it, and a form that calls `(succeed)` lets it go on once for each call, which is how Lisp code
generates bindings.

```lisp
(defrule acceptable-price-rule (:forward)
  if [and [price-ceiling ?cash] [todays-price ?cost] (< ?cost ?cash)]
  then [acceptable-price ?cost])
```

`:support ?f` after a pattern binds `?f` to the database predication that matched it; `[not [p ...]]` matches facts known to be
false. `:importance` orders firing: rules without it run first, then the larger the number the sooner. `with-atomic-action`
makes a block of `tell`s and `untell`s one transaction for forward rules: nothing fires until the block ends, and then only for
matches that exist at that point.

### Backward rules

The `then` part is one predication and is the trigger: when a query matches it, the `if` part is solved, each predication in it by
an `ask` of its own, left to right, with backtracking. A rule can have several answers. Nothing is added to the database unless
your Lisp code `tell`s it. Lisp forms are allowed in the `if` part; `(succeed)` reports a solution and `(succeed info)` also
records `info` in the derivation.

```lisp
(defrule reading-list (:backward)
  if (typecase ?candidate
       (unbound-logic-variable (dolist (b *books*) (with-unification (unify ?candidate b) (succeed 'humor-101))))
       (otherwise (when (member ?candidate *books*) (succeed 'humor-101))))
  then [good-to-read ?candidate])
```

After a pattern, `:support ?f` binds `?f` to the backward support of that subgoal, and `:do-backward-rules nil` and
`:do-questions t` control the `ask` it makes. Rules are tried in order of `:importance`, then in the order they were defined, so
a recursive rule with a base case first behaves like the Prolog equivalent. There is no tabling: a left-recursive rule loops.

## Questions

A question lets `ask` obtain an answer from the user. It is used only with `:do-questions t`, after the database and the rules:

```lisp
(defquestion where-is-it? (:backward) [lost ?person ?object])

(ask [lost Desdemona handkerchief] #'print-query :do-questions t)
Is it true that "[LOST DESDEMONA HANDKERCHIEF]"? [default No]: yes
[LOST DESDEMONA HANDKERCHIEF]
```

The **default question** asks yes or no when the query has no variables, and when it has variables asks for values (one line per
variable, read as Lisp, a blank line when there are no more). It describes the predication with its `say` method. A question
with its own code:

```lisp
(defquestion check-if-valid-word (:backward)
  [valid-word ?word ?language]
  :code ((query truth-value continuation &optional ignore)
         (dolist (l '(english french))
           (with-unification (unify ?language l) (succeed (list :answered-by l))))))
```

The body behaves like a Lisp node in a rule: a non-NIL value succeeds once, NIL fails, and `(succeed)` may be called any number
of times, with an optional argument that is shown in `print-query-results`. Answers and prompts use `*query-io*`; bind
`joshua:*question-input*` and `joshua:*question-output*` to streams to script them (as `examples/joshua/car.lisp` and the
tests do). `undefquestion` removes a question.

## Unification

Pattern matching is **unification**: two predications match if values can be given to their variables to make them equal, and
a variable cannot be bound to a structure containing itself (the occurs check). Variables with the same name are the same
variable only inside one rule, query or `with-unification`.

* `(with-unification body...)` is the scope of the bindings made by `unify` inside it; when a `unify` fails, the form is left with
  NIL, and when it ends the bindings are undone.
* `(unify a b)` unifies two things (variables, lists, predications) and returns T.
* `(variant a b)` is true when they are equal apart from the names of their variables. `tell` uses it to recognize a predication
  already in the database.
* `(with-unbound-logic-variables (?x ?y) body...)` binds fresh variables.
* `(different-objects a b)` is NIL when the two are `eql` or either is an unbound variable.
* `(succeed [info])` continues the computation from Lisp code in a rule or question.

## Truth maintenance

A predicate defined with `(ltms:ltms-predicate-model)` keeps a **justification** for each belief:

* a **premise** is a belief the TMS never retracts by itself; this is the default for a `tell` outside a rule;
* an **assumption** is a belief it may retract to resolve a contradiction: `(tell [p] :justification :assumption)`;
* any other symbol is a primitive justification treated as an assumption, and `:none` records the predication without believing it;
* a **rule** justification is made when a forward rule tells a predication: it depends on the rule and the facts that fired it.

A predication can have several justifications, each given by a `tell` or a rule firing; it stays believed while one is valid. The one
in use is the **current support**. `(tell p :justification (mnemonic (antecedent ...)))` and `(justify object truth mnemonic
antecedents)` give a justification that depends on other stored predications.

```lisp
(explain object [stream] [depth])    ; the chain of justifications down to premises and assumptions
(support object [predicate])          ; the primitive justifications the belief rests on
(unjustify object)                    ; remove the current support, which must be primitive
(graph-tms-support object)            ; the same as explain, drawn as a tree
```

```
[IS-A STRETCH CHEETAH] is true
 It was derived from rule CHEETAH
  [HAS STRETCH DARK-SPOTS] is true
   It is an :ASSUMPTION
  [IS-A STRETCH CARNIVORE] is true
   It was derived from rule CARNIVORE-1
    ...
```

Removing a belief removes what depended on it: when `unjustify` removes the last valid support of `[has stretch dark-spots]`,
`[is-a stretch cheetah]` becomes unknown, and facts that can still be derived another way stay. Support that only goes in circles is
not enough: if `b` and `c` justify each other, they do not hold each other up once `a` is gone. Beliefs that return when their
support does make forward rules fire again.

### Contradictions

Telling `[not p]` while `p` is believed (or a rule deriving it) makes the TMS look at the **primitive support** of both sides:

* if it contains exactly one assumption, that assumption is retracted and the new fact stands;
* if it contains several assumptions, the condition `joshua:tms-contradiction` is signalled, and one of the assumptions may be
  retracted;
* if it contains only premises the condition `joshua:tms-hard-contradiction` is signalled, and one of the premises must go.

Both conditions are subtypes of `joshua:joshua-contradiction`. Its `joshua-contradiction-culprits` are the justifications that may
be retracted, as `(object . justification)` pairs, and the restart `joshua:unjustify-culprit` retracts one of them. If the condition is
not handled, the new fact is taken out again, so the database is never left contradictory. The other accessors of the manual are
`tms-contradiction-contradictory-predication`, `-support`, `-premises` and `-non-premises`.

```lisp
(handler-bind ((joshua:joshua-contradiction
                 (lambda (c) (invoke-restart 'joshua:unjustify-culprit (first (joshua:joshua-contradiction-culprits c))))))
  (tell [not [has-condition john pneumonia today]]))
```

For programs that decide the same way every time, bind **`joshua:*contradiction-policy*`**: `:retract-new` retracts the most recent
culprit, `:retract-old` the oldest, or a function of the list of culprits returning the one to retract.

## SAY

`say` prints the meaning of a predication in words. Give a predicate a method with `define-predicate-method`:

```lisp
(define-predicate-method (say favorite-meal) (&optional (stream *standard-output*))
  (with-statement-destructured (eater food) self
    (format stream "The favorite meal of ~A is ~A" eater food)))

(say [favorite-meal monkeys bananas])      ; The favorite meal of MONKEYS is BANANAS
(format t "Is it true that: ~/joshua:format-say/?" [favorite-meal spiders flies])
```

`with-statement-destructured` binds variables to the arguments of the predication (`self`). `say-query` and the default question use
the method; without one `say` prints the predication.

## Tracing

`:Enable Joshua Tracing` followed by `predications`, `forward rules`, `backward rules`, `TMS operations`, `questions` or `all` turns
on messages as things happen; `:Disable Joshua Tracing`, `:Reset Joshua Tracing` and `:Show Joshua Tracing` turn it off and show it.

```
Firing forward rule BFC on [FAVORITE-MEAL2 RED-HERRING WORM]
Firing forward rule BFC on [FAVORITE-MEAL2 WORM ALGAE]
| Firing forward rule TFC on [HIFC WORM ALGAE] [FAVORITE-MEAL2 RED-HERRING WORM]
```

Forward rule firings caused by other firings are indented. A backward rule shows four events: *Trying*, *Succeeding from*,
*Retrying* (looking for another answer) and *Failing*.

## Commands

| Command | Does |
|---------|------|
| `:Set Lisp Context Joshua` | the package `JOSHUA-USER` and Joshua syntax |
| `:Show Joshua Database [pattern] [opposite too]` | the true and false things, optionally only those matching a pattern |
| `:Clear Joshua Database [pattern \| All \| None] [rules]` | untell what matches (or everything); `yes` for the second argument removes the rules |
| `:Show Joshua Predicates`, `:Show Joshua Rules` | the definitions |
| `:Show Rule Definition name` | one rule as written |
| `:Explain Predication pattern` | `explain` for each stored predication that matches |
| `:Enable`, `:Disable`, `:Reset`, `:Show Joshua Tracing` | tracing |

Lisp code can run a command with `(cp:execute-command "Show Joshua Database")`.

## The Object Facility

Much of what is worth saying is object-attribute-value: *the voltage at node 22 is 27.2*. The Object Facility keeps such facts in
**objects** with **slots**, and still lets rules and `ask` see them as predications. An object type is defined with
`define-object-type`, an object made with `make-object`, and a slot's value is the second argument of `value-of`:

```lisp
(define-object-type resistor :slots (current voltage resistance))
(make-object resistor :name r1)

(tell [value-of (r1 voltage) 10])
(ask [value-of (r1 voltage) ?v] #'print-query)       ; [VALUE-OF (R1 VOLTAGE) 10]
(slot-value-of 'r1 'voltage)                          ; 10   (and (voltage r1), see below)
(ask [object-type-of ?thing resistor] #'print-query)  ; every resistor
```

The first argument of `value-of` is a **path**: a list of names that starts with a top-level object and goes through its parts to a
slot, such as `(r1 voltage)` or `(wf-1 receiving stock)`. A path whose object is a logic variable, `(?r voltage)`, finds all the
objects with that slot (when it contains variables a path has the form `(?object slot)`). `make-object` takes a type and a name
as written (a symbol is not evaluated, any other form is) and returns the object; unnamed objects get a generated name. Objects
print as `#<RESISTOR (R1)>`, slots as their path.

`object-type-of` and `part-of` are **ask-only**: `[object-type-of ?o type]` is true of an object for its own type and every type it
includes, `[part-of ?part ?whole]` for the direct parts of an object. Telling them is an error.

### Rules about objects

A rule that mentions a slot should also mention the type of the object (Ohm's law applies to resistors, not to everything with a
`current`):

```lisp
(defrule ohm (:forward)
  if [and [object-type-of ?r resistor] [value-of (?r current) ?i] [value-of (?r resistance) ?res]]
  then [value-of (?r voltage) ,(* ?i ?res)])
```

For a question about slots, `:context [object-type-of ?r resistor]` after the trigger documents the same thing and is accepted.

### define-object-type

```lisp
(define-object-type name
  :slots (slot | (slot option value ...) ...)
  :included-object-types (type ...)
  :parts ((role type) ...)
  :equalities ((path path) ...)
  :other-instance-variables (name | (name form) ...)
  :initializations (form ...))
```

* **Included types.** An object has the slots, parts, equalities and initializations of the types it includes, and
  `[object-type-of ...]` is true for each of them, so a rule written for `two-terminal-device` serves resistors, capacitors and
  inductors alike.
* **Parts.** `:parts ((receiving warehouse) (production milling-machine))` makes every object of the type create those parts, named
  by their roles. A path can name a part by its role or its type: `(wf-1 receiving stock)`, `(wf-1 milling-machine thing-milled)`.
* **Slot options.** `:initform form` tells an initial value when an object is made. Slots are **single-valued** by default: telling
  a new value makes the old one false (with the TMS it is a contradiction, below). `:set-valued t` keeps all values.
  `:truth-maintenance t` puts the slot's values under the LTMS: use **`ltms:value-of`** for it (`value-of` is an error for such a
  slot, and the other way round). `:attached-actions t` allows `add-action`; `:object-notifying t` calls the object's method when
  the value changes.
* **Equalities.** `:equalities` lists pairs of paths, relative to the object, whose slots always have the same value: when one
  becomes known the other gets it, in both directions, also for values that were there first. The value is justified by the other
  one, so with `:truth-maintenance` it goes when its source goes. `[equated path path]` (or `ltms:equated`) makes the same link
  between any two slots at run time.
* **Other instance variables and initializations.** `:other-instance-variables` adds variables that are not slots, read and set with
  `(object-instance-variable object 'name)`; `:initializations` are forms run, with `self` bound to the new object, when it has been
  made, after the slots and parts exist:
  `:initializations ((tell [value-of (,self output) nil]))`. (`,self` inside brackets and nested lists is evaluated.)
  `:other-flavors` is accepted and ignored.

Each slot name also becomes an **accessor function** when no function of that name exists and the name is not a symbol of the
`COMMON-LISP` package (a slot called `size` or `status` may be one: use `slot-value-of` for those): `(voltage r1)`. This stands in for the
manual's `(r1 voltage)`, which in Genera is a Flavors instance-variable reference.

### Attached actions and methods

```lisp
(define-object-type adder :slots ((sum :attached-actions t) (status :object-notifying t)))

(add-action '(adder-22 sum)
            #'(lambda (slot value predication previous-truth)
                (format t "~&~S is ~S (~A)" slot value (predication-truth-value predication))))
(remove-action '(adder-22 sum))

(define-object-method ((setf status) adder) (value predication)
  (when (eq value :broken) (sound-the-alarm self)))
```

An action is a function called for its side effect whenever the slot gets a new value or loses one (the truth value of the
predication tells which, and the previous one is passed too). `add-action` takes an optional name (default `:action`) so that a slot
can have several, and `remove-action` removes one by name. A method defined with `define-object-method` is called for every
object of the type (or of a type including it), with the value and the predication, when a slot declared `:object-notifying` changes.

`:Show Joshua Objects` (or `(show-objects)`) lists the objects with their slots and values. The other functions are `find-object`,
`object-name`, `object-type-name`, `objectp`, `slotp`, `fetch-slot` (path to slot), `resolve-path`, `slot-current-value`,
`slot-current-predication`, `slot-my-object`, `map-over-objects` and `map-over-slots-of-object`. `examples/joshua/circuit.lisp` is the
manual's voltage divider:

```
Voltage across resistor-1: 5
Voltage across resistor-2: 15
The divider's output voltage: 20
```

## Reference

Everything is exported from the `JOSHUA` package (and `JOSHUA-USER` uses it). The models are named in the `LTMS` package.

| Symbol | |
|--------|--|
| `define-predicate`, `undefine-predicate` | predicates |
| `tell`, `untell`, `clear`, `ask`, `map-over-database-predications` | the database |
| `defrule`, `undefrule`, `defquestion`, `undefquestion` | rules and questions |
| `succeed`, `unify`, `with-unification`, `with-unbound-logic-variables`, `variant`, `different-objects` | unification and Lisp code in rules |
| `make-predication`, `predicationp`, `predication-predicate`, `predication-statement`, `predication-truth-value` | predications |
| `ask-query`, `ask-query-truth-value`, `ask-derivation`, `ask-database-predication`, `copy-object-if-necessary` | backward support |
| `print-query`, `say-query`, `print-query-results`, `graph-query-results` | continuations |
| `say`, `format-say`, `define-predicate-method`, `with-statement-destructured` | words |
| `explain`, `graph-tms-support`, `support`, `unjustify`, `justify`, `destructure-justification` | the TMS |
| `with-atomic-action` | forward rules and transactions |
| `*true*`, `*false*`, `*unknown*`, `*contradictory*` | truth values |
| `joshua-contradiction`, `tms-contradiction`, `tms-hard-contradiction`, `unjustify-culprit`, `*contradiction-policy*` | contradictions |
| `enable-syntax`, `disable-syntax`, `enter`, `read-joshua-form` | syntax and context |
| `define-object-type`, `make-object`, `define-object-method`, `value-of`, `object-type-of`, `part-of`, `equated` (also in `ltms`) | objects |
| `add-action`, `remove-action`, `slot-value-of`, `fetch-slot`, `find-object`, `object-instance-variable`, `show-objects`, ... | objects |
| `show-database`, `show-predicates`, `show-rules`, `enable-tracing`, `disable-tracing`, `reset-tracing`, `reset` | displays and housekeeping |

`(joshua:reset)` forgets everything: predications, rules, questions and predicate definitions. The examples are in
`examples/18-joshua.lisp` and `examples/joshua/` (forward chaining with explanation, backward rules, questions and contradictions),
the tests in `tests/lisp/joshua-tests.lisp`, and the design in `docs/design/joshua.md`.

## Differences from Symbolics Joshua

* **Not implemented:** user-defined predicate models
  (`define-predicate-model`) and the modelling protocol of the Reference Manual (storage, trigger indexing and rule compiler
  customization), metering, other TMSs than the LTMS, `:destructure-into-instance-variables` (accepted and ignored), and
  presentation types.
* **Environment:** there is no Zmacs Joshua mode, Show Joshua commands print text rather than mouse-sensitive displays, and the graph
  functions draw text trees. Rules are shown by `:Show Rule Definition`, and `Kill Definition` is `undefrule`.
* **Objects** are structures, not Flavors instances: `:other-flavors` is ignored, the accessor `(r1 voltage)` is `(voltage r1)` or
  `(slot-value-of 'r1 'voltage)`, `(defmethod ((setf status) adder) ...)` is `define-object-method`, and a path with logic variables
  must have the form `(?object slot)`. `part-of` finds direct parts only, and the manual's rule that a rule with `value-of` must
  mention `object-type-of` is advice, not checked.
* **Truth values** are the keywords `:true`, `:false`, `:unknown` and `:contradictory`, not numbers.
* **`tell`, `untell` and the other protocol functions are ordinary functions**; only the forms that bind logic variables are macros.
* **Implementation:** the database is a hash-indexed store, not a discrimination net, and forward rules join a new fact with the
  database when it arrives rather than keeping a Rete network. The observable behaviour (what fires, in which order, with which
  justifications) follows the manual; two forward rules of equal importance fire in the order their triggers were completed.
* The equivalence sign (the manual prints logic variables as a symbol before the name) is not recognized; write `?`.
* Backward chaining recurses on the Lisp stack, so chains of some thousands of subgoals are the practical limit.
