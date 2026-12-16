# Joshua: Rules and Reasoning

*In this chapter you will learn to build expert systems with Joshua, the rule-based shell that Symbolics sold for Genera and that NeoGenera re-implements. You will store facts as predications, derive new facts with forward and backward rules, let the system question its user, and keep track of why each belief is held so that it can be withdrawn cleanly. Along the way you will build three complete systems: a troubleshooting consultant for a laboratory technique, a parts configurator, and a network monitor that reasons under contradictory evidence. You will also meet the Object Facility, and the package pitfalls that catch nearly everyone the first time.*

## What Joshua is, and what it is not

Most programs you write are procedural: you decide the order of the steps. A rule-based system turns that around. You state what is true about the world (facts) and what follows from what (rules), and an inference engine works out the consequences. When the knowledge changes, you change the facts or rules rather than rewriting control flow. That is attractive for problems where the knowledge is large, changes often, and is best written down by a domain expert: diagnosis, configuration, classification, scheduling, policy checking.

Joshua's pieces are these.

* **Predications** are the facts: `[adult John]`, `[has-condition John measles today]`. They are Lisp objects, not strings, and they live in a **database**.
* **Forward rules** fire when new facts arrive and add the facts that follow from them ("data-driven" reasoning).
* **Backward rules** are used when you *ask* a question that is not in the database; they work out the answer on demand ("goal-driven" reasoning).
* **Questions** let a backward search turn to the user when it runs out of ways to find something out.
* A **truth maintenance system** (the LTMS) remembers *why* every derived fact is believed, so that when a premise is withdrawn everything that rested on it is withdrawn too, and so that contradictions can be detected and resolved.
* The **Object Facility** adds objects with slots on top of the same machinery, so that "the voltage at node 22 is 27.2" is both a slot of an object and a predication that rules can match.

Two properties distinguish Joshua from Prolog, which you may know from the Prolog Tool Kit. First, Joshua has **forward chaining** as a first-class mode, with truth maintenance. Second, it does **not** assume a closed world. In Prolog, anything that cannot be proved is treated as false. In Joshua, a predication is true, false, or simply *unknown*: `[not [adult Mary]]` is a statement you have to make, and asking for it finds only what has been declared false. The practical consequence is that "I have no evidence either way" is a state your system can represent and reason about, which is exactly what you need when a diagnosis depends on tests that have not been done yet.

> **Note.** NeoGenera's Joshua follows the *User's Guide to Basic Joshua* and the rule, question and TMS parts of the *Joshua Reference Manual*. It does not implement user-defined predicate models or the modelling protocol, metering, or any truth maintenance system other than the LTMS. The built-in manual (`:doc joshua-manual`) lists the differences at its end.

## Getting started: contexts and packages

Joshua has its own reader syntax: a predication is written in square brackets and a logic variable begins with a question mark. That syntax is not on by default, because `[` and `?` mean nothing special in ordinary Lisp. There are two ways to turn it on.

**In the Listener**, type this command on a line of its own before anything else:

```text
:Set Lisp Context Joshua
```

The Listener answers `Joshua context: package JOSHUA-USER` and its prompt becomes `JOSHUA-USER>`. From then on you can type predications and rules directly.

**In a file**, begin with two forms:

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
```

The syntax then lasts to the end of that file. `load` rebinds the readtable, so each file that uses brackets must switch the syntax on for itself, and a file you `load` from the Listener will not leave the syntax enabled behind it. Every example in this chapter begins with those two lines, followed by `(reset)`, which forgets all predicates, rules, questions and facts so that each file starts from a clean slate.

> **Tip.** Every example in this chapter was run as a file loaded into a fresh system, so the outputs you see are real; where I trim an output I say so. When you experiment interactively, type `(reset)` first whenever a session has accumulated rules and facts you no longer want, and remember that rules and facts told earlier keep firing on whatever you tell next.

Without the context command, nothing works from `CL-USER`: `tell` and `define-predicate` are not visible there, and `[adult John]` reads as an odd-looking symbol. If you must use Joshua from code in another package, `joshua:read-joshua-form` reads one form with Joshua syntax from a string, and `eval` runs it:

```lisp
(eval (joshua:read-joshua-form "[adult ?x]"))
```

The package pitfalls are important enough that they get their own section near the end of the chapter. For now, work in `JOSHUA-USER`.

## A first session

Let us start with the smallest useful program. Predicates must be declared before use, which lets Joshua check the number of arguments every time a predication is made.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate has-eye-color (person color))
(define-predicate adult (person))

(print (multiple-value-list (tell [has-eye-color Fred green])))
(print (multiple-value-list (tell [has-eye-color Fred green])))
(tell [not [has-eye-color Jane green]])
(tell [adult Fred]) (tell [adult John]) (tell [adult Rose])
(ask [adult ?person] #'print-query)
(show-database)
```

```text
([HAS-EYE-COLOR FRED GREEN] T)
([HAS-EYE-COLOR FRED GREEN] NIL)
[ADULT ROSE]
[ADULT JOHN]
[ADULT FRED]
True things
   [HAS-EYE-COLOR FRED GREEN]
   [ADULT FRED]
   [ADULT JOHN]
   [ADULT ROSE]
False things
   [HAS-EYE-COLOR JANE GREEN]
```

Several things are worth noticing.

`tell` returns two values: the predication as stored in the database, and `T` if it was new. The second `tell` of the same fact returns `NIL`. This matters later, because forward rules fire only for *new* facts. The stored object is the database's canonical copy, not the one you passed in, a distinction that becomes important when you want to `untell` something.

Symbols inside brackets are constants. You never quote them and they are never evaluated: `Fred` and `green` are just names. Names are not case sensitive, and they print in upper case.

`ask` takes a query and a **continuation**: a function called once for each answer. `print-query` is a ready-made continuation that prints the instantiated query. Notice that the answers come out newest first, while `show-database` lists oldest first.

Finally, `ask` for `[has-eye-color Jane ?c]` would find nothing, even though we told the system that Jane's eyes are *not* green. The false fact has the opposite polarity, and a query for the true version does not match it. Asking `[not [has-eye-color Jane ?c]]` finds it.

### Logic variables are also Lisp variables

The most unusual feature of Joshua's syntax is that the logic variables of an `ask` can be used in the continuation as if they were ordinary Lisp variables:

```lisp
(ask [adult ?p] #'(lambda (ignore) (format t "~%  ~A is an adult." ?p)))
```

```text
  ROSE is an adult.
  JOHN is an adult.
  FRED is an adult.
```

Inside `ask`, `defrule`, `defquestion`, `with-unification`, `with-unbound-logic-variables` and `with-atomic-action`, the expression `?p` evaluates to the variable's value, or to the unbound variable object itself if it has no value yet. The scope is **lexical**: a nested `ask` that mentions a variable of an enclosing one shares it, and a recursive function gets fresh variables on every call. That last property is what makes this function work:

```lisp
(define-predicate father (child dad))
(tell [and [father bob tom] [father ann tom] [father jim bob] [father pat bob] [father kit jim]])

(defun descendants (x)
  (let ((r nil))
    (ask [father ?c ,x]
         #'(lambda (s) (declare (ignore s))
             (push ?c r)
             (setq r (append (descendants ?c) r)))
         :do-backward-rules nil)
    r))

(print (descendants 'tom))
```

```text
(KIT JIM PAT BOB ANN)
```

Two other details are packed into that example. The comma in `[father ?c ,x]` evaluates `x` in the Lisp function and splices the value into the predication, exactly like a backquote; without the comma, `x` would be a constant named `X`. And `:do-backward-rules nil` restricts the `ask` to stored facts, which avoids needless rule search in a function that only wants the database.

> **Gotcha.** The bindings of the logic variables last only until the continuation returns. If you want to keep an answer, copy it: `?p` holds a symbol and is safe to push, but the query object delivered to the continuation shares structure with the search. Use `(copy-object-if-necessary (ask-query s))` to keep a predication, as in the `collect-answers` pattern shown later. Also, quoted lists are not searched for variables: write `(list 'f ?x)`, not `'(f ?x)`. And using `?x` outside every form that binds it is an error:

```text
The logic variable ?X is used outside any Joshua construct that binds it (ask, defrule, with-unification ...)
```

## The syntax at a glance

| You write | It means |
|-----------|----------|
| `[adult John]` | the predicate `adult` with the argument `john` |
| `[not [adult John]]` | the same predication known to be **false** |
| `[and p1 p2 ...]`, `[or p1 p2 ...]` | compound predications: for `ask` and rules, and (`and` only) for `tell` |
| `?x`, `?person` | a logic variable; names are not case sensitive |
| `?` | an anonymous variable; every `?` is a different one, so `[father ? tom]` matches any child |
| `,form` | evaluate `form` and insert the value, as in a backquote |
| `[things a b . ?rest]` | a tail variable, for predicates defined with `&rest` |

Brackets and `?` are special only while Joshua syntax is enabled. `where-is-it?` is an ordinary symbol, because a question mark in the middle of a name does not make a variable.

Compound queries behave as you would hope. In `[and ...]`, a variable shared by several parts must have the same value in all of them. A `[or ...]` query tries each part on its own, and the answer is delivered as the whole `or` with the matched part instantiated, which looks odd the first time:

```lisp
(define-predicate male (p))
(tell [and [male tom] [male jim]])
(ask [or [male ?x] [father ?x tom]] #'print-query)
```

```text
[OR [MALE JIM] [FATHER JIM TOM]]
[OR [MALE TOM] [FATHER TOM TOM]]
[OR [MALE ANN] [FATHER ANN TOM]]
[OR [MALE BOB] [FATHER BOB TOM]]
```

Each line is one solution. The first two come from the `male` disjunct (the variable `?x` is shared by both disjuncts, so the other part is shown with the same binding), and the last two from `father`. If you want the bindings only, use the logic variables in the continuation, as in the first section.

## Predicates, truth values and the database

### Defining predicates

```lisp
(define-predicate has-condition (person condition when))
(define-predicate things-to-pack (traveller &rest objects))
(define-predicate temperature-of (object temperature) (ltms:ltms-predicate-model))
```

The lambda list names the arguments; `&optional` and `&rest` are allowed, and the argument count is checked on every predication you build. A definition may be followed by **models**, which say how the predicate behaves. `(ltms:ltms-predicate-model)` gives the predicate a truth maintenance system, and we use it heavily below. Six further models restrict what `ask` consults for a predicate: `ask-data-only-mixin`, `ask-rules-only-mixin`, `ask-questions-only-mixin` and the three combinations of two. You can list several models together, for example `(ltms:ltms-predicate-model ask-data-only-mixin)`.

A rule that mentions an undefined predicate is rejected when the rule is defined, not when it first runs, which catches typos early:

```text
BAR is not a defined Joshua predicate: use define-predicate before the rules that use it
```

Likewise, `(tell [foo 1 2])` for a one-argument predicate signals "The predicate FOO takes 1 argument, but 2 arguments were given". `:Show Joshua Predicates` lists definitions.

### Four truth values

Every predication in the database has one of four truth values:

| Value | Meaning |
|-------|---------|
| `joshua:*true*` | known to be true |
| `joshua:*false*` | known to be false |
| `joshua:*unknown*` | in the database, but with no reason to be believed; invisible to queries |
| `joshua:*contradictory*` | believed both true and false; transient, resolved by the TMS |

(In this implementation the values themselves are the keywords `:true`, `:false`, `:unknown` and `:contradictory`; that is what `predication-truth-value` returns.)

Without a truth maintenance system the latest `tell` simply wins. If you tell `[loves Medea Jason]` and later `[not [loves Medea Jason]]`, the one database object flips from true to false, and nothing that was deduced from the old value is revisited. That is a good reason to give predicates that take part in inference chains the LTMS model, as we do in the second half of this chapter.

### Changing the database

* `(untell object)` removes a stored predication. It takes the **stored object**, the one returned by `tell` or delivered by `ask` or `map-over-database-predications`, not a copy you type in. After an `untell`, telling the fact again is new, and forward rules run again.
* `(map-over-database-predications pattern #'fn)` calls `fn` on each stored predication matching `pattern`. Combined with `#'untell` it is the idiom for "forget everything about this": `(map-over-database-predications [has-condition ?p measles ?w] #'untell)`.
* `(unjustify object)` without a TMS sets the truth value to unknown and leaves the object in the database.
* `(clear)` removes every predication; `(clear t t)` removes rules and questions too. `(reset)` removes predicate definitions as well.
* `(show-database [pattern] [opposite-too])` prints the database or the part that matches.

Two helper functions are used by the shipped examples although the manual does not list them: `(matching-predications pattern)` returns the stored objects that match, and `(database-objects)` returns them all. They are convenient in scripts, and I use them below for small test helpers.

## Asking

```lisp
(ask query continuation &key do-backward-rules do-questions)
```

`ask` looks for answers in the database first, then through backward rules (unless `:do-backward-rules nil`), then through questions (only if `:do-questions t`). For every answer it calls the continuation with one argument, the **backward support**: a list whose first element is the instantiated query, the second its truth value, and the rest the derivation. The accessors are `ask-query`, `ask-query-truth-value`, `ask-derivation` and `ask-database-predication`.

Four ready-made continuations are provided.

| Continuation | Prints |
|--------------|--------|
| `print-query` | the instantiated query |
| `say-query` | the query rendered through its `say` method (below) |
| `print-query-results` | the answer and why it succeeded |
| `graph-query-results` | the same explanation, as an indented tree |

To keep answers rather than print them, collect them. The `copy-object-if-necessary` call matters, because the query object is reused as the search backtracks:

```lisp
(defun collect-answers ()
  (let ((answers nil))
    (ask [adult ?e]
         #'(lambda (s) (push (copy-object-if-necessary (ask-query s)) answers)))
    answers))
```

Calling it after the earlier session returns `([ADULT FRED] [ADULT JOHN] [ADULT ROSE])`.

### known and provable

Two modal wrappers let a rule talk about the state of knowledge itself. `[known p]` succeeds when `p` or `[not p]` is recorded; `[provable p]` succeeds when `p` can be derived. Their negations are the useful forms:

* `[not [known p]]` succeeds when the system can find neither `p` nor `[not p]`: "we do not know".
* `[not [provable p]]` succeeds when `p` cannot be derived.

Because Joshua does not assume a closed world, these are how you write the closest thing to negation as failure, deliberately and visibly. Here is a classic: a bird flies unless it is *known* to be a penguin.

```lisp
(define-predicate bird (x)) (define-predicate flies (x)) (define-predicate penguin (x))
(defrule flies-rule (:backward)
  if [and [bird ?x] [not [known [penguin ?x]]]]
  then [flies ?x])
(tell [and [bird tweety] [bird pingu] [penguin pingu]])
(ask [flies ?x] #'print-query)
```

```text
[FLIES TWEETY]
```

Note the difference from a closed-world system. If we had never mentioned whether Pingu was a penguin, `[not [known [penguin pingu]]]` would succeed and Pingu would fly. The rule says "unless we know otherwise", and that is a statement about our knowledge, which is the honest reading of that sentence.

## Backward rules

A backward rule has one predication in its `then` part, the **trigger**. When a query matches the trigger, Joshua solves the `if` part, one conjunct at a time from left to right, backtracking over alternatives. Nothing is added to the database unless your own Lisp code tells it. The syntax is

```lisp
(defrule name (:forward-or-:backward [:importance n] [:documentation "..."])
  if condition
  then conclusion)
```

and `if` and `then` may come in either order. Here is the family example from the shipped `examples/joshua/family.lisp`, trimmed:

```lisp
(define-predicate parent (parent child))
(define-predicate ancestor (ancestor descendant))

(defrule ancestor-1 (:backward) if [parent ?a ?d] then [ancestor ?a ?d])
(defrule ancestor-2 (:backward)
  if [and [parent ?a ?x] [ancestor ?x ?d]]
  then [ancestor ?a ?d])

(tell [and [parent tom bob] [parent tom liz] [parent bob ann] [parent bob pat] [parent pat jim]])
(ask [ancestor tom jim] #'print-query-results)
```

```text
[ANCESTOR TOM JIM] succeeded
 It was derived from rule ANCESTOR-2
 [PARENT TOM BOB] succeeded
 [PARENT TOM BOB] was true in the database
 [ANCESTOR BOB JIM] succeeded
  It was derived from rule ANCESTOR-2
  [PARENT BOB PAT] succeeded
  [PARENT BOB PAT] was true in the database
  [ANCESTOR PAT JIM] succeeded
   It was derived from rule ANCESTOR-1
   [PARENT PAT JIM] succeeded
   [PARENT PAT JIM] was true in the database
```

That is the system explaining itself. Every line is a subgoal, indented by the depth of the rule that spawned it. `graph-query-results` draws the same thing as a tree:

```text
[GRANDFATHER TOM SAM]
|-- <rule PATERNAL-GRANDFATHER>
|-- [FATHER TOM BOB]
|   `-- (true in the database)
`-- [FATHER BOB SAM]
    `-- (true in the database)
```

### Order matters, and so does recursion

Rules for one predicate are tried in order of `:importance`, then in the order they were defined. So a recursive rule with its base case first behaves like the equivalent Prolog program. There is **no tabling**: a left-recursive rule, one whose first subgoal is the very predicate it concludes, loops. Here is what happens if you put the "bad" rule first:

```lisp
(define-predicate edge (a b)) (define-predicate path (a b))
(defrule path-bad (:backward) if [and [path ?a ?x] [edge ?x ?b]] then [path ?a ?b])
(defrule path-base (:backward) if [edge ?a ?b] then [path ?a ?b])
(tell [edge a b])
(handler-case (ask [path a ?z] #'print-query)
  (error (e) (format t "ERROR: ~A~%" e)))
```

```text
ERROR: Control stack exhausted (evaluator depth)
```

Chasing the recursion into the stack is how backward chaining is implemented, so chains of some thousands of subgoals are the practical limit. The fix is to make the recursive call come after a subgoal that consumes data, which is right recursion:

```lisp
(undefrule path-bad)
(defrule path-step (:backward) if [and [edge ?a ?x] [path ?x ?b]] then [path ?a ?b])
(tell [and [edge b c] [edge c d]])
(ask [path a ?z] #'print-query)
```

```text
[PATH A B]
[PATH A C]
[PATH A D]
```

### Lisp code in a rule

An `if` part may contain arbitrary Lisp forms between predications. A form is evaluated when the patterns before it have matched. A non-NIL value lets the match continue once; NIL stops it. A form that calls `(succeed)` continues once for each call, which is how Lisp code *generates* bindings, and `(succeed info)` also records `info` in the derivation, so that it shows up in `print-query-results`. We will use this in the configuration example below. The idiom for generating bindings from Lisp is

```lisp
(with-unification (unify ?candidate value) (succeed))
```

`with-unification` is the scope of the bindings made by `unify`: when the body ends, the bindings are undone, so each `succeed` happens under a different binding.

> **Gotcha.** The unify-and-succeed idiom is the only way to bind a variable from Lisp. Simply `setq`-ing `?x` does nothing useful. If you want a rule to conclude a computed value, either generate it with `unify`/`succeed` as above, or (in a forward rule) use a comma in the conclusion: `then [value-of (?r voltage) ,(* ?i ?res)]`.

