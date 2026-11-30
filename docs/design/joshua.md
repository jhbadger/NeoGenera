# Joshua

Status: implemented in `lisp/joshua/`. User documentation: `docs/manual/joshua-manual.md` (`:doc joshua-manual`).

Joshua is Symbolics' expert-system shell: predications in a database, forward and backward rules, questions, and a truth
maintenance system. This implementation covers the language of the *User's Guide to Basic Joshua* plus the rule, question and TMS
parts of the *Joshua Reference Manual* (conditions, `:support`, `:do-backward-rules`, `with-atomic-action`, the ask-restricting
predicate models). It also implements the Object Facility (chapter 8 of the Reference Manual). It does not implement the modelling protocols (see the end of
the manual).

Like the Prolog Tool Kit, Joshua is written in Lisp over Lisp data, but unlike Prolog it needs no machine of its own: backward
chaining is ordinary recursion in success-continuation style, and forward chaining is a join over the database. All internal names
carry a `jo-` / `%jo-` prefix because everything lives in package `CL` (an unprefixed `tell` would be visible in CL-USER); the public
names are aliases exported from the `JOSHUA` package, built the way `PROLOG` is.

| File | Contents |
|---|---|
| `00-jo-terms.lisp` | conditions, truth values, logic variables and the trail, unification, `variant`, predications, predicate definitions, templates, the reader syntax, the macro-time variable walker, `%pred` |
| `10-jo-database.lisp` | the store (per-predicate lists, a ground hash, a first-argument index), `tell`, `untell`, `clear`, truth values, tracing hooks, `show-database` |
| `20-jo-rules.lisp` | rule and question parsing and definition, the forward agenda, backward chaining, modal predicates, questions, `ask`, `with-unification`, atomic actions |
| `30-jo-tms.lisp` | the LTMS: justifications, propagation, retraction, contradictions, `explain`, `support`, `unjustify` |
| `50-jo-objects.lisp` | the Object Facility: object types, objects, slots, paths, `value-of`, `object-type-of`, `part-of`, `equated`, equalities, attached actions |
| `40-jo-toolkit.lisp` | `say`, the convenience continuations, tracing, displays, Listener commands, the `JOSHUA`, `LTMS`, `JOSHUA-USER` and `CP` packages |

## Logic variables and syntax

`[p a ?x ,(f)]` reads as `(%pred (p a (%jv "?X") (%comma (f))))` and `?x` as `(%jv "?X")` (`?` alone is `(%ja)`) in a separate readtable
(`jo-enable-syntax`; `load` rebinds `*readtable*`, so a file can switch the syntax on for itself). Nothing is evaluated at read time.

A *binder macro* (`ask`, `defrule`, `defquestion`, `with-unification`, `with-unbound-logic-variables`, `with-atomic-action`) collects
the markers in its whole text, wraps the body in a `let` of fresh variables (uninterned symbols) and replaces each marker by
`(%jo-val var)`, a dereference. Macros expand outside in, so by the time an inner binder expands, the variables of the outer ones
have already been replaced: the inner binder only sees the variables that are still free. That gives lexical scoping with no
environment object and no code walker beyond a tree substitution that stops at `quote`. It is what lets a recursive function
containing an `ask` get fresh variables per call, and a nested `ask` share its parent's.

A predication inside a binder is annotated `(%pred* ((name . var) ...) items)`. The macro parses the items into a *template*,
`(%jp name truth . args)` with `(%jv name)`, `(%ja)` and `(%jc i)` (the value of closure *i*, for a comma), and expands into
`(jo-inst-top 'template (list (cons name var) ...) (vector closures...))`. Run-time instantiation (`jo-inst`) walks the template
with an environment cell that creates variables for names it has not seen, so `[and [a ?x] [b ?x]]` shares `?x` even when `?x` is
free. Dotted tails need no special case: `(a . (%jv "?Q"))` is `(a %jv "?Q")`, and the walker treats a list that begins with the
marker as the marker.

## Terms and unification

A logic variable is an `unbound-logic-variable` structure (the name is the one users `typecase` on) bound by side effect and recorded
on a global trail; `jo-undo mark` unbinds back to a mark. Every search frame takes a mark and undoes it before trying the next
alternative. `jo-unify` follows variables, unifies lists and predications structurally, compares atoms with `equal`, and does the
occurs check when binding a variable to a non-atom. A predication is a `jpred` (name, argument list, truth) and, in the database,
also carries its justifications, its consequents and a deleted flag.

## The database

One object per predication, shared by `[p ...]` and `[not [p ...]]` (they differ in the truth slot). Per predicate: all objects
newest first (so answers come newest first, as in the manual's examples), a hash table keyed by the argument list for ground
predications (the variant check in `tell` is a lookup), a list of non-ground ones (checked with `jo-variant-p`), and a first-argument
index (a hash from the first argument to its objects, plus a list of objects whose first argument is not an atom). Removal marks the
object deleted and uses `remove`, never destructive deletion, so a search in progress over a captured list neither crashes nor sees
the object. Because a search holds its candidate list, a `tell` made by a continuation is not seen by that search.

## Rules

`defrule` parses the read form of its `if` part into a tree of nodes: `(:pat template support-var . options)`, `(:lisp i)`, `(:and ...)`,
`(:or ...)`; Lisp forms become closures numbered in one vector together with the comma expressions of the patterns. The tree
becomes disjunctive normal form at definition time, so a rule is a list of alternatives, each a list of nodes. The *maker* closure
the macro generates creates fresh variables and the closure vector each time the rule is tried; that, and templates, replace the
copying a Rete network would avoid.

**Forward chaining.** `%jo-set-truth` runs `%jo-forward-new` whenever an object becomes true or false with a value it did not
have. That looks up the triggers of its predicate and truth value in `*jo-forward-index*` (one entry per pattern node of each
alternative), instantiates the rule, unifies the pattern with the object, and joins the remaining nodes in order against the database
(`%jo-fwd-join`); each complete match is an *activation* (a snapshot of the bindings and the list of `(object . truth)` it used)
queued by importance, first in first out within an importance. Joining when the fact arrives, not when the rule fires, is why
`[and [a] [b]]` told in one `tell` fires a rule on `a` and `b` once. An activation is checked before it runs: if one of its supports
was deleted or changed, it is dropped, which is also how `with-atomic-action` works (the agenda is held, and stale activations die).
Nested `tell`s only enqueue, so rule firing is iterative and a long chain of conclusions does not grow the Lisp stack. A new forward
rule is run against the existing database (`%jo-fwd-backfill`). Duplicate pending activations are removed.

**Backward chaining.** `%jo-solve` calls its continuation once per solution with the *derivation*; `ask` wraps it as
`(query truth . derivation)`. A goal is solved from the database, then the backward rules for its predicate (in importance order), then
the questions. `[and ...]` solves its parts in order, `[or ...]` each in turn, and `[known p]` / `[provable p]` solve `p` (and its
opposite) and succeed on one solution, or, negated, on none. `[not p]` is simply a goal with truth *false*: there is no negation by
failure, because Joshua does not assume a closed world. The Lisp nodes of a rule follow one protocol (`%jo-run-lisp-node`): a form
that calls `succeed` continues once per call and its value is ignored; otherwise a non-NIL value continues once. Backward chaining
recurses on the Lisp stack.

**Questions** are backward rules that go to the user: a trigger template and either `:code` or the default routine, which reads from
`joshua:*question-input*` (default `*query-io*`).

## The TMS

For a predicate with `ltms:ltms-predicate-model` the object keeps a list of `jjust` structures: a polarity (the truth value it supports),
a kind, and for rule justifications the `(object . truth)` antecedents. The label of an object is computed from its *valid*
justifications: none is unknown, one polarity is that truth value, both is contradictory. Objects know their consequents, so changes
propagate.

*Adding* a justification only adds belief and is propagated forward from the object (`%tms-propagate`). *Removing* one
(`%tms-cascade`) takes the whole cone of consequents of the changed objects, resets it to unknown, and re-derives it from the
primitive justifications to a fixed point; that is what keeps circular support from holding itself up. Label changes go through
`%jo-set-truth`, so forward rules fire for beliefs that return; the agenda is held until the cone is settled.

A contradictory label is resolved by `%tms-resolve`: collect the primitive justifications under both polarities; a single assumption is
retracted at once; otherwise the policy (`joshua:*contradiction-policy*`) chooses, and without one the condition `tms-contradiction`
(assumptions) or `tms-hard-contradiction` (premises only) is signalled with the restart `unjustify-culprit`. `%tms-tell` removes the
justification it just added if the contradiction is not resolved (the stack unwinds), so an unhandled contradiction leaves the
database as it was.

## The Object Facility

Objects are `jobject` structures (type, name, parent, parts, slots, other instance variables) and slots `jslot` structures (object, name,
option plist, attached actions); both are defined in `00-jo-terms.lisp` because unification must know them. A slot's value lives in the
database as `[value-of slot value]`, so nothing in the engine is specific to objects except four hooks:

* a predicate definition (`jpdef`) can carry a **canonicalizer**, applied by `jo-make-pred` to the arguments of every predication it
  builds. For `value-of` and `equated` it turns a ground path into the slot object (`(r1 voltage)` becomes the `jslot`) and rejects a
  path that does not name a slot, or `value-of` on a truth-maintained slot and `ltms:value-of` on any other. A path that still has
  unbound variables is left as a list;
* `jo-unify` unifies such a list with a `jslot`: if the list resolves to the slot they are the same, otherwise the list must have
  the form `(object slot-name)` and is unified with the slot's owner and name. That is how `[value-of (?r current) ?i]` in a rule
  trigger binds `?r` to the object of the fact that arrived, and how a later pattern with `?r` already bound resolves to one slot
  and uses the first-argument index (slots and objects are valid index keys);
* a predicate definition can carry a **solver**, a function called by `ask` and by forward joins instead of the database scan. That is
  `object-type-of` and `part-of` (ask-only, so telling them is an error): they are computed from the objects, not stored;
* `%jo-set-truth` calls `%jo-slot-hook` for predicates with a slot model whenever a stored predication changes truth value. The hook
  enforces single-valued slots (the other values become false, justified by the new value when the slot is truth maintained), passes
  the value along the equality links (a justification `(:rule equated (source . :true))`), calls the attached actions and the
  object's `:object-notifying` method. A flag keeps enforcement from re-entering itself while a contradiction is rolled back; without
  it the old and the new value took turns forever.

`make-object` creates the slots of the type and its included types, then the parts (recursively, named by role), then registers the
equalities (relative paths resolved from the new object, current values passed on), tells the `:initform`s and runs the
initializations, base types first. `jo-reset` forgets objects and types and defines the four predicates again.

## Packages

`JOSHUA` exports the public names. Most are fresh symbols whose function or macro definition forwards to the internal one. Where a
public name would clash with a symbol that already exists in `CL` (`VARIANT`, the accessors of the contradiction conditions, the
condition types), `JOSHUA` imports and exports the existing symbol instead, and `JOSHUA-USER` shadows `VARIANT`. The variables users
bind (`*contradiction-policy*`, `*question-input*`, `*question-output*`) are *created* in `JOSHUA` before the engine is loaded, and the
engine reads them through their symbols, so a user's `let` of `joshua:*question-input*` is the variable the engine sees. `LTMS` holds
the model name, `CP` provides `cp:execute-command` (the manual's name for running a command from Lisp), and `JOSHUA-USER` uses `CL`,
`JOSHUA` and `LTMS`.

## Testing

`tests/lisp/joshua-tests.lisp` (61 tests, run in `JOSHUA-USER`) covers the reader, predicates, the database, ask, both kinds of rules,
modal predicates, questions, the TMS (including the manual's Figure 8-14 walkthrough, circular support, policies, the two kinds of
contradiction), say, tracing, the commands and the packages. Two tests compare the engines with brute force on random graphs: forward
and backward chaining against a transitive closure computed directly, and TMS retraction of random premises against the closure of the
edges that remain. `fuzz-joshua` in `fuzz-tests.lisp` fuzzes the reader, checks that a printed predication reads back as a variant of
itself, and that unification is symmetric. (That fuzzer found a bug in the Lisp reader itself: `#+` and `#-` left `*package*` set to
KEYWORD when the feature expression was malformed; fixed in `src/reader.c`, with a regression test in `hardening-tests.lisp`.)
`examples/18-joshua.lisp` runs three knowledge bases (`examples/joshua/`).

## Not done

User-defined predicate models and the modelling protocol (data, rule and question indexing, the rule compiler), metering, a JTMS, tabling for left-recursive backward rules.
