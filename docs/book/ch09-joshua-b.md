## Forward rules

A forward rule is the opposite of a backward one: instead of waiting to be asked, it watches the database. Its `if` part is the **trigger**. Whenever a predication *becomes true or false*, whether through a new fact, a changed truth value, or belief restored by the TMS, Joshua matches the trigger against the database, and when every part is satisfied the rule fires. Its `then` part runs: each predication in it is told, with the rule and the facts that caused it recorded as the justification, and each Lisp form is evaluated.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate smoker (person))
(define-predicate has-condition (person condition when))
(define-predicate at-risk (person))

(defrule danger-sign (:forward)
  if [and [smoker ?person] [has-condition ?person hypertension today]]
  then [and [at-risk ?person]
            (format t "Suggest to ~S that smoking is dangerous to hypertensive persons~%" ?person)])

(tell [smoker Ann])
(tell [has-condition Ann hypertension today])
(format t "second tell new? ~S~%"
        (multiple-value-list (tell [has-condition Ann hypertension today])))
(show-database)
```

```text
Suggest to ANN that smoking is dangerous to hypertensive persons
second tell new? ([HAS-CONDITION ANN HYPERTENSION TODAY] NIL)
True things
   [SMOKER ANN]
   [HAS-CONDITION ANN HYPERTENSION TODAY]
   [AT-RISK ANN]
False things
   None
```

The rule fired exactly once, when the second fact completed the conjunction. Telling the condition again did nothing: the fact was already there, so nothing "became true". Notice also that a `then` part can mix predications and Lisp forms; here the `[and ...]` holds one of each.

Three properties make forward rules pleasant to work with.

**The order of entry does not matter.** A forward rule defined *after* the facts it needs fires for them immediately (Joshua runs a new forward rule against the existing database). So you can load data first and rules later, or the reverse, and get the same conclusions.

**Rules chain.** A conclusion is a new fact, and new facts trigger other rules. The engine is iterative, not recursive, so a long chain of conclusions does not grow the Lisp stack.

**Forward rules do not use backward rules to satisfy their triggers.** A trigger is matched against the database only. If a forward rule needs an answer that only a backward rule can derive, put a Lisp form in the trigger that calls `ask`.

### Lisp forms in triggers

A Lisp form among the conditions is a **procedural node**. It runs when the patterns before it have matched. A non-NIL value lets the match continue, NIL stops it:

```lisp
(define-predicate price-ceiling (cash))
(define-predicate todays-price (cost))
(define-predicate acceptable-price (cost))

(tell [price-ceiling 100])
(tell [todays-price 80])
(tell [todays-price 120])

(defrule acceptable-price-rule (:forward)
  if [and [price-ceiling ?cash] [todays-price ?cost] (< ?cost ?cash)]
  then [acceptable-price ?cost])

(ask [acceptable-price ?c] #'print-query)
```

```text
[ACCEPTABLE-PRICE 80]
```

The facts were told first and the rule second, and it fired for the matching pair at once. If the node calls `(succeed)`, the match continues once per call. That turns a Lisp loop into a generator of bindings, which is how you let a rule ask "for every integer from 1 to *n*":

```lisp
(define-predicate upto (n))
(define-predicate square (n sq))
(defrule squares (:forward)
  if [and [upto ?n]
          (loop for i from 1 to ?n do (with-unification (unify ?i i) (succeed)))]
  then [square ?i ,(* ?i ?i)])
(tell [upto 4])
(ask [square ?i ?sq] #'print-query)
```

```text
[SQUARE 4 16]
[SQUARE 3 9]
[SQUARE 2 4]
[SQUARE 1 1]
```

Notice `?i`, which appears nowhere in a predication before the loop: it is introduced by the `unify` inside the loop body and then used in the conclusion. Every `succeed` happens under a different binding of `?i`, and the comma in `,(* ?i ?i)` computes the square in Lisp.

### Support, importance and atomic actions

After a pattern, `:support ?f` binds `?f` to the database predication that matched it, which is useful when a rule needs the stored object itself, for example to `untell` it:

```lisp
(defrule pair (:forward)
  if [and [a ?x] :support ?f1 [b ?x] :support ?f2]
  then (format t "pair fires on ~A and ~A~%" ?f1 ?f2))
(tell [and [a 1] [b 1]])
```

```text
pair fires on [A 1] and [B 1]
```

A `[not [p ...]]` pattern in a trigger matches facts known to be *false*, not facts that are merely absent. That follows from the open world.

`:importance` orders firing when several rules are ready at once. Rules without an importance run first, then the larger the number, the sooner:

```lisp
(define-predicate ping (x))
(defrule low  (:forward :importance 1)  if [ping ?x] then (format t "low ~A~%" ?x))
(defrule high (:forward :importance 10) if [ping ?x] then (format t "high ~A~%" ?x))
(defrule none (:forward)                if [ping ?x] then (format t "none ~A~%" ?x))
(tell [ping 1])
```

```text
none 1
high 1
low 1
```

Within the same importance, rules fire in the order their triggers were completed.

Finally, `with-atomic-action` makes a block of `tell`s and `untell`s a single transaction as far as forward rules are concerned: nothing fires until the block ends, and then only for matches that still exist. Here a pair is told and one half is retracted inside the block, so the rule never sees the pair:

```lisp
(define-predicate a (x)) (define-predicate b (x)) (define-predicate ab (x))
(defrule rab (:forward)
  if [and [a ?x] [b ?x]]
  then (progn (format t "rab fires for ~A~%" ?x) (tell [ab ?x])))

(with-atomic-action
  (tell [a 1]) (tell [b 1])
  (map-over-database-predications [b 1] #'untell))
(format t "database now has ~D predications~%" (length (database-objects)))
(tell [b 1])
(format t "database now has ~D predications~%" (length (database-objects)))
```

```text
database now has 1 predications
rab fires for 1
database now has 3 predications
```

### Watching rules work: tracing

When a system misbehaves, nothing beats watching it. `:Enable Joshua Tracing` followed by `predications`, `forward rules`, `backward rules`, `TMS operations`, `questions` or `all` turns on messages; `:Disable Joshua Tracing`, `:Reset Joshua Tracing` and `:Show Joshua Tracing` turn them off and report. From Lisp, `(cp:execute-command "Enable Joshua Tracing all")` does the same. Here is a two-rule chain, one forward and one backward, traced:

```lisp
(define-predicate p1 (x)) (define-predicate p2 (x)) (define-predicate p3 (x))
(defrule f1 (:forward) if [p1 ?x] then [p2 ?x])
(defrule b1 (:backward) if [p2 ?x] then [p3 ?x])
(cp:execute-command "Enable Joshua Tracing all")
(tell [p1 a])
(ask [p3 ?z] #'print-query)
```

```text
Telling [P1 A]
Firing forward rule F1 on [P1 A]
| Telling [P2 A]
Asking [P3 ?Z]
Trying backward rule B1 on [P3 ?Z]
Asking [P2 ?Z]
Succeeding from backward rule B1
[P3 A]
Retrying backward rule B1
Failing backward rule B1
```

Read it top to bottom. The `tell` fires `F1`, and the bar marks work caused by another rule's firing. The `ask` tries `B1`, which asks a subgoal, succeeds (and the continuation prints `[P3 A]`), is *retried* to look for another answer, and finally fails, which simply means there are no more answers. Those four events, Trying, Succeeding from, Retrying and Failing, are the whole life of a backward rule. When two rules fire in a surprising order, or a rule that should have fired did not, the trace tells you in seconds.

## Saying it in words: say methods

A predication prints as `[LOST DESDEMONA HANDKERCHIEF]`, which is fine for programmers but unfriendly in a question to a laboratory technician. A `say` method gives a predicate a sentence form:

```lisp
(define-predicate lost (person object))
(define-predicate-method (say lost) (&optional (stream *standard-output*))
  (with-statement-destructured (p o) self
    (format stream "~A has lost the ~A" p o)))

(say [lost a b])
(format t "Is it true that: ~/joshua:format-say/~%" [lost x y])
```

```text
A has lost the B
Is it true that: X has lost the Y
```

`with-statement-destructured` binds variables to the arguments of the predication, named `self` in the method. `say-query` (the continuation) and the default question use the method; without one, `say` prints the predication in its bracket form. The `~/joshua:format-say/` directive lets you use it inside `format`.

## Questions: asking the user

A backward search that cannot find an answer in the database or through rules may *ask the user*. A **question** is declared with `defquestion`, and it is consulted only when you pass `:do-questions t` to `ask`, and only after the database and the rules. The simplest form is the default question:

```lisp
(defquestion where-is-it? (:backward) [lost ?person ?object])

(let ((*question-input* (make-string-input-stream (format nil "yes~%")))
      (*question-output* *standard-output*))
  (ask [lost Desdemona handkerchief] #'print-query :do-questions t))
```

```text
Is it true that "DESDEMONA has lost the HANDKERCHIEF"? [default No]: 
[LOST DESDEMONA HANDKERCHIEF]
```

When the query has no variables the default question asks yes or no and describes the predication through its `say` method. When it has variables, it asks for values, one line per variable, each read as Lisp, until you enter a blank line:

```lisp
(let ((*question-input* (make-string-input-stream (format nil "othello~%handkerchief~%~%")))
      (*question-output* *standard-output*))
  (ask [lost Desdemona ?o] #'print-query :do-questions t))
```

```text
Enter ?O making "DESDEMONA has lost the ?O" true (a blank line when there are no more): 
[LOST DESDEMONA OTHELLO]
Enter ?O making "DESDEMONA has lost the ?O" true (a blank line when there are no more): 
[LOST DESDEMONA HANDKERCHIEF]
Enter ?O making "DESDEMONA has lost the ?O" true (a blank line when there are no more): 
```

Interactively, the answers go to and come from `*query-io*`. The variables `joshua:*question-input*` and `joshua:*question-output*` redirect them to streams, which is how you script a consultation for a test (the output above is scripted, so the typed answers are not echoed). A question with its own code is like a Lisp node in a rule: a non-NIL value succeeds once, NIL fails, and `(succeed)` may be called any number of times. We use that in the first worked system.

## Worked system 1: troubleshooting a PCR

Time to put the pieces together. A common situation: a technician runs a polymerase chain reaction, looks at the gel, and something is wrong. An experienced colleague asks a few questions and narrows down the cause. We will encode a little of that expertise.

The design uses each Joshua facility for what it does best.

* **Backward rules** conclude a `[cause ...]` from symptoms. A goal-directed search is right here, because we want to ask only the questions that matter.
* A **question with code** asks the technician about a symptom, but only if the system does not already know, and remembers each answer, so that no question is ever asked twice.
* A **forward rule** reacts to a diagnosis by adding the recommended remedy to the database.
* A **`say` method** phrases the questions.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate symptom (what))
(define-predicate cause (what))
(define-predicate remedy (cause advice))
(define-predicate diagnosis (cause))
(define-predicate recommend (advice))

(define-predicate-method (say symptom) (&optional (stream *standard-output*))
  (with-statement-destructured (what) self
    (format stream "~(~A~) observed on the gel" (substitute #\Space #\- (string what)))))

;; --- knowledge: causes
(defrule c-template (:backward :documentation "band in the control, none in the sample")
  if [and [symptom no-product] [symptom control-band]]
  then [cause template-problem])
(defrule c-reagents (:backward :documentation "nothing anywhere")
  if [and [symptom no-product] [not [symptom control-band]]]
  then [cause failed-reagent])
(defrule c-cycles (:backward)
  if [and [symptom smear] [symptom high-cycle-count]]
  then [cause too-many-cycles])
(defrule c-annealing (:backward)
  if [and [symptom extra-bands] [symptom low-annealing-temp]]
  then [cause annealing-too-cool])
(defrule c-dimers (:backward)
  if [and [symptom small-bright-band] [symptom no-template-control-band]]
  then [cause primer-dimer])

(tell [remedy template-problem "re-purify the DNA or try a dilution series (inhibitors)"])
(tell [remedy failed-reagent "replace polymerase and dNTPs, check the cycler block"])
(tell [remedy too-many-cycles "cut to 28-30 cycles"])
(tell [remedy annealing-too-cool "raise annealing temperature in 2 degree steps"])
(tell [remedy primer-dimer "redesign or lower primer concentration"])

;; --- forward rule: a diagnosis brings the remedy into the database
(defrule advise (:forward)
  if [and [diagnosis ?c] [remedy ?c ?advice]]
  then [recommend ?advice])
```

Read the rules as a domain expert would. "No product, but the positive control gave a band: the reaction chemistry works, so suspect the template." "No product and no control band: suspect the reagents or the cycler." Each is a plain statement of expertise, one rule each, and adding a new cause means adding a rule, not editing the others.

Now the question. It must handle several things correctly, so it is worth reading slowly:

```lisp
(defun symptom-known (what)
  (let ((found nil))
    (ask [known [symptom ,what]] #'(lambda (s) (declare (ignore s)) (setq found t)))
    found))

(defquestion ask-user-about-symptom (:backward)
  [symptom ?what]
  :code ((query truth-value continuation &optional ignore)
         (when (and (not (typep ?what 'unbound-logic-variable)) (not (symptom-known ?what)))
           (format *question-output* "~&Is it true that ~A? [y/n] "
                   (with-output-to-string (s) (say [symptom ,?what] s)))
           (let ((yes (member (read-line *question-input* nil "n") '("y" "yes") :test #'string-equal)))
             (format *question-output* "~:[n~;y~]~%" yes)
             (if yes (tell [symptom ,?what]) (tell [not [symptom ,?what]]))
             (when yes (succeed))))))
```

The code receives the query's variables as Lisp variables, as always. It first checks that `?what` is bound, since a question about "some unknown symptom" makes no sense, and that the symptom is not already `known` (true or false) in the database. It then asks, with the `say` method providing the wording, and **records the answer either way**: `[symptom x]` for yes and `[not [symptom x]]` for no. That second half is what makes the consultation coherent: a "no" is stored as a *false* predication, which the rule `c-reagents` can then test with `[not [symptom control-band]]`. Falling off the end without calling `succeed` means the answer was no.

The driver runs the consultation. Passing `:do-questions t` is what permits the system to ask. For each cause found, it tells a `[diagnosis ...]`, which wakes the forward rule `advise`:

```lisp
(defun diagnose (script)
  "Run the consultation with the user's answers taken from the string SCRIPT."
  (let ((*question-input* (make-string-input-stream script))
        (*question-output* *standard-output*))
    (ask [cause ?c] #'(lambda (s) (declare (ignore s)) (tell [diagnosis ,?c])) :do-questions t)
    (let ((advice nil))
      (ask [recommend ?a] #'(lambda (s) (declare (ignore s)) (push ?a advice)))
      (reverse advice))))

(print (diagnose (format nil "y~%y~%")))
```

In a real deployment `diagnose` would leave the streams alone and the technician would type at the Listener; here the script `y`, `y` supplies the first two answers and, because `read-line` has a default of `"n"` at end of input, every later question counts as "no". The session:

```text
Is it true that no product observed on the gel? [y/n] y
Is it true that control band observed on the gel? [y/n] y
Is it true that smear observed on the gel? [y/n] n
Is it true that extra bands observed on the gel? [y/n] n
Is it true that small bright band observed on the gel? [y/n] n

("re-purify the DNA or try a dilution series (inhibitors)")
```

Trace the logic. The search for `[cause ?c]` tries rules in order. `c-template` needs `no-product` and `control-band`: both asked, both yes, cause found. `c-reagents` then finds `no-product` known true and `control-band` known true, so its `[not [symptom control-band]]` fails (no further question, because the answer is known). The remaining rules ask about `smear`, `extra-bands` and `small-bright-band`; each answer is no, so they fail without asking about `high-cycle-count`, `low-annealing-temp` or `no-template-control-band`. The system asked the minimum. Afterwards the database holds what was learned:

```lisp
(show-database [symptom ?x] t)
(show-database [diagnosis ?x])
(show-database [recommend ?x])
```

```text
True things
   [SYMPTOM NO-PRODUCT]
   [SYMPTOM CONTROL-BAND]
False things
   [SYMPTOM SMEAR]
   [SYMPTOM EXTRA-BANDS]
   [SYMPTOM SMALL-BRIGHT-BAND]
True things
   [DIAGNOSIS TEMPLATE-PROBLEM]
False things
   None
True things
   [RECOMMEND "re-purify the DNA or try a dilution series (inhibitors)"]
False things
   None
```

(The second argument `t` to `show-database` shows the opposite polarity too, otherwise the false symptoms would be left out.) The diagnosis can explain itself:

```lisp
(ask [cause template-problem] #'print-query-results)
```

```text
[CAUSE TEMPLATE-PROBLEM] succeeded
 It was derived from rule C-TEMPLATE
 [SYMPTOM NO-PRODUCT] succeeded
 [SYMPTOM NO-PRODUCT] was true in the database
 [SYMPTOM CONTROL-BAND] succeeded
 [SYMPTOM CONTROL-BAND] was true in the database
```

### Starting the next consultation

A new gel means forgetting the old answers. Here is a subtle trap, which I walked into while writing this chapter. The obvious clean-up function untells the symptoms:

```lisp
(defun forget-consultation ()
  (map-over-database-predications [symptom ?x] #'untell)
  (map-over-database-predications [diagnosis ?x] #'untell)
  (map-over-database-predications [recommend ?x] #'untell))
```

With only these three lines, the second consultation asked just two questions instead of five. The pattern `[symptom ?x]` matches predications that are *true*; the "no" answers are stored as false predications, and they survived, so the system never asked about smear, extra bands or small bright bands again, and silently reused answers from the previous gel. The fix is to remove both polarities:

```lisp
(defun forget-consultation ()
  (map-over-database-predications [symptom ?x] #'untell)
  (map-over-database-predications [not [symptom ?x]] #'untell)
  (map-over-database-predications [diagnosis ?x] #'untell)
  (map-over-database-predications [recommend ?x] #'untell))

(forget-consultation)
(print (diagnose (format nil "y~%n~%")))
```

```text
Is it true that no product observed on the gel? [y/n] y
Is it true that control band observed on the gel? [y/n] n
Is it true that smear observed on the gel? [y/n] n
Is it true that extra bands observed on the gel? [y/n] n
Is it true that small bright band observed on the gel? [y/n] n

("replace polymerase and dNTPs, check the cycler block")
```

This time `c-template` fails at the second question and `c-reagents` succeeds, with its `[not [symptom control-band]]` satisfied by the freshly stored false fact. If you run `(diagnose "")` once more without forgetting, nothing is asked at all: every answer is cached in the database. That is the behaviour you want within one consultation and exactly what you must reset between consultations.

> **Tip.** A remembered "no" is a first-class fact. The pattern in `map-over-database-predications`, `untell` loops and `show-database` selects one polarity; `show-database`'s second argument, and a second `[not ...]` pass, are how you handle the other.

## Worked system 2: configuring a workstation

Diagnosis maps well to backward rules with questions. **Configuration** is a different shape: you have a catalogue of parts and a set of constraints, and you want every combination that satisfies them. The Joshua idiom is a single backward rule whose conditions are, in order, the requirements, the generators of candidates, and the tests.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate cpu (name socket cores price))
(define-predicate board (name socket ram-type price))
(define-predicate memory-kit (name ram-type gigabytes price))
(define-predicate banned (part reason))
(define-predicate workstation (cpu board memory total-price))
(define-predicate requirement (what value))

(tell [and [cpu epyc-s am5 8 300]   [cpu epyc-m am5 16 520]  [cpu xeon-a lga 12 480]
           [board b650 am5 ddr5 180]  [board z790 lga ddr5 260]  [board old-lga lga ddr4 120]
           [memory-kit kit-16 ddr5 16 70] [memory-kit kit-32 ddr5 32 130]
           [memory-kit kit-64 ddr5 64 260] [memory-kit kit-32-old ddr4 32 90]
           [banned xeon-a "recalled batch"]
           [requirement min-gigabytes 32] [requirement min-cores 10] [requirement budget 900]])

(defrule workstation-rule (:backward)
  if [and [requirement min-gigabytes ?min-gb] [requirement min-cores ?min-cores]
          [requirement budget ?budget]
          [cpu ?cpu ?socket ?cores ?cpu-price]
          (>= ?cores ?min-cores)
          [not [known [banned ?cpu ?why]]]
          [board ?board ?socket ?ram-type ?board-price]
          [memory-kit ?memory ?ram-type ?gb ?mem-price]
          (>= ?gb ?min-gb)
          (<= (+ ?cpu-price ?board-price ?mem-price) ?budget)
          (with-unification (unify ?total (+ ?cpu-price ?board-price ?mem-price)) (succeed))]
  then [workstation ?cpu ?board ?memory ?total])

(ask [workstation ?c ?b ?m ?p] #'print-query)
```

```text
[WORKSTATION EPYC-M B650 KIT-32 830]
```

Study how the compatibility constraints are expressed. They are not tests; they are *shared variables*. `?socket` is bound by the CPU pattern and reused in the board pattern, so only boards with the same socket match; `?ram-type` links the board to the memory kit. This is unification doing the work that, in an imperative program, would be nested loops with `when` guards. Pruning matters too: the core test sits right after the CPU pattern, before the board and memory patterns, so a CPU that fails never causes the system to enumerate boards. Put the most selective tests as early as their variables allow.

The last condition computes the total and binds it with the `unify`/`succeed` idiom, since `?total` has to be a *logic variable* so that it can be unified with the conclusion. The `[not [known [banned ?cpu ?why]]]` condition excludes recalled parts; without it the 12-core `xeon-a` would qualify:

```text
without the ban:
[WORKSTATION XEON-A OLD-LGA KIT-32-OLD 690]
[WORKSTATION XEON-A Z790 KIT-32 870]
[WORKSTATION EPYC-M B650 KIT-32 830]
```

That is the output after untelling the ban. Requirements are facts too, so the system can be re-queried under different constraints without touching the rule. A small helper replaces a requirement, and another collects and sorts the answers:

```lisp
(defun all-builds ()
  (let ((builds nil))
    (ask [workstation ?c ?b ?m ?p]
         #'(lambda (s) (declare (ignore s)) (push (list ?p ?c ?b ?m) builds)))
    (sort builds #'< :key #'first)))

(defun set-requirement (what value)
  (map-over-database-predications [requirement ,what ?old] #'untell)
  (tell [requirement ,what ,value]))

(set-requirement 'budget 1300)
(set-requirement 'min-cores 8)
(dolist (b (all-builds)) (format t "  ~4D  ~{~A~^ / ~}~%" (first b) (rest b)))
```

```text
   610  EPYC-S / B650 / KIT-32
   740  EPYC-S / B650 / KIT-64
   830  EPYC-M / B650 / KIT-32
   960  EPYC-M / B650 / KIT-64
```

Joshua does not sort or optimise; it enumerates. Finding "the cheapest" is a job for Lisp afterwards, as in `all-builds`. This is the right division of labour: the rules say what a valid answer is, Lisp ranks them. Finally, ask why the cheapest build is acceptable:

```lisp
(destructuring-bind (price cpu board memory) (first (all-builds))
  (declare (ignore price))
  (ask [workstation ,cpu ,board ,memory ?p] #'print-query-results))
```

```text
[WORKSTATION EPYC-S B650 KIT-32 610] succeeded
 It was derived from rule WORKSTATION-RULE
 [REQUIREMENT MIN-GIGABYTES 32] succeeded
 [REQUIREMENT MIN-GIGABYTES 32] was true in the database
 [REQUIREMENT MIN-CORES 8] succeeded
 [REQUIREMENT MIN-CORES 8] was true in the database
 [REQUIREMENT BUDGET 1300] succeeded
 [REQUIREMENT BUDGET 1300] was true in the database
 [CPU EPYC-S AM5 8 300] succeeded
 [CPU EPYC-S AM5 8 300] was true in the database
 [KNOWN [BANNED EPYC-S ?WHY]] succeeded
  It is not the case
 [BOARD B650 AM5 DDR5 180] succeeded
 [BOARD B650 AM5 DDR5 180] was true in the database
 [MEMORY-KIT KIT-32 DDR5 32 130] succeeded
 [MEMORY-KIT KIT-32 DDR5 32 130] was true in the database
```

The line `[KNOWN [BANNED EPYC-S ?WHY]] succeeded` followed by `It is not the case` is how a negated modal predicate reads in an explanation. An explanation like this is what makes a configurator trustworthy to a user: it cites the requirements, the parts, and the absence of a ban.

> **Note.** The explanation lists only the pattern conditions. The Lisp conditions, `(>= ?cores ?min-cores)` and the arithmetic, leave no line of their own in this output; `(succeed info)` with an argument is the documented way for a Lisp node to put something of its own into the derivation.

