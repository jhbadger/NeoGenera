## Truth maintenance

So far every `tell` has been permanent unless you remove it by hand, and conclusions have been independent of what produced them. That is fine for a consultation that starts fresh each time. It is wrong for a system that watches a changing world, where evidence arrives, is withdrawn, and sometimes contradicts itself. For that you need to know *why* each belief is held, so that when a reason goes, the beliefs that rested on it go too. That is truth maintenance.

Joshua's truth maintenance system is the LTMS, a logic-based TMS. You opt in per predicate by giving it the model `(ltms:ltms-predicate-model)`:

```lisp
(define-predicate monitor-down (host) (ltms:ltms-predicate-model))
```

For such a predicate the database keeps a list of **justifications** for each predication. A predication is believed as long as at least one justification is valid. There are several kinds.

| Justification | How you make it | Meaning |
|---------------|-----------------|---------|
| premise | a plain `(tell p)` outside any rule (the default) | a belief the TMS never retracts by itself |
| assumption | `(tell p :justification :assumption)` | a belief the TMS may retract to resolve a contradiction |
| other symbol | `(tell p :justification some-symbol)` | a primitive justification, treated as an assumption |
| none | `(tell p :justification :none)` | record the predication without believing it |
| rule | made automatically when a forward rule tells something | depends on the rule and the facts that fired it |
| explicit | `(justify object :true 'mnemonic (list antecedent ...))` | depends on other stored predications |

The distinction between premises and assumptions is the key design decision in any TMS application. **Observations that might be wrong** (sensor reports, user answers, hypotheses) should be assumptions. **Facts you will not give up** (the structure of the system, a hard requirement) should be premises. The difference matters only when something contradicts, and it matters a great deal then.

The tools for looking at beliefs are:

```lisp
(explain object [stream] [depth])   ; the chain of justifications down to premises and assumptions
(graph-tms-support object)          ; the same, drawn as a tree
(support object)                    ; the primitive justifications the belief rests on
(unjustify object)                  ; remove the current support, which must be primitive
```

`support` returns the justification structures themselves, which print as unreadable structure dumps, so for everyday work you will use `explain`.

## Worked system 3: a network monitor

Imagine a monitoring system that receives reports from two sources: a monitoring agent that says a host is down, and a link checker that says the gateway link to a host is down. Either report is a reason to consider the host unreachable, and an unreachable host raises an alert. Both reports are *evidence*, not truth, so they are assumptions.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate monitor-down (host) (ltms:ltms-predicate-model))
(define-predicate link-down (a b)     (ltms:ltms-predicate-model))
(define-predicate ping-fails (host)   (ltms:ltms-predicate-model))
(define-predicate unreachable (host)  (ltms:ltms-predicate-model))
(define-predicate alert (host)        (ltms:ltms-predicate-model))
(define-predicate host-dead (host)    (ltms:ltms-predicate-model))

(defrule unreach-1 (:forward) if [monitor-down ?h]       then [unreachable ?h])
(defrule unreach-2 (:forward) if [link-down gateway ?h]  then [unreachable ?h])
(defrule alert-rule (:forward) if [unreachable ?h]       then [alert ?h])
(defrule dead-rule (:forward)
  if [and [monitor-down ?h] [ping-fails ?h]]
  then [host-dead ?h])

(defun truth-of (pattern)
  (let ((o (car (matching-predications pattern))))
    (if o (predication-truth-value o) :absent)))
(defun show-truth (pattern) (format t "~S => ~(~S~)~%" pattern (truth-of pattern)))
```

Our `truth-of` helper reports `:absent` when a predication is not visible, which is the case for both a retracted and a never-told fact: a predication with no valid support is *unknown*, and queries do not see unknown predications. Let us feed the system two independent reasons for an alert on `web1`:

```lisp
(tell [monitor-down web1] :justification :assumption)
(tell [link-down gateway web1] :justification :assumption)
(show-truth [alert web1])
(map-over-database-predications [alert web1] #'explain)
```

```text
[ALERT WEB1] => :true
[ALERT WEB1] is true
 It was derived from rule ALERT-RULE
  [UNREACHABLE WEB1] is true
   It was derived from rule UNREACH-1
    [MONITOR-DOWN WEB1] is true
     It is an :ASSUMPTION
```

`explain` shows the **current support**, the one justification in use. `[unreachable web1]` has two valid justifications, but only the first is displayed. Now withdraw reports one at a time:

```lisp
(map-over-database-predications [monitor-down web1] #'unjustify)
(show-truth [monitor-down web1])
(show-truth [alert web1])
```

```text
[MONITOR-DOWN WEB1] => :absent
[ALERT WEB1] => :true
```

The monitoring report is gone and the alert **survives**, because the link report still justifies unreachability by another route. Withdraw that as well and the whole chain collapses:

```lisp
(map-over-database-predications [link-down gateway web1] #'unjustify)
(show-truth [unreachable web1])
(show-truth [alert web1])
```

```text
[UNREACHABLE WEB1] => :absent
[ALERT WEB1] => :absent
```

Beliefs also **return** when their support does, and forward rules fire again for them. Tell the monitor report once more:

```lisp
(tell [monitor-down web1] :justification :assumption)
(show-truth [alert web1])
(map-over-database-predications [alert web1] #'graph-tms-support)
```

```text
[ALERT WEB1] => :true
[ALERT WEB1] [true]
|-- <rule ALERT-RULE>
`-- [UNREACHABLE WEB1] [true]
    |-- <rule UNREACH-1>
    `-- [MONITOR-DOWN WEB1] [true]
        `-- (:ASSUMPTION)
```

This is the property that justifies the extra bookkeeping. Without a TMS you would write the retraction logic yourself, "if monitor-down goes, remove unreachable, unless link-down, in which case...", and get it wrong whenever the dependency graph changed.

### Circular support does not hold itself up

A naive reason-maintenance scheme can believe a set of facts that justify each other even when the real support is gone. The LTMS does not. Here `b` and `c` justify each other, and `a` supports `b`:

```lisp
(define-predicate p (x) (ltms:ltms-predicate-model))
(let* ((a (tell [p a] :justification :assumption))
       (b (tell [p b] :justification :none))
       (c (tell [p c] :justification :none)))
  (justify b :true 'because-a (list a))
  (justify c :true 'because-b (list b))
  (justify b :true 'because-c (list c))   ; circular
  (explain c)
  (unjustify a)
  (format t "after retracting a: ~S ~S ~S~%" (truth-of [p a]) (truth-of [p b]) (truth-of [p c])))
```

```text
[P C] is true
 It was derived from rule BECAUSE-B
  [P B] is true
   It was derived from rule BECAUSE-A
    [P A] is true
     It is an :ASSUMPTION
after retracting a: :ABSENT :ABSENT :ABSENT
```

(`explain` labels an explicit justification "derived from rule" followed by its mnemonic.) After `a` is retracted, `b` and `c` are gone even though each still has a valid-looking justification from the other. A support that only goes in circles is not support.

## Contradictions

A contradiction arises when a predication would be both true and false. Suppose the monitoring agent reports `db1` down and the ping check fails; together they justify `[host-dead db1]`. Now someone *tells* the system that `[host-dead db1]` is false. What should happen depends on what the conclusion rests on. Joshua looks at the **primitive support** of both sides, the premises and assumptions at the bottom of the justification trees:

* with **exactly one assumption** underneath, it is retracted automatically and the new fact stands;
* with **several assumptions**, the condition `tms-contradiction` is signalled and one of them may be retracted;
* with **only premises**, `tms-hard-contradiction` is signalled and a premise has to go.

Both conditions are subtypes of `joshua-contradiction`. If nobody handles the condition, the new fact is taken out again and the database is left as it was, so **the database is never left contradictory**. Let us watch each case. First the one-assumption case, which we saw earlier when the operator declared that `web1` was fine:

```lisp
(tell [not [monitor-down web1]])
(show-truth [monitor-down web1])
(show-truth [alert web1])
```

```text
[MONITOR-DOWN WEB1] => :false
[ALERT WEB1] => :absent
```

The premise `[not [monitor-down web1]]` met one assumption, the old report; the assumption was retracted, the new fact stood, and the alert that depended on the old report vanished. Now two assumptions that jointly support a conclusion:

```lisp
(defun fresh-host ()
  (clear)
  (tell [monitor-down db1] :justification :assumption)
  (tell [ping-fails db1] :justification :assumption))

(fresh-host)
(handler-case (tell [not [host-dead db1]])
  (tms-contradiction (c)
    (format t "condition ~S with ~D culprits:~%" (type-of c) (length (joshua-contradiction-culprits c)))
    (dolist (culprit (joshua-contradiction-culprits c))
      (format t "  ~S~%" (car culprit)))))
(show-truth [host-dead db1])
```

```text
condition TMS-CONTRADICTION with 2 culprits:
  [PING-FAILS DB1]
  [MONITOR-DOWN DB1]
[HOST-DEAD DB1] => :true
```

The culprits are `(object . justification)` pairs, listed newest first, and the final line shows the "never contradictory" guarantee: because the handler unwound, the false fact was backed out and `[host-dead db1]` is still true. To resolve the contradiction, a handler invokes the restart `unjustify-culprit` with the culprit to give up. Here we decide the monitor agent is the less trustworthy source:

```lisp
(defun culprit-named (name culprits)
  (find name culprits :key (lambda (culprit) (predication-predicate (car culprit)))))

(fresh-host)
(handler-bind ((joshua-contradiction
                 (lambda (c)
                   (invoke-restart 'unjustify-culprit
                                   (culprit-named 'monitor-down (joshua-contradiction-culprits c))))))
  (tell [not [host-dead db1]]))
(show-truth [host-dead db1]) (show-truth [monitor-down db1]) (show-truth [ping-fails db1])
```

```text
[HOST-DEAD DB1] => :false
[MONITOR-DOWN DB1] => :absent
[PING-FAILS DB1] => :true
```

One assumption was enough to dissolve the conclusion, so the other survives. For programs that decide the same way every time, bind `joshua:*contradiction-policy*` instead of writing a handler. `:retract-new` retracts the most recent culprit, `:retract-old` the oldest, and a function receives the list of culprits and returns the one to retract:

```lisp
(fresh-host)
(let ((*contradiction-policy* :retract-new)) (tell [not [host-dead db1]]))
(show-truth [monitor-down db1]) (show-truth [ping-fails db1])

(fresh-host)
(let ((*contradiction-policy* :retract-old)) (tell [not [host-dead db1]]))
(show-truth [monitor-down db1]) (show-truth [ping-fails db1])
```

```text
[MONITOR-DOWN DB1] => :true
[PING-FAILS DB1] => :absent
[MONITOR-DOWN DB1] => :absent
[PING-FAILS DB1] => :true
```

`:retract-new` gave up the ping report (told second), keeping the older monitor report; `:retract-old` did the reverse. Finally, when only premises are involved there is no assumption to blame:

```lisp
(clear)
(tell [monitor-down app1])
(tell [ping-fails app1])
(handler-case (tell [not [host-dead app1]])
  (tms-hard-contradiction (c)
    (format t "hard contradiction, culprits ~D~%" (length (joshua-contradiction-culprits c)))))
(show-truth [host-dead app1])
```

```text
hard contradiction, culprits 3
[HOST-DEAD APP1] => :true
```

A hard contradiction means you stated two things that cannot both hold and told the system never to give either up. The three culprits are the two premises and the new premise; one has to go, and which one is a decision only you can make.

> **Gotcha.** The `host-dead` example differs from the alert example in an important way. `host-dead` has *one* justification that needs both reports together, so giving up either report removes it. `[alert web1]`, by contrast, has two independent justifications. If you tell `[not [alert web1]]` while both the monitor report and the link report are believed, the culprit list holds both assumptions; a handler that retracts one of them leaves exactly one assumption underneath, which the TMS then retracts by itself. In a test I ran, the handler was called once and both reports were gone afterwards. To make a conclusion false you must remove **every** way of deriving it, and the TMS does so for you.

> **Tip.** Do not use the LTMS for everything. It costs bookkeeping per predication, and only predicates declared with the model take part. Use it for the things that change under evidence: observations and what you infer from them. Static catalogues like our parts list need nothing.

## The Object Facility

A lot of what a rule system talks about is *object-attribute-value*: "the voltage at node 22 is 27.2". You could encode that as `[voltage node-22 27.2]`, and for small problems you should. The **Object Facility** is for the larger case, where objects have structure: types that include other types, parts that are themselves objects, and slots whose values must stay consistent with each other. Objects keep their values in slots, and every slot value is still visible as a predication, `[value-of (object slot) value]`, so rules and queries treat it like any other fact.

```lisp
(define-object-type resistor :slots (current voltage resistance))
(make-object resistor :name r1)
(make-object resistor :name r2)

(tell [value-of (r1 voltage) 10])
(ask [value-of (r1 voltage) ?v] #'print-query)
(print (slot-value-of 'r1 'voltage))
(ask [object-type-of ?thing resistor] #'print-query)
```

```text
[VALUE-OF (R1 VOLTAGE) 10]
10
[OBJECT-TYPE-OF #<RESISTOR (R1)> RESISTOR]
[OBJECT-TYPE-OF #<RESISTOR (R2)> RESISTOR]
```

The first argument of `value-of` is a **path**: a list of names that starts with a top-level object and goes through its parts to a slot, as in `(r1 voltage)` or `(divider resistor-1 resistance)`. A path whose object is a logic variable, `(?r voltage)`, finds every object that has that slot:

```lisp
(tell [value-of (r2 voltage) 3])
(ask [value-of (?r voltage) ?v]
     #'(lambda (s) (declare (ignore s)) (format t "~A has voltage ~A~%" (object-name ?r) ?v)))
```

```text
R2 has voltage 3
R1 has voltage 10
```

`make-object` takes a type and a name as written (a symbol is not evaluated; any other form is) and returns the object; unnamed objects get a generated name. Objects print as `#<RESISTOR (R1)>`. `object-type-of` and `part-of` are **ask-only**: they are computed from the objects rather than stored, so telling them is an error ("OBJECT-TYPE-OF is an ask-only predicate: it cannot be told"). A path that names no slot, or an unknown object, is also rejected when you `tell`:

```text
The object #<RESISTOR (R1)> has no slot or part COLOUR
There is no object named NOBODY
```

### Slots are single-valued unless you say otherwise

Telling a new value for a slot makes the old one *false*, so the slot always has one current value:

```lisp
(tell [value-of (r1 voltage) 12])
(print (slot-value-of 'r1 'voltage))
(show-database [value-of ?s ?v] t)
```

```text
12
True things
   [VALUE-OF (R2 VOLTAGE) 3]
   [VALUE-OF (R1 VOLTAGE) 12]
False things
   [VALUE-OF (R1 VOLTAGE) 10]
```

The old value was not deleted; it was made false, which is what lets the TMS and the rules see the change.

(With a truth-maintained slot the same event is a contradiction, as we will see.) A slot declared `:set-valued t` keeps all values; `slot-value-of` then returns a list.

### define-object-type in detail

```lisp
(define-object-type name
  :slots (slot | (slot option value ...) ...)
  :included-object-types (type ...)
  :parts ((role type) ...)
  :equalities ((path path) ...)
  :other-instance-variables (name | (name form) ...)
  :initializations (form ...))
```

* **Included types** give a type the slots, parts, equalities and initializations of other types, and `[object-type-of x supertype]` is true for each of them. A rule written for `two-terminal-device` therefore serves resistors, capacitors and inductors alike.
* **Parts** make every object of the type create sub-objects named by role, so `:parts ((probe sensor))` gives each reactor a `probe`, reachable as `(reactor-1 probe reading)`.
* **Slot options**: `:initform form` tells an initial value when an object is made (the form is evaluated, so write `'celsius` for a symbol); `:set-valued t`; `:truth-maintenance t` puts the slot's values under the LTMS (and then you must use **`ltms:value-of`** for it, since `value-of` on such a slot is an error, and the other way round); `:attached-actions t` allows `add-action`; `:object-notifying t` calls the object's method on change.
* **Equalities** are pairs of paths, relative to the object, whose slots always carry the same value. When one becomes known the other gets it, in both directions, also for values that were there first. `[equated path path]` (or `ltms:equated`) makes the same link between any two slots at run time.
* **`:other-instance-variables`** and **`:initializations`** add non-slot state and code run (with `self` bound) after the object exists.

### Rules about objects: the voltage divider

Rules over objects mention slots in `value-of` patterns, and should also mention the object's type, because Ohm's law applies to resistors, not to everything that happens to have a `current`. The shipped example (`examples/joshua/circuit.lisp`) wires two resistors in series using parts and equalities, and lets two forward rules do the arithmetic:

```lisp
(define-object-type two-terminal-device
  :slots (current voltage terminal-1-voltage terminal-2-voltage))
(define-object-type resistor
  :slots (resistance)
  :included-object-types (two-terminal-device))
(define-object-type voltage-divider
  :slots (current terminal-1-voltage terminal-2-voltage)
  :parts ((resistor-1 resistor) (resistor-2 resistor))
  :equalities (((resistor-1 current) (resistor-2 current))        ; the resistors are in series
               ((resistor-1 current) (current))
               ((resistor-1 terminal-2-voltage) (resistor-2 terminal-1-voltage))
               ((resistor-1 terminal-1-voltage) (terminal-1-voltage))
               ((resistor-2 terminal-2-voltage) (terminal-2-voltage))))

(defrule ohm (:forward)
  if [and [object-type-of ?r resistor] [value-of (?r current) ?i] [value-of (?r resistance) ?res]]
  then [value-of (?r voltage) ,(* ?i ?res)])

(defrule second-terminal (:forward)
  if [and [object-type-of ?d two-terminal-device]
          [value-of (?d terminal-1-voltage) ?t1] [value-of (?d voltage) ?v]]
  then [value-of (?d terminal-2-voltage) ,(+ ?t1 ?v)])

(let ((d (make-object voltage-divider :name divider)))
  (tell [value-of (divider resistor-1 resistance) 100])
  (tell [value-of (divider resistor-2 resistance) 300])
  (tell [value-of (divider terminal-1-voltage) 0])
  (tell [value-of (divider current) 1/20])         ; amperes
  (format t "Voltage across resistor-1: ~A~%" (slot-value-of '(divider resistor-1) 'voltage))
  (format t "Voltage across resistor-2: ~A~%" (slot-value-of '(divider resistor-2) 'voltage))
  (format t "The divider's output voltage: ~A~%" (slot-value-of d 'terminal-2-voltage)))
(show-objects)
```

```text
Voltage across resistor-1: 5
Voltage across resistor-2: 15
The divider's output voltage: 20
DIVIDER (voltage-divider)
  current: 1/20
  terminal-1-voltage: 0
  terminal-2-voltage: 20
  RESISTOR-1 (resistor)
    resistance: 100
    current: 1/20
    voltage: 5
    terminal-1-voltage: 0
    terminal-2-voltage: 5
  RESISTOR-2 (resistor)
    resistance: 300
    current: 1/20
    voltage: 15
    terminal-1-voltage: 5
    terminal-2-voltage: 20
```

Only four values were told: two resistances, the input voltage and the current. The equalities passed the current into both resistors, `ohm` computed their voltages, and `second-terminal` computed the node voltages, which the equalities passed on to the second resistor and to the divider itself. Notice that `second-terminal` is written for `two-terminal-device`: because `resistor` includes it, it applies to resistors with no change. The rule is specified once for a whole class, which is where objects earn their keep. (`show-objects`, or `:Show Joshua Objects`, prints the table shown.)

### Worked system 4: a bioreactor with an alarm

Now combine objects with the TMS and with actions. The model: a *vessel* has a volume, a density and a mass (the mass is derived), a *sensor* has a reading, and a *bioreactor* is a vessel with a temperature probe whose reading *is* the reactor's temperature. An alarm should sound when the temperature exceeds 40 degrees.

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-object-type vessel
  :slots ((volume-ml :truth-maintenance t) (density :initform 1) (mass-g :truth-maintenance t)
          (contents :set-valued t)))

(define-object-type sensor
  :slots ((reading :truth-maintenance t :attached-actions t) (unit :initform 'celsius)))

(define-object-type bioreactor
  :included-object-types (vessel)
  :slots ((temperature :truth-maintenance t) (alarm :object-notifying t))
  :parts ((probe sensor))
  :equalities (((probe reading) (temperature))))

(defrule mass-from-volume (:forward)
  if [and [object-type-of ?v vessel] [ltms:value-of (?v volume-ml) ?ml] [value-of (?v density) ?d]]
  then [ltms:value-of (?v mass-g) ,(* ?ml ?d)])

(defrule overheat (:forward)
  if [and [object-type-of ?b bioreactor] [ltms:value-of (?b temperature) ?c] (> ?c 40)]
  then [value-of (?b alarm) overheating])

(define-object-method ((setf alarm) bioreactor) (value predication)
  (when (eq (predication-truth-value predication) :true)
    (format t "ALARM on ~A: ~A~%" (object-name self) value)))
```

Several of the options are in play. The `:truth-maintenance t` slots are the evidence-bearing ones, so their values carry justifications and are told with `ltms:value-of`. The `density` slot is plain, with an `:initform`, so it is told automatically as 1 and read with ordinary `value-of`: the rule `mass-from-volume` mixes the two kinds in one trigger. The `contents` slot is set-valued. `reading` has attached actions allowed, and `alarm` is `:object-notifying`, so `define-object-method` supplies a method that runs when it changes; inside it, `self` is the object. The equality `((probe reading) (temperature))` makes the probe's reading and the reactor's temperature one value.

```lisp
(let ((r (make-object bioreactor :name br-1)))
  (add-action '(br-1 probe reading)
              #'(lambda (slot value predication previous)
                  (declare (ignore slot))
                  (format t "probe: ~A (~(~A~), was ~(~A~))~%" value
                          (predication-truth-value predication) previous)))
  (tell [value-of (br-1 contents) water])
  (tell [value-of (br-1 contents) glucose])
  (tell [ltms:value-of (br-1 volume-ml) 1500] :justification :assumption)
  (format t "mass ~A, density ~A~%" (slot-value-of r 'mass-g) (slot-value-of r 'density))
  (tell [ltms:value-of (br-1 probe reading) 37] :justification :assumption)
  (format t "temperature slot: ~A~%" (slot-value-of r 'temperature))
  (let ((*contradiction-policy* :retract-old))
    (tell [ltms:value-of (br-1 probe reading) 43] :justification :assumption))
  (format t "temperature slot now: ~A, alarm ~A~%" (slot-value-of r 'temperature) (slot-value-of r 'alarm))
  (format t "contents: ~S~%" (slot-value-of r 'contents)))
(show-objects)
```

```text
mass 1500, density 1
probe: 37 (true, was unknown)
temperature slot: 37
probe: 37 (contradictory, was true)
probe: 37 (false, was contradictory)
ALARM on BR-1: OVERHEATING
probe: 43 (true, was unknown)
temperature slot now: 43, alarm OVERHEATING
contents: (GLUCOSE WATER)
BR-1 (bioreactor)
  temperature: 43
  alarm: OVERHEATING
  volume-ml: 1500
  density: 1
  mass-g: 1500
  contents: (GLUCOSE WATER)
  PROBE (sensor)
    reading: 43
    unit: CELSIUS
```

Walk through it, because it shows how the pieces interlock. The reactor's mass appeared as soon as the volume was told, so the object system, the rule and the LTMS are cooperating. The probe's reading and the reactor's temperature are one value through the equality. When the new reading 43 arrives while 37 is still a believed assumption, the slot is single-valued, so the two values contradict, and the `:retract-old` policy resolves the conflict in favour of the new reading. Look at the action's log: it saw the old value go `contradictory` and then `false` before the new one became `true`. Actions fire for *every* change in the slot's state, including the transient ones, so an action that has real-world side effects must test the truth value, as the object method for `alarm` does.

Without the policy the same `tell` fails. When I tried a further reading of 50 with no policy bound, the result was a `tms-contradiction` error:

```text
The database is contradictory: [VALUE-OF (BR-1 PROBE READING) 43] is believed both true and false.
It rests on:
   [VALUE-OF (BR-1 PROBE READING) 43] is :ASSUMPTION (true)
   [VALUE-OF (BR-1 PROBE READING) 50] is :ASSUMPTION (true)
Use the restart UNJUSTIFY-CULPRIT with one of the assumptions to retract it.
```

That is the practical reading of a single-valued slot under the TMS: **a sensor feed that overwrites its own previous value needs a policy or a handler**, or each reading must `unjustify` the previous one first. The error was signalled, as the manual promises, and the database was left as it was.

> **Note.** Each slot name also becomes an accessor function, `(voltage r1)`, when no function of that name exists and the name is not a symbol of the `COMMON-LISP` package. In NeoGenera a surprising number of ordinary words are in that package, so do not count on accessors. I tried `size`, `color` and `weight` as slot names and none got an accessor, while `mass-g` and `temperature` did. `slot-value-of` always works, and is what this chapter uses.

## Unification helpers

Most programs only need `tell` and `ask`, but rules and questions with Lisp code use the lower-level tools directly. They are few.

* `(with-unification body...)` is the scope of the bindings made by `unify` inside it. When a `unify` fails the form returns NIL, and when it ends the bindings are undone.
* `(unify a b)` unifies two things (variables, lists, predications) and returns T. A variable cannot be bound to a structure containing itself (the occurs check).
* `(variant a b)` is true when two things are equal apart from the names of their variables. `tell` uses it to recognise a predication already in the database.
* `(with-unbound-logic-variables (?x ?y) body...)` binds fresh variables.
* `(different-objects a b)` is NIL when the two are `eql` or either is an unbound variable.

```lisp
(print (with-unification (unify [father ?x tom] [father bob ?y]) (list ?x ?y)))
(print (with-unification (unify [father a b] [father c d]) :matched))
(print (variant [father ?a ?b] [father ?c ?d]))
(print (variant [father ?a ?a] [father ?c ?d]))
(print (let ((a 1)) (with-unification (unify (list 'f ?x) (list 'f a)) ?x)))
```

```text
(BOB TOM)
NIL
T
NIL
1
```

The second form is NIL because two different constants cannot unify; the third and fourth show that variants must have the same sharing pattern.

> **Gotcha.** I found one inconsistency with the manual. When a `with-unification` containing predication literals such as `[father ?x tom]` is nested inside `with-unbound-logic-variables (?x ?y)`, the literals' variables were *not* the outer `?x` and `?y`: the body returned `(?X ?Y)`, still unbound, where the plain `with-unification` above returns `(BOB TOM)`. Building the predication first, with `let`, outside the inner form works, and with lists instead of predications (as in the last line above) there is no problem. Since `with-unification` creates fresh variables for itself, you rarely need `with-unbound-logic-variables` at all.

## Package pitfalls

Joshua works in a Lisp world where almost every toolkit lives in the `COMMON-LISP` package under prefixed internal names, and the public names are exported aliases from `JOSHUA`. That design keeps `tell` and `ask` out of everyone else's way, but it produces a few traps, all of which I tripped over.

**1. Nothing is visible from `CL-USER`.** `tell`, `ask` and `define-predicate` live in `JOSHUA`. From `CL-USER` the call fails with "The function TELL is undefined", and `[foo 1]` reads as nonsense. Use `:Set Lisp Context Joshua` in the Listener, or `(in-package :joshua-user)` and `(joshua:enable-syntax)` in a file.

**2. You cannot simply `(:use :cl :joshua)` in your own package.** A package of your own is a good idea for a serious application, but `defpackage` with `(:use :cl :joshua)` signals a name conflict:

```text
Package error: using a package would cause a name conflict in package MY-EXPERT between JOSHUA:SAY and SAY
```

Three Joshua names collide with symbols that `COMMON-LISP` already exports in NeoGenera: `CLEAR`, `SAY` and `VARIANT`. I verified that shadowing exactly those three solves it:

```lisp
(defpackage :my-expert
  (:use :cl :joshua)
  (:shadowing-import-from :joshua #:clear #:say #:variant))
(in-package :my-expert)
(joshua:enable-syntax)
```

Do not add `:ltms` to the `:use` list: it exports `VALUE-OF` and `EQUATED`, which clash with the `JOSHUA` ones. Write `ltms:value-of` and `ltms:ltms-predicate-model` with the prefix, exactly as the examples do. `JOSHUA-USER` itself needs none of this care, so for scripts and the examples in this book it is the simplest home.

**3. Predicates are symbols, and symbols belong to packages.** A predicate defined in package `A` and one with the same name defined in package `B` are different predicates. I confirmed it with two packages: defining `zzfact` in each gave two entries in `:Show Joshua Predicates`, and an `ask` in the second package did not see a fact told in the first. This is correct Lisp behaviour, but surprising when you split a knowledge base across packages. Keep one package for the knowledge, and pass plain data (strings, numbers, or symbols you intern deliberately) across boundaries.

**4. Constants are symbols too, and `rna` is not `:rna`.** Facts come from elsewhere: a database, a file, another package. If the other side uses keywords, a rule that says `[tagged ?b rna]` will never match `:rna`:

```lisp
(tell [tagged s1 rna])
(ask [tagged s1 :rna] #'print-query)       ; prints nothing
(print (list (eq 'rna :rna) (equal 'rna :rna)))   ; (NIL NIL)
```

Convert at the boundary, for instance with `(intern (symbol-name tag) :joshua-user)`. The next chapter does exactly that when it feeds laboratory records to Joshua.

**5. Quoted lists hide variables.** `'(f ?x)` is a constant list containing a variable *marker*, not a variable. Write `(list 'f ?x)`. And remember the scope rule: `?x` outside any binding form is an error.

**6. The readtable is per file.** `load` rebinds `*readtable*`, so `(joshua:enable-syntax)` lasts to the end of the file that called it. A second file needs its own call.

**7. A `tell` made by a continuation is not seen by the search in progress.** `ask` holds the list of candidates it started with. Told facts do appear to *later* searches:

```lisp
(tell [and [edge a b] [edge a c]])
(ask [edge a ?x] #'(lambda (s) (declare (ignore s))
                     (format t "saw ~A~%" ?x)
                     (tell [edge a ,(intern (format nil "NEW-~A" ?x))])))
(format t "later: ")
(ask [edge a ?x] #'(lambda (s) (declare (ignore s)) (format t "~A " ?x)))
```

```text
saw C
saw B
later: NEW-B NEW-C C B 
```

The first `ask` saw only `C` and `B`; the second sees the new facts too.

## Commands and reference

All the commands can be run from Lisp with `(cp:execute-command "Show Joshua Database")`.

| Command | Does |
|---------|------|
| `:Set Lisp Context Joshua` | selects package `JOSHUA-USER` and Joshua syntax |
| `:Show Joshua Database [pattern] [opposite too]` | the true and false things, optionally only those matching a pattern |
| `:Clear Joshua Database [pattern \| All \| None] [rules]` | untell what matches (or everything); `yes` for the second argument removes the rules |
| `:Show Joshua Predicates`, `:Show Joshua Rules` | the definitions |
| `:Show Rule Definition name` | one rule as written |
| `:Explain Predication pattern` | `explain` for each stored predication that matches |
| `:Show Joshua Objects` | the objects, with slots and values |
| `:Enable`, `:Disable`, `:Reset`, `:Show Joshua Tracing` | tracing |

For instance, `:Show Rule Definition f1` prints the rule back as you wrote it, and `:Explain Predication [p2 ?x]` on a predicate without the LTMS tells you so:

```text
(defrule F1 (:forward)
   if [P1 ?X]
   then [P2 ?X])
[P2 A] is true
 No justifications are kept for this predicate
```

The main functions, by job:

| Job | Functions |
|-----|-----------|
| Define | `define-predicate`, `undefine-predicate`, `defrule`, `undefrule`, `defquestion`, `undefquestion` |
| Database | `tell`, `untell`, `clear`, `reset`, `map-over-database-predications`, `show-database` |
| Query | `ask`, `ask-query`, `ask-query-truth-value`, `ask-derivation`, `copy-object-if-necessary` |
| Continuations | `print-query`, `say-query`, `print-query-results`, `graph-query-results` |
| Lisp in rules | `succeed`, `unify`, `with-unification`, `with-unbound-logic-variables`, `variant`, `different-objects`, `with-atomic-action` |
| Words | `say`, `format-say`, `define-predicate-method`, `with-statement-destructured` |
| TMS | `explain`, `graph-tms-support`, `support`, `unjustify`, `justify`, `joshua-contradiction`, `tms-contradiction`, `tms-hard-contradiction`, `unjustify-culprit`, `*contradiction-policy*` |
| Objects | `define-object-type`, `make-object`, `define-object-method`, `value-of`, `ltms:value-of`, `object-type-of`, `part-of`, `equated`, `add-action`, `remove-action`, `slot-value-of`, `find-object`, `fetch-slot`, `show-objects` |

## What Joshua here does not do

Know the edges. User-defined predicate models (`define-predicate-model`) and the modelling protocol, metering, other truth maintenance systems than the LTMS, and presentation types are not implemented. There is no Zmacs Joshua editing mode; the `Show` commands print text rather than mouse-sensitive displays. Objects are structures, not Flavors instances, so the manual's `(r1 voltage)` accessor becomes `(slot-value-of 'r1 'voltage)`. Truth values are the keywords `:true`, `:false`, `:unknown` and `:contradictory`, not numbers. The database is a hash-indexed store rather than a discrimination net, and forward rules join a new fact with the database as it arrives rather than keeping a Rete network, but the observable behaviour (what fires, in what order, with what justifications) follows the manual. Backward chaining recurses on the Lisp stack and has no tabling.

One small mismatch between documentation and code: the design notes and the manual say that `JOSHUA-USER` uses `COMMON-LISP`, `JOSHUA` and `LTMS`. In the build I ran, its use list is `JOSHUA` and `COMMON-LISP` only, so `ltms:` prefixes are always required, as the examples show.

## Exercises

1. **Penguin refinement.** Extend the `flies` rule so that a bird flies unless it is *known* to be a penguin or *known* to be injured. Add a second backward rule `[can-migrate ?x]` that requires `[flies ?x]`. Use `print-query-results` to show why `tweety` can migrate and observe the "It is not the case" lines.
2. **Another diagnosis.** Add two causes to the PCR consultant (for example "primer-dimer" depends on a *new* symptom, and "contamination" on a band in the no-template control). Make the new symptoms ask their questions with `say` wording of your own, and confirm with a scripted `*question-input*` that a question is never asked twice in one consultation and that `forget-consultation` resets everything.
3. **Configuration with a preference.** In the workstation configurator, add a requirement `[requirement prefer-socket am5]` and a Lisp function that sorts the results so that builds on the preferred socket come first, then by price. Then add a second `banned` fact for a memory kit and verify it disappears from every answer, without editing the rule.
4. **Monitor with three sources.** Add a third evidence source `[snmp-timeout ?h]` as an assumption that also justifies `unreachable`. Tell all three for one host, then tell `[not [alert host]]` under each of `:retract-new` and `:retract-old`. Predict, then check, which assumptions survive, and explain why in terms of "every way of deriving it".
5. **A truth-maintained slot.** Define a `heater` object type with a truth-maintained `setpoint` slot and an attached action that prints each change. Write a function `new-setpoint` that changes the value *without* a policy by first `unjustify`ing the old predication. (Hint: find it with `slot-current-predication` after `fetch-slot`.)

## Where to go next

The built-in manual for this chapter is `:doc joshua-manual`, and the design notes are in `docs/design/joshua.md`. The runnable examples are `examples/18-joshua.lisp` and the four knowledge bases in `examples/joshua/` (animal identification with explanation, family relations with backward rules, a car diagnosis with questions and contradictions, and the voltage divider). The next chapter introduces Statice, NeoGenera's persistent object database, and ends by connecting it to the Joshua rules you have just learned: laboratory records are read out of a transactional store, reasoned over here, and the findings are written back.
