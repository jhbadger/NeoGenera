# Debugging and Inspecting

*This chapter is about what to do when a program does not work. You will learn to read the debugger's report, move around the stack, repair a definition while the program is stopped, and carry on; to find out why a program gives a wrong answer without any error, with `trace`, the stepper, breakpoints and advice; to examine data with the Inspector and the structure of flavors and classes with the Examiner; and to use the cross-reference tools, the editor's compiler warnings and the notification system. Every technique is applied to a small order-pricing program that is broken on purpose.*

## The attitude of the debugger

On many systems an error ends the program and leaves you with a message and a line number. In NeoGenera an unhandled error **stops where it happened**. The stack is intact, the data is intact, and you are in a read-eval-print loop that can look at all of it. You can examine the arguments of any function that is in progress, evaluate forms, redefine the broken function, and then either resume the computation or abandon it. Nothing is lost, so the usual question is not "how do I reproduce this?" but "what do I want to look at first?".

The tools of this chapter fit into four groups.

| Question | Tools |
|---|---|
| *What went wrong?* An error was signalled | the debugger: condition, restarts, backtrace, frames |
| *Why is the answer wrong?* No error, wrong value | `trace`, the stepper, breakpoints, `advise`, tests |
| *What is this thing?* | `describe`, the Inspector, the Class and Flavor Examiner |
| *What else is affected?* | `who-calls` and friends, the editor's caller lists and compiler warnings |

> **Note.** All the transcripts below were produced by feeding a real NeoGenera 1.1.0 line-mode Listener from a file, so the text is exactly what the system printed. The window Listener shows the same information with clickable restarts and frames. Where the window system offers something that the line Listener does not (or the reverse) the text says so; behaviour I could not run, because it needs a terminal with a mouse, is taken from the manuals and marked as such.

## The program under test

Here is the program we will debug. It prices an order: each line is a SKU, a quantity and a unit price; large quantities get a discount; the total has tax added. Put it in a file `orders.lisp` and load it. (The bugs are deliberate; resist the urge to fix them by reading.)

```lisp
;;; orders.lisp -- a small order-pricing program with deliberate bugs.

(defvar *tax-rate* 0.2 "Sales tax, as a fraction.")

(defstruct line-item sku qty price)

(defun read-order (rows)
  "Turn rows of (sku qty price) into LINE-ITEM structures."
  (mapcar (lambda (row)
            (make-line-item :sku (first row) :qty (second row) :price (third row)))
          rows))

(defun discount-rate (qty)
  "The fraction taken off a line of QTY items."
  (cond ((> qty 100) 0.15)
        ((> qty 10) 0.05)
        (t 0)))

(defun line-total (item)
  "The price of one line, after the quantity discount."
  (let ((qty (line-item-qty item)))
    (* qty (line-item-price item) (+ 1 (discount-rate qty)))))

(defun order-subtotal (items)
  (reduce #'+ (mapcar #'line-total items)))

(defun apply-tax (amount)
  (* amount (+ 1 *tax-rate*)))

(defun order-total (items)
  "The amount to charge for ITEMS, tax included."
  (apply-tax (order-subtotal items)))
```

Start the Listener and load it. In the line-mode Listener a debugging session is a conversation on standard input, which is how these transcripts were made. (`bin/neogenera` starts it; `bin/neogenera --ui` starts the window system.)

```text
CL-USER> (load "orders.lisp")
T
CL-USER> (defvar *order* (read-order '(("A100" 2 9.5) ("B200" 1 "4.50") ("C300" 12 1.25))))
*ORDER*
```

The second row has its price as a string, `"4.50"`, as if it had been read straight from a text file. That is our first bug.

## Reading an error report

```text
CL-USER> (order-total *order*)

Error: The value "4.50" is not of type NUMBER
  [Condition of type SIMPLE-TYPE-ERROR]
Restarts:
  0: [ABORT] Return to the Listener top level
Backtrace (innermost first; :BT for more, :HELP for commands):
  0: (LINE-TOTAL #S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE "4.50"))
  1: (MAPCAR #<COMPILED-FUNCTION LINE-TOTAL> (#S(LINE-ITEM :SKU "A100" :QTY 2 :PRICE 9.5) #S(LINE-ITEM... NIL)
  2: (ORDER-SUBTOTAL (#S(LINE-ITEM :SKU "A100" :QTY 2 :PRICE 9.5) #S(LINE-ITEM...)
  3: (ORDER-TOTAL (#S(LINE-ITEM :SKU "A100" :QTY 2 :PRICE 9.5) #S(LINE-ITEM...)
  4: (CL::%LISTENER-EVAL-AND-PRINT (ORDER-TOTAL *ORDER*))
     ... 3 more frames
debug 1>
```

The report has four parts, and each answers a different question.

1. **The message.** *The value "4.50" is not of type NUMBER.* The `*` in `line-total` received a string. This alone tells you the *kind* of mistake.
2. **The condition type.** `SIMPLE-TYPE-ERROR`. Handlers are selected by type, so this is the name you would use in a `handler-case`.
3. **The restarts.** Ways to continue. Here there is only one, `ABORT`, "Return to the Listener top level". We will meet programs that offer more.
4. **The backtrace.** The functions that are *in progress*, innermost first, each with its argument values, abbreviated when long. Frame 0 is `line-total` with the offending item. Frame 1 is `mapcar` calling it, frames 2 and 3 are our own functions, and frames 4 onwards are the Listener itself. Read upwards from frame 0 to answer "how did we get here?".

The prompt has become `debug 1>`. You are in a nested read-eval-print loop at *debug level 1*. In the window system the prompt reads `CL-USER debug 1>`, and the restarts and frames are clickable.

### The debugger commands

Type `:help` to see them:

```text
debug 1> :help
Debugger commands:
  N              invoke restart number N
  :restarts      list restarts          :bt [N]    backtrace (N frames)
  :frame N       select frame N         :edit [N]  edit the function of frame N
  :abort         return to previous level   :continue  invoke CONTINUE
  :return FORM   return FORM's values from the selected frame
  :retry         run the selected frame again
  :help          this message           any Lisp form is evaluated
```

| Command | What it does |
|---|---|
| a number `N` | invoke restart N |
| `:restarts` | list the restarts again |
| `:bt N` | show N frames of the backtrace (the first five are shown automatically) |
| `:frame N` | select frame N and print its arguments; they are put in `*frame-args*` |
| `:edit [N]` | edit the function of frame N (needs the editor; in the window Listener, right-click the frame instead) |
| `:abort` | leave this debug level (go to the previous level, or the top level) |
| `:continue` | invoke the `CONTINUE` restart, if the error has one |
| `:return FORM` | make the selected frame return the values of `FORM` to its caller |
| `:retry` | run the selected frame again with its arguments as they are now |
| any Lisp form | evaluate it where the error happened |

In the window Listener the same commands are written as words: `:Return From Frame N FORM` and `:Retry Frame N`, and a frame's right-click menu offers *Retry this frame*. Clicking a restart invokes it. A restart that takes a value (`use-value`, say) is invoked in the window Listener by typing the restart number and then a form: `1 42`.

> **Gotcha.** Three things differ in the line-mode Listener of this build, and I report them as I saw them. (1) A bare `:bt` with no number reads the *next input line* as its argument and throws it away; give it a count (`:bt 10`) and it works. (2) `1 42` does not pass a value to restart 1: the line-mode Listener invokes restart 1 and then evaluates `42`. To invoke a restart that wants a value, call it as a function: `(invoke-restart 'use-price 4.5)`. (3) `:retry` is accepted but did not run the frame again in my tests (the debugger's code treats it as a no-op before it reaches the command table); `:return` works, and so does fixing the data and re-evaluating the original form. The window Listener has its own debugger implementation, and the manual documents `:retry` there.

### Looking at a frame

```text
debug 1> :frame 0
  0: (LINE-TOTAL #S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE "4.50"))
       arg 0 = #S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE "4.50")
  (arguments are available as *FRAME-ARGS*)
debug 1> *frame-args*
(#S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE "4.50"))
debug 1> (inspect (car *frame-args*))
#S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE "4.50")
  is of type line-item
  SKU: "B200"
  QTY: 1
  PRICE: "4.50"
```

Everything we need is on the screen: the second item has a string price. `*frame-args*` is the list of the selected frame's arguments, and because it is a live list of live objects, you can change them.

> **Note.** The debugger does not show *local variables*. The source of the debugger says so ("Not implemented: local variables"), and typing a local's name, `qty` here, gives an unbound-variable error at a nested debug level. What you do have is each frame's arguments, the special variables with the values they had at the error, and every global. When you need a local, look at the argument it was computed from, or add a `(print qty)`, or use `trace` and the stepper below.

### Repairing and resuming

There are two ways to carry on without starting over. The first is to fix the *data* and ask for the same value again. The second is to supply the missing value yourself with `:return`:

```text
debug 1> :frame 0
...
debug 1> :return 4.5
47.1
CL-USER>
```

`:return 4.5` makes frame 0, `(line-total ...)`, return 4.5 to its caller, and the computation continues from there: `mapcar` collects the rest, `order-subtotal` adds them up, the tax is applied, and the Listener prints the final answer, 47.1, and prompts again at the top level. The debug level is gone. We did not touch the source, and the program carried on from the middle of a six-deep call.

The 47.1 is a bit of foreshadowing: with those prices, a correct program would not print it. We will come back to that.

### Restarts: the program's own ways back

A **restart** is a named way for the program to continue. The Listener always provides `ABORT`. Library code and your own code can add others, and the debugger lists them. Add one to our program: a function that retries a line with a corrected price.

```lisp
(defun priced-line-total (item)
  "LINE-TOTAL with a restart that lets the user supply a corrected price."
  (restart-case (line-total item)
    (use-price (p)
      :report "Use another price for this item"
      (setf (line-item-price item) p)
      (line-total item))))
```

```text
CL-USER> (defvar *bad* (make-line-item :sku "B200" :qty 1 :price "4.50"))
*BAD*
CL-USER> (priced-line-total *bad*)

Error: The value "4.50" is not of type NUMBER
  [Condition of type SIMPLE-TYPE-ERROR]
Restarts:
  0: [USE-PRICE] Use another price for this item
  1: [ABORT] Return to the Listener top level
...
debug 1> (invoke-restart 'use-price 4.5)
4.5
CL-USER> *bad*
#S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE 4.5)
```

The restart ran the code in its clause: it stored the new price in the item and computed the line again, and the whole call returned 4.5. A restart is the right design when the *caller* of a failing function knows a sensible recovery (use a default, skip the item, ask the user) that the failing function does not. The restart is established where the knowledge is, and invoked wherever the decision is made, in the debugger, by a `handler-bind` clause, or interactively.

Some standard forms establish restarts for you. `check-type` offers `STORE-VALUE` ("Supply a new value of the correct type"):

```text
CL-USER> (defun price-of (qty) (check-type qty (integer 0 *)) (* qty 2))
PRICE-OF
CL-USER> (price-of -3)

Error: The value -3 is not of type (INTEGER 0 *)
Restarts:
  0: [STORE-VALUE] Supply a new value of the correct type
  1: [ABORT] Return to the Listener top level
debug 1> (invoke-restart 'store-value 5)
10
```

`assert` in this system offers only `ABORT`. `(break "message" args...)` enters the debugger deliberately, with a `CONTINUE` ("Return from BREAK") restart; `(cerror "Go on anyway" "Something odd: ~A" 7)` does the same with your own continue message. In both, `:continue` goes on.

### Nested errors and leaving the debugger

An error while you are in the debugger enters a deeper level (`debug 2>`), listing restarts for each level:

```text
debug 1> x

Error: The variable X is unbound
  [Condition of type %UNBOUND-VARIABLE]
Restarts:
  0: [ABORT] Return to debug level 1
  1: [ABORT] Return to the Listener top level
...
debug 2> :abort
; Back at debug level 1
debug 1>
```

`:abort` leaves one level; `:abort` again leaves the debugger. Quitting the Listener leaves them all. There is a limit of eight nested levels, after which errors are only reported. Setting the environment variable `NG_NODEBUG` turns the interactive debugger off, which is what you want for unattended runs: errors are reported and the evaluation is abandoned.

> **Gotcha.** Runaway recursion is not recoverable the way an ordinary error is. Defining `(defun forever (n) (+ 1 (forever (+ n 1))))` and calling it ends with `Error: Control stack exhausted (VM)`. In the line-mode Listener I tried, the error did not enter a `debug 1>` level at all: the Listener printed its banner again and came back at a fresh top level (my definitions were still there). Under a `handler-case` for `error` the condition is catchable. Think of it as a design signal: a recursion that deep should be a loop.

## When there is no error: finding a wrong answer

Back to the 47.1. Load the order from numbers only (no string price), and ask for the total:

```text
CL-USER> (defvar *good* (read-order '(("A100" 2 9.5) ("B200" 1 4.5) ("C300" 12 1.25))))
*GOOD*
CL-USER> (order-total *good*)
47.1
```

By hand: line A is 2 × 9.50 = 19.00 with no discount; line B is 4.50; line C is 12 × 1.25 = 15.00 less 5 per cent (12 is more than 10), so 14.25; the subtotal is 37.75, and with 20 per cent tax the order is 45.30. The program says 47.1. There is no error, so no debugger. Time for the other tools.

### Trace

`trace` wraps a function so that each call and return is printed, with indentation for nesting:

```text
CL-USER> (trace line-total discount-rate)
(LINE-TOTAL DISCOUNT-RATE)
CL-USER> (order-total *good*)
0: (LINE-TOTAL #S(LINE-ITEM :SKU "A100" :QTY 2 :PRICE 9.5))
  1: (DISCOUNT-RATE 2)
  1: DISCOUNT-RATE returned 0
0: LINE-TOTAL returned 19.0
0: (LINE-TOTAL #S(LINE-ITEM :SKU "B200" :QTY 1 :PRICE 4.5))
  1: (DISCOUNT-RATE 1)
  1: DISCOUNT-RATE returned 0
0: LINE-TOTAL returned 4.5
0: (LINE-TOTAL #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25))
  1: (DISCOUNT-RATE 12)
  1: DISCOUNT-RATE returned 0.05
0: LINE-TOTAL returned 15.75
47.1
CL-USER> (untrace)
```

Lines A and B are right. Line C: `discount-rate` returns 0.05, which is right, but `line-total` returns 15.75, which is 15.00 *plus* 5 per cent. The bug is in how `line-total` uses the rate. The trace has narrowed the search from the whole program to one expression.

`(trace)` with no arguments returns the list of traced functions, `(untrace)` with no arguments removes them all, and `(trace (line-total :step))` single-steps every call of a function. In the window system `:trace fn` does the same, and a right click on a function name in the Listener offers *Trace*.

### The stepper

To see *inside* a call, step through it. `step` evaluates a form and pauses at each function call, asking what to do:

```text
CL-USER> (step (line-total (third *good*)))
Step: (THIRD (#S(LINE-ITEM :SKU "A100" ...) ... ))
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >
  => #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25)
Step: (LINE-TOTAL #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25))
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- s
Step: (LINE-ITEM-QTY #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25))
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- n
  => 12
Step: (LINE-ITEM-PRICE #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25))
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- n
  => 1.25
Step: (DISCOUNT-RATE 12)
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- n
  => 0.05
Step: (+ 1 0.05)
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- n
  => 1.05
Step: (* 12 1.25 1.05)
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >       <- n
  => 15.75
  => 15.75
15.75
```

(I typed the keys marked with arrows; the first prompt answered itself, because when the Listener is fed from a pipe the stepper's first read takes the rest of the line that contained the `step` form. At a keyboard you answer every prompt.)

There it is: `(+ 1 0.05)`, a multiplier of 1.05, where a discount needs `(- 1 0.05)`. The stepper shows each call with its *argument values already substituted* (not the source variables), which is exactly what you need to spot a wrong operator. It steps into functions you defined at the Listener or loaded from a file (they keep their source) and treats built-in functions as units. `n` steps over a call, `c` runs to the end without stopping, `q` abandons the evaluation.

In the window Listener the stepper takes single keys instead of lines: Space or `S` steps into, `N` next, `U` finishes the current function and stops again in its caller (up), `X` finishes without more stepping (exit), `Q` quits, `T` prints the call in full, `G` pretty-prints it, `E` edits the function being called while the stepper waits, and `B` enters the debugger with `step-form`, `step-values` and `step-value` bound to the call and its argument values. `:step-trace expr` (or `(step-trace form)`) prints every call and value without stopping at all, like a very detailed trace.

### Breakpoints

A trace prints everything and a step stops at everything. A **breakpoint** stops only where you ask. NeoGenera sets breakpoints at a function's *entry*, with an optional condition. Stop in `line-total` only for big lines:

```text
CL-USER> (set-breakpoint 'line-total :action :show-args
                         :conditional (lambda (item) (> (line-item-qty item) 10)))
#<BREAKPOINT LINE-TOTAL>
CL-USER> (show-breakpoints)
LINE-TOTAL  action SHOW-ARGS  condition (function)  taken 0 times
CL-USER> (order-total *good*)
; Breakpoint in LINE-TOTAL: (LINE-TOTAL #S(LINE-ITEM :SKU "C300" :QTY 12 :PRICE 1.25))

Error: Breakpoint in LINE-TOTAL
  [Condition of type SIMPLE-CONDITION]
Restarts:
  0: [CONTINUE] Return from BREAK
  1: [SINGLE-STEP] Single step through LINE-TOTAL
  2: [ABORT] Return to the Listener top level
...
debug 1>
```

The first two lines were not taken (their quantity is 2 and 1); the third was. You are in the debugger *at the entry of the call*, with the call's arguments in `*frame-args*`, and three ways forward. `:continue` runs the call at full speed. The `SINGLE-STEP` restart (or `(single-step)`, or the window command `:single step`) runs it under the stepper from its first form, as above, if the function's source was recorded. `ABORT` gives up. `:action` is `:show-all` (arguments and variables, the default), `:show-args`, `:show-locals`, `nil`, or a function of the arguments; `:conditional` is `:always`, `:once`, `:never`, or a function of the arguments. `(clear-breakpoint 'line-total)` and `(clear-all-breakpoints)` remove them.

The window commands are `:set breakpoint FUNCTION [:action ...] [:conditional ...]`, `:show breakpoints`, `:clear breakpoint FUNCTION`, `:clear all breakpoints [FUNCTION]` and `:single step`; the right button on a function name offers *Set breakpoint at entry*; and in the editor `M-x Set Function Breakpoint`, `Clear Function Breakpoint` and `List Function Breakpoints` do the same.

> **Gotcha.** Breakpoints are refused on *system* functions, because other parts of the system would hit them. I defined a toy function called `square` in `CL-USER` and `set-breakpoint` answered: "SQUARE is a system function: a breakpoint there could be hit by the system itself. Use :force t if you mean it". NeoGenera's own library lives in the `common-lisp` package, which `CL-USER` uses, so a short, obvious name for a throwaway function may already belong to the system, and your `defun` replaces the system's definition. Check with `apropos` before you name a function, and give a real program a package of its own, as the previous chapter does.

A breakpoint is at entry only. There is no breakpoint at an arbitrary instruction and no single-stepping of compiled code instruction by instruction; that is a deliberate limit, because the machine's code is not a debugging medium.

### Advice: testing a theory without editing

`advise` wraps extra code around a function. It is how you test "what if this returned a different value?" without touching the source file:

```text
CL-USER> (advise discount-rate :after negate nil (setq values (list (- (car values)))))
DISCOUNT-RATE
CL-USER> (order-total *good*)
45.3
CL-USER> *advised-functions*
(DISCOUNT-RATE)
CL-USER> (describe-advice 'discount-rate)
DISCOUNT-RATE :AFTER advice NEGATE
CL-USER> (unadvise discount-rate)
DISCOUNT-RATE
```

The theory "if the discount had the opposite sign, the answer would be right" is confirmed: 45.3 is the hand-calculated total. The three kinds of advice: in `:before` advice, `arglist` is the list of the arguments (change it and the function receives something else); in `:after` advice `values` is the list of results (change it and the caller gets something else, as above); `:around` advice runs `:do-it` to call the function. The third argument is the advice's name (the same class and name replace it), the fourth places it among the others (`nil` means last). `(unadvise name)`, `(unadvise name :after)` and `(unadvise)` remove advice. `trace` and advice combine in either order.

Now make the real fix and *keep a test* so the bug cannot come back:

```lisp
(defun line-total (item)
  "The price of one line, after the quantity discount."
  (let ((qty (line-item-qty item)))
    (* qty (line-item-price item) (- 1 (discount-rate qty)))))
```

```text
CL-USER> (order-total *good*)
45.3
```

The other bug, the string price, is fixed at its source, when the order is read, by a `coerce-price` that accepts numbers, reads strings such as `"4.50"`, and otherwise signals an error:

```lisp
(defun coerce-price (p)
  "P as a number: numbers pass, strings such as \"4.50\" are read, anything else is an error."
  (cond ((realp p) p)
        ((stringp p) (let ((x (read-from-string p)))
                       (if (realp x) x (error "Not a price: ~S" p))))
        (t (error "Not a price: ~S" p))))
```

with `(coerce-price (third row))` in `read-order`. Tests for both, using the framework from the previous chapter:

```lisp
(deftest discount-boundaries
  (is-equal 0 (discount-rate 10))
  (is-equal 0.05 (discount-rate 11))
  (is-equal 0.05 (discount-rate 100))
  (is-equal 0.15 (discount-rate 101)))

(deftest line-total-discounts
  (is-equal 19.0 (line-total (make-line-item :sku "A" :qty 2 :price 9.5)))
  (is (< (abs (- 14.25 (line-total (make-line-item :sku "C" :qty 12 :price 1.25)))) 0.001)))

(deftest string-prices
  (let ((total (order-total (read-order '(("A" 1 "10.0"))))))
    (is (< (abs (- 12.0 total)) 0.001)))
  (signals-error (coerce-price "abc")))
```

Run against the *buggy* program they would have caught both faults, which is the best argument for writing them first:

```text
(RUN-TESTS)
FAIL LINE-TOTAL-DISCOUNTS: (< (ABS (- 14.25 (LINE-TOTAL (MAKE-LINE-ITEM :SKU "C" :QTY 12 :PRICE 1.25)))) 0.001)
FAIL STRING-PRICES: (TEST-BODY STRING-PRICES) (:ERROR #<SIMPLE-TYPE-ERROR "The value \"10.0\" is not of type NUMBER">)
3 tests, 7 checks, 2 failures
```

Notice the second failure. A test that *signals* an error is reported as `TEST-BODY` with the condition, rather than entering the debugger. Against the fixed program: `3 tests, 8 checks, 0 failures`, and `(order-total (read-order '(("A100" 2 9.5) ("B200" 1 "4.50") ("C300" 12 1.25))))` returns 45.3. Boundary tests like `discount-boundaries` are worth the three lines: the `>` versus `>=` in `discount-rate` is exactly the kind of thing that is wrong by one.

## Inspecting data

`describe` prints a summary of an object. `inspect` prints a summary of its components, and in the window system opens the **Inspector**, a window you can navigate. In the line Listener `inspect` prints the same components and returns:

```text
CL-USER> (inspect (make-line-item :sku "A" :qty 2 :price 9.5))
#S(LINE-ITEM :SKU "A" :QTY 2 :PRICE 9.5)
  is of type line-item
  SKU: "A"
  QTY: 2
  PRICE: 9.5
CL-USER> (inspect (make-instance 'thing))
#<THING>
  is of type thing
  NAME: "w"
  SIZE: 3
CL-USER> (inspect 'car)
CAR
  is of type symbol
  function: #<PRIMITIVE CAR>
  documentation: Return the first element of a list; `(car nil)` is `nil`. `setf`able.
  plist: (%DOC-FUNCTION "Return the first element of a list; ..." %SETF-FN %SETCAR)
  package: #<PACKAGE COMMON-LISP>
```

The window Inspector (`:inspect expr`, `(inspect obj)`, F9 then `I`, or a right-click *Inspect* on any printed result) shows the components of lists, vectors, structures, CLOS instances, hash tables, functions, symbols, packages, classes and numbers. **Click a value** to descend into it; Backspace goes back; `:set-entry N expression` changes component N to the value of an expression, which is how you repair a data structure in a stopped program. Because everything printed in the window Listener is a presentation, you rarely need to type: the right-click menu on a backtrace frame, a returned value or a structure offers *Inspect*.

A **data frame** opens in a spreadsheet-style Inspector (`(inspect df)`, or `inspect-dframe`) with the column names and row numbers frozen: arrow keys move a cell, `s` sorts by a column, `/` searches every cell, `n` and `N` step through matches, `j` jumps to a row number or a column name, Return inspects a cell, `c` inspects a whole column as a vector and `q` closes it. The inspector only shows; it never changes the frame.

In the debugger, `(inspect (car *frame-args*))` is the quickest way to see an argument in full, as we did above, and `:inspect *order*` after a run shows what a program left behind.

## The Flavor and Class Examiner

The Inspector answers "what is in *this object*?". The Examiner answers "what is this *kind* of object made of, and what happens when I send it a message?". It works on flavors and CLOS classes alike, because a flavor is a class. Here is a bug that only the Examiner finds easily.

An invoice flavor has a `:total` message that returns the subtotal. A `taxed` mixin is supposed to add 20 per cent tax; the programmer wrote its method as a daemon that runs *after* the primary method:

```lisp
(defflavor invoice-base ((subtotal 0)) () :inittable-instance-variables :gettable-instance-variables)
(defmethod (invoice-base :total) () subtotal)

(defflavor taxed () ())
(defmethod (taxed :after :total) () (* 1.2 (send self :subtotal)))

(defflavor taxed-invoice () (taxed invoice-base))
```

```lisp
(send (make-instance 'taxed-invoice :subtotal 100) :total)     ; => 100
```

The answer should be 120. The tax is calculated somewhere, but is not used. Ask the Examiner how `:total` is handled. In the window Listener the command is `:Show Flavor Handler taxed-invoice :total`; from Lisp it is `examine-handler`:

```lisp
(examine-handler 'taxed-invoice :total)
```

```text
The handler for :total of an instance of taxed-invoice is a combined method, with method-combination type :daemon.
The methods in the combined method, in order of execution, are:
  primary      invoice-base
  after        taxed :after
```

There it is. The value comes from the primary method; the `:after` method runs, but with the daemon method combination the values of `:after` methods are discarded. To change the *result*, the mixin needs a wrapper around the primary method. A whopper does that:

```lisp
(defwhopper (taxed :total) () (* 1.2 (continue-whopper)))
```

```text
The methods in the combined method, in order of execution, are:
  whopper      taxed :whopper
  primary      invoice-base
  after        taxed :after
```

```lisp
(send (make-instance 'taxed-invoice :subtotal 100) :total)     ; => 120.0
```

(The old `:after` method is still there and now harmless; delete it.) With `:code yes` the Examiner prints a *template* of the combined method, which shows the structure the order comes from:

```text
(defun (flavor:combined :total taxed-invoice) (self &rest args)
  (whopper
    (flavor:method :total :whopper taxed)
    (lambda (&rest more)
      (progn
        (multiple-value-prog1
          (apply (flavor:method :total invoice-base) self args)
          (apply (flavor:method :total :after taxed) self args))))))
```

It is a picture, not the code the system runs, but it shows the nesting: the wrapper outermost, the primary and the `:after` inside it.

### The commands

Every command takes a flavor or class name, then options written as keywords; a keyword may be abbreviated to a unique prefix, a yes/no option takes `yes` or `no`, and every command that takes options also takes `:output-destination window`. The two columns of this table are interchangeable: `:Show Class Superclasses` on a flavor lists its components.

| Flavor command | Class command | Shows |
|---|---|---|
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

Three of them are worth seeing in output. *Components*, from `(examine-components 'taxed-invoice)`, is an outline in method-search order:

```text
taxed-invoice
  taxed
  invoice-base
  vanilla-flavor
```

*Dependents* answers "what breaks if I change this?": `(examine-dependents 'shape)`, for a `shape` flavor that a `box` flavor is built on and a `logging-box` flavor builds on in turn, prints

```text
shape
  box
    logging-box
```

And *differences* compares two flavors, here `box` and `logging-box`, which differ only in an `:after` daemon on `:area`:

```text
box and logging-box have common components:
  box
  coloured
  shape
  vanilla-flavor

logging-box has other components:
  logging-box

Differences in handling of :area
  from box to logging-box:
    logging-box after  [added]

18 operations handled identically
```

For a CLOS class the same commands present the class view. For a `bird` that subclasses `animal`, `(examine-handler 'bird 'speak)` lists the applicable methods in the order the standard method combination runs them:

```text
The generic function speak performs speak on an instance of bird with the standard method combination.
The applicable methods, in order of execution, are:
  before       :before (bird)
  primary      (bird)
  primary      (animal)
```

and `(examine-class 'box)` prints a summary (components, dependents, instance variables, init keywords, messages, where it is defined). The data-returning functions are `examinable-kind` (`:flavor`, `:class` or `nil`), `operation-methods`, `flavor-combined-methods`, `class-combined-methods` and `method-source-location`.

### Edit Methods and Edit Combined Methods

Two editor commands (also `:Edit Methods`, `:List Methods`, `:Edit Combined Methods` and `:List Combined Methods` in the Listener) put the Examiner's answers in the editor:

* **Edit Methods** asks for an operation, a message such as `:total` or a generic function such as `print-object`, finds every method for it on any flavor and any class, and visits the source of the first. `C-.` moves to the next possibility; `C-x C-.` lists them all.
* **Edit Combined Methods** asks for an operation and then a flavor or class, and visits the methods that make up that flavor's handler *in the order they run*, so reading the source top to bottom is reading the execution order.

A method made automatically (the reader of a `:gettable-instance-variables` variable, a slot accessor) has no definition of its own; its entry is marked `(made by defflavor)` or `(made by defclass)` and goes to the form that made it. Methods defined at the Listener or in a buffer never saved have no file and report "No source recorded".

## Cross reference: finding what else is affected

Before you change a function, find out who uses it. The functions are `who-calls`, `who-references` (readers of a variable), `who-sets` (writers), `who-binds`, `callees` (what a function calls) and `definition-locations` (where it is defined). In the window system each has a command (`:who-calls fn`, `:who-references var`, `:who-sets var`, `:callees fn`, `:who-defines name`) that shows the answer in a window of clickable names, and each is on the right-click menu of a function name.

```lisp
(who-calls 'discount-rate)       ; => (LINE-TOTAL)
(callees 'order-total)           ; => (APPLY-TAX ORDER-SUBTOTAL)
(who-references '*tax-rate*)     ; => (APPLY-TAX)
```

The answers come from scanning the bytecode of every compiled function, macro expander and method for the instructions that call a function or touch a global. There are three consequences you need to know.

* **Open-coded calls are invisible.** `car`, `cons`, `+`, the comparisons and a few more are compiled to instructions, not calls, and so are not reported. A `who-calls` on `+` will not find everything that adds.
* **`callees` shows the compiler's helpers too.** A function with `&key` arguments lists `CL::%CHECK-KEYS` and `CL::%GETF-KEY`, and a `defstruct` accessor shows up as a call. Ignore the `%` names.
* **The table is built once, and is not rebuilt automatically.** The first query scans the system, and later queries use that table. In a session I defined `aa`, `bb` and `cc`, asked `(who-calls 'bb)` and got `(AA)`; after defining `cc` (which also calls `bb`) the answer was still `(AA)`. `(xref-build)` rescans (about 14,000 functions) and the answer became `(AA CC)`. The editor's `list-callers` and `edit-callers` rebuild it first, so they are always current; the Listener functions and commands are only as current as the last build. When in doubt, call `(xref-build)`.

In the editor, `M-x list-callers` lists the callers of a name in a buffer and `M-x edit-callers` visits each with the cursor on the use; `` C-x ` `` goes on to the next place and `M-g p` back. `M-.` on a name visits its definition. This is the loop for a rename: list the callers, edit each, compile the changed definitions (`M-x compile-changed-definitions`), and run the tests.

## Compiler warnings in the editor

A caller list finds mistakes you *know* to look for. The editor also finds some by itself, when you evaluate Lisp from a buffer. Here is a second, broken version of the order functions, as it might be typed in a buffer:

```lisp
(defun order-total (prices qty)
  (let ((subtotal (apply-discount (reduce #'+ prices) 0.1 :extra))
        (unused 5))
    (* subtotal qty tax-rate)))

(defun apply-discount (amount rate) (* amount (- 1 rate)))

(defun report (prices)
  (format t "Total: ~A~%" (order-total prices)))
```

Evaluate the buffer (`C-c C-c` on each definition, or evaluate the region or the buffer) and the echo area says how many warnings were collected: `[4 compiler warnings: M-x Edit Compiler Warnings]`. Press `C-c C-w` to visit them. These are the four it found, the texts exactly as the editor builds them:

```text
Unused variable UNUSED
Undefined variable TAX-RATE
APPLY-DISCOUNT is called with 3 arguments, but it takes (amount rate)
ORDER-TOTAL is called with 1 argument, but it takes (prices qty)
```

Each warning is a *place*: `C-c C-w` puts the cursor on the form that caused the first, `C-.` or `` C-x ` `` goes to the next, `M-g p` to the previous, and `C-x C-.` lists them all (`RET` visits the line, `q` leaves). The commands are:

| Command | Action |
|---|---|
| `M-x edit-compiler-warnings` (`C-c C-w`) | visit each warning in every Lisp buffer |
| `M-x list-compiler-warnings` | list them in a buffer |
| `M-x edit-compiler-warnings-of-buffer` | only this buffer's |
| `M-x clear-compiler-warnings` | forget them |

Three details make this practical rather than noisy:

* **Order does not matter.** `apply-discount` is called before it is defined, and at that moment it is "undefined"; because the editor re-checks the warnings against the definitions as they are *whenever you list them*, the undefined-function warning turned into a wrong-argument-count warning when the definition arrived with a different lambda list, and it would have vanished had the arities matched.
* **Only real unused variables.** A variable is reported only when its name appears nowhere in the code it scopes over. Variables that `dotimes`, `dolist`, `loop` or `destructuring-bind` bind are never reported, and `(declare (ignore x))` or `ignorable` silences one.
* **Re-evaluate to refresh.** Evaluating a definition again replaces that definition's warnings and leaves the others; unused-variable warnings go only when you evaluate the corrected text.

In Pascal, Oberon, FORTRAN, C, Prolog and ASM buffers `C-c C-w` shows *that language's* own warnings in the same way.

> **Note.** The transcripts above came from running the same analysis the editor runs (`form-unused-variables`, the analyser's notes and the editor's warning text) in a script, because the keys need a window. The behaviour of `C-c C-w` and `C-.` is from the editor manual.

## Notifications and background processes

Some problems do not happen in the Listener you are looking at. A long computation in a background process can fail while you are typing something else. The window system tells you through **notifications**: each is shown on the bottom line until your next key or click, and counted in the who-line (`Notifications: 2`) until you have read it. The newest 200 are kept.

| Command | |
|---|---|
| `:notifications` | show the new ones, oldest first, and mark them read; `:notifications all` shows every one |
| `:clear-notifications` | forget them |
| `:remind 90 stir the sauce` | a notification of kind `:reminder` after 90 seconds |

From Lisp, `notify` records one, `show-notifications` and `clear-notifications` are the functions, and `*notifications*` is the list:

```lisp
(notify "Nightly import finished" :kind :info :source "import")
;; => #<NOTIFICATION 1 info "Nightly import finished">
(show-notifications)
;; prints:  14:55:43  info import: Nightly import finished
```

An error in a background process is a notification of kind `:error`. Start a process with `process-run-function`, giving a list of options (a name, and `:notify t` for a notification when it finishes) and a function:

```lisp
(defun slow-import (n) (process-sleep 0.05) (car n))     ; (car 42) is a bug
(defvar *p* (process-run-function '(:name "Nightly import" :notify t) #'slow-import 42))
(process-wait "Waiting" (lambda () (not (process-active-p *p*))))
(process-state *p*)                           ; => :ERROR
(princ-to-string (process-error *p*))         ; => "The value 42 is not of type LIST"
(length (process-backtrace *p*))              ; => 10
(show-processes)
```

```text
    Id  Name                     State                       Time
     1  Initial Process          Run                         0.04
        Nightly import           Error                       0.00
```

```text
14:58:09  error: Process Nightly import got an error: The value 42 is not of type LIST  (:peek to look)
```

The process ended in state `:error`, and the condition and a backtrace were kept for you: `process-error` and `process-backtrace`. A background process has no debugger, because there is no terminal for it; the error is recorded, announced, and the process is finished. In the window system `:peek` (F9 then `P`) opens Peek, a window that redraws every second, listing the processes; click one for *Describe*, *Show output*, *Show error and backtrace*, *Kill* and *Arrest*. `process-kill` makes a process unwind (its `unwind-protect` cleanups run), `process-arrest` stops scheduling it, and `process-interrupt` makes it call a function at its next safe point. The initial process cannot be killed or arrested.

## Edit Buffers and recording a session

When you debug across many files, the editor's buffer list is a control panel. `C-x C-b` (or `M-x edit-buffers`) shows every buffer as a list you act on: `RET` selects one, `s` flags it to be saved, `k` flags it to be killed, `u` unflags, `~` says it is unmodified, `x` does what the flags say (killing a modified buffer asks first), `g` refreshes and `q` leaves. A `~` is useful after you evaluated a buffer's definitions from the debugger and no longer care about the unsaved text.

To keep a record of what you did, `(dribble "session.txt")` records what you type and what is printed to the file, appending to it, and `(dribble)` stops. In the window Listener it records that Listener's window. A transcript of a debugging session is the best bug report you can attach.

## A debugging checklist

1. **Read the message and the restarts.** The condition type and the message usually say *what*; the backtrace says *where*.
2. **Select the interesting frame** (`:frame N`), and look at `*frame-args*`. Inspect the arguments you do not recognise.
3. **Test your hypothesis in place.** Evaluate expressions at the debug prompt. Change the data and `:return` a value if you want to see the rest of the run.
4. **For a wrong answer, narrow it.** `trace` the suspects; when one is wrong, `step` through it. Set a conditional breakpoint for the one input in a thousand.
5. **Try a fix without editing** with `advise`, then edit for real.
6. **Write the test** before you close the bug.
7. **Ask who else is affected:** `who-calls`, `Edit Callers`, the compiler warnings after you evaluate the buffer.

## Exercises

1. **Break and fix.** Load the buggy `orders.lisp` and call `(order-total *order*)` with the string price. In the debugger, use `:frame 0` and `*frame-args*` to fix the item's price in place, then `:return` the corrected line total from the frame. What does the Listener print? Now repeat using the `use-price` restart instead.
2. **Boundary.** Write `deftest` forms that pin down exactly what `discount-rate` does at 10, 11, 100 and 101 items, and decide whether "more than 100" or "100 or more" is the right rule. Introduce `>=` in place of `>` and watch which test fails.
3. **Conditional breakpoint.** Set a breakpoint on `apply-tax` that only stops when the amount exceeds 100, then run `order-total` on a small and on a large order. When it stops, which restarts are offered? What does `:continue` do?
4. **Flavors.** Add a `discounted` mixin to the invoice flavors, with its own `:total` whopper that subtracts 10 per cent. Define `(defflavor big-invoice () (taxed discounted invoice-base))` and use `examine-handler`, then `examine-differences` between `big-invoice` and `taxed-invoice`, to explain which whopper is outermost, and what the answer is for a subtotal of 100.
5. **The stale table.** Define three functions where `c` calls `b`, ask `(who-calls 'b)`, define a fourth that also calls `b`, and ask again. Explain the difference to a colleague, and show the one-form fix.

## Where next

The next chapter, *Metering and Performance*, turns from "why is it wrong?" to "why is it slow?": the Metering interface, the garbage collector's counters, the native-code compiler and a worked tuning session. The built-in references for this chapter are `:doc tools-manual` (the debugger, stepper, breakpoints, advice and Inspector), `:doc class-examiner-manual` (every Examiner command), `:doc editor-manual` (compiler warnings, callers and buffers), `:doc window-system` (presentations, notifications and the window debugger) and `:doc genera-idioms` (restart forms such as `error-restart` and `catch-error`, and `condition-bind`, which run a handler at the point of the error without unwinding).
