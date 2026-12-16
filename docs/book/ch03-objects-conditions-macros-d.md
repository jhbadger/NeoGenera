
## Part 7: Processes and stack groups

NeoGenera runs several Lisp **processes** at once, as Genera did. A process is a thread of control with its own stacks and its own special bindings; global values, functions and the heap are shared. Your Listener is the *initial process*.

Scheduling is preemptive: the running process is switched out every 20 milliseconds at a *safe point* (a function call or a loop iteration), and it gives up the processor whenever it waits, sleeps, reads the terminal or waits for a subprocess. A process in an endless loop therefore cannot freeze the window system. There is one interpreter lock, so processes give *concurrency* (several things in progress, waiting on each other and on I/O), not parallel speed: two processes do not make a computation twice as fast. Subprocesses started with `run-program` do run in parallel.

### Starting, joining, waiting, killing

`process-run-function` takes a name (or a list of options) and a function with its arguments, starts the process and returns it at once. `process-join` waits for it to finish and returns the values of its function as a list.

```lisp
;; start a process and join it
(let ((p (process-run-function "Adder" (lambda (a b) (+ a b)) 20 22)))
  (print (process-join p))
  (print (list (process-name p) (process-state p) (process-result p))))
;; output of a background process
(let ((p (process-run-function "Talker" (lambda () (format t "hello from ~A~%" (process-name *current-process*)) :done))))
  (process-join p)
  (print (process-output-text p)))
;; four processes share a counter, protected by a lock
(defvar *count* 0)
(defvar *lock* (make-lock "Counter"))
(defun bump (n) (dotimes (i n) (with-lock-held (*lock*) (incf *count*))))
(let ((ps (loop for i below 4 collect (process-run-function (format nil "W~D" i) #'bump 5000))))
  (mapc #'process-join ps))
(print *count*)
;; process-wait and flag
(defvar *flag* nil)
(let ((waiter (process-run-function "Waiter" (lambda () (process-wait "Flag" (lambda () *flag*)) :flag-seen))))
  (process-sleep 0.05)
  (print (process-whostate waiter))
  (setf *flag* t)
  (print (process-join waiter)))
;; timeout
(print (process-wait-with-timeout "Never" 0.05 (lambda () nil)))
;; kill
(let ((p (process-run-function "Forever" (lambda () (unwind-protect (loop (process-sleep 0.01)) (setf *flag* :cleaned))))))
  (process-sleep 0.05)
  (process-kill p)
  (process-sleep 0.05)
  (print (list (process-state p) *flag*)))
;; error in a process
(let ((p (process-run-function "Crasher" (lambda () (error "process failure")))))
  (process-sleep 0.05)
  (print (list (process-state p) (format nil "~A" (process-error p)))))
```

```text
(42)
("Adder" :DONE (42))
"hello from Talker
"
20000
"Flag"
(:FLAG-SEEN)
NIL
(:KILLED :CLEANED)
(:ERROR "process failure")
```

What this shows:

* **`process-join`** returned `(42)`, the list of values, and the process structure now says `:DONE` with `process-result` `(42)`. The states are `:active`, `:done`, `:killed`, `:error` and `:aborted`.
* **Output.** A background process prints into a buffer of its own, not into your Listener. `process-output-text` returns what it wrote; the Peek window shows the last line. A background process reads from an empty stream, and starts in the package of the process that created it.
* **Locks.** `(make-lock "Counter")` and `with-lock-held` protect shared state. Four processes each added 5000 to the counter, and the total was `20000`. A process that already holds a lock may take it again. Streams, hash tables and other objects are *not* locked for you: two processes writing the same table need a lock.
* **`process-wait`** blocks until a predicate becomes true, and the string is the *whostate* shown in Peek (`"Flag"` here, which is what `process-whostate` returned). It polls the predicate; when nothing else can run it checks every few milliseconds without using the processor. `process-wait-with-timeout` returns `NIL` on timeout, as above.
* **`process-kill`** makes a process unwind: its `unwind-protect` cleanups run (the flag became `:CLEANED`) and it ends as `:KILLED`. `process-interrupt` makes it call a function at its next safe point and carry on; `process-arrest` and `process-unarrest` pause and resume it. The initial process cannot be killed or arrested.
* **Errors in a process** do not enter a debugger. The process ends in state `:error`, and `process-error` and `process-backtrace` keep the condition and the stack for you. In the window system the mouse documentation line announces it and `:notify` options can raise a notification. `*process-error-hook*` is called with the process.

The other functions you will meet: `current-process`, `all-processes`, `find-process`, `process-sleep` (seconds, not Genera's sixtieths; responsive to kill and interrupt, unlike plain `sleep`), `process-allow-schedule` (also `process-yield`), `without-interrupts` for a very short critical section, `process-lock` and `process-unlock`.

`show-processes` prints a table, and `:peek` opens a window that redraws itself every second, with modes `P` for processes, `M` for memory (heap use, collections, packages, generic functions, documents) and `W` for windows. Click a process there for Describe, Show output, Show error and backtrace, Kill, Arrest and Un-arrest.

### A producer and a consumer

A lock plus `process-wait` is all a queue needs. The consumer waits until the queue is non-empty, takes an item under the lock, and squares it; the producer appends items under the same lock and lets the consumer run:

```lisp
(defvar *queue* nil)
(defvar *qlock* (make-lock "Queue"))
(defun consume (n)
  (let ((results '()))
    (loop while (< (length results) n)
          do (process-wait "Queue" (lambda () *queue*))
             (let ((item (with-lock-held (*qlock*) (pop *queue*))))
               (when item (push (* item item) results))))
    (nreverse results)))
(defun produce (items)
  (dolist (i items)
    (with-lock-held (*qlock*) (setf *queue* (append *queue* (list i))))
    (process-allow-schedule)))
(let ((consumer (process-run-function "Consumer" #'consume 5)))
  (produce '(1 2 3 4 5))
  (print (process-join consumer)))
(show-processes)
(let ((sg (make-stack-group "squares")))
  (stack-group-preset sg (lambda (n) (dotimes (i n) (stack-group-return (* i i))) :done) 4)
  (print (list (funcall sg nil) (funcall sg nil) (funcall sg nil) (funcall sg nil) (funcall sg nil)))
  (print (stack-group-state sg)))
;; generator
(defun make-generator (list)
  (let ((sg (make-stack-group "gen")))
    (stack-group-preset sg (lambda () (dolist (x list) (stack-group-return x)) :end))
    (lambda () (funcall sg nil))))
(let ((g (make-generator '(a b c))))
  (print (list (funcall g) (funcall g) (funcall g) (funcall g))))
;; samefringe
(defun fringe-gen (tree)
  (let ((sg (make-stack-group "fringe")))
    (stack-group-preset sg (lambda () (labels ((walk (x) (cond ((null x)) ((atom x) (stack-group-return x)) (t (walk (car x)) (walk (cdr x)))))) (walk tree)) :eof))
    sg))
(defun same-fringe (a b)
  (let ((ga (fringe-gen a)) (gb (fringe-gen b)))
    (unwind-protect
        (loop (let ((x (funcall ga nil)) (y (funcall gb nil)))
                (unless (eql x y) (return nil))
                (when (eq x :eof) (return t))))
      (stack-group-kill ga) (stack-group-kill gb))))
(print (list (same-fringe '(1 (2 3) 4) '((1 2) (3 4))) (same-fringe '(1 2 3) '(1 2 4))))
```

```text
((1 4 9 16 25))
    Id  Name                     State                       Time
     1  Initial Process          Run                         0.07
        Consumer                 Done                        0.00

(0 1 4 9 :DONE)
:EXHAUSTED
(A B C :END)
(T NIL)
```

The first output line is the consumer's result as a list of values (one value, the list of squares), `show-processes` shows the finished consumer in the table, and the rest we come to now.

### Stack groups: coroutines

A *stack group* is a computation with its own control stack and its own special bindings that runs only when it is resumed. Unlike a process, it is never scheduled: it does nothing until somebody resumes it, and nothing else runs while it does. You resume one with `(funcall sg value)`, and it hands a value back with `(stack-group-return value)`. That is all you need for generators, lazy sequences, parsers that suspend, and cooperative schedulers.

| Operation | Effect |
|---|---|
| `(make-stack-group name)` | a new stack group with nothing to run |
| `(stack-group-preset sg fn arg...)` | the next resume applies `fn` to the arguments inside `sg` |
| `(funcall sg value)` | resume `sg`; returns what it next returns or hands back |
| `(stack-group-return value)` | resume the current stack group's resumer |
| `(stack-group-state sg)` | `:fresh`, `:running`, `:resumable` or `:exhausted` |
| `(stack-group-kill sg)` | destroy a suspended stack group, running its `unwind-protect` cleanups |
| `(with-stack-group (var name) body...)` | a stack group for the extent of the body |

The three examples at the end of the listing above show the three typical uses. The first made a stack group that returns the squares `0, 1, 4, 9` one at a time and then `:done`, so five resumes gave `(0 1 4 9 :DONE)` and the state afterwards was `:EXHAUSTED`. The second wrapped that in a `make-generator` closure, so `(funcall g)` yields the next element, ending with `:END`: `(A B C :END)`. The third is the classic Lisp Machine problem, *same fringe*: do two trees have the same leaves in the same order? With a generator per tree, each walking its own tree recursively and handing back one leaf at a time, you compare leaf by leaf and stop at the first difference, without ever flattening either tree. `(same-fringe '(1 (2 3) 4) '((1 2) (3 4)))` is true and `(same-fringe '(1 2 3) '(1 2 4))` is false. A recursive walk that would otherwise need explicit state is written as the obvious recursion.

A stack group keeps an operating-system thread, so create them for a purpose and finish or kill them (the `unwind-protect` in `same-fringe` does that). There can be at most 256 processes and stack groups at once, and a resume is a thread switch: about ten thousand round trips a second were measured on the development machine.

### Limits worth knowing

* A process is preempted only at safe points. Code that runs a long time inside one primitive (a large sort, a BLAST search) holds the processor until the primitive returns.
* Processes are not saved in heap images, and `save-world` is refused while background processes run.
* Special bindings are per process (and per stack group); global values are shared.
* Make blocking calls from a background process with care: a process that reads the terminal reads from an empty stream.

## Part 8: Genera idioms

Old Lisp Machine code leans on a handful of Symbolics forms that Common Lisp does not have, and NeoGenera provides them in the `common-lisp` package, so that code written for Genera loads and reads naturally. They are also useful in new programs. All of this is in `:doc genera-idioms`.

```lisp
(defresource scratch-buffer (size)
  :constructor (progn (format t "~&[making buffer ~D]~%" size) (make-array size :initial-element 0))
  :initializer (fill object 0))
(defun use-buffer (n)
  (using-resource (b scratch-buffer n)
    (setf (aref b 0) 42)
    (reduce #'+ b)))
(print (use-buffer 4))
(print (use-buffer 4))
(print (use-buffer 8))
(describe-resource 'scratch-buffer)
(defvar *indent* 0)
(defun show-indent () *indent*)
(print (letf ((*indent* 4)) (show-indent)))
(print *indent*)
(let ((lst (list 1 2 3)) (v (vector :a :b)))
  (print (letf (((car lst) :temp) ((aref v 1) :tmp2)) (list (copy-list lst) (copy-seq v))))
  (print (list lst v)))
(let* ((c (list 1 2)) (loc (locf (car c))))
  (setf (location-contents loc) :x)
  (print c))
(defstruct point (x 0))
(defselect point (:describe (p) (list :point (point-x p))))
(print (named-structure-invoke :describe (make-point :x 4)))
(defselect (shape-ops shape-default) (:area (w h) (* w h)))
(defun shape-default (msg &rest args) (list :unknown msg args))
(print (list (shape-ops :area 2 3) (shape-ops :volume 1)))
(print (selectq 3 (1 :a) ((2 3) :b) (t :c)))
(defsubst double-it (x) (* 2 x))
(print (double-it 21))
(print (multiple-value-list (catch-error (error "oops") nil)))
```

```text
[making buffer 4]

42
42
[making buffer 8]

42
Resource SCRATCH-BUFFER: 2 objects made
  #(42 0 0 0)  (4)  free
  #(42 0 0 0 0 0 0 0)  (8)  free

4
0
((:TEMP 2 3) #(:A :TMP2))
((1 2 3) #(:A :B))
(:X 2)
(:POINT 4)
(6 (:UNKNOWN :VOLUME (1)))
:B
42
(NIL T)
```

* **Resources.** A *resource* is a pool of reusable objects, for programs that would otherwise allocate and discard large objects at a high rate. `defresource` names the constructor and its parameters; `using-resource` takes an object for the extent of its body and gives it back however the body exits. In the transcript the buffer of size 4 was made once and reused the second time (`[making buffer 4]` appears once), and a buffer of size 8 made a new object, because the default matcher compares the parameters with `equal`. `describe-resource` shows the pool. The `:initializer` runs each time an object is allocated, here clearing the buffer; `:deinitializer`, `:matcher`, `:checker`, `:finder` and `:initial-copies` are the other options. Resources work with stack groups: the Genera manual's same-fringe example pools its coroutines this way.
* **`letf`** is `let` for any place `setf` understands: the places take new values for the body and the old values come back however the body exits. In the transcript `(letf ((*indent* 4)) ...)` rebound a variable (4 inside, 0 after), and the second `letf` temporarily replaced a list element and a vector element, restoring both. `letf*` binds sequentially.
* **Locatives** point at one storage cell: `(locf (car c))` makes one, and `(setf (location-contents loc) :x)` writes through it. Here a locative is a pair of closures, so there is no pointer arithmetic.
* **Select-methods.** `defselect` defines a function that dispatches on its first argument, a message keyword. It is the poor man's object, and the function underneath many Lisp Machine objects. `(shape-ops :area 2 3)` ran the `:area` clause; the second form, with the head `(shape-ops shape-default)`, sends unknown messages to a default function, so `(shape-ops :volume 1)` returned `(:UNKNOWN :VOLUME (1))`. `selectq` is `case`; `select` evaluates its keys.
* **Named structures.** Every structure is a named structure, so `named-structure-invoke` sends an operation to it by calling the function definition of its type symbol: `(defselect point (:describe (p) ...))` and then `(named-structure-invoke :describe (make-point :x 4))` returned `(:POINT 4)`.
* **`defsubst`** is `defun` plus an inline declaration, `named-lambda` a lambda with a name for humans.
* **Stack allocation forms** (`with-stack-list`, `stack-let`) run, but allocate on the heap, because the garbage collector makes stack allocation unnecessary.
* **`catch-error`**, `condition-case`, `condition-bind` and the restart forms are the Genera condition vocabulary from Part 3.

Not provided: `defstruct-define-type`, `defmacro-in-flavor`, the stack-group subprimitives, and the Zetalisp conversion tools and `zl:` package names (the names here are the Symbolics Common Lisp ones).

## Putting it together

Here is how the parts of this chapter combine in a larger program. A data-processing service has *classes* for its domain objects and *generic functions* for the operations that vary by type; it defines *conditions* for the failures that matter to its users, and *restarts* at the points where recovery is possible; it uses *macros* for the repetitive definition forms; it keeps its code in a *package* that exports a small interface, perhaps locked once it is stable; and where it has to do two things at once, it uses *processes* with locks, or stack groups where it wants a generator. The Program Development Tutorial (`:doc program-development-tutorial`) builds one such program, from the first function to a window of its own, and uses `defsystem` and patches to package it, the way Genera does.

## Exercises

1. **CLOS.** Extend the bank account example with an `interest` generic function using the `+` method combination, so that a `savings` account earns its own rate *plus* a bonus of 0.1 percent defined on a `premium-savings` subclass. Add an `:after` method on `withdraw` that signals a `warning` when the balance drops below 100, and use `handler-bind` with `muffle-warning` to collect the warnings in a list.
2. **Flavors.** Rewrite the `ship` flavor as a CLOS class with the same operations (`speed`, `advance`) as generic functions. Then add the logging mixin as a CLOS mixin class with `:before` and `:after` methods. What does each style make easy, and what does it make awkward? (Hint: where does each style put the "call the one I override" operation?)
3. **Conditions.** Write `with-retries`, a macro `(with-retries (n) body...)` that runs `body` and, if it signals an `error`, runs it again, up to `n` times in all, and signals the last error if all fail. Test it with the `flaky-call` function from Part 3. Then rewrite it so that it establishes a `retry` *restart* and the retrying is done by a handler, and explain what that buys the caller.
4. **Macros.** Write `(define-check-table name (input expected)...)` for the minitest framework in Part 5: it should expand into a `define-check` containing one `expect` per row. Use `macroexpand-1` to look at your expansion, and make sure that `input` is evaluated exactly once per row.
5. **Processes.** Write a function `parallel-word-count` that splits a list of strings among four processes, each counting words into its *own* hash table, then merges the four tables in the caller. Compare with a version where all four processes update one shared table under a lock. Which needs fewer locks? Then write the same splitting using a stack group for each chunk, and explain why it is *not* faster.

## Where to go next

The next chapters apply these tools to larger programs: the Program Development Tutorial builds a program from a few functions into a packaged system with its own window, and the later chapters use the same CLOS, conditions and processes in the data-analysis, bioinformatics and language toolkits. The reference documents for this chapter are in the system: `:doc flavors-manual`, `:doc class-examiner-manual`, `:doc genera-idioms`, `:doc processes` and `:doc metering-manual` (for measuring where a program spends its time), plus `docs/COMPATIBILITY.md` for the precise limits of CLOS, Flavors, conditions, packages and the compiler.
