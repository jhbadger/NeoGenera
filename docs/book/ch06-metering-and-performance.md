# Metering and Performance

*This chapter is about making programs faster, and about knowing whether you have. You will learn how NeoGenera runs your code (bytecode, then native code), how to time a program, how to find out where its time goes with the Metering interface and the profiler, how to read the garbage collector's counters, what the compiler's declarations really buy you, and how to run the benchmark suites that ship with the system. It ends with a worked tuning session in which a slow k-mer counter becomes forty times faster, with every timing shown.*

## Measure first

Programmers are bad at guessing where time goes. Every performance claim in this chapter comes with a measurement, and so should yours. The rule is simple: *time it, change one thing, time it again, and check that the answer is unchanged.* The tools, in the order you will reach for them:

| Question | Tool |
|---|---|
| How long does this take, and did it cons? | `time` |
| Which functions take the time? | the Metering interface (`meter-form`), the statistical profiler (`with-profiling`) |
| Is the collector getting in the way? | `show-gc-status`, `gc-statistics`, the who-line gauges, Peek |
| What did the compiler make of this loop? | `disassemble`, `asm-listing`, declarations |
| Is native code running? | `jit-status`, `NG_JIT_STATS` |
| How does this machine compare? | `bench/bench.lisp`, `bench/compare/` |

> **Note.** Timings in this chapter come from a 4-core aarch64 Linux sandbox running NeoGenera 1.1.0 with native code on, while other jobs shared the machine. Absolute numbers will differ on yours, and run-to-run noise of 5 to 10 per cent is normal. The *ratios* are the point. Where I give a figure it is the best of five runs unless I say otherwise.

### Timing: `time`, and a trap in scripts

`time` evaluates a form and reports the elapsed seconds, how many collections ran and how long they took:

```lisp
(time (tally-kmers *dna* 6))
```

```text
; Evaluation took 1.223 seconds (5 GCs, 0.1 ms in GC)
```

In my batch runs the report appeared ahead of the program's other output, which suggests it goes to the error stream, so do not be surprised by the order. The line Listener also accepts `(:time form)`. For finer control, `(get-internal-real-time)` counts in microseconds (`internal-time-units-per-second` is 1,000,000); take the best of several runs and the first run is also the one that pays for any native-code compilation of your function.

> **Gotcha.** If you time code from a script run as `build/neogenera --no-toplevel --load script.lisp` (or `--eval`), the kernel loads that script with its small bootstrap evaluator, an interpreter. Functions *defined at the top level of that script* are evaluator closures, not compiled code. Here is the same ten-million-step loop both ways:
>
> ```text
> defined in the --load script itself:         1.700 seconds  (38 GCs)
> defined in a file loaded with (load ...):    0.009 seconds  (0 GCs)
> ```
>
> The difference is more than a factor of a hundred. `load` called from Lisp, the Listener, the editor, a system definition, and the REPL's `eval` all compile. So a batch benchmark should be a one-line script, `(load "real-benchmark.lisp")`, or wrap its definitions in `(eval '(progn ...))`, as the project's own `bench/bench.lisp` does and says it does. Everything in this chapter was run that way. If a number from your own script looks ten or a hundred times too slow, suspect this first.

## How NeoGenera runs your code

### Bytecode

The compiler turns each function into instructions for a small **stack machine**, the bytecode virtual machine (`docs/design/vm.md`). A call pushes the function and its arguments; the callee's frame begins at its first argument; locals live in slots above the arguments. There are open-coded instructions for list operations, generic and fixnum and flonum arithmetic, comparisons, vector access, special-variable binding and closures. You can read them with `disassemble`:

```lisp
(defun triple (x) (* 3 x))
(disassemble 'triple)
```

Two things are worth knowing about how the interpreter loop runs this code.

**Quickened code.** Every code object carries a second copy of its instructions, built when the code object is made, in which common *sequences* are replaced by fused instructions: `LREF a; CONST k; ADD` becomes one `QLK_ADD`, a comparison followed by a jump becomes one compare-and-branch, and so on. The copy has the same length and the same addresses, so jumps, the debugger and the disassembler never see it; only the speed changes. You cannot (and need not) observe it, but it is why a plain `disassemble` listing looks longer than the work the machine does.

**Calls and tail calls.** VM-to-VM calls and returns do not recurse in C: the frames live on an explicit stack, so deep recursion is bounded by the value stack and a call in tail position is a real jump. (A tail call inside a dynamic binding is the one exception: the binding has to be undone afterwards.) This is why `(count-up 100000 0)` from the previous chapter runs in constant space.

### Native code: the JIT

The bytecode interpreter is the baseline. On **aarch64** (Linux and macOS) and **x86-64** (Linux and macOS/Intel) a baseline compiler turns *hot* functions into machine code. It is on by default; the startup banner says so:

```text
NeoGenera 1.1.0 [JIT on] -- type :help for help, :quit to leave.
```

and `(jit-status)` returns `"JIT on"`, `"JIT off"` (you set `NG_JIT=0`) or `"JIT unavailable"` (another CPU). A function becomes hot when it has been entered, returned into, or looped back, 200 times. From then on its native version runs. A loop that is already running in the interpreter moves into native code the moment its counter overflows: the layout of frames and stack is identical in both worlds, so the switch costs nothing.

It is a *baseline* compiler: one native template per bytecode instruction, no register allocation across instructions, and the same value stack in memory as the interpreter. What it does gain:

* The common instructions (variable access, jumps, `car`/`cdr`, fixnum and flonum arithmetic and comparisons, `svref`, two-dimensional float arrays, special binding) are open-coded in machine code with a fast path and an out-of-line slow path. A fast path never changes the stack until it knows it will succeed, so the slow path sees the stack exactly as it was and calls the interpreter's own handler for the instruction. Error messages therefore come from one place.
* Instructions it does not open-code are executed one at a time by the interpreter's handler (`vm_step`); the data instructions are defined once and compiled into both.
* A call to another compiled Lisp function pushes the frame natively and jumps into the callee, so the C stack is not used. A call to a primitive goes through the interpreter's calling code.
* Garbage collection, interrupts and profile samples still happen only at calls and backward jumps, which is where native code checks the flags.

**Float variables** (aarch64). A `let` variable that holds a flonum all its life can live *unboxed* in one of six floating-point registers. The interpreter allocates a fresh box for every assignment to such a variable; native code does not. The compiler decides which variables qualify by dataflow, and takes nothing from declarations on faith: a variable must be *provably* a float (a flonum constant, the result of a typed float instruction, a float-array element, a checked `double-float`). On x86-64 the generator does not keep floats in registers, because no `xmm` register survives a call, so it boxes results inline from the allocation area each time.

The environment variables:

| Variable | Effect |
|---|---|
| `NG_JIT=0` | native code off (also `off`, `no`, `false`) |
| `NG_JIT_THRESHOLD=N` | compile a function the N-th time it is entered or looped (default 200; 0 compiles everything on first use) |
| `NG_JIT_VERBOSE=1` | report each compilation on standard error |
| `NG_JIT_STATS=1` | at exit: functions compiled, size of the code, and which instructions still run through the interpreter |
| `NG_JIT_FV=0` | aarch64: no float variables in registers, to measure what they give |
| `NG_JIT_DUMP=1` | write each compiled blob to `/tmp/jitdump-N.bin` for `objdump` |

From a script, `(jit-status)` is the public function. A saved image carries no native-code state (the counters and handles are cleared when it is saved), so code starts cold after a restore, and the code arena (256 MB of address space, reserved lazily) is not reclaimed: when it is full the remaining functions simply stay interpreted.

**What it buys.** The same programs with native code on and off (`NG_JIT=0`), on the sandbox, seconds for the run only. These come from `bench/compare/run-neogenera.sh`, which loads and compiles the source before the timer starts:

| Program | JIT on | JIT off | Speed-up |
|---|---|---|---|
| Lisp `fib 35` | 0.17 | 0.43 | 2.5x |
| Lisp `sieve 1000000 40` | 0.33 | 2.95 | 8.9x |
| Lisp `nbody 1000000` | 0.52 | 2.81 | 5.4x |
| Lisp `mandel 1000` | 0.21 | 1.83 | 8.7x |
| Lisp `matmul 300` | 0.12 | 0.73 | 6.1x |
| C `fib 32` | 0.07 | 0.23 | 3.3x |
| Pascal `fib 32` | 0.08 | 0.36 | 4.5x |
| C `mandel 500` | 0.13 | 0.96 | 7.4x |
| Pascal `mandel 500` | 0.26 | 1.23 | 4.7x |
| FORTRAN `matmul 200` | 0.13 | 0.64 | 4.9x |
| C `sieve 1000000 20` | 0.41 | 2.88 | 7.0x |

The speed-up is 2 to 9 times, largest for loops over vectors and floats, smallest for call-bound code such as `fib`, where each call still pays for its frame. (The C, Pascal and FORTRAN rows are programs in those languages, compiled by NeoGenera's own toolkits to the same bytecode, which is why the same JIT speeds them up.) The project's notes report 1.6 to 8.1 times on a real x86-64 server.

The float-variable optimisation, on the same machine, with `NG_JIT_FV=0` to turn it off:

| Program | float variables on | off |
|---|---|---|
| Lisp `nbody 1000000` | 0.53 | 0.62 |
| Lisp `mandel 1000` | 0.21 | 0.27 |
| Lisp `matmul 300` | 0.12 | 0.15 |

That is 15 to 25 per cent here, less than the project's own notes quote for their machine; do not expect more than that from it on code that is already well typed.

> **Note.** `NG_JIT_STATS=1` tells you where native code hands work back to the interpreter. After my k-mer script ran, the report said `112 functions compiled, 937 KB of native code`, and `818526 instructions run by vm_step: schar 48% svset 24% add 12% mul 12%`. These are instructions executed one at a time by the interpreter's handler: those the generator does not open-code (the design notes list `svref` among the open-coded ones but not `schar`) and the slow paths of those it does (generic `add` and `mul` fall back when a result leaves the fixnum range, as the random-number generator in my script's `make-dna` does on every step). A big number against one instruction in your hot loop is a hint to look at that loop, not a verdict. On macOS the native-code path is written to Apple's documentation but, according to the design notes, had only been compiled, not run, when they were written; a process signed with the hardened runtime needs the `com.apple.security.cs.allow-jit` entitlement.

## The Metering interface

Metering answers *which functions take the time?* It follows Genera's Metering Interface: you meter a form, choose a *metering type* for how the data is collected and shown, read the results as a table of *output fields*, and keep a history of runs to compare.

### A first run

```lisp
(defun leaf (n) (let ((x 0)) (dotimes (i n) (incf x i)) x))
(defun mid (n) (leaf n) (leaf (* 2 n)))
(defun top (n) (mid n) (mid n) (mid n))

(show-metering-run (meter-form (top 100000) :type :call-tree))
```

```text
Metering run 1: Call Tree of (TOP 100000)  (1.005 ms)
Function   Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
           Total          Total           %Run          Total           %Run           /Run
↓ TOP          1         999 us          99.4%           2 us           0.2%
  ↓ MID        3         997 us          99.2%           3 us           0.3%
    • LEAF     6         994 us          98.9%         994 us          98.9%     ██████████
↓ open  → closed  ↔ partly open  • leaf.  Click a marker to open or close a node.
```

`meter-form` runs the form, collecting data, and returns the *run* followed by the form's own values. `show-metering-run` prints the run. In the window Listener the same thing is the command `:meter form (top 100000) :type call-tree`; the commands exist only in the window system, so a script uses the functions.

The whole thing took one millisecond here because native code compiled the loops. (With native code off, the manual's example takes 165 ms.) Read the table from the left:

* **Calls**: how many times each function was entered. `TOP` once, `MID` three times (from `top`), `LEAF` six times (twice from each `mid`).
* **Inclusive time**: time in the function *including* everything it called. `TOP` is the whole run. For a recursive function the inclusive time is counted once.
* **Exclusive time**: time in the function *excluding* its callees. The inclusive time of a function is its exclusive time plus the inclusive times of its callees. Here `LEAF` has 98.9 per cent exclusive: it is where the program spends its life.
* **%Run** is a share of the whole run. The bar `/Run` is the same number drawn.

The marker before each node says whether its children are shown: a down arrow, all of them; a right arrow, none; a left-right arrow, some; a dot, that it has none. In the window system, click a marker to open or close the node.

### What is metered

By default, **every function you defined**: anything defined since the system image was built, at the Listener or from a file. The system's own functions are *not* metered, so the results are about your program and are not drowned in library calls. Metering time is wall-clock, and each metered call carries overhead of its own (it is wrapped in a function that records the time), so *a very short function looks slower than it is.*

You change what is metered with keywords of `meter-form`:

| Keyword | Meaning |
|---|---|
| `:type` | `:function-call` (the default), `:call-tree`, `:statistical-function-call`, `:statistical-call-tree` |
| `:functions '(f g ...)` | meter only these, system functions included, as long as they are called through their names; a call the compiler open-codes cannot be seen |
| `:only-when-enabled t` | meter only inside `(with-metering-enabled ...)`, so you can bracket the part you care about |
| `:runs N` | run the form N times and meter only the last, to skip cold-start effects (native-code compilation, first-use allocation) |
| `:interval us` | the statistical sampling interval in microseconds (default 1000) |

A full example. Here is the k-mer program from the tuning session below, with a driver:

```lisp
(defun analyse (dna k n)
  (let ((table (tally-kmers dna k)))
    (commonest-kmers table n)))

(defvar *dna* (make-dna 200000))
(show-metering-run (meter-form (analyse *dna* 6 5) :type :function-call))
```

```text
Metering run 1: Function Call of (ANALYSE *DNA* 6 5)  (152.731 ms)
Function        Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
                Total          Total           %Run          Total           %Run           /Run
TALLY-KMERS         1     128.385 ms          84.1%     128.385 ms          84.1%       ████████
COMMONEST-KMERS     1      24.318 ms          15.9%      24.318 ms          15.9%             ██
ANALYSE             1     152.717 ms         100.0%          14 us           0.0%
```

In the function-call type there is one row per function, sorted by exclusive time. In one command, 84 per cent of the time is in `tally-kmers`, and 16 per cent in sorting the answer. The driver itself costs 14 microseconds. We know where to look.

### Looking inside: metering the system's functions

To see where `tally-kmers` spends its time, meter the functions it calls, which belong to the system and so need to be named:

```lisp
(show-metering-run
  (meter-form (analyse *dna* 6 5) :type :function-call
              :functions '(analyse tally-kmers commonest-kmers subseq gethash)))
```

```text
Metering run 2: Function Call of (ANALYSE *DNA* 6 5)  (329.945 ms)
Function         Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
                 Total          Total           %Run          Total           %Run           /Run
TALLY-KMERS          1     302.425 ms          91.7%     148.116 ms          44.9%           ████
GETHASH         199995     105.361 ms          31.9%     105.361 ms          31.9%            ███
SUBSEQ          208186      51.166 ms          15.5%      51.166 ms          15.5%             ██
COMMONEST-KMERS      1      27.504 ms           8.3%      25.286 ms           7.7%              █
ANALYSE              1     329.935 ms         100.0%           6 us           0.0%
```

Two lessons are in this table. The first is what it says: `gethash` is called about 200,000 times and costs a third of the run, and `subseq` costs 15 per cent, so the hash table with fresh string keys is the expense. The second is a warning. The *run* is now 330 ms instead of 153 ms: wrapping 400,000 calls doubled the time. **Metering distorts what it measures, in proportion to the number of calls it wraps.** Use the percentages, not the absolute times, from a run that wraps many cheap calls, and prefer the first kind of run (user functions only) for timing.

### Call trees

The call-tree types show the calling sequence as a tree. A function called from two places has two nodes, which is the point: the cost of `subseq` called by `tally-kmers` and the cost of `subseq` called by `commonest-kmers` are separate.

```lisp
(show-metering-run
  (meter-form (analyse *dna* 6 5) :type :call-tree
              :functions '(analyse tally-kmers commonest-kmers subseq gethash string<)))
```

```text
Metering run 1: Call Tree of (ANALYSE *DNA* 6 5)  (197.294 ms)
Function            Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
                    Total          Total           %Run          Total           %Run           /Run
↓ ANALYSE               1     197.283 ms         100.0%           6 us           0.0%
  ↓ TALLY-KMERS         1     154.956 ms          78.5%      76.738 ms          38.9%           ████
    • SUBSEQ        99995      25.026 ms          12.7%      25.026 ms          12.7%              █
    • GETHASH       99995      53.192 ms          27.0%      53.192 ms          27.0%            ███
  ↓ COMMONEST-KMERS     1      42.321 ms          21.5%       9.797 ms           5.0%
    • SUBSEQ         8191       2.359 ms           1.2%       2.359 ms           1.2%
    • STRING<       27493      30.165 ms          15.3%      30.165 ms          15.3%             ██
```

(This run used a 100,000-base sequence.) The sort in `commonest-kmers` calls `string<` 27,493 times, 15 per cent of the whole run, which the flat table would have blamed on "somebody" in aggregate. A display shows the nodes that account for at least 1 per cent of the run; you open the rest. In the window system, right-click a marker for the menu:

| Command | Effect |
|---|---|
| Show node children (click) | open a closed node, or close an open one |
| Show all node descendants | open everything below |
| Hide node children | close it |
| Hide node | remove it and everything below |
| Hide all but path to this node | show only the path from the root |
| Hoist node | display the subtree as if the node were the root; `:dehoist` goes back up |
| Set indentation depth | do not indent the first levels, when long names push the columns off the edge |

The Lisp functions are `metering-show-node-children`, `metering-show-all-node-descendants`, `metering-hide-node-children`, `metering-hide-node`, `metering-hide-all-but-path`, `metering-hoist-node`, `metering-dehoist` and `metering-set-indentation-depth`. After hoisting, add the `%root` subfield and the times are relative to the new root. Hoisting `COMMONEST-KMERS` in the run above and adding `(metering-add-output-field run :inclusive-time '(:%root))` printed:

```text
Hoisted to COMMONEST-KMERS
Function          Calls Inclusive Time Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
                  Total          Total           %Run          %Root          Total           %Run           /Run
↓ COMMONEST-KMERS     1      42.321 ms          21.5%         100.0%       9.797 ms           5.0%
  • SUBSEQ         8191       2.359 ms           1.2%           5.6%       2.359 ms           1.2%
  • STRING<       27493      30.165 ms          15.3%          71.3%      30.165 ms          15.3%             ██
```

Inside the sort, 71 per cent of the time is the string comparison. (I found the node with `metering-display-nodes`, which returns the nodes and depths currently shown. That is the one internal detail you meet: the node's function is read with `%mnode-fn`. In practice you click.)

### The columns: output fields

The columns of the table are *output fields*, each with *subfields*, which are the columns themselves.

| Field | Subfields |
|---|---|
| `calls` | `total` |
| `inclusive-time`, `exclusive-time` | `total`, `%run`, `/run` (a bar), `avg` (per call), `%root` (a percentage of the node the display is hoisted to) |

Add the average per call to exclusive time:

```lisp
(metering-add-output-field run :exclusive-time '(:avg))
```

and the table gains an `Avg` column. The commands are `:add output field FIELD [SUBFIELD...]`, `:delete output field FIELD`, `:add output subfield FIELD SUB`, `:delete output subfield FIELD SUB` and `:describe output field FIELD [SUB]` (in Lisp, `metering-add-output-field`, `metering-delete-output-field`, `metering-add-output-subfield`, `metering-delete-output-subfield` and `describe-output-field`). To change several fields without redrawing each time: `:lock results display`, change, `:unlock results display`. `:set default output fields for type` makes the current run's columns the default for later runs of its type, and `:set output fields of run from defaults` puts a run back. Click a column heading in the window to describe the field.

### Sampling: the statistical types

The two deterministic types wrap every call, which costs time per call. The *statistical* types instead let the statistical profiler sample the running program every `:interval` microseconds and count what was on the stack. They add no overhead to the program but cannot count calls (so no `Calls` column), and they see only **compiled** functions. They also find things the deterministic types cannot see because the function is not user-defined:

```lisp
(show-metering-run (meter-form (analyse *dna* 6 5) :type :statistical-function-call :interval 500))
```

```text
Metering run 4: Statistical Function Call of (ANALYSE *DNA* 6 5)  (146.472 ms, 145 samples)
Function         Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
                          Total           %Run          Total           %Run           /Run
%HT-FIND              33.500 ms          22.9%      12.000 ms           8.2%              █
GETHASH               31.000 ms          21.2%      11.000 ms           7.5%              █
%HT-INDEX             14.500 ms           9.9%       9.000 ms           6.1%              █
TALLY-KMERS           60.500 ms          41.3%       7.500 ms           5.1%              █
%SETHASH-1            21.000 ms          14.3%       6.000 ms           4.1%
%HT-HASH               5.000 ms           3.4%       4.500 ms           3.1%
%HT-TEST               4.500 ms           3.1%       4.500 ms           3.1%
%STRING-MISMATCH       8.500 ms           5.8%       3.500 ms           2.4%
...
```

The sampler has looked *inside* `gethash`: hash tables are implemented in Lisp, not in C (`%HT-FIND`, `%HT-INDEX`, `%HT-HASH`, `%HT-TEST`), and the `equal` test on string keys goes through `%STRING-MISMATCH`. Together they dominate the run. That is the information that sends us to a vector of counts in the tuning session.

The profiler has a plain interface too: `(with-profiling (:interval 500) form)` collects samples, and `(profile-report stream limit)` prints, per function, how many samples had it on top of the stack (*self*) and anywhere on the stack (*cumulative*); `:profile expr` does both in the window Listener.

```text
149 samples (compiled frames only)
    self    cum  function
     29     84  %HT-FIND
     22     39  %HT-INDEX
     15     56  %SETHASH-1
     13    124  TALLY-KMERS
     12     12  %HT-TEST
     11     18  %STRING-MISMATCH
```

> **Gotcha.** The sampler checks only at function calls and loop back-edges (that is how the profiler works). Code that spends its time in a long loop *without calls* is under-sampled: a run that took far fewer samples than its length allows is flagged with a warning, and the answer is to use `:function-call` or `:call-tree` instead. My first statistical run of the three-function example above took **0 samples** in a millisecond, which is the same effect in miniature. Statistical metering also sees only compiled functions.

Start with the deterministic types. For a long run, where wrapping every call is too slow, sample, find the suspect, and then narrow the scope with `with-metering-enabled`:

```lisp
(defun checked (dna)
  (with-metering-enabled (tally-kmers dna 4))
  (commonest-kmers (tally-kmers dna 3) 2))

(show-metering-run (meter-form (checked *dna*) :type :function-call :only-when-enabled t :runs 2))
```

```text
Metering run 1: Function Call of (CHECKED *DNA*)  (241.990 ms)
Function    Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
            Total          Total           %Run          Total           %Run           /Run
TALLY-KMERS     1     120.930 ms          50.0%     120.930 ms          50.0%          █████
```

Only the bracketed call was metered (one call, not two), and `:runs 2` ran the form twice and metered the second time, so the figure is free of cold-start effects.

### The history and the window

Each run is kept until you delete it. In the window system:

| Command | |
|---|---|
| `:show metering history` | list the runs (click one to show it) |
| `:show metering run N` | display one |
| `:describe metering run N` | when it ran, what was metered and with what parameters |
| `:repeat metering run N` | meter the same form again |
| `:delete metering run N` | forget it |

The Lisp functions are `show-metering-run`, `describe-metering-run`, `repeat-metering-run` and `delete-metering-run`; each takes a run or its number, and `*metering-runs*` is the list. This is the workflow for a tuning session: meter, change the program, `repeat-metering-run`, and compare the new run against the old one in the history.

```lisp
(describe-metering-run 4)
```

```text
Metering run 4: Statistical Function Call
  Run at 2026-12-16 15:02:40
  Metered: (ANALYSE *DNA* 6 5)
  What to meter: everything defined by the user
  Time: 146.472 ms (145 samples at 500 us)
```

`F9 %` (or `:metering`) opens the **Metering window**: the history on top and the current run below. Everything in it is clickable. The keys are `R` repeat the current run, `X` delete it, `D` dehoist, `G` refresh and `Q` quit. A run is *started* in the Listener, because the form needs the Listener's reader and package. To send a table to a file or a buffer, give `show-metering-run` a stream: `(show-metering-run run :stream s)`.

### What Metering cannot do

There is no page-fault or program-counter metering (the system has no paging and no such hardware, and asking for them says so), no *Process Time* (there is one interpreter lock, so wall time is the run's time), no per-function consing fields (the heap does not count allocation per function), and no *Expand Field* or histograms. Only functions called *by name* are wrapped, and only user-defined ones by default.

## Memory and the garbage collector

### The design in a paragraph

The collector is a **generational copying** collector with two generations. New objects are allocated in a **nursery** (8 MB for ordinary objects and 8 MB for conses). When it fills, at the next safe point, a **minor collection** copies the live objects into the old generation and resets the nursery; there is no aging, so survivors are promoted immediately. A **major collection** copies all live objects of the old generation, and runs when the old generation has grown past the larger of 48 MB and twice the live data since the last one, or on `(gc)`. A **write barrier** keeps track of pointers from old objects into the nursery, so a minor collection does not have to scan the old generation. Collection happens only at *safe points*: calls and backward jumps, which are the same places native code checks for interrupts.

Two consequences matter for tuning. First, a minor collection costs in proportion to what *survives*, not to what was allocated: a program that allocates and drops millions of small objects pays almost nothing per collection. Second, a major collection costs in proportion to all the *live* data, so programs that hold lots of data pay for it repeatedly as the heap grows.

### Watching it

Every collection is timed. The tools:

| Function or command | Shows |
|---|---|
| `(time form)` | elapsed time, number of collections and the time in them |
| `(show-gc-status)`, `:show-gc-status`, `(room t)` | heap in use, counts, total and longest pauses, the share of time spent collecting, and a table of the last collections |
| `(gc-statistics)` | the same figures as a property list |
| `(gc-history n)` | the last N collections, newest first |
| `(gc)` | force a major collection |
| `:peek memory` (F9 `P`, then `M`) | the figures, updated every second |
| the who-line | `Heap [###.....] 12.3M` and `GC 2%` gauges |

Here are two programs. The first allocates a hundred-element list a hundred thousand times and keeps only one in a thousand:

```lisp
(defun churn (n)
  (let ((keep nil))
    (dotimes (i n)
      (let ((l (make-list 100 :initial-element i)))
        (when (zerop (mod i 1000)) (push l keep))))
    (length keep)))
(time (churn 100000))
```

```text
; Evaluation took 0.076 seconds (19 GCs, 0.1 ms in GC)
```

Nineteen collections, a tenth of a millisecond in all, though this program allocated about 160 MB. The pause for each was 0.00 ms: almost nothing survived, so there was almost nothing to copy. Here is the status after it:

```text
Heap in use 37,217K (each old space 524,288K)
Collections 19: 19 minor (0.1 ms), 0 major (0.0 ms); 0.1 ms in all, longest pause 0.0 ms
Recent GC load 0.2% of wall time over the last 19 collections (0.1 s)

  Kind    Pause ms   Ago (s)      Before -> After
  minor       0.00       0.0      8,192K -> 8K
  minor       0.00       0.0      8,192K -> 8K
  minor       0.00       0.0      8,192K -> 9K
```

Each line is a collection: the nursery was full at 8,192K and 8K survived. The second program makes five million conses and *keeps all of them* in a vector, then asks for a collection:

```lisp
(defvar *big* (make-array 5000000 :initial-element 0))
(dotimes (i 5000000) (setf (svref *big* i) (cons i i)))
(time (gc))
```

```text
; Evaluation took 0.029 seconds (1 GCs, 29.9 ms in GC)

Heap in use 150,188K (each old space 524,288K)
Collections 31: 28 minor (69.9 ms), 3 major (78.1 ms); 148.0 ms in all, longest pause 29.9 ms
Recent GC load 56.4% of wall time over the last 31 collections (0.3 s)

  Kind    Pause ms   Ago (s)      Before -> After
  major      29.89       0.0    150,170K -> 150,164K
  minor       7.68       0.0      8,192K -> 8,192K
  minor       7.67       0.0      8,192K -> 8,192K
  major      25.80       0.1    121,186K -> 121,185K
  minor       7.51       0.1      8,192K -> 8,192K
```

Now every minor collection takes 7 to 8 ms, because all 8,192K *survives* ("8,192K -> 8,192K"): it is all live data to be copied. There are three major collections of 26 to 30 ms each, and the process was spending 56 per cent of its recent time collecting. Same collector, same machine, a factor of 1000 in pause time per collection. The *property list* form is useful from code:

```lisp
(gc-statistics)
;; => (:COLLECTIONS 19 :MINOR 19 :MAJOR 0 :MINOR-MS 0.117 :MAJOR-MS 0.0 :GC-MS 0.117
;;     :LONGEST-MS 0.047 :HEAP-BYTES 38091504 :SEMISPACE-BYTES 536870912 :RECENT-GC-PERCENT 0.16)
(car (gc-history 1))
;; => (:KIND :MINOR :MS 0.0036 :SECONDS-AGO 0.0037 :BEFORE-BYTES 8388608 :AFTER-BYTES 8416)
```

(Fields trimmed.) A test that fails when `(getf (gc-statistics) :longest-ms)` exceeds a bound is a fair way to keep a latency requirement honest.

### What to do about it

* **If the minor pauses are near zero and the load is a few per cent, ignore the collector.** Most programs look like the first example. When a profile shows the time, it is nearly always in the program, not the collector.
* **If the pauses are large because the live data is large**, fewer, bigger objects help: a vector of fixnums or floats has far less to scan than a million separate conses, and a flat structure holding the numbers beats a list of lists. Reuse buffers instead of allocating new ones (`defresource` and `using-resource`, from the Genera idioms, pool large objects), and drop references you no longer need (a `:deinitializer` that clears them) so the next major collection can reclaim them.
* **Watch for boxed numbers.** A flonum is a heap object. Generic float arithmetic allocates a box per operation, which is why a typed, native-compiled loop (below) is so much faster than an untyped one: fewer allocations as well as fewer instructions. Fixnums are immediate and never cons.
* **Do not call `(gc)` to be helpful.** It forces a major collection and a full copy of the live data, which is the expensive kind.
* For a debugging run, `--gc-verbose` prints one line per collection on standard error, and `--gc-stress` makes every safe point collect (the whole test suite passes under it). Neither is for performance work.

A saved world does a major collection as part of saving, and "Heap in use" in a freshly started image already includes the system itself (about 34 MB in the images I ran).

## Declarations and the compiler, measured

The previous chapter introduced declarations. Here are the measurements that decide when to use them. All use the loops defined there; the JIT is on unless noted.

| Experiment | Without | With | Verdict |
|---|---|---|---|
| fixnum loop, `(declare (fixnum ...))`, 30 x 1M iterations | 0.047 s | 0.073 s (`sum-fix`), 0.050 s (`safety 0`) | nothing gained; checked declarations cost a little |
| same, JIT off | 0.567 s | 0.654 s, 0.589 s | the same |
| floating-point integration loop | 0.056 s | 0.008 s | **7x** |
| same, JIT off | 0.129 s | 0.113 s | 1.1x |
| `logand` call in a counting loop, typed with `the fixnum` | 0.128 s | 0.029 s | **4.4x** (see below) |

What these have in common is the answer to "when do declarations pay?": *when they let the compiler replace a call with an instruction, or let native code keep a float in a register.* Generic `+`, `-`, `*` and the comparisons already have a fast path for fixnums, so telling the compiler an operand is a fixnum saves almost nothing. A call to `logand`, `mod`, `rem` or `abs` is a real function call, with the cost of a call, and typing the operands turns the first three into instructions.

Which operations are calls and which are instructions? I asked the compiler, by compiling `(lambda (a b) form)` and looking for `gfun` operands in the disassembly:

| Form | With untyped operands | With `(declare (fixnum a b))` |
|---|---|---|
| `car` `cdr` `cons` `eq` `not` `null` | instruction | instruction |
| `+` `-` `*` `/` `<` `>` `<=` `>=` `=` `zerop` `1+` `sqrt` `float` | instruction (generic, with fast paths) | fixnum or flonum instruction |
| `aref` `svref` `char` `schar` `funcall` | instruction | instruction |
| `logand` `logior` `logxor` `mod` `rem` `plusp` `minusp` | **call** | instruction |
| `eql` `equal` `char=` `char-code` `length` `abs` `max` `min` `expt` `ash` `evenp` `nth` `elt` `first` `second` `rest` `cadr` `gethash` `floor` `truncate` `list` `append` `member` `assoc` `/=` | **call** | **call** |
| the type predicates `consp` `listp` `atom` `symbolp` `stringp` `numberp` `integerp` | **call** | **call** |

Notice that the type predicates are calls too: a loop that tests `(consp x)` on every element pays for a function call per element. (`typep` forms and the `check-type` family were not tested.) So in a hot loop: prefer `eq` to `eql` for characters, symbols and fixnums (a character is an immediate object; I measured `char=` against `eq` over three passes of a million-character string at 0.631 s against 0.036 s, a factor of 17, because `char=` is a call and `eq` is an instruction); declare integer operands of `logand`, `mod` and `rem` so that they compile to instructions; and know that `length`, `gethash` and `abs` are always calls.

A caution about declarations at `safety 0`: they are trusted, not checked, and a wrong declaration produces a wrong answer, not an error (the previous chapter shows `(sum-fast 3000000)` returning a negative number). Declare as little as you need, locally, and keep a safe version to test against.

## A tuning session

Here is a complete session, using only the tools above. The program counts k-mers (substrings of length *k*) in a DNA sequence, as in the *Developing Programs* chapter, and the task is to make it fast on two million bases with *k* = 6. After every change the answer is compared with the original's.

### Step 0: the baseline

```lisp
(defun make-dna (n &optional (seed 12345))
  "A pseudo-random DNA string of N bases (a linear congruential generator, so runs are repeatable)."
  (let ((s (make-string n)) (state seed))
    (dotimes (i n s)
      (setq state (mod (+ (* state 1103515245) 12345) 2147483648))
      (setf (char s i) (char "ACGT" (mod (ash state -16) 4))))))

(defun tally-kmers (sequence k)
  (let ((table (make-hash-table :test 'equal)))
    (do ((i 0 (+ i 1)))
        ((> (+ i k) (length sequence)) table)
      (incf (gethash (subseq sequence i (+ i k)) table 0)))))

(defun commonest-kmers (table n)        ; unchanged from the previous chapter, arguments simplified
  (let ((entries '()))
    (maphash (lambda (key value) (push (cons key value) entries)) table)
    (setq entries (sort entries (lambda (a b)
                                  (or (> (cdr a) (cdr b))
                                      (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
    (subseq entries 0 (min n (length entries)))))

(defvar *dna* (make-dna 2000000))
(commonest-kmers (tally-kmers *dna* 6) 3)
;; => (("GCCTAT" . 627) ("ATTCGC" . 626) ("TGGACA" . 626))
(time (tally-kmers *dna* 6))
```

```text
; Evaluation took 1.223 seconds (5 GCs, 0.1 ms in GC)
```

The reference answer is on the third line, and the baseline is 1.22 seconds. **The collector is not the problem**: five collections took 0.1 ms in all.

### Step 1: find the time

The function-call metering run above (on 200,000 bases, for speed) said 84 per cent of the time is in `tally-kmers` and 16 per cent in the sort. The sort works on at most 4,096 distinct 6-mers, so it does not grow with the input; `tally-kmers` does. Metering `gethash` and `subseq` said a third of the time is in `gethash` and 15 per cent in `subseq`, and the statistical profile showed the time *inside* `gethash` to be the hash table's Lisp implementation (`%HT-FIND`, `%HT-INDEX`, `%STRING-MISMATCH`). Conclusion: a hash table keyed by freshly allocated strings is the wrong data structure for a key space this small.

### Step 2: a better data structure

There are only 4^6 = 4,096 possible 6-mers, so encode each one as an integer, two bits per base, and count in a vector. A rolling code updates in constant time as the window moves one base: shift left two bits, mask to *2k* bits, add the new base. A character that is not `A`, `C`, `G` or `T` restarts the window.

```lisp
(defvar *base-code*
  (let ((v (make-array 256 :initial-element -1)))
    (setf (svref v (char-code #\A)) 0 (svref v (char-code #\C)) 1
          (svref v (char-code #\G)) 2 (svref v (char-code #\T)) 3)
    v))

(defun tally-kmers-2 (sequence k)
  "Counts of the K-mers of SEQUENCE in a vector of 4^K fixnums, indexed by the 2-bit-per-base code."
  (let* ((counts (make-array (expt 4 k) :initial-element 0))
         (mask (- (expt 4 k) 1))
         (code 0)
         (valid 0))
    (dotimes (i (length sequence) counts)
      (let ((b (svref *base-code* (char-code (char sequence i)))))
        (if (< b 0)
            (setq valid 0 code 0)
            (progn
              (setq code (logand mask (+ (* code 4) b)))
              (setq valid (+ valid 1))
              (when (>= valid k)
                (setf (svref counts code) (+ 1 (svref counts code))))))))))
```

A `kmer-string` function turns a code back into text, and `commonest-kmers-2` sorts the nonzero entries as before. The check:

```lisp
(commonest-kmers-2 (tally-kmers-2 *dna* 6) 6 3)
;; => (("GCCTAT" . 627) ("ATTCGC" . 626) ("TGGACA" . 626))
```

Same answer. Time: **0.131 seconds**, nine times faster than the baseline. That was the algorithm, not the compiler, and it is where most of the win usually comes from.

### Step 3: declarations (no gain)

The standard remedy is to declare the types. Do it:

```lisp
(defun tally-kmers-3 (sequence k)
  (declare (simple-string sequence) (fixnum k) (optimize (speed 3) (safety 0)))
  (let* ((counts (make-array (expt 4 k) :initial-element 0))
         (mask (- (expt 4 k) 1))
         (code 0)
         (valid 0)
         (codes *base-code*))
    (declare (fixnum mask code valid) (simple-vector counts codes))
    ...))        ; the body is unchanged apart from (the fixnum ...) around the increment
```

`(equalp (tally-kmers-2 *dna* 6) (tally-kmers-3 *dna* 6))` is true. The time is **0.128 seconds**. Nothing. (With native code off: 0.224 against 0.221.) Declarations did not matter because this was not the bottleneck, and the compiler had not changed the loop in any way that mattered. We need to look at what the loop is doing.

### Step 4: look at the code

```lisp
(disassemble 'tally-kmers-3)
```

The hot loop (trimmed to the instructions between the `schar` and the end of the iteration) contains these two calls:

```text
  56  gfun 8    ; CHAR-CODE
  ...
  62  schar
  63  call 1
  65  svrefx
  ...
  83  gfun 9    ; LOGAND
  85  lref 3
  87  lref 4
  89  const 2    ; 4
  91  mul
  92  lref 10
  94  add
  95  call 2
```

Everything else is an instruction, but there are *two real function calls per base*: `char-code` and `logand`. The generic `mul` and `add` could not be proved fixnums, so the compiler could not use the fixnum `logand` instruction either. Metering confirms the counts. Metering with `:functions '(tally-kmers-3 char-code logand)` on 200,000 bases:

```text
Function       Calls Inclusive Time Inclusive Time Exclusive Time ...
               Total          Total           %Run          Total
TALLY-KMERS-3      1     186.123 ms         100.0%      85.620 ms
LOGAND        200000      54.774 ms          29.4%      54.774 ms
CHAR-CODE     200000      45.729 ms          24.6%      45.729 ms
```

Exactly one call of each per base. (The percentages are inflated by the cost of metering; the *counts* are the useful part.) Which one matters? Try them separately. First, tell the compiler the arithmetic cannot overflow, and the unchecked fixnum instructions can be used (we are at `safety 0` and have just proved to ourselves that the code is at most 2*k* bits wide):

```lisp
(setq code (logand mask (the fixnum (+ (the fixnum (* code 4)) b))))
```

The disassembly now shows `mulfx`, `addfx` and `logandfx` in place of the call, and the `char-code` call is still there. Time: **0.029 seconds**, a factor of 4.4 on the previous step, and 42 times faster than where we started.

### Step 5: the other call (no gain)

Does removing the `char-code` call help as well? Replace the table lookup with a `cond` of `eq` tests on the character:

```lisp
(let* ((c (char sequence i))
       (b (cond ((eq c #\A) 0) ((eq c #\C) 1) ((eq c #\G) 2) ((eq c #\T) 3) (t -1))))
  ...)
```

With the typed arithmetic as well: **0.031 seconds**. No change. With the `char-code` call removed but the `logand` call kept: 0.128 seconds, the same as step 3. So of the two calls in the loop, one cost nearly everything and the other almost nothing, and counting calls did not tell us which. Only trying it did. (I do not have a measured explanation. Both are calls to primitives; `logand` takes a general argument list while `char-code` has one argument. Treat that as a guess.) This is the *negative result you should expect from a tuning session*: some steps help and some do not, and you find out by measuring, not by reasoning.

### The result

Best of five runs, 2,000,000 bases, *k* = 6, in seconds:

| Step | Change | JIT on | JIT off |
|---|---|---|---|
| 0 | hash table of strings (`tally-kmers`) | 1.219 | 1.327 |
| 2 | vector of counts, rolling 2-bit code | 0.131 | 0.223 |
| 3 | declarations, `safety 0` | 0.128 | 0.221 |
| 4 | `the fixnum` on the arithmetic (`logandfx`) | 0.029 | 0.119 |
| 5 | `eq` instead of `char-code` | 0.031 | 0.145 |

42 times faster with native code, 11 times faster with the interpreter alone. The equivalence of the versions was checked with `equalp` on the whole count vectors (for *k* = 1, 2, 3, 6 and 8, on a sequence containing runs of `N`, where windows that span an `N` are skipped), and against the original hash table for *k* = 4. The one subtle behavioural difference from the first version is deliberate: the hash-table version counted windows containing non-ACGT characters as k-mers made of those characters; the encoded version skips them. With four `N`s and *k* = 3, that is six windows of 10,002 skipped, and the total of 9,996 reflects it.

The tuning pattern: **metering to find the function, profiling to look inside it, a better data structure for the big win, the disassembler for the small ones, a stopwatch to decide.** The measurable gain from the compiler's declarations was a single `the fixnum`.

## Benchmarks

### `bench/bench.lisp`

`make bench` runs a set of repeatable workloads (recursive `fib` and `tak`; fixnum loops and dot products with and without declarations; bignums; a 200,000-entry hash table and sort; matrix multiply, linear regression and SVD; and the bioinformatics kernels: reverse complement, translation, k-mer counts, ORF finding, alignment, suffix arrays, FASTA reading and writing; and `compile+load 200 defuns`), each printing wall-clock seconds. Its header says what to remember: results vary with the machine, ratios between runs on one machine are what matter. It puts its definitions inside an `(eval '(progn ...))` for the reason in the gotcha at the top of this chapter. Use it to check that a change to the compiler or the VM did not slow anything down.

### `bench/compare/`

Five kernels, each written in Lisp, Pascal, C and FORTRAN 77 (and Oberon-07 and Forth), with the same sizes in every language, so all of them do the same work. They print identical results, checked bit for bit (prime counts, iteration counts, checksums, n-body energies).

| Kernel | What it stresses |
|---|---|
| `fib` | function calls, small-integer arithmetic (naive recursive Fibonacci) |
| `sieve` | integer loops over a 1,000,000-element array, repeated |
| `nbody` | double-float arithmetic, five-body Jovian simulation (Benchmarks Game) |
| `mandel` | double-float inner loops with a data-dependent exit |
| `matmul` | 2-D double-float arrays, an N x N matrix multiply |

Run them (after `make world`):

```sh
bench/compare/run-all.sh neogenera         # all of them in NeoGenera (about 10 minutes); add language names for a subset
bench/compare/run-all.sh native            # gcc -O2, gfortran -O2, fpc -O2, sbcl --script
bench/compare/compare.py                   # a table: NeoGenera s, native s, slowdown
bench/compare/run-neogenera.sh c fib 32    # one benchmark by hand, with its own arguments
NG_JIT=0 bench/compare/run-neogenera.sh c fib 32      # the same without native code
```

Only the run is timed; compiling is excluded (an `ELAPSED` line). `sizes.txt` holds the problem sizes. The Lisp kernels are portable Common Lisp with `(optimize (speed 3) (safety 0))` and fixnum and `double-float` declarations, so they run unchanged in SBCL, which is the native Lisp column. The FORTRAN `fib` replaces recursion with an explicit stack (F77 has none), the C `fib` is flattered by gcc's partial unrolling, and the Oberon `REAL` is a 32-bit single so its `nbody` and `mandel` results differ from the double-precision languages in later digits; the README lists these and other differences.

The repository keeps the results of its own runs. Here are the five Lisp rows (the project's reference machine, a 4-core aarch64 VM; native times are SBCL's), as `compare.py` prints them from the checked-in results files:

| Benchmark | NeoGenera s | native s | slowdown |
|---|---|---|---|
| Lisp `fib 42` | 4.70 | 1.54 | 3.1x |
| Lisp `sieve 1000000 180` | 1.48 | 0.30 | 4.9x |
| Lisp `nbody 4500000` | 2.35 | 0.20 | 11.8x |
| Lisp `mandel 2900` | 1.70 | 0.65 | 2.6x |
| Lisp `matmul 700` | 1.46 | 0.25 | 5.8x |

Across all twenty C, Pascal, FORTRAN and Lisp rows in that file the slowdown against the native compilers ranges from 2.6x to 18.4x. A baseline JIT cannot match an optimising native compiler that allocates registers across basic blocks and unboxes floats; what it gives, for no effort on your part, is a performance that is the same order of magnitude as one, in a system you can redefine while it runs.

## Exercises

1. **Time it twice.** Define a function with a million-step loop in a file and run it with `--load` as a top-level `defun`, then run the same file via `(load "file.lisp")` from a one-line script. Report the ratio, and explain it in one sentence.
2. **Find the call.** Write a loop that sums `(mod i 7)` for `i` below ten million, with `i` declared a fixnum. Disassemble it. Is `mod` an instruction or a call? Now remove the declaration and compare the disassembly and the time.
3. **Meter your own.** Meter `(analyse *dna* 6 5)` with `:type :call-tree` and `:functions '(analyse commonest-kmers string< subseq)` for a 200,000-base sequence. How much of `commonest-kmers` is `string<`? The sort predicate compares counts first and falls back to `string<` only for ties. Change the program to sort only by count (leaving ties in any order) and meter again: how does the number of `string<` calls change?
4. **The collector.** Write a function that builds a list of a million conses and a second that builds a vector of a million fixnums. Use `time` and `show-gc-status` on each. Which makes the collector work harder? Which keeps more live data? Explain in terms of "what survives".
5. **Native code on and off.** Run the five-line `fib` function with `NG_JIT=0`, with the default, and with `NG_JIT_THRESHOLD=0`. Also run the default with `NG_JIT_STATS=1`. How many functions were compiled? Which instruction does the report say is still run by the interpreter most?

## Where next

The built-in manuals for this chapter are `:doc metering-manual` (the whole Metering interface, including the exploring and hoisting commands), `:doc tools-manual` (the statistical profiler, `with-profiling` and `profile-report`) and `:doc window-system` (the who-line gauges and Peek). The design notes behind the machine are in the source tree under `docs/design/`: `vm.md` for the instruction set and quickened code, `jit.md` for the native-code generators (register conventions, deferred operands, float variables, the x86-64 emulator that tests the x86-64 generator on any host), `gc.md` for the collector, its write barrier and its verification tools (`--gc-verify`, `NG_NURSERY_KB`), and `compiler.md` for the declarations and the type specialisation. `bench/compare/README.md` explains the cross-language suite in full.
