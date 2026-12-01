# Bytecode virtual machine

Status: implemented in `src/vm.c` (interpreter) and `lisp/compiler/` (code generator).

## Machine model

A stack machine over the shared value stack `vstack`. A call pushes the function, then the
arguments; the callee's frame base is the first argument. Locals (including `let`-bound
variables) occupy slots above the arguments and are addressed `base + n`.

VM-to-VM calls and returns do not recurse in C (explicit `vframes` stack), so tail calls are
real and deep recursion is bounded only by the value stack. A call into a primitive or
evaluator closure recurses in C through `apply_stack`.

`&optional` parameters that were not supplied receive the `UNSUPPLIED` marker; `&rest`
collects the remaining arguments into a list. `&key`, defaults and supplied-p variables
are compiled into the function prologue (they are source-level rewrites, not VM features).

## Multiple values

`values` stores its arguments in `mv_vals` and sets `mv_count`. Every `RET` resets the count
to 1; a `TAILCALL` forwards whatever the callee set. The compiler therefore **must** compile
a call in tail position as `TAILCALL`, including the last form of a function body inside
`block`. Consumers (`multiple-value-call`, `%multiple-value-call`) read the registers
immediately after the call returns.

## Instruction set

Operands are `int32` words following the opcode.

| Op | Operands | Effect |
|---|---|---|
| `CONST k` | constant index | push constant |
| `LREF i` / `LSET i` | frame slot | push local / pop into local |
| `FREF i` | free-variable index | push captured variable from the closure |
| `GREF k` / `GSET k` | constant index of symbol | global (special) variable access |
| `GFUN k` | symbol constant | push the symbol's function (error if undefined) |
| `POP`, `DUP` | | |
| `JMP t`, `JNIL t`, `JNNIL t` | address | jumps (`JNIL`/`JNNIL` pop the test) |
| `CALL n`, `TAILCALL n` | argument count | function and `n` arguments are on the stack |
| `RET` | | return top of stack |
| `CLOSURE k n` | code constant, free count | pop `n` captured values, push closure |
| `BOX` / `UNBOX` | | wrap / read a one-cell box |
| `BOXSET` | | stack `box, value` becomes `value`; stores into the box |
| `BIND k` / `UNBIND n` | symbol constant / count | dynamic binding |
| `SLIDE n` | | drop `n` values *below* the top (used at `let` exit) |
| `CAR CDR CONS EQ NOT` | | open-coded primitives |
| `ADD SUB MUL LT GT LE GE NUMEQ` | | open-coded two-argument arithmetic with fixnum fast path |
| `ADDFX SUBFX MULFX INCFX DECFX` | | fixnum arithmetic with no tests; wraps modulo 2^61 (see below) |
| `LTFX GTFX LEFX GEFX NUMEQFX` | | fixnum comparison with no tests |
| `LOGANDFX LOGIORFX LOGXORFX` | | bitwise operations on fixnums |
| `REMFX MODFX` | | fixnum `rem`/`mod`; signal `Division by zero` |
| `ASHFX n` | shift | fixnum shift by the constant `n` (negative: right) |
| `ADDFL SUBFL MULFL DIVFL` | | flonum arithmetic on two flonums (`DIVFL` signals `Division by zero`) |
| `LTFL GTFL LEFL GEFL NUMEQFL` | | flonum comparison |
| `FIXTOFL` | | fixnum to flonum |
| `CARX CDRX` | | `car`/`cdr` of a value known to be a cons |
| `SVREF SVSET SCHAR` | | `aref`/`svref`, `(setf aref)`/`%aset` and `char` with one subscript; a simple vector or string in range takes the fast path, anything else the generic `aref` |
| `SVREFX SVSETX` | | the same with the vector, the fixnum index and the range all trusted (`safety 0`) |
| `CHKFIX` | | signal a type error unless the top of stack is a fixnum (it stays) |
| `CHKTYPE tc` | type code | the same for `integer double-float real number cons list symbol null string simple-vector character` |
| `CHKRANGE k` | constant | the same for a fixnum in the range `(lo . hi)` held in constant `k` |

The `…FX`, `…FL`, `CARX`, `CDRX`, `SVREFX` and `SVSETX` instructions do no checking of their own: the compiler emits them only
where operand types are established (see compiler.md, "Declarations, policy and type specialisation"). `ADDFX`, `SUBFX`,
`MULFX`, `INCFX`, `DECFX` and `ASHFX` wrap modulo 2^61 on overflow.

### Instructions of the C, Pascal and Fortran toolkits

Code the three toolkits generate used to call a small Lisp function for every integer wrap, array access, subscript check and
"has this variable been given a value" test, which made a C call cost about four VM calls. These are now instructions, each with an
inline fast path and a fallback that calls the Lisp function of the same name, so errors and their messages are unchanged:

| Instruction | Replaces | Fast path |
| --- | --- | --- |
| `WRAP k` | `%cr-s8` ... `%cr-u64` | a fixnum is truncated in C (`k`: 0 s8, 1 u8, 2 s16, 3 u16, 4 s32, 5 u32, 6 s64, 7 u64) |
| `CHKUNDEF c` | `%cchk`, `%pchk`, `%f7-rd` (via `%chk-undefined`) | the top of stack is not the marker; `c` is `(marker function . name)` |
| `CAREF`, `CAREFAGG`, `CASET` | `%cr-aref`, `%cr-aref-agg`, `%cr-aset` | an in-range subscript on a vector whose element is not a symbol |
| `CDIV`, `CREM` | `%cr-div`, `%cr-rem` | two fixnums, a non-zero divisor, and a quotient that is still a fixnum |
| `IXCHK c` | `%pidx`, `%f7-ix` (via `%index-check`) | a fixnum in `lo..hi` becomes `x-lo`; `c` is `(lo hi function . name)` |

The compiler (`gen-call`, and `*inline-ops*` in `lisp/compiler/00-defs.lisp`) emits them for calls to those names, so they are
open-coded only when called by name: `(funcall (symbol-function '%cr-aref) ...)` is always the real function, which the tests use as
the oracle (`tests/lisp/vm-fast-tests.lisp`). `%chk-undefined` and `%index-check` are ordinary functions as well; they become
instructions when their marker, function and bounds are literals.

## Native code

Hot functions can be compiled to aarch64 or x86-64 machine code that runs on the same stack and frames as the interpreter: see `jit.md`. The
interpreter loop enters native code at function entry, after a return, after a call to a primitive, and at a backward jump
(`JIT_RESUME`, `run_jit`), and takes over again whenever native code returns (`JIT_EXIT_*`). The data instructions are defined once, in
`src/vm_dataops.h`, and included both in `vm_execute` and in `vm_step` (one instruction on behalf of native code).

## Interpreter loop

`vm_execute` keeps the value-stack pointer, the stack base and its limit in locals (`sp`, `stk`, `splim`); the globals `vsp` and `vstack`
cannot live in registers because the build uses `-fno-strict-aliasing`. The rule inside the loop is: **`OUT()` before anything that may
read the value stack, signal an error, allocate a large object, collect or run Lisp; `RELOAD()` after**. `RELOAD_FRAME()` reloads only the
frame (code, constants, base, pc) and is what the VM's own call and return use. A call to a closure that takes exactly its required
arguments pushes the frame inline (`ENTER_CLOSURE`); everything else goes through `vm_enter`. The profiler, collector and scheduler
flags are tested together at a call (`SAFEPOINT`).

Flonums are allocated inline from the nursery (`make_flonum_fast` in neogenera.h; under ASan the real function is used), and the
generic `ADD`, `SUB`, `MUL` and the comparisons have a flonum/flonum fast path, so untyped floating-point code does not call `num_add`.

### Quickened code

Every code object carries a second instruction array, `C_QINSTRS`, built when the code object is made (`vm_quicken`, called from
`%make-code` and the fasl loader) and the one the interpreter runs. It has **the same length and the same words** as `C_INSTRS`, except
that the first word of some instruction sequences is replaced by an internal fused opcode (numbered from `OP_COUNT`; they exist only in
`vm.c`). The fused instruction reads its operands from where the original instructions' operands still are and advances `pc` past the
whole sequence. Because nothing moves, jump targets and the pcs saved in frames are identical in both arrays, a jump into the middle of
a sequence runs the original instructions, and the assembler, verifier, disassembler, debugger and fasl writer only ever see the
canonical code. Fused sequences:

| Sequence | Fused instruction |
| --- | --- |
| `LREF a  LREF b`, `LREF a  LREF b  LREF c`, `LREF a  CONST k` | `QLREF2`, `QLREF3`, `QLREFC` |
| `LREF a  RET` | `QLREFRET` |
| `LREF a  CONST k  ADD`, `SUB`, `ADDFX`, `SUBFX` | `QLK_ADD`, `QLK_SUB`, `QLK_ADDFX`, `QLK_SUBFX` |
| a comparison (generic, `FX` or `FL`) followed by `JNIL`, also preceded by `LREF a  CONST k` or `LREF a  LREF b` | `QJ_*`, `QJLC_*`, `QJLL_*` |
| `DUP  LSET a  POP` (an assignment whose value is unused) | `QSETLOC` |
| `CONST k  DUP  GSET s  POP` (a global set to a constant: the toolkits' line tracking) | `QGSETC` |
| `LREF a  CHKUNDEF c` | `QLREFCHK` |
| `LREF a  CONST k  SVREF  CHKUNDEF c` (k a non-negative fixnum: a FORTRAN scalar in its storage vector) | `QFRD` |
| `LREF a  CONST k  LREF b  SVSET  POP` (a storage-vector cell set from a local), `SVSET  POP` | `QSTK`, `QSVSETPOP` |
| `CONST k  ADD`, `SUB`, `ADDFX`, `SUBFX`; `LREF a  LREF b  ADD`, `SUB`, `MUL` | `QADDK` ..., `QLLADD`, `QLLSUB`, `QLLMUL` |
| `CONST k  POP`, `SLIDE a  POP`, two or three consecutive `SLIDE`s | `QCONSTPOP`, `QSLIDE_POP`, `QSLIDE2`, `QSLIDE3` |

To add a fusion: add an enum value, a case in `vm_execute` that reads operands at their canonical offsets, a rule in `vm_quicken`, and
a program exercising it to `*vf-programs*` in `tests/lisp/vm-fast-tests.lisp` (every program is run compiled and by the evaluator).

`(+ a b c)` folds into `ADD ADD`; `1+`/`1-` become `CONST 1; ADD/SUB`. Open-coding assumes the
standard definitions of these functions are not redefined.

## Writing instructions by hand

`defasm` (docs/design/asm.md, manual `:doc bytecode-manual`) assembles routines from instruction lists. It verifies stack depth, frame
slots, jump targets, dynamic bindings and the operand types of the unchecked instructions before building the code object, so a
hand-written routine cannot violate the assumptions this document makes ("the compiler emits them only where operand types are
established").

## Safe points

`CALL` and `TAILCALL` poll `gc_pending`. After a collection or after any call that may have
run Lisp code, the interpreter loop reloads its cached `ip` / `consts` pointers from the
current frame (`RELOAD`), because the code object may have moved (and its locals `sp` / `stk` from the globals, see "Interpreter loop").

`CALL`, `TAILCALL` and backward `JMP`s also poll `ng_attention`, the request to switch processes
(preemption, an interrupt or an arrest; see `processes.md`). Another process may collect while
this one is switched out, so the loop reloads afterwards as it does after a collection.
