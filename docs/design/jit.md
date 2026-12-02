# Native code (the JIT)

Two code generators share one design: `src/jit.c` translates hot bytecode functions to **aarch64** machine code, and `src/jit_x64.inc`
(included by `jit.c`) to **x86-64**. Each is a *baseline* compiler: one native template per bytecode instruction, no register allocation
across instructions, the same value stack in memory as the interpreter. Native code is **on by default on aarch64 (Linux and macOS) and
on x86-64 (Linux and macOS/Intel)** and unavailable elsewhere; exactly one generator is compiled in, chosen by `NG_JIT_A64` / `NG_JIT_X64`
in `neogenera.h`. The startup banner says which state you are in (`NeoGenera 1.1.0 [JIT on]`, `[JIT off]`, `[JIT unavailable]`), as does
`(jit-status)`. Everything below describes the aarch64 generator (register names `x19` ...); the x86-64 differences are in
[x86-64](#x86-64) at the end.

    NG_JIT=0 build/neogenera ...            # off (also off, no, false); otherwise on: a function is compiled the 200th time it is entered or looped
    NG_JIT_THRESHOLD=0                      # compile every function the first time it runs (used by the tests)
    NG_JIT_THRESHOLD=200                    # the default
    NG_JIT_VERBOSE=1                        # report each compilation on stderr
    NG_JIT_STATS=1                          # at exit: functions compiled, code size, the instructions still run by vm_step
    NG_JIT_DUMP=1                           # write each blob to /tmp/jitdump-N.bin (objdump -D -b binary -m aarch64, or -m i386:x86-64)
    (%jit-configure enabled threshold)      # from Lisp: returns the previous state (T, 0 or NIL when native code is unavailable)
    (%jit-info)                             # the number of functions compiled so far

On other CPUs `NG_JIT` is ignored and everything is interpreted. Saved heap images carry no native-code state: the handles
and hotness counters are cleared when an image is saved, so images stay reproducible and code starts cold after a restore.

## What it does

When a code object becomes hot (`jit_lookup`: a counter in `C_JITCNT`, bumped at every function entry, return into it and backward
jump) its instructions (`C_INSTRS`, the canonical ones, not the quickened copy) are compiled to a blob in an executable arena
(256 MB of address space, reserved lazily). The handle goes in the code object's `C_JIT` slot. Both slots are fixnums, so the
collector ignores them; the handle carries a per-process epoch, so a handle restored from a heap image is ignored.

Native code is entered from the interpreter loop (`run_jit` in `vm_execute`) at any instruction start, through a table of offsets.
That is how a loop that is already running in the interpreter moves into native code: the backward `JMP` that makes the counter
overflow enters the blob at its target (on-stack replacement for free, since the layouts are identical).

### Registers

| | |
| --- | --- |
| x19 | value-stack pointer: the next free slot |
| x20 | frame pointer: `&stack[base]`, the locals |
| x21 | the constants vector, `&SLOT(consts, 0)` |
| x22 | the `JitCtx` (state shared with the interpreter loop) |
| x23, x24 | `NIL`, `T` |
| x25 | the running closure, untagged (for `FREF`) |
| x26 | the stack limit (checked at entry only) |
| x27 | the current `VFrame` |

### Instructions

* **Open-coded** with a fixnum fast path and an out-of-line slow path: `CONST LREF LSET FREF POP DUP SLIDE GREF GFUN GSET BIND
  UNBIND JMP JNIL JNNIL EQ NOT CAR CDR CARX CDRX`, generic `ADD SUB MUL` and the comparisons (fixnum, and flonum/flonum), the fixnum
  and flonum instructions (`ADDFX ... ADDFL ...`, flonum results allocated inline from the nursery), `SVREF SVSET` and their
  trusted forms, `AREF2 ASET2` (two-dimensional arrays), `DVREF DVSET AREF2F` and their trusted forms (float arrays), `CHKTYPE double-float` (also fused with a preceding `CHKUNDEF` on a pending value or `CAREF`: one float check, the interpreter runs both on failure), `DIV SQRT ZEROP FLOAT1 FLOAT2`, `ROUND32` (a typed float instruction: `fcvt` to single and back; takes and leaves an unboxed double like `ADDFL`), comparisons fused with the `JNIL`/`JNNIL` that follows, `WRAP CHKUNDEF CAREF CAREFAGG CASET IXCHK CHKFIX`.
* **Everything else** calls `vm_step`, which executes the single instruction with *the interpreter's own handler*: the data
  instructions live in `src/vm_dataops.h`, which is included both in the interpreter loop and in `vm_step`, so the two cannot disagree.
  All the error messages therefore come from one place. Every open-coded instruction's slow path is also `vm_step`, entered with the
  stack exactly as it was before the instruction.
* **Calls.** `CALL` of a function that is not a closure goes through `apply_stack`. `CALL` of a closure that takes exactly the given
  number of required arguments and is already compiled pushes the VM frame natively and jumps straight into the callee's native code;
  `RET` pops it and resumes the caller from its frame (a shared stub looks the caller's native code up). The call stack is the VM frame
  stack, so native recursion does not use the C stack. A callee that is not compiled yet, `&optional` and `&rest` lambda lists,
  `TAILCALL` and `RETV` return to the interpreter (`JIT_EXIT_BAIL`), which does them.
* **Safe points.** Garbage collection, interrupts and profile samples happen only where they always did: at calls and backward
  jumps, and there native code first tests `gc_pending`, `ng_attention` and `prof_pending`; if any is set it returns to the interpreter
  (`JIT_EXIT_BAIL` for a call, `JIT_EXIT_SAFEPOINT` for a jump), which polls exactly as `OP_CALL`/`OP_JMP` do and resumes.

### Deferred operands

Within straight-line code `LREF` and `CONST` do not push: they record a *pending entry* (`pend[]`: a frame slot or a constant index), at
most `MAXPEND` of them, always the top of the stack above what is in memory. An instruction listed in `lazy_op` takes its operands
from there (`opnd`) and writes its result to memory (`lazy_push_result`); every other instruction first `flush`es them (pushes them for
real, using x15). Invariants:

* **Nothing is pending at a jump target.** The code that falls into a target flushes; branches are emitted after the operands are popped.
  So native code may be entered only at jump targets (the table sends every other instruction start to the interpreter).
* **Slow paths see the exact stack.** Each stub records the entries pending when it was created and pushes them before `vm_step`.
  A fast path decides before it changes `x19`. `CHKUNDEF` on a pending value leaves it pending; its slow path (the error) pushes
  everything, runs the instruction and resumes the interpreter after it (`STUB_BAILSTEP`).
* **One result can be pending, in x28.** When the next instruction (not a jump target) is a lazy one, `lazy_push_result` leaves the
  result in `x28` as a `PK_REG` entry. Since every instruction that takes operands first flushes everything that is not its operand,
  no other result is pending then, so one register is enough. The instruction's slow paths are marked (`regres`) and pop the result
  `vm_step` pushed into `x28` before rejoining. `x28` is callee-saved and no template writes it before its last slow-path branch.
* **An unboxed float can be pending, in d8.** A typed float instruction whose consumer (skipping `LREF`/`CONST`) is another typed float
  instruction or `POP` leaves its result as a raw double (`PK_FLO`, `flo_result`). Typed float instructions read it with `fopnd`;
  every other instruction calls `materialize_flo` first (box it into `x28`), and `store_entry` boxes it when it is flushed. Boxing calls
  the allocator, so it is done only where no other register is live. `d8` is callee-saved and saved by the common prologue.
* **A slot can be pending.** A `let` creates its variables by pushing their values, so `jit_depth` (a dataflow pass over the bytecode)
  gives the stack depth at each instruction, and an `lref` of a slot at or above the depth in memory flushes first. Where the depth is
  unknown or the paths disagree, nothing is deferred. `lset` flushes after popping its value, so nothing pending refers to the old value.

## Rules (read before changing it)

* **Anything that can run Lisp code can collect garbage and move the code object.** After every helper call native code reloads the
  registers that point into it (`reload_regs`: closure, constants, from the frame, which the collector updates), `vm_step` recomputes
  its instruction and constant pointers from the frame each time, and the interpreter re-derives its frame state when native code
  returns. Never cache a heap pointer across a helper call.
* **A slow path must see the stack untouched.** Open-coded instructions decide on the fast path before they modify `x19`.
* **Stores of pointers into heap objects need the write barrier** (`wb_check`: a cheap nursery-range test, then `jit_wb`).
* **Error unwinding** is `longjmp`, as everywhere: native frames hold nothing that needs cleanup (callee-saved registers are
  restored by the jump), but the stack pointer and `fr->pc` must be stored before a helper that can signal (`step_call` does).
* Encodings are written by hand: after touching the emitter, disassemble a dump (`NG_JIT_DUMP`, `objdump -D -b binary -m aarch64`).

## Testing

`tests/lisp/vm-fast-tests.lisp` runs every `*vf-programs*` shape natively (`with-jit`) against the evaluator, and has native-code
tests for a loop that becomes native mid-run, a differential fuzz test (random routines from the assembler fuzzer, run interpreted and
native, results must agree), recursion to the stack limit, errors unwinding through native frames, multiple values,
primitives and closures, and collections inside helpers. The strongest check is the whole suite with every function compiled the
first time it runs:

    NG_JIT=1 NG_JIT_THRESHOLD=0 build/neogenera -i build/neogenera.img --no-toplevel --load tests/lisp/run-all.lisp

(about 27,000 functions, 80 MB of code; all tests pass, and it is faster than interpreting.) The arena is not reclaimed: when it
is full no more functions are compiled and everything else is interpreted.

## macOS

The macOS path (`MAP_JIT`, `pthread_jit_write_protect_np` around writes, `sys_icache_invalidate`) is written to Apple's documentation
but has only been compiled, not run: development and the tests above ran on aarch64 Linux. A process that is code-signed with the
hardened runtime needs the `com.apple.security.cs.allow-jit` entitlement.

## x86-64

`src/jit_x64.inc` is the same compiler for the System V x86-64 ABI. The analysis (stack depths, jump targets, which instructions take
deferred operands), the templates, the stubs, the safe points and the rules above are the same; the encoder and the register plan are not.

| | |
| --- | --- |
| rbx | value-stack pointer: the next free slot |
| r12 | frame pointer: `&stack[base]`, the locals |
| r13 | the constants vector, `&SLOT(consts, 0)` |
| r14 | the `JitCtx` |
| r15 | `NIL` |
| rbp | the one pending result (`PK_REG`) |
| rax rcx rdx rsi rdi r8-r11 | scratch; all lost across a helper call, as is every xmm register |

Where it differs from the aarch64 generator, and why:

* **Six callee-saved registers, not ten.** `T`, the running closure, the current `VFrame` and the stack limit are not in registers: `T` is read
  from `ctx->tt` when a boolean is made (`MOV` + `CMOVcc`), the rest from `ctx->fr` / `ctx->splim`. Every native call and return keeps `ctx->fr`
  and `ctx->fp` current, so those are always right.
* **No unboxed floats in registers.** The aarch64 generator keeps a typed float result in `d8`, which survives calls; an xmm register
  does not. A flonum result is boxed inline from the nursery (a bump allocation) every time. Typed float arithmetic is otherwise the same.
* **Flags.** An x86 `ADD` or `SUB` sets the flags, so nothing between a compare and its branch may touch them: the stack pointer
  moves with `LEA` (`vsp_add`), constants are loaded with `MOV` (never `XOR r,r`), and booleans are made with `MOV` + `CMOVcc`.
  Overflow is the CPU's overflow flag after `ADD`/`SUB`/`IMUL`. A condition inverts by flipping its low bit, for floats too.
* **Float compares** use `UCOMISD`. An unordered result (a NaN) is false for every typed compare: `a < b` is tested as `b > a` with "above",
  which an unordered result does not satisfy, and `=` is `sete` and `setnp` together. The generic compares send a NaN to the library
  (`JP`), as on aarch64.
* **Stack.** Every blob has the same frame (six pushes and an 8-byte pad), so `rsp` is 16-byte aligned wherever the body calls a helper.
  Native calls and returns are jumps, so native recursion still uses no machine stack. Exits take `eax` = reason, `ecx` = pc, `edx` = arg.
* **Encoding.** All branches are `rel32`, labels are byte offsets, there is no literal pool (addresses are 64-bit immediates), and the
  entry table holds 32-bit byte offsets from the start of the blob. `op_rr` / `op_rm` build REX, opcode, ModRM and SIB, so a template is
  written as `ld(RAX, RCX, 6)`, not as bytes.

### Testing without an x86-64 CPU

The development machine was aarch64, so `src/x64emu.inc` is a small x86-64 interpreter for exactly the instruction forms the generator emits.
`make jit-x64-emu` builds the kernel with `-DNG_X64_EMU` (the x86-64 generator, with its code run by the interpreter) and runs the native-code
tests with every function compiled on first use; any host works. It is unforgiving on purpose: after each helper call it overwrites every
caller-saved register, every xmm register and the flags with junk; it requires 16-byte alignment at every call; it requires the callee-saved
registers and `rsp` to be restored when the outermost blob returns; it randomises the flags that shifts and `IMUL` leave undefined; and it
stops on any opcode, prefix or high-byte register the generator does not use. Run the whole suite under it the same way as the aarch64 one:

    cc ... -DNG_X64_EMU -o build/neogenera-x64emu $(SRC)       # make jit-x64-emu does the first step
    NG_JIT_THRESHOLD=0 build/neogenera-x64emu -i build/neogenera.img --no-toplevel --load tests/lisp/run-all.lisp

(the interpreter runs roughly 100-150 million emulated instructions per second; the whole suite is about half an hour of CPU, the heaviest
test files 5-8 minutes each, so run the files in groups: `run-tests` takes a list of test names.)
What it cannot show is that the *real* CPU agrees with the interpreter about an instruction's semantics; it shares the author's reading of
the Intel manual with the generator. On an x86-64 machine `make test` and the command above with the real `build/neogenera` are the
authoritative check; `NG_JIT_DUMP=1` and `objdump -D -b binary -m i386:x86-64` give an independent look at what was generated. On an Intel
Mac, or on Apple silicon under Rosetta (`arch -x86_64 make test`), the macOS path (`MAP_JIT`, no write-protect toggling, no cache flush) applies.

## Not done

Tail calls and `&optional`/`&rest` calls in native code; unboxed floating-point locals (measured not to matter: float boxing is about
1 ns per operation, in the interpreter and under the JIT); more than one live value in registers (a real register allocator over a block; today one result and
up to four slot/constant operands are kept out of memory); a code cache that frees blobs of dead
functions; sharing the backend-independent half of `jit.c` and `jit_x64.inc` (the analysis, the stubs, the deferred-operand bookkeeping:
about 250 lines are duplicated, so a change to one must be made in the other); unboxed floats in x86-64 registers.
