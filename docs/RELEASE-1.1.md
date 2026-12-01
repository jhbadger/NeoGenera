# NeoGenera 1.1

NeoGenera 1.1 grows the environment in three directions: more of the languages and tools that came with Symbolics Genera, native code that makes the
whole thing much faster, and a long run of Common Lisp conformance fixes.

**Languages in the environment.** Pascal, FORTRAN 77 and ANSI C compile into the running Lisp world and share its integers, functions and objects, each with an
editor mode, templates and an evaluator (C also has `time.h`, `setjmp.h`, `signal.h`); Prolog compiles into it with a Lisp bridge; Joshua is an expert-system shell with
forward and backward rules and truth maintenance; Statice is an object database with transactions, indexes and a log; and a bytecode assembler lets you write VM instructions
and have them verified. Flavors, the Symbolics object system, sits over CLOS, with a Flavor and Class Examiner.

**Tools from the Genera manuals.** Stack groups (coroutines); resources, `letf`, locatives, `defselect`, `condition-bind` and the other idioms old Lisp Machine code uses;
`formatting-table`, item lists, columns and borders for output, all keeping their clickable objects; the Metering Interface, with function-call and call-tree metering,
statistical metering, output fields and an interactive call tree; the Demonstrations Facility; and a stepper that pauses in the window Listener, with breakpoints and
single stepping. Also: an init file, Document Examiner commands, a Program Development Tutorial, `defsystem` through logical pathnames, and games.

**Speed.** The VM is 1.3x to 5.5x faster on the cross-language benchmarks (`bench/compare`), and there is a native-code compiler, on by default on aarch64. An x86-64 version is
also included. On an x86-64 server it makes the cross-language benchmarks 1.6x to 8.1x faster than the same build with `NG_JIT=0` (fib 1.6x Lisp, 2.8x C, 3.3x Pascal, 4.7x FORTRAN; sieve 8.0x, 8.1x, 5.7x, 6.4x; nbody 2.9x, 4.2x, 4.5x, 2.4x; mandel 2.4x, 4.8x, 3.4x, 3.0x; matmul 2.7x, 6.2x, 4.8x, 2.8x), and it is also tested by an x86-64 emulator that passes the whole Lisp suite. Typed float arithmetic and float arrays are
open-coded and unboxed within a block.

**Common Lisp.** Every standard Common Lisp symbol is defined and an `ansi-test` baseline is recorded (`docs/ANSI-TEST.md`); the printer, pretty printer, reader, pathnames,
packages (with locks), arrays (multi-dimensional, specialised, displaced), complex numbers, strings of characters and a generational garbage collector all arrived or improved.

**Notes.** The garbage collector, complex numbers and multi-dimensional arrays that the 1.0 notes list as missing now exist; `docs/COMPATIBILITY.md` lists the deviations that remain.
Metering and stepping work on the functions you call by name and on functions defined at the Listener, not on machine instructions (see the manuals). `CHANGELOG.md` has the full list.

**Try it:** `make world && bin/neogenera --ui`, then `:tutorial`, `:show demonstration names`, or `:doc metering-manual`.
