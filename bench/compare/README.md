# NeoGenera cross-language benchmarks

Five kernels, each written in Lisp, Pascal, C and FORTRAN 77, with identical results in every language
(checked bit-for-bit: same prime counts, iteration counts, matrix checksums and n-body energies), and in Oberon-07 and Forth (see "Oberon" and "Forth" below).

| kernel | what it stresses |
|---|---|
| `fib`    | function calls, small-integer arithmetic (naive recursive Fibonacci) |
| `sieve`  | integer loops over a 1,000,000-element byte/boolean array, repeated |
| `nbody`  | double-float arithmetic, five-body Jovian simulation (Benchmarks Game) |
| `mandel` | double-float inner loops with data-dependent exit, N x N grid, 100 iterations max |
| `matmul` | 2-D double-float arrays, N x N matrix multiply |

`sizes.txt` holds the problem size of each benchmark, **the same in every language**, so all four versions of a kernel do the
same work (they print identical results) and the languages can be compared with one another as well as with their native
compilers; `run-all.sh native` runs the native programs at the same sizes. In NeoGenera (aarch64, native code on) each takes a
few seconds to about 20 s; `results-neogenera-reference.txt` is a run on a 4-core aarch64 Linux VM (2026-11-30, native code on). (The first version of this suite used smaller sizes for C,
Pascal and FORTRAN, which NeoGenera then ran much more slowly than Lisp.)

## Running

```sh
make world                              # in the NeoGenera checkout
bench/compare/run-all.sh neogenera      # all 20 in NeoGenera (~10 min);  add language names to run a subset
bench/compare/run-all.sh native         # gcc/cc -O2, gfortran -O2, fpc -O2 -Mobjfpc, sbcl --script
bench/compare/compare.py                # table: NeoGenera s, native s, slowdown
```

Override tools with `CC=clang FC=gfortran-14 FPC=fpc SBCL=sbcl`. One benchmark by hand:

```sh
bench/compare/run-neogenera.sh pascal mandel 1650      # inside NeoGenera
echo 1650 | ./build/p-mandel                           # native Pascal reads its parameters from standard input
./build/c-mandel 1600                                  # native C takes argv;  sbcl --script lisp/mandel.lisp 2900
```

Times are the run only: parsing/compiling the source is excluded in NeoGenera (`ELAPSED` line) and the compile step
is excluded natively. Native programs take from a fraction of a second to a few seconds at these sizes.

## Notes on fairness and known differences

- **Lisp** is portable Common Lisp with `(optimize (speed 3) (safety 0))` and fixnum/double-float declarations, so it
  runs unchanged in SBCL. The float vectors and matrices are specialised `double-float` arrays in both
  (`lisp/common.lisp`); only the sieve's byte vector differs (a `simple-vector` on NeoGenera, whose compiler does not type
  `(unsigned-byte 8)` arrays, so open-coded `svref` is faster there).
- **Pascal** targets `fpc -Mobjfpc` (32-bit `integer`, `real` = double). Parameters come from standard input.
- **FORTRAN** is fixed-form F77 (`I0`/`F0.n` edit descriptors need gfortran, which has them). F77 has no recursion
  and NeoGenera's FORTRAN does not implement it, so `fib.f` replaces the recursion with an explicit stack: same
  number of "calls", but it measures loop/array speed rather than call speed.
- **C** `fib`: gcc -O2 partly unrolls the recursion, so native `fib` is flattered compared with the other kernels.
- Native gfortran, fpc and SBCL were **not available** where these were written; only gcc (C) was run natively. The
  Pascal/FORTRAN/Lisp sources run and agree under NeoGenera. (gfortran, fpc and sbcl have since been run natively by the user.)
- **SBCL arguments.** `sbcl --script file args` does not reliably leave the script name in `*posix-argv*`, which the first version
  of `common.lisp` relied on; every SBCL run then used the program's default size and reported ~0 s. The arguments now travel in
  the environment variable `BENCH_ARGS` (falling back to the trailing integers of `*posix-argv*`), each program prints an `ARGS ...`
  line, and `run-all.sh native lisp` marks a run `FAILED` when that line differs from `sizes.txt`. If in doubt:
  `echo '(print sb-ext:*posix-argv*)' > /tmp/a.lisp; sbcl --script /tmp/a.lisp 1 2`.

## Oberon

`oberon/*.mod` are the same five kernels in Oberon-07 (`fib.mod` is module `Fib`, started with `Oberon.Call Fib.Run 42 ~`: the parameters follow the
command and are read with a `Texts.Scanner`, output goes through `Texts`). `run-all.sh neogenera oberon` runs them at the sizes of `sizes.txt`.
No native Oberon compiler is assumed, so `run-all.sh native` skips them and `compare.py` shows `-` for their native time.

- `fib`, `sieve` and `matmul` print the same results as the other languages (`matmul` sums its checksum in INTEGERs, exact below 2^31).
- **`nbody` and `mandel` do not.** Oberon-07's `REAL` is a 32-bit single (there is no `LONGREAL`), and NeoGenera rounds every `REAL` operation to 24
  bits, so the energies and Mandelbrot counts differ in the later digits (e.g. `mandel 200`: 10329 points inside against 10331 in double precision).
  They do the same work, but their results are not comparable bit for bit.
- Every `REAL` operation is rounded to single with the `ROUND32` instruction (2026-12-02; before that a Veltkamp split in Lisp, first as a function call, then
  inline). Full-size timings, same VM: `fib` 8.6 s, `sieve` 2.8 s, `nbody` 7.4 s (was 44 s), `mandel` 5.8 s (was 66 s), `matmul` 5.5 s (was 21 s). The
  float kernels are still slower than the double-precision Pascal ones: they pay one conversion pair per operation.

## Native code (JIT)

The aarch64 native-code compiler (docs/design/jit.md) is on by default, so `./run-all.sh neogenera` uses it. `NG_JIT=0 ./run-all.sh
neogenera` runs the interpreter alone for comparison (the variable passes through to `run-neogenera.sh`).

## Forth

`forth/*.fth` are the same five kernels in ANS Forth, run by the Forth Tool Kit (`run-all.sh neogenera forth`; one by hand:
`run-neogenera.sh forth fib 30`). Each file defines `RUN`, which takes its parameters from the stack (`30 RUN`, `1000000 2 RUN`),
and prints its result. Floating point is IEEE double, so `nbody` and `mandel` give the same numbers as the double-precision
languages (checked: `mandel 100` 2594 points inside / 304548 iterations, `nbody 1000` -0.169075164 and -0.169087606, `matmul 200` checksum 38402000).

- **Sizes differ** (see `sizes.txt`): the Forth world is 16 MB (the data space is a byte vector and each byte takes a word of Lisp
  heap), so `matmul` is limited to N <= 300 and the `sieve` to 1,000,000; and the Forth machine is a threaded-code interpreter written in
  Lisp, several times slower per operation than compiled Lisp, so the other sizes would take minutes. Compare Forth with the others by
  work per second, not by time at one size.
- Forth runs with the world `forth-make-world :memory-size 16777216` (the default 1 MB world is too small for the arrays).
- No native Forth is assumed, so `run-all.sh native` skips these and `compare.py` shows `-` for their native time. (To try them in gforth by
  hand, `{: :}` locals and `ALLOCATE` are the only less common words used, and gforth has both.)

## Integer modes

The C toolkit has an opt-in typed-integer mode (`*c-integers*`, default `:generic`; see docs/manual/c-manual.md). `./run-all.sh
neogenera-fixnum` runs the C benchmarks with it (`LANGS_FIXNUM` changes the language list; `NG_INTEGERS=fixnum ./run-neogenera.sh c fib 30`
runs one) and `./compare.py` then prints a generic-vs-fixnum table. Results are bit-identical in both modes (tests/lisp/vm-fast-tests.lisp
checks it); `long` arithmetic wraps at 2^61 in `:fixnum` mode instead of 2^64.

## Compiler finding (NeoGenera), fixed

The first version of this suite found that `(declare (type (simple-array (unsigned-byte 8) (*)) v))` followed by `(aref v i)` failed
("not of type SIMPLE-VECTOR"): the compiler read every non-character `simple-array` declaration as `simple-vector`. Under `(safety 0)`
it was worse -- `aref` read the array's header. The compiler now reads float arrays as float arrays (and types `aref` on them as a float),
makes no assumption about other element types or an unknown rank, and expands `deftype` names, so the float kernels use the same
declarations as SBCL.
