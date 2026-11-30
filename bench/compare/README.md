# NeoGenera cross-language benchmarks

Five kernels, each written in Lisp, Pascal, C and FORTRAN 77, with identical results in every language
(checked bit-for-bit: same prime counts, iteration counts, matrix checksums and n-body energies).

| kernel | what it stresses |
|---|---|
| `fib`    | function calls, small-integer arithmetic (naive recursive Fibonacci) |
| `sieve`  | integer loops over a 1,000,000-element byte/boolean array, repeated |
| `nbody`  | double-float arithmetic, five-body Jovian simulation (Benchmarks Game) |
| `mandel` | double-float inner loops with data-dependent exit, N x N grid, 100 iterations max |
| `matmul` | 2-D double-float arrays, N x N matrix multiply |

`sizes.txt` holds the problem size of each benchmark, chosen so that **each takes roughly 30 s in NeoGenera**
(measured: 25-36 s on a 4-core aarch64 Linux VM; see `results-neogenera-reference.txt`). Sizes differ between
languages because NeoGenera runs them at different speeds, so compare each language with *its own* native compiler at
the *same* size. `run-all.sh native` does exactly that.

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
is excluded natively. Native programs finish in well under a second at these sizes (that is the point of the
comparison), so for steadier native numbers multiply the size (e.g. `mandel` N by 4, `fib` N by 5) and scale.

## Notes on fairness and known differences

- **Lisp** is portable Common Lisp with `(optimize (speed 3) (safety 0))` and fixnum/double-float declarations, so it
  runs unchanged in SBCL. `lisp/common.lisp` picks the array types: SBCL gets specialised arrays; NeoGenera gets
  `simple-vector` (see the compiler note below). The matrices are real 2-D arrays used through `aref` in both.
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

## Native code (JIT)

The aarch64 native-code compiler (docs/design/jit.md) is on by default, so `./run-all.sh neogenera` uses it. `NG_JIT=0 ./run-all.sh
neogenera` runs the interpreter alone for comparison (the variable passes through to `run-neogenera.sh`).

## Integer modes

The C toolkit has an opt-in typed-integer mode (`*c-integers*`, default `:generic`; see docs/manual/c-manual.md). `./run-all.sh
neogenera-fixnum` runs the C benchmarks with it (`LANGS_FIXNUM` changes the language list; `NG_INTEGERS=fixnum ./run-neogenera.sh c fib 30`
runs one) and `./compare.py` then prints a generic-vs-fixnum table. Results are bit-identical in both modes (tests/lisp/vm-fast-tests.lisp
checks it); `long` arithmetic wraps at 2^61 in `:fixnum` mode instead of 2^64.

## Compiler finding (NeoGenera)

`(declare (type (simple-array (unsigned-byte 8) (*)) v))` followed by `(aref v i)` fails in compiled code with
"The value #(...) is not of type SIMPLE-VECTOR": `parse-simple-array` in `lisp/compiler/05-types.lisp` still maps
every non-character `simple-array` to `:svec`, but `make-array :element-type` now returns specialised arrays.
The benchmarks avoid the declaration on NeoGenera; once the compiler learns specialised arrays, the Lisp kernels can
use the `#+sbcl` types everywhere.
