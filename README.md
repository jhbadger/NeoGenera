# NeoGenera

A Lisp environment in the spirit of the Symbolics Genera workstations: a small C kernel, and a system written in
Lisp itself, with a text-mode window system, an Emacs-style editor, integrated hypertext documentation and libraries for
mathematics, statistics and bioinformatics. Version **1.1.0**. A scripted tour recorded from the real program is in
`docs/tour.cast` (`asciinema play docs/tour.cast`).

## What it is

* **A Lisp you can read.** A C kernel (tagged objects, bignums with Karatsuba multiplication, exact ratios, a copying garbage collector, a bytecode VM,
  checksummed heap images, a terminal backend) and a Common Lisp subset written in Lisp: CLOS, conditions and restarts, Gray streams, `loop`, `format`,
  `defstruct`. The bytecode compiler is written in Lisp and **compiles itself to a byte-identical fixed point**. See
  [`docs/COMPATIBILITY.md`](docs/COMPATIBILITY.md) for the differences from ANSI Common Lisp.
* **A Genera-style environment.** A text window system with mouse-sensitive output (presentations: click any printed object for commands that apply to it),
  an Emacs-style editor with an undo tree, Inspector, cross-reference, trace, stepper, profiler, class and package browsers, and an interactive debugger.
  Several Lisp **processes** run at once (preemptive, with locks and `process-wait`), and **Peek** shows them live.
* **Documentation inside the system.** Manuals, docstrings and cross-references in one viewer (`:doc`, `:search-doc`), runnable examples, HTML and PDF
  export, and an interactive tutorial (`:tutorial`).
* **Quantitative work.** Linear algebra, probability distributions, hypothesis tests, linear and generalized linear models, data frames, text and SVG plots,
  seedable random numbers and a symbolic algebra layer, validated against R and NIST reference values.
* **The Oberon Tool Kit.** Wirth's Oberon-07 compiled into Lisp, checked as the Report asks, with the standard modules
  `Texts`, `Files`, `Oberon` and `Math` as *Programming in Oberon* defines them: the tutorial's examples are commands that read
  their parameters from `Oberon.Par` and write to `Oberon.Log` through `Texts`, and they run (`examples/oberon/`).
  Modules load on first use, a DEFINITION declares a module written in Lisp, and Oberon mode in the editor compiles and
  calls commands. See `:doc oberon-manual` and `examples/20-oberon.lisp`.
* **The Forth Tool Kit.** ANS Forth (X3.215-1994): the Core word set and all the optional ones (blocks, double numbers, exceptions, files,
  floating point, locals, memory allocation, tools, search order, strings) on a 32-bit-cell machine with the standard's loops,
  `CREATE ... DOES>`, `CATCH`/`THROW` and wordlists. `:Forth` is the interactive loop; `forth:eval`, `forth:define` and `LISP-EVAL` connect it to
  Lisp; Forth mode in the editor interprets definitions and shows the stack. A Forth-level conformance suite and sample programs
  (`examples/forth/`, including DNA work) come with it. See `:doc forth-manual` and `examples/21-forth.lisp`.
* **The Pascal Tool Kit.** As on Genera, Pascal (ISO and Pascal/VS) compiles into Lisp: bignum integers, checked
  uninitialised variables and subscripts, units, calls between Pascal and Lisp, classes, generic functions and methods
  compiled into CLOS (`%include clos`), and a syntax-directed Pascal mode in the
  editor with templates, completion and incremental compilation. See `:doc pascal-manual` and `examples/11-pascal.lisp`.
* **The FORTRAN Tool Kit.** ANSI FORTRAN 77 with the Symbolics extensions compiles into Lisp: arbitrary-size integers, detection of
  uninitialised values, stronger type checks, `DO WHILE`/`ENDDO`/`INCLUDE`, bit operations and binary patterns, packages, full
  formatted and list-directed I/O, types, generic functions and methods compiled into CLOS (`INCLUDE 'CLOS'`), and a
  fixed-format FORTRAN mode in the editor. See `:doc fortran-manual` and `examples/12-fortran.lisp`.
* **The C Tool Kit.** ANSI C (with `//` comments, mixed declarations, `long long`, `_Bool`, designated initializers and
  variadic macros) compiles into Lisp with a full preprocessor and standard library. Pointers, arrays and `malloc`ed
  memory are checked, so overruns, null and dangling pointers, double frees and uninitialised variables are errors that
  name the function and line; C calls Lisp through `#pragma lisp` and `<lisp.h>`, `<clos.h>` adds classes, generic
  functions and methods compiled into CLOS, and C mode in the editor compiles the
  function at point. See `:doc c-manual` and `examples/17-c.lisp`.
* **The Prolog Tool Kit.** Edinburgh/ISO Prolog integrated with Lisp: unbounded integers, the usual built-ins, `findall`/`bagof`/`setof`,
  exceptions, definite clause grammars, a library of lists, association lists and lambdas, a tracer, the `:Prolog` top level, the `PROLOG`
  package to query Prolog from Lisp and `lisp/2` to call Lisp from Prolog, and a PROLOG mode in the editor with incremental compilation.
  See `:doc prolog-manual` and `examples/16-prolog.lisp`.
* **The ZIL Tool Kit.** Infocom's game language: a game's MDL runs as it is read, as in ZILF, and its routines are translated
  into Lisp over memory laid out as a Z-machine's. Games written for ZILF and its library (built in) play in the Listener with
  `:Play ZIL Game`, including SAVE, RESTORE and UNDO. There is also an MDL evaluator, the `ZIL` package and a ZIL mode in the
  editor. See `:doc zil-manual` and `examples/22-zil.lisp`.
* **The Game Boy Tool Kit.** Write Game Boy games in a small statically typed Lisp and turn them into cartridge ROMs for any emulator:
  fixed-point numbers, tiles and maps drawn in the source, sprites, pools, sound, inline SM83 assembly, macros and tables computed by
  Lisp while the game is built. `:Design Tiles` opens a window for drawing tiles of any size.
  Cartridges have 32 KB to 2 MB, can save the game, and can be in colour on a Game Boy Color. See `:doc gameboy-manual`, `examples/23-gameboy.lisp` and the game `examples/gameboy/bricks.lisp`.
  The guide [Writing Game Boy Games in NeoGenera](docs/gameboy-book/Writing-Game-Boy-Games.epub) starts with a tutorial and covers action, puzzle and RPG design. `examples/gameboy/twinbrook.lisp` is a whole action adventure in colour, after a novel, `examples/gameboy/fittingroom.lisp` a dressing game for the Game Boy Color, `examples/gameboy/lanterntide.lisp` a pick-your-path story for it, and `examples/gameboy/bellwarden.lisp` a game of tactics with a story in thirteen battles.
* **The Wolfram Language reader.** The symbolic mathematics in Wolfram notation (`Integrate[x^2, x]`, `Solve[...]`, `DSolve[...]`), with assignments, definitions with patterns, pure
  functions, `Table` and the list functions, and `Plot`, `ListPlot` and `Plot3D`; `:wl` in the Listener and `wolfram` cells in notebooks. See `:doc wolfram-manual`.
* **Statice.** The Symbolics object database: entity types and typed attributes, persistent storage (snapshot plus log, crash safe),
  atomic isolated transactions with deadlock detection and automatic restart, inverse and multiple indexes, the `for-each` query form
  with `:where`, `:order-by` and joins, set-valued attributes, schema examination and update, dump and load. See `:doc statice-manual`
  and `examples/19-statice.lisp`.
* **Joshua.** The Symbolics expert-system shell: predications such as `[has-condition John measles today]` in a database, forward and
  backward rules, questions that ask the user, unification from Lisp code, and a truth maintenance system (LTMS) that explains
  conclusions, retracts what depended on a retracted assumption and handles contradictions. Its Object Facility keeps object-attribute-value knowledge in typed objects with slots, parts and equalities. Joshua syntax (`[p ?x]`) is switched on with
  `:Set Lisp Context Joshua`. See `:doc joshua-manual` and `examples/18-joshua.lisp`.
* **The Bytecode Assembler.** Write a function as raw instructions for the bytecode machine with `defasm`: labels, a full instruction set,
  and a verifier that checks stack depth, slots, jumps, dynamic bindings and the types the unchecked instructions assume before the
  routine exists. `asm-listing` turns any compiled function back into assembly source that assembles to the same code, and ASM mode in
  the editor lays routines out like an assembler, assembles them from the buffer and points errors at the instruction. See
  `:doc bytecode-manual` and `examples/15-bytecode-assembly.lisp`.
* **Program Development Tutorial.** Learn to develop programs the Genera way: the game of Life grown from a few functions to a
  window with its own select key, packaged as a system with logical pathnames and patches, then a CpG-island finder on the
  bioinformatics tools. See `:doc program-development-tutorial` and `examples/tutorial/`.
* **Bioinformatics.** Sequences, FASTA/FASTQ/GenBank/GFF3/GTF/BED/VCF/SAM/BAM, pairwise alignment, suffix arrays, seeded search, motifs, phylogenetics, genomic
  intervals and a safe layer for BLAST, minimap2 and samtools, with clickable sequence, alignment and tree viewers.
* **Hardened.** Every parser is fuzzed under ASan/UBSan; memory and stack exhaustion are recoverable errors; heap images are checksummed and saved atomically;
  builds are reproducible. See [`docs/SECURITY.md`](docs/SECURITY.md).

## Quick start

```sh
make world             # build the kernel and the self-hosted system image (needs a C compiler and make)
bin/neogenera          # line-mode Listener with the interactive debugger
bin/neogenera --ui     # the window system: Listener, editor, Inspector, documentation viewer (needs a terminal)
make test              # C, Lisp and real-terminal (pty) tests
make examples          # run the example gallery
```

In the window system: type Lisp forms or `:commands` (Tab completes, `:help`), click results (left = default action, middle = copy to input, right = menu),
`:edit mapcar` opens the editor on a function's source, `:inspect expr`, `:who-calls fn`, `:doc topic`, `:search-doc words`, `:tutorial`, `:settings`.
Keys: F6 next window, F7 tile, F8 theme, F10 quit.

```
NeoGenera 1.1.0 [JIT on] -- type :help for help, :quit to leave.
CL-USER> (defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1)))))
FACT
CL-USER> (fact 20)
2432902008176640000
CL-USER> (translate "ATGGCCATTGTAATGGGCCGCTGAAAGGGTGCCCGATAG")
#<PROTEIN 13aa MAIVMGR*KGAR*>
CL-USER> (princ (t-test '(0.7 -1.6 -0.2 -1.2 -0.1 3.4 3.7 0.8 0.0 2.0) :y '(1.9 0.8 1.1 0.1 -0.1 4.4 5.5 1.6 4.6 3.4)))
Welch Two Sample t-test
statistic = -1.86081, df = 17.77647, p-value = 0.07939
```

More in [`examples/`](examples/) (seventeen annotated programs, including a Mandelbrot renderer and a boids flocking simulation; `make examples` runs them and writes a gallery).

## Install and packages

```sh
make install PREFIX=/usr/local      # binary, image, sources, HTML manuals, man page
make dist                           # build/dist/neogenera-1.1.0-<os>-<arch>.tar.gz + SHA256SUMS (a prebuilt world)
make deb                            # build/deb/neogenera_1.1.0_<arch>.deb
docker build -t neogenera . && docker run -it --rm neogenera --ui
```

[`packaging/homebrew/neogenera.rb`](packaging/homebrew/neogenera.rb) is a template formula, not something to install
directly: Homebrew only installs formulae from a tap. To publish one, copy it to a tap repository
(`homebrew-neogenera/Formula/neogenera.rb`), fill in `url` and `sha256` for a tagged release tarball, and install with
`brew install <user>/neogenera/neogenera`. On macOS without a tap, use `make install` (for example
`PREFIX=/opt/homebrew` or `PREFIX=$HOME/.local`).

The binary and the world image travel together (the image is a heap dump for that binary). `make repro-check` builds twice in different directories and requires
byte-identical images and binaries.

## Layout

| Path | Contents |
|---|---|
| `src/` | the C kernel (memory and GC, reader, printer, evaluator, VM, bignums, primitives, terminal, bioinformatics kernels) |
| `lisp/core/` | the Lisp library: macros, places, sequences, structures, hash tables, `format`, `loop`, CLOS, conditions, streams, debugger, Listener, test framework |
| `lisp/compiler/` | the compiler, `compile-file`, fasl loader, build helpers |
| `lisp/ui/`, `lisp/editor/`, `lisp/tools/` | window system, presentations, settings, editor, developer tools |
| `lisp/docs/` | the documentation system: viewer, search, export, tutorial, API docstrings |
| `lisp/math/`, `lisp/bio/` | numerics, linear algebra, statistics, models, data frames, plots, symbolic math; sequences, formats, alignment, phylogeny, viewers |
| `docs/manual/`, `docs/design/` | the manuals (compiled into the image) and the design documents |
| `tests/` | C unit tests, Lisp suites, conformance cases, fuzz and soak tests, a pty test with a VT emulator, data fixtures |
| `bench/`, `examples/`, `packaging/` | benchmarks, the example gallery, install and release tooling |

## Quality

| Command | What it checks |
|---|---|
| `make test` | 74 C checks, the Lisp suites (about 3,700 checks), real-terminal tests |
| `make fuzz` | the whole suite, including the fuzzers, under AddressSanitizer and UBSan |
| `make conformance` | about 600 cases written against the Common Lisp specification; writes `docs/CONFORMANCE.md` |
| `make soak` | a mixed workload that watches the live heap for leaks (`NG_SOAK_SECONDS=600` for a long run) |
| `make bench` | the performance workloads in `bench/bench.lisp` |
| `make repro-check` | reproducible builds |
| `make release-check` | tests plus reproducibility |

## How it builds itself

`make world` produces `stage0` (the C evaluator loads the system), `stage1` (the interpreted compiler compiles the system), then `stage2` (the *compiled*
compiler recompiles the system) and checks that stage 1 and stage 2 are byte-identical. Details in [`docs/design/bootstrap.md`](docs/design/bootstrap.md).
Design notes for every part are in [`docs/design/`](docs/design/); the project history is in [`ROADMAP.md`](ROADMAP.md) and [`CHANGELOG.md`](CHANGELOG.md).

## Contributing and license

See [`CONTRIBUTING.md`](CONTRIBUTING.md) and [`CODE_OF_CONDUCT.md`](CODE_OF_CONDUCT.md). Security issues: [`SECURITY.md`](SECURITY.md).
NeoGenera is released under the MIT license ([`LICENSE`](LICENSE)).
