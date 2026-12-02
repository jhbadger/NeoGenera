# The Forth Tool Kit

Status: implemented in `lisp/forth/`. User documentation: `docs/manual/forth-manual.md` (`:doc forth-manual`).

A Forth system after ANS X3.215-1994, written in Lisp. Unlike the Pascal, Oberon, FORTRAN and C Tool Kits it does not
translate a language into Lisp source: Forth is its own interpreter, with its own stacks and dictionary, because the language
is defined by that machine (`CREATE ... DOES>`, `STATE`, `>IN`, `POSTPONE`, `EVALUATE` and the search order only make sense
there). The Tool Kit is a threaded-code virtual machine whose primitives are Lisp functions, with a bridge in both directions.

| File | Contents |
|---|---|
| `00-fth-core.lisp` | the world (`fth`), words, wordlists, THROW codes and `forth-error`, cell arithmetic, stacks, data space, number conversion, IEEE conversion by exact rationals, `REPRESENT`, the `fdef` macro that defines primitives |
| `10-fth-inner.lisp` | the inner interpreter `%fth-run`, compiling, input sources, parsing, the text interpreter |
| `20-fth-words.lisp` | Core and Core Extension words |
| `25-fth-world.lisp` | making worlds, installing the primitives, `forth-eval` and the Lisp interface |
| `30-fth-optional.lisp` | Double, Exception, Facility, String, Search-Order, Tools, Memory, Locals, Floating-Point, `LISP-EVAL` |
| `35-fth-files.lisp` | File-Access and Block |
| `40-fth-toolkit.lisp` | files, `forth-repl`, package `FORTH`, Listener commands, the system file handler |
| `50-fth-editor.lisp` | Forth mode |

## The machine

A world holds a byte vector for data space (system variables at fixed addresses below 256, the pictured-number buffer, PAD, the
WORD buffer, two `S"` buffers, the terminal buffer, 32 line buffers for nested files, four block buffers, then the dictionary's
data space; the ALLOCATE heap is the upper half), three stacks (simple-vectors with an index), and a table of words in which
**an execution token is the index**, so a token can be stored in memory and executed. `STATE`, `BASE`, `>IN`, `BLK`, `SCR`,
`SPAN` and `#TIB` are cells in data space, as programs expect.

Cells are 32-bit signed integers kept in range by `%cr-s32` (a compiler intrinsic); doubles are two cells. A flag is 0 or -1.

**Primitives** are defined with `fdef`: the macro pops the named inputs (deepest first) after one underflow check and runs the
body, which pushes its results with `%fpush`. (Evaluation order matters: `%fpush` evaluates its value before reading the stack
pointer, because the value form usually pops.) A primitive's options are `:imm`, `:co` (compile only: interpreting it throws -14),
`:hid` (not findable, reached with `%fth-sysword`) and `(:op n)`. Each new world instantiates the registered primitives, so
worlds do not share words.

**Colon definitions** are compiled into vectors (see the header of `10-fth-inner.lisp`): a word is a call, a fixnum is an
operation code with its operands following. Control structures compile branches whose operands are indices; `IF`, `BEGIN` and the
rest leave those indices on the data stack as the standard's control-flow stack. `DO` loops compile `(DO)` and `(LOOP)` and a list
of `LEAVE` placeholders resolved at the loop's end. Loop parameters on the return stack are `(limit, index - limit + 2^31)`, so
the end of the loop is signed overflow of the index, which is exactly the standard's crossing rule. The hot primitives carry
an operation code so they are compiled inline. `%fth-run` is recursive Lisp (a colon word's call is a call of `%fth-run`),
so the return stack holds only the programmer's data and loop parameters.

`CREATE ... DOES>`: the word's function pushes its body address and runs its does-code. `DOES>` compiled in a definition emits an
operation that stores the code that follows into the most recently created word and returns; the code after `DOES>` is compiled
into a fresh buffer, and at `;` the buffers are nested into each other (a second `DOES>` stores into the word being run, which
the does-code is passed as `self`). Locals are a frame vector created by an operation at the definition's start; `TO` compiles a
store.

## The text interpreter and input

The parse area is always bytes in data space: for the terminal and for each nesting level of a file the line is copied into a
buffer (`%fth-set-line`), for `EVALUATE` the string itself is the area. `>IN` is the cell in memory, so programs that read and
write it work. An input source specification (address, length, `SOURCE-ID`, name, line, `>IN`, `BLK`, depth, the line supplier)
is saved by `%fth-with-source` and restored by `CATCH` and when a source ends (also by error). The line supplier is a closure
(file lines or the lines of the text given to `forth-eval`); `REFILL` calls it, so multi-line comments and `[IF]` work in files.

Errors are the Lisp condition `forth-error` carrying a THROW code; `CATCH` is `handler-case` plus the restoration of depths and
input. Lisp errors in primitives are mapped to THROW codes by `%fth-lisp-error-code`. Lisp's own control stack limit appears as
-5. `BYE` is `(throw :forth-bye nil)`, caught by the loop and by `forth-eval`.

## Floating point and conversions

Floats are Lisp double-floats on a separate stack. Memory formats are converted by exact rational arithmetic
(`%fth-ieee-encode`, `%fth-ieee-decode`): no host float-to-bits primitive is needed, single and double share the code, rounding is
to nearest even, and overflow throws -43. `REPRESENT` and the `F.` family compute decimal digits exactly from the rational
value, so `F.` of 0.1 shows 0.1 and `SF@` of the single 0.1 shows 0.100000001490116.

## Deviations worth knowing

See the manual's last section for the list a user needs. For maintainers: `FORTH-WORDLIST` and the root wordlist hold the same word
objects (a word may be in two wordlists; `fword-wl` is the one it was defined in, used by `FORGET` and `MARKER`); `MARKER` removes
by serial number and restores the order and wordlist list; the xt table keeps slots of removed words, so an old token still
executes (the standard calls that ambiguous).

## Tests

`tests/lisp/forth-tests.lisp` has a test for each word set, for the interface, the loop and Forth mode, and `forth-every-ans-word-exists`,
which checks the word list extracted from the standard; `tests/forth/core-tests.fth` is the Forth-level suite; `fuzz-forth` in
`fuzz-tests.lisp` feeds mutated and random text to the text interpreter (its alphabet has no loop words), the number parsers,
the colouring function and the IEEE conversions. New words need an entry in the manual only if they are extensions.
