# The Oberon Tool Kit

Status: implemented in `lisp/oberon/`. User documentation: `docs/manual/oberon-manual.md` (`:doc oberon-manual`).

An Oberon-07 compiler that, like the Pascal Tool Kit, produces Lisp: the system compiler turns that into bytecode, so
Oberon shares Lisp's data, debugger and editor. It follows Wirth's tutorial *Programming in Oberon* (PIO), whose
examples are commands that read their input from `Oberon.Par` and write to `Oberon.Log` through the module `Texts`; the
standard modules `Texts`, `Files`, `Oberon`, `Math` and `Fonts` are implemented here, and the tutorial's examples are
the conformance tests (`tests/lisp/oberon-tests.lisp`, `examples/oberon/`).

| File | Contents |
|---|---|
| `00-obn-lexer.lisp` | tokens: case-sensitive identifiers, upper-case reserved words, `0FFH`/`0DX` constants, nested comments |
| `10-obn-parser.lisp` | recursive descent to a list AST `(kind start end . args)`; syntax errors collected with recovery |
| `20-obn-runtime.lisp` | run-time functions: 32-bit wrap, single-precision rounding, sets, records, strings, type descriptors, errors |
| `30-obn-types.lisp` | types, scopes, the module registry, type declarations, compatibility and coercion |
| `32-obn-expressions.lisp` | expressions, designators (places), calls, standard procedures and functions |
| `35-obn-statements.lisp` | statements, declarations, procedures, modules, `oberon-translate` |
| `36-obn-compile.lisp` | compiling into the world, loading modules, `oberon-call`, the warnings database |
| `38-obn-library.lisp` | `Texts`, `Files`, `Oberon`, `Math`, `Fonts`: DEFINITIONs and their Lisp implementations |
| `40-obn-toolkit.lisp` | files, attributes, `oberon-compile-file`, system handler, package `OBERON`, Listener commands |
| `50-obn-editor.lisp` | Oberon mode |

File names carry `obn` because `make` names fasls by basename across directories.

## Representation

`INTEGER` is a Lisp integer kept in 32 bits by `%cr-s32` (the C toolkit's wrap function, compiled to the WRAP instruction), so
arithmetic wraps as on the RISC. `REAL` is a double rounded to a 24-bit significand after every operation (`%osingle`, a
the `ROUND32` instruction, a conversion to single and back; its Lisp fallback `%round32` is a Veltkamp split): rounding a double result of `+ - * / sqrt` to single gives exactly the single
result. `CHAR` is an integer 0..255, which makes `ORD`, `CHR` and string comparison free; `SET` is an integer of 32 bits.
Arrays are simple vectors; a record is a simple vector whose element 0 is its type descriptor (`otd`, with the base type), and
the fields of an extension follow its base's, so base-type accesses work on extended records. A pointer to a record or array
is the vector itself and `NIL` is `NIL` (pointer equality is `eq`; a dereference is `(or p (%onil))`). A character array holds
codes and ends with 0; string literals are Lisp strings, converted by `%ostr->vec` when passed to an open array.
Variables start at zero (`%omake` builds a zeroed record or array from a description `(:array n elem)`, `(:record td fields)`).

A `VAR` parameter of a scalar type is a reference, `(getter . setter)`; of a structured type it is the vector, so assigning a
whole array or record goes through `%ocopy`, which copies into the existing vector (guided by the description, so a
pointer field is copied as a pointer, not followed). Structured value parameters are read-only and passed by reference.

## Code generation

* A **module** M becomes: `defvar`s for its type descriptors (`M.T%td`) and variables (`M.x`), `defun`s for its procedures
  (`M.P`), and `(%oberon-install-module "M" (lambda () zero-the-variables body...))`. The module is **loaded** (its body run,
  after the bodies of its imports) on its first command, as in the Oberon System; recompiling unloads it.
* A **nested procedure** is a `labels` function of its enclosing procedure, so it sees the enclosing variables as closures
  (PIO's `Postfix` needs this). Procedure variables hold global procedures only, as in Oberon.
* A **DEFINITION** compiles to the declarations and no code: its procedures are the Lisp functions `Module.Procedure` in
  `OBERON-USER`. The standard modules are written that way (`def-oberon-proc`); a record field written `name-` is part of the
  representation but hidden from clients, which is how a `Texts.Text` holds its characters.
* Array subscripts with literal bounds are `(%index-check i 0 hi '%oidx-error 'name)`, which the compiler turns into the IXCHK
  instruction (the Pascal and Fortran toolkits' subscript check); open arrays use `(%oidx i (length a))`.
* A place (`%oc-place`) returns a reader form, a writer function, the type, whether it may be written, and temporaries. Only
  read-modify-write uses (`INC`, `INCL`, `PACK`, passing as a `VAR` argument) bind the containers and subscripts once
  (`*oc-once*`).
* Each statement sets `*oberon-line*` to `1000000 * module number + line`, so run-time errors name the module and line at
  the cost of one global store per statement.
* Constants are folded: the generated call of a pure run-time function on literals is applied at compile time.

## Differences from the Report that PIO needs

An `INTEGER` constant is accepted where a `REAL` is wanted (assignment and actual parameters, not in expressions),
`LONGINT` is `INTEGER`, `CAP` exists, a `CASE` may have `ELSE`, declarations may come in any order, and `DEFINITION` units
exist; see the manual's table. Everything else Oberon-07 forbids is an error (mixed `INTEGER`/`REAL`, `RETURN` anywhere but
at the end of a procedure, assignment to an imported variable, an unexported name).

## Unverified

`Texts.WriteReal`'s layout is reconstructed from the Oberon System source as remembered (width `n`: up to 8 digits,
`E`, sign, two digits, right-aligned; zero is `0`); `Texts.WriteHex` writes a space and eight digits. No Oberon System was
available to compare with. `Texts.Store` and `Load` use plain text, not the Oberon text file format.
