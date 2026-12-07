# The ZIL Tool Kit

Status: implemented in `lisp/zil/`. User documentation: `docs/manual/zil-manual.md` (`:doc zil-manual`).

ZIL is Infocom's game language, a dialect of MDL. A game's source is two languages: MDL evaluated while the source is
read (macros, compile-time tables, code generation, the library's own machinery), and `ROUTINE`s, which Infocom
compiled to Z-machine bytecode. The Tool Kit follows ZILF for the first and departs from it for the second. It runs
the MDL as ZILF does and lays out memory exactly as ZILF would. It then translates each routine into Lisp, as the
Pascal, Oberon and C Tool Kits translate their languages, instead of generating Z-code. A routine's body becomes Lisp
code over a byte vector that has the Z-machine's layout. Any program that inspects memory (the library's parser
reads the dictionary, the syntax tables and `LEXV` buffers byte by byte) sees what it expects, while the control flow
and arithmetic are native.

| File | Contents |
|---|---|
| `00-zil-objects.lisp` | atoms, oblists, types (`ztype`, `zobj`), FALSE, SUBRs, environments, compile-time tables (`ztable`), the printer |
| `10-zil-reader.lisp` | the MDL reader: forms, lists, vectors, strings, characters, `;` comments, `%` and `%%`, `#TYPE`, segments, ADECLs, prefix macros |
| `20-zil-eval.lisp` | the evaluator: deep-bound locals, activations, FUNCTION calls with the MDL parameter syntax, macros, `APPLY` |
| `22-zil-subrs.lisp` | the MDL SUBRs and FSUBRs, `DEFSTRUCT` (vector and table structures), `OFFSET` |
| `30-zil-model.lisp` | the game model and the ZIL definitions (`ROUTINE`, `OBJECT`, `SYNTAX`, vocabulary, tables, flags, versions, files) |
| `35-zil-runtime.lisp` | the `zmachine`: memory, objects, properties, text, input, output, windows, random numbers, save/restore by replay |
| `40-zil-compile.lisp` | the translator from routines to Lisp |
| `45-zil-image.lisp` | the linker: numbering, layout, resolving placeholders, compiling |
| `50-zil-toolkit.lisp` | the built-in zillib, `zil-reset`, compiling and playing, saved games, package `ZIL`, Listener commands |
| `55-zil-editor.lisp` | ZIL mode |

## MDL

Atoms are structs with a global value, a local value (used only when no binding is in effect), a property list and a
plist for the Tool Kit's own notes (an atom's routine number, object, flag and so on). There is one flat namespace,
keyed by name. Trailers such as `FOO!-BAR` name separate atoms, and `MOBLIST`/`LOOKUP`/`INSERT` give named oblists for
the library's message tables. FALSE (`<>`) is a distinct object, not the empty list. That matters to the library,
which tests `<==? () <>>`.

Locals are deep-bound: `*zenv*` is an alist. `ENVIRONMENT` objects capture it, so `<EVAL form env>` works; zillib's
quasiquote needs this. An activation is a catch tag, and `AGAIN` re-enters its body through a second tag. Segments
(`!.X`) and `SPLICE` values are spliced when a form's elements are evaluated. A FORM `<LVAL X>` or `<GVAL X>` reports
the type `LVAL` or `GVAL`, as in ZILF, because zillib's library messages substitute `.X` by checking that type.

## Translation

`zil-translate-routine` turns a ROUTINE into
`(lambda (&optional params... &rest %extra) (let ((*zm-routine* name)) (block %routine (let* aux (tagbody ...)))))`.
Locals are Lisp variables. Values are 16-bit and kept signed by `%zs` where arithmetic can overflow. Predicates
translate through `zc-pred` straight to Lisp booleans, so `<COND (<FSET? ,X ,Y> ...)>` doesn't box a 1 or 0.
`PROG`/`REPEAT`/`BIND` become `block` plus `tagbody` (`AGAIN` is a `go`). `DO`, `MAP-CONTENTS` and `MAP-DIRECTIONS`
become loops whose `END` clause runs when they finish. `RETURN`, `RTRUE` and `RFALSE` become `return-from`. A macro
call is expanded at translation time, and a `SPLICE` it returns is spliced into the enclosing form. That is how
`LIBRARY-MESSAGE` expands inside `TELL`.

Translation happens before memory is laid out, so a value that depends on the layout (an object's number, a table's
address, a flag or property number, a word's dictionary address, `V?` and `ACT?` constants) is written as
`(%zref x)`. The linker replaces the placeholder with the number. Calls to routines become `(%zcall k args...)`, a
`funcall` of the k-th element of the running game's routine vector. A routine value is the handle `#x2000+k` and a
string is `#x4000+k`. These are the "addresses" that `APPLY`, `PRINT` and properties hold. A Z-machine never tells a routine
or string address from any other number, so the handles need not differ from memory addresses. Only `APPLY` and
`PRINT` interpret them.

Translating `,X` where `X` is a local and no global exists uses the local. That is ZILF's behaviour, and zillib's
status line depends on it. `<VALUE expr>` and `<SET expr value>` with a computed variable number (used for `CEXIT`s)
dispatch at run time over the stack, the routine's own locals and the globals.

## Layout

The linker follows ZILF's numbering exactly, because games and the library compare numbers:

* **Objects** are numbered in reverse order of first mention (a definition, or an `IN`, `LOC` or `GLOBAL` naming
  one). The tree is built as ZILF's port inserts children.
* **Properties** count down from 31 (version 3) or 63: `PROPDEF`s first, then directions, then other properties in the
  order objects use them, then properties used only in code (`P?X` and `GETP`). **Flags** count down from 31 or 47,
  including `FIND` flags from syntax lines and flags used only in code; `BIT-SYNONYM`s share numbers.
* **Words** get values counting down from 255 for each part of speech. A dictionary entry has room for two values. The
  entry's low flag bits name the part whose value is in the first byte (verb 1, adjective 2, direction 3; 0 means the
  preposition or buzz word). The second byte holds the next part in the order preposition, direction, verb,
  adjective, which is what zillib's `CHKWORD?` reads.
* **Syntax lines** are 8-byte records reached through `VERBS` (indexed by 255 minus the verb's value), stored in
  reverse order of definition; `ACTIONS`, `PREACTIONS` and `PREPOSITIONS` follow ZILF's formats.
* **Direction exits** have ZILF's sizes: 1 to 5 bytes in version 3, one more each from version 4, and a different
  `CEXIT` field order.

Memory is laid out twice by the same code. The first pass, with `*zl-writing*` false, only advances the position and
records addresses. The second pass writes the bytes. Compile-time tables are `ztable`s whose elements are values
still to be resolved (objects, routines, other tables), each with a size. `ZPUT` of a word into a byte table, which
zillib's `PARSER-RESULT` structure does, turns two byte slots into a word slot and a `:skip`.

## Running

A `zmachine` holds the initial memory and globals and the compiled routines. `zm-run` binds `*zmem*`, `*zglobals*` and
`*zroutines*` to fresh copies and calls `GO`. Text is encoded as Z-characters in memory (object names, dictionary
keys) and decoded when printed. Strings in routines stay Lisp strings.

**SAVE, RESTORE, RESTART and UNDO are replays.** The machine has its own seeded random number generator, and every line
or key read is logged. `SAVE` writes the log, the seed and its own ordinal (the n-th SAVE of the run). `RESTORE`
throws to `zm-run`, which runs the game again from the start, quiet and fed from the log, until the n-th `SAVE`. That
SAVE returns 2 (version 4 and later) or 1, and the game continues live. `ISAVE`/`IRESTORE` do the same in memory. The
cost is replaying the moves so far, which is milliseconds for a game of hundreds of moves. In exchange, saved games
are tiny and need no serialisation of Lisp closures or memory. The one requirement is that a game be deterministic
given its input and seed, which a Z-machine game is.

## Infocom's own games

Infocom's games (The Lurking Horror, for one) bring their own parser and macros instead of zillib, and lean on ZILCH,
Infocom's compiler, as ZILF does for them. `ZILCH` is assigned, so their `<COND (<GASSIGNED? ZILCH> ...)>` picks the
compiler's macros. `==?` is true of two `,X` (or `.X`) of the same atom, which their `MULTIFROB` (behind `VERB?`)
relies on. In `TELL-TOKENS`, `,PRSO` is a token, and a token whose output calls a routine the game never defines is
passed over for the next that matches. In `TELL`, `'X` prints the object's name. A FORM among an object's property
values is evaluated before memory is laid out, so a table it makes (`(THINGS <PSEUDO ...>)`) is laid out too. The
exit constants (`UEXIT`, `NEXIT`, `CEXITFLAG`, `DEXITOBJ` and so on) and `SERIAL` have ZILCH's values unless the game
defines them. The linker's errors name the routine, object, global or table being laid out.

## Not done

* Z-code output: use ZILF.
* Version 6 graphics, sound, mouse and menus are no-ops; fonts and colours are ignored.
* Abbreviation tables are not made (strings are not compressed; nothing reads them).
* `ZREST` of a compile-time table copies it instead of sharing it, so writing through the copy at compile time does
  not change the original. No known library code does that.
