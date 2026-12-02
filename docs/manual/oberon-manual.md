# The Oberon Tool Kit

The Oberon Tool Kit lets you write, compile, run and debug **Oberon-07** programs inside NeoGenera. Oberon-07 is Niklaus
Wirth's revised Oberon (2007, revised 2014): a small language descended from Algol, Pascal and Modula-2, with modules, type
extension and procedure types, and no more than it needs. The Tool Kit follows Wirth's own tutorial, *Programming in
Oberon* (PIO, revised 5.10.2015): its examples run, and, as Wirth does, programs do all their input and output with the
module **Texts**, writing to the global text `Oberon.Log` and reading the parameters of the command that is running.

Like the Pascal Tool Kit, the compiler translates Oberon into Lisp, which the system compiler compiles like any other
Lisp. The Tool Kit has these parts:

* a compiler for Oberon-07 that checks types completely, with the few liberties listed under "The language";
* the standard modules **Texts**, **Oberon**, **Files**, **Math** and **Fonts**, as PIO defines them;
* **modules** compiled separately, loaded when first used, with exports, imports, and **DEFINITION**s for modules written in
  Lisp;
* **Oberon mode** in the editor: colouring, indentation, motion by procedure and module, syntax-error finding, templates,
  completion, and compiling the module at the cursor;
* `oberon-call` and the `:Oberon Call` command, which call a command as a click on it would in the Oberon System.

## Using the Tool Kit for the first time

Open the editor on a new file whose name ends in `.mod` (`:edit Pattern.mod`, or `C-x C-f` in the editor). The mode line
shows **(Oberon)**. Type PIO's first example, the greatest common divisor, as a command:

```oberon
MODULE Pattern;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE Gcd*;
    VAR x, y: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); x := S.i; Texts.WriteString(W, " x ="); Texts.WriteInt(W, x, 6);
    Texts.Scan(S); y := S.i; Texts.WriteString(W, " y ="); Texts.WriteInt(W, y, 6);
    WHILE x # y DO
      IF x > y THEN x := x-y ELSE y := y-x END
    END;
    Texts.WriteString(W, " gcd ="); Texts.WriteInt(W, x, 6); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Gcd;

BEGIN Texts.OpenWriter(W)
END Pattern.
```

With the cursor in the module press `C-c C-c`. The echo area says `Pattern compiled`, or reports the first error (`C-.`
then visits each one). Now call the command, in the Listener:

```
:Oberon Call Pattern.Gcd 12 18 ~
 x =    12 y =    18 gcd =     6
```

A **command** is an exported procedure (marked with `*`) without parameters. In the Oberon System you click on its name
wherever it is written; here you type it after `:Oberon Call` (or call `(oberon-call "Pattern.Gcd 12 18 ~")` from Lisp, or
press `C-c C-x` with the cursor in the procedure or on the name). The text after the command's name is its input: the
command reads it with a `Texts.Scanner` opened on `Oberon.Par.text` at `Oberon.Par.pos`, and the `~` is the usual end mark.
Output written to `Oberon.Log` appears in the Listener (and stays in the log: `:Show Oberon Log`).

## How a command runs

`Oberon.Call Module.Command parameters` does what the Oberon System does when a command is activated:

1. The module is **loaded** if it is not: the modules it imports are loaded first, then its body (the statements between
   `BEGIN` and `END`) runs, once. Compiling a module again, or `:Free Oberon Module Name`, unloads it, so that the next
   call runs the body again.
2. `Oberon.Par` is set: `Oberon.Par.text` is a text holding the whole command line, `Oberon.Par.pos` the position just after
   the command's name.
3. The procedure runs. A run-time error names the module and the source line and enters the debugger.

A command line can have several lines, as it can in the Oberon System. From Lisp, `(oberon-call "Postfix.Parse a+b" :text
"...")` gives the text that holds the line; at the Listener the line ends where you press `RET`, so give longer input in a
file or a selection (see "Input conventions").

## The language

The language is Oberon-07 as in the Revised Report and PIO: constants, types (`ARRAY`, `RECORD` with type extension,
`POINTER TO`, `PROCEDURE`), variables, procedures (nested, recursive, with value, `VAR` and open array parameters, and
function procedures with `RETURN` at the end), the statements `:=`, procedure call, `IF`, `CASE` (on integers, characters
and, with the labels naming types, on records and pointers), `WHILE` (with `ELSIF`), `REPEAT`, `FOR ... BY`, the types
`INTEGER`, `REAL`, `BOOLEAN`, `CHAR`, `SET` and `BYTE`, the operators `IN` and `IS`, type guards `p(T)`, and modules with
`IMPORT` (also `IMPORT T := Texts`) and export marks. Reserved words are upper case only (`end` is an identifier), and
identifiers are case-sensitive.

**Representation.** `INTEGER` is 32 bits and wraps on overflow, as on Wirth's RISC. `REAL` is a single: every operation
rounds to 24 bits (so `1.0 + 0.00000001 = 1.0`, and the two sums of PIO's harmonic example differ as the tutorial says).
`CHAR` is a code 0..255, a string is a character array ending in `0X`, `SET` has the members 0..31, and `BYTE` is
0..255. A pointer to a record or array is that record or array (so `NIL` is `NIL`); a record is a Lisp vector headed by its
type descriptor. Variables start at zero (the Oberon System zeroes module variables; for locals, Oberon leaves them
undefined), so programs run the same every time.

**Checks.** Every array index, every pointer followed, every type guard, `DIV` and `MOD` by a non-positive divisor, `CHR`
and `BYTE` out of range, a `CASE` that matches no label, `ASSERT`, and a `SET` member outside 0..31 are checked at run time.
At compile time the compiler checks types completely: assignment compatibility, no mixing of `INTEGER` and `REAL`
(`FLT` and `FLOOR` convert), `VAR` parameters need variables of the same type (a record's extension is allowed),
structured value parameters are read-only, records and pointers extend only their base, exported names are visible
only where exported and imported variables cannot be assigned, a function must end with `RETURN`, and so on. Errors
carry line and column; one compilation reports many.

**Liberties.** Wirth's tutorial does a few things the Report does not, and the Tool Kit accepts them:

| Accepted | Report |
|---|---|
| An `INTEGER` constant where a `REAL` is wanted in an assignment or an actual parameter (`sum := 0`, `integral(Math.sin, 0, 3.14159, 20)`). | `0.0` is required. |
| `LONGINT` is a synonym for `INTEGER` (PIO's `Oberon.GetSelection` uses it). | Removed in Oberon-07. |
| `CAP(ch)` (PIO's cross reference generator uses it). | Oberon-2. |
| `ELSE` in a `CASE`. Without it a `CASE` that matches nothing is a run-time error. | Oberon-2. |
| Declarations in any order (constants, types, variables and procedures mixed). | Constants, types, variables, then procedures. |
| Strings in `'single'` quotes as well as `"double"`; the arrow U+2191 for `^`. | Double quotes only. |
| `x-` marks an identifier exported read-only. | Oberon-2. |
| `DEFINITION M; ... END M.`, PIO's notation for an interface, declares a module implemented in Lisp. | Not part of the language. |

Not provided: `SYSTEM`, `LONGREAL`, the `Out` and `In` modules (PIO uses `Texts`), and the Oberon System's display,
viewers and menus (`Viewers`, `Display`, `MenuViewers`, `TextFrames`, `Oberon.Mouse`); `Oberon.GetSelection` gives a text
you select from Lisp (below).

## The standard modules

Each is a DEFINITION in PIO's notation, compiled when the system is built; `:Show Oberon Modules` lists them.

**Texts** is PIO's module. `Texts.Writer` collects output in a buffer, `Texts.Append(text, W.buf)` moves the buffer to the
end of a text (and empties it); `Texts.Append(Oberon.Log, W.buf)` is the standard output. `Texts.Reader` reads a text a
character at a time (`R.eot` is true after the last). `Texts.Scanner` reads items of different types, so that a command
can look at what it was given:

| `S.class` | `Texts.Int` | `Texts.Real` | `Texts.Name` | `Texts.String` | `Texts.Char` | `Texts.Inval` |
|---|---|---|---|---|---|---|
| item | integer, `S.i` (decimal `-12`, or hexadecimal `0FFH`) | real, `S.x` (`1.5`, `2.5E-3`, `1.0D3`) | name, `S.s` (letters, digits, `.` `/` `_`) | `"quoted"`, `S.s` | any other character, `S.c` | the end of the text |

Output is as Oberon's: `Texts.WriteInt(W, x, n)` right-aligns in `n` places; `WriteHex` writes a space and eight digits;
`WriteReal(W, x, n)` writes `d.dddddddE+nn` right-aligned in `n` places, with as many digits as fit (up to eight: 25.0 in
16 places is `   2.5000000E+01`; zero is `0`); `WriteRealFix(W, x, n, k)` writes `k` decimals. A text's lines end with
`0DX`: `Texts.WriteLn` writes it, and texts converted from or to Lisp strings (or files) change it for the newline.

**Oberon** has `Oberon.Log`, `Oberon.Par` (`vwr`, `frame`, `text`, `pos`), `Oberon.pos`, `Oberon.Time()`,
`Oberon.GetSelection(text, beg, end, time)` and `Oberon.This()`, the function PIO defines for choosing the input of a
command by its conventions:

## Input conventions

The text after a command's name can name its input, as in PIO 22.4: `Oberon.Call Module.Command Name.Text` (a file), `*`
(the marked text), `@` (the selection, from its start) or `^` (the selection holds a file name). `Oberon.This()` returns the
text and sets `Oberon.pos`. From Lisp:

```lisp
(oberon-set-marked-text "text for *")        ; a string or a Texts.Text
(oberon-set-selection "skip THIS" 5)         ; the text, from 5 to the end (or give an end)
(oberon-clear-selection)
```

A file is looked for in the directory `*oberon-directory*` (by default the working directory; `Texts.Open` of a name that
does not exist gives an empty text, as in Oberon).

**Files** has files and riders: `Files.Old`, `New`, `Register`, `Close`, `Set`, `Pos`, `Length`, the `Read` and `Write`
procedures for characters, bytes, integers (four bytes, least significant first), reals (an IEEE single) and strings (ending
in 0X), and `Delete` and `Rename` with the result in `res`. Registered files are kept in memory and written to the
directory; `Files.Old` reads one from there. **Math** has `sqrt`, `exp`, `ln`, `sin`, `cos`, `arctan`, `arcsin`, `arccos`,
`arctan2`, `pi` and `e`. **Fonts** has only the placeholder `Fonts.Font`, so the procedures that name one (`Texts.SetFont`) run.

## The examples of Programming in Oberon

The examples of the tutorial are in `examples/oberon/` and run as printed, with the corrections listed below; the test
suite (`tests/lisp/oberon-tests.lisp`) runs every one and compares the output with what PIO prints.

| File | PIO | What it is |
|---|---|---|
| `Pattern.Mod` | 2, 6, 7, 9 | `Gcd`, `gcdlcm`, `Power`, `Log2`, `Oscillation`, `Harmonic`, `PowersOf2`, `Fractions`, `Primes` |
| `Arrays.Mod` | 9 | the array examples: sums, sorting, searches, matrices, table search (`Demo`) |
| `Procedures.Mod` | 10-18 | parameters, functions, recursion, records, lists, trees, procedure types (`Demo`) |
| `Permute.Mod`, `Postfix.Mod`, `Queens.Mod` | 14 | permutations (`Go ABC ~`), infix to postfix (`Parse a+b ~`), eight queens (`Find`) |
| `Buffer.Mod`, `BufferStack.Mod`, `BufferTest.Mod` | 20 | one definition, two implementations: a fifo and a stack |
| `TableHandler.Mod`, `XREF.Mod` | 21 | the cross reference generator (`XREF.Scan` on the selection) |
| `ProgramPattern.Mod` | 22 | a command that takes its input by PIO's conventions |
| `FileDemo.Mod` | 22 | files and riders, texts and scanners |
| `Figures.Mod`, `Rectangles.Mod`, `Circles.Mod`, `Blinkers.Mod`, `FiguresDemo.Mod` | 23 | objects: type extension, handlers and messages, broadcast |

`examples/20-oberon.lisp` compiles and runs them from Lisp. PIO's text has misprints; each is corrected in the example
and the correction noted in its header:

* 2: `Texts,OpenWriter(W)` has a comma for the dot; 6: the tutorial has two procedures `Power` (the second is `PowerFast`).
* 9: the third binary search ends with `(j < N) & (a[j] = x)`, which never finds `x`: the element is `a[j-1]`. The table of
  `PowersOf2` lists a line for 2^32 that the program (`exp` up to `N-1`) does not write.
* 14: `RETURN n := n * np(n-1)` is not Oberon-07; the closing mark of `Postfix.Parse` is written with typographic quotes.
* 18: `(b-a)/n`, `i*dx` and `sum := 0` mix `INTEGER` and `REAL`, which PIO itself forbids (7.2): the example uses `FLT`. PIO
  quotes 2.0020 for the sine integral; the midpoint sum is 2.00206.
* 21: `XREF` declares `T: Texts` (it is a `Texts.Text`); its number loop `UNTIL ~("0" <= ch) & (ch <= "9")` is mis-parenthesised
  and swallows the rest of the text; `TableHandler` declares `Word* = POINTER TO WirdDesc` (it is `WordDesc`).
* 22: `ProgramPattern` writes `Oberon.This.text` for the function call `Oberon.This()`.
* 23: the handler of `MoveMsg` reads `msg(MoveMsg).x`; the fields are `dx` and `dy`.

## Modules written in Lisp

A `DEFINITION` declares a module whose procedures are Lisp functions. `Texts` and the other standard modules are made this
way, and so can yours be:

```lisp
(oberon-compile-string
  "DEFINITION Calc;
     CONST answer = 42;
     PROCEDURE Twice(x: INTEGER): INTEGER;
     PROCEDURE Bump(VAR x: INTEGER);
   END Calc.")
(def-oberon-proc "Calc.Twice" (x) (* 2 x))
(def-oberon-proc "Calc.Bump" (ref) (%oset ref (+ 1 (%oget ref))))   ; a VAR parameter of scalar type is a reference
```

Oberon modules that `IMPORT Calc` are checked against the definition and call those functions. Arguments are Lisp
values (a character array is a vector of codes: `(%ovec->string v)` converts it); a `VAR` parameter of a structured type
is the vector itself, of a scalar type a reference read with `%oget` and set with `%oset`. A record field written `name-`
in a DEFINITION is part of the representation but hidden from clients.

Compiled Oberon is callable from Lisp: the procedure `P` of module `M` is the function named `"M.P"` in the package
`OBERON-USER`, and a module variable `M.x` is the variable of that name:

```lisp
(funcall (symbol-function (intern "Procedures.power" "OBERON-USER")) 2.5d0 3)    ; => 15.625d0
```

## Compiling

`oberon-compile-string`, `oberon-load-file` (or `:Compile Oberon File`) and the editor's `C-c C-c` and `C-c C-b` compile
into the running world: they return the names of the modules defined, or the errors (and then define nothing). A source
text can hold several modules; a module that imports another needs it compiled first (earlier in the same text will do).
`oberon-compile-file` (editor: `M-x compile file`) writes a compiled-code `.nfasl` file whose loading defines the modules,
and Oberon files can be components of a system for `load-system` and `compile-system`, like any others.

The first line of a file may be an **attribute list**, `(* -*- Mode: OBERON; Package: OBERON-USER -*- *)`, naming the package
the compiled code is interned in (`M-x update attribute list` writes it, `M-x set package` changes it).

| Function | Use |
|---|---|
| `(oberon-call "M.Cmd params ~")` | call a command (`:text` gives a different text for `Oberon.Par.text`) |
| `(oberon-compile-string text)`, `(oberon-load-file path)`, `(oberon-compile-file path)` | compile |
| `(oberon-load name)`, `(oberon-free name)`, `(oberon-remove-module name)` | load, unload, forget a module |
| `(oberon-modules)`, `(oberon-commands &optional module)` | the compiled modules, their commands |
| `(oberon-compiler-warnings)` | the errors of the last compilation of each file |
| `(oberon-log-string)`, `(oberon-clear-log)` | the log |
| `(oberon-make-text string)`, `(oberon-text-string text)` | a `Texts.Text` from a string and back |

The package `OBERON` exports the same under shorter names (`oberon:call`, `oberon:compile-string`, ...). The commands:
`:Oberon Call`, `:Compile Oberon File`, `:Compile Oberon`, `:Show Oberon Modules`, `:Show Oberon Log`,
`:Clear Oberon Log`, `:Free Oberon Module`, `:Show Oberon Warnings`.

## Oberon mode in the editor

Files ending in `.mod`, `.Mod` or `.ob` are edited in Oberon mode; `M-x oberon mode` selects it for any buffer.

| Key | Command |
|---|---|
| `C-c C-c` | Compile the module at the cursor, or the modules in the region |
| `C-c C-b` | Compile the buffer (`M-x compile buffer`); `M-x compile file` writes the compiled-code file |
| `C-c C-x` | Call the command at the cursor: `Module.Command` written there, or the exported procedure the cursor is in |
| `C-c C-e` | Compile the buffer, then call that command |
| `C-c C-w`, `C-.` | The compiler warnings, one at a time |
| `C-M-a` `C-M-e` `C-M-h` | Beginning and end of the procedure or module; mark it |
| `C-c C-n` `C-c C-p` | The next and previous syntax error (with an argument, the last and first) |
| `TAB` | Indent the line (or the region) |
| `C-j` | End the line, indent the next, and report a syntax error in the line just ended |
| `C-c C-t` | Expand the word before the cursor into its template: `IF`, `ELSIF`, `WHILE`, `REPEAT`, `FOR`, `CASE`, `RECORD`, `PROCEDURE`, `MODULE`, `ARRAY`, `POINTER`, `CONST`, `TYPE`, `VAR` |
| `M-TAB` | Complete a reserved word or predeclared identifier |

The mode colours reserved words, nested comments, strings, the predeclared identifiers and standard modules, constants,
and the names of the modules and procedures being declared. Indentation is `*oberon-indent*` (2) columns per level: the
bodies of `THEN`, `DO`, `OF`, `ELSE`, `REPEAT`, `BEGIN` and `RECORD`; the declarations of a procedure or module; a
`CASE` arm's statements after its `:`. `END`, `UNTIL`, `ELSE`, `ELSIF` and `|` line up with the construct they belong to.
Unlike Pascal mode there are no template items and no motion by statement or expression.

## Errors and debugging

A compile error names the line and column. A run-time error is an `oberon-runtime-error` that names the module and the line
(`Index 4 is out of range 0..3 of a`, then `(in Oberon module Tst, line 12)`) and enters the debugger in the Listener; a Lisp error
inside a command is wrapped the same way. `Oberon.Par`, the log and the module variables are ordinary Lisp variables
(`Oberon.Log` is `OBERON-USER::|Oberon.Log|`), so the Inspector shows them.

## Differences from the Oberon System and from PIO

* There is no display: no viewers, menus, mouse, fonts or `System.*` commands. Commands are called by name, and their output
  is the Listener.
* The format of `Texts.WriteReal` is reconstructed from the Oberon System's source as remembered, not checked against a
  running Oberon: digits, point, `E`, sign and two exponent digits, right-aligned.
* `Texts.Store` and `Texts.Load` use plain text, not Oberon's text file format; a file is read as bytes, and a text file
  written by the editor is read by `Texts.Open` with newlines for `0DX`.
* `Files.Register` writes the file to the host's disk at once; `Files.Close` writes a registered file again.
* `Fonts`, `Display` and the like are not modelled.
