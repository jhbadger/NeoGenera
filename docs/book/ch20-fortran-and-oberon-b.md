
## Part two: the Oberon Tool Kit

### Oberon in one page

Oberon-07 is Niklaus Wirth's revised Oberon (2007, revised 2014): a small language descended from Algol, Pascal and Modula-2, with modules, type extension and procedure types, and no more than it needs. The Tool Kit follows Wirth's own tutorial, *Programming in Oberon* (PIO, revised 5.10.2015). Its examples run, and, as in Wirth's tutorial, programs do all their input and output through the module **Texts**, writing to the global text `Oberon.Log` and reading the parameters of the command that is running.

The Tool Kit has these parts:

* a compiler for Oberon-07 that checks types completely (with a few liberties, below);
* the standard modules **Texts**, **Oberon**, **Files**, **Math** and **Fonts**, as PIO defines them;
* **modules** compiled separately and loaded when first used, with exports, imports, and `DEFINITION`s for modules written in Lisp;
* **Oberon mode** in the editor;
* `oberon-call` and the `:Oberon Call` command, which call a command as a click on it would in the Oberon System.

There is no display. The Oberon System's viewers, menus and mouse are not modelled, so what a command writes to `Oberon.Log` appears in the Listener. That makes the Oberon Tool Kit a text-mode Oberon, good for learning the language and for writing algorithmic modules.

### Commands and modules

In the Oberon System you do not "run a program"; you click on a *command*, which is an exported procedure without parameters, written anywhere as `Module.Command`. The text after the command's name is its input. Here that click is `:Oberon Call` in the Listener, or `(oberon-call "...")` from Lisp.

PIO's first example, the greatest common divisor, is the model for every command:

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

Compile it with `C-c C-c` in the editor (the echo area says `Pattern compiled`), then in the Listener:

```text
:Oberon Call Pattern.Gcd 12 18 ~
 x =    12 y =    18 gcd =     6
```

Read the module with the Oberon System's conventions in mind:

* The `*` after `Gcd` **exports** the procedure; unexported names are private to the module. Reserved words are upper case only, so `end` is an ordinary identifier, and identifiers are case-sensitive.
* The module body, the statements between the last `BEGIN` and `END Pattern.`, runs **once, when the module is loaded**. Here it opens the writer `W`.
* `Texts.Writer` collects output in a buffer. `Texts.Append(Oberon.Log, W.buf)` moves the buffer to the end of the log (and empties it), and that is "standard output".
* The command reads its input with a `Texts.Scanner` opened on `Oberon.Par.text` at `Oberon.Par.pos`, which is the text just after the command's name. `Texts.Scan(S)` reads the next item and `S.i` is an integer item. The `~` is the customary end mark.

What `Oberon.Call` does, step by step: the module is loaded if it is not already (its imports first, then its body, once); `Oberon.Par` is set to the whole command line and the position after the name; then the procedure runs. A run-time error names the module and the source line and enters the debugger. Compiling a module again, or `:Free Oberon Module Name`, unloads it so that the next call runs its body again.

### A statistics command

The following module reads any number of integers or reals from the command line, sorts them with a procedure taking an open array, and writes the count, mean, standard deviation and median:

```oberon
(* -*- Mode: OBERON; Package: OBERON-USER -*- *)
MODULE Stats;
  IMPORT Texts, Oberon, Math;
  CONST Max = 100;
  VAR W: Texts.Writer;

  PROCEDURE Sort(VAR a: ARRAY OF REAL; n: INTEGER);
    VAR i, j: INTEGER; t: REAL;
  BEGIN
    FOR i := 1 TO n-1 DO
      t := a[i]; j := i-1;
      WHILE (j >= 0) & (a[j] > t) DO a[j+1] := a[j]; DEC(j) END;
      a[j+1] := t
    END
  END Sort;

  (* Stats.Describe x1 x2 ... ~   prints n, mean, standard deviation, median *)
  PROCEDURE Describe*;
    VAR S: Texts.Scanner; a: ARRAY Max OF REAL;
        n, i: INTEGER; sum, ss, mean, med: REAL;
  BEGIN
    Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S);
    n := 0;
    WHILE (S.class = Texts.Real) OR (S.class = Texts.Int) DO
      IF S.class = Texts.Int THEN a[n] := FLT(S.i) ELSE a[n] := S.x END;
      INC(n); Texts.Scan(S)
    END;
    IF n < 2 THEN
      Texts.WriteString(W, "need at least two numbers")
    ELSE
      sum := 0.0; FOR i := 0 TO n-1 DO sum := sum + a[i] END;
      mean := sum / FLT(n);
      ss := 0.0; FOR i := 0 TO n-1 DO ss := ss + (a[i]-mean)*(a[i]-mean) END;
      Sort(a, n);
      IF ODD(n) THEN med := a[n DIV 2] ELSE med := (a[n DIV 2 - 1] + a[n DIV 2]) / 2.0 END;
      Texts.WriteString(W, "n ="); Texts.WriteInt(W, n, 3);
      Texts.WriteString(W, "  mean ="); Texts.WriteRealFix(W, mean, 9, 3);
      Texts.WriteString(W, "  sd ="); Texts.WriteRealFix(W, Math.sqrt(ss / FLT(n-1)), 8, 3);
      Texts.WriteString(W, "  median ="); Texts.WriteRealFix(W, med, 8, 3)
    END;
    Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Describe;

BEGIN Texts.OpenWriter(W)
END Stats.
```

```lisp
(oberon-load-file "/tmp/ngwork/ch20/Stats.Mod")
(oberon-call "Stats.Describe 2.5 3.1 4.7 1.9 5.3 3.3 4.1 ~")
(oberon-call "Stats.Describe 10 20 ~")
(oberon-call "Stats.Describe 7 ~")
```

```text
n =  7  mean =    3.557  sd =   1.209  median =   3.300
n =  2  mean =   15.000  sd =   7.071  median =  15.000
need at least two numbers
```

Some points of Oberon-07 style. The scanner classifies each item (`S.class` is `Texts.Int`, `Texts.Real`, `Texts.Name`, `Texts.String`, `Texts.Char` or `Texts.Inval` at the end of the text), so one command can accept either form of number. There is no implicit mixing of `INTEGER` and `REAL`: `FLT(i)` converts to real and `FLOOR(x)` back. `Sort` takes `VAR a: ARRAY OF REAL`, an *open array*, so one procedure works for any array length, and `ARRAY Max OF REAL` indexes from 0 to `Max-1`. `&` is "and", `OR` is "or", `#` is "not equal", `DIV` is integer division, and `INC` and `DEC` change a variable in place.

The scanner recognises these classes, which determine what you can pass to a command:

| `S.class` | Item |
|---|---|
| `Texts.Int` | integer, in `S.i` (decimal `-12`, or hexadecimal `0FFH`) |
| `Texts.Real` | real, in `S.x` (`1.5`, `2.5E-3`, `1.0D3`) |
| `Texts.Name` | a name, in `S.s` (letters, digits, `.`, `/`, `_`) |
| `Texts.String` | a `"quoted"` string, in `S.s` |
| `Texts.Char` | any other character, in `S.c` |
| `Texts.Inval` | the end of the text |

Output procedures follow Oberon: `WriteInt(W, x, n)` right-aligns in `n` places; `WriteHex` writes a space and eight digits; `WriteReal(W, x, n)` writes `d.dddddddE+nn` right-aligned in `n` places; and `WriteRealFix(W, x, n, k)` writes `k` decimals. Real printing, in particular, is documented as reconstructed from memory of the Oberon source, not checked against a running Oberon.

### The language and its checks

The language is Oberon-07 as in the Revised Report and PIO: constants, types (`ARRAY`, `RECORD` with type extension, `POINTER TO`, `PROCEDURE`), variables, nested and recursive procedures (with value, `VAR` and open array parameters), the statements `:=`, `IF`, `CASE`, `WHILE` (with `ELSIF`), `REPEAT`, `FOR ... BY`, and the types `INTEGER`, `REAL`, `BOOLEAN`, `CHAR`, `SET` and `BYTE`, the operators `IN` and `IS`, type guards `p(T)`, and modules with `IMPORT` (also `IMPORT T := Texts`).

**Representation matters, and it differs from Pascal's.** `INTEGER` is 32 bits and wraps on overflow, as on Wirth's RISC. `REAL` is a *single*: every operation rounds to 24 bits. `CHAR` is a code 0..255, a string is a character array ending in `0X`, `SET` has the members 0..31, and `BYTE` is 0..255. A pointer to a record or array *is* that record or array, so `NIL` is Lisp's `NIL`. Variables start at zero (the Oberon System zeroes module variables), so programs run the same way every time. A demonstration of numbers:

```oberon
MODULE Num;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer;
  PROCEDURE Go*;
    VAR i, k: INTEGER; x, y: REAL; s: SET; c: CHAR;
  BEGIN
    i := 2147483647; i := i + 1;
    Texts.WriteInt(W, i, 1); Texts.WriteLn(W);
    x := 1.0; y := x + 0.00000001;
    IF x = y THEN Texts.WriteString(W, "1.0 + 1E-8 = 1.0") END; Texts.WriteLn(W);
    Texts.WriteReal(W, 1.0/3.0, 16); Texts.WriteLn(W);
    s := {1, 3, 5..8}; INCL(s, 10); EXCL(s, 3);
    FOR i := 0 TO 12 DO IF i IN s THEN Texts.WriteInt(W, i, 3) END END; Texts.WriteLn(W);
    k := -7;
    Texts.WriteInt(W, -7 DIV 2, 3); Texts.WriteInt(W, k DIV 2, 3); Texts.WriteInt(W, k MOD 3, 3);
    Texts.WriteLn(W);
    c := "a"; Texts.Write(W, CAP(c)); Texts.WriteInt(W, ORD(c), 5); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Go;
BEGIN Texts.OpenWriter(W) END Num.
```

The output:

```text
-2147483648
1.0 + 1E-8 = 1.0
   3.3333334E-01
  1  5  6  7  8 10
 -3 -4  2
A   97
```

The line `-3 -4  2` contains a lesson (it prints `-7 DIV 2`, `k DIV 2` and `k MOD 3` with `k = -7`). In Oberon (as in Pascal) a unary minus applies to the whole *term* that follows it, so `-7 DIV 2` means `-(7 DIV 2)`, which is -3; whereas the variable `k = -7` gives `k DIV 2` as -4, because Oberon's `DIV` rounds down (floor), and `k MOD 3` is 2, never negative.

**Checks.** At run time Oberon checks every array index, every pointer followed, every type guard, `DIV` and `MOD` by a non-positive divisor, `CHR` and `BYTE` out of range, a `CASE` that matches no label, `ASSERT`, and a `SET` member outside 0..31. Examples of the messages:

```text
Error: Index 3 is out of range 0..2 of a
  (in Oberon module Trap, line 2)
Error: Attempt to follow the pointer NIL
  (in Oberon module Trap2, line 4)
Error: The divisor of 10 DIV 0 is not positive
  (in Oberon module Trap2, line 5)
Error: Assertion failed
  (in Oberon module Trap2, line 6)
```

At compile time the checks are thorough: assignment compatibility, no mixing of `INTEGER` and `REAL`, `VAR` parameters need variables of the same type (a record's extension is allowed), structured value parameters are read-only, exported names are visible only where exported, imported variables cannot be assigned, and a function procedure must end with `RETURN`. Errors carry line and column, and one compilation reports many:

```lisp
(oberon-compile-string
"MODULE Bad;
  VAR i: INTEGER; x: REAL; ok: BOOLEAN;
  PROCEDURE F(a: INTEGER): INTEGER;
  BEGIN a := 1 END F;
BEGIN
  i := x;
  ok := i;
  j := 3;
  F(1, 2)
END Bad.")
```

```text
line 3, column 3: The function procedure F must end with RETURN
line 6, column 8: Type mismatch: REAL cannot be assigned to INTEGER
line 7, column 9: Type mismatch: INTEGER cannot be assigned to BOOLEAN
line 8, column 3: j is not declared
line 9, column 3: F takes 1 argument, not 2
```

The first value returned is `NIL`: nothing is defined when there are errors.

**Liberties.** Wirth's tutorial does a few things the Report does not, and the Tool Kit accepts them:

| Accepted | Report says |
|---|---|
| An `INTEGER` constant where a `REAL` is wanted (`sum := 0`) | `0.0` required |
| `LONGINT` as a synonym for `INTEGER` | Removed in Oberon-07 |
| `CAP(ch)` | Oberon-2 |
| `ELSE` in a `CASE` (otherwise a `CASE` that matches nothing is a run-time error) | Oberon-2 |
| Declarations in any order | Constants, types, variables, then procedures |
| Strings in `'single'` quotes as well as `"double"` | Double quotes only |
| `x-` marks an identifier exported read-only | Oberon-2 |
| `DEFINITION M; ... END M.` for a module implemented in Lisp | Not part of the language |

Not provided: `SYSTEM`, `LONGREAL`, the `Out` and `In` modules (PIO uses `Texts`), and the Oberon System's display (`Viewers`, `Display`, `MenuViewers`, `TextFrames`, `Oberon.Mouse`).

### Records, type extension and type guards

Oberon has no classes. It has *records with type extension* and pointers to them, and it asks you to build objects from them. The next module keeps a list of shapes of two extension types and dispatches on the type with `IS` and a type guard:

```oberon
MODULE Shapes;
  IMPORT Texts, Oberon, Math;
  TYPE
    Shape* = POINTER TO ShapeDesc;
    ShapeDesc* = RECORD name*: ARRAY 12 OF CHAR; next: Shape END;
    Circle = POINTER TO CircleDesc;
    CircleDesc = RECORD (ShapeDesc) r: REAL END;
    Rect = POINTER TO RectDesc;
    RectDesc = RECORD (ShapeDesc) w, h: REAL END;
  VAR W: Texts.Writer; list: Shape;

  PROCEDURE Area(s: Shape): REAL;
    VAR a: REAL;
  BEGIN
    IF s IS Circle THEN a := Math.pi * s(Circle).r * s(Circle).r
    ELSIF s IS Rect THEN a := s(Rect).w * s(Rect).h
    ELSE a := 0.0
    END;
    RETURN a
  END Area;

  PROCEDURE AddCircle(name: ARRAY OF CHAR; r: REAL);
    VAR c: Circle;
  BEGIN NEW(c); c.name := name; c.r := r; c.next := list; list := c
  END AddCircle;

  PROCEDURE AddRect(name: ARRAY OF CHAR; w, h: REAL);
    VAR q: Rect;
  BEGIN NEW(q); q.name := name; q.w := w; q.h := h; q.next := list; list := q
  END AddRect;

  PROCEDURE Report*;
    VAR s: Shape;
  BEGIN
    list := NIL;
    AddCircle("wheel", 0.5); AddRect("door", 0.9, 2.0); AddRect("tile", 0.3, 0.3);
    s := list;
    WHILE s # NIL DO
      Texts.WriteString(W, s.name); Texts.Write(W, " ");
      IF s IS Circle THEN Texts.WriteString(W, "circle") ELSE Texts.WriteString(W, "rect") END;
      Texts.WriteRealFix(W, Area(s), 9, 3); Texts.WriteLn(W);
      s := s.next
    END;
    Texts.Append(Oberon.Log, W.buf)
  END Report;

  PROCEDURE Crash*;
    VAR s: Shape; c: Circle;
  BEGIN
    AddRect("oops", 1.0, 1.0); s := list;
    c := s(Circle)
  END Crash;

BEGIN Texts.OpenWriter(W)
END Shapes.
```

```lisp
(oberon-call "Shapes.Report")
(handler-case (oberon-call "Shapes.Crash")
  (oberon-runtime-error (e) (format t "~&Error: ~A~%" e)))
```

```text
tile rect    0.090
door rect    1.800
wheel circle    0.785
Error: Type guard failed: #(#<Oberon type Shapes.RectDesc> #(11... is not of type CircleDesc
  (in Oberon module Shapes, line 51)
```

The list is in reverse order of insertion because each new element is pushed on the front. `s(Circle)` is a **type guard**: it asserts that `s` is a `Circle` and gives it that static type, and the check is made at run time. In `Crash`, the guard on a `Rect` fails, and the message includes a printed representation of the offending record (trimmed here with `...`, as the real message is long). Note `name*` in `ShapeDesc`: the field is exported, so other modules may read it. PIO's chapter 23 builds a full object framework from this style, with message records and handlers, in the example modules `Figures`, `Rectangles`, `Circles`, `Blinkers` and `FiguresDemo`; their output shows blinkers, rectangles and circles answering `draw`, `mark`, `move` and `blink` messages sent to all.

### Files and riders

The `Files` module has files and **riders** (a position within a file): `Files.Old`, `New`, `Register`, `Close`, `Set`, `Pos`, `Length`, the `Read` and `Write` procedures for characters, bytes, integers (four bytes, least significant first), reals (an IEEE single) and strings (ending in `0X`), and `Delete` and `Rename`. A round trip:

```oberon
MODULE Persist;
  IMPORT Texts, Oberon, Files;
  VAR W: Texts.Writer;

  PROCEDURE Roundtrip*;
    VAR f: Files.File; r: Files.Rider; i, n, sum: INTEGER; x: REAL; s: ARRAY 16 OF CHAR;
  BEGIN
    f := Files.New("numbers.dat"); Files.Set(r, f, 0);
    FOR i := 1 TO 5 DO Files.WriteInt(r, i*i) END;
    Files.WriteReal(r, 2.5); Files.WriteString(r, "done");
    Files.Register(f);
    f := Files.Old("numbers.dat"); Files.Set(r, f, 0);
    sum := 0;
    FOR i := 1 TO 5 DO Files.ReadInt(r, n); sum := sum + n END;
    Files.ReadReal(r, x); Files.ReadString(r, s);
    Texts.WriteString(W, "sum ="); Texts.WriteInt(W, sum, 4);
    Texts.WriteString(W, "  real ="); Texts.WriteRealFix(W, x, 6, 2);
    Texts.WriteString(W, "  "); Texts.WriteString(W, s);
    Texts.WriteString(W, "  length ="); Texts.WriteInt(W, Files.Length(f), 4);
    Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Roundtrip;

BEGIN Texts.OpenWriter(W)
END Persist.
```

```lisp
(setf *oberon-directory* "/tmp/ngwork/ch20/")
(oberon-call "Persist.Roundtrip")
```

```text
sum =  55  real =  2.50  done  length =  29
```

Five four-byte integers, a four-byte real and a five-byte string (`done` plus its `0X`) make 29 bytes. Files are looked for in `*oberon-directory*` (by default the working directory); `Files.Register` writes the file to the host's disk at once. `Texts.Open` of a nonexistent name gives an empty text, as in Oberon, so a command taking its input from a named file by PIO's conventions (`Name.Text`, `*` for the marked text, `@` for the selection, `^` when the selection holds a file name) does not fail when the file is missing, it just reads nothing. From Lisp you supply the marked text and the selection with `oberon-set-marked-text`, `oberon-set-selection` and `oberon-clear-selection`.

### Modules in Lisp, and Oberon from Lisp

A `DEFINITION` declares a module whose procedures are Lisp functions. The standard modules `Texts`, `Oberon`, `Files`, `Math` and `Fonts` are defined this way, and so can yours be. Declare the interface in Oberon notation, then supply the bodies with `def-oberon-proc`:

```lisp
(oberon-compile-string
  "DEFINITION Calc;
     CONST answer = 42;
     PROCEDURE Twice(x: INTEGER): INTEGER;
     PROCEDURE Bump(VAR x: INTEGER);
     PROCEDURE Shout(s: ARRAY OF CHAR; VAR out: ARRAY OF CHAR);
   END Calc.")
(def-oberon-proc "Calc.Twice" (x) (* 2 x))
(def-oberon-proc "Calc.Bump" (ref) (cl::%oset ref (+ 1 (cl::%oget ref))))
(def-oberon-proc "Calc.Shout" (s out)
  (replace out (map 'vector #'char-code (string-upcase (cl::%ovec->string s))))
  (setf (aref out (length (cl::%ovec->string s))) 0))
```

An Oberon module that imports `Calc` is checked against the definition and calls those functions:

```oberon
MODULE UseCalc;
  IMPORT Texts, Oberon, Calc;
  VAR W: Texts.Writer;
  PROCEDURE Go*;
    VAR n: INTEGER; up: ARRAY 16 OF CHAR;
  BEGIN
    n := Calc.answer; Calc.Bump(n);
    Calc.Shout("hello", up);
    Texts.WriteInt(W, Calc.Twice(n), 1); Texts.Write(W, " "); Texts.WriteString(W, up); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Go;
BEGIN Texts.OpenWriter(W) END UseCalc.
```

```text
86 HELLO
```

(42 bumped to 43, doubled to 86; `up` holds the upper-cased string.) The conventions: arguments are Lisp values; a character array is a vector of character codes (`%ovec->string` converts it to a Lisp string); a `VAR` parameter of a structured type is the vector itself, and of a scalar type a *reference* read with `%oget` and set with `%oset`; a record field written `name-` in a `DEFINITION` is part of the representation but hidden from clients.

> **Gotcha.** The helper names `%oget`, `%oset` and `%ovec->string` begin with `%`, and names like that are not visible from `CL-USER`. They live in the `CL` package, so write `cl::%oget`, as above, when you use them from your own file.

The other direction is simple. Compiled Oberon is callable from Lisp: the procedure `P` of module `M` is the function named `"M.P"` in the package `OBERON-USER`, and a module variable `M.x` is the variable of that name:

```lisp
(funcall (symbol-function (intern "Procedures.power" "OBERON-USER")) 2.5d0 3)   ; => 15.625d0
```

(`Procedures` is one of the PIO example modules.) Other Lisp-side functions:

| Function | Use |
|---|---|
| `(oberon-call "M.Cmd params ~")` | Call a command (`:text` gives a different text for `Oberon.Par.text`) |
| `(oberon-compile-string text)`, `(oberon-load-file path)`, `(oberon-compile-file path)` | Compile; the last writes a `.nfasl` file |
| `(oberon-load name)`, `(oberon-free name)`, `(oberon-remove-module name)` | Load, unload, forget a module |
| `(oberon-modules)`, `(oberon-commands &optional module)` | The compiled modules; their commands |
| `(oberon-compiler-warnings)` | Errors of the last compilation of each file |
| `(oberon-log-string)`, `(oberon-clear-log)` | The log |
| `(oberon-make-text string)`, `(oberon-text-string text)` | A `Texts.Text` from a string, and back |

After loading the three modules of this section, `(oberon-modules)` returned `("Files" "Fonts" "Math" "Oberon" "Persist" "Shapes" "Stats" "Texts")` and `(oberon-commands "Stats")` returned `("Stats.Describe")`. The package `OBERON` exports the same under shorter names (`oberon:call`, `oberon:compile-string`). The Listener commands are `:Oberon Call`, `:Compile Oberon File`, `:Show Oberon Modules`, `:Show Oberon Log`, `:Clear Oberon Log`, `:Free Oberon Module`, `:Show Oberon Warnings`.

A source text can hold several modules; a module that imports another needs it compiled first (earlier in the same text will do). Compiling a module again *replaces* it. The bundled `Buffer` and `BufferStack` modules show why that is useful: PIO chapter 20 defines one interface with two implementations, a FIFO and a stack, and `BufferTest` puts the integers 1, 2, 3 through whichever is currently compiled. With `Buffer` it prints `1 2 3`; after compiling `BufferStack` (same module name, replaced), it prints `3 2 1`, without touching the client.

### The PIO examples

The tutorial's examples are in `examples/oberon/` and run as printed, with the manual's list of corrected misprints in the file headers. `examples/20-oberon.lisp` loads and runs them all:

| File | PIO chapter | What it is |
|---|---|---|
| `Pattern.Mod` | 2, 6, 7, 9 | `Gcd`, `gcdlcm`, `Power`, `Log2`, `Oscillation`, `Harmonic`, `PowersOf2`, `Fractions`, `Primes` |
| `Arrays.Mod` | 9 | sums, sorting, searches, matrices |
| `Procedures.Mod` | 10-18 | parameters, functions, recursion, records, lists, trees, procedure types |
| `Permute.Mod`, `Postfix.Mod`, `Queens.Mod` | 14 | permutations, infix to postfix, eight queens |
| `Buffer.Mod`, `BufferStack.Mod`, `BufferTest.Mod` | 20 | one definition, two implementations |
| `TableHandler.Mod`, `XREF.Mod` | 21 | a cross reference generator |
| `ProgramPattern.Mod`, `FileDemo.Mod` | 22 | input conventions; files and riders |
| `Figures.Mod` and friends | 23 | objects: type extension, handlers, messages, broadcast |

Some of the outputs, to give the flavour:

```text
 x =    12 y =    18 gcd =     6
ABC BAC CBA BCA ACB CAB 
ab+
ab*c+
abc*+
abcd-/*
92 solutions; the first three:
   0   4   7   5   2   6   1   3
   0   5   7   2   6   3   1   4
   0   6   3   5   7   1   4   2
```

(from `Pattern.Gcd 12 18 ~`, `Permute.Go ABC ~`, `Postfix.Parse a+b a*b+c a+b*c a*(b/[c-d]) ~` and `Queens.Find`). `Postfix.Parse` converts each infix expression given on the command line to postfix.

PIO's text has printing errors, and the Tool Kit's authors corrected each in the example headers and listed them in the manual. For example, in chapter 2 `Texts,OpenWriter(W)` has a comma for the dot, and in chapter 18 `sum := 0` mixes `INTEGER` and `REAL`, which PIO itself forbids. The midpoint sum for the integral of sine over 0 to pi is 2.00206, which `WriteReal` prints as `2.0021` in the example, where PIO quotes 2.0020.

### Oberon mode in the editor

Files ending in `.mod`, `.Mod` or `.ob` are edited in Oberon mode (`M-x oberon mode` selects it for any buffer). Keys:

| Key | Command |
|---|---|
| `C-c C-c` | Compile the module at the cursor, or the modules in the region |
| `C-c C-b` | Compile the buffer; `M-x compile file` writes the `.nfasl` file |
| `C-c C-x` | Call the command at the cursor: `Module.Command` written there, or the exported procedure the cursor is in |
| `C-c C-e` | Compile the buffer, then call that command |
| `C-c C-w`, `C-.` | The compiler warnings, one at a time |
| `C-M-a`, `C-M-e`, `C-M-h` | Beginning and end of the procedure or module; mark it |
| `C-c C-n`, `C-c C-p` | Next, previous syntax error |
| `TAB`, `C-j` | Indent; end the line, indent the next, and report a syntax error in the line just ended |
| `C-c C-t` | Expand the word before the cursor into its template (`IF`, `ELSIF`, `WHILE`, `REPEAT`, `FOR`, `CASE`, `RECORD`, `PROCEDURE`, `MODULE`, `ARRAY`, `POINTER`, `CONST`, `TYPE`, `VAR`) |
| `M-TAB` | Complete a reserved word or predeclared identifier |

Indentation is `*oberon-indent*` (2) columns per level. Unlike Pascal mode there are no template items and no motion by statement or expression. The mode colours reserved words, nested comments, strings, predeclared identifiers and standard modules, constants and the names being declared.

> **Tip.** `C-c C-x` with the cursor inside an exported procedure calls it as a command. That makes the loop "edit, `C-c C-c`, `C-c C-x`" a fast one, but remember that a *module body* only runs when the module is loaded, so when you recompile (which unloads it) the next call re-runs the initialisation.

### What Oberon does not model

There are no viewers, menus, mouse, fonts or `System.*` commands. `Texts.Store` and `Texts.Load` use plain text rather than Oberon's text file format. `Fonts` has only a placeholder, so that procedures which name a font run. `Oberon.GetSelection` gives a text you select from Lisp.

## Comparing the language toolkits

NeoGenera now has eight languages besides Lisp itself. The chapters of this part have treated four of them (Pascal, C, FORTRAN, Oberon); the others have their own chapters or manuals. This table compares them in the ways that matter when choosing:

| Toolkit | Paradigm | Integers | How it runs | Strengths | Pick it when | Manual |
|---|---|---|---|---|---|---|
| **Pascal** | Structured, strongly typed; objects via `%include clos` | Unbounded | Compiled to Lisp; `pascal-execute`, `:Execute Pascal` | Strong checks (undefined variables, subscripts, subranges), units, readable | Teaching or porting ISO/Pascal-VS code; you want big integers and safe arrays | `:doc pascal-manual` |
| **C** | Systems, pointers, structs; objects via `<clos.h>` | Fixed LP64, wrapping | Compiled to Lisp; `c-execute`, comma lines in the Listener | Checked pointers and memory, fixed-width arithmetic, `#pragma lisp`, full preprocessor | Porting C; wanting C integer semantics (hashes, bit work); learning pointer discipline | `:doc c-manual` |
| **FORTRAN** | Fixed-format F77 plus extensions; objects via `INCLUDE 'CLOS'` | Unbounded | Compiled to Lisp; `f77:execute`, `:Execute FORTRAN` | Numeric code, arrays and `COMMON`, `LISPFUNCTION` to reach any Lisp function | Running existing numerical routines; mixing FORTRAN kernels with Lisp data (spreadsheets, data frames) | `:doc fortran-manual` |
| **Oberon** | Wirth's Oberon-07: modules, type extension, procedure types | 32-bit, wrapping; `REAL` single | Compiled to Lisp; commands via `oberon-call`, `:Oberon Call` | Small, fully type-checked language; modules; Lisp-defined modules | Studying Wirth's design or PIO; small algorithmic modules driven by commands | `:doc oberon-manual` |
| **Forth** | Stack-based, extensible; ANS word sets | 32-bit cells | Threaded-code VM; `:Forth` loop | Interactive, all ANS word sets, two-way Lisp bridge | Exploring Forth, bottom-up programming, small utilities | `:doc forth-manual` |
| **Prolog** | Logic programming; Edinburgh/ISO | Unbounded | Solver in Lisp; `:Prolog`, `:Consult Prolog` | Unification, backtracking, DCGs, a library, a tracer | Rules, search, parsing, symbolic queries; asking questions of Lisp data | `:doc prolog-manual` |
| **ZIL** | MDL and ZIL: Infocom's adventure-game language | n/a (Z-machine words) | Reads MDL, translates routines to Lisp over Z-machine memory | Runs ZILF games unchanged, built-in library | Playing or developing interactive fiction in ZIL | `:doc zil-manual` |
| **Wolfram** | Wolfram Language notation over NeoGenera's symbolic layer | Unbounded | A reader: `:wl`, `(wl "...")`; also notebook cells | Familiar syntax for `Integrate`, `Solve`, `DSolve`, `Plot` | Doing computer algebra in the notation you already know | `:doc wolfram-manual` |

(The Forth, Prolog, ZIL and Wolfram rows are summarised from their manuals' introductions and were not exercised for this chapter; the integer entry for ZIL is not applicable because ZIL games work on Z-machine words.)

A few rules of thumb follow.

* **You have existing code in one of the languages.** Use that toolkit. All four compiled toolkits produce Lisp functions that you can call from the Listener, so even then you can wrap the old code in Lisp.
* **You want the strongest run-time safety net.** C and Pascal check the most (pointers, subscripts, undefined values); FORTRAN checks subscripts and undefined values; Oberon checks indexes, pointers and guards.
* **You want unbounded integers.** Pascal, FORTRAN and Prolog. C and Oberon have fixed-size integers on purpose, which is what you need for hashes and checksums.
* **You need to reach the rest of the system** (data frames, statistics, bioinformatics, graphics). FORTRAN with `LISPFUNCTION`, Pascal with the `lisp` directive and C with `#pragma lisp` and `<lisp.h>` each pass values to and from Lisp, and each expects you to declare the types. Prolog and Forth have their own bridges.
* **You want objects.** Pascal, C and FORTRAN each offer CLOS-based classes, generic functions and methods through an include (`%include clos`, `#include <clos.h>`, `INCLUDE 'CLOS'`); all three compile to the same CLOS machinery, so a method written in Lisp participates in dispatch for objects defined in any of them. Oberon has type extension in the Wirth manner instead.
* **Otherwise, use Lisp.** The languages in this part are most valuable for their legacy, for teaching, and for the checks they add; Lisp itself is the most direct way to use the system.

## Exercises

1. **Fortran integers.** Write a FORTRAN program that reads *n* with `READ (*, *)` and prints *n* factorial and the number of decimal digits in it, using an internal file (`WRITE (BUF, '(I200)') F`) and `INDEX` or substring tests to count the digits. Run it for `n = 50` using `:input`.
2. **Fixed format.** Take the `GAUSS` program and deliberately put a statement past column 72 (extend one of the `PRINT` strings). Record the exact error message, then repair it with a continuation card. Why does the message mention column 72?
3. **Another statistic from a spreadsheet.** Modify the `SPEARM` program so that it also reports Pearson's correlation of the *raw* columns (call `PEARSN(X, Y, N, R)`), and compare with the Spearman value. Generate your own `.xlsx` file or use one you have.
4. **An Oberon command.** Write a module `Primes2` with a command `Sieve` that reads one integer *n* from the command line with a `Texts.Scanner` and prints all primes up to *n*, ten to a line, using a `SET` or a `BOOLEAN` array. Make it catch the case where *n* is larger than your array with `ASSERT`, and call it with a value that is too large.
5. **A Lisp-defined module.** Using `DEFINITION` and `def-oberon-proc`, expose a Lisp function that returns the number of digits of an integer (`(length (princ-to-string (abs n)))`), and write an Oberon command that scans several integers from its input and prints each with its digit count. What happens if the definition and the Oberon import disagree about a parameter type?

## Where next

This chapter ends the survey of the compiled-language toolkits. The remaining language toolkits (Forth, Prolog, ZIL and the Wolfram reader) are described in their own chapters and manuals: read `:doc forth-manual`, `:doc prolog-manual`, `:doc zil-manual` and `:doc wolfram-manual` for the full detail. For this chapter's two languages the built-in references are `:doc fortran-manual` and `:doc oberon-manual`; the design notes in `docs/design/oberon.md` and `docs/design/fortran.md` describe the compilers. The examples to read and run are `examples/12-fortran.lisp` and `examples/20-oberon.lisp`.
