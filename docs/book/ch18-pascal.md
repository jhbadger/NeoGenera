# The Pascal Tool Kit

*In this chapter you will learn how NeoGenera compiles Pascal, how to write, run and debug Pascal programs from the editor and from Lisp, how units and `def-program` organise larger work, how the Tool Kit's classes and generic functions map onto CLOS, and how Pascal and Lisp call each other. Along the way you will build a small RPN calculator out of a unit, a grade-report program that reads and writes files, and a numeric-integration program that passes functions as parameters.*

## Pascal as a citizen of the Lisp world

Most Pascal systems are closed worlds. You write a file, a compiler turns it into an executable, and the executable lives on its own until it exits. The Pascal Tool Kit does something different, and understanding the difference makes everything else in this chapter easy. It is modelled on the Pascal Tool Kit that Symbolics shipped for Genera, and it follows the same central idea: the Pascal compiler does not generate machine code or bytecode directly. It translates Pascal into Lisp forms, and then the ordinary NeoGenera Lisp compiler compiles those forms.

Three consequences follow, and you will meet each of them repeatedly:

* **Pascal data is Lisp data.** A Pascal `integer` is a Lisp integer, so it never overflows. A `real` is a Lisp double-float. A `char` is a Lisp character, an array is a simple vector, a record is a simple vector with its type name in element 0. `sin`, `sqrt` and the rest of the numeric library are the Lisp functions.
* **Pascal routines are Lisp functions.** A top-level routine `f` in program `p` is the Lisp function `F<-P`. You can call it from the Listener, trace it, step through it in the debugger, or redefine it by compiling one routine in the editor.
* **Pascal programs live in the running world.** There is no link step and no executable. A compiled program stays in memory until you recompile it, and you run it as often as you like with `pascal-execute`.

The Tool Kit supports two dialects, **ISO Pascal** (ISO 7185, "standard Pascal") and **Pascal/VS** (IBM's dialect, which adds strings and loop exits). It adds a handful of extensions suited to a Lisp environment: units, objects, direct calls to Lisp, and arbitrary-precision arithmetic. It also provides Pascal mode in the editor, with commands that understand statements and routines rather than just lines.

The table below summarises what is different from a conventional Pascal. Keep it in mind; it explains most of the surprises you will encounter.

| Elsewhere | In NeoGenera |
|---|---|
| A file holds one main program. | A file or buffer can hold as many main programs and units as you like. |
| You compile whole files. | You can compile one routine (`C-c C-c` in the editor); the rest is left alone. |
| A link step builds an executable. | Compiled programs run at once and stay in memory. |
| Integers overflow at 2^31 or 2^63. | Integers are Lisp integers of any size. |
| Uninitialised variables hold garbage. | Reading a variable that was never assigned is an error that names it. |
| Errors stop the program with a code. | Errors name the routine and line and enter the debugger with the program's state intact. |

## Your first program

You can type Pascal into the editor, but the quickest way to get a feel for the system is to compile Pascal text from a Lisp file or the Listener. Here is the classic quadratic-equation program from the manual, compiled from a string and run with a canned input:

```lisp
(pascal-compile-string "program quadratic;
VAR a,b,c,discriminant,x1,x2 : real;
BEGIN
  write('Enter values for A, B, and C:  ');
  readln(a,b,c);
  discriminant := b*b - 4*a*c;
  x1 := (-b + sqrt(discriminant)) / (2*a);
  x2 := (-b - sqrt(discriminant)) / (2*a);
  writeln('The roots are:');
  writeln(x1,' and ',x2)
END.")

(pascal-execute 'pascal-user::quadratic
                :input (make-string-input-stream "1 0 -9"))
```

Output:

```text
Enter values for A, B, and C:  The roots are:
 3.000000000000E+000 and -3.000000000000E+000
```

Three things are worth noticing. First, `pascal-compile-string` compiles the text and, for a main program, defines it in the world under the name of the program. Second, `pascal-execute` runs it. Its `:input` option substitutes a Lisp stream for the keyboard, which is how you test interactive programs from scripts. Without `:input` the program prompts in the Listener and reads what you type there. Third, the real numbers print in the traditional Pascal floating-point form with a 20-character field. You will see in a moment how to control that.

Now give it a bad input, a quadratic with no real roots:

```lisp
(handler-case
    (pascal-execute "quadratic" :input (make-string-input-stream "1 2 3"))
  (pascal-runtime-error (e) (format t "~&Error: ~A~%" e)))
```

```text
Enter values for A, B, and C:  
Error: Attempt to take the square root of -8.0, which is negative
  (in Pascal routine quadratic, line 7)
```

Here we caught the condition ourselves. In the Listener, you would not use `handler-case`: the error would enter the debugger, with the message above, and you would type `0` or press Escape to get back. The message names the Pascal routine (`quadratic`) and the source line (7, the `x1 :=` line), which is what you want to know. Pascal run-time errors are all of type `pascal-runtime-error`, so a Lisp program that runs Pascal code can catch them.

> **Tip.** In the text you typed, the program name was in lower case and you called it `'pascal-user::quadratic` the first time and `"quadratic"` the second. Both work. `pascal-execute` accepts a symbol or a string, with or without a package prefix. Pascal identifiers are case-insensitive; the compiler folds them.

### Running Pascal text quickly

For one-off experiments there is `pascal-run-string`, which compiles text and runs its main program in one step:

```lisp
(pascal-run-string "program hi; begin writeln('hello from Pascal') end.")
```

```text
hello from Pascal
```

And when you want to see what the compiler does, `pascal-translate` returns the Lisp forms without compiling them. For a tiny program with one function:

```lisp
(dolist (f (pascal-translate "program t; var x:integer;
  function sq(n:integer):integer; begin sq := n*n end;
  begin x := sq(7); writeln(x:1) end."))
  (pprint f))
```

The output (trimmed to the interesting parts) is:

```text
(DEFVAR PASCAL-USER::X<-T 'PASCAL-UNDEFINED)
(DEFUN PASCAL-USER::SQ<-T (PASCAL-USER::N)
  (LET ((*PASCAL-ROUTINE* 'PASCAL-USER::|sq|) (*PASCAL-LINE* *PASCAL-LINE*))
    (LET* ((PASCAL-USER::%SQ-RESULT 'PASCAL-UNDEFINED))
      (BLOCK CL::%PROUTINE
        (PROGN
          (SETQ *PASCAL-LINE* 1)
          (SETQ PASCAL-USER::%SQ-RESULT
                (* (CL::%PCHK PASCAL-USER::N PASCAL-USER::|n|)
                   (CL::%PCHK PASCAL-USER::N PASCAL-USER::|n|)))))
      (IF (EQ PASCAL-USER::%SQ-RESULT 'PASCAL-UNDEFINED)
          (CL::%PERROR "The function ~A returned without assigning its result"
                       'PASCAL-USER::|sq|)
          PASCAL-USER::%SQ-RESULT))))
(CL::%PASCAL-DEFINE-PROGRAM "T" "PASCAL-USER" (LAMBDA NIL ...) ...)
```

Reading this teaches you how the whole system works. The program variable `x` is a Lisp special variable `X<-T` whose initial value is the symbol `PASCAL-UNDEFINED`. The function `sq` is the Lisp function `SQ<-T`. It binds two specials, `*pascal-routine*` and `*pascal-line*`, so that an error can say where it happened; it assigns the line number before each statement; it wraps each read of a scalar variable in `%PCHK`, an inline test for the undefined marker; and its result variable starts out undefined, so a function that returns without assigning its result is caught. The main program itself is a `%pascal-define-program` form whose body is a closure; `pascal-execute` calls that closure with the program's variables freshly bound.

> **Note.** The forms use internal names (`%PCHK`, `%PERROR`) in the `CL` package. They are for reading, not for calling by hand.

## The language, briefly

This is not a Pascal tutorial, so we assume you know the standard language: `program`, `const`/`type`/`var` sections, procedures and functions, `for`/`while`/`repeat`, `case`, records, arrays, sets, pointers, text and typed files. What matters here is which dialect applies, and what the Tool Kit adds.

### Choosing a dialect

Each file or buffer is compiled in one dialect. The dialect is named by the `Dialect:` entry in the file's **attribute list**, the first line of the file in a comment:

```pascal
{-*- Mode: PASCAL; Dialect: ISO; Package: PASCAL-USER -*- }
```

Without one, the dialect is the value of `*pascal-default-dialect*`, initially `:iso`. When you compile a string you can also pass `:dialect :vs` explicitly. Routines compiled in different dialects call each other freely.

Every ISO facility exists in Pascal/VS, and Pascal/VS adds:

* the **`string(n)`** type, strings of at most *n* characters (`string` alone means `string(255)`), with `||` (or `+`) for concatenation and the functions `length`, `maxlength`, `substr`, `index`, `trim`, `ltrim`, `compress` and `str`;
* the statements **`leave`**, **`continue`** and **`return`**;
* the `xor` operator on booleans.

If you forget, the compiler tells you. Compiling a program that uses `string` in the default ISO dialect:

```text
line 2, column 9: The STRING type belongs to the Pascal/VS dialect
line 3, column 7: s is not declared
```

Here is a Pascal/VS program that exercises the string functions and the loop exits:

```lisp
(pascal-compile-string "program strs;
VAR s, t : string(40); i, n : integer;
BEGIN
  s := 'Neo' || 'Genera';
  writeln(s, ' ', length(s):1, ' ', maxlength(s):1);
  writeln(substr(s, 4), ' ', substr(s,1,3), ' ', index(s, 'Gen'):1);
  t := '  padded  ';
  writeln('[', trim(t), '] [', ltrim(t), ']');
  n := 0;
  FOR i := 1 TO 20 DO BEGIN
    IF i MOD 2 = 0 THEN CONTINUE;
    IF i > 9 THEN LEAVE;
    n := n + i
  END;
  writeln('sum of odds below 10 = ', n:1, ' ', str(n*2))
END." :dialect :vs)
(pascal-execute "strs")
```

```text
NeoGenera 9 40
Genera Neo 4
[  padded] [padded  ]
sum of odds below 10 = 25 50
```

Look closely at the third line. `trim` removes *trailing* blanks and `ltrim` removes *leading* ones; to remove both you would write `ltrim(trim(t))`. And `substr(s, 4)` with no length takes the rest of the string, from character 4 on. `str(x)` turns any value into a string, which is handy for building messages.

### Extensions that apply in both dialects

**Unbounded integers.** There is no overflow. The textbook example is a factorial function that would break at 13! in 32-bit Pascal:

```pascal
FUNCTION factorial (n : integer) : integer;
VAR i : integer;
BEGIN
  factorial := 1;
  FOR i := n DOWNTO 1 DO factorial := factorial * i
END;
```

`factorial(30)` is `265252859812191058636308480000000`, and you will see it printed in full. (`maxint` still exists and equals 2147483647 for programs that test it, but nothing enforces it.) One subtlety from Genera's Tool Kit: inside a function *with* parameters, the function's name used without arguments is the value assigned so far, so `factorial := factorial * i` accumulates. In a parameterless function the same name is a recursive call, as in ISO.

**Sets with no size limit.** A set is an integer used as a bit mask, so `SET OF 2..limit` with `limit = 1000000` is fine. The bundled `sieve.pas` takes advantage of that.

**`otherwise`.** `case` statements and variant records accept `otherwise` (or `else`) as the default arm, and labels may be ranges such as `4..9`. Because `otherwise` is a reserved word, you cannot use it as an identifier even in ISO mode.

**`shortreal`, `single`, `double`.** NeoGenera has one float type, so `shortreal` is just a double. `single(x)` rounds a value to 24 significant bits, and `double(x)` converts back to `real`.

**Predeclared routines cannot be passed as parameters.** This is standard ISO behaviour and it bites when you try to pass `sin` to an integrator. Wrap it in a function of your own (we do this in the numeric example below).

### Real-number output

`write` of a real without a width uses the form `3.000000000000E+000` in a 20-character field. That is faithful to ISO Pascal's implementation-defined default, but it is rarely what you want in a report. Give a width and a number of decimals, `x:w:d`, to get fixed point. The default width for integers is 10 characters, so `x:1` is the usual way to print an integer with no padding. A quick demonstration of the defaults (this is the actual output of `writeln('abc':6, 42, 3.5, true, 7:4)`):

```text
   abc        42 3.500000000000E+000TRUE   7
```

Booleans print as `TRUE` and `FALSE`. The two default widths are the variables `*pascal-integer-field-width*` (10) and `*pascal-real-field-width*` (20).

## Safety nets: undefined variables and run-time checks

This is where the Tool Kit differs most from the Pascal you may remember, and it is the most useful part for learning or debugging. The Pascal standard says a program that uses an uninitialised variable is in error, but nearly all compilers ignore it and give you whatever bytes were in memory. NeoGenera checks.

### Undefined variables

Every variable begins life *undefined*, and reading it is an error that names the variable. Here is a plausible bug, forgetting to initialise an accumulator:

```lisp
(pascal-compile-string "program uninit;
VAR total, i : integer;
BEGIN
  FOR i := 1 TO 3 DO total := total + i;
  writeln(total:1)
END.")
(handler-case (pascal-execute "uninit")
  (pascal-runtime-error (e) (format t "~&Error: ~A~%" e)))
```

```text
Error: The variable total is used before it has been given a value
  (in Pascal routine uninit, line 4)
```

If you want the traditional "everything starts at zero" behaviour you can ask for it, and the program then runs:

```lisp
(pascal-execute "uninit" :init-to-zero t)
```

```text
6
```

The option is `:init-to-zero` on `pascal-execute` for the *program's* variables. For the variables of *routines* you need to set `*pascal-init-to-zero*` to true before compiling. The reasoning is that routine variables are initialised by compiled code, so the decision is taken at compile time. Use zero-initialisation to run old programs that assumed it, and leave it off while developing new ones. After a `for` loop, the control variable becomes undefined again, exactly as ISO Pascal says.

> **Gotcha.** Do not turn on zero-initialisation globally "to make errors go away". An undefined-variable error is the Tool Kit telling you the program has a real bug. Turn the option on only for a legacy program that is known to depend on it.

### Subscripts, subranges and the rest

The same philosophy applies to every operation that Pascal says is an error:

| Check | Raised when |
|---|---|
| Array subscripts | the index is outside the declared bounds |
| Subrange assignments | the value is outside the subrange type |
| `succ`, `pred`, `chr` | the result is out of range |
| `case` with no matching label and no `otherwise` | the selector matches nothing |
| `div`, `mod` | the divisor is zero |
| `sqrt`, `ln` | the argument is outside the function's domain |
| Pointers | following `nil` or a disposed pointer |
| Files | reading past the end |
| Functions | returning without assigning the result |

Constant subscripts and constants out of range are caught earlier still, when the program is compiled. A loop that runs one step too far:

```lisp
(pascal-compile-string "program subs;
VAR a : ARRAY [1..10] OF integer; i : integer;
BEGIN
  FOR i := 1 TO 11 DO a[i] := i * i;
  writeln('done')
END.")
(handler-case (pascal-execute "subs")
  (pascal-runtime-error (e) (format t "~&Error: ~A~%" e)))
```

```text
Error: Index 11 is out of the array bounds 1..10
  (in Pascal routine subs, line 4)
```

and a subrange violation:

```text
Error: The value 10 is out of the range 0..9
  (in Pascal routine sr, line 4)
```

(from `TYPE digit = 0..9; VAR d : digit; n : integer; ... n := 10; d := n`). Compile-time problems are different: they are *syntax errors* in the conditions sense, returned as a second value by `pascal-compile-string`, and the program is not defined at all. Compile `a[11] := 3` against a ten-element array:

```lisp
(multiple-value-bind (names errors)
    (pascal-compile-string "program cs;
VAR a : ARRAY [1..10] OF integer;
BEGIN a[11] := 3 END.")
  (list names errors))
```

```text
(NIL (#<PASCAL-SYNTAX-ERROR "line 3, column 9: The subscript 11 is out of the bounds 1..10">))
```

### Compiler diagnostics

The compiler collects errors per statement and declaration, so one compile can report several problems. A deliberately broken program:

```lisp
(multiple-value-bind (names errors)
    (pascal-compile-string "program bad;
VAR x : integer;
BEGIN
  x := 3 +;
  y := 4;
  writeln(x:1
END.")
  (dolist (e errors) (format t "~A~%" e)))
```

```text
line 4, column 11: Expression expected, not ";"
line 7, column 1: ")" expected, not end
```

Notice that the undeclared `y` on line 5 was not reported. After a syntax error in a statement the compiler recovers, but it does not always go on to check names in the damaged region. Fix what is reported and recompile; more may appear. Type errors are reported with line and column in the same way:

```text
line 4, column 8: Type mismatch: boolean cannot be assigned to integer
line 5, column 8: The operator + cannot be applied to char and integer
```

If you use the editor's templates (below) and leave a placeholder behind, the compiler says so rather than failing mysteriously:

```text
line 2, column 7: The template item ⊂statement⊃ has not been filled in
```

The warnings from the last compilation of each file or buffer are kept. `(pascal-compiler-warnings)` returns them as a list of structures, the Listener command `:Show Pascal Warnings` lists them, and in the editor `C-c C-w` starts visiting them and `C-.` goes to the next.

### Debug information and its cost

The line-number tracking and undefined-variable checks have a run-time price, controlled by compiler variables:

| Variable | Default | Meaning |
|---|---|---|
| `*pascal-default-dialect*` | `:iso` | Dialect for files without a `Dialect:` attribute |
| `*pascal-init-to-zero*` | `nil` | Compile routines' variables starting at zero instead of undefined |
| `*pascal-check-undefined*` | `t` | Check every read of a variable for the undefined marker |
| `*pascal-debug-info*` | `t` | Record the routine and line for error messages |

For a finished compute-bound program you can set `*pascal-check-undefined*` and `*pascal-debug-info*` to `nil` before compiling, which removes that bookkeeping from the generated code, at the price of vaguer errors. Do this last, after the program is correct. (We did not benchmark the difference for this book.)

## Programs, files and the editor

### The editor workflow

Open a new file ending in `.pas`, `.pascal` or `.p` and the editor selects **Pascal mode**; the mode line shows `(Pascal)`. (`M-x pascal mode` selects it for any buffer.) The recommended routine is:

1. Type the program. Press `TAB` to indent the current line, and `C-j` to end a line and indent the next one. `C-j` also reports a syntax error in the line you just finished, which is a very fast feedback loop.
2. With the cursor anywhere in the program, press `C-c C-c`. The echo area says `program quadratic compiled`, or reports the first compiler warning.
3. `C-.` visits the next warning; `C-c C-w` starts at the first.
4. `C-c C-x` runs the program at the cursor in the Listener, where it reads its input. `C-c C-e` compiles and then runs.

Because compilation is per routine, you can fix a bug in one function, press `C-c C-c` inside it, and run again. Only that routine is replaced, and callers reach the new definition immediately, since calls go through the function's symbol. There are two limits worth remembering. Compiling a routine *nested* inside another recompiles the top-level routine that contains it, and changing a program's declarations (its types, constants or variables) means recompiling the whole program.

The commands you will use most are in this table (the Genera keys were Symbolics-keyboard chords; these are the terminal equivalents):

| Key | Command |
|---|---|
| `C-c C-c` | Compile the region's routines and units, or the routine at the cursor |
| `C-c C-b` | Compile the buffer (with an argument, from the cursor on) |
| `M-x compile file` | Compile to a `.nfasl` file, saving first |
| `C-c C-e` / `C-c C-x` | Compile and execute / execute the program at the cursor |
| `C-.` / `C-c C-w` | Next compiler warning / the first one |
| `C-M-a`, `C-M-e`, `C-M-h` | Beginning, end of the routine; mark the routine |
| `C-M-f`, `C-M-b` | Forward over / back over a statement |
| `C-M-k` | Kill to the end of the statement |
| `C-c k` | Kill the statement on this line (all of a `for`, `if` or compound) |
| `C-c f`, `C-c b` | Forward, backward over an expression |
| `C-c C-n`, `C-c C-p` | Next, previous syntax error |
| `C-c C-t` | Replace the keyword before the cursor by its template |
| `C-c C-q` | Menu of constructs valid at the cursor |
| `M-TAB` | Complete the reserved word or predeclared name; refine a template item |
| `C-c ]` | Insert whatever closes the innermost open construct |
| `C-M-n`, `C-M-p` | Next, previous template item |

The unusual feature of this table is that most commands act on *language units*: a statement, an expression, a routine. `C-M-f` moves over a whole `for` loop, `C-c k` kills a whole `if` with its `else`, and a deletion refuses to delete a statement that contains a syntax error ("No balanced language construct to delete"), so you cannot silently wreck a program.

**Templates.** Type `for` and press `C-c C-t`, and the editor expands the keyword to a pattern with *template items* between horseshoes for the parts to fill in:

```text
FOR ⊂control variable⊃ := ⊂initial value⊃ ⊂to or downto⊃ ⊂final value⊃ DO
  ⊂statement⊃
```

The cursor is on the first item. Type to replace it, press `SPC` to delete an optional item, and `C-M-n` to hop to the next. An item in braces such as `⊂{, identifier}⊃` may be repeated or omitted. `M-TAB` at an item refines it, for example turning `⊂initial value⊃` into `⊂expression⊃`. A template item is only text, so you can save a half-written program, and the compiler reports any left behind, as we saw above.

**Electric Pascal mode** (`M-x electric pascal mode`) puts reserved words in capitals and identifiers in lower case as you type. `M-x adjust face and case` chooses another scheme for the buffer, and `M-x format language region` applies it to existing text. A terminal has no bold or italic, so Pascal mode uses colour instead: reserved words, comments, strings, predeclared names and the names of routines being declared each get their own.

Indentation is two columns per level (`*pascal-indent*`); `end` and `until` line up with what they close; and `M-x blink matching construct` highlights the `BEGIN`, `CASE`, `RECORD` or `REPEAT` that an `END` closes.

> **Tip.** `M-x update attribute list` writes the `{-*- Mode: PASCAL; Dialect: ISO; Package: PASCAL-USER -*- }` line for you. `M-x set dialect` and `M-x set package` change one entry, and `M-x reparse attribute list` shows what the buffer will be compiled with. If a program that worked in a string fails in the editor with "STRING type belongs to the Pascal/VS dialect", this is where to look.

### From Lisp: compiling files

Outside the editor the same operations are functions:

| Function | Purpose |
|---|---|
| `(pascal-load-file path)` | Compile a file into the running world; returns the names defined |
| `(pascal-compile-file path &key output-file load)` | Compile to a `.nfasl` file, loaded later with `load` |
| `(pascal-compile-string text &key package dialect only-at)` | Compile text; `(values names errors)` |
| `(pascal-run-string text &rest options)` | Compile and run a main program |
| `(pascal-translate text &key package dialect)` | The Lisp forms, uncompiled |
| `(pascal-compiler-warnings)` | Warnings of the last compile of each file or buffer |

The Listener has `:Compile Pascal File` (or just `:Compile Pascal test.pas`), `:Show Pascal Warnings` and `:Execute Pascal`. The last takes the program name and a second argument for `Init_to_zero`, for example `:Execute Pascal mean yes`.

### Worked example: a grade report with files

Our first real program reads a text file of `name score` lines and writes a report. It uses a record type, a packed array of characters, a procedure with a `var` file parameter, text-file functions, and formatted output.

```pascal
{-*- Mode: PASCAL; Dialect: ISO; Package: PASCAL-USER -*- }
PROGRAM grades;
CONST maxn = 50;
TYPE
  entry = RECORD
    name  : packed array [1..8] OF char;
    score : integer
  END;
  table = ARRAY [1..maxn] OF entry;
VAR
  scores, report : text;
  t : table;
  n, i, total, best : integer;

  PROCEDURE readname (VAR f : text; VAR s : packed array [1..8] OF char);
  VAR k : integer;
  BEGIN
    FOR k := 1 TO 8 DO s[k] := ' ';
    k := 1;
    WHILE NOT eoln(f) AND (f^ <> ' ') DO BEGIN
      IF k <= 8 THEN BEGIN s[k] := f^; k := k + 1 END;
      get(f)
    END
  END;

BEGIN
  reset(scores, 'name = scores.txt');
  rewrite(report, 'name = report.txt');
  n := 0;
  WHILE NOT eof(scores) DO BEGIN
    n := n + 1;
    readname(scores, t[n].name);
    readln(scores, t[n].score)
  END;
  total := 0; best := 1;
  FOR i := 1 TO n DO BEGIN
    total := total + t[i].score;
    IF t[i].score > t[best].score THEN best := i;
    writeln(report, t[i].name, t[i].score:5)
  END;
  writeln(report, 'mean ', total / n :8:2);
  writeln(report, 'best ', t[best].name);
  close(report);
  writeln(n:1, ' scores processed')
END.
```

The program opens files by name with the second parameter of `reset` and `rewrite`, a string of `option = value` pairs (`name` or `ddname` gives the file name; `access` is accepted). Without the second parameter, a file variable `f` would open a file called `f`. Names are relative to `:pathname-defaults`, which is why we run it like this:

```lisp
(pascal-execute "grades" :pathname-defaults "/tmp/ngwork/ch18/")
```

```text
4 scores processed
```

and `report.txt` then contains (with `scores.txt` holding `alice 91`, `bob 78`, `carol 85`, `dave 62`):

```text
alice      91
bob        78
carol      85
dave       62
mean    79.00
best alice   
```

Several details here reward attention. `total / n` is real division in Pascal even for two integers, and `:8:2` gives fixed point in eight characters with two decimals. A packed array of 8 characters is written as a string (the padding is what makes `alice` appear followed by blanks). `close(report)` is good practice, but files still open when a program ends are closed for you, so forgetting it does no harm. And because the program is Pascal on top of Lisp streams, the standard files `input` and `output` can be redirected with `:input` and `:output`, each of which accepts a file name, a pathname or a stream:

```lisp
(with-output-to-string (s)
  (pascal-execute "pr" :output s))
```

returns what the program printed as a string. This is how you test Pascal programs from Lisp test suites.

> **Gotcha.** Reading from the Listener, `eoln` is true at the end of each typed line but `eof` is never true. A program that reads "until end of input" must be given `:input` with a file or string stream.

### Remembering state between runs

By default every run starts with fresh variables. With `:save-environment t` the program's variables persist from one run to the next, and `:reload t` discards them:

```lisp
(pascal-compile-string "program counter; VAR n : integer;
  BEGIN IF n = 0 THEN n := 1 ELSE n := n + 1; writeln('run ', n:1) END.")
(pascal-execute "counter" :init-to-zero t :save-environment t)
(pascal-execute "counter" :init-to-zero t :save-environment t)
(pascal-execute "counter" :init-to-zero t :save-environment t :reload t)
```

```text
run 1
run 2
run 1
```

This is handy when you use a Pascal program as a little database that you drive interactively.

## Units: separate compilation

A program larger than a page wants to be split. The Tool Kit's answer is the **unit**, in two parts. The **unit specification** is the public interface: constants, types, variables and routine headings, ending with `END.` and no `BEGIN`. The **unit implementation** supplies the bodies, which do *not* repeat the parameter lists.

Let us build a stack unit and use it for a small RPN (reverse Polish) calculator.

```pascal
{-*- Mode: PASCAL; Dialect: ISO; Package: PASCAL-USER -*- }
UNIT_SPECIFICATION stacks;
TYPE stack = RECORD top : integer; items : ARRAY [1..100] OF integer END;
PROCEDURE init (VAR s : stack);
PROCEDURE push (VAR s : stack; x : integer);
FUNCTION pop (VAR s : stack) : integer;
FUNCTION isempty (VAR s : stack) : boolean;
END.
```

```pascal
{-*- Mode: PASCAL; Dialect: ISO; Package: PASCAL-USER -*- }
UNIT_IMPLEMENTATION stacks;
PROCEDURE init; BEGIN s.top := 0 END;
PROCEDURE push; BEGIN s.top := s.top + 1; s.items[s.top] := x END;
FUNCTION pop; BEGIN pop := s.items[s.top]; s.top := s.top - 1 END;
FUNCTION isempty; BEGIN isempty := s.top = 0 END;
END.
```

In the implementation, `init` and `push` use `s` and `x` without declaring them: the parameter lists come from the specification. A program names its units in a `using_units` clause immediately after its heading:

```pascal
{-*- Mode: PASCAL; Dialect: VS; Package: PASCAL-USER -*- }
PROGRAM rpn;
using_units stacks;
VAR s : stack; line : string; i, a, b, n : integer; c : char;
BEGIN
  init(s);
  readln(line);
  i := 1;
  WHILE i <= length(line) DO BEGIN
    c := line[i];
    IF (c >= '0') AND (c <= '9') THEN BEGIN
      n := 0;
      WHILE (i <= length(line)) AND (line[i] >= '0') AND (line[i] <= '9') DO BEGIN
        n := n * 10 + ord(line[i]) - ord('0'); i := i + 1 END;
      push(s, n)
    END ELSE BEGIN
      IF c <> ' ' THEN BEGIN
        b := pop(s); a := pop(s);
        CASE c OF
          '+': push(s, a + b);
          '-': push(s, a - b);
          '*': push(s, a * b);
          '/': push(s, a DIV b)
        END
      END;
      i := i + 1
    END
  END;
  writeln('= ', pop(s):1)
END.
```

This program is written in Pascal/VS so that it can use `string` and `length`; the unit it uses is in ISO Pascal, and that is fine, since dialects mix freely. The order of compilation matters: specification first, then implementation, then the program.

```lisp
(pascal-load-file "/tmp/ngwork/ch18/stacks-spec.pas")
(pascal-load-file "/tmp/ngwork/ch18/stacks-impl.pas")
(pascal-load-file "/tmp/ngwork/ch18/rpn.pas")
(pascal-execute "rpn" :input (make-string-input-stream (format nil "3 4 + 2 *~%")))
(pascal-execute "rpn" :input (make-string-input-stream (format nil "100 7 / 2 3 * -~%")))
```

```text
= 14
= 8
```

(100 div 7 is 14, minus 6 is 8; the program uses integer division.) You can ask the system about the relationships:

```lisp
(pascal-units-depended-on 'pascal-user::rpn)     ; => ("STACKS")
(pascal-dependent-units  'pascal-user::stacks)   ; => ("RPN")
```

In the editor the same information is behind `M-x show units depended on` and `M-x show dependent units`.

Names in a unit follow the same convention as programs: the routine `push` of unit `stacks` is the Lisp function `PUSH<-STACKS`, and its variables are `V<-STACKS`. If you list them you see the routines and also the type name:

```text
(PASCAL-USER::INIT<-STACKS PASCAL-USER::ISEMPTY<-STACKS PASCAL-USER::POP<-STACKS
 PASCAL-USER::PUSH<-STACKS PASCAL-USER::STACK PASCAL-USER::STACKS)
```

> **Gotcha.** `VAR` parameters are passed as a reference object (a getter and setter pair), not as the value, so a Lisp program cannot call `push<-stacks` by handing it a record directly. For routines that Lisp should call, use value parameters and functions. `VAR` parameters are for Pascal-to-Pascal calls.

### Systems of Pascal files: `def-program`

When a program grows to several files, record the structure once with `def-program`. It expands into a `defsystem`, so `load-system`, `compile-system` and the `:Load System` and `:Compile System` commands all work, and only files that changed are recompiled. For the RPN calculator, with the three files in one directory:

```lisp
(pascal:def-program rpnsys
    (:default-pathname "/tmp/ngwork/ch18/sys/" :default-package "PASCAL-USER")
  (:using "stacks-spec" "stacks-impl" "rpn"))

(load-system 'rpnsys)
```

```text
; Loading /tmp/ngwork/ch18/sys/stacks-spec.pas
; Loading /tmp/ngwork/ch18/sys/stacks-impl.pas
; Loading /tmp/ngwork/ch18/sys/rpn.pas
; RPNSYS is loaded
```

`(:using spec-files files...)` says that the first file or files contain unit specifications which the rest use, so they are loaded first; `:using` forms nest for deeper dependency chains. A file name without a type is searched as `.pas`, `.pascal`, `.p` and then `.lisp`, so a system can mix Pascal and Lisp files. Pascal files whose attribute line has no `Package:` are compiled into `:default-package`.

The `pascal:` prefix is the `PASCAL` package, which holds the names that Genera's Tool Kit used (`pascal:execute`, `pascal:xqt`, `pascal:def-program`, `pascal:*pascal-init-to-zero*` and others), so that old Symbolics code reads correctly.

To distribute compiled code, `pascal-compile-file` writes a `.nfasl` file, which `load` brings in later without the source. The file records the text of any unit specifications so that loading it into a fresh world rebuilds them.

### Packages

Pascal names live in Lisp packages, so two programs both called `primes` can coexist. The default package is `PASCAL-USER`, which deliberately inherits nothing from Lisp, so a Pascal variable called `list` or `length` never clashes with a Lisp function. To create another one:

```lisp
(package-declare-with-no-superiors "PAYROLL")
```

and name it in the attribute list (`Package: PAYROLL`) or with `M-x set package`. Inside the package a main program `p` is the symbol `P`; its first-level routine `f` is `F<-P`; its variable `x` is `X<-P`.

## Objects: classes, generic functions and methods

Standard Pascal has no objects. The Tool Kit adds them through the directive `%include clos`, which reads no file. It makes `class`, `generic`, `method`, `inherited`, `is` and `as` reserved words from that line on, and predeclares the type `object` and the function `classname`. A program without the line may still use those words as names.

The objects *are* CLOS objects. A Pascal class is a Lisp class, a Pascal generic function is a Lisp generic function, and a Pascal method is a Lisp method. That is why the Inspector shows them like any other instance, and why Lisp can add subclasses and methods.

The bundled example is `examples/pascal/shapes.pas`; here is a trimmed version, in Pascal/VS because it uses `string`:

```pascal
%include clos
PROGRAM shapes;
TYPE
  shape  = CLASS name : string := 'shape' END;    { a field may have an initial value }
  circle = CLASS (shape) r : real := 1.0 END;     { circle inherits from shape }
  rect   = CLASS (shape) w, h : real END;
  square = CLASS (rect) END;

GENERIC FUNCTION  area (s : shape) : real;       { declare the generic function first }
GENERIC PROCEDURE describe (s : shape);
GENERIC FUNCTION  meet (a, b : shape) : string;  { chosen by both arguments }

METHOD FUNCTION area (c : circle) : real;
BEGIN area := 3.14159265 * c.r * c.r END;
METHOD FUNCTION area (r : rect) : real;
BEGIN area := r.w * r.h END;

METHOD PROCEDURE describe (s : shape);
BEGIN writeln(s.name:8, classname(s):8, '  area ', area(s):7:3) END;
METHOD PROCEDURE describe (s : square); AROUND;
BEGIN
  IF s.w <> s.h THEN write('(not really square) ');
  inherited
END;

METHOD FUNCTION meet (a, b : shape) : string;          BEGIN meet := 'pass by' END;
METHOD FUNCTION meet (a : circle; b : rect) : string;  BEGIN meet := 'rolls off' END;
METHOD FUNCTION meet (a, b : rect) : string;           BEGIN meet := 'stack up' END;
...
```

Running the full example (compiled from `examples/pascal/shapes.pas`) prints:

```text
   wheel  circle  area   0.785
    door    rect  area   1.800
    tile  square  area   0.090
    coin  circle  area   3.142
a wheel meeting a door rolls off; a door meeting a tile they stack up
(not really square)     tile  square  area   0.120
```

The constructs:

| Construct | Meaning |
|---|---|
| `T = CLASS fields END` | A class, declared in a `TYPE` section. Fields look like record fields; each may have an initial value, `r : real := 1.0`. |
| `T = CLASS (S1, S2) fields END` | A class with superclasses; more than one is allowed. Redeclaring an inherited field changes its initial value but not its type. |
| `T = CLASS;` | A forward declaration, to be completed later in the same `TYPE` section. |
| `GENERIC FUNCTION f (params) : T;` | Declares a generic function: the parameters and result that every method must agree with. Also `GENERIC PROCEDURE`. |
| `METHOD FUNCTION f (params) : T; block;` | A method. A value parameter of a class type may name a subclass, and the method is chosen by the classes of *all* such arguments. |
| `METHOD PROCEDURE p (params); BEFORE; block;` | A qualified method: also `AFTER` and `AROUND`. They combine as CLOS standard method combination does. |
| `inherited`, `inherited(a, b)` | In a primary or `AROUND` method: call the next method, with the method's own arguments or new ones. |
| `new(c)`, `c := new(circle)` | Create an object with fields at their initial values. |
| `x IS circle` | True if the object `x` is a `circle` or an instance of a subclass. |
| `x AS circle` | `x` converted to `circle`, checked at run time (`nil` stays `nil`). |
| `classname(x)` | The name of `x`'s class, as a string. |

**Objects are references,** as in Object Pascal. A variable of a class type holds an object or `nil`; assignment and value parameters share the object; `c.r` (or `WITH c DO`) reaches the fields; objects are never disposed of, the garbage collector reclaims them. A class converts implicitly to its superclasses, to `object` and to `lispobject`; going the other way, to a subclass, needs `AS`.

### Method combination in a smaller example

BEFORE, AFTER and AROUND methods are best seen working. Here is a small account hierarchy:

```lisp
(pascal-compile-string "%include clos
program ba;
TYPE acct = CLASS bal : integer := 0 END; sav = CLASS (acct) END;
GENERIC PROCEDURE deposit (a : acct; n : integer);
METHOD PROCEDURE deposit (a : acct; n : integer); BEGIN a.bal := a.bal + n END;
METHOD PROCEDURE deposit (a : acct; n : integer); BEFORE;
  BEGIN writeln('depositing ', n:1) END;
METHOD PROCEDURE deposit (a : sav; n : integer); AFTER;
  BEGIN writeln('savings now ', a.bal:1) END;
VAR s : sav; a : acct;
BEGIN
  s := new(sav); deposit(s, 50); a := s;
  IF a IS sav THEN writeln('is sav: ', classname(a))
END." :dialect :vs)
(pascal-execute "ba")
```

```text
depositing 50
savings now 50
is sav: sav
```

The order is the CLOS order: the `BEFORE` method, then the primary method, then the `AFTER` method for the most specific class. `BEFORE` and `AFTER` methods are procedures even when the generic function is a function, and their results do not affect the call.

### Checks that name the problem

Object errors give the same Pascal-level messages as the rest of the language. A bad `AS` conversion:

```text
Error: s as circle: the object is a rect, not a circle
  (in Pascal routine asfail, line 5)
```

and a field with no initial value, read before it was assigned:

```text
Error: p.y is used before it has been given a value
  (in Pascal routine fu, line 5)
```

A field of `nil` and a call for which no method applies are errors too.

### Seen from Lisp

Because the classes are real CLOS classes, Lisp can use them. For the `shapes` program, the class `circle` is the Lisp class `PASCAL-USER::CIRCLE`, its field `r` is the slot `R` with initarg `:R`, and the generic function `area` is `AREA<-SHAPES`:

```lisp
(let ((c (make-instance 'pascal-user::circle :r 2.0d0 :name "big")))
  (print (pascal-user::area<-shapes c))
  (print (slot-value c 'pascal-user::r)))
;; Lisp can add methods to a Pascal generic function:
(defmethod pascal-user::area<-shapes ((x (eql 42))) 42)
(print (pascal-user::area<-shapes 42))
(print (pascal-user::meet<-shapes (make-instance 'pascal-user::circle)
                                  (make-instance 'pascal-user::square)))
```

```text
12.5663706
2.0
42
"rolls off"
```

The last call shows multiple dispatch crossing the language boundary: a `circle` and a `square` (a subclass of `rect`) select the `circle`/`rect` method.

> **Tip.** Class names are global in their package, so two programs in one package should not declare different classes of the same name. Put classes and generic functions shared by several programs in a unit specification, and their methods in the unit implementation or the programs that use them. Compiling a single method in the editor replaces just that method.

## Pascal and Lisp together

### Calling Lisp from Pascal

The type **`lispobject`** holds any Lisp object. Its values can only be assigned, passed as arguments and written; they cannot be compared or computed with. The routine directive **`lisp`**, which looks like `forward`, says that a routine's body is a Lisp function:

```pascal
FUNCTION length (list : lispobject) : integer; lisp 'global:length';
```

The string names the Lisp function; `global:`, `lisp:` and `cl:` all mean `COMMON-LISP`, and `user:` and `cl-user:` mean `COMMON-LISP-USER`. Arguments are passed by value, even for `var` parameters: numbers, characters and booleans as themselves, arrays and records as their vectors, a packed array of characters as a string. A function's result is taken as its declared type; for `boolean`, any non-`NIL` value is true.

Here is the manual's `revarray` example, which builds a list in Lisp, and then three more functions that bring real Lisp library functions into a Pascal program:

```lisp
(defun vector-to-list (v) (coerce v 'list))
(pascal-compile-string "PROGRAM revarray;
TYPE intarray = ARRAY [1..10] OF integer;
VAR a : intarray; list : lispobject; i : integer;
  FUNCTION reverse (list : lispobject) : lispobject; lisp 'global:reverse';
  FUNCTION listarray (VAR arr : intarray) : lispobject; lisp 'cl-user::vector-to-list';
BEGIN
  FOR i := 1 TO 10 DO a[i] := i;
  list := reverse(listarray(a));
  writeln(list)
END.")
(pascal-execute "revarray")
```

```text
(10 9 8 7 6 5 4 3 2 1)
```

```lisp
(defun nthprime-lisp (n)
  (let ((c 0) (k 1))
    (loop (incf k)
          (when (loop for d from 2 to (isqrt k) never (zerop (mod k d))) (incf c))
          (when (= c n) (return k)))))

(pascal-compile-string "program callback;
VAR i : integer;
  FUNCTION nthprime (n : integer) : integer; lisp 'cl-user::nthprime-lisp';
  FUNCTION expt (b, e : integer) : integer; lisp 'global:expt';
  FUNCTION cosh (x : real) : real; lisp 'global:cosh';
BEGIN
  FOR i := 1 TO 5 DO write(nthprime(i):4);
  writeln;
  writeln(expt(2, 100):1);
  writeln(cosh(1.0):10:6)
END.")
(pascal-execute "callback")
```

```text
   2   3   5   7  11
1267650600228229401496703205376
  1.543081
```

Two lessons. First, a Pascal program can use any Lisp function as long as you declare a Pascal signature for it; this gives Pascal `cosh`, `expt` with huge results, and every other part of the system, including the statistics and bioinformatics libraries. Second, the declared type matters: `expt(2, 100)` returns a 31-digit integer, and it prints correctly because Pascal integers have no limit.

### Calling Pascal from Lisp

A main program is run with `pascal-execute`, which you can call from any Lisp function:

```lisp
(defun callwrites (file) (pascal-execute 'pascal-user::writeones :output file))
```

A first-level *routine* of a program is the Lisp function `ROUTINE<-PROGRAM`, called with its ordinary arguments. Reals are passed as ordinary Lisp floats. Define some routines (note a program with an empty body only defines routines):

```lisp
(pascal-compile-string "program mathx;
FUNCTION gcd(a, b : integer) : integer;
BEGIN WHILE b <> 0 DO BEGIN gcd := b; b := a MOD b; a := gcd END; gcd := a END;
FUNCTION fib(n : integer) : integer;
BEGIN IF n < 2 THEN fib := n ELSE fib := fib(n-1) + fib(n-2) END;
FUNCTION power(x : real; n : integer) : real;
VAR r : real; i : integer;
BEGIN r := 1.0; FOR i := 1 TO n DO r := r * x; power := r END;
BEGIN END.")

(list (pascal-user::gcd<-mathx 1071 462)
      (pascal-user::fib<-mathx 20)
      (pascal-user::power<-mathx 1.5d0 10))
```

```text
(21 6765 57.6650390625)
```

Since these are Lisp functions you can map over them, trace them, time them, or call them from the statistics library.

> **Note.** A routine that uses the program's *variables* or its standard files must run inside `pascal-execute`; outside it the variables are undefined and `output` is Lisp's `*standard-output*`. Pure functions such as the ones above are safe to call directly.

## A numeric program: Simpson's rule

The last program of the chapter uses procedural parameters, a conformant array parameter, and `var` parameters. A procedural parameter is a function name passed to another routine, which is ISO's way of doing higher-order programming; a conformant array parameter, `ARRAY [lo..hi : integer] OF real`, accepts any array of reals whatever its bounds.

```lisp
(pascal-compile-string "program numeric;
TYPE vec = ARRAY [1..8] OF real;
VAR v : vec; w : ARRAY [0..3] OF real; i : integer;
  FUNCTION f (x : real) : real; BEGIN f := x * x END;
  FUNCTION sine (x : real) : real; BEGIN sine := sin(x) END;
  FUNCTION simpson (FUNCTION g (x : real) : real; a, b : real; n : integer) : real;
  VAR h, s : real; k : integer;
  BEGIN
    h := (b - a) / n; s := g(a) + g(b);
    FOR k := 1 TO n - 1 DO
      IF odd(k) THEN s := s + 4 * g(a + k * h) ELSE s := s + 2 * g(a + k * h);
    simpson := s * h / 3
  END;
  FUNCTION mean (VAR x : ARRAY [lo..hi : integer] OF real) : real;
  VAR k : integer; s : real;
  BEGIN s := 0; FOR k := lo TO hi DO s := s + x[k]; mean := s / (hi - lo + 1) END;
  PROCEDURE swap (VAR a, b : real); VAR t : real; BEGIN t := a; a := b; b := t END;
BEGIN
  writeln(simpson(f, 0.0, 3.0, 100):10:6);
  writeln(simpson(sine, 0.0, 3.14159265358979, 100):10:6);
  FOR i := 1 TO 8 DO v[i] := i;
  FOR i := 0 TO 3 DO w[i] := i * 10;
  writeln(mean(v):6:2, mean(w):8:2);
  swap(v[1], v[8]); writeln(v[1]:4:0, v[8]:4:0)
END.")
(pascal-execute "numeric")
```

```text
  9.000000
  2.000000
  4.50   15.00
  8.  1.
```

The integral of x squared from 0 to 3 is 9, and of sin from 0 to pi is 2, so Simpson's rule is doing its job. `mean(v)` is applied to an array indexed 1..8 and `mean(w)` to one indexed 0..3: the conformant parameter receives the bounds as extra hidden arguments. And `swap(v[1], v[8])` passes array elements by reference, so after the call the first element is 8 and the last is 1. (`:4:0` prints a real in four characters with no decimals, which leaves the trailing point you see.)

A few more standard-library exercises of the same program family: a linked list kept in sorted order, a set of characters, and a `case` with ranges and `otherwise`:

```lisp
(pascal-compile-string "program lists;
TYPE link = ^node; node = RECORD key : integer; next : link END;
     vowels = SET OF char;
VAR head, p : link; i : integer; v : vowels; c : char; nv : integer;
  PROCEDURE insert (VAR h : link; k : integer);
  VAR q : link;
  BEGIN
    IF (h = NIL) OR (k < h^.key) THEN BEGIN new(q); q^.key := k; q^.next := h; h := q END
    ELSE insert(h^.next, k)
  END;
  FUNCTION classify (n : integer) : integer;
  BEGIN
    CASE n OF
      1, 2, 3 : classify := 1;
      4..9 : classify := 2;
      OTHERWISE classify := 3
    END
  END;
BEGIN
  head := NIL;
  FOR i := 1 TO 5 DO insert(head, (i * 7) MOD 11);
  p := head;
  WHILE p <> NIL DO BEGIN write(p^.key:3); p := p^.next END;
  writeln;
  v := ['a', 'e', 'i', 'o', 'u'];
  nv := 0;
  FOR c := 'a' TO 'z' DO IF c IN v THEN nv := nv + 1;
  writeln(nv:1, ' vowels; classify 2,6,40 = ', classify(2):1, classify(6):1, classify(40):1)
END.")
(pascal-execute "lists")
```

```text
  2  3  6  7 10
5 vowels; classify 2,6,40 = 123
```

Passing `VAR h : link` down a recursive `insert` lets the procedure rewrite whichever pointer in the chain needs to change, the classic Pascal idiom.

## Implementation notes for the curious

How are Pascal values represented? Pascal arrays are simple vectors indexed from zero (the compiler subtracts the lower bound after a range check; multi-dimensional arrays are vectors of vectors). Records are simple vectors with the type name in element 0, which is what lets typed files print and read them back. A pointer is a box holding the pointed-to value, and `dispose` marks the box so that a dangling pointer is detected. Enumerations are their ordinal numbers, though `write` prints the name. Sets are integers used as bit masks.

| Pascal type | Lisp representation |
|---|---|
| `integer` | Lisp integers of any size |
| `real`, `shortreal` | IEEE doubles (about 2.2e-308 to 1.8e308) |
| `char` | Lisp characters; `ord` is the code point |
| `boolean` | `T` and `NIL` |
| `set of ...` | Integer bit mask, unbounded |
| arrays, records | Simple vectors |
| pointers | Boxes |
| `lispobject` | Any Lisp object |

Var parameters are references (a getter and setter pair) built so that the container and subscripts of the actual parameter are evaluated only once; procedural parameters are function objects; nested routines are local functions of their parent and close over its variables; `goto` becomes `go` inside a `tagbody`.

## What is not there

The Tool Kit is a compiler for working inside NeoGenera, not a replacement for a production Pascal. Not implemented: Pascal/VS separate compilation (`def`, `ref`, `segment`, `static`, `space`), the routine directives `external`, `fortran`, `main` and `reentrant`, the routines `parms`, `pdsin`, `pdsout`, `retcode`, `token`, `seek` and `update`, and `%` directives other than `%include`. There is no source-level display of Pascal frames in the debugger: errors give routine and line, and the backtrace shows the Lisp functions. `shortreal` has double precision, and sets are unbounded where Genera's held 256 members. The parameters `:stack-size`, `:trap-underflow` and `:use-abort-mode` of `pascal-execute` are accepted and ignored for compatibility.

## Exercises

1. **Factorials and digits.** Write a Pascal program that reads an integer *n* and prints *n*! and the sum of its digits. Run `n = 100` and check the digit sum from Lisp, for instance with `(reduce #'+ (map 'list #'digit-char-p (princ-to-string (reduce #'* (loop for i from 1 to 100 collect i)))))`. Why does the Pascal version need no special big-number library?
2. **Catch the bug.** Take the `uninit` program from this chapter and fix it two ways: by initialising `total`, and by running it with `:init-to-zero t`. Then change the loop bound so that it subscripts an array one past the end, and confirm that the error message gives the right line.
3. **Extend the unit.** Add a function `peek` to `stacks` that returns the top element without removing it, and a function `depth`. Remember to change both specification and implementation, recompile in order, and add the operators `d` (duplicate) and `s` (swap) to `rpn`. Then declare the three files in a `def-program` and use `compile-system`.
4. **Classes.** Add a `triangle` class (fields `base` and `height`) to `shapes.pas`, with its `area` method, and an `AFTER` method on `describe` that prints a line only for triangles. From Lisp, create a triangle with `make-instance` and call `area<-shapes` on it.
5. **Borrowing from Lisp.** Declare in a Pascal program a `lisp` routine for `gcd` (`'global:gcd'`) and a second for `isqrt`, and use them to print every Pythagorean triple with hypotenuse under 50. Compare timing with a pure Pascal version.

## Where next

The next chapter turns to the C Tool Kit, which uses the same compile-to-Lisp strategy for a very different language, with the same run-time-checking philosophy but fixed-size integers. For the full reference to everything in this chapter, including the complete list of editor commands, read the built-in manual with `:doc pascal-manual`; the design notes (`docs/design/pascal.md`) describe the compiler's phases for those who want to extend it.
