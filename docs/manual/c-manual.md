# The C Tool Kit

The C Tool Kit lets you write, compile, run and debug C programs inside NeoGenera, as the Symbolics C Tool Kit did on
Genera. C here is not a separate world: the compiler translates C into Lisp, which the system compiler then compiles like
any other Lisp, so a C function is a Lisp function, C and Lisp code can call each other, and a C program runs in the
Listener with the debugger at hand.

The Tool Kit has these parts:

* a compiler for **ANSI C** (C89/C90) with a few later additions: `//` comments, declarations mixed with statements and
  in `for` loops, `long long`, `_Bool` and `<stdbool.h>`, `inline`, designated initializers, compound literals and
  variadic macros;
* a full **preprocessor**: `#define` with `#` and `##`, `#include`, `#if`/`#ifdef`/`#elif`, `#error`, `#pragma`;
* the **standard library** with its headers: `<stdio.h>`, `<stdlib.h>`, `<string.h>`, `<ctype.h>`, `<math.h>`,
  `<stdarg.h>`, `<limits.h>`, `<float.h>`, `<stddef.h>`, `<stdint.h>`, `<stdbool.h>`, `<assert.h>`, `<errno.h>`,
  `<time.h>` and `<iso646.h>`, plus `<lisp.h>` for calling Lisp;
* **objects**, after `#include <clos.h>`: classes, generic functions and methods in a C-like syntax, compiled into CLOS;
* **run-time checks** on every pointer and array access, on memory from `malloc`, and on variables read before they are
  given a value: the errors C leaves undefined are reported where they happen;
* **C mode** in the editor: colouring, indentation, bracket matching, motion by function, syntax-error finding, and
  compiling the function at the cursor;
* `c-execute` and the `:Execute C Program` command for running programs.

## How it differs from a conventional C

| Elsewhere | In NeoGenera |
|---|---|
| You compile whole files and link them. | You compile one function at a time if you like (`C-c C-c` in the editor); the rest stays as it was. |
| A link step builds an executable. | Compiled functions are in the world at once; run `main` as often as you like, each run starting with fresh static variables. |
| Running off the end of an array corrupts memory. | It is an error that names the array, the index, the function and the line. |
| A dangling pointer, a double `free`, a null pointer: a crash, or worse, nothing. | Each is an error at the faulty access. |
| An uninitialised variable holds garbage. | Reading it is an error that names it. |
| Errors stop the program. | Errors enter the debugger with the program's state intact. |
| C and Lisp live in different processes. | A C function is a Lisp function; `#pragma lisp` and `<lisp.h>` call Lisp from C. |

## Using the Tool Kit for the first time

(In the documentation viewer, clicking any C example in this manual copies it; `C-y` pastes it in the editor.)

Open the editor on a new file whose name ends in `.c` (`:edit hello.c`, or `C-x C-f` in the editor). The mode line shows
**(C)**. Type the program, ending lines with `C-j` to have the next one indented:

```c
#include <stdio.h>

int main(void)
{
    char name[40];
    printf("What is your name? ");
    if (scanf("%39s", name) == 1)
        printf("Hello, %s!\n", name);
    return 0;
}
```

`C-c C-e` compiles the buffer and runs `main` in the Listener, where the program's prompt appears and you type its input.
Compile errors are listed in the echo area; `C-.` visits them one by one. Run the program again with `C-c C-x` or, in the
Listener, `:Execute C Program`. From Lisp:

```lisp
(c-load-file "hello.c")
(c-execute :input (make-string-input-stream "Ada"))
```

## The language

Everything of C89 is here: all the operators, `struct`, `union` (with bit-fields), `enum`, `typedef`, arrays of any
dimension, pointers to anything (functions included), `static` and `extern`, old-style (K&R) function definitions and
calls of undeclared functions (with a warning), `switch` with fall-through, `goto`, and variadic functions with
`<stdarg.h>`. From later standards and compilers: `//` comments, declarations after statements and in the first clause of
`for`, `long long`, `_Bool`, `inline` and `restrict` (accepted), designated initializers (`.x = 1`, `[3] = 4`), compound
literals, `__func__`, variadic macros with `__VA_ARGS__` (and `, ## __VA_ARGS__`), `case 1 ... 5:` ranges, and `$` in
identifiers.

`setjmp` and `longjmp` work for the usual uses: `setjmp` may be called as an expression statement, in a declaration's
initializer (`int r = setjmp(env);`), or in the condition of an `if`, `switch`, `while`, `do` or `for`. The statement and
the rest of its block are re-run when `longjmp` returns to it, so locals keep the values they had at the `longjmp`; calling
`longjmp` after the function that called `setjmp` has returned is a run-time error. `signal` and `raise` run handlers
synchronously; nothing in a running program raises a signal by itself (a run-time error is a `c-runtime-error`).

Not supported: variable-length arrays, `goto` into a block that does not contain the `goto`,
a `case` label inside a nested statement of its `switch` (Duff's device), and anonymous struct members.

## How C data is represented

C's data is Lisp data, which is what makes the checks possible:

* integers are Lisp integers kept in the range of their type: unsigned arithmetic wraps, as C says, and so does signed
  arithmetic (two's complement), so `INT_MAX + 1` is `INT_MIN`; floating values are double floats, and `float` values
  are rounded to single precision when they are stored;
* every object a pointer can point into is a Lisp vector: an array is a vector of its elements, a struct a vector of its
  members, and a variable whose address is taken lives in a one-element vector. A pointer is the vector and an index, so
  pointer arithmetic is checked against the object it points into. The null pointer is `NIL`; a function pointer is the
  function's symbol;
* an object keeps the type it was made with. Memory from `malloc` takes the type of the first pointer it is used as
  (`int *p = malloc(10 * sizeof *p)` makes ten ints), and reading an int through a `char *` gives the whole int: there
  are no bytes to reinterpret. Unions hold one value per member, so reading a member other than the one last stored is
  reported as reading an unset value.

The sizes are those of an LP64 machine: `char` 1 (signed), `short` 2, `int` 4, `long`, `long long` and pointers 8,
`float` 4, `double` and `long double` 8; structs are laid out with the usual alignment, so `sizeof` and `offsetof` give the
values C programs expect.

## The run-time checks

These errors are found where they happen, with the function and line:

| Error | Example |
|---|---|
| Subscript or pointer outside its object | `a[10]` of `int a[10]`; `p + 11` |
| Null, uninitialised or freed pointer | `*p` with `p == NULL`; a use after `free(p)` |
| `free` of memory not from `malloc`, or freed twice | |
| Comparison or subtraction of pointers into different objects | `p < q` |
| A variable, element or member read before it is given a value | `int x; return x;` |
| Division by zero, a shift by more than the width | `5 / 0`, `1 << 40` |
| A floating value out of the range of the integer it is converted to | `(int) 1e20` |
| A string without its terminating null, a buffer too small | `strcpy(buf, s)` |
| A `printf` or `scanf` argument of the wrong kind, or missing | `printf("%d", 3.5)` |
| A call through a null function pointer | |
| A domain error in the math library | `sqrt(-1)` |
| A failed `assert` | |

Variables with static storage start at zero, as C says. Three variables control the checks (bind them around a
compilation):

| Variable | Default | |
|---|---|---|
| `*c-check-uninitialized*` | `t` | Check reads of local variables for values never assigned |
| `*c-integers*` | `:generic` | `:generic` does integer arithmetic with the generic Lisp operations (bignum intermediates, so `long` wraps exactly modulo 2^64). `:fixnum` is an opt-in speed mode: integer locals and parameters are declared (`int`, `short`, `char`: their exact range; `long` and `long long`: fixnum), start at 0 and are not checked for "uninitialised", and `+ - *` on 64-bit types use fixnum instructions. `int` and smaller behave exactly as in generic mode; `long` wraps modulo 2^61 instead of 2^64 and a value outside the fixnum range signals a type error. About 5-15% faster on integer loops, slower on call-heavy code (see bench/compare). Set it per compilation: `(let ((*c-integers* :fixnum)) (c-load-file "x.c"))` |
| `*c-debug-info*` | `t` | Record the function and line being executed (for error messages); off, code is faster |
| `*c-init-locals-to-zero*` | `nil` | Start local variables without an initializer at zero |

## The library

The headers are C text, so programs are checked against real prototypes. The functions:

* **stdio.h**: `printf`, `fprintf`, `sprintf`, `snprintf`, the `v` versions, `scanf`, `fscanf`, `sscanf` (every
  conversion and flag, `%[...]` sets, `*` widths), `puts`, `fputs`, `putchar`, `fputc`, `putc`, `getchar`, `fgetc`, `getc`,
  `ungetc`, `fgets`, `fopen` (modes `r`, `w`, `a`, with `b` and `+`), `fclose`, `fflush`, `feof`, `ferror`, `clearerr`,
  `fread`, `fwrite`, `fseek`, `ftell`, `rewind`, `remove`, `rename`, `perror`, `setvbuf`, `setbuf`; `stdin`, `stdout`,
  `stderr`;
* **stdlib.h**: `malloc`, `calloc`, `realloc`, `free`, `atoi`, `atol`, `atoll`, `atof`, `strtol`, `strtoul`, `strtoll`,
  `strtoull`, `strtod`, `strtof`, `abs`, `labs`, `llabs`, `div`, `ldiv`, `rand`, `srand`, `qsort`, `bsearch`, `exit`,
  `atexit`, `abort`, `getenv` (`system` returns -1);
* **string.h**: `strlen`, `strcpy`, `strncpy`, `strcat`, `strncat`, `strcmp`, `strncmp`, `strcasecmp`, `strcoll`, `strchr`,
  `strrchr`, `strstr`, `strspn`, `strcspn`, `strpbrk`, `strtok`, `strdup`, `strerror`, `memcpy`, `memmove`, `memset`,
  `memcmp`, `memchr`;
* **ctype.h**: the `is` functions and `toupper`, `tolower`;
* **math.h**: `sqrt`, `exp`, `log`, `log10`, `log2`, `pow`, the trigonometric and hyperbolic functions, `atan2`, `floor`,
  `ceil`, `trunc`, `round`, `fabs`, `fmod`, `hypot`, `cbrt`, `ldexp`, `frexp`, `modf`, `fmax`, `fmin`, some `f` versions,
  and `M_PI`, `M_E`, `HUGE_VAL`;
* **time.h**: `time`, `clock`, `difftime`, `struct tm`, `gmtime`, `localtime`, `mktime`, `asctime`, `ctime` and `strftime`
  (every conversion of C99 but the `%E` and `%O` modifiers, which are accepted and ignored; `%Z` is `UTC` or `UTC+h`
  because the system has no zone names). Each call of `gmtime` or `localtime` returns a new `struct tm`, not one static
  one. Local time is the Lisp system's time zone;
* **setjmp.h** and **signal.h**: `setjmp`, `longjmp`, `signal`, `raise`, `SIG_DFL`, `SIG_IGN`, `SIG_ERR`;
* **locale.h**: `setlocale` (only the `"C"` locale, also called `""` and `"POSIX"`);
* also in stdio.h: `tmpfile` (deleted when closed), `tmpnam`, `freopen`, `fgetpos` and `fsetpos`.

Characters are bytes. Text written to a Lisp stream is decoded from UTF-8 and text read is encoded, so `"ünï"` is six
chars long and prints as it should. Files are character streams: `fwrite` writes the elements of a char array as bytes
and other elements one per line in a form `fread` reads back, so binary files are portable only between NeoGenera
programs. `malloc` gives at most `*c-max-malloc*` bytes (64 MB) at once; a larger request returns `NULL`.

## Packages and translation units

C code is compiled into a package: `C-USER` unless the file's attribute list, on its first line, names another:

```c
/* -*- Mode: C; Package: GRAPHICS -*- */
```

A function with external linkage named `f` becomes the Lisp function `|f|` in that package (C is case-sensitive); a
`static` function becomes `|f<-file|`, so two files can each have their own. Variables with static storage are special
variables named the same way. Files compiled into one package are linked together, as the files of one program are:
`extern` declarations and calls refer to definitions in any of them, whenever those are compiled. Each package holds one
program, run by `c-execute :package`.

## C mode in the editor

Files ending in `.c` or `.h` are edited in C mode (`M-x c mode` in any buffer; with a numeric argument it writes the
attribute list too).

| Keys | |
|---|---|
| `TAB` | Indent the line, or every line of the region |
| `C-j` | End the line, indent the next, and report a syntax error in the line just ended |
| `C-M-a`, `C-M-e` | The start and end of the function definition (or declaration) |
| `C-M-h` | Mark the definition |
| `C-c C-c` | Compile the definitions in the region, or the definition at the cursor |
| `C-c C-b` | Compile the buffer |
| `C-c C-e` | Compile the buffer and run `main` in the Listener |
| `C-c C-x` | Run `main` in the Listener |
| `C-c C-w`, then `C-.` | Visit the compiler errors and warnings one by one |
| `C-c C-n`, `C-c C-p` | The next and previous syntax error |

C mode understands C: it parses the buffer as you work, and its commands act on statements, expressions and tokens.
It works on incomplete and incorrect programs, but the more correct the program, the more helpful it is. These keys are the
ones of Pascal mode (`:doc pascal-manual`), with the Genera keys in brackets:

| Keys | |
|---|---|
| `C-M-f`, `C-M-b` | Forward over the statement at or after point; back over the one before it [`c-m-F`, `c-m-B`] |
| `C-M-k`, `C-M-<backspace>` | Kill the statement after (before) point [`c-m-K`, `c-m-RUBOUT`]; one containing a syntax error is refused |
| `C-c k` | Kill the statement on this line (all of a `for`, `if` or compound statement) [`c-sh-K`] |
| `C-c f`, `C-c b` | Forward and backward over an expression: a bracket group, or a name with its calls, subscripts and `.` and `->` selections [`c-sh-F`, `c-sh-B`] |
| `C-c x`, `C-c X` | Kill the expression after (before) point [`c-sh-X`, `m-sh-X`] |
| `C-c t`, `C-c T` | Kill the token after (before) point [`c-sh-T`, `m-sh-T`] |
| `C-c C-t` | Replace the keyword before point by its template; elsewhere, the menu below [`END`] |
| `C-c C-q` | A menu of the constructs valid at point (statements inside a function, declarations outside); `RET` inserts one [`c-HELP`] |
| `M-TAB` | Complete the reserved word or library name before point, or refine the template item at point [`COMPLETE`] |
| `C-c /` | List the reserved words and library names that complete the name before point [`c-?`] |
| `C-c ]` | Insert what closes the innermost open `(`, `[` or `{` [`c-END`] |
| `C-M-n`, `C-M-p` | The next (previous) template item [`c-m-N`, `c-m-P`] |
| `SPC` at an item | Delete the template item |

**Templates.** `if` followed by `C-c C-t` gives

```
if (⊂expression⊃)
    ⊂statement⊃
⊂[ else statement ]⊃
```

with the cursor at the first **template item**. Typing at an item replaces it, `SPC` deletes it, `C-M-n` moves to the next,
and `M-TAB` refines it: `⊂statement⊃` becomes a menu of statements, `⊂[ else statement ]⊃` becomes an `else` with a statement.
An item in braces, `⊂{, enumerator}⊃`, may be repeated or omitted; one in brackets is optional. Keywords with templates are
`if`, `else`, `while`, `do`, `for`, `switch`, `case`, `default`, `return`, `break`, `continue`, `goto`, `function`,
`typedef`, `struct`, `union`, `enum`, `include`, `define` and the types `int`, `char`, `short`, `long`, `float`, `double` and
`unsigned`. An item is only text, so a file can hold them; the compiler reports each one left in a program (`The template
item ⊂statement⊃ has not been filled in`), and for the parser it stands for an identifier.

**Electric C mode** (`M-x electric c mode`, a minor mode shown as `ELECTRIC` on the mode line) writes a reserved word in
lower case when you finish typing it in another case (`INT` becomes `int`), outside comments and strings. C is
case-sensitive, so identifiers are never changed and reserved words can only be written in lower case: `M-x adjust face and
case` chooses `lower` or `leave` for the buffer, and `M-x format language region` applies it to the region or the current
definition. Because `If` or `Default` could be a name you chose, the mode is off until you turn it on. There are no fonts on
a terminal, so Genera's bold and italic faces are colours (reserved words, comments, strings, library functions and the
names being defined).

Indentation follows the braces, four columns a level (`*c-indent*`): `case` labels at the level of their `switch`, the
statement of an `if`, `for`, `while` or `else` without braces one level in, and the continuation of an argument list
under its first argument. Typing `{`, `}` or the `:` of a case label at the start of a line reindents it. The bracket
matching the one at the cursor is highlighted. `M-x set package` and `M-x update attribute list` edit the attribute list.

## Compiling

| Function | |
|---|---|
| `(c-compile-string source &key package file only-at)` | Compile C text into the world: `(values names errors warnings)` |
| `(c-load-file path)` | Compile a file into the world; an error lists the compile errors |
| `(c-compile-file path &key output-file load)` | Compile a file to a `.nfasl` file, loaded later with `load` |
| `(c-translate source &key package file only-at)` | The Lisp forms a source translates to, and its diagnostics |
| `(c-run-string source &rest options)` | Compile, then `c-execute` |

`#include "file"` looks in the including file's directory, then in the directories of `*c-include-path*`; `<file>` looks
at the standard headers first. `*c-predefined-macros*` is an alist of macros defined for every compilation.
Errors stop a compilation (nothing is defined); warnings do not. The diagnostics of the last compilation of each file or
buffer are kept: `c-compiler-warnings` returns them, `:Show C Warnings` lists them, and the editor's `C-.` visits them.
The Listener also has `:Compile C File` (or `:Compile C`) and `:Show C Functions`.

C files can be components of a system, so `load-system` and `compile-system` build programs of C and Lisp files,
compiling only the files that changed (give the `.c` type, since a name without one is a Lisp file):

```lisp
(defsystem life (:description "The game of Life")
  "board.c" "rules.c" "main.c" "display")
```

## Executing programs

```lisp
(c-execute :package "C-USER" :args '("-v" "data.txt") :input "data.txt" :output *standard-output*)
```

`c-execute` gives every variable with static storage its initial value, binds `stdin`, `stdout` and `stderr`, empties the
heap, calls `main` (with `argc` and `argv` made from `:args` when it takes them) and returns its value, or the value given
to `exit`. Functions registered with `atexit` run at the end. `:input` and `:output` are a stream or a file name; by
default the Listener, where the program's output appears and lines you type are its input. `:pathname-defaults` is the
directory that file names in `fopen` are relative to; `:function` runs a function other than `main`.

## Evaluating C, and looking at the C world

A line that begins with a comma, in the Listener, is C, as in the Genera C Listener. It may be an expression, whose value is
shown, a statement, which is run, or a declaration, which stays:

```
,1 + 2
3
,printf("hello, world\n");
hello, world
13
,int x = 5;
,x * 2
10
,struct pt { int a; int b; };
,struct pt p = {3, 4};
,p
{a = 3, b = 4}
```

The evaluation is compiled as the body of a function, in the C package `*c-default-package*` (`C-USER`), with the standard
headers, the functions and variables that the package's compiled files define, and the declarations made earlier. Variables
keep their values between evaluations (and memory from `malloc` lasts), so data structures can be built up a step at a time;
`typedef`s, `struct`s and `#define`s stay too. Restrictions, as in Genera: a function cannot be defined (put it in an editor
buffer or a file and compile it), and `atexit` has no effect. The Lisp function is `(c-eval "text" :package p)`, returning
`(values value type text)`; `:Evaluate C text` does the same as a comma.

| Command | |
|---|---|
| `:Find C Name substring [package [type]]` | The functions and variables whose names contain the substring (type: `all`, `function` or `variable`), with their types; C library names are included |
| `:Show C Callers function [package]` | The compiled C functions that call it |
| `:Edit C Definition function [package]` | Open the editor on its source (`M-.` on a name in C mode does the same, and finds a definition in the buffer first) |
| `:Kill C Definition function [package]` | Remove it from the world (`M-x kill c definition` removes the definition at point from the world and the buffer) |
| `:Describe C Type type` | Describe a type: `struct tm` lists its members with offsets and sizes |
| `:Create C Package name` | Make a package for C code |
| `:Show C Environment [package]` | The declarations the evaluator keeps and the functions and variables of the package |

What is known about functions, callers and sources comes from compiling: `c-compile-string` (so also the editor's compile
commands and `c-load-file`) records the type, the calls and the place of each function it defines, and a whole-file recompile
forgets what the file no longer defines. Code loaded from a compiled `.nfasl` file is not recorded.

## Errors and debugging

A run-time error is a `c-runtime-error` whose message names the C function and source line that were running:

```
Error: Read at index 10, outside the array of 10 elements
  (in C function smooth, line 23)
```

In the Listener it enters the debugger, where the backtrace shows the C functions (as `|smooth|`), forms are evaluated in
the context of the error, and `:abort` returns. A Lisp error inside a C program gets the C context too
(`c-error-original` is the original condition). Compile errors are `c-syntax-error`s with the file, line and column.

## Objects: classes, generic functions and methods

`#include <clos.h>` adds objects to C. They are CLOS objects: a class is a Lisp class, a generic function a Lisp generic
function and a method a Lisp method, so Lisp can make and use C's objects, add subclasses and methods of its own, and
the Inspector and debugger show them like any instance. The words `class`, `generic` and `method` are reserved only
after the include; a program without it may use them as names.

```c
#include <stdio.h>
#include <clos.h>

class shape { char *name = "shape"; };          /* a slot may have an initial value */
class circle : shape { double r = 1.0; };       /* circle inherits from shape */
class rect : shape { double w, h; };

generic double area(shape *s);                  /* declare the generic function first */
generic const char *meet(shape *a, shape *b);

method double area(circle *c) { return 3.14159265 * c->r * c->r; }
method double area(rect *r)   { return r->w * r->h; }
method const char *meet(shape *a, shape *b) { return "pass by"; }
method const char *meet(circle *a, rect *b) { return "rolls off"; }   /* chosen by both arguments */

int main(void) {
    shape *s = make(circle, .name = "wheel", .r = 0.5);
    printf("%s %g %s\n", s->name, area(s), meet(s, make(rect)));
    return 0;
}
```

| Construct | Meaning |
|---|---|
| `class C { T slot [= value]; ... };` | A class with slots; `C` becomes a type name, as in C++ |
| `class C : S1, S2 { ... };` | A class with superclasses (more than one is allowed); it inherits their slots |
| `class cat : pet { char *noise = "Meow!"; };` | Redeclaring an inherited slot gives it a new initial value in the subclass; it stays one slot, of the same type |
| `class C;` | Declares the class before its definition, for pointers to it |
| `generic T f(params);` | A generic function: its result type, and the parameter types every method must agree with |
| `method T f(params) { ... }` | A method: each parameter that is a pointer to a class may name a subclass of the generic function's class there, and the method is chosen by the classes of all such arguments (multiple dispatch) |
| `method before`, `after`, `around` | Qualified methods, combined as CLOS's standard method combination does: `around` methods wrap everything, `before` methods run most specific first, then the primary method, then `after` methods least specific first |
| `call_next_method()` | In a primary or `around` method: run the next method with the same arguments, or with new ones: `call_next_method(s, n + 1)` |
| `next_method_p()` | 1 when there is a next method |
| `make(C, .slot = value, ...)` | A new object of class `C`, a `C *`; slots not given take their initial values |
| `is_a(p, C)` | 1 when the object `p` is of class `C` or a subclass of it |
| `class_name(p)` | The name of the class of the object `p`, as a `char *` |
| `object` | A pointer to any object (the root class, `T` in Lisp); every object pointer converts to it |

**Objects are used through pointers.** An object lives in Lisp, not in C memory, so a variable, parameter, member or
result has the type `circle *`, never `circle`, and the pointer is the object itself. Slots are reached with `->` and are
places like any other: `c->r = 2`, `c->n++`, `c->pts[1].x = 5`. There is no pointer arithmetic on objects, no `&` of a
slot and no `sizeof` of a class. A struct or array slot is fresh for each object and copied on assignment, as a struct
member is.

**Conversions.** A pointer to a class converts to a pointer to any of its superclasses, to `object`, to `void *` and to
`lispobject`. The other way, to a subclass, needs a cast, `(circle *) s`, and the cast is checked when the program runs;
a conversion from `void *` or `lispobject` is checked the same way. Pointers to unrelated classes do not convert.

**Checks.** As with C variables, a slot read before it has a value (it has no initial value and `make` did not give
one) is an error naming it, and so are `->` on a null pointer, a failed cast, and a call for which no method applies:

```
The conversion to class circle *: the object is a rect, not a circle
  (in C function main, line 12)
```

**In Lisp**, a class `circle` is the Lisp class `|circle|` in the program's package, its slot `r` is the slot `|r|` with
the initarg `:|r|`, and the generic function `area` is `|area|`:

```lisp
(c-user::|area| (make-instance 'c-user::|circle| :|r| 2d0))      ; => 12.566370...
(defclass ring (c-user::|shape|) ())                             ; a Lisp subclass of a C class
(defmethod c-user::|area| ((x ring)) 0d0)                        ; called by C code that calls area
```

Classes and generic functions are usually declared in a header that every file using them includes; compiling a class
or a generic function again leaves its methods in place, so `C-c C-c` on one method in the editor replaces just that
method.

## Calling Lisp from C

`#pragma lisp` makes a C function call a Lisp function; give it a prototype so the arguments are converted:

```c
#include <stdio.h>
int fib(int n);
#pragma lisp fib "cl-user::lisp-fib"
int main(void) { printf("%d\n", fib(30)); return 0; }
```

`<lisp.h>` declares the type `lispobject`, which holds any Lisp object, and functions to make and take apart Lisp data:
`lisp_string`, `lisp_c_string`, `lisp_symbol`, `lisp_from_int`, `lisp_integer`, `lisp_from_double`, `lisp_double`,
`lisp_cons`, `lisp_car`, `lisp_cdr`, `lisp_nil`, `lisp_null`, `lisp_print`, and `lisp_call("package:name", args...)`, which
calls any Lisp function.

## Calling C from Lisp

A compiled C function is a Lisp function: integers and doubles pass as themselves; pointers are made with

| Function | |
|---|---|
| `(c-string "text")` | A fresh C string (a `char *`) holding the Lisp string |
| `(c-lisp-string p)` | The Lisp string a `char *` holds |
| `(c-array '(1 2 3) :type :int)` | A fresh C array (`:int`, `:long`, `:double` or `:char`): a pointer to its first element |
| `(c-array-elements p n)` | A list of the first `n` elements a pointer points to |

```lisp
(c-compile-string "int count_e(const char *s) { int n = 0; while (*s) if (*s++ == 'e') n++; return n; }")
(c-user::|count_e| (c-string "excellent"))      ; => 3
```

## Differences from the Genera Tool Kit

The Genera Tool Kit had its own Listener (the C Listener, with its command menus; here a comma starts C in the ordinary Listener), a C debugger with source-level stepping, and an interface to
Genera's flavors. Here C programs run in the ordinary Listener and debugger, and the interface to Lisp is `#pragma lisp`
and `<lisp.h>`, and objects are CLOS objects (`<clos.h>`). Integers are fixed-size, as in C, not unbounded as in the Pascal and FORTRAN Tool Kits.
