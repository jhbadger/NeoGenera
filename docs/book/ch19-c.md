# The C Tool Kit

*In this chapter you will learn how NeoGenera compiles ANSI C, what "checked C" means in practice, and how to build real programs with it: linked lists, function pointers, file processing, a recursive-descent calculator and a multi-file system. You will also see how C and Lisp call each other, how to use the Tool Kit's CLOS-based object extension, and how to evaluate C interactively from the Listener.*

## C that cannot corrupt memory

The C language is famous for what it leaves undefined: running off the end of an array, following a dangling pointer, reading an uninitialised variable, freeing something twice. On a conventional system each of these may crash, silently produce garbage, or (worst) appear to work. The C Tool Kit takes a different position. It compiles C to Lisp, exactly as the Pascal Tool Kit compiles Pascal, and because C's data become Lisp data, every one of those errors can be detected at the instant it happens and reported with the name of the function and the line of source.

This follows the Symbolics C Tool Kit for Genera. The consequences are the same as for Pascal:

* A C function is a Lisp function. A function `f` with external linkage is the Lisp function `|f|` in the package the file was compiled into (`C-USER` by default). You can call it from the Listener, trace it, and redefine it.
* Compiled code stays in the world. There is no link step and no executable. You run `main` as often as you like, and each run starts with fresh static variables.
* Programs run in the ordinary Listener with the ordinary debugger. An error enters the debugger with the program's state intact.

One difference from the Pascal chapter is worth stating at once: C integers in NeoGenera are *fixed-size*, as in C. They wrap according to their type (two's complement for signed types), so `INT_MAX + 1` is `INT_MIN` and `unsigned` arithmetic wraps. Pascal's integers, by contrast, are unbounded.

The Tool Kit consists of an **ANSI C (C89/C90)** compiler with a number of later additions (listed below), a complete preprocessor, the standard library and its headers, an object extension (`<clos.h>`), run-time checks, **C mode** in the editor, and the commands `c-execute` and `:Execute C Program`.

| Elsewhere | In NeoGenera |
|---|---|
| You compile whole files and link them. | You can compile one function at a time (`C-c C-c` in the editor); the rest stays as it was. |
| Running off the end of an array corrupts memory. | It is an error that names the array, the index, the function and the line. |
| A dangling pointer, a double `free`, a null pointer: a crash, or worse, nothing. | Each is an error at the faulty access. |
| An uninitialised variable holds garbage. | Reading it is an error that names it. |
| C and Lisp live in different processes. | A C function is a Lisp function; `#pragma lisp` and `<lisp.h>` call Lisp from C. |

## Hello, C

Open a file ending in `.c` in the editor (`:edit hello.c`, or `C-x C-f` inside the editor), and the mode line shows **(C)**. Type this program, using `C-j` at the end of each line so the next one is indented:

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

`C-c C-e` compiles the buffer and runs `main` in the Listener, where the program's prompt appears and you type its input. Errors are listed in the echo area and `C-.` visits them one by one. To run it again without compiling, press `C-c C-x` in the editor, or use `:Execute C Program` in the Listener.

From Lisp the same steps are two function calls. `c-load-file` compiles a file into the running world, and `c-execute` calls `main` and returns its value. Giving `:input` a stream replaces the keyboard, which makes interactive programs scriptable:

```lisp
(c-load-file "/tmp/ngwork/ch19/hello.c")
(c-execute :input (make-string-input-stream "Ada"))
```

```text
What is your name? Hello, Ada!
```

`c-execute` returns whatever `main` returned (here 0, or the value passed to `exit`). `c-run-string` compiles a string and executes it in one step, which is the quickest way to try a fragment:

```lisp
(c-run-string "#include <stdio.h>
int main(void){ printf(\"%d %ld %lu\\n\", 2147483647 + 1, 1L << 62, (unsigned) -1); return 3; }")
```

```text
-2147483648 4611686018427387904 4294967295
```

The value `3` that `main` returns comes back as the result. Look at the first number: `2147483647 + 1` wrapped to `INT_MIN`, which is what a real C compiler on a 32-bit-`int` machine would do in practice (the C standard says signed overflow is undefined; NeoGenera defines it as wrapping, which is what you almost always want).

## The language

Everything of C89 is present: all the operators, `struct`, `union` (with bit-fields), `enum`, `typedef`, arrays of any dimension, pointers to anything including functions, `static` and `extern`, old-style K&R function definitions, `switch` with fall-through, `goto`, and variadic functions with `<stdarg.h>`. Calls of undeclared functions are allowed with a warning, as in classic C.

From later standards and compilers it adds `//` comments, declarations after statements and in the first clause of `for`, `long long`, `_Bool` (with `<stdbool.h>`), `inline` and `restrict` (accepted), designated initializers (`.x = 1`, `[3] = 4`), compound literals, `__func__`, variadic macros with `__VA_ARGS__`, `case 1 ... 5:` ranges and `$` in identifiers.

`setjmp` and `longjmp` work for their usual uses (we use them in the calculator below). `signal` and `raise` run handlers synchronously; nothing in a running program raises a signal by itself, because a run-time error is a `c-runtime-error` condition.

Not supported: variable-length arrays, `goto` into a block that does not contain the `goto`, a `case` label inside a nested statement of its `switch` (Duff's device), and anonymous struct members.

A **preprocessor** is complete: `#define` with `#` and `##`, `#include`, `#if`/`#ifdef`/`#elif`, `#error` and `#pragma`. `#include "file"` looks in the including file's directory, then in `*c-include-path*`; `<file>` looks at the standard headers first. `*c-predefined-macros*` is an alist of macros defined for every compilation.

The standard headers provided are `<stdio.h>`, `<stdlib.h>`, `<string.h>`, `<ctype.h>`, `<math.h>`, `<stdarg.h>`, `<limits.h>`, `<float.h>`, `<stddef.h>`, `<stdint.h>`, `<stdbool.h>`, `<assert.h>`, `<errno.h>`, `<time.h>`, `<iso646.h>`, `<setjmp.h>`, `<signal.h>` and `<locale.h>`, and `<lisp.h>` and `<clos.h>` for the Lisp and object extensions. The headers are C text, so your programs are checked against real prototypes.

### Sizes and representation

Sizes are those of an LP64 machine: `char` 1 (signed), `short` 2, `int` 4, `long`, `long long` and pointers 8, `float` 4, `double` and `long double` 8. Structs are laid out with the usual alignment, so `sizeof` and `offsetof` give the values C programs expect:

```lisp
(c-run-string "#include <stdio.h>
#include <stddef.h>
struct s { char c; double d; short h; };
int main(void){ printf(\"%zu %zu %zu %zu %zu %zu\\n\", sizeof(char), sizeof(int), sizeof(long),
                       sizeof(void*), sizeof(struct s), offsetof(struct s, h)); return 0; }")
```

```text
1 4 8 8 24 16
```

Behind these numbers the actual representation is Lisp, and knowing the outline of it explains the checks:

* An integer is a Lisp integer kept in the range of its type. A floating value is a double; a `float` is rounded to single precision when stored.
* Every object that a pointer can point into is a Lisp vector: an array is a vector of its elements, a struct a vector of its members, and a variable whose address is taken lives in a one-element vector. **A pointer is a vector and an index.** That is why pointer arithmetic can be checked against the object it points into. The null pointer is `NIL`; a function pointer is the function's symbol.
* An object keeps the type it was made with. Memory from `malloc` takes the type of the first pointer it is used as (`int *p = malloc(10 * sizeof *p)` makes ten ints). Reading an `int` through a `char *` gives the whole int, since there are no bytes to reinterpret. Unions hold one value per member, so reading a member other than the one last stored is reported as reading an unset value. We will see that happen below.

Characters are bytes, but text written to a Lisp stream is decoded from UTF-8 and text read is encoded. A string like `"ünï"` is six `char`s long and prints correctly.

> **Note.** Because there are no bytes to reinterpret, programs that rely on type punning (viewing a `double` as eight bytes, say) do not work. This is the price of checked memory, and it is rare in ordinary application code.

## The run-time checks

Here is the heart of the Tool Kit. Each of the following is a C bug that conventionally corrupts memory or crashes. In NeoGenera each is a `c-runtime-error` that names the function and the line. We run each fragment with a small helper that compiles and executes and prints the error:

```lisp
(defmacro try-c (src)
  `(progn
     (multiple-value-bind (n e w) (c-compile-string ,src)
       (declare (ignorable n))
       (dolist (x e) (format t "compile error: ~A~%" x))
       (dolist (x w) (format t "warning: ~A~%" x)))
     (handler-case (c-execute)
       (c-runtime-error (e) (format t "Error: ~A~%" e)))))
```

An off-by-one loop over an array (`i <= 10`):

```lisp
(try-c "int main(void){ int a[10]; int i; for (i=0;i<=10;i++) a[i]=i; return 0; }")
```

```text
Error: Write at index 10, outside the array of 10 elements
  (in C function main, line 1)
```

Use after `free`, and double `free`:

```lisp
(try-c "#include <stdlib.h>
int main(void){ int *p = malloc(4*sizeof *p); free(p); return p[0]; }")
(try-c "#include <stdlib.h>
int main(void){ int *p = malloc(4*sizeof *p); free(p); free(p); return 0; }")
```

```text
Error: Read in memory that has been freed
  (in C function main, line 2)
Error: free: the memory has already been freed
  (in C function main, line 2)
```

An uninitialised local, a null pointer and a division by zero:

```lisp
(try-c "int main(void){ int x; return x + 1; }")
(try-c "int main(void){ int *p = 0; return *p; }")
(try-c "int main(void){ int a = 5, b = 0; return a / b; }")
```

```text
Error: The variable x is used before it has been given a value
  (in C function main, line 1)
Error: Read through a null pointer
  (in C function main, line 1)
Error: Division by zero: 5 / 0
  (in C function main, line 1)
```

A `printf` whose conversion disagrees with its argument, a buffer overflow through `strcpy`, and a domain error in the math library:

```lisp
(try-c "#include <stdio.h>
int main(void){ printf(\"%d\\n\", 3.5); return 0; }")
(try-c "#include <string.h>
int main(void){ char buf[4]; strcpy(buf, \"too long for it\"); return 0; }")
(try-c "#include <math.h>
int main(void){ return (int) sqrt(-1.0); }")
```

```text
Error: printf: %d needs an integer, not the floating value 3.5
  (in C function main, line 2)
Error: strcpy: the buffer is too small for 16 characters (it has room for 4)
  (in C function main, line 2)
Error: sqrt(-1.0): the argument is outside the function's domain
  (in C function main, line 2)
```

The full list from the manual:

| Check | Example |
|---|---|
| Subscript or pointer outside its object | `a[10]` of `int a[10]`; `p + 11` |
| Null, uninitialised or freed pointer | `*p` with `p == NULL`; use after `free(p)` |
| `free` of memory not from `malloc`, or freed twice | |
| Comparison or subtraction of pointers into different objects | `p < q` |
| A variable, element or member read before it is given a value | `int x; return x;` |
| Division by zero, a shift by more than the width | `5 / 0`, `1 << 40` |
| A floating value out of range for the integer it converts to | `(int) 1e20` |
| A string without its terminating null, a buffer too small | `strcpy(buf, s)` |
| A `printf` or `scanf` argument of the wrong kind, or missing | `printf("%d", 3.5)` |
| A call through a null function pointer | |
| A domain error in the math library | `sqrt(-1)` |
| A failed `assert` | |

Variables with static storage start at zero, as C says. Locals do not: reading one before assignment is the error you just saw. Pointer-to-different-object comparisons are an error because "which of two unrelated objects comes first" has no meaning here.

> **Gotcha.** Wrapping integer overflow is *not* an error. `int m = INT_MAX; printf("%d\n", m + 1);` prints `-2147483648`, as it would on most real machines. The checks are for memory errors and undefined conversions, not for arithmetic that C implementations conventionally wrap.

### Controlling the checks

Four variables control the checks and the code generated; bind them around a compilation:

| Variable | Default | Meaning |
|---|---|---|
| `*c-check-uninitialized*` | `t` | Check reads of local variables for values never assigned |
| `*c-integers*` | `:generic` | `:generic` uses generic Lisp arithmetic, so `long` wraps exactly modulo 2^64. `:fixnum` is an opt-in speed mode with `long` wrapping modulo 2^61 and no "uninitialised" check; the manual measures it as 5-15% faster on integer loops and slower on call-heavy code |
| `*c-debug-info*` | `t` | Record function and line for error messages; turn off for faster code |
| `*c-init-locals-to-zero*` | `nil` | Start locals without an initializer at zero |

For example, to run an old program that assumes locals start at zero:

```lisp
(let ((*c-init-locals-to-zero* t))
  (c-run-string "#include <stdio.h>
int main(void){ int x; printf(\"%d\\n\", x); return 0; }"))
```

```text
0
```

and the integer wrap rules, for completeness:

```lisp
(c-run-string "#include <stdio.h>
#include <limits.h>
int main(void){ unsigned u = 0; long long big = LLONG_MAX; u--;
  printf(\"%u %lld %d\\n\", u, big + 1, (char) 200); return 0; }")
```

```text
4294967295 -9223372036854775808 -56
```

(Unsigned wraps to the maximum; `long long` wraps to its minimum; and the signed `char` 200 becomes -56.) As with Pascal, leave the checks on until the program is right.

## Compile-time diagnostics

Errors stop a compilation, so nothing is defined; warnings do not. `c-compile-string` returns `(values names errors warnings)`. A syntax error:

```lisp
(c-compile-string "int main(void){ int x = ; return y; }")
```

reports `line 1, column 25: Expression expected, not ";"`. After a missing semicolon:

```text
line 2, column 50: ";" expected, not "}"
```

A call of an undeclared function compiles with a warning:

```lisp
(multiple-value-bind (names errors warnings)
    (c-compile-string "#include <stdio.h>
int main(void){ foo(3); int unused; return 0; }")
  (list names errors (mapcar #'princ-to-string warnings)))
```

```text
((C-USER::|main|) NIL ("line 2, column 17: warning: foo is called without a declaration"))
```

(Note the declaration `int unused;` after a statement: C99 style is accepted.) The diagnostics of the last compilation of each file or buffer are kept. `(c-compiler-warnings)` returns them, `:Show C Warnings` lists them, and the editor's `C-c C-w` then `C-.` visits them.

> **Tip.** One compile error does not hide the others: the parser recovers at statement and declaration boundaries and collects many. Fix from the top, because later errors are sometimes consequences of earlier ones.

To see what C becomes, ask `c-translate` for the Lisp forms:

```lisp
(c-translate "int sq(int n) { return n * n; }")
```

```text
(DEFUN C-USER::|sq| (C-USER::|n.1|)
  (LET ((*C-FUNCTION* "sq") (*C-LINE* *C-LINE*))
    (LET NIL
      (BLOCK CL::%CFUNC
        (PROGN
          (SETQ *C-LINE* 1)
          (RETURN-FROM CL::%CFUNC (CL::%CR-S32 (* C-USER::|n.1| C-USER::|n.1|))))
        'CL::%CUNDEF))))
(CL::%CR-NOTE-FUNCTION 'C-USER::|sq| "sq" 1 NIL "C-USER")
```

The function is an ordinary `defun`; it binds `*c-function*` and `*c-line*`, sets the line before each statement, and wraps the multiplication in `%CR-S32`, the signed 32-bit wrap. That wrapper is why `n * n` stays an `int`.

## Worked programs

### A linked list, function pointers and a union

The next program exercises pointers, structs, `typedef`, function pointers, `qsort` and a union. It builds a list by pushing, reverses it in place, sorts an array with two comparison functions through a function pointer, sorts an array of strings with `qsort`, and finally makes a deliberate mistake with a union.

```c
/* -*- Mode: C; Package: C-USER -*- */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct node {
    int value;
    struct node *next;
} node;

typedef int (*cmp_fn)(int, int);

static node *push(node *head, int v)
{
    node *n = malloc(sizeof *n);
    n->value = v;
    n->next = head;
    return n;
}

static node *reverse(node *head)
{
    node *prev = NULL;
    while (head) {
        node *next = head->next;
        head->next = prev;
        prev = head;
        head = next;
    }
    return prev;
}

static void print_list(const node *p)
{
    for (; p; p = p->next)
        printf("%d%s", p->value, p->next ? " -> " : "\n");
}

static void free_list(node *p)
{
    while (p) { node *n = p->next; free(p); p = n; }
}

static int ascending(int a, int b)  { return a - b; }
static int descending(int a, int b) { return b - a; }

static void insertion_sort(int *a, int n, cmp_fn cmp)
{
    int i, j;
    for (i = 1; i < n; i++) {
        int key = a[i];
        for (j = i - 1; j >= 0 && cmp(a[j], key) > 0; j--)
            a[j + 1] = a[j];
        a[j + 1] = key;
    }
}

static int by_length(const void *a, const void *b)
{
    return (int) strlen(*(const char *const *) a) - (int) strlen(*(const char *const *) b);
}

union number { int i; double d; };

int main(void)
{
    node *list = NULL;
    int data[] = {42, 7, 19, 3, 88, 21};
    int n = sizeof data / sizeof data[0], i;
    const char *words[] = {"pear", "fig", "banana", "kiwi"};

    for (i = 0; i < n; i++) list = push(list, data[i]);
    print_list(list);
    list = reverse(list);
    print_list(list);
    free_list(list);

    insertion_sort(data, n, ascending);
    for (i = 0; i < n; i++) printf("%d ", data[i]);
    putchar('\n');
    insertion_sort(data, n, descending);
    for (i = 0; i < n; i++) printf("%d ", data[i]);
    putchar('\n');

    qsort(words, 4, sizeof words[0], by_length);
    for (i = 0; i < 4; i++) printf("%s ", words[i]);
    putchar('\n');

    {
        union number u;
        u.i = 5;
        printf("u.i = %d\n", u.i);
        printf("u.d = %g\n", u.d);   /* never stored */
    }
    return 0;
}
```

Run with `(c-load-file ...)` and `(c-execute)`:

```text
21 -> 88 -> 3 -> 19 -> 7 -> 42
42 -> 7 -> 19 -> 3 -> 88 -> 21
3 7 19 21 42 88 
88 42 21 19 7 3 
fig pear kiwi banana 
u.i = 5
Error: The variable u.d is used before it has been given a value
  (in C function main, line 93)
```

Everything up to the last two lines is ordinary C behaviour. (`qsort` is stable here for equal lengths; `pear` and `kiwi` kept their original order, but that is an implementation detail you should not rely on.) The last line is the Tool Kit at work: reading `u.d` when only `u.i` was stored is type punning, which C programs sometimes do deliberately and which is more often a bug. Here it is reported at line 93 with a message that names the member. Delete the last `printf` and the program ends normally.

Notice also what is *not* in the output: no leak report and no "segmentation fault" even though the program does plenty of pointer manipulation. The memory model guarantees that a pointer error is caught at the access, so you can program carelessly while learning, and the system will tell you.

### A `wc` clone: files, `argv` and standard input

```c
/* -*- Mode: C; Package: C-USER -*- */
#include <stdio.h>
#include <ctype.h>

static void count(FILE *f, const char *name)
{
    long lines = 0, words = 0, chars = 0;
    int c, in_word = 0;
    while ((c = fgetc(f)) != EOF) {
        chars++;
        if (c == '\n') lines++;
        if (isspace(c)) in_word = 0;
        else if (!in_word) { in_word = 1; words++; }
    }
    printf("%7ld %7ld %7ld %s\n", lines, words, chars, name);
}

int main(int argc, char **argv)
{
    int i;
    if (argc < 2) { count(stdin, "-"); return 0; }
    for (i = 1; i < argc; i++) {
        FILE *f = fopen(argv[i], "r");
        if (!f) { fprintf(stderr, "cannot open %s\n", argv[i]); return 1; }
        count(f, argv[i]);
        fclose(f);
    }
    return 0;
}
```

The `c-execute` keywords are the C world's command line and I/O. `:args` becomes `argc`/`argv` (when `main` takes them), `:input` and `:output` are a stream or a file name, and `:pathname-defaults` says which directory `fopen` names are relative to.

```lisp
(c-load-file "/tmp/ngwork/ch19/wc.c")
(c-execute :args '("sample.txt") :pathname-defaults "/tmp/ngwork/ch19/")
(c-execute :input "/tmp/ngwork/ch19/sample.txt")
(c-execute :args '("nonexistent.txt") :pathname-defaults "/tmp/ngwork/ch19/")
```

```text
      3       9      44 sample.txt
      3       9      44 -
cannot open nonexistent.txt
```

The last call returns 1, the value `main` gave back. `c-execute` also runs `atexit` handlers, honours `exit`, and offers `:function` to run something other than `main`, which is useful for testing individual functions.

`c-execute` does a good deal each time: it gives every static variable its initial value, binds `stdin`/`stdout`/`stderr`, empties the heap, calls `main`, and then returns. So you can run a program repeatedly without state leaking from one run to the next.

### A recursive-descent calculator

The next program shows `setjmp`/`longjmp` used as an exception mechanism, `strtod` with an end pointer, and mutual recursion. It evaluates arithmetic expressions line by line from standard input.

```c
/* -*- Mode: C; Package: C-USER -*- */
#include <stdio.h>
#include <stdlib.h>
#include <ctype.h>
#include <math.h>
#include <setjmp.h>

static const char *p;
static jmp_buf on_error;

static void fail(const char *msg) { printf("error: %s\n", msg); longjmp(on_error, 1); }
static void skip(void) { while (isspace((unsigned char) *p)) p++; }

static double expr(void);

static double primary(void)
{
    double v;
    skip();
    if (*p == '(') {
        p++; v = expr(); skip();
        if (*p != ')') fail("missing )");
        p++;
        return v;
    }
    if (*p == '-') { p++; return -primary(); }
    if (isdigit((unsigned char) *p) || *p == '.') {
        char *end;
        v = strtod(p, &end);
        p = end;
        return v;
    }
    fail("number expected");
    return 0;
}

static double power(void)
{
    double b = primary();
    skip();
    if (*p == '^') { p++; return pow(b, power()); }
    return b;
}

static double term(void)
{
    double v = power();
    for (;;) {
        skip();
        if (*p == '*') { p++; v *= power(); }
        else if (*p == '/') {
            double d; p++; d = power();
            if (d == 0) fail("division by zero");
            v /= d;
        } else return v;
    }
}

static double expr(void)
{
    double v = term();
    for (;;) {
        skip();
        if (*p == '+') { p++; v += term(); }
        else if (*p == '-') { p++; v -= term(); }
        else return v;
    }
}

int main(void)
{
    char line[200];
    while (fgets(line, sizeof line, stdin)) {
        double v;
        p = line;
        if (setjmp(on_error)) continue;
        v = expr();
        skip();
        if (*p != '\0') fail("unexpected character");
        printf("%g\n", v);
    }
    return 0;
}
```

```lisp
(c-load-file "/tmp/ngwork/ch19/calc.c")
(c-execute :input (make-string-input-stream
                   (format nil "1 + 2 * 3~%(1 + 2) * 3~%2 ^ 3 ^ 2~%10 / 4~%1 / 0~%2 * (3 + ~%7 $ 2~%-3 ^ 2~%")))
```

```text
7
9
512
2.5
error: division by zero
error: number expected
error: unexpected character
9
```

Right-associative power gives `2 ^ 3 ^ 2 = 2 ^ 9 = 512`, and because unary minus binds tighter than `^` in this grammar, `-3 ^ 2` is 9. (A calculator with the mathematical convention would handle unary minus below `^`; making that change is the first exercise.)

The `setjmp` rules are important: `setjmp` may appear as an expression statement, in a declaration's initializer (`int r = setjmp(env);`) or in the condition of an `if`, `switch`, `while`, `do` or `for`, exactly as here. After a `longjmp` returns to it, the statement and the rest of its block are re-run, so locals keep the values they had at the `longjmp`. Calling `longjmp` after the function that called `setjmp` has returned is a run-time error rather than undefined behaviour.

### Variadic functions

`<stdarg.h>` works as expected, and the same `setjmp` file shows it:

```lisp
(c-run-string "#include <stdio.h>
#include <stdarg.h>
#include <setjmp.h>
static int sum(int n, ...) { va_list ap; int s = 0; va_start(ap, n);
  while (n--) s += va_arg(ap, int); va_end(ap); return s; }
static jmp_buf env;
static void fail(int code) { longjmp(env, code); }
int main(void) {
  int r;
  printf(\"%d\\n\", sum(4, 1, 2, 3, 4));
  if ((r = setjmp(env)) == 0) { printf(\"trying\\n\"); fail(7); }
  else printf(\"recovered %d\\n\", r);
  return 0; }")
```

```text
10
trying
recovered 7
```

## Packages, translation units and systems

C code is compiled into a Lisp package: `C-USER` unless the first line of the file, its attribute list, says otherwise:

```c
/* -*- Mode: C; Package: GRAPHICS -*- */
```

C is case-sensitive, and Lisp is not by default, so C names become symbols with bars: a function `count_e` is `c-user::|count_e|`. A function with external linkage named `f` is `|f|`; a `static` function is `|f<-file|` (the file name appended), so two files can each have a static `helper` without clashing. Variables with static storage are special variables named the same way.

Files compiled into one package are linked as the files of one program are: `extern` declarations and calls refer to definitions in any of them, whenever they are compiled. You can see that with two separately compiled "files" given as strings, using the `:file` keyword to name them. The first holds a counter and an id generator, plus a private helper:

```lisp
(c-compile-string "int counter;
int next_id(void) { return ++counter; }
static int helper(void) { return 100; }
int base(void) { return helper(); }" :file "ids.c")

(c-compile-string "#include <stdio.h>
extern int next_id(void);
extern int counter;
int base(void);
int main(void) { int a = next_id(); int b = next_id();
  printf(\"%d %d counter=%d base=%d\\n\", a, b, counter, base()); return 0; }" :file "main.c")
(c-execute)
```

```text
1 2 counter=2 base=100
```

Each package holds one program, run by `c-execute :package`. To keep two programs apart, compile them into different packages (`:Create C Package name` makes one).

For real projects, C files can be components of a system, so `load-system` and `compile-system` build programs of C and Lisp files, compiling only what changed. Give the `.c` type, because a bare name means a Lisp file. Suppose a directory holds `board.h`, `board.c` and `main.c`, where `main.c` does `#include "board.h"`:

```lisp
(defsystem lifetest (:pathname "/tmp/ngwork/ch19/sys/" :description "demo")
  "board.c" "main.c")
(load-system 'lifetest)
(c-execute)
```

```text
; Loading /tmp/ngwork/ch19/sys/board.c
; Loading /tmp/ngwork/ch19/sys/main.c
; LIFETEST is loaded
alive: 7
```

The quoted include was found in the including file's directory. (The manual's own example uses the form `(defsystem life (:description "The game of Life") "board.c" "rules.c" "main.c" "display")`, with the files in the directory of the file that defines the system; we passed `:pathname` explicitly because we typed the `defsystem` into a scratch file elsewhere.)

To distribute compiled code, `(c-compile-file path :output-file "x.nfasl")` writes a compiled-code file that `load` brings in later.

## Evaluating C in the Listener

A Listener line that begins with a comma is C, as in the Genera C Listener. It may be an expression (whose value is shown), a statement (which is run) or a declaration (which stays). In the Listener you type:

```text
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

The evaluation is compiled as the body of a function in the package `*c-default-package*` (`C-USER`), with the standard headers, the functions and variables that the package's compiled files define, and the declarations made earlier. Variables keep their values between evaluations, as does memory from `malloc`, so you can build up a data structure a step at a time. `typedef`s, `struct`s and `#define`s stay too. A function cannot be *defined* this way (put it in a buffer or file), and `atexit` has no effect.

Headlessly the function is `c-eval`, returning `(values value type text)`:

```lisp
(c-eval "1 + 2")
(c-eval "int x = 5;")
(c-eval "x * 2")
(c-eval "struct pt { int a; int b; };")
(c-eval "struct pt p = {3, 4};")
(c-eval "p")
(c-eval "sizeof(struct pt)")
```

```text
(3 #<C type int> "3")
(10 #<C type int> "10")
(#((:STRUCT :|pt| 8 :I32 :I32) 3 4) #<C type struct pt> "{a = 3, b = 4}")
(8 #<C type unsigned long> "8")
```

(Only the lines that return interesting values are shown.) As the second to last line shows, a struct is a Lisp vector whose first element describes it. This is exactly the sort of thing that makes C and Lisp interoperate cheaply, as the next sections show.

The Listener also has a family of commands for looking at the C world:

| Command | Purpose |
|---|---|
| `:Find C Name substring [package [type]]` | Functions and variables whose names contain the substring, with types (C library names included) |
| `:Show C Callers function [package]` | The compiled C functions that call it |
| `:Edit C Definition function [package]` | Open the editor on its source (`M-.` on a name in C mode does the same) |
| `:Kill C Definition function [package]` | Remove it from the world |
| `:Describe C Type type` | Describe a type: `struct tm` lists its members with offsets and sizes |
| `:Create C Package name` | Make a package for C code |
| `:Show C Environment [package]` | The declarations the evaluator keeps, and the package's functions and variables |
| `:Show C Functions`, `:Compile C File`, `:Evaluate C text` | Listing, compiling, and the comma form spelled out |

What is known about functions, callers and source locations comes from compiling: `c-compile-string` (so also the editor's compile commands and `c-load-file`) records the type, the calls and the place of each function it defines. Code loaded from a compiled `.nfasl` file is not recorded.

## C and Lisp together

### Calling Lisp from C

`#pragma lisp` makes a C function call a Lisp function. Give the function a prototype so the arguments are converted:

```lisp
(defun lisp-fib (n) (if (< n 2) n (+ (lisp-fib (- n 1)) (lisp-fib (- n 2)))))

(c-run-string "#include <stdio.h>
int fib(int n);
#pragma lisp fib \"cl-user::lisp-fib\"
int main(void) { printf(\"%d\\n\", fib(20)); return 0; }")
```

```text
6765
```

For arbitrary Lisp data there is `<lisp.h>`, which declares the type `lispobject` and functions for making and taking apart Lisp data: `lisp_string`, `lisp_c_string`, `lisp_symbol`, `lisp_from_int`, `lisp_integer`, `lisp_from_double`, `lisp_double`, `lisp_cons`, `lisp_car`, `lisp_cdr`, `lisp_nil`, `lisp_null`, `lisp_print`, and `lisp_call("package:name", args...)`, which calls any Lisp function by name:

```lisp
(c-run-string "#include <stdio.h>
#include <lisp.h>
int main(void) {
    lispobject s = lisp_call(\"cl:string-upcase\", lisp_string(\"neogenera\"));
    printf(\"%s\\n\", lisp_c_string(s));
    lispobject l = lisp_call(\"cl:list\", lisp_from_int(1), lisp_from_int(2), lisp_from_int(3));
    lisp_print(lisp_call(\"cl:reverse\", l));
    printf(\"\\n%d\\n\", lisp_integer(lisp_call(\"cl:expt\", lisp_from_int(2), lisp_from_int(30))));
    return 0;
}")
```

```text
NEOGENERA
(3 2 1)
1073741824
```

The bundled `examples/c/stats.c` uses both mechanisms: it computes a mean and a standard deviation in C, builds a Lisp list with `lisp_cons` and hands it to a Lisp median function declared with `#pragma lisp median "cl-user::lisp-median"`. The pattern, C for the loops and Lisp for the library, is the idiom to remember. C gives you fixed-width arithmetic and fast numeric loops; Lisp gives you the statistics, bioinformatics and dataframe libraries. Give each `#pragma lisp` function a prototype whose types match what the Lisp function really returns.

### Calling C from Lisp

A compiled C function is a Lisp function. Numbers pass as themselves. Pointers must be made with four helpers:

| Function | Purpose |
|---|---|
| `(c-string "text")` | A fresh C string (a `char *`) holding the Lisp string |
| `(c-lisp-string p)` | The Lisp string a `char *` holds |
| `(c-array '(1 2 3) :type :int)` | A fresh C array (`:int`, `:long`, `:double` or `:char`): a pointer to its first element |
| `(c-array-elements p n)` | A list of the first `n` elements a pointer points to |

```lisp
(c-compile-string
 "int count_e(const char *s) { int n = 0; while (*s) if (*s++ == 'e') n++; return n; }
double dot(const double *a, const double *b, int n)
  { double s = 0; int i; for (i = 0; i < n; i++) s += a[i]*b[i]; return s; }
void scale(double *a, int n, double k) { int i; for (i = 0; i < n; i++) a[i] *= k; }")

(c-user::|count_e| (c-string "excellent"))             ; => 3
(let ((a (c-array '(1 2 3) :type :double))
      (b (c-array '(4 5 6) :type :double)))
  (list (c-user::|dot| a b 3)                          ; => 32.0
        (progn (c-user::|scale| a 3 10d0)
               (c-array-elements a 3))))               ; => (10.0 20.0 30.0)
(c-lisp-string (c-string "round trip"))                ; => "round trip"
```

The `scale` call modified the array in place, as it would in C, because the pointer is a vector-and-index pair and the C function wrote through it.

## Objects in C: classes, generic functions and methods

`#include <clos.h>` adds objects to C. They are CLOS objects: a class is a Lisp class, a generic function a Lisp generic function and a method a Lisp method. Lisp can make and use C's objects, add subclasses and methods of its own, and the Inspector and debugger show them like any instance. The words `class`, `generic` and `method` are reserved only after the include, so programs without it can use them as names.

The bundled `examples/c/shapes.c` is the C counterpart of the Pascal `shapes` program. Its output is:

```text
wheel    circle  area   0.785
door     rect    area   1.800
tile     square  area   0.090
coin     circle  area   3.142
a wheel meeting a door rolls off; a door meeting a tile they stack up
(not really square) tile     square  area   0.120
```

The syntax is close to C++ without being it:

| Construct | Meaning |
|---|---|
| `class C { T slot [= value]; ... };` | A class with slots; `C` becomes a type name |
| `class C : S1, S2 { ... };` | Superclasses (more than one allowed); slots are inherited |
| `class C;` | Forward declaration, for pointers to the class |
| `generic T f(params);` | A generic function: its result type and the parameter types every method must agree with |
| `method T f(params) { ... }` | A method. Parameters that are pointers to classes may name subclasses; the method is chosen by all such arguments (multiple dispatch) |
| `method before`, `after`, `around` | Qualified methods combined as in CLOS standard method combination |
| `call_next_method()` | In a primary or `around` method: run the next method, with the same or new arguments |
| `next_method_p()` | 1 when there is a next method |
| `make(C, .slot = value, ...)` | A new object, a `C *`; slots not given take their initial values |
| `is_a(p, C)` | 1 when `p` is of class `C` or a subclass |
| `class_name(p)` | The class name of `p`, as a `char *` |
| `object` | A pointer to any object (the root class); every object pointer converts to it |

**Objects are used through pointers.** An object lives in Lisp, not in C memory, so every variable, parameter, member or result has type `circle *`, never `circle`, and the pointer is the object itself. Slots are reached with `->` and are places like any other (`c->r = 2`, `c->n++`). There is no pointer arithmetic on objects, no `&` of a slot, and no `sizeof` of a class.

A pointer to a class converts to a pointer to any superclass, to `object`, to `void *` and to `lispobject`. The other way, to a subclass, needs a cast, `(circle *) s`, and the cast is checked when the program runs. Here is a program using qualified methods and `call_next_method`:

```lisp
(c-run-string "#include <stdio.h>
#include <clos.h>
class account { int balance = 0; };
class savings : account { double rate = 0.02; };
generic void deposit(account *a, int n);
method void deposit(account *a, int n) { a->balance += n; }
method before void deposit(account *a, int n) { printf(\"depositing %d\\n\", n); }
method after void deposit(savings *a, int n) { printf(\"savings balance %d\\n\", a->balance); }
generic int fees(account *a);
method int fees(account *a) { return 5; }
method int fees(savings *a) { return call_next_method() * 2; }
int main(void) {
    savings *s = make(savings, .balance = 100);
    account *a = (account *) s;
    deposit(s, 50);
    printf(\"%s %d %d rate=%g\\n\", class_name(a), fees(a), is_a(a, savings), s->rate);
    return 0;
}")
```

```text
depositing 50
savings balance 150
savings 10 1 rate=0.02
```

The slot `balance` kept its overridden value 100 from `make`, then rose to 150 after the `deposit` primary method, between the `before` and `after` methods. `fees(a)` dispatched on the *runtime* class `savings` although `a` is declared `account *`, and `call_next_method()` ran the base method.

Errors in the object layer are reported as C-level messages. A failed cast looks like

```text
The conversion to class circle *: the object is a rect, not a circle
  (in C function main, line 12)
```

and a slot read before it has a value, a `->` on a null pointer, and a call for which no method applies are also errors.

### The objects from Lisp

A class `circle` is the Lisp class `|circle|` in the program's package, its slot `r` is the slot `|r|` with initarg `:|r|`, and the generic function `area` is `|area|`. With `shapes.c` loaded:

```lisp
(c-user::|area| (make-instance 'c-user::|circle| :|r| 2d0))     ; => 12.5663706
(defclass ring (c-user::|shape|) ())                            ; a Lisp subclass of a C class
(defmethod c-user::|area| ((x ring)) 0d0)                       ; used by C code calling area
(c-user::|area| (make-instance 'ring))                          ; => 0.0
```

The Lisp subclass `ring` with its own method is found by C code that calls `area`. Put classes and generic functions in a header that every file includes; compiling a class or generic function again leaves its methods in place, so `C-c C-c` on one method in the editor replaces just that method.

## C mode in the editor

Files ending in `.c` or `.h` are edited in C mode (`M-x c mode` in any buffer; with a numeric argument it also writes the attribute list). C mode parses the buffer as you work, and its commands act on statements, expressions and tokens. It works on incomplete and incorrect programs, but the more correct the program, the more helpful it is.

| Keys | Action |
|---|---|
| `TAB` | Indent the line, or every line of the region |
| `C-j` | End the line, indent the next, and report a syntax error in the line just ended |
| `C-M-a`, `C-M-e` | Start, end of the function definition (or declaration) |
| `C-M-h` | Mark the definition |
| `C-c C-c` | Compile the definitions in the region, or the definition at the cursor |
| `C-c C-b` | Compile the buffer |
| `C-c C-e` / `C-c C-x` | Compile and run `main` / run `main` |
| `C-c C-w`, then `C-.` | Visit compiler errors and warnings one by one |
| `C-c C-n`, `C-c C-p` | Next, previous syntax error |
| `C-M-f`, `C-M-b` | Forward over, back over a statement |
| `C-M-k` | Kill the next statement (one containing a syntax error is refused) |
| `C-c k` | Kill the statement on this line (all of a `for`, `if`, or compound statement) |
| `C-c f`, `C-c b` | Forward, backward over an expression (a bracket group, or a name with its calls, subscripts and `.`/`->` selections) |
| `C-c x`, `C-c X`; `C-c t`, `C-c T` | Kill the expression, token after (before) point |
| `C-c C-t` | Replace the keyword before point by its template; elsewhere, a menu |
| `C-c C-q` | Menu of the constructs valid at point; `RET` inserts one |
| `M-TAB` | Complete a reserved word or library name; refine a template item |
| `C-c /` | List completions for the name before point |
| `C-c ]` | Insert what closes the innermost open `(`, `[` or `{` |
| `C-M-n`, `C-M-p` | Next, previous template item |

**Templates.** `if` followed by `C-c C-t` gives

```text
if (⊂expression⊃)
    ⊂statement⊃
⊂[ else statement ]⊃
```

with the cursor at the first template item. Typing replaces an item, `SPC` deletes it, `C-M-n` moves to the next, and `M-TAB` refines it: `⊂statement⊃` becomes a menu of statements, and `⊂[ else statement ]⊃` becomes an `else` with a statement. An item in braces may be repeated or omitted. Keywords with templates include `if`, `else`, `while`, `do`, `for`, `switch`, `case`, `default`, `return`, `break`, `continue`, `goto`, `function`, `typedef`, `struct`, `union`, `enum`, `include`, `define` and the types `int`, `char`, `short`, `long`, `float`, `double` and `unsigned`. An item is only text, so a file can hold them, and the compiler reports each one left in a program (`The template item ⊂statement⊃ has not been filled in`).

**Electric C mode** (`M-x electric c mode`) writes a reserved word in lower case when you finish typing it in another case (`INT` becomes `int`), outside comments and strings. Identifiers are never changed, because C is case-sensitive. It is off by default because `If` or `Default` could be a name you chose.

Indentation follows the braces, four columns a level (`*c-indent*`): `case` labels at the level of their `switch`, the statement of an unbraced `if`/`for`/`while`/`else` one level in, and the continuation of an argument list under its first argument. Typing `{`, `}` or the `:` of a case label at the start of a line reindents it, and the bracket matching the one at the cursor is highlighted. Because a terminal has no faces, Genera's bold and italic are colours: reserved words, comments, strings, library functions and the names being defined.

> **Tip.** `M-.` on a function name in C mode opens its definition. If it is defined in the buffer, that is found first; otherwise the system consults its records of what was compiled. Combined with `C-c C-c` on one function at a time, this gives a quick loop: jump, edit, recompile just that function, press `C-c C-x` to rerun `main`.

## Errors and debugging

A run-time error is a `c-runtime-error` whose message names the C function and source line, and in the Listener it enters the debugger, where the backtrace shows the C functions (as `|smooth|`) and where you can evaluate forms in the context of the error. `:abort` returns. A Lisp error raised inside a C program (a bad argument to a function called through `#pragma lisp`) gets the C context too; `c-error-original` retrieves the original condition. Compile errors are `c-syntax-error`s with file, line and column.

Because a C error is a Lisp condition, a test harness is easy:

```lisp
(handler-case (c-execute)
  (c-runtime-error (e) (format t "~&Error: ~A~%" e)))
```

You saw this idiom throughout the chapter. In an interactive session, leave out the `handler-case` and use the debugger, where forms are evaluated in the context of the error. The Genera Tool Kit had a source-level C debugger with stepping; here you debug at the level of the Lisp frames of the C functions.

## Library notes

The library is extensive. Highlights worth knowing:

* **stdio**: `printf` family (including `snprintf` and the `v` versions), `scanf` family (every conversion and flag, `%[...]` sets, `*` widths), `fopen` with modes `r`, `w`, `a`, with `b` and `+`, `fgets`, `fread`, `fwrite`, `fseek`, `tmpfile`, `freopen`.
* **stdlib**: `malloc`, `calloc`, `realloc`, `free`, `strtol` and friends, `qsort`, `bsearch`, `rand`/`srand`, `atexit`, `exit`, `abort`, `getenv`. `system` always returns -1.
* **string**: all the usual `str*` and `mem*` functions plus `strdup`, `strtok`, `strcasecmp`.
* **math**: the usual functions plus `M_PI`, `M_E` and `HUGE_VAL`.
* **time**: `time`, `clock`, `strftime` (nearly all C99 conversions), `gmtime`, `localtime`, `mktime`. Local time is the Lisp system's time zone, and `%Z` prints `UTC` or `UTC+h` because there are no zone names.
* **locale**: only the `"C"` locale (also called `""` and `"POSIX"`).

Two details matter in practice. `malloc` gives at most `*c-max-malloc*` bytes (64 MB) in one call; a larger request returns `NULL`. And files are character streams: `fwrite` writes the elements of a `char` array as bytes and other elements one per line in a form that `fread` reads back, so binary files are portable only between NeoGenera programs.

## Choosing C

When is C the right tool in NeoGenera? Three reasons stand out. First, you have existing C code, classroom programs or algorithms, that you want to run unmodified and see failing helpfully. The error messages are a very effective teaching tool for pointer discipline. Second, you want fixed-width integer semantics (hash functions, checksums, bit manipulation, random number generators) where Lisp's bignums would give different results. Third, you want a tight numeric loop with C's data model and a Lisp library for everything around it.

If you do not need C's specific semantics, prefer Lisp itself, which is typically more concise. If you want a statically-checked language with unbounded integers, the Pascal Tool Kit is a better fit. The end of the next chapter has a comparison table of all the language toolkits.

## Exercises

1. **Precedence.** Modify `calc.c` so that unary minus binds *below* `^` and `-3 ^ 2` evaluates to -9, while `2 ^ -1` still gives 0.5. Add the functions `sqrt(x)` and `pi` by recognising letters in `primary`. Test from a string stream as in the chapter.
2. **Catch the bugs.** For each of the checks in the table (null pointer, freed pointer, uninitialised local, buffer overflow, wrong `printf` type), write a three-line C program that triggers it, and record the message. Then find the one case in the table that your first attempt did not trigger.
3. **A hash table.** Read `examples/c/wordfreq.c`, run it with `:args '("3")` and a string `:input`, and then change `BUCKETS` to 1 and observe that the output does not change. Which function's performance does the change affect?
4. **Lisp for the library.** Write a C function `double mean_of(lispobject numbers)` declared with `#pragma lisp` whose Lisp implementation computes the mean of a list using `(/ (reduce #'+ l) (length l))`. Why does the C prototype have to say `double` rather than letting the Lisp function return a ratio?
5. **Objects.** Add a `triangle` class to a copy of `shapes.c` with `base` and `height` slots and an `area` method, then, from Lisp, make a triangle with `make-instance` and a `ring` subclass of your own, and call `area`.

## Where next

The next chapter covers the two remaining compiled-language toolkits, Fortran and Oberon, which use the same compile-to-Lisp strategy, and ends with a table comparing every language toolkit in the system. For the complete reference to C mode, the library and the object extension, read the built-in manual with `:doc c-manual`. The design notes in `docs/design/c.md` describe the representation of pointers and containers and how code generation works, if you want to extend the compiler.
