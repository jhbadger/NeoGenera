# The C Tool Kit

Status: implemented in `lisp/c/`. User documentation: `docs/manual/c-manual.md` (`:doc c-manual`).

An ANSI C compiler that, like the Symbolics C Tool Kit, produces Lisp: the system compiler turns that into bytecode, so C
shares Lisp's debugger, editor and functions, and C's undefined behaviour becomes checked errors.

| File | Contents |
|---|---|
| `00-c-lexer.lisp` | preprocessing tokens, the preprocessor (macros with hidesets, `#`, `##`, `__VA_ARGS__`, conditionals, includes), tokens for the parser |
| `10-c-parser.lisp` | recursive descent to a list AST `(kind start end . args)`, with typedef names tracked by scope; syntax errors collected with recovery |
| `20-c-runtime.lisp` | the representation of objects and pointers, the checks, integer wrapping, the heap |
| `25-c-library.lisp` | the standard library (`FILE`, `printf`, `scanf`, strings, math, ...) and the standard headers as C text |
| `30-c-types.lisp` | types, sizes and layout, scopes, declarators, constant expressions |
| `32-c-expressions.lisp` | expressions, lvalues, conversions, calls, initializers |
| `35-c-statements.lisp` | statements, functions, file-scope declarations, `c-translate` |
| `38-c-clos.lisp` | objects after `<clos.h>`: classes, generic functions, methods, `make`, the object conversions |
| `40-c-toolkit.lisp` | `c-execute`, compiling strings and files, the warnings database, system files, commands |
| `50-c-editor.lisp` | C mode |

## Representation

Integers are Lisp integers wrapped into the range of their type after each operation (`%cr-s32` ...); floating values
are doubles, `float` rounded to 24 bits on conversion. Every object a pointer can point into is a simple vector, a
*container*: an array of N elements is a vector of N+1 whose last slot is `(:elem . desc)`; a struct or union a vector
whose slot 0 is its description `(:struct tag size field-descs...)`; an addressable local a one-element array (a cell);
a global scalar its own symbol (so `&global` needs no cell). A pointer is `nil` or `(container . index)`, a function
pointer the function's symbol. Since containers describe their elements, `memcpy`, `memset`, `realloc`, `qsort` and
`fwrite` need no type information from the compiler. Unset values are `%cundef`; `free` fills a block with `%cfreed`.

`malloc` returns an untyped block (`(:elem . :raw)`); a conversion from `void *` to `T *` (`%cr-retype`) gives it the type
`T` the first time, through a table in `*c-heap*` that also records which blocks are live, so a double `free` or a `free`
of non-heap memory is detected.

## Code generation

* Arithmetic and comparisons whose two operands are floating (`float`, `double`) are emitted with each operand marked `(the double-float ...)`, so the
  Lisp compiler uses its float instructions; the mark is checked at run time (safety 1), so a non-float is a type error.
* Float division is inline (`%cr-fdiv` only for the zero-divisor error).
* A function with external linkage `f` becomes `(defun |f| ...)` in the target package; `static` gives `|f<-unit|`.
  Calls go through the symbol, so `c-translate :only-at` can recompile one function. Its locals are bound once at the
  start to fresh symbols `x.N` (never a global's name, so never special) and assigned where they are declared.
* Variables with static storage are special variables registered with `%cr-define-global`: set at load time (so Lisp
  can call C functions directly) and bound afresh by `c-execute` for each run.
* Expressions compile to `(values form type)`; lvalues to `(values bindings reader writer type)`, the bindings evaluating
  containers and subscripts once (for `+=`, `++` and `&`). Conditions compile to Lisp booleans (`%cc-test`).
* Loops are `loop` inside `block %cbreak`, bodies inside `block %ccontinue`; `switch` is a `tagbody` dispatched by
  `case`; labels are tags of the `tagbody` of the compound statement holding them.
* Every statement sets `*c-line*`; a function binds `*c-function*` and `*c-line*`, so run-time errors (and Lisp errors,
  rewrapped by `c-execute`) name the function and line. `*c-debug-info*` turns this off.
* The standard headers are C text in `*c-system-headers*`; a function declared there and not defined by the program is
  bound to its Lisp implementation through `*c-library*`.

## Editor integration

C mode uses the mode properties (`mode-keymap`, `mode-name`, `line-syntax`, `match-offsets`, `after-self-insert`) and
`*auto-mode-alist*`. Indentation counts unclosed brackets in the code characters of the lines above (the colouring's
comment state blanks comments and strings), so it works on text that does not parse; definitions and syntax errors come
from the parser, cached on the buffer's text. The compile commands are chained (`%c-chain`) so they keep working in Lisp,
Pascal and the other modes.

## Objects (`<clos.h>`)

`<clos.h>` holds `#pragma clos`; when `c-tokenize` meets it, `class`, `generic` and `method` become keywords for the rest
of the unit, so programs without the header keep those names. The parser reads `class` as a type specifier like `struct`
(`:class-spec`), declaring its tag as a typedef name, and `generic` and `method` as external declarations (`:generic`,
`:method`). `make(C, .slot = v)` is a `:make` node, parsed specially because its arguments are designators.

A class is a type of kind `:class` (`ct-elem` its Lisp class name, `ct-params` its superclasses, `ct-fields` its slots, a
`cfield`'s index being the slot symbol and its offset the initarg). Objects are Lisp instances, so the C type of an object
is always a pointer to a class, whose value is the instance itself: `->` compiles to `lclos-slot`/`lclos-set-slot` (checking
null, non-objects and unbound slots), a conversion to a subclass to `lclos-cast`, and everything that assumes C memory
(`*`, `[]`, `&`, pointer arithmetic, `sizeof`, values of class type) is a compile-time error. A class becomes `defclass`, a
generic function `defgeneric`, and a method is compiled by `%cc-function-body` like a function, its `defun` then rewritten
into `defmethod` with the specializers worked out from the parameter types; `cfninfo-method` lets `call_next_method` and
`next_method_p` compile to `call-next-method` and `next-method-p`. The forms and the checked operations are in
`lisp/tools/30-language-clos.lisp`, written so that the Pascal and FORTRAN Tool Kits can share them: each run-time operation
takes the tool kit's error function.

