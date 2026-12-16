# Appendix A: Quirks and Known Issues {.unnumbered}

Writing this book meant running every example, and that turned up behaviour that differs from the manuals, plus a few outright bugs in release 1.1.0. They are collected here so you can recognise them. Some may be fixed in your build; each is explained in more detail in the chapter named.

## Differences between the manuals and the running system

| Area | Manual says | Actual behaviour | Chapter |
|---|---|---|---|
| Debugger | `:bt` shows a backtrace | The command is `:backtrace`; in the line Listener use `:bt N` | 5, 7 |
| Debugger | Forms evaluate in the frame's environment | Local variables are not shown | 5 |
| Listener | A `:time` command | Only `(:time form)` in line mode and the function `time` | 1 |
| Script loading | Every form is compiled | `--load` and `--eval` on the kernel command line use the bootstrap evaluator (very slow); loaded from Lisp, forms are compiled | 4, 6 |
| `who-calls` | Always current | Uses a cross-reference table built once; call `(xref-build)` after new definitions | 4, 5 |
| `compile-file` | Handles `defpackage` | `defpackage` is not evaluated at compile time; wrap it in `eval-when` | 4 |
| Notebook | A cell shows the last value | Every top-level form's values are listed | 11 |
| Notebook | `today-string` in front matter | Function does not exist in 1.1.0 | 11 |
| Statice | `:if-exists :create` creates | It deletes an existing database; use `open-database` first | 10 |
| Joshua | `JOSHUA-USER` uses CL, JOSHUA, LTMS | It uses only JOSHUA and COMMON-LISP | 9 |
| Plotting | Components may be added in any order | `gg-size` is reset by a later theme | 8 |
| Bio manual | GC content of the demo is 0.5897 | The real value is 0.5641 | 14 |

## Bugs found while writing

* `(float x)` of a ratio whose numerator and denominator both exceed about 1.8e308 returns a wrong value.
* A compiled `initialize-instance` method with a bare `&key` fails at `make-instance`.
* `(= nan nan)` returns true, and `equalp` on structures with equal slots returns false.
* `defstruct` slot options `:type` and `:read-only` are accepted but not enforced.
* `make-instance` silently accepts unknown initargs.
* Library symbols such as `mean` and `square` live in the `COMMON-LISP` package, so defining your own function with such a name replaces the system's.
* Prolog: retracting the first of two or more clauses and then calling `assertz` can silently lose the new clause.
* A Statice `:unique t` attribute without `:inverse-index t` can block on an unrelated record held by another process.
* Fortran expression results are not rounded to single precision when printed; overlong lines (past column 72) give misleading errors.

If you maintain a build, treat this list as a starting point for tests, and expect the later chapters to say "may have been corrected in your build" where it matters.
