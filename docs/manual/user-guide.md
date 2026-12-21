# NeoGenera User's Guide

NeoGenera is a Lisp environment in the spirit of the Symbolics Genera workstations: one live,
introspectable system with a Listener, an editor, an Inspector, a debugger and integrated documentation.
This guide gets you started; the other manuals cover each part in depth.

## Starting

Build the system once with `make world`, then start it:

```
bin/neogenera          # line-mode Listener with the interactive debugger
bin/neogenera --ui     # the window system (needs a terminal)
```

In the window system type Lisp forms at the prompt and press Return. Results are *presentations*:
click one to act on it. The [Window System Manual](topic:window-system) describes the mouse and window keys.

## Your init file

As on Genera, you can keep a Lisp program that runs every time NeoGenera starts, in the line Listener and in the
window system alike: `~/.neogenera/init.lisp` (or `$NEOGENERA_HOME/init.lisp`). It is loaded in `CL-USER`, once, after the
saved settings, so it can override them. Use it for your own functions, packages, systems to load or settings:

```
(defun hello () (format t "Hello from my init file~%"))
(set-setting :theme :green)
```

An error in it is reported and startup carries on. `:init-file` shows where it is and what happened, `:init-file edit`
opens it in the editor and `:init-file load` runs it again. To skip it, set `NG_NO_INIT=1`, or pass
`--eval "(setq *init-file-enabled* nil)"`.

## The Listener

Type a form and press Return; an unbalanced form continues on the next line. The value is printed after `=>`.
`*`, `**` and `***` hold the last three values. Press Tab to complete symbols and commands, and file names for a
command that takes one (`:Compile Pascal ~/src/li` Tab), Up and Down to recall earlier input.

Lines that start with a colon are *commands*. They can be abbreviated word by word:

| Command | What it does |
|---|---|
| `:help` | list the commands, with the documentation commands (`:tutorial`, `:doc`, `:search-doc`) first |
| `:doc topic` | show a manual topic, or the documentation of a symbol |
| `:search-doc words` | search the documentation |
| `:edit name` | open a file or the source of a function in the editor |
| `:inspect expr` | open an Inspector on a value |
| `:who-calls fn` | list the callers of a function |
| `:tutorial` | start the interactive lessons |
| `:settings` | open the Settings window (theme, window layout, history); `:set` and `:save-settings` do the same from the Listener |

## Numbers and data

Integers never overflow: `(expt 2 100)` is exact. Division of integers is exact too, so `(/ 1 3)` is the
ratio `1/3`; use [float](fn:float) for a float. The usual list functions are there:
[mapcar](fn:mapcar), [remove-if](fn:remove-if), [reduce](fn:reduce), [sort](fn:sort), and the
[loop](fn:loop) macro.

```
(loop for i from 1 to 5 collect (* i i))
(mapcar #'1+ '(1 2 3))
```

## Defining things

[defun](fn:defun), [defvar](fn:defvar), [defstruct](fn:defstruct) and [defclass](fn:defclass) define functions,
variables, structures and CLOS classes. Put a docstring right after the lambda list and it becomes part of
the documentation system:

```
(defun square (x)
  "Return X multiplied by itself."
  (* x x))
```

Then `(documentation 'square 'function)` returns the string and `:doc square` shows it with the signature and
the place where it is defined.

## When something goes wrong

An unhandled error enters the debugger: it shows the error, the restarts and a backtrace with the argument
values. Type a restart number to invoke it (in the window Listener you can also click it), `:bt` for more
frames, `:frame 2` to see one, `:abort` to return. In the line-mode Listener, `:edit` jumps to the source of
the selected function. See [Developer Tools](topic:tools-manual).

## Where next

* [The Program Development Tutorial](topic:program-development-tutorial) develops a program from the first line to a window of its
  own, with the editor, the Listener, the debugger, systems and logical pathnames, as Genera's tutorial does; start here to learn
  to write programs in NeoGenera.
* [The Editor](topic:editor-manual) for editing and Lisp mode.
* [Developer Tools](topic:tools-manual) for the Inspector, cross-reference, trace, stepper and profiler.
* [Processes and Peek](topic:processes) for running several processes and watching them.
* [The Language](topic:language-reference) for what NeoGenera implements of Common Lisp.
* [The Documentation System](topic:documentation-system) for writing and exporting documentation.
* [Mathematics and Statistics](topic:math-manual) for numbers, linear algebra, distributions, tests, models and optimization.
* [The Wolfram Language Reader](topic:wolfram-manual) for writing the symbolic mathematics (and plots) in Wolfram syntax, in the Listener and in notebook cells.
* [Data Frames, Plotting, and Data Analysis](topic:data-analysis-manual) for data frames, SQL, reshaping, plots, the grammar of graphics and a worked analysis.
* [Bioinformatics](topic:bio-manual) for sequences, file formats, alignment, search, phylogenetics and the clickable viewers.
* [The Pascal Tool Kit](topic:pascal-manual) for compiling and running Pascal programs in the Lisp world, and Pascal mode
  in the editor.
* [The Oberon Tool Kit](topic:oberon-manual) for compiling and running Oberon-07 programs and Wirth's *Programming in Oberon*
  examples, with the module Texts for input and output, and Oberon mode in the editor.
* [The Forth Tool Kit](topic:forth-manual) for ANS Forth: the interactive loop `:Forth`, all the standard word sets, files and
  blocks, calling Lisp and being called, and Forth mode in the editor.
* [The FORTRAN Tool Kit](topic:fortran-manual) for compiling and running ANSI FORTRAN 77 with the Symbolics extensions, and
  FORTRAN mode in the editor.
* [The C Tool Kit](topic:c-manual) for compiling and running ANSI C with checked pointers, arrays and memory, calling Lisp
  from C and C from Lisp, and C mode in the editor.
* [The Prolog Tool Kit](topic:prolog-manual) for Prolog integrated with Lisp: the `:Prolog` top level, consulting, definite clause
  grammars, the tracer, calling Prolog from Lisp and Lisp from Prolog, and PROLOG mode in the editor.
* [The ZIL Tool Kit](topic:zil-manual) for Infocom's adventure-game language: compiling and playing games written for ZILF
  and its library, MDL at the Listener, and ZIL mode in the editor.
* [Joshua](topic:joshua-manual) for building expert systems: predications and a database, forward and backward rules, questions,
  logic variables and unification, and a truth maintenance system that explains and retracts beliefs.
* [The Game Boy Tool Kit](topic:gameboy-manual) for writing Game Boy games in a typed Lisp and turning them into ROM files
* [The Bytecode Assembler](topic:bytecode-manual) for writing functions as raw virtual-machine instructions (`defasm`), the
  verifier that checks them, listing compiled code as assembly, and ASM mode in the editor.
