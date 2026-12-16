# The Notebook Interface

*A notebook is a document you can run. In this chapter you will learn how NeoGenera's notebooks are laid out on disk and on screen, how to run cells in nine languages and pass values between them, how to turn a notebook into a report with front matter, figures, inline values and tables, and how to run, export and exchange notebooks without ever opening a window. By the end you will have written, run headless, and exported a complete report.*

## What a notebook is

Most of the work you have done so far in this book happened at the Listener: type a form, read the answer, scroll back when you need it. That is a fine way to explore, but it leaves nothing behind except a scrolled-off transcript. A **notebook** keeps the conversation. It interleaves commentary (prose, headings, tables), code, and the results of running that code, and stores all of it in one file.

NeoGenera's notebooks make one design decision that shapes everything else: **a notebook is an ordinary Markdown file.** There is no binary container and no JSON envelope. A code cell is a fenced block, a result is another fenced block labelled `output`, and everything else is Markdown prose. The consequences are practical:

* you can read a notebook in any text editor, on any machine, with or without NeoGenera;
* it diffs cleanly under version control, because a change to one cell changes a few lines;
* a notebook can be exported to HTML or PDF, *tangled* into plain source files, or exchanged with Jupyter and R Markdown;
* the same file can be a worksheet while you work and a report when you finish.

If you have used Jupyter, the model will feel familiar: cells, run numbers, stale results. If you have used R Markdown, the report features will: front matter, chunk options, inline `` `r expr` `` values, and a one-command "knit" (`run-notebook`). NeoGenera borrows from both, adds a few things of its own (nine languages that share one document, named cells that re-run on demand, clickable results), and keeps Lisp at the centre.

> **Note** Everything in this chapter is described in the built-in manual too. `:doc notebook-manual` opens it in the Document Examiner. This chapter reorganises that material around worked examples, and goes into the file format and the headless tools in more depth than a reference can.

## Opening a notebook

From the Listener:

```text
:notebook examples/notebooks/demo.md
```

`:notebook` with no argument starts an empty notebook, and `F9 N` selects (or opens) a notebook window from anywhere in the window system. A file that does not exist yet is created the first time you save with `C-x C-s`. The `examples/notebooks/demo.md` that ships with the system touches every feature briefly; open it and press Shift-Return down the page to watch it run.

A notebook window is not an ordinary editor buffer. It is a list of **cells** drawn one under another, and there are two kinds:

* A **code cell** holds source text in one language and, once it has run, its **result** beneath it.
* A **commentary cell** holds Markdown. It is shown *rendered* (headings, lists, tables, emphasis) when you are not editing it, and as plain text while you are.

The cell you are in is the **active cell**, marked with a bar in the left margin. It is edited in place with the ordinary editor, so every editing key you learned in the Editor chapters works inside a cell: Lisp mode with indentation and paren matching in Lisp cells, C, Pascal and Prolog modes in theirs, undo, incremental search, the kill ring. The other cells are drawn as text. Clicking a cell makes it active; so do `C-c C-n` and `C-c C-p`, and `C-n` on the last line of a cell or `C-p` on its first. In other words, you move through a notebook with the same keys you use in a buffer, and the cell boundaries are simply something the cursor crosses.

A code cell's header shows its language and, after it has run, its number: `[3] lisp`. Numbers count *runs* in the order you made them, so running a cell again gives it a new number. After a run, the header also shows how long the run took (`[3] lisp   42 ms`, or `1.2 s`). The time is not saved in the file.

Cells that are not running as freshly computed show one of three marks next to the number:

| Mark | Meaning |
|------|---------|
| `(saved)` | The result was loaded from the file; it has not been recomputed in this session. |
| `(stale)` | A cell above it was edited and re-run, so this result may no longer follow from its inputs. It stays on screen until you run it again. |
| `(error)` | The last run ended in an error. The error text is the result. |

> **Tip** `(stale)` is advice, not a lock. The marking is by position (cells *below* the one you changed), not by analysis of which cell uses what, so it can flag cells that are in fact unaffected. Treat it as "worth re-running," and use `C-c C-x` (below) to re-run exactly the cells that need it.

## Running cells

Running is where a notebook differs from an editor. The keys:

| Key | What it does |
|-----|--------------|
| `S-RET` (Shift-Return) | Run the cell and go to the next one. At the end of the notebook it adds a new code cell. |
| `C-RET`, `C-c C-c`, `C-M-x`, `C-x C-e` | Run the cell and stay in it. |
| `M-RET` | Run the cell and add a code cell below. |
| `C-c C-r` | Run every code cell from the top, in a *fresh package*. Stops at the first error. |
| `C-c C-v` | Run this cell and every cell below it. |
| `C-c C-u` | Run every cell above this one. (Neither `C-c C-v` nor `C-c C-u` starts a fresh package.) |
| `C-c C-x` | Run the cells whose results are out of date: never run (or only read from the file), failed, stale, or edited since they ran. |
| `C-g` | While a cell runs: stop it. The cell ends with the error `Interrupted`. |

You will use `S-RET` constantly while writing, `C-c C-r` before you save (to prove the notebook runs from the top), and `C-c C-x` while editing a long document, when you changed an early cell and want only the affected ones recomputed.

### What a result looks like

A Lisp cell's result has two parts. Whatever the cell *printed* appears first. Then each **value** returned by a top-level form is listed as `=> value`. Here is a real run (the cell and its saved result as they appear in the file):

````markdown
```lisp
(sleep 0)
(format t "hello~%")
(values 1 2)
```

```output
=> NIL
hello
=> NIL
=> 1
=> 2
```
````

Look closely: every top-level form contributes its values, in order, interleaved with printed output. `(sleep 0)` returned `NIL`, then `format` printed `hello` and returned `NIL`, then `(values 1 2)` contributed two lines. This is why a cell that begins with a `defun` shows `=> FIB` before the interesting last line.

> **Note** The built-in manual describes the result as "each value of the last form". The behaviour above (every form's values are listed) is what the system actually does as of 1.1.0. If you want a tidy result, make the cell end with the one expression you care about, or print nothing and return one value.

An error does not open the debugger. It is shown in the cell (`Error: ...`) and the cell is marked `(error)`:

```text
Error: The value 5 is not of type LIST
```

The notebook is a place to find mistakes and fix them in the same sitting, so it catches errors rather than interrupting you. A commentary cell is never run.

### Stopping a runaway cell

`C-g` interrupts a running cell. While a cell runs, a small watcher reads the keyboard even though the window is busy, so `C-g` works when the cell is stuck in a loop; other keys you type meanwhile are dropped. The cell ends with the error `Interrupted`, and if you were in the middle of `C-c C-r` the whole run ends there, like any other error.

> **Gotcha** A cell that catches *all* errors itself (a loop wrapped in `ignore-errors`) can swallow the interrupt, because the interrupt is delivered as an error condition. If `C-g` seems to do nothing, look for a broad handler. Also, the built-in manual's "Limits" section still says a long computation cannot be interrupted; that sentence predates `C-g` support and is out of date.

### Cells have no keyboard

A cell has no standard input: a program that reads from `*standard-input*` sees an empty stream. The notebook is not the place for interactive prompts; pass data in as values.

## The keys, all of them

Beyond running, a notebook has a family of structural keys, all under `C-c`:

| Key | What it does |
|-----|--------------|
| `C-c C-b`, `C-c C-a` | New code cell below, above |
| `C-c C-e` | New commentary cell below |
| `C-c C-t` | Turn the cell into commentary, or back into code |
| `C-c C-g` | Set the cell's language (lisp, c, pascal, prolog, forth, fortran, oberon, asm or wolfram) |
| `C-c C-s` | Name the cell, so later cells can use `(cell-value :name)` |
| `C-c C-n`, `C-c C-p` | Next, previous cell |
| `C-c <up>`, `C-c <down>` | Move the cell up, down |
| `C-c -`, `C-c =` | Split the cell at the cursor in two (the name stays with the first); join the cell with the next one (same kind and language) |
| `C-c +` | Put a copy of the cell below it (no name, no result) |
| `C-c C-d`, `C-c C-y` | Delete the cell; bring the last deleted one back |
| `C-c C-l`, `C-c C-o` | Clear this cell's result; clear all results |
| `C-x C-s`, `C-x C-w` | Save the notebook; save it under another name |
| `C-x C-f` | Open a notebook file in a new notebook window |
| `C-c C-w` | Export as html or pdf, or tangle one language's code |
| `C-c ?` | Show this list of keys |

When nothing else is being said, the bottom line of the window shows a short reminder of the main keys. The editor's buffer commands `C-x b`, `C-x C-b`, `C-x k` and `C-x i` do not apply to cells (which are not buffers) and are refused with a message.

### Shift-Return and your terminal

There is a catch that every terminal-based notebook faces. Many terminals send exactly the same bytes for Return, Shift-Return and Ctrl-Return, so a program cannot tell them apart. NeoGenera understands the two usual ways a terminal reports *modified* Return keys: xterm's `ESC [ 27 ; mods ; 13 ~` and the kitty keyboard protocol's `ESC [ 13 ; mods u`. Some terminals (Ghostty, for example) send the first form for *every* modified Return. The notebook reads that as Shift-Return, so `S-RET` works but `C-RET` and `M-RET` look identical to it.

To tell all three apart, turn on the kitty keyboard protocol:

```text
:set kitty-keys on
```

This works in kitty, Ghostty, WezTerm, iTerm2 and foot. It asks the terminal to report modified keys distinctly, and it is switched off again when NeoGenera exits. If your terminal does not support it, `C-c C-c` runs a cell without moving on, and works everywhere, so you are never without a way to run code.

### Rebinding

All notebook keys live in one keymap, `*notebook-map*`, and each key runs a command that is an ordinary symbol. That means you can rebind in your init file (see `:doc user-guide` for the init file):

```lisp
(define-key *notebook-map* "C-c C-r" 'nb-run-all-cells)
```

The command names you will want most are `nb-eval-advance` (S-RET), `nb-eval-stay`, `nb-eval-insert`, `nb-run-all-cells`, `nb-run-below`, `nb-run-above`, `nb-run-out-of-date`, `nb-name-cell`, `nb-set-language` and `nb-export-command`. `C-c ?` lists the keys, and the source file `lisp/notebook/10-nb-window.lisp` (with `16-nb-workflow.lisp` and `20-nb-export.lisp`) has every binding written out.

## The file format

Because the notebook is Markdown, the file format is the part of the system you can fully understand in a few minutes. Here is a tiny notebook as it appears on disk, after it has been run:

````markdown
# Squares

Let us compute some squares.

```lisp name=squares
(loop for i from 1 to 5 collect (* i i))
```

```output
=> (1 4 9 16 25)
```
````

The rules:

* A **code cell** is a fenced block whose first word is a notebook language: `lisp`, `c`, `pascal`, `prolog`, `forth`, `fortran`, `oberon`, `asm` or `wolfram`.
* A block fenced as `output` that follows a code cell (blank lines between them are allowed) holds that cell's saved result.
* **Everything else is commentary**: prose, headings, tables, and fenced blocks in *other* languages (a `python` or `bash` block is just a code sample in a commentary cell). One commentary cell runs until the next code cell, so it can hold many paragraphs.
* Words after the language name are the cell's **attributes**. A word of the form `name=value` is an option (we will meet them below). Two bare words are understood: `static` makes a block an *example to read* rather than a cell to run (it stays commentary), and `no-tangle` keeps a cell out of tangled source.
* A fence is three or more backticks, closed by a line of at least as many. A cell whose code contains three backticks is therefore written with a longer fence. A fence left open runs to the end of the file.
* Saving **normalises** the layout: one blank line between cells. Reading what was saved gives the same cells back.

### Reading a notebook from Lisp

Four functions expose the format. [parse-notebook](fn:parse-notebook) and [notebook-string](fn:notebook-string) convert between text and a list of cell structures; [read-notebook](fn:read-notebook) and [write-notebook](fn:write-notebook) do the same with files. A short session shows the structure:

```lisp
(let ((cells (parse-notebook
               (format nil "# Hi~%~%```lisp name=x echo=false~%(+ 1 2)~%```~%~%```output~%=> 3~%```~%"))))
  (print cells)
  (print (mapcar #'nbc-attrs cells))
  (print (nb-cell-option (second cells) "name"))
  (terpri)
  (princ (notebook-string cells)))
```

````text
(#<NB-CELL MARKDOWN> #<NB-CELL CODE lisp>)
(NIL "name=x echo=false")
"x"
# Hi

```lisp name=x echo=false
(+ 1 2)
```

```output
=> 3
```
````

Two things are worth noticing. The `output` block was *not* a cell of its own: it was attached to the code cell that precedes it. And the cell's attributes are kept as the plain string `"name=x echo=false"`; [nb-cell-option](fn:nb-cell-option) pulls one value out of it. The cell accessors are `nbc-kind` (`:markdown` or `:code`), `nbc-lang`, `nbc-source`, `nbc-output` and `nbc-attrs`. [make-code-cell](fn:make-code-cell) and [make-markdown-cell](fn:make-markdown-cell) build cells, so a program can *generate* a notebook: write the cells you want, call `write-notebook`, and hand the file to someone, or to `run-notebook`.

> **Tip** Because the format is so plain, "open as text" is a legitimate way to work on a notebook. In the ordinary editor, `C-x C-f` on a notebook file opens it as Markdown text, which is handy for large restructuring (moving whole sections, search and replace across cells). `M-x open-as-notebook` then opens that file (saved first) as a notebook.

## Nine languages, one document

`C-c C-g` sets the language of a cell. All nine languages run, and in each of them a cell behaves like a Lisp cell: you can define something in one cell and use it in the next, and you do not have to write a whole program. Here is a notebook that visits most of them, and the real results as saved by `run-notebook` (we will see how that works shortly).

### Lisp

The forms in the cell are read and evaluated in order. All Lisp cells of a notebook share one package, so what an earlier cell defines (`defun`, `defvar`, `setq`) is visible later. `*`, `**` and `***` hold the latest values, as at the Listener. Run All (`C-c C-r`) gives Lisp cells a fresh package, so it checks that your notebook does not rely on stray state.

### C

C has no top level, so the notebook takes the cell apart. Declarations, function definitions, `#include` and `#define` lines are compiled into the world; the other statements are run in order, as if typed one at a time. If the last statement is an expression its value is shown, with its C type. A cell that defines `main` has it run at the end, so a complete program still works.

````markdown
```c
int n = 5;
int addtwo(int x) { return x + 2; }
addtwo(n);
```

```output
=> 7
```

```c
n = n + 1;
n * 10;
```

```output
=> 60
```
````

Variables persist from cell to cell: `n` was declared in the first cell and updated in the second. A cell with only definitions says `; defined addtwo`. See `:doc c-manual`.

### Pascal

A complete `program` or unit is compiled and run. Otherwise the cell is treated as the declarations of a program (`const`, `type`, `var`, `procedure`, `function`) followed by statements, and a final expression shows its value:

````markdown
```pascal
function square(x: integer): integer;
begin
  square := x * x
end;
square(12)
```

```output
=> 144
```
````

Procedures, functions, types and constants declared in a Pascal cell are available to the Pascal cells below it. *Variables are not kept between cells*: each run starts them afresh. See `:doc pascal-manual`.

### Prolog

The clauses in the cell are consulted and stay in the database. Every line starting `?-` is a query, run in order, with all its answers (up to 50) listed; a query may run over several lines. (`:doc prolog-manual` covers the language itself; here it is simply another cell type.)

````markdown
```prolog
edge(a, b). edge(b, c).
path(X, Y) :- edge(X, Y).
path(X, Z) :- edge(X, Y), path(Y, Z).
?- path(a, W).
```

```output
?- path(a, W).
W = b
W = c
```
````

### Forth

The cell is interpreted in the same Forth world that the Listener's `:Forth` command uses. The dictionary and the stack both persist from cell to cell. Output appears as it is printed, and whatever data stack is left over is shown as `; stack: ...` and is the value `cell-value` returns. An error empties the stack, as `ABORT` does.

````markdown
```forth
: square dup * ;
3 4 square
```

```output
; stack: 3 16
```
````

### FORTRAN, Oberon, assembler

A FORTRAN cell may hold `SUBROUTINE`, `FUNCTION`, `BLOCK DATA` or `PROGRAM` units (each ending with `END`); these are compiled into the world so a later cell can call them. A `PROGRAM` is run. Statements after the last `END` run as a program of their own, and a final expression such as `CUBE(3.0)` is printed (the `PRINT *, ...` is added for you). The compiler wants fixed format, but you may write from the left margin; statements are moved to column 7 and labels to columns 1 to 5.

````markdown
```fortran
REAL FUNCTION CUBE(X)
REAL X
CUBE = X * X * X
END
CUBE(3.0)
```

```output
 27.0
```
````

An Oberon cell holds either a complete `MODULE`, or an optional `IMPORT` clause, declarations and statements that become a generated module with `Texts` and `Oberon` imported and a writer `W` ready. A final expression is written out as `=> value`:

````markdown
```oberon
PROCEDURE Fact(n: INTEGER): INTEGER;
  VAR r: INTEGER;
BEGIN
  IF n <= 1 THEN r := 1 ELSE r := n * Fact(n - 1) END;
  RETURN r
END Fact;
Fact(10)
```

```output
=> 3628800
```
````

(Oberon is case-sensitive, and `RETURN` must be the last statement of a procedure.) Variables in FORTRAN and Oberon cells start afresh at each run; the *definitions* persist.

An `asm` cell is simply Lisp source made of `defasm` forms, so it runs like a Lisp cell, and the editor uses ASM mode. See `:doc bytecode-manual`.

### Wolfram

A `wolfram` cell is Wolfram Language text, evaluated by the symbolic mathematics layer. Each notebook has a Wolfram session of its own, so assignments and definitions persist across Wolfram cells. As in a Wolfram notebook, a line that completes an expression ends a statement, and the value of the last statement is shown as `=> value` in Wolfram syntax unless it ends with a semicolon:

````markdown
```wolfram
f[x_] := x^2 + 1;
f[3]
```

```output
=> 10
```

```wolfram
D[Sin[x]^2, x] // Simplify
```

```output
=> 2*Cos[x]*Sin[x]
```
````

Plots (`Plot`, `ListPlot`, `Plot3D`) show as pictures. Running every cell with `C-c C-r` starts the Wolfram session from nothing; running a single cell does not. See `:doc wolfram-manual`, section "In notebooks".

> **Gotcha** Persistence differs between languages, and it is the main source of "it worked yesterday" confusion. Lisp, C, Forth and Wolfram keep *variables* between cells. Pascal, FORTRAN and Oberon keep *definitions* (procedures, functions, types, constants) but start each cell's variables afresh. Prolog keeps its clause database. Run All resets Lisp's package and the Wolfram session, but **not** the other languages' definitions. Keep this table in mind when a notebook behaves differently on a re-run.

| Language | Keeps between cells | Value shown |
|----------|--------------------|-------------|
| lisp | package (defuns, variables) | `=> value` for each form |
| c | declarations, functions, variables | last expression, with its C type |
| pascal | procedures, functions, types, constants | final expression |
| prolog | clause database | answers to each `?-` query |
| forth | dictionary and stack | leftover stack, `; stack: ...` |
| fortran | compiled program units | final expression, printed |
| oberon | declarations | final expression, `=> value` |
| asm | defined routines (as Lisp) | `=> value` for each form |
| wolfram | session (assignments, definitions) | last statement, in Wolfram syntax |
