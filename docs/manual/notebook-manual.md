# Notebooks

A **notebook** is a document in which you mix commentary, code and results: you write a paragraph, run a few lines of Lisp
(or C, Pascal or Prolog), see the answer under them, and carry on. NeoGenera's notebooks are ordinary Markdown files, so they
read well in any editor, work with version control, and can be exported to HTML and PDF or tangled into plain source files.

Open one from the Listener:

```
:notebook examples/notebooks/demo.md
```

`:notebook` alone starts an empty notebook, and `F9 N` selects (or opens) a notebook window. A file that does not exist yet
is created when you first save with `C-x C-s`. The example notebook `examples/notebooks/demo.md` shows everything described
here; open it and press Shift-Return down the page.

## Cells

A notebook is a list of **cells**, drawn one under another. There are two kinds:

* a **code cell** holds source text in one language and, once run, its **result**, shown beneath it;
* a **commentary cell** holds Markdown. It is shown rendered (headings, lists, tables, code, emphasis) when you are not
  editing it, and as plain text while you are.

The cell you are in is the **active cell**, marked with a bar in the left margin. It is edited in place with the ordinary
editor, so every editing key works in a cell: Lisp mode with indentation and paren matching in Lisp cells, the C, Pascal and
Prolog modes in theirs, undo, search, the kill ring. The other cells are drawn as text. Clicking a cell makes it active; so do
`C-c C-n` and `C-c C-p`, and `C-n` on the last line of a cell or `C-p` on its first, so you can move through a notebook with the
same keys you use in a buffer.

A code cell's header shows its language and, after it has run, its number: `[3] lisp`. Numbers count runs in the order you made
them; running a cell again gives it a new number.

## Running cells

| Key | What it does |
|-----|--------------|
| `S-RET` (Shift-Return) | Run the cell and go to the next one; at the end of the notebook it adds a new code cell |
| `C-RET`, `C-c C-c`, `C-M-x`, `C-x C-e` | Run the cell and stay in it |
| `M-RET` | Run the cell and add a code cell below |
| `C-c C-r` | Run every code cell from the top, in a fresh package; stops at the first error |
| `C-c C-v`, `C-c C-u` | Run this cell and every cell below it; run every cell above this one (neither starts a fresh package) |
| `C-c C-x` | Run the cells whose results are out of date: never run (or only read from the file), failed, stale, or edited since they ran |
| `C-g` | While a cell runs: stop it. The cell ends with the error `Interrupted` |

Output printed by a cell appears first in its result, then each value of the last form, as `=> value`. An error is shown in the
cell (`Error: ...`) and the cell is marked `(error)`; it does not open the debugger. A commentary cell is not run.

A code cell's header shows how long its last run took (`[3] lisp   42 ms`, `1.2 s`); the time is not saved with the notebook. A cell that
runs for too long, or never ends, is stopped with `C-g`: while it runs a watcher reads the keyboard, so `C-g` works even though the
window is busy, and other keys typed meanwhile are dropped. A cell that catches all errors itself (a loop around `ignore-errors`) can
swallow the interrupt. Stopping during `C-c C-r` ends that run like any other error.

If you change a cell and run it again, the results of the cells below it may no longer follow from it. They stay on screen but
are marked `(stale)` until you run them again. Results loaded from a file are marked `(saved)`.

## Languages

`C-c C-g` sets the language of a code cell. All nine notebook languages run, and in each of them a cell works like a Lisp cell:
you can define things in one cell and use them in the next, and you do not need to write a whole program.

* **Lisp.** The forms in the cell are read and evaluated in order. All Lisp cells of a notebook share one package, so what an
  earlier cell defines (`defun`, `defvar`, `setq`) is there for the later ones. `*`, `**` and `***` hold the latest values.
* **C.** C has no top level, so the notebook takes the cell apart: declarations and function definitions (and `#include` and
  `#define` lines) are compiled into the world, and the other statements are run in order, as if typed one at a time. If the
  last statement is an expression, its value is shown, using its C type. For example, this cell:

```
int addtwo(int x) {
    return x + 2;
}
addtwo(5);
```

shows `=> 7`. Variables persist from cell to cell (`int n = 5;` in one, `n = n + 1;` in the next), and a cell that defines
`main` has it run at the end, so a complete program still works. A cell with only definitions says `; defined addtwo`. See
`topic:c-manual`. The other languages:

* **Pascal.** A complete `program` (or unit) is compiled and run. Otherwise the notebook treats the cell as the declarations of
  a program (`const`, `type`, `var`, `procedure`, `function`) followed by statements, or by a `begin ... end.` block: the
  statements are run, and a final expression such as `square(12)` shows its value. Procedures and functions, types and
  constants declared in a Pascal cell are available to the Pascal cells below it. Variables are not kept between cells: each run
  starts them afresh. See `topic:pascal-manual`.
* **Prolog.** The clauses of the cell are consulted and stay in the database; every line starting `?-` is a query, run in order,
  and all its answers (up to 50) are listed. A query may run over several lines. See `topic:prolog-manual`.

* **Forth.** The cell is interpreted in the Forth world, the same one `:Forth` uses, which keeps its dictionary and its stack from
  cell to cell: define `: square dup * ;` in one cell and use `12 square .` in the next. Output appears as it is printed; the data
  stack left over is shown as `; stack: 3 4` and is the value `cell-value` returns. An error empties the stack, as `ABORT` does.
  See `topic:forth-manual`.
* **FORTRAN.** The program units in the cell (`SUBROUTINE`, `FUNCTION`, `BLOCK DATA`, `PROGRAM`, each ending with `END`) are
  compiled into the world, so a later cell can `CALL` or use them; a `PROGRAM` is run. Any statements after the last `END` are run
  as a program of their own, and if the last one is an expression, such as `CUBE(3.0)`, its value is printed (the `PRINT *, ...`
  is added for you). The compiler wants fixed format, but you can write statements from the left margin: they are moved to
  column 7 (labels, as in `10 CONTINUE`, to columns 1-5). Variables are not kept between cells. See `topic:fortran-manual`.
* **Oberon.** A complete `MODULE` is compiled and loaded. Otherwise the cell holds an optional `IMPORT` clause, declarations
  (`CONST`, `TYPE`, `VAR`, `PROCEDURE`) and statements; they become a generated module that has `Texts` and `Oberon` imported and a
  writer `W` ready for `Texts.WriteInt(W, x, 0)`. A final expression, such as `Fact(10)`, is written as `=> 3628800`, whether it is
  an integer, real, boolean, string or character. The declarations of the Oberon cells above are available to the cells below;
  variables start afresh at each run. Oberon is case-sensitive, and `RETURN` must be the last statement of a procedure. See
  `topic:oberon-manual`.
* **Assembler.** An `asm` cell is Lisp source made of `defasm` forms, so it runs like a Lisp cell: define a routine in one form
  and call it in the next, in the same cell or a later one, and the editor uses ASM mode. See `topic:bytecode-manual`.
* **Wolfram.** A `wolfram` cell is Wolfram Language text, evaluated with the symbolic layer: `Integrate[x^2, x]`, `Solve[x^2 == 1, x]`, `Plot[Sin[x], {x, 0, 2 Pi}]`, and
  assignments, definitions with patterns, pure functions and lists around them. Each notebook has a Wolfram session of its own, so what one cell defines is there for the cells after it; running every
  cell (`C-c C-r`) starts again from nothing. As in a Wolfram notebook a line that completes an expression ends a statement, and the value of the last statement is shown as `=> value` in Wolfram
  syntax (a plot as a picture), unless it ends with a semicolon. `CellValue[3]` and `CellValue["name"]` give a Lisp cell's value to a Wolfram cell, and `(cell-value 3)` in a Lisp cell gives
  the value of a Wolfram cell as a Lisp expression. See [The Wolfram Language Reader](topic:wolfram-manual), "In notebooks".

Cells have no keyboard input: a program that reads its standard input sees an empty stream.

## Using an earlier result

Names carry over between cells of one language as described above. To use the *value* of a particular earlier cell, call
`cell-value`. There are two ways to say which cell.

**By name.** Give a code cell a name with `C-c C-s` (the header then shows `name: totals`) and ask for it by that name:

```
(reduce #'+ (cell-value :totals))
```

The name is saved in the file, as an attribute of the cell's fence (` ```lisp name=totals `), so it stays with the cell however you
move, edit or re-run it. Letters are not case-sensitive, and `:totals`, `totals` and `"totals"` all work. If the named cell has not
run in this session, which is the case after you open a notebook, it is run first, and the cells it uses are run in turn, so a
reloaded notebook works from any cell without running things in order. A cell that refers to itself, directly or through others,
is an error, as is a name that no cell or more than one cell has.

**By number.** `(cell-value 2)` is the cell whose header shows `[2]`. Numbers count runs, so running a cell again gives it a new
number, and a cell must already have run; use names for anything you want to rely on.

Either way `cell-value` returns the first value of the cell and `cell-values` the list of all of them; it works for C cells too (the
value of their last expression) and for Forth cells (the stack). The values are live objects, so they work for anything a cell can
return (a data frame, a matrix, a hash table) and are not copies. They are not saved in the file, which is why a named cell is run
again when it is needed after a reload.

## Results you can click

A value in a result is a **presentation**, as in the Listener: a left click does its default action (a data frame opens as a
table in the Data Frame Inspector) and a right click offers a menu of everything you can do
with it. The same holds for links in commentary cells. Pointing at one shows what a click will do in the line at the bottom.

A graph is a result you can click too: it opens in a Graph window, larger, and a 3-D graph (`graph-function3d`, `graph-surface`,
`graph-scatter3d`, `graph-line3d`, `graph-pca3d`) can be turned there with the arrow keys or by dragging with the mouse, then
drawn again in the cell with the rotation the window names (see the 3-D graphs part of the data analysis manual).

## All the keys

| Key | What it does |
|-----|--------------|
| `C-c C-b`, `C-c C-a` | New code cell below, above |
| `C-c C-e` | New commentary cell below |
| `C-c C-t` | Turn the cell into commentary, or back into code |
| `C-c C-g` | Set the language of the cell (lisp, c, pascal, prolog, forth, fortran, oberon, asm or wolfram) |
| `C-c C-s` | Name the cell, so later cells can use `(cell-value :name)` |
| `C-c C-n`, `C-c C-p` | Next, previous cell |
| `C-c <up>`, `C-c <down>` | Move the cell up, down |
| `C-c -`, `C-c =` | Split the cell at the cursor into two (the name stays with the first); join the cell and the next one (same kind and language) |
| `C-c +` | Put a copy of the cell below it (no name, no result) |
| `C-c C-d`, `C-c C-y` | Delete the cell; bring the last deleted one back |
| `C-c C-l`, `C-c C-o` | Clear this cell's result; clear all results |
| `C-x C-s`, `C-x C-w` | Save the notebook; save it under another name |
| `C-x C-f` | Open a notebook file in a new notebook window |
| `C-c C-w` | Export as html or pdf, or tangle one language's code (see below) |
| `C-c ?` | Show this list of keys |

When nothing else is being said, the bottom line of the window shows a short reminder of the main keys. The keys are in one
keymap, `*notebook-map*`, so you can change them in your init file (`topic:user-guide`); the commands are the symbols such as
`nb-run-all-cells`, and `define-key` binds them:

```
(define-key *notebook-map* "C-c C-r" 'nb-run-all-cells)
```

### Shift-Return and your terminal

Many terminals send the same bytes for Return, Shift-Return and Ctrl-Return, so the notebook cannot tell them apart. NeoGenera
understands the two usual ways a terminal reports modified Return keys (xterm's `ESC [ 27 ; mods ; 13 ~` and the kitty
keyboard protocol's `ESC [ 13 ; mods u`). A terminal such as Ghostty sends the first for *every* modified Return, which the
notebook reads as Shift-Return, so `S-RET` works but `C-RET` and `M-RET` look the same. Turn on the kitty protocol to tell all
three apart:

```
:set kitty-keys on
```

This works in kitty, Ghostty, WezTerm, iTerm2 and foot, and asks the terminal to report modified keys distinctly; it is switched
off again when NeoGenera exits. Without it, `C-c C-c` runs a cell without moving on, and works everywhere.

## Opening notebooks

A Jupyter notebook (`.ipynb`) or an R Markdown file (`.Rmd`) opens the same way, and saving writes that kind of file again; see "Jupyter and
R Markdown" below. `:notebook FILE` opens a notebook, and so does `C-x C-f` inside a notebook window: it asks for a file and opens it in a new
notebook window, or raises the window that already shows it. The editor's other buffer commands (`C-x b`, `C-x k`) do not apply to
cells, which are not buffers; they are refused. In the plain editor, `C-x C-f` on a notebook file opens it as Markdown text, which is
useful for editing it by hand; `M-x open-as-notebook` then opens that file (saved first) as a notebook.

## The file

A notebook file is Markdown. A **code cell** is a fenced block whose first word is a notebook language (`lisp`, `c`, `pascal`,
`prolog`, `forth`, `fortran`, `oberon` or `asm`). A block fenced as `output` that follows a code cell holds its saved result.
Everything else, including fenced blocks in other languages, is commentary. Words after the language name are kept as the
cell's **attributes**. Two are understood:

* `static` makes a block an example to read rather than a cell to run; it stays commentary;
* `no-tangle` keeps a cell out of the tangled source (below).

A fence is three or more backticks, closed by a line of at least as many, so a cell that itself contains three backticks is
written with a longer fence. Saving normalises the layout (one blank line between cells), and reading what was saved gives the
same cells back. The functions are `read-notebook`, `write-notebook`, `parse-notebook` and `notebook-string`.

## Pictures in results

A cell that draws a graph or an image (`graph-histogram`, `graph-scatter`, `draw-image` ...) shows it in the result, in a terminal
that can show images (elsewhere a `graph-*` plot shows as its text plot; a `ggplot` is drawn in half blocks). [run-notebook](fn:run-notebook),
which has no terminal, keeps every graph as a picture, so its saved results and exports have them. When you save the notebook, each picture is written as a PNG file in a folder beside the notebook, named
after it: `demo.md` gets `demo_files/`. In the saved result a row of the picture becomes a line such as

```
![](demo_files/img-DFAC63CC-400x200.png#0/10/40)
```

with any text that stood beside the row kept in front of it. (The graphs draw their title and axis labels into the picture, so for
them the line is only the marker.) Opening the notebook reads the files back,
so the picture is there again, and the HTML and PDF exports contain it (inline in the page; as an image in the PDF).

Keep the folder with the notebook when you move or copy it. A saved picture whose file is missing shows as its marker line, and an
export says `picture not available`, but nothing else is lost; run the cell again to draw it. Saving deletes the `img-*.png` files
of the notebook's folder that no result refers to any more, and `C-x C-w` (save as) writes the pictures beside the new name. The
files are ordinary PNGs that any viewer opens.

## Reports: front matter, cell options, inline values, tables

A notebook can be written as a report, in the manner of R Markdown. These make it one.

**Front matter.** A block at the very top of the notebook, between two lines of `---`, gives the report its title page and settings:

```
---
title: Serum markers and NLR
author: A. Researcher
date: "2026-12-08"
toc: true
number-sections: true
---
```

Only `key: value` lines are understood (a value may be in quotes, and `#` starts a comment line); a block with anything else in it is
ordinary Markdown, not front matter. It stays the first lines of the first commentary cell, so the notebook reads and writes as it always
did, and the exports take it out of the text. `title` is the notebook's title (it wins over a first-level heading, which is then not
repeated); the HTML shows the title, then `author, date` under it, and the PDF the same. An inline expression works in a value, as in
`date: "` followed by `r (today-string)` in backticks and a closing quote, once the notebook has been run. `toc: true` adds a table of contents of the headings (`toc-depth: 2` keeps only the first two
levels; the default is 3): links in the HTML, an indented Contents list in the PDF. `number-sections: true` numbers the headings 1, 1.1, 1.2 in both. `(export-notebook cells path "html" :toc t)` overrides `toc`. Tangled
code leaves the front matter out. A notebook without front matter exports exactly as before.

**Figure options.** On the fence of a cell that makes pictures: `fig.width=500` and `fig.height=300` give the size, in pixels, a picture is
shown at in the HTML and the PDF (a pixel is 3/4 of a point; give one and the other follows the picture's proportions; a picture wider than the
page is scaled to fit), `fig.align=center` (or `left`, `right`) places it in the HTML, and `fig.cap=Words_of_the_caption` adds a caption under it (an
underscore is a space) in both the HTML and the PDF.

`fig.views=4` makes a cell that returns a 3-D graph show it from several sides: the graph as it is, and then three more turned about the z axis by
equal steps (for a count `n`, `n - 1` more); or give the views yourself, `fig.views=0:0:90,20:0:45`, each `rx:ry:rz` in degrees, in addition to the
graph as it is. The extra views are drawn into the cell's result like the first, so they are in the window, in the saved file, and in every
export (HTML, PDF, Jupyter). A graph that is not 3-D, and a cell with no graph, are unchanged; a cell that returns several 3-D graphs gets the
views of each. The option works in Lisp and Wolfram cells.

**Cell options.** Words after the language on a cell's opening fence, written `name=value`, say how the cell is run and what an
export shows of it. For example a fence that opens with `lisp echo=false results=hide` marks a cell that computes something and
shows nothing. The window always shows everything; the options act on the **HTML and PDF exports**, and `eval` on running.

| Option | Effect |
|--------|--------|
| `echo=false` | the cell's code is left out of exports |
| `results=hide` | what the cell printed is left out, but its pictures stay |
| `results=asis` | what the cell prints is treated as Markdown (so a cell can print a table or a paragraph); such a cell does not echo its values, only what it prints |
| `output=false` | the whole result, pictures too, is left out |
| `include=false` | code and result are both left out (the cell is still run) |
| `eval=false` | the cell is not run, by `C-c C-r` or by RUN-NOTEBOOK; its code is shown as an example |

`false`, `no`, `0` and `off` all mean false. The options go together with `name=` (see Using an earlier result) and `no-tangle`.
Tangling ignores them.

**Inline values.** In commentary, a code span that begins with `r` and a space, a backtick, `r (length rows)`, a backtick, is an
**inline expression**. Once the notebook has been run (`C-c C-r`, or any cell run by itself) every such span is replaced, when the
commentary is shown and when it is exported, by the value of the Lisp expression in it, worked out in the notebook's package. Run All does it
as it passes each commentary cell, so a span sees the notebook as it stood at that point, as when R Markdown is knitted; a span that fails is
tried again at the end, in case it refers to something a later cell defines. Running one cell works every span out again, as the cells have left it: variables and functions the code cells defined are there, and `cell-value` works. A string is used as it is (so it
may hold Markdown), `NIL` is `NA`, an integer is itself, other numbers have seven significant digits, and anything else is printed.
An expression that fails shows `[error: ...]` where its value should be. The file keeps the expressions, not the values;
commentary you edit shows its source until the next run, and a notebook exported without running shows the spans as code.
`(format-number p)` writes a number the way reports do (three decimals, and scientific notation for tiny p-values: `4.3e-05`);
`format-number` and the others of the data frame section are ordinary functions, so a cell can define whatever helper it likes.

**Tables.** [df->markdown](fn:df->markdown) turns a data frame into a Markdown table: `(princ (df->markdown top :columns '("marker" "p")
:caption "Top markers"))` in a cell with `results=asis` becomes a real table in the exports and a table of text in the window.
`:digits`, `:names`, `:formats`, `:max-rows` and `:na` shape it. A table can also be put in a paragraph of its own by an inline
expression, `r (df->markdown top)` in a backtick span.

## Running without a window

[run-notebook](fn:run-notebook) does what knitting does for an R Markdown file: it runs every code cell of a notebook file in order, in
a fresh package, works out the inline expressions, writes the results back to the file (with the pictures in its `_files` folder) and
exports it. It needs no terminal, so it runs from a shell script or a scheduled job:

```
neogenera --no-toplevel --eval '(exit (if (run-notebook "report.md" :export (list "html" "pdf")) 0 1))'
```

`:export` is a format or a list of formats (`"html"`, `"pdf"`, or a language to tangle). `:save nil` leaves the notebook file alone.
It stops at the first cell that fails; the error is saved in that cell's result, nothing is exported, and the second value says which
cell failed, so the exit status above is nonzero. From the Listener, `:run-notebook report.md pdf` does the same.

## Tangling and exporting

`C-c C-w` asks for a format (`html`, `pdf`, or a language) and writes the file next to the notebook's own, so `demo.md` gives
`demo.html`, `demo.pdf` or `demo.lisp`. A notebook that has never been saved asks for a file name first. From the Listener,
`:export-notebook demo.md html` does the same.

* **`html`** writes a standalone page with the commentary rendered, the code in boxes labelled with their language, and the
  results below them, pictures included.
* **`pdf`** writes the whole notebook as a PDF.
* **`ipynb`** and **`rmd`** write a Jupyter notebook (`demo.ipynb`) or an R Markdown file (`demo.Rmd`); see below.
* **A language** (`lisp`, `c`, `pascal`, `prolog`, `forth`, `fortran`, `oberon`, `asm` or `wolfram`) **tangles**: the code cells of that
  language are written in order to a source file (`demo.lisp`, `demo.c`, ...), separated by blank lines, with the commentary
  cells as comments in that language, so the file reads as the notebook did. The file is ordinary source that you can load,
  compile or hand to someone without NeoGenera. Cells with the `no-tangle` attribute are left out. Results are never included.

The cell options (above) decide what the HTML and PDF show of each cell. From Lisp: `(export-notebook cells path format)` writes the file and returns its name, and `tangle-notebook`, `notebook->html`
and `notebook->pdf` give the pieces. All take the list of cells that `read-notebook` returns.

## Jupyter and R Markdown

Notebooks can be exchanged with the tools most people use. `(read-notebook file)` and `(write-notebook file cells)` look at the file's
type, so opening `analysis.ipynb` or `report.Rmd` in a notebook window works, and `C-x C-s` saves the same kind of file. `C-c C-w`
with `ipynb` or `rmd` writes a copy next to the notebook, and `:import-notebook FILE` turns a `.ipynb` or `.Rmd` file into a Markdown
notebook (`FILE` with the type `.md`, never over a file that is there) and opens it. The functions underneath are
[ipynb->cells](fn:ipynb->cells), [cells->ipynb](fn:cells->ipynb), [rmd->notebook-text](fn:rmd->notebook-text), [cells->rmd](fn:cells->rmd)
and a small [json-parse](fn:json-parse) and [json-write](fn:json-write).

**Jupyter (nbformat 4).** Markdown and raw cells are commentary. A code cell in a language the notebook has is a code cell (the language
comes from the notebook's own metadata when it was written here, else from the kernel); code in any other language, such as Python or R,
is kept as commentary in a fenced block: nothing is lost, but it is not run. Text results (streams, `text/plain`, errors) become the cell's
result. A picture is imported when it is an 8-bit RGB PNG, which is what this system writes; other pictures, and HTML and SVG results, are
noted as not imported. Writing puts each cell's result in as a stream, its pictures as PNG outputs, and its language and attributes in
the cell's metadata, so a notebook read back is the same one. Notebook files of format 3 or earlier are refused.

**R Markdown.** The YAML header is the front matter. A chunk in one of the notebook's languages, `{lisp setup, echo=FALSE, fig.width=5}`,
becomes a code cell named `setup` with the options that mean something here: `echo`, `eval` and `include` (`TRUE` or `FALSE`), `results`
(`'hide'` or `'asis'`), `fig.width` and `fig.height` (inches, taken as 96 pixels to the inch), `fig.align` and `fig.cap`; other options are
dropped. A chunk in another engine (`{r}`, `{python}`, `{bash}`) stays as it is in the commentary, and inline `` `r expr` `` spans are the
inline expressions of this system. R Markdown keeps no results, so writing it gives the chunks without them.

## Limits

* Results are saved to the file as text, with pictures as PNG files beside it (see below); what a value looked like as a
  presentation, such as its colours, is not kept, and a reloaded result is plain text and pictures.
* Run All gives Lisp cells a fresh package; the definitions of the other languages stay in the world between runs.
* A cell runs to completion; a long computation cannot be interrupted from the notebook.
