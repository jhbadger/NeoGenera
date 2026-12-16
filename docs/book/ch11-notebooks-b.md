
## Using an earlier result: `cell-value`

Names carry over between cells *of one language*, as described above. To use the **value** of a particular earlier cell, possibly from another language, call [cell-value](fn:cell-value). There are two ways to say which cell.

**By name.** Give a code cell a name with `C-c C-s` (the header then shows `name: totals`). The name is saved in the file as an attribute of the cell's fence (` ```lisp name=totals `), so it stays with the cell however you move, edit or re-run it. Case does not matter, and `:totals`, `totals` and `"totals"` all work.

**By number.** `(cell-value 2)` is the cell whose header shows `[2]`. Numbers count runs, so re-running a cell gives it a new number, and the cell must already have run. Use names for anything you want to rely on.

Here is a cross-language example, run for real. A Lisp cell makes a list, a Wolfram cell sums it, and a Lisp cell later reads the Wolfram answer back by run number:

````markdown
```lisp name=nums
(list 1 2 3 4)
```

```output
=> (1 2 3 4)
```

```wolfram
Total[CellValue["nums"]]
```

```output
=> 10
```

```lisp
(cell-value :nums)
(list (reduce #'+ (cell-value :nums)) (cell-values :nums))
```

```output
=> (1 2 3 4)
=> (10 ((1 2 3 4)))
```
````

`cell-value` returns the cell's **first value**; [cell-values](fn:cell-values) returns the list of all of them (here a one-element list holding the list `(1 2 3 4)`). It works for C cells (the value of the last expression, as in `(list (cell-value 1) (cell-value 2))` giving `(7 60)` in the example notebook) and for Forth cells (the stack). In Wolfram cells, `CellValue[3]` and `CellValue["name"]` do the same job.

Two properties make named cells much more than a convenience:

1. **They run on demand.** If the named cell has not run in this session, which is always the case right after you open a notebook, it is run *first*, and the cells *it* uses are run in turn. A reloaded notebook therefore works from any cell without running things in order. A cell that refers to itself, directly or through others, is an error, as is a name that no cell, or more than one cell, has.
2. **Values are live objects, not copies.** A data frame, a matrix, a hash table, a fitted model: anything a cell can return can be handed on. The values are not saved in the file, which is exactly why a named cell is run again when it is needed after a reload.

This is the notebook's answer to the classic Jupyter problem that "the notebook only works if you run the cells in the right order": give the cells that produce data names, ask for them by name, and the order of execution takes care of itself.

## Results you can click

A value in a notebook result is a **presentation**, exactly as in the Listener. A left click does its default action (a data frame opens as a table in the Data Frame Inspector, a graph in a Graph window), and a right click offers a menu of everything you can do with it. Links in commentary cells work the same way. Pointing at one shows what a click will do in the line at the bottom.

A graph is a result you can click, too. It opens in a Graph window, larger; a 3-D graph can be turned there with the arrow keys or by dragging with the mouse, and then drawn again in the cell with the rotation the window names (see the Graphics chapter).

## Pictures in results

A cell that draws a graph or an image (`graph-histogram`, `graph-scatter`, `ggplot`, `draw-image`...) shows it in its result, in a terminal that can show images. Elsewhere a `graph-*` plot shows as its text plot, and a `ggplot` is drawn in half blocks. [run-notebook](fn:run-notebook), which has no terminal, keeps every graph as a picture, so its saved results and exports always have them.

When you save the notebook, each picture is written as a PNG file in a folder beside the notebook, named after it: `report.md` gets `report_files/`. In the saved result, each row of the picture becomes a line such as

```text
![](report_files/img-1F6DFABD-640x360.png#0/18/64)
```

The marker names the file, then gives the row of the picture this line stands for (`#0`) and, as far as I can tell from the output, the picture's size in character cells (`18/64`: 18 rows, 64 columns); the manual does not spell the fields out. Text that stood beside the row is kept in front of the marker. Opening the notebook reads the files back, so the picture reappears, and the HTML and PDF exports contain it (inline in the page; as an image in the PDF).

Because a picture takes several screen rows, a figure's `output` block has a run of such lines. Here is the saved result of a histogram, shortened:

````markdown
```lisp fig.width=480 fig.cap=Length_by_dose
(graph-histogram (df-col *tooth* "len") :title "Tooth length")
```

```output
![](report_files/img-1F6DFABD-640x360.png#0/18/64)
![](report_files/img-1F6DFABD-640x360.png#1/18/64)
...
![](report_files/img-1F6DFABD-640x360.png#17/18/64)
```
````

(The real block has all 18 lines.) The graphs draw their own title and axis labels into the picture, so for them the line is only the marker.

> **Gotcha** Keep the `_files` folder with the notebook when you move or copy it. A saved picture whose file is missing shows as its marker line, and an export says `picture not available`; nothing else is lost, and running the cell again redraws it. Saving also *deletes* `img-*.png` files in that folder which no result refers to any more, so do not keep unrelated files by that name pattern there. `C-x C-w` (save as) writes the pictures beside the new name.

### Figure options

Options on the fence of a cell that makes pictures steer how they appear in the exports:

| Option | Effect |
|--------|--------|
| `fig.width=500`, `fig.height=300` | Size in pixels at which the picture is shown in HTML and PDF. Give one and the other follows the picture's proportions; a picture wider than the page is scaled to fit. |
| `fig.align=center` | Alignment in HTML (`left`, `center`, `right`). |
| `fig.cap=Words_of_the_caption` | A caption under the picture, in HTML and PDF. An underscore stands for a space. |
| `fig.views=4` | For a cell that returns a 3-D graph: show it from several sides. The graph as it is, plus three more turned about the z axis by equal steps. Or give your own views, `fig.views=0:0:90,20:0:45`, each `rx:ry:rz` in degrees, *in addition to* the graph as it is. |

In the example earlier, `fig.width=480` rendered the 640-pixel-wide histogram at `width="480" height="270"` in the HTML, and the caption `Length_by_dose` became "Length by dose". `fig.views` works in Lisp and Wolfram cells; the extra views are drawn into the cell's result like the first, so they are in the window, in the saved file, and in every export. (When I ran a `fig.views=2` cell on `graph-function3d` it saved two PNG files, one per view.)

## Reports: front matter, cell options, inline values, tables

The features so far make a good worksheet. The ones in this section make it a *report*, in the manner of R Markdown.

### Front matter

A block at the very top of the notebook between two lines of `---` gives the report its title page and settings:

```text
---
title: Tooth growth report
author: A. Researcher
date: "2026-12-16"
toc: true
number-sections: true
---
```

Only `key: value` lines are understood. A value may be in quotes, and `#` starts a comment line; a block containing anything else is ordinary Markdown, not front matter. The block stays the first lines of the first commentary cell, so the notebook reads and writes as it always did, and the exports take it out of the text. The settings:

| Key | Effect |
|-----|--------|
| `title` | The notebook's title. It wins over a first-level heading, which is then not repeated. |
| `author`, `date` | Shown as a byline (`author, date`) under the title in HTML and PDF. |
| `toc: true` | Adds a table of contents of the headings: links in HTML, an indented Contents list in PDF. |
| `toc-depth: 2` | Keeps only the first two heading levels in the table of contents (default 3). |
| `number-sections: true` | Numbers the headings 1, 1.1, 1.2 in both formats. |

`(export-notebook cells path "html" :toc t)` overrides `toc`. Tangled code leaves the front matter out. A notebook with no front matter exports exactly as it always did. You can read the metadata from Lisp: [nb-front-matter](fn:nb-front-matter) returns it as an association list, and [notebook-title](fn:notebook-title) gives the title:

```text
(("title" . "Tooth growth report") ("author" . "A. Researcher") ("date" . "2026-12-16")
 ("toc" . "true") ("number-sections" . "true"))
```

An inline expression works in a value too, so `date: "` followed by an inline expression and a closing quote can stamp the date of the run.

> **Gotcha** The manual's example for this uses a helper called `today-string`. In 1.1.0 there is no function by that name: the span exports as `[error: The function TODAY-STRING is undefined]`. Define your own date function in an early cell (or put a literal date in the front matter) before relying on the idea.

### Cell options

Words after the language on a fence of the form `name=value` say how the cell is run and what an export shows of it. The window always shows everything; the options act on the **HTML and PDF exports**, and `eval` on running.

| Option | Effect |
|--------|--------|
| `echo=false` | The cell's code is left out of exports. |
| `results=hide` | What the cell printed is left out, but its pictures stay. |
| `results=asis` | What the cell prints is treated as Markdown (so a cell can print a table or a paragraph). Such a cell does not echo its values, only what it prints. |
| `output=false` | The whole result, pictures too, is left out. |
| `include=false` | Code and result are both left out (the cell is still run). |
| `eval=false` | The cell is not run by `C-c C-r` or by `run-notebook`; its code is shown as an example. |

`false`, `no`, `0` and `off` all mean false. The options combine with `name=` and `no-tangle`. Tangling ignores them. The typical "setup" cell, which loads data and defines helpers but shows nothing, is `lisp echo=false results=hide`; a computation whose answer you describe in prose is `lisp include=false`.

> **Tip** `static` and `eval=false` are cousins with different jobs. `static` makes the block *commentary* (never a cell, never run, no result slot). `eval=false` keeps a real cell that you can switch back on by deleting the option. Use `static` for code that illustrates and cannot run; use `eval=false` for code that could, but should not, in this notebook.

### Inline values

In commentary, a code span that begins with `r` and a space, as in `` `r (length rows)` ``, is an **inline expression**. Once the notebook has been run (`C-c C-r`, or any cell run by itself) every such span is replaced, when the commentary is shown and when it is exported, by the value of the Lisp expression, computed in the notebook's package. Run All evaluates spans as it passes each commentary cell, so a span sees the notebook as it stood at that point, as when R Markdown is knitted; a span that fails is retried at the end, in case it refers to something a later cell defines. Running one cell evaluates every span again, as the cells have left it, so variables, functions and `cell-value` all work.

How values are shown: a string is used as it is (so it may hold Markdown), `NIL` is `NA`, an integer is itself, other numbers get seven significant digits, and anything else is printed. A failing expression shows `[error: ...]` where its value belongs. Here is a real test of each case, with the HTML that came out:

````markdown
Bad span: `r (/ 1 0)` and later-defined: `r later` and nil: `r nil`
and a string: `r (format nil "**~D**" 3)` and a float `r (/ 22 7.0)` int `r (* 6 7)`.
````

```text
Bad span: [error: Division by zero] and later-defined: 42 and nil: NA and a string:
**3** (rendered bold) and a float 3.142857 int 42.
```

The file keeps the *expressions*, not the values; commentary you edit shows its source until the next run, and a notebook exported without running shows the spans as code. `(format-number p)` writes a number the way reports do: three decimals, and scientific notation for tiny p-values (`4.3e-05`). It is an ordinary function, as are the others in the data-analysis toolkit, so a cell may define whatever helper it likes.

### Tables from data frames

[df->markdown](fn:df->markdown) turns a data frame into a Markdown table. Put it in a cell with `results=asis`, and the table becomes a real table in the exports (and a table of text in the window):

````markdown
```lisp results=asis
(princ (df->markdown (cell-value :means) :digits 2 :caption "Cell means"))
```
````

Its keywords `:columns`, `:digits`, `:names`, `:formats`, `:max-rows`, `:caption` and `:na` shape the table. A table can also sit in a paragraph of its own through an inline expression, `` `r (df->markdown top)` ``.

## A complete example

Now we put the pieces together in one report. The data are the built-in `toothgrowth` set (the effect of vitamin C dose and delivery method on guinea-pig tooth growth), which the next chapter explores properly; here it is just material. Save the following as `report.md`. It has front matter, a hidden setup cell, a named cell, inline values, a table, a figure, cells in three other languages, and a cell that is switched off:

````markdown
---
title: Tooth growth report
author: A. Researcher
date: "2026-12-16"
toc: true
number-sections: true
---

# Introduction

This report looks at the `toothgrowth` dataset: `r (df-nrow (load-dataset "toothgrowth"))` guinea pigs, three doses of vitamin C, two delivery methods.

```lisp name=tooth echo=false results=hide
(defparameter *tooth* (load-dataset "toothgrowth"))
(defun group-mean (supp)
  (mean (df-col (df-filter *tooth* (lambda (row) (string= (funcall row "supp") supp))) "len")))
(defun tooth-len (supp)
  (df-col (df-filter *tooth* (lambda (row) (string= (funcall row "supp") supp))) "len"))
*tooth*
```

# Cell means

```lisp name=means
(df-summarize *tooth* '("supp" "dose") (list "mean" #'mean "len") (list "sd" #'std-dev "len"))
```

The two supplement means are `r (group-mean "OJ")` (OJ) and `r (group-mean "VC")` (VC).

```lisp results=asis
(princ (df->markdown (cell-value :means) :digits 2 :caption "Cell means"))
```

# A test

```lisp
(defparameter *tt* (t-test (tooth-len "OJ") :y (tooth-len "VC")))
(htest-p-value *tt*)
```

The Welch test gives p = `r (format-number (htest-p-value *tt*))`.

# A picture

```lisp fig.width=480 fig.cap=Length_by_dose
(graph-histogram (df-col *tooth* "len") :title "Tooth length")
```

# Other languages

A Prolog cell and a Forth cell, just to show they share the document:

```prolog
edge(a, b). edge(b, c).
path(X, Y) :- edge(X, Y).
path(X, Z) :- edge(X, Y), path(Y, Z).
?- path(a, W).
```

```forth
: sq dup * ;
7 sq .
```

```wolfram
Integrate[x^2, x]
```

```lisp eval=false
(this-would-fail)
```
````

Notice what the notebook does *not* contain: no results, no hidden state, no output files. It is source. Now run it without a window. `run-notebook` is the notebook's "knit": it runs every cell in order in a fresh package, evaluates the inline expressions, writes the results back into the file, and exports.

```lisp
(run-notebook "/tmp/ngwork/ch11/report.md" :export (list "html" "pdf" "lisp"))
```

```text
/tmp/ngwork/ch11/report.md: ran 8 cells, wrote /tmp/ngwork/ch11/report.md,
  wrote /tmp/ngwork/ch11/report.html, wrote /tmp/ngwork/ch11/report.pdf,
  wrote /tmp/ngwork/ch11/report.lisp
(T ("/tmp/ngwork/ch11/report.md" "/tmp/ngwork/ch11/report.html"
    "/tmp/ngwork/ch11/report.pdf" "/tmp/ngwork/ch11/report.lisp"))
```

(The first line is one line in the real output; wrapped here.) Eight cells ran; the ninth, `eval=false`, was skipped. The function returns two values: `T` and the list of files written. Alongside the notebook it created a `report_files/` folder holding the histogram's PNG. Let us look at what was written back into `report.md`. The setup cell's saved result is the first thing that stands out:

````markdown
```lisp name=tooth echo=false results=hide
...
*tooth*
```

```output
=> *TOOTH*
=> GROUP-MEAN
=> TOOTH-LEN
=> #<DFRAME 60 rows x 3 columns>
     len supp    dose 
 4.20000   VC 0.50000 
11.50000   VC 0.50000 
...
... 50 more rows
```
````

(Some rows trimmed.) The file *does* hold everything the cell printed: `echo=false` and `results=hide` only affect the *exports*. The cell means and the test:

````markdown
```output
=> #<DFRAME 6 rows x 4 columns>
supp    dose     mean      sd 
  VC 0.50000  7.98000 2.74663 
  VC 1.00000 16.77000 2.51531 
  VC 2.00000 26.14000 4.79773 
  OJ 0.50000 13.23000 4.45971 
  OJ 1.00000 22.70000 3.91095 
  OJ 2.00000 26.06000 2.65506 
```
````

```text
=> *TT*
=> 0.06063450788093464
```

and the `results=asis` cell, which printed Markdown:

````markdown
```output
*Cell means*

| supp | dose | mean | sd |
| --- | ---: | ---: | ---: |
| VC | 0.50 | 7.98 | 2.75 |
| VC | 1.00 | 16.77 | 2.52 |
| VC | 2.00 | 26.14 | 4.80 |
| OJ | 0.50 | 13.23 | 4.46 |
| OJ | 1.00 | 22.70 | 3.91 |
| OJ | 2.00 | 26.06 | 2.66 |
```
````

The Prolog and Forth cells gave what we expected (`W = b`, `W = c`, and `49`), and the Wolfram cell `=> x^3/3`. The `eval=false` cell has no result at all.

### What the HTML looks like

Opening `report.html` in a browser shows a title, the byline, a table of contents with working links, numbered sections, and so on. Here is the body, with the stylesheet and the inline image data trimmed:

```text
<h1 class="title">Tooth growth report</h1>
<p class="byline">A. Researcher, 2026-12-16</p>
<div class="toc"><p>Contents</p><ul>
<li class="l1"><a href="#sec-1">1 Introduction</a></li>
<li class="l1"><a href="#sec-2">2 Cell means</a></li>
<li class="l1"><a href="#sec-3">3 A test</a></li>
<li class="l1"><a href="#sec-4">4 A picture</a></li>
<li class="l1"><a href="#sec-5">5 Other languages</a></li>
</ul></div>
<h1 id="sec-1">1 Introduction</h1>
<p>This report looks at the <code>toothgrowth</code> dataset: 60 guinea pigs, three doses ...</p>
<h1 id="sec-2">2 Cell means</h1>
<p class="lang">lisp</p>
<pre class="cell"><code>(df-summarize *tooth* ...)</code></pre>
<pre class="output"><code>=> #<DFRAME 6 rows x 4 columns> ...</code></pre>
<p>The two supplement means are 20.66333 (OJ) and 16.96333 (VC).</p>
<p><em>Cell means</em></p>
<table>
<tr><th>supp</th><th>dose</th><th>mean</th><th>sd</th></tr>
<tr><td>VC</td><td>0.50</td><td>7.98</td><td>2.75</td></tr>
...
```

(Angle brackets are shown as they are in the page source; inside the `<code>` blocks the file escapes them as `&lt;` and `&gt;`.) Four things to check against the source notebook:

* The first cell (the setup cell) is **absent**: `echo=false` hid the code and `results=hide` the output.
* The inline spans became numbers: `60`, `20.66333`, `16.96333`, and, further on, `p = 0.061` from `format-number`.
* The `results=asis` cell's printed Markdown became a real `<table>`, and its code was shown as an ordinary cell above it.
* The figure became `<div class="figure"><img ... width="480" height="270" ...>` followed by `<p class="caption">Length by dose</p>`, with the PNG embedded in the page, so `report.html` is a single self-contained file.

The page uses a plain serif body, a monospace code block with a grey bar, and labelled boxes for each language, which is why every code cell in the HTML is preceded by `<p class="lang">lisp</p>` (or `prolog`, `forth`, `wolfram`).

### The tangled source

The third export, `"lisp"`, is **tangling**: the Lisp cells in order, separated by blank lines, with the commentary as `;;` comments. Results are never included, and the cell options are ignored:

```text
;; Tangled from the notebook: Tooth growth report

;; # Introduction
;; 
;; This report looks at the `toothgrowth` dataset: `r (df-nrow ...)` guinea pigs ...

(defparameter *tooth* (load-dataset "toothgrowth"))
(defun group-mean (supp) ...)
(defun tooth-len (supp) ...)
*tooth*

;; # Cell means

(df-summarize *tooth* '("supp" "dose") (list "mean" #'mean "len") (list "sd" #'std-dev "len"))

;; The two supplement means are ...

(princ (df->markdown (cell-value :means) :digits 2 :caption "Cell means"))
...
(this-would-fail)
```

Look at the last line. The `eval=false` cell is in the tangled file, and so is the `echo=false` setup cell, because tangling ignores options. That is deliberate (the source is the source) but it means you must use `no-tangle` to keep a cell out of the tangled file. Note, too, that the Prolog, Forth and Wolfram cells are *not* in `report.lisp`; tangling takes one language at a time. The tangled files for those languages would be `report.pl`, `report.fs` and `report.wl`; the file extension per language is listed below.

### What the PDF holds

The PDF is produced from the same cell list. Its pieces are a title, a byline, an indented "Contents" list, numbered headings, code in an indented block, results quoted with `>`, tables as aligned columns, and the figure as an image at the size you asked for with a "Figure:" caption. It is a straightforward, text-oriented document, with no fancy typography, and is meant for archiving and reading, not for publication layout. For a polished document, export to HTML and convert, or tangle and typeset elsewhere.

> **Gotcha** The PDF and HTML exports use the results *saved in the notebook* and the spans' values from the *last run*. If you export a notebook you have never run (for example with `:export-notebook` on a freshly edited file), the cells show no results and inline spans appear as literal code. When in doubt, use `run-notebook`, which always runs first.

## Running without a window

`run-notebook` needs no terminal, so it runs from a shell script, a scheduled job, or a build rule. From a shell:

```text
neogenera --no-toplevel --eval '(exit (if (run-notebook "report.md" :export (list "html" "pdf")) 0 1))'
```

The `:export` argument is a format or a list of formats (`"html"`, `"pdf"`, or a language name to tangle). `:save nil` leaves the notebook file alone (the results are computed but not written back), and `:quiet t` suppresses the one-line summary. From the Listener, `:run-notebook report.md pdf` does the same.

### When a cell fails

It stops at the first cell that fails. The error is saved in that cell's result, **nothing is exported**, and the second value says which cell failed, so the exit status in the shell line above is non-zero. Here is a three-cell notebook whose second cell is `(car 5)`:

```lisp
(run-notebook "/tmp/ngwork/ch11/fail/bad.md" :export "html")
```

```text
/tmp/ngwork/ch11/fail/bad.md: cell 3 failed: Error: The value 5 is not of type LIST
```

and the function returns `NIL` and the message `"cell 3 failed: Error: ..."`. Two details. First, "cell 3" counts *all* cells, commentary included (here: the heading is cell 1, `(+ 1 2)` is 2, `(car 5)` is 3). Second, the notebook file *is* saved even though the run failed, with the results so far and the error inside the failing cell; the third cell has no result:

````markdown
```lisp
(car 5)
```

```output
Error: The value 5 is not of type LIST
```

```lisp
(print "never")
```
````

That makes failing runs easy to diagnose: open the saved file and read down to the first `Error:`. And since no export was written, a stale report from a previous good run is left alone rather than overwritten by a broken one, which is what you want from a nightly job.

### Where relative files are found

When a cell reads a file by a relative name, where does NeoGenera look? In **the directory of the notebook**, not the directory you started the session in. The notebook binds `*default-pathname-defaults*` to its own directory while a cell runs, so a notebook and its data can live together in a folder and be moved together. A real check, with `data.csv` beside `nb.md`:

````markdown
```lisp
(df-nrow (read-csv "data.csv"))
```

```output
=> 2
```

```lisp
*default-pathname-defaults*
```

```output
=> #P"/tmp/ngwork/ch11/cwd/"
```
````

This holds in the window and in `run-notebook` (the demonstration above is the headless one; the window code binds the variable the same way). A notebook with no file yet (never saved) has no directory, and uses the session's.

> **Tip** Treat the notebook's folder as the project root. Put the data in `data/` beside the notebook, read it as `"data/trial.csv"`, and the same notebook runs unchanged in the window, in a nightly job, and on a colleague's machine.

## Exporting, tangling and the Listener commands

`C-c C-w` asks for a format and writes the file next to the notebook's own, so `demo.md` gives `demo.html`, `demo.pdf`, `demo.lisp`... A notebook that has never been saved asks for a file name first. The Listener equivalents: `:export-notebook demo.md html` and `:run-notebook demo.md pdf`. From Lisp:

```lisp
(export-notebook (read-notebook "demo.md") "demo.md" "html")
```

returns the name of the file written. The pieces are also available separately as `tangle-notebook`, `notebook->html` and `notebook->pdf`; each takes the list of cells that `read-notebook` returns.

| Format | Output file | Notes |
|--------|-------------|-------|
| `html` | `name.html` | Standalone page; commentary rendered; code in labelled boxes; results below; pictures inline. |
| `pdf` | `name.pdf` | The whole notebook as a PDF. |
| `ipynb` | `name.ipynb` | A Jupyter notebook (see below). |
| `rmd` | `name.Rmd` | An R Markdown file. |
| `lisp` | `name.lisp` | Tangled Lisp. |
| a language name | `name.c`, `.pas`, `.pl`, `.fs`, `.f`, `.Mod`, `.asm`, `.wl` | Tangled source of that language: c, pascal, prolog, forth, fortran, oberon, asm, wolfram, in that order. |

In a tangled file, the commentary appears as comments in that language: `;;` for Lisp, `//` for C, `{ ... }` for Pascal, `%` for Prolog, `\` for Forth, `C` in column 1 for FORTRAN, `(* ... *)` for Oberon and Wolfram, `;` for assembler. (I ran the Lisp, Prolog, Forth and Wolfram forms; the others are as the source table lists them.) The file is ordinary source you can load, compile, or hand to someone who has never heard of NeoGenera. That is the notebook's literate-programming side: write the explanation and the program together, and tangle out the program.

## Jupyter and R Markdown

Notebooks exchange with the two tools most people already use. [read-notebook](fn:read-notebook) and [write-notebook](fn:write-notebook) look at the file's type, so opening `analysis.ipynb` or `report.Rmd` in a notebook window works, and `C-x C-s` saves the same kind of file. `C-c C-w` with `ipynb` or `rmd` writes a copy beside the notebook. `:import-notebook FILE` turns a `.ipynb` or `.Rmd` file into a Markdown notebook (the same name with the type `.md`, *never over a file that is there*) and opens it. From Lisp, `(import-notebook "r.Rmd" "r.md")` does the conversion and returns the file written (it refuses if the output already exists).

The functions underneath are [ipynb->cells](fn:ipynb->cells), [cells->ipynb](fn:cells->ipynb), [rmd->notebook-text](fn:rmd->notebook-text), [cells->rmd](fn:cells->rmd), and a small JSON reader and writer, [json-parse](fn:json-parse) and [json-write](fn:json-write).

### Jupyter (nbformat 4)

* Markdown and raw cells are commentary.
* A code cell in a language the notebook has is a code cell. The language comes from the notebook's own metadata if it was written here, else from the kernel. Code in any other language (Python, R) is kept as commentary in a fenced block: nothing is lost, but it is not run.
* Text results (streams, `text/plain`, errors) become the cell's result. A picture is imported when it is an 8-bit RGB PNG, which is what this system writes; other pictures, and HTML and SVG results, are noted as not imported.
* Writing puts each cell's result in as a stream, its pictures as PNG outputs, and its language and attributes in the cell's metadata, so a notebook read back is the same one. Notebook files of format 3 or earlier are refused.

When I exported the report above with `(export-notebook cells path "ipynb")`, the first code cell came out like this (trimmed):

```text
{
 "cell_type": "code",
 "execution_count": null,
 "metadata": {
  "neogenera": {
   "language": "lisp",
   "attrs": "name=tooth echo=false results=hide"
  }
 },
 "outputs": [
  { "output_type": "stream", "name": "stdout",
    "text": [ "=> *TOOTH*\n", "=> GROUP-MEAN\n", ... ] }
 ],
 "source": [ "(defparameter *tooth* (load-dataset \"toothgrowth\"))\n", ... ]
}
```

The `metadata.neogenera` object is how the language and the options travel. Reading the file back in NeoGenera restores the language and options from that metadata. (I did not test the file in Jupyter itself; expect it to be useful there as a record of the code and results, not to run Lisp.)

### R Markdown

The YAML header is the front matter. A chunk in one of the notebook's languages becomes a code cell: `{lisp setup, echo=FALSE, fig.width=5}` is a cell named `setup` with the options that mean something here (`echo`, `eval` and `include` as `TRUE`/`FALSE`; `results` as `'hide'` or `'asis'`; `fig.width` and `fig.height` in inches, taken as 96 pixels to the inch; `fig.align`; `fig.cap`). Other options are dropped. A chunk in another engine (`{r}`, `{python}`, `{bash}`) stays as it is in the commentary. Inline `` `r expr` `` spans are the inline expressions of this system, which is why a report written for R can often be adapted by changing the chunk engine. R Markdown keeps no results, so writing it gives chunks without them. Our report, exported with `rmd`, begins like this:

````markdown
```{lisp tooth, echo=FALSE, results='hide'}
(defparameter *tooth* (load-dataset "toothgrowth"))
...
```

# Cell means

```{lisp means}
(df-summarize *tooth* '("supp" "dose") (list "mean" #'mean "len") (list "sd" #'std-dev "len"))
```

```{lisp, results='asis'}
(princ (df->markdown (cell-value :means) :digits 2 :caption "Cell means"))
```
````

and importing that `.Rmd` back (`import-notebook`) reproduces the original `report.md` cells, with the options restored (`echo=false results=hide`).

> **Note** The round trip is faithful for what NeoGenera understands. What it does not understand is kept as commentary, not discarded, so importing a notebook full of Python is safe, if not very useful.

## Notebooks as a way of working

A few practices, collected from the things above:

1. **Name your producers.** Any cell that makes a dataset, a fit or a table that later cells need should have a name. Then `C-c C-x`, `cell-value` and run-on-demand do the right thing.
2. **Start with a hidden setup cell.** `echo=false results=hide` with the `defparameter`s and helpers keeps reports clean without losing the code.
3. **Run from the top before you save.** `C-c C-r` in a fresh package finds the hidden dependency on something you evaluated in the Listener and forgot to put in a cell.
4. **Write numbers as inline values.** A report with `r (format-number p)` cannot disagree with its own analysis.
5. **Use `run-notebook` in a script** as the single command that makes the report, and check its exit status.
6. **Keep the folder together**: notebook, `_files` folder, data.

## Limits and loose ends

* Results are saved as text, with pictures as PNG files beside the notebook. What a value looked like as a presentation (its colours, its click action) is not kept, and a reloaded result is plain text and pictures.
* Run All gives Lisp cells a fresh package; the definitions of the other languages stay in the world between runs.
* A cell has no standard input.
* The `static` and `no-tangle` attributes are bare words; every other option is `name=value`.
* "Presentation" in this chapter means the clickable-object sense, as in the Listener. The notebook has no slide-show mode.
* Two statements in the built-in manual disagree with the system: its note that only the last form's values appear (see "What a result looks like"), and its limit that a long computation cannot be interrupted (`C-g` does it).

## Exercises

1. **Reproduce the report.** Save the example `report.md` (or write your own around another built-in dataset, `mtcars` or `iris`), then run it with `(run-notebook "report.md" :export (list "html" "lisp"))`. Open the HTML. Which cells are hidden? Change `echo=false` to `echo=true` on the setup cell, re-run, and compare.
2. **Cross-language values.** Write three cells: a Lisp cell named `xs` returning `(list 3 1 4 1 5 9 2 6)`; a Wolfram cell that returns `Total[CellValue["xs"]]`; and a Lisp cell that uses `(cell-value 2)` to compute twice the Wolfram answer. Run them with `run-notebook` and read the saved results. Then move the Wolfram cell to the very top, ahead of the cell it refers to. The Wolfram cell still works, because a named cell is run on demand (a test of this gave `=> 31`). Now look at the third cell: if it says `(cell-value 1)` or any other run number, does it survive the reordering? (In a test, it failed with `No cell [1] has been run in this session`.) Fix it by giving the Wolfram cell a name and asking for it by name.
3. **Break it on purpose.** Add a cell that evaluates `(/ 1 0)` to a notebook and run it with `run-notebook`. What does the function return? What is saved in the file, and is a new HTML written? Now give that cell `eval=false` and try again.
4. **Where is the data?** Put a small CSV in a subdirectory next to a notebook and read it with a relative path from a cell. Start NeoGenera from a *different* directory and run the notebook. Print `*default-pathname-defaults*` from a cell to see what the notebook used.
5. **Tangle and load.** Write a notebook in which three Lisp cells define functions and two commentary cells explain them. Tangle it with `(export-notebook (read-notebook "lib.md") "lib.md" "lisp")`, then `(load "lib.lisp")` in a fresh session. Mark one cell `no-tangle` and confirm it is missing.

## Where next

The notebook is a delivery vehicle: the next chapter fills it with real work, taking a dataset from file to fitted model with data frames, tests and regression, and uses the report features from this chapter to present the results. For the reference form of everything here, `:doc notebook-manual` has the keys and options, and `:doc wolfram-manual` has the details of Wolfram cells, including `CellValue`.
