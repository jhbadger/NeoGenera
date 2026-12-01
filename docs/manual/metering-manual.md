# The Metering Interface

Metering measures where a program spends its time. NeoGenera's Metering Interface follows Genera's: you meter a form, choose
a *metering type* for how the data is collected and shown, read the results as a table of *output fields*, and keep a history
of runs to compare. It lives in the Listener (commands) and in a window (`F9 %`, or `:metering`).

## A first run

```lisp
(defun leaf (n) (let ((x 0)) (dotimes (i n) (incf x i)) x))
(defun mid (n) (leaf n) (leaf (* 2 n)))
(defun top (n) (mid n) (mid n) (mid n))

(show-metering-run (meter-form (top 100000) :type :call-tree))
```

That is the Lisp form, which works everywhere. In the window system (`--ui`) the Listener also takes it as a command, and prints
the same table: `:meter form (top 100000) :type call-tree`. The commands in this manual (`:meter form`, `:show metering run`, ...) exist only there:
the plain line Listener reads Lisp forms and knows just `:help`, `:quit`, `:package`, `:apropos` and `:time`, so use the functions
([meter-form](fn:meter-form), [show-metering-run](fn:show-metering-run), [describe-metering-run](fn:describe-metering-run),
[delete-metering-run](fn:delete-metering-run), [repeat-metering-run](fn:repeat-metering-run), [metering-add-output-field](fn:metering-add-output-field),
[metering-delete-output-field](fn:metering-delete-output-field)) there.

```
Metering run 1: Call Tree of (TOP 100000)  (165.805 ms)
Function   Calls Inclusive Time Inclusive Time Exclusive Time Exclusive Time Exclusive Time
           Total          Total           %Run          Total           %Run           /Run
↓ TOP          1     165.793 ms         100.0%           5 us           0.0%
  ↓ MID        3     165.788 ms         100.0%           7 us           0.0%
    • LEAF     6     165.781 ms         100.0%     165.781 ms         100.0%     ██████████
```

`meter-form` returns the run (and then the values of the form), and [show-metering-run](fn:show-metering-run) displays it. The marker in front of each call-tree node says whether its children are
shown: a down arrow all of them, a right arrow none, a left-right arrow some, a dot that it has none. **Click a marker** to open or
close the node.

## What is metered

By default, every function you defined: anything defined since the system image was built, at the Listener or from a file. The
system's own functions are not metered, so the results are about your program. To meter other functions, name them with
`:functions foo,bar` (the form is then metered only within those, system functions included, as long as they are called through
their names: a call the compiler open-coded cannot be seen). With `:only-when-enabled yes` only code inside
[with-metering-enabled](fn:with-metering-enabled) is metered, which lets you edit a function to bracket the part you care about.
`:runs 3` runs the form three times and meters only the last, to skip cold-start effects. Metering time is wall-clock
microseconds, and it adds overhead of its own per call, so very short functions look slower than they are.

## Metering types

| Type | How the data is collected | Shown |
|---|---|---|
| `function-call` | every entry to and exit from each metered function | one row per function: calls, inclusive time, exclusive time |
| `call-tree` | the same | the calling sequence as a tree; a function called from two places has two nodes |
| `statistical-function-call` | the statistical profiler samples the running program (`:interval` microseconds apart, 1000 by default) | one row per function; no call counts (sampling cannot count) |
| `statistical-call-tree` | the same samples | the sampled calling sequences as a tree |

The statistical types sample only at function calls and loop back-edges (that is how the profiler works), so code that spends its time in long
loops without calls is under-sampled; such a run is flagged with a warning when it has taken far fewer samples than its length allows, and
the deterministic types are the answer. Start with `function-call` or `call-tree`. For a long run, where metering every call is too slow, sample instead and then narrow
the scope with `with-metering-enabled`. Statistical metering sees only compiled functions. *Page Fault* and *Statistical Program Counter*
metering need a paging system and program-counter hardware that this system does not have; asking for them says so.

*Inclusive* time is the time in a function including the functions it called, *exclusive* time excludes them: the inclusive time of
a function is its exclusive time plus the inclusive times of its callees. For a recursive function the inclusive time is counted once.

## Output fields

The columns of the table are output fields; each has subfields, which are the columns themselves.

| Field | Subfields |
|---|---|
| `calls` | `total` |
| `inclusive-time`, `exclusive-time` | `total`, `%run` (a percentage of the whole run), `/run` (a bar), `avg` (per call), `%root` (a percentage of the node the display is hoisted to) |

Commands change the display of the current run: `:add output field FIELD [SUBFIELD...]`, `:delete output field FIELD`,
`:add output subfield FIELD SUB`, `:delete output subfield FIELD SUB`, `:describe output field FIELD [SUB]`. To customise several fields without
the display updating each time, `:lock results display`, then `:unlock results display`. `:set default output fields for type` makes the
current run's fields the default for later runs of its type, and `:set output fields of run from defaults` puts a run back to the defaults.
Click a column heading to describe the field; the right button offers *Delete output field* and *Delete output subfield*.

## Exploring a call tree

A call-tree display shows the nodes that account for at least 1% of the run, and you open or close the rest. Right-click a marker for the menu
(or call the Lisp function in brackets):

| Command | Effect |
|---|---|
| Show node children (click) | open a closed node, or close an open one |
| Show all node descendants | open everything below ([metering-show-all-node-descendants](fn:metering-show-all-node-descendants)) |
| Hide node children | close it ([metering-hide-node-children](fn:metering-hide-node-children)) |
| Hide node | remove it and everything below ([metering-hide-node](fn:metering-hide-node)) |
| Hide all but path to this node | show only the path from the root ([metering-hide-all-but-path](fn:metering-hide-all-but-path)) |
| Hoist node | display the subtree as if the node were the root ([metering-hoist-node](fn:metering-hoist-node)); `:dehoist` goes back up one level |
| Set indentation depth | do not indent the first levels ([metering-set-indentation-depth](fn:metering-set-indentation-depth)), when the names are pushed off the edge |

After hoisting, add the `%root` subfield to see times relative to the new root.

## The history

Each run is kept until you delete it. `:show metering history` lists them (the current one in bold; click one to show it), `:show metering run N` displays
one, `:describe metering run N` says when it ran, what was metered and with what parameters, `:repeat metering run N` meters the same form again, and
`:delete metering run N` forgets it. Output goes to wherever the command's output goes: use `(show-metering-run run :stream s)` to send a table to a stream or
string, for a file or a buffer.

## The Metering window

`F9 %` (or `:metering`) opens a window with the history on top and the results of the current run below. Everything in it is clickable as above; the keys are
`R` repeat the current run, `X` delete it, `D` dehoist, `G` refresh, `Q` quit. Changing the display of a run, in the window or by a command, refreshes it.
Starting a run is a Listener command (`:meter form ...`), because the form needs the Listener's reader and package.

## Differences from Genera

No page-fault or program-counter metering, no *Process Time* (there is one interpreter lock, so wall time is the run's time), no consing fields (the
heap does not count allocation per function), and no *Expand Field* or histograms (so no `RAvg` and no error subfields). The window starts runs through
the Listener rather than its own command menu. Functions metered are those called through their names, and the user-defined ones by default, since the
whole system is not wrapped.
