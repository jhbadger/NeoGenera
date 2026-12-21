# The Window System

`bin/neogenera --ui` starts a text window system in the terminal: overlapping or tiled windows, a mouse,
colour themes and a Genera-style status line.

## Keys and mouse

| Key | Action |
|---|---|
| F6 or Meta-o | next window |
| F7 or Meta-t | re-tile: horizontal, vertical, main and stack, grid |
| F8 | next colour theme: classic, green, amber, mono |
| F9, then a letter | **select** an activity, like Genera's SELECT key: `L` Listener, `E` Editor, `P` Peek, `F` Files, `D` Documentation, `I` Inspector, `S` Settings, `A` Game Boy tile art |
| F10 | quit: asks first (and mentions modified buffers and background processes); F10 again or `y` quits, any other key cancels |
| F11 | **copy/paste**: show the focused window alone and give the mouse to the terminal, to select and copy its text; any key returns |

F9 followed by a letter brings the most recent window of that kind to the front; if one is already selected
it goes to the next one, and if there is none it opens one (the Inspector only opens with `:inspect`).
F9 followed by Control and the letter always opens a new one, as Genera's c-SELECT did: F9 C-l starts another
Listener and F9 C-e another Editor, each placed a little below and to the right of the last. Commands that show a
file, such as going to a definition, still use the first Editor. A letter that a terminal sends as another
key (C-i is Tab, C-m is Return, C-h is Backspace) cannot be used this way.
`define-select-activity` registers more.

A terminal does not report a modifier key pressed on its own, and sends the same codes for both Alt keys,
so Alt cannot serve as the Select key: Alt+letter arrives as Meta+letter, which the editor uses.

Drag a title bar to move a window, the bottom-right corner to resize it, and the scrollbar thumb to scroll.
Click `[x]` to close. The three boxes at the left of a title bar zoom the window: `[□]` fills the screen, `[↕]` makes it
full height and `[↔]` full width; click the same box again to put back the size and place it had before. The mouse wheel scrolls the window under the pointer.

## Copy and paste

The window system turns on the terminal's mouse reporting, so the terminal sends clicks and drags to NeoGenera
and does not select text itself. There are three ways around that:

* **Paste** with the terminal's own paste key (Cmd-V on a Mac, Ctrl-Shift-V on most Linux terminals). NeoGenera
  asks the terminal for *bracketed paste*, so a paste arrives as one block: in the Listener, line ends and Tabs in
  it go into the input line and are not run or completed; in the editor it is inserted as it is, and one undo
  removes it.
* **F11**, or the *F11 copy/paste* button on the mouse documentation line, turns mouse reporting off and shows
  the focused window alone, over the whole screen and without its frame, so a selection picks up only its text
  (no borders, no neighbouring windows). Drag to select, copy with the terminal's copy key, or right-click to get
  the terminal's menu. The next key (or a paste)
  turns it back on. Escape and F11 only turn it back on; any other key is typed as well.
* Most terminals also skip mouse reporting while a modifier is held. Drag with **Option** in iTerm2,
  **Fn** in macOS Terminal, and **Shift** in kitty, Ghostty, WezTerm, Alacritty, GNOME Terminal and xterm.

To **copy** an object, right-click it and choose *Copy to clipboard*, which copies its printed form. Text you kill
or copy in the editor (C-k, C-w, M-w) goes to the system clipboard too. Both use the terminal's OSC 52 sequence,
which kitty, Ghostty, iTerm2, WezTerm, Alacritty and xterm accept, some only once it is enabled in their settings.
In macOS Terminal, which ignores OSC 52, NeoGenera uses `pbcopy`.

**Android (Termux).** A quick tap is a left click. A long press always starts Termux's own text selection: Termux
does this even while the program has the mouse, and it never tells the program, so NeoGenera cannot stop it.
Tap briefly, and if a selection starts, tap again to dismiss it before the next click. Or skip the taps: C-o
(CTRL on the extra-keys row, then `o`) chooses presentations from the keyboard, as described under Presentations. A drag with one finger
scrolls (it arrives as the mouse wheel). A mouse or touchpad connected to the device works fully, drags included.

## Presentations

Everything printed in a window remembers what it was. Move the pointer over a result and the line below the
windows (the *mouse documentation line*) tells you what a click will do.

* **Left click** runs the default action for the object's type, for example *Describe*.
* **Middle click** copies the object to the Listener input line (as `(result 3)` if it has no readable form).
* **Right click** opens a menu of every action that applies, most specific first: edit definition, who calls,
  inspect, trace, and so on.

Frames of a backtrace, test failures, manual references and examples in the documentation are presentations too.

**From the keyboard.** Press **C-o** in the Listener, the debugger, the Inspector, a browser or the documentation,
and the newest presentation in view is highlighted. Tab and Shift-Tab (or the arrow keys, `n` and `p`) move to the
next and previous one, and Page Up and Page Down scroll without leaving. Then:

| Key | Same as |
|---|---|
| Return | left click: the default action (or the answer to a prompt) |
| Space or `m` | right click: the menu of actions |
| `c` | middle click: copy to the Listener input |
| Escape, `q`, C-g or C-o | stop choosing; any other key also stops, and is then typed as usual |

## Commands

A line that starts with a colon is a command. Abbreviate each word (`:sh pack` is `:show packages`). Missing
arguments are prompted for: type the answer, or click any object on the screen that fits (the mouse
documentation line says *L: use this for ...* over the ones that do). Tab completes command names, package
names and symbols. `:help` lists them all.

## Lists and trees in output

`format-textual-list` prints a list as prose, and each element is a presentation:

```lisp
(format-textual-list '(1 2 3) #'princ :conjunction "and")      ; 1, 2, and 3
```

`format-graph-from-root` draws a tree or a graph. Give it the root, a function that prints a node, and a function
that returns a node's children:

```lisp
(format-graph-from-root 'number #'princ
                        (lambda (c) (mapcar #'class-name (class-direct-subclasses (find-class c)))))
```

It draws the tree sideways, with lines like a directory tree; `:orientation :vertical` draws it top-down. A node
reached a second time is drawn with `...` and without its children, so graphs with shared nodes or cycles are drawn
once. `:depth-limit` stops the drawing at that depth. Each node is a presentation, so it can be clicked.

## Tables, columns and borders

The Showcase formatting macros of Genera lay output out in rows and columns. Each *cell* writes to a stream that
collects it, so whatever a cell prints is measured and aligned when the table ends: styles, presentations (the
objects stay clickable) and even nested tables. `formatting-cell` names the stream to rebind (`nil` or `t` mean
`*standard-output*`; `*standard-output*` is always rebound too, so plain `princ` works inside a cell).

```lisp
(formatting-table ()
  (formatting-column-headings ()
    (with-character-face (:bold)
      (formatting-cell () (princ "Number")) (formatting-cell () (princ "Square"))))
  (dotimes (i 5)
    (formatting-row ()
      (formatting-cell (nil :align :center) (princ (1+ i)))
      (formatting-cell (nil :align :right) (princ (* (1+ i) (1+ i)))))))
```

| Macro or function | What it does |
|---|---|
| `formatting-table` with `formatting-row`, `formatting-column`, `formatting-column-headings`, `formatting-cell`, `format-cell` | a table of cells, row by row or column by column |
| `format-sequence-as-table-rows` | one row per element of a sequence |
| `formatting-item-list`, `format-item-list` | a list of items in as many columns as fit (or `:n-rows` / `:n-columns`) |
| `formatting-multiple-columns` | the lines BODY prints, flowed into several columns |
| `formatting-textual-list` with `formatting-textual-list-element` | `1, 2, and 3`; the macro form of `format-textual-list` |
| `surrounding-output-with-border` | a box (`:shape :rectangle`, `:oval`, `:drop-shadow` or `:underline`; `:thickness 2` for double lines) |
| `indenting-output`, `filling-output`, `abbreviating-output` | indent each line, fill between words, cut to `:width` and `:height` |
| `with-underlining`, `with-character-face`, `with-character-style` | underline or embolden what BODY prints |

`formatting-table` takes `:equalize-column-widths`, `:inter-column-spacing` (default one character), `:inter-row-spacing`,
`:extend-width` (spread the table over the pane, or over a width), `:max-width`, and `:multiple-columns` (spread the rows over
side-by-side groups of columns, as many as fit). A cell takes `:align` or `:align-x` (`:left`, `:center`, `:right`),
`:align-y` (`:top`, `:center`, `:bottom`) and `:min-width`. An item list takes `:n-rows`, `:n-columns`, `:row-wise`
(`nil` fills by columns), `:inter-column-spacing` (default two characters) and `:equalize-column-widths`.

The layout is in character cells, as Genera's is for a stream whose device unit is a pixel: a spacing or width that is an
integer under 10 is a number of characters, a larger one is pixels at ten to a character, a string is its own width, and
`(3 :character)` / `(40 :pixel)` say which. A table may be as wide as `*print-right-margin*` (80 unless you change it) or
`:max-width`. The same macros work on any stream: on a plain one the cells are text. `with-character-face` shows `:bold` as
bold and `:italic` as underlined (a character-cell window has no italics); `with-character-family` and `with-character-size`
are accepted and do nothing. Not provided: the graph formatters beyond `format-graph-from-root`, `formatting-graphics-cell`,
and replay or redisplay of output.

## The file browser

`:files`, or F9 then `F`, opens a window on a directory. It lists directories first, with sizes and dates, and shows a
preview of the selected file or directory on the right.

| Key | Action |
|---|---|
| Up/Down, Page Up/Down, Home/End | move; a letter jumps to the next name starting with it |
| Return or Right | open a directory, or edit a file; a second click does the same |
| Backspace or Left | the parent directory |
| `v` `e` | view the file, edit it |
| `d` `r` `+` | delete (asks first), rename, make a directory |
| `c` | copy the path to the Listener's input |
| `s` `.` `p` `g` | sort by name, size or date; show hidden files; the preview; reread the directory |
| `q` | close |

When something asks for a file name (an `accept` of `pathname`, or a command argument), clicking an entry answers it.

## Asking for input

Programs ask for typed input with `accept`:

```lisp
(accept 'integer :prompt "How many")
(accept '(member :red :green :blue) :prompt "Colour" :default :red)
```

In the window Listener the prompt replaces the Listener's prompt: `How many (an integer):`. Type the answer
and press Return, or click a presentation that fits: an integer printed earlier, for example. Text of the wrong
type is reported, and you are asked again. Return on an empty line takes the default, Tab completes the names
of members, packages, symbols and files, and C-g on an empty line gives up the evaluation. Outside the window system
`accept` reads a line.

The types are classes and type names such as `integer`, `string`, `symbol`, `keyword`, `character`,
`package`, `number` and `function`, as well as presentation types like `frame`. There are also `boolean`
(yes or no), `expression` (any form, not evaluated) and `pathname`, and the compound types `(integer 1 10)`,
`(member a b c)`, `(or integer string)`, `(sequence integer)` (separated by commas) and `(null-or-type type)`.
`define-command` arguments can have any of these types, and Tab completes a command's argument by its type,
whether it is typed after the command name or in answer to the command's prompt: a `pathname` argument completes
file names (`~/` included). A `pathname` argument is the rest of the line when it is the command's last one, so a
file name can have spaces; otherwise it is one word, or a string in double quotes. `:completion` in an argument's
spec completes it another way: a presentation type, or a function of the text typed so far that returns the
completions (`:Edit` completes both file names and symbols).

A presentation that is not of the type can still answer if a **translator** turns it into one. A backtrace frame
can answer for a symbol (its function's name), a condition for a string (its message), and a process for a
string (its name). Define more with `define-presentation-translator`:

```lisp
(define-presentation-translator package-to-name (package string :documentation "its name") (p)
  (package-name p))
```

`accepting-values` turns the `accept`s in its body into one dialog:

```lisp
(accepting-values (*standard-output* :label "Plot")
  (list (accept 'integer :prompt "Points" :default 100)
        (accept '(member :line :scatter) :prompt "Kind" :default :line)
        (accept 'boolean :prompt "Grid" :default t)))
```

Up and Down (or Tab) choose a field, and Return changes it. For a choice or a yes/no field, Return steps
through the values, and a click picks one; for other fields, type the new value and press Return. A click on a
presentation anywhere fills the selected field. The body runs again after each change, so later fields can
depend on earlier ones. End (or `[Done]`) returns the body's values, and Escape (or `[Abort]`) gives up. Outside
the window system the `accept`s simply ask one after the other.

## The Listener window

Emacs-style editing keys work on the input line: Control-a/e/b/f/k/u/w/y, Meta-b/f, Up/Down or Meta-p/n for
history. An unbalanced form continues on the next line. As in the editor, when the cursor is just after a `)` or
on a `(`, that parenthesis and the one matching it are highlighted (not in a line mode such as `:Forth`, or while
a program waits for a line with `accept`). Page Up and Page Down scroll the output.

## The debugger

An error in the Listener stops where it happened and enters the debugger in the same window. The window
shows the error, the restarts and the top of the backtrace, and the prompt becomes `CL-USER debug 1>`.

* Type a restart number and Return to invoke it, or click the restart. A restart that takes a value (such as
  `use-value`) wants a form after the number: `1 42`.
* `:abort` leaves this level (restart *Return to the Listener*, or *Return to debug level N*); `:continue`
  continues, for example from `break` or `cerror`; `:restarts` lists the restarts again.
* Forms typed now are evaluated where the error happened: special variables have the values they had there.
  An error among them enters level 2, and so on.
* `:bt` shows the whole backtrace and `:frame N` one frame with its arguments; clicking a frame does the same.
  Either way the frame's arguments are put in `*frame-args*`. Right-click a frame for *Edit definition*.

While a Listener is in the debugger the other windows keep working, and the who-line spinner stops. Quitting
with F10 leaves the debugger too. `(break)` enters the debugger on purpose. With `NG_NODEBUG` set, errors are
only reported, and the evaluation is abandoned.

## Settings

`:settings` opens the Settings window. Click a value to use it at once: the colour theme, how windows are
tiled, and whether your command history is kept. A `*` marks a change that is not saved yet. Click
`[Save settings]` (or press `s`) to keep your choices for next time; `r` reverts to the saved file and `d`
restores the defaults.

The same things are available from the Listener: `:set` lists the settings, `:set theme green` changes one
(a unique prefix of the name is enough), and `:save-settings` writes the file.

Settings are stored in `~/.neogenera/settings.lisp`, or in `$NEOGENERA_HOME/settings.lisp` if that variable is
set. The file is data, one `(:name value)` entry per line; it is never evaluated, and an entry that is
unreadable or invalid is skipped. It is only written when you save. Once it exists, your command history and
documentation bookmarks are refreshed in it each time you quit; turn `save-history` off to stop keeping the
history. Command history can contain anything you typed, so check who can read your home directory.

## Window layouts and the who-line

`:save-layout NAME` remembers where every window is, how big it is, which is in front and how the windows are tiled.
`:restore-layout NAME` puts the windows back as that layout had them: windows are matched by kind and title (then by kind alone),
and windows the layout does not mention are left alone. A window the layout names that you have closed is **opened again** when
the layout knows how: each window is saved with a recipe, the little data it takes to make such a window again. These can be remade: a
Listener, an editor (with the files its buffers visited), a notebook (with its file), a file browser (its directory), a documentation
window (its topic and viewer), Peek (its mode), Settings, Metering, and any game or demo. Windows that hold data only in memory (an
Inspector, a graph, a data frame) cannot be, and are reported: `Layout work: 5 windows placed (2 opened again); not open, and not known
how to open: inspector-window`. `(restore-window-layout name wm :reopen nil)` only moves what is open. Layouts saved by earlier versions,
which have no recipes, still work. `:layouts` lists the saved layouts and `:forget-layout NAME` removes one. Layouts are kept in
`layouts.lisp` beside the settings file (`~/.neogenera/` or `$NEOGENERA_HOME`), so they last from one session to the next.

The bottom line (the who-line) shows the time, user, package and the number of processes, and, when there is room, two
gauges: `Heap [###.....] 12.3M` is how full the old generation is and its size, and `GC 2%` is the share of recent time
spent collecting garbage (`:show-gc-status` has the details). The `wholine` setting turns the gauges `off`.

## Notifications

Things that happen while you are busy with something else (a background process gets an error or finishes, a reminder falls due) are
**notifications**. Each is shown on the bottom line until the next key or click, and counted in the who-line (`Notifications: 2`) until you have read
it. They are kept, the newest 200, so one that went by can be looked at again:

| Command | |
|---|---|
| `:notifications` | show the new ones, oldest first, and mark them read; `:notifications all` shows every one |
| `:clear-notifications` | forget them |
| `:remind 90 stir the sauce` | a notification of kind `:reminder` after 90 seconds |

A process started with `(process-run-function '(:name "Long job" :notify t) ...)` notifies when it finishes, and the error of any background
process is a notification of kind `:error`. For your own programs, [notify](fn:notify) `text :kind :source` records one from any process,
[show-notifications](fn:show-notifications), [clear-notifications](fn:clear-notifications) and [remind](fn:remind) are the Lisp forms of the commands, and
`*notifications*` is the list. (Genera also had Converse, messages between users; there is one user here.)

## Hardcopy

`:hardcopy file FILE [OUTPUT]` makes a PDF listing of a file, and `:hardcopy screen [OUTPUT]` one of the screen as text; the editor has
`hardcopy-buffer` and `hardcopy-region` (see `topic:editor-manual`). With `*hardcopy-printer*` set to a printer's name, or `t`, the
PDF is also sent to it with `lp`.

## Colours and terminals

The output uses truecolor when the terminal supports it, 256 colours otherwise, and plain attributes in the
`mono` theme. Only the cells that changed are redrawn. Chinese, Japanese and Korean characters and emoji take
two columns, and combining accents join the letter before them.

## Images and graphics

When the window system starts in **kitty** or **Ghostty**, it asks the terminal whether it accepts the kitty graphics
protocol and how big its cells are in pixels. If it does, images and graphs (see `graph-function` and the other graph
functions in the [Data Frames, Plotting, and Data Analysis manual](topic:data-analysis-manual)) are drawn by the terminal at full resolution. They are part
of the window's text, so they scroll with it, are clipped by the window and are hidden by windows in front of them.
In other terminals an image is drawn with half-block characters, two coloured pixels per cell, and a graph prints as
a text plot. `:graphics` says which is in use.

The `graphics` setting chooses: `auto` (the default: kitty and Ghostty), `on` (any terminal that answers the kitty
protocol's query) or `off`. The environment variable `NG_GRAPHICS=on` or `off` overrides it, for example when the
terminal is not recognized over ssh. Inside tmux graphics stay off.

Images can be made and drawn on directly: `(make-image 200 100)`, then `image-line`, `image-disc`,
`image-fill-rect` and `image-polyline` with colours from `(rgb r g b)`; `image-pixel` reads a pixel back. Return an
image to the Listener, or call `(draw-image img)`, to see it. In the line-mode Listener in kitty or Ghostty, `draw-image`
shows it at the cursor.

See also the [Editor Manual](topic:editor-manual) and the [Developer Tools](topic:tools-manual).

## Demos

`:demo` pops up a menu of graphics demos, in the spirit of the Lisp Machine's display hacks; choose one and it runs in its
own window. `:demo circles` (or any demo's name, abbreviated) starts one directly.

| Demo | What it shows |
|---|---|
| Colour Circles | shaded circles, drawn once; only the colour map changes, so the colours flow from circle to circle. `S` turns the spheres into rings that ripple outwards |
| Munching Squares | the PDP-1 hack: for each x, flip the square at y = x xor t |
| Lissajous | Lissajous figures turning as their phase drifts, changing ratio now and then |
| Bouncing Lines | a line whose ends bounce off the walls, leaving a fading trail |
| Life | Conway's Game of Life on a torus; `R` starts a new random world, and a world that has settled starts again |
| Mandelbrot | the Mandelbrot set painted a few rows at a time; when finished it rests, then dives into the next view (the seahorse valley, a spiral, a miniature copy of the set). `N` goes to the next view now |
| Boids | Reynolds' flocking: each bird steers by separation, alignment and cohesion with the birds nearby, and flocks form and drift across a torus. `R` scatters the flock |

In every demo, Space (or a click) pauses and resumes, `N` starts again, `+` and `-` change the speed, and `Q` closes the
window. The demos use terminal graphics in kitty and Ghostty and half blocks elsewhere.

Colour Circles is colour-map animation, as colour framebuffers did it: the picture is a grid of palette indices, and each
frame only computes a new palette of 256 colours and maps the indices through it. The primitives are `%idx-fill`,
`%idx-disc` (a disc of indices, shaded as a sphere or numbered in rings) and `%idx-map`.

A new demo is a subclass of `demo-window` with methods on `demo-setup` (start on a fresh image, `demo-image`) and
`demo-step` (draw the next frame), and optionally `demo-key`, `demo-keys-help` and `demo-base-interval`; `define-demo` adds it
to the menu. Any window can be animated the same way: `window-frame-interval` returns how many milliseconds apart its
frames are, and `window-animate` draws one. After drawing on an image that is already shown, call `image-changed`.

## Games

`:games` pops up a menu of games; choose one and it opens in its own window. `:games minichess` (or any game's name,
abbreviated) starts one directly. Like the demos, the games draw with terminal graphics in kitty and Ghostty and with half
blocks elsewhere, and every game can be played with either the keyboard or the mouse. `Q` closes a game's window.

**Blockfall.** Pieces of four squares fall into a well 10 squares wide and 20 deep. Complete a row and it disappears;
every ten rows the level goes up and the pieces fall faster. Pieces come from a shuffled bag of all seven shapes, and the
outline below the falling piece shows where it will land.

| Key | Mouse | Does |
|---|---|---|
| Left, Right | click left or right of the piece | move the piece |
| Up, `X` / `Z` | click on the piece | turn it clockwise / anticlockwise |
| Down | wheel down | move it down a row |
| Space | right button | drop it |
| `C` | `[Hold]` | put the piece aside, or swap it with the one held |
| `P`, Escape | `[Pause]`, or a click on the well | pause and resume |
| `N` | `[New]` | start again |

A row scores 100, two 300, three 500 and four 800, times the level; dropping a piece adds two points a row. The best score
is kept until NeoGenera exits.

**Minichess.** Martin Gardner's 5x5 chess, against the computer. Each side starts with king, queen, bishop, knight, rook
and five pawns. There is no castling and no en passant, pawns move one square at a time and become queens on the last
rank, and stalemate is a draw, as are three repetitions of a position and a board with only the kings left. To move, click
a piece and then a marked square, drag the piece there, or move the cursor with the arrow keys and press Enter (or Space)
on the piece and on the square. The squares the chosen piece can reach are marked, and the last move is highlighted.

| Key | Button | Does |
|---|---|---|
| `U` | `[Undo]` | take back your last move and the computer's reply |
| `H` | `[Hint]` | suggest a move, drawn as a green arrow |
| `N` | `[New]` | start a new game |
| `W`, `B` | `[Play Black]` / `[Play White]` | start a new game playing that side (as Black the board is turned round) |
| `1` to `4` | `Level` | how hard the computer plays: Beginner, Casual, Club and Strong |
| Escape | | put down the chosen piece |

The computer searches with alpha-beta pruning: Beginner and Casual look one and two moves ahead and choose at random among
moves that are nearly as good as the best, and Club and Strong deepen their search until about one and four seconds have
passed. The pieces are drawn with polygons and discs (`mc-draw-piece`); `image-fill-polygon` fills any polygon on an image.

**Reversi.** The board game, against the computer: place a disc so that it encloses a line of the other side's discs
(in any direction) between it and one of your own, and the enclosed discs turn over to your colour. Black moves first; a
player with no move passes, and when neither side can move, whoever has more discs wins. Click a square, or move the cursor
with the arrow keys and press Enter; the squares where you can play are marked with dots, and hovering over one says how
many discs it would turn over. The keys and buttons are those of Minichess: `U` undo, `H` hint (a yellow ring), `N` new
game, `B` and `W` to play Black or White, `1` to `4` for the level. The computer values squares by position (corners most,
the squares beside them least) and searches ahead with alpha-beta pruning, deepening for about one second at Club and
three and a half at Strong.

**Mines.** A field of covered squares, some hiding mines. Uncover a square and it shows how many of its eight neighbours
are mined; an empty area opens up by itself. The first square you uncover is never a mine or next to one. Uncover every
square without a mine to win; the clock starts at the first square and the best time on each level is kept until NeoGenera
exits.

| Key | Mouse | Does |
|---|---|---|
| Space, Enter | left button | uncover the square |
| `F` | right button | put a flag on it, or take the flag off |
| Space, Enter on a number | left or middle button on a number | when as many flags surround it as its number, uncover its other neighbours |
| `1` `2` `3` | `[Beginner]` `[Intermediate]` `[Expert]` | a 9x9 field with 10 mines, 16x16 with 40, or 30x16 with 99 (the window grows to fit) |
| `N` | `[New game]`, or a click after the game ends | start again |

Mines is drawn in text rather than an image, so its numbers are sharp in every terminal.

**Grognard.** Battles of squares and counters, after the hex-and-counter wargames played on paper: zones of control,
stacking, a combat results table, supply, fog of war and victory points for the places that matter. Play either side
against the computer, two players at one screen, or watch the computer play itself. The first battle is **Cowpens**
(South Carolina, 17 January 1781): Morgan's riflemen and militia fire their two volleys and fall back behind the
Continentals on the rise while Tarleton's tired men attack, and Washington's horse waits out of sight. The second is
**Pickett's Charge** (Gettysburg, 3 July 1863): for two turns the Confederate guns try to silence the Union batteries on
Cemetery Ridge while the infantry wait in the woods; then three divisions cross the open fields, climb the fences along
the Emmitsburg Road and go at the copse of trees behind the stone wall. An attack made only across the wall costs a column,
canister from a battery in the square attacked another, and after the cannonade the Confederate guns, short of ammunition,
fire every other turn. The Confederates must finish 2 points ahead. The third is
**Nightspire**, a fantasy: men, elves and dwarves march on the Witch-King's citadel against orcs, trolls, a wyvern and the
walking dead. Its heroes are officers, as Morgan is at Cowpens: they don't fight alone and don't count for stacking, but an
attack made from a hero's square gains a column, a square a hero defends loses one, each turn a hero rallies a worn unit
of their own people nearby, and a people whose hero falls attack a column worse. Three of the Dark Host's heroes are
sorcerers, who gather power and spend it at the start of each Dark Host turn: Bolt, Raise (skeletons) and Sheep, which
turns a regiment into a sheep until Lady Elowen sings the spell away or the sorcerer dies. At night only elves see past the
next square. The Alliance wins at once by holding Nightspire at the end of a turn, or else by finishing 12 points ahead. In kitty and
Ghostty the map is a picture, the counters showing NATO symbols or (`P`) little pictures: soldiers, a horse and rider, a
cannon, a tank, a flag for a headquarters, and in Nightspire heroes, wizards, trolls, a wyvern, skeletons and sheep; elsewhere it is drawn in coloured text, each square four
cells by two (three by one when space is short), a counter showing its symbol, name and attack-defence. Every counter is in its side's colours (in Cowpens, red for the British and blue for the Americans), which a scenario sets with `:colour` and `:ink` in its `:sides`.

Each turn every side moves, then fights. A square has eight neighbours; a diagonal step costs half as much again (not
along a road), and entering an enemy unit's zone of control stops a unit. To attack, click an enemy square next to your
units: every unit that can join in is chosen and the odds are shown; click your units to leave them out, then click the
target again. Odds and terrain pick a column, one die the result (`A1` attacker loses a step, `D1R` defender loses a step
and retreats, `EX` both, `DE` eliminated...). Artillery and skirmishers fire from a distance into attacks and against
them.

The computer plays one move or attack at a time, drawing it on the map and describing it beside the map, and waits for a
key or a click before the next, also when it plays both sides. Moves it makes out of your sight are not shown and not waited
on.

| Key | Mouse | Does |
|---|---|---|
| `1` - `4` | the buttons | on the first page: play one side or the other, two players, or watch |
| Arrows, Enter | left button | choose a unit, move it, plan an attack, add or remove an attacker, attack |
| Arrows, Enter | left button, a touch | on any other unit, the enemy's too: its strengths beside the map; again, the next in the stack |
| Tab | | the next unit with something to do |
| `E` | `[End phase]` | end movement, or combat (even with nothing to attack, combat waits for you to end it) |
| `A` | `[Attack]` | make the attack planned |
| Escape | right button, `[Cancel]` | drop the chosen unit or the attack |
| Enter / Escape | `[Advance]` / `[Stay]` | take the square the defenders left, or not |
| Shift+arrows | drag the map; `[◀]` `[▲]` `[▼]` `[▶]` | scroll the map, when it is too big for the window (a phone): only part shows, and it moves by itself to the chosen unit, the cursor and the computer's moves |
| PgUp, PgDn, End; the wheel | `[Older]` `[Newer]` | scroll the log back to earlier events; End returns to the newest |
| `P` | `[Icons]` / `[NATO]` | counters with pictures (in text: ♟ soldiers, ♞ horse, ¤ guns, ♜ headquarters) or NATO symbols |
| any other key | any click, `[Continue]` | after each move or attack of the computer's: go on |
| `H` | `[Help]` | the rules and the battle's own page |
| `N` | `[New]` | back to the choice of battle |

Grognard is a framework for more battles. It lives in its own package, `GROGNARD`, so none of its internals are in the general namespace;
write `grognard:define-grognard-scenario` (or `(use-package :grognard)` first). A scenario is one `define-grognard-scenario` form (see
`lisp/ui/87-grognard-cowpens.lisp`): the map as rows of characters (`.` clear, `f` woods, `h` hills, `m` marsh, `t` town,
`~` water, and any a battle adds with `:legend` and `:terrain`), roads by waypoints, objectives, the sides and their supply
edges, the units (attack, defence, movement, steps, where they start or when they arrive), and its own rules as hook
functions: `:on-turn`, `:combat-shifts`, `:can-support`, `:victory`, `:ai-score` for the computer player and more (listed
in `lisp/ui/87-grognard.lisp`). `:style :pictures` starts a battle with pictures rather than NATO symbols, and a unit type's
`:picture` chooses its picture (`:infantry`, `:horse`, `:artillery`, `:armor`, `:mech`, `:recon`, `:antitank`, `:engineer`,
`:hq`, `:archer`, `:hero`, `:wizard`, `:troll`, `:wyvern`, `:undead`, `:sheep`). A unit type that moves `:fly` crosses
anything, water and mountains too, and the `:spot` hook says how far a unit sees (less at night).
`lisp/ui/87-grognard-nightspire.lisp` shows heroes, spells and sudden-death victory built from hooks. `:edges` puts walls
and fences along the sides of squares, as `(:wall "1306" :n :w)`; they are drawn on the map (in text, a bar at a square's
west or east side), and `grog-across-p` tells a hook whether a step or an attack crosses one
(`lisp/ui/87-grognard-pickett.lisp` makes the stone wall cost a column). The engine (`grognard:grog-new-engine`, `grog-move`, `grog-resolve`...) and the computer player
(`grog-make-ai`, `grog-play-out`) need no window, so a battle can be balanced by playing it against itself.

A new game is a subclass of `game-window`: `game-layout` says where its images ("views") go in the window, `game-render`
draws a view, `game-draw-text` writes the text around them (`game-button` makes buttons the mouse can press),
`game-key` and `game-click` handle input, and `game-interval` and `game-tick` move it along by itself. It calls
`game-changed` when its views must be drawn again; `define-game` adds it to the menu. A game drawn in text has no views
and gets mouse clicks outside its buttons through `game-cell-click`; a `game-tick` that returns `:text` redraws only the
text (a clock). `game-fit-window` resizes the window when the game's size changes. `game-pixel-budget` says how many pixels a view may have in kitty and Ghostty (160,000 unless a game asks for more).
