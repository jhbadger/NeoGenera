# The Window System

*In this chapter you will learn how the text-mode window system is put together and how to drive it: windows and tiling, the Genera-style SELECT key, the mouse, presentations (the idea that everything printed remembers what it is), typed input with `accept`, the settings and themes, saved window layouts, the who-line, notifications, hardcopy, and the small applications that live in windows: the file browser, Peek, Edit Buffers, the Document Examiner, the demos and the games. Along the way you will learn a trick that makes the whole thing scriptable: the window system can run without a terminal, which is how every screen shown in this chapter was captured.*

## What the window system is

NeoGenera has two faces. Started plainly, it gives you a line-oriented Listener: type a form, get a value, scroll back with your terminal's scrollbar. Started with `--ui`, it takes over the terminal and becomes something closer to a Lisp Machine screen:

```text
$ bin/neogenera --ui
```

You get overlapping or tiled windows, a mouse, colour themes, a clock and gauges along the bottom, and, most importantly, a way of printing in which every object on the screen stays an object. A symbol, a package, a stack frame or a file name that appears in a window can be clicked, and what a click does depends on what the thing is. That last idea, *presentations*, is the heart of the Genera user interface and it is the heart of this chapter.

The window system is built in layers, and knowing them helps when something surprises you.

| Layer | Source file | What it does |
|---|---|---|
| Terminal | `src/term.c` | raw mode, the alternate screen, mouse reporting, bracketed paste, the clipboard escape sequence, resize signals, and the parser that turns bytes into key, mouse, paste and resize events |
| Screen | `lisp/ui/00-screen.lisp` | a double-buffered grid of cells, clipping, themes, and a flush that sends only the cells that changed |
| Window manager | `lisp/ui/10-wm.lisp` | windows as CLOS objects, overlapping and tiled layouts, dragging and resizing, scrollbars, popup menus, the who-line |
| Presentations | `lisp/ui/20-present.lisp` | output records, presentation types and commands, the output stream that panes print to |
| Commands | `lisp/ui/30-commands.lisp` | `define-command`, argument parsing and prompting, completion |
| Listener | `lisp/ui/40-listener.lisp` | the Listener window |
| Tools | `lisp/ui/60-tools-ui.lisp` and others | the Inspector, browsers, report windows, Peek, the file browser, settings |

Everything above the C layer is ordinary Lisp, and it runs **headless**: events can be fed in as raw terminal bytes and the screen can be read back as text. This is how NeoGenera tests its own interface, and it is how this book checks what it says. We will use the trick in the next section, because being able to *run* the interface from a script is the best way to learn it.

> **Note** Most of this chapter shows screens as text. Where you see a double-line border (`╔═╗`) the window has the focus; single-line borders (`┌─┐`) are windows behind it. In a real terminal the colours, the highlight under the mouse and the inline images are of course also there; a text dump cannot show them.

## The anatomy of a screen

Here is the smallest useful screen: one Listener, after typing `(+ 1 2)`. It was captured headless on a 16-row, 60-column screen.

```text
╔[□][↕][↔]  Listener                                    [×]╗
║NeoGenera 1.1.0 [JIT on] listener.  Type :help for command║
║s; :tutorial to learn; :doc for the manual; Tab completes;║
║ click results.                                           ║
║CL-USER> (+ 1 2)                                          ║
║=> 3                                                      ║
║                                                          ║
║CL-USER>                                                  ║
║                                                          ║
║                                                          ║
║                                                          ║
║                                                          ║
║                                                          ║
╚══════════════════════════════════════════════════════════◢
 F6 next window   F7 tile   F8 theme   F9 select   F10 quit
 14:46  dreamy-compassionate-cray2f56da  Package: COMMON-LISP
```

Reading it from the top:

* The **title bar** has three zoom boxes at the left, `[□]` (fill the screen), `[↕]` (full height) and `[↔]` (full width), then the window's title, then `[×]` to close it. Click a zoom box once to zoom; click the same box again to put the window back exactly where it was.
* The **border** carries a scrollbar down the right side (the shaded and solid block characters that appear once there is something to scroll) and a **grip** `◢` at the bottom right corner. Drag the grip to resize.
* Below the windows is the **mouse documentation line**. When the pointer is over nothing special it lists the function keys, as here; when the pointer is over something clickable it tells you what each mouse button will do. Get into the habit of glancing at it: it is the interface's way of answering "what happens if I click this?".
* The last line is the **who-line**: the time, the user, the current package, and on wider screens a count of notifications, two gauges for memory and garbage collection, and the name of the selected window. We will come back to it.

Pressing F10 does not quit at once; it asks:

```text
 Quit NeoGenera?   F10 or y: quit   any other key: cancel
```

The prompt also mentions modified editor buffers and running background processes if there are any, so you will not lose work by a stray keystroke.

## Driving the interface from a script

Before going further, here is the harness used to capture the screens in this chapter. It is worth typing in, because it turns every claim below into something you can try without a terminal.

```lisp
;;; harness.lisp
(defvar *esc* (code-char 27))
(defun k (s) (format nil "~C~A" *esc* s))          ; ESC followed by S
(defun cr () (string (code-char 13)))              ; the Return key

(defun new-wm (rows cols)
  "A window manager on a ROWS x COLS screen holding one Listener."
  (let* ((wm (make-wm rows cols))
         (lw (make-instance 'listener-window :title "Listener")))
    (setq *main-listener* lw)
    (wm-add-window wm lw)
    (wm-tile wm :horizontal)
    wm))

(defun typeln (wm text)                            ; type a line and press Return
  (wm-feed wm text) (wm-feed wm (cr)))

(defun show (wm &optional (label ""))              ; draw, then print the screen as text
  (wm-draw wm)
  (format t "~&--- ~A~%~A~%" label (screen-text (wm-screen wm))))
```

`make-wm` creates a window manager on a virtual screen of the size you give. `wm-add-window` puts a window on it. `wm-feed` takes a string of terminal input (text and escape sequences), passes it through the *real* input parser, and runs the resulting events. `wm-draw` repaints, and `screen-text` returns what is on the screen as one string. With these you can type into a Listener, press function keys, and look at the result:

```lisp
(load "harness.lisp")
(let ((wm (new-wm 14 64)))
  (typeln wm ":sh pack")        ; ":show packages", abbreviated
  (wm-feed wm (k "[20~"))       ; F9 (the sequence the terminal sends for it)...
  (wm-feed wm "e")              ; ...then E: select an Editor
  (show wm "after F9 E"))
```

Run with `/tmp/ngrun harness-test.lisp` (or `bin/neogenera --no-toplevel --load harness-test.lisp` from the source tree), the second screen is:

```text
┌[□][↕][↔]  Listener                                        [×]┐
│  P╔[□][↕][↔]  Editor: *scratch*                       [×]╗   ░
│  S║;; This buffer is for Lisp evaluation (C-x C-e, C-M-x)║   ░
│  S║                                                      ║   ░
│  S║                                                      ║   ░
│  S║                                                      ║   ░
│  T║                                                      ║   ░
│  X║                                                      ║   ░
│  Z║ **  *scratch*   (Lisp)   L3 C1   All                 ║   ░
│   ║                                                      ║   █
│CL-╚══════════════════════════════════════════════════════◢   █
└──────────────────────────────────────────────────────────────┘
```

The Listener is still there, now behind the new Editor window (single border), which has the focus (double border). The Listener's text shows through on the left: it had listed packages. (The top of the screen, trimmed here, showed the list.)

The escape sequences you need are the ones a terminal sends: F6 is `ESC [ 17 ~`, F7 `ESC [ 18 ~`, F8 `ESC [ 19 ~`, F9 `ESC [ 20 ~`, F10 `ESC [ 21 ~`, the arrow keys `ESC [ A` (up), `B` (down), `C` (right), `D` (left), and End `ESC [ F`. A control letter is the control character: `(string (code-char 15))` is C-o. Mouse events are SGR mouse reports, `ESC [ < button ; column ; row M` for a press (and `m` for a release), with columns and rows counted from 1:

```lisp
(defun mouse-bytes (kind x y &optional (button 0))
  "Terminal bytes for a mouse event at column X, row Y (counted from 0)."
  (let ((b (case kind (:press button) (:release button) (:move 35)
                 (:drag (+ 32 button)) (:wheel-up 64) (:wheel-down 65))))
    (format nil "~C[<~D;~D;~D~A" (code-char 27) b (+ x 1) (+ y 1)
            (if (eq kind :release) "m" "M"))))

(defun click (wm x y &optional (b 0))     ; b: 0 left, 1 middle, 2 right
  (wm-feed wm (mouse-bytes :press x y b))
  (wm-feed wm (mouse-bytes :release x y b)))
(defun hover (wm x y) (wm-feed wm (mouse-bytes :move x y)))
```

Two caveats worth knowing. First, `wm-feed` runs its input as one script and then returns; if the script ends while a nested prompt (an `accept`, or the debugger) is waiting, the prompt is abandoned. To drive such prompts, the test suite uses `wm-run-events` with a list of events, including `(:call function)` events that run a function at that point in the script. We will do that when we reach `accepting-values`. Second, the `%`-prefixed internals are not visible from `CL-USER`; everything used in this chapter is.

> **Tip** Treat the harness as a notebook for the interface. When you read in a manual "right-click a frame for *Edit definition*", you can usually reproduce it headless in a dozen lines and see exactly which entries the menu has. Several of the facts below were checked that way.

## Windows, focus and tiling

A window is a CLOS object of class `window`, with a title, a position and size in character cells, a scroll position, and methods that the window manager calls: draw yourself, handle this key, handle this mouse event, scroll, close, you have been resized. The Listener, the editor, the Inspector, the file browser, the documentation viewer and every demo are subclasses. Later in this chapter you will write one.

**Focus** is the window that receives keys. Click a window to focus it and raise it. F6 (or Meta-o) cycles to the next window. A terminal cannot report "the Alt key was pressed" on its own, so Alt cannot be a modifier on the window system's own keys, and the editor uses Meta-letter freely; that is why the window-cycling alternatives are Meta-o and Meta-t, and the function keys the primary ones.

**Overlapping** is the default arrangement: windows have their own sizes and positions, and later ones lie on top. Drag a title bar to move a window; drag the grip to resize it.

**Tiling** (F7) arranges every window to fill the screen without overlap. Each press of F7 moves to the next of four arrangements:

| Mode | Arrangement | Setting name |
|---|---|---|
| horizontal | windows side by side, equal widths | `horizontal` |
| vertical | windows stacked, equal heights | `vertical` |
| main and stack | the first window takes the left three-fifths, the rest stack on the right | `main` |
| grid | as square a grid as the count allows | `grid` |

Note the naming: "horizontal" means the windows are laid out *along* the horizontal axis, side by side. With a Listener and an Editor open, one press of F7 from the horizontal arrangement gives the stacked one:

```text
┌[□][↕][↔]  Listener                                        [×]┐
│  XLISP-STAT                                                  ░
│  ZIL                                                         ░
│                                                              ░
│CL-USER>                                                      █
└──────────────────────────────────────────────────────────────┘
╔[□][↕][↔]  Editor: *scratch*                               [×]╗
║                                                              ║
║                                                              ║
║ **  *scratch*   (Lisp)   L3 C1   Bot                         ║
║                                                              ║
╚══════════════════════════════════════════════════════════════◢
```

`:tile grid` from the Listener chooses a mode by name, and the Settings window (below) records the one you prefer for next time. The tile functions are scriptable too: `(wm-tile wm :grid)`, `(wm-place wm window x y width height)` for an exact position, `(wm-zoom wm window :full)` (also `:vertical` and `:horizontal`), `(wm-raise wm window)` and `(wm-close-window wm window)`.

### The three zoom boxes

The zoom boxes at the left of a title bar are Genera's own idea, retained. `[□]` makes the window fill the whole window area. `[↕]` makes it full height, keeping its width and column. `[↔]` makes it full width, keeping its height and row. The window remembers where it was, so clicking the same box a second time restores it; and if you zoom a window to full height and then move it sideways, un-zooming the height does not drag it back sideways. A window too narrow to show the boxes (under 22 cells) simply omits them.

## The SELECT key

Lisp Machines had a key labelled SELECT: press it, then a letter, and you were in the Lisp Listener, the editor, the file system browser, whichever. You did not look for the window; you asked for the *activity*. NeoGenera's equivalent is F9.

Press F9 and the mouse documentation line becomes a menu of activities. On a wide screen it reads:

```text
 Select (C-letter: a new one):  L Listener  E Editor  I Inspector  X Examiner  % Metering  S Settings  P Peek  F Files  D Documentation  T Data Frame Inspector
```

(It continues with `N Notebook` and `V Graph viewer` when the screen is wide enough to show them.) Pressing a letter does one of three things:

1. If an activity of that kind is open but not in front, bring the most recent one to the front.
2. If one is already selected, go on to the next window of that kind.
3. If there is none, open one. (The Inspector, the Data Frame Inspector and the Graph viewer cannot be opened from the key, because they need an object to look at; you start them with `:inspect`, from a data frame, or by clicking a graph.)

F9 followed by **Control** and the letter always opens a *new* one, as Genera's c-SELECT did. `F9 C-l` starts another Listener, `F9 C-e` another Editor, each placed a little below and to the right of the last. A few letters cannot be used this way because a terminal sends them as other keys: C-i is Tab, C-m is Return, C-h is Backspace.

Programs can register their own activities:

```lisp
(define-select-activity #\W "Whatever"
  (lambda (w) (typep w 'my-window))          ; recognises this kind of window
  (lambda (wm) (open-my-window wm)))         ; makes a new one, or NIL if it cannot
```

The window manager's own activities are all defined this way, in the file that defines each tool, which is why a tool added by a later chapter's code appears on the F9 line without any change to the window manager.

> **Gotcha** The manual's list of F9 letters (L, E, P, F, D, I, S) is the original set. The system now registers more: X (Examiner), % (Metering), T (Data Frame Inspector), V (Graph viewer) and N (Notebook), as the prompt above shows. The prompt itself is the authority.

## Keys, mouse, and getting text out

Here is the full set of window-level keys, collected.

| Key | Action |
|---|---|
| F6 or Meta-o | next window |
| F7 or Meta-t | re-tile (horizontal, vertical, main and stack, grid) |
| F8 | next colour theme (classic, green, amber, mono) |
| F9, then a letter | select an activity (above) |
| F10 | quit, after asking |
| F11 | copy/paste mode (below) |

The mouse does the following on a window: drag the title bar to move it; drag the bottom-right grip to resize; drag the scrollbar thumb to scroll; click `[×]` to close; the wheel scrolls the window under the pointer. In a window with presentations the three buttons have meanings of their own, which is the next section.

### Copy and paste

Because the window system turns on the terminal's mouse reporting, the terminal no longer selects text itself; clicks and drags go to NeoGenera. There are three ways round that, and you will use all of them:

* **Paste** with the terminal's own paste key (Cmd-V on a Mac, Ctrl-Shift-V on most Linux terminals). NeoGenera asks for *bracketed paste*, so the paste arrives as one block. In the Listener, line ends and Tabs in it go into the input line as text and are not run or completed, so pasting a ten-line function does not execute half of it. In the editor it is inserted as it is, and a single undo removes it.
* **F11** shows the focused window alone, over the whole screen and without its frame, and gives the mouse back to the terminal. Select with the mouse, copy with the terminal's copy key, press any key to return. Because there are no borders or neighbouring windows on screen, your selection contains only the window's text. Escape and F11 only return; any other key returns and is also typed.
* Most terminals skip mouse reporting while a modifier is held. Drag with Option in iTerm2, Fn in macOS Terminal, and Shift in kitty, Ghostty, WezTerm, Alacritty, GNOME Terminal and xterm.

Going the other way, to put an object on the system clipboard, right-click it and choose *Copy to clipboard*, which copies its printed form. Text you kill or copy in the editor (C-k, C-w, M-w) goes to the clipboard too. Both use the terminal's OSC 52 sequence, which kitty, Ghostty, iTerm2, WezTerm, Alacritty and xterm accept (some only after enabling it in their settings); macOS Terminal ignores OSC 52, so NeoGenera runs `pbcopy` there.

> **Tip** On Android under Termux, a long press always starts Termux's own text selection and the program cannot stop it. Tap briefly, or avoid the taps altogether by using the keyboard route into presentations, described next.

## Presentations

Everything printed into a window remembers what it was. This is not a metaphor: the output buffer of a pane stores styled segments, and a segment may carry a *presentation*, an object together with a *presentation type*. Move the pointer over a presentation and the mouse documentation line tells you what each button will do. With two results on the screen, `(list 1 2 3)` and `(find-package :cl-user)`, hovering over the package gives:

```text
 L: Browse package   M: Copy to input   R: menu   [package] #<PAC
```

* **Left click** runs the *default* action for the object's type, here *Browse package*; for a list it would be *Describe*.
* **Middle click** copies the object to the Listener's input line, as readable text if the object has a readable form and as `(result 3)` if it does not.
* **Right click** opens a menu of every action that applies, most specific type first. Right-clicking the list result gives:

```text
│CL-USER> (list 1 2 3)                                           │
│=> (1╔═list══════════════╗                                      │
│CL-US║ Describe          ║-user)                                │
│=> #<║ Copy to input     ║SER>                                  │
│     ║ Copy to clipboard ║                                      │
│CL-US║ Inspect           ║                                      │
│     ╚═══════════════════╝                                      │
```

The menu's title names the presentation type (`list`). For a function you would see *Disassemble* and, from the developer tools, *Edit definition*, *Who calls* and *Trace*; for a backtrace frame, *Show arguments*; for a condition, *Report*. Which entries appear is decided by the type, and types inherit through the CLOS class precedence list, so a more specific type adds entries above the ones it inherits from the general types.

### Choosing from the keyboard

A mouse is not always at hand (a remote terminal, a phone). Press **C-o** in the Listener, the debugger, the Inspector, a browser or the documentation, and the newest presentation in view is highlighted; the documentation line changes to describe the keys:

```text
 2/2  Return: Browse package   Space: menu   c: copy to input   T...
```

`2/2` means this is presentation number 2 of 2 in view. Tab and Shift-Tab (or the arrow keys, `n` and `p`) move between them, and Page Up and Page Down scroll without leaving. After pressing `p` the same line reads `1/2  Return: Describe ...`, the list's default action. The keys are:

| Key | Same as |
|---|---|
| Return | left click: the default action (or the answer to a prompt) |
| Space or `m` | right click: the menu of actions |
| `c` | middle click: copy to the Listener input |
| Escape, `q`, C-g or C-o | stop choosing; any other key also stops, and is then typed as usual |

### Making your own presentations

Any program can make its output clickable. Wrap the printing of an object in `with-output-as-presentation`, giving the stream, the object and a presentation type; then attach actions to the type with `define-presentation-command`. Here is a small example that builds on a structure. (It was run and its screens captured as shown.)

```lisp
(defstruct gene name len)

(define-command (list-genes :documentation "List some genes as clickable objects") ()
  (dolist (g (list (make-gene :name "BRCA1" :len 81189)
                   (make-gene :name "TP53"  :len 19149)))
    (with-output-as-presentation (*standard-output* g 'gene)
      (format t "~A (~D bp)" (gene-name g) (gene-len g)))
    (terpri)))

(define-presentation-command (show-length gene :documentation "Show length" :default t) (g)
  (format t "~&~A is ~D bp~%" (gene-name g) (gene-len g)))
```

The presentation type `gene` is simply the structure's class name; any class works as a type. `define-presentation-command` takes `(name type &key documentation default)` and one variable bound to the object. `:default t` makes it the left-click action. After typing `:list-genes` and hovering over the first line, the documentation line says:

```text
 L: Show length   M: Copy to input   R: menu   [gene] #S(GENE :NA
```

A left click runs the action and prints into the Listener:

```text
CL-USER> :list-genes
BRCA1 (81189 bp)
TP53 (19149 bp)
BRCA1 is 81189 bp
CL-USER>
```

and a right click shows the menu, with your command at the top because it is the most specific:

```text
│BR╔═gene══════════════╗
│TP║ Show length       ║
│BR║ Describe          ║
│  ║ Copy to input     ║
│CL║ Copy to clipboard ║
│  ║ Inspect           ║
│  ╚═══════════════════╝
```

*Describe*, *Copy to input*, *Copy to clipboard* and *Inspect* are inherited from the universal type `t`. You wrote one definition and you got a context menu.

> **Note** `with-output-as-presentation` only does something on a window pane. On a plain stream the body just prints, so code written this way works unchanged in the line Listener, in a file, and in a notebook cell with its output captured.

The function form is `present`: `(present object :type 'gene :stream out)` prints the object's printed representation as a presentation. A class can also define `present-graphically`, a generic function that draws the object itself; that is how a graph (Chapter 8) appears as a picture in a pane.

## Commands and typed input

A line that starts with a colon is a **command**. Commands can be abbreviated word by word, so `:sh pack` is `:show packages`; the hyphenated form works too (`:who-calls foo`). Missing arguments are prompted for. Tab completes command names, package names and symbols, and `:help` lists them all. You have seen a dozen already. Defining one is a short form:

```lisp
(define-command (greet :documentation "Greet someone") ((who string :prompt "Who"))
  (format t "~&Hello, ~A!~%" who))
```

The second argument is the argument list: each argument is `(variable type &key default prompt completion)`. The body's output goes to the Listener. Now the types do real work. If you type `:greet` with no argument, the Listener prompts `Who:`; and during that prompt, **a click on any object on the screen that fits the type answers it**. In the earlier example `:gene-info` (defined with `((g gene :prompt "Gene"))`) turns the click on a gene into its argument:

```text
CL-USER> :gene-info
Gene: #S(GENE :NAME "BRCA1" :LEN 81189)
info: BRCA1
```

The mouse documentation line says *L: use this for ...* over the presentations that qualify. This is the original Genera command-processor idea: commands take typed arguments, and any displayed object of the right type can supply one.

What about a click on an object that is *not* quite the right type? A **translator** can turn it into one. The system comes with a few (a backtrace frame can answer for a symbol, a condition for a string, a process for its name), and you can add your own:

```lisp
(define-presentation-translator package-to-name (package string :documentation "its name") (p)
  (package-name p))
```

Now, after `(find-package :cl-user)` has printed a package presentation, typing `:greet` and clicking that package answers the prompt with its name:

```text
CL-USER> :greet
Who: "COMMON-LISP-USER"
Hello, COMMON-LISP-USER!
```

### `accept`

Commands are not the only consumers of typed input. A program calls `accept`:

```lisp
(accept 'integer :prompt "How many")
(accept '(member :red :green :blue) :prompt "Colour" :default :red)
```

In the window Listener the prompt replaces the Listener's own. Typing a wrong answer is reported and you are asked again. Driven with the keystrokes `abc`, Return, `42`, Return, the screen shows:

```text
CL-USER> (accept 'integer :prompt "How many")
How many (an integer): abc
abc is not an integer
How many (an integer): 42
=> 42
=> INTEGER
```

(`accept` returns two values: the object and its type, hence the second `=>` line.) Return on an empty line takes the default; Tab completes the names of members, packages, symbols and files; C-g on an empty line gives up the evaluation. Outside the window system `accept` simply reads a line, so programs that use it run in the line Listener unchanged.

The type language is: any class or type name (`integer`, `string`, `symbol`, `keyword`, `character`, `package`, `number`, `function`), presentation types such as `frame`, and also `boolean` (yes or no), `expression` (any form, not evaluated), `pathname`, and compound types `(integer 1 10)`, `(member a b c)`, `(or integer string)`, `(sequence integer)` (separated by commas) and `(null-or-type type)`. `accept-from-string` parses without prompting (with `*read-eval*` off), which is handy for testing a type:

```lisp
(accept-from-string 'integer " 42 ")                  ; 42
(accept-from-string '(member :red :green :blue) "gr") ; :GREEN  (a unique prefix)
(accept-from-string '(integer 1 10) "11")             ; signals INPUT-NOT-OF-REQUIRED-TYPE
```

A `pathname` argument that is a command's last argument takes the rest of the line, so a file name can contain spaces; otherwise it is one word, or a string in double quotes. `:completion` in an argument spec completes it another way: a presentation type, or a function of the text typed so far that returns the completions.

### Dialogs: `accepting-values`

`accepting-values` turns the `accept`s in its body into one dialog window:

```lisp
(accepting-values (*standard-output* :label "Plot")
  (list (accept 'integer :prompt "Points" :default 100)
        (accept '(member :line :scatter) :prompt "Kind" :default :line)
        (accept 'boolean :prompt "Grid" :default t)))
```

Driven headless (this time with `wm-run-events`, so the script can look at the screen while the dialog is open):

```lisp
(in-package :cl)          ; the parser, %term-parse, is an internal name
(load "harness.lisp")
(defun script-lines (&rest lines)         ; lines of typing, as input events
  (%term-parse (apply #'%string-concat
                      (mapcar (lambda (l) (%string-concat l (cr))) lines))))
(defun at (fn) (list (list :call fn)))    ; an event that calls FN at that point

(let ((wm (new-wm 20 64)))
  (wm-run-events wm
    (append
      (script-lines "(accepting-values (*standard-output* :label \"Plot\") (list (accept 'integer :prompt \"Points\" :default 100) (accept '(member :line :scatter) :prompt \"Kind\" :default :line) (accept 'boolean :prompt \"Grid\" :default t)))")
      (at (lambda () (show wm "dialog")))             ; look at the screen
      (list (list :key :down 0) (list :key 13 0))     ; Down, Return: change Kind
      (at (lambda () (show wm "after the change")))
      (list (list :key :end 0))))                     ; End: done
  (show wm "finished"))
```

Events are lists such as `(:key code modifiers)` and `(:mouse kind column row button modifiers)`; `(:call function)` is the one the harness adds to the real parser's repertoire. The dialog while open:

```text
╔[□][↕][↔]  Plot                                          [×]╗
║ Points: 100                                                ║
║ Kind: [line]  scatter                                      ║
║ Grid: Yes                                                  ║
║                                                            ║
║ [Done]  [Abort]   Up/Down: field  Return: change  End: don ║
╚════════════════════════════════════════════════════════════◢
```

Up and Down (or Tab) choose a field; Return changes it. For a choice or yes/no field, Return steps through the values and a click picks one; for others, type the new value and press Return. A click on a presentation anywhere fills the selected field. After the Return on Kind, the field shows `Kind: line  [scatter]`, and End (or clicking `[Done]`) returns the body's value: the Listener prints `=> (100 :SCATTER T)`. Escape (or `[Abort]`) gives up. Crucially the body is *re-run after every change*, so later fields can depend on earlier ones, a useful way of making a form with conditional fields:

```lisp
(accepting-values ()
  (let ((n (accept 'integer :prompt "N" :default 1)))
    (if (> n 1)
        (list n (accept 'string :prompt "Unit" :default "cm"))
        (list n))))
```

The `Unit` field appears only once N is greater than 1. Outside the window system `accepting-values` just asks the questions one after the other.

## Formatted output: tables, trees and boxes

Because panes know about presentations, the Showcase formatting macros of Genera work here: each *cell* of a table writes to a stream that collects it, so the table is measured and aligned when it ends, and whatever a cell printed (styles, presentations, even nested tables) keeps its meaning. This is the way to make output that is both tidy and clickable.

A table, typed into the Listener:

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

```text
Number Square
  1         1
  2         4
  3         9
  4        16
  5        25
```

`formatting-cell`'s first argument names the stream to rebind (`nil` or `t` mean `*standard-output*`, which is always rebound too, so a plain `princ` inside a cell works). Headings are drawn bold on a real screen. A cell takes `:align` (or `:align-x`) of `:left`, `:center` or `:right`, `:align-y`, and `:min-width`; the table takes `:equalize-column-widths`, `:inter-column-spacing`, `:inter-row-spacing`, `:extend-width` and `:multiple-columns`.

A tree comes from `format-graph-from-root`, given a root, a function that prints a node and a function that returns a node's children. Here is the number hierarchy, sideways and then vertically:

```lisp
(flet ((kids (c) (mapcar #'class-name (class-direct-subclasses (find-class c)))))
  (format-graph-from-root 'integer #'princ #'kids)
  (format-graph-from-root 'rational #'princ #'kids :orientation :vertical))
```

```text
INTEGER
├── BIGNUM
└── FIXNUM
      RATIONAL
  ┌───────┴───┐
RATIO      INTEGER
          ┌───┴───┐
       BIGNUM  FIXNUM
```

A node reached a second time is printed as `...` without its children, so graphs with shared nodes and cycles are drawn once; `:depth-limit` stops the drawing at a depth. Every node is a presentation, so a class name in this drawing can be clicked.

Smaller formatters:

| Macro or function | What it does |
|---|---|
| `formatting-item-list`, `format-item-list` | items in as many columns as fit (or `:n-rows` / `:n-columns`) |
| `formatting-multiple-columns` | the lines the body prints, flowed into several columns |
| `format-textual-list`, `formatting-textual-list` | `1, 2, and 3`, with each element a presentation |
| `surrounding-output-with-border` | a box: `:shape :rectangle`, `:oval`, `:drop-shadow` or `:underline`; `:thickness 2` for double lines |
| `indenting-output`, `filling-output`, `abbreviating-output` | indent, fill between words, cut to `:width` and `:height` |
| `with-underlining`, `with-character-face`, `with-character-style` | underline or embolden what the body prints |

```lisp
(surrounding-output-with-border (*standard-output* :shape :drop-shadow) (princ "boxed"))
(format-textual-list '(1 2 3) #'princ :conjunction "and")
```

```text
┌───────┐
│ boxed │
└───────┘
 ▒▒▒▒▒▒▒▒
1, 2, and 3
```

Layout is measured in character cells. A spacing or width that is an integer under 10 is a number of characters; a larger integer is pixels, at ten to a character; a string is its own width; `(3 :character)` and `(40 :pixel)` say which. `with-character-face` shows `:bold` as bold and `:italic` as underlined, because a character-cell window has no italics. `with-character-family` and `with-character-size` are accepted and ignored. Not provided: the graph formatters beyond `format-graph-from-root`, `formatting-graphics-cell`, and replay or redisplay of output.

> **Tip** These macros work on any stream. Written to a file or a string they produce aligned plain text, so a report function can serve both the window and a file.

## The Listener and the debugger

The window Listener is a line editor with Emacs keys on the input line: Control-a/e/b/f/k/u/w/y, Meta-b/f, and Up/Down or Meta-p/n for history. An unbalanced form continues on the next line. When the cursor is just after a `)` or on a `(`, that parenthesis and its mate are highlighted. Page Up and Page Down scroll the output.

Evaluation blocks the interface while it runs (the UI Listener evaluates in the same process that serves the screen); long jobs belong in a background process, which is also what notifications are for.

An error stops where it happened and enters the debugger in the same window. The prompt becomes `CL-USER debug 1>`. Here is a real session, with a function `try` that calls a `boom` that signals an error:

```text
CL-USER> (try 42)
Error: boom 42
  [simple-error]  debug level 1
  0: Return to the Listener  [ABORT]
  0: (TRY 42)
  Type a restart number or click one; forms are evaluated where the error happened.  :help
CL-USER debug 1> :backtrace
  0: (TRY 42)
CL-USER debug 1> :frame 0
  0: (TRY 42)
       arg 0 = 42
  (the arguments are in *FRAME-ARGS*)
```

* Type a restart's number and Return, or click the restart. A restart that takes a value (`use-value`) wants a form after the number: `1 42`.
* `:abort` leaves this level; `:continue` continues from `break` or `cerror`; `:restarts` lists them again.
* Forms you type are evaluated *where the error happened*: special variables have the values they had there. An error among them goes to level 2, and so on.
* `:backtrace` shows the frames; `:frame N` shows one with its arguments and stores them in `*frame-args*`. Clicking a frame is the same as `:frame`, and its right-button menu has *Edit definition*.

While one Listener is in the debugger the other windows keep working. Quitting with F10 leaves the debugger too. `(break)` enters it on purpose, and with the environment variable `NG_NODEBUG` set, errors are only reported and the evaluation is abandoned.

> **Gotcha** The window-system manual says `:bt` shows the whole backtrace. In this build the command is spelled `:backtrace` (it is also what the debugger's own "more frames" hint should say): typing `:bt` inside the debugger gives `Unknown command: BT` and, since an error in the debugger enters a deeper level, `debug level 2`. `:abort` returns you to level 1.

Under the hood the debugger runs a *nested* event loop at the point of the error, so the stack, restarts and special bindings are all intact, and it keeps serving the whole window system until a restart ends the level. Choosing a restart in an outer level, even from another window, unwinds the levels above it.

## Settings and themes

`:settings` opens the Settings window. Click a value to use it at once: the colour theme, how windows are tiled, and so on. A `*` marks a change that is not saved yet. `[Save settings]` (or `s`) keeps your choices for next time, `r` reverts to the saved file and `d` restores the defaults.

```text
NeoGenera Settings
Click a value to use it now.  * marks a change that is not saved yet.
Keys: s save, r revert, d defaults, q close

[Save settings]  [Revert to saved]  [Restore defaults]

Theme
  Colour theme of the window system (F8 cycles).
  ( ) classic  (x) green  ( ) amber  ( ) mono

Tile Mode
  How windows are tiled (F7 and :tile change it too).
  (x) horizontal  ( ) vertical  ( ) main  ( ) grid
```

The same things are available from the Listener. `:set` lists every setting with its description; `:set theme green` changes one (a unique prefix of the name is enough, so `:set th green` works); `:save-settings` writes the file. The settings that exist in this version are:

| Setting | Values | What it does |
|---|---|---|
| `theme` | classic, green, amber, mono | the colour theme (F8 cycles) |
| `tile-mode` | horizontal, vertical, main, grid | how F7 tiles |
| `wholine` | on, off | the heap and GC gauges in the who-line |
| `kitty-keys` | on, off | ask the terminal for the kitty keyboard protocol, so Shift-, Ctrl- and Meta-Return are distinct keys (kitty, Ghostty, WezTerm, iTerm2) |
| `graphics` | auto, on, off | draw images with terminal graphics (see Chapter 8) |
| `cursor` | blink, solid | the text cursor |
| `save-history` | on, off | keep your command history between sessions |
| `history`, `bookmarks` | (counts) | shown for information: the Listener history and documentation bookmarks |

The themes: `classic` is black on white, `green` and `amber` are phosphor monochromes, and `mono` uses only attributes (bold, reverse, underline) for terminals or situations where colour is a problem. Output uses truecolor when `COLORTERM` says the terminal supports it, 256 colours otherwise. The screen flush compares what it wants with what the terminal is known to show and sends only the cells that changed, so an unchanged screen costs one cursor-move sequence. Chinese, Japanese and Korean characters and emoji take two columns; combining accents join the letter before them.

Settings are stored in `~/.neogenera/settings.lisp`, or in `$NEOGENERA_HOME/settings.lisp` when that variable is set. The file is *data*, one `(:name value)` entry per line; it is never evaluated, and an entry that is unreadable or invalid is skipped. It is only written when you save. Once it exists, your command history and documentation bookmarks are refreshed in it each time you quit.

> **Gotcha** The command history can contain anything you typed, including passwords typed into a form by mistake. Check who can read your home directory, or turn `save-history` off.

If you want settings applied from code rather than clicks, there is an init file loaded after the settings (see the user guide), and `(set-setting :theme :green)` is the Lisp form of `:set`.

## Window layouts

Windows pile up. You open a Listener, two editors, a notebook, a file browser; you quit; tomorrow you want them back. `:save-layout NAME` remembers where every window is, how big it is, which is in front and how the windows are tiled. `:restore-layout NAME` puts them back as that layout had them.

The clever part is the word *back*. Windows are matched by kind and title (then by kind alone), and windows the layout does not mention are left alone. A window the layout names that you have since closed is **opened again**, when the layout knows how. Each window is saved with a *recipe*, the little data it takes to make such a window again. These can be remade: a Listener, an editor (with the files its buffers visited), a notebook (with its file), a file browser (its directory), a documentation window (its topic and viewer), Peek (its mode), Settings, Metering, and any game or demo. Windows that hold data only in memory (an Inspector, a graph, a data frame) cannot be, and are reported.

Here is a real run. Four windows were open (Listener, Editor, Documentation, Files); the layout was saved; then the Editor and the Files browser were closed; then the layout was restored:

```text
CL-USER> :save-layout work
Saved layout work: 4 windows
CL-USER> :layouts
  work  (4 windows, vertical)
CL-USER> :restore-layout work
Layout work: 4 windows placed (2 opened again)
```

and the screen has the Editor and the Files window back where they were. If a window cannot be remade you get a message of the form `Layout work: 5 windows placed (2 opened again); not open, and not known how to open: inspector-window`. From Lisp, `(restore-window-layout name wm :reopen nil)` only moves what is open and opens nothing.

`:layouts` lists the saved layouts and `:forget-layout NAME` removes one. They are kept in `layouts.lisp` next to the settings file, so they last from one session to the next. Layouts saved by earlier versions, which have no recipes, still work (they just cannot re-open windows).

## The who-line

The bottom line is the Genera who-line. On a wide screen it looks like this:

```text
 14:51  dreamy-compassionate-cray2f56da  Package: COMMON-LISP-USER  Notifications: 3     Heap [#.......] 35.8M  GC 0%      Listener
```

Left to right: the time; the user; the current package; the count of unread notifications (only when there are some); the **Heap** gauge, `[###.....] 12.3M`, which is how full the old generation is and its size; the **GC** gauge, the share of recent time spent collecting garbage (`:show-gc-status` has the details); and the selected window's name. There is also a *run light* (a spinner) that shows when the system is busy, which stops while a Listener sits in the debugger. The gauges only appear when there is room, and `:set wholine off` hides them.

## Notifications

Things that happen while you are busy with something else (a background process gets an error or finishes, a reminder falls due) are **notifications**. Each is shown on the bottom line until your next key or click, and counted in the who-line until you have read it. The newest 200 are kept.

| Command | What it does |
|---|---|
| `:notifications` | show the new ones, oldest first, and mark them read; `:notifications all` shows every one |
| `:clear-notifications` | forget them |
| `:remind 90 stir the sauce` | a notification of kind `:reminder` after 90 seconds |

A process started with `:notify t` in its spec notifies when it finishes, and the error of any background process becomes a notification of kind `:error`. This is a real session:

```lisp
(notify "one")
(notify "two" :kind :error)
(process-run-function '(:name "Long job" :notify t) (lambda () (sleep 0.2) 42))
(sleep 1)
:notifications
```

```text
CL-USER> :notifications
14:51:36  info: one
14:51:36  error: two
14:51:37  info: Process Long job finished
```

and while they were unread the who-line said `Notifications: 3`. `notify` takes `text &key kind source` and may be called from any process; `show-notifications`, `clear-notifications` and `remind` are the Lisp forms of the commands, and `*notifications*` is the list. This gives a convenient idiom for long jobs: start one in a background process with `:notify t`, carry on working in the Listener, and the system tells you when it is done. Genera also had Converse, messages between users; there is one user here.

## Hardcopy

`:hardcopy file FILE [OUTPUT]` makes a PDF listing of a file, and `:hardcopy screen [OUTPUT]` one of the screen as text. The editor has `hardcopy-buffer` and `hardcopy-region`. With `*hardcopy-printer*` set to a printer's name, or `t`, the PDF is also sent to it with `lp`.

```text
CL-USER> :hardcopy screen /tmp/screen.pdf
Wrote /tmp/screen.pdf
CL-USER> :hardcopy file /tmp/ngwork/ch07/a.lisp /tmp/ngwork/ch07/a.pdf
Wrote /tmp/ngwork/ch07/a.pdf
```

Both PDFs were produced (a few kilobytes each) in the run used for this chapter. Use the screen form to document a window layout, as with the captures in this chapter, and the file form to print code.

## Small applications that live in windows

### The file browser

`:files` (or F9 F) opens a window on a directory: directories first, with sizes and dates, and a preview of the selected entry on the right.

```text
╔[□][↕][↔]  Files: /tmp/ngwork/ch07/                          [×]╗
║/tmp/ngwork/ch07/   (10, by name)                               ║
║ home/                                         2026-12-16 14:46 ║
║ a.lisp                                   275  2026-12-16 14:46 ║
║ b.lisp                                   337  2026-12-16 14:46 ║
║ ...                                                            ║
║RET open  BS up  e edit  v view  d delete  r rename  + new dir  ║
╚════════════════════════════════════════════════════════════════◢
```

| Key | Action |
|---|---|
| Up/Down, Page Up/Down, Home/End | move; a letter jumps to the next name starting with it |
| Return or Right | open a directory, or edit a file; a second click does the same |
| Backspace or Left | the parent directory |
| `v`, `e` | view the file, edit it |
| `d`, `r`, `+` | delete (asks first), rename, make a directory |
| `c` | copy the path to the Listener's input |
| `s`, `.`, `p`, `g` | sort by name, size or date; show hidden files; the preview; reread the directory |
| `q` | close |

When anything asks for a file name (an `accept` of `pathname`, or a command argument of that type), clicking an entry answers it. That is the presentation idea again: the file browser is an object source for any prompt that wants a pathname.

### Peek

`:peek` (F9 P) is Peek: a window with three views, switched by `P`, `M` and `W`, refreshed every second. *Processes* lists each process with its state, run time and number of context switches, and clicking a process offers commands for it; *Memory* shows heap use and collections; *Windows* lists the windows. `:peek memory` starts on a given view:

```text
╔[□][↕][↔]  Peek: Memory                                          [×]╗
║P Processes   M Memory   W Windows   G refresh  Q quit              █
║                                                                    █
║  Heap                                                              █
║    Objects           27,720K  of 524,288K                          ░
║    Conses             7,565K  of 524,288K                          ░
║    In use            35,285K                                       ░
║    Collections             0                                       ░
╚════════════════════════════════════════════════════════════════════◢
```

### The Inspector

`:inspect expr` opens the Inspector on a value (F9 I only selects an existing one). It shows the object's parts as presentations: click a value to descend, Backspace goes back, `g` refreshes, `q` closes, and `:set-entry N EXPR` edits a slot or element in place.

```text
╔[□][↕][↔]  Inspector: (1 "two" :THREE)                             [×]╗
║list: (1 "two" :THREE)                                                ║
║   0 0: 1                                                             ║
║   1 1: "two"                                                         ║
║   2 2: :THREE                                                        ║
║click a value to descend; BACKSPACE goes back; g refreshes; q closes; ║
║:set-entry N EXPR edits                                               ║
```

The Inspector and the other development tools are the subject of the developer-tools chapter; mention here is only to show that they are ordinary windows with ordinary presentations.

### Edit Buffers

In the editor, `M-x Edit Buffers` (or C-x C-b) lists the editor's buffers in a read-only `*Edit Buffers*` buffer, one per line: a flag column, a modified mark, the name, size, mode and file. It is Zmacs's buffer list, and the keys act on the line at point:

| Key | Action |
|---|---|
| Return or `f` | select the buffer on this line |
| `s` | flag it to be saved |
| `k` | flag it to be killed |
| `u` | remove the flag |
| `~` | say it is unmodified |
| `x` | do what the flags say |
| `n`, `p` | next and previous line |
| `g`, `q` | refresh the list, leave it |

Flag several buffers, press `x`, and the saves and kills happen in one go. Killing asks first when a buffer is modified; saving a buffer that visits no file is reported, not an error. A fresh session shows:

```text
Buffers  (RET select, s save, k kill, u unflag, ~ unmodify, ...
  * *scratch*                     57  Lisp
```

(`*` is the modified mark; `M-x List Buffers` is the older plain listing.)

## The Document Examiner

NeoGenera documents itself from three sources that share one format: manuals in Markdown, docstrings, and generated pages for every symbol. The viewer, the HTML export and the PDF export all render the same nodes. This is Genera's Document Examiner, and it is a window like any other (F9 D).

| Command | What it shows |
|---|---|
| `:doc` | the table of contents |
| `:doc window-system` | a manual topic (this chapter's manual) |
| `:doc mapcar` | a symbol: signature, docstring, value, class structure and where it is defined |
| `:search-doc words` | ranked results across manuals and docstrings |
| `:bookmark`, `:bookmarks` | save and list pages |
| `:tutorial` | interactive lessons |

In a documentation window, click a link to follow it and press Backspace to go back; `b` bookmarks the page and `t` shows the contents. Every page ends with **Candidates**, the topics most related to it. A Lisp example in the text is clickable: a click runs it in the Listener. Every code block's right-button menu has *Copy*, which puts the code (as written) on the editor's kill ring, so `C-y` pastes it into a buffer, and on the system clipboard where the terminal allows it. A left click on code in another language (a fence such as ```` ```pascal ````) copies it rather than running it. A name in code font that is a known function is a link too.

The Examiner's own commands are the lookup tools of Genera's Document Examiner. They can be abbreviated by word, so `:show cand prefix edit` works:

| Command | What it does |
|---|---|
| `:show-candidates [strategy] words` | topics that match; strategy is `smart` (ranked full text, the default), `substring` or `prefix` of a name or title, `keyword`, or `exact` |
| `:show-overview topic` | where a topic fits: its category and keywords, siblings, sections, what it refers to and what refers to it |
| `:show-table-of-contents [topic]` | the sections of a document, or the documents of a category |
| `:reselect-candidates` | the candidate lists and searches so far, newest first; click one to see it again |
| `:select-viewer name`, `:show-viewers`, `:remove-viewer name` | named viewers, as separate documentation windows |
| `:save-private-document name`, `:read-private-document name`, `:load-private-document name`, `:show-private-documents` | turn your bookmarks into a named private document and back |

Searching for topics whose names start with "window":

```text
╔[□][↕][↔]  Documentation: candidates (prefix) window                       [×]╗
║Candidates: window  (prefix, 9 topics)                                        ║
║Click a topic to read it; the right button gives its overview.  Other         ║
║strategies: smart substring keyword exact                                     ║
║                                                                              ║
║  The Window System  [document]  bin/neogenera --ui starts a text window      ║
║  system ...                                                                  ║
║  WINDOW-ZOOMED  [symbol]  Function (window-zoomed wm win)                    ║
║  WINDOW-ZOOM-BOX-AT  [symbol]  Function (window-zoom-box-at win lx ly)       ║
║  WINDOW-FROM-RECIPE  [symbol]  Function (window-from-recipe wm recipe)       ║
...
```

Notice that documents and symbols are in the same list: a manual and a function are both just *topics*. Bookmarks are shared by all viewers (unlike Genera, where each viewer has its own) and are kept in the settings file.

### Writing for the Examiner

Your own code joins the system by docstring. A string after the lambda list of `defun` or `defmacro`, and after the value of `defvar` and `defparameter`, is recorded; read it with `documentation`. Docstrings may use inline Markdown (`code`, *emphasis*, **strong**). To write a whole manual, write Markdown and import it at build time with `import-markdown`; link targets are `topic:name` (another document), `fn:symbol` (a symbol's documentation) or a web address. This book's chapters follow the same conventions. `:export-docs directory` writes `index.html`, one HTML file per document, `reference.html` (every documented symbol with its lambda list) and `manual.pdf`, and `doc-coverage` reports which exported symbols have neither docstring nor mention in a manual. `deflesson` defines the interactive lessons that `:tutorial` runs.

## The Demonstrations Facility

Genera shipped with a registry of programs whose only purpose was to show off the machine, and a command to list and run them. NeoGenera has the same, and it is extensible by dropping a file in a directory.

| Command | Lisp function | |
|---|---|---|
| `:show demonstration names` | `show-demonstration-names` | what is available: *loaded* and *not loaded yet* |
| `:run demonstration NAME` | `run-demonstration` | initializes it first if need be |
| `:initialize demonstration NAME [:force yes]` | `initialize-demonstration` | so the first run is fast |
| `:show demonstration summary NAME` | `show-demonstration-summary` | one line on what it does |
| `:show demonstration instructions NAME` | `show-demonstration-instructions` | how to use it |
| `:show demonstration background information NAME` | `show-demonstration-background-information` | where it came from |
| `:show demonstration legal notice NAME` | `show-demonstration-legal-notice` | copyright notices |

Names can be abbreviated to a unique prefix and every name in a listing is clickable (left runs it, right offers the rest). `:run demonstration` takes `:show instructions yes|no|ask`, `:specify options yes` (be asked for each parameter) and `:options (:size 10)`. The shipped set has one demonstration per file in `examples/`, called `example-hello`, `example-mandelbrot`, `example-prolog` and so on, which runs the example and prints its output in the Listener:

```text
CL-USER> :show demonstration summary example-mandelbrot
Example-Mandelbrot: The Mandelbrot set, iterating z -> z^2 + c with built-in complex
numbers; ASCII art plus a colour image (PPM).
CL-USER> :run demonstration example-hello
Nothing to type: it runs the file examples/01-hello.lisp and its output appears in the Listener.
20! = 2432902008176640000
100! has 158 digits
2^100 = 1267650600228229401496703205376
1/3 + 1/6 = 1/2
pi to 10 places: 3.1415926536
1, 4, 9, 16, 25, 36, 49, 64, 81, 100
```

The graphics demos and games of the next section are demonstrations too, when the window system is running.

### Adding your own

A *definition file* is a file `NAME.demo` containing a `define-demonstration` form. It is not loaded until the demonstration is first named, so listing is always fast. Put it in `~/.neogenera/demos/` (or `$NEOGENERA_HOME/demos/`):

```lisp
;;; ~/.neogenera/demos/my-toys.demo
(define-demonstration my-toys ((size 8 '(integer 0 100)))
    (:instructions "Sit back, relax, and enjoy the ride."
     :background-information "Toys, as the hobby of J. Doe."
     :legal-notice "Copyright (c) 1990 J. Doe. All Rights Reserved.")
    "Show off my skills as a toymaker."
  (dotimes (i size)
    (format t "~&toy ~D: ~A~%" i (make-string (1+ i) :initial-element #\*))))
```

The form is: a name; the *parameters*, each `(variable initial-value type)` and visible as variables in the body; a list of options; a one-line summary; and the body. Then:

```text
CL-USER> :run demonstration my-toys :options (:size 3)
Sit back, relax, and enjoy the ride.
toy 0: *
toy 1: **
toy 2: ***
CL-USER> :show demonstration legal notice my-toys
Copyright (c) 1990 J. Doe. All Rights Reserved.
```

`My-Toys` appeared in `:show demonstration names` as soon as the file was in place. The options you can give are `:pretty-name`, `:required-systems` (loaded when it is initialized), `:initializer` (run once before the first run), `:initialize` (do it as soon as the definition loads), the three texts (a string, or a function of a stream that prints it), and `:restrictions`: `:large-screen-only` (a window of at least 100 by 28 characters) and `:window-system-only` (needs `--ui`). Definition files are searched along `*demonstration-pathnames*` (add your own wild pathnames to it), then in the settings directory's `demos/` and the source tree's `examples/demos/`; the first file of a given name wins. Differences from Genera: there is no `:more-processing` or `:output-destination` option (a demonstration prints to the Listener it was run from), and files are found with `directory` patterns rather than `SYS:SITE;` logical pathnames. `load-example` runs a file from `examples/` with its relative paths made absolute, which is what the shipped definitions use.

## Graphics demos and games

`:demo` pops up a menu of graphics demos in the spirit of the Lisp Machine's display hacks:

```text
╔═Demos═════════════════════════════════════════════════════════════════
║ Colour Circles    shaded circles, colour-map cycling
║ Munching Squares  the PDP-1 hack: x xor t
║ Lissajous         turning Lissajous figures
║ Bouncing Lines    a line bouncing off the walls, with its trail
║ Life              Conway's Game of Life
║ Mandelbrot        the Mandelbrot set, painted row by row, diving into
║ Boids             a flock of birds steering by three simple rules
╚═══════════════════════════════════════════════════════════════════════
```

Choose one and it runs in its own window; `:demo circles` (or any abbreviated name) starts one directly. In every demo Space (or a click) pauses and resumes, `N` starts again, `+` and `-` change the speed, and `Q` closes the window. Some have keys of their own (Colour Circles `S` for rings, Life and Boids `R` for a new random start, Mandelbrot `N` for the next view). Colour Circles is colour-map animation as old colour framebuffers did it: the picture is a grid of palette indices, and each frame only computes a new palette of 256 colours and maps the indices through it, so the colours flow from circle to circle without redrawing a pixel. The demos draw with the terminal's graphics in kitty and Ghostty and with half-block characters elsewhere (Chapter 8 explains both).

Here are three of them, captured headless as images after a few frames (the demo window's own image, written out with `write-png-file`):

![Colour Circles after 40 frames. The picture is drawn once; only the palette changes.](images/demo-circles.png)

![Boids after 200 frames from a random start. The flock has aligned and is flying in formation.](images/demo-boids.png)

![The Mandelbrot demo painting the full set before it begins to dive into the next view.](images/demo-mandelbrot.png)

### Writing a demo

A new demo is a subclass of `demo-window` with methods on `demo-setup` (start on a fresh image, `demo-image`) and `demo-step` (draw the next frame), and optionally `demo-key`, `demo-keys-help` and `demo-base-interval`. `define-demo` adds it to the menu. Here is a complete one, a dot spiralling outwards, using the image primitives of the next chapter (`image-disc`, `rgb`):

```lisp
(defclass spiral-demo (demo-window) ((angle :initform 0.0 :accessor spiral-angle)))
(defmethod demo-setup ((w spiral-demo)) (setf (spiral-angle w) 0.0))
(defmethod demo-step ((w spiral-demo))
  (let* ((img (demo-image w)) (pw (demo-width w)) (ph (demo-height w))
         (a (+ (spiral-angle w) 0.2))
         (r (* 0.4 (min pw ph) (/ (mod a 25.0) 25.0))))
    (setf (spiral-angle w) a)
    (image-disc img (+ (/ pw 2) (* r (cos a))) (+ (/ ph 2) (* r (sin a))) 2 (rgb 255 200 0))))
(define-demo :spiral "Spiral" 'spiral-demo "a dot spiralling outwards")
```

After this, `:demo spiral` opens a window (the new entry is last on the `:demo` menu; I checked that `*demos*` becomes `(:CIRCLES :MUNCHING :LISSAJOUS :BOUNCE :LIFE :MANDELBROT :BOIDS :SPIRAL)`). The window shows the standard help line `Space pause  N new  +/- speed  Q quit`. Note that the demo never clears the image, which is why the spiral accumulates. The window manager asks each window how often it wants frames (`window-frame-interval` returns milliseconds) and calls `window-animate` to draw one; any window, not only a `demo-window`, can be animated by defining those two methods. After drawing on an image that is already shown, call `image-changed`.

### Games

`:games` offers Blockfall (falling blocks), Minichess (Gardner's 5x5 chess against the computer), Reversi, Mines, and Grognard, a framework for hex-and-counter style wargames that ships with three battles (Cowpens, Pickett's Charge, and a fantasy called Nightspire). Every game works with either the keyboard or the mouse, and has `Q` to close. Playing them is the best possible test of your terminal's mouse and graphics support, and they exist for the same reason the Lisp Machine demos did: to put the system under load and show it off. For details of each game's keys, see `:doc window-system`. The more interesting facts for a programmer are these.

* Games and demos are *windows*, so they take part in tiling, layouts (a saved layout re-opens a game) and F9.
* A game is a subclass of `game-window`, where `game-layout` says where its images ("views") go, `game-render` draws a view, `game-draw-text` writes the text around them, `game-key` and `game-click` handle input, `game-interval` and `game-tick` move it along by itself, and `define-game` adds it to the `:games` menu. A game drawn in text rather than images (Mines) has no views and gets clicks through `game-cell-click`.
* Grognard's engine and computer player need no window at all. A battle can be balanced by having the computer play it against itself, using `grognard:grog-new-engine` and `grognard:grog-play-out`.

## What is UI-only and what is scriptable

A recurring question is which parts of this chapter you can program and which exist only as clicks. The honest summary:

| Facility | Scriptable? | How |
|---|---|---|
| Opening, closing, tiling, zooming windows | yes | `wm-add-window`, `wm-close-window`, `wm-tile`, `wm-place`, `wm-zoom`, `wm-raise` |
| Pressing keys, clicking | yes, headless | `wm-feed` with terminal bytes; `wm-run-events` with event lists |
| Reading the screen | yes | `screen-text`, `screen-find-text` |
| Commands (`:foo`) | yes | `define-command`; abbreviations and prompting come free |
| Presentations | yes | `with-output-as-presentation`, `present`, `define-presentation-command`, `define-presentation-translator` |
| Typed input | yes | `accept`, `accepting-values`, `accept-from-string` |
| Settings | yes | `set-setting`, `setting-value`, `:set`, the init file |
| Layouts | yes | `window-layout-capture`, `restore-window-layout`, `window-layouts` |
| Notifications | yes | `notify`, `remind`, `*notifications*` |
| Demos, games | yes | subclass `demo-window` / `game-window` |
| Dragging, resizing, scrollbar, the F-keys, the mouse wheel | UI only (described, not scripted) | but their effects, such as geometry, are ordinary window slots |
| Copy and paste, the clipboard | UI only | depends on your terminal (OSC 52, `pbcopy`, bracketed paste) |
| Terminal graphics | detect-only | the terminal answers a query when the window system starts |
| Colours, the mouse hover highlight | UI only | invisible in a text capture |

> **Note** Window geometry, focus and the contents of every window are plain data and plain CLOS slots. What you cannot do from a script is what needs a physical terminal: real mouse drags, the terminal's clipboard, and seeing colour.

## Exercises

1. **Make a clickable table.** Write a `:list-packages-sizes` command that prints each package's name and symbol count in a `formatting-table` (right-aligned numbers) and makes each name a presentation of type `package`. Verify with the harness that hovering a name shows *Browse package* as the left-click action.
2. **A dialog with a dependent field.** Using `accepting-values`, write a function `ask-sequence` that asks for a *kind* (`:dna` or `:protein`) and then, depending on it, for a length (`(integer 1 10000)`) and, for DNA only, a boolean *GC-rich*. Drive it headless with `wm-run-events` and check that changing the kind changes the fields.
3. **Your own demo.** Write a `demo-window` subclass that draws a bouncing disc, add it to the `:demo` menu with `define-demo`, then open it with `open-demo` on a headless window manager, advance it with `window-animate`, and write the image to a PNG with `write-png-file`. (Chapter 8 introduces `write-png-file`.)
4. **Layout round trip.** On a headless manager, open a Listener, an Editor and a file browser (with the F9 letters), save a layout, close everything except the Listener, restore the layout, and use `screen-find-text` to prove the windows returned. Which window kinds *cannot* be remade, and what does the system tell you?
5. **A demonstration.** Write `~/.neogenera/demos/primes.demo` with a parameter `limit` of type `(integer 2 10000)` that lists the primes up to it. Run it with `:run demonstration primes :options (:limit 50)`, and add `:window-system-only` as a restriction to see what changes when you run it in the line Listener.

## Where to go next

The window system's own manual is `:doc window-system`, with the Documentation System (`:doc documentation-system`) and the Demonstrations Facility (`:doc demonstrations-manual`) as companions. The demos and games used the picture primitives (`make-image`, `image-line`, `image-disc`), and the Graph viewer, the PNG-and-SVG plots and the 3-D surfaces all draw into images the same way. The next chapter, "Graphics and Visualisation", picks up exactly there.
