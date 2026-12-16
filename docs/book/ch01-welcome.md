# Welcome to NeoGenera

*In this chapter you will learn what NeoGenera is and where its ideas come from, how to build it and start it in each of its modes, and how to work in the Listener: commands, completion, history, the `*` variables and clickable results. You will take a first tour of the window system, the editor, the Inspector and the debugger, set up an init file and settings, and learn to find your way around the built-in documentation, which is the best reference you will ever have for the system.*

## What NeoGenera is

NeoGenera is a Lisp environment. You start it, and you are talking to a running Lisp system that you can inspect, change and extend while it runs. Almost everything you see is written in Lisp and is available to you in the same image: the compiler, the editor, the window system, the debugger, the documentation viewer and the libraries for mathematics, statistics and bioinformatics. Underneath there is a small kernel written in C: tagged objects, bignum arithmetic, a copying garbage collector, a bytecode virtual machine, a native-code compiler for the hot paths (the banner says `[JIT on]` when it is active), a reader and printer, and a terminal driver. Everything else is Lisp.

The name tells you the inspiration. Symbolics Genera was the operating environment of the Symbolics Lisp Machines, workstations of the 1980s and 1990s that grew out of the MIT Artificial Intelligence Laboratory. On a Lisp Machine there was no hard line between "the operating system", "the language" and "the application". You typed Lisp at a *Listener*, edited code in an Emacs-descended editor called Zmacs, looked at data with an *Inspector*, read the manuals in the *Document Examiner*, watched processes with *Peek*, and moved between those activities with the *SELECT* key. Output on the screen was not dead text: every printed object remembered what it was, and you could point at it and ask for commands that applied to it.

NeoGenera takes that way of working as a design target and implements it in a text terminal. It is not an emulator and contains no Symbolics code; it is a new system "in the spirit of" Genera. You will see the borrowed ideas everywhere:

* a **Listener** whose output is made of *presentations* (click a printed object, and the system offers actions for that kind of object);
* **colon commands** such as `:Show Packages` with prompting, completion and word-by-word abbreviation, descended from the Genera command processor;
* an Emacs-style **editor** that knows about Lisp definitions;
* an **Inspector**, cross-reference, trace, stepper, profiler and an interactive debugger with restarts;
* the **SELECT** key (here F9, followed by a letter);
* the **Flavors** object system alongside CLOS, resources, `letf`, locatives, stack groups, `defsystem` with patches, Statice, Joshua and the Demonstrations facility, all of which have Genera counterparts;
* hypertext **documentation inside the system**, with a Document Examiner modelled on Genera's.

On top of this, NeoGenera adds things Genera never had, because it is aimed at scientific and teaching work today: libraries for statistics, linear algebra, data frames, plotting and bioinformatics; compilers that bring other languages into the Lisp world (Pascal, Oberon, FORTRAN 77, C, Forth, Prolog, ZIL, the Wolfram language reader); and a notebook that mixes prose, code and results. Later chapters cover all of that. This chapter and the next two are about the foundation: the environment itself, the Common Lisp it implements, and the object, condition and macro machinery you will use to write real programs.

> **Note** The version covered in this book is NeoGenera 1.1.0. The Listener's banner shows the version, and `(lisp-implementation-version)` returns it as a string (`"1.1.0"`; `(lisp-implementation-type)` returns `"NeoGenera"`).

## Building and starting it

NeoGenera is built from source. You need a C compiler and `make`; nothing else. In a checkout of the repository:

```sh
make world             # build the kernel and the self-hosted system image
bin/neogenera          # line-mode Listener with the interactive debugger
bin/neogenera --ui     # the window system (needs a terminal)
```

### What `make world` does

The first command is the interesting one. It produces two files in `build/`: the executable `neogenera` and a *world image*, `neogenera.img`, which is a heap dump containing every function, variable, class and document of the whole system. The two travel together: the image is a heap dump for that particular binary, so you cannot use an image from one build with the executable from another. (Installed trees keep both in `lib/neogenera/`.)

Building the image is a bootstrap in three stages, and it is worth knowing about because it explains why the system is trustworthy as a self-hosting Lisp:

1. **stage 0**: the evaluator inside the C kernel loads the Lisp sources, including the compiler.
2. **stage 1**: that interpreted compiler compiles the whole system to bytecode files (`.nfasl`).
3. **stage 2**: the *compiled* compiler from stage 1 compiles the whole system again.

The build then checks that the output of stage 1 and stage 2 is byte-identical. If a compiler can compile itself and reproduce its own output exactly, you have strong evidence that it works. `make selfhost` repeats this check on its own, and `make repro-check` builds twice in different directories and requires byte-identical images and binaries.

Other targets you will use:

| Command | Purpose |
|---|---|
| `make world` | build the kernel and the world image |
| `make test` | the C checks, the Lisp test suites and real-terminal (pty) tests |
| `make examples` | run the example programs in `examples/` and write a gallery |
| `make conformance` | run about 600 cases written against the Common Lisp specification |
| `make install PREFIX=/usr/local` | install the binary, image, sources, HTML manuals and man page |
| `make dist` | a tarball of a prebuilt world |

On macOS without a package tap, `make install PREFIX=$HOME/.local` (or `/opt/homebrew`) is the way to install.

### Three ways to run it

The same image can be started in three different modes. You will use all of them.

**The line-mode Listener** is what you get from plain `bin/neogenera`. It reads Lisp forms from standard input, prints the values, and enters the interactive debugger on errors. It works in any terminal, over a pipe, and in scripts:

```text
$ printf '(+ 1 2)\n(defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1)))))\n(fact 20)\n:quit\n' | bin/neogenera
NeoGenera 1.1.0 [JIT on] -- type :help for help, :quit to leave.
CL-USER> 
3
CL-USER> 
FACT
CL-USER> 
2432902008176640000
CL-USER> 
```

(The input does not appear because it came from a pipe, not from a terminal; the prompt is repeated after each result.) Values print on their own lines; a form that returns several values prints each one, and one that returns none prints `; No values`.

**The window system** is `bin/neogenera --ui`. It takes over the terminal (it uses the alternate screen and turns on mouse reporting) and gives you overlapping or tiled windows: a Listener, an editor, an Inspector, documentation viewers, Peek and more. This is the mode the rest of the book assumes when it speaks of "the Listener" without qualification. It needs a real terminal; a modern one such as kitty, Ghostty, iTerm2, WezTerm or Alacritty gives the best results (graphs can then be drawn as real images), but the macOS Terminal and an Android Termux session work too.

**Headless** runs a file or an expression and exits. The options you need are `--load FILE`, `--eval FORM` and `--no-toplevel`, which means "do not enter a Listener afterwards":

```sh
bin/neogenera --no-toplevel --eval '(format t "hi ~A~%" (+ 1 2))'
bin/neogenera --no-toplevel --load examples/01-hello.lisp
```

The first prints `hi 3`. `--load` and `--eval` can be given several times and run in the order given. Without `--no-toplevel` the Listener starts after they finish, so `bin/neogenera --load setup.lisp` is a convenient way to start an interactive session with your own code loaded. `(exit 3)` ends the process with status 3, which makes a Lisp file a proper script:

```lisp
(format t "checking...~%")
(exit 3)
```

```text
$ bin/neogenera --no-toplevel --load check.lisp; echo "status=$?"
checking...
status=3
```

The complete list of kernel options is short: `-i IMAGE` (use another world image), `--no-image`, `--load`, `--eval`, `--save-image FILE`, `--no-toplevel`, `--ui`, `--toplevel NAME` and the garbage-collector debugging switches `--gc-stress`, `--gc-verbose` and `--gc-verify`.

> **Tip** Every example in this book that is a complete file can be run with `--no-toplevel --load file.lisp`. Files you load this way are evaluated in the `COMMON-LISP-USER` package. When an example shows output, it is what that command printed.

> **Gotcha** Forms loaded with `--load` from the command line run in the bootstrap evaluator rather than being compiled, which matters in a few places. For example, `who-calls` answers from the bytecode of compiled functions, so it finds nothing for functions defined only through `--load`. Definitions typed at the Listener are compiled, and so is a file loaded with `(load "file.lisp")` from Lisp code (for a script, `--eval '(load "file.lisp")'` gives you compiled code). The next chapter measures the difference: a sieve loop ran twelve times faster once compiled.

### The line-mode Listener's commands

Colon commands in the window Listener are the main subject of the next section. The line-mode Listener is simpler: `:help`, `:quit` (also `:q` or `:exit`) are keywords you type on their own, and the others are written as *lists*, because the line reader reads ordinary Lisp forms:

```lisp
(:apropos "hash-table-c")     ; list symbols whose names contain the string
(:time (expt 7 5000))         ; evaluate and report the time taken
(:package :ftn-user)          ; change the current package
```

For example, `(:apropos "hash-table-c")` prints `HASH-TABLE-COUNT [function] [variable]`. A line-mode session also keeps the classic variables `+`, `++`, `+++` (the last forms evaluated), `-` (the form being evaluated), and `/`, `//`, `///` (the lists of values of the last evaluations) as well as `*`, `**` and `***` (the last values themselves).

When an error occurs in the line-mode Listener you are put in the debugger:

```text
CL-USER> (car 5)

Error: The value 5 is not of type LIST
  [Condition of type SIMPLE-TYPE-ERROR]
Restarts:
  0: [ABORT] Return to the Listener top level
Backtrace (innermost first; :BT for more, :HELP for commands):
  0: ((LAMBDA))
  1: (CL::%LISTENER-EVAL-AND-PRINT (CAR 5))
  ...
debug 1> 
```

Type a restart's number to invoke it, `:bt` for more of the backtrace, or `:abort` to return to the top level. The window system's debugger is richer; we will meet it below.

## The Listener

Start the window system with `bin/neogenera --ui`. The screen is a Listener window, a line of key hints, and, at the bottom, the *who-line*: the time, your user name, the current package, gauges for heap use and garbage collection, and the name of the window you are in.

```text
╔[□][↕][↔]  Listener                                                         [×]╗
║NeoGenera 1.1.0 [JIT on] listener.  Type :help for commands; :tutorial to learn; ║
║:doc for the manual; Tab completes; click results.                                ║
║CL-USER> (+ 1 2)                                                                  ║
║=> 3                                                                              ║
║CL-USER>                                                                          ║
╚══════════════════════════════════════════════════════════════════════════════════◢
 F6 next window   F7 tile   F8 theme   F9 select   F10 quit   F11 copy/paste
 14:46  tester  Package: COMMON-LISP-USER     Heap [#.......] 33.3M  GC 0%     Listener
```

(This and the other window-system screens in this chapter were captured from a real session in a pseudo-terminal, trimmed of blank lines and, where noted, of some of their width.)

The prompt shows the current package, `CL-USER`. Type a form and press Return. If the form is not complete (an open parenthesis, an unfinished string), the Listener waits for more on the next line. The value is printed after `=>`. A form with several values prints them one after another; a form that prints output shows the output first.

### Your first session

Type these into the Listener, one at a time:

```lisp
(defun fact (n)
  "Return N factorial."
  (if (<= n 1) 1 (* n (fact (- n 1)))))
(fact 20)
(fact 50)
(/ (fact 50) (fact 48))
(float 1/3)
```

The answers, in order, are `FACT`, `2432902008176640000`, `30414093201713378043612608166064768844377641568960512000000000000`, `2450` and `0.3333333333333333` (the last three can be collected as `(list (fact 50) (/ (fact 50) (fact 48)) (float 1/3))`). Two things are worth noticing. First, integers never overflow: `(fact 50)` is exact, because NeoGenera has bignums. Second, `(/ 1 3)` is the exact ratio `1/3`, not a float; you asked for a float with `float`. Chapter 2 treats the number tower in detail.

> **Tip** The docstring in `fact` is not decoration. As you will see in the section on documentation, `:doc fact` will show it, and so will `(documentation 'fact 'function)`.

### The result variables

The Listener remembers the last three values in `*`, `**` and `***`, as every Lisp Listener does. It also remembers the last three *forms* in `+`, `++` and `+++`. This is how you chain explorations without naming intermediate results:

```text
CL-USER> (+ 1 2)
=> 3
CL-USER> (* 10 10)
=> 100
CL-USER> (list * ** ***)
=> (100 3 NIL)
```

`*` is 100, the newest value; `**` is 3, the one before; and `***` is `NIL` because only two values exist so far. If you have just computed something expensive, `(setq big *)` saves it before the next result overwrites it. When a result is a presentation (see below), middle-clicking it types a reference to it into your input line, which gives you the same convenience for objects that have no readable printed form.

### Colon commands

A line that begins with a colon is a *command* rather than a Lisp form. Commands have names of one or more words, and each word may be abbreviated to any unique prefix: `:sh pack` is `:Show Packages`. Hyphenated spellings also work (`:who-calls` is `:who calls`). If your abbreviation could mean several commands the Listener says so and lets you try again:

```text
CL-USER> :hist
Error: Ambiguous command HIST: HISTORY, HISTOGRAM
```

An error from a command, as from any other input, enters the debugger; `:abort` takes you back.

Arguments that you leave off are *prompted for*. Type the answer, or click any object on the screen of the right type: the line at the bottom of the screen says `L: use this for ...` over the objects that fit. Commands have typed arguments (expressions, symbols, packages, pathnames, words), and their completion follows the type: after `:package` Tab completes package names, and after `:edit` it completes file names.

The table lists the commands you will use constantly. `:help` lists all of them (more than two hundred in this build, covering every toolkit), each with a one-line description, in alphabetical order after a short header that puts the documentation commands first.

| Command | What it does |
|---|---|
| `:help` | list the commands |
| `:doc [topic]` | with no argument the documentation contents; otherwise a manual topic or a symbol |
| `:search-doc words` | ranked search across manuals and docstrings |
| `:tutorial [lesson]`, `:lessons` | interactive lessons |
| `:edit name` | open a file, or the source of a function, in the editor |
| `:inspect expr` | open an Inspector on a value |
| `:who-calls fn`, `:who-references var`, `:who-sets var`, `:callees fn` | cross-reference |
| `:trace fn`, `:untrace fn` | trace calls |
| `:step form`, `:step-trace form` | step or trace a whole evaluation |
| `:apropos text` | list symbols by name |
| `:show packages` | list all packages |
| `:package name` | select the current package |
| `:describe expr` | describe an object |
| `:history`, `:clear-history` | recent input |
| `:settings`, `:set`, `:save-settings` | settings (see below) |
| `:peek [mode]` | the system monitor |
| `:init-file` | show, edit (`:init-file edit`) or reload (`:init-file load`) your init file |
| `:quit` | leave the window system |

> **Gotcha** Abbreviations must be unique, and with more than two hundred commands that is less often than you would think: `:hist` could be `:history` or `:histogram` (the statistics library's), and `:hi` adds `:hint`. A command you type out in full always wins over longer ones, so `:history` works. When in doubt, type the first word in full and let Tab show you what is available. For timing a form in the window Listener, use the function: `(time (fact 1000))`.

Try the cross-reference commands on the function you just defined. Define a second function that uses `fact`, then ask who calls it:

```lisp
(defun choose (n k) (/ (fact n) (* (fact k) (fact (- n k)))))
(choose 10 3)
```

`(choose 10 3)` gives `120`. Now `:who-calls fact` opens a small window titled "Callers of FACT" listing `FACT` itself and `COMMON-LISP-USER::CHOOSE`, each with its lambda list and each a presentation you can click to jump to its source. The answers come from the bytecode of every compiled function, so calls that the compiler open-codes, such as `car`, `+` and comparisons, are not reported.

### Completion and history

Press Tab to complete. With the cursor after `(mapc`, Tab lists the completions below the prompt:

```text
CL-USER> (mapc
mapc  mapcan  mapcar  mapcon
```

Completion applies to symbols, to command names (`:sear` completes the first word, `:SEARCH`) and to command arguments by their type. Up and Down recall earlier lines. The input line is a small editor: Control-U deletes the line, and C-l clears the screen. `:history` shows recent input numbered, and `:clear-history` forgets it.

History is also saved between sessions if the `save-history` setting is on (it is by default). This is a convenience, and a hazard if you type secrets into the Listener, so turn the setting off in that case.

### Presentations: output you can click

The most characteristic feature of the window system is that *output remembers what it was*. When the Listener prints `#S(PT :X 1 :Y (2 3))`, it does not just put characters on the screen; it records that those characters present a particular structure object. Move the mouse over a printed object and the *mouse documentation line*, just under the windows, tells you what a click will do:

* **Left click** runs the default action for the object's type, often *Describe*.
* **Middle click** copies the object into the input line, as `(result 3)` when it has no readable printed form.
* **Right click** opens a menu of every action that applies to that kind of object, most specific first: edit definition, who calls, inspect, trace, and so on.

Everything is a presentation, not only results: backtrace frames, debugger restarts, test failures, manual cross-references and examples in the documentation, names in command output, items in listings.

If you have no mouse (or you are in a terminal where mouse reporting is awkward) press **C-o**. The newest presentation in view is highlighted; Tab and Shift-Tab move to the next and the previous one; Return acts like a left click, Space or `m` like a right click, `c` like a middle click, and Escape stops choosing.

Many of the demonstrations later in this book end with "click the result", and now you know the keyboard equivalent.

> **Note** Because the window system captures the mouse, your terminal's own text selection does not work as usual. **F11** shows the focused window alone, without its frame, and gives the mouse back to the terminal so you can select and copy text; the next key returns. Pasting works with the terminal's own paste key (Cmd-V, Ctrl-Shift-V): the paste arrives as one block, and in the Listener, line ends in it go into the input line and are not run.

## A first tour of the window system

You will meet the window system in depth in a later chapter. This is the five-minute version, enough to work comfortably.

**Windows.** Each activity lives in a window with a title bar. Drag a title bar to move the window and the bottom-right corner to resize it; click `[×]` to close it. The three boxes at the left of the title bar zoom the window (full screen, full height, full width); click the same box again to restore it. The mouse wheel scrolls the window under the pointer.

**Function keys.**

| Key | Action |
|---|---|
| F6 (or Meta-o) | next window |
| F7 (or Meta-t) | re-tile: horizontal, vertical, main and stack, grid |
| F8 | next colour theme: classic, green, amber, mono |
| F9, then a letter | **select** an activity |
| F10 | quit (asks first; mentions unsaved buffers and background processes) |
| F11 | copy/paste mode |

**The SELECT key.** F9 plays the role of Genera's SELECT key. After F9, a letter chooses an activity: `L` Listener, `E` Editor, `P` Peek, `F` Files, `D` Documentation, `I` Inspector and `S` Settings. If a window of that kind exists, it comes to the front; pressing the same letter again goes to the next one of that kind; if there is none, one is opened. F9 followed by *Control* and the letter always opens a new one, so F9 C-l starts a second Listener.

> **Note** A terminal sends the same code for both Alt keys and does not report a modifier pressed alone, which is why the Select key is F9 and not a bare modifier. Also, a few letters cannot be combined with Control because terminals send them as other keys: C-i is Tab, C-m is Return, C-h is Backspace.

Everything you can do with windows by mouse also has a command: `:tile`, `:theme`, and the layouts commands the window-system chapter describes.

## The editor

Open the editor with `:edit file`, `:edit function-name` or `:editor`. `:edit mapcar` opens the source file that defines `mapcar`, because NeoGenera records the location of every definition in the system; the editor is the same one you use for your own code. `:edit` on a file that does not exist opens an empty buffer that creates the file when you save.

Here is a complete first round trip, with the keys as you would type them. These steps were run in a real window session, and the screens below are what appeared.

1. At the Listener prompt, type `:edit /tmp/hello.lisp` and press Return. An editor window opens with a mode line `--  hello.lisp   (Lisp)   L1 C1   All` and the message `(New file)`.
2. Type the following. Do not type any indentation: Return indents the new line, and here it put two spaces in front of `(format`.

```lisp
(defun greet (name)
  (format nil "Hello, ~A!" name))
```

   The mode line changes to `**` as soon as the buffer is modified.
3. Press `C-x C-e` (hold Control, press x, then e). This evaluates the expression before point and shows the value in the echo area at the bottom of the editor window: `=> GREET`. The function now exists in the running Lisp.
4. Press `C-x C-s` to save. The echo area says `Wrote /tmp/hello.lisp`, and the mode line goes back to `--`.
5. Press `C-x C-c` to close the editor. Back in the Listener, type `(greet "world")` and see `=> "Hello, world!"`.

That is the whole edit-evaluate-test loop that Lisp programmers live in: you never leave the running system, and you never restart it to try a change.

### The keys you need on the first day

Keys are written Emacs-style: `C-` is Control, `M-` is Meta (Alt, or press Escape and then the key).

| Keys | Action |
|---|---|
| `C-f` `C-b` `C-n` `C-p`, arrow keys | move by character and by line |
| `C-a` `C-e` | start and end of line |
| `M-f` `M-b` | move by word |
| `M-<` `M->` | start and end of buffer |
| `C-v` `M-v` | page down and up |
| `C-k` | kill (cut) to the end of the line |
| `C-SPC`, `C-w`, `M-w`, `C-y` | set mark; kill region; copy region; yank (paste) |
| `C-/` or `C-x u` | undo (undo is a tree; nothing is ever lost) |
| `C-s` `C-r` | incremental search forward and backward |
| `M-%` | query-replace |
| `C-x C-f` | find or create a file (Tab completes) |
| `C-x C-s` | save |
| `C-x b` `C-x k` | switch to, and kill, a buffer |
| `M-x` | run any editor command by name |
| `C-c ?` | list the keys that work in this buffer |
| `C-x C-c` | close the editor |

And the keys that make it a *Lisp* editor:

| Keys | Action |
|---|---|
| `TAB` | indent the line; on an indented line, after a symbol, complete it |
| `M-TAB` | complete the symbol before point |
| `C-M-f` `C-M-b` | forward and backward over an expression |
| `C-M-a` `C-M-e` | start and end of definition |
| `C-M-q` | re-indent the definition |
| `C-x C-e` | evaluate the expression before point |
| `C-M-x` or `C-c C-c` | evaluate the definition at point |
| `M-.` and `M-,` | jump to the definition of the symbol at point; return |
| `C-c C-a` | show the lambda list of the function being called |
| `C-c C-d` | show the documentation of the symbol near point |
| `C-c RET` | macroexpand the expression after point once |

While point is inside a call, the echo area automatically shows the lambda list of the function, with the parameter for the argument at point highlighted. The parenthesis matching the one at point is highlighted too. The editor colours Lisp syntax and has language modes for the other languages the system supports (Pascal, Oberon, Forth, FORTRAN, C, Prolog, ZIL, bytecode assembly); a mode is chosen by the file's suffix.

### Evaluating tells you about your mistakes

When you evaluate Lisp from a buffer the editor keeps the compiler's warnings about what you evaluated: a call to a function that does not exist, a call with the wrong number of arguments (the message says what the function takes), and a variable that is bound but never used. `M-x list-compiler-warnings` shows them, and `C-c C-w` steps through them, with point on the offending form. Because a function that a later definition supplies is not an error, the editor re-checks the warnings against the definitions as they are by the time you look.

### Working with definitions

The editor remembers which top-level forms are definitions and when each was last compiled. After a morning of editing a program that spans several files, `M-x edit-changed-definitions` visits just the definitions that changed since they were last compiled, and `M-x compile-changed-definitions` compiles exactly those. `M-x edit-callers` visits every use of a name. These are the "definition-level" operations Genera's Zmacs made famous, and they are the reason a Lisp programmer rarely thinks in terms of whole files.

The editor manual (`:doc editor-manual`) describes the rest: rectangles, keyboard macros (`C-x (` ... `C-x )`, run with `C-x e`), regular-expression search with `C-M-s`, split views (`C-x 2`, `C-x 3`), Dired (`C-x d`) and the git commands under `C-x v`.

## The Inspector

The Inspector shows the insides of an object. Define a structure and ask for it:

```lisp
(defstruct pt x y)
(setq p (make-pt :x 1 :y (list 2 3)))
(inspect p)
```

`:inspect p` is the same thing as a command. An Inspector window opens:

```text
Inspector: #S(PT :X 1 :Y (2 3))
pt: #S(PT :X 1 :Y (2 3))
   0 X: 1
   1 Y: (2 3)

click a value to descend; BACKSPACE goes back; g refreshes; q closes; :set-entry N EXPR edits
```

Click `(2 3)` and you are looking at the list, element by element; Backspace goes back up. The Inspector works for lists, vectors, structures, CLOS instances (slot by slot), hash tables, functions, symbols (value, function, plist, package), packages, classes and numbers. `:set-entry 1 (list 9 9)` replaces component 1 of the object being shown with the value of the expression, which is a quick way to experiment with a live data structure. The Inspector is also one of the places where the philosophy of the system shows: you do not need a special "debug build" to look inside an object. The Inspector works on anything, any time.

A data frame opens in a special spreadsheet-style inspector with sorting, searching and jumping; it is covered in the data-analysis chapters.

Without the window system you still have `describe`, which the line-mode Listener, notebooks and scripts can use:

```lisp
(describe 3/4)
(describe "abc")
(describe '(1 2))
(describe #'fact)
```

```text
3/4
  is of type ratio
"abc"
  is of type string
  a string of length 3
(1 2)
  is of type cons
  a list of length 2
#<FUNCTION FACT>
  is of type function
  name: FACT
```

## When something goes wrong: the debugger

Define an average function that fails on an empty list, and call it:

```text
CL-USER> (defun avg (l) (/ (apply #'+ l) (length l)))
=> AVG
CL-USER> (avg nil)
Error: Division by zero
  [%division-by-zero]  debug level 1
  0: Return to the Listener  [ABORT]
  0: (AVG NIL)
  Type a restart number or click one; forms are evaluated where the error happened.  :help
CL-USER debug 1> :backtrace
  0: (AVG NIL)
CL-USER debug 1> :abort
; Back to the Listener
CL-USER> 
```

The prompt changes to `CL-USER debug 1>`. You are now *inside* the error: the computation is suspended, not abandoned. Several things are on offer:

* **Restarts** are the ways out, listed with numbers. Type the number or click the line. Here there is only the standard *Return to the Listener*.
* **Frames** are the calls in progress, innermost first, with their argument values. `:backtrace` shows them all; `:frame N` shows one with the arguments, and sets `*frame-args*` to them. A frame is a presentation: right-click for *Edit definition* and *Retry this frame*.
* **Forms typed at the debug prompt are evaluated in the context of the error**, so you can examine variables and call functions.
* `:return-from-frame N form` makes frame N return the values of *form* to its caller, and `:retry-frame N` runs it again with its arguments as they are now, after you have fixed the definition. This is how you repair a program without restarting the computation. The frames above are unwound: their `unwind-protect` cleanups run.
* `:abort` leaves this debugger level, and nested errors stack levels (`debug 2`, `debug 3`) that you leave one by one.

> **Note** The condition type of the division error prints as `%division-by-zero`, an internal name. When you write handlers in your own code, use the standard name `division-by-zero`; chapter 3 shows how.

> **Gotcha** The manual says `:bt` shows more of the backtrace "in both Listeners". In the window Listener we found that `:bt` is reported as an unknown command and the command is spelled `:backtrace`, because abbreviations match the *beginning* of each command word and `bt` is not a prefix of `backtrace`. In the line-mode Listener `:bt` is the spelling.

Developer tools you will use alongside the debugger are listed in the table below. Chapter 3 covers conditions and restarts as a programming tool, not just a debugging one.

| Tool | Command or function |
|---|---|
| Trace | `(trace fn)` and `(untrace fn)`, or `:trace fn` |
| Stepper | `(step form)` or `:step form`; Space steps in, `N` next, `U` up, `X` exit, `Q` quit |
| Breakpoints | `:set breakpoint FUNCTION`, `:show breakpoints`, `:clear breakpoint FUNCTION` |
| Advice | `(advise fn :before name nil ...)`, `(unadvise fn)` |
| Profiler | `:profile expr`, or `with-profiling` and `profile-report` |
| Where is it defined | `:edit name`, `(definition-locations 'name)` |
| Cross reference | `:who-calls`, `:who-references`, `:who-sets`, `:callees` |
| Class browser | `:browse-class name`, `:browse-packages`, `:apropos-window text` |
| Recording | `(dribble "session.txt")` records a session to a file, `(dribble)` stops |

Tracing is available headlessly too, and its output shows the recursion clearly:

```lisp
(defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1)))))
(trace fact)
(fact 3)
(untrace fact)
```

```text
0: (FACT 3)
  1: (FACT 2)
    2: (FACT 1)
    2: FACT returned 1
  1: FACT returned 2
0: FACT returned 6
```

## The init file

As on Genera, you can keep a Lisp program that runs every time NeoGenera starts, in the line Listener and in the window system alike. It is `~/.neogenera/init.lisp`, or `$NEOGENERA_HOME/init.lisp` if that variable is set. It is loaded in `CL-USER`, once, *after* the saved settings, so it can override them. Use it for your own functions, packages, systems to load, and settings:

```lisp
(defun hello () (format t "Hello from my init file~%"))
(set-setting :theme :green)
```

With that file in place, the Listener starts in the green theme and `(hello)` is already defined. The `:init-file` command shows where the file is and what happened when it loaded:

```text
CL-USER> :init-file
Init file: /tmp/ngwork/ch123/nh/init.lisp
  loaded at startup (loaded in CL-USER at startup, after the settings; NG_NO_INIT=1 skips it)
CL-USER> (hello)
Hello from my init file
=> NIL
```

An error in the init file is reported and startup carries on; it never locks you out. `:init-file edit` opens the file in the editor and `:init-file load` runs it again after you change it. To skip it for one run, set the environment variable `NG_NO_INIT=1` or pass `--eval "(setq *init-file-enabled* nil)"`. It is a good idea to test a new init file that way if you ever suspect it of causing a problem.

A good init file stays small. Typical contents are a few utility functions, `(setf (logical-pathname-translations ...))` for your project directories, `(load-system 'my-app)` for the system you are developing, and settings. Keep experiments in separate files that you load by hand.

## Settings

The Settings window (`:settings` or F9 S) shows each setting with the choices as radio buttons. Click a value to use it immediately; a `*` marks a change that has not been saved. The keys are `s` to save, `r` to revert to the saved settings, `d` for defaults and `q` to close.

```text
NeoGenera Settings
Click a value to use it now.  * marks a change that is not saved yet.
Keys: s save, r revert, d defaults, q close

[Save settings]  [Revert to saved]  [Restore defaults]

Theme
  Colour theme of the window system (F8 cycles).
  (x) classic  ( ) green  ( ) amber  ( ) mono

Tile Mode
  How windows are tiled (F7 and :tile change it too).
  (x) horizontal  ( ) vertical  ( ) main  ( ) grid
...
```

The same settings are available at the Listener. `:set` with no argument lists them all, with their current values and a description; `:set theme green` changes one, and `:save-settings` writes them to `settings.lisp` in the same directory as the init file (`~/.neogenera/`, or `$NEOGENERA_HOME`). The settings in 1.1.0 are:

| Setting | Values | Meaning |
|---|---|---|
| `theme` | classic, green, amber, mono | colour theme (F8 cycles) |
| `tile-mode` | horizontal, vertical, main, grid | how F7 tiles windows |
| `wholine` | on, off | heap and GC gauges in the who-line |
| `kitty-keys` | on, off | ask the terminal for the kitty keyboard protocol, so Shift-, Ctrl- and Meta-Return are distinct keys |
| `graphics` | auto, on, off | draw images and graphs with terminal graphics |
| `cursor` | blink, solid | text cursor style (also `:cursor`) |
| `save-history` | on, off | keep Listener history between sessions |
| `history` | list | the commands you have typed, newest first |
| `bookmarks` | list | documentation pages you bookmarked |

From Lisp, `(set-setting :theme :green)` changes a setting, which is what the init file example used. The settings file is itself readable Lisp, so you can look at it and edit it by hand.

## Saving your world

Because everything lives in an image, you can save the whole running system: every function, variable, loaded system and definition.

```lisp
(save-world "mywork.img")
```

or `:save world mywork.img`. Start it again later with `bin/neogenera -i mywork.img`, adding `--ui` for the window system. The Listener announces that it is a saved world. A world cannot be saved while background processes are running (threads cannot be written to a file), and open files are not saved either. Most people save their *source files* and rebuild a world from them (using `load-system`, which chapter 3 and the program-development tutorial describe), but a saved world is a handy way to freeze an environment with a large dataset or an expensive loaded library.

## The documentation system

NeoGenera documents itself, and this is the habit that will make the largest difference to how quickly you learn it. The manuals you would otherwise have to find on a website are *in the image*. They are searchable, linked to the functions they describe, and they contain examples you can run with a click.

### Three sources, one format

The viewer draws documents from three places, all converted to the same document format:

1. **Manuals**, written in Markdown (the files in `docs/manual/`), imported when the system is built.
2. **Docstrings** in code, recorded when you `defun`, `defmacro`, `defvar` or `defparameter` something.
3. **Generated pages for every symbol**: signature, docstring, current value, class structure and the file where it is defined.

### Reading

| Command | What it shows |
|---|---|
| `:doc` | the table of contents of all documents |
| `:doc user-guide` | a manual, by topic name |
| `:doc mapcar` | a symbol: signature, docstring, value, class structure and where it is defined |
| `:search-doc words` | ranked results across manuals and docstrings |
| `:bookmark`, `:bookmarks` | save and list pages |
| `:tutorial` | interactive lessons |

`:doc` with no argument opens a window titled *Documentation* whose contents list groups the documents: the Guide (the User's Guide and the Program Development Tutorial), the Reference (the language reference), the Manual (the window system, the editor, developer tools, processes, the documentation system, flavors, genera idioms and the rest), and a section for each toolkit and library.

`:search-doc hash table` finds, in this build, thirty results ranked by score, each with its kind, such as `[symbol, score 14]`, a signature and a snippet. The first few are `WITH-HASH-TABLE-ITERATOR`, `HASH-TABLE-COUNT`, `HASH-TABLE-KEYS`, `MAKE-HASH-TABLE` and the `HASH-TABLE` class. A document that matches, such as the notebook manual, is in the list too. Click any result to read it.

In a documentation window:

* click a link to follow it; **Backspace** goes back;
* `b` bookmarks the page; `t` shows the contents;
* every page ends with **Candidates**: the topics most related to it;
* click a Lisp example to run it in the Listener;
* the right-button menu on a code block has *Copy*, which puts the code (as written, without the viewer's indentation) on the editor's kill ring, so `C-y` pastes it into any buffer, and on the system clipboard in terminals that allow it;
* a name in code font that is a known function is itself a link.

The same machinery is available without the window system. `(doc 'mapcar)` prints the page for a symbol as text, which is useful in scripts and in the line-mode Listener:

```lisp
(doc 'mapcar)
```

```text
MAPCAR

Function (mapcar fn list &rest more)

Apply a function to successive elements of one or more lists and collect the
results into a new list.

Defined in lisp/core/00-base.lisp (function).
```

`(doc :user-guide)` does the same for a manual, and `(search-documentation "hash table")` returns the ranked results as a list; each result looks like `(15 WITH-HASH-TABLE-ITERATOR :SYMBOL "WITH-HASH-TABLE-ITERATOR")`.

### Docstrings are documentation

A string after the lambda list of `defun` or `defmacro`, and after the value of `defvar` and `defparameter`, is recorded, and shows up in `:doc`, in `describe` and in the editor (`C-c C-d`). Docstrings may use inline Markdown: `code`, *emphasis* and **strong**.

```lisp
(defun sq (x)
  "Return X multiplied by itself."
  (* x x))

(documentation 'sq 'function)
(arglist-string 'sq)
(setf (documentation 'sq 'function) "Square X. Works for any number.")
(documentation 'sq 'function)
```

The first call returns `"Return X multiplied by itself."` and the last returns the new string. `(describe 'sq)` shows the type, the function, the documentation and the property list. `(arglist-string 'sq)` returns `"(sq x)"`. For the system's own functions, `(definition-locations 'mapcar)` returns the recorded place: `((:FUNCTION "lisp/core/00-base.lisp" 5713))`, the file and a byte offset. (For a function you typed at the Listener it returns `NIL`; the Listener keeps the source text of what you define for the stepper instead.)

> **Gotcha** Almost all the library, including the statistics and math functions, lives in the `COMMON-LISP` package, which `COMMON-LISP-USER` uses. That package holds 19,260 symbols in this build. The consequence is that a name you would think of as "yours" may already be a library function. `(symbol-package 'mean)` is `COMMON-LISP`, and so is `square`, `sum`, `variance`, `median`, `iota` and `hash-table-keys`. If you `defun square` in `CL-USER` you *redefine the library's `square`* for the whole image. Check a name with `(fboundp 'name)` before you define it, or work in your own package, which chapters 2 and 3 show. The examples in this book avoid those names (`sq` above rather than `square`) for this reason. A symbol that is neither in your package nor an existing one is simply interned fresh in `COMMON-LISP-USER`, which is what you want.

### The Document Examiner commands

Beyond `:doc` and `:search-doc`, the viewer has the lookup tools of the Genera Document Examiner. Commands can be abbreviated by word, so `:show cand prefix edit` works.

| Command | What it does |
|---|---|
| `:show-candidates [strategy] words` | topics that match; strategy is `smart` (ranked full text, the default), `substring` or `prefix` (of a name or title), `keyword` or `exact` |
| `:show-overview topic` | where a topic fits: category, keywords, siblings, sections, what it refers to and what refers to it |
| `:show-table-of-contents [topic]` | the sections of a document, or the documents in a category |
| `:reselect-candidates` | the searches shown so far, newest first |
| `:select-viewer name` | switch to a named viewer, creating it if needed; `:show-viewers`, `:remove-viewer name` |
| `:save-private-document name` | save your bookmarks as a private document |
| `:read-private-document name` | show a private document's topics in one page |
| `:load-private-document name` | make its topics the bookmarks |
| `:show-private-documents` | list them |

A private document is how you build your own reading list: bookmark the pages you care about (`b`), save the bookmarks under a name, and later read them as a single page.

### Tutorials

`:lessons` lists the built-in interactive lessons; `:tutorial` starts one:

```text
CL-USER> :lessons
  1. first-steps (:tutorial 1) -- First steps: evaluating expressions
  2. lists (:tutorial 2) -- Lists and symbols
  3. functions (:tutorial 3) -- Defining functions
  4. objects (:tutorial 4) -- Objects with CLOS
  5. errors (:tutorial 5) -- Errors and conditions
  6. environment (:tutorial 6) -- Exploring the environment
CL-USER> :tutorial first-steps
Lesson: First steps: evaluating expressions
Type each expression at the prompt and press Return. Lisp prints the value after =>.
Step 1 of 3: Add two numbers: type (+ 2 3).
CL-USER> (+ 1 2)
=> 3
Not quite. Try again.
CL-USER> :hint
Type exactly (+ 2 3) and press Return.
```

The Listener checks each form you evaluate against the current step. `:hint` helps, `:skip` moves on and `:end-tutorial` stops. Lessons are defined with `deflesson`, so you can write your own for a team or a course.

The larger *Program Development Tutorial* (`:doc program-development-tutorial`) takes you from the first line of a program (the game of Life) to a window of its own, packaged as a system with logical pathnames and patches, as Genera's own tutorial does. Chapter 3 of this book borrows from its workflow.

### Writing documentation

Your own documents join the same system. In Lisp you can write them as s-expressions:

```lisp
(define-document :my-notes (:title "My Notes" :keywords (notes) :category :guide)
  (:h 1 "My Notes")
  (:p "A tiny document with " (:code "code") " in it.")
  (:example "(+ 1 2)"))

(doc :my-notes)
```

```text
My Notes

A tiny document with code in it.

    (+ 1 2)
```

`:doc my-notes` shows the same document in a viewer, with the `(+ 1 2)` example clickable. Nodes include `(:h level "text")`, `(:p ...)` with inline `(:code ...)`, `(:example "code")` or `(:example "x := 1" "pascal")` for code in another language, `(:ul ...)` and `(:see-also :topic)`.

Larger manuals are Markdown files. `import-markdown` reads one when the system is built, with the supported syntax being headings, paragraphs, fenced code blocks, lists, tables, inline code, emphasis, strong text and links. Link targets are `topic:name` for another document, `fn:symbol` for a symbol's page, or a web address:

```text
See [the editor](topic:editor-manual) and [mapcar](fn:mapcar).
```

`:export-docs directory` (or `export-documentation`) writes `index.html`, one HTML file per document, `reference.html` listing every documented symbol with its lambda list, and `manual.pdf`. And `doc-coverage` measures how well the core library is documented; it returns three values, the number covered, the total, and the undocumented symbols. In this build, `(doc-coverage)` reports `1201 1201 NIL`: every exported core symbol is either documented or mentioned in a manual, and the test suite fails if that ever drops.

## Where the manuals are

These are the manuals that ship with the system; each is available as `:doc name`.

| Topic name | Contents |
|---|---|
| `user-guide` | the short guide to getting started |
| `language-reference` | what is implemented of Common Lisp, and where it differs |
| `window-system` | windows, keys, mouse, presentations, formatting tables, graphs |
| `editor-manual` | the editor and its language modes |
| `tools-manual` | Inspector, cross reference, trace, stepper, profiler, systems, patches, saving the world |
| `processes` | processes, locks, Peek, stack groups |
| `flavors-manual` | the Flavors object system |
| `genera-idioms` | resources, `letf`, locatives, select-methods and other Lisp Machine forms |
| `documentation-system` | the documentation system itself |
| `program-development-tutorial` | the Life and CpG-island tutorial |
| `math-manual`, `data-analysis-manual`, `wolfram-manual` | numerics, statistics, data frames, plotting, symbolic math |
| `bio-manual` | bioinformatics |
| `notebook-manual` | notebooks |
| `pascal-manual`, `oberon-manual`, `forth-manual`, `fortran-manual`, `c-manual`, `prolog-manual`, `zil-manual`, `bytecode-manual` | the language toolkits and the assembler |
| `joshua-manual`, `statice-manual` | the expert-system shell and the object database |

Alongside the built-in manuals, the repository has `docs/COMPATIBILITY.md` (every deliberate deviation from ANSI Common Lisp), `docs/CONFORMANCE.md` (the result of the conformance run) and design notes for each subsystem in `docs/design/`. When this book and the manual disagree, the manual describes the behaviour of the version you are running; I have flagged the few places where I noticed a difference.

## A habit to build

You now have enough to work. Before moving to the language chapters, practice the loop that experienced users of Lisp environments follow, which this chapter has shown in pieces:

1. **Ask the system.** `:doc`, `:search-doc`, `:apropos`, `describe` and `(documentation ...)` answer most "what does this do" questions in seconds.
2. **Write small, evaluate often.** Put the function in an editor buffer, `C-x C-e` it, try it in the Listener, adjust. Do not write a hundred lines before the first test.
3. **Let errors come to you.** The debugger shows the call chain with arguments. Fix the definition, evaluate it again, and `:retry-frame` if you want to continue the computation.
4. **Look at your data.** `:inspect` or a click on a printed object is quicker than writing a printing function.
5. **Keep source as the truth.** A running image is a wonderful place to experiment, but save your definitions into files. The editor makes that natural, and `:edit name` always takes you from a name back to its source.

## Exercises

1. Start the line-mode Listener, define `fact`, and compute `(fact 30)`, `(fact 31)` and `(fact 32)`. Without retyping any of them, use only `*`, `**` and `***` to compute their sum. Start the window Listener and do the same, then use `:history` to see what you typed.
2. In the window Listener, define two functions, `double` and `quadruple` where the second calls the first. Use `:who-calls double`, and then `:trace double`, call `quadruple` and read the trace. Why does `:who-calls` not report a call to `+` if `double` is defined as `(+ x x)`?
3. Write an init file that defines a function `now-string` returning the current date as a string (look it up with `:search-doc time`), sets the theme to `amber`, and prints a one-line greeting. Verify with `:init-file`, then restart with `NG_NO_INIT=1` and confirm that the function is not defined.
4. Use `:doc` and `:search-doc` to find out what `with-lock-held` does and which manual describes it. Bookmark the page, save a private document named `my-reading`, and list it with `:show-private-documents`.
5. Write a docstring for a function of your own, then read it back with `(documentation 'name 'function)`, `(describe 'name)` and `:doc name`. Find out where `:doc` shows the place where it is defined. Then try defining a function called `mean` in `CL-USER` and use `(fboundp 'mean)` before and after to see why the earlier gotcha matters.

## Where to go next

Chapter 2 turns to the language itself: the numeric tower, lists, strings, sequences, hash tables, arrays, structures, `loop`, `format`, packages and the reader, with three complete programs. If you want more of the environment first, read `:doc window-system` for the window system in depth, `:doc editor-manual` for the editor and `:doc tools-manual` for the Inspector, cross-reference, stepper and profiler; `:doc program-development-tutorial` is the guided way to learn the whole workflow by building something.
