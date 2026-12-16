# Developing Programs

*In this chapter you will build a small program from nothing, the way a NeoGenera programmer does: try each function in the Listener as soon as you write it, move the code into files, give it a package and a system definition, compile it to `.nfasl` files, test it, patch it, and finally make it faster. Along the way you will learn the editor workflow, how documentation strings feed the documentation system, what the compiler does with declarations, and, as an advanced topic, how to write bytecode by hand with the assembler.*

## The development cycle

Programming in NeoGenera is not a write-compile-run-quit cycle. The system is a single live image, and you change it while it runs. A typical session looks like this:

1. Type a small expression in the Listener, see what it does.
2. When it works, put it in a file, using the editor.
3. Evaluate the new definition straight from the editor buffer, without leaving the editor.
4. Switch to the Listener, call the function, look at the result.
5. When something goes wrong, the debugger stops *at* the error with the whole state intact. You fix the definition, and carry on.
6. When a group of definitions is stable, you package them as a system, compile them, and write tests.

Almost everything in this chapter can be done in either Listener, the plain line-mode one (`bin/neogenera`) or the window system (`bin/neogenera --ui`). The editor, of course, only exists in the window system. The Listener commands that start with a colon (`:edit`, `:who-calls`, `:load system`) are likewise window-system commands; each has a Lisp function that does the same work and works everywhere, and this chapter gives both when it matters.

> **Note.** The examples in this chapter were run in a headless NeoGenera (version 1.1.0, aarch64, native code on) by loading a script that echoes each form and its value. The `;; => value` lines are the real printed values. Where a transcript uses the Listener's colon commands or editor keys, which need a terminal, the behaviour is taken from the manuals and says so.

### What gets compiled

NeoGenera has no separate interpreter for your code. A form you type in the Listener, a definition you evaluate in the editor, and each form of a file you `load` is compiled to bytecode for the virtual machine, and then run. When a function is called often enough, the virtual machine in turn compiles it to native machine code (the JIT, covered in the performance chapter). So the useful questions are not "compiled or interpreted?" but *when* and *what*:

| What you compile | How |
|---|---|
| one definition | `Control-c Control-c` in the editor with the cursor in it |
| every definition you changed | `M-x compile-changed-definitions` |
| a file to a `.nfasl` file | `(compile-file "counting.lisp")` |
| the files of a system | `(compile-system 'tally)` or `(load-system 'tally :compile t)` |

> **Gotcha.** There is one exception, and it matters when you time things. Code given to the *kernel's* command line, as in `build/neogenera --no-toplevel --load script.lisp` or `--eval`, is read and run by the bootstrap evaluator, a small interpreter written in C that the kernel uses to load its own Lisp. Functions *defined at the top level of such a script* are evaluator closures and run well over a hundred times slower than compiled code. The cure is to make the script a one-liner, `(load "real-script.lisp")`; the Lisp function `load` compiles every form. The same function in the Listener, the editor and a system definition all compile. I found this the hard way: a loop that took 1.7 seconds as a top-level `defun` of a `--load` script took 0.009 seconds when the file was loaded with `(load ...)`. If you write benchmark scripts for batch runs, remember it.

## The running example: tallying k-mers

The program in this chapter counts k-mers, the overlapping substrings of length *k* of a DNA sequence. The task is small enough to hold in your head, and it touches everything we need: strings, hash tables, sorting, printing, and (later) a hot loop that is worth optimising.

NeoGenera's bioinformatics toolkit already has k-mer functions of its own. This is not an attempt to replace them; the point is the *workflow*, and a problem you know the answer to makes a good teaching vehicle. To keep from tangling with the system's own names, we will give everything a package of its own, called `tally`.

### Step 1: write it bottom-up in the Listener

Start with the smallest piece that you can check by hand. Make the Listener evaluate each definition as you type it.

```lisp
(defun valid-dna-p (string)
  "True if every character of STRING is A, C, G or T (upper case)."
  (every (lambda (c) (find c "ACGT")) string))
```

Try it at once:

```lisp
(valid-dna-p "ACGT")     ; => T
(valid-dna-p "ACGU")     ; => NIL
```

Now the counter. A sliding window of length *k* moves from position 0 to the last position where *k* characters remain. Each window is cut out with `subseq` and counted in a hash table. The table's test is `equal`, because the keys are strings.

```lisp
(defvar *default-k* 3
  "The k-mer length used when a function is not told one.")

(defun tally-kmers (sequence &key (k *default-k*))
  "Count the overlapping K-mers of the DNA string SEQUENCE.
Returns an EQUAL hash table from k-mer string to count."
  (let ((table (make-hash-table :test 'equal)))
    (do ((i 0 (+ i 1)))
        ((> (+ i k) (length sequence)) table)
      (incf (gethash (subseq sequence i (+ i k)) table 0)))))
```

A hash table prints without its contents, so a second function that turns it into a sorted list is useful for looking at results. We want the *n* commonest, and, so that the output is the same every time, ties broken alphabetically:

```lisp
(defun commonest-kmers (table &optional (n 5))
  "The N most frequent entries of TABLE as a list of (kmer . count), commonest first.
Ties are broken alphabetically."
  (let ((entries '()))
    (maphash (lambda (key value) (push (cons key value) entries)) table)
    (setq entries (sort entries (lambda (a b)
                                  (or (> (cdr a) (cdr b))
                                      (and (= (cdr a) (cdr b))
                                           (string< (car a) (car b)))))))
    (subseq entries 0 (min n (length entries)))))
```

```lisp
(tally-kmers "ACGTACGT" :k 2)
;; => #<HASH-TABLE :TEST EQUAL :COUNT 4>
(commonest-kmers (tally-kmers "ACGTACGT" :k 2) 3)
;; => (("AC" . 2) ("CG" . 2) ("GT" . 2))
```

Count by hand: the 2-mers of `ACGTACGT` are AC, CG, GT, TA, AC, CG, GT. `AC`, `CG` and `GT` occur twice each and `TA` once, so there are four distinct 2-mers and the three commonest are the ones printed. The function agrees with the arithmetic.

Finally a printer, which is the function a user would call:

```lisp
(defun print-tally (sequence &key (k *default-k*) (n 5) (stream *standard-output*))
  "Print the N commonest K-mers of SEQUENCE to STREAM."
  (format stream "~&~D-mers of a ~D-base sequence:~%" k (length sequence))
  (dolist (entry (commonest-kmers (tally-kmers sequence :k k) n))
    (format stream "  ~A  ~D~%" (car entry) (cdr entry)))
  (values))
```

```lisp
(print-tally "ACGTACGTACGGGCCCA")
```

```text
3-mers of a 17-base sequence:
  ACG  3
  CGT  2
  GTA  2
  TAC  2
  CCA  1
```

This is the bottom-up way of working that Lisp encourages: every function is tested the moment it exists, so when something is wrong you know it is in the last ten lines. The Listener keeps the results of the last three evaluations in `*`, `**` and `***` and the forms in `+`, `++`, `+++`, which makes it convenient to refine a call. `(/ * 7.5)` uses the value just printed; `:history` lists what you have entered, Up and Down recall it.

> **Tip.** If you mistype in the middle of a long form, Control-g abandons the input line. The input line understands the Emacs-style keys (Control-a and Control-e for the ends of the line, Control-k to kill the rest, Control-y to yank), so there is no need to retype a whole form to change one word of it.

## Moving the code into files: the editor workflow

Definitions typed into the Listener live only as long as the image does. To keep them, put them in a file. Open the editor on a new file with the Listener command `:edit tally/counting.lisp` (or press F9 then `E`, then `Control-x Control-f`). A file that does not exist yet opens as an empty buffer that is created when you save it. A `.lisp` suffix puts the buffer in Lisp mode, and the mode line says so.

The editor is an Emacs-style editor running in a window of the window system. The rest of this section describes the workflow rather than each key; the key tables are collected at the end. Everything in this section is from the editor manual (`:doc editor-manual`), since it needs a terminal.

### Evaluating from the buffer

You do not have to save and load to try an edit. With the cursor inside a definition, press `C-c C-c` (or `C-M-x`): the definition is compiled and installed immediately, and every function that calls it *by name* uses the new version from the next call on. `C-x C-e` evaluates the expression before the cursor and shows its value in the echo area; use it for a quick `(tally-kmers "ACGT" :k 2)` written in a comment. `C-c RET` shows the one-step macro expansion of the form after the cursor, and `C-c M-RET` expands until the head is no longer a macro.

A form evaluated in the editor is evaluated in the package its file selects. NeoGenera has no `-*- Package: ... -*-` attribute line (a line like `;;; -*- Mode: Lisp -*-` is merely a comment to the reader); the package of a file is whatever its own `in-package` forms say. A file that belongs in the `tally` package starts with `(in-package :tally)`.

### Knowing what you are calling

Programming is mostly reading. Four commands do most of the work:

* **`M-.`** jumps to the definition of the symbol at the cursor, whatever file it is in, and `M-,` goes back. It works for your own code and for NeoGenera's, because the location of every definition in the system is recorded; try it on `format` or `make-hash-table` to see how they are written. From the Listener, `:edit name` does the same.
* **`C-c C-a`** shows the lambda list of the function being called. While the cursor is inside a call, the echo area shows the lambda list with the parameter for the argument at the cursor highlighted (for `&key` arguments, the one named by the keyword before it). A forgotten argument order is fixed without leaving the buffer.
* **`C-c C-d`** shows the first line of the documentation of the symbol near the cursor; `C-u C-c C-d` shows all of it.
* **`M-TAB`** completes the symbol before the cursor (also `package:symbol` and `:keyword`), and `M-/` completes a word from the words in the open buffers.

Outside the editor the same information is available as ordinary functions, so these work in a script too:

```lisp
(arglist-string 'tally-kmers)
;; => "(tally-kmers sequence &key (k *default-k*))"
(documentation 'tally-kmers 'function)
;; => "Count the overlapping K-mers of the DNA string SEQUENCE.
;; Returns an EQUAL hash table from k-mer string to count."
(documentation '*default-k* 'variable)
;; => "The k-mer length used when a function is not told one."
(definition-locations 'commonest-kmers)
;; => ((:FUNCTION "/tmp/ngwork/ch04/tally/counting.lisp" 514))
```

`definition-locations` returns the file and the character offset; that is what `M-.` uses. The paths shown are from the machine where the example ran.

### Changed definitions and callers

The editor remembers the text of every definition when the file was read, when it was last saved and when it was last compiled. That lets it answer *what have I changed that the running program doesn't know about yet?*

| Command | Action |
|---|---|
| `M-x list-changed-definitions` | list the definitions that changed since they were last compiled, in every Lisp buffer |
| `M-x edit-changed-definitions` | visit them one by one |
| `M-x compile-changed-definitions` | compile just those |

Each has an `-of-buffer` form that looks only at the current buffer. Give `C-u` for changes since the file was last *saved* and `C-u C-u` for changes since it was *read*. And `C-x v =` shows the diff of the current file against git.

Suppose you decide that `tally-kmers` should be called `count-kmers`. First find who uses it: `M-x list-callers` puts the callers in a buffer; `M-x edit-callers` visits each, with the cursor on the use. `` C-x ` `` (or `M-g n`) goes to the next place, `M-g p` to the previous. From Lisp, the same answers come from the cross-reference functions:

```lisp
(who-calls 'tally-kmers)
;; => (PRINT-TALLY)
(who-references '*default-k*)
;; => (PRINT-TALLY TALLY-KMERS)
(callees 'print-tally)
;; => (CL::%CHECK-KEYS CL::%GETF-KEY COMMONEST-KMERS FORMAT LENGTH TALLY-KMERS VALUES)
```

> **Note.** The cross reference is built from the bytecode of every compiled function and method. So a call that the compiler open-codes (`car`, `+`, comparisons) is not reported, and a function that has not been loaded is not searched. The table is also built only once: after you define new functions, call `(xref-build)` before trusting `who-calls` from the Listener (the editor's `list-callers` rebuilds it for you). `callees` shows the compiler's own helpers (the `CL::%CHECK-KEYS` entries are how the compiled `&key` list is processed) as well as your calls. The debugging chapter returns to these tools.

### Working with several views and buffers

When you edit code while looking at something else, a list of callers or a test file, split the window:

| Keys | Action |
|---|---|
| `C-x 2` `C-x 3` | split the view: one above the other, or side by side |
| `C-x o` | go to the next view (a click also selects a view) |
| `C-x 1` `C-x 0` | close the other views; close this one |
| `C-M-v` | scroll the other view |
| `C-x 4 b` `C-x 4 f` | switch buffer, or find a file, in the other view |

`C-x C-b` (or `M-x edit-buffers`) shows the buffers as a list you act on: `RET` selects one, `s` flags it to save, `k` flags it to kill, `u` unflags, `x` does what the flags say, `g` refreshes and `q` leaves. `C-x d` opens Dired, the directory editor, which is handy for deleting the `.nfasl` files you no longer want.

### Editing Lisp: the keys you will use daily

| Keys | Action |
|---|---|
| `TAB`, `RET` | indent the line; Return indents the new line |
| `C-M-f` `C-M-b` | forward and backward over an expression |
| `C-M-u` `C-M-d` | up out of and down into a list |
| `C-M-k` | kill the expression after point |
| `C-M-a` `C-M-e` | start and end of the definition |
| `C-M-q` | re-indent the definition |
| `C-s` `C-r` | incremental search; `C-M-s` for a regular expression |
| `M-%` | query-replace: `y` replaces, `n` skips, `!` replaces the rest, `q` stops |
| `C-x (` ... `C-x )`, `C-x e` | record and play a keyboard macro; `C-u 0 C-x e` repeats until a command fails |

The editor highlights the parenthesis that matches the one at the cursor. Together with `C-M-q` this is the usual test for an unbalanced definition: if the code is not indented the way you expect after re-indenting, the parentheses are wrong. Undo is a tree (`C-/` undoes, `M-_` redoes, `M-x undo-tree-visualize` shows the branches), so you do not lose a variant by undoing and editing.

Comments follow the usual convention: three semicolons for a comment at the left margin, two for one that is indented with the code, one for a comment at the end of a line. To take a form out of play, put `#+(or)` in front of it; the reader skips the whole form, and the editor still treats it as code when it indents and matches parentheses, which is not true of `#| ... |#`.

```lisp
(list 1 #+(or) (this is not evaluated) 2)    ; => (1 2)
```

### Compiler warnings from the buffer

When you evaluate Lisp from a buffer (`C-M-x`, `C-x C-e`, evaluating a region or the buffer), the editor keeps the *warnings* about what you evaluated:

* a call of a function that is not defined, and a reference to a variable that is neither bound nor special;
* a call with the wrong number of arguments (the message says what the function takes);
* a variable that is bound and never used: a `let` variable or a parameter whose name appears nowhere in the code it scopes over and is not declared `ignore` or `ignorable`.

`C-c C-w` (`M-x edit-compiler-warnings`) visits each warning in turn, with the cursor on the form that caused it, and `` C-x ` `` or `C-.` goes to the next. A call of a function that a later definition supplies is not an error, so warnings are checked again whenever you list them. The debugging chapter works through this with a deliberately broken program.

> **Note.** The built-in *Program Development Tutorial* still says NeoGenera has no compiler-warnings database. That text predates the arity and unused-variable warnings; the editor manual describes the current behaviour, which is what this chapter follows.

## Documentation strings and the documentation system

The first thing after the lambda list of a `defun` can be a string. That string is the function's documentation, and it is used in more places than you may expect. We have already seen `documentation` return it, `C-c C-d` show it, and `describe` print it. It is also searchable: the documentation system indexes the strings of loaded definitions together with the manuals, so `:search-doc` finds a function from a phrase in its docstring, and `:doc tally-kmers` shows the function's page. Compare:

```lisp
(describe '*default-k*)
```

```text
*DEFAULT-K*
  is of type symbol
  value: 3
  variable documentation: The k-mer length used when a function is not told one.
  plist: (CL::%SOURCE ((:VARIABLE "/tmp/ngwork/ch04/tally/package.lisp" 231)) CL::%DOC-VARIABLE "The k-mer length used when a function is not told one.")
  package: #<PACKAGE TALLY>
```

The `plist` shows how the system remembers *where* a definition came from (`%SOURCE`), which is what makes `M-.` possible.

Write docstrings as complete sentences, with the arguments in capitals so they stand out (`SEQUENCE`, `K`), and state what the function returns. For a variable, say what it means and, if it is a parameter you expect people to rebind, what values are sensible. A docstring may use the inline Markdown of the documentation system (`code`, *emphasis*, **strong**), and you can change one later with `(setf (documentation 'name 'function) "...")`. A string after the value of a `defvar` or `defparameter` is recorded the same way. `doc-coverage` reports how many exported symbols of the core library lack documentation, which is a useful habit to copy for your own system.

`apropos` lists symbols whose names contain a string, marked as functions or variables:

```lisp
(apropos "TALLY")
```

```text
PRINT-TALLY [function] [variable]
:TALLY [variable]
COMMON-LISP-USER::TALLY
TALLY-KMERS [function] [variable]
```

(Do not trust the `[variable]` mark: in this release it is printed next to every function, a quirk of how `apropos` formats its flags. `PRINT-TALLY` and `TALLY-KMERS` have no global value. `:TALLY` is the keyword, and `COMMON-LISP-USER::TALLY` is the symbol created when the Listener read the name `tally` in the `defsystem` form.) In the window system, `:apropos-window text` shows the same list in a browser with clickable names.

> **Tip.** Type the docstring *first*. Writing one sentence about what a function should do before writing its body is a cheap design review: if you cannot say it simply, the function is probably doing two jobs.

## Packages, files and systems

When a program outgrows one file, three things become necessary: a package to keep its names from colliding with everything else, a rule for what order the files load in, and a way to say "load my program".

### A package for the program

Put the package definition in a file of its own, the first in load order. Every other file begins with `(in-package :tally)`.

```lisp
;;; package.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defpackage :tally
    (:use :common-lisp)
    (:export #:tally-kmers #:commonest-kmers #:print-tally #:*default-k*)))
(in-package :tally)

(defvar *default-k* 3
  "The k-mer length used when a function is not told one.")
```

`counting.lisp` holds `valid-dna-p`, `tally-kmers` and `commonest-kmers`, and `report.lisp` holds `print-tally`, each starting with `(in-package :tally)`.

The `eval-when` is not decoration. Here is what happens without it, when the file is *compiled*:

```lisp
;; gotcha/p.lisp
(defpackage :gtc (:use :common-lisp))
(in-package :gtc)
(defun hello () "hi")
```

```lisp
(handler-case (compile-file "gotcha/p.lisp")
  (error (e) (format t "ERROR: ~A~%" e)))
```

```text
ERROR: There is no package named :GTC
```

`compile-file` evaluates `in-package`, `defmacro`, `defstruct`, `deftype`, `defconstant`, `declaim` and a few other forms at compile time, so that later forms in the same file see them, but not `defpackage`. Loading the source works, because each form is evaluated before the next is read; compiling the file does not. Wrapping the `defpackage` in `(eval-when (:compile-toplevel :load-toplevel :execute) ...)` makes it happen at compile time as well, and the file then compiles, loads and defines the package:

```text
#P"gotcha/p2.nfasl"
#<PACKAGE GTC2>
"hi"
```

> **Gotcha.** Any file that defines a package and then switches to it with `in-package` needs the `eval-when` if you will compile it, even when the file is nothing but the package definition. The same applies to any other definition that the rest of the *same file* depends on at read time, such as a reader macro or a read-time `#.` constant.

### Describing the program as a system

A system definition names the files of a program, in order:

```lisp
;;; tally.system
(defsystem tally (:version "0.1" :description "k-mer tallies for DNA sequences")
  "package" "counting" "report")
```

The files are looked for beside the file that defines the system (or in the directory given by `:pathname`), with `.lisp` added, and they load in the order listed. `:depends-on (other-system)` loads another system first. Load the system definition, then the system:

```lisp
(load "tally/tally.system")
(load-system 'tally)
```

```text
; Loading /tmp/ngwork/ch04/tally/package.lisp
; Loading /tmp/ngwork/ch04/tally/counting.lisp
; Loading /tmp/ngwork/ch04/tally/report.lisp
; TALLY 0.1 is loaded
```

`describe-system` shows what is loaded:

```lisp
(describe-system 'tally)
```

```text
TALLY 0.1 -- k-mer tallies for DNA sequences
  directory: /tmp/ngwork/ch04/tc/
  package.lisp                loaded
  counting.lisp               loaded
  report.lisp                 loaded
```

`load-system` is incremental. The second time it loads only the files whose modification time has changed since they were loaded, so editing one file and giving the command again reloads just that file. `:reload t` loads everything; `:verbose nil` silences the progress lines. (A system file whose path is not known to `load-system` can be found by `find-system`, which looks for `name.system` in the directories of `*system-search-path*`: the current directory and `~/.neogenera/systems/`. Put your system files in the latter and `(load-system 'tally)` works from anywhere.)

In the window system the commands are `:load system tally`, `:compile system tally`, `:describe system tally` and `:show systems`.

### Logical pathnames

If you move a program, every `(load "/home/me/work/tally/counting.lisp")` in a script breaks. A *logical pathname* names a file by a logical host and directory, and a translation table you set once maps that to a real place. The translation lives in one place, usually your init file:

```lisp
(setf (logical-pathname-translations "TALLY")
      '(("SRC;*.*" "/tmp/ngwork/ch04/tally/*.*")))

(probe-file "TALLY:SRC;COUNTING.LISP")
;; => #P"/tmp/ngwork/ch04/tally/counting.lisp"
(load "TALLY:SRC;TALLY.SYSTEM")      ; => T
(load-system 'tally :verbose nil)    ; => "TALLY"
```

A system file loaded through a logical pathname finds its component files through the translation, so the program can live anywhere and be moved by changing one line.

## Compiling to `.nfasl` files

Loading source is convenient, but it reads, macro-expands and compiles every form every time. `compile-file` does that once and writes the result, a binary `.nfasl` file, beside the source. Loading it afterwards is faster and skips the reader and the compiler.

```lisp
(compile-file "counting.lisp")
;; => #P"counting.nfasl"
(load "counting.nfasl")
```

With a system, ask for compilation in the load: `(load-system 'tally :compile t)` (or `(compile-system 'tally)`). It compiles the files that have changed since their `.nfasl` was written and loads the compiled files:

```text
; Compiling /tmp/ngwork/ch04/tc/package.lisp
; Loading /tmp/ngwork/ch04/tc/package.nfasl
; Compiling /tmp/ngwork/ch04/tc/counting.lisp
; Loading /tmp/ngwork/ch04/tc/counting.nfasl
; Compiling /tmp/ngwork/ch04/tc/report.lisp
; Loading /tmp/ngwork/ch04/tc/report.nfasl
; TALLY 0.1 is loaded
```

Run the same command again and nothing is compiled or loaded; only the final line is printed. Edit `report.lisp`, and only `report.lisp` is recompiled.

`compile-file` returns the output pathname and two flags (the second and third are `NIL` when there were no warnings or failures). `:output-file` puts the result elsewhere, and `:format :text` writes the older, diffable text format, which starts with the line `;;; NeoGenera fasl 1`. The default is a binary file. Its first eight bytes are `7F N F A S L CR LF`, so a file damaged by a text-mode transfer is recognised, followed by a format version and a CRC-32 at the end; `load` checks the magic, the version and the checksum before it decodes anything, and checks every instruction stream it decodes. A fasl is still code, though: loading one is as trusted as loading source.

To see what the compiler made of a file, `dump-fasl` prints a disassembly of each top-level entry:

```lisp
(dump-fasl "counting.nfasl")
```

```text
;;; entry 0
; code NIL  nreq=0 nopt=0 rest=NIL
   0  gfun 0    ; CL::%PACKAGE-OR-ERROR
   2  const 1    ; :TALLY
   4  call 1
   6  dup
   7  gset 2    ; *PACKAGE*
   9  ret

;;; entry 1
; code NIL  nreq=0 nopt=0 rest=NIL
   0  gfun 0    ; CL::%DEFUN
   2  const 1    ; VALID-DNA-P
   ...
```

(Output trimmed.) Entry 0 is the `in-package`; entry 1 installs `valid-dna-p`; the next entries record its docstring and the source location that `M-.` uses. A binary fasl keeps one code object per top-level form and decodes them one at a time, in order, as the file loads, so an early form (an `in-package`, say) has had its effect before a later form's symbols are looked up.

> **Note.** `compile-file`, `load` and `load-fasl` rebind the compiler's policy, so an `(declaim (optimize ...))` in one file does not leak into the next.

### Source locations and the `.nfasl`

Because the fasl carries `%note-definition` entries, `M-.` finds your definitions whether you loaded the source or the compiled file; what it opens is the source file the definition was compiled *from*. Keep the sources beside the `.nfasl` files, or `M-.` has nowhere to go.

## Testing

NeoGenera has a small test framework in the base system. It is the one NeoGenera's own test suite uses, and it is enough for most programs.

| Form | Meaning |
|---|---|
| `(deftest name body...)` | define (or redefine) a test; the body is ordinary Lisp |
| `(is form)` | a check that passes when `form` is true |
| `(is-equal expected form)` | a check that passes when `(equal expected form)`; on failure it reports both values |
| `(signals-error form)` | a check that passes when `form` signals an error |
| `(run-tests)` | run every registered test and print the failures and a summary; returns true if all passed |
| `(run-tests '(name ...))` | run only the named tests |

A test file for `tally` goes beside the sources. Because it is a second small program, it makes a second system that depends on the first:

```lisp
;;; tests.lisp
(in-package :tally)

(deftest tally-simple
  (let ((table (tally-kmers "ACGTACGT" :k 2)))
    (is-equal 2 (gethash "AC" table))
    (is-equal 2 (gethash "CG" table))
    (is-equal nil (gethash "AA" table))))

(deftest tally-short-sequence
  (is-equal 0 (hash-table-count (tally-kmers "AC" :k 3))))

(deftest commonest-order
  (is-equal '(("AC" . 3) ("CG" . 2) ("GT" . 2))
            (commonest-kmers (tally-kmers "ACGTACGT" :k 2) 3)))

(deftest dna-validity
  (is (valid-dna-p "ACGT"))
  (is (not (valid-dna-p "ACGU")))
  (signals-error (tally-kmers 42)))
```

```lisp
;;; tally-tests.system
(defsystem tally-tests (:version "0.1" :description "Tests for TALLY" :depends-on (tally))
  "tests")
```

Load and run it:

```lisp
(load "tally-tests.system")
(load-system 'tally-tests :verbose nil)
(run-tests)
```

```text
FAIL COMMONEST-ORDER: (TALLY:COMMONEST-KMERS (TALLY:TALLY-KMERS "ACGTACGT" :K 2) 3) (:EXPECTED (("AC" . 3) ("CG" . 2) ("GT" . 2)) :GOT (("AC" . 2) ("CG" . 2) ("GT" . 2)))
4 tests, 8 checks, 1 failures
```

One failure, and it is instructive. The report names the test, prints the form that failed, and shows `:EXPECTED` and `:GOT`. Read it: the test expects `AC` to occur three times in `ACGTACGT`. But we counted by hand earlier, and `AC` occurs twice. The *test* is wrong; the program is right. I wrote `3` from a careless count when I typed the test, which is a good reminder that a test is only as correct as the person who wrote it, and that a failing test is a prompt to *think*, not a verdict. Fix the expectation (`("AC" . 2)`) and run again.

Some habits that pay off:

* **Test the boundaries, not just the middle.** `tally-short-sequence` tests a sequence shorter than *k*; the loop's end test `(> (+ i k) (length sequence))` is exactly where an off-by-one would live. Also try the empty string and `k` equal to the length.
* **Check an invariant when you cannot check a value.** For any sequence of length *n* and any *k* up to *n*, the counts in the table must add up to *n* − *k* + 1. That is a property, and it is cheap to test with a total function; patch 1, below, adds exactly such a function.
* **Test failure paths.** `signals-error` documents what happens for input the function rejects, here the number 42 where a string is required.
* **Keep tests quick.** `run-tests` runs every registered test in the image; if a test takes seconds you will stop running them.

`run-tests` with no list runs every test that has been defined in the image. In your own image that means yours; in NeoGenera's own test suite it means over a thousand. A test that signals an error is reported as a failure (`test-body` with the condition) rather than entering the debugger, so run the same forms at the Listener when you want to stop at the error and look around.

In the window system, `:run-tests` prints each failure as a presentation: click it and the editor opens at the test. A jump from a frame or a failure goes to the *definition* of the function or test, not to the exact line of the check. See the Developer Tools manual (`:doc tools-manual`).

## Patches and versions

When other people (or other images of yours) have loaded a system, you can fix a bug without making anyone reload it. A **patch** is a numbered file in the system's `patches/` directory. Create the next one:

```lisp
(make-patch 'tally "Add TALLY-TOTAL")
;; => #P"/tmp/ngwork/ch04/tp/patches/tally-1.lisp"
```

The file is created with a header and the wrong package, which you must correct:

```lisp
;;; Patch 1: Add TALLY-TOTAL
;;; Made 2026-12-16 14:49:48 for TALLY 0.1

(in-package :cl-user)
```

Edit it so that it holds the corrected or new definitions, in the right package:

```lisp
;;; Patch 1: Add TALLY-TOTAL
;;; Made 2026-12-16 for TALLY 0.1

(in-package :tally)

(defun tally-total (table)
  "The total number of k-mers counted in TABLE."
  (let ((n 0))
    (maphash (lambda (k v) (declare (ignore k)) (incf n v)) table)
    n))
```

`(load-patches 'tally)` loads every patch that has not been loaded yet and returns how many there were; `load-system` loads new patches too, so any world that loads the system catches up. The patch level becomes part of the version:

```lisp
(load-system 'tally)
```

```text
; Loading /tmp/ngwork/ch04/tp/package.lisp
; Loading /tmp/ngwork/ch04/tp/counting.lisp
; Loading /tmp/ngwork/ch04/tp/report.lisp
; Loading patch TALLY.1: Add TALLY-TOTAL
; TALLY 0.1.1 is loaded
```

```lisp
(system-version-string 'tally)                                   ; => "TALLY 0.1.1"
(tally::tally-total (tally::tally-kmers "ACGTACGT" :k 2))        ; => 7
```

Seven is *n* − *k* + 1 for the eight-base sequence and *k* = 2, which is the invariant we wanted to check. `describe-system` now lists `patch 1: Add TALLY-TOTAL` under the files. From the Listener the commands are `:load patches`, `:make patch` (which opens the new file in the editor) and `:describe system`.

> **Tip.** A patch file is ordinary Lisp loaded in order. Keep each one small and about one thing, and when you cut the next release, fold the patches into the source files and delete them, as you would with any versioned program.

To give the program to someone else, copy the system's directory (the sources, the `.system` file and `patches/`), set a logical-pathname translation (or put the `.system` file on `*system-search-path*`) and load the system there.

## Your init file

The init file is a Lisp program that runs every time NeoGenera starts, in the line Listener and in the window system alike. It is `~/.neogenera/init.lisp`, or `$NEOGENERA_HOME/init.lisp` if that variable is set. It is loaded in `CL-USER`, once, after the saved settings, so it can override them. An error in it is reported and startup carries on. This is where your logical-pathname translations, your own helper functions and any systems you always want loaded belong:

```lisp
;;; ~/.neogenera/init.lisp
(defun hello () (format t "Hello from my init file~%"))
(setf (logical-pathname-translations "TALLY")
      '(("SRC;*.*" "/home/me/work/tally/*.*")))
(load "TALLY:SRC;TALLY.SYSTEM")
(set-setting :theme :green)
```

From a script you can point the loader at any file and run it by hand; this is how the transcript below was made (the real init file is loaded by the Listener at startup and not by a headless `--load`):

```lisp
(setq *init-file-path* "/tmp/ngwork/ch04/home/init.lisp")
;; => "/tmp/ngwork/ch04/home/init.lisp"
(load-init-file t)     ; => :LOADED
*init-file-status*     ; => :LOADED
(hello)                ; prints: Hello from my init file
```

In the window system `:init-file` shows where the file is and what happened when it loaded, `:init-file edit` opens it in the editor and `:init-file load` runs it again. To skip it, set `NG_NO_INIT=1` in the environment, which is what you want when a broken init file is the thing you are debugging.

## Saving the world

Everything you have defined lives in the image. `(save-world "tally.img")` (or `:save world tally.img`) writes the running world, every function, variable and loaded system, to a file; `bin/neogenera -i tally.img` starts it later (add `--ui` for the window system) and the Listener says it is a saved world. It is the quickest way to hand over a program with all its state, or to freeze a working environment before an experiment. Two limits: a world cannot be saved while background processes are running (threads cannot be written to a file), and open files are not saved. I have not run `save-world` for this chapter, since it needs a quiet image; the description here is from the Developer Tools manual.

## Declarations, `optimize` and what the compiler does with them

Up to now `tally` has no declarations at all, and it does not need them: NeoGenera is fast enough for most programs without any. When you have a hot spot, the compiler can use type information to emit cheaper instructions. This section shows what it does, and, just as important, what it *does not* do, because this is an area where intuition from other Lisps misleads.

### What the compiler recognises

The compiler parses declarations and then runs a pass that infers a type for every node and rewrites the tree. It recognises `(declare (type T v...))` and the shorthand `(declare (fixnum v...))` on `let`, `let*`, `do`, `dotimes` and every lambda list; `the`; `(declaim (type T *var*))`; `(declaim (ftype (function (...) result) f))`; `optimize`, `inline` and `notinline` anywhere; and `special`. Other declarations are accepted and ignored. (`ignore` and `dynamic-extent` fall in that class: they are accepted without effect, so you will not get a style warning for an unused variable from the compiler itself; the editor's unused-variable warning is a separate check.)

Only a type that the machine can test exactly (or, for integers, a superset) becomes a *type* the compiler uses: `fixnum`, `integer`, `(integer lo hi)`, `(unsigned-byte n)`, `(signed-byte n)`, `(mod n)`, `bit`, every float type (there is one float format, double), `real`, `number`, `cons`, `list`, `null`, `symbol`, `simple-string`, `simple-vector`, `(simple-array * (*))`, `character` and `or` of these. `string` and `vector` are ignored, because an adjustable string is a different object from a simple one, and so are your own `deftype`s. Array *element* types are never trusted. The compiler also infers: `dotimes` counters are fixnums when the limit is, `(+ a b)` of two `(integer 0 1000)` values is known to be a fixnum, `(logand x 255)` lies in 0..255, and `(float x)` of a fixnum is a flonum.

### The policy: safety

The `optimize` qualities are `speed`, `safety`, `debug`, `space` and `compilation-speed`, all 1 by default. The one that changes the code is `safety`:

* At `safety` 1, 2 or 3 a declared parameter type is **checked** on entry, a `the` is checked, and a typed variable is checked when it is bound or assigned. A failed check signals an ordinary type error.
* At `safety` 0 declarations are **trusted**: no checks are made and fixnum arithmetic may wrap modulo 2^61. Declaring something that is not true under `safety 0` is undefined behaviour, as in other Lisps, and a wrong `double-float` declaration can crash the process.
* `debug` 3 stops tail calls being merged into jumps, so the caller stays in the backtrace.

Look at the difference in the code. Here are three versions of a sum of squares:

```lisp
(defun sum-plain (n)
  (let ((s 0)) (dotimes (i n s) (setq s (+ s (* i i))))))

(defun sum-fix (n)
  (declare (fixnum n))
  (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (setq s (+ s (* i i))))))

(defun sum-fast (n)
  (declare (fixnum n) (optimize (speed 3) (safety 0)))
  (let ((s 0)) (declare (fixnum s))
    (dotimes (i n s) (setq s (the fixnum (+ s (the fixnum (* i i))))))))
```

The inner loops in `disassemble` (trimmed to the arithmetic) read:

```text
; sum-plain                  ; sum-fix                   ; sum-fast
  lref 3                       lref 3                       lref 3
  lref 1                       lref 1                       lref 1
  lref 4                       lref 4                       lref 4
  lref 4                       lref 4                       lref 4
  mul                          mul                          mulfx
  add                          add                          addfx
  lset 1                       chkfix                       lset 1
                               lset 1
  lref 3                       lref 3                       lref 3
  const 1  ; 1                 incfx                        incfx
  add
  lset 3                       lset 3                       lset 3
```

In `sum-plain` everything is generic `add` and `mul`, which still have a fixnum fast path. `sum-fix` checks its argument on entry (`lref 0 / chkfix / pop` at the top of the routine, not shown) and checks every assignment to `s` (`chkfix`), because at the default safety it must verify that it is telling the truth. Its `dotimes` counter and the loop test do use `incfx` and `gefx` (not shown), because the limit `n` is now known to be a fixnum. `sum-fast` has no checks at all: `mulfx`, `addfx` and `incfx` with no tests.

And the checking is not decoration. Call `sum-fix` with something that is not a number, and with a limit big enough that the sum of squares leaves the fixnum range (about 1.15 × 10^18):

```text
sum-fix: The value "x" is not of type FIXNUM
sum-plain: The value "x" is not of type NUMBER
```

and, for a limit of three million:

```lisp
(sum-plain 3000000)    ; => 8999995500000500000
(sum-fix 3000000)      ; error: The value 1152921995334102854 is not of type FIXNUM
(sum-fast 3000000)     ; => -223376536854275808
```

The undeclared version promotes to a bignum when it must and returns the right answer. The declared version reports the overflow as the type error it is. And `sum-fast` wrapped silently modulo 2^61 and returned a wrong, negative number without any complaint. That trade, speed for a promise you must keep, is `safety 0`.

### Does it make the program faster?

Measure it. I ran each version thirty times with *n* = 1,000,000 on an aarch64 machine, in two configurations: with the native-code compiler on, which is the default, and with it off (`NG_JIT=0`), where only the bytecode interpreter runs:

| | `sum-plain` | `sum-fix` | `sum-fast` |
|---|---|---|---|
| JIT on | 0.047 s | 0.073 s | 0.050 s |
| JIT off | 0.567 s | 0.654 s | 0.589 s |

(Totals for the 30 calls. Timings vary by machine; the *ratios* are what matter.) The declarations bought **nothing** here, and `sum-fix`, which does extra checking, is a little slower. The generic `add` and `mul` already take a fast path for fixnums; removing the test saves too little to see. This is the single most useful fact in this section: **declaring fixnums to a loop of integer arithmetic does not speed it up in NeoGenera**. The design notes say the same ("none on code that is already dominated by calls", and the gain on tight integer loops is small).

Floating point is different, because a generic float operation has to allocate a box for its result, and typed float code can keep values unboxed. Here is a numerical integration of 4/(1+x²), whose integral over 0..1 is π:

```lisp
(defun pi-plain (n)
  (let ((s 0d0) (dx (/ 1d0 n)))
    (dotimes (i n (* s dx))
      (let ((x (* (+ i 0.5d0) dx)))
        (setq s (+ s (/ 4d0 (+ 1d0 (* x x)))))))))

(defun pi-typed (n)
  (declare (fixnum n) (optimize (speed 3) (safety 0)))
  (let ((s 0d0) (dx (/ 1d0 n)))
    (declare (double-float s dx))
    (dotimes (i n (* s dx))
      (let ((x (* (+ i 0.5d0) dx)))
        (declare (double-float x))
        (setq s (+ s (/ 4d0 (+ 1d0 (* x x)))))))))
```

Three calls of one million steps each. Both return `3.1415926535897643`:

| | `pi-plain` | `pi-typed` | speed-up |
|---|---|---|---|
| JIT on | 0.056 s | 0.008 s | 7.0x |
| JIT off | 0.129 s | 0.113 s | 1.1x |

With the interpreter alone the declarations help by about 10 per cent. With native code they help seven-fold, because the native compiler keeps typed float variables in machine registers across the loop and never allocates a box (the performance chapter explains how). The lesson: **declarations pay when they let the native compiler work on unboxed floats, and in a few other places** (array access on a declared simple vector, `schar` on a declared simple string). They do not pay for integer arithmetic. Always time before and after.

### Controlling the policy

Set a policy for a whole file with `(declaim (optimize (speed 3) (safety 0)))` at the top of it. `compile-file` and `load` rebind the policy, so it ends with the file. Put it inside a function, with `(declare (optimize ...))`, to confine it to that function, which is the better habit: leave the rest of the program safe, and keep `safety 0` for the half-dozen lines that need it.

> **Tip.** A program that has wrong declarations at the default safety fails with a clear type error. The same program at `safety 0` fails in strange ways or not at all. Develop at the default; add `(safety 0)` last, after the tests pass, and run the tests again.

## The bytecode assembler

This is an advanced topic: skip it until you need it. NeoGenera compiles Lisp into instructions for a small stack machine. The assembler lets you write those instructions yourself, check them with a verifier, and install the result as an ordinary function. Reasons to do so are curiosity, experiments with the instruction set, writing a hot loop by hand, and editing code the compiler produced. The full manual is `:doc bytecode-manual`.

### A first routine

```lisp
(defasm fact (n)
  "The factorial of N."
    (const 1) (:var acc)          ; acc is the slot just above the parameter
  top
    (lref n) (const 1) (le)       ; n <= 1 ?
    (jnnil done)
    (lref acc) (lref n) (mul) (lset acc)
    (lref n) (const 1) (sub) (lset n)
    (jmp top)
  done
    (lref acc)
    (ret))
```

```lisp
(fact 20)                          ; => 2432902008176640000
(documentation 'fact 'function)    ; => "The factorial of N."
```

A routine is a lambda list followed by *items*: a **label** (a plain symbol, naming the next instruction), an **instruction** (a list whose first element names it), or a **directive** (a list whose first element is a keyword, such as `(:var acc)`). A leading string is the documentation. Read the body as a stack machine. Each instruction pops its operands off the top of the stack and pushes a result; the function's *frame* starts at its first argument, so `n` is slot 0 and `(const 1)` pushes the initial value that `(:var acc)` then names as slot 1. `(le)` pops two numbers and pushes true or false; `(jnnil done)` pops that and jumps if it is true; `(ret)` returns the value on top.

That is all of the machine you need for most routines: the stack and frame slots, calls (`push the function, push the arguments, (call n)`), `tailcall` for a call in tail position (the frame is reused, so a loop written as a tail call runs in constant stack), dynamic bindings with `bind` and `unbind`, and closures with explicit boxes for shared mutable variables.

Tail calls work as the manual promises:

```lisp
(defasm count-up (n acc)
  (lref n) (const 0) (numeq) (jnil more)
  (lref acc) (ret)
  more
  (gfun count-up) (lref n) (const 1) (sub) (lref acc) (lref n) (add) (tailcall 2))

(count-up 100000 0)                ; => 5000050000
```

A hundred thousand nested calls, in constant stack space. (A routine cannot call itself by label: it fetches itself with `(gfun count-up)`.)

### The verifier

The assembler's distinguishing feature is that it checks a routine before it exists. It follows every path, tracking the stack as a list of types, and refuses to install anything that could corrupt the machine. These are real error messages (via `asm-assemble`, which assembles without installing and signals `asm-error`):

```text
((ADD) (RET))
  => Stack underflow: add needs 2 values on the stack but there are only 1 (index 0)
((LREF X) (CONST 1) (ADD))
  => Execution can run off the end of the routine here: finish with ret, retv, tailcall or jmp (index 2)
((LREF X) (JNIL A) (CONST 1) (JMP B) A (CONST 1) (CONST 2) B (RET))
  => The stack depth does not agree where paths meet at label B: 2 values on one path, 3 on another (index 6)
((LREF X) (BIND *PRINT-BASE*) (RET))
  => ret with 1 dynamic binding still in force: unbind first (index 2)
```

The `index` is the position of the offending item in the list; ASM mode in the editor uses it to put the cursor on the instruction.

Some instructions do no checking of their own, because the compiler only emits them when it knows the operand types (`addfx`, `ltfx`, `addfl`, `carx`, ...). The assembler lets you use one only if it can *prove* the types on every path. Try to add two unknown values with the unchecked fixnum add:

```text
asm-error: addfx needs a fixnum, but this operand is of unknown type.  Insert (chkfix) first, or declare the routine (:unsafe)
```

The fix is to check each parameter once and store the checked value back, which tells the verifier the slot is a fixnum from then on:

```lisp
(defasm fast-add (a b)
  (lref a) (chkfix) (lset a)
  (lref b) (chkfix) (lset b)
  (lref a) (lref b) (addfx) (ret))

(fast-add 40 2)                    ; => 42
(fast-add 1 "x")                   ; error: The value "x" is not of type FIXNUM
```

If you have proved correctness yourself and want no checks, declare the routine `(:unsafe)`; then a wrong guess can crash the machine, exactly as `(safety 0)` does in compiled Lisp. Unreachable instructions are only warnings, returned by `asm-assemble` as `(index . message)` pairs:

```text
warnings: ((2 . "Unreachable instruction (LREF X)") (3 . "Unreachable instruction (RET)"))
```

### Reading what the compiler wrote

`asm-listing` prints the assembly source of any compiled function:

```lisp
(defun triple (x) (* 3 x))
(compile 'triple)
(asm-listing 'triple *standard-output*)
```

```text
(defasm TRIPLE (X)
    (const 3)                       ; 0000
    (lref X)                        ; 0002
    (mul)                           ; 0004
    (ret)                           ; 0005
    (ret))                          ; 0006
```

(The second `ret` is dead code that the compiler leaves behind; assembling the listing draws the unreachable-code warning.) The listing is faithful: assembling it gives a function whose listing is the same text, which makes this a way to *edit* compiled code. `asm-decompile` returns the same thing as data, and `disassemble` prints a compact view with addresses and constants, which is what we used above.

> **Note.** The listing for `triple` came after an explicit `(compile 'triple)`. `disassemble` and `asm-listing` work on bytecode; a function defined by a `--load` script at the kernel's command line is an evaluator closure until compiled (the gotcha at the start of the chapter), and `disassemble` compiles it for you before printing. That is why the earlier `disassemble` output is the *compiler's* bytecode even for such functions.

### ASM mode

A file whose name ends in `.ngasm` opens in ASM mode (the mode line says **Assembly**), as does any buffer after `M-x asm-mode`. The file is ordinary Lisp source of `defasm` forms. The mode keeps the layout assemblers use (labels and directives in column 2, instructions in column 4, trailing comments aligned), and from the manual:

| Key | Command |
|---|---|
| `TAB` | format the line: indent by role, align the comment |
| `M-<tab>` | complete an instruction name |
| `C-c C-q` | describe the instruction at point: operands, stack effect |
| `C-c C-c` | assemble the region, or the routine at point |
| `C-c C-w`, then `C-.` | go to the first diagnostic, then the next |
| `C-c C-a` | show the assembly listing of the routine at point |
| `C-c C-x` | call the routine at point, asking for the arguments |

An error puts the cursor on the instruction at fault, not at the start of the routine; a routine with an error is not installed while the others in the buffer still are. `examples/asm/numeric.ngasm` holds worked routines (a GCD loop in fixnum arithmetic, a bounded Fibonacci, a vector sum, a closure over a box, a dynamic binding) and `examples/15-bytecode-assembly.lisp` runs them.

## Exercises

1. **Extend `tally`.** Write a `kmer-entropy` function (the Shannon entropy of the counts in a table, using `tally-total`) and deliver it as patch 2 rather than as a source edit. What does `describe-system` show afterwards, and what is the version string?
2. **Break the build on purpose.** Remove the `eval-when` from `package.lisp`, run `(load-system 'tally :compile t :reload t)` and read the error. Then put it back. Why does `(load-system 'tally)` (without `:compile`) work either way?
3. **Cross reference before you rename.** Without opening the editor, use `who-calls`, `who-references` and `callees` to list every function that would be affected by renaming `*default-k*` and by renaming `commonest-kmers`. Which of those answers would be missed if the caller were open-coded by the compiler?
4. **Measure a declaration.** Write a function that counts the G and C characters in a one-million-character string using `char=`, and one using `eq` (characters are immediate objects, so `eq` works on them here). Time both with `time`. Then add `(declare (simple-string s) (optimize (speed 3) (safety 0)))` to the faster one. Which change mattered? (Remember the gotcha: run the script through `(load ...)`.)
5. **A hand-written routine.** Write a `defasm` routine `sum-to` that returns 1 + 2 + ... + *n* with a loop like `fact`'s. Then deliberately remove the final `ret` and read the verifier's message. Finally, run `(asm-listing 'sum-to)` and compare the listing with what you typed.

## Where next

The next chapter, *Debugging and Inspecting*, takes the program you have just built and breaks it: backtraces, restarts, the stepper, `trace`, `advise`, breakpoints at function entry, the Inspector, cross reference and the compiler-warnings workflow. The chapter after that, *Metering and Performance*, picks up the declarations of this chapter and measures them properly, with the Metering interface, the garbage collector's counters and the native-code compiler. For reference, the built-in manuals for this chapter are `:doc program-development-tutorial` (the Life and CpG programs, which you can load from `examples/tutorial/`), `:doc editor-manual`, `:doc tools-manual` and `:doc bytecode-manual`.
