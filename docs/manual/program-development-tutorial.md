# Program Development Tutorial

This tutorial teaches you to develop programs in NeoGenera, in the way Symbolics Genera taught it: by growing one small
program through a series of versions, each improving a different aspect of it. The program is Conway's game of Life. The
first version shows the mechanics of editing, compiling and running Lisp. Later versions add a graphic display, a command
interface, and a window of its own, and the last step shows how to package the program so that other people can load it.
A second program, a finder of CpG islands in DNA, then applies the same techniques to a bioinformatics task.

The tutorial is modelled on *Program Development Tutorial*, the Genera manual that develops Life in the same order. Where
NeoGenera differs from Genera (and it often does, since NeoGenera is not a Lisp Machine) the text says what to use instead,
and the section *Differences from Genera* at the end collects them.

Every program in this tutorial is in the `examples/tutorial/` directory of the source tree, and each one is run by the test suite,
so what you read here works. The files are `life-1-basic.lisp`, `life-2-graphics.lisp`, `life-3-commands.lisp`,
`life-4-window.lisp`, `life.system` and `cpg-islands.lisp`.

## 1. Tutorials of Lisp Programming in NeoGenera

### 1.1. Introduction

Read this chapter when you are ready to start developing Lisp code in NeoGenera. Choose your own reading path. If you are new
to NeoGenera you will want to start at the beginning. If you already know how to use the Listener and the editor, skip ahead.
The sections are:

* **Getting Started Using Lisp in NeoGenera**: for the novice, how to use the Listener to read, evaluate and print Lisp forms.
* **Developing a Simple Common Lisp Program: Life**: how to edit, compile and run a simple Common Lisp program.
* **Easy Ways to Improve the Lisp Program**: adding a graphic display and a command-driven interface.
* **Programming a User Interface for the Life Game**: giving the program a window of its own, with its state in a flavor.
* **Using Logical Pathnames for the Life Program**: sharing the program, with logical pathnames, a system definition and patches.

Chapter 2 introduces the basic tools in more depth: the editor, finding out about existing code, compiling and evaluating, and the
debugger. Chapter 3 develops a second program.

Start NeoGenera with `bin/neogenera --ui` to get the window system. Almost everything here works in the plain line-mode
Listener (`bin/neogenera`) as well; the places where it does not are marked. See [The User's Guide](topic:user-guide) for
building and starting the system and [The Window System](topic:window-system) for the mouse and keys.

### 1.2. Getting Started Using Lisp in NeoGenera

The Listener is the most basic tool for interacting with Lisp. Read this section to learn how to use it for reading, evaluating
and printing Lisp forms.

#### 1.2.1. Using the Read-Eval-Print Loop of the Listener

The Listener is the user interface for interacting with Lisp. It provides a read-eval-print loop. When you start the window
system you are in a Listener (press F9, then `L`, to select one at any other time). The prompt names the current package:

```
CL-USER> (+ 3 4)
7
```

Type a form and press Return; an unbalanced form continues on the next line, so unlike a Lisp Machine you always press Return to
evaluate. (In the window Listener the value is printed after `=>`.) The documentation shows interactions without the prompt,
with `=>` for the returned value:

```lisp
(list 'a 'b)    ; => (A B)
(setq seven 7)  ; => 7
seven           ; => 7
```

You can define a function and run it in the Listener:

```lisp
(defun fahrenheit-to-centigrade (degrees-f)
  (* (/ 5.0 9.0) (- degrees-f 32)))
;; => FAHRENHEIT-TO-CENTIGRADE

(fahrenheit-to-centigrade 212)    ; => 100.0
```

If you make a mistake while typing, you have two choices: press Control-g to give up the line and start again, or edit
your input with the Emacs-style keys of the input line (Control-a and Control-e for the ends of the line, Control-b and
Control-f, Meta-b and Meta-f, Control-k to kill the rest of the line, Control-y to yank). There is no need to invoke an
input editor explicitly.

#### 1.2.2. Entering Commands and Lisp Forms to the Listener

You can use the Listener to enter commands as well as forms. A line that starts with a colon is a **command**; anything else is
a Lisp form. Commands have English names, and each word may be abbreviated to any unique prefix:

```
:Help
:Show Packages
:sh pack            (the same, abbreviated)
```

Where Genera had a *command-preferred* mode in which a plain word could mean a command, NeoGenera always uses the colon, so
there is no need for a comma in front of a symbol such as `help` to say that it is a Lisp form: `help` is a variable and
`:help` is the command. If a command is missing arguments the Listener prompts for each in turn, and in the window
system you can answer by clicking an object on the screen. Tab completes command names.

The line-mode Listener knows only a handful of commands (`:help`, `:quit`, `:package`, `:apropos`, `:time`). The rest of this
tutorial uses the commands of the window system; each has a Lisp function that does the same job in either Listener, and
the text gives it when it matters.

#### 1.2.3. Short-Cut Ways to Enter Lisp Forms

**Variables that provide short cuts.** The variable `*` holds the result of the previous evaluation. After filling your car
with gasoline, you might calculate the miles driven on the last tank, and then the gas mileage, in two steps:

```lisp
(- 32841 32609)     ; => 232
(/ * 7.5)           ; => 30.933333333333334
```

The form `(/ * 7.5)` is the same as `(/ 232 7.5)`, because 232 is the result of the previous evaluation. These variables are
particularly useful for typing Lisp interactively, especially when examining your state in the debugger.

| Variable | Holds |
|---|---|
| `-` | the form being evaluated |
| `+` `++` `+++` | the forms evaluated one, two and three interactions ago |
| `*` `**` `***` | the results of the evaluations one, two and three interactions ago |
| `/` `//` `///` | the lists of all results of the evaluations one, two and three interactions ago |

**Using the mouse.** In the window system everything printed remembers what it was (see
[Presentations](topic:window-system)). A form you want to run again can be copied to the input line with a middle click,
and a right click on any result opens a menu of the actions that apply to it.

**Using the input history.** The Listener keeps a history of what you have entered. Up and Down (or Meta-p and Meta-n)
step through it; edit the line you get back, or press Return to run it again. `:history` lists it, and `:clear history`
forgets it.

### 1.3. Developing a Simple Common Lisp Program: Life

Read this section to learn how to edit, compile and run a simple Common Lisp program, the game of Life.

#### 1.3.1. The Game of Life

We will develop a program that plays the game of Life. Life simulates a community of beings called cells. The rules of Life
indicate whether a given cell will live or die in the next generation, depending on its environment. If the cell is too crowded
by its neighbours, or too isolated from other cells, it dies. Otherwise the environment is deemed acceptable and the cell
lives. Specifically:

* If an empty cell has exactly 3 live neighbours, a cell is born there.
* If an empty cell has any other number of live neighbours, no cell is born.
* If a live cell has 2 or 3 live neighbours, it stays alive.
* If a live cell has any other number of live neighbours, it dies.

Some implementations of Life have a finite but unbounded domain, by treating a cell on the edge of the domain as a neighbour of
the corresponding cell on the other edge. For this example we use a simpler version, characterized by these statements:

* Cells live in a two-dimensional array.
* A cell typically has eight neighbours, those adjacent to it.
* Cells on the border of the array have fewer than eight neighbours.

#### 1.3.2. The Life Program in Common Lisp

The code is in the file `examples/tutorial/life-1-basic.lisp`. Two arrays, `*game-board*` and `*next-game-board*`, store the
state of the game. Both have an outer border of dead cells, which makes it convenient to count the live neighbours of the cells
at the edge. The inner part holds the cells; a live cell has the value 1 and a dead cell 0.

```lisp
;;; This variable controls the size of the Life game board.
(defvar *number-cells-on-axis* 30
  "Number of cells on each axis of the game board.")

(defun make-game-board ()
  (make-array (list (+ 2 *number-cells-on-axis*)
                    (+ 2 *number-cells-on-axis*))
              :initial-element 0))                    ; all dead cells to start

;;; *game-board* stores the current state of the Life game board.
(defvar *game-board* (make-game-board))

;;; *next-game-board* stores the upcoming state of the Life game board.
(defvar *next-game-board* (make-game-board))

;;; How many generations have been calculated since the board was initialized.
(defvar *generation* 0)

(defmacro do-over-board ((x y) &body body)
  "Run BODY with X and Y bound to the coordinates of every cell of the inner board."
  `(do ((,y 1 (+ 1 ,y)))
       ((> ,y *number-cells-on-axis*))
     (do ((,x 1 (+ 1 ,x)))
         ((> ,x *number-cells-on-axis*))
       ,@body)))

(defun initialize-board-with-cells (board)
  "Initialize the inner part of the array with cells.
Cells are randomly chosen to be alive or dead."
  (do-over-board (x y)
    (setf (aref board x y)
          (random 2))))

(defun display-game-board ()
  (format t "~&Generation ~D~%" *generation*)
  (do-over-board (x y)
    (when (= x 1) (terpri))
    (let ((cell-status (aref *game-board* x y)))
      (cond ((= 0 cell-status) (format t " "))
            ((= 1 cell-status) (format t "X"))
            (t (error "Unrecognized cell status.")))))
  (terpri))

(defun play-life-game (&optional (generations 3))
  (setq *generation* 0)
  (initialize-board-with-cells *game-board*)
  (display-game-board)                                ; display the 0th generation
  (step-generation generations))

(defun step-generation (&optional (generations 1))
  (do ((i 0 (+ i 1)))
      ((= i generations))
    (calculate-next-board)
    (setq *generation* (+ *generation* 1))
    (display-game-board)))

(defun calculate-next-board ()
  (do-over-board (x y)
    ;; For each cell, count the number of live neighbours, and apply the Life rules
    ;; to see whether the cell should live or die in the next generation.
    (let* ((live-neighbors
             (+ (aref *game-board* x (1- y))
                (aref *game-board* x (1+ y))
                (aref *game-board* (1- x) y)
                (aref *game-board* (1+ x) y)
                (aref *game-board* (1- x) (1- y))
                (aref *game-board* (1- x) (1+ y))
                (aref *game-board* (1+ x) (1- y))
                (aref *game-board* (1+ x) (1+ y))))
           (next-status
             (cond ((= 0 (aref *game-board* x y))     ; dead cell
                    (if (= live-neighbors 3) 1 0))
                   (t                                 ; live cell
                    (if (or (= live-neighbors 2)
                            (= live-neighbors 3))
                        1 0)))))
      (setf (aref *next-game-board* x y) next-status)))
  ;; Switch the next and current boards.
  (rotatef *game-board* *next-game-board*))
```

Notice the conventions of the code. Comments that stand alone start with three semicolons; comments inside a definition
start with two and are indented with the code; a comment at the end of a line starts with one (see
section 2.1.3.1, Commenting Lisp Code). Functions and variables have documentation strings, which become part of the
documentation system (`:doc display-game-board`).

#### 1.3.3. Developing Life in the Editor

This section goes quickly through the steps of developing Life in the editor.

1. **Enter the editor.** Press F9, then `E`, or give the command `:edit life.lisp` (the file need not exist yet).
2. **Create a file for the program.** Press Control-x Control-f, and give a name such as `life.lisp`. The `.lisp` suffix puts
   the buffer in Lisp mode, which enables the commands that help with Lisp code (see
   section 2.1.2, Editor Modes).
3. **Say which package the file is in.** Genera put this in a file attribute list in the first line; NeoGenera has no attribute
   list. Files are loaded in the current package, `CL-USER`, which is what we want, and a file that belongs elsewhere says
   so with `(in-package :name)` at the top.
4. **Put the program in the buffer.** To practise the editor, type the program in. Or open `examples/tutorial/life-1-basic.lisp`
   with Control-x Control-f instead, and use *Save as* (Control-x Control-w) to keep your own copy.
5. **Compile the buffer.** There are two ways. Press Control-c Control-c with the cursor in a definition to compile and
   evaluate just that definition (the quickest way, and the one to use when you fix a bug in one function), or save the file
   with Control-x Control-s and load it from the Listener: `(load "life.lisp")`. Every form is compiled to bytecode before
   it runs. If the compiler reports an error, fix the problem and compile again. You can try out a small expression without
   leaving the editor: put the cursor after it and press Control-x Control-e.
6. **Select the Listener** with F9, then `L`.
7. **Run the program** by calling `play-life-game`. To see one generation after the initial display:

```lisp
(play-life-game 1)
```

To watch the same board go through more generations, call `step-generation`:

```lisp
(step-generation 5)
```

Each generation is printed as a block of text. Cells are `X`; a blank is a dead cell.

#### 1.3.4. Bread-and-Butter Techniques for Editing Lisp Code

This section describes the most useful techniques for developing code in the editor: commands that locate source code
automatically, enabling you to see the arguments to a function, edit a function, find the callers of a function, and compile
code incrementally.

**Editing a definition: M-.** Probably the most useful editor command is `M-.` (Meta-period). Whenever you want to start editing a
definition, there is no need to worry about what file it is in, or to use search commands to find it within a buffer. Instead,
use `M-.`. For example, assume you are working on `step-generation`:

```lisp
(defun step-generation (&optional (generations 1))
  (do ((i 0 (+ i 1)))
      ((= i generations))
    (calculate-next-board)
    (setq *generation* (+ *generation* 1))
    (display-game-board)))
```

You might want to look at the definition of `display-game-board`, which is called in `step-generation`. Put the cursor on the
name and press `M-.`. The editor finds the definition and places the cursor at it. If the function were defined in a different
file, the editor would have read that file into a buffer, made the buffer current and placed the cursor at the definition. `M-,`
takes you back. The same works for NeoGenera's own functions, because the location of every definition in the system is
recorded: `M-.` on `format` or `make-array` shows their source. From the Listener, `:edit display-game-board` does the same.

**Showing the arguments of a function: C-c C-a.** When you are developing a program you often want to call a function but do not
remember its arguments. For example, you might stop at this point:

```lisp
(defun make-game-board ()
  (make-array
```

If you have forgotten the arguments to `make-array`, put the cursor on it and press Control-c Control-a. The echo area shows the
lambda list. As you type inside a call, the echo area shows the lambda list of the function being called, with the parameter for
the argument at the cursor highlighted. Control-c Control-d shows the first line of the documentation of the symbol near the
cursor, and with a prefix argument (Control-u Control-c Control-d) all of it.

**Using these commands in other contexts.** The same information is available outside the editor. In the Listener,
`(arglist-string 'make-array)` returns the lambda list as a string and `(documentation 'make-array 'function)` the
documentation, and `:edit name` visits a definition. When a function name is printed in the window Listener or the debugger,
right-click it for a menu that includes *Edit definition*, *Who calls* and *Trace*.

**Updating a function's callers: List Callers and Edit Callers.** Suppose you had defined a function `print-game-board` and
later decide to rename it `display-game-board`. The change affects all its callers, so you need to find and edit them all. To see
how many functions call `print-game-board`, use `M-x list-callers`, which lists them in a buffer. When you are ready to edit
them, `M-x edit-callers` visits the first caller with the cursor on the use; Control-x ` (or `M-g n`) goes to the next, and
`M-g p` to the previous. Outside the editor, `(who-calls 'display-game-board)` returns the list and the command
`:who-calls display-game-board` shows it in a window. The answers come from the bytecode of every compiled function and method,
so a call the compiler open-codes (`car`, `+`, comparisons) is not reported, and neither is a function that has not been loaded.

**Incremental compilation: C-c C-c.** To continue the example of renaming a function and editing its callers, you need to
compile the callers to make the change take effect. It is not necessary to compile the whole program, only the definitions that
changed:

* Each time you edit a function, press Control-c Control-c with the cursor in it; the definition is compiled immediately.
* Edit all the affected functions, and use `M-x compile-changed-definitions` to compile every definition that has changed since
  it was last compiled, in all buffers, or `M-x compile-changed-definitions-of-buffer` for the current buffer only.

### 1.4. Easy Ways to Improve the Lisp Program

You will see how easy it is to improve a program by adding a graphic display and a command-driven interface. When you are ready
to do more work on the user interface of Life, see
section 1.5, Programming a User Interface for the Life Game.

#### 1.4.1. Adding a Graphic Display to the Life Game

It is tempting to make the display of the game more attractive, and it is easy to add graphics. NeoGenera draws into *images*:
rectangular arrays of pixels that [make-image](fn:make-image) creates, the drawing functions such as
[image-fill-rect](fn:image-fill-rect) change, and [draw-image](fn:draw-image) puts into the output of the Listener. We write
a function that draws the board into an image, and rewrite `display-game-board` to show it. The code is in
`examples/tutorial/life-2-graphics.lisp`:

```lisp
(defparameter *cell-size* 6
  "Pixels per cell side.")

(defun draw-game-board (&optional (board *game-board*))
  "Return an image of BOARD: live cells are dark squares on a light ground."
  (let* ((side (* *cell-size* *number-cells-on-axis*))
         (image (make-image side side (rgb 245 245 235))))
    (do-over-board (x y)
      (when (= 1 (aref board x y))
        (image-fill-rect image
                         (* (- x 1) *cell-size*) (* (- y 1) *cell-size*)
                         (- *cell-size* 1) (- *cell-size* 1)
                         (rgb 30 60 120))))
    image))

(defun display-game-board ()
  (format t "~&Generation ~D~%" *generation*)
  (draw-image (draw-game-board)))
```

Compile the new definition (Control-c Control-c in the editor; or load the file). The next time you play the game the board
appears as a picture, as in a terminal with graphics support (kitty, Ghostty) where the terminal draws it, or built from half
blocks elsewhere. On a stream that is not a window or a terminal, `draw-image` prints the image object instead.

Separating the drawing (`draw-game-board`, which returns an image and prints nothing) from the display (`display-game-board`,
which decides where the image goes) is a habit worth keeping: the next section uses the same drawing in a different place.

Notice that `display-game-board` is the only function we redefined. Nothing else had to change, and nothing else had to be
recompiled, because the other functions call it by name.

For the details of drawing, see [The Window System](topic:window-system). The drawing functions are `image-fill-rect`,
`image-line`, `image-polyline`, `image-disc` and `image-pixel`; colours come from `rgb`.

#### 1.4.2. Adding a Command Interface to the Life Game

Currently users play Life by entering a Lisp form to the Listener:

```lisp
(play-life-game 3)
```

We can add a command interface, so that users can play it by giving a command:

```
:Play Life 3
```

**Benefits of a command-driven interface.** Commands are usually perceived as a more desirable user interface than Lisp forms,
because they more closely resemble a natural language, in this case English. Completion is supported: users can type
`:pl l 3` and the command is recognized and run. Prompting is supported: when the user has typed `:Play Life` the Listener
prompts for the missing argument, "Number of generations", and supplies the default. In the window system a click on any
integer on the screen answers the prompt.

**How to define a command.** Use [define-command](fn:define-command). The code is in `examples/tutorial/life-3-commands.lisp`:

```lisp
(define-command (play-life :documentation "Play the game of Life for some generations")
    ((generations (integer 1 *) :prompt "Number of generations" :default 3))
  (play-life-game generations))

(define-command (step-life :documentation "Calculate and show more generations of the current game")
    ((generations (integer 1 *) :prompt "Number of generations" :default 1))
  (step-generation generations))

(define-command (show-life :documentation "Show the current Life board again") ()
  (display-game-board))
```

A command named `play-life` is typed `:Play Life`: the hyphens of its name separate the words, and each word may be abbreviated.
The first argument of each command is a list of the argument's variable, its type, and the options `:prompt` and `:default`.
With the default, `:pl l` plays three generations; without a default the Listener would ask.

**The presentation type of an argument.** When you define a command that takes arguments you say what type of argument is
expected; this is a *presentation type*. `generations` is `(integer 1 *)`, an integer greater than or equal to 1. Expressing the
type this way has advantages:

* The argument is checked when it is read. `:play life 0` is rejected with "0 is not an integer of at least 1" before the game
  starts, and the user can correct the mistake.
* In the window system, when a given type of argument is expected, every piece of data on the screen that fits is made
  mouse-sensitive, and the mouse documentation line says what a click will do. For an integer it is usually easier to type
  it. Consider other types: a pathname in a directory listing, or a function name in a backtrace. You can give a command
  such as `:edit` a function by clicking it.

The types you can use are listed in [Asking for input](topic:window-system): `integer`, `string`, `symbol`, `package`,
`pathname`, `(member ...)`, `(or ...)` and others.

### 1.5. Programming a User Interface for the Life Game

You can give the game a context of its own to run in:

* a key for selecting the Life game, as Genera had its SELECT key;
* a window customized for Life, with controls, that shows a game you can click on;
* an entry in the Games menu, so that people can find it;
* the ability to run separate Life games side by side.

Genera built such interfaces with a declarative program framework. NeoGenera's window system is built from ordinary classes
and generic functions instead, and for games there is a ready-made base class, `game-window`, that looks after the window, its
images, its buttons and its timer. You write a few methods that say what the game looks like and what its keys do. The code
for this section is in `examples/tutorial/life-4-window.lisp`; it does not need the earlier stages.

#### 1.5.1. The Model: a Flavor

The first step is to move the state of the game out of global variables, so that each window can have a game of its own. That is
what Genera's *state variables* did, and what the flavor system is for. A flavor ([defflavor](fn:defflavor)) has instance
variables, and its methods ([defmethod](fn:defmethod)) are run by sending a message with [send](fn:send). See
[Flavors](topic:flavors-manual).

```lisp
(defflavor life
    ((number-cells-on-axis 30)
     game-board
     next-game-board
     (generation 0))
    ()
  :gettable-instance-variables
  :settable-instance-variables
  :inittable-instance-variables)

;;; Like the global version of DO-OVER-BOARD, except that the board size is an
;;; instance variable.  This macro can be used only in methods of LIFE!
(defmacro do-over-life-board ((x y) &body body)
  `(do ((,y 1 (+ 1 ,y)))
       ((> ,y number-cells-on-axis))
     (do ((,x 1 (+ 1 ,x)))
         ((> ,x number-cells-on-axis))
       ,@body)))

(defun make-life-board (number-cells-on-axis)
  (make-array (list (+ 2 number-cells-on-axis) (+ 2 number-cells-on-axis))
              :initial-element 0))

(defmethod (life :after :init) (plist)
  (declare (ignore plist))
  (setq game-board (make-life-board number-cells-on-axis)
        next-game-board (make-life-board number-cells-on-axis)))
```

Everything that was a function of global variables becomes a method that uses the instance variables as ordinary variables:

```lisp
(defmethod (life :step) ()
  (do-over-life-board (x y)
    (let* ((live-neighbors
             (+ (aref game-board x (1- y)) (aref game-board x (1+ y))
                (aref game-board (1- x) y) (aref game-board (1+ x) y)
                (aref game-board (1- x) (1- y)) (aref game-board (1- x) (1+ y))
                (aref game-board (1+ x) (1- y)) (aref game-board (1+ x) (1+ y)))))
      (setf (aref next-game-board x y)
            (if (= 0 (aref game-board x y))
                (if (= live-neighbors 3) 1 0)
                (if (or (= live-neighbors 2) (= live-neighbors 3)) 1 0)))))
  (rotatef game-board next-game-board)
  (incf generation))
```

The file also defines `:cell`, `:toggle-cell`, `:clear`, `:randomize` and `:population`. Try it in the Listener:

```lisp
(setq life (make-instance 'life :number-cells-on-axis 10))
(send life :toggle-cell 3 4)
(send life :toggle-cell 4 4)
(send life :toggle-cell 5 4)
(send life :step)          ; the row of three becomes a column of three
(send life :cell 4 3)      ; => 1
(send life :generation)    ; => 1
```

One advantage of the flavor is that you can run as many games as you like, each with its own boards. Two instances share nothing.

#### 1.5.2. The View: a Window

A window class shows one game. `game-window` provides the window, and the generic functions below say what is special about Life:

```lisp
(defclass life-window (game-window)
  ((universe :initform (make-instance 'life) :accessor life-universe)
   (running :initform nil :accessor life-running)))

(defmethod game-size ((w life-window)) (values 62 26))

;;; The board on the left, the controls to its right.
(defmethod game-layout ((w life-window) iw ih)
  (list (list :board 0 0 (max 10 (- iw 22)) ih)))
```

`game-layout` returns the images ("views") the game shows and where they go. `game-render` draws a view into the image it is given,
exactly as `draw-game-board` did in section 1.4.1, and the window calls it only when something changed, so a game that sits idle
sends nothing to the terminal:

```lisp
(defmethod game-render ((w life-window) id image)
  (declare (ignore id))
  (let* ((life (life-universe w)) (n (send life :number-cells-on-axis)))
    (multiple-value-bind (size x0 y0) (life-geometry n (image-width image) (image-height image))
      (image-fill-rect image 0 0 (image-width image) (image-height image) (rgb 18 22 34))
      (image-fill-rect image x0 y0 (* size n) (* size n) (rgb 245 245 235))
      (dotimes (j n)
        (dotimes (i n)
          (when (= 1 (send life :cell (+ i 1) (+ j 1)))
            (image-fill-rect image (+ x0 (* i size)) (+ y0 (* j size))
                             (max 1 (- size 1)) (max 1 (- size 1))
                             (rgb 30 60 120))))))))
```

The text around the images, the buttons, the keys and the mouse each have a method:

```lisp
(defmethod game-draw-text ((w life-window) screen ix iy iw ih)
  ... ; "LIFE", the generation and population, and the buttons
  (game-button w screen ix iy 5 tx "Step" :step limit)
  (game-button w screen ix iy 6 tx (if (life-running w) "Stop" "Run") :run limit (life-running w)))

(defmethod game-action ((w life-window) action)       ; what a button does
  (let ((life (life-universe w)))
    (case action
      (:step (send life :step))
      (:run (setf (life-running w) (not (life-running w))))
      (:random (send life :randomize))
      (:clear (send life :clear) (setf (life-running w) nil)))
    (game-changed w)))

(defmethod game-key ((w life-window) key)             ; S step, Space run/stop, R random, C clear
  (let ((c (key-code key)))
    (cond ((eql c (char-code #\s)) (game-action w :step) t)
          ...
          (t nil))))

(defmethod game-click ((w life-window) id px py kind button)   ; a click toggles a cell
  ...)

(defmethod game-interval ((w life-window)) (and (life-running w) 150))   ; ms between ticks, or NIL
(defmethod game-tick ((w life-window)) (send (life-universe w) :step) t)
```

While the game runs, the window manager calls `game-tick` every 150 milliseconds and the board redraws when it returns true.

#### 1.5.3. Starting It

Two forms make the window findable:

```lisp
(define-game :life "Life" 'life-window "Conway's game of Life: run it, step it, click cells to toggle them")

(define-select-activity #\G "Life"
  (lambda (w) (typep w 'life-window))
  (lambda (wm) (open-game wm :life)))
```

[define-game](fn:define-game) adds Life to the Games menu and to `:games life`. [define-select-activity](fn:define-select-activity)
is NeoGenera's version of the SELECT key: press F9 and then `G` to select the most recent Life window, press it again to cycle
to the next one, and if there is none a new game starts. Open a second game with `:games life` and you have two independent
games, each with its own flavor instance. This is the separation that Genera got by making each Life activity an instance of a
program-framework flavor. NeoGenera also has a ready-made Life among its graphics demos (`:demo life`); it is a screen-saver
rather than a program to learn from.

Load the file and try it:

```lisp
(load "examples/tutorial/life-4-window.lisp")
```

then `:games life`, or F9 `G`. Click cells, press Space to run, and S to step one generation at a time.

### 1.6. Using Logical Pathnames for the Life Program

Do you want to share your program with other users? To make it easy to load and run your program, and for you to move it without
telling anyone, use logical pathnames, and describe the program as a system.

#### 1.6.1. Benefits and What Logical Pathnames Are

A logical pathname creates an abstraction that separates the way users access files from the place where the files are stored.
When users name files with logical pathnames you can store the files wherever you like, and move them at will, without telling
users that they moved. A logical pathname names a *logical host*, which is not any particular machine; a translation table maps
the logical host to real directories. Genera used one for its `SYS` host, so that all of its software could be named the same way
at every site.

In NeoGenera a logical host is a name with a list of translations, set with `(setf (logical-pathname-translations ...))`:

```lisp
(setf (logical-pathname-translations "GAMES")
      '(("LIFE;*.*" "/home/me/neogenera/examples/tutorial/*.*")))

(probe-file "GAMES:LIFE;LIFE-1-BASIC.LISP")
;; => #P"/home/me/neogenera/examples/tutorial/life-1-basic.lisp"

(load "GAMES:LIFE;LIFE-1-BASIC.LISP")
```

The host is `GAMES` and `LIFE;` is a logical directory. If you move the files, change the translation. Everyone who uses
`GAMES:LIFE;...` finds them in the new place. (Users who have already used the old translations in their session have to set the new
ones first.) To make the translations available at startup, put the form in your init file
`~/.neogenera/init.lisp`, which is loaded when NeoGenera starts; see [The User's Guide](topic:user-guide).

Wildcards in translations match more than one directory: `("**;*.*" "/home/me/project/**/*.*")` translates every logical directory
of the host. See the Pathnames section of [The Language](topic:language-reference).

#### 1.6.2. Describing the Program as a System

A program of several files should be described once, so that loading it is one command. Genera calls this a system definition.
`examples/tutorial/life.system` is:

```lisp
(defsystem life (:version "1.0" :description "The game of Life, from the Program Development Tutorial")
  "life-1-basic" "life-2-graphics" "life-3-commands" "life-4-window")
```

The files are in the directory of the file that defines the system (or in `:pathname`), and they load in the order listed.
Then:

```lisp
(load "GAMES:LIFE;LIFE.SYSTEM")     ; define the system, through the logical pathname
(load-system 'life)                 ; load its files
(describe-system 'life)             ; the files, and which have changed
```

The second time you give `load-system` it loads only the files that have changed since they were loaded, so editing a file and
loading the system again is quick. With `:compile t`, changed files are compiled first (to `.nfasl` files) and the compiled
files are loaded; `:reload t` loads everything. A system file loaded through a logical pathname finds its files through the
translation, so the files can live anywhere. In the window system the commands are `:load system life`, `:compile system life`
and `:describe system life`. See [Developer Tools](topic:tools-manual).

#### 1.6.3. Patches

Once other people have loaded your program, you can fix a bug without making them reload it, with a **patch**.
`(make-patch 'life "Show the generation in the title")` creates the next numbered file, `patches/life-1.lisp`, in the system's
directory. Write the corrected definitions into it. Then `(load-patches 'life)` loads every patch that has not been loaded yet,
and `load-system` loads new patches as well, so every world that loads the system catches up. The patch level is part of the
version: after three patches `(system-version-string 'life)` is `"LIFE 1.0.3"`.

To distribute the program to another site, copy the system's directory (the files, the `.system` file and `patches/`), set a
translation for the logical host that names the directory at the other site, and load the system there. Or save the whole
running world with `(save-world "life.img")` and start it with `bin/neogenera -i life.img`: everything loaded, the Life window
included, is in the image.

## 2. Basic Tools for the Lisp Programmer

This chapter introduces the time-saving tools of the editor and the Listener. Each section can be read on its own.

### 2.1. Editing Lisp Code

For those who prefer to learn an editor by using it, there is one important and easy lesson: if, while editing, you hear yourself
thinking "There ought to be a tool for this", then probably there is one. To find out, press `M-x` and type part of a name, then
press Tab: the editor completes command names, so `M-x ind` and Tab begins to spell out an indenting command. In the Listener, `:apropos indent` lists the symbols
containing a string, and `:search-doc words` searches the documentation (see
[The Documentation System](topic:documentation-system)). For learning about code you are developing, see section 2.2.

#### 2.1.1. File Attributes

Genera kept the package, base and syntax of a file in an *attribute list*, a `-*-` line at the top of the file. NeoGenera
does not have one: the reader uses standard Common Lisp syntax, and the package of a file is whatever its own `(in-package ...)`
forms say, or the current package (`CL-USER`) if it has none. That is all most programs need. If your program belongs in a package
of its own, put the definition first:

```lisp
(defpackage :life (:use :common-lisp))
(in-package :life)
```

Packages have the standard API; see [The Language](topic:language-reference).

A file may begin with a mode line such as `;;; -*- Mode: Lisp -*-`, which is a comment to the reader. The editor chooses the mode
from the file's suffix, not from that line.

#### 2.1.2. Editor Modes

Each buffer has a major mode that determines how the editor treats text and what some commands do. Lisp mode is best suited to
writing Lisp: it colours comments, strings and definitions, indents by the structure of the code, matches parentheses, and
provides the commands that find, compile and evaluate definitions. A buffer enters Lisp mode automatically when its file ends in
`.lisp`. NeoGenera has modes for its other languages too, chosen the same way: Pascal for `.pas`, FORTRAN for `.f`, C for `.c`
and `.h`, PROLOG for `.pl`, and ASM for `.ngasm`. See [The Editor](topic:editor-manual).

Unlike Zmacs there are no minor modes to switch electric shift lock or atom word motion on; Lisp mode treats a symbol
such as `calculate-next-board` as one unit for Control-Meta motion (below), and `M-f` and `M-b` move by words.

#### 2.1.3. Keeping Track of Lisp Syntax in the Editor

The editor lets you move easily through Lisp code and format it in a readable style. Commands that align code, and the
highlighting of the parenthesis that matches the one at the cursor, help you detect simple syntax errors before you compile.
The commands for moving through Lisp are Control-Meta keys:

| Keys | Action |
|---|---|
| `C-M-f` `C-M-b` | forward and backward over an expression |
| `C-M-u` `C-M-d` | up out of and down into a list |
| `C-M-k` | kill the expression after point |
| `C-M-a` `C-M-e` | start and end of the definition |
| `C-M-q` | re-indent the definition |

##### 2.1.3.1. Commenting Lisp Code

You can document code in two ways. You can supply documentation strings for functions, variables and constants, which you retrieve
with `(documentation 'name 'function)`, `:doc name` and `C-c C-d` (see section 2.2). Or you can insert comments in the source,
which the reader ignores and which are essential for maintaining programs. Most comments begin with one or more semicolons, and
by convention:

* A top-level comment, starting at the left margin, begins with three semicolons.
* A long comment about code within an expression begins with two semicolons and is indented as the code it refers to.
* A comment at the end of a line of code begins with one semicolon.

```lisp
;;; This function controls the calculation of the next generation: it counts the
;;; live neighbours of every cell and applies the rules of Life.
(defun calculate-next-board ()
  (do-over-board (x y)
    ;; For each cell, count the number of live neighbours...
    (let* ((live-neighbors ...)    ; the eight cells around it
           ...))))
```

To remove a piece of code for a while, comment it out. The reader skips an expression with `#+(or)` in front of it, which works
for any expression, including one that spans many lines:

```lisp
(list 1 #+(or) (this is not evaluated) 2)    ; => (1 2)
```

##### 2.1.3.2. Aligning Lisp Code

Code that you write sequentially stays aligned if you press Return, which indents the new line for you. When you edit code, you may
need to realign it: Tab indents the current line by the structure of the code (on an already indented line it completes the
symbol before the cursor), and Control-Meta-q re-indents the whole definition.

##### 2.1.3.3. Balancing Parentheses

When the cursor is on or just after a parenthesis, the editor highlights the one that matches it. Together with proper indentation
that tells you whether the parentheses are balanced: code that is wrongly aligned after Control-Meta-q is often a sign of an
unbalanced definition. In the Listener an unbalanced form simply continues on the next line, so you notice at once.

#### 2.1.4. Identifying Changed Code

The editor remembers the text of every definition when the file was read, when it was last saved and when it was last
compiled. Three pairs of commands find or visit what has changed, and compile it:

| Command | Action |
|---|---|
| `M-x list-changed-definitions` | list the definitions that changed since they were last compiled, in every Lisp buffer |
| `M-x edit-changed-definitions` | visit them one by one; Control-x ` goes to the next |
| `M-x compile-changed-definitions` | compile just those definitions |

Each has an `-of-buffer` form for the current buffer only. Give `C-u` for changes since the file was last saved, and `C-u C-u` for
changes since it was read. `C-x v =` shows the diff of the current file against the version in git, which is the way to
see exactly what you changed.

#### 2.1.5. Searching and Replacing

The list and edit commands above, and `M-x list-callers`, are the best ways to display and move to code you want to edit. To find
and replace text:

| Keys | Action |
|---|---|
| `C-s` `C-r` | incremental search forward and backward; again to find the next match, Return to stop, `C-g` to go back to where you started |
| `C-M-s` `C-M-r` | search for a regular expression |
| `M-%` | replace, asking about each match: `y` replaces, `n` skips, `!` replaces all the rest, `q` stops |
| `M-x occur` | list the lines that match, and step through them with Control-x ` |
| `M-x replace-string` | replace every match without asking |

A search ignores case unless what you type has an upper-case letter. While searching, `M-r` switches between plain text and a
regular expression. A match lies within one line.

#### 2.1.6. Moving Text

**Moving through text.** To move short distances use the commands for lines, words, expressions and screens, or click to move
the cursor. `M-<` and `M->` go to the start and end of the buffer, `C-v` and `M-v` to the next and previous screen, and `M-g g`
to a line. To go to another buffer use Control-x b; Control-x Control-b lists the buffers. Searching leaves a mark at your starting
place so that you can return.

**Killing and yanking.** When you need to repeat text you usually want to copy it rather than type it again. Commands that kill
text push it onto the kill ring; Control-y yanks the last kill, and Meta-y after it replaces the text just inserted with the
previous kill, again and again. To copy a function from one buffer to another:

* Put the cursor at its start and press Control-Meta-k (kill expression), or set the mark with Control-Space, move to the end
  and press Control-w. Press Control-y to put it back. Go to the other buffer and press Control-y again to insert a copy.
* Or set the mark and press Meta-w, which copies without killing, then move to the other buffer and yank.

Text killed or copied in the editor also goes to the system clipboard.

| Keys | Action |
|---|---|
| `C-k` | kill to the end of the line |
| `C-M-k` | kill the next expression |
| `C-SPC` | set the mark; the region is between mark and point |
| `C-w` `M-w` | kill and copy the region |
| `C-y` `M-y` | yank, then replace with an earlier kill |
| `C-x r k` `C-x r y` | kill and yank a rectangle |

**Files and buffers.** `C-x C-f` finds a file, reading it into a buffer if it is not already open, and `C-x b` switches between
the buffers you have. To copy the whole text of one file into another, mark it (`M-<`, `C-SPC`, `M->`), copy it with `M-w` and yank it
in the other buffer. `C-x C-s` saves, and the first save of a session keeps a numbered backup (`file.~1~`, the last three are kept).

#### 2.1.7. Keyboard Macros

Sometimes you need to do the same thing to several pieces of text. You can save keystrokes by recording the keys as a keyboard
macro. `C-x (` starts recording (the mode line shows `Def`), `C-x )` stops, and `C-x e` plays the macro back; each further `e`
plays it again, and `C-u 5 C-x e` plays it five times. `C-u 0 C-x e` repeats until a command fails, a search finds nothing, for
example, which is a handy way to edit every line of a file. `M-x name-last-kbd-macro` gives the macro a name so you can run it
with `M-x`.

#### 2.1.8. Editor Buffers in Multiple Views

When you move often between two buffers you may want to see both at once. A common use is to edit source code while looking at a
list of callers or changed definitions. An editor window can show several views, of one buffer or of different ones:

| Keys | Action |
|---|---|
| `C-x 2` `C-x 3` | split the view: one above the other, or side by side |
| `C-x o` | go to the next view (a click also selects a view) |
| `C-x 1` `C-x 0` | close the other views; close this view |
| `C-M-v` | scroll the other view |
| `C-x 4 b` `C-x 4 f` | switch buffer or find a file in the other view |

For example, after developing a program you collect a file of bug reports. Open the program in one view and the reports in
another, edit the program, and use `C-M-v` to scroll the reports as you correct each bug.

### 2.2. Finding Out About Existing Code

This section covers the tools for retrieving information about Lisp objects, symbols, variables, functions, methods and
pathnames, and for displaying and editing source code. When you write programs incrementally you need to find existing
definitions, argument lists and values. To keep a program modular you must know how new code should interact with earlier
modules. If you want to reuse parts of NeoGenera in your programs you often have to refer to its source code, and the source
is always there: `M-.` finds the definition of any function in the system. Many of the examples below use the Life program of
section 1.3, so load `examples/tutorial/life-1-basic.lisp` to follow them.

#### 2.2.1. Finding Out About Objects

`describe` displays information about an object in a form that depends on its type: for a symbol, its function, value,
properties and package; for a CLOS or flavor instance, its class and slots.

```lisp
(describe '*number-cells-on-axis*)
```

For a closer look use the Inspector, which shows the components of lists, vectors, structures, instances, hash tables,
functions, symbols, packages and classes. In the window system `:inspect expr` opens an Inspector window on the value of an
expression: click a component to descend into it, Backspace goes back, and `:set-entry N expression` changes a component. From
Lisp, `(inspect object)` works in both Listeners. Try `:inspect *game-board*` to look at the board as data. Everything printed in the window Listener is a presentation, so a right click on any result offers
*Inspect* among its actions.

#### 2.2.2. Finding Out About Symbols

To find out which symbols have a given string in their names use `apropos`:

```lisp
(apropos "GAME-BOARD")
```

lists the symbols whose names contain the string, each marked as a function, variable or class. In the window system
`:apropos-window text` shows them in a browser window with each symbol clickable, and `:show packages` lists the packages
(`:browse-packages` browses them). The documentation system also searches the text of documentation strings and manuals:
`:search-doc game board`. When you know the symbol, `:doc name`, or `(documentation 'name 'function)` or `'variable`, shows
its documentation.

#### 2.2.3. Finding Out About Variables

`describe` of a variable shows its value, its documentation string and where it is defined. To see who uses it, `who-references`
and `who-sets` give the functions that read it and the functions that assign it:

```lisp
(who-references '*generation*)    ; => (DISPLAY-GAME-BOARD STEP-GENERATION)
(who-sets '*generation*)          ; => (PLAY-LIFE-GAME STEP-GENERATION)
```

In the window system the commands are `:who-references` and `:who-sets`, which show the answers in a window of clickable names.

#### 2.2.4. Finding Out About Lisp Functions

You have already met several of the tools: `M-.` edits a definition, Control-c Control-a shows the arguments, `:doc` and Control-c
Control-d show the documentation, and `who-calls` finds the callers. Together with the following, they answer most questions about
a function.

**Finding the arguments:** `(arglist-string 'step-generation)` returns `"(step-generation &optional (generations 1))"`.

**Finding the callers and the callees.** `(who-calls 'display-game-board)` returns `(PLAY-LIFE-GAME STEP-GENERATION)`, and
`(callees 'step-generation)` returns the functions that `step-generation` calls: here `calculate-next-board` and
`display-game-board`. Together they let you trace the structure of a program in either direction without reading it. `:who-calls`
and `:callees` show them in windows in which each name is clickable.

**Finding the definition.** `(definition-locations 'step-generation)` returns the file and offset of the definition, which is
what `M-.` uses. `:edit step-generation` goes there.

**Finding the code that the compiler produced.** `(disassemble 'step-generation)` lists the bytecode of the compiled function.
NeoGenera compiles every form, so this works for anything you have defined; see [The Bytecode Assembler](topic:bytecode-manual).

#### 2.2.5. Finding Out About Methods and Classes

For CLOS classes and flavors, `:browse-class life` in the window system shows a class with its superclasses, slots and methods.
For flavors, `(operation-handled-p instance :step)` asks whether an object
understands a message, and `(get-handler-for instance :step)` returns the function that handles it. See [Flavors](topic:flavors-manual).

#### 2.2.6. Finding Out About Pathnames

`(probe-file "life.lisp")` returns the full pathname of a file that exists, or nil. `(directory "examples/tutorial/*.lisp")`
returns the pathnames that match a wildcard, and `(pathname-name p)`, `(pathname-type p)` and `(pathname-directory p)` take one
apart. In the window system, `:files` (F9, then `F`) opens a file browser that lists a directory with sizes and dates and
previews the file under the cursor; `v` views a file, `e` edits it, and `c` copies its path to the Listener. In the editor
`C-x d` opens Dired, the directory editor. For logical pathnames, see section 1.6.

### 2.3. Compiling and Evaluating Lisp

NeoGenera compiles every form to bytecode before it runs; there is no separate interpreter for the code you type. So the
choice is not between compiling and interpreting but between *what* you compile and *when*.

#### 2.3.1. Compiling Lisp Code

| What | How |
|---|---|
| a definition | Control-c Control-c in the editor with the cursor in it |
| all the definitions you changed | `M-x compile-changed-definitions` |
| a file, to a `.nfasl` file | `(compile-file "life.lisp")` |
| the files of a system | `(compile-system 'life)` or `:compile system life` |

`compile-file` writes `life.nfasl` beside the source and returns its name; `(load "life.nfasl")` loads it. Loading a compiled file
is faster than loading the source.

Unlike the Genera compiler, the NeoGenera compiler does not keep a database of warnings, and it does not warn about calls to
undefined functions or calls with the wrong number of arguments. Such mistakes show up when the code runs, as an error in the
debugger with the offending call in the backtrace (section 2.4). You can look for them before you run: `(who-calls 'name)` finds the
callers of a function you renamed or removed, and `M-x list-callers` does the same in the editor. The test suite is the safety net:
`(deftest name ...)` defines a test and `(run-tests)` or `:run-tests` runs them.

```lisp
(compile-file "examples/tutorial/life-1-basic.lisp")  ; => #P"examples/tutorial/life-1-basic.nfasl"
(load "examples/tutorial/life-1-basic.nfasl")
```

#### 2.3.2. Evaluating Lisp Code

You do not have to compile a whole buffer to try something. In the editor:

| Keys | Action |
|---|---|
| `C-x C-e` | evaluate the expression before the cursor and show its value in the echo area |
| `C-M-x` or `C-c C-c` | evaluate (and so compile) the definition at the cursor |
| `C-c RET` | macroexpand the expression after the cursor once; `C-c M-RET` expands until the head is not a macro |

In the Listener, type a form and press Return. A form evaluated in the editor is evaluated in the package its file selects,
and output goes to the Listener. If the form is a definition, the new definition replaces the old one at once, and every function
that calls it by name uses the new one: that is how you fix a bug in the middle of a running program.

### 2.4. Debugging Lisp Programs

NeoGenera has an interactive debugger like Genera's: an error stops where it happened, and you look around, fix the code, and
carry on.

#### 2.4.1. Compiler Warnings

See section 2.3.1: NeoGenera does not collect compiler warnings, so there is nothing to edit or list. Errors are reported when
the code runs.

#### 2.4.2. Overview of Using the Debugger

Call `play-life-game` with something that is not a number:

```lisp
(step-generation 'a)
```

The Listener enters the debugger. It shows the error, the restarts, and the top of the backtrace:

```
Error: The value A is not of type NUMBER
  [Condition of type SIMPLE-TYPE-ERROR]
Restarts:
  0: [ABORT] Return to the Listener top level
Backtrace (innermost first; :BT for more, :HELP for commands):
  0: (STEP-GENERATION A)
  ...
debug 1>
```

The prompt becomes `debug 1>`. You are in a Listener in which forms are evaluated in the environment of the error.
The commands are the same in both Listeners:

| Command | Action |
|---|---|
| a number | invoke that restart (in the window Listener you can click it); `1 42` passes a value to a restart that wants one |
| `:bt` | show more of the backtrace |
| `:frame N` | select frame N and show its arguments (`*frame-args*` holds them) |
| `:abort` | return to the previous level (to the top level from the first) |
| `:continue` | invoke the continue restart, where there is one |
| `:edit` | (line-mode Listener) edit the definition of the selected function; in the window Listener right-click a frame for *Edit definition* |

A frame can also be returned from or run again. After `:frame N`, `:return FORM` makes the frame return the values of FORM to its
caller, and `:retry` runs it again from the start with its arguments as they are now (in the window Listener: `:Return From Frame N
FORM` and `:Retry Frame N`, or right-click *Retry this frame*). The frames above it are unwound, their `unwind-protect`
cleanups run and their special bindings are undone. `(break "message")` enters the debugger from your own code, with a *Return from
BREAK* restart, which is the way to stop a program at a place you choose.

A typical session fixes a bug without losing your place. Here is a version of `count-dinucleotide` from chapter 3 with an
off-by-one error in the loop:

```lisp
(defun count-dinucleotide (pair string &key (start 0) (end (length string)))
  (let ((n 0))
    (do ((i start (+ i 1)))
        ((>= i end) n)                             ; wrong: should stop one early
      (when (and (char= (char string i) (char pair 0))
                 (char= (char string (+ i 1)) (char pair 1)))
        (incf n)))))

(count-dinucleotide "CG" "ACGCG")                  ; => 2, looks fine
(count-dinucleotide "CG" "ACGC")                   ; error
```

```
Error: Index 4 out of bounds for string of length 4
Backtrace (innermost first; :BT for more, :HELP for commands):
  0: (COUNT-DINUCLEOTIDE "CG" "ACGC" NIL)
  ...
debug 1> :frame 0
  0: (COUNT-DINUCLEOTIDE "CG" "ACGC" NIL)
       arg 0 = "CG"
       arg 1 = "ACGC"
       arg 2 = NIL
```

The bug shows itself when the string ends in `C`: the loop looks at the character after the last one. The first call hid it,
because it ended in a `G` and the `and` stopped early. Fix the definition (in the editor, press Control-c Control-c on it; or
type the corrected `defun` at the debug prompt), then give `:retry`, or `:abort` and call the function again.

#### 2.4.3. Using the Window Debugger

In the window system the debugger runs in the Listener window, and what it prints is a set of presentations: click a restart to invoke
it, click a frame to see its arguments, and right-click a frame for a menu with *Edit definition*, *Retry this frame* and so on.
Test failures are presentations too: `:run-tests` prints each failure and clicking it opens the editor at the test. See
[Developer Tools](topic:tools-manual).

#### 2.4.4. Commenting Out Code

When you suspect a piece of code, you can take it out of play without deleting it. `#+(or)` before an expression (section 2.1.3.1)
makes the reader skip the whole expression. For a region of several definitions, put `#+(or)` before each, or use `#|` ... `|#`,
which the reader treats as one comment. The editor's Lisp mode works on the structure of the code, so it may not treat the inside of
`#|` ... `|#` as a comment when it matches parentheses and indents; prefer `#+(or)`, which both the reader and the editor see as code.

#### 2.4.5. Tracing and Stepping

**Tracing.** [trace](fn:trace) wraps a function to print its arguments and values each time it is called; [untrace](fn:untrace)
removes the wrapper. In the window system, `:trace fn` does the same, and a right click on a function name offers *Trace*. Here
is the CpG ratio of chapter 3 traced:

```lisp
(trace cpg-ratio count-base)
(cpg-ratio "CGCG")
```

```
0: (CPG-RATIO "CGCG")
  1: (COUNT-BASE #\C "CGCG" :START 0 :END 4)
  1: COUNT-BASE returned 2
  1: (COUNT-BASE #\G "CGCG" :START 0 :END 4)
  1: COUNT-BASE returned 2
0: CPG-RATIO returned 2
```

The indentation shows the nesting of the calls. `(untrace)` with no arguments removes every trace.

**Advice.** To add behaviour around a function without editing its definition, as in Genera, use `advise`:

```lisp
(advise step-generation :before note nil (format t "~&about to step ~S~%" arglist))
(step-generation 1)       ; prints "about to step (1)" first
(unadvise step-generation)
```

In `:before` advice `arglist` is the list of arguments, and changing it changes what the function receives. `:after` advice sees `values`;
`:around` advice calls `:do-it`. See [Developer Tools](topic:tools-manual). Advice and `trace` can be combined in any order.

**Stepping.** [step](fn:step) evaluates a form and pauses at every function call:

```lisp
(step (step-generation 1))
```

```
Step: (STEP-GENERATION 1)
  [s]tep into  [n]ext (step over)  [c]ontinue  [q]uit >
```

Press `s` to step into a function whose source is known, `n` to run it as a unit, `c` to continue without stopping, and `q`
to quit. Functions you defined keep their source, so you can step into them; built-in functions are always called as a unit. `:step-trace
expr` prints every call and result without stopping.

#### 2.4.6. Using Breakpoints

Genera lets you set a breakpoint on any function from the editor. NeoGenera has no breakpoint command; the equivalents are:

* `(break "message")` placed in the code enters the debugger there, and the *Return from BREAK* restart carries on;
* `(trace fn)` shows every call without stopping;
* `(advise fn :before stop nil (break "calling ~S" arglist))` enters the debugger before each call of a function you do not want to
  edit (give `:continue` to go on), and `(unadvise fn)` removes it.

The third is the closest to a breakpoint: it needs no change to the source, so you cannot forget to take it out of the file.

#### 2.4.7. Macro Expansion

When a macro does not do what you meant, look at what it expands into. In the editor, put the cursor before the form and press
Control-c Return to expand it once, or Control-c Meta-Return to expand until the head is no longer a macro. In the Listener,
`(macroexpand-1 form)` and `(macroexpand form)` do the same:

```lisp
(macroexpand-1 '(do-over-board (x y) (print x)))
;; => (DO ((Y 1 (+ 1 Y))) ((> Y *NUMBER-CELLS-ON-AXIS*)) (DO ((X 1 (+ 1 X))) ((> X *NUMBER-CELLS-ON-AXIS*)) (PRINT X)))
```

#### 2.4.8. Using the Inspector

The Inspector, described in section 2.2.1, is also the best way to examine the data of a program that has stopped. In the debugger,
forms you type are evaluated in the frame's environment and you can give `(inspect x)` on any value in it. A program that has
produced a wrong result can be examined the same way: `:inspect *game-board*` shows the board of the last game, and the
statistical profiler (`:profile expr`, or [with-profiling](fn:with-profiling) and `profile-report`) shows where the time goes, which is
the tool for the question "why is this slow?" rather than "why is this wrong?".

## 3. A Second Program: Finding CpG Islands in DNA

The techniques of chapters 1 and 2 apply to any program. This chapter develops one that has nothing to do with games, to show the
same cycle of editing, trying, testing and debugging on a bioinformatics task, and to show how a program of your own uses NeoGenera's
bioinformatics tools (see [Bioinformatics](topic:bio-manual)). The finished program is in `examples/tutorial/cpg-islands.lisp`.

### 3.1. The Problem

In vertebrate genomes the dinucleotide CG (a C followed by a G, written CpG) is much rarer than the frequencies of C and of G
would predict, because methylated cytosines mutate. It is not rare in **CpG islands**, stretches of a few hundred bases near
the starts of many genes, which are rich in G and C and in which CG occurs about as often as chance would give. A simple
definition of an island: a window of the sequence whose GC fraction is at least 0.5 and whose *observed/expected CpG ratio*,

    (number of CG × length of the window) / (number of C × number of G),

is at least 0.6. We will slide a window along a sequence, test each position, and merge overlapping windows into islands.

### 3.2. Building It From the Bottom

Develop from the bottom, as in chapter 1, trying each function in the Listener as soon as it is written. First, counting:

```lisp
(defun count-base (base string &key (start 0) (end (length string)))
  "How many times the character BASE occurs in STRING between START and END."
  (count base string :start start :end end))

(defun count-dinucleotide (pair string &key (start 0) (end (length string)))
  "How many times the two-letter PAIR occurs in STRING between START and END."
  (let ((n 0))
    (do ((i start (+ i 1)))
        ((>= (+ i 1) end) n)
      (when (and (char= (char string i) (char pair 0))
                 (char= (char string (+ i 1)) (char pair 1)))
        (incf n)))))
```

```lisp
(count-dinucleotide "CG" "ACGCG")    ; => 2
(count-base #\C "ACGCG")             ; => 2
```

(These are the corrected versions: section 2.4.2 shows what happens with the loop bound `(>= i end)`.) Then the two measures of a
window:

```lisp
(defun cpg-ratio (string &key (start 0) (end (length string)))
  "The observed/expected CpG ratio of STRING between START and END (0 if there is no C or no G)."
  (let ((c (count-base #\C string :start start :end end))
        (g (count-base #\G string :start start :end end)))
    (if (or (= c 0) (= g 0))
        0
        (/ (* (count-dinucleotide "CG" string :start start :end end) (- end start))
           (* c g)))))

(defun gc-fraction (string &key (start 0) (end (length string)))
  "The fraction of the residues of STRING between START and END that are G or C."
  (if (= start end)
      0
      (/ (+ (count-base #\G string :start start :end end)
            (count-base #\C string :start start :end end))
         (- end start))))
```

```lisp
(cpg-ratio "CGCGCGCG")     ; => 2
(cpg-ratio "CCCC")         ; => 0, no G
(gc-fraction "ATGC")       ; => 1/2
```

Because integer division is exact in NeoGenera, `gc-fraction` returns a ratio, `1/2`, and the comparison with 0.5 below is exact
too. The existing `gc-content` of the bioinformatics tools returns a float; `(gc-content "ATGC")` is `0.5`, which is a useful check of
your own function. (`(gc-windows sequence 100 100)` computes the GC fraction of consecutive windows and is another.)

Note the habit shown in the code: every function takes `:start` and `:end`, so the scanner can examine a window of a long sequence
without copying it with `subseq`.

### 3.3. The Scanner

```lisp
(defun island-candidate-p (string start end min-gc min-ratio)
  (and (>= (gc-fraction string :start start :end end) min-gc)
       (>= (cpg-ratio string :start start :end end) min-ratio)))

(defun scan-cpg-islands (string &key (window 100) (step 10) (min-gc 0.5) (min-ratio 0.6))
  "Scan STRING (upper case DNA) with a window of WINDOW residues advancing by STEP, and return
the CpG islands as a list of (start . end) pairs, zero-based and half-open, with overlapping
windows merged."
  (let ((islands '()))
    (do ((start 0 (+ start step)))
        ((> (+ start window) (length string)))
      (let ((end (+ start window)))
        (when (island-candidate-p string start end min-gc min-ratio)
          (if (and islands (<= start (cdr (car islands))))
              (setf (cdr (car islands)) end)          ; overlaps the previous island: extend it
              (push (cons start end) islands)))))
    (nreverse islands)))
```

To try it we need a sequence with a known answer. `make-test-sequence` builds 300 bases of `A`, then 200 bases of `CGCG...`, then
300 of `T`:

```lisp
(length (make-test-sequence))                     ; => 800
(scan-cpg-islands (make-test-sequence))           ; => ((250 . 550))
```

One island, which is right; but the true island is bases 300 to 500, and the answer is wider by 50 on each side. The reason is the
window: a window that begins at 250 holds fifty `A`s and fifty bases of island, which is just enough GC. The window size limits how
sharply the scanner finds an edge. A narrower window, or a higher threshold, sharpens it:

```lisp
(scan-cpg-islands (make-test-sequence) :window 50 :step 10)     ; => ((280 . 520))
(scan-cpg-islands (make-test-sequence) :min-gc 0.7)             ; => ((270 . 530))
```

This is a good moment to write that down as a test. `deftest` defines a test, `is-equal` and `is` are its checks, and `run-tests`
runs them:

```lisp
(deftest cpg-ratio-basics
  (is-equal 2 (cpg-ratio "CGCGCGCG"))
  (is-equal 0 (cpg-ratio "AAAA"))
  (is-equal 0 (cpg-ratio "CCCC")))

(run-tests)          ; prints  1 tests, 3 checks, 0 failures
```

The tests that the NeoGenera suite runs for this program are in `tests/lisp/tutorial-tests.lisp`.

### 3.4. Using the Bioinformatics Objects and a Command

Real sequences come from files, as `bioseq` objects, so let the scanner accept either a string or a sequence:

```lisp
(defun scan-sequence-for-cpg-islands (sequence &rest keys)
  "Like SCAN-CPG-ISLANDS, for a bioseq or a string."
  (apply #'scan-cpg-islands
         (string-upcase (if (stringp sequence) sequence (bioseq-residues sequence)))
         keys))

(scan-sequence-for-cpg-islands (make-bioseq (make-test-sequence) :id "demo"))    ; => ((250 . 550))
```

With [read-fasta](fn:read-fasta) a whole file becomes a list of `bioseq` objects, and `(mapcar #'scan-sequence-for-cpg-islands
(read-fasta "genome.fa"))` scans every record. And as in section 1.4.2, a command makes the program usable without writing any Lisp:

```lisp
(define-command (find-cpg-islands :documentation "Find CpG islands in a DNA sequence given as a string")
    ((sequence string :prompt "DNA sequence"))
  (let ((islands (scan-sequence-for-cpg-islands sequence)))
    (if islands
        (dolist (i islands)
          (format t "~&CpG island ~D-~D (~D bases)~%" (car i) (cdr i) (- (cdr i) (car i))))
        (format t "~&No CpG islands found.~%"))
    (length islands)))
```

```
:Find CpG Islands ATATATATAT
No CpG islands found.
```

Notice that the command is called `find-cpg-islands` and not `scan-cpg-islands`: a command and a function with the same name would
work, but the next person to read the code would have to wonder which was meant.

### 3.5. Where to Go From Here

The same steps carry a program of any size from an idea to something other people can use. Put the finished files in a system as in
section 1.6, with a patches directory for fixes. Give it a window if the result is something to look at, as section 1.5 does for Life; the
bioinformatics viewers (`show-sequence`, `show-features`) show what a window of clickable residues can be. And use the debugging tools of section 2.4 as you go, not only when something has broken: tracing `cpg-ratio` on a
short window, as in section 2.4.5, is the quickest way to check that the arithmetic is what you meant.

## Differences from Genera

NeoGenera is modelled on Genera, but it is a program running in a terminal, not a Lisp Machine. The tools correspond, though not
always one for one.

| Genera | NeoGenera |
|---|---|
| Lisp Listener with `Command:` prompt and command-preferred mode | Listener with a `CL-USER>` prompt; a line that begins with a colon is a command, anything else is a form |
| SELECT key, then a letter | F9, then a letter; `define-select-activity` adds more |
| Zmacs | the editor: Emacs keys, `C-x C-f`, `C-x C-s`, `M-x name` for commands |
| `m-.`, `c-sh-A`, `c-sh-D`, `c-sh-M` | `M-.`, `C-c C-a`, `C-c C-d`, `C-c RET` |
| `c-sh-C`, `Compile Buffer`, `Compile Changed Definitions` | `C-c C-c`, saving and `(load ...)`, `M-x compile-changed-definitions` |
| `Show Candidates`, Document Examiner | `:doc`, `:search-doc`, `:show candidates`; see [The Documentation System](topic:documentation-system) |
| file attribute list (`-*- Package: ... -*-`) | none: `(in-package ...)` in the file, and the mode from the file suffix |
| Compiler Warnings database, `Edit Compiler Warnings` | none: errors are reported when code runs; use `who-calls` and tests |
| Set Breakpoint | none: `(break)`, `trace` and `advise` |
| `cp:define-command` with presentation-type arguments | `define-command` with `(var type :prompt ... :default ...)` arguments |
| `dw:define-program-framework`, panes, configurations | classes: `window` and the ready-made `game-window`, `define-game`, `define-select-activity` |
| `defflavor`, `defmethod (flavor message)`, `send` | the same, as a layer over CLOS ([Flavors](topic:flavors-manual)) |
| `graphics:with-room-for-graphics`, `graphics:draw-rectangle` | `make-image`, `image-fill-rect`, `draw-image` |
| `fs:set-logical-pathname-host`, `SYS:SITE;...translations` files | `(setf (logical-pathname-translations host) ...)`, usually in your init file |
| `defsystem`, patch files | `defsystem`, `make-patch`, `load-patches` ([Developer Tools](topic:tools-manual)) |
| Display Debugger | the debugger of the Listener, with clickable restarts and frames in the window system |
| Trace menu, `Step`, `advise` | `trace`, `step`, `advise` (and `:trace`, `:step-trace` in the window system) |
| distribution tapes | copy the system's directory, or `save-world` |

Genera features not mentioned in this tutorial (window layouts, Converse, hardcopy, the status line's GC and process bars) are not in
NeoGenera yet.
