# The ZIL Tool Kit

ZIL, the *Zork Implementation Language*, is the language Infocom wrote its adventure games in during the 1980s. It is a
dialect of MDL, the Lisp of MIT's Dynamic Modeling group: programs are written in angle brackets (`<TELL "Hello" CR>`),
lists in parentheses, and a game's source mixes two languages. At the top level MDL runs as the game is read, and it can
define macros, compute tables and generate code. The `ROUTINE`s are the game itself, and Infocom compiled them to
bytecode for the Z-machine, an imaginary computer with interpreters for every home computer of the time.

The ZIL Tool Kit does not make Z-machine bytecode. It reads a game the way ZILF (the modern ZIL compiler) does,
running the MDL and collecting the routines, objects, vocabulary and syntax. It lays out the game's memory as a
Z-machine would have it, with objects, properties, tables and a dictionary in the standard formats. Then it
**translates each routine into Lisp** and compiles it. The game runs as ordinary compiled Lisp over that memory. Games
written for ZILF and its library run unchanged, and they run fast. Compiling a game with the full library takes
under a second.

The Tool Kit has these parts:

* an **MDL** reader and evaluator: atoms and oblists, `FUNCTION`/`DEFINE`/`DEFMAC` with the `"OPT"`, `"AUX"`, `"ARGS"`
  and `"TUPLE"` parameters, activations (`PROG`, `REPEAT`, `RETURN`, `AGAIN`), segments (`!.X`), `MAPF`/`MAPR`,
  `DEFSTRUCT`, `NEWTYPE`/`CHTYPE`, `%` read-time evaluation and the rest of what ZILF's library needs;
* the **ZIL definitions**: `ROUTINE`, `OBJECT`/`ROOM`, `GLOBAL`, `CONSTANT`, `PROPDEF`, `SYNTAX`, `SYNONYM`, `BUZZ`,
  `DIRECTIONS`, `TABLE` and its relatives, `VERSION?`, `IFFLAG` and the compilation flags, `INSERT-FILE` and the
  definition-replacing forms;
* the **translator** from routines to Lisp and the **linker** that lays out memory;
* a **Z-machine run time**: objects, properties, attributes, tables, text encoding, `READ` and `LEX`, the status line,
  the upper window, `RANDOM`, and `SAVE`, `RESTORE`, `RESTART` and `UNDO`;
* the **ZILF library** (zillib), built in: its parser, verbs, scope, orphaning, pronouns, scoring and status line;
* the Listener commands, the package `ZIL`, and **ZIL mode** in the editor (`.zil`, `.mud`).

## Playing a game

`examples/zil/lighthouse.zil` is a short game written for the Tool Kit. In the Listener:

```text
:Play ZIL Game examples/zil/lighthouse.zil

The keeper's cough wakes you. The light is out, and a storm is coming.

The Lighthouse
A short evening's work in ZIL
Release 1 / Serial number 261206 / 0.9

Keeper's Cottage
A low room smelling of tar and woodsmoke. ...

> open dresser
You open the dresser.
In the dresser is a box of matches.
```

From then on the lines you type go to the game, until it ends or you type `quit`. `:Play ZIL Game` with no file plays
the game compiled last again. `:Compile ZIL Game file` only compiles a game and reports its size.
`:Show ZIL Status Line on` prints a version 3 game's status line (room, score and moves) before each prompt.

ZILF's own examples run too. With ZILF's `examples` folder in `~/zilf/examples`:

```text
:Play ZIL Game ~/zilf/examples/zorkish.zil
:Play ZIL Game ~/zilf/examples/advent.zil
```

(`advent.zil` includes `hints.zil`, which must be in the same folder.)

### Saving, restoring, undoing

`save` and `restore` ask for a file name. The default is the game's name with type `.zsav`, in the current
directory, or in `*zil-save-directory*` when that is set. `restart` starts again. `undo` takes back the last turn in
games for version 5 and later; zillib offers it only there, as the Z-machine did.

These work differently from a Z-machine interpreter. A saved game does not hold the machine's memory. It holds the
lines you typed and the seed of the game's random numbers. The run time keeps its own random number generator, so a
game given the same seed and the same input always does the same thing. To restore, it plays the game again quietly
from the start, up to the `SAVE` that made the file, and that `SAVE` then returns "restored". `UNDO` works the same way
using the last `ISAVE`. A saved file is a short text file, and it works with any later build of the same game whose
behaviour up to that point is unchanged.

## Writing a game

A game is a `.zil` file that names its Z-machine version, includes the library, and defines a routine `GO`:

```zil
<VERSION XZIP>                  ;"version 5: ZIP is 3, EZIP 4, XZIP 5"
<CONSTANT RELEASEID 1>
<INSERT-FILE "parser">          ;"the ZILF library, built in"

<CONSTANT GAME-BANNER "The Lighthouse|A short evening's work in ZIL">

<ROOM COTTAGE
    (IN ROOMS)
    (DESC "Keeper's Cottage")
    (FLAGS LIGHTBIT)
    (EAST TO YARD)
    (ACTION COTTAGE-F)>

<ROUTINE COTTAGE-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "A low room smelling of tar and woodsmoke." CR>)>>

<ROUTINE GO ()
    <SETG HERE ,COTTAGE>
    <MOVE ,PLAYER ,HERE>
    <V-LOOK>
    <MAIN-LOOP>>
```

`INSERT-FILE` looks for the file beside the game first, then in the built-in library. A game can therefore use its own
changed copy of any library file. `DEFAULT-DEFINITION` and `REPLACE-DEFINITION` replace single library routines.
*Learning ZIL* (Steven Meretzky's Infocom manual) and the ZILF manual describe the language. The library's source,
in `lisp/zil/zillib/`, is the reference for its verbs, flags and messages.

### What runs

All of ZIL's operations that make sense without a Z-machine are supported, across versions 3, 4 and 5; versions 6, 7
and 8 are treated as 5. Routines are Lisp functions, so a routine's address is a handle (`APPLY`, `ACTION` properties,
tables of routines all work). Strings are handles too, and `PRINT` of one prints it. Everything in memory has the
layout the library and the Z-machine standard expect. That covers objects and their property tables, tables made with
`TABLE`, `ITABLE`, `LTABLE` and the rest, the dictionary, the `VERBS`/`ACTIONS`/`PREACTIONS` tables, `LEXV` buffers
and the header (`LOWCORE`). So code that reads them byte by byte works.

Not supported: graphics, sound and mouse operations (they do nothing), fonts and colours (ignored), and anything that
reads the Z-machine's code itself. The Tool Kit cannot write a story file for another interpreter; use ZILF for that.

### Errors

An error while the game is read or translated is a `zil-error`. It names the file, the line and, during translation,
the routine:

```text
ZIL error: NO-SUCH-THING is not a routine or a ZIL operation (in routine GO) (game.zil line 12)
```

An error while the game runs, such as division by zero or an address outside memory, stops the game. It prints the
routine where it happened:

```text
ZIL error in COPY-TABLE-B: the address 38912 is outside the game's memory
```

## MDL at the Listener

`:ZIL Eval <form>` evaluates MDL in the Tool Kit's world and prints the value:

```text
:ZIL Eval <DEFINE SQ (X) <* .X .X>>
SQ
:ZIL Eval <MAPF ,LIST ,SQ '(1 2 3)>
(1 4 9)
```

Definitions stay until the next game is compiled or `:Reset ZIL`. Compiling a game starts from a fresh world, so games
never see each other's definitions.

## ZIL from Lisp

| Call | What it does |
|---|---|
| `(zil:compile-file "game.zil")` | reads, translates and links a game; returns it (a `zmachine`) |
| `(zil:compile-string text)` | the same for source text |
| `(zil:play game &key input seed status)` | plays a game (or a file); `input` is a list of lines, a stream or a function |
| `(zil:run-string text lines)` | compiles `text`, plays it with `lines`, and returns what it printed |
| `(zil:eval-string "<+ 1 2>")` | evaluates MDL and returns the printed value |
| `(zil:reset)` | forgets all definitions |
| `(zil:read-saved-game file)`, `(zil:write-saved-game file data)` | saved games |
| `(zil:last-game)` | the game compiled most recently |

```lisp
(zil:play "examples/zil/lighthouse.zil"
          :input '("open dresser" "take matches" "inventory" "quit" "y") :seed 1)
```

A `.zil` file can be a component of a system. Loading the system compiles the game, which becomes `(zil:last-game)`.

## ZIL mode

Files of type `.zil` and `.mud` open in ZIL mode. It colours comments (`;` and the object after it; a `;"..."` comment
may run over several lines), strings, operations, names being defined, characters and numbers. It indents in ZILF's
style. A form's later arguments line up under its first, so `COND` clauses and `TELL` arguments line up. Defining
and looping forms such as `ROUTINE`, `PROG`, `REPEAT`, `DO` and `OBJECT` indent their body four columns from the `<`.
A list's elements line up under its first element.

| Key | Command |
|---|---|
| `TAB` | indent the line (or every line of the region) |
| `C-j` | end the line and indent the next |
| `C-c C-c` | compile the game in the buffer (its file, saved first) |
| `C-c C-p` | compile it and play it in the Listener |
| `C-c C-e` | evaluate the region as MDL, or the top-level form around the cursor |
| `C-M-a`, `C-M-e` | the start and end of the top-level form |

## How it works

Reading a game runs it as MDL. `ROUTINE`, `OBJECT`, `SYNTAX` and the rest record definitions in a game model. The
library's `PROPSPEC`s and pre-compile hooks run as ZILF runs them. Building the game then goes through these steps:

1. **Numbering.** Globals, routines, objects (in ZILF's order), flags, properties (counting down from the top, as ZILF
   does), actions and the parts of speech of each word are numbered.
2. **Translation.** Each routine becomes a Lisp `lambda`. Locals become Lisp variables, `COND`/`AND`/`OR` become Lisp
   conditionals, and `PROG`/`REPEAT`/`DO`/`MAP-CONTENTS` become blocks and loops. Each operation becomes a call into
   the run time: `<FSET? ,LAMP ,ONBIT>` becomes `(zm-fset-p lamp onbit)`. A value that depends on the layout, such as
   an object's number or a table's address, is left as a placeholder.
3. **Layout.** Memory is laid out twice. The first pass finds every address and the second writes the bytes: the
   header, object table, property tables, tables, dictionary and syntax tables.
4. **Linking.** The placeholders are replaced by numbers, and the routines are compiled by the Lisp compiler.

The result is a `zmachine` holding the memory image, the globals and a vector of compiled routines. Each run starts
from a fresh copy of the memory.

The library is ZILF's zillib (version 0.9), included under its BSD-style licence (`lisp/zil/zillib/LICENSE.txt`).
