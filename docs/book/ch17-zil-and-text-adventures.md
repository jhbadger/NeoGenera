# ZIL and Interactive Fiction

*In this chapter you will learn what ZIL is and how the ZIL Tool Kit runs it: you will play a game, save it, restore it and undo moves; you will read the ZIL/MDL language well enough to follow a game's source; and you will write a complete small adventure of your own, test it with scripted input, and drive it from Lisp. All transcripts are real output from the Tool Kit, run headless with scripted input.*

## The language of the Infocom adventures

In the early 1980s a company called Infocom sold text adventures (*Zork*, *Planetfall*, *The Hitchhiker's Guide to the Galaxy*) that understood English sentences rather than two-word commands. They were written in **ZIL**, the *Zork Implementation Language*. ZIL is a dialect of MDL, the Lisp of the MIT Dynamic Modeling group, and that explains its look: programs are written in angle brackets, `<TELL "Hello" CR>`, rather than round ones.

A game's source is really two languages in one file. At the top level, **MDL** runs while the source is read: it can define macros, compute tables, loop and generate code. The **ROUTINEs** are the game itself, the code that runs when you play; Infocom compiled them to bytecode for the **Z-machine**, an imaginary computer with interpreters for every home computer of the time. That is why Infocom games ran on machines from the Apple II to the Commodore 64 from a single story file.

NeoGenera's ZIL Tool Kit takes a different route to the same destination. It does not make Z-machine bytecode. Instead it:

1. reads the game as MDL, the way ZILF (the modern ZIL compiler) does, collecting routines, objects, vocabulary and syntax;
2. lays out the game's memory exactly as a Z-machine would hold it (objects, properties, tables, a dictionary in the standard formats);
3. **translates each routine into Lisp** and compiles it with the system's Lisp compiler.

The game then runs as ordinary compiled Lisp over that memory image. Because the memory layout is the standard one, the real ZILF library, *zillib* (its parser, verbs, scope rules, pronouns, scoring and status line), is built in and runs unchanged. A whole game with the full library compiles in under a second. The Tool Kit cannot write a story file for a third-party interpreter, since there is no Z-code output. For that, use ZILF itself.

> **Note** ZIL is a very different language from the rest of this book. It has no static types, a handful of data structures (tables, objects, globals), 16-bit signed arithmetic and a strong sense of its own domain. If Lisp feels familiar, MDL will: the forms in angle brackets are function calls, and `COND`, `PROG`, `REPEAT` and `MAPF` do what you would expect.

## Playing a game

The Tool Kit ships with a short game, `examples/zil/lighthouse.zil`. In the Listener:

```text
:Play ZIL Game examples/zil/lighthouse.zil

The keeper's cough wakes you. The light is out, and a storm is coming.

The Lighthouse
A short evening's work in ZIL
Release 1 / Serial number 261216 / 0.9

Keeper's Cottage
A low room smelling of tar and woodsmoke. The keeper sleeps fitfully by the stove,
wrapped in blankets. A battered dresser stands against the wall. The door east
opens onto the yard.

> open dresser
You open the dresser.
In the dresser is a box of matches.
```

From then on, the lines you type go to the game, until it ends or you type `quit`. `:Play ZIL Game` with no file plays the most recently compiled game again. `:Compile ZIL Game file` compiles a game and reports its size without playing it:

```text
:Compile ZIL Game examples/zil/lighthouse.zil
lighthouse: version 5, 273 routines, 19 objects, 8077 bytes
```

(The size line for your own game will differ.) For a game written for the older version 3 of the Z-machine, `:Show ZIL Status Line on` prints the status line (room, score and moves) before each prompt, as the interpreter's top line used to show it.

Here is the lighthouse game played through from Lisp with scripted input, which is how all the transcripts in this chapter are made. This is `examples/22-zil.lisp`, whose first lines compile the game and report on it:

```lisp
(defvar *game* (zil:compile-file "examples/zil/lighthouse.zil"))
(zil:play *game* :seed 1
          :input '("examine keeper" "open dresser" "take matches" "east" "north" "take can"
                   "south" "east" "up" "undo" "up" "fill lamp" "light lamp"))
```

```text
> take matches
You reach into the dresser and take the box of matches.

[Your score has gone up by 5 points.]

> east
Windswept Yard
Grass flattened by the wind runs to the cliff edge. The cottage is west, a tarred shed
north, and the white tower of the lighthouse rises to the east.
Far out on the grey water, a ship's lights are moving toward the rocks.

...

> up
Lamp Room
Glass on every side and the storm beyond it. In the middle stands the great lamp in its brass cage.

> undo
Previous turn undone.

Foot of the Tower
An iron stair spirals up into the dark of the tower. The yard is west.

> up
Lamp Room
...
> light lamp
The wick catches. Light pours through the lenses and out across the water, and far below
the ship's lights swing slowly away from the rocks.

You have done the keeper's work.
In 10 turns, you've scored 30 points out of a possible 30.
```

(I have trimmed lines, shown as `...`, and re-wrapped the long room descriptions for the page; the real output is one line per paragraph.) Notice what a few commands show of the parser. `take matches` found the matches *inside an open dresser*, and the response mentions the container. `east` works because the room defines an exit. The score line appears when points are awarded. `undo` took back the turn in which the player moved up, and printed the room again.

### Saving, restoring, undoing

`save` and `restore` ask for a file name; the default is the game's name with the type `.zsav`, in the current directory or in `*zil-save-directory*` when that variable is set. `restart` starts again. `undo` takes back the last turn, in games for version 5 or later only (so the Tool Kit's `UNDO` offers it only there, as the Z-machine did).

These work differently from a Z-machine interpreter, and the difference is instructive. A saved game does **not** hold the machine's memory. It holds the *lines you typed* and the seed of the game's random-number generator. The run time keeps its own generator, so a game given the same seed and the same input always does the same thing. To restore, the system plays the game again, quietly, from the start, up to the `SAVE` that made the file; that `SAVE` then returns "restored" and the game continues live. `UNDO` works the same way. For a game of a few hundred moves, the replay takes a few milliseconds, and in return saved files are tiny and independent of how the compiler represents memory. Here is a session against the game we will write later in this chapter, in which the player saves after two moves, takes the key, unlocks the door, undoes that last turn, restores the saved game and finally restarts:

```text
> take lantern
You pick up the brass lantern.

> open mailbox
You open the rusty mailbox.
In the rusty mailbox is a brass key.

> save
Saving...

Save to file (mill.zsav):
Mill Yard

> take key
You reach into the rusty mailbox and take the brass key.

> unlock door with key
The key turns with a heavy clunk.

[Your score has gone up by 5 points.]

> undo
Previous turn undone.

Mill Yard

> i
You are carrying:
   a brass key
   a brass lantern

> restore
Restore from file (mill.zsav):
Mill Yard

> i
You are carrying:
   a brass lantern

> restart
Are you sure you want to restart? (y/n) >y
```

Look at the inventories. After `undo`, the *last turn* (`unlock door with key`) is taken back but the key is still carried, since taking it was the turn before. After `restore`, the game is back to the moment of the save, when only the lantern had been picked up. (In this transcript the file name prompt was answered with an empty line, which accepts the default. I have shortened the room descriptions to just the room name.)

The saved file is a short text file you can read:

```text
;;; A saved ZIL game: the input that led to it.
(:VERSION 1 :GAME "mill" :SEED 1 :SAVE 1 :LOG ("take lantern" "open mailbox" "save"))
```

It works with any later build of the same game as long as the game's behaviour up to that point is unchanged. If you change the game and a saved file stops replaying properly, that is why.

## Reading ZIL

Before writing a game we need enough of the language to read one. This section is a quick tour; each item is shown in running code.

### Forms, atoms and values

Everything is a **form** in angle brackets: the first element is the operation, the rest are arguments. Strings are in double quotes. `;"text"` is a comment (`;` comments out the next object, which here is a string). Identifiers are *atoms*, written in upper case by convention, and many contain hyphens (`GEARS-OILED`, `V-LOOK`). Three prefixes matter:

| Written | Meaning |
|---|---|
| `,NAME` | the **global** value of `NAME`: a global variable, a constant, an object, a routine |
| `.NAME` | the **local** value of `NAME`: a routine's parameter or local variable |
| `'NAME` | the atom itself, unevaluated (in MDL code) |

The values you work with in routines are 16-bit signed numbers. Objects, routines and strings are all represented as numbers too, so `<LOC ,RING>` returns an object number that you can `MOVE` or print with `D`. `<>` is the empty form and is used for **false**; `T` is true; any non-zero value counts as true in a test (so does a string handle). Arithmetic is 16-bit and wraps: `<+ 32767 1>` is -32768.

`<COND (test1 action...) (test2 action...) (ELSE action...)>` is the conditional; `T` or `ELSE` as a test is "otherwise". `AND`, `OR` and `NOT` are the usual. `<EQUAL? a b c>` is true if `a` equals any of the others. `<SET X 5>` assigns a local, `<SETG X 5>` a global. `<RTRUE>` and `<RFALSE>` return true and false from a routine; a routine without an explicit return gives the value of its last form.

Here is a complete little program that exercises the data structures: objects with containment, a table of squares, a list table with its count, arithmetic, bit operations and flags. It has no library, only the ZIL operations and a `GO` routine. Run it with `zil:run-string`:

```zil
<VERSION ZIP>
<GLOBAL HERE 0> <GLOBAL SCORE 0> <GLOBAL MOVES 0>

<OBJECT BOX (DESC "wooden box") (FLAGS CONTBIT OPENBIT)>
<OBJECT BALL (IN BOX) (DESC "ball") (FLAGS TAKEBIT) (SIZE 2)>
<OBJECT DICE (IN BOX) (DESC "die") (FLAGS TAKEBIT) (SIZE 1)>
<OBJECT RING (IN BOX) (DESC "ring") (FLAGS TAKEBIT)>

<GLOBAL SQUARES <TABLE 0 1 4 9 16 25>>
<GLOBAL NAMES <LTABLE "zero" "one" "two">>

<ROUTINE FACT (N)
    <COND (<L? .N 2> 1)
          (T <* .N <FACT <- .N 1>>>)>>

<ROUTINE LIST-BOX ("AUX" O)
    <SET O <FIRST? ,BOX>>
    <REPEAT ()
        <COND (<NOT .O> <RETURN>)>
        <TELL "  - " D .O>
        <COND (<FSET? .O ,TAKEBIT> <TELL " (portable)">)>
        <CRLF>
        <SET O <NEXT? .O>>>>

<ROUTINE SUM-SIZES ("AUX" (TOTAL 0))
    <MAP-CONTENTS (I ,BOX)
        <SET TOTAL <+ .TOTAL <GETP .I ,P?SIZE>>>>
    .TOTAL>

<ROUTINE GO ()
    <TELL "Contents of the box:" CR>
    <LIST-BOX>
    <TELL "Size total: " N <SUM-SIZES> CR>
    <MOVE ,RING ,BALL>
    <TELL "The ring is now in the " D <LOC ,RING> ", which is in the " D <LOC <LOC ,RING>> CR>
    <REMOVE ,DICE>
    <TELL "Box still holds: ">
    <MAP-CONTENTS (I ,BOX) <TELL D .I " ">>
    <CRLF>
    <TELL "5! = " N <FACT 5> ", 10! overflows: " N <FACT 10> CR>
    <TELL "Squares: ">
    <DO (I 0 5) <TELL N <GET ,SQUARES .I> " ">>
    <CRLF>
    <TELL "Names: " <GET ,NAMES 1> " " <GET ,NAMES 2> " (count " N <GET ,NAMES 0> ")" CR>
    <TELL "7 / 2 = " N </ 7 2> ", 7 mod 2 = " N <MOD 7 2> ", -7 / 2 = " N </ -7 2> CR>
    <TELL "Bits: " N <BAND 12 10> " " N <BOR 12 10> " " N <LSH 1 4> CR>
    <TELL "Is box open? " <COND (<FSET? ,BOX ,OPENBIT> "yes") (T "no")> CR>
    <FCLEAR ,BOX ,OPENBIT>
    <TELL "After FCLEAR: " <COND (<FSET? ,BOX ,OPENBIT> "yes") (T "no")> CR>
    <TELL "EQUAL? with alternatives: " <COND (<EQUAL? 3 1 2 3> "found") (T "missing")> CR>
    <TELL "Word arithmetic wraps: " N <+ 32767 1> CR>
    <QUIT>>
```

```text
Contents of the box:
  - ball (portable)
  - ring (portable)
  - die (portable)
Size total: 3
The ring is now in the ball, which is in the wooden box
Box still holds: ball
5! = 120, 10! overflows: 24320
Squares: 0 1 4 9 16 25
Names: zero one (count 3)
7 / 2 = 3, 7 mod 2 = 1, -7 / 2 = -3
Bits: 8 14 16
Is box open? yes
After FCLEAR: no
EQUAL? with alternatives: found
Word arithmetic wraps: -32768
```

Take it in pieces. `<TELL ...>` takes a mixture of strings, which print, and *tokens* that say how to print the next value: `D` prints an object's short name, `N` a number, `C` a character code, and `CR` prints a newline. A string-valued form such as `<COND ... "yes">` is printed as text. `<FIRST? ,BOX>` is the first object inside the box, or false if there is none; `<NEXT? .O>` is its next sibling. The macro form `<MAP-CONTENTS (I ,BOX) ...>` does the same traversal with less bookkeeping. `<MOVE ,RING ,BALL>` puts the ring inside the ball and `<REMOVE ,DICE>` takes the die out of the world. `<GETP .I ,P?SIZE>` reads a property of an object (`P?name` is the property's number). `TABLE` makes an array of 16-bit words addressed from 0 with `GET`, while `LTABLE` stores its length in element 0 and the items from 1, and `<TABLE (BYTE) ...>` makes a byte table for `GETB`. `<FACT 10>` shows 16-bit overflow: the true value 3,628,800 wraps to 24,320. In a routine, `"AUX"` introduces extra local variables, optionally with initial values, and `"OPT"` introduces optional parameters.

### What a game must contain

A ZIL game is a `.zil` file that follows a pattern:

1. `<VERSION ...>` names the Z-machine version: `ZIP` is version 3, `EZIP` 4, `XZIP` 5. (Versions 6 to 8 are treated as 5.) Version 3 has tight limits (for instance, a property may be at most 8 bytes long, so an object can have at most four synonyms); version 5 is roomy.
2. `<INSERT-FILE "parser">` includes the library. It looks for the file next to your game first, then in the built-in library, so a game can use its own changed copy of any library file. `DEFAULT-DEFINITION` and `REPLACE-DEFINITION` replace single library routines.
3. `<ROOM>` and `<OBJECT>` definitions; `<ROUTINE>` definitions for actions; `<SYNTAX>` lines for new verbs.
4. A routine called `GO` that sets the starting room and runs the main loop.

Here is a game with one room and nothing in it. Call it `stage1.zil`:

```zil
<VERSION XZIP>
<CONSTANT RELEASEID 1>
<INSERT-FILE "parser">

<CONSTANT GAME-BANNER
"The Old Mill|
An afternoon's repairs in ZIL">

<ROOM YARD
    (IN ROOMS)
    (DESC "Mill Yard")
    (FLAGS LIGHTBIT)
    (ACTION YARD-F)>

<ROUTINE YARD-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "A cobbled yard, green with moss." CR>)>>

<ROUTINE GO ()
    <SETG HERE ,YARD>
    <MOVE ,PLAYER ,HERE>
    <V-LOOK>
    <MAIN-LOOP>>
```

Run it with some commands:

```lisp
(zil:play "stage1.zil" :seed 1 :input '("look" "north" "take me" "inventory" "xyzzy" "quit" "y"))
```

```text
Mill Yard
A cobbled yard, green with moss.

> look
Mill Yard
A cobbled yard, green with moss.

> north
You can't go that way.

> take me
Not here, not now.

> inventory
You are empty-handed.

> xyzzy
I don't know the word "xyzzy".

> quit
Are you sure you want to quit? (y/n) >y

Thanks for playing.
```

That is a working adventure game, with a parser that understands English sentences, from twenty lines of source. All the vocabulary (`look`, `take`, `inventory`, `quit`) and the standard responses come from the library. What you write is the *world*: rooms, objects and the special cases.

Each piece of the skeleton has a role. `ROOMS` is the object that contains all rooms. `LIGHTBIT` on a room says it is lit. `HERE` is the global that holds the player's current room, `PLAYER` the player object. `V-LOOK` is the library routine for LOOK and `MAIN-LOOP` the parser-and-turn loop that runs until the game ends. `GAME-BANNER` is shown by `V-VERSION`, and the `|` in a string means a newline. `ACTION` on a room names a routine that the library calls at certain moments with an argument saying which: `M-LOOK` means "the room is being described; print your description".

## MDL at the Listener

Because the top level of every ZIL file is MDL, it is useful to try MDL expressions without writing a game. `:ZIL Eval <form>` evaluates one in the Tool Kit's world and prints the value:

```text
:ZIL Eval <DEFINE SQ (X) <* .X .X>>
SQ
:ZIL Eval <MAPF ,LIST ,SQ '(1 2 3)>
(1 4 9)
```

Definitions persist until the next game is compiled or you give `:Reset ZIL`. (Compiling a game always starts from a fresh world, so games never see one another's definitions.) The same operation is available from Lisp as `(zil:eval-string "<+ 1 2>")`, which returns the printed value as a string. Here are a few more:

```text
<+ 1 2 3>                                               =>  6
<DEFINE FACT (N) <COND (<L=? .N 1> 1) (T <* .N <FACT <- .N 1>>>)>>
<FACT 20>                                               =>  2432902008176640000
<REST '(a b c d) 2>                                     =>  (c d)
<MAPF ,+ ,SQ '(1 2 3 4)>                                =>  30
<MAPF ,STRING <FUNCTION (X) <SPNAME .X>> '(FOO BAR)>    =>  "FOOBAR"
<REPEAT ((I 0) (S 0)) <COND (<G? .I 10> <RETURN .S>)>
                      <SET S <+ .S .I>> <SET I <+ .I 1>>>    =>  55
<DEFMAC DOUBLE ('X) <FORM + .X .X>> <DOUBLE 21>         =>  42
<DEFINE ADD (A "OPT" (B 10)) <+ .A .B>> (<ADD 1> <ADD 1 2>)  =>  (11 3)
<TYPE '(1 2)>   =>  LIST          <TYPE 5>  =>  FIX
<EVAL <FORM + 1 2>>                                     =>  3
<SORT <> [3 1 2]>                                       =>  [1 2 3]
<PARSE "<+ 1 2>">                                       =>  <+ 1 2>
```

Two points about MDL as opposed to routine code. First, MDL numbers are not limited to 16 bits (`<FACT 20>` is exact), because MDL is the compile-time language running in the Lisp system, not in the game. Second, the same names mean something different in the two worlds: a routine's `<COND>` runs when the game does, while an MDL `<COND>` at the top level runs while the file is being read. The MDL features of the Tool Kit are a full evaluator, not a toy: atoms and oblists; `FUNCTION`, `DEFINE` and `DEFMAC` with `"OPT"`, `"AUX"`, `"ARGS"` and `"TUPLE"` parameters; activations (`PROG`, `REPEAT`, `RETURN`, `AGAIN`); segments (`!.X`); `MAPF` and `MAPR`; `DEFSTRUCT`; `NEWTYPE` and `CHTYPE`; and `%` read-time evaluation (`%<+ 1 2>` reads as `3`).

The most important use of MDL in a game is the **macro**. Here is one that writes an object definition for you. A game full of scenery (things the player can look at but not take) would otherwise repeat the same five lines many times:

```zil
<DEFMAC SCENERY ('NAME 'DESCR 'LOC 'TEXT "ARGS" SYNS)
    `<OBJECT ~.NAME (IN ~.LOC) (DESC ~.DESCR) (SYNONYM ~!.SYNS) (FLAGS NDESCBIT) (TEXT ~.TEXT)>>

<ROOM FIELD (IN ROOMS) (DESC "Field") (FLAGS LIGHTBIT)>
<SCENERY HEDGE "tall hedge" FIELD "A thick, thorny hedge." HEDGE THORNS>
<SCENERY STILE "wooden stile" FIELD "Worn smooth by many boots." STILE>
```

The backquote begins a template; `~.NAME` inserts the value of the local `NAME` and `~!.SYNS` splices a list of items. With these definitions (plus the usual `GO` routine) the game understands:

```text
> x hedge
A thick, thorny hedge.

> x thorns
A thick, thorny hedge.

> x stile
Worn smooth by many boots.
```

(The macro is called with the object name and synonyms written as bare atoms, since macro arguments are not evaluated.) The same mechanism built the library's `VERB?` (which turns `<VERB? TAKE DROP>` into a test of the parser's verb number against the verb constants `V?TAKE` and `V?DROP`) and `PRSO?`.

## Writing a game: *The Old Mill*

We will now write a real, if small, adventure from nothing. The story: you have walked three miles to see an old mill that has stood silent since the miller left. The wheel will not turn. Your job is to get into the mill, find what is wrong, fix it and start it again. The game has four rooms, nine objects, a locked door, a dark room, a missing part, a verb the library does not have, a timed event and a score of 30 points. The whole source is about 240 lines, and we build it in layers, testing as we go. (It is in the book's example files as `mill.zil`.)

The work order matters. Adventure authors learn to write the *map* first, then the objects, then the puzzle logic, and test after each step. We will follow that order.

### Step 1: header, constants and the yard

The file begins with a documentation string (any form at the top level that evaluates to nothing important is fine), then the version, the library and the banner. Notice `<SETG USE-SCORING? T>`, which must come *before* the library is included, because the library's scoring system is optional and is switched on by this global when the library is read. We also declare `MAX-SCORE`, and two globals (the state of the puzzle) that the objects will read and write:

```zil
"The Old Mill -- a small game for the NeoGenera ZIL Tool Kit.

The mill wheel has stood still since the miller left. Mend it and start it again."

<VERSION XZIP>
<CONSTANT RELEASEID 1>
<SETG USE-SCORING? T>
<INSERT-FILE "parser">

<CONSTANT GAME-BANNER
"The Old Mill|
An afternoon's repairs in ZIL">

<CONSTANT MAX-SCORE 30>

<GLOBAL COG-FITTED <>>
<GLOBAL GEARS-OILED <>>
```

The first room is the yard. A room has a name (`YARD`), an `IN ROOMS` property, a `DESC` (the title printed when you enter), flags, exits and an optional `ACTION` routine. `LIGHTBIT` makes the room lit. The exits are the compass directions (and `IN`, `OUT`, `UP`, `DOWN`); the simplest form is `(NORTH TO ROOM)`, and the one we use here is a **conditional exit**: `(NORTH TO MILL-FLOOR IF MILL-DOOR IS OPEN ELSE "The mill door is shut.")`. The player can go north if the door object is open; otherwise the string is printed as the refusal. `(GLOBAL MILL-DOOR)` says the door is visible from this room (the door is a *local global*: one object shared by two rooms, which we will see in a moment).

```zil
;"---- the yard ----------------------------------------------------------"

<ROOM YARD
    (IN ROOMS)
    (DESC "Mill Yard")
    (FLAGS LIGHTBIT)
    (NORTH TO MILL-FLOOR IF MILL-DOOR IS OPEN ELSE "The mill door is shut.")
    (IN TO MILL-FLOOR IF MILL-DOOR IS OPEN ELSE "The mill door is shut.")
    (GLOBAL MILL-DOOR)
    (ACTION YARD-F)>

<ROUTINE YARD-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "A cobbled yard, green with moss. The great wheel of the mill
hangs motionless at its side, and a weathered door leads north into the
mill itself." CR>)>>

<OBJECT MILL-DOOR
    (IN LOCAL-GLOBALS)
    (DESC "mill door")
    (SYNONYM DOOR)
    (ADJECTIVE MILL WEATHERED OAK)
    (FLAGS DOORBIT OPENABLEBIT LOCKEDBIT NDESCBIT)
    (ACTION MILL-DOOR-F)>

<ROUTINE MILL-DOOR-F ()
    <COND (<AND <VERB? UNLOCK> <PRSO? ,MILL-DOOR>>
           <COND (<NOT <FSET? ,MILL-DOOR ,LOCKEDBIT>>
                  <TELL "It is not locked." CR>)
                 (<PRSI? ,BRASS-KEY>
                  <FCLEAR ,MILL-DOOR ,LOCKEDBIT>
                  <AWARD-POINTS 5>
                  <TELL "The key turns with a heavy clunk." CR>)
                 (<NOT ,PRSI> <TELL "You will need something to unlock it with." CR>)
                 (ELSE <TELL "That doesn't fit the lock." CR>)>)
          (<AND <VERB? LOCK> <PRSO? ,MILL-DOOR>>
           <TELL "You have no reason to lock it again." CR>)>>

<OBJECT MAILBOX
    (IN YARD)
    (DESC "rusty mailbox")
    (SYNONYM MAILBOX BOX POST)
    (ADJECTIVE RUSTY)
    (FLAGS CONTBIT OPENABLEBIT NDESCBIT)
    (CAPACITY 5)>

<OBJECT BRASS-KEY
    (IN MAILBOX)
    (DESC "brass key")
    (SYNONYM KEY)
    (ADJECTIVE BRASS SMALL)
    (FLAGS TAKEBIT TOOLBIT)>
```

Four things are happening in this block of code.

**The room's action.** `YARD-F` receives one argument, `RARG`, which tells it why it was called. `M-LOOK` means the library is describing the room, so we print the description. (Other values include `M-ENTER`, `M-BEG` and `M-END`: the library calls the room's action with these as the player enters the room, at the start of a turn and at the end of a turn.) The description is printed from the action routine rather than from a property, so it can change with the game state. The lighthouse game uses this to describe the lamp depending on whether it is lit.

**The door.** `MILL-DOOR` is in `LOCAL-GLOBALS`, the pseudo-container for objects that appear in several rooms: both the yard and the mill floor list it in their `GLOBAL` property. It is flagged `DOORBIT` and `OPENABLEBIT` (so `open door` and `close door` work through the library's `V-OPEN`), `LOCKEDBIT` (it starts locked) and `NDESCBIT` (do not mention it in the room description; the room text already does). The `ACTION` routine hooks the verbs we want to customise. Everything the library does by default stays: `open door` fails politely while the door is locked ("You'll have to unlock it first.").

**Verb handling.** `<VERB? UNLOCK>` tests the current verb; it is a library macro. `PRSO` is the direct object and `PRSI` the indirect object of the current command: in `unlock door with key`, `PRSO` is the door and `PRSI` the key. `<PRSO? ,MILL-DOOR>` and `<PRSI? ,BRASS-KEY>` are the macros that compare them. The library parser already checked that the player is holding a tool (`TOOLBIT`) to unlock with; our routine decides whether *this* tool fits *this* lock. If the key is right, we clear `LOCKEDBIT`, award 5 points and print a message. A routine that prints something and returns true ("I handled it") stops the library's own default message; a routine that falls off the end returns false and lets the library carry on.

**Containers.** `MAILBOX` is in the yard with `CONTBIT` (a container) and `OPENABLEBIT`, so it can be opened and closed (closed by default; the library prints its contents when you open it). `CAPACITY` limits what it holds. The brass key is `IN MAILBOX`, which means that *inside* it is how the game starts. The key is `TAKEBIT` (the player can pick it up) and `TOOLBIT` (it can be used to lock and unlock).

Let us test what we have so far. The input includes some mistakes, deliberately:

```text
> north
The mill door is shut.

> open door
You'll have to unlock it first.

> unlock door
What do you want to unlock the mill door with?

> take key
You don't see that here.

> open mailbox
You open the rusty mailbox.
In the rusty mailbox is a brass key.

> take key
You reach into the rusty mailbox and take the brass key.

> unlock door with key
The key turns with a heavy clunk.

[Your score has gone up by 5 points.]
```

This is already surprisingly rich, and almost all of it is the library. The question "What do you want to unlock the mill door with?" is the parser's **orphaning**: the verb needs a second object, the player did not supply one, so it asks, and the next line of input fills the gap. `take key` fails before the mailbox is open, because the key is inside a closed container and so out of *scope*, the set of objects the player can currently see or reach. The "key turns" message and the score notification came from our routine and from `AWARD-POINTS`, which also keeps the running total.

### Step 2: the mill floor

Once the door is open the player can enter the mill. The mill floor contains the gear train and the lever, the heart of the puzzle:

```zil
;"---- inside the mill ---------------------------------------------------"

<ROOM MILL-FLOOR
    (IN ROOMS)
    (DESC "Mill Floor")
    (FLAGS LIGHTBIT)
    (SOUTH TO YARD IF MILL-DOOR IS OPEN ELSE "The mill door is shut.")
    (OUT TO YARD IF MILL-DOOR IS OPEN ELSE "The mill door is shut.")
    (WEST TO STORE)
    (GLOBAL MILL-DOOR)
    (ACTION MILL-FLOOR-F)>

<ROUTINE MILL-FLOOR-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "Dust hangs in the light from a single window. A huge wooden
gear-train fills the middle of the floor, and a lever stands beside it. A low
doorway leads west into the store." CR>)>>

<OBJECT GEARS
    (IN MILL-FLOOR)
    (DESC "gear train")
    (SYNONYM GEARS GEAR TRAIN MACHINERY SPINDLE)
    (ADJECTIVE GEAR WOODEN HUGE)
    (FLAGS NDESCBIT SURFACEBIT)
    (ACTION GEARS-F)>

<ROUTINE GEARS-F ()
    <COND (<VERB? EXAMINE>
           <TELL "Oak wheels mesh with oak wheels, all the way to the great
shaft that runs out to the water wheel. ">
           <COND (,COG-FITTED <TELL "Every tooth is in place now." CR>)
                 (ELSE <TELL "On the largest wheel one cog is missing, leaving
a gap like a pulled tooth." CR>)>)
          (<AND <VERB? PUT-IN PUT-ON> <PRSI? ,GEARS>>
           <COND (<PRSO? ,COG>
                  <MOVE ,COG ,GEARS>
                  <FSET ,COG ,NDESCBIT>
                  <SETG COG-FITTED T>
                  <AWARD-POINTS 10>
                  <TELL "The cog slides into the gap and seats with a wooden click." CR>)
                 (ELSE <TELL "That would only jam the gears." CR>)>)
          (<VERB? OIL>
           <COND (,GEARS-OILED <TELL "The gears are already slick with oil." CR>)
                 (<PRSI? ,OILCAN>
                  <SETG GEARS-OILED T>
                  <AWARD-POINTS 5>
                  <TELL "You work the spout along the shaft and over every wheel until the oak shines." CR>)
                 (ELSE <TELL "You have nothing to oil them with." CR>)>)>>

<OBJECT LEVER
    (IN MILL-FLOOR)
    (DESC "lever")
    (SYNONYM LEVER HANDLE)
    (ADJECTIVE IRON LONG)
    (FLAGS NDESCBIT)
    (ACTION LEVER-F)>

<ROUTINE LEVER-F ()
    <COND (<VERB? PULL PUSH>
           <COND (<AND ,COG-FITTED <NOT ,GEARS-OILED>>
                  <TELL "The shaft screams, shudders and stops. The gears are dry as bone." CR>)
                 (,COG-FITTED
                  <AWARD-POINTS 10>
                  <TELL "You throw your weight on the lever. Somewhere outside
the sluice gate rises, water thunders, and the whole mill shudders into life.
Flour dust dances in the window light." CR CR>
                  <TELL "The old mill is working again." CR>
                  <V-SCORE>
                  <QUIT>)
                 (ELSE <TELL "The lever moves, the shaft groans, and the gears
grind round until the gap in the big wheel reaches the next, and everything
stops with a bang." CR>)>)>>
```

`GEARS` is a *surface* (`SURFACEBIT`), so things can be put on it, and the player's `put cog in gears` works. Because the verbs `PUT-IN` and `PUT-ON` both come through `PRSI` here, we test `<AND <VERB? PUT-IN PUT-ON> <PRSI? ,GEARS>>`. If the thing being put is the cog, we move it into the gears with `<MOVE ,COG ,GEARS>`, hide it from room descriptions (`FSET ... NDESCBIT`), set the global `COG-FITTED` and award ten points. (Anything else is refused: "That would only jam the gears.") Examining the gears reports the state of the machine from the same global: `<COND (,COG-FITTED ...) (ELSE ...)>` inside the `TELL`, a conditional printed in the middle of a sentence.

`<VERB? OIL>` handles a new verb (we define it in step 5). Note the order of the tests: first "already oiled", then "oiled with the oil can", then everything else. The `LEVER` is the trigger. The logic reads like the rules of the puzzle:

* with the cog fitted but the gears dry, the lever jams (a hint, no progress);
* with the cog fitted *and* the gears oiled, the lever starts the mill, awards 10 points, prints the closing message, shows the score with `V-SCORE` and ends the game with `<QUIT>`;
* with no cog, the lever grinds to a halt at the gap.

The three branches use `COND` clauses in that order, so the most specific test comes first.

### Step 3: a dark room and its contents

Rooms without `LIGHTBIT` are dark. In a dark room the library refuses any verb that needs light ("It's too dark to see anything here.") and describes the room as pitch black, until some object in scope provides light, meaning it has `LIGHTBIT` set.

```zil
;"---- the store, a dark room -------------------------------------------"

<ROOM STORE
    (IN ROOMS)
    (DESC "Store Room")
    (EAST TO MILL-FLOOR)
    (OUT TO MILL-FLOOR)
    (ACTION STORE-F)>

<ROUTINE STORE-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "Shelves of rotting sacks climb the walls. The only way out
is east." CR>)>>

<OBJECT CRATE
    (IN STORE)
    (DESC "wooden crate")
    (SYNONYM CRATE BOX CASE)
    (ADJECTIVE WOODEN)
    (FLAGS CONTBIT OPENABLEBIT OPENBIT NDESCBIT)
    (CAPACITY 10)>

<OBJECT COG
    (IN CRATE)
    (DESC "spare cog")
    (SYNONYM COG TOOTH WHEEL)
    (ADJECTIVE SPARE OAK WOODEN)
    (FLAGS TAKEBIT)
    (TEXT "Someone has burned a name into the rim: \"Spare. Largest wheel.\"")>

<OBJECT OILCAN
    (IN STORE)
    (DESC "oil can")
    (SYNONYM CAN OILCAN OIL)
    (ADJECTIVE OIL TIN)
    (FLAGS TAKEBIT TOOLBIT VOWELBIT)>

<OBJECT NOTE
    (IN STORE)
    (DESC "dusty note")
    (SYNONYM NOTE PAPER)
    (ADJECTIVE DUSTY)
    (FLAGS TAKEBIT READBIT)
    (TEXT "In a careful hand: \"If the wheel will not turn, look for the missing cog. The shaft wants oil. -- the miller\"")>
```

The store has no `FLAGS LIGHTBIT`. Its `M-LOOK` text is shown only when the player can see, so the description can safely describe the shelves. The crate is open (`OPENBIT`) and contains the spare cog, which carries a `TEXT` property: the text that `examine` or `read` prints. The oil can is a `TOOLBIT` object (so it can be the indirect object of `oil ... with`) and `VOWELBIT`, which makes the library say "an oil can" rather than "a oil can". The note has `READBIT`, so `read note` works, and a `TEXT` of its own. The text contains the escaped quotes `\"` the miller wrote, which ZIL needs inside a string.

### Step 4: the lantern, a light source

A light source is an object that has `LIGHTBIT` while it is giving light. The library tests the flag, so our job is to set and clear it. The `DEVICEBIT` flag makes the library's `turn on` and `turn off` apply to the object, and sets `ONBIT` for us, but `LIGHTBIT` is ours to manage, so we intercept both verbs in the lantern's action:

```zil
;"---- the lantern -------------------------------------------------------"

<OBJECT LANTERN
    (IN YARD)
    (DESC "brass lantern")
    (SYNONYM LANTERN LAMP LIGHT)
    (ADJECTIVE BRASS OLD)
    (FLAGS TAKEBIT DEVICEBIT)
    (ACTION LANTERN-F)>

<ROUTINE LANTERN-F ()
    <COND (<AND <VERB? TURN-ON> <NOT <FSET? ,LANTERN ,ONBIT>>>
           <FSET ,LANTERN ,ONBIT>
           <FSET ,LANTERN ,LIGHTBIT>
           <TELL "The lantern flares up, throwing a warm yellow circle." CR>
           <NOW-LIT?>
           <RTRUE>)
          (<AND <VERB? TURN-OFF> <FSET? ,LANTERN ,ONBIT>>
           <FCLEAR ,LANTERN ,ONBIT>
           <FCLEAR ,LANTERN ,LIGHTBIT>
           <TELL "The lantern goes out." CR>
           <NOW-DARK?>
           <RTRUE>)>>
```

`<NOW-LIT?>` and `<NOW-DARK?>` are library routines that update the room's lit state after a change of light and, when the room is now lit, redescribe it (`NOW-LIT?` prints the room), so the player sees the store immediately. Note that the routine returns true after printing, to suppress the default "You turn on the lantern." message. The lantern is deliberately placed in the yard, away from the dark room, so the player has to think about it. Without it, a trip west into the store gives:

```text
> west
It is pitch black. You can't see a thing.

> x crate
It's too dark to see anything here.

> turn on lantern
The lantern flares up, throwing a warm yellow circle.
You can see your surroundings now.

Store Room
Shelves of rotting sacks climb the walls. The only way out is east.

There is a dusty note and an oil can here.

> x crate
The wooden crate is open.
In the wooden crate is a spare cog.
```

(In this transcript the player was carrying the lantern.)

### Step 5: a new verb, and an event

The library knows around a hundred verbs, but not `OIL`. A **syntax line** teaches the parser a new sentence form:

```zil
;"---- verbs and events -------------------------------------------------"

<SYNTAX OIL OBJECT = V-OIL>
<SYNTAX OIL OBJECT WITH OBJECT (FIND TOOLBIT) (HAVE HELD CARRIED) = V-OIL>
<SYNONYM OIL GREASE LUBRICATE>

<ROUTINE V-OIL ()
    <COND (<NOT ,PRSI> <TELL "You will need something to oil it with." CR>)
          (ELSE <TELL "Oiling that would achieve nothing." CR>)>>

<ROUTINE I-BELL ()
    <TELL CR "Far off in the village, a bell strikes four." CR>>

<ROUTINE GO ()
    <CRLF>
    <TELL "You have walked three miles to see the old mill, and now it stands
silent. If it can be made to turn again, so much the better." CR>
    <CRLF>
    <V-VERSION>
    <CRLF>
    <SETG HERE ,YARD>
    <MOVE ,PLAYER ,HERE>
    <V-LOOK>
    <QUEUE I-BELL 4>
    <MAIN-LOOP>>
```

`<SYNTAX OIL OBJECT = V-OIL>` means: the word `OIL`, followed by one noun phrase, runs the routine `V-OIL`. The second line adds a pattern with a preposition and a second object, with *constraints* in parentheses: `(FIND TOOLBIT)` says the second object must be something with the `TOOLBIT` flag, and `(HAVE HELD CARRIED)` that the player must be holding it. `<SYNONYM OIL GREASE LUBRICATE>` makes `grease` and `lubricate` mean the same. `V-OIL`, which we define just below the syntax lines, is the fallback: the library runs an object's own action routine first, so for the gears the routine in `GEARS-F` deals with the command, and `V-OIL` answers only when the object does not. Here is the oiling at work:

```text
> oil gears with can
You work the spout along the shaft and over every wheel until the oak shines.

[Your score has gone up by 5 points.]

> grease gears
The gears are already slick with oil.
```

`I-BELL` is an **interrupt** (the Infocom term for a daemon or timed event). `<QUEUE I-BELL 4>` in `GO` schedules it for four turns later; `QUEUE I-BELL -1` would run it every turn. When it fires, it prints a message. You may have noticed that "Far off in the village, a bell strikes four" appeared in the transcripts above after the fourth command. The lighthouse game uses the same mechanism for its storm, with a counter in a global that triggers different messages at turns 15 and 30, and a game over at 40.

`GO` is the game's entry point. It prints the opening text, calls `V-VERSION` to print the banner and release information, places the player, describes the first room with `V-LOOK`, queues the bell, and starts `MAIN-LOOP`. When `MAIN-LOOP` ends (by `<QUIT>`, `quit`, or the player's death) the game is over.

### The finished game, played through

Here is the whole game played to a win, with the winning commands as scripted input:

```lisp
(zil:play "mill.zil" :seed 1
  :input '("take lantern" "open mailbox" "take key" "unlock door with key" "open door" "north" "west"
           "x crate" "turn on lantern" "x crate" "take all" "east" "put cog in gears" "pull lever"
           "oil gears with can" "grease gears" "pull lever"))
```

```text
You have walked three miles to see the old mill, and now it stands silent. If it can be made to turn again, so much the better.

The Old Mill
An afternoon's repairs in ZIL
Release 1 / Serial number 261216 / 0.9

Mill Yard
A cobbled yard, green with moss. The great wheel of the mill hangs motionless at its side, and a weathered door leads north into the mill itself.

There is a brass lantern here.

> take lantern
You pick up the brass lantern.

> open mailbox
You open the rusty mailbox.
In the rusty mailbox is a brass key.

> take key
You reach into the rusty mailbox and take the brass key.

> unlock door with key
The key turns with a heavy clunk.

Far off in the village, a bell strikes four.

[Your score has gone up by 5 points.]

> open door
You open the mill door.

> north
Mill Floor
Dust hangs in the light from a single window. A huge wooden gear-train fills the middle of the floor, and a lever stands beside it. A low doorway leads west into the store.

> west
It is pitch black. You can't see a thing.

> x crate
It's too dark to see anything here.

> turn on lantern
The lantern flares up, throwing a warm yellow circle.
You can see your surroundings now.

Store Room
Shelves of rotting sacks climb the walls. The only way out is east.

There is a dusty note and an oil can here.

> x crate
The wooden crate is open.
In the wooden crate is a spare cog.

> take all
spare cog: Taken.
dusty note: Taken.
oil can: Taken.

> east
Mill Floor

> put cog in gears
The cog slides into the gap and seats with a wooden click.

[Your score has gone up by 10 points.]

> pull lever
The shaft screams, shudders and stops. The gears are dry as bone.

> oil gears with can
You work the spout along the shaft and over every wheel until the oak shines.

[Your score has gone up by 5 points.]

> grease gears
The gears are already slick with oil.

> pull lever
You throw your weight on the lever. Somewhere outside the sluice gate rises, water thunders, and the whole mill shudders into life. Flour dust dances in the window light.

The old mill is working again.
In 15 turns, you've scored 30 points out of a possible 30.
```

Look at what the library supplied for free: `take all` with per-object responses; the room's name alone when you revisit it (*brief* mode, one of the library's three verbosity settings, `verbose`, `brief` and `superbrief`); the score notifications; the inventory and dark-room logic. And look at what we supplied: a world of four rooms, and about ten routines, each of which is no more than a `COND` over verbs.

## Testing a game with scripted input

An adventure game is a state machine driven by text, and that makes it very easy to test. `zil:play` takes `:input`, a list of lines (it also accepts a stream or a function), and `:seed`, the seed of the game's random numbers. The same seed and the same input always produce the same game, so a transcript is a repeatable test. `zil:compile-file` returns the compiled game once, so a test suite need not recompile for each run:

```lisp
(defvar *mill* (zil:compile-file "mill.zil"))

(defun transcript (&rest lines)
  "Play the compiled game with LINES as input and return everything it printed."
  (with-output-to-string (*standard-output*)
    (zil:play *mill* :seed 1 :input lines)))

(defun check (name lines &rest phrases)
  (let ((out (apply #'transcript lines)))
    (format t "~A: ~:[FAIL~;ok~]~%" name (every (lambda (p) (search p out)) phrases))))

(defparameter *win* '("take lantern" "open mailbox" "take key" "unlock door with key" "open door" "north" "west"
                      "turn on lantern" "take all" "east" "put cog in gears" "oil gears with can" "pull lever"))

(check "wins with full score" *win* "mill shudders into life" "scored 30 points")
(check "locked door blocks the way" '("north") "The mill door is shut.")
(check "dark store room"
       '("take lantern" "open mailbox" "take key" "unlock door with key" "open door" "north" "west" "x crate")
       "pitch black" "too dark")
(check "dry gears jam"
       (append (butlast *win* 2) (list "pull lever"))
       "dry as bone")
```

```text
wins with full score: ok
locked door blocks the way: ok
dark store room: ok
dry gears jam: ok
```

Each test passes a list of commands and looks for fragments of the output. This is the same method the Tool Kit's own examples use: `examples/22-zil.lisp` declares `;;; expect: scored 30 points out of a possible 30` at its head as the output it should produce. Because you can compile from a string, a unit test of a single routine needs no game files at all:

```lisp
(zil:run-string "<VERSION ZIP>
<GLOBAL HERE 0> <GLOBAL SCORE 0> <GLOBAL MOVES 0>
<OBJECT BOX (DESC \"box\")> <OBJECT BALL (IN BOX) (DESC \"ball\")>
<ROUTINE FIB (N) <COND (<L? .N 2> .N) (T <+ <FIB <- .N 1>> <FIB <- .N 2>>>)>>
<ROUTINE GO () <TELL \"fib(20) = \" N <FIB 20> \"; the \" D <FIRST? ,BOX> \" is in the \" D <LOC ,BALL> CR>>"
 nil)
;; => "fib(20) = 6765; the ball is in the box
;; "
```

`zil:run-string` compiles the text, plays it with the given input lines (here `nil`: none) and returns what it printed. The routine `GO` runs, and when it returns the game ends. A game without the library like this one has to declare the globals `HERE`, `SCORE` and `MOVES` itself, since the library normally does.

### Cheating by seed

The one thing in a game that varies is the random-number generator: `<RANDOM 6>` rolls a die. Because the Tool Kit keeps its own generator, seeded by the `:seed` argument, you can pick a seed that makes the random event you want to test happen on the turn you want. That is also how a saved game can be restored faithfully: the seed is stored in the save file next to the player's commands.

## Errors

Mistakes fall in two groups, those found while the game is read and translated, and those found while it runs. The first is signalled as a `zil-error` with the file, the line and, during translation, the routine:

```lisp
(handler-case (zil:run-string "<VERSION ZIP>
<ROUTINE GO () <TELL \"x\" N <NO-SUCH-THING 1> CR>>" nil)
  (error (e) (format t "~S: ~A~%" (type-of e) e)))
```

```text
ZIL-ERROR: NO-SUCH-THING is not a routine or a ZIL operation (in routine GO) (game line 2)
```

Other errors in this group include an unterminated string, and a reference to a name that is not defined:

```text
ZIL-ERROR: the end of the file inside a string (game line 2)
ZIL-ERROR: NOWHERE has no value: it is not an object, routine, constant, flag or property (in the object BOX)
```

An error while the game runs, such as dividing by zero or reading an address outside memory, stops the game and names the routine in which it happened. Output printed before the error still appears:

```text
before
ZIL error in GO: division by zero
```

In version 3, which has tight limits, the translator also checks the format: giving an object more synonyms than a version 3 property can hold is rejected at compile time with a message of the form "the property SYNONYM of GEARS is too long (10 bytes)", which is what happens if you take our mill and change `<VERSION XZIP>` to `<VERSION ZIP>` without trimming the gears' vocabulary.

## ZIL from Lisp and the Listener

The `ZIL` package is the programmatic interface:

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

A `.zil` file can be a component of a system. Loading the system compiles the game, which becomes `(zil:last-game)`.

The Listener commands are:

| Command | Does |
|---|---|
| `:Play ZIL Game file` | compile and play; with no file, the last game again |
| `:Compile ZIL Game file` | compile only, and report the size |
| `:Show ZIL Status Line on` | print a version 3 game's status line before each prompt |
| `:ZIL Eval <form>` | evaluate MDL and print the value |
| `:Reset ZIL` | forget all MDL definitions |

Using a ZILF game from elsewhere works the same way: with ZILF's `examples` folder in `~/zilf/examples`, `:Play ZIL Game ~/zilf/examples/zorkish.zil` plays its sample (and `advent.zil` includes `hints.zil`, which must sit in the same folder). Games written for ZILF and its library run unchanged. What does not work is anything that reads the Z-machine's *code* itself, and graphics, sound and mouse operations, which do nothing; fonts and colours are ignored.

## ZIL mode in the editor

Files ending `.zil` or `.mud` open in **ZIL mode**. It colours comments (`;` and the object after it; a `;"..."` comment may run over several lines), strings, operations, names being defined, characters and numbers, and it indents in ZILF's style: a form's later arguments line up under its first, so `COND` clauses and `TELL` arguments line up, and the defining and looping forms (`ROUTINE`, `PROG`, `REPEAT`, `DO`, `OBJECT`) indent their body four columns from the `<`. A list's elements line up under its first element.

| Key | Command |
|---|---|
| `TAB` | indent the line (or every line of the region) |
| `C-j` | end the line and indent the next |
| `C-c C-c` | compile the game in the buffer (its file, saved first) |
| `C-c C-p` | compile it and play it in the Listener |
| `C-c C-e` | evaluate the region as MDL, or the top-level form around the cursor |
| `C-M-a`, `C-M-e` | the start and end of the top-level form |

A comfortable working loop is: edit a routine, press `C-c C-p`, type the commands that exercise the change, and `quit`. Once you have a few commands you keep repeating, move them into a `check` like those above. `C-c C-e` is the quick way to try an MDL form: put the cursor inside a `DEFMAC` and evaluate it to see that it reads, or select a form like `<MAPF ,LIST ,SQ '(1 2 3)>` and evaluate it.

## How it works, and what that means for you

Reading a game runs it as MDL. `ROUTINE`, `OBJECT`, `SYNTAX` and the rest record their definitions in a game model; the library's property specifications and hooks run as ZILF runs them. Building the game then goes through four steps.

1. **Numbering.** Globals, routines, objects (in ZILF's order), flags, properties (counting down from the top), actions and the parts of speech of each word are numbered. Objects are numbered in the reverse order of first mention.
2. **Translation.** Each routine becomes a Lisp `lambda`. Locals become Lisp variables; `COND`, `AND` and `OR` become Lisp conditionals; `PROG`, `REPEAT`, `DO` and `MAP-CONTENTS` become blocks and loops. Each ZIL operation becomes a call into the run time: `<FSET? ,LAMP ,ONBIT>` becomes a call to `zm-fset-p`. Values that depend on the memory layout (an object's number, a table's address) are left as placeholders.
3. **Layout.** Memory is laid out twice: the first pass finds every address and the second writes the bytes (header, object table, property tables, tables, dictionary, syntax tables).
4. **Linking.** The placeholders are replaced by numbers and the routines are compiled by the Lisp compiler.

The result is a `zmachine` holding the memory image, the globals and a vector of compiled routines. Each run starts from a fresh copy of the memory. For you, as an author, the practical consequences are these:

* **Games are fast and compile in a second**, because every routine is native Lisp. Edit-compile-play is as quick as editing a Lisp file.
* **Routine and string addresses are handles**, not machine addresses. `APPLY`, `ACTION` properties and tables of routines all work, and `PRINT` of a string handle prints the string, but you cannot read a routine's bytes.
* **Memory layout is the standard one**, so tables made by `TABLE`, `LTABLE`, `ITABLE`, the `LEXV` parse buffers, the dictionary and the object tree can be read and written byte by byte, as library code does.
* **Arithmetic is 16-bit and signed.** The wrap-around you saw in `<FACT 10>` is the same in a game, so keep scores and counters small.
* **Version differences are real:** `UNDO` exists from version 5, the status line is a version 3 feature, and the number of objects, flags and properties is limited by the version (32 flags and 31 properties in version 3, 48 and 63 from version 4).

## Exercises

1. **More scenery.** Add a water wheel to the yard using the `SCENERY` macro from this chapter: `examine wheel` should describe it and `turn wheel` should print a refusal. Give it the synonyms `WHEEL` and `PADDLES`. Check that `x paddles` works.

2. **A better lantern.** Make the lantern run out of oil. Add a global `LANTERN-TURNS` and an interrupt `I-LANTERN` that you `QUEUE` with `-1` when the lantern is switched on and `DEQUEUE` when it is switched off; after 20 turns burning, switch it off (clearing both `ONBIT` and `LIGHTBIT`, and calling `<NOW-DARK?>`) and print a message. Test it with a scripted input and `check`. (The library's `DEQUEUE` is documented beside `QUEUE` in `lisp/zil/zillib/events.zil`.)

3. **A new puzzle.** Add a stuck window in the mill floor that can be broken with a heavy object: `break window with can`. You need a new syntax line (`<SYNTAX BREAK OBJECT WITH OBJECT (FIND TOOLBIT) (HAVE HELD CARRIED) = V-BREAK>`), a routine `V-BREAK` that refuses by default, and an action on the window that handles the verb when the second object is the oil can. Reward the player with 5 points and a change in the room description, and raise `MAX-SCORE` accordingly.

4. **Regression suite.** Write ten `check` tests for the mill covering every message the game can print (try unlocking with the lantern as the key; open the door twice; drop the lantern in the store; pull the lever before and after each step). Which messages come from the library and which from your routines? Does anything surprise you?

5. **MDL as a build tool.** Write an MDL function with `DEFINE` that takes a list of atoms and returns a string such as `"The map has 3 rooms: YARD, MILL-FLOOR, STORE"` (hint: `LENGTH`, `SPNAME` and `STRING`). Try it with `zil:eval-string`. Then write a `DEFMAC` that expands `<ROOM-COUNT>` into the literal number of entries in a list you define with `<SETG ROOMS '(YARD MILL-FLOOR STORE)>`, and use it inside a `TELL` in a routine.

## Where next

The reference for this chapter is the built-in manual (`:doc zil-manual`) and, for the machinery, `docs/design/zil.md` in the source tree. The library's source in `lisp/zil/zillib/` is the best documentation of what the verbs and flags mean: `verbs.zil` has every standard verb routine, `parser.zil` the parser, `events.zil` the interrupt queue and `scoring.zil` the scoring system. For the language itself, *Learning ZIL* (Steven Meretzky's manual for Infocom authors) and the ZILF manual are the classic references. Next in the book we leave the language toolkits for the chapters on Pascal and C, where programs are translated to Lisp in much the same way as the ZIL routines you have just seen.
