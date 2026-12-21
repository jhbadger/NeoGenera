# The Game Boy Tool Kit

The Game Boy Tool Kit writes Game Boy games. You describe a game in a small typed Lisp, and `write-rom` compiles it to a
32 KB cartridge file (`.gb`) for the original Game Boy, which any emulator or flash cartridge can run. The Tool Kit does not play the
game itself; use an emulator such as RetroArch, mGBA, SameBoy or BGB.

The language looks like Lisp but compiles straight to the console's processor. There are no lists, closures or garbage collector in the
finished game, because the machine has 8 KB of memory. All of Lisp is available *while the game is built*: macros are Lisp
functions, and tables are computed by Lisp code.

## A first game

```lisp
(in-package :gb-user)
(defgame hello)

(deftiles ball "..####.." ".######." "########" "########" "########" "########" ".######." "..####..")
(defram x ufix 20)
(defram dx fix 1.5)

(defroutine main ()
  (print-at 3 4 "Hello")
  (loop
    (wait-frame)
    (incf x dx)
    (when (or (> x 150) (< x 10)) (setf dx (- dx)))
    (put-sprite 0 (int x) 60 ball)))

(write-rom "hello.gb")
```

`defgame` starts a game, and the definitions after it belong to that game until the next `defgame`. The game begins at the routine
`main`. Evaluating a definition again replaces it, so you can change one routine in the editor and call `write-rom` again. Routines that
`main` never reaches are left out of the ROM and are not checked for errors.

`examples/gameboy/` holds complete games: `bricks`, `stars`, `patrol`, `hopper`, `crates` and `ember`. The guide *Writing Game Boy Games in NeoGenera*,
`docs/gameboy-book/Writing-Game-Boy-Games.epub`, is a tutorial that builds one of them step by step, and explains the design of the others.

## Definitions

| Form | What it defines |
|---|---|
| `(defgame name :title "TITLE" :font t)` | a new game; the title in the cartridge header has at most 15 characters |
| `(defconst name value)` | a constant; `value` is evaluated by Lisp |
| `(defram name type value)` | a variable in memory, zero if `value` is omitted |
| `(defdata name type value)` | a table in the ROM; `value` is a list or vector computed by Lisp |
| `(deftiles name "..##...." ...)` | 8x8 tiles, drawn with `.` `-` `+` `#` or `0` `1` `2` `3`; `name` is the number of the first |
| `(deftiles name (:png "file.png"))` | tiles from a picture; the brightest pixels are colour 0 |
| `(defmap name ((#\# wall) (#\. 0)) "##.#" ...)` | a map of tiles drawn as strings |
| `(defroutine name ((a u8) (b fix)) (:returns u8) body...)` | a routine |
| `(defcode name ((a u8)) instructions...)` | a routine in assembly language |
| `(defgbmacro name (args) body...)` | a macro, written in ordinary Lisp |
| `(defpool name count (field type)...)` | a pool of things such as enemies or shots |

A game can define 128 tiles. They are loaded before `main` starts, pictures wider or higher than 8 pixels being cut into tiles left to right and top to bottom.

Lisp code that computes a table can ask for the value of a constant or the number of a tile with `(game-constant 'name)`.

## Types

| Type | Values |
|---|---|
| `u8`, `u16` | 0 to 255, 0 to 65535 |
| `i8`, `i16` | -128 to 127, -32768 to 32767 |
| `ufix`, `fix` | fixed point with 8 bits of fraction: 0 to 255.996, -128 to 127.996 |
| `bool` | `t` or `nil` |
| `(array type n)`, `(array type rows columns)` | variables and tables only |

Use `ufix` for positions on the screen (which is 160 pixels wide) and `fix` for speeds; the two can be added.

* Arithmetic wraps at the size of its operands: with `x` a `u8` holding 200, `(+ x 100)` is 44, whatever it is stored in. Write
  `(+ (u16 x) 100)` for 300.
* A byte becomes a word by itself where nothing is lost. Any other conversion must be written: `(u8 w)`, `(i16 x)`, `(fix n)`. From fixed
  point, `int` and the integer types give the integer part, and `raw` gives the 16 bits.
* **A condition must be a comparison or a `bool`.** Zero is not false in Lisp, and to avoid the doubt `(when n ...)` with a number is an error: write `(/= n 0)`.
* Signed and unsigned numbers of the same size cannot be compared.

## Routines

The body of a routine can use:

* `let`, `let*` with `(name value)` or `(name type value)`; `setf`, `setq`, `incf`, `decf`; `progn`
* `if`, `when`, `unless`, `cond`, `case`, `and`, `or`, `not`
* `loop` (forever), `while`, `dotimes`; `(return)` leaves the loop and `(return-from routine value)` the routine
* `+ - * 1+ 1- min max abs`; `truncate`, `rem`, `floor`, `mod`; `logand logior logxor lognot logtest ash`
* `= /= < > <= >= zerop plusp minusp`, with two arguments
* `(aref table i)`, `(aref map row column)`, `(length table)`, `(array-dimension map 0)`; subscripts are not checked when the game runs, except constants
* `(peek address)`, `(peek16 address)`, `(poke address value)`, `(address-of table)`, `(lo word)`, `(hi word)`
* `(asm instructions...)` for assembly language in the middle of a routine

**Routines cannot be recursive.** Each variable has a fixed place in memory, which is much faster on this processor than a stack; the Tool Kit
shares the places among routines that are never active together, and reports a cycle of calls as an error.

Multiplying by a power of two is a shift. Other multiplications take roughly 100 to 300 machine cycles and divisions 100 to 550, out of 17,556 in a frame.
Dividing by zero gives a meaningless number.

A text such as `"Hello"` is the address of its characters, a `u16`, which is what `print-at` takes.

## The library

| Form | Effect |
|---|---|
| `(wait-frame)` | wait for the next frame (there are about 60 a second) and read the buttons |
| `(held left)`, `(pressed a)` | is the button down; was it pressed since the last frame. `a b select start left right up down`; several mean any of them |
| `(put-sprite n x y tile flags)` | show sprite `n` (0 to 39) with its top left corner at `x`, `y`; `flags` may be `+flip-x+`, `+flip-y+`, `+behind+`, `+palette-1+` combined with `logior` |
| `(hide-sprite n)`, `(hide-sprites)` | |
| `(set-tile x y tile)` | change a tile of the background, 32 by 32 tiles of which 20 by 18 show |
| `(fill-tiles x y width height tile)`, `(draw-map map x y)`, `(clear-screen)` | |
| `(print-at x y "text")`, `(print-number x y n digits)` | characters 32 to 126 are the tiles with those numbers |
| `scroll-x`, `scroll-y` | variables: the pixel of the background shown at the top left |
| `(screen-off)`, `(screen-on)` | drawing a whole screen is much faster with the screen off |
| `(random-byte)`, `(random-below n)` | |
| `(play-tone hz decay)`, `(play-noise kind decay)` | a sound that dies away, faster for a small `decay` (1 to 7); `hz` must be a number, not a variable |
| `(spawn pool :field value ...)` | put a new member in a pool; its number, or 255 if the pool is full |
| `(despawn pool i)`, `(do-pool (i pool) body...)`, `(pool-field i)` | free a member; do the body for each one in use; a field, which can be set |

Video memory can only be written at certain moments. `set-tile` and everything built on it wait their turn: while the screen is on, up to 40
changes are made in each frame, and a routine that asks for more waits. Writing to video memory yourself with `poke` is not protected; use `(set-byte address value)`.

The hardware registers are byte variables with their usual names: `rlcdc`, `rbgp`, `robp0`, `rwx`, `rnr11`, `rdiv`, `rtac` and so on.

`(defroutine name () (:interrupt kind) ...)` runs at the interrupts `vblank`, `stat`, `timer`, `serial` or `joypad`. Such a routine must be
short, and it cannot call a routine with variables that the main program also calls.

## Assembly language

```lisp
(defcode sum ((address u16) (count u8))
  (:returns u8)
  (ld a (mem address)) (ld l a) (ld a (mem (+ address 1))) (ld h a)
  (ld a (mem count)) (ld b a)
  (xor a)
  next (add (hl)) (inc hl) (dec b) (jr nz next)
  (ret))
```

Instructions are lists with the usual mnemonics. `(hl)`, `(hl+)`, `(hl-)`, `(bc)`, `(de)` and `(c)` are memory through registers and `(mem x)`
is memory at an address; `ldh` is chosen automatically. A symbol by itself is a label. Parameters are variables in memory. A byte is returned
in `a` and a word in `hl`, and all registers may be changed.

## Writing and running the ROM

* `(write-rom "game.gb")` compiles the game and writes the file, and beside it `game.sym` with the names of routines and variables, which the
  debuggers of BGB, SameBoy, Emulicious and others read. It prints how much room is left.
* `(build-rom)` compiles without writing; `(rom-listing rom 'main)` prints the machine code of a routine.
* `(play-rom "game.gb")` writes the file and starts your emulator, once `*emulator*` says how:

```lisp
(setq gb:*emulator* '("open" "-n" "-a" "RetroArch" "--args" "-L" "/path/to/cores/gambatte_libretro.dylib" :rom))
```

Outside `gb-user`, use the prefix `gb:`, as in `(gb:write-rom "game.gb")`. Names in a game are compared by spelling, so a game can be written in any package.

## Limits

* Cartridges are 32 KB, with no memory bank switching and no battery-backed saves.
* The original Game Boy only: a Game Boy Color runs the games in its compatibility colours.
* The sound routines play single tones and noise; there is no music player. The sound registers are available.
