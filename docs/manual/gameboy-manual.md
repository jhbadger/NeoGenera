# The Game Boy Tool Kit

The Game Boy Tool Kit writes Game Boy games. You describe a game in a small typed Lisp, and `write-rom` compiles it to a
cartridge file (`.gb`) of 32 KB to 2 MB for the original Game Boy, in colour on a Game Boy Color if you like, which any emulator or flash cartridge can run. The Tool Kit does not play the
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

`examples/gameboy/` holds complete games: `bricks`, `stars`, `patrol`, `hopper`, `crates` and `ember`, `lanterns`, which is in colour, `atlas`, which fills a 128 KB cartridge, and `twinbrook`, a whole action adventure of 128 KB in colour, with saved games, after the novel *Snow Depth at Twinbrook* (its instruction booklet is `twinbrook/manual.pdf`). `fittingroom` is a dressing game of 128 KB for the Game Boy Color only, with 171 things to wear, saved games, and all its pictures drawn by Lisp functions while it is built. `lanterntide` is a pick-your-path story for the same console, with 21 endings and ten changes of shape; the whole story is one list, which is checked while the game is built. `bellwarden` is a game of tactics for it, with thirteen battles on a grid, a story and a camp between them, and battlefields painted from letters; it is a 256 KB cartridge with code in several banks. The guide *Writing Game Boy Games in NeoGenera*,
`docs/gameboy-book/Writing-Game-Boy-Games.epub`, is a tutorial that builds one of them step by step, and explains the design of the others.

## Definitions

| Form | What it defines |
|---|---|
| `(defgame name :title "TITLE" :font t :size 32 :color nil)` | a new game; the title in the cartridge header has at most 15 characters; the size is 32, 64, 128, 256, 512, 1024 or 2048 KB; `:color t` is for [colour](#colour) |
| `(defconst name value)` | a constant; `value` is evaluated by Lisp |
| `(defram name type value)` | a variable in memory, zero if `value` is omitted |
| `(defsave name type value)` | a variable that `save-game` keeps when the console is switched off |
| `(defdata name type value)` | a table in the ROM; `value` is a list or vector computed by Lisp |
| `(deftexts name "..." ...)` | a table of texts, for `print-text` and `text-char` |
| `(deftiles name "..##...." ...)` | 8x8 tiles, drawn with `.` `-` `+` `#` or `0` `1` `2` `3`; `name` is the number of the first |
| `(deftiles name (:png "file.png"))` | tiles from a picture (any PNG that is not interlaced); the brightest pixels are colour 0 |
| `(deftiles name (:set forest) ...)` | tiles that are only there after `(load-tiles forest)` |
| `(defpalette name "#FFFFFF" "#80C848" "#308838" "#104020")` | four colours, in a game with `:color t` |
| `(deftiles name (:palette leaves) ...)` | tiles that are shown in those colours |
| `(defmap name ((#\# wall) (#\. 0)) "##.#" ...)` | a map of tiles drawn as strings |
| `(defroutine name ((a u8) (b fix)) (:returns u8) body...)` | a routine |
| `(defcode name ((a u8)) instructions...)` | a routine in assembly language |
| `(defgbmacro name (args) body...)` | a macro, written in ordinary Lisp |
| `(defpool name count (field type)...)` | a pool of things such as enemies or shots |

A game can show 128 tiles of its own at a time; those in sets take turns (see [Larger cartridges](#larger-cartridges)). They are loaded before `main` starts, pictures wider or higher than 8 pixels being cut into tiles left to right and top to bottom.

Lisp code that computes a table can ask for the value of a constant or the number of a tile with `(game-constant 'name)`.

## The Tile Designer

`:Design Tiles` opens a window for drawing tiles; so does `F9 A`. A name and a size can follow, as in `:Design Tiles hero 16x16`. From Lisp it is
`(gb:design-tiles 'hero 16 16)`. In the editor, `C-c C-t` with the cursor in a `deftiles` form opens that drawing.

The size can be any multiple of 8 each way. **Size** offers 8x8, 8x16, 16x8, 16x16, 24x24 and 32x32, and *Other...* asks for another, such as `24x40`.
A drawing keeps its top left corner when its size changes. One that is larger than the window scrolls. Lines mark the borders of the 8x8 tiles, and the
drawing is also shown in small, repeated when there is room, which shows whether a background tile joins up with itself.

With the mouse, the left button draws, the right one erases and the middle one takes the shade under it. Lines and boxes are dragged. The buttons
have these keys:

| Key | Action |
|---|---|
| arrows, Space | move the cursor; use the tool there. The pen draws, or clears a pixel that is already drawn; a line or box takes a Space at each end, and Escape gives it up |
| `d` | pen down: the arrow keys draw as they move |
| `0` `1` `2` `3`, `i` | choose the shade; take the shade under the cursor |
| `x` | erase the pixel under the cursor |
| `p` `l` `b` `f` | pen, line, box, fill |
| `m` | mirror: everything drawn also appears on the other side (left-right, top-bottom, both, off) |
| `h` `v` `t` | flip left-right, flip top-bottom, turn a quarter to the right |
| Shift and arrows | shift the drawing; what leaves on one side comes in on the other |
| `u` `r` `c` | undo, redo, clear |
| `s` `n` `g` | size, name, tile borders on or off |
| `o` | open other tiles, from the source in the editor or from the game being built |
| `w` | write to the editor |
| `y` | copy the `deftiles` form, for `C-y` in the editor or another program |
| `a` | add to the game being built; if that game has the palette of the tiles, they are drawn in its colours |
| `q` | close; asks for a second `q` if the drawing has changes that were not written or copied |

*Write to editor* replaces the `deftiles` form of the same name in the game's source, or adds one if there is none. If the number of rows is unchanged,
comments in the form stay. It is one change to undo in the editor, and the file is only written when you save it there.

*Add to game* changes the game in memory and not its source, so that the next `write-rom` or `play-rom` shows the drawing. Tiles that
are defined again with the same number of tiles keep their numbers. This also goes for a `deftiles` form evaluated again in the editor.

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
| `(print-text x y texts i)`, `(text-char texts i n)` | print text `i` of a table made by `deftexts`; its character `n`, 0 after the last |
| `(copy-table table array)` | copy a whole table to a variable |
| `(load-tiles set)` | put a set of tiles in place of another |
| `(save-game)`, `(load-game)`, `(saved-game-p)`, `(erase-save)` | see [Saving](#saving) |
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

## Saving

Variables defined with `defsave` instead of `defram` can be kept in the cartridge, in memory with a battery:

```lisp
(defsave gold u16 10)
(defsave has-key bool)

(defroutine main ()
  (if (load-game) (print-at 0 0 "WELCOME BACK") (print-at 0 0 "A NEW GAME"))
  ...
  (when (pressed start) (save-game)))
```

`(save-game)` stores all of them. `(load-game)` brings them back and is true, or leaves them alone and is false if nothing good was saved.
`(saved-game-p)` only asks, and `(erase-save)` forgets. A save has at most 4,092 bytes.

There are two copies of a save, with checksums, and the good one is written last, so whenever the power goes one of them is whole. If you change the names, types or
order of the `defsave` variables, saves of the older version are not loaded.

Emulators keep the battery's memory in a file beside the ROM, usually `.sav` or `.srm`. An emulator's own save states work with every game and need none of this.

## Larger cartridges

`(defgame name :size 64)` makes a larger cartridge; the size can be 64, 128, 256, 512, 1024 or 2048, which is 2 MB. `examples/gameboy/atlas.lisp` is one of 128 KB. The console sees only 32 KB at a time; the rest are *banks* that
take turns. What fits stays in the first 32 KB, and the Tool Kit moves the rest to the other banks: first tables, maps, texts and tiles, and if
the code is still too much when all of them are gone, routines. `write-rom` says what was moved. If the cartridge is too small, the error names a size that is enough.

`aref`, `draw-map`, `print-text`, `text-char`, `load-tiles` and `copy-table` find tables where they are, also in interrupt routines.

* A table is not moved if the game uses its address, with `address-of` or in assembly code, or if it is defined with `:near t` at the end of its `defdata`.
* One table can have at most 16 KB to be moved. Split a larger world into several maps.
* Reading an element of a moved table takes about 33 machine cycles more, or about 45 once routines have been moved too. For a table that is read many times in a frame, use `:near t`, or
  copy it to a variable with `copy-table`.

### Code in several banks

Nothing in the source changes when routines are moved: a call to a routine in another bank is written like any other. Then only the first 16 KB are always there, and hold

* the start-up code and all routines made with `defcode`;
* tables that cannot be moved;
* texts in quotes, except those that are written in a `print-at`, which can be in any bank. For a game with many words, use `deftexts`;
* the library and the routines called from the most places, as far as there is room.

If that is too much, the build stops and says by how many bytes. The other routines are placed so that those that call each other tend to be in the same bank, where a call costs
nothing extra. A call to another bank takes about 50 machine cycles more, of the 17,500 in a frame. For a routine that is called many times in a frame, write `(:near)` before its body to keep it in the first 16 KB:

```lisp
(defroutine distance ((a u8) (b u8)) (:returns u8) (:near)
  (if (> a b) (- a b) (- b a)))
```

One routine can have at most 16 KB. A game must not write to the addresses below `8000` that switch banks; the Tool Kit does that.

More room does not mean more tiles at once. Give the tiles of each place a set, and load it on the way in:

```lisp
(deftiles tree  (:set forest) "..####.." ...)
(deftiles rock  (:set cave)   ".######." ...)

(load-tiles cave)
```

Sets are numbered from 255 down and other tiles from 128 up, and the largest set and the other tiles together cannot be more than 128. Loading is fast while the screen is off;
while it is on, it takes up to 52 frames.

## Colour

With `(defgame name :color t)` a game is in colour on a Game Boy Color, and in the usual greys on the original. It is the same cartridge, and
mostly the same program: colours belong to *tiles*, and whatever draws a tile draws it in its colours.

```lisp
(defgame garden :color t)

(defpalette leaves "#D0F090" "#80C848" "#308838" "#104020")
(defpalette coat (:only sprites) white "#F8C898" "#C83830" "#281828")

(deftiles hedge    (:palette leaves) ".-++-++-" ...)
(deftiles gardener (:palette coat)   "..####.." ...)
```

After that, `set-tile`, `fill-tiles`, `draw-map` and `put-sprite` need no change. `examples/gameboy/lanterns.lisp` is a complete game whose garden goes from
day to dusk to night.

A palette has four colours, from that of `.` to that of `#`. A colour is `"#RRGGBB"`, a list `(red green blue)` from 0 to 255, or one of `white black gray
light-gray dark-gray red orange yellow green cyan blue purple pink brown cream`. The console shows 32 steps of each, so similar colours may come out the same. In a sprite the
first colour is transparent.

The console has **8 palettes for the background and 8 for sprites**. A palette is in both, unless you write `(:only background)` or `(:only sprites)`
before its colours, which leaves more room. One is there already: `default`, four greys, for the letters and for tiles without a palette. Define `default` yourself to colour the text.

| Form | Effect |
|---|---|
| `color-screen` | a `bool`: is this a Game Boy Color? |
| `(defpalette dusk (:for leaves) ...)`, `(load-palette dusk)` | other colours for the tiles of `leaves`; `(load-palette leaves)` brings the first ones back |
| `(set-color leaves 2 (rgb 255 0 0))` | change one colour, 0 to 3; `rgb` takes numbers, not variables |
| `(set-brightness n)` | 0 is black, 4 normal and 8 white, for fading in and out. It works on both consoles; on the original it sets `rbgp`, `robp0` and `robp1`, 4 being `#xE4` |
| `(set-colored-tile x y tile attributes)` | a tile in another palette than its own; `attributes` is the name of a palette, combined by `logior` with `+flip-x+`, `+flip-y+` or `+behind+`, which for a tile means in front of all sprites |
| `(put-sprite n x y tile (logior coat +flip-x+))` | the same for a sprite; without a palette among the flags, or with number 0, it has the tile's |
| `(set-tile-palette tile count palette)` | from now on `count` tiles from `tile` have that palette. What is on the screen keeps its colours until it is drawn again |
| `palette-data`, `tile-palettes`, `(show-palettes)` | for games that load their own tiles and palettes from tables: the 128 bytes of all colours, two for each, first the 8 palettes of the background and then those of the sprites; the palette of each of the 256 tiles; and what makes changes to `palette-data` appear. `(color-bytes "#FFFFFF" red ...)` gives such bytes for a `defdata` |
| `(double-speed)` | make the processor twice as fast, on a Game Boy Color only. Frames and sound stay as they are; the timer runs twice as fast |

* `rbgp`, `robp0`, `robp1` and `+palette-1+` have no effect in colour. To fade, use `set-brightness`; to make something flash, give `put-sprite` another palette.
* `poke` into video memory writes a tile without its colours. `set-byte` does both, also for the window's map at `#x9C00`.
* New colours appear in the next frame. Tiles waiting to be drawn then wait one frame longer. While the brightness is not 4, each change of a colour takes a whole frame of computing.
* A game that starts itself again by jumping to `#x0100` must first put `#x11` in `a` on a Game Boy Color and something else on the original, as the console does; that is how the start-up code tells them apart.
* A picture from a PNG file gets the closest colours of its palette. With several, `(deftiles view (:palette sky leaves sand) (:png "view.png"))`, each tile of the
  picture has the one that suits it best. The Tool Kit does not make up palettes from a picture.
* In a game that needs colour, write `:color :only`, which marks the cartridge as one for the Game Boy Color. An original console still starts it, so ask
  `color-screen` and say so on the screen.
* Colour takes about 590 bytes of variables and 400 to 600 of code.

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

* Cartridges have at most 2 MB. A routine, or a table that can be moved, has at most 16 KB.
* Of the Game Boy Color, the second 256 tiles, the additional memory and the fast copying of video memory are not used by the library; the registers `rvbk`, `rsvbk` and `rhdma1` to `rhdma5` are available. Without `:color`, a Game Boy Color shows a game in its compatibility colours.
* The sound routines play single tones and noise; there is no music player. The sound registers are available.
