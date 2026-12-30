# Appendix A: The Language at a Glance {.unnumbered}

The complete reference is `:doc gameboy-manual`.

## Definitions

| Form | Defines |
|---|---|
| `(defgame name :title "TITLE" :size 32)` | a new game, of 32, 64, 128, 256, 512, 1024 or 2048 KB |
| `(defconst name value)` | a constant, computed by Lisp |
| `(defram name type value)` | a variable |
| `(defsave name type value)` | a variable that `save-game` keeps |
| `(defdata name type value)` | a table in the cartridge, computed by Lisp; `:near t` at the end keeps it in the first bank |
| `(deftexts name "text"...)` | a table of texts |
| `(deftiles name rows...)` or `(deftiles name (:png "file"))` | tiles; `C-c C-t` or `:Design Tiles` draws them in a window |
| `(deftiles name (:set forest) rows...)` | tiles that `(load-tiles forest)` loads |
| `(defmap name ((#\# tile)...) rows...)` | a map of tiles |
| `(defroutine name ((x u8)...) (:returns type) body...)` | a routine; `(:near)` before the body keeps it in the first bank of a larger cartridge |
| `(defpool name count (field type)...)` | a pool |
| `(defgbmacro name (args) body...)` | a macro of the game language |
| `(defcode name ((x u8)...) instructions...)` | a routine in assembly language |

## Inside a routine

| Kind | Forms |
|---|---|
| Variables | `let` `let*` with `(name value)` or `(name type value)`; `setf` `incf` `decf` |
| Decisions | `if` `when` `unless` `cond` `case` `and` `or` `not` |
| Repetition | `loop` `while` `dotimes` `do-pool`; `(return)` `(return-from name value)` |
| Arithmetic | `+` `-` `*` `1+` `1-` `min` `max` `abs` `truncate` `rem` `floor` `mod` `ash` |
| Bits | `logand` `logior` `logxor` `lognot` `logtest` |
| Comparison | `=` `/=` `<` `>` `<=` `>=`, always of two things |
| Conversion | `(u8 x)` `(i8 x)` `(u16 x)` `(i16 x)` `(fix x)` `(ufix x)` `(int x)` |
| Tables | `(aref table i)` `(aref map row column)` `(length table)` |

## The library

| Form | Effect |
|---|---|
| `(wait-frame)` | wait for the next frame and read the buttons |
| `(held button)` `(pressed button)` | is it down; did it just go down |
| `(put-sprite n x y tile flags)` | show sprite `n`; flags `+flip-x+` `+flip-y+` `+behind+` `+palette-1+` |
| `(hide-sprite n)` `(hide-sprites)` | |
| `(set-tile x y tile)` | change a tile of the background |
| `(fill-tiles x y width height tile)` | fill a rectangle |
| `(draw-map map x y)` `(clear-screen)` | |
| `(print-at x y "text")` `(print-number x y n digits)` | |
| `(print-text x y texts i)` `(text-char texts i n)` | text `i` of a table; its character `n` |
| `(save-game)` `(load-game)` `(saved-game-p)` `(erase-save)` | the `defsave` variables |
| `(load-tiles set)` `(copy-table table array)` | |
| `(screen-off)` `(screen-on)` | for drawing a lot at once |
| `scroll-x` `scroll-y` | where the screen lies on the background |
| `(random-byte)` `(random-below n)` | |
| `(play-tone hertz decay)` `(play-noise kind decay)` | |
| `(spawn pool :field value...)` `(despawn pool i)` | |
| `(set-byte address value)` | write to video memory safely |

## While building

| Form | Effect |
|---|---|
| `(gb:write-rom "game.gb")` | write the cartridge |
| `(gb:play-rom "game.gb")` | write it and start `gb:*emulator*` |
| `(gb:game-constant 'name)` | the value of a constant or the number of a tile, for Lisp code |
| `(gb:rom-listing (gb:build-rom) 'routine)` | print the machine code |
