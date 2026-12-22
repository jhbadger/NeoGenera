# 2. The Machine in Ten Minutes

*In this chapter you will learn what a Game Boy can draw, how time passes in a game, and what kinds of number there are. Nothing else about the hardware is needed for the rest of the book.*

## Everything is a tile

The console never draws a pixel. It draws *tiles*: pictures of 8 by 8 pixels in four shades. You describe a tile by drawing it:

```lisp
(deftiles star
  "...##..."
  "...##..."
  "########"
  ".######."
  "..####.."
  ".######."
  ".##..##."
  "##....##")
```

The four shades are written `.` `-` `+` `#`, from lightest to darkest. `star` becomes a number: the place of the tile among the ones your game has. A picture that is wider or higher is cut into tiles for you, left to right and then top to bottom, and the name is the number of the first.

You don't have to type the rows. Put the cursor in the form and press `C-c C-t`, and the drawing opens in the *Tile Designer*:

![The Tile Designer, with the star in large and, on the right, as a pattern](images/designer.png)

The left mouse button draws and the right one erases; `0` to `3` choose the shade. From the keyboard, the arrows move and Space draws, or clears a pixel that is already there. `w` writes the drawing back into your source. `:Design Tiles hero 16x16` starts a new one, and **Size** changes the size of any drawing: 8x8, 8x16, 16x16, or whatever multiple of eight you like. `:doc gameboy-manual` lists the other keys.

You have 128 tiles of your own, and another set that is used for the font. Tiles 32 to 126 are the letters, by their character codes, which is why printing a word on this console is nothing but placing tiles.

Tiles reach the screen in two ways.

**The background** is a grid of 32 by 32 tiles, of which the screen shows 20 by 18. `(set-tile x y tile)` changes one square of the grid. The variables `scroll-x` and `scroll-y` say which pixel of the background is at the top left of the screen; changing them slides the whole picture, at no cost.

**Sprites** are tiles that float over the background, at any pixel. There are 40, numbered 0 to 39. `(put-sprite n x y tile)` shows one. In a sprite the lightest shade is transparent.

> **Gotcha** At most ten sprites can appear on the same line of the screen. The console leaves out the rest. Games of the time that flicker are games that take turns.

There is a third layer, **the window**, a second background that lies over the first and does not scroll. We will use it in Part III to keep a score still while the world moves.

## Everything happens in frames

The screen is redrawn about sixty times a second. A game is a loop that runs once for each of these *frames*: look at the buttons, move everything a little, put the sprites in their new places, wait for the next frame.

```lisp
(defroutine main ()
  (loop
    (wait-frame)
    (move-things)
    (draw-things)))
```

`wait-frame` does the waiting, and it also reads the buttons. After it, `(held left)` says whether a button is down now, and `(pressed a)` whether it went down since the last frame. Use `held` for walking and `pressed` for jumping.

The processor can do 17,556 machine cycles of work between one frame and the next. An addition takes a handful; a multiplication may take two hundred. If the work of a frame does not fit, the game does not crash. It just runs at half speed for that frame, and the player sees it stutter.

> **Note** Video memory can only be written at certain moments. The library takes care of this: while the screen is on, `set-tile` puts the change in a queue, and up to 40 changes are made between frames. To draw a whole screen, turn the screen off first with `(screen-off)`; then there is no waiting.

## Numbers have sizes

In Lisp a number is as big as it needs to be. The Game Boy's processor works on *bytes*, and so every variable in a game has a type:

| Type | Holds | Good for |
|---|---|---|
| `u8` | 0 to 255 | nearly everything |
| `i8` | -128 to 127 | small differences |
| `u16`, `i16` | up to 65,535, or 32,767 either way | scores |
| `ufix` | 0 to 255.996, in steps of 1/256 | positions |
| `fix` | -128 to 127.996, in steps of 1/256 | speeds |
| `bool` | `t` or `nil` | yes or no |

Two rules follow, and they will surprise you once each.

**Arithmetic wraps round.** If a `u8` holds 0 and you take 1 away, it holds 255.

**Mixing kinds must be said.** Where nothing can be lost, a byte becomes a word by itself. Everything else you write: `(int x)` for the whole part of a fraction, `(ufix n)` to make one, `(u16 n)` to widen a byte. If you forget, the compiler tells you:

```text
In MAIN: U8 and FIX cannot be combined; convert one with (fix ...)
```

## What isn't there

There are no lists, no closures, no garbage collector in the finished game, and a routine cannot call itself. All of Lisp *is* available while the game is being built, though, and that turns out to be the interesting part. A table can be computed. A level can be checked, or solved, before the cartridge exists. Watch for this in the later chapters: the small machine runs the game, and the large one does the thinking in advance.

### Exercises

1. Draw a tile of your own initial, in the Tile Designer or by typing. Which is harder, making it recognisable or making it look good?
2. How many tiles does a full-screen picture need, if no two parts are alike? How many do you have?
3. A `u8` holds 250. What does it hold after `(incf x 10)`?
