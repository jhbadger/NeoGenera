# 7. Sky, Speed and a Best Score

*In this chapter you will finish the game: a background computed by Lisp, a game that gets harder as you get better, and a reason to play again.*

The finished game is `examples/gameboy/stars.lisp`.

## A sky made by Lisp

An empty background looks unfinished. A night sky needs three kinds of tile, a faint dot, a twinkle and a hill, and then somebody has to scatter 300 squares by hand. Or something.

{{stars.lisp sky}}

`defdata` puts a table in the cartridge. The expression after the type is *ordinary Lisp*, all of it, run once by NeoGenera while the game is built. Here it makes numbers that look random and picks a tile for each: nothing for ten squares out of twelve, otherwise a dot or a twinkle. `(game-constant 'sky-dot)` is how Lisp code asks for the number of one of the game's tiles.

The console never sees this code. It sees 300 bytes.

Showing it is a matter of a few lines at the start of `play`:

{{stars.lisp play}}

With the screen off, the whole picture is drawn at once. `draw-map` copies the table to the background, and `fill-tiles` repeats the hill along the bottom.

![Star Catcher](images/stars-play.png)

## Harder, but not at once

A game that is the same after five minutes as after one is over after one. *Star Catcher* has eight levels of difficulty, and never mentions them:

{{stars.lisp level speeds level-speed drop-stars}}

For every eight stars you catch, the stars fall a little faster and come a little sooner. Three things about this are deliberate.

**It follows the score, not the clock.** Somebody who struggles stays where the game is right for them.

**It stops.** At level 7 the game is as hard as it gets. Beyond the point where a person can keep up, more speed isn't a challenge but an ending.

**It is a table.** You could compute the speed with a multiplication, but a table can be edited until it feels right, and the feel is never a straight line.

## A reason to play again

{{stars.lisp main}}

The best score is one variable and two lines, and it changes what a lost game means: not *you failed* but *nineteen; the best is twenty-two*. It lives in memory, so it is forgotten when the console is switched off. Cartridges that remember have a battery. If yours should, write `defsave` instead of `defram`, call `(load-game)` at the start and `(save-game)` when there is a new best.

![And once more](images/stars-over.png)

That is a finished game. It took about 130 lines, and uses an eighth of the cartridge.

### Exercises

1. Draw a moon from four tiles and put it in the sky.
2. Make the table `speeds` yours. Play until you lose five times, and write down the score each time. What do you want those numbers to be?
3. On the "Game over" screen, print "New best!" when it is one.
4. Show the best score on the title screen from the second game on.
