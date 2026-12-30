# Part VI: Afterwards {.unnumbered}

# 18. Your Own Game

*In this chapter: a way to begin, what to do when you reach the limits, and how to let others play.*

## A way to begin

Don't start with an empty file. Start with the game in this book that is closest to your idea, and change it until it is yours.

1. **Write the sentence.** "You are a lighthouse keeper and guide ships with a beam."
2. **Make the verb**, with squares for pictures. One evening. If it isn't a little bit fun already, change the verb, not the pictures.
3. **Add losing, winning and starting again.** Now it is a game. Give it to somebody.
4. **Make three levels**, or three minutes: something easy, something new, something hard. Three are enough to show whether there are twenty in it.
5. **Draw, and make noises.** It is tempting to do this first. It's more fun later, when you know what will stay.
6. **Take something out.** There is always something.

## Pictures from elsewhere

If you'd rather draw with a paint program than with the Tile Designer, `deftiles` reads PNG files:

```lisp
(deftiles hero (:png "hero.png"))
```

The brightest pixels become the lightest shade. The width and the height must be multiples of eight, and the drawing should have only four greys.

## The limits you may meet

**The tiles run out** (128). Look for tiles that are the same, or the same when flipped. If a title picture and the game don't need to be there at the same time, put each group in a set, `(deftiles tree (:set forest) ...)`, and call `(load-tiles forest)` when it is wanted.

**The time runs out.** Not everything has to happen in each frame. Let half of the enemies think in even frames and the other half in odd ones; nobody will see it. Replace multiplications by tables. For the innermost piece of a slow routine there is `defcode`, which takes assembly language.

**The room runs out** (32 KB). Make the cartridge larger: `(defgame name :size 64)`, and so on up to `:size 2048`, which is 2 MB. The next section tells what happens then. Before you reach for it, ask whether the game needs to be larger or only better.

**The game should be remembered.** Write `defsave` instead of `defram` for the variables that matter, `(save-game)` where the player rests, and `(load-game)` at the start. In Ember that would be the experience, the gold, the potions and eight yes-or-no answers. It is an evening's work, and a good first change to make to somebody else's game.

**It should be in colour.** The Game Boy Color of 1998 plays the old cartridges and has colours for new ones. Write `(defgame name :color t)`, define a few palettes and give them to your tiles, and nothing else in the game has to change:

```lisp
(defpalette leaves "#D0F090" "#80C848" "#308838" "#104020")
(deftiles hedge (:palette leaves) ".-++-++-" ...)
```

The same cartridge still runs on the old console, in greys. So design it in greys first: if you can't tell the lantern that is lit from the one that isn't without colour, neither can some of your players with it. `examples/gameboy/lanterns.lisp` is a small game to take apart, `examples/gameboy/twinbrook.lisp` a large one that has its palettes in tables, and `:doc gameboy-manual` has the rest.

**Music.** `play-tone` and `play-noise` are for effects. The console can play three notes at the same time and noise. A simple player is a table of notes and a countdown, called once in each frame, and that is a good project. The sound registers have their usual names, `rnr11` and so on, and `:doc gameboy-manual` lists what the language gives you.

## A larger cartridge

The processor sees only 32 KB of the cartridge at a time. A larger one is cut into *banks* of 16 KB. The first is always there, and the others take turns in a window behind it. On most systems for making Game Boy games, you decide what goes in which bank, and switch banks yourself, and forget to, and spend an evening finding out where.

Here you write a number:

```lisp
(defgame saga :title "SAGA" :size 512)
```

The size is 32, 64, 128, 256, 512, 1024 or 2048. The Tool Kit fills the first 32 KB as before. What does not fit goes to the other banks, in this order:

1. **Tiles, maps, tables and `deftexts`.** `aref`, `draw-map`, `print-text` and `load-tiles` find them where they are. Two examples to take apart: `examples/gameboy/atlas.lisp` has eight worlds of 12 KB each, and `examples/gameboy/twinbrook.lisp` is a complete action adventure in 128 KB, with 44 rooms, talking faces, story pictures, music and saved games.
2. **Routines**, if the code is still too much when all the tables are gone. A call to a routine in another bank looks like any other call. `examples/gameboy/bellwarden.lisp`, a game of tactics with thirteen battles, is an example: 256 KB, with half of its code in other banks, though no routine says where it goes.

`write-rom` tells you what went where:

```
saga.gb: 14210 bytes of code and tables in the first 16 KB, 1838 free; 2101 bytes of variables
In other banks: 38571 bytes of code, font, tiles, world, people; 391204 bytes free there
```

It isn't entirely free. Reading a number from a table in another bank takes about 35 to 45 machine cycles more, and calling a routine there about 50. Once in a frame, nobody will notice. In a loop over forty sprites, you might. The Tool Kit keeps the library, and the routines that are called from the most places, in the bank that is always there. If you know better, say so:

```lisp
(defdata sine u8 (sine-values) :near t)
(defroutine move-bullet ((i u8)) (:near) ...)
```

Three things must be in those first 16 KB once the code is divided: routines made with `defcode`, tables that are `:near` or whose address you take, and texts in quotes that you do more with than print. So put the many words of a long story in `deftexts`. And no routine and no table can be larger than 16 KB, which you will not miss.

> **Gotcha** A larger cartridge is not a larger console. There are still 8 KB for variables, 40 sprites, and 128 tiles at a time, however many wait in the cartridge.

> **Try it** Take a game of yours that fits in 32 KB, give it `:size 64`, and build it. Nothing has moved. Now add a map of 100 by 100 tiles, and then another two, and watch the last line `write-rom` prints.

## Letting others play

The `.gb` file is all there is. It runs in an emulator on nearly anything with a screen, including telephones. With a *flash cartridge*, a cartridge whose contents you can write yourself, it should also run on a real Game Boy.

> **Gotcha** "Should." The games in this book have been tested on two accurate emulators, but not on the console itself. Its screen is slower than yours, too, and smears whatever moves fast. If you make a game for the real thing, try it there early, and in bad light.

Put your name on the title screen. Say what you used and whose work you built on. If you show the game to somebody, remember Chapter 9: hand it over, and say nothing.

## One last thing

The people who made games for this console in 1989 had the same screen, the same two buttons, and often the same 32 kilobytes. They did not have an environment in which a level can be solved before it is played, or a thousand battles fought between two sips of tea. What they had was the question that you have now too: *what does the player do, and why is it fun?*

Press START.
