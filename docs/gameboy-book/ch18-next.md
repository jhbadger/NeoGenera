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

**The room runs out** (32 KB). `(defgame name :size 128)` makes a larger cartridge, and `:size 2048`, which is 2 MB, the largest, and the Tool Kit moves maps, tables and tiles to where there is room; `examples/gameboy/atlas.lisp` has eight worlds of 12 KB each, and `examples/gameboy/twinbrook.lisp` is a complete action adventure of that size, with 44 rooms, talking faces, story pictures, music and saved games. The code itself must still fit in 32 KB, and so must texts in quotes, but those can go in a table with `deftexts`. Before you reach for it, ask whether the game needs to be larger or only better.

**The game should be remembered.** Write `defsave` instead of `defram` for the variables that matter, `(save-game)` where the player rests, and `(load-game)` at the start. In Ember that would be the experience, the gold, the potions and eight yes-or-no answers. It is an evening's work, and a good first change to make to somebody else's game.

**It should be in colour.** The Game Boy Color of 1998 plays the old cartridges and has colours for new ones. Write `(defgame name :color t)`, define a few palettes and give them to your tiles, and nothing else in the game has to change:

```lisp
(defpalette leaves "#D0F090" "#80C848" "#308838" "#104020")
(deftiles hedge (:palette leaves) ".-++-++-" ...)
```

The same cartridge still runs on the old console, in greys. So design it in greys first: if you can't tell the lantern that is lit from the one that isn't without colour, neither can some of your players with it. `examples/gameboy/lanterns.lisp` is a small game to take apart, `examples/gameboy/twinbrook.lisp` a large one that has its palettes in tables, and `:doc gameboy-manual` has the rest.

**Music.** `play-tone` and `play-noise` are for effects. The console can play three notes at the same time and noise. A simple player is a table of notes and a countdown, called once in each frame, and that is a good project. The sound registers have their usual names, `rnr11` and so on, and `:doc gameboy-manual` lists what the language gives you.

## Letting others play

The `.gb` file is all there is. It runs in an emulator on nearly anything with a screen, including telephones. With a *flash cartridge*, a cartridge whose contents you can write yourself, it should also run on a real Game Boy.

> **Gotcha** "Should." The games in this book have been tested on two accurate emulators, but not on the console itself. Its screen is slower than yours, too, and smears whatever moves fast. If you make a game for the real thing, try it there early, and in bad light.

Put your name on the title screen. Say what you used and whose work you built on. If you show the game to somebody, remember Chapter 9: hand it over, and say nothing.

## One last thing

The people who made games for this console in 1989 had the same screen, the same two buttons, and often the same 32 kilobytes. They did not have an environment in which a level can be solved before it is played, or a thousand battles fought between two sips of tea. What they had was the question that you have now too: *what does the player do, and why is it fun?*

Press START.
