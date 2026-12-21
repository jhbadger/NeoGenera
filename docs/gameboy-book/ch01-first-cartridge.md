# Part I: A First Game {.unnumbered}

*Star Catcher*, from an empty screen to a finished game.

# 1. A First Cartridge

*In this chapter you will learn how to turn a few lines of Lisp into a cartridge, how to run it, and how the everyday loop of changing a game and trying it works.*

## Words on a screen

Here is a complete Game Boy game. It is not much of a game, but it is complete.

{{tutorial/step1.lisp *}}

Four things are happening.

`(in-package :gb-user)` puts you in the package where the names of the game language live.

`(defgame stars :title "STARS")` starts a new game. Every definition after it belongs to that game, until another `defgame`. The title goes into the header of the cartridge, where emulators and the console itself can find it.

`(defroutine main () ...)` defines a *routine*. A routine looks like a function, but it is not a Lisp function: nothing in it runs in NeoGenera. It is compiled for the Game Boy's processor. The console starts at the routine called `main`.

`(loop (wait-frame))` is how the program ends, which is to say it doesn't. A console has nothing to return to. When there is nothing left to do, a game goes on doing nothing, one frame at a time.

## Making the cartridge

The file is `examples/gameboy/tutorial/step1.lisp`. Load it and write the ROM:

```lisp
(load "examples/gameboy/tutorial/step1.lisp")
(gb:write-rom "stars.gb")
```

```text
stars.gb: 2010 bytes of code and tables, 30422 free; 289 bytes of variables
```

A cartridge of this kind holds 32 KB, and the last line tells you how much is left. Most of those two thousand bytes are the letters: the console has no built-in font, so the Tool Kit supplies one.

Beside `stars.gb` there is now `stars.sym`, a list of the names and addresses in the game. Debugging emulators read it. You can ignore it for now.

Open `stars.gb` in your emulator.

![The first cartridge](images/step1.png)

> **Note** The Nintendo logo slides down before some emulators start a game. That is the console's own start-up program, and the Tool Kit writes the header that it checks.

## Starting the emulator from Lisp

You will do this hundreds of times, so make it one step. Tell the Tool Kit how your emulator is started: a program and its arguments, with `:rom` where the name of the file goes. For RetroArch on a Mac:

```lisp
(setq gb:*emulator*
      '("open" "-n" "-a" "RetroArch" "--args"
        "-L" "/path/to/cores/gambatte_libretro.dylib" :rom))
```

From then on, `(gb:play-rom "stars.gb")` writes the cartridge and starts it. Put the `setq` in your init file.

## The loop you will live in

The game being built is a live thing inside NeoGenera, like everything else. Evaluating a definition again replaces that definition and nothing more. So the way to work is:

1. Open the game's file in the editor.
2. Change one routine, and evaluate it with `C-c C-c`.
3. Evaluate `(play-rom "stars.gb")` and look.

Compiling a game takes a second or so. If trying a change is that cheap, you try more of them, and trying things is most of game design.

> **Gotcha** Loading a *different* game's file makes that one the current game. If `write-rom` produces something surprising, you probably loaded another file last. Load yours again.

### Exercises

1. The screen is 20 letters wide and 18 high, counted from 0 at the top left. Put your name in the exact middle of the bottom line.
2. Write twenty lines of text. What happens to the ones that don't fit?
3. Leave out the `loop`. The screen looks the same. Why is it still wise to have it?

The matching manual is `:doc gameboy-manual`.
