# Preface {.unnumbered}

This is a book about making games for a small machine with a large one. The small machine is Nintendo's original Game Boy: a screen of 160 by 144 pixels in four shades, eight kilobytes of memory, and a processor that does about a million simple things a second. The large one is NeoGenera, a Lisp environment. You write a game in Lisp, evaluate one form, and get a cartridge file that runs in any Game Boy emulator.

The machine is worth learning for its own sake, but there is a better reason to design for it. A Game Boy game cannot hide. There is no room for a long film at the start, a thousand quests or a particle effect to distract from a dull idea. What is left is the part of game design that matters everywhere: what the player does, what the game answers, and why anyone would press START again.

## How the book is organised

**Part I, A First Game**, is a tutorial. In eight short chapters you build *Star Catcher* from an empty screen to a finished game with a title, sound, lives, rising difficulty and a best score. No knowledge of the Game Boy is assumed.

**Part II, Designing for the Game Boy**, is about design in general on this machine: what the limits ask of you, and how to find out early whether an idea is any good.

**Part III, Action Games**, **Part IV, Puzzle Games**, and **Part V, Role-Playing Games** each begin with a chapter on designing that kind of game, then take a complete one apart:

| Game | Kind | File |
|---|---|---|
| Star Catcher | the tutorial's game | `examples/gameboy/stars.lisp` |
| Patrol | action: a shooting game | `examples/gameboy/patrol.lisp` |
| Hopper | action: a platform game | `examples/gameboy/hopper.lisp` |
| Crates | puzzle: pushing crates | `examples/gameboy/crates.lisp` |
| Ember | role-playing: a village, a cave, a dragon | `examples/gameboy/ember.lisp` |

Appendix A is a short reference to the language and its library. Appendix B is the complete source of all five games.

## What you need

* NeoGenera, built from its source tree (`make world`), and some Lisp: `let`, `defun`, `loop`, macros in the simplest sense. The first three chapters of *Mastering NeoGenera* are more than enough.
* A Game Boy emulator. NeoGenera writes cartridges but does not play them. RetroArch with the Gambatte or mGBA core, mGBA itself, SameBoy and BGB all work.

## How the examples were checked

The code shown in the chapters is copied out of the games' files when the book is built, so it is the code that runs. Every game, and every step of the tutorial, was compiled and then played by a script on two emulator cores, Gambatte and mGBA: the script caught stars, collected every coin and reached the flag in Hopper, solved all the levels of Crates in the fewest moves, and played Ember from the first conversation to the end. The pictures come from those sessions, and error messages are quoted from the running system.

What was not done: none of the games has been tried on a real Game Boy, and whether a game is *fun* is something no script can say. Where the book makes a claim about that, it is a designer's opinion for you to test.

## Conventions

Lisp appears in blocks like the ones below; what the system prints appears as plain text. Callouts marked **Note**, **Tip** and **Gotcha** carry side information, shortcuts and traps. Chapters end with exercises. The reference manual for everything here is built in: `:doc gameboy-manual`.
