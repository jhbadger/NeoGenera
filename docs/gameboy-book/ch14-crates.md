# 14. Crates: A Pushing Puzzle

*In this chapter you will solve levels in Lisp while the game is built, keep a small world in one array, build large pictures from tiles, and take back moves.*

![The second level: one crate, one mark, and fourteen moves](images/crates-2.png)

The complete source is `examples/gameboy/crates.lisp`. Arrows move, A takes back, SELECT starts the level again.

## Levels as text

{{crates.lisp *levels*}}

The letters are the ones that people have used for this kind of puzzle for decades: `#` a wall, `$` a crate, `.` a mark, `@` the player, `*` a crate already on a mark. It is ordinary Lisp data. Nothing about it is special to the Game Boy, which is why the next part is possible.

## The solver

{{crates.lisp level-cells positions-of solve}}

This is a *breadth-first search*. A state is where the player is and where the crates are. Start with one state, find every state one move away, then every new state one move from those, and so on. The first time all the crates are on marks, the path that led there is a shortest one, because everything shorter has been tried already. A hash table remembers the states that have been seen.

It is entirely normal Lisp: lists, hash tables, vectors. None of it goes into the cartridge. `(compile 'solve)` after it makes it fast, and all six levels are solved in the moment it takes to load the file.

{{crates.lisp *solutions* pars}}

Two lines with a lot in them. If a level can't be solved, `error` stops the build, so *there cannot be a cartridge with an impossible level in it*. And the lengths of the solutions go into the game as a table: the par for each level.

> **Tip** Try it. Put a crate into a corner of level 1 and load the file. You'll get "Level 1 cannot be solved", and no ROM.

## The world is one array

{{crates.lisp cells +wall+ +mark+ +crate+ steps}}

The warehouse is ten by eight cells, and each is one byte: 0 for floor, 1 for wall, 2 for a mark, and 4 *added* if there is a crate on it. So a crate on a mark is 6, and pushing a crate is taking 4 from one cell and adding it to another. When it leaves a mark, the mark is still there.

With the cells in a single row, a direction is a number to add: 1 to the right, 10 down. To go up you subtract 10, or, in a byte, *add 246*, which is the same thing. With this, one routine moves in all four directions.

{{crates.lisp move-crate try-move}}

`loose` counts the crates that aren't on marks. When it is zero the level is solved, and nobody has to look through the warehouse to find out.

There are three sounds: a crate moves, a crate arrives, nothing happens. The third is important. If a press does nothing and is silent, people think that the button didn't work.

## Pictures of 16 by 16

A cell is two tiles wide and two high. `deftiles` cuts a 16 by 16 drawing into four tiles in reading order, and `draw-block` puts them back.

{{crates.lisp draw-block draw-cell}}

A crate on a mark has a picture of its own, dark with a tick. The player should never have to work out how things stand. That is not the puzzle.

![A third of the way, and one crate is home](images/crates-middle.png)

Only two cells are drawn when a crate moves, eight tiles, well within the 40 that can be changed in a frame. The player is four sprites, and doesn't disturb the floor at all.

## Taking it back

{{crates.lisp history history-end history-length remember take-back}}

To undo a move, you don't need to remember the whole warehouse. You need the direction and whether a crate was pushed. That's one byte per move.

The array holds the last 128 moves in a ring: after place 127 comes place 0 again, which `(logand n 127)` does without a test. Whoever makes 129 moves loses only the memory of the first.

Undo runs the move backwards: pull the crate back to where the player is, and step back. The script that tested the game made nine moves, took all nine back and compared the warehouse byte for byte with what it had been. This is something to test by machine: an undo that is wrong in one case out of a hundred is very hard to notice, and impossible to forgive.

## The rhythm of a level

{{crates.lisp play-level}}

It is a gentler loop than an action game's. Nothing happens unless a button is pressed, and nothing needs to be drawn except the counter and the player.

![Twenty-two moves are the fewest possible](images/crates-perfect.png)

At the end there are two words: *Solved!*, or *Perfect!* if the number of moves is the par. The game doesn't explain what par means. People who care will find out, and that is a small puzzle too.

### Exercises

1. Make three levels by hand and let the solver tell you the pars. Which is the hardest to *you*? Does the number agree?
2. Count pushes instead of moves. How does the solver have to change so that par is still right?
3. Add ice: a crate that is pushed onto it slides until something stops it. Change the rules in both places, in `solve` and in `try-move`.
4. Write the level maker of Chapter 13: start from the solved position and pull.
5. Make an endless puzzle. Pieces fall into a grid of 10 by 16 cells, and full rows vanish. You have the tools: an array for the world, a countdown for the fall, a table for the speeds.
