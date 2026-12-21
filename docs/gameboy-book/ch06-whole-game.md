# 6. A Beginning and an End

*In this chapter you will turn the toy into a game: a title, lives, sound, an end, and another go.*

The file is `examples/gameboy/tutorial/step5.lisp`.

## Something to lose

So far a missed star just vanishes. Give the player five lives and take one for each miss, and every star suddenly matters.

{{tutorial/step5.lisp lives draw-status move-stars}}

Everything that shows a number goes through `draw-status`, so the screen and the variables can't disagree.

## Something to hear

`(play-tone 1047 2)` plays a note of 1047 hertz, a high C, that dies away quickly. `(play-noise #x55 2)` is a burst of noise. The second number is how slowly the sound fades, from 1 to 7.

Turn the sound off, play, and turn it on again. The game seems not only livelier but more *exact*: the note tells you that a star is caught before your eyes have decided. A sound for good news, a different one for bad news, and both at the very frame when it happens, are worth more than an evening of drawing.

> **Tip** Good news goes up, bad news is low or noisy. Players know this without being told.

## The shape of a game

{{tutorial/step5.lisp wait-for-start play main}}

Look at `main` as a drawing of the whole game: a title, and then for ever *wait, play, game over*. `play` first puts everything back as it was at the start, then runs the loop you know until there are no lives left. Because `play` sets every variable, the second game is like the first. Forgetting one is the most common bug in this part of a program, and you only find it by playing twice.

![The game has a score, lives and an end](images/step5.png)

`(return)` leaves a `loop`; when a routine ends, the program goes on after the call. There is no need for a variable that says which screen we are on. The place in the program says it.

### Exercises

1. Add a pause: when START is pressed during play, wait until it is pressed again. (One line will do.)
2. Give the player back a life for every 25 stars, with a sound of its own.
3. Play a falling sequence of three notes when the game is over. You need to wait a few frames between them.
