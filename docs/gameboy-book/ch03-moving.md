# 3. Something That Moves

*In this chapter you will draw a basket, show it with two sprites, and let the player move it.*

The idea of *Star Catcher* fits in one sentence: stars fall, and you catch them in a basket. We start with the basket, because it is the part the player touches. Before a game can be hard or beautiful, moving must feel right.

## A picture and a variable

{{tutorial/step2.lisp basket}}

The basket is 16 pixels wide and 8 high, so it is two tiles: `basket` and `(+ basket 1)`.

{{tutorial/step2.lisp +basket-y+ basket-x}}

`defconst` names a number that never changes. `defram` makes a variable in the console's memory: a name, a type and the value it starts with. The basket moves only from side to side, so its height is a constant and its place across the screen is a variable.

## Moving

{{tutorial/step2.lisp move-basket}}

Read this as: *if left is held and there is room, go left two pixels.* The tests for room are not decoration. Without the first one the basket would go from 0 to 254, and appear at the other side of the screen.

The screen is 160 pixels wide and the basket is 16, so the last place where all of it shows is 144.

Two pixels in each frame is 120 pixels a second: the basket crosses the screen in a little over a second. Is that right? Nobody knows until they try. Try 1 and try 4. With 1 you feel stuck in mud; with 4 you can't stop where you want. Numbers like this one are most of what players call *feel*, and Chapter 9 has more to say about them.

## Showing

{{tutorial/step2.lisp draw-basket main}}

`draw-basket` puts sprite 0 on the left half and sprite 1 on the right. The numbers 0 and 1 are places among the forty sprites; using the same ones in each frame is what makes the basket move rather than leave a trail.

![A basket, pushed to the right-hand wall](images/step2.png)

Notice the shape of `main`. Moving and drawing are separate routines. It costs nothing now, and when there are five kinds of things in the game it will be the difference between a program and a tangle.

> **Tip** The names of buttons are `a`, `b`, `select`, `start`, `left`, `right`, `up` and `down`. `(held left right)` is true if either is down.

### Exercises

1. Let the basket move up and down as well, but only in the lower third of the screen.
2. Let holding B make it move twice as fast.
3. Make the basket start slowly and speed up while the button is held. You will need a variable for the speed. Is the game better or worse for it?
