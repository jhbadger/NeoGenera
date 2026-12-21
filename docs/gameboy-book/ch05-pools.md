# 5. Many Stars

*In this chapter you will keep several of the same thing in a pool, let them come and go, and make things happen after a time.*

The file is `examples/gameboy/tutorial/step4.lisp`. The star's picture is now called `star-tile`, because `star` is about to mean something else.

## Pools

In ordinary Lisp you would keep the stars in a list, adding one when it appears and dropping it when it is gone. A Game Boy game has no lists, and doesn't need them: it has a fixed number of places, some of them in use. That is a *pool*.

{{tutorial/step4.lisp star next-star}}

There is room for six stars. Each has a place across the screen, a height, and a speed of its own. Four forms work on a pool:

* `(spawn star :x 40 :y 8 :speed 1)` puts a star into a free place.
* `(despawn star i)` gives a place back.
* `(do-pool (i star) ...)` runs the body for every star in use, with `i` as its number.
* `(star-x i)`, `(star-y i)` and so on are the fields, which you can read and set. `(star-active i)` says whether place `i` is in use.

If the pool is full, `spawn` does nothing and returns 255. For stars that is just right.

## Something every so often

{{tutorial/step4.lisp drop-stars}}

This is the pattern for anything that happens *after a while*: a variable counts frames down, and when it gets to zero the thing happens and the count starts again. 45 frames is three quarters of a second.

The speed is 0.75 or 1.75, by chance. Two speeds make the game much better than one, because fast stars overtake slow ones, and now the player has to choose.

## Moving and drawing them all

{{tutorial/step4.lisp move-stars draw-stars}}

`draw-stars` goes through all six places, not only the ones in use, because a star that has gone must also be hidden. Star `i` always has sprite `i + 2`; the basket has 0 and 1.

![Several stars at once](images/step4.png)

Here is `main`, which hasn't become more complicated at all:

{{tutorial/step4.lisp main}}

## How many is too many?

The pool has six places, the console forty sprites and one frame its 17,556 cycles. In this game the limit is none of these. It is the player. With a star every 45 frames there are two or three in the air, and that is about how many things a person can keep in mind and still enjoy it. The machine will give you more. Usually you shouldn't take it.

### Exercises

1. Add a pool of stones that must *not* be caught. What should they look like, so that nobody mistakes them?
2. Make every tenth star a large one that is worth five.
3. Change 45 to 20, and see how it feels to be overwhelmed. Then change the speeds so that 20 is playable.
