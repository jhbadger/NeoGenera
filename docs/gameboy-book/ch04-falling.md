# 4. A Falling Star

*In this chapter you will use fractions for smooth speeds, test whether two things touch, choose places at random, and show a score.*

The file is `examples/gameboy/tutorial/step3.lisp`.

## Speeds between one and two

A star that falls one pixel in each frame takes over two seconds to cross the screen. One that falls two pixels takes a little over one. The right speed is somewhere between, so the star's height must hold a fraction.

{{tutorial/step3.lisp star-x star-y score}}

`ufix` is a number from 0 to almost 256 with a fraction in steps of 1/256. Fractions cost only a little more than whole numbers here, because they *are* whole numbers: the machine keeps 256ths. `(incf star-y 1.25)` works as you expect, and `(int star-y)` gives the pixel.

The score is a `u16`. A byte would run out at 255, and a good player should be able to frighten you.

## Starting somewhere

{{tutorial/step3.lisp new-star}}

`(random-below 152)` is a number from 0 to 151, so all of the star is on the screen. One `setf` can set several things.

## Do they touch?

This is the question that action games ask most. The usual answer is to imagine a box round each thing and ask whether the boxes overlap.

{{tutorial/step3.lisp caught}}

The first two tests are about height: the star's top is between 6 pixels above the basket's and 3 below it. The last one is about the sides, and it uses a trick worth understanding. The star's left edge may be as far as 7 pixels to the left of the basket and 15 to the right of it. That is two comparisons, but if you add 7 to the difference, "from -7 to 15" becomes "from 0 to 22", and since a byte can't be negative, anything to the left of that wraps round to a large number. One comparison does both.

The boxes are chosen to be kind. A star that just brushes the rim is caught. In general, make the box round good things larger than their pictures and round bad things smaller. Nobody has ever complained that a game was generous by two pixels.

## The star's life

{{tutorial/step3.lisp move-star main}}

`(print-number 7 0 score 4)` prints four digits at column 7 of line 0. It is called only when the score changes; the background remembers what was put there.

![One star, and a score](images/step3.png)

You now have a toy. It has no end and no danger, but you can already tell whether catching feels good. This is the moment to spend time on it, before there is more to change.

> **Gotcha** The variables of a game are zero when it starts unless you say otherwise. A star at 0, 0 would be a bug that you see only once, so `main` calls `new-star` before the loop.

### Exercises

1. Make the star fall faster each time it is caught.
2. Let each star drift slowly to one side. The drift can be negative, so what type should it have?
3. Change `caught` so that only the inside of the basket counts. Play both versions for a minute each. Which would you give to a friend?
