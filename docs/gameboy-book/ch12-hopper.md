# 12. Hopper: A Platform Game

*In this chapter you will draw a level as text, make a hero who runs and jumps well, let the world stop him, and follow him with a camera.*

![Hopper](images/hopper-start.png)

The complete source is `examples/gameboy/hopper.lisp`. Left and right run, A jumps, and holding A jumps higher.

## A level is a drawing

{{hopper.lisp level}}

`defmap` takes a list of letters with the tiles they stand for, and then the rows. You can see the level in the editor, and change it there.

It is 32 tiles wide because the console's background is. The whole level fits, and scrolling is one variable. A wider level would need new columns to be drawn at the edge as the hero runs; that isn't hard, but it isn't necessary in order to learn what makes a platform game work.

Read the level as a lesson. The first coin is on flat ground: *walk into this*. Then a low step, and from the step a platform with a coin on it: *you can jump, and jumping leads up*. The platform is too high to reach from the ground, so the step gets noticed. A gap follows. A fall costs a life, but the gap is narrow. After that the path divides: stairs of platforms lead up and to the right with a coin on each, or you can stay below, where the spikes are. The last coin lies on a ledge over the second spikes. It is never necessary, and hard to leave alone.

> **Tip** Make the distances out of what the hero can do. This one jumps a little more than three tiles high and about five wide. Jumps of two tiles are comfortable, of three exciting. A jump that only just works belongs near the end or in front of a coin.

## Running

{{hopper.lisp +run-speed+ +push+ run}}

`dx` is the speed. While a direction is held it grows towards 1.25, an eighth at a time, so full speed takes ten frames. When nothing is held it shrinks again in the same way, and the hero slides for a moment. That sixth of a second is all the *weight* he has. `+push+` is the number to play with: 1.25 makes him a cursor, 0.03 puts him on ice.

## Being stopped by walls

The second half of `run` asks what is at the hero's leading edge, at two heights, near the head and near the feet.

{{hopper.lisp tile-at solid-at}}

A pixel becomes a tile by dividing by eight, `(ash px -3)`, and the array says what is there. If it is solid, the hero is put exactly beside it: `(logand px #xF8)` is the pixel where that tile begins. This is the whole of collision in a tile world. *Move, look, and if you are inside something, go back to its edge.*

Do it for one direction at a time, first across and then up and down. If you do both at once, a hero who runs along the ground will get stuck on the seams between tiles, and you will spend an evening finding out why.

> **Gotcha** Nothing here may move more than eight pixels in one frame, or it could jump right through a tile without ever being inside it. That is one reason for `+top-fall+`.

## The jump

{{hopper.lisp +gravity+ +jump+ +top-fall+ jump rise-and-fall}}

A jump is one number: `dy` becomes -3.25, and gravity takes it from there. Everything else in `jump` is kindness.

**Late is all right.** `grace` is set to 6 while the hero stands on something, and counts down when he doesn't. For six frames after running off an edge, he can still jump. Players run to the very edge, jump a tenth of a second too late, and never find out.

**Early is all right.** `wish` remembers a press for six frames. Press just before landing, and the jump happens at the landing.

**Let go, and the jump gets shorter.** When A is released on the way up, `dy` is cut to -1. A tap is a hop, and holding on is a leap. One button, two verbs.

Take these out one at a time and play. The game isn't harder without them. It is *worse*, and somebody who doesn't know what is missing will say "the controls are bad".

Falling uses the feet, rising uses the head, and in both cases the left and the right are tested one pixel inside the hero's edges, so that he can slip through a gap that is exactly as wide as he is.

## What the hero touches

{{hopper.lisp touch-tiles}}

The level is copied into memory at the start of the game, into `tiles`, because a coin that has been taken must disappear from it. It must go from the screen as well, with `set-tile`. Forgetting one of the two makes a coin you can see but not take, or take but still see.

Only the middle of the hero counts, at two heights. So a foot at the edge of the spikes is forgiven, and a coin has to be really touched.

## Walkers

{{hopper.lisp walker move-walkers}}

A walker goes to and fro. It turns at a wall, and also where the ground in front of it ends, so you can put one on any platform without telling it how wide the platform is.

Touching one is death, unless the hero is on his way *down* and his feet are near its top. Then it is the walker's turn, and the hero bounces. The bounce is only one line, `(setf dy -2)`, and it is the best moment in the game.

## The camera

{{hopper.lisp draw-everything}}

`camera` is the level's column at the left edge of the screen. It keeps the hero in the middle, except near the two ends of the level, where it stops. Everything in the *level* has a place in the level; to draw a sprite, subtract the camera.

Notice the test before a walker is drawn. Sprites know nothing about the level, and one that is 170 pixels to the right of the camera would otherwise turn up on the left.

![Halfway through, on the upper path](images/hopper-play.png)

## Is it possible?

It is easy to draw a level that can't be finished. For this book, a script searched for a way through on an emulator: it tried short runs and jumps from every place it could reach, saving the state of the machine before each and going back when it died. It found a way to collect all ten coins and touch the flag in 684 frames, about eleven seconds. A person needs longer, but the level is known to be possible, and the search also found out how fast it can be done. That's a number to compete with.

### Exercises

1. Set `grace` and `wish` to 0 in turn, and give both versions to a friend without saying what has changed.
2. Draw a level of your own. Teach the player one thing before you test it.
3. Add a spring tile that throws the hero twice as high.
4. Let the hero jump once more in the air. How does the level have to change?
5. Show the time taken, in seconds, on the last screen.
