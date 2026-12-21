# 11. Patrol: A Shooting Game

*In this chapter you will build waves of attackers from a script written for people, give each kind its own way of moving, keep a score still over a moving sky, and make being hit fair.*

![Patrol](images/patrol-play.png)

The complete source is `examples/gameboy/patrol.lisp`. Build it and play it first:

```lisp
(load "examples/gameboy/patrol.lisp")
(gb:play-rom "patrol.gb")
```

## The attack, written for people

The heart of a shooting game is the order in which things arrive. You will change it a hundred times, so it must be easy to read and to change. This is all of it:

{{patrol.lisp *groups*}}

Each group is a pause, a kind, and the columns where its members appear. The first line says: after 60 frames, two drones, at 40 and at 104. You can nearly *see* the later ones. `(80 1 48 48 48 96 96)` is a string of weavers in single file, and `(90 0 8 40 72 104 136 104 72 40)` is a V of drones that comes back on itself.

The console wants something different: one row per attacker, saying how long to wait and what to send. Lisp turns one into the other while the game is built.

{{patrol.lisp *attack* +attackers+ attack-wait attack-kind attack-x}}

This is a pattern to copy. *Write the design in the form that suits the designer, and let a few lines of Lisp make the form that suits the machine.* You could go on from here: a word for a V, a word for a row, a group repeated with a shift. It would all be ordinary functions, and none of it would cost the console a single byte or cycle.

## Sending them

{{patrol.lisp foe send-attackers}}

It is the countdown from Chapter 5. Note the `when`: if the pool is full, `spawn` returns 255, and the attacker waits its turn rather than being lost.

When the list is finished it begins again, and `rank` goes up, to 3 at most. A higher rank shortens every pause and makes the drones fall faster. A game that repeats itself a little faster is the oldest trick there is, and a good one, because the player already knows the tune.

## Four ways to move

{{patrol.lisp sine falls move-foe}}

*Drones* fall, at a speed that depends on the rank.

*Weavers* follow a sine curve. The console has no idea what a sine is, and doesn't need to: Lisp works out 64 steps of one, as signed bytes from -24 to 24. The weaver's `age` counts frames, `(logand age 63)` goes round and round the table, and `home` is the column it swings about.

*Hunters* move half a pixel towards the ship in each frame, and shoot once in every 64. Half a pixel is slower than the ship by a factor of four. They don't catch you. They just never let you rest.

The last branch isn't a movement at all. When an attacker is hit, its kind changes to `+blast+`, and after 14 frames the explosion is over. Making the explosion a *kind of attacker* saves a second pool, and the blast stays where the attacker was for free.

## Shots, and near

{{patrol.lisp near hit-foe}}

`near` is the one-comparison trick again, now for both sides at once: is the distance between two bytes less than so much, in either direction?

A shot and an attacker disappear together, the score goes up, there is a noise. `(return)` leaves the inner `do-pool`: one attacker, one shot.

Being hit is a routine of its own, because there are two ways for it to happen:

{{patrol.lisp hurt-ship move-bullets}}

Look at the numbers in `move-bullets`. A bullet's picture is 8 pixels wide, the ship's is 16, and the test is for less than 5 pixels between their middles. Most of what looks like a graze *is* a graze.

> **Tip** To tune such a number, make the generous version first, and take away until it feels fair. If you start strict you will get used to it. You are the best player of your own game in the world.

## A score that stands still

The sky scrolls by changing `scroll-y`, and everything on the background scrolls with it. The score must not. So it goes into the *window*, the second background that lies over the first.

{{patrol.lisp status-text status-number start-game}}

The window's tiles are at address `#x9C00`. `rwx` and `rwy` say where its top left corner is; the hardware counts from 7 across, so 7 is the left edge, and at line 136 it covers the last row of the screen. Setting the bits `#x60` in `rlcdc` turns it on. That is as close to the hardware as this book gets.

## Which sprite is whose

{{patrol.lisp put-pair draw-everything}}

The ship has sprites 0 and 1, the shots 2 to 5, the bullets 6 to 9 and the attackers 10 to 25. When sprites overlap on a line that is too full, the console drops the ones with the *higher* numbers. So give the lowest numbers to what the player can least do without: first the ship, then what can kill it.

> **Note** The script that played Patrol for this book kept it going for 7,822 frames, over two minutes, with at most eleven things in flight besides the ship. Two frames came late. There is room for more, though not a great deal.

### Exercises

1. Write the groups for a gentler first half-minute, and a V that points the other way.
2. Add a fourth kind of attacker. Decide first what question it asks.
3. Every tenth attacker drops a star. Catching it makes the ship fire twice as fast for ten seconds.
4. Give the hunter two lives. The pool needs a new field.
5. End the list with a very large, very slow enemy. How many tiles do you have left?
