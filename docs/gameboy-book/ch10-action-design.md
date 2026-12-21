# Part III: Action Games {.unnumbered}

Games of the hand and the eye: *Patrol*, a shooting game, and *Hopper*, a platform game.

# 10. Designing Action

*In this chapter you will learn what makes moving feel good, how enemies become interesting, how to be fair, and how to give an action game its rhythm.*

An action game asks for skill *now*. The player knows what should be done, and the question is whether they can do it in time. So the loop of a second carries nearly everything, and it is built from small numbers.

## Feel

"Feel" sounds mysterious, but it is mostly the answer to four questions.

**How soon does it answer?** At sixty frames a second the answer can come in the very next frame, and it should. A hero who finishes his animation before he jumps is a hero who doesn't listen.

**How does speed build up?** If something moves at full speed at once, it is exact but stiff, right for a cursor or a spaceship. If it takes a moment, it has weight. In Hopper the hero needs ten frames to reach full speed. With forty it would feel like ice.

**What does the game forgive?** People press a button a little too early or a little too late, and they don't know it. They say "I pressed jump!" and they are right, near enough. Good games agree with them. We will see two ways of doing it in Hopper, and they are the cheapest improvement you can make to a platform game.

**What happens on contact?** When something hits something, let the world take notice: a sound, a flash, a shake of a few pixels. It is information as much as show. In Patrol, a hit on the ship shakes the screen for a quarter of a second, and nobody has to look at the counter to know what happened.

## Enemies are questions

An enemy isn't a picture with a number of hit points. It is a question that the player must answer by moving. A useful set of enemies asks *different* questions:

| Enemy in Patrol | What it does | The question |
|---|---|---|
| Drone | falls straight down | Can you get under it, or out of its way? |
| Weaver | swings from side to side | Where *will* it be? |
| Hunter | follows you and shoots | Can you keep moving? |

Alone each is easy. Together they get interesting, because the answer to one is the wrong answer to another: a hunter makes you move just when a weaver wants you to wait. When you design an enemy, don't ask how to make it stronger. Ask what it makes the player do that nothing else does.

Three simple enemies in good combinations go further than ten strong ones. They also cost fewer tiles.

## Fairness

* **Show it before it hurts.** Enemies come from outside the screen, never into the middle of it. A shot can be seen for long enough to be avoided.
* **Be generous.** In Patrol a hunter's shot only counts near the middle of the ship. It may pass through the tip of a wing. The player thinks *that was close!* instead of *that didn't touch me!*
* **Don't hurt twice.** After a hit the ship can't be hurt for a second and a half, and blinks to show it. Without that, one mistake can take all three lives.
* **No walls without a door.** If a pattern leaves no way through, then it isn't difficult. It's broken.

## Rhythm

Imagine a line that shows how tense the player is, second by second. If it stays high they get tired, and if it stays low they get bored. You draw this line with *pauses*. In Patrol's list of attacks the number at the front of each line is the time to breathe before it, and it does as much work as the enemies do.

A good minute goes something like this: a little of something known, a little more of it, something new by itself, a pause, new and known together, a pause, everything. Then round again, slightly faster.

## Risk and reward

Give the player a reason to do the dangerous thing. A coin in Hopper lies on a ledge just above the spikes. Nobody has to take it. The end of the level is the same without it. But it's *there*, and now a careful player and a daring one are playing different games in the same level, and each has chosen it.

In Patrol the hunter is worth 25 points against 10 for the others. That is all it takes to make people go looking for trouble.

### Exercises

1. Play an action game you like, and count the frames from pressing jump to leaving the ground (many emulators can advance one frame at a time).
2. Invent an enemy that is harmless by itself and dangerous next to a drone.
3. Draw the line of tension for one level of a game you know. Where are the pauses?
