# Part IV: Puzzle Games {.unnumbered}

Games of the head: *Crates*, and what makes a problem pleasant.

# 13. Designing Puzzles

*In this chapter you will learn what a puzzle is made of, how to make a good one and a good order for many, and why Lisp should solve them before the player does.*

An action game asks *can you do it?* A puzzle asks *do you see it?* The hand has all the time in the world. What the player pays you for is a single moment: when something that was impossible becomes obvious. Everything in the design serves that moment.

## Two families

**Set puzzles** have been made by somebody. Each level is a problem with an answer: crates to push, switches to throw, a path to find. The fun is in *insight*, and when a level is solved it is used up. You need many, and each has to be made.

**Endless puzzles** come from chance and a rule: falling blocks, coloured tiles that vanish in threes. The fun is in *judgement* under growing pressure, and one set of rules lasts for ever. They are partly action games, and Chapter 10 applies to them too.

This book's example is of the first kind, because that is where the design work is easiest to see. The exercises of the next chapter point at the second.

## Few rules, many consequences

A good puzzle game can be explained in a sentence. *Push the crates onto the marks.* The sentence contains a complete world, because of what it leaves unsaid: you can push but not pull; you can't push two; a crate in a corner stays there.

When you invent rules, count two things: how many there are, and how many *surprises* come out of them. If each surprise needs a new rule, you have a list and not a game. If five surprises come out of two rules, stop inventing and start making levels.

**Everything must be visible.** In a puzzle, hidden information isn't difficult, just unfair. On a screen of twenty by eighteen tiles you can show the entire problem at once, which is one reason why this console was so good at puzzles.

## What makes a level good

**It has one idea.** Before you draw it, say what the player will discover: *you have to push the crate away from its mark first*. If you can't say it, the level is only large.

**The obvious thing is wrong.** Somebody looks at it, sees at once what to do, does it, and is stuck. Now they are interested. A level where the obvious thing works is a corridor, and one where nothing seems obvious is a wall.

**It is as small as possible.** Take away every square and every crate that doesn't serve the idea. What is left looks innocent, and that is part of the joke.

**Being stuck is clear.** Knowing that you have gone wrong is part of the pleasure. Being wrong without knowing it for five minutes isn't.

## Let them try

Thinking is trying things out, and so trying must be free. A player who fears a wrong move doesn't experiment, and a player who doesn't experiment doesn't discover anything.

So: *undo, as many times as they like*. In Crates that is button A. It costs 130 bytes of memory and some twenty lines, and nothing else in the game improves it as much. Starting the level again must also be one press, without a question.

There is no clock. If you want to reward the clever, *count*. Crates counts moves, and shows the smallest number possible. Solving the level is enough to go on, and doing it in the fewest moves gets you a different word. Two goals in one level, for two kinds of people, or for the same person on two evenings.

## The order of the levels

Imagine teaching somebody without speaking.

1. The first level is a rule: push a crate, one mark, no way to fail for long.
2. The next few take one consequence each.
3. Then two consequences together.
4. Now and then an easy one, so that they can feel how far they have come.

You can't judge how hard your own levels are, because you know the answers. Two things help. One is watching people. The other is a machine that solves them.

## Let Lisp solve them

Here is the best argument for writing puzzle games in this environment. The rules of a small puzzle are a few lines of Lisp, and a program that tries *everything* is twenty more. It will tell you:

* **whether there is an answer.** A level without one is the worst bug a puzzle game can have, and people do ship them.
* **how short the shortest one is**, which is a fair first guess at difficulty, and makes a good par.
* **whether there is a short cut** that you didn't think of. If the solver needs 9 moves where you planned 30, you have learnt something about your level.

And a program that can solve levels can *make* them. Put the crates on their marks, and work backwards: pull them away in every possible way until nothing new comes up. The last position found is the one farthest from the solution, the hardest start those walls allow. Five of the six levels in Crates were made in that way, from random walls, keeping the ones whose best solution was about as long as the place in the list called for.

> **Note** Long isn't the same as good. A machine can find levels that are difficult. Whether one has an *idea* in it only you can see. Let it make two hundred, and choose six.

### Exercises

1. Write down the rules of a puzzle you like in one sentence. Which consequences did it take you longest to notice?
2. Make a Crates level on squared paper in which the first push has to go in the wrong direction.
3. Think of a rule that would ruin Crates. (Pulling is a good start. Why?)
