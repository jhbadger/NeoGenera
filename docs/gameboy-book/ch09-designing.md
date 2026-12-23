# Part II: Designing for the Game Boy {.unnumbered}

What the machine asks of a design, and how to find out early whether an idea works.

# 9. Small on Purpose

*In this chapter you will learn a way of thinking about games that starts from what the player does, and what the limits of this console mean for it.*

## Start with a verb

Ask people about a game and they tell you what it is about: a wizard, a haunted ship, the end of the world. Ask what the player *does*, and it goes quiet. On a Game Boy that is the question that counts, because the player will be looking at an 8 by 8 pixel wizard.

*Star Catcher* is "catch". The games in the rest of this book are "shoot and dodge", "jump", "push", and "explore and grow stronger". If you can't name the verb of your idea, it isn't a game yet. If you can, make that one thing feel good before you make anything else.

## Three loops

Good games are loops inside loops.

**The loop of a second.** I see something, I decide, I press, the game answers. This is where feel lives.

**The loop of a minute.** I set out for something, I get it or fail, and I know which. A wave of enemies, a level, a fight.

**The loop of a sitting.** Something has changed since I began: a score, a new place, a stronger hero. It gives me a reason to go on or to come back.

When a game isn't working, find out *which* loop is broken. A dull second can't be fixed with a better story. A good second with no reason to continue is a toy, and what it needs isn't more effects but a goal.

A Game Boy was played on buses. Its minute should be about a minute, and it should be possible to stop.

## What the machine asks of you

**Four shades.** The player must be able to tell apart, at once, *what I am, what hurts, what helps* and *what doesn't matter*. The way to do that is contrast. In this book's games the ground and the sky are light and quiet, everything that matters is dark with a hard outline, and good and bad things have different shapes, round coins and pointed spikes, because there is no red to warn with.

**A small window.** The screen is ten figures wide and nine high. If the hero runs at two pixels a frame and danger comes from the right, the hero who stands in the middle has two thirds of a second to react. Fast games on small screens need warning: put the hero back from the direction of travel, or slow down.

**Two buttons.** This is a gift. Two buttons mean two actions, or one action and one refinement of it: tap and hold, run and walk. If a design needs a third button, it has usually got a third verb, and one of them can go.

**Thirty-two kilobytes.** It sounds terrible and is seldom what stops you. The largest game in this book uses a third of it. You will run out of ideas for good levels long before you run out of room for them.

**128 tiles.** *This* is what stops you. A 16 by 16 figure is four tiles, and with two steps of walking in three directions it is twenty-four. Spend tiles on what the player looks at. Use the flips, which are free: the heroes of Hopper and Ember face both ways with one set of pictures.

**Think twice about saving.** The Tool Kit can do it (`defsave`), but the games in this book are forgotten when the power goes off. So each is a good evening at most, or a good five minutes many times. That isn't a poor sort of game.

## Difficulty

Think of difficulty as the distance between what the player can do now and what you ask next. If it is zero, they are bored, and if it is too large they stop. Players get better, so what you ask has to grow, and it should grow in waves and not in a straight line: something new, some practice, a test, a rest. In the rest they notice how good they have become.

Introduce one new thing at a time, *in a place where it is safe to get it wrong*. Then ask for it where it matters. Then ask for it together with something they already know. You will see this pattern in the first levels of nearly every good game, and once you have seen it you can't stop seeing it.

Two rules for losing:

* **It must be my fault.** When I lose, I should know why, and know what I would do differently.
* **It must be quick.** The time from losing to trying again is time in which I may put the console down.

## Paper, grey boxes and scripts

You don't need the finished game to find out whether the idea is any good.

**On paper** you can play a puzzle or a battle with a pencil and a die. If an hour of that is dull, a cartridge won't help.

**With grey boxes**: write the verb first, with a square for a hero. Everything you learn costs nothing to throw away.

**With Lisp**: this is where writing games in Lisp pays. The tables of your game are data in a program that is running in front of you, and you can ask that program questions. *Can every level be solved? In how many moves? Can the hero reach every chest? How often does somebody at level 3 beat a ghost?* Crates and Ember ask exactly these questions, and Crates refuses to be built if the answer is wrong.

**With other people**: hand it over and *say nothing*. Watch the hands and not the screen. Every time you want to explain something, write it down. That is your list of things to fix.

## Finishing

A small finished game teaches more than half of a large one. Before you start, write down the least you would be willing to call finished, and build that. *Star Catcher* was finished in Chapter 6. Chapter 7 was a present to it.

### Exercises

1. Name the verb of five games you like. Is any of them two verbs?
2. Take a game you gave up on. Which of the three loops lost you?
3. Write down an idea for a game in one sentence, starting with "You". Then make the sentence shorter.
