# 16. Ember, Part One: The World

*In this chapter you will build places from maps, walk through them in whole steps, connect them, put people in them, and let the people talk.*

![The village](images/ember-village.png)

The complete source is `examples/gameboy/ember.lisp`. At some 740 lines it is the longest in this book, but it is made of small pieces, and most of them you have seen before. Play it to the end first. It is a better introduction than anything that could be said here.

## Half a picture

Most of what a game like this needs is symmetrical: trees, people from the front, ghosts, dragons. So only the left halves are drawn.

{{ember.lisp mirrored-tiles slime-picture}}

That is an ordinary Lisp macro. `deftiles` receives whole rows and doesn't know the difference. Half the drawing, half the mistakes, and the slime is perfectly round. (The Tile Designer can do the same while you draw: `m` turns on its mirror.)

## A language for the ground

{{ember.lisp *ground* ground ground-tile}}

Each kind of ground has a letter, a picture, and `t` if one can walk on it. The kinds one can walk on come first, so that the question "may the hero go there?" is a single comparison with `+walkable+`.

The places are written with these letters. Here is the field, taken out of the list `*places*`:

```text
TTTTTTT::TTTTTTT
T......::......T
T.,,,..::..,,,.T
T.,,,,.::.,,,,.T
T.,,,,.::.,,T..T
T..,,..::..TTT.T
T.~~~~.::.,,,,.T
T.~~~~.:::,,,,.T
T.,,~~..,::,,,.T
T.,,,~~..,:,,,.T
TTT,,,~~..::::.T
T,,,,,,~~.,,,:.T
T,TTTTT~~####K##
T,,,,,T~~####O##
TC,,,,T~~#######
TTTTTTTTTTTTTTTT
```

A road leads from the village at the top to the gate `K` and the cave `O`. The river `~` cuts off the west, but not in the north. If you turn west there and follow the edge of the forest down, through more and more tall grass `,`, you come to the chest `C` with the key. The map tells the story of the field without a word.

Each place has 16 by 16 cells of four tiles, 32 by 32 tiles, exactly the console's background. As in Hopper, scrolling is free.

## Can everybody be reached?

It is easy to wall off a chest by accident, and you would only notice at the end of a long game. So Lisp walks through the world first:

{{ember.lisp check-world}}

It goes from cell to cell, through gates and from place to place, and marks everything it can touch. If a person or a chest isn't among them, there is no cartridge. Two dozen lines, and you can redraw the maps with a light heart.

## Walking in whole steps

{{ember.lisp step-x step-y walk}}

In a game like this the hero is always *in a cell*, except while going from one to the next. That makes everything else easy: who is in front of me, what am I standing on, is the way free. `walk` decides once, at the start, and then moves the picture for 16 frames, or 8 if B is held. The world waits. If the button is still down afterwards, the next step follows without a break.

A blocked way still turns the hero round, so that you can face a person before you talk.

> **Gotcha** `hero-x` is a cell and `pixel-x` is a pixel. Two variables for one thing are dangerous; here the cell is the truth, and the pixels only follow. `draw-place` sets them from the cells whenever a place is entered.

## From place to place

{{ember.lisp *ways* arrive}}

A way has six numbers: here, there. When a step ends, `arrive` looks whether a way begins in this cell. If not, it looks at the ground. On wild ground it counts down to the next monster, by the rule from Chapter 15:

{{ember.lisp reset-meeting}}

## People

{{ember.lisp *people* here person-at look}}

A person has a place, a cell and a picture. The dragon is a person too, a bad-tempered one, and stops being `here` when it has been beaten.

`look` runs when A is pressed, and goes through what might be in front of the hero: a person, a chest, a gate.

What they say needs no system at all. It's a `case`:

{{ember.lisp talk-to-elder}}

The whole story of the game is in the order of the tests. Big games have a language for this. For seven of them, `cond` is one.

## The box

![The elder has a problem](images/ember-talk-0-7-6.png)

The text appears in the window, the layer from Patrol that doesn't scroll. Closed, it lies below the screen, at line 144. Open, it is at line 104.

{{ember.lisp open-box show-text}}

Letters appear one at a time, one in each frame, so that you hear a voice rather than get a letter in the post. With B held they all come at once, for people who have been here before. A `|` starts a new line.

The box covers the lower part of the screen, but sprites are drawn *over* the window. Somebody who stands there would shine through the words, so `draw-sprites` leaves out everyone below the line while the box is open.

## Words that fit

A line that is too long loses its last letters on the screen, and it's easy to overlook. During the making of this very game, five lines were one letter too long. So the words are checked as the game is built:

{{ember.lisp checked-text say}}

`say` is a game macro. Lisp runs it when it compiles the call, looks at the text, and then calls the routine `say-text`. If the text is too long you hear about it at once, with the text:

```text
In OPEN-CHEST: In (say "A shield! Blows will|hurt less now."): This does not
fit in the box (4 lines of 19 letters): "A shield! Blows will|hurt less now."
```

The first of the five was found by looking at a picture. A check like this one found the others.

## Buying things

{{ember.lisp ask-text buy talk-to-smith}}

`ask-text` returns true for A and false for B, so a conversation reads almost like English: *when they ask and you say yes, when you can pay, you have a sword*.

![A tempting offer](images/ember-talk-0-11-3.png)

### Exercises

1. Give everyone in the village something else to say when the hero has the key.
2. Add a fourth place, a tower or a house. What does the player find there that matters elsewhere?
3. Let one person walk about. Take care that nobody can be shut in.
4. Plant a flower on the short grass that tells a secret when it is looked at.
