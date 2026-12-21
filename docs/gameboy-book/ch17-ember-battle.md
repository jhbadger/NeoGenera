# 17. Ember, Part Two: Battles and Numbers

*In this chapter you will make a battle in turns, let the hero grow, and use a thousand simulated fights to find numbers that work.*

![A dragon with one eye and no patience](images/ember-battle-3.png)

## Tables first

{{ember.lisp *levels* *monsters* meetings}}

Everything that decides how hard the game is, on a single screen. The hero has eight levels: HP, MP, attack, defence, and the experience it takes to get there. A monster has HP, attack, defence, and what it pays in experience and gold. `meetings` says who lives where, with four chances for each place: in the field three slimes and a bat, in the cave two bats and two ghosts.

From these lists `defdata` makes the console's tables, one for each column:

```lisp
(defdata level-hp u8 (mapcar #'first *levels*))
(defdata level-mp u8 (mapcar #'second *levels*))
```

The lists stay in Lisp as well, and that will be useful in a moment.

## A turn

{{ember.lisp damage take-from battle}}

A battle is a loop: the hero does something; if the monster is beaten, collect the pay; the monster does something; if the hero is beaten, leave. `battle` returns true if the hero is still standing, and whoever called it decides what that means. After a slime you go on walking. After the dragon the story goes on.

{{ember.lisp hero-turn}}

Look at the choices that *don't* work out. Spark without MP and Potion without potions say so and let the player choose again: the `loop` just goes round. Running away can fail, and *does* cost the turn. The first kind is a slip of the finger, and shouldn't be punished. The second is a risk that was taken.

You can't run from the dragon. The game says so in three words.

## Growing

{{ember.lisp win-battle}}

A new level fills up HP and MP. It makes the moment a present, and it has a purpose in the design as well: somebody who is nearly dead and nearly at the next level has a real reason to risk another fight.

## A thousand battles

Now to the question from Chapter 15. Are the numbers *right*? You could play for a week. Or you could write the battle once more, in ordinary Lisp, with the same lists:

{{ember.lisp chance-to-win}}

It plays like a sensible person: a potion if the next blow might be the last, a spark if it does more than the sword would, otherwise a blow. It returns the percentage of fights won, and the average HP that a won one cost. With the game loaded, ask it something:

```lisp
(chance-to-win 2 2)     ; a ghost, at level 2
```

And here is the complete picture. Each fight begins with full HP and MP; the number after the minus sign is the HP lost. The last column has the sword, the shield and three potions.

```text
Level  Slime       Bat         Ghost       Dragon      Dragon, equipped
  1    100% - 0     99% -10      0% - 0      0% - 0      0% - 0
  2    100% - 0    100% - 6     67% -17      0% - 0      0% - 0
  3    100% - 0    100% - 1    100% -11      0% - 0      0% - 0
  4    100% - 0    100% - 0    100% -10      0% - 0      5% -37
  5    100% - 0    100% - 0    100% - 9      0% - 0    100% -29
  6    100% - 0    100% - 0    100% - 6      0% - 0    100% -37
  7    100% - 0    100% - 0    100% - 6     99% -55    100% -34
  8    100% - 0    100% - 0    100% - 2    100% -42    100% -24
```

(300 fights for each number; yours will differ by a little.)

Take a minute to read it, because it is the game.

**The slime** costs nothing while there is MP, since one spark beats it. But the hero has MP for only *one* spark at level 1. The second slime has to be fought with a stick. So the table is too kind here: it shows single fights, not a walk.

**The ghost** can't be beaten at level 1, is a gamble at 2 and safe at 3, but still costs a quarter of your HP then. That is just what the first monster of a new place should do: *not yet... now*.

**The dragon** is the interesting column. By strength alone you need level 7. With the sword, the shield and potions, level 5 will do. That difference is the *reward for looking around*: whoever explores the cave and talks to the smith saves two levels. And if you never find the shield, you can still win. It just takes longer.

**The step from 5% to 100%** between levels 4 and 5 is very steep. This is subtraction at work: a few points on each side turn a hopeless fight into a certain one. For a short game that is fine, because "one more level" is good advice. If you want the outcome to be in doubt for longer, luck must weigh more: try 0 to 7 instead of 0 to 3, and look at the table again.

> **Tip** There are two battle systems now, one in the game and one in Lisp, and they must agree. When you change a rule, change both, and keep `chance-to-win` next to the tables so that you don't forget.

The script that played the whole game for this book reached the dragon at level 5 in one run and at level 6 in another, and won both times without ever falling. It had fought 26 and 30 battles by then. It always knew the way, which you won't, but it had no more luck than anybody else.

## The end

{{ember.lisp the-end}}

An ending can be short. But there must be one, somebody has to say thank you, and the lamp has to burn.

![](images/ember-end.png)

### Exercises

1. Make the dragon beatable at level 4 for one player in two. Change only *one* number, and prove it with `chance-to-win`.
2. Let the slime split: when it is beaten, there is one chance in four that a second one attacks.
3. Give monsters something to choose as well. A bat that flees when it is weak, or a ghost that heals itself.
4. Write `walk-to-win`, which simulates several fights in a row without rest. At which level can one get to the dragon from the gate?
5. Add a second spell. Before you do, write down when it is right and when it is wrong.
