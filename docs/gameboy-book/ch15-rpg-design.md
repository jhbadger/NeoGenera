# Part V: Role-Playing Games {.unnumbered}

Games of growing: *Ember*, a short quest with a village, a wild field, a cave and a dragon.

# 15. Designing a Role-Playing Game

*In this chapter you will learn what drives a role-playing game, how to make a small world feel larger than it is, how to make battles about decisions, and how to find the right numbers without playing for a hundred hours.*

In an action game the player gets better. In a puzzle game the player gets wiser. In a role-playing game the *hero* gets better, and the player is the one who arranged it. That is the whole engine: *I couldn't, I prepared, now I can*.

## The loop

Go out, fight, come back richer and stronger, go out further. Every part of a role-playing game is a part of this loop, and each needs the others:

* **The world** gives you somewhere further to go.
* **Battles** stand in the way, and pay you.
* **Growth** (levels, a sword, a shield) turns the pay into being able to go further.
* **The village** is where you turn round. Rest, buy, hear something new.
* **The story** says why.

If one link is missing the wheel stops. If gold buys nothing worth having, nobody wants gold. If there is no further place to go, nobody wants strength.

## How big?

The famous role-playing games of the Game Boy came on cartridges four to thirty times the size of ours, with a battery to save the game. A quest for our 32 KB, played in one sitting, has to be *short*. Think of a short story, not of a novel. Ember has three places, three kinds of monster and a dragon, six people, three chests. A script that knows the way needs under four minutes. A person who doesn't should expect a good deal longer.

Short is a chance. Every person can say something worth hearing. Every chest can matter. You can cut everything that is there "because these games have it".

## A world that seems larger

**Show it before they can get there.** In Ember the road leads straight to the cave, and its gate is locked. Now the player has a question of their own, and the search for the key is *their* idea.

**Make a lock and a key that aren't called lock and key.** A river and the way round it. A monster that is too strong and the sword that changes it. A role-playing game is mostly doors that open when you have grown.

**Let the ground speak.** In the village nothing happens to you. In the field, monsters hide in the *tall* grass and not on the short, so that every walk is a decision: the quick way or the safe way. In the cave there is no safe ground. Three kinds of floor, three feelings, no explanation needed. (All right, one person mentions it.)

**Reward curiosity.** The two chests in the cave lie in dead ends. If the way that doesn't lead to the dragon leads to nothing, people learn not to look.

## Words

The box holds four lines of nineteen letters. This is a wonderful teacher. *Our great lamp has gone out, and the nights are long* is all that Ember says about its world, and you know what is wrong, and that somebody ought to do something about it.

* One thought in each box, three boxes at the most.
* Each person says one *useful* thing in their own voice. "Ghosts laugh at my sword. Sparks scare them, though" is a rule of the battle system, and it is also a person.
* When something has changed, somebody should notice. The elder speaks differently when you have the key, and again when you have the fire. Three texts, and the village is alive.

## Battles are decisions

If the best thing to do is always *Fight*, a battle is a delay. There must be a choice, and it has to depend on the situation. Ember has four:

| Choice | Good when | Costs |
|---|---|---|
| Fight | the monster's defence is low | nothing |
| Spark | its defence is high; sparks ignore it | 4 MP |
| Potion | the next blow might be the last | a turn, and 8 gold |
| Run | you can't win, or needn't | perhaps a turn |

That is small, but no row is always right. MP that you spend on a bat you won't have for a ghost. A battle isn't a problem by itself. It is a question about *the next one*.

**How often?** Too many fights, and walking is torture. The simplest rule, a small chance at every step, is a bad one: sometimes two battles come one step apart, and people stop looking around. Ember picks a number of steps, from 6 to 17, after each battle. It is still a surprise, but never twice in a row.

## Losing

What should it cost? If it costs nothing, danger is a word. If it costs an hour, people stop, and with a game that can't be saved an hour is all they have. In Ember the hero wakes up in the village with half of the gold. What you have *learnt* and what you have *found* stay yours. So even a lost fight was worth something, and you try again in a minute.

## Numbers

Under everything there is a table of numbers, and the numbers decide whether the game works. Start with the rule. Ember's is about the simplest there is:

> damage = attack + luck (0 to 3) − defence, but at least 1

Subtracting has a useful property: a monster whose attack is only a little more than your defence becomes harmless with a *single* new level or a shield. The change is sudden, and the player feels it. That is what we want in a short game. (In a long one it gets out of hand, and longer games usually divide.)

Then set the numbers from the *experience you want*, not the other way round:

1. A fight that suits your level should take two to four turns.
2. It should cost a fifth to a third of your strength, so that you can afford three or four before you have to think about the way back.
3. A new level should come after about five fights at first, and later after eight or ten.
4. The good sword should cost what you have earned by the time you begin to want it.

And then *don't believe it*. Try it, a thousand times. In Chapter 17 Lisp will fight those battles for us, in the time it takes to read this sentence.

### Exercises

1. Think of a place in a role-playing game that you remember. What was it that you couldn't do there at first?
2. Write what the first person you meet says, in three lines of nineteen letters. Then write it in two.
3. Invent a fifth choice for the battle. In which situation is it the only right one?
