# 8. When It Goes Wrong

*In this chapter you will learn to read the compiler's messages, to look at what it made, and to find the bugs that it can't see.*

## What the compiler says

The Tool Kit finds as much as it can while the game is built, and tries to say what to do. The ones you will meet first:

| Message | What happened |
|---|---|
| `In MAIN: A U16 is used where a U8 is wanted; convert it with (u8 ...)` | A word was put into a byte. Say that you mean it, or make the variable a `u16`. |
| `In MAIN: A condition must be a comparison or a boolean, not a U8 (0 is not false; write (/= x 0))` | `(when lives ...)` is a trap for people who know C *and* for people who know Lisp, so it isn't allowed. |
| `In MAIN: Y is not a variable or a constant` | A slip of the pen, or a missing `defram`. |
| `In MAIN: A signed I8 and an unsigned one cannot be compared; convert one` | -1 and 255 are the same byte. You must say which you mean. |
| `Routines cannot be recursive, because their variables have fixed places: F calls F` | Use a loop. |
| `In MAIN: The subscript 3 is outside T1` | Three elements are numbered 0, 1 and 2. |

> **Gotcha** A routine that `main` never reaches is left out of the cartridge *and isn't checked*. If a new routine has no errors at all on the first try, make sure that something calls it.

## What the compiler can't see

**Things that wrap round.** A sprite at the left edge that jumps to the right edge has gone below zero. Test before you subtract, as `move-basket` does.

**Subscripts that aren't constants.** `(aref speeds n)` with an `n` that is too large reads whatever comes after the table. Nothing stops it. If something impossible appears on the screen, look for this first.

**What was left behind.** A sprite stays until you hide it, and a tile until you replace it. If a ghost of the last screen remains, something wasn't cleared.

**Too much in one frame.** If the game slows down when the screen is full, look for multiplications, divisions and `random-below` inside loops, and for `print-number` in every frame when once per change would do.

## Making the machine talk

There is no debugger inside the Game Boy, but there is a screen, and a number on it is worth an hour of thought:

```lisp
(print-number 0 17 (u16 next-star) 3)
```

Put it in the main loop, look, and take it out again.

For more, open the cartridge in an emulator with a debugger, such as SameBoy, BGB or Emulicious. The file `stars.sym` gives it the names of your routines and variables, so you can watch `STAR-X` change or stop at `CAUGHT`.

## Reading the machine code

You never need this, but you may enjoy it. `rom-listing` shows what became of a routine:

```lisp
(gb:rom-listing (gb:build-rom) 'caught)
```

```text
03e6  CAUGHT:
03e6      ld a, [CAUGHT:1]
03e8      cp $7a
03ea      jmp c, CAUGHT.1
03ec      ld a, [CAUGHT:1]
03ee      cp $84
03f0      jmp nc, CAUGHT.1
03f2      ld a, [CAUGHT:0]
03f4      add $07
03f6      ld hl, BASKET-X
03f9      sub [hl]
03fa      cp $17
03fc      jmp nc, CAUGHT.1
03fe      ld a, $01
0400      ret
0401  CAUGHT.1:
0401      xor a
0402  CAUGHT.2:
0402  CAUGHT.exit:
0402      ret
```

The two parameters are `[CAUGHT:0]` and `[CAUGHT:1]`, at fixed addresses. The constants have been worked out: `(- +basket-y+ 6)` is `$7a`. And there is the trick from Chapter 4, add seven and compare once, in three instructions.

### Exercises

1. Break `stars.lisp` in five ways and read the five messages.
2. Take the test for room out of `move-basket`, and find the edge where the basket goes wrong first.
3. Use `rom-listing` on `drop-stars`. Which line of Lisp turned into the most instructions?
