# The Game Boy Tool Kit

Status: implemented in `lisp/gameboy/`, package `GAMEBOY` (nickname `GB`). User documentation: `docs/manual/gameboy-manual.md`.

| File | Contents |
|---|---|
| `00-gb-assembler.lisp` | expressions, the SM83 encoder, the linker, the cartridge header |
| `10-gb-program.lisp` | the game being defined, types, the defining macros, tiles and maps |
| `20-gb-analyze.lisp` | source forms to typed nodes |
| `25-gb-generate.lisp` | nodes to instructions, the peephole optimizer |
| `30-gb-build.lisp` | reachability, memory layout, start-up code, `build-rom`, `write-rom`, listings |
| `40-gb-library.lisp` | the run-time library, in the language itself, and the start of a game |

## Decisions

**A compiler, not an interpreter.** The console has 8 KB of memory and about 17,500 machine cycles a frame. The dialect has no run-time
allocation; Lisp's power is at build time (`defgbmacro`, `defconst`, `defdata`).

**Names are keywords.** `%norm` turns every symbol of a routine's source into the keyword of that name, so games can be written in any package
and the compiler needs no exported operators. Labels are strings, which cannot be confused with registers.

**Static frames.** The SM83 reaches its stack slowly and awkwardly. Each routine has a frame of fixed size, and `%place-frames` gives it the
first offset above all its callers' frames, as in compilers for the 8051. Routines active at once never overlap, and unrelated ones share memory.
Interrupt routines get offsets above everything `main` uses. Offsets below 117 are in high memory (`FF8A`-`FFFE`), where `LDH` is shorter and
faster. The price is no recursion, which is detected.

A caller stores arguments directly in the callee's frame. If a later argument contains a call, that call might use the same memory, so the
value waits on the stack instead (`%gen-call`).

**A in, HL in.** A byte is computed in A and a word in HL. There is no register allocation. Loading a simple operand uses only A and its
target, which decides evaluation order; `%gen-in-place` updates memory without going through HL; the peephole pass removes
reloads and jumps to jumps. A reload from a numeric address is kept, because that is a hardware register.

**Exits unbalance nothing.** `*%pushed*` counts the words on the stack, so `return` from inside an expression pops what is pending.

**Video memory.** `set-byte` queues writes (40 of 3 bytes); the vertical-blank handler does the sprite DMA, empties the queue and sets the scroll
registers, in about 800 of the 1,140 cycles available.

**Banks.** Bank 1 is in the window at `4000` except while `%far-byte`, `%far-word` or `%far-copy` reads another one, and these are below `4000`. So code, near tables and
addresses work as in 32 KB, and only the reading of a *moved* table is compiled differently (the node `:far`). Which tables have to move depends on the size of the code and the code on
which have moved, so `build-rom` compiles, moves as much as was too much (`%move-tables`) and compiles again; every round moves something. Tables whose addresses the game uses are pinned, since
an address without a bank would silently read the wrong bytes. `%BANK` holds the current bank and is written before the mapper, so an interrupt routine, which switches to bank 1, can put back what it found.
A 32 KB game contains none of this. The mapper is an MBC5.

**Saves.** The `defsave` variables are placed together, so a save is one block with a checksum and a signature made from their names and types. There are two copies and the good one is written last.

**Jumps.** `:jmp` starts as `JR` and grows to `JP` where it must. Growth is monotonic, so the iteration ends.

## Testing

`tests/lisp/gameboy-tests.lisp` has a small SM83 interpreter, used only to run compiled code in the tests. The main test compiles random typed
expressions and compares the results with Lisp's. The interpreter decodes instructions independently of the assembler's tables, but both could still share a
misunderstanding, so in development the same ROMs were run in Gambatte and mGBA through the libretro interface: 48 ROMs of 60 expressions
each agreed in both, as did 51,840 expressions in the interpreter. The example game was played by a script in both.

`*%move-everything*` moves every table that can be moved. With it, random expressions run with an interrupt every 97 instructions, and the example games, played by the same script as the 32 KB ones in both
emulators, showed the same pictures (with a fixed random seed, and a delay of two frames for the two whose levels take longer to draw). Saves are tested by cutting the power at 45 places.

## Not done

* Code in more than 32 KB (calls between banks), Game Boy Color features.
* Register allocation. Locals always live in memory.
* Music, and compression of tiles or maps.
