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
| `45-gb-color.lisp` | palettes, pictures in colour, and what is different in the library of a game with colours |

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

**Code in several banks.** When no table is left to move and the code is still too much, `build-rom` sets `*%code-banks*` and compiles once more. Now the window holds the bank of the routine that runs, and `%BANK` says which. Bytes `0000`-`3FFF`
hold everything that may be reached through a plain address from any bank: assembly code (which may pass arguments in registers), pinned and near tables, and quoted texts, whose addresses are ordinary words. A literal text in `print-at` is only
read there, so it becomes a `%print-far` and can be in any bank. Static frames make calls between banks easy: arguments are in memory, not on the stack or in registers. `%link-banks` replaces the label `R` in a call from another bank by `R.far`, eight
bytes that load the address and bank of `R` and jump to `%far-call`, which saves the caller's bank on the stack, and keeps A and HL when it puts it back. The readers of far tables put back the bank they found, not bank 1 (`*%bank-keepers*`), and the
interrupt entries switch to the bank of their routine. `%split-code` fills the room in the first 16 KB with the library and then the routines with the most calls for their size; the others follow the order of the call graph, bank after bank, and tables
take what is left. Games that fit without this are the same, byte for byte, as before it existed.

**Saves.** The `defsave` variables are placed together, so a save is one block with a checksum and a signature made from their names and types. There are two copies and the good one is written last.

**Colour belongs to tiles.** The Game Boy Color wants a palette for every cell of the map and every sprite. Asking the programmer for it would change every drawing routine, so `deftiles` names it once, `tile-palettes` maps
tile numbers to palettes at run time (in memory, because `load-tiles` changes it), and `set-byte` and `put-sprite` look it up. `*%color-library*` redefines those routines and is loaded only by `:color`, so other games compile to the same bytes.

A queued write then has 4 bytes, the last being the attributes for the second bank of video memory. The handler reads the queue with the stack pointer, 20 cycles a tile, since the plain loop could not do 40 in time. New palettes (128 bytes, about 580
cycles) take the place of the queue in their frame. On the original console there is no second bank, and the attribute would overwrite the tile, so `%set-cell` queues the tile number twice there; the handler needs no test.

**Two copies of the colours.** `palette-data` is what the game asked for and `%shown` what it looks like at the current brightness, so palettes can change during a fade and nothing is lost by going to black.

**Jumps.** `:jmp` starts as `JR` and grows to `JP` where it must. Growth is monotonic, so the iteration ends.

## Testing

`tests/lisp/gameboy-tests.lisp` has a small SM83 interpreter, used only to run compiled code in the tests. The main test compiles random typed
expressions and compares the results with Lisp's. The interpreter decodes instructions independently of the assembler's tables, but both could still share a
misunderstanding, so in development the same ROMs were run in Gambatte and mGBA through the libretro interface: 48 ROMs of 60 expressions
each agreed in both, as did 51,840 expressions in the interpreter. The example game was played by a script in both.

`*%move-everything*` moves every table that can be moved. With it, random expressions run with an interrupt every 97 instructions, and the example games, played by the same script as the 32 KB ones in both
emulators, showed the same pictures (with a fixed random seed, and a delay of two frames for the two whose levels take longer to draw). Saves are tested by cutting the power at 45 places.

With `:code` as its value, every routine that can be moved is as well, each to a bank of its own as long as there are any. The random expressions agree with Lisp that way too. In PyBoy, eight example games
played by a script showed the same pictures scattered as whole, except where the slower calls shifted the time of a key press or an animation; a 2 MB game with 890 KB of code computed what Lisp did.

## Not done

* Register allocation. Locals always live in memory.
* Music, and compression of tiles or maps.
