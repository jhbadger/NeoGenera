# The Forth Tool Kit

The Forth Tool Kit gives NeoGenera a **Forth** system that follows the American National Standard for Information Systems,
*Programming Languages -- Forth* (ANS X3.215-1994, "ANS Forth"): the Core word set with its extensions and all the optional
word sets, an interpreter loop, source files and blocks, an editor mode, and a two-way bridge to Lisp. It is a classic Forth:
you type words, the text interpreter looks each up and executes it (or compiles it, between `:` and `;`), numbers go on a
stack, and you build the language upward from small words.

The Tool Kit has these parts:

* a **Forth world** (`fth`): a byte-addressed data space of 32-bit cells, the data, return and floating-point stacks, the
  dictionary of wordlists, and the text interpreter with its input sources (the terminal, strings, files, blocks);
* every word of the **Core**, **Core Extension**, **Block**, **Double-Number**, **Exception**, **Facility**, **File-Access**,
  **Floating-Point**, **Locals**, **Memory-Allocation**, **Programming-Tools**, **Search-Order** and **String** word sets (and
  their extensions), except the assembler words, which have no machine to assemble for;
* the interactive loop (`:Forth`), the commands to load files, and the package `FORTH` to use Forth from Lisp and to give
  Forth words written in Lisp;
* **Forth mode** in the editor (`.fs`, `.fth`, `.4th`, `.forth`, `.fb`): colouring, indentation, interpreting the definition,
  region or buffer at the cursor, stack display, `SEE` and completion.

## Using the Tool Kit for the first time

In the Listener type `:Forth`. The prompt is the cursor: a Forth reads lines, and answers `ok` after each.

```
:Forth
NeoGenera Forth (ANS Forth); BYE returns.
1 2 + .
3  ok
: square ( n -- n*n ) dup * ;
 ok
7 square .
49  ok
.( hello ) cr
hello
 ok
bye
```

In the Listener the prompt becomes `Forth> ` (set `*forth-prompt*` to change it) and every line you type goes to Forth, including
those starting with `:`, until `BYE`; then the Listener is back to Lisp. Inside a definition the answer is `compiled`, so you can tell. An error prints its meaning and empties the stacks, as
`ABORT` does:

```
5 0 /
Error: division by zero
nosuchword
Error: undefined word: nosuchword
```

Everything on a line is interpreted before the `ok`. Definitions may span lines. `BYE` (or the end of input) returns to the
Listener; what you defined stays: `:Forth` again gives the same system, with the same dictionary and stacks. `:Reset Forth`
starts a new one.

Commands without entering the loop: `:Forth Eval 2 3 + .` interprets one line and shows its output and the stack;
`:Load Forth File examples/forth/hello.fth` loads a file; `:Show Forth Stack`; `:Show Forth Words`; `:See Forth Word square`.

## Forth from Lisp

The package `FORTH` (and the functions with `forth-` names) is the programmatic interface:

| Call | What it does |
|---|---|
| `(forth:eval "1 2 +")` | interprets the text (any number of lines) and returns the data stack as a list, top last: `(3)` |
| `(forth:eval-output text)` | the same, returning `(values output-string stack)` |
| `(forth:load-file "x.fth")` | interprets a source file |
| `(forth:call "WORD" 1 2)` | pushes the arguments and executes a word |
| `(forth:push 5)`, `(forth:pop)`, `(forth:stack)`, `(forth:float-stack)`, `(forth:clear)` | the stacks |
| `(forth:define "NAME" n-in n-out fn)` | a Forth word that calls the Lisp function `fn` on the `n-in` cells it pops |
| `(forth:repl :input stream :output stream)` | the interactive loop on streams |
| `(forth:make-world)`, `:forth world` | independent Forth systems; `(forth:reset)` discards the default one |

A Forth error is signalled as `forth-error` with `(forth-error-code e)` the THROW code and `(forth-error-message e)` its text;
the source file and line are in `(forth-error-where e)`. After an error the stacks are cleared and compilation is abandoned,
as `ABORT` does (pass `:reset-on-error nil` to keep them).

```lisp
(forth:define "LOG2" 1 1 (lambda (n) (1- (integer-length n))))
(forth:eval "1000000 LOG2")                     ; => (19)
(forth:eval "S\" (expt 2 20)\" LISP-EVAL")      ; the other direction: => (19 1048576)
```

`LISP-EVAL ( c-addr u -- ... )` reads and evaluates a Lisp expression in a string: an integer goes on the data stack, a
float on the floating-point stack, a string as `( c-addr u )` in PAD, `T` and `NIL` as true and false; anything else is
printed.

## The system

* **Cells** are 32 bits, two's complement; arithmetic wraps. Characters are bytes (8 bits); the address unit is the byte.
  Data space is little-endian memory of one megabyte (`*forth-memory-size*`); the upper half is the `ALLOCATE` heap and the
  dictionary grows in the lower. Unaligned `@` and `!` are allowed. Addresses outside data space throw -9.
* **Division** is floored: `/`, `MOD`, `/MOD`, `*/` round toward minus infinity (`S" FLOORED" ENVIRONMENT?` is true);
  `FM/MOD` and `SM/REM` give both kinds explicitly. `-7 2 /` is -4.
* **Flags** are 0 and -1 (all bits set).
* **Names** are found without regard to case and may be of any length. The name being defined is not found until `;` ends
  it: use `RECURSE`. A word defined again hides the old one for later definitions, but definitions already compiled keep the old one.
* **Stacks**: data stack 16384 cells, return stack 8192 cells, floating-point stack 256. Underflow throws -4 (-6, -45),
  overflow -3 (-5, -44). Recursion deeper than Lisp's own stack allows is caught as -5 by `CATCH`.
* **Loops** keep their parameters on the return stack as the standard describes: `I`, `J`, `UNLOOP`, `LEAVE`, `?DO`, `+LOOP`.
  The test for the end of a loop is the one the standard specifies (crossing the boundary between limit-1 and limit), so
  loops that run through the wrap-around of the cell range end where they should.
* **Compiled code** is a vector per definition run by a threaded-code interpreter: `SEE word` prints it (operation codes
  are named). The hot words (`DUP + @ I 1+ ...`) are compiled as inline operations.
* **Numbers** in the input: `-12`, `12.` (a double: `12 0`), `$FF`, `#10`, `%101` (hexadecimal, decimal, binary whatever
  `BASE` is), `'A'` (a character), and, when `BASE` is 10, floating-point numbers with an `E`: `1E`, `1.5E3`, `-2E-3`,
  which go on the floating-point stack (or into the definition as literals).
* **Floating point** is IEEE double (`F@ F!` and `DF@ DF!` store 8 bytes; `SF@ SF!` store single precision); `FLOATS` is 8.
  `F.` shows up to `PRECISION` significant digits (default 15, `SET-PRECISION`) without trailing zeros in fixed notation,
  `FS.` in scientific, `FE.` in engineering notation. Results that overflow throw -43, division by zero -42, a domain error
  (`-1E FSQRT`, `0E FLN`) -46. There are no infinities or NaNs.
* **`ENVIRONMENT?`** answers `/COUNTED-STRING` 255, `/HOLD` 128, `/PAD` 256, `ADDRESS-UNIT-BITS` 8, `FLOORED`, `MAX-CHAR` 255,
  `MAX-D`, `MAX-N`, `MAX-U`, `MAX-UD`, `RETURN-STACK-CELLS`, `STACK-CELLS`, `FLOATING-STACK`, `#LOCALS` 16, `WORDLISTS`, and true
  for the name of every word set that is provided (`CORE`, `CORE-EXT`, `BLOCK`, `DOUBLE`, `EXCEPTION`, `FILE`, `FLOATING`, `LOCALS`,
  `MEMORY-ALLOC`, `TOOLS`, `SEARCH-ORDER`, `STRING`, and their `-EXT`).

### Exceptions

`CATCH` and `THROW` use the standard codes (table 9.2 of the standard). The system throws -1 for `ABORT`, -2 for `ABORT"`,
-3/-4 stack overflow/underflow, -9 invalid address, -10 division by zero, -11 result out of range, -13 undefined word, -14
interpreting a compile-only word, -16 zero-length name, -22 control structure mismatch, -29 compiler nesting, -31 `>BODY` of
a word not made by `CREATE`, -32 invalid `TO`, -35 bad block number, -37/-38 file errors, -42 to -46 floating-point errors,
-56 `QUIT`, -58 `[IF]` without `[THEN]`; and the codes you give. When `CATCH` returns a non-zero code the stacks have the
depth they had at the `CATCH`, the return stack is unwound, the input source is restored, and a definition that was being
compiled is abandoned. A Lisp error inside a word (stack exhaustion, an error of a word you defined with `FORTH:DEFINE`) is
also caught: as -5 for stack exhaustion, -10 for division by zero and -9 otherwise.

### Defining words

`CREATE` makes a word that pushes its data address (`>BODY`); `DOES>` gives it behaviour, and a defining word may contain
several `DOES>`, each applying when the new word is used, as in the standard's `WEIRD:` example. `VALUE` and `TO` work for
values and for locals. `MARKER` removes everything defined after it (including itself and the wordlists made since),
`FORGET` does the same for the named word. Words made by `:NONAME` have no name and leave their execution token.

**Locals** are the standard `(LOCAL)` and `LOCALS| a b |` (the first name takes the top of the stack) and the usual
extension `{: a b | c -- result :}`, also spelled `{ a b | c -- result }` as `: 2swap { a b c d -- } c d a b ;` (arguments from the stack, the first deepest; names after `|` start at zero; text after
`--` is a comment). Up to 16; a definition may have one declaration. `TO name` changes a local.

### The search order

`WORDLIST`, `GET-ORDER`, `SET-ORDER`, `SEARCH-WORDLIST`, `DEFINITIONS`, `ALSO`, `PREVIOUS`, `FORTH`, `ONLY`, `ORDER` and
`VOCABULARY` are all there. `ONLY` sets the minimal order, which holds just the words that get you back (`FORTH`, `ALSO`,
`ONLY`, `ORDER`, `PREVIOUS`, `DEFINITIONS`, `VOCABULARY`, `SET-ORDER`, `GET-ORDER`, `FORTH-WORDLIST`, `WORDLIST`, `GET-CURRENT`,
`SET-CURRENT`, `SEARCH-WORDLIST`). A vocabulary replaces the first wordlist of the order when named; use `ALSO name`.

## Source files and blocks

`INCLUDED ( c-addr u -- )`, `INCLUDE name`, `REQUIRED`, `REQUIRE name` and `INCLUDE-FILE ( fileid -- )` interpret a file line by
line (`REFILL` reads the next line, so `( ... )` comments may span lines). A relative name is looked for in the current
directory, then in the directory of the file being loaded, then in `*forth-include-path*`. An error names the file and line.
A file loaded as part of a system (`:Load System`) is loaded the same way.

The **File-Access** words work on whole files held in memory: `OPEN-FILE`, `CREATE-FILE`, `READ-FILE`, `READ-LINE`,
`WRITE-FILE`, `WRITE-LINE`, `FILE-POSITION`, `REPOSITION-FILE`, `FILE-SIZE`, `RESIZE-FILE`, `FLUSH-FILE`, `CLOSE-FILE`,
`DELETE-FILE`, `RENAME-FILE`, `FILE-STATUS`, `R/O W/O R/W BIN`. A write changes the copy in memory; `FLUSH-FILE` and
`CLOSE-FILE` write it back. The I/O result is 0 for success, -38 for a file that does not exist, -37 otherwise.

**Blocks** are 1024 bytes, four buffers. They live in memory and start blank; `USE filename` makes a block file the store
(reading it now, and writing it on `SAVE-BUFFERS`). `BLOCK`, `BUFFER`, `UPDATE`, `SAVE-BUFFERS`, `FLUSH`, `EMPTY-BUFFERS`, `LOAD`,
`THRU`, `LIST`, `SCR` and `BLK` behave as the standard says; `\` in a block skips to the end of its 64-column line.

## Input and output

Output goes to `*standard-output*`: `EMIT`, `TYPE`, `.`, `.R`, `D.`, `F.` and the rest, with `CR` ending the line. `KEY`,
`ACCEPT`, `EXPECT`, `QUERY` and `REFILL` read `*standard-input*` (a line at a time for all but `KEY`), so in the Listener loop
they take what you type next. `KEY?` is true when input is waiting. `AT-XY` has no effect and `PAGE` ends a line: the Listener is
not a cursor-addressable terminal. `MS` sleeps; `TIME&DATE` gives Greenwich time.

`S"` in interpretation state returns the string in one of two buffers used in turn (1023 characters); in a definition the
string is kept in data space. `S\"` (an extension) translates `\a \b \e \f \l \m \n \q \r \t \v \z \" \\ \xHH`.

## Forth mode in the editor

Files ending in `.fs`, `.fth`, `.4th`, `.forth` or `.fb` are edited in Forth mode, which colours comments (`\` and `( ... )`,
which may span lines), strings, control words, standard words, the names being defined and numbers, and indents by the
nesting of definitions and control structures.

| Keys | Command |
|---|---|
| `TAB`, `C-j` | indent the line or region; end the line and indent the next |
| `C-c C-c` | interpret the definition at the cursor (or the line) in the Forth system |
| `C-c C-r`, `C-c C-l`, `C-c C-b` | interpret the region, the line, the buffer |
| `C-c C-s` | show the stack in the echo area |
| `C-c C-d` | show the decompilation (`SEE`) of the word at the cursor |
| `M-<tab>` | complete the word before the cursor from the dictionary |
| `C-M-a`, `C-M-e` | start and end of the definition |

Output appears in the Listener when one is open, else in the buffer `*Forth Output*`.

## Differences from the standard, and limits

* **The assembler words** `CODE`, `;CODE` and `ASSEMBLER`, and `EDITOR`, are present but throw -21: there is no machine code
  to assemble. (`TOOLS-EXT` is therefore partial.) For speed in Lisp, write the word with `FORTH:DEFINE`.
* **`SAVE-INPUT` and `RESTORE-INPUT`** save only the `>IN` position of the current line.
* **`EXECUTE` of `EXIT`** is not supported (it throws -21); compile `EXIT` in a definition.
* **Control-flow stack items** are plain numbers on the data stack, so `CS-PICK` and `CS-ROLL` are `PICK` and `ROLL`; mismatched
  control structures are not always detected (`IF` ... `UNTIL` compiles).
* **Dictionary space** and data space are one region, but compiled code is not in it: `HERE` is not where a definition's code
  is, and `,` and `C,` inside a definition being compiled put data in data space, not code in the definition.
* **Interpreting `."`, `C"`, `[CHAR]`** and other compile-only words: `."` prints at once (a common extension); the others
  throw -14.
* **Words executed from `EVALUATE`** see the string in place (its text is the parse area).
* **Characters above 127** pass through as bytes; the Listener may show them as UTF-8.

## Conformance

`tests/forth/core-tests.fth` is a Forth-level test suite in the style of the usual ANS test harness (`T{ ... -> ... }T`):
about 530 checks of the Core words, the double, string, floating, locals, search-order, exception and memory words, run by
`make test` through `tests/lisp/forth-tests.lisp` together with the Lisp-level tests of every word set, the file and block
words, the loop, the Lisp interface and Forth mode. Every word name that appears in the standard is defined (a test reads the
word list of the standard). The programs in `examples/forth/` (`hello.fth`, `numbers.fth`, `defining.fth`, `dna.fth`) and
`examples/21-forth.lisp` show the Tool Kit at work.
