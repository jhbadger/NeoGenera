# The Forth Tool Kit

*In this chapter you will learn Forth as NeoGenera implements it: an ANS Forth (X3.215-1994) with every standard word set, an interactive loop in the Listener, source files and blocks, an editor mode, and a two-way bridge to Lisp. You will learn the stack and the way Forth programs are built from tiny words, how to control flow, use memory and text, define your own defining words with `CREATE ... DOES>`, handle errors with `CATCH` and `THROW`, and drive Forth from Lisp and Lisp from Forth. All the examples were run, and the transcripts are the system's own output.*

## A language you can hold in your head

Forth is the odd one out among the languages in this book. Lisp, Pascal, C and Prolog all have a grammar, a compiler front end and a body of rules about scope and evaluation. Forth has almost none of that. A Forth program is a stream of *words* separated by blanks. The interpreter reads a word, looks it up in the dictionary and executes it, or, if it is a number, pushes it on a stack. There is one rule about syntax: words are separated by spaces. Everything else, including `IF`, `DO`, comments, strings and the very idea of defining a function, is a word that somebody defined, and so you can define your own.

Two things follow. First, Forth programs are built bottom-up: you write many very small words, test each one at the terminal the moment you finish it, and combine them into larger ones. The language is designed for that style, and the Tool Kit's interactive loop is the place to enjoy it. Second, because the whole machine is simple (a data stack, a return stack, a dictionary, and a text interpreter), you can understand all of it. That is why Forth survives in embedded systems, boot firmware and anywhere that a complete programmable system has to fit in a few kilobytes.

The Tool Kit is not a Forth translated to Lisp. The design notes explain why: Forth is defined by its machine. `CREATE ... DOES>`, `STATE`, `>IN`, `POSTPONE`, `EVALUATE` and the search order only make sense inside that machine. So the Tool Kit contains a real Forth machine written in Lisp: a byte-addressed data space of 32-bit cells, three stacks, a dictionary of wordlists, and a threaded-code inner interpreter whose primitives are Lisp functions. On top of that sit the Core and Core Extension word sets and all the optional sets: Block, Double-Number, Exception, Facility, File-Access, Floating-Point, Locals, Memory-Allocation, Programming-Tools, Search-Order and String. Only the assembler words are missing, since there is no machine code to assemble.

## Entering Forth

In the Listener, type `:Forth`. The prompt changes, every line you type goes to Forth (including lines that start with `:`, which would normally be Listener commands) and `BYE` returns you to Lisp. Forth answers `ok` after each line it has interpreted:

```text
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

Several details are worth noticing. `1 2 + .` is written in **postfix**: the numbers come first and the operator after. `.` prints the number on top of the stack (followed by a space, which is why you see `3  ok` with two spaces). The definition `: square ( n -- n*n ) dup * ;` starts with a colon, a name, a *stack comment* in parentheses (documentation only; the interpreter skips it) and ends with a semicolon. And `.( hello )` prints text immediately, even outside a definition.

Inside a multi-line definition the answer to each line is `compiled` instead of `ok`, so you can tell that you are still inside a definition:

```text
: cube ( n -- n^3 )
 compiled
   dup dup * *
 compiled
;
 ok
3 cube .
27  ok
```

Errors print their meaning and *empty the stacks*, exactly as the standard `ABORT` does:

```text
5 0 /
Error: division by zero
nosuchword
Error: undefined word: nosuchword
```

If an error happens in the middle of a definition, the half-built definition is abandoned too. That is a common cause of surprise: you mistype a word in line 3 of a 5-line definition, and the whole definition disappears. This is harmless once you expect it.

> **Note** The Listener also gives you commands that do not enter the loop: `:Forth Eval 2 3 + .` interprets one line and shows its output; `:Load Forth File examples/forth/hello.fth` loads a file; `:Show Forth Stack` and `:Show Forth Words` display the stack and the dictionary; `:See Forth Word square` decompiles a word. `:Reset Forth` throws away the whole system and starts a new one. Leaving the loop with `BYE` keeps your definitions, so `:Forth` again gives you the same dictionary.

```text
:Forth Eval : tri dup 1+ * 2 / ; 10 tri .
55
:Forth Eval 1 2 3
Stack: 1 2 3
```

## The stack

Everything in Forth works through the **data stack**. A number pushes itself. A word like `+` pops two numbers and pushes their sum. To see the stack without changing it, use `.S`, which prints the depth in angle brackets followed by the contents, bottom first:

```text
2 3 4 .s
<3> 2 3 4  ok
```

`DEPTH` pushes the number of items; `DROP` discards the top. The stack words rearrange items. A **stack comment** `( before -- after )` describes each word's effect, with the top of the stack on the right. The ones you need immediately:

| Word | Effect | Meaning |
|---|---|---|
| `DUP` | `( a -- a a )` | duplicate the top |
| `DROP` | `( a -- )` | discard the top |
| `SWAP` | `( a b -- b a )` | exchange the top two |
| `OVER` | `( a b -- a b a )` | copy the second item to the top |
| `ROT` | `( a b c -- b c a )` | rotate the third item to the top |
| `NIP` | `( a b -- b )` | drop the second item |
| `TUCK` | `( a b -- b a b )` | copy the top under the second |
| `2DUP`, `2DROP`, `2SWAP`, `2OVER` | pairs | the same for pairs of cells |
| `?DUP` | `( a -- a a \| 0 )` | duplicate only if non-zero |
| `PICK`, `ROLL` | `( xn ... x0 n -- ... )` | reach deeper into the stack |
| `>R`, `R>`, `R@` | | move to, from and copy from the **return stack** |

```text
1 2 3 rot .s
<3> 2 3 1  ok
1 2 over .s
<3> 1 2 1  ok
1 2 3 nip .s
<2> 1 3  ok
```

(Each of those lines was run on an empty stack. Notice that `ROT` moved the *deepest* of three items to the top. A word that is not in the standard may be missing: there is no `-ROT` or `CLEAR`, so people define `: -ROT ROT ROT ;` themselves, as we do later.)

The return stack is the second stack. It holds the return addresses of nested word calls and the parameters of loops, and the standard allows you to use it temporarily as extra storage with `>R` and `R>`, as long as you leave it as you found it before the word ends. That is the main rule of return-stack use: balance every `>R` with an `R>` in the same definition.

### Arithmetic

Arithmetic is all postfix, which means no parentheses and no precedence. `(3 + 4) * 5` is just `3 4 + 5 *`:

```text
3 4 + 5 * .
35  ok
```

The Core arithmetic words are `+ - * / MOD /MOD */ */MOD NEGATE ABS MIN MAX 1+ 1- 2* 2/` and the bit operations `AND OR XOR INVERT LSHIFT RSHIFT`. Comparisons leave a **flag**: `0` for false and `-1` (all bits set) for true. That is not an accident. Because true is all ones, `AND`, `OR` and `INVERT` work equally well on flags and on bit patterns.

```text
-1 . 0 . true . false . 5 3 > . 3 5 > . 5 3 and . 5 3 or . 5 3 xor . 5 invert .
-1 0 -1 0 -1 0 1 7 6 -6  ok
```

Integers are **32-bit cells**, two's complement, and arithmetic wraps without complaint. This is the property that most often bites people coming from Lisp:

```text
2147483647 1+ .
-2147483648  ok
1000000 1000000 * .
-727379968  ok
```

If you need the full product, use the double-number words: `M*` multiplies two single-cell numbers into a double-cell result, and `D.` prints a double:

```text
1000000 1000000 m* d.
1000000000000  ok
```

Division is **floored**: it rounds toward minus infinity, which is the standard's choice for `/`, `MOD`, `/MOD` and `*/` here. (`SM/REM` and `FM/MOD` give symmetric and floored explicitly if you need to be sure.)

```text
10 3 / . 10 3 mod . -7 2 / . -7 2 mod . -7 2 /mod . .
3 1 -4 1 -4 1  ok
```

Read the last pair: `-7 2 /MOD` leaves remainder 1 and quotient -4, and the two dots print the quotient first (it is on top). Division by zero is an error, not a wrap:

```text
5 0 /
Error: division by zero
```

Numbers may be typed in several notations regardless of the current `BASE`: `$FF` is hexadecimal, `#10` decimal, `%101` binary, `'A'` a character code. A number ending in a point is a double:

```text
$ff . #10 . %101 . 'A' . 12. .s
255 10 5 65 <2> 12 0  ok
```

`BASE` itself is a variable: `HEX` and `DECIMAL` set it, and you can store any radix from 2 to 36 into it with `16 BASE !`.

## Defining words

A **colon definition** creates a new word out of existing ones. The name follows the colon; the body continues until the semicolon:

```text
: cube dup dup * * ;
 ok
5 cube .
125  ok
```

That is all there is to a function definition. The stack comment is the contract: `( n -- n^3 )` says "takes one number, leaves one". Good Forth style is to write one for every word. The system does not check it, so it is documentation for you and for the next reader.

You can look inside a definition with `SEE`. The Tool Kit compiles every definition into a vector of operation codes executed by a threaded-code interpreter, and `SEE` prints them with their offsets:

```text
see cube
: cube
    0  DUP
    1  DUP
    2  *
    3  *
    4  EXIT
;
 ok
: t3 if 1 else 2 then ;
 ok
see t3
: t3
    0  0BRANCH 6
    2  LIT 1
    4  BRANCH 8
    6  LIT 2
    8  EXIT
;
 ok
```

This listing makes the structure of the system tangible. `IF` compiled a `0BRANCH` (branch if the flag is zero) to offset 6; `ELSE` compiled an unconditional `BRANCH` over the else part; literals are `LIT`. There is no parse tree, no syntax: just a flat list of operations and branch targets, which is exactly why Forth compilers are so small.

### Factoring

The Forth idiom is to make words *short*: a definition of more than a few lines is usually a sign that something should be factored out. Short words are easy to test (type their inputs, run them, look at the stack) and they give the program its vocabulary. Compare:

```forth
: sumsq  dup * swap dup * + ;
```

with the same idea built from a named part:

```text
: sq dup * ;
 ok
: sumsq sq swap sq + ;
 ok
3 4 sumsq .
25  ok
```

The second is easier to read and the first is easier to get wrong. We will use the factored style from here on.

### Recursion

Within a definition, the word being defined is not yet visible (it only appears when the `;` finishes it), so a word cannot call itself by name. `RECURSE` does it:

```text
: fact dup 1 > if dup 1- recurse * then ;
 ok
10 fact .
3628800  ok
20 fact .
-2102132736  ok
```

The last result is wrong, and not because of recursion: 20 factorial does not fit in 32 bits, so the result wrapped. Cells are 32 bits; compute factorials past 12 with doubles or with a Lisp call.

A word defined *again* hides the old one for later definitions, but definitions already compiled keep calling the old one. This lets you redefine a word in terms of its own previous version, and it is also why changing a word does not change its callers until you recompile them. (`FORGET`, and `MARKER`, which we meet later, discard definitions.)

## Control flow

Forth's control structures are words that compile branches. They work only inside definitions. All use the stack as the place where flags come from.

**Conditionals**: `flag IF ... THEN` and `flag IF ... ELSE ... THEN`:

```text
: sign. dup 0< if drop ." negative" else 0= if ." zero" else ." positive" then then ;
 ok
-5 sign. cr
negative
 ok
9 sign. cr
positive
 ok
```

(`."` prints the string up to the closing quote; it is only for use in definitions, where its text is compiled in.)

**Counted loops**: `limit start DO ... LOOP`. Inside the loop, `I` is the current index and `J` the index of the next outer loop:

```text
: test2 5 0 do 5 0 do i j * 3 .r loop cr loop ;
 ok
test2
  0  0  0  0  0
  0  1  2  3  4
  0  2  4  6  8
  0  3  6  9 12
  0  4  8 12 16
 ok
```

(`.R` prints a number right-aligned in a field of the given width.) `?DO` skips the loop altogether when limit and start are equal, which `DO` does not: a `DO` with equal limits would run 2^32 times. Use `?DO` whenever the count might be zero. `+LOOP` steps by an amount other than 1, and `LEAVE` exits the loop early:

```text
: downto 0 10 do i . -1 +loop ;
 ok
downto
10 9 8 7 6 5 4 3 2 1 0  ok
: early 10 0 do i 5 = if leave then i . loop ;
 ok
early
0 1 2 3 4  ok
```

`LEAVE` leaves the loop, not the word. To leave the word, use `EXIT`, and if you do that inside a loop you must first `UNLOOP` to discard the loop parameters from the return stack. The loop-end test is the one the standard specifies (it detects crossing the boundary between limit-1 and limit), so loops behave correctly even across the wrap-around of the 32-bit range.

**Indefinite loops** come in three shapes. `BEGIN ... flag UNTIL` loops until the flag is true; `BEGIN ... flag WHILE ... REPEAT` tests in the middle; `BEGIN ... AGAIN` loops forever (until an `EXIT` or an exception):

```text
: countdown begin dup . 1- dup 0= until drop ;
 ok
5 countdown
5 4 3 2 1  ok
```

**Selection**: `CASE ... OF ... ENDOF ... ENDCASE` compares the selector with each `OF` value:

```text
: weekday case 1 of ." Mon" endof 2 of ." Tue" endof ." other" endcase ;
 ok
2 weekday
Tue ok
9 weekday
other ok
```

Putting these together gives the first programs in `examples/forth/hello.fth`. Here is FizzBuzz, using `EXIT` for early return, and Euclid's algorithm in an iterative and a recursive form:

```forth
: FIZZBUZZ ( n -- )
   DUP 15 MOD 0= IF DROP ." FizzBuzz" EXIT THEN
   DUP  3 MOD 0= IF DROP ." Fizz" EXIT THEN
   DUP  5 MOD 0= IF DROP ." Buzz" EXIT THEN
   . ;
: FIZZBUZZES ( n -- ) 1+ 1 DO I FIZZBUZZ SPACE LOOP CR ;
15 FIZZBUZZES

: GCD ( a b -- gcd ) BEGIN DUP WHILE TUCK MOD REPEAT DROP ;
: RGCD ( a b -- gcd ) ?DUP IF TUCK MOD RECURSE THEN ;
." gcd(1071,462) = " 1071 462 GCD . ." / " 1071 462 RGCD . CR
```

```text
1  2  Fizz 4  Buzz Fizz 7  8  Fizz Buzz 11  Fizz 13  14  FizzBuzz
gcd(1071,462) = 21 / 21
```

Study `GCD`: `BEGIN DUP WHILE TUCK MOD REPEAT DROP` leaves the stack as `( a b )`, tests `b` (the `DUP` makes a copy for `WHILE` to consume), and on each pass replaces `( a b )` by `( b  a mod b )`; `TUCK` copies `b` under `a` to prepare for `MOD`. When `b` reaches zero, the loop ends and the leftover zero is dropped, leaving the answer. Working a word through by hand on the stack, with `.S` at each step, is the way to learn to read Forth.

## Memory, variables and constants

Forth gives you raw memory: a byte-addressed *data space*. `HERE` is the address of the next free byte, `ALLOT` reserves bytes, `,` stores a cell at `HERE`, and `@` and `!` fetch and store a cell at an address.

```text
variable x
 ok
5 x !
 ok
x @ .
5  ok
3 x +!
 ok
x ?
8  ok
```

`VARIABLE x` creates a word `x` that pushes the *address* of one cell. `@` reads it, `!` writes it, `+!` adds to it, `?` prints it. A `CONSTANT` pushes its value, and a `VALUE` is a constant you can change with `TO`:

```text
10 constant ten
 ok
ten ten + .
20  ok
20 value v
 ok
30 to v
 ok
v .
30  ok
```

`CREATE name` makes a word that pushes the address of the next free byte, so it names a block of memory that you fill in with `,` or reserve with `ALLOT`. That is how arrays and tables are built:

```text
create primes 2 , 3 , 5 , 7 ,
 ok
primes 2 cells + @ .
5  ok
```

`CELLS` converts a count of cells to bytes (cells are 4 bytes here), `CHARS` does the same for characters (1 byte), and `CELL+` adds one cell to an address. Characters are bytes. All memory is little-endian, one megabyte in all; addresses outside it throw -9.

> **Tip** Forth does not stop you from writing to the wrong address. An off-by-one in a loop that fills an array can overwrite a neighbouring word's data. When you suspect that, `DUMP ( addr u -- )` shows memory as hexadecimal and characters, and `HERE .` and `UNUSED .` tell you how much room is left:
>
> ```text
> create d 4 allot 1 d c! 2 d 1+ c! d 4 dump
> 00016000 01 02 00 00                                      ....
> ```

### The sieve of Eratosthenes

All of that together is enough for the classic benchmark, from `examples/forth/hello.fth`:

```forth
100 CONSTANT LIMIT
CREATE FLAGS LIMIT 1+ ALLOT
: SIEVE ( -- count )
   FLAGS LIMIT 1+ 1 FILL  0 FLAGS C!  0 FLAGS 1+ C!
   0
   LIMIT 1+ 2 DO
      FLAGS I + C@ IF
         1+  I DUP .
         DUP DUP * LIMIT 1+ < IF
            LIMIT 1+ OVER DUP * ?DO 0 FLAGS I + C! DUP +LOOP
         THEN DROP
      THEN
   LOOP ;
." primes up to " LIMIT . ." : " SIEVE CR ." there are " . ." of them" CR
```

```text
primes up to 100 : 2 3 5 7 11 13 17 19 23 29 31 37 41 43 47 53 59 61 67 71 73 79 83 89 97
there are 25 of them
```

A byte array `FLAGS` marks every number prime; `FILL` sets all the bytes to 1; for each prime `I` the inner `?DO ... +LOOP` clears the multiples starting at `I*I`, stepping by `I` (the step is on the stack, kept there by `DUP`). The word leaves the count of primes on the stack and prints each one as it goes.

## Text

A string in Forth is two stack items: an address and a length, written `( c-addr u )`. `S" text"` produces such a pair; `TYPE` prints one; `COUNT` converts a counted string (length byte first) into the pair form. In the interpreter, `S"` returns the string in one of two internal buffers used in turn (1023 characters), so use it in the same line it is created; in a definition the text is stored in data space and is permanent.

```text
s" hello" type
hello ok
s" hello world" 6 /string type
world ok
s" hello world" s" wor" search . type
-1 world ok
s" hello" s" help" compare .
-1  ok
s" abc" s" abc" compare .
0  ok
```

`/STRING` drops characters from the front of a string (adjusting both address and length), `SEARCH` finds one string in another (leaving the remainder and a flag), and `COMPARE` returns -1, 0 or 1 for less than, equal and greater than. Also in the String word set: `-TRAILING`, `CMOVE`, `CMOVE>`, `BLANK`, `SLITERAL`. For escapes in a literal, `S\"` accepts `\n`, `\t`, `\"`, `\\`, `\xHH` and the others (`\a \b \e \f \l \m \q \r \v \z`):

```text
s\" tab\there" type
tab	here ok
```

Since a string is just memory, you can process it byte by byte with `C@`. Here is a palindrome test and ROT13, from a file `strings.fth`. They use *locals* `{: ... :}` (we describe them properly below) so the address and length are available by name:

```forth
\ Is the string a palindrome?
: PALINDROME? ( addr u -- flag )
   {: addr u :}
   -1
   u 2 / 0 ?DO
      addr I + C@  addr u 1- I - + C@  <> IF DROP 0 LEAVE THEN
   LOOP ;

: .PAL ( addr u -- ) 2DUP TYPE PALINDROME? IF ."  is a palindrome" ELSE ."  is not" THEN CR ;
S" racecar" .PAL
S" forth" .PAL

\ ROT13 in place on a copy
: ROT13-CHAR ( c -- c' )
   DUP [CHAR] a [CHAR] z 1+ WITHIN IF [CHAR] a - 13 + 26 MOD [CHAR] a + EXIT THEN
   DUP [CHAR] A [CHAR] Z 1+ WITHIN IF [CHAR] A - 13 + 26 MOD [CHAR] A + THEN ;
: ROT13 ( addr u -- ) 0 ?DO DUP I + DUP C@ ROT13-CHAR SWAP C! LOOP DROP ;

CREATE MSG 40 ALLOT
S" Hello, World!" MSG SWAP MOVE
MSG 13 ROT13  MSG 13 TYPE CR
MSG 13 ROT13  MSG 13 TYPE CR
```

```text
racecar is a palindrome
forth is not
Uryyb, Jbeyq!
Hello, World!
```

The palindrome test starts with a true flag, compares the character at position `I` with the one at the mirror position, and on the first mismatch replaces the flag with false (`DROP 0`) and leaves the loop. `WITHIN ( n lo hi -- flag )` tests `lo <= n < hi`; `[CHAR] a` compiles the character code as a literal. `S"` copies into a buffer that is overwritten by the next `S"`, which is why `MSG` is a `CREATE`d area: the program copies the text there with `MOVE` before modifying it.

A word-counting program shows the string-scanning idiom, a pair of loops that skip blanks then skip a word, with `/STRING` advancing the pair:

```forth
: -ROT ( a b c -- c a b ) ROT ROT ;
: SKIP-BLANKS ( a u -- a' u' )  BEGIN DUP IF OVER C@ BL = ELSE 0 THEN WHILE 1 /STRING REPEAT ;
: SKIP-WORD   ( a u -- a' u' )  BEGIN DUP IF OVER C@ BL <> ELSE 0 THEN WHILE 1 /STRING REPEAT ;
: COUNT-WORDS ( a u -- n )
   0 -ROT
   BEGIN SKIP-BLANKS DUP WHILE  ROT 1+ -ROT  SKIP-WORD REPEAT
   2DROP ;
S" the quick  brown fox" COUNT-WORDS .
S"    " COUNT-WORDS .
S" one" COUNT-WORDS . CR
```

```text
4 0 1
```

The counter lives on the stack under the string: `0 -ROT` puts it below the address and length. Each time `SKIP-BLANKS` leaves a non-empty string, we have found a word: `ROT 1+ -ROT` brings the counter to the top, increments it and puts it back. The `IF ... ELSE 0 THEN` inside the `WHILE` condition guards against reading past the end when the length reaches zero.

## Numbers in and out

Output formatting is done by **pictured numeric output**: you build the digits from the least significant end, in a scratch buffer, between `<#` and `#>`. `#` produces one digit, `#S` all remaining digits, `HOLD` inserts a character, `SIGN` the minus sign if needed. The number being formatted is a *double* (hence `S>D` to widen an ordinary number). Here are two programs from `examples/forth/numbers.fth`: money as dollars and cents, and a time of day from seconds.

```forth
: .CENTS ( n -- ) DUP ABS S>D <# # # [CHAR] . HOLD #S ROT SIGN [CHAR] $ HOLD #> TYPE SPACE ;
12345 .CENTS -250 .CENTS 7 .CENTS CR
: :## ( n -- ) 0 <# # # #> TYPE ;
: .HMS ( seconds -- ) 60 /MOD 60 /MOD :## [CHAR] : EMIT :## [CHAR] : EMIT :## ;
3725 .HMS CR
```

```text
$123.45 $-2.50 $0.07
01:02:05
```

Read `.CENTS` from right to left, since the digits are produced in reverse: two digits (the cents), a point, the remaining digits, then the sign, then the dollar sign. The sign comes from `ROT SIGN`: the original number (before `ABS`) is rotated up so `SIGN` can see it. `.HMS` splits seconds with two `/MOD` steps, and `:##` prints exactly two digits with a leading zero.

(The result `$-2.50` shows that this layout puts the minus sign after the dollar sign. Changing the order of `SIGN` and `[CHAR] $ HOLD` would put it before; this is one of the exercises.)

The same file has the factorial table using double-cell arithmetic (`UM*`, `UD.`) up to `12!` and base conversion words (`.BIN` and `.HEX` that save and restore `BASE`):

```text
 1! = 1
 2! = 2
 ...
11! = 39916800
12! = 479001600
11111111 FF
```

(I have shortened the table; the program prints twelve lines.)

## Defining words: CREATE and DOES>

Here is where Forth stops being a small language and becomes a language-building toolkit. `CREATE` makes a new word, at run time, whose action is to push the address of its data. `DOES>` then lets you attach *behaviour* to the word being created. A word that uses `CREATE ... DOES>` is a **defining word**: it defines other words, each carrying its own data and sharing common behaviour. This is Forth's version of a class, a closure and a macro, all at once.

Start with the simplest example, a constant:

```text
: const-w create , does> @ ;
 ok
42 const-w answer
 ok
answer .
42  ok
```

Take it apart. `const-w` is a defining word. When you run `42 const-w answer`, the part *before* `DOES>` executes: `CREATE` reads the next word from the input (`answer`) and makes a word of that name, and `,` stores the 42 from the stack in the new word's data area. The part *after* `DOES>` is the behaviour of `answer`: when you run `answer`, the system pushes the address of its data and then executes `@`, which fetches the 42.

So the code before `DOES>` runs **when you define** an `answer`, and the code after runs **when you use** it. Keeping that straight is 80 per cent of understanding defining words.

### An array defining word

```text
: array create cells allot does> swap cells + ;
 ok
5 array a5
 ok
7 2 a5 !
 ok
2 a5 @ .
7  ok
```

`5 array a5` allots five cells. Using `a5` pushes the data address, and the `DOES>` part then does `SWAP CELLS +` to turn the index (which the caller pushed first) into the address of that element. So `2 a5` is the address of element 2, and you use the ordinary `!` and `@` on it. That is the same array word as in `examples/forth/defining.fth`:

```forth
: ARRAY ( n "name" -- ) CREATE CELLS ALLOT DOES> ( i -- addr ) SWAP CELLS + ;
10 ARRAY SQUARES
: FILL-SQUARES 10 0 DO I I * I SQUARES ! LOOP ;
: .SQUARES 10 0 DO I SQUARES @ . LOOP CR ;
FILL-SQUARES .SQUARES
```

```text
0 1 4 9 16 25 36 49 64 81
```

### Records and fields

Structures follow from the same idea. A field is a word that adds its offset to an address; a defining word makes fields, keeping a running offset on the stack:

```forth
: FIELD ( offset size "name" -- offset' ) CREATE OVER , + DOES> ( addr -- addr' ) @ + ;
0  1 CELLS FIELD >X  1 CELLS FIELD >Y  1 CELLS FIELD >COLOUR  CONSTANT POINT-SIZE
: NEW-POINT ( x y colour -- addr ) ALIGN HERE POINT-SIZE ALLOT >R R@ >COLOUR ! R@ >Y ! R@ >X ! R> ;
: .POINT ( addr -- ) DUP >X @ . DUP >Y @ . >COLOUR @ . CR ;
3 4 5 NEW-POINT .POINT
```

```text
3 4 5
```

Each use of `FIELD` stores the current offset in its word (`OVER ,`) and advances the running offset by the field's size (`+`); at the end the running total, left on the stack, is the structure's size, captured with `CONSTANT POINT-SIZE`. A field's behaviour is "fetch my offset and add it to the address on the stack". Now `p >Y @` reads field `y` of the point at address `p`. Nothing in the language knows about structures: you just built them in four lines.

### Objects with state

A defining word can create words that carry state and a small protocol. An account is a named cell; the verbs take the account's address:

```forth
: ACCOUNT ( "name" -- ) CREATE 0 , DOES> ( -- addr ) ;
: DEPOSIT  ( n acct -- ) +! ;
: WITHDRAW ( n acct -- ) DUP @ 2 PICK < IF 2DROP ." insufficient funds" CR ELSE SWAP NEGATE SWAP +! THEN ;
: BALANCE  ( acct -- ) ." balance: " @ . CR ;
ACCOUNT SAVINGS
100 SAVINGS DEPOSIT   30 SAVINGS WITHDRAW   SAVINGS BALANCE
500 SAVINGS WITHDRAW  SAVINGS BALANCE
```

```text
balance: 70
insufficient funds
balance: 70
```

(Here the `DOES>` part is empty: the body address is all the new word needs to return.) The manual points out one more facility: a defining word may contain *several* `DOES>` parts, each applying when the new word is used, as in the standard's `WEIRD:` example. It is rarely needed.

### Execution tokens and jump tables

`'` (tick) takes the next word from the input and leaves its **execution token** (xt) on the stack. `EXECUTE` runs an xt. In a definition, `[']` does the same at compile time. An xt is just a number; it can be stored in memory, passed as an argument and looked up in a table. That makes Forth's higher-order functions trivial:

```text
: twice ( xt -- ) dup >r execute r> execute ;
 ok
5 ' 1+ twice .
7  ok
```

A table of xts is a **jump table**. Here is a traffic light whose state indexes an array of words:

```forth
VARIABLE LIGHT
: RED    ." red: stop" CR ;
: GREEN  ." green: go" CR ;
: AMBER  ." amber: slow down" CR ;
CREATE LIGHTS ' RED , ' GREEN , ' AMBER ,
: SHOW-LIGHT ( -- ) LIGHT @ CELLS LIGHTS + @ EXECUTE ;
: NEXT-LIGHT ( -- ) LIGHT @ 1+ 3 MOD LIGHT ! ;
: CYCLE ( n -- ) 0 ?DO SHOW-LIGHT NEXT-LIGHT LOOP ;
0 LIGHT !  4 CYCLE
```

```text
red: stop
green: go
amber: slow down
red: stop
```

Words without names are made with `:NONAME`, which leaves the xt on the stack. Combined with `CONSTANT` or a table, that gives anonymous functions:

```text
:noname dup * ; constant sq-xt
 ok
6 sq-xt execute .
36  ok
create ops ' + , ' - , ' * ,
 ok
: op ( n -- ) cells ops + @ execute ;
 ok
10 3 0 op .
13  ok
10 3 2 op .
30  ok
```

`10 3 2 op` selected the third word of the table (`*`) and applied it to 10 and 3. A state machine can be written in the same style, in `defining.fth`: the program below recognises a string that contains `ab`, with a `CASE` on the current state in a `VALUE`:

```forth
0 VALUE STATE#
: STEP ( char -- )
   STATE# CASE
      0 OF [CHAR] a = IF 1 TO STATE# THEN ENDOF
      1 OF [CHAR] b = IF 2 TO STATE# ELSE 0 TO STATE# THEN ENDOF
      2 OF DROP ENDOF
   ENDCASE ;
: ACCEPTS? ( addr u -- flag ) 0 TO STATE# 0 ?DO DUP I + C@ STEP LOOP DROP STATE# 2 = ;
S" xxabyy" ACCEPTS? . S" xxaayy" ACCEPTS? . CR
```

```text
-1 0
```

## Compile-time computation

A definition is compiled by the text interpreter in *compile state*. Between `[` and `]` you drop back into interpretation in the middle of a definition, and `LITERAL` compiles the number that this left on the stack. That is compile-time arithmetic:

```forth
: SECONDS-PER-DAY [ 24 60 * 60 * ] LITERAL ;
: TWELVE-SQUARED [ 12 DUP * ] LITERAL ;
SECONDS-PER-DAY . TWELVE-SQUARED . CR
```

```text
86400 144
```

A word marked `IMMEDIATE` runs at compile time even in compile state. That is how the control structures themselves are built: `IF` is an immediate word that compiles a branch. `POSTPONE` compiles the *compilation behaviour* of the next word, which lets you write new control structures:

```forth
: UNLESS POSTPONE 0= POSTPONE IF ; IMMEDIATE
: TEST-UNLESS ( flag -- ) UNLESS ." false" ELSE ." true" THEN CR ;
0 TEST-UNLESS 5 TEST-UNLESS
```

```text
false
true
```

`UNLESS` compiles `0=` and then an `IF`, and because it is immediate it does so at the moment `TEST-UNLESS` is being compiled. You have added a structure to the language in one line. Forth is written in Forth to that extent; the standard system's `IF`, `DO`, `CASE` and the rest are the same kind of thing.

Conditional compilation uses `[IF]`, `[ELSE]` and `[THEN]` with `[DEFINED]` and `[UNDEFINED]`:

```text
: plat [defined] linux [if] ." linux" [else] ." other" [then] ;
 ok
plat
other ok
```

## Locals

Long stack manipulations are hard to write and harder to read. The Locals word set gives names to stack items. The `{: ... :}` form (also spelled `{ ... }`) takes its arguments from the stack, *the first name deepest*; names after a `|` are extra locals initialised to zero; text after `--` is a comment. `TO name` stores into a local, as it does into a `VALUE`:

```text
: sumsq {: a b :} a a * b b * + ;
 ok
3 4 sumsq .
25  ok
: avg {: a b | t :} a b + 2 / to t t ;
 ok
10 20 avg .
15  ok
```

The older standard form `LOCALS| a b |` takes the first name from the *top* of the stack, which is the reverse. Watch the order:

```text
: lfoo locals| a b | a b - ;
 ok
10 3 lfoo .
-7  ok
```

Here `a` is 3 and `b` is 10. Up to 16 locals are allowed and a definition can have one declaration. A local is a copy: modifying it does not change the caller's variable. The Towers of Hanoi from `hello.fth` is much more readable with them, since four numbers have to travel through the recursion:

```forth
VARIABLE MOVES
: HANOI ( n from to via -- )
   {: n from to via :}
   n 0= IF EXIT THEN
   n 1- from via to RECURSE
   1 MOVES +!
   n 1- via to from RECURSE ;
: HANOI-MOVES ( n -- moves ) 0 MOVES !  1 2 3 HANOI  MOVES @ ;
." hanoi with 10 disks needs " 10 HANOI-MOVES . ." moves" CR
```

```text
hanoi with 10 disks needs 1023 moves
```

## Exceptions

`CATCH ( xt -- code )` executes the xt and returns 0 if it finished normally, or the code that was passed to `THROW`. When a throw is caught, the data stack is restored to the depth it had at the `CATCH` (the *contents* of the words that were consumed remain, a standard-specified detail you can see below), the return stack is unwound and the input source is restored.

```text
: safe-div ['] / catch ;
 ok
10 2 safe-div . .
0 5  ok
10 0 safe-div . . .
-10 0 10  ok
```

With `10 2` the division runs: the result 5 is on the stack, under the 0 that says "no error". With `10 0`, `/` fails with the standard code -10 (division by zero); the two arguments are still there and the code is on top. Throw your own codes with `THROW`. Codes -1 to -255 are reserved for the system, so use positive numbers or numbers below -255:

```text
: risky 99 throw ;
 ok
' risky catch .
99  ok
: nest ['] risky catch ?dup if ." inner caught " . 7 throw then ;
 ok
' nest catch .
inner caught 99 7  ok
```

The inner `CATCH` caught 99, printed it, and then threw a new code, 7, which the outer `CATCH` caught. `ABORT"` is a conditional throw with a message: it takes a flag, and if it is true it prints the text and throws -2:

```text
: abort-test 1 abort" bad thing" ." not reached" ;
 ok
abort-test
Error: bad thing
' abort-test catch .
-2  ok
```

The system uses the standard codes (table 9.2 of the standard): -3 and -4 are stack overflow and underflow, -9 is an invalid address, -10 division by zero, -13 an undefined word, -14 interpreting a compile-only word, -22 a control structure mismatch, -38 a file that does not exist. A top-level throw prints the code's meaning; an unknown one is `THROW code 5`:

```text
-13 throw
Error: undefined word
5 throw
Error: THROW code 5
```

`CATCH` also traps errors *inside* `EVALUATE`, which makes a safe interpreter for text you do not trust:

```text
: run-text ( addr u -- ) ['] evaluate catch dup if ." failed: " . 2drop else drop then ;
 ok
s" 2 3 * ." run-text
6  ok
s" 1 0 /" run-text
failed: -10  ok
s" nonsense" run-text
failed: -13  ok
```

Even a Lisp error inside a word, such as exhausting Lisp's stack in a runaway recursion or an error in a word you defined with `FORTH:DEFINE` (next section), is caught: as -5 for stack exhaustion, -10 for division by zero and -9 otherwise.

Here is the exception example from `defining.fth`, which also shows floating point and throws from inside a word that has a float argument:

```forth
: SAFE-DIV ( a b -- q|code ) ['] / CATCH ?DUP IF NIP NIP NEGATE ELSE THEN ;
." 10/3 = " 10 3 SAFE-DIV . ." 10/0 -> error code " 10 0 SAFE-DIV . CR
: CHECKED-SQRT ( F: x -- root ) FDUP F0< IF 99 THROW THEN FSQRT ;
: TRY-SQRT ( F: x -- ) ['] CHECKED-SQRT CATCH IF FDROP ." negative!" ELSE F. THEN CR ;
16E TRY-SQRT -1E TRY-SQRT
```

```text
10/3 = 3 10/0 -> error code 10
4.
negative!
```

## Floating point and doubles

Floating-point numbers live on a separate **floating-point stack** and use IEEE doubles. A number with an `E` in it (when `BASE` is 10) is a floating-point literal: `1.5E3`, `-2E-3`, or just `1E` for 1.0. Floating-point words are prefixed with `F`, and their stack comments use `F:` for the floating stack.

```text
2e 3e f+ f.
5.  ok
2e fsqrt f.
1.4142135623731  ok
1e 3e f/ f.
0.333333333333333  ok
1e fexp f.
2.71828182845905  ok
1.5e f>s .
1  ok
7 s>f f.
7.  ok
```

`F.` prints up to 15 significant digits (change with `SET-PRECISION`), `FS.` uses scientific notation and `FE.` engineering notation:

```text
5 set-precision 1e 3e f/ f. 15 set-precision
0.33333  ok
12345.678e fe. 100e fs.
12.345678E3 1.E2  ok
```

Errors are exceptions, as you would expect: `-1E FSQRT` or `0E FLN` throws -46, and `1E 0E F/` throws -42. There are no infinities or NaNs.

```text
-1e fsqrt f.
Error: floating-point invalid argument
1e 0e f/ f.
Error: floating-point divide by zero
```

`FVARIABLE` creates a float variable (`F@` and `F!`) and `FCONSTANT` a float constant. Temperature conversion is a one-liner: `: celsius>f 9e f* 5e f/ 32e f+ ;` gives `100e celsius>f f.` = `212.`. A few of the programs in `numbers.fth` show the more serious uses, including Newton's square root iteration, the midpoint rule for an integral, and compound interest:

```forth
: NEWTON-SQRT ( F: x -- root ) FDUP 2E F/ 20 0 DO FOVER FOVER F/ F+ 2E F/ LOOP FSWAP FDROP ;
." sqrt 2 by Newton: " 2E NEWTON-SQRT F.  ." built in: " 2E FSQRT F. CR

: COMPOUND ( F: principal rate -- balance ) 1E F+ 10E F** F* ;
." 1000 at 5% for 10 years: " 6 SET-PRECISION 1000E 0.05E COMPOUND F. 15 SET-PRECISION CR
```

```text
sqrt 2 by Newton: 1.41421356237309 built in: 1.4142135623731
1000 at 5% for 10 years: 1628.89
```

(The two square roots differ in the last printed digit: after twenty Newton steps the iterate is within one unit in the last place of the correctly rounded double that `FSQRT` returns, and `F.` prints fifteen significant digits and trims trailing zeros.) Doubles, meanwhile, are **double-cell integers** on the *data* stack: a trailing point makes one, so `12.` pushes the pair `12 0`. `D+`, `D-`, `D.`, `M*`, `UM*`, `UD.` and the rest work on these, and the factorial table from `numbers.fth` uses them to go as far as 12! without overflow (12! is 479001600). If you need big integers, the sensible thing is to ask Lisp, as shown below.

## Vocabularies and the search order

The dictionary is organised into **wordlists**, and the **search order** is the list of wordlists consulted, in order, when a name is looked up. `VOCABULARY name` creates a named wordlist; naming it replaces the first wordlist in the search order, so use `ALSO name` to add it instead of replacing. `DEFINITIONS` makes the first wordlist of the order the one that receives new definitions. `PREVIOUS` drops the first wordlist from the order. A small unit-conversion vocabulary keeps its words out of the main dictionary:

```forth
VOCABULARY UNITS
ALSO UNITS DEFINITIONS
: KM>MILES ( n -- n' ) 621 * 1000 / ;
: MILES>KM ( n -- n' ) 1609 * 1000 / ;
: C>F      ( n -- n' ) 9 * 5 / 32 + ;
PREVIOUS DEFINITIONS

ALSO UNITS
100 KM>MILES . 26 MILES>KM . 100 C>F . CR
PREVIOUS
```

```text
62 41 212
```

Run interactively, the search order can be shown with `ORDER`:

```text
vocabulary geometry
 ok
also geometry definitions
 ok
: area * ;
 ok
previous definitions
 ok
4 5 area .
Error: undefined word: area
also geometry
 ok
4 5 area .
20  ok
order
Search order: geometry FORTH
Definitions: FORTH
 ok
```

The error in the middle of that session is exactly the point: `area` was defined in `geometry`, which is no longer in the search order after `PREVIOUS`. Vocabularies are how you build libraries whose names do not clash with anything else. The standard words `GET-ORDER`, `SET-ORDER`, `WORDLIST`, `SEARCH-WORDLIST`, `SET-CURRENT` and `GET-CURRENT` give you the same facilities for programs that manipulate the order. `ONLY` sets the minimal order (just the words you need to get back).

`MARKER name` is the tool for undoing: it defines `name`, which when executed removes everything defined after it, including itself and any wordlists made since. It is the standard way to reload a file during development.

```text
marker forget-me
 ok
: temp 1 ;
 ok
temp .
1  ok
forget-me
 ok
temp
Error: undefined word: temp
```

## Source files, blocks and files

`INCLUDE name` (or `S" name" INCLUDED`) interprets a source file line by line; `REQUIRE name` does the same but only once. A relative name is looked for in the current directory, then the directory of the file being loaded, then in `*forth-include-path*`. An error names the file and line:

```text
s" /tmp/ngwork/ch16/nonexistent.fth" included
Error: non-existent file: /tmp/ngwork/ch16/nonexistent.fth
```

Source is read a line at a time, so a `( ... )` comment may span lines in a file, and `\` comments the rest of the line. From the Listener, `:Load Forth File name` loads a file, and a Forth file can be part of a system (`:Load System`).

The **File-Access** words work on whole files held in memory: `OPEN-FILE`, `CREATE-FILE`, `READ-LINE`, `WRITE-LINE`, `READ-FILE`, `WRITE-FILE`, `CLOSE-FILE` and the others. A write changes the memory copy; `FLUSH-FILE` or `CLOSE-FILE` writes it back. Every word returns an I/O result: 0 for success, -38 for a file that does not exist, -37 for other errors:

```text
s" /tmp/ngwork/ch16/out.txt" w/o create-file . constant fid
0  ok
s" hello file" fid write-line .
0  ok
fid close-file .
0  ok
s" /tmp/ngwork/ch16/out.txt" r/o open-file . constant fid2
0  ok
create lb 80 allot
 ok
lb 80 fid2 read-line . . .
0 -1 10  ok
lb 10 type
hello file ok
fid2 close-file .
0  ok
s" /tmp/ngwork/ch16/nonexist.txt" r/o open-file . .
-38 0  ok
```

(`READ-LINE` leaves the count of characters read, a flag that is true if a line was read, and the I/O result.) After this, `out.txt` contains the line `hello file`.

**Blocks** are the traditional Forth mass storage: 1024-byte buffers, four of them. They begin life in memory, blank. `USE filename` makes a file the block store (reading it, and writing it on `SAVE-BUFFERS`). `BLOCK`, `BUFFER`, `UPDATE`, `FLUSH`, `LOAD`, `THRU`, `LIST` and `SCR` behave as the standard says, and a `\` in a block skips to the end of its 64-column line. If you have old Forth source in screens, this is how you load it.

## Forth mode in the editor

Files ending in `.fs`, `.fth`, `.4th`, `.forth` or `.fb` are edited in **Forth mode**. The editor colours comments (both `\` and `( ... )`, which may span lines), strings, control words, standard words, the names being defined and numbers, and it indents by the nesting of definitions and control structures.

| Keys | Command |
|---|---|
| `TAB`, `C-j` | indent the line or region; end the line and indent the next |
| `C-c C-c` | interpret the definition at the cursor (or the line) in the Forth system |
| `C-c C-r`, `C-c C-l`, `C-c C-b` | interpret the region, the line, the buffer |
| `C-c C-s` | show the stack in the echo area |
| `C-c C-d` | show the decompilation (`SEE`) of the word at the cursor |
| `M-<tab>` | complete the word before the cursor from the dictionary |
| `C-M-a`, `C-M-e` | start and end of the definition |

Output appears in the Listener when one is open; otherwise in a buffer called `*Forth Output*`.

The editing loop is the one Forth was designed for. Write a definition; press `C-c C-c` inside it to send just that definition to the running Forth system; press `C-c C-s` to see the stack; and type the test line below the definition and press `C-c C-l` to interpret that line. The dictionary you build lives in the same Forth system as the Listener's `:Forth` loop, so you can mix the two: define words in the editor and try them at the `Forth>` prompt. Because redefining a word hides the old definition only for later definitions, remember to send *callers* again (or the whole buffer, `C-c C-b`) after you change a word that other words use.

> **Tip** At the end of a file you are developing, add a few test lines using the small harness below, so that `C-c C-b` both loads the program and re-runs its tests.

## A tiny test harness

Standard Forth test suites, including the one that comes with this system (`tests/forth/core-tests.fth`, about 530 checks), are written in a style where a test is `T{ inputs -> expected results }T`. The whole harness takes a dozen lines of Forth, which is a good demonstration of how little the language needs in order to grow a testing facility:

```forth
VARIABLE BASE-DEPTH   VARIABLE #RESULTS   VARIABLE #FAILS
CREATE RESULTS 16 CELLS ALLOT

: T{ ( -- ) DEPTH BASE-DEPTH ! ;
: -> ( ... -- ) DEPTH BASE-DEPTH @ - DUP #RESULTS !
   0 ?DO RESULTS I CELLS + ! LOOP ;
: FAIL ( -- ) 1 #FAILS +! ." FAILED: " SOURCE TYPE CR ;
: }T ( ... -- )
   DEPTH BASE-DEPTH @ - #RESULTS @ <> IF FAIL EXIT THEN
   #RESULTS @ 0 ?DO
      RESULTS I CELLS + @ <> IF FAIL UNLOOP EXIT THEN
   LOOP ;

T{ 1 2 + -> 3 }T
T{ 5 DUP -> 5 5 }T
T{ 3 4 SWAP -> 4 3 }T
T{ -7 2 / -> -4 }T
T{ 1 2 + -> 4 }T
T{ 10 3 /MOD -> 1 3 }T
." failures: " #FAILS @ . CR
```

```text
FAILED: T{ 1 2 + -> 4 }T
failures: 1
```

`T{` remembers the stack depth. `->` takes whatever was added to the stack since then (the actual results), and stores them in a table. `}T` compares the expected results, which are on the stack now, with the stored ones, and reports a failure when the count or any value differs. `SOURCE TYPE` prints the current input line so the failing test identifies itself. Note the `UNLOOP` before `EXIT` inside the loop. This is where the earlier rule about leaving a word from inside a loop is needed.

## Forth and Lisp together

The `FORTH` package (and a few `forth-` functions) is the programmatic interface:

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

The data stack persists between calls, as you would expect of a Forth system:

```lisp
(forth:reset)
(forth:eval "1 2 +")                 ; => (3)
(forth:eval ": sq dup * ; 5 sq 6 sq")  ; => (3 25 36)
(forth:pop)                          ; => 36
(forth:push 100)
(forth:stack)                        ; => (3 25 100)
(forth:call "SQ" 12)                 ; => (3 25 100 144)
```

Each `forth:eval` returns the *whole* stack, top last, so a clean computation starts with `(forth:clear)`. What Forth prints goes to `*standard-output*`; `forth:eval-output` captures it for you:

```lisp
(multiple-value-list (forth:eval-output ".\" hi\" cr 7 8"))
;; => ("hi
;; " (3 25 100 144 7 8))
```

Floating-point values are on a separate stack, which `forth:float-stack` reads:

```lisp
(forth:clear)
(forth:eval "1.5e 2.5e f+")
(forth:float-stack)                  ; => (4.0)
```

### Forth words written in Lisp

`forth:define` turns a Lisp function into a Forth word. You give the name, the number of cells popped, the number of results pushed, and the function; the function gets its arguments deepest first. For two or more results, it returns a *list* of the values to push, bottom first:

```lisp
(forth:define "LOG2" 1 1 (lambda (n) (1- (integer-length n))))
(forth:eval "1000000 LOG2")          ; => (19)

(forth:clear)
(forth:define "DIVMOD2" 2 2 (lambda (a b) (multiple-value-bind (q r) (floor a b) (list r q))))
(forth:eval "17 5 DIVMOD2")          ; => (2 3)
```

This is the advice the manual gives for speed: since there is no assembler, write the hot inner word in Lisp with `FORTH:DEFINE`. An integer result goes to the data stack and a float to the floating-point stack. An error signalled by the Lisp function is caught by `CATCH` (as -9 here), so a Forth program need not die if your Lisp function does:

```lisp
(forth:define "BOOM" 0 0 (lambda () (error "kaboom")))
(forth:clear)
(forth:eval ": try ['] boom catch ; try")     ; => (-9)
```

### Lisp from Forth

The other direction is the Forth word `LISP-EVAL ( c-addr u -- ... )`, which reads and evaluates a Lisp expression written in a string. An integer result goes on the data stack, a float on the floating-point stack, a string as an address and length in `PAD`, `T` and `NIL` as true (`-1`) and false (`0`), and anything else is printed:

```lisp
(forth:eval "S\" (expt 2 20)\" LISP-EVAL")             ; => (1048576)
(forth:eval "S\" (sqrt 2.0)\" LISP-EVAL f.")           ; prints 1.4142135623731
(forth:eval "S\" (> 3 2)\" LISP-EVAL")                 ; => (-1)
(forth:eval "S\" (> 2 3)\" LISP-EVAL")                 ; => (-1 0)
(forth:eval "S\" (list 1 2 3)\" LISP-EVAL")            ; prints (1 2 3), pushes nothing
```

(The third and fourth lines show the flags: the stack accumulates `-1` for true and `0` for false. A string result lands in `PAD`: `S\" (string-upcase \"abc\")\" LISP-EVAL type` prints `ABC`.) This is how a Forth program reaches the rest of the system. The only thing it cannot do is share Lisp objects, since everything crossing the boundary is a number or a string. Remember that the data stack holds 32-bit cells: an integer result too large for one wraps, silently. Evaluating `S" (expt 2 40)" LISP-EVAL .` prints `0`, because 2^40 modulo 2^32 is zero. For results that large, keep the work in Lisp and bring back only the final answer, or print it. (A ratio such as `(/ 7 2)` is not an integer or a float, so it is simply printed as `7/2` and nothing is pushed.)

### Errors across the boundary

A Forth error that nothing catches inside the Forth system becomes a Lisp condition of type `forth-error`, with the THROW code and message available through `forth-error-code`, `forth-error-message` and `forth-error-where` (the source file and line, or a string and line number). As at the interactive prompt, the stacks are cleared and a definition being compiled is abandoned, as `ABORT` does. To keep the stacks, pass `:reset-on-error nil`.

```lisp
(handler-case (forth:eval "1 0 /")
  (forth-error (e) (format t "~A / ~D / ~A~%" (forth-error-message e) (forth-error-code e) (forth-error-where e))))
```

```text
division by zero (in string line 1) / -10 / (string 1)
```

```lisp
(forth:eval "1 2 3")
(handler-case (forth:eval "foo") (forth-error (e) nil))
(forth:stack)                        ; => NIL   (the error cleared the stack)

(forth:eval "1 2 3")
(handler-case (forth:eval "foo" :reset-on-error nil) (forth-error (e) nil))
(forth:stack)                        ; => (1 2 3)
```

### Several worlds

`(forth:make-world)` makes an independent Forth system with its own dictionary and stacks, and `:forth world` selects it. Words defined in one do not exist in another:

```lisp
(let ((w1 (forth:make-world)) (w2 (forth:make-world)))
  (forth:eval ": f 1 ;" :forth w1)
  (forth:eval ": f 2 ;" :forth w2)
  (list (forth:eval "f" :forth w1) (forth:eval "f" :forth w2)))   ; => ((1) (2))
```

That is useful when a Lisp application wants Forth as an embedded, sandboxed scripting language: each user script gets its own world, and an error cannot corrupt another's dictionary.

### The bundled demo

`examples/21-forth.lisp` loads the four example programs (`hello`, `numbers`, `defining`, `dna`), then demonstrates exactly these calls, including the interactive loop driven from a string stream (`forth-repl :input (make-string-input-stream ...)`), and finally runs the Forth-level conformance suite. The `dna.fth` program is worth reading for a Forth that looks like bioinformatics. It stores a sequence in a buffer, then does GC content, reverse complement, codon splitting, overlapping motif counting with `SEARCH`, and a base-count table built from a defining word:

```text
sequence:           ATGGCGTACGTTAGCCGATAGCTAGGCTA
GC content:         15 of 29 bases are G or C = 51 %
reverse complement: TAGCCTAGCTATCGGCTAACGTACGCCAT
codons:             ATG GCG TAC GTT AGC CGA TAG CTA GGC
occurrences of TA:  5
occurrences of GC:  4
base counts:        A=7 C=6 G=9 T=7
```

The reverse complement shows locals and the `PAD` scratch area at work:

```forth
: REVCOMP ( addr u -- addr' u )
   {: addr u :}  u 0 ?DO  addr I + C@ COMPLEMENT  PAD u + I - 1- C!  LOOP  PAD u ;
```

It reads the sequence forwards, complements each base with a `CASE` (`COMPLEMENT`), and writes the result backwards into `PAD`, so the output is already reversed.

## More programs

### Pseudo-random numbers and a histogram

Forth has no standard random-number word, but 32-bit wrapping arithmetic is precisely what a linear congruential generator needs, so a generator costs two lines. Rolling a die 60 times and drawing the bars:

```forth
VARIABLE SEED   12345 SEED !
: RND ( -- u ) SEED @ 1103515245 * 12345 + DUP SEED ! ;
: DIE ( -- 1..6 ) RND 16 RSHIFT 32767 AND 6 MOD 1+ ;

CREATE TALLY 7 CELLS ALLOT
: CLEAR-TALLY TALLY 7 CELLS ERASE ;
: ROLL-DICE ( n -- ) 0 DO DIE CELLS TALLY + 1 SWAP +! LOOP ;
: BAR ( n -- ) 0 ?DO [CHAR] # EMIT LOOP ;
: HISTOGRAM
   7 1 DO
      I 2 .R ."  | " TALLY I CELLS + @ DUP BAR SPACE . CR
   LOOP ;

CLEAR-TALLY 60 ROLL-DICE HISTOGRAM
```

```text
 1 | ##### 5
 2 | ############## 14
 3 | ########## 10
 4 | ########### 11
 5 | ############## 14
 6 | ###### 6
```

The generator uses the high bits of the product (`16 RSHIFT`), since the low bits of an LCG are not very random. `TALLY` is a seven-cell array indexed by the die value; `1 SWAP +!` increments the cell whose address is on the stack. The tally sums to 60. Because the seed is fixed the output is the same every time, which is just what you want for a test.

### Number theory

Two small programs in the Collatz and factorisation vein show Forth's compactness. `COLLATZ-STEPS` counts how many steps a number takes to reach 1; `.FACTORS` prints the prime factors by trial division:

```forth
: COLLATZ-STEPS ( n -- steps )
   0 SWAP
   BEGIN DUP 1 <> WHILE
      DUP 1 AND IF 3 * 1+ ELSE 2/ THEN
      SWAP 1+ SWAP
   REPEAT DROP ;
27 COLLATZ-STEPS .  97 COLLATZ-STEPS . CR

: .FACTORS ( n -- )
   2
   BEGIN 2DUP DUP * < 0= WHILE
      2DUP MOD 0= IF DUP . TUCK / SWAP ELSE 1+ THEN
   REPEAT DROP . CR ;
360 .FACTORS  97 .FACTORS  1001 .FACTORS
```

```text
111 118
2 2 2 3 3 5
97
7 11 13
```

Neither `>=` nor `<=` is a standard Forth word (use `<` and `0=`, as `.FACTORS` does for "while the square of the divisor does not exceed n"). `DUP 1 AND` tests oddness by looking at the low bit, and `2/` is an arithmetic shift right. In `.FACTORS` the stack holds `( n divisor )`: when the divisor divides `n` it is printed, `n` is divided by it, and the divisor stays the same; otherwise the divisor increases. What is left at the end, greater than 1, is the last prime factor.

### Forth that tells you about itself

Because the dictionary and the compiled code are accessible, Forth is good at introspection. `WORDS` lists every word, `SEE` decompiles, `.S` shows the stack, `DUMP` shows memory, and `ENVIRONMENT?` answers questions about the system:

```text
s" MAX-N" environment? . .
-1 2147483647  ok
s" FLOORED" environment? . .
-1 -1  ok
s" /PAD" environment? . .
-1 256  ok
```

(In each answer the top is the flag, `-1`, and below it the value.)

## Differences from the standard, and limits

Know the boundaries of the system:

* The assembler words `CODE`, `;CODE`, `ASSEMBLER` and `EDITOR` are present but throw -21: there is no machine code to assemble. For speed in Lisp, define the word with `FORTH:DEFINE`.
* `SAVE-INPUT` and `RESTORE-INPUT` save only the `>IN` position of the current line.
* `EXECUTE` of `EXIT` is not supported; compile `EXIT` in a definition.
* Control-flow stack items are plain numbers on the data stack, so `CS-PICK` and `CS-ROLL` are `PICK` and `ROLL`, and some mismatched structures are not detected (`IF ... UNTIL` compiles).
* Compiled code is not in data space: `HERE` is not where a definition's code is, and `,` inside a definition being compiled puts data in data space, not code in the definition.
* Interpreting `."` prints at once (a common extension); `C"` and `[CHAR]` and other compile-only words throw -14 if interpreted.
* Characters above 127 pass through as bytes; the Listener may show them as UTF-8.
* The data stack is 16384 cells, the return stack 8192 and the floating-point stack 256. Overflow throws -3, underflow -4.
* `AT-XY` has no effect and `PAGE` just ends a line: the Listener is not a cursor-addressable terminal.

Nonstandard but familiar words are absent unless the standard has them. In this system that means no `-ROT`, no `>=`, no `PLACE`, no `DEFER`, no `PI`, no `F.S`, no `UPPER`, and no `CLEAR`. They are one-liners to add, and then they are yours.

## Exercises

1. **Stack drills.** Without running them first, predict the stack after each of `1 2 3 ROT`, `1 2 3 4 2SWAP`, `1 2 3 4 5 3 PICK`, and `1 2 3 4 5 2 ROLL`, then check with `.S`. Define `-ROT`, `3DUP` and `2NIP` (drop the second pair) using only the words in the stack table.

2. **Numbers.** Write `.BIN8 ( n -- )`, which prints the low 8 bits of a number in binary with leading zeros (hint: save `BASE`, set it to 2, use pictured output with `#` repeated eight times). Then change `.CENTS` from this chapter so that negative amounts print as `-$2.50` instead of `$-2.50`.

3. **A defining word.** Write `: TABLE ( n "name" -- )` such that `5 TABLE T5` makes a 5-cell array like `ARRAY`, but *checks the index*: using `7 T5` throws a code of your choice (try -9 or a positive number) and `' ... CATCH` can trap it. Hint: store the size in the first cell with `CREATE DUP , ALLOT` and compare in the `DOES>` part.

4. **A table-driven word.** Write `.ROMAN ( n -- )` for numbers 1 to 3999, printing the Roman numeral. Keep the values (`1000 900 500 400 100 90 50 40 10 9 5 4 1`) in a `CREATE`d table of cells and the matching pieces (`M CM D CD ...`) as a second table of address-and-length pairs, built with `S"` inside a definition or as counted strings. Loop over the table, printing a piece and subtracting its value for as long as it fits.

5. **Bridging.** From Lisp, define a Forth word `FACT-BIG ( n -- )` with `forth:define` (one input, no outputs) whose Lisp function computes the factorial and *prints* it, so that the 32-bit limit does not matter. Call `20 FACT-BIG` and `30 FACT-BIG` through `forth:eval`. Then try `S" (expt 2 40)" LISP-EVAL .` in Forth and explain the result you get.

## Where next

The reference for everything in this chapter is built into the system as `:doc forth-manual`, and the design of the machine (how the dictionary, the inner interpreter and `CATCH` work) is in `docs/design/forth.md` in the source tree. The Forth-level conformance suite in `tests/forth/core-tests.fth` is a good source of idiomatic usage; every standard word is tested there. The next chapter turns to ZIL, the language of the Infocom text adventures, which has an evaluator of its own in NeoGenera, and with which you will write and play an interactive-fiction game from scratch.
