\ hello.fth -- the first things to try: output, loops, conditionals, recursion.

: HELLO ( -- ) ." Hello from Forth!" CR ;
HELLO

\ FizzBuzz: IF ... ELSE ... THEN and MOD
: FIZZBUZZ ( n -- )
   DUP 15 MOD 0= IF DROP ." FizzBuzz" EXIT THEN
   DUP  3 MOD 0= IF DROP ." Fizz" EXIT THEN
   DUP  5 MOD 0= IF DROP ." Buzz" EXIT THEN
   . ;
: FIZZBUZZES ( n -- ) 1+ 1 DO I FIZZBUZZ SPACE LOOP CR ;
15 FIZZBUZZES

\ Euclid's algorithm, iteratively and recursively
: GCD ( a b -- gcd ) BEGIN DUP WHILE TUCK MOD REPEAT DROP ;
: RGCD ( a b -- gcd ) ?DUP IF TUCK MOD RECURSE THEN ;
." gcd(1071,462) = " 1071 462 GCD . ." / " 1071 462 RGCD . CR

\ The sieve of Eratosthenes with a byte array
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

\ The Towers of Hanoi, with locals ({: ... :}); it only counts the moves
VARIABLE MOVES
: HANOI ( n from to via -- )
   {: n from to via :}
   n 0= IF EXIT THEN
   n 1- from via to RECURSE
   1 MOVES +!
   n 1- via to from RECURSE ;
: HANOI-MOVES ( n -- moves ) 0 MOVES !  1 2 3 HANOI  MOVES @ ;
." hanoi with 10 disks needs " 10 HANOI-MOVES . ." moves" CR
