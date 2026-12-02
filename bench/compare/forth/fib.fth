\ fib: naive recursive Fibonacci -- colon-definition call speed and integer adds.  42 RUN   (the argument is on the stack)
: FIB ( n -- fib ) DUP 2 < IF EXIT THEN DUP 1- RECURSE SWAP 2 - RECURSE + ;
: RUN ( n -- ) DUP ." fib(" . ." ) = " FIB . CR ;
