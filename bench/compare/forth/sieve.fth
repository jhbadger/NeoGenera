\ sieve: Sieve of Eratosthenes over a byte array, repeated.  1000000 20 RUN   ( limit reps -- ; limit <= 1000000 )
CREATE FLAGS 1000002 ALLOT
: PASS ( n -- count )
   {: n :}
   FLAGS n 1+ 1 FILL  0 FLAGS C!  0 FLAGS 1+ C!
   n 1+ 2 DO
      I DUP * n > IF LEAVE THEN
      FLAGS I + C@ IF  n 1+ I DUP * ?DO 0 FLAGS I + C! J +LOOP  THEN
   LOOP
   0  n 1+ 0 DO FLAGS I + C@ + LOOP ;
: RUN ( n reps -- )
   {: n reps | count :}
   reps 0 ?DO n PASS TO count LOOP
   count . ." primes up to " n . ." (" reps . ." passes)" CR ;
