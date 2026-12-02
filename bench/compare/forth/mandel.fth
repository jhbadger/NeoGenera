\ mandel: Mandelbrot set membership on an N x N grid, 100 iterations max -- double-float loops.  400 RUN
FVARIABLE CR  FVARIABLE CI  FVARIABLE ZR  FVARIABLE ZI  FVARIABLE TT  FVARIABLE FN
: ALIVE? ( k -- k flag ) DUP 100 < IF ZR F@ FDUP F* ZI F@ FDUP F* F+ 4E FSWAP F< 0= ELSE 0 THEN ;
: ITER ( -- k )
   0E ZR F!  0E ZI F!  0
   BEGIN ALIVE? WHILE
      ZR F@ FDUP F* ZI F@ FDUP F* F- CR F@ F+ TT F!
      2E ZR F@ F* ZI F@ F* CI F@ F+ ZI F!
      TT F@ ZR F!  1+
   REPEAT ;
: RUN ( n -- )
   {: n | inside total :}
   n S>F FN F!
   n 0 DO  n 0 DO
      I S>F 3E F* FN F@ F/ 2E F- CR F!
      J S>F 2E F* FN F@ F/ 1E F- CI F!
      ITER DUP total + TO total  100 = IF inside 1+ TO inside THEN
   LOOP LOOP
   n . ." x" n . ." : " inside . ." points inside, " total . ." total iterations" CR ;
