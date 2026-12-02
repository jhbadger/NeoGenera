\ matmul: dense N x N double matrix multiply, C = A*B (matrices allocated with ALLOCATE, row-major).  200 RUN
\ The world is 16 MB, so N <= 300 here.  The checksum is summed in cells (wraps modulo 2^32 like the other languages' INTEGERs).
: EL ( base i j n -- addr ) ROT * + FLOATS + ;
: RUN ( n -- )
   {: n | a b c sum row :}
   n n * FLOATS ALLOCATE THROW TO a   n n * FLOATS ALLOCATE THROW TO b   n n * FLOATS ALLOCATE THROW TO c
   n 0 DO n 0 DO
      I J + 7 MOD S>F  a J I n EL F!
      I J * 5 MOD S>F  b J I n EL F!
   LOOP LOOP
   n 0 DO  I TO row  n 0 DO
      0E
      n 0 DO  a row I n EL F@  b I J n EL F@ F* F+  LOOP
      c row I n EL F!
   LOOP LOOP
   n 0 DO n 0 DO c J I n EL F@ F>S sum + TO sum LOOP LOOP
   n . ." x " n . ." : checksum " sum . CR
   a FREE THROW b FREE THROW c FREE THROW ;
