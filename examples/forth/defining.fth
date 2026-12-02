\ defining.fth -- defining words with CREATE ... DOES>, structures, vectors, a state machine and exceptions.

\ Arrays of cells
: ARRAY ( n "name" -- ) CREATE CELLS ALLOT DOES> ( i -- addr ) SWAP CELLS + ;
10 ARRAY SQUARES
: FILL-SQUARES 10 0 DO I I * I SQUARES ! LOOP ;
: .SQUARES 10 0 DO I SQUARES @ . LOOP CR ;
FILL-SQUARES .SQUARES

\ Records: field offsets, then a defining word for the fields
: FIELD ( offset size "name" -- offset' ) CREATE OVER , + DOES> ( addr -- addr' ) @ + ;
0  1 CELLS FIELD >X  1 CELLS FIELD >Y  1 CELLS FIELD >COLOUR  CONSTANT POINT-SIZE
: NEW-POINT ( x y colour -- addr ) ALIGN HERE POINT-SIZE ALLOT >R R@ >COLOUR ! R@ >Y ! R@ >X ! R> ;
: .POINT ( addr -- ) DUP >X @ . DUP >Y @ . >COLOUR @ . CR ;
3 4 5 NEW-POINT .POINT

\ A linked list of cells, built with a defining word and walked with BEGIN ... WHILE
0 VALUE HEAD
: PUSH ( n -- ) ALIGN HERE HEAD , SWAP , TO HEAD ;
: .LIST HEAD BEGIN DUP WHILE DUP CELL+ @ . @ REPEAT DROP CR ;
1 PUSH 2 PUSH 3 PUSH .LIST

\ A state machine with CASE
0 VALUE STATE#
: STEP ( char -- )
   STATE# CASE
      0 OF [CHAR] a = IF 1 TO STATE# THEN ENDOF
      1 OF [CHAR] b = IF 2 TO STATE# ELSE 0 TO STATE# THEN ENDOF
      2 OF DROP ENDOF
   ENDCASE ;
: ACCEPTS? ( addr u -- flag ) 0 TO STATE# 0 ?DO DUP I + C@ STEP LOOP DROP STATE# 2 = ;
S" xxabyy" ACCEPTS? . S" xxaayy" ACCEPTS? . CR

\ Exceptions: CATCH and THROW unwind the stacks
: SAFE-DIV ( a b -- q|code ) ['] / CATCH ?DUP IF NIP NIP NEGATE ELSE THEN ;
." 10/3 = " 10 3 SAFE-DIV . ." 10/0 -> error code " 10 0 SAFE-DIV . CR
: CHECKED-SQRT ( F: x -- root ) FDUP F0< IF 99 THROW THEN FSQRT ;
: TRY-SQRT ( F: x -- ) ['] CHECKED-SQRT CATCH IF FDROP ." negative!" ELSE F. THEN CR ;
16E TRY-SQRT -1E TRY-SQRT

\ Compile-time computation: IMMEDIATE words and POSTPONE
: SECONDS-PER-DAY [ 24 60 * 60 * ] LITERAL ;
: TWELVE-SQUARED [ 12 DUP * ] LITERAL ;
SECONDS-PER-DAY . TWELVE-SQUARED . CR
: UNLESS POSTPONE 0= POSTPONE IF ; IMMEDIATE
: TEST-UNLESS ( flag -- ) UNLESS ." false" ELSE ." true" THEN CR ;
0 TEST-UNLESS 5 TEST-UNLESS
