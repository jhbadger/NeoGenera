\ numbers.fth -- double-cell numbers, bases, pictured output and floating point.

\ Factorials as double-cell numbers: multiply a double by a single with UM*
: D*U ( ud u -- ud' ) TUCK UM* DROP >R UM* R> + ;
: DFACT ( n -- ud ) 1. ROT 1+ 1 ?DO I D*U LOOP ;
: .FACTS ( n -- ) 1+ 1 DO I 2 .R ." ! = " I DFACT UD. CR LOOP ;
12 .FACTS

\ Number bases
: .BIN ( n -- ) BASE @ >R 2 BASE ! . R> BASE ! ;
: .HEX ( n -- ) BASE @ >R HEX . R> BASE ! ;
255 .BIN 255 .HEX CR

\ Pictured numeric output: money, and a time of day from seconds
: .CENTS ( n -- ) DUP ABS S>D <# # # [CHAR] . HOLD #S ROT SIGN [CHAR] $ HOLD #> TYPE SPACE ;
12345 .CENTS -250 .CENTS 7 .CENTS CR
: :## ( n -- ) 0 <# # # #> TYPE ;
: .HMS ( seconds -- ) 60 /MOD 60 /MOD :## [CHAR] : EMIT :## [CHAR] : EMIT :## ;
3725 .HMS CR

\ Floating point: Newton's square root, a numerical integral and compound interest
: NEWTON-SQRT ( F: x -- root ) FDUP 2E F/ 20 0 DO FOVER FOVER F/ F+ 2E F/ LOOP FSWAP FDROP ;
." sqrt 2 by Newton: " 2E NEWTON-SQRT F.  ." built in: " 2E FSQRT F. CR

FVARIABLE A  FVARIABLE B  FVARIABLE H  FVARIABLE SUM
: MIDPOINT ( F: a b -- area )
   B F! A F!  B F@ A F@ F- 1000E F/ H F!  0E SUM F!
   1000 0 DO
      A F@ I S>F 0.5E F+ H F@ F* F+
      FDUP F* H F@ F* SUM F@ F+ SUM F!
   LOOP SUM F@ ;
." area under x^2 from 0 to 3: " 0E 3E MIDPOINT F. ." (exactly 9)" CR

: COMPOUND ( F: principal rate -- balance ) 1E F+ 10E F** F* ;
." 1000 at 5% for 10 years: " 6 SET-PRECISION 1000E 0.05E COMPOUND F. 15 SET-PRECISION CR
