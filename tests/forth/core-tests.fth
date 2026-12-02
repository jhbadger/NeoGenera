\ core-tests.fth -- a Forth-level conformance suite for the NeoGenera Forth Tool Kit.
\ It follows the style of the ANS Forth test harness: T{ code -> expected results }T.
\ Each failing test prints the offending source line; ERRORS counts them.

DECIMAL
VARIABLE ERRORS   0 ERRORS !
VARIABLE TESTS    0 TESTS !
VARIABLE ACTUAL-DEPTH
CREATE ACTUAL-RESULTS 32 CELLS ALLOT
VARIABLE START-DEPTH

: ERROR1 ( c-addr u -- ) TYPE SOURCE TYPE CR 1 ERRORS +! ;
: T{ ( -- ) DEPTH START-DEPTH ! ;
: -> ( ... -- ) DEPTH DUP ACTUAL-DEPTH ! START-DEPTH @ >
   IF DEPTH START-DEPTH @ - 0 DO ACTUAL-RESULTS I CELLS + ! LOOP THEN ;
: }T ( ... -- ) 1 TESTS +!
   DEPTH ACTUAL-DEPTH @ =
   IF DEPTH START-DEPTH @ >
      IF DEPTH START-DEPTH @ - 0
         DO ACTUAL-RESULTS I CELLS + @ <>
            IF S" INCORRECT RESULT: " ERROR1 LEAVE THEN
         LOOP
      THEN
   ELSE S" WRONG NUMBER OF RESULTS: " ERROR1
        DEPTH START-DEPTH @ > IF DEPTH START-DEPTH @ - 0 DO DROP LOOP THEN
   THEN ;

0 CONSTANT 0S  -1 CONSTANT 1S
1S 1 RSHIFT CONSTANT MAX-INT
MAX-INT INVERT CONSTANT MIN-INT
MAX-INT 1+ CONSTANT MID-UINT+1
MAX-INT CONSTANT MID-UINT
0S CONSTANT <FALSE>  1S CONSTANT <TRUE>
1S CONSTANT MAX-UINT
MIN-INT CONSTANT MSB

\ ---- booleans, shifts, comparisons ----
T{ 0 0 AND -> 0 }T   T{ 0 1 AND -> 0 }T   T{ 1 0 AND -> 0 }T   T{ 1 1 AND -> 1 }T
T{ 0 INVERT 1 AND -> 1 }T   T{ 1 INVERT 1 AND -> 0 }T
T{ 0S INVERT -> 1S }T   T{ 1S INVERT -> 0S }T
T{ 0S 0S AND -> 0S }T   T{ 0S 1S AND -> 0S }T   T{ 1S 0S AND -> 0S }T   T{ 1S 1S AND -> 1S }T
T{ 0S 0S OR -> 0S }T   T{ 0S 1S OR -> 1S }T   T{ 1S 0S OR -> 1S }T   T{ 1S 1S OR -> 1S }T
T{ 0S 0S XOR -> 0S }T   T{ 0S 1S XOR -> 1S }T   T{ 1S 0S XOR -> 1S }T   T{ 1S 1S XOR -> 0S }T
T{ 1S 1 LSHIFT 1 XOR -> 1S }T   T{ MSB 1 LSHIFT -> 0 }T
T{ 1 0 LSHIFT -> 1 }T   T{ 1 1 LSHIFT -> 2 }T   T{ 1 2 LSHIFT -> 4 }T
T{ 1 0 RSHIFT -> 1 }T   T{ 1 1 RSHIFT -> 0 }T   T{ 2 1 RSHIFT -> 1 }T   T{ 4 2 RSHIFT -> 1 }T
T{ MSB 1 RSHIFT MSB AND -> 0 }T   T{ MSB 1 RSHIFT 2* -> MSB }T
T{ 0 0= -> <TRUE> }T   T{ 1 0= -> <FALSE> }T   T{ 2 0= -> <FALSE> }T   T{ -1 0= -> <FALSE> }T
T{ 0 0< -> <FALSE> }T   T{ -1 0< -> <TRUE> }T   T{ MIN-INT 0< -> <TRUE> }T   T{ 1 0< -> <FALSE> }T   T{ MAX-INT 0< -> <FALSE> }T
T{ 0 0 = -> <TRUE> }T   T{ 1 1 = -> <TRUE> }T   T{ -1 -1 = -> <TRUE> }T   T{ 1 0 = -> <FALSE> }T   T{ -1 0 = -> <FALSE> }T   T{ 0 1 = -> <FALSE> }T
T{ 0 0 < -> <FALSE> }T   T{ -1 0 < -> <TRUE> }T   T{ 0 1 < -> <TRUE> }T   T{ 1 0 < -> <FALSE> }T   T{ MIN-INT 0 < -> <TRUE> }T
T{ MAX-INT MIN-INT < -> <FALSE> }T   T{ 0 MAX-INT < -> <TRUE> }T   T{ 0 MIN-INT < -> <FALSE> }T
T{ 0 0 > -> <FALSE> }T   T{ -1 0 > -> <FALSE> }T   T{ 0 1 > -> <FALSE> }T   T{ 1 0 > -> <TRUE> }T   T{ MAX-INT 0 > -> <TRUE> }T
T{ 0 1 U< -> <TRUE> }T   T{ 1 0 U< -> <FALSE> }T   T{ 0 MID-UINT U< -> <TRUE> }T   T{ MID-UINT 0 U< -> <FALSE> }T
T{ MID-UINT MID-UINT+1 U< -> <TRUE> }T   T{ MID-UINT+1 MID-UINT U< -> <FALSE> }T   T{ 0 MAX-UINT U< -> <TRUE> }T
T{ 0 1 MIN -> 0 }T   T{ 1 2 MIN -> 1 }T   T{ -1 0 MIN -> -1 }T   T{ MIN-INT 0 MIN -> MIN-INT }T   T{ MAX-INT 0 MIN -> 0 }T
T{ 0 1 MAX -> 1 }T   T{ 1 2 MAX -> 2 }T   T{ -1 0 MAX -> 0 }T   T{ MIN-INT 0 MAX -> 0 }T   T{ MAX-INT 0 MAX -> MAX-INT }T
T{ 0 5 10 WITHIN -> <FALSE> }T   T{ 5 5 10 WITHIN -> <TRUE> }T   T{ 9 5 10 WITHIN -> <TRUE> }T   T{ 10 5 10 WITHIN -> <FALSE> }T
T{ 1 0 0 WITHIN -> <FALSE> }T   T{ 0 MIN-INT MAX-INT WITHIN -> <TRUE> }T

\ ---- stack operations ----
T{ 1 2 3 DROP -> 1 2 }T   T{ 1 2 3 NIP -> 1 3 }T   T{ 1 2 3 SWAP -> 1 3 2 }T   T{ 1 2 3 OVER -> 1 2 3 2 }T   T{ 1 2 3 ROT -> 2 3 1 }T
T{ 1 2 3 TUCK -> 1 3 2 3 }T   T{ 1 DUP -> 1 1 }T   T{ 0 ?DUP -> 0 }T   T{ 1 ?DUP -> 1 1 }T   T{ -1 ?DUP -> -1 -1 }T
T{ 1 2 3 DEPTH -> 1 2 3 3 }T   T{ 1 2 3 4 5 2DROP -> 1 2 3 }T   T{ 1 2 2DUP -> 1 2 1 2 }T
T{ 1 2 3 4 2OVER -> 1 2 3 4 1 2 }T   T{ 1 2 3 4 2SWAP -> 3 4 1 2 }T
T{ 4 5 6 0 PICK -> 4 5 6 6 }T   T{ 4 5 6 1 PICK -> 4 5 6 5 }T   T{ 4 5 6 2 PICK -> 4 5 6 4 }T
T{ 1 2 3 0 ROLL -> 1 2 3 }T   T{ 1 2 3 1 ROLL -> 1 3 2 }T   T{ 1 2 3 2 ROLL -> 2 3 1 }T
: GR1 >R R> ;  : GR2 >R R@ R> DROP ;
T{ 123 GR1 -> 123 }T   T{ 123 GR2 -> 123 }T   T{ 1S GR1 -> 1S }T
: GR3 2>R 2R@ 2R> 2DROP ;
T{ 1 2 GR3 -> 1 2 }T

\ ---- addition, subtraction, multiplication, division ----
T{ 0 5 + -> 5 }T   T{ 5 0 + -> 5 }T   T{ 0 -5 + -> -5 }T   T{ 1 2 + -> 3 }T   T{ 1 -2 + -> -1 }T   T{ -1 2 + -> 1 }T   T{ -1 1 + -> 0 }T
T{ MID-UINT 1 + -> MID-UINT+1 }T   T{ 0 5 - -> -5 }T   T{ 5 0 - -> 5 }T   T{ 2 1 - -> 1 }T   T{ 1 2 - -> -1 }T
T{ 0 1+ -> 1 }T   T{ -1 1+ -> 0 }T   T{ 1 1+ -> 2 }T   T{ MID-UINT 1+ -> MID-UINT+1 }T
T{ 2 1- -> 1 }T   T{ 1 1- -> 0 }T   T{ 0 1- -> -1 }T   T{ MID-UINT+1 1- -> MID-UINT }T
T{ 0 NEGATE -> 0 }T   T{ 1 NEGATE -> -1 }T   T{ -1 NEGATE -> 1 }T   T{ 2 NEGATE -> -2 }T   T{ -2 NEGATE -> 2 }T
T{ 0 ABS -> 0 }T   T{ 1 ABS -> 1 }T   T{ -1 ABS -> 1 }T   T{ MIN-INT ABS -> MID-UINT+1 }T
T{ 0 S>D -> 0 0 }T   T{ 1 S>D -> 1 0 }T   T{ 2 S>D -> 2 0 }T   T{ -1 S>D -> -1 -1 }T   T{ -2 S>D -> -2 -1 }T
T{ 0 0 M* -> 0 S>D }T   T{ 0 1 M* -> 0 S>D }T   T{ 1 0 M* -> 0 S>D }T   T{ 1 2 M* -> 2 S>D }T   T{ 2 1 M* -> 2 S>D }T   T{ 3 3 M* -> 9 S>D }T
T{ -3 3 M* -> -9 S>D }T   T{ 3 -3 M* -> -9 S>D }T   T{ -3 -3 M* -> 9 S>D }T
T{ 0 0 UM* -> 0 0 }T   T{ 0 1 UM* -> 0 0 }T   T{ 1 0 UM* -> 0 0 }T   T{ 1 2 UM* -> 2 0 }T   T{ 2 1 UM* -> 2 0 }T   T{ 3 3 UM* -> 9 0 }T
T{ MID-UINT+1 1 RSHIFT 2 UM* -> MID-UINT+1 0 }T   T{ MID-UINT+1 2 UM* -> 0 1 }T   T{ MID-UINT+1 4 UM* -> 0 2 }T
T{ 1S 2 UM* -> 1S 1 LSHIFT 1 }T   T{ MAX-UINT MAX-UINT UM* -> 1 1S 1 LSHIFT }T
T{ 0 0 1 UM/MOD -> 0 0 }T   T{ 1 0 1 UM/MOD -> 0 1 }T   T{ 1 0 2 UM/MOD -> 1 0 }T   T{ 3 0 2 UM/MOD -> 1 1 }T
T{ MAX-UINT 2 UM* 2 UM/MOD -> 0 MAX-UINT }T   T{ MAX-UINT 2 UM* MAX-UINT UM/MOD -> 0 2 }T   T{ MAX-UINT MAX-UINT UM* MAX-UINT UM/MOD -> 0 MAX-UINT }T
T{ 0 S>D 1 FM/MOD -> 0 0 }T   T{ 1 S>D 1 FM/MOD -> 0 1 }T   T{ 2 S>D 1 FM/MOD -> 0 2 }T   T{ -1 S>D 1 FM/MOD -> 0 -1 }T   T{ -2 S>D 1 FM/MOD -> 0 -2 }T
T{ 0 S>D -1 FM/MOD -> 0 0 }T   T{ 1 S>D -1 FM/MOD -> 0 -1 }T   T{ 2 S>D -1 FM/MOD -> 0 -2 }T   T{ -1 S>D -1 FM/MOD -> 0 1 }T   T{ -2 S>D -1 FM/MOD -> 0 2 }T
T{ 2 S>D 2 FM/MOD -> 0 1 }T   T{ -1 S>D -1 FM/MOD -> 0 1 }T   T{ -2 S>D -2 FM/MOD -> 0 1 }T   T{ 7 S>D 3 FM/MOD -> 1 2 }T   T{ 7 S>D -3 FM/MOD -> -2 -3 }T
T{ -7 S>D 3 FM/MOD -> 2 -3 }T   T{ -7 S>D -3 FM/MOD -> -1 2 }T
T{ 0 S>D 1 SM/REM -> 0 0 }T   T{ 1 S>D 1 SM/REM -> 0 1 }T   T{ 2 S>D 1 SM/REM -> 0 2 }T   T{ -1 S>D 1 SM/REM -> 0 -1 }T
T{ 7 S>D 3 SM/REM -> 1 2 }T   T{ 7 S>D -3 SM/REM -> 1 -2 }T   T{ -7 S>D 3 SM/REM -> -1 -2 }T   T{ -7 S>D -3 SM/REM -> -1 2 }T
T{ 0 1 / -> 0 }T   T{ 1 1 / -> 1 }T   T{ 2 1 / -> 2 }T   T{ -1 1 / -> -1 }T   T{ 1 -1 / -> -1 }T   T{ -1 -1 / -> 1 }T   T{ 2 2 / -> 1 }T   T{ 7 3 / -> 2 }T
T{ 7 -3 / -> -3 }T   T{ -7 3 / -> -3 }T   T{ -7 -3 / -> 2 }T
T{ 0 1 MOD -> 0 }T   T{ 1 1 MOD -> 0 }T   T{ 2 1 MOD -> 0 }T   T{ 7 3 MOD -> 1 }T   T{ 7 -3 MOD -> -2 }T   T{ -7 3 MOD -> 2 }T   T{ -7 -3 MOD -> -1 }T
T{ 7 3 /MOD -> 1 2 }T   T{ 7 -3 /MOD -> -2 -3 }T   T{ -7 3 /MOD -> 2 -3 }T   T{ -7 -3 /MOD -> -1 2 }T
T{ 3 4 2 */ -> 6 }T   T{ -3 4 2 */ -> -6 }T   T{ 7 3 2 */ -> 10 }T   T{ 3 4 2 */MOD -> 0 6 }T   T{ 7 3 2 */MOD -> 1 10 }T
T{ 1 2 LSHIFT 2 RSHIFT -> 1 }T   T{ 3 2* -> 6 }T   T{ -3 2* -> -6 }T   T{ 6 2/ -> 3 }T   T{ -6 2/ -> -3 }T   T{ -7 2/ -> -4 }T   T{ 1S 2/ -> 1S }T   T{ MSB 2/ MSB AND -> MSB }T

\ ---- memory ----
HERE 1 ALLOT HERE CONSTANT 2NDA CONSTANT 1STA
T{ 1STA 2NDA U< -> <TRUE> }T
T{ 1STA 1+ -> 2NDA }T
T{ 1STA 1 CHARS + -> 2NDA }T
ALIGN
T{ HERE 1 , HERE SWAP - -> 1 CELLS }T
T{ ALIGN HERE DUP ALIGNED = -> <TRUE> }T
T{ 1 CELLS 1 < -> <FALSE> }T   T{ 1 CHARS 1 < -> <FALSE> }T
T{ 1 CELLS 1 CHARS MOD -> 0 }T   T{ 1S 1 CHARS * -> 1S }T
T{ 1 CELL+ -> 1 CELLS 1 + }T   T{ 1 CHAR+ -> 2 }T
VARIABLE V1
T{ 123 V1 ! V1 @ -> 123 }T   T{ 5 V1 +! V1 @ -> 128 }T   T{ -128 V1 +! V1 @ -> 0 }T
T{ 1S V1 ! V1 C@ -> 255 }T   T{ 0 V1 ! 65 V1 C! V1 C@ -> 65 }T
CREATE C-AREA 32 ALLOT
T{ 5 C-AREA C! 6 C-AREA CHAR+ C! C-AREA C@ C-AREA CHAR+ C@ -> 5 6 }T
T{ C-AREA 16 66 FILL C-AREA C@ C-AREA 15 + C@ -> 66 66 }T   T{ C-AREA 16 ERASE C-AREA C@ C-AREA 15 + C@ -> 0 0 }T
T{ 11 22 C-AREA 2! C-AREA 2@ -> 11 22 }T
CREATE FBUF 00 C, 00 C, 00 C,
CREATE SBUF 12 C, 34 C, 56 C,
T{ FBUF FBUF 3 CHARS MOVE -> }T
T{ SBUF FBUF 0 CHARS MOVE FBUF C@ FBUF CHAR+ C@ FBUF CHAR+ CHAR+ C@ -> 00 00 00 }T
T{ SBUF FBUF 1 CHARS MOVE FBUF C@ FBUF CHAR+ C@ FBUF CHAR+ CHAR+ C@ -> 12 00 00 }T
T{ SBUF FBUF 3 CHARS MOVE FBUF C@ FBUF CHAR+ C@ FBUF CHAR+ CHAR+ C@ -> 12 34 56 }T
T{ FBUF FBUF CHAR+ 2 CHARS MOVE FBUF C@ FBUF CHAR+ C@ FBUF CHAR+ CHAR+ C@ -> 12 12 34 }T
T{ FBUF CHAR+ FBUF 2 CHARS MOVE FBUF C@ FBUF CHAR+ C@ FBUF CHAR+ CHAR+ C@ -> 12 34 34 }T

\ ---- control structures ----
: GI1 IF 123 THEN ;
: GI2 IF 123 ELSE 234 THEN ;
T{ 0 GI1 -> }T   T{ 1 GI1 -> 123 }T   T{ -1 GI1 -> 123 }T   T{ 0 GI2 -> 234 }T   T{ 1 GI2 -> 123 }T   T{ -1 GI1 -> 123 }T
: GI3 BEGIN DUP 5 < WHILE DUP 1+ REPEAT ;
T{ 0 GI3 -> 0 1 2 3 4 5 }T   T{ 4 GI3 -> 4 5 }T   T{ 5 GI3 -> 5 }T   T{ 6 GI3 -> 6 }T
: GI4 BEGIN DUP 1+ DUP 5 > UNTIL ;
T{ 3 GI4 -> 3 4 5 6 }T   T{ 5 GI4 -> 5 6 }T   T{ 6 GI4 -> 6 7 }T
: GI5 BEGIN DUP 2 > WHILE DUP 5 < WHILE DUP 1+ REPEAT 123 ELSE 345 THEN ;
T{ 1 GI5 -> 1 345 }T   T{ 2 GI5 -> 2 345 }T   T{ 3 GI5 -> 3 4 5 123 }T   T{ 4 GI5 -> 4 5 123 }T   T{ 5 GI5 -> 5 123 }T
: GI6 ( n -- 0,1,..n ) DUP IF DUP >R 1- RECURSE R> THEN ;
T{ 0 GI6 -> 0 }T   T{ 1 GI6 -> 0 1 }T   T{ 2 GI6 -> 0 1 2 }T   T{ 3 GI6 -> 0 1 2 3 }T   T{ 4 GI6 -> 0 1 2 3 4 }T
: GD1 DO I LOOP ;
T{ 4 1 GD1 -> 1 2 3 }T   T{ 2 -1 GD1 -> -1 0 1 }T   T{ MID-UINT+1 MID-UINT GD1 -> MID-UINT }T
: GD2 DO I -1 +LOOP ;
T{ 1 4 GD2 -> 4 3 2 1 }T   T{ -1 2 GD2 -> 2 1 0 -1 }T   T{ MID-UINT MID-UINT+1 GD2 -> MID-UINT+1 MID-UINT }T
VARIABLE GD3ITERATIONS  VARIABLE GD3INCREMENT
: GD3 ( limit start increment -- ) GD3INCREMENT ! 0 GD3ITERATIONS ! DO 1 GD3ITERATIONS +! I GD3ITERATIONS @ 6 = IF LEAVE THEN GD3INCREMENT @ +LOOP GD3ITERATIONS @ ;
T{ 4 4 -1 GD3 -> 4 1 }T   T{ 1 4 -1 GD3 -> 4 3 2 1 4 }T   T{ 4 1 -1 GD3 -> 1 0 -1 -2 -3 -4 6 }T   T{ 4 1 0 GD3 -> 1 1 1 1 1 1 6 }T
T{ 0 0 0 GD3 -> 0 0 0 0 0 0 6 }T   T{ 1 4 0 GD3 -> 4 4 4 4 4 4 6 }T   T{ 1 4 1 GD3 -> 4 5 6 7 8 9 6 }T   T{ 4 4 1 GD3 -> 4 5 6 7 8 9 6 }T
T{ 0 4 -1 GD3 -> 4 3 2 1 0 5 }T   T{ -1 4 1 GD3 -> 4 5 6 7 8 9 6 }T
: GD4 DO 1 0 DO J LOOP LOOP ;
T{ 4 1 GD4 -> 1 2 3 }T   T{ 2 -1 GD4 -> -1 0 1 }T
: GD5 123 SWAP 0 DO I 4 > IF DROP 234 LEAVE THEN LOOP ;
T{ 1 GD5 -> 123 }T   T{ 5 GD5 -> 123 }T   T{ 6 GD5 -> 234 }T
: GD6 ( PAT: {0 0},{0 0}{1 0}{1 1},{0 0}{1 0}{1 1}{2 0}{2 1}{2 2} ) 0 SWAP 0 DO I 1+ 0 DO I J + 3 = IF I UNLOOP I UNLOOP EXIT THEN 1+ LOOP LOOP ;
T{ 1 GD6 -> 1 }T   T{ 2 GD6 -> 3 }T   T{ 3 GD6 -> 4 1 2 }T
: GD7 5 0 ?DO I LOOP ;  : GD8 0 0 ?DO 1 LOOP 9 ;
T{ GD7 -> 0 1 2 3 4 }T   T{ GD8 -> 9 }T
: GC1 CASE 1 OF 111 ENDOF 2 OF 222 ENDOF 3 OF 333 ENDOF >R 999 R> ENDCASE ;
T{ 1 GC1 -> 111 }T   T{ 2 GC1 -> 222 }T   T{ 3 GC1 -> 333 }T   T{ 4 GC1 -> 999 }T
: GC2 CASE ENDCASE ;  T{ 5 GC2 -> }T
: GC3 ( n -- n' ) CASE 5 OF 10 ENDOF 6 OF 20 ENDOF DUP ENDCASE ;
T{ 5 GC3 -> 10 }T   T{ 6 GC3 -> 20 }T   T{ 7 GC3 -> 7 }T
: GU1 BEGIN 1+ DUP 3 = IF EXIT THEN AGAIN ;  T{ 0 GU1 -> 3 }T

\ ---- defining words and the compiler ----
T{ : GT1 123 ; -> }T   T{ ' GT1 EXECUTE -> 123 }T
T{ : GT2 ['] GT1 ; IMMEDIATE -> }T   T{ GT2 EXECUTE -> 123 }T
HERE 3 C, CHAR G C, CHAR T C, CHAR 1 C, CONSTANT GT1STRING
HERE 3 C, CHAR G C, CHAR T C, CHAR 2 C, CONSTANT GT2STRING
T{ GT1STRING FIND -> ' GT1 -1 }T
T{ GT2STRING FIND -> ' GT2 1 }T
T{ : GT3 GT2 LITERAL ; -> }T   T{ GT3 -> ' GT1 }T
T{ GT1STRING COUNT -> GT1STRING CHAR+ 3 }T
T{ : GT4 POSTPONE GT1 ; IMMEDIATE -> }T   T{ : GT5 GT4 ; -> }T   T{ GT5 -> 123 }T
T{ : GT6 345 ; IMMEDIATE -> }T   T{ : GT7 POSTPONE GT6 ; -> }T   T{ GT7 -> 345 }T
T{ : GT8 STATE @ ; IMMEDIATE -> }T   T{ GT8 -> 0 }T   T{ : GT9 GT8 LITERAL ; -> }T   T{ GT9 0= -> <FALSE> }T
T{ : GT10 [ 2 3 + ] LITERAL ; -> }T   T{ GT10 -> 5 }T
T{ : GC4 [CHAR] X ; -> }T   T{ GC4 -> 88 }T   T{ CHAR HELLO -> 72 }T
T{ : GC5 [CHAR] HELLO ; -> }T   T{ GC5 -> 72 }T
T{ 123 CONSTANT X123 -> }T   T{ X123 -> 123 }T   T{ : EQU CONSTANT ; -> }T   T{ X123 EQU Y123 -> }T   T{ Y123 -> 123 }T
T{ VARIABLE V2 -> }T   T{ 123 V2 ! -> }T   T{ V2 @ -> 123 }T
T{ : NOP : POSTPONE ; ; -> }T   T{ NOP NOP1 NOP NOP2 -> }T   T{ NOP1 -> }T   T{ NOP2 -> }T
T{ : DOES1 DOES> @ 1 + ; -> }T   T{ : DOES2 DOES> @ 2 + ; -> }T
T{ CREATE CR1 -> }T   T{ CR1 -> HERE }T   T{ 1 , -> }T   T{ CR1 @ -> 1 }T   T{ DOES1 -> }T   T{ CR1 -> 2 }T   T{ DOES2 -> }T   T{ CR1 -> 3 }T
T{ : WEIRD: CREATE DOES> 1 + DOES> 2 + ; -> }T
T{ WEIRD: W1 -> }T   T{ ' W1 >BODY -> HERE }T   T{ W1 -> HERE 1 + }T   T{ W1 -> HERE 2 + }T
T{ : ARRAY CREATE CELLS ALLOT DOES> SWAP CELLS + ; -> }T
T{ 4 ARRAY A4 -> }T   T{ 10 0 A4 ! 20 1 A4 ! 30 2 A4 ! 0 A4 @ 1 A4 @ 2 A4 @ -> 10 20 30 }T
T{ :NONAME 123 ; EXECUTE -> 123 }T
T{ :NONAME DUP * ; CONSTANT SQUARE -> }T   T{ 7 SQUARE EXECUTE -> 49 }T
T{ 5 VALUE VAL1 -> }T   T{ VAL1 -> 5 }T   T{ 6 TO VAL1 -> }T   T{ VAL1 -> 6 }T   T{ : VAL2 7 TO VAL1 VAL1 ; VAL2 -> 7 }T
T{ 1 2 2CONSTANT 2C1 -> }T   T{ 2C1 -> 1 2 }T   T{ 2VARIABLE 2V1 -> }T   T{ 3 4 2V1 2! 2V1 2@ -> 3 4 }T
T{ : IMM1 ['] DUP COMPILE, ; IMMEDIATE : USEIMM1 IMM1 ; 4 USEIMM1 -> 4 4 }T
T{ : FOO1 123 ; -> }T   T{ : FOO2 FOO1 ; -> }T   T{ : FOO1 456 ; -> }T   T{ FOO2 -> 123 }T   T{ FOO1 -> 456 }T
T{ MARKER MK1 : INMK 5 ; INMK MK1 -> 5 }T

\ ---- text interpretation ----
T{ S" 1 2 3" EVALUATE -> 1 2 3 }T
T{ S" : EV1 42 ;" EVALUATE EV1 -> 42 }T
T{ : EV2 S" 3 4 +" EVALUATE ; EV2 -> 7 }T
T{ 1 ( comment ) 2 -> 1 2 }T   T{ ( ) -> }T
T{ CHAR ) PARSE ab) NIP -> 2 }T
T{ : PS1 [CHAR] ) PARSE ; -> }T
T{ BL WORD ABC COUNT NIP -> 3 }T   T{ BL WORD   LEADING COUNT NIP -> 7 }T
T{ S" ABC" S" ABC" COMPARE -> 0 }T   T{ S" ABC" S" ABD" COMPARE -> -1 }T   T{ S" ABD" S" ABC" COMPARE -> 1 }T
T{ S" " NIP -> 0 }T   T{ S" AB" NIP -> 2 }T
T{ : SQ1 S" abc" ; SQ1 NIP -> 3 }T
T{ : DQ1 ." hello" ; -> }T
T{ HEX 10 DECIMAL -> 16 }T   T{ BASE @ -> 10 }T
T{ $10 #10 %10 -> 16 10 2 }T   T{ 'A' -> 65 }T
T{ 12. -> 12 0 }T   T{ -12. -> -12 -1 }T   T{ 1. 2. D+ -> 3 0 }T
T{ 0 0 <# #> NIP -> 0 }T   T{ 123 0 <# #S #> NIP -> 3 }T
: GP1 <# 0 0 #S #> ;  T{ GP1 NIP -> 1 }T
: GP2 <# 3 0 # # #> NIP ;  T{ GP2 -> 2 }T
: GP3 DUP ABS 0 <# #S ROT SIGN #> ;  T{ -123 GP3 NIP -> 4 }T   T{ 123 GP3 NIP -> 3 }T
: GP4 <# 1 0 # # 46 HOLD # #> ;  T{ GP4 NIP -> 4 }T
: GS1 S" 12345" ;
: S>NUM 0 0 2SWAP >NUMBER 2DROP DROP ;  T{ S" 4711" S>NUM -> 4711 }T

\ ---- exceptions ----
: CT1 THROW ;
T{ 0 ' CT1 CATCH -> 0 }T   T{ 5 ' CT1 CATCH NIP -> 5 }T   T{ -1 ' CT1 CATCH NIP -> -1 }T
: CT2 1 2 3 99 THROW ;
T{ ' CT2 CATCH -> 99 }T
: CT3 ['] CT2 CATCH ;  : CT4 ['] CT3 CATCH ;  T{ CT4 -> 99 0 }T
: CT5 ['] CT1 CATCH DROP 7 THROW ;  T{ 3 ' CT5 CATCH NIP -> 7 }T
: CT6 ABORT" nope" 5 ;  T{ 0 CT6 -> 5 }T   T{ 1 ' CT6 CATCH NIP -> -2 }T
T{ ' ABORT CATCH -> -1 }T
T{ 1 0 ' / CATCH NIP NIP -> -10 }T

\ ---- double number word set ----
T{ 1. 2. D+ -> 3. }T   T{ 5. 3. D- -> 2. }T   T{ -1. 1. D+ -> 0. }T   T{ MAX-UINT 0 1. D+ -> 0 1 }T
T{ 2. DNEGATE -> -2. }T   T{ -3. DABS -> 3. }T   T{ 3. D2* -> 6. }T   T{ -6. D2/ -> -3. }T
T{ 1. 2. D< -> <TRUE> }T   T{ 2. 1. D< -> <FALSE> }T   T{ -1. 1. D< -> <TRUE> }T   T{ 1. 1. D= -> <TRUE> }T   T{ 1. 2. D= -> <FALSE> }T
T{ 0. D0= -> <TRUE> }T   T{ 1. D0= -> <FALSE> }T   T{ -1. D0< -> <TRUE> }T   T{ 1. D0< -> <FALSE> }T
T{ 1. 2. DMAX -> 2. }T   T{ 1. 2. DMIN -> 1. }T   T{ 5. D>S -> 5 }T   T{ -5. D>S -> -5 }T
T{ 5. 2 M+ -> 7. }T   T{ 10. 3 4 M*/ -> 7. }T   T{ 1. 2. DU< -> <TRUE> }T   T{ -1. 2. DU< -> <FALSE> }T
T{ 1 2 3 4 5 6 2ROT -> 3 4 5 6 1 2 }T

\ ---- string word set ----
T{ S" HELLO" 2 /STRING NIP -> 3 }T   T{ S" AB  " -TRAILING NIP -> 2 }T   T{ S" " -TRAILING NIP -> 0 }T
T{ S" HELLO WORLD" S" LO W" SEARCH NIP NIP -> <TRUE> }T   T{ S" HELLO" S" X" SEARCH NIP NIP -> <FALSE> }T
T{ S" HELLO" S" " SEARCH NIP NIP -> <TRUE> }T
CREATE SA 5 ALLOT
T{ SA 5 BL FILL SA C@ -> 32 }T   T{ SA 5 BLANK SA 4 + C@ -> 32 }T
T{ S" ABCDE" SA SWAP CMOVE SA C@ SA 4 + C@ -> 65 69 }T
T{ SA SA 1+ 4 CMOVE> SA C@ SA 1+ C@ SA 4 + C@ -> 65 65 68 }T

\ ---- floating point ----
T{ 1E 2E F+ F>S -> 3 }T   T{ 3E 1E F- F>S -> 2 }T   T{ 3E 4E F* F>S -> 12 }T   T{ 8E 2E F/ F>S -> 4 }T
T{ 2E FSQRT FDUP F* 2E 0.000001E F~ -> <TRUE> }T
T{ 1E 1E 0E F~ -> <TRUE> }T
T{ 1E 2E F< -> <TRUE> }T   T{ 2E 1E F< -> <FALSE> }T   T{ 0E F0= -> <TRUE> }T   T{ -1E F0< -> <TRUE> }T
T{ 3.7E F>D -> 3. }T   T{ -3.7E F>D -> -3. }T   T{ 3. D>F F>D -> 3. }T
T{ 2E FNEGATE F>S -> -2 }T   T{ -2E FABS F>S -> 2 }T   T{ 1E 2E FMAX F>S -> 2 }T   T{ 1E 2E FMIN F>S -> 1 }T
T{ 2.5E FLOOR F>S -> 2 }T   T{ -2.5E FLOOR F>S -> -3 }T   T{ 2.6E FROUND F>S -> 3 }T
T{ 1E FDUP FDROP F>S -> 1 }T   T{ 1E 2E FSWAP F>S F>S -> 1 2 }T   T{ 1E 2E FOVER F>S F>S F>S -> 1 2 1 }T
T{ 1E 2E 3E FROT F>S F>S F>S -> 1 3 2 }T   T{ FDEPTH -> 0 }T
FVARIABLE FV1   T{ 4.5E FV1 F! FV1 F@ F>S -> 4 }T
2.5E FCONSTANT FC1   T{ FC1 F>S -> 2 }T
T{ : FL1 [ 7E ] FLITERAL ; FL1 F>S -> 7 }T
CREATE FA 3 FLOATS ALLOT   T{ 1E FA F! 2E FA FLOAT+ F! 3E FA 2 FLOATS + F! FA 2 FLOATS + F@ F>S -> 3 }T
T{ 0.5E FA SF! FA SF@ F>S -> 0 }T   T{ 7E FA DF! FA DF@ F>S -> 7 }T
T{ 0E FSIN F>S -> 0 }T   T{ 0E FCOS F>S -> 1 }T   T{ 1E FEXP FLN FROUND F>S -> 1 }T   T{ 100E FLOG FROUND F>S -> 2 }T   T{ 2E 10E F** F>S -> 1024 }T

\ ---- locals ----
: LC1 LOCALS| A B | A B - ;   T{ 10 3 LC1 -> -7 }T
: LC2 {: A B :} A B - ;   T{ 10 3 LC2 -> 7 }T
: LC3 {: A | B :} A 2 * TO B B ;  T{ 21 LC3 -> 42 }T
: LC4 {: N :} N 2 < IF N ELSE N 1- RECURSE N 2 - RECURSE + THEN ;  T{ 15 LC4 -> 610 }T

\ ---- search order ----
T{ GET-ORDER NIP -> 1 }T
WORDLIST CONSTANT WL1
T{ GET-CURRENT -> GET-CURRENT }T
T{ GET-CURRENT WL1 SET-CURRENT : SO2 123 ; SET-CURRENT -> }T
T{ GET-ORDER WL1 SWAP 1+ SET-ORDER SO2 -> 123 }T
T{ S" SO2" WL1 SEARCH-WORDLIST NIP -> -1 }T
T{ S" NOT-IN-LIST" WL1 SEARCH-WORDLIST -> 0 }T
T{ ONLY FORTH -> }T

\ ---- memory allocation ----
T{ 100 ALLOCATE SWAP DUP 5 SWAP C! DUP C@ SWAP FREE -> 0 5 0 }T
VARIABLE AR1
T{ 20 ALLOCATE SWAP AR1 ! -> 0 }T
T{ AR1 @ 77 OVER C! 100 RESIZE SWAP DUP AR1 ! C@ -> 0 77 }T
T{ AR1 @ FREE -> 0 }T

\ ---- tools ----
T{ 0 [IF] 1 [ELSE] 2 [THEN] -> 2 }T   T{ -1 [IF] 1 [ELSE] 2 [THEN] -> 1 }T   T{ 0 [IF] 1 [THEN] -> }T
T{ 0 [IF] 1 -1 [IF] 3 [THEN] [ELSE] 5 [THEN] -> 5 }T
T{ -1 [IF] 0 [IF] 1 [ELSE] 2 [THEN] [ELSE] 3 [THEN] -> 2 }T

\ ---- the standard's examples ----
: GE1 S" 123" ; IMMEDIATE
: GE2 S" 123 1+" ; IMMEDIATE
: GE3 S" : GE4 345 ;" ;
: GE5 EVALUATE ; IMMEDIATE
T{ GE1 EVALUATE -> 123 }T
T{ GE2 EVALUATE -> 124 }T
T{ GE3 EVALUATE -> }T   T{ GE4 -> 345 }T
T{ : GE6 GE1 GE5 ; -> }T   T{ GE6 -> 123 }T
: GE7 S" : GE8 11 ; GE8" ;
T{ GE7 EVALUATE -> 11 }T
\ the CASE example of the standard
: CS1 ( n -- ) CASE 1 OF ." one" ENDOF 2 OF ." two" ENDOF ." other" ENDCASE ;
\ DO ... LOOP with I and J
: MULTIPLICATIONS CR 4 1 DO 4 1 DO I J * . LOOP LOOP ;
\ POSTPONE and CREATE ... DOES> examples
: SEE-IF POSTPONE IF ; IMMEDIATE
: SEE-THEN POSTPONE THEN ; IMMEDIATE
T{ : SEE1 SEE-IF 11 ELSE 22 SEE-THEN ; -> }T
T{ -1 SEE1 -> 11 }T   T{ 0 SEE1 -> 22 }T
: CONSTANT2 CREATE , DOES> @ ;
T{ 17 CONSTANT2 SEVENTEEN -> }T   T{ SEVENTEEN -> 17 }T

." core-tests: " TESTS @ . ." tests, " ERRORS @ . ." errors" CR
