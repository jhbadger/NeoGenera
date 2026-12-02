;;;; forth-tests.lisp -- the Forth Tool Kit: the Core, Core Extension and optional word sets of ANS Forth, the text
;;;; interpreter, exceptions, files and blocks, the Listener loop, the Lisp interface and Forth mode in the editor.

(in-package :cl)

(defmacro with-forth (&body body) `(let ((*forth* (forth-make-world))) ,@body))

(defun fs (code)
  "Interpret CODE on empty stacks; the data stack afterwards."
  (let ((f (forth-default))) (setf (fth-sp f) 0 (fth-fsp f) 0 (fth-rsp f) 0))
  (forth-eval code))

(defun fo (code) "What CODE prints (stacks not cleared)." (values (forth-eval-output code)))

(defun fe (code)
  "The THROW code CODE ends with (or NIL)."
  (handler-case (progn (let ((f (forth-default))) (setf (fth-sp f) 0 (fth-fsp f) 0)) (forth-eval code) nil)
    (forth-error (c) (forth-error-code c))))

(defun fth-has (text part) (and (%string-search part text 0) t))

(defun ffs (code) (fs code) (forth-float-stack))

(defparameter *ans-words*
  '(
  "!" "#" "#>" "#S" "#TIB" "'" "(" "(LOCAL)" "*" "*/" "*/MOD" "+" "+!" "+LOOP" "," "-" "-TRAILING" "." ".\"" ".(" ".R"
  ".S" "/" "/MOD" "/STRING" "0<" "0<>" "0=" "0>" "1+" "1-" "2!" "2*" "2/" "2>R" "2@" "2CONSTANT" "2DROP" "2DUP"
  "2LITERAL" "2OVER" "2R>" "2R@" "2ROT" "2SWAP" "2VARIABLE" ":" ":NONAME" ";" ";CODE" "<" "<#" "<>" "=" ">" ">BODY"
  ">FLOAT" ">IN" ">NUMBER" ">R" "?" "?DO" "?DUP" "@" "ABORT" "ABORT\"" "ABS" "ACCEPT" "AGAIN" "AHEAD" "ALIGN" "ALIGNED"
  "ALLOCATE" "ALLOT" "ALSO" "AND" "ASSEMBLER" "AT-XY" "BASE" "BEGIN" "BIN" "BL" "BLANK" "BLK" "BLOCK" "BUFFER" "BYE"
  "C!" "C\"" "C," "C@" "CASE" "CATCH" "CELL+" "CELLS" "CHAR" "CHAR+" "CHARS" "CLOSE-FILE" "CMOVE" "CMOVE>" "CODE"
  "COMPARE" "COMPILE," "CONSTANT" "CONVERT" "COUNT" "CR" "CREATE" "CREATE-FILE" "CS-PICK" "CS-ROLL" "D+" "D-" "D."
  "D.R" "D0<" "D0=" "D2*" "D2/" "D<" "D=" "D>F" "D>S" "DABS" "DECIMAL" "DEFINITIONS" "DELETE-FILE" "DEPTH" "DF!" "DF@"
  "DFALIGN" "DFALIGNED" "DFLOAT+" "DFLOATS" "DMAX" "DMIN" "DNEGATE" "DO" "DOES>" "DROP" "DU<" "DUMP" "DUP" "EDITOR"
  "EKEY" "EKEY>CHAR" "EKEY?" "ELSE" "EMIT" "EMIT?" "EMPTY-BUFFERS" "ENDCASE" "ENDOF" "ENVIRONMENT?" "ERASE" "EVALUATE"
  "EXECUTE" "EXIT" "EXPECT" "F!" "F*" "F**" "F+" "F-" "F." "F/" "F0<" "F0=" "F<" "F>D" "F@" "FABS" "FACOS" "FACOSH"
  "FALIGN" "FALIGNED" "FALOG" "FALSE" "FASIN" "FASINH" "FATAN" "FATAN2" "FATANH" "FCONSTANT" "FCOS" "FCOSH" "FDEPTH"
  "FDROP" "FDUP" "FE." "FEXP" "FEXPM1" "FILE-POSITION" "FILE-SIZE" "FILE-STATUS" "FILL" "FIND" "FLITERAL" "FLN" "FLNP1"
  "FLOAT+" "FLOATS" "FLOG" "FLOOR" "FLUSH" "FLUSH-FILE" "FM/MOD" "FMAX" "FMIN" "FNEGATE" "FORGET" "FORTH"
  "FORTH-WORDLIST" "FOVER" "FREE" "FROT" "FROUND" "FS." "FSIN" "FSINCOS" "FSINH" "FSQRT" "FSWAP" "FTAN" "FTANH"
  "FVARIABLE" "F~" "GET-CURRENT" "GET-ORDER" "HERE" "HEX" "HOLD" "I" "IF" "IMMEDIATE" "INCLUDE-FILE" "INCLUDED"
  "INVERT" "J" "KEY" "KEY?" "LEAVE" "LIST" "LITERAL" "LOAD" "LOCALS|" "LOOP" "LSHIFT" "M*" "M*/" "M+" "MARKER" "MAX"
  "MIN" "MOD" "MOVE" "MS" "NEGATE" "NIP" "OF" "ONLY" "OPEN-FILE" "OR" "ORDER" "OVER" "PAD" "PAGE" "PARSE" "PICK"
  "POSTPONE" "PRECISION" "PREVIOUS" "QUERY" "QUIT" "R/O" "R/W" "R>" "R@" "READ-FILE" "READ-LINE" "RECURSE" "REFILL"
  "RENAME-FILE" "REPEAT" "REPOSITION-FILE" "REPRESENT" "RESIZE" "RESIZE-FILE" "RESTORE-INPUT" "ROLL" "ROT" "RSHIFT"
  "S\"" "S>D" "SAVE-BUFFERS" "SAVE-INPUT" "SCR" "SEARCH" "SEARCH-WORDLIST" "SEE" "SET-CURRENT" "SET-ORDER"
  "SET-PRECISION" "SF!" "SF@" "SFALIGN" "SFALIGNED" "SFLOAT+" "SFLOATS" "SIGN" "SLITERAL" "SM/REM" "SOURCE" "SOURCE-ID"
  "SPACE" "SPACES" "SPAN" "STATE" "SWAP" "THEN" "THROW" "THRU" "TIB" "TIME&DATE" "TO" "TRUE" "TUCK" "TYPE" "U." "U.R"
  "U<" "U>" "UM*" "UM/MOD" "UNLOOP" "UNTIL" "UNUSED" "UPDATE" "VALUE" "VARIABLE" "W/O" "WHILE" "WITHIN" "WORD"
  "WORDLIST" "WORDS" "WRITE-FILE" "WRITE-LINE" "XOR" "[" "[']" "[CHAR]" "[COMPILE]" "[ELSE]" "[IF]" "[THEN]" "\\" "]"))

(deftest forth-every-ans-word-exists
  (let ((f (forth-make-world)) (missing nil))
    (dolist (w *ans-words*) (unless (%fth-find f w) (push w missing)))
    (is-equal nil missing)))

;;; ---- Core ------------------------------------------------------------------------------------------------------------------

(deftest forth-stack-words
  (with-forth
    (is-equal '(2 3 1) (fs "1 2 3 ROT"))
    (is-equal '(2 1) (fs "1 2 SWAP"))
    (is-equal '(1 2 1) (fs "1 2 OVER"))
    (is-equal '(1 1) (fs "1 DUP"))
    (is-equal '(1) (fs "1 2 DROP"))
    (is-equal '(2) (fs "1 2 NIP"))
    (is-equal '(2 1 2) (fs "1 2 TUCK"))
    (is-equal '(0) (fs "0 ?DUP"))
    (is-equal '(5 5) (fs "5 ?DUP"))
    (is-equal '(1 2 3 3) (fs "1 2 3 DEPTH"))
    (is-equal '(3 4 1 2) (fs "1 2 3 4 2SWAP"))
    (is-equal '(1 2 3 4 1 2) (fs "1 2 3 4 2OVER"))
    (is-equal '(1 2 1 2) (fs "1 2 2DUP"))
    (is-equal nil (fs "1 2 2DROP"))
    (is-equal '(3 4 5 6 1 2) (fs "1 2 3 4 5 6 2ROT"))
    (is-equal '(10 20 30 10) (fs "10 20 30 2 PICK"))
    (is-equal '(20 30 40 10) (fs "10 20 30 40 3 ROLL"))
    (is-equal '(1 2 3) (fs "1 2 3 0 ROLL"))
    (is-equal '(5 1) (fs ": t1 >R 5 R> ; 1 t1"))
    (is-equal '(8) (fs ": t2 >R R@ R> + ; 4 t2"))
    (is-equal '(1 2 1 2) (fs ": t3 2>R 2R@ 2R> ; 1 2 t3"))))

(deftest forth-arithmetic
  (with-forth
    (is-equal '(3) (fs "1 2 +")) (is-equal '(2) (fs "5 3 -")) (is-equal '(42) (fs "6 7 *"))
    (is-equal '(3) (fs "7 2 /")) (is-equal '(-4) (fs "-7 2 /")) (is-equal '(-4) (fs "7 -2 /"))
    (is-equal '(1) (fs "-7 2 MOD")) (is-equal '(-1) (fs "7 -2 MOD"))
    (is-equal '(1 -4) (fs "-7 2 /MOD")) (is-equal '(1 3) (fs "10 3 /MOD"))
    (is-equal '(7) (fs "10 3 4 */")) (is-equal '(2 7) (fs "10 3 4 */MOD"))
    (is-equal '(5) (fs "-5 ABS")) (is-equal '(-5) (fs "5 NEGATE"))
    (is-equal '(7) (fs "3 7 MAX")) (is-equal '(3) (fs "3 7 MIN")) (is-equal '(6 4) (fs "5 1+ 5 1-"))
    (is-equal '(-2147483648) (fs "2147483647 1 +")) (is-equal '(2147483647) (fs "-2147483648 1 -"))
    (is-equal '(0) (fs "65536 65536 *"))
    (is-equal '(10) (fs "5 2*")) (is-equal '(-3) (fs "-5 2/"))
    (is-equal '(32) (fs "1 5 LSHIFT")) (is-equal '(2147483647) (fs "-1 1 RSHIFT")) (is-equal '(0) (fs "1 32 LSHIFT"))
    (is-equal '(0) (fs "-1 INVERT")) (is-equal '(8) (fs "12 10 AND")) (is-equal '(14) (fs "12 10 OR")) (is-equal '(6) (fs "12 10 XOR"))
    (is-equal '(-1 0) (fs "1 2 < 2 1 <")) (is-equal '(0 -1) (fs "-1 1 U< 1 -1 U<"))
    (is-equal '(-1 0) (fs "0 0= 5 0=")) (is-equal '(-1 -1) (fs "-3 0< 3 0>")) (is-equal '(-1 -1) (fs "3 3 = 3 4 <>"))
    (is-equal '(-1 0 0 -1) (fs "5 1 10 WITHIN 10 1 10 WITHIN 0 1 10 WITHIN -5 -10 0 WITHIN"))
    (is-equal '(-1 -1 0) (fs "5 0<> 2 1 > 1 1 >"))
    (is-equal '(-5 -1) (fs "-5 S>D")) (is-equal '(5 0) (fs "5 S>D"))
    (is-equal '(1 -2) (fs "-1 -1 UM*")) (is-equal '(1 0) (fs "-1 -1 M*")) (is-equal '(-6 -1) (fs "-2 3 M*"))
    (is-equal '(1 3) (fs "10 0 3 UM/MOD")) (is-equal '(1 -4) (fs "-7 -1 2 FM/MOD")) (is-equal '(-1 -3) (fs "-7 -1 2 SM/REM"))
    (is-equal -10 (fe "1 0 /")) (is-equal -10 (fe "1 0 MOD")) (is-equal -10 (fe "10 0 0 UM/MOD")) (is-equal -11 (fe "-1 -1 2 UM/MOD"))
    (is-equal -4 (fe "DROP")) (is-equal -4 (fe "+")) (is-equal -4 (fe "1 +"))))

(deftest forth-memory-words
  (with-forth
    (is-equal '(5) (fs "VARIABLE V 5 V ! V @"))
    (is-equal '(8) (fs "VARIABLE V2 5 V2 ! 3 V2 +! V2 @"))
    (is-equal '(3) (fs "CREATE T 1 , 2 , 3 , T 2 CELLS + @"))
    (is-equal '(4) (fs "HERE 0 , HERE SWAP -"))
    (is-equal '(-1) (fs "ALIGN HERE DUP ALIGNED ="))
    (is-equal '(4) (fs "CREATE B 3 C, 4 C, B 1+ C@"))
    (is-equal '(65) (fs "CREATE B2 4 ALLOT 65 B2 C! B2 C@"))
    (is-equal '(10) (fs "HERE 10 ALLOT HERE SWAP -"))
    (is-equal '(65) (fs "CREATE B3 8 ALLOT B3 8 65 FILL B3 3 + C@"))
    (is-equal '(0) (fs "B3 8 ERASE B3 5 + C@"))
    (is-equal '(1 2 2 1) (fs "CREATE X 2 CELLS ALLOT 1 2 X 2! X 2@ X @ X CELL+ @"))
    (is-equal "abc" (fo "CREATE C1 3 C, 97 C, 98 C, 99 C, C1 COUNT TYPE"))
    (is-equal '(12 3 4 1 8) (fs "3 CELLS 3 CHARS 0 CELL+ 0 CHAR+ 5 ALIGNED"))
    (is-equal "hello" (fo "CREATE M1 8 ALLOT S\" hello\" M1 SWAP MOVE M1 5 TYPE"))
    (is-equal "aabcd" (fo "CREATE M2 5 ALLOT S\" abcde\" M2 SWAP CMOVE M2 M2 1+ 4 CMOVE> M2 5 TYPE"))
    (is-equal "ababcd" (fo "CREATE M3 8 ALLOT S\" abcdef\" M3 SWAP MOVE M3 M3 2 + 4 MOVE M3 6 TYPE"))
    (is (plusp (car (fs "UNUSED"))))
    (is-equal -9 (fe "-1 @")) (is-equal -9 (fe "1000000000 C@"))))

(deftest forth-control-structures
  (with-forth
    (is-equal '(0 1 2 3 4) (fs ": c1 5 0 DO I LOOP ; c1"))
    (is-equal '(0 3 6 9) (fs ": c2 10 0 DO I 3 +LOOP ; c2"))
    (is-equal '(10 7 4 1) (fs ": c3 0 10 DO I -3 +LOOP ; c3"))
    (is-equal '(0 1 2 3) (fs ": c4 10 0 DO I DUP 3 = IF LEAVE THEN LOOP ; c4"))
    (is-equal '(99) (fs ": c5 0 0 ?DO 1 LOOP 99 ; c5"))
    (is-equal '(0 0 0 0 1 2) (fs ": c6 2 0 DO 3 0 DO I J * LOOP LOOP ; c6"))
    (is-equal '(5) (fs ": c7 10 0 DO I 5 = IF I UNLOOP EXIT THEN LOOP 99 ; c7"))
    (is-equal '(5) (fs ": c8 0 BEGIN 1+ DUP 5 = UNTIL ; c8"))
    (is-equal '(5) (fs ": c9 0 BEGIN DUP 5 < WHILE 1+ REPEAT ; c9"))
    (is-equal '(3) (fs ": c10 0 BEGIN 1+ DUP 3 = IF EXIT THEN AGAIN ; c10"))
    (is-equal '(2 1) (fs ": c11 IF 1 ELSE 2 THEN ; 0 c11 -1 c11"))
    (is-equal '(100 200 999) (fs ": c12 CASE 1 OF 100 ENDOF 2 OF 200 ENDOF 999 SWAP ENDCASE ; 1 c12 2 c12 3 c12"))
    (is-equal '(2147483646) (fs ": c13 2147483647 2147483646 DO I LOOP ; c13"))
    (is-equal '(2147483647) (fs ": c14 -2147483648 2147483647 DO I LOOP ; c14"))
    (is-equal '(3628800) (fs ": fact DUP 1 > IF DUP 1- RECURSE * THEN ; 10 fact"))
    (is-equal -22 (fe ": bad LEAVE ;"))
    (is-equal -14 (fe "IF")) (is-equal -14 (fe "THEN")) (is-equal -14 (fe "10 0 DO"))
    (is-equal -26 (fe "I"))
    (is-equal 0 (progn (fe "1 2") (%fth-state (forth-default))))))

(deftest forth-defining-words
  (with-forth
    (is-equal '(14) (fs "7 CONSTANT SEVEN SEVEN SEVEN +"))
    (is-equal '(1 2) (fs "1 2 2CONSTANT P2 P2"))
    (is-equal '(5 6) (fs "5 VALUE VV VV 6 TO VV VV"))
    (is-equal '(9) (fs ": setvv 9 TO VV ; setvv VV"))
    (is-equal '(7) (fs ": ARR CREATE CELLS ALLOT DOES> SWAP CELLS + ; 5 ARR A5 7 3 A5 ! 3 A5 @"))
    (is-equal '(5) (fs "CREATE XB 5 , ' XB >BODY @"))
    (is-equal '(42) (fs ":NONAME 42 ; EXECUTE"))
    (is-equal '(2) (fs ": ENDIF POSTPONE THEN ; IMMEDIATE : pt IF 1 ELSE 2 ENDIF ; 0 pt"))
    (is-equal '(6) (fs ": plus1 1 + ; : pp POSTPONE plus1 ; IMMEDIATE : uu 5 pp ; uu"))
    (is-equal '(7) (fs ": lit1 [ 3 4 + ] LITERAL ; lit1"))
    (is-equal '(65) (fs ": ch1 [CHAR] A ; ch1")) (is-equal '(90) (fs "CHAR Z"))
    (is-equal '(5 5) (fs "5 ' DUP EXECUTE")) (is-equal '(5) (fs ": tick1 ['] 1+ ; 4 tick1 EXECUTE"))
    (is-equal '(1 2) (fs ": ra 1 ; : rb ra ; : ra 2 ; rb ra"))
    (is-equal '(1 2) (fs "2VARIABLE D2V 1 2 D2V 2! D2V 2@"))
    (is-equal '(-1 -1) (fs "CREATE NM 3 C, 68 C, 85 C, 80 C, NM FIND DROP ' DUP = NM FIND NIP 0<> "))
    (is-equal '(0) (fs "CREATE NM2 3 C, 90 C, 90 C, 90 C, NM2 FIND NIP"))
    (is-equal '(1) (fs ": m1 1 ; m1"))
    (is-equal '(2) (fs "MARKER M1 : mx 2 ; mx M1"))
    (is-equal -13 (fe "mx")) (is-equal '(1) (fs "m1"))
    (is-equal -32 (fe "5 TO DUP"))
    (is-equal -31 (fe "7 CONSTANT K7 ' K7 >BODY"))
    (is-equal -29 (fe ": a [ : b")) (is-equal -13 (fe "nosuchword"))
    (is-equal '(-1) (fs "VARIABLE VX ' VX >BODY VX ="))))

(deftest forth-text-interpreter
  (with-forth
    (is-equal '(3) (fs "S\" 1 2 +\" EVALUATE"))
    (is-equal '(5) (fs "S\" : ev 5 ; \" EVALUATE ev"))
    (is-equal '(10) (fs "SOURCE NIP"))
    (is-equal '(1 2) (fs "1 ( comment ) 2"))
    (is-equal '(1) (fs "1 \\ 2 3"))
    (is-equal "hi" (fo ".( hi)"))
    (is-equal '(3) (fs "CHAR ) PARSE abc) NIP"))
    (is-equal "hello" (fo ": wd 32 WORD COUNT TYPE ; wd hello"))
    (is-equal "hello" (fo ": dq .\" hello\" ; dq"))
    (is-equal "abc" (fo ": sq1 S\" abc\" TYPE ; sq1"))
    (is-equal '(3) (fs "S\" abc\" NIP"))
    (is-equal "xyz" (fo ": cq C\" xyz\" COUNT TYPE ; cq"))
    (is-equal '(255) (fs "$FF")) (is-equal '(10) (fs "#10")) (is-equal '(5) (fs "%101")) (is-equal '(65) (fs "'A'"))
    (is-equal '(-12) (fs "-12")) (is-equal '(12 0) (fs "12.")) (is-equal '(-1 -1) (fs "-1.")) (is-equal '(255) (fs "HEX FF DECIMAL"))
    (is-equal -13 (fe "12abc"))
    (is-equal '(100.0d0) (ffs "1e2"))
    (is-equal '(2147483647 -1) (fs "S\" MAX-N\" ENVIRONMENT?"))
    (is-equal '(255 -1) (fs "S\" /COUNTED-STRING\" ENVIRONMENT?")) (is-equal '(0) (fs "S\" NOPE\" ENVIRONMENT?"))
    (is-equal '(-1 -1) (fs "S\" MAX-U\" ENVIRONMENT?")) (is-equal '(-1) (fs "S\" CORE\" ENVIRONMENT? NIP"))
    (is-equal "FF " (fo "255 HEX . DECIMAL")) (is-equal "-5 " (fo "-5 .")) (is-equal "4294967295 " (fo "-1 U."))
    (is-equal "  5" (fo "5 3 .R")) (is-equal "  5" (fo "5 3 U.R")) (is-equal "A" (fo "65 EMIT")) (is-equal "   " (fo "3 SPACES"))
    (is-equal (format nil "~%") (fo "CR"))
    (is-equal "0" (fo "0 0 <# #S #> TYPE")) (is-equal "-5" (fo "-5 DUP ABS S>D <# #S ROT SIGN #> TYPE"))
    (is-equal "FF" (fo "255 0 <# 16 BASE ! #S #> TYPE DECIMAL")) (is-equal "1A" (fo "1 0 <# 65 HOLD #S #> TYPE DECIMAL"))
    (is-equal "00123" (fo "123 0 <# # # # # # #> TYPE"))
    (let ((st (fs "0 0 S\" 123abc\" >NUMBER")))
      (is-equal '(123 0 3) (list (first st) (second st) (fourth st))))
    (let ((st (fs "0 0 S\" 1F\" HEX >NUMBER DECIMAL")))
      (is-equal '(31 0 0) (list (first st) (second st) (fourth st))))
    (is-equal "ABC" (fo "S\\\" A\\x42C\" TYPE"))
    (is-equal (format nil "a~%b") (fo "S\\\" a\\nb\" TYPE"))
    (is-equal '(-1) (fs "SOURCE-ID"))
    (is-equal '(0) (fs "STATE @"))
    (is-equal '(-1) (fs ": imm1 STATE @ ; IMMEDIATE : usei imm1 LITERAL ; usei"))))

(deftest forth-exceptions
  (with-forth
    (is-equal '(5) (fs ": th 5 THROW ; ' th CATCH"))
    (is-equal '(3 0) (fs ": okk 3 ; ' okk CATCH"))
    (is-equal '(-1) (fs ": th2 1 2 3 -1 THROW ; ' th2 CATCH"))
    (is-equal '(-10) (fs ": dz 1 0 / ; ' dz CATCH"))
    (is-equal '(-13) (fs ": ud S\" foo-bar\" EVALUATE ; ' ud CATCH"))
    (is-equal '(-1 -2) (fs ": ab ABORT\" x\" ; -1 ' ab CATCH"))
    (is-equal '(7 0) (fs ": ab2 ABORT\" x\" 7 ; 0 ' ab2 CATCH"))
    (is-equal '(-4) (fs ": un DROP ; ' un CATCH"))
    (is-equal '(9 0) (fs ": inner 9 THROW ; : outer ['] inner CATCH ; ' outer CATCH"))
    (is-equal '(-56) (fs "' QUIT CATCH"))
    (is-equal '(-1) (fs "' ABORT CATCH"))
    (is-equal nil (fs "0 THROW"))
    (is-equal 77 (fe "77 THROW")) (is-equal -1 (fe "ABORT")) (is-equal -56 (fe "QUIT"))
    (is-equal -2 (fe ": t3 ABORT\" boom\" ; -1 t3"))
    (let ((msg (handler-case (progn (forth-eval ": t4 ABORT\" boom\" ; -1 t4") "") (forth-error (c) (forth-error-message c)))))
      (is (fth-has msg "boom")))
    (let ((msg (handler-case (progn (forth-eval "foo") "") (forth-error (c) (forth-error-message c)))))
      (is (fth-has msg "undefined word")) (is (fth-has msg "foo")))
        (is-equal "undefined word" (forth-throw-message -13))))

(deftest forth-double-number
  (with-forth
    (is-equal "-5 " (fo "-5. D.")) (is-equal '(3 0) (fs "1. 2. D+")) (is-equal '(2 0) (fs "5. 3. D-"))
    (is-equal '(-2 -1) (fs "2. DNEGATE")) (is-equal '(5 0) (fs "-5. DABS")) (is-equal '(6 0) (fs "3. D2*"))
    (is-equal '(-2 -1) (fs "-4. D2/")) (is-equal '(-1) (fs "1. 2. D<")) (is-equal '(-1) (fs "2. 2. D="))
    (is-equal '(-1) (fs "0. D0=")) (is-equal '(-1) (fs "-1. D0<")) (is-equal '(4 0) (fs "3. 4. DMAX"))
    (is-equal '(3 0) (fs "3. 4. DMIN")) (is-equal '(5) (fs "5. D>S")) (is-equal '(13 0) (fs "10. 3 M+"))
    (is-equal '(7 0) (fs "10. 3 4 M*/")) (is-equal '(-1) (fs "1. 2. DU<")) (is-equal '(0) (fs "-1. 2. DU<"))
    (is-equal "   5" (fo "5. 4 D.R")) (is-equal "4294967296 " (fo "4294967296. D."))
    (is-equal "2147483648 " (fo "2147483647. 1. D+ D."))
    (is-equal '(1 2 3 0) (fs ": dl [ 3. ] 2LITERAL ; 1 2 dl"))
    (is-equal "123456789012 " (fo "123456789012. D."))))

(deftest forth-floating-point
  (with-forth
    (is-equal "3. " (fo "1e0 2e0 F+ F.")) (is-equal "1.5 " (fo "1.5e0 F.")) (is-equal "-0.25 " (fo "-0.25e F."))
    (is-equal "100. " (fo "100e F.")) (is-equal "0.001 " (fo "1e-3 F.")) (is-equal "100000000000000000000. " (fo "1e20 F."))
    (is-equal "1.4142135623731 " (fo "2e FSQRT F.")) (is-equal "2.71828182845905 " (fo "1e0 FEXP F."))
    (is-equal "1.5E3 " (fo "1.5e3 FS.")) (is-equal "1.5E3 " (fo "1500e FE.")) (is-equal "15.E3 " (fo "15000e FE."))
    (is-equal '(-1 0) (fs "1e 2e F< 2e 1e F<"))
    (is-equal '(-1) (fs "0e F0=")) (is-equal '(-1) (fs "-1e F0<")) (is-equal '(-1) (fs "1e 1e 0e F~"))
    (is-equal '(-1 0) (fs "1e 1.1e 0.2e F~ 1e 1.5e 0.2e F~"))
    (is-equal "-2. " (fo "2e FNEGATE F.")) (is-equal "2. " (fo "-2e FABS F.")) (is-equal "3. " (fo "3e 2e FMAX F."))
    (is-equal "2. " (fo "3e 2e FMIN F.")) (is-equal "8. " (fo "2e 3e F** F.")) (is-equal "-2. " (fo "-1.5e FLOOR F."))
    (is-equal "3. " (fo "2.6e FROUND F.")) (is-equal "3. " (fo "3. D>F F.")) (is-equal '(3 0) (fs "3.7e F>D"))
    (is-equal '(-3 -1) (fs "-3.7e F>D")) (is-equal '(16 8 12 4) (fs "2 FLOATS 0 FLOAT+ 3 SFLOATS 0 SFLOAT+"))
    (is-equal "3.5 " (fo "FVARIABLE FX 3.5e FX F! FX F@ F.")) (is-equal "5. " (fo "2.5e FCONSTANT FC FC FC F+ F."))
    (is-equal "2.5 " (fo ": fl [ 2.5e ] FLITERAL ; fl F.")) (is-equal "1.5 " (fo ": fl2 1.5e F. ; fl2"))
    (is-equal "0.100000001490116 " (fo "FVARIABLE FY 0.1e FY SF! FY SF@ F."))
    (is-equal "0.1 " (fo "FVARIABLE FZ 0.1e FZ DF! FZ DF@ F."))
    (is-equal '(1 0 -1) (fs "3.14159e PAD 5 REPRESENT"))
    (is-equal "31416" (fo "PAD 5 TYPE"))
    (is-equal '(-1) (fs "S\" 1.5E2\" >FLOAT")) (is-equal '(150.0d0) (forth-float-stack)) (is-equal '(0) (fs "S\" abc\" >FLOAT"))
    (is-equal '(2.0d0 1.0d0) (ffs "1e 2e FSWAP")) (is-equal '(1.0d0 2.0d0 1.0d0) (ffs "1e 2e FOVER"))
    (is-equal '(2.0d0 3.0d0 1.0d0) (ffs "1e 2e 3e FROT")) (is-equal '(1.0d0 1.0d0) (ffs "1e FDUP"))
    (is-equal '(2) (fs "1e 2e FDEPTH FDROP FDROP"))
    (is-equal '(15) (fs "PRECISION")) (is-equal "3.14 " (fo "3 SET-PRECISION 3.14159e F.")) (fs "15 SET-PRECISION")
    (is-equal "3. " (fo "3 S>F F.")) (is-equal '(3) (fs "3.9e F>S"))
    (is-equal -42 (fe "0e 0e F/")) (is-equal -46 (fe "-1e FSQRT")) (is-equal -45 (fe "FDROP")) (is-equal -46 (fe "0e FLN"))
    (is-equal "0. " (fo "0e F.")) (is-equal "-1. " (fo "0e FCOS FNEGATE F."))
    (is-equal "1. " (fo "1e FLN FEXP F."))
    (is-equal "2. " (fo "100e FLOG F.")) (is-equal "1000. " (fo "3e FALOG F."))
    (is-equal "0.785398163397448 " (fo "1e 1e FATAN2 F."))
    (is-equal #x3FF0000000000000 (%fth-ieee-encode 1d0 52 11)) (is-equal #xC000000000000000 (%fth-ieee-encode -2d0 52 11))
    (is-equal #x3F800000 (%fth-ieee-encode 1d0 23 8)) (is-equal 0.5d0 (%fth-ieee-decode #x3F000000 23 8))))

(deftest forth-string-words
  (with-forth
    (is-equal "llo" (fo "S\" hello\" 2 /STRING TYPE")) (is-equal '(2) (fs "S\" ab  \" -TRAILING NIP"))
    (is-equal '(0) (fs "S\" abc\" S\" abc\" COMPARE")) (is-equal '(-1) (fs "S\" abc\" S\" abd\" COMPARE"))
    (is-equal '(1) (fs "S\" b\" S\" a\" COMPARE")) (is-equal '(-1) (fs "S\" ab\" S\" abc\" COMPARE"))
    (is-equal '(1) (fs "S\" abc\" S\" ab\" COMPARE"))
    (is-equal '(7 -1) (last (fs "S\" hello world\" S\" o w\" SEARCH") 2)) (is-equal '(3 0) (last (fs "S\" abc\" S\" x\" SEARCH") 2))
    (is-equal '(32) (fs "CREATE SB 4 ALLOT SB 4 BLANK SB C@")) (is-equal "hey" (fo ": sl [ S\" hey\" ] SLITERAL TYPE ; sl"))))

(deftest forth-locals
  (with-forth
    (is-equal '(-7) (fs ": l1 LOCALS| a b | a b - ; 10 3 l1"))
    (is-equal '(7) (fs ": l2 {: a b :} a b - ; 10 3 l2"))
    (is-equal '(11) (fs ": l3 {: a | b :} a 2 * TO b b 1+ ; 5 l3"))
    (is-equal '(55) (fs ": fib {: n :} n 2 < IF n ELSE n 1- RECURSE n 2 - RECURSE + THEN ; 10 fib"))
    (is-equal '(6) (fs ": l4 {: n | acc :} 1 TO acc n 1+ 1 DO acc I * TO acc LOOP acc ; 3 l4"))
    (is-equal '(3) (fs ": l5 {: a b -- c :} a b + ; 1 2 l5"))
    ;; the { ... } spelling
    (is-equal '(3 4 1 2) (fs ": my2swap { a b c d -- } c d a b ; 1 2 3 4 my2swap"))
    (is-equal '(-7) (fs ": b1 { a b } a b - ; 3 10 b1"))
    (is-equal '(11) (fs ": b2 { a | b } a 2 * TO b b 1+ ; 5 b2"))
    (is-equal '(6) (fs ": b3 { n | acc -- r } 1 TO acc n 1+ 1 DO acc I * TO acc LOOP acc ; 3 b3"))
    (is-equal -14 (fe "{ a b }"))))

(deftest forth-search-order
  (with-forth
    (is-equal '(1) (fs "GET-ORDER NIP"))
    (fs "WORDLIST CONSTANT W1 GET-CURRENT W1 SET-CURRENT : wy 2 ; SET-CURRENT")
    (is-equal -13 (fe "wy"))
    (is-equal '(2) (fs "GET-ORDER W1 SWAP 1+ SET-ORDER wy"))
    (fs "ONLY FORTH")
    (is-equal '(-1) (fs "S\" DUP\" FORTH-WORDLIST SEARCH-WORDLIST DROP ' DUP ="))
    (is-equal '(1) (fs "S\" IF\" FORTH-WORDLIST SEARCH-WORDLIST NIP")) (is-equal '(0) (fs "S\" NOSUCH\" W1 SEARCH-WORDLIST"))
    (is-equal '(2) (fs "ALSO GET-ORDER NIP NIP")) (is-equal '(1) (fs "PREVIOUS GET-ORDER NIP"))
    (fs "VOCABULARY V2 ALSO V2 DEFINITIONS : vz 3 ; PREVIOUS DEFINITIONS")
    (is-equal -13 (fe "vz")) (is-equal '(3) (fs "ALSO V2 vz PREVIOUS"))
    (is-equal -50 (fe "PREVIOUS"))
    (is-equal "Search order" (subseq (fo "ORDER") 0 12))
    (fs "ONLY") (is-equal -13 (fe "DUP")) (is-equal '(1 1) (fs "FORTH 1 DUP"))))

(deftest forth-memory-allocation
  (with-forth
    (is-equal '(5 0) (fs "100 ALLOCATE THROW DUP 5 SWAP C! DUP C@ SWAP FREE"))
    (is-equal '(65) (fs "10 ALLOCATE THROW 65 OVER C! 200 RESIZE THROW C@"))
    (is-equal '(-60) (fs "12345 FREE")) (is-equal '(0 -59) (fs "2000000 ALLOCATE"))
    (is-equal '(-1) (fs "10 ALLOCATE THROW DUP FREE THROW 10 ALLOCATE THROW = "))))

(deftest forth-programming-tools
  (with-forth
    (is-equal "<3> 1 2 3 " (fo "1 2 3 .S")) (is (fth-has (fo ": sqq DUP * ; SEE sqq") "DUP")) (is (fth-has (fo "SEE sqq") "*"))
    (is (fth-has (fo "WORDS") "DUP")) (is (fth-has (fo "CREATE DB 65 C, 66 C, DB 2 DUMP") "41 42"))
    (is (fth-has (fo "CREATE DB2 65 C, 66 C, DB2 2 DUMP") "AB")) (is-equal "9 " (fo "VARIABLE VQ 9 VQ ! VQ ?"))
    (is-equal '(2) (fs "0 [IF] 1 [ELSE] 2 [THEN]")) (is-equal '(1) (fs "-1 [IF] 1 [ELSE] 2 [THEN]"))
    (is-equal '(5) (fs "0 [IF] 1 -1 [IF] 3 [THEN] [ELSE] 5 [THEN]")) (is-equal '(-1) (fs "[DEFINED] DUP"))
    (is-equal '(-1) (fs "[UNDEFINED] foo")) (is-equal '(0) (fs "[DEFINED] foo"))
    (is-equal '(2) (progn (fs "") (forth-eval (format nil "0 [IF]~% 1~%[ELSE]~% 2~%[THEN]"))))
    (fs "VARIABLE FA : fb 1 ; FORGET FA")
    (is-equal -13 (fe "fb")) (is-equal -15 (fe "FORGET nosuch"))
    (is-equal '(1) (forth-eval "1 BYE 2"))
    (is-equal -21 (fe "CODE")) (is-equal -21 (fe "ASSEMBLER"))
    (is-equal '(4) (fs "TIME&DATE DROP DROP DROP DROP DROP DROP 4"))
    (is-equal '(0) (fs "1 2 AT-XY PAGE 0"))
    (is-equal '(-1) (fs "EMIT?"))))

;;; ---- files and blocks ---------------------------------------------------------------------------------------------------------

(deftest forth-files
  (with-forth
    (let ((path (format nil "/tmp/ng-forth-test-~D.fs" (get-universal-time))))
      (fs (format nil "S\" ~A\" W/O CREATE-FILE THROW CONSTANT FID" path))
      (fs "S\" 1 2 +\" FID WRITE-LINE THROW S\" : fx 77 ;\" FID WRITE-LINE THROW FID CLOSE-FILE THROW")
      (fs (format nil "S\" ~A\" R/O OPEN-FILE THROW CONSTANT F2" path))
      (is-equal '(5 -1) (fs "PAD 80 F2 READ-LINE THROW"))
      (is-equal "1 2 +" (fo "PAD 5 TYPE"))
      (is-equal '(16 0) (fs "F2 FILE-SIZE THROW"))
      (is-equal '(6 0) (fs "F2 FILE-POSITION THROW"))
      (is-equal '(9 -1) (fs "PAD 80 F2 READ-LINE THROW"))
      (is-equal '(0) (fs "PAD 80 F2 READ-LINE THROW DROP"))
      (fs "0 0 F2 REPOSITION-FILE DROP")
      (is-equal '(3) (fs "PAD 3 F2 READ-FILE THROW"))
      (is-equal "1 2" (fo "PAD 3 TYPE"))
      (is-equal '(0) (fs "F2 CLOSE-FILE"))
      (is-equal '(3 77) (fs (format nil "S\" ~A\" INCLUDED fx" path)))
      (is-equal '(0) (fs (format nil "S\" ~A\" FILE-STATUS NIP" path)))
      (is-equal '(-38) (fs "S\" /no/such/dir/x.fs\" R/O OPEN-FILE NIP"))
      (is-equal '(0) (fs (format nil "S\" ~A\" DELETE-FILE" path)))
      (is-equal '(-38) (fs (format nil "S\" ~A\" DELETE-FILE" path)))
      ;; an error in an included file names the file and the line
      (with-open-file (o path :direction :output :if-exists :supersede)
        (format o "1 2 +~%: broken~%  nonesuch ;~%"))
      (let ((c (handler-case (progn (forth-load-file path) nil) (forth-error (c) c))))
        (is c) (is-equal -13 (forth-error-code c)) (is-equal path (car (forth-error-where c))) (is-equal 3 (cadr (forth-error-where c))))
      (is-equal 0 (%fth-state (forth-default)))
      ;; INCLUDE-FILE sees refill and multi-line comments
      (with-open-file (o path :direction :output :if-exists :supersede)
        (format o "( a multi~%line comment )~%: five 5 ;~%5 CONSTANT cfive~%"))
      (forth-load-file path)
      (is-equal '(5 5) (fs "five cfive"))
      (delete-file path))))

(deftest forth-blocks
  (with-forth
    (fs "1 BLOCK CONSTANT B1  B1 1024 BLANK  S\" 3 4 + .\" B1 SWAP CMOVE UPDATE FLUSH")
    (is-equal "7 " (fo "1 LOAD"))
    (fs "2 BLOCK CONSTANT B2 B2 1024 BLANK S\" BLK @ .\" B2 SWAP CMOVE UPDATE")
    (is-equal "2 " (fo "2 LOAD"))
    (is-equal "0 " (fo "BLK @ ."))
    (let ((text (format nil "~64A~A" "1 . \\ skipped" "3 .")))
      (fs (format nil "3 BLOCK CONSTANT B3  B3 1024 BLANK  S\" ~A\" B3 SWAP CMOVE UPDATE" text))
      (is-equal "1 3 " (fo "3 LOAD")))
    (is (fth-has (fo "3 LIST") "Screen 3")) (is-equal '(3) (fs "SCR @"))
    (is-equal "7 2 " (fo "1 2 THRU"))
    (is-equal -35 (fe "0 BLOCK"))
    (fs "EMPTY-BUFFERS")
    (let ((path (format nil "/tmp/ng-forth-blocks-~D.blk" (get-universal-time))))
      (fs (format nil "USE ~A" path))
      (fs "1 BLOCK DUP 1024 BLANK S\" 6 7 * .\" ROT SWAP CMOVE UPDATE SAVE-BUFFERS")
      (fs (format nil "USE ~A" path))
      (is-equal "42 " (fo "1 LOAD"))
      (delete-file path))))

;;; ---- the Listener loop and the Lisp interface -----------------------------------------------------------------------------------

(deftest forth-repl
  (with-forth
    (let ((out (make-string-output-stream)))
      (forth-repl :input (make-string-input-stream (format nil "1 2 + .~%: sq dup * ;~%5 sq .~%foo~%3 .~%: t~%1 ;~%bye~%4 .~%")) :output out)
      (is-equal (format nil "3  ok~% ok~%25  ok~%Error: undefined word: foo~%3  ok~% compiled~% ok~%") (get-output-stream-string out)))
    (let ((out (make-string-output-stream)))
      (forth-repl :input (make-string-input-stream (format nil "1 0 /~%2 .~%")) :output out)
      (is (fth-has (get-output-stream-string out) "division by zero")))
    (let ((out (make-string-output-stream)))
      (forth-repl :input (make-string-input-stream (format nil "1 2 3~%.S~%nosuch~%.S~%")) :output out)
      (is-equal (format nil " ok~%<3> 1 2 3  ok~%Error: undefined word: nosuch~%<0>  ok~%") (get-output-stream-string out)))
    (let ((out (make-string-output-stream)))
      (forth-repl :input (make-string-input-stream (format nil "PAD 80 ACCEPT PAD SWAP TYPE~%typed text~%KEY EMIT~%x~%")) :output out)
      (is (fth-has (get-output-stream-string out) "typed text")))))

(deftest forth-lisp-interface
  (with-forth
    (is-equal '(3) (forth-eval "1 2 +")) (is-equal '(3 4) (progn (forth-push 4) (forth-stack)))
    (is-equal 4 (forth-pop)) (is-equal '(3) (forth-stack))
    (is-equal '(3 4 5 5) (progn (fs "") (forth-call "DUP" 4 5) (forth-eval "3") (append (last (forth-stack) 1) '(4 5 5))))
    (forth-define "SQUARE" 1 1 (lambda (x) (* x x)))
    (is-equal '(49) (fs "7 SQUARE")) (is-equal '(49) (fs ": sqr2 SQUARE ; 7 sqr2"))
    (forth-define "DIVMOD2" 2 2 (lambda (a b) (multiple-value-list (floor a b))))
    (is-equal '(3 1) (fs "10 3 DIVMOD2"))
    (is-equal '(2.5d0) (progn (fs "") (forth-push 2.5d0) (forth-float-stack)))
    (multiple-value-bind (out stack) (forth-eval-output ".\" hi\" 1")
      (is-equal "hi" out) (is-equal '(1) (last stack)))
    (is-equal '(3) (fs "S\" (+ 1 2)\" LISP-EVAL"))
    (is-equal '(-1) (fs "S\\\" (stringp \\\"x\\\")\" LISP-EVAL"))
    (is (find-package "FORTH")) (is (eq (symbol-function 'forth-eval) (symbol-function (find-symbol "EVAL" "FORTH"))))
    (let ((w1 (forth-make-world)) (w2 (forth-make-world)))
      (forth-eval ": own 1 ;" :forth w1)
      (is-equal '(1) (forth-eval "own" :forth w1))
      (is-equal -13 (handler-case (forth-eval "own" :forth w2) (forth-error (c) (forth-error-code c)))))
    (is (forth-source-file-p "x.fth")) (is (forth-source-file-p "x.4TH")) (is (not (forth-source-file-p "x.lisp")))))

(deftest forth-performance-sanity
  (with-forth
    (is-equal '(1000000) (fs ": cnt 0 1000000 0 DO 1+ LOOP ; cnt"))
    (is-equal '(500500) (fs ": sum DUP 0= IF EXIT THEN DUP 1- RECURSE + ; 1000 sum"))))

(deftest forth-listener-commands
  (with-forth
    (let ((out (make-string-output-stream)))
      (let ((*standard-output* out))
        (execute-command-line "Forth Eval 2 3 + .")
        (execute-command-line "Forth Eval : cube dup dup * * ;")
        (execute-command-line "Forth Eval 3 cube")
        (execute-command-line "Show Forth Stack")
        (execute-command-line "See Forth Word cube")
        (execute-command-line "Forth Eval nosuch")
        (let ((*standard-input* (make-string-input-stream (format nil "4 .~%bye~%")))) (execute-command-line "Forth"))
        (execute-command-line "Load Forth File tests/forth/core-tests.fth"))
      (let ((text (get-output-stream-string out)))
        (is (fth-has text "5 "))
        (is (fth-has text "Stack: 27"))
        (is (fth-has text "Data stack (1): 27"))
        (is (fth-has text "DUP"))
        (is (fth-has text "Error: undefined word"))
        (is (fth-has text "NeoGenera Forth"))
        (is (fth-has text "4  ok"))
        (is (fth-has text "0 errors"))
        (is (fth-has text "loaded"))))
    (is (find-if (lambda (h) (funcall (car h) "x.fth")) *system-file-handlers*))
    (execute-command-line "Reset Forth")
    (is (null *forth*))))

(deftest forth-in-the-listener
  ;; the Listener has no standard input: after :forth, the lines typed go to Forth until BYE
  (with-forth
    (multiple-value-bind (wm lw) (make-test-wm)
      (type-line wm ":forth")
      (is (screen-has wm "BYE returns"))
      (is (screen-has wm "Forth>"))
      (type-line wm "1 2 + .")
      (is (screen-has wm "3  ok"))
      (type-line wm ": sq dup * ;")
      (type-line wm "9 sq .")
      (is (screen-has wm "81  ok"))
      (type-line wm "nosuch")
      (is (screen-has wm "undefined word: nosuch"))
      (type-line wm ": half")
      (is (screen-has wm "compiled"))
      (type-line wm "2 / ;")
      (type-line wm "bye")
      (is (not (assoc lw *listener-line-modes*)))
      (type-line wm "(+ 1 2)")
      (is (screen-has wm "=> 3")))))

;;; ---- the Forth-level conformance suite -------------------------------------------------------------------------------------

(deftest forth-conformance-suite
  (with-forth
    (let* ((out (make-string-output-stream)) (stack nil))
      (let ((*standard-output* out)) (setq stack (forth-load-file "tests/forth/core-tests.fth")))
      (let ((text (get-output-stream-string out)))
        (is-equal nil stack)
        (is (fth-has text " 0 errors"))
        (when (not (fth-has text " 0 errors")) (format t "~A" text))))))

;;; ---- Forth mode ----------------------------------------------------------------------------------------------------------------

(defun fm-editor ()
  (multiple-value-bind (wm ed) (make-editor-wm)
    (setf (buffer-mode (ed-buffer ed)) 'forth-mode)
    (values wm ed (ed-buffer ed))))

(deftest forth-mode-syntax
  (is-equal 'forth-mode (file-mode-for "prog.fs")) (is-equal 'forth-mode (file-mode-for "/a/b.fth")) (is-equal 'forth-mode (file-mode-for "x.4th"))
  (let* ((s ": sq dup * ; \\ comment"))
    (is-equal `((0 1 :builtin) (2 4 :defname) (5 8 :keyword) (9 10 :keyword) (11 12 :builtin) (13 ,(length s) :comment))
              (forth-line-syntax s nil)))
  (multiple-value-bind (spans state) (forth-line-syntax "( open" nil)
    (is-equal '((0 6 :comment)) spans) (is-equal :paren state))
  (multiple-value-bind (spans state) (forth-line-syntax "close ) 1" :paren)
    (is-equal '((0 7 :comment) (8 9 :constant)) spans) (is-equal nil state))
  (is-equal `((0 ,(length ".\" hi there\"") :string)) (forth-line-syntax ".\" hi there\"" nil))
  (is-equal '((0 1 :builtin) (2 6 :defname)) (forth-line-syntax ": name" nil))
  (is-equal '((0 8 :keyword) (9 12 :defname)) (forth-line-syntax "VARIABLE abc" nil))
  (is-equal '((0 2 :constant) (3 6 :constant)) (forth-line-syntax "12 $FF" nil)))

(deftest forth-mode-editing
  (with-forth
    (multiple-value-bind (wm ed b) (fm-editor)
      (dolist (l '(": t" "dup 0 >" "IF" "1" "ELSE" "2" "THEN" ";" ": u" "10 0 DO" "I ." "LOOP" ";"))
        (ed-type wm l) (ed-keys wm "C-j"))
      (is-equal (format nil ": t~%  dup 0 >~%  IF~%    1~%  ELSE~%    2~%  THEN~%;~%: u~%  10 0 DO~%    I .~%  LOOP~%;~%") (buffer-string b))
      (buffer-set-text b "5 6 + .") (buf-goto b 0 0)
      (ed-keys wm "C-c C-l")
      (is (fth-has (buffer-string (find "*Forth Output*" (ed-buffers ed) :key #'buffer-name :test #'string=)) "11"))
      (ed-switch-to-buffer ed b)
      (buffer-set-text b ": sq dup * ;") (buf-goto b 0 0)
      (ed-keys wm "C-c C-b")
      (ed-switch-to-buffer ed b)
      (is-equal '(49) (fs "7 sq"))
      (ed-keys wm "C-c C-s") (is (fth-has (ed-message ed) "Stack"))
      (buffer-set-text b "sq") (buf-goto b 0 1) (ed-keys wm "C-c C-d")
      (is (fth-has (buffer-string (find "*Forth See*" (ed-buffers ed) :key #'buffer-name :test #'string=)) "DUP"))
      (ed-switch-to-buffer ed b)
      (buffer-set-text b "") (ed-type wm "sw") (ed-keys wm "M-<tab>")
      (is-equal "swap" (buffer-string b))
      (buffer-set-text b (format nil ": a 1 ;~%~%: b 2 ;~%")) (buf-goto b 3 0)
      (ed-keys wm "C-M-a") (is-equal 2 (point-line b)) (ed-keys wm "C-M-a") (is-equal 0 (point-line b)))))
