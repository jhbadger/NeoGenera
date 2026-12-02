;;;; oberon-tests.lisp -- the Oberon Tool Kit: the lexer, parser and compiler (types, statements, procedures, records,
;;;; pointers, modules), the standard modules Texts, Files, Oberon, Math, the examples of Wirth's "Programming in
;;;; Oberon", compiling files, and the Listener commands.

(in-package :cl)

(defvar *ob-imports* "Texts, Oberon, Math" "The modules the test module Tst imports.")

(defparameter *ob-prelude*
  "VAR W: Texts.Writer;
   PROCEDURE Int(x: INTEGER); BEGIN Texts.WriteInt(W, x, 1); Texts.Write(W, \" \") END Int;
   PROCEDURE Str(s: ARRAY OF CHAR); BEGIN Texts.WriteString(W, s); Texts.Write(W, \" \") END Str;
   PROCEDURE Bool(b: BOOLEAN); BEGIN IF b THEN Texts.WriteString(W, \"T \") ELSE Texts.WriteString(W, \"F \") END END Bool;
   PROCEDURE Real(x: REAL); BEGIN Texts.WriteReal(W, x, 12); Texts.Write(W, \" \") END Real;
   PROCEDURE Ch(c: CHAR); BEGIN Texts.Write(W, c) END Ch;
   PROCEDURE Ln; BEGIN Texts.WriteLn(W) END Ln;
   PROCEDURE Hex(s: SET); VAR i: INTEGER; BEGIN FOR i := 0 TO 31 DO IF i IN s THEN Int(i) END END END Hex;
")

(defun ob-source (decls body)
  (format nil "MODULE Tst; IMPORT ~A;~%~A~A~%PROCEDURE Run*; BEGIN ~A; Texts.Append(Oberon.Log, W.buf) END Run;~%BEGIN Texts.OpenWriter(W) END Tst." *ob-imports* *ob-prelude* decls body))

(defun ob-errors (decls body)
  "The compile error messages of the test module."
  (let ((errs (nth-value 1 (oberon-compile-string (ob-source decls body)))))
    (mapcar #'oberon-error-message errs)))

(defun ob-run (decls body)
  "Compile and run the test module; what it wrote to Oberon.Log (or the compile errors, as a string)."
  (multiple-value-bind (names errors) (oberon-compile-string (ob-source decls body))
    (if errors
        (format nil "COMPILE ERROR: ~A" (%oberon-errors-string errors))
        (progn (oberon-free "Tst") (oberon-clear-log)
               (let ((*standard-output* (make-string-output-stream))) (oberon-call "Tst.Run"))
               (prog1 (oberon-log-string) names)))))

(defun ob-error (decls body)
  "The message of the run-time error the test module signals (or NIL)."
  (multiple-value-bind (names errors) (oberon-compile-string (ob-source decls body))
    (declare (ignore names))
    (when errors (error "compile errors: ~A" (%oberon-errors-string errors)))
    (oberon-free "Tst") (oberon-clear-log)
    (handler-case (let ((*standard-output* (make-string-output-stream))) (oberon-call "Tst.Run") nil)
      (oberon-runtime-error (e) (princ-to-string e)))))

(defun ob-has (text part) (and (%string-search part text 0) t))

(defun ob-module-out (source command)
  "Compile SOURCE (one or more modules), call COMMAND and return what was written to the log."
  (multiple-value-bind (names errors) (oberon-compile-string source)
    (declare (ignore names))
    (when errors (error "compile errors: ~A" (%oberon-errors-string errors)))
    (let ((m (oberon-split-name command))) (oberon-free m))
    (oberon-clear-log)
    (let ((*standard-output* (make-string-output-stream))) (oberon-call command))
    (oberon-log-string)))

(defun oberon-split-name (command) (subseq command 0 (position #\. command)))

(defun ob-example (name) (%read-file-string (format nil "examples/oberon/~A.Mod" name)))

(defun ob-example-out (names command)
  "Compile the example modules NAMES (files of examples/oberon), call COMMAND, return the log."
  (dolist (n names)
    (multiple-value-bind (ms errors) (oberon-compile-string (ob-example n))
      (declare (ignore ms))
      (when errors (error "example ~A has errors: ~A" n (%oberon-errors-string errors)))))
  (oberon-free (oberon-split-name command))
  (oberon-clear-log)
  (let ((*standard-output* (make-string-output-stream))) (oberon-call command))
  (oberon-log-string))

(defun ob-lines (text)
  "The non-empty lines of TEXT with runs of blanks reduced to one."
  (let ((acc nil))
    (dolist (l (%split-string text #\Newline) (nreverse acc))
      (let ((words (remove "" (%split-string l #\Space) :test #'string=)))
        (when words (push (%join-strings words " ") acc))))))

;;; ---- the lexer and the parser ----------------------------------------------------------------------------------------

(deftest oberon-lexer
  (let ((toks (oberon-tokenize "x := 10 + 0FFH; (* a (* nested *) comment *) \"it's\" 'q' 3.5E2 1.0D-1 0DX 7 .. 8 END end")))
    (is-equal '(:id :sym :int :sym :int :sym :str :str :real :real :char :int :sym :int :kw :id :eof) (mapcar #'otk-kind toks))
    (is-equal 255 (otk-value (nth 4 toks)))
    (is-equal "it's" (otk-value (nth 6 toks)))
    (is-equal 350d0 (otk-value (nth 8 toks)))
    (is-equal 13 (otk-value (nth 10 toks)))
    (is-equal :end (otk-value (nth 14 toks)))
    (is-equal "end" (otk-value (nth 15 toks))))
  ;; 1..5 is an integer, a range, an integer -- not a real
  (is-equal '(:int :sym :int) (mapcar #'otk-kind (butlast (oberon-tokenize "1..5"))))
  (is-equal -1 (otk-value (car (oberon-tokenize "0FFFFFFFFH"))))
  (is-equal -2147483648 (otk-value (car (oberon-tokenize "80000000H"))))
  (is-equal 65 (otk-value (car (oberon-tokenize "41X"))))
  (signals-error (oberon-tokenize "x := 'unterminated"))
  (signals-error (oberon-tokenize "(* never closed"))
  (signals-error (oberon-tokenize "99999999999"))
  (signals-error (oberon-tokenize "x := @")))

(deftest oberon-parser
  (multiple-value-bind (units errors) (oberon-parse "MODULE M; CONST N = 3; TYPE T = ARRAY N OF INTEGER; VAR a: T; PROCEDURE P*(x: INTEGER): INTEGER; BEGIN RETURN x END P; BEGIN a[0] := P(1) END M.")
    (is-equal nil errors)
    (is-equal :module (onode-kind (car units)))
    (is-equal "M" (car (onode-args (car units)))))
  ;; the end name must match
  (is (ob-has (princ-to-string (car (nth-value 1 (oberon-parse "MODULE M; END N.")))) "does not match"))
  ;; errors are collected: one per bad statement
  (let ((errors (nth-value 1 (oberon-parse "MODULE M; VAR x: INTEGER; BEGIN x := ; x := 1 + ; x := 2 END M."))))
    (is-equal 2 (length errors)))
  ;; DEFINITION is a unit too
  (is-equal :definition (onode-kind (car (oberon-parse "DEFINITION D; PROCEDURE P(x: INTEGER); END D."))))
  ;; the statement before RETURN may end in a semicolon, and an empty statement is allowed
  (is-equal nil (nth-value 1 (oberon-parse "MODULE M; PROCEDURE F(): INTEGER; BEGIN ; RETURN 1 END F; BEGIN ; ; END M."))))

;;; ---- numbers --------------------------------------------------------------------------------------------------------------

(deftest oberon-integers
  (is-equal "3 3 -4 1 " (ob-run "" "Int(15 DIV 4); Int(15 MOD 4); Int((-15) DIV 4); Int((-15) MOD 4)"))
  (is-equal "26 12 0 9 " (ob-run "" "Int(2*3+4*5); Int(15 DIV 4 * 4); Int(15 DIV (4*4)); Int(2+3*4-5)"))
  (is-equal "5 7 -2 " (ob-run "VAR a, b: INTEGER;" "a := 5; b := a; INC(b, 2); Int(a); Int(b); DEC(a, 7); Int(a)"))
  (is-equal "3 T F " (ob-run "" "Int(ABS(-3)); Bool(ODD(7)); Bool(ODD(-4))"))
  (is-equal "T " (ob-run "" "Bool(ODD(-3))"))
  ;; INTEGER wraps modulo 2^32, as on the RISC
  (is-equal "-2147483648 2147483647 " (ob-run "VAR m: INTEGER;" "m := 2147483647; Int(m + 1); m := -2147483647; Int(m - 2)"))
  (is-equal "-2 -2147483648 " (ob-run "" "Int(ASR(-8, 2)); Int(LSL(1, 31))"))
  (is-equal "1 -2147483648 " (ob-run "" "Int(ROR(2, 1)); Int(ROR(1, 1))"))
  (is-equal "8 " (ob-run "" "Int(LSL(1, 3))"))
  (is-equal "65 B 97 " (ob-run "" "Int(ORD(\"A\")); Ch(CHR(66)); Texts.Write(W, \" \"); Int(ORD(CAP(\"a\")) + 32)"))
  (is-equal "0 1 " (ob-run "" "Int(ORD(FALSE)); Int(ORD(TRUE))")))

(deftest oberon-reals
  (is-equal "3 -3 -5 1 " (ob-run "" "Int(FLOOR(3.1416)); Int(FLOOR(-2.7)); Int(FLOOR(-5.0)); Int(FLOOR(1.0))"))
  (is-equal " 1.50000E+00 " (ob-run "" "Real(FLT(3) / 2.0)"))
  (is-equal " 6.50000E+00 " (ob-run "" "Real(6.25 / 1.25 + 1.5)"))
  ;; REAL has the precision of a single: 1 + 2^-24 is 1
  (is-equal "T " (ob-run "VAR x: REAL;" "x := 1.0 + 0.00000001; Bool(x = 1.0)"))
  (is-equal "F " (ob-run "VAR x: REAL;" "x := 1.0 + 0.0000002; Bool(x = 1.0)"))
  (is-equal " 1.00000E-01 " (ob-run "" "Real(0.1)"))
  ;; an INTEGER constant stands for a REAL where one is wanted
  (is-equal " 2.00000E+00 " (ob-run "VAR x: REAL;" "x := 2; Real(x)"))
  (is-equal " 1.41421E+00 " (ob-run "" "Real(Math.sqrt(2.0))"))
  (is-equal " 1.60000E+01 " (ob-run "" "Real(FLT(2 * 8))"))
  (is-equal " 3.00000E+00 " (ob-run "VAR x: REAL; n: INTEGER;" "x := 1.5; n := 2; PACK(x, n - 1); Real(x)"))
  (is-equal "1 " (ob-run "VAR x: REAL; n: INTEGER;" "x := 12.0; UNPK(x, n); Int(n - 2)")))

(deftest oberon-booleans-and-sets
  (is-equal "T F T T " (ob-run "VAR p, q: BOOLEAN;" "p := TRUE; q := FALSE; Bool(p OR q); Bool(p & q); Bool(~q); Bool(~(p & q))"))
  ;; & and OR evaluate the second operand only if needed
  (is-equal "F " (ob-run "VAR a: ARRAY 3 OF INTEGER; i: INTEGER;" "i := 5; Bool((i < 3) & (a[i] = 0))"))
  (is-equal "T " (ob-run "VAR a: ARRAY 3 OF INTEGER; i: INTEGER;" "i := 5; Bool((i > 3) OR (a[i] = 0))"))
  (is-equal "2 3 5 7 11 " (ob-run "VAR s: SET;" "s := {2, 3, 5, 7, 11}; Hex(s)"))
  (is-equal "8 9 10 11 12 13 14 15 " (ob-run "" "Hex({8 .. 15})"))
  (is-equal "0  " (ob-run "" "Hex({0}); Str(\"\")")))

(deftest oberon-set-operations
  (is-equal "1 2 3 4 | 3 4 5 | 3 4 | 1 2 | 1 2 5 | "
            (ob-run "VAR u, v: SET;" "u := {1..4}; v := {3..5}; Hex(u); Str(\"|\"); Hex(v); Str(\"|\"); Hex(u * v); Str(\"|\"); Hex(u - v); Str(\"|\"); Hex(u / v - {3, 4}); Str(\"|\")"))
  (is-equal "T F T T " (ob-run "VAR u: SET;" "u := {1, 5}; Bool(5 IN u); Bool(2 IN u); Bool({1} <= u); Bool(u >= {5})"))
  (is-equal "0 2 " (ob-run "VAR u: SET;" "u := {}; INCL(u, 0); INCL(u, 2); INCL(u, 5); EXCL(u, 5); Hex(u)"))
  (is-equal "1 " (ob-run "VAR u: SET;" "u := -{0, 2..31}; Hex(u)"))
  (is-equal "F " (ob-run "" "Bool(40 IN {1})"))
  (is (ob-has (ob-error "VAR u: SET; n: INTEGER;" "n := 32; u := {n}") "SET")))

(deftest oberon-chars-and-strings
  (is-equal "A a Z" (ob-run "VAR c: CHAR;" "c := \"A\"; Ch(c); Texts.Write(W, \" \"); c := CAP(\"a\"); c := CHR(ORD(c) + 32); Ch(c); Texts.Write(W, \" \"); Ch(\"Z\")"))
  (is-equal "T T F T " (ob-run "VAR a, b: ARRAY 8 OF CHAR;" "a := \"abc\"; b := \"abd\"; Bool(a < b); Bool(a # b); Bool(a = b); Bool(a = \"abc\")"))
  (is-equal "abc 3 " (ob-run "VAR a: ARRAY 8 OF CHAR; n: INTEGER;" "a := \"abc\"; n := 0; WHILE a[n] > 0X DO INC(n) END; Str(a); Int(n)"))
  (is-equal "ab " (ob-run "VAR a: ARRAY 3 OF CHAR;" "COPY(\"abcdef\", a); Str(a)"))
  (is-equal "hello " (ob-run "VAR a, b: ARRAY 8 OF CHAR;" "a := \"hello\"; COPY(a, b); Str(b)"))
  (is-equal "X! " (ob-run "VAR a: ARRAY 8 OF CHAR;" "a := \"X\"; a[1] := \"!\"; a[2] := 0X; Str(a)"))
  (is-equal "5 8 " (ob-run "PROCEDURE L(s: ARRAY OF CHAR): INTEGER; VAR n: INTEGER; BEGIN n := 0; WHILE s[n] # 0X DO INC(n) END; RETURN n END L;
                            PROCEDURE M(s: ARRAY OF CHAR): INTEGER; BEGIN RETURN LEN(s) END M;" "Int(L(\"hello\")); Int(M(\"hello\") + 2)")))

;;; ---- statements ---------------------------------------------------------------------------------------------------------

(deftest oberon-control-structures
  (is-equal "0 1 2 3 4 " (ob-run "VAR i: INTEGER;" "FOR i := 0 TO 4 DO Int(i) END"))
  (is-equal "10 7 4 1 " (ob-run "VAR i: INTEGER;" "FOR i := 10 TO 0 BY -3 DO Int(i) END"))
  (is-equal "0 2 4 " (ob-run "VAR i: INTEGER;" "FOR i := 0 TO 5 BY 2 DO Int(i) END"))
  (is-equal "" (ob-run "VAR i: INTEGER;" "FOR i := 5 TO 0 DO Int(i) END"))
  ;; the limit is evaluated once
  (is-equal "0 1 2 " (ob-run "VAR i, n: INTEGER;" "n := 2; FOR i := 0 TO n DO Int(i); n := 10 END"))
  (is-equal "6 0 " (ob-run "VAR x, y: INTEGER;" "x := 12; y := 18; WHILE x # y DO IF x > y THEN x := x - y ELSE y := y - x END END; Int(x); Int(x DIV 3 - 2)"))
  ;; WHILE with ELSIF (PIO 6.1)
  (is-equal "6 " (ob-run "VAR x, y: INTEGER;" "x := 12; y := 18; WHILE x > y DO x := x - y ELSIF x < y DO y := y - x END; Int(x)"))
  (is-equal "3 0 " (ob-run "VAR q, r: INTEGER;" "r := 15; q := 0; REPEAT r := r - 5; INC(q) UNTIL r < 5; Int(q); Int(r)"))
  (is-equal "neg zero pos " (ob-run "VAR s: INTEGER;" "s := -4; IF s = 0 THEN Str(\"zero\") ELSIF s < 0 THEN Str(\"neg\") ELSE Str(\"pos\") END; s := 0; IF s = 0 THEN Str(\"zero\") ELSIF s < 0 THEN Str(\"neg\") ELSE Str(\"pos\") END; s := 3; IF s = 0 THEN Str(\"zero\") ELSIF s < 0 THEN Str(\"neg\") ELSE Str(\"pos\") END")))

(deftest oberon-case
  (is-equal "one few many " (ob-run "VAR n: INTEGER; PROCEDURE Name(n: INTEGER); BEGIN CASE n OF 1: Str(\"one\") | 2, 3, 4: Str(\"few\") | 5..9: Str(\"many\") ELSE Str(\"?\") END END Name;"
                                    "Name(1); Name(3); Name(7)"))
  (is-equal "? " (ob-run "PROCEDURE Name(n: INTEGER); BEGIN CASE n OF 1: Str(\"one\") ELSE Str(\"?\") END END Name;" "Name(10)"))
  (is-equal "letter digit other " (ob-run "PROCEDURE K(c: CHAR); BEGIN CASE c OF \"a\"..\"z\": Str(\"letter\") | \"0\"..\"9\": Str(\"digit\") ELSE Str(\"other\") END END K;" "K(\"q\"); K(\"7\"); K(\"#\")"))
  (is (ob-has (ob-error "VAR n: INTEGER;" "n := 4; CASE n OF 1: Int(1) | 2: Int(2) END") "No CASE label")))

;;; ---- arrays -----------------------------------------------------------------------------------------------------------------

(deftest oberon-arrays
  (is-equal "0 1 4 9 " (ob-run "VAR a: ARRAY 4 OF INTEGER; i: INTEGER;" "FOR i := 0 TO 3 DO a[i] := i*i END; FOR i := 0 TO 3 DO Int(a[i]) END"))
  ;; ARRAY M, N OF T is ARRAY M OF ARRAY N OF T
  (is-equal "1 2 3 6 " (ob-run "VAR m: ARRAY 2, 3 OF INTEGER; i, j: INTEGER;" "FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO m[i, j] := (i+1)*(j+1) END END; Int(m[0][0]); Int(m[0, 1]); Int(m[1][0] + 1); Int(m[1, 2])"))
  (is-equal "2 3 " (ob-run "VAR m: ARRAY 2, 3 OF INTEGER;" "Int(LEN(m)); Int(LEN(m, 1))"))
  ;; assignment copies the whole array
  (is-equal "1 9 " (ob-run "VAR a, b: ARRAY 2 OF INTEGER;" "a[0] := 1; a[1] := 2; b := a; b[1] := 9; Int(a[0]); Int(b[1])"))
  ;; open arrays
  (is-equal "10 " (ob-run "VAR a: ARRAY 4 OF INTEGER; i: INTEGER; PROCEDURE Sum(x: ARRAY OF INTEGER): INTEGER; VAR i, s: INTEGER; BEGIN s := 0; FOR i := 0 TO LEN(x)-1 DO s := s + x[i] END; RETURN s END Sum;"
                          "FOR i := 0 TO 3 DO a[i] := i + 1 END; Int(Sum(a))"))
  (is-equal "5 3 " (ob-run "VAR a: ARRAY 5 OF INTEGER; b: ARRAY 3, 2 OF INTEGER; PROCEDURE Len(x: ARRAY OF INTEGER): INTEGER; BEGIN RETURN LEN(x) END Len;
                            PROCEDURE Len2(x: ARRAY OF ARRAY OF INTEGER): INTEGER; BEGIN RETURN LEN(x) END Len2;" "Int(Len(a)); Int(Len2(b))"))
  ;; a VAR open array can be changed
  (is-equal "0 5 " (ob-run "VAR a: ARRAY 3 OF INTEGER; PROCEDURE Set(VAR x: ARRAY OF INTEGER); BEGIN x[0] := 0; x[LEN(x)-1] := 5 END Set;" "a[0] := 7; Set(a); Int(a[0]); Int(a[2])"))
  (is (ob-has (ob-error "VAR a: ARRAY 4 OF INTEGER; i: INTEGER;" "i := 4; a[i] := 0") "out of range"))
  (is (ob-has (ob-error "VAR a: ARRAY 4 OF INTEGER; i: INTEGER;" "i := -1; a[i] := 0") "out of range"))
  (is (ob-has (ob-error "PROCEDURE Get(x: ARRAY OF INTEGER; i: INTEGER): INTEGER; BEGIN RETURN x[i] END Get; VAR a: ARRAY 2 OF INTEGER;" "Int(Get(a, 2))") "out of range"))
  (is (ob-has (car (ob-errors "VAR a: ARRAY 4 OF INTEGER;" "a[4] := 0")) "out of the bounds")))

;;; ---- records, pointers ------------------------------------------------------------------------------------------------------

(deftest oberon-records
  (is-equal "1815 L " (ob-run "TYPE Date = RECORD day, month, year: INTEGER END;
                                     Person = RECORD name: ARRAY 16 OF CHAR; birth: Date END;
                               VAR p: Person; ps: ARRAY 3 OF Person;"
                              "p.name := \"Lovelace\"; p.birth.year := 1815; ps[1] := p; Int(ps[1].birth.year); Ch(ps[1].name[0]); Texts.Write(W, \" \")"))
  ;; records are copied on assignment
  (is-equal "1 2 " (ob-run "TYPE R = RECORD x: INTEGER END; VAR a, b: R;" "a.x := 1; b := a; b.x := 2; Int(a.x); Int(b.x)"))
  ;; extension: an extended record has the fields of its base, and is assignable to the base (its base part is copied)
  (is-equal "1 2 7 " (ob-run "TYPE B = RECORD x: INTEGER END; E = RECORD (B) y: INTEGER END; VAR b: B; e: E;"
                             "e.x := 1; e.y := 2; b.x := 7; b := e; Int(b.x); Int(e.y); b.x := 7; Int(b.x)"))
  (is-equal "T F T " (ob-run "TYPE B = POINTER TO BD; BD = RECORD END; E = POINTER TO ED; ED = RECORD (BD) y: INTEGER END; VAR b: B; e: E;"
                             "NEW(e); b := e; Bool(b IS E); NEW(b); Bool(b IS E); Bool(b IS B)"))
  ;; a type guard, and its failure
  (is-equal "5 " (ob-run "TYPE B = POINTER TO BD; BD = RECORD END; E = POINTER TO ED; ED = RECORD (BD) y: INTEGER END; VAR b: B; e: E;"
                         "NEW(e); e.y := 5; b := e; Int(b(E).y)"))
  (is (ob-has (ob-error "TYPE B = POINTER TO BD; BD = RECORD END; E = POINTER TO ED; ED = RECORD (BD) y: INTEGER END; VAR b: B;" "NEW(b); Int(b(E).y)") "Type guard failed"))
  ;; a type case on a pointer, with the variable retyped in an arm
  (is-equal "base ext 9 " (ob-run "TYPE B = POINTER TO BD; BD = RECORD END; E = POINTER TO ED; ED = RECORD (BD) y: INTEGER END;
                                   PROCEDURE Show(p: B); BEGIN CASE p OF E: Str(\"ext\"); Int(p.y) | B: Str(\"base\") END END Show;
                                   VAR b: B; e: E;"
                                  "NEW(b); Show(b); NEW(e); e.y := 9; Show(e)"))
  ;; ... base first: PIO lists the more specific type first; the first label that matches is taken
  (is (ob-has (car (ob-errors "TYPE R = RECORD x: INTEGER END; VAR r: R;" "r.z := 1")) "no field z"))
  (is (ob-has (car (ob-errors "TYPE R = RECORD x: INTEGER END; VAR r, s: R; n: INTEGER;" "n := r")) "cannot be assigned")))

(deftest oberon-pointers
  (is-equal "3 2 1 " (ob-run "TYPE List = POINTER TO Node; Node = RECORD key: INTEGER; next: List END; VAR first, p: List; i: INTEGER;"
                             "first := NIL; FOR i := 1 TO 3 DO NEW(p); p.key := i; p.next := first; first := p END; p := first; WHILE p # NIL DO Int(p.key); p := p.next END"))
  (is-equal "1 2 4 " (ob-run "TYPE Tree = POINTER TO TNode; TNode = RECORD key: INTEGER; left, right: Tree END; VAR root: Tree;
                              PROCEDURE Insert(VAR p: Tree; x: INTEGER); BEGIN IF p = NIL THEN NEW(p); p.key := x; p.left := NIL; p.right := NIL ELSIF x < p.key THEN Insert(p.left, x) ELSE Insert(p.right, x) END END Insert;
                              PROCEDURE Walk(p: Tree); BEGIN IF p # NIL THEN Walk(p.left); Int(p.key); Walk(p.right) END END Walk;"
                             "root := NIL; Insert(root, 2); Insert(root, 4); Insert(root, 1); Walk(root)"))
  ;; p^.x and p.x are the same; a pointer to an array
  (is-equal "5 7 3 " (ob-run "TYPE P = POINTER TO R; R = RECORD x: INTEGER END; A = POINTER TO ARRAY 3 OF INTEGER; VAR p: P; a: A;"
                             "NEW(p); p^.x := 5; Int(p.x); NEW(a); a[1] := 7; Int(a[1]); Int(LEN(a))"))
  ;; a pointer in a record is NIL until set; pointer equality
  (is-equal "T F T " (ob-run "TYPE P = POINTER TO R; R = RECORD n: P END; VAR p, q: P;" "NEW(p); Bool(p.n = NIL); q := p; NEW(p); Bool(p = q); Bool(q # NIL)"))
  (is (ob-has (ob-error "TYPE P = POINTER TO R; R = RECORD x: INTEGER END; VAR p: P;" "p := NIL; Int(p.x)") "pointer NIL"))
  (is (ob-has (ob-error "TYPE P = POINTER TO R; R = RECORD x: INTEGER END; VAR p: P;" "p := NIL; p.x := 1") "pointer NIL")))

;;; ---- procedures ---------------------------------------------------------------------------------------------------------------

(deftest oberon-procedures
  (is-equal "4 3 " (ob-run "VAR a, b: INTEGER; PROCEDURE Exchange(VAR x, y: INTEGER); VAR z: INTEGER; BEGIN z := x; x := y; y := z END Exchange;" "a := 3; b := 4; Exchange(a, b); Int(a); Int(b)"))
  ;; VAR parameters can be elements and fields
  (is-equal "2 1 " (ob-run "VAR v: ARRAY 3 OF INTEGER; PROCEDURE Exchange(VAR x, y: INTEGER); VAR z: INTEGER; BEGIN z := x; x := y; y := z END Exchange;" "v[0] := 1; v[1] := 2; Exchange(v[0], v[1]); Int(v[0]); Int(v[1])"))
  (is-equal "9 " (ob-run "TYPE R = RECORD n: INTEGER END; VAR r: R; PROCEDURE Set(VAR x: INTEGER); BEGIN x := 9 END Set;" "Set(r.n); Int(r.n)"))
  ;; a VAR parameter passed on
  (is-equal "5 " (ob-run "VAR n: INTEGER; PROCEDURE A(VAR x: INTEGER); BEGIN x := 5 END A; PROCEDURE B(VAR y: INTEGER); BEGIN A(y) END B;" "B(n); Int(n)"))
  ;; value parameters are local variables
  (is-equal "3 6 " (ob-run "VAR n: INTEGER; PROCEDURE Double(x: INTEGER): INTEGER; BEGIN x := x * 2; RETURN x END Double;" "n := 3; Int(n); Int(Double(n))"))
  ;; function procedures and recursion
  (is-equal "120 120 " (ob-run "PROCEDURE F(n: INTEGER): INTEGER; BEGIN IF n <= 1 THEN n := 1 ELSE n := n * F(n-1) END; RETURN n END F;
                                PROCEDURE G(n: INTEGER): INTEGER; VAR p: INTEGER; BEGIN p := 1; WHILE n > 1 DO p := n*p; DEC(n) END; RETURN p END G;" "Int(F(5)); Int(G(5))"))
  ;; nested procedures see the variables of the enclosing procedure, each activation has its own
  (is-equal "6 10 " (ob-run "PROCEDURE Sum(n: INTEGER): INTEGER; VAR t: INTEGER; PROCEDURE Add(k: INTEGER); BEGIN t := t + k END Add; VAR i: INTEGER; BEGIN t := 0; FOR i := 1 TO n DO Add(i) END; RETURN t END Sum;" "Int(Sum(3)); Int(Sum(4))"))
  (is-equal "2 " (ob-run "PROCEDURE Outer(n: INTEGER): INTEGER; VAR local: INTEGER; PROCEDURE Inner(m: INTEGER); BEGIN IF m > 0 THEN local := local + 1; Inner(m - 1) END END Inner; BEGIN local := 0; Inner(n); RETURN local END Outer;" "Int(Outer(2))"))
  ;; procedure variables and procedure types
  (is-equal "9 16 " (ob-run "TYPE Fn = PROCEDURE(x: INTEGER): INTEGER; VAR f: Fn; PROCEDURE Sq(x: INTEGER): INTEGER; BEGIN RETURN x*x END Sq; PROCEDURE Apply(g: Fn; v: INTEGER): INTEGER; BEGIN RETURN g(v) END Apply;" "f := Sq; Int(f(3)); Int(Apply(Sq, 4))"))
  (is-equal "T " (ob-run "TYPE Fn = PROCEDURE(x: INTEGER): INTEGER; VAR f: Fn;" "Bool(f = NIL)"))
  (is (ob-has (ob-error "TYPE Fn = PROCEDURE(x: INTEGER): INTEGER; VAR f: Fn;" "Int(f(1))") "pointer NIL"))
  ;; a procedure field of a record: a method
  (is-equal "7 " (ob-run "TYPE O = POINTER TO OD; OD = RECORD n: INTEGER; add: PROCEDURE(o: O; k: INTEGER) END; VAR o: O; PROCEDURE Add(o: O; k: INTEGER); BEGIN o.n := o.n + k END Add;" "NEW(o); o.add := Add; o.add(o, 3); o.add(o, 4); Int(o.n)"))
  ;; ... and the standard function Math.sin as a value
  (is-equal " 8.41471E-01 " (ob-run "TYPE Fn = PROCEDURE(x: REAL): REAL; VAR f: Fn;" "f := Math.sin; Real(f(1.0))")))

;;; ---- compile-time checks ------------------------------------------------------------------------------------------------------

(deftest oberon-compile-errors
  (flet ((err (decls body part) (let ((es (ob-errors decls body))) (and es (ob-has (car es) part)))))
    (is (err "VAR i: INTEGER; x: REAL;" "i := x" "cannot be assigned"))
    (is (err "VAR i: INTEGER; x: REAL;" "x := i" "use FLT"))
    (is (err "VAR i: INTEGER; x: REAL;" "x := x + i" "cannot be mixed"))
    (is (err "VAR i: INTEGER;" "i := i / 2" "use DIV"))
    (is (err "VAR b: BOOLEAN; i: INTEGER;" "b := i" "cannot be assigned"))
    (is (err "VAR i: INTEGER;" "IF i THEN END" "must be a BOOLEAN"))
    (is (err "" "x := 1" "x is not declared"))
    (is (err "CONST c = 3;" "c := 4" "is a constant"))
    (is (err "VAR i: INTEGER;" "i := 1; i := i + TRUE" "cannot be applied"))
    (is (err "VAR a: ARRAY 3 OF INTEGER;" "a := 1" "cannot be assigned"))
    (is (err "PROCEDURE F(): INTEGER; BEGIN RETURN 1 END F;" "F()" "its value must be used"))
    (is (err "PROCEDURE P; BEGIN END P;" "Int(P())" "has no value"))
    (is (err "PROCEDURE F(x: INTEGER): INTEGER; BEGIN END F;" "" "must end with RETURN"))
    (is (err "PROCEDURE P; BEGIN RETURN 1 END P;" "" "cannot RETURN"))
    (is (err "PROCEDURE P(x: INTEGER); BEGIN END P;" "P(1, 2)" "takes 1 argument"))
    (is (err "PROCEDURE P(VAR x: INTEGER); BEGIN END P;" "P(3)" "variable"))
    (is (err "PROCEDURE P(VAR x: INTEGER); BEGIN END P; VAR r: REAL;" "P(r)" "needs INTEGER"))
    (is (err "PROCEDURE P(x: INTEGER); BEGIN x := 1 END P; PROCEDURE Q(a: ARRAY OF INTEGER); BEGIN a[0] := 1 END Q;" "" "read-only"))
    (is (err "TYPE R = RECORD x: INTEGER END; PROCEDURE Q(r: R); BEGIN r.x := 1 END Q;" "" "read-only"))
    (is (err "VAR i: INTEGER;" "FOR i := 1 TO 2 BY 0 DO END" "non-zero"))
    (is (err "VAR i: INTEGER;" "i := 3000000000" "too large"))
    (is (err "VAR p: INTEGER;" "p := NIL" "cannot be assigned"))
    (is (err "TYPE P = POINTER TO INTEGER;" "" "must point to a record or array"))
    (is (err "VAR s: ARRAY 3 OF CHAR;" "s := \"toolong\"" "too long"))
    (is (err "VAR a: ARRAY 3 OF INTEGER;" "a[1.5] := 0" "must be an INTEGER"))
    (is (err "VAR x: INTEGER; x: INTEGER;" "" "already declared"))
    (is (err "TYPE A = RECORD x: INTEGER; x: INTEGER END;" "" "declared twice"))
    (is (err "TYPE B = RECORD END; E = RECORD (B) END; VAR b: B; e: E;" "e := b" "cannot be assigned"))
    (is (err "VAR b: BOOLEAN;" "CASE b OF END" "must be an INTEGER"))
    (is (err "PROCEDURE P; PROCEDURE Q; BEGIN END Q; BEGIN END P; TYPE F = PROCEDURE; VAR f: F;" "f := P.Q" "is a procedure"))
    (is (err "" "Texts.NoSuchThing(W)" "does not export"))
    (is (err "" "Nonesuch.Run" "is not declared"))
    (is (err "VAR x: INTEGER;" "x := Oberon.Time" "cannot be assigned"))
    (is (err "" "Oberon.pos := 3" "imported variable"))
    (is (err "PROCEDURE P; BEGIN END P; VAR x: INTEGER;" "x := P" "cannot be assigned"))
    (is (err "" "ASSERT(1)" "needs a BOOLEAN"))
    (is (err "VAR s: SET;" "s := {32}" "SET"))
    (is (err "VAR c: CHAR;" "c := \"ab\"" "cannot be assigned"))
    (is (err "" "IF 1 = 1.0 THEN END" "cannot be compared"))
    (is (err "VAR x: REAL;" "x := x * 2" "cannot be mixed"))))

(deftest oberon-error-recovery
  ;; every bad statement is reported, with its own line
  (let ((errs (nth-value 1 (oberon-compile-string "MODULE E;
VAR i: INTEGER; x: REAL;
PROCEDURE P*;
BEGIN
  i := x;
  x := i;
  i := 3
END P;
BEGIN
  nothing := 1
END E."))))
    (is-equal 3 (length errs))
    (is-equal '(5 6 10) (mapcar #'oberon-error-line errs)))
  ;; nothing is defined after an error
  (oberon-remove-module "E")
  (is (null (oberon-find-module "E"))))

;;; ---- modules ------------------------------------------------------------------------------------------------------------------

(deftest oberon-modules-and-export
  (oberon-compile-string "MODULE Lib; CONST K* = 7; Hidden = 1; TYPE Rec* = RECORD pub*, priv: INTEGER END; Opaque* = POINTER TO ODesc; ODesc = RECORD secret: INTEGER END;
  VAR count*: INTEGER; hidden: INTEGER;
  PROCEDURE Bump*; BEGIN INC(count) END Bump;
  PROCEDURE Get*(): INTEGER; BEGIN RETURN count END Get;
  PROCEDURE New*(VAR o: Opaque); BEGIN NEW(o); o.secret := 42 END New;
  PROCEDURE Secret*(o: Opaque): INTEGER; BEGIN RETURN o.secret END Secret;
  PROCEDURE Private; BEGIN END Private;
BEGIN count := 100 END Lib.")
  (is-equal "7 100 101 42 " (ob-module-out "MODULE Cli; IMPORT Lib, Texts, Oberon; VAR W: Texts.Writer;
  PROCEDURE Run*; VAR o: Lib.Opaque; BEGIN Texts.OpenWriter(W); Texts.WriteInt(W, Lib.K, 1); Texts.Write(W, \" \"); Texts.WriteInt(W, Lib.count, 1); Texts.Write(W, \" \");
    Lib.Bump; Texts.WriteInt(W, Lib.Get(), 1); Texts.Write(W, \" \"); Lib.New(o); Texts.WriteInt(W, Lib.Secret(o), 1); Texts.Write(W, \" \"); Texts.Append(Oberon.Log, W.buf) END Run;
  END Cli." "Cli.Run"))
  (flet ((cerr (decls body part) (let ((es (nth-value 1 (oberon-compile-string (format nil "MODULE Bad; IMPORT Lib, Texts; ~A PROCEDURE Run*; BEGIN ~A END Run; END Bad." decls body))))) (and es (ob-has (oberon-error-message (car es)) part)))))
    (is (cerr "" "Lib.hidden := 1" "does not export"))
    (is (cerr "" "Lib.Private" "does not export"))
    (is (cerr "VAR r: Lib.Rec;" "r.priv := 1" "not exported"))
    (is (cerr "VAR o: Lib.Opaque;" "o.secret := 1" "not exported"))
    (is (cerr "" "Lib.count := 1" "imported variable"))
    (is (null (nth-value 1 (oberon-compile-string "MODULE Good; IMPORT Lib; VAR r: Lib.Rec; PROCEDURE Run*; BEGIN r.pub := 1; Lib.Bump END Run; END Good.")))))
  ;; the body runs when the module is first loaded; Oberon.Free unloads it, and the body runs again
  (oberon-free "Lib") (oberon-free "Cli")
  (is-equal "7 100 101 42 " (ob-module-out "MODULE Cli; IMPORT Lib, Texts, Oberon; VAR W: Texts.Writer;
  PROCEDURE Run*; VAR o: Lib.Opaque; BEGIN Texts.OpenWriter(W); Texts.WriteInt(W, Lib.K, 1); Texts.Write(W, \" \"); Texts.WriteInt(W, Lib.count, 1); Texts.Write(W, \" \");
    Lib.Bump; Texts.WriteInt(W, Lib.Get(), 1); Texts.Write(W, \" \"); Lib.New(o); Texts.WriteInt(W, Lib.Secret(o), 1); Texts.Write(W, \" \"); Texts.Append(Oberon.Log, W.buf) END Run;
  END Cli." "Cli.Run"))
  ;; import with an alias
  (is-equal "7 " (ob-module-out "MODULE Al; IMPORT L := Lib, T := Texts, Oberon; VAR W: T.Writer; PROCEDURE Run*; BEGIN T.OpenWriter(W); T.WriteInt(W, L.K, 1); T.Write(W, \" \"); T.Append(Oberon.Log, W.buf) END Run; END Al." "Al.Run"))
  (is (member "Lib.Bump" (oberon-commands "Lib") :test #'string=))
  (is (not (member "Lib.Get" (oberon-commands "Lib") :test #'string=)))     ; a function is not a command
  (is (ob-has (princ-to-string (handler-case (oberon-call "Lib.Get") (error (e) e))) "not a command"))
  (is (ob-has (princ-to-string (handler-case (oberon-call "NoSuchModule.Run") (error (e) e))) "not compiled")))

(deftest oberon-module-cycles-and-definitions
  ;; a module implemented in Lisp: its DEFINITION, and the Lisp functions Module.Procedure
  (oberon-compile-string "DEFINITION LispMod; CONST answer = 42; VAR counter: INTEGER; PROCEDURE Twice(x: INTEGER): INTEGER; PROCEDURE Inc(VAR x: INTEGER); END LispMod.")
  (def-oberon-proc "LispMod.Twice" (x) (* 2 x))
  (def-oberon-proc "LispMod.Inc" (ref) (%oset ref (+ 1 (%oget ref))))
  (is-equal "84 6 42 " (let ((*ob-imports* "Texts, Oberon, LispMod")) (ob-run "VAR n: INTEGER;" "n := 5; LispMod.Inc(n); Int(LispMod.Twice(42)); Int(n); Int(LispMod.answer)")))
  (oberon-remove-module "LispMod"))

;;; ---- the standard modules ----------------------------------------------------------------------------------------------------

(deftest oberon-texts-writing
  (is-equal "    12 -7 x" (ob-run "" "Texts.WriteInt(W, 12, 6); Texts.WriteInt(W, -7, 3); Texts.WriteString(W, \" x\")"))
  (is-equal "123456 " (ob-run "" "Texts.WriteInt(W, 123456, 3); Texts.Write(W, \" \")"))
  (is-equal " 0000007F " (ob-run "" "Texts.WriteHex(W, 127); Texts.Write(W, \" \")"))
  (is-equal " FFFFFFFF " (ob-run "" "Texts.WriteHex(W, -1); Texts.Write(W, \" \")"))
  (is-equal "   2.5000000E+01" (ob-run "" "Texts.WriteReal(W, 25.0, 16)"))
  (is-equal "  2.5000000E+01" (ob-run "" "Texts.WriteReal(W, 25.0, 15)"))
  (is-equal "-1.5000000E-03" (ob-run "" "Texts.WriteReal(W, -0.0015, 14)"))
  (is-equal "  0" (ob-run "" "Texts.WriteReal(W, 0.0, 3)"))
  (is-equal " 1.00000E+10" (ob-run "" "Texts.WriteReal(W, 1.0E10, 12)"))
  (is-equal "3.14159 " (ob-run "" "Texts.WriteRealFix(W, 3.14159, 1, 5); Texts.Write(W, \" \")"))
  (is-equal "   3.14 " (ob-run "" "Texts.WriteRealFix(W, 3.14159, 7, 2); Texts.Write(W, \" \")"))
  (is-equal "-0.5 " (ob-run "" "Texts.WriteRealFix(W, -0.5, 1, 1); Texts.Write(W, \" \")"))
  (is-equal "a b" (ob-run "" "Texts.Write(W, \"a\"); Texts.Write(W, \" \"); Texts.Write(W, \"b\")"))
  (is-equal "x
y" (ob-run "" "Texts.Write(W, \"x\"); Texts.WriteLn(W); Texts.Write(W, \"y\")")))

(deftest oberon-texts-scanner
  (let ((decls "VAR S: Texts.Scanner; T: Texts.Text;")
        (items "Texts.Scan(S); Int(S.class); IF S.class = Texts.Int THEN Int(S.i) ELSIF S.class = Texts.Real THEN Real(S.x) ELSIF (S.class = Texts.Name) OR (S.class = Texts.String) THEN Str(S.s) ELSIF S.class = Texts.Char THEN Ch(S.c); Texts.Write(W, \" \") END; Str(\"/\"); "))
    (flet ((scan (text n)
             (oberon-compile-string (ob-source decls (format nil "T := Oberon.This(); Texts.OpenScanner(S, T, Oberon.pos); ~{~A~}" (loop repeat n collect items))))
             (oberon-free "Tst") (oberon-clear-log) (oberon-set-marked-text text)
             (let ((*standard-output* (make-string-output-stream))) (oberon-call "Tst.Run *"))
             (oberon-log-string)))
      (is-equal "3 12 / 3 -5 / 3 255 / 4  2.50000E+02 / 1 Alpha.Beta1 / 2 a b / 6 ; / " (scan "12 -5 0FFH 2.5E2 Alpha.Beta1 \"a b\" ;" 7))
      (is-equal "4  1.50000E+00 / 4  1.00000E-01 / 3 7 / 6 . / " (scan "1.5 1.0D-1 7 ." 4))
      (is-equal "6 - / 6 + / 3 -3 / " (scan "- + -3" 3))
      (is-equal "3 1 / 0 / 0 / " (scan "1" 3)))))

(deftest oberon-texts-reader-and-editing
  (is-equal "abc 4 T " (ob-run "VAR T: Texts.Text; R: Texts.Reader; ch: CHAR; n: INTEGER;"
                               "NEW(T); Texts.WriteString(W, \"abc\"); Texts.Append(T, W.buf); Texts.OpenReader(R, T, 0); Texts.Read(R, ch);
                                WHILE ~R.eot DO Texts.Write(W, ch); INC(n); Texts.Read(R, ch) END; Texts.Write(W, \" \"); Int(n + 1); Bool(R.eot)"))
  (is-equal "5 hello 3 hlo " (ob-run "VAR T: Texts.Text; R: Texts.Reader; ch: CHAR;"
                                     "NEW(T); Texts.WriteString(W, \"hello\"); Texts.Append(T, W.buf); Int(T.len); Texts.OpenReader(R, T, 0); Texts.Read(R, ch); WHILE ~R.eot DO Texts.Write(W, ch); Texts.Read(R, ch) END; Texts.Write(W, \" \");
                                      Texts.Delete(T, 1, 3); Int(T.len); Texts.OpenReader(R, T, 0); Texts.Read(R, ch); WHILE ~R.eot DO Texts.Write(W, ch); Texts.Read(R, ch) END; Texts.Write(W, \" \")"))
  (is-equal "12345 " (ob-run "VAR T: Texts.Text; R: Texts.Reader; ch: CHAR;"
                             "NEW(T); Texts.WriteString(W, \"15\"); Texts.Append(T, W.buf); Texts.WriteString(W, \"234\"); Texts.Insert(T, 1, W.buf);
                              Texts.OpenReader(R, T, 0); Texts.Read(R, ch); WHILE ~R.eot DO Texts.Write(W, ch); Texts.Read(R, ch) END; Texts.Write(W, \" \")"))
  ;; the writer's buffer is emptied by Append
  (is-equal "1 0 " (ob-run "VAR T: Texts.Text; V: Texts.Writer;" "NEW(T); Texts.OpenWriter(V); Texts.Write(V, \"x\"); Texts.Append(T, V.buf); Int(T.len); Texts.Append(T, V.buf); Int(T.len - 1)"))
  ;; Texts.Open of a file that does not exist gives an empty text
  (is-equal "0 " (ob-run "VAR T: Texts.Text;" "NEW(T); Texts.Open(T, \"no-such-file-here.text\"); Int(T.len)")))

(deftest oberon-files
  (let ((dir (format nil "/tmp/ng-oberon-~D-~D/" (get-universal-time) (random 1000000))))
    (ensure-directories-exist dir)
    (let ((*oberon-directory* dir) (*ob-imports* "Texts, Oberon, Files"))
      (is-equal "10 24 2.5 end 0 "
                (ob-run "VAR f: Files.File; r: Files.Rider; i, x, s, res: INTEGER; y: REAL; name: ARRAY 8 OF CHAR;"
                        "f := Files.New(\"Data.File\"); Files.Set(r, f, 0); FOR i := 1 TO 4 DO Files.WriteInt(r, i) END; Files.WriteReal(r, 2.5); Files.WriteString(r, \"end\"); Files.Register(f);
                         f := Files.Old(\"Data.File\"); Files.Set(r, f, 0); s := 0; FOR i := 1 TO 4 DO Files.ReadInt(r, x); s := s + x END; Int(s); Int(Files.Length(f));
                         Files.ReadReal(r, y); Texts.WriteRealFix(W, y, 1, 1); Texts.Write(W, \" \"); Files.ReadString(r, name); Str(name); Files.Delete(\"Data.File\", res); Int(res)"))
      (is (not (probe-file (format nil "~AData.File" dir))))
      ;; a file survives in the directory, on disk and in memory
      (ob-run "VAR f: Files.File; r: Files.Rider;" "f := Files.New(\"Keep.File\"); Files.Set(r, f, 0); Files.Write(r, \"K\"); Files.Register(f)")
      (is (probe-file (format nil "~AKeep.File" dir)))
      (is-equal "K T 1 " (ob-run "VAR f: Files.File; r: Files.Rider; ch: CHAR;" "f := Files.Old(\"Keep.File\"); Files.Set(r, f, 0); Files.Read(r, ch); Ch(ch); Texts.Write(W, \" \"); Files.Read(r, ch); Bool(r.eof); Int(Files.Pos(r))"))
      (is-equal "NIL 2 " (ob-run "VAR f: Files.File; res: INTEGER;" "f := Files.Old(\"missing.file\"); IF f = NIL THEN Str(\"NIL\") END; Files.Delete(\"missing.file\", res); Int(res)"))
      (is-equal "0 NIL " (ob-run "VAR f: Files.File; res: INTEGER;" "Files.Rename(\"Keep.File\", \"Kept.File\", res); Int(res); f := Files.Old(\"Keep.File\"); IF f = NIL THEN Str(\"NIL\") END"))
      (ob-run "VAR res: INTEGER;" "Files.Delete(\"Kept.File\", res)"))))

(deftest oberon-math-and-oberon-module
  (is-equal " 1.00000E+00            0  7.85398E-01 " (ob-run "" "Real(Math.exp(0.0)); Real(Math.ln(1.0) * 1.0 + 0.0 - 0.0); Real(Math.arctan(1.0))"))
  (is (ob-has (ob-error "" "Real(Math.sqrt(-1.0))") "negative"))
  (is (ob-has (ob-error "" "Real(Math.ln(0.0))") "not positive"))
  (is-equal "T " (ob-run "" "Bool(Math.pi > 3.14159)"))
  (is-equal "T " (ob-run "VAR t: INTEGER;" "t := Oberon.Time(); Bool(t >= 0)"))
  ;; Par: the text of the command line, and the position after the command name
  (is-equal "7 " (ob-run "" "Int(Oberon.Par.pos)"))
  (is-equal "1 " (ob-run "" "Int(ORD(Oberon.Par.text # NIL))")))

(deftest oberon-selection-and-this
  (oberon-set-selection "hello selected text" 6 14)
  (is-equal "T selected " (ob-run "VAR T: Texts.Text; beg, end, time: INTEGER; R: Texts.Reader; ch: CHAR; i: INTEGER;"
                                "Oberon.GetSelection(T, beg, end, time); Bool(time >= 0); IF time >= 0 THEN Texts.OpenReader(R, T, beg); FOR i := beg TO end - 1 DO Texts.Read(R, ch); Texts.Write(W, ch) END END; Texts.Write(W, \" \")"))
  (oberon-clear-selection)
  (is-equal "F " (ob-run "VAR T: Texts.Text; beg, end, time: INTEGER;" "Oberon.GetSelection(T, beg, end, time); Bool(time >= 0)")))

(deftest oberon-log-echo
  ;; text appended to Oberon.Log appears on standard output as well as in the log
  (oberon-clear-log)
  (let ((out (make-string-output-stream)))
    (oberon-compile-string (ob-source "" "Texts.WriteString(W, \"hello\"); Texts.WriteLn(W)"))
    (oberon-free "Tst")
    (let ((*standard-output* out)) (oberon-call "Tst.Run"))
    (is-equal (format nil "hello~%") (get-output-stream-string out))
    (is-equal (format nil "hello~%") (oberon-log-string))))
;;; ---- the examples of "Programming in Oberon" -------------------------------------------------------------------------

;;; The outputs printed in PIO (chapter 9), as lines with runs of blanks reduced to one.
(defparameter *pio-powers-of-2*
  (quote ("2 1 0.5"
    "4 2 0.25"
    "8 3 0.125"
    "16 4 0.0625"
    "32 5 0.03125"
    "64 6 0.015625"
    "128 7 0.0078125"
    "256 8 0.00390625"
    "512 9 0.001953125"
    "1024 10 0.0009765625"
    "2048 11 0.00048828125"
    "4096 12 0.000244140625"
    "8192 13 0.0001220703125"
    "16384 14 0.00006103515625"
    "32768 15 0.000030517578125"
    "65536 16 0.0000152587890625"
    "131072 17 0.00000762939453125"
    "262144 18 0.000003814697265625"
    "524288 19 0.0000019073486328125"
    "1048576 20 0.00000095367431640625"
    "2097152 21 0.000000476837158203125"
    "4194304 22 0.0000002384185791015625"
    "8388608 23 0.00000011920928955078125"
    "16777216 24 0.000000059604644775390625"
    "33554432 25 0.0000000298023223876953125"
    "67108864 26 0.00000001490116119384765625"
    "134217728 27 0.000000007450580596923828125"
    "268435456 28 0.0000000037252902984619140625"
    "536870912 29 0.00000000186264514923095703125"
    "1073741824 30 0.000000000931322574615478515625"
    "2147483648 31 0.0000000004656612873077392578125"
    "4294967296 32 0.00000000023283064365386962890625")))
(defparameter *pio-fractions*
  (quote ("2 0.5'0"
    "3 0.'3"
    "4 0.25'0"
    "5 0.2'0"
    "6 0.1'6"
    "7 0.'142857"
    "8 0.125'0"
    "9 0.'1"
    "10 0.1'0"
    "11 0.'09"
    "12 0.08'3"
    "13 0.'076923"
    "14 0.0'714285"
    "15 0.0'6"
    "16 0.0625'0"
    "17 0.'0588235294117647"
    "18 0.0'5"
    "19 0.'052631578947368421"
    "20 0.05'0"
    "21 0.'047619"
    "22 0.0'45"
    "23 0.'0434782608695652173913"
    "24 0.041'6"
    "25 0.04'0"
    "26 0.0'384615"
    "27 0.'037"
    "28 0.03'571428"
    "29 0.'0344827586206896551724137931"
    "30 0.0'3"
    "31 0.'032258064516129"
    "32 0.03125'0")))
(defparameter *pio-primes*
  (quote ("5 7 11 13 17 19 23 29 31 37"
    "41 43 47 53 59 61 67 71 73 79"
    "83 89 97 101 103 107 109 113 127 131"
    "137 139 149 151 157 163 167 173 179 181"
    "191 193 197 199 211 223 227 229 233 239"
    "241 251 257 263 269 271 277 281 283 293"
    "307 311 313 317 331 337 347 349 353 359"
    "367 373 379 383 389 397 401 409 419 421"
    "431 433 439 443 449 457 461 463 467 479"
    "487 491 499 503 509 521 523 541 547 557"
    "563 569 571 577 587 593 599 601 607 613"
    "617 619 631 641 643 647 653 659 661 673"
    "677 683 691 701 709 719 727 733 739 743"
    "751 757 761 769 773 787 797 809 811 821"
    "823 827 829 839 853 857 859 863 877 881"
    "883 887 907 911 919 929 937 941 947 953"
    "967 971 977 983 991 997 1009 1013 1019 1021"
    "1031 1033 1039 1049 1051 1061 1063 1069 1087 1091"
    "1093 1097 1103 1109 1117 1123 1129 1151 1153 1163"
    "1171 1181 1187 1193 1201 1213 1217 1223 1229 1231"
    "1237 1249 1259 1277 1279 1283 1289 1291 1297 1301"
    "1303 1307 1319 1321 1327 1361 1367 1373 1381 1399"
    "1409 1423 1427 1429 1433 1439 1447 1451 1453 1459"
    "1471 1481 1483 1487 1489 1493 1499 1511 1523 1531"
    "1543 1549 1553 1559 1567 1571 1579 1583 1597 1601")))

(defun ob-log-lines (names command &optional (n nil))
  (let ((lines (ob-lines (ob-example-out names command)))) (if n (subseq lines 0 (min n (length lines))) lines)))

(deftest oberon-pio-first-examples
  ;; chapter 2: the greatest common divisor, as a command taking its input from the text after the command
  (is-equal '("x = 12 y = 18 gcd = 6") (ob-log-lines '("Pattern") "Pattern.Gcd 12 18 ~"))
  (is-equal '("x = 12 y = 18 6 36") (ob-log-lines '("Pattern") "Pattern.gcdlcm 12 18 ~"))
  (is-equal '("6 36") (ob-log-lines '("Pattern") "Pattern.gcdlcm2 12 18 ~"))
  ;; chapter 6: PIO says  M.Power 5.0 2   2.0 5   3.0 3 ~  generates 25.0, 32.0, 27.0
  (let ((lines (ob-log-lines '("Pattern") "Pattern.Power 5.0 2    2.0 5   3.0 3 ~")))
    (is-equal '("x = 5.0000000E+00 i = 2 2.5000000E+01" "x = 2.0000000E+00 i = 5 3.2000000E+01" "x = 3.0000000E+00 i = 3 2.7000000E+01") lines))
  (is-equal (ob-log-lines '("Pattern") "Pattern.Power 5.0 2    2.0 5   3.0 3 ~") (ob-log-lines '("Pattern") "Pattern.PowerFast 5.0 2    2.0 5   3.0 3 ~"))
  ;; log2(1.5) = 0.5849625
  (is (ob-has (car (ob-log-lines '("Pattern") "Pattern.Log2 1.5 ~")) "5.84962"))
  ;; the damped oscillation: x = pi/16 steps, y = exp(-r x) cos x
  (let ((lines (ob-log-lines '("Pattern") "Pattern.Oscillation 3 0.5 ~")))
    (is-equal 4 (length lines))
    (is (ob-has (nth 1 lines) "1.9634953E-01 8.8907254E-01")))
  ;; chapter 7: the two sums of the harmonic series differ in single precision, the sum from the small terms is the better
  (let ((line (car (ob-log-lines '("Pattern") "Pattern.Harmonic 100000 ~"))))
    (is (ob-has line "1.2090851E+01 1.2090153E+01"))))

(deftest oberon-pio-chapter-9-tables
  ;; the powers of 2 and their reciprocals: PIO's table has N = 32, the program as printed (exp up to N-1) 31 of its lines
  (let ((lines (ob-log-lines '("Pattern") "Pattern.PowersOf2")))
    (is-equal 31 (length lines))
    (is-equal (subseq *pio-powers-of-2* 0 31) lines))
  (is-equal *pio-fractions* (ob-log-lines '("Pattern") "Pattern.Fractions"))
  (is-equal *pio-primes* (ob-log-lines '("Pattern") "Pattern.Primes")))

(deftest oberon-pio-arrays-and-procedures
  (let ((lines (ob-log-lines '("Arrays") "Arrays.Demo")))
    (is-equal "31 4 15 9 26 5 35 8" (nth 0 lines))
    (is-equal "sum = 133 min = 4 at 1" (nth 1 lines))
    (is-equal "4 5 8 9 15 26 31 35" (nth 2 lines))
    (is-equal "linear 26: 5 linear 27: 8 sentinel 27: 8" (nth 3 lines))
    (is-equal "binary 26: 5 binary 27: -1 b2: 1 0 b3: 1 0" (nth 4 lines))
    (is-equal "1.50 3.50 5.50 7.50 9.50 11.50 13.50 15.50" (nth 5 lines))
    (is-equal "found cat 2" (nth 8 lines)))
  (let ((lines (ob-log-lines '("Procedures") "Procedures.Demo")))
    (is-equal "exchange: a = 4 b = 3" (nth 0 lines))
    (is (ob-has (nth 1 lines) "1.5625000E+01 1.5625000E+01"))
    (is-equal "side effect: 10 9" (nth 3 lines))
    (is-equal "np(5) = 120 120" (nth 4 lines))
    (is-equal "Ada Lovelace 1815 L" (nth 5 lines))
    (is-equal "tree: 0 1 2 3 4 5 6" (nth 7 lines))
    ;; PIO: "integral(Math.sin, 0, 3.14159, 20) and integral(Math.exp, 0, 1, 20) yield 2.0020 and 1.7181"
    (is (ob-has (nth 9 lines) "2.002"))
    (is (ob-has (nth 9 lines) "1.7181"))))

(deftest oberon-pio-recursion
  (is-equal '("ABC BAC CBA BCA ACB CAB") (ob-log-lines '("Permute") "Permute.Go ABC ~"))
  ;; PIO: a+b -> ab+, a*b+c -> ab*c+, a+b*c -> abc*+, a*(b/[c-d]) -> abcd-/*
  (is-equal '("ab+" "ab*c+" "abc*+" "abcd-/*")
            (ob-log-lines '("Postfix") (format nil "Postfix.Parse a+b~%a*b+c~%a+b*c~%a*(b/[c-d]) ~~")))
  (let ((lines (ob-log-lines '("Queens") "Queens.Find")))
    (is-equal 92 (length lines))
    (is-equal "0 4 7 5 2 6 1 3" (car lines))
    (is-equal "7 3 0 2 5 1 6 4" (car (last lines)))))

(deftest oberon-pio-modules
  ;; chapter 20: two implementations of the definition of Buffer; the client sees the difference
  (is-equal '("1 2 3") (ob-log-lines '("Buffer" "BufferTest") "BufferTest.Run"))
  (is-equal '("3 2 1") (ob-log-lines '("BufferStack" "BufferTest") "BufferTest.Run"))
  ;; chapter 21: the cross reference generator
  (oberon-set-selection (format nil "MODULE M; (* a comment~% with words *) VAR x, y: INTEGER; s: ARRAY 8 OF CHAR;~%BEGIN x := 12; s := \"text here\"; y := x + x END M."))
  (let ((lines (ob-log-lines '("TableHandler" "XREF") "XREF.Scan ~")))
    (is-equal "1 MODULE M; (* a comment" (nth 0 lines))
    (is-equal "3 BEGIN x := 12; s := \"text here\"; y := x + x END M." (nth 2 lines))
    (is (member "M 3 1" lines :test #'string=))
    (is (member "x 3 3 3 2" lines :test #'string=))
    (is (member "y 3 2" lines :test #'string=))
    (is (not (member "comment" lines :test (lambda (a l) (and (>= (length l) 7) (string= a (subseq l 0 7))))))))
  (oberon-clear-selection)
  ;; chapter 22.4: the input conventions
  (oberon-set-marked-text (format nil "line one~%line two"))
  (is-equal '("line one" "line two") (ob-log-lines '("ProgramPattern") "ProgramPattern.SomeCommand *"))
  (oberon-set-selection "skip THIS" 5)
  (is-equal '("THIS") (ob-log-lines '("ProgramPattern") "ProgramPattern.SomeCommand @"))
  (oberon-clear-selection)
  (let ((dir (format nil "/tmp/ng-oberon-this-~D-~D/" (get-universal-time) (random 1000000))))
    (ensure-directories-exist dir)
    (with-open-file (o (format nil "~Ainput.text" dir) :direction :output :if-exists :supersede) (write-string (format nil "from a file~%second") o))
    (let ((*oberon-directory* dir))
      (is-equal '("from a file" "second") (ob-log-lines '("ProgramPattern") "ProgramPattern.SomeCommand input.text")))))

(deftest oberon-pio-objects
  ;; chapter 23: figures of several modules, handlers and messages
  (let ((lines (ob-log-lines '("Figures" "Rectangles" "Circles" "Blinkers" "FiguresDemo") "FiguresDemo.Run")))
    (is-equal '("draw:" "blinker at 9 9" "rectangle at 0 0 size 4 4" "circle at 5 5 radius 7" "rectangle at 10 20 size 30 40"
                "mark:" "rectangle marked: on" "circle marked: on" "rectangle marked: on"
                "moved, draw:" "blinker at 9 9" "rectangle at 100 -1 size 4 4" "circle at 105 4 radius 7" "rectangle at 110 19 size 30 40"
                "blink:" "blinker blinks with rhythm 3")
              lines)))

(deftest oberon-pio-files-and-texts
  (let ((dir (format nil "/tmp/ng-oberon-fd-~D-~D/" (get-universal-time) (random 1000000))))
    (ensure-directories-exist dir)
    (let ((*oberon-directory* dir))
      (let ((lines (ob-log-lines '("FileDemo") "FileDemo.Run")))
        (is-equal "sum of squares 385, length 48, 2.5 end" (car lines))
        (is-equal "scanned: name Squares, int 49, int -3, real 2.50000E+02, hex 255, class 0" (cadr lines))))))

;;; ---- compiling files, systems, the Listener ----------------------------------------------------------------------------------

(defun ob-tmp (name) (format nil "/tmp/ng-oberon-~D-~D-~A" (get-universal-time) (random 1000000) name))

(deftest oberon-files-and-attributes
  (is-equal '(:mode "OBERON" :package "MY-PKG") (let ((a (oberon-file-attributes "(* -*- Mode: Oberon; Package: my-pkg -*- *)
MODULE X; END X."))) (list :mode (getf a :mode) :package (getf a :package))))
  (is (oberon-source-file-p "foo/Bar.Mod")) (is (oberon-source-file-p "bar.mod")) (is (oberon-source-file-p "x.ob"))
  (is (not (oberon-source-file-p "x.pas")))
  (let ((path (ob-tmp "Loaded.Mod")))
    (with-open-file (o path :direction :output :if-exists :supersede)
      (write-string "MODULE Loaded; IMPORT Texts, Oberon; VAR W: Texts.Writer;
PROCEDURE Hello*; BEGIN Texts.WriteString(W, \"hi from a file\"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf) END Hello;
BEGIN Texts.OpenWriter(W) END Loaded." o))
    (is-equal '("Loaded") (oberon-load-file path))
    (oberon-clear-log)
    (let ((*standard-output* (make-string-output-stream))) (oberon-call "Loaded.Hello"))
    (is-equal (format nil "hi from a file~%") (oberon-log-string)))
  ;; a file with errors signals an error naming them, and defines nothing
  (let ((path (ob-tmp "Broken.Mod")))
    (with-open-file (o path :direction :output :if-exists :supersede) (write-string "MODULE Broken; VAR x: INTEGER; BEGIN x := TRUE END Broken." o))
    (is (ob-has (princ-to-string (handler-case (oberon-load-file path) (error (e) e))) "cannot be assigned"))
    (is (oberon-compiler-warnings path))
    (is (null (oberon-find-module "Broken")))))

(deftest oberon-compile-file-to-fasl
  (let* ((path (ob-tmp "Fasl.Mod")) (out (ob-tmp "Fasl.nfasl")))
    (with-open-file (o path :direction :output :if-exists :supersede)
      (write-string "MODULE Fasl; IMPORT Texts, Oberon; VAR W: Texts.Writer;
PROCEDURE Run*; BEGIN Texts.WriteString(W, \"compiled\"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf) END Run;
BEGIN Texts.OpenWriter(W) END Fasl." o))
    (is-equal out (oberon-compile-file path :output-file out))
    (is (probe-file out))
    (oberon-remove-module "Fasl")
    (load out)
    (is (oberon-find-module "Fasl"))
    (oberon-clear-log)
    (let ((*standard-output* (make-string-output-stream))) (oberon-call "Fasl.Run"))
    (is-equal (format nil "compiled~%") (oberon-log-string))))

(deftest oberon-listener-commands
  (let ((out (make-string-output-stream)))
    (let ((*standard-output* out))
      (oberon-compile-string "MODULE Cmds; IMPORT Texts, Oberon; VAR W: Texts.Writer; PROCEDURE Say*; BEGIN Texts.WriteString(W, \"said\"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf) END Say; BEGIN Texts.OpenWriter(W) END Cmds.")
      (execute-command-line "Oberon Call Cmds.Say")
      (execute-command-line "Show Oberon Modules")
      (execute-command-line "Free Oberon Module Cmds")
      (execute-command-line "Oberon Call Nonesuch.Run"))
    (let ((text (get-output-stream-string out)))
      (is (ob-has text "said"))
      (is (ob-has text "Cmds"))
      (is (ob-has text "Say"))
      (is (ob-has text "Texts"))
      (is (ob-has text "not compiled")))))

(deftest oberon-package-interface
  (is (fboundp (find-symbol "CALL" "OBERON")))
  (is-equal '("Texts") (list (car (member "Texts" (oberon-modules) :test #'string=))))
  (is (member "Files" (oberon-modules) :test #'string=))
  (is-equal :definition (omodule-kind (oberon-find-module "Math")))
  (let ((names (oberon-predeclared-identifiers)))
    (is (member "INTEGER" names :test #'string=)) (is (member "FLOOR" names :test #'string=)) (is (member "INCL" names :test #'string=))))

;;; ---- Oberon mode -----------------------------------------------------------------------------------------------------------

(defun ob-editor ()
  (multiple-value-bind (wm ed) (make-editor-wm)
    (setf (buffer-mode (ed-buffer ed)) 'oberon-mode)
    (values wm ed (ed-buffer ed))))

(defun ob-point (b) (cons (point-line b) (point-col b)))

(defparameter *ob-demo-buffer* "MODULE Demo;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer;
      n: INTEGER;

  PROCEDURE Run*;
    VAR i: INTEGER;
  BEGIN
    FOR i := 0 TO 2 DO
      Texts.WriteInt(W, i, 2)
    END;
    CASE n OF
      0: n := 1
    | 1: n := 2
    ELSE n := 0
    END;
    Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Demo.")

(deftest oberon-mode-basics
  (is-equal 'oberon-mode (file-mode-for "/tmp/x/Texts.Mod"))
  (is-equal 'oberon-mode (file-mode-for "prog.mod"))
  (is-equal 'oberon-mode (file-mode-for "prog.ob"))
  (is-equal 'pascal-mode (file-mode-for "prog.pas"))
  (multiple-value-bind (spans state) (oberon-line-syntax "MODULE Foo; (* c *) VAR x: INTEGER; BEGIN Texts.Write(W, \"a\"); x := TRUE END Foo." nil)
    (is-equal nil state)
    (is (member '(0 6 :builtin) spans :test #'equal))
    (is (member '(7 10 :defname) spans :test #'equal))
    (is (member '(12 19 :comment) spans :test #'equal))
    (is (member '(20 23 :builtin) spans :test #'equal))
    (is (member '(27 34 :keyword) spans :test #'equal))
    (is (member :string (mapcar #'caddr spans)))
    (is (member :constant (mapcar #'caddr spans))))
  ;; comments nest, and span lines
  (is-equal 2 (nth-value 1 (oberon-line-syntax "x (* a (* b" nil)))
  (is-equal 1 (nth-value 1 (oberon-line-syntax "c *) d" 2)))
  (is-equal nil (nth-value 1 (oberon-line-syntax "e *) f" 1)))
  (is-equal '((0 8 :comment)) (oberon-line-syntax "still *) x" 1))
  (multiple-value-bind (wm ed b) (ob-editor)
    ;; typing a module with LINE (C-j) indents it
    (dolist (l '("MODULE Demo;" "IMPORT Texts, Oberon;" "VAR W: Texts.Writer;" "n: INTEGER;" ""
                 "PROCEDURE Run*;" "VAR i: INTEGER;" "BEGIN" "FOR i := 0 TO 2 DO" "Texts.WriteInt(W, i, 2)" "END;"
                 "CASE n OF" "0: n := 1" "| 1: n := 2" "ELSE n := 0" "END;" "Texts.Append(Oberon.Log, W.buf)" "END Run;" ""
                 "BEGIN Texts.OpenWriter(W)"))
      (ed-type wm l) (ed-keys wm "C-j"))
    (ed-type wm "END Demo.") (ed-keys wm "<tab>")
    (is-equal *ob-demo-buffer* (buffer-string b))
    (is (plusp (count-screen-rows wm "(Oberon)")))
    ;; C-c C-c compiles the module around point
    (buf-goto b 8 6)
    (ed-keys wm "C-c C-c")
    (is-equal "Demo compiled" (ed-message ed))
    (is (oberon-find-module "Demo"))
    ;; C-c C-x calls the command: here the exported procedure around point
    (ed-keys wm "C-c C-x")
    (is (ob-has (buffer-string (find "*Oberon Output*" (ed-buffers ed) :key #'buffer-name :test #'string=)) " 0 1 2"))
    (oberon-clear-log)
    (ed-switch-to-buffer ed b)                ; showing the output made its buffer the current one
    ;; LINE reports a syntax error in the line it ends
    (buffer-set-text b "MODULE e; VAR j: INTEGER; BEGIN") (buf-goto b 0 (length (buf-line b 0)))
    (ed-keys wm "C-j") (ed-type wm "j := + ;") (ed-keys wm "C-j")
    (is (ob-has (ed-message ed) "Expression expected"))))

(deftest oberon-mode-units-and-errors
  (multiple-value-bind (wm ed b) (ob-editor)
    (buffer-set-text b *ob-demo-buffer*)
    (buf-goto b 10 8)
    (ed-keys wm "C-M-a") (is-equal '(5 . 2) (ob-point b))                  ; the procedure Run
    (ed-keys wm "C-M-a") (is-equal '(0 . 0) (ob-point b))                  ; the module
    (ed-keys wm "C-M-e") (is-equal '(20 . 9) (ob-point b))                 ; the end of the module
    (buf-goto b 10 8)
    (ed-keys wm "C-M-e") (is-equal '(17 . 10) (ob-point b))                ; the end of Run (past END Run;)
    (buf-goto b 10 8) (ed-keys wm "C-M-h")
    (is-equal '(5 . 2) (ob-point b))
    ;; syntax errors
    (buffer-set-text b "MODULE e;
VAR x: INTEGER;
BEGIN
  x := ;
  x := 1 +
END e.")
    (buf-goto b 0 0)
    (ed-keys wm "C-c C-n") (is-equal 3 (point-line b))
    (is (ob-has (ed-message ed) "Expression expected"))
    (ed-keys wm "C-c C-n") (is-equal 5 (point-line b))
    (ed-keys wm "C-c C-p") (is-equal 3 (point-line b))
    ;; compiling a buffer with errors makes them possibilities (C-. visits them)
    (ed-keys wm "C-c C-b")
    (is (ob-has (ed-message ed) "error"))
    (ed-keys wm "C-c C-w")
    (is (ob-has (ed-message ed) "")))
  (oberon-remove-module "e"))

(deftest oberon-mode-templates-and-completion
  (multiple-value-bind (wm ed b) (ob-editor)
    (ed-type wm "IF") (ed-keys wm "C-c C-t")
    (is-equal (format nil "IF  THEN~%  ~%END") (buffer-string b))
    (is-equal '(0 . 3) (ob-point b))
    (buffer-set-text b "") (ed-type wm "  WHILE") (ed-keys wm "C-c C-t")
    (is-equal (format nil "  WHILE  DO~%    ~%  END") (buffer-string b))
    (buffer-set-text b "") (ed-type wm "FOO") (ed-keys wm "C-c C-t")
    (is (ob-has (ed-message ed) "No template"))
    (buffer-set-text b "") (ed-type wm "REPE") (ed-keys wm "M-<tab>")
    (is-equal "REPEAT" (buffer-string b))
    (buffer-set-text b "") (ed-type wm "FLO") (ed-keys wm "M-<tab>")
    (is-equal "FLOOR" (buffer-string b))
    (buffer-set-text b "") (ed-type wm "IN") (ed-keys wm "M-<tab>")
    (is (ob-has (ed-message ed) "INC"))))

;;; ---- more of the language ---------------------------------------------------------------------------------------------------

(deftest oberon-byte-and-misc
  (is-equal "200 201 " (ob-run "VAR b: BYTE; n: INTEGER;" "b := 200; Int(b); INC(b); Int(b)"))
  (is (ob-has (ob-error "VAR b: BYTE; n: INTEGER;" "n := 300; b := n") "out of the range of BYTE"))
  (is (ob-has (ob-error "VAR b: BYTE;" "b := 255; INC(b)") "out of the range of BYTE"))
  (is-equal "7 " (ob-run "VAR b: BYTE; n: INTEGER;" "b := 7; n := b; Int(n)"))
  (is-equal "3 2.5 " (ob-run "" "Int(ABS(-3)); Texts.WriteRealFix(W, ABS(-2.5), 1, 1); Texts.Write(W, \" \")"))
  (is-equal "T " (ob-run "" "ASSERT(1 + 1 = 2); Bool(TRUE)"))
  (is (ob-has (ob-error "" "ASSERT(1 + 1 = 3)") "Assertion failed"))
  (is (ob-has (ob-error "" "ASSERT(FALSE, 17)") "17"))
  (is-equal "5 " (ob-run "CONST S = \"hello\";" "Int(LEN(S))"))
  (is-equal "2147483647 " (ob-run "CONST Max = 7FFFFFFFH;" "Int(Max)"))
  (is-equal "9 " (ob-run "CONST N = 3; M = N * N;" "Int(M)"))
  ;; scopes: a local hides a global, and each is its own
  (is-equal "1 2 1 " (ob-run "VAR x: INTEGER; PROCEDURE P; VAR x: INTEGER; BEGIN x := 2; Int(x) END P;" "x := 1; Int(x); P; Int(x)"))
  ;; a procedure must be declared before it is used
  (is (ob-has (car (ob-errors "PROCEDURE A; BEGIN B END A; PROCEDURE B; BEGIN END B;" "A")) "B is not declared")))

(deftest oberon-structure-copies
  ;; arrays of records, records of arrays: copied deeply, pointers shared
  (is-equal "1 5 1 " (ob-run "TYPE P = POINTER TO R; R = RECORD v: INTEGER; arr: ARRAY 2 OF INTEGER; link: P END; VAR a, b: R; q: P;"
                             "a.v := 1; a.arr[1] := 5; NEW(q); q.v := 1; a.link := q; b := a; a.arr[1] := 9; Int(b.v); Int(b.arr[1]); b.link.v := 1; Int(a.link.v)"))
  (is-equal "9 5 " (ob-run "TYPE R = RECORD v: INTEGER END; VAR a, b: ARRAY 2 OF R;"
                           "a[1].v := 5; b := a; a[1].v := 9; Int(a[1].v); Int(b[1].v)"))
  ;; a record compared field by field by hand; value parameters of record type share the record (read-only)
  (is-equal "3 " (ob-run "TYPE R = RECORD v: INTEGER END; VAR r: R; PROCEDURE Get(x: R): INTEGER; BEGIN RETURN x.v END Get;" "r.v := 3; Int(Get(r))"))
  ;; an extension passed to a VAR parameter of its base, which sees only the base fields
  (is-equal "4 " (ob-run "TYPE B = RECORD x: INTEGER END; E = RECORD (B) y: INTEGER END; VAR e: E; PROCEDURE Set(VAR b: B); BEGIN b.x := 4 END Set;" "Set(e); Int(e.x)"))
  ;; a record that has a procedure variable and a pointer to itself
  (is-equal "2 " (ob-run "TYPE N = POINTER TO ND; ND = RECORD next: N; f: PROCEDURE(n: N): INTEGER END; VAR a, b: N; PROCEDURE Count(n: N): INTEGER; VAR c: INTEGER; BEGIN c := 0; WHILE n # NIL DO INC(c); n := n.next END; RETURN c END Count;"
                         "NEW(a); NEW(b); a.next := b; a.f := Count; Int(a.f(a))")))

(deftest oberon-more-errors
  (flet ((err (decls body part) (let ((es (ob-errors decls body))) (and es (ob-has (car es) part)))))
    (is (not (err "PROCEDURE O; BEGIN END O; TYPE F = PROCEDURE; VAR f: F;" "f := O" "")))
    (is (err "TYPE F = PROCEDURE; VAR f: F; PROCEDURE O; PROCEDURE I; BEGIN END I; BEGIN f := I END O;" "" "declared inside another procedure"))
    (is (err "VAR p: POINTER TO RECORD x: INTEGER END; n: INTEGER;" "n := p IS INTEGER" "not an extension"))
    (is (err "VAR n: INTEGER;" "IF n IS INTEGER THEN END" "IS needs a record or pointer"))
    (is (err "VAR s: SET;" "s := {1} + 2" "cannot be applied"))
    (is (err "VAR a: ARRAY 3 OF CHAR;" "a[0] := 300" "cannot be assigned"))
    (is (err "" "Texts.WriteInt(W, 1)" "takes 3 arguments"))
    (is (err "VAR n: INTEGER;" "Texts.WriteInt(W, n, \"x\")" "cannot be passed"))
    (is (err "PROCEDURE P(a: ARRAY OF INTEGER); BEGIN END P; VAR r: ARRAY 2 OF REAL;" "P(r)" "cannot be passed"))
    (is (err "TYPE T = RECORD (Nonesuch) x: INTEGER END;" "" "Nonesuch"))
    (is (err "TYPE T = INTEGER; VAR x: T;" "x := T" "is not a value"))
    (is (err "VAR x: INTEGER;" "x := Texts" "is not a value"))
    (is (err "CONST c = Math.sqrt(2.0);" "" "Not a constant"))
    (is (err "VAR n: INTEGER; CONST c = n;" "" "is not a constant"))
    (is (err "VAR a: ARRAY -1 OF INTEGER;" "" "negative"))))
