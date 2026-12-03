;;;; notebook-source-tests.lisp -- taking C and Pascal cells apart.

(in-package :cl)

(defun %nbs-kinds (chunks) (mapcar #'car chunks))
(defun %nbs-c (&rest lines) (%nb-c-chunks (join-lines lines)))

(deftest notebook-c-chunks
  ;; the cell from the bug report: a definition, then a bare expression
  (let ((c (%nbs-c "int addtwo(int x) {" "    return x+2;" "}" "addtwo(5);")))
    (is-equal '(:decl :stmt) (%nbs-kinds c))
    (is (search "return x+2;" (cdr (first c))))
    (is-equal "addtwo(5);" (cdr (second c))))
  (is-equal '(:stmt) (%nbs-kinds (%nbs-c "addtwo(5)")))                                  ; no final semicolon
  (is-equal '(:decl :decl :stmt :stmt) (%nbs-kinds (%nbs-c "#include <stdio.h>" "int n = 3;" "n = n + 1;" "n * 2")))
  ;; struct, enum, initialisers and typedefs end at the semicolon after the brace
  (is-equal '(:decl :decl :decl :decl)
            (%nbs-kinds (%nbs-c "struct point { int x; int y; };" "enum color { RED, GREEN };" "int table[] = {1, 2, 3};" "typedef struct { int a; } pair;")))
  (is-equal '(:decl :decl :stmt) (%nbs-kinds (%nbs-c "struct s { int a; } v;" "pair p;" "p.a = 1;")))
  (is-equal '(:decl :stmt) (%nbs-kinds (%nbs-c "size_t count = 0;" "count++;")))          ; a typedef name starts a declaration
  (is-equal '(:decl :stmt) (%nbs-kinds (%nbs-c "FILE *f;" "f = 0;")))
  ;; control statements are statements, with their whole block
  (let ((c (%nbs-c "int total = 0;" "for (int i = 0; i < 3; i++) { total += i; }" "if (total > 2) { total = 1; } else { total = 2; }" "total")))
    (is-equal '(:decl :stmt :stmt :stmt) (%nbs-kinds c))
    (is (search "else" (cdr (third c)))))
  (is-equal '(:stmt) (%nbs-kinds (%nbs-c "do { x++; } while (x < 3);")))
  (is-equal '(:stmt :stmt) (%nbs-kinds (%nbs-c "{ int t = 1; t++; }" "x")))                ; a bare block
  ;; semicolons and braces inside strings, characters, comments and parentheses do not split
  (let ((c (%nbs-c "char *s = \"a;b}{\";" "/* int fake(void) { } */ char q = ';';" "// nothing;" "for (;;) break;")))
    (is-equal '(:decl :decl :stmt) (%nbs-kinds c)))
  (is-equal '(:decl :decl) (%nbs-kinds (%nbs-c "#define MAX(a, b) \\" "   ((a) > (b) ? (a) : (b))" "int z;")))
  (is-equal '(:decl :decl :stmt) (%nbs-kinds (%nbs-c "int sq(int x) { return x * x; }" "static const int k = 2;" "sq(k)")))
  (is-equal '(:stmt) (%nbs-kinds (%nbs-c "(1 + 2) * 3")))
  (is-equal '(:stmt) (%nbs-kinds (%nbs-c "\"hello\"")))
  (is-equal nil (%nb-c-chunks "")) (is-equal nil (%nb-c-chunks "  /* only a comment */ // another
")))

(defun %nbs-pas (&rest lines) (multiple-value-list (%nb-pas-split (join-lines lines))))

(deftest notebook-pascal-split
  (is-equal :program (first (%nbs-pas "program p;" "begin end.")))
  (is-equal :program (first (%nbs-pas "{ a comment } unit u;" "interface" "implementation" "end.")))
  ;; declarations only
  (let ((r (%nbs-pas "function sq(x: integer): integer;" "begin" "  sq := x * x" "end;")))
    (is-equal :none (first r)) (is (search "sq := x * x" (second r))) (is-equal "" (third r)))
  ;; a bare expression after a function
  (let ((r (%nbs-pas "function sq(x: integer): integer;" "begin sq := x * x end;" "sq(7)")))
    (is-equal :stmts (first r)) (is-equal "sq(7)" (string-trim " " (third r))) (is (search "begin sq" (second r))))
  ;; var sections end where the statements start
  (let ((r (%nbs-pas "var a, b: integer;" "    s: string;" "a := 1;" "b := a + 1;" "writeln(b)")))
    (is-equal :stmts (first r)) (is (search "s: string;" (second r))) (is (search "a := 1;" (third r))) (is (not (search "var" (third r)))))
  ;; var, procedure and a main block
  (let ((r (%nbs-pas "var i: integer;" "procedure show(n: integer);" "begin writeln(n) end;" "begin" "  for i := 1 to 3 do show(i)" "end.")))
    (is-equal :block (first r)) (is (search "procedure show" (second r))) (is (search "for i := 1" (third r))))
  ;; nested routines, records, const, type
  (let ((r (%nbs-pas "const pi2 = 6.28;" "type pt = record x, y: real; end;" "var origin: pt;"
                     "function outer(n: integer): integer;" "  function inner(m: integer): integer;" "  begin inner := m + 1 end;"
                     "begin outer := inner(n) * 2 end;" "outer(4)")))
    (is-equal :stmts (first r)) (is (search "inner := m + 1" (second r))) (is-equal "outer(4)" (string-trim " " (third r))))
  ;; a forward declaration and a procedure with var parameters
  (let ((r (%nbs-pas "procedure later(var n: integer); forward;" "procedure swap(var a, b: integer);" "var t: integer;" "begin t := a; a := b; b := t end;" "x := 1")))
    (is-equal :stmts (first r)) (is (search "swap" (second r))) (is-equal "x := 1" (string-trim " " (third r))))
  (is-equal :none (first (%nbs-pas "")))
  (is-equal :stmts (first (%nbs-pas "writeln('hi')")))
  (is-equal "" (second (%nbs-pas "writeln('hi')"))))

(deftest notebook-pascal-last-statement-and-names
  (multiple-value-bind (before last) (%nb-pas-split-last "a := 1; b := 2; writeln(a + b)")
    (is-equal "a := 1; b := 2;" (string-trim " " before)) (is-equal "writeln(a + b)" last))
  (multiple-value-bind (before last) (%nb-pas-split-last "sq(7);")
    (is-equal "" before) (is-equal "sq(7)" last))
  (multiple-value-bind (before last) (%nb-pas-split-last (join-lines (list "for i := 1 to 3 do begin write(i); write(';') end;" "i * 2")))
    (is (search "end;" before)) (is-equal "i * 2" last))                         ; the begin/end and the string hide semicolons
  (multiple-value-bind (before last) (%nb-pas-split-last "case x of 1: a := 1; 2: a := 2 end; a")
    (is (search "end;" before)) (is-equal "a" last))
  (multiple-value-bind (before last) (%nb-pas-split-last "") (is-equal "" before) (is-equal "" last))
  (is-equal '("sq" "show") (%nb-pas-routine-names "function sq(x: integer): integer; begin end; procedure show; begin end;"))
  (is-equal nil (%nb-pas-routine-names "var f: procedure; type g = function(x: integer): integer;")))

(deftest notebook-fortran-split
  ;; lines are moved into fixed format
  (is-equal "      PRINT *, 1" (%nb-f77-normalize-line "PRINT *, 1"))
  (is-equal "      PRINT *, 1" (%nb-f77-normalize-line "  PRINT *, 1"))
  (is-equal "      X = 1" (%nb-f77-normalize-line "      X = 1"))
  (is-equal "   10 CONTINUE" (%nb-f77-normalize-line "10 CONTINUE"))
  (is-equal "   10 CONTINUE" (%nb-f77-normalize-line "   10 CONTINUE"))
  (is-equal "C a comment" (%nb-f77-normalize-line "C a comment"))
  (is-equal "      CALL HI" (%nb-f77-normalize-line "CALL HI"))                           ; CALL is not a comment
  (is-equal "     & + 2" (%nb-f77-normalize-line "     & + 2"))                             ; a continuation line stays
  (is-equal "      PRINT *, 1" (%nb-f77-normalize-line (format nil "~CPRINT *, 1" #\Tab)))
  (is-equal "" (%nb-f77-normalize-line "   "))
  ;; units and statements
  (multiple-value-bind (units bare) (%nb-f77-split (join-lines (list "SUBROUTINE HI" "PRINT *, 'hi'" "END" "REAL FUNCTION SQ(X)" "REAL X" "SQ = X * X" "END" "SQ(3.0)")))
    (is (search "      SUBROUTINE HI" units)) (is (search "      SQ = X * X" units)) (is (not (search "SQ(3.0)" units)))
    (is-equal "      SQ(3.0)" bare))
  (multiple-value-bind (units bare) (%nb-f77-split (join-lines (list "PROGRAM P" "PRINT *, 1" "END")))
    (is (search "PROGRAM P" units)) (is-equal "" bare))
  (multiple-value-bind (units bare) (%nb-f77-split (join-lines (list "X = 2" "PRINT *, X")))
    (is-equal "" units) (is-equal (join-lines (list "      X = 2" "      PRINT *, X")) bare))
  (multiple-value-bind (units bare) (%nb-f77-split (join-lines (list "C only a comment" "")))
    (is-equal "" units) (is-equal "" bare))
  ;; the last statement, and whether it is an expression
  (multiple-value-bind (before last) (%nb-f77-split-last (join-lines (list "      X = 1" "      SQ(2.0)")))
    (is-equal "      X = 1" before) (is-equal "SQ(2.0)" (%nb-f77-expression last)))
  (flet ((expr (&rest lines) (nth-value 1 (%nb-f77-split-last (join-lines lines)))))
    (is-equal "K * 2" (%nb-f77-expression (expr "      K * 2")))
    (is-equal "1 + 2 + 3" (%nb-f77-expression (expr "      1 + 2" "     & + 3")))        ; a continued expression
    (is-equal nil (%nb-f77-expression (expr "      PRINT *, 1")))
    (is-equal nil (%nb-f77-expression (expr "      X = 3")))
    (is-equal nil (%nb-f77-expression (expr "      A(1) = 3")))
    (is-equal nil (%nb-f77-expression (expr "      CALL HI")))
    (is-equal nil (%nb-f77-expression (expr "      IF (X .GT. 1) PRINT *, X")))
    (is-equal nil (%nb-f77-expression (expr "      REAL X")))
    (is-equal "F(A, B)" (%nb-f77-expression (expr "      F(A, B)")))
    (is-equal nil (%nb-f77-expression nil))))

(defun %nbs-obn (&rest lines) (multiple-value-list (%nb-obn-split (join-lines lines))))

(deftest notebook-oberon-split
  (is-equal :module (first (%nbs-obn "MODULE M;" "BEGIN" "END M.")))
  (is-equal :module (first (%nbs-obn "(* a comment *) MODULE M;" "END M.")))
  ;; a procedure then an expression
  (let ((r (%nbs-obn "PROCEDURE Sq(x: INTEGER): INTEGER;" "BEGIN RETURN x * x" "END Sq;" "Sq(7)")))
    (is-equal :stmts (first r)) (is (search "END Sq;" (third r))) (is-equal "Sq(7)" (string-trim " " (fourth r))))
  ;; declarations only
  (let ((r (%nbs-obn "VAR a, b: INTEGER;" "PROCEDURE P;" "BEGIN a := 1 END P;")))
    (is-equal :none (first r)) (is (search "VAR a, b" (third r))))
  ;; imports, constants, types, a record, statements
  (let ((r (%nbs-obn "IMPORT Math;" "CONST k = 3;" "TYPE R = RECORD x, y: REAL END;" "VAR v: R;" "v.x := 1.5;" "Math.sin(v.x)")))
    (is-equal :stmts (first r)) (is-equal '("Math") (%nb-obn-import-names (second r)))
    (is (search "RECORD" (third r))) (is (not (search "v.x := 1.5" (third r)))) (is (search "v.x := 1.5;" (fourth r))))
  ;; nested constructs inside a procedure do not end it early
  (let ((r (%nbs-obn "PROCEDURE F(n: INTEGER): INTEGER;" "VAR i, s: INTEGER;" "BEGIN" "  FOR i := 1 TO n DO IF i > 2 THEN s := s + i END END;" "  WHILE s > 100 DO s := s - 1 END;" "  RETURN s" "END F;" "F(5)")))
    (is-equal :stmts (first r)) (is-equal "F(5)" (string-trim " " (fourth r))))
  ;; a nested procedure, and statements that start with an assignment
  (let ((r (%nbs-obn "PROCEDURE Outer;" "  PROCEDURE Inner; BEGIN END Inner;" "BEGIN Inner END Outer;" "x := 1")))
    (is-equal :stmts (first r)) (is (search "Inner" (third r))) (is-equal "x := 1" (string-trim " " (fourth r))))
  (is-equal :none (first (%nbs-obn "")))
  (is-equal :stmts (first (%nbs-obn "Texts.WriteString(W, \"hi\")")))
  (multiple-value-bind (before last) (%nb-obn-split-last "a := 1; IF a > 0 THEN b := 2; c := 3 END; a + 1")
    (is (search "END;" before)) (is-equal "a + 1" last))
  (multiple-value-bind (before last) (%nb-obn-split-last "Sq(7);") (is-equal "" before) (is-equal "Sq(7)" last))
  (is (%nb-obn-expression-p "Sq(7)")) (is (not (%nb-obn-expression-p "x := 1"))) (is (not (%nb-obn-expression-p "IF a THEN b END")))
  (is-equal '("Sq" "Cube") (%nb-obn-routine-names "PROCEDURE Sq(x: INTEGER): INTEGER; BEGIN RETURN x END Sq; PROCEDURE Cube; END Cube;"))
  (is-equal '("Texts" "Math") (%nb-obn-import-names "IMPORT Texts, Math;")))
