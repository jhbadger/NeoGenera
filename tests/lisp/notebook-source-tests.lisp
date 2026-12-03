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
