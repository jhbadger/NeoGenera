(* N. Wirth, "Programming in Oberon", chapters 10-18: procedures and parameters, function procedures, recursion,
   records, lists and trees, and procedure types.  Oberon.Call Procedures.Demo ~  writes what the tutorial says each
   of them computes.  Corrections of PIO's text: np's recursive version is written n := n * np(n-1) (PIO's
   RETURN n := ... is not Oberon-07), and integral converts with FLT, which PIO's own rule "no mixed operands" asks for. *)
MODULE Procedures;
  IMPORT Texts, Oberon, Math;
  CONST N = 5;
  TYPE Vector = ARRAY N OF REAL;
    Function = PROCEDURE (x: REAL): REAL;
    Date = RECORD day, month, year: INTEGER END ;
    Person = RECORD
      firstName, lastName: ARRAY 32 OF CHAR;
      male: BOOLEAN;
      idno: INTEGER;
      birth: Date
    END ;
    List = POINTER TO ListDesc;
    ListDesc = RECORD key: INTEGER; next: List END ;
    Tree = POINTER TO TreeNode;
    TreeNode = RECORD key: INTEGER; left, right: Tree END ;
  VAR W: Texts.Writer;
    n: INTEGER;       (*counts the calls of square*)
    root: Tree;

  PROCEDURE exchange(VAR x, y: INTEGER);
    VAR z: INTEGER;
  BEGIN z := x; x := y; y := z
  END exchange;

  PROCEDURE ComputePower(VAR z: REAL; x: REAL; i: INTEGER);
  BEGIN z := 1.0;
    WHILE i > 0 DO
      IF ODD(i) THEN z := z*x END;
      x := x*x; i := i DIV 2
    END
  END ComputePower;

  PROCEDURE power(x: REAL; i: INTEGER): REAL;
    VAR z: REAL;
  BEGIN z := 1.0;
    WHILE i > 0 DO
      IF ODD(i) THEN z := z*x END;
      x := x*x; i := i DIV 2
    END;
    RETURN z
  END power;

  PROCEDURE sum(a: Vector; n: INTEGER): REAL;
    VAR i: INTEGER; s: REAL;
  BEGIN s := 0.0;
    FOR i := 0 TO n-1 DO s := a[i] + s END ;
    RETURN s
  END sum;

  PROCEDURE sumOpen(x: ARRAY OF REAL): REAL;
    VAR i: INTEGER; s: REAL;
  BEGIN s := 0.0;
    FOR i := 0 TO LEN(x)-1 DO s := x[i] + s END ;
    RETURN s
  END sumOpen;

  PROCEDURE square(x: INTEGER): INTEGER;
  BEGIN INC(n); RETURN x*x
  END square;

  PROCEDURE npRec(n: INTEGER): INTEGER;
  BEGIN
    IF n <= 1 THEN n := 1
    ELSE n := n * npRec(n-1)
    END ;
    RETURN n
  END npRec;

  PROCEDURE np(n: INTEGER): INTEGER;
    VAR p: INTEGER;
  BEGIN p := 1;
    WHILE n > 1 DO p := n*p; DEC(n) END ;
    RETURN p
  END np;

  PROCEDURE search(VAR p: Tree; x: INTEGER): Tree;
    VAR q: Tree;
  BEGIN
    IF p # NIL THEN
      IF p.key < x THEN
        q := search (p.right, x)
      ELSIF p.key > x THEN
        q := search (p^.left, x)
      ELSE
        q := p
      END
    ELSE (*not found, hence insert*)
      NEW(q); q.key := x; q.left := NIL; q.right := NIL;
      p := q
    END ;
    RETURN q
  END search;

  PROCEDURE inorder(p: Tree);
  BEGIN
    IF p # NIL THEN inorder(p.left); Texts.WriteInt(W, p.key, 3); inorder(p.right) END
  END inorder;

  PROCEDURE integral (f: Function; a, b: REAL; n: INTEGER): REAL;
    VAR i: INTEGER; sum, dx: REAL;
  BEGIN dx := (b-a)/FLT(n); sum := 0.0;
    FOR i := 0 TO n-1 DO sum := f(a + FLT(i)*dx + 0.5*dx) + sum END ;
    RETURN sum * dx
  END integral;

  PROCEDURE Demo*;
    VAR a, b, i, m: INTEGER; u: REAL; v: Vector;
      p1: Person; first, p: List; found: Tree; d1: Date; f: Function;
  BEGIN
    a := 3; b := 4; exchange(a, b);
    Texts.WriteString(W, "exchange: a ="); Texts.WriteInt(W, a, 2); Texts.WriteString(W, " b ="); Texts.WriteInt(W, b, 2); Texts.WriteLn(W);
    ComputePower(u, 2.5, 3); Texts.WriteString(W, "2.5^3 = "); Texts.WriteReal(W, u, 14);
    Texts.WriteReal(W, power(2.5, 3), 14); Texts.WriteLn(W);
    FOR i := 0 TO N-1 DO v[i] := FLT(i+1) END ;
    Texts.WriteString(W, "sum: "); Texts.WriteReal(W, sum(v, N), 14); Texts.WriteReal(W, sum(v, 3), 14);
    Texts.WriteReal(W, sumOpen(v), 14); Texts.WriteLn(W);
    n := 0; m := 3;
    (*PIO: square(m) + n and n + square(m) differ because square has a side effect*)
    a := square(m) + n; n := 0; b := n + square(m);
    Texts.WriteString(W, "side effect: "); Texts.WriteInt(W, a, 3); Texts.WriteInt(W, b, 3); Texts.WriteLn(W);
    Texts.WriteString(W, "np(5) = "); Texts.WriteInt(W, npRec(5), 4); Texts.WriteInt(W, np(5), 4); Texts.WriteLn(W);
    (*records*)
    p1.firstName := "Ada"; p1.lastName := "Lovelace"; p1.male := FALSE; p1.idno := 1815;
    d1.day := 10; d1.month := 12; d1.year := 1815; p1.birth := d1;
    Texts.WriteString(W, p1.firstName); Texts.Write(W, " "); Texts.WriteString(W, p1.lastName);
    Texts.WriteInt(W, p1.birth.year, 6); Texts.Write(W, " "); Texts.Write(W, p1.lastName[0]); Texts.WriteLn(W);
    (*a list built by insertion at the front, then searched*)
    first := NIL;
    FOR i := 1 TO 4 DO NEW(p); p.key := 10*i; p.next := first; first := p END ;
    p := first;
    WHILE (p # NIL) & (p.key # 20) DO p := p.next END ;
    Texts.WriteString(W, "list search 20: "); IF p # NIL THEN Texts.WriteString(W, "found") ELSE Texts.WriteString(W, "no") END ;
    Texts.WriteLn(W);
    (*a binary tree*)
    root := NIL;
    FOR i := 0 TO 6 DO found := search(root, (i * 4) MOD 7) END ;
    Texts.WriteString(W, "tree: "); inorder(root); Texts.WriteLn(W);
    (*procedure types*)
    f := Math.sin;
    Texts.WriteString(W, "f(0.5) = "); Texts.WriteReal(W, f(0.5), 14); Texts.WriteLn(W);
    Texts.WriteString(W, "integral sin 0..pi: "); Texts.WriteRealFix(W, integral(Math.sin, 0, 3.14159, 20), 8, 4);
    Texts.WriteString(W, "   exp 0..1: "); Texts.WriteRealFix(W, integral(Math.exp, 0, 1, 20), 8, 4); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Demo;

BEGIN Texts.OpenWriter(W)
END Procedures.
