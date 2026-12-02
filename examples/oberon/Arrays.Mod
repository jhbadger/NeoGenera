(* N. Wirth, "Programming in Oberon", chapter 9: the examples with arrays -- clearing, sum and minimum, selection
   sort, linear search (also with a sentinel), the three binary searches, matrix multiplication and table search.
   Oberon.Call Arrays.Demo ~   runs them on small data and writes the results.  Correction of PIO: the last
   binary search tests a[j-1], see Binary3. *)
MODULE Arrays;
  IMPORT Texts, Oberon;
  CONST N = 8; M = 3; K = 2;
  VAR a: ARRAY N OF INTEGER;
    s: ARRAY N+1 OF INTEGER;     (* with room for a sentinel *)
    W: Texts.Writer;

  PROCEDURE Fill;
    VAR i: INTEGER;
  BEGIN (*unsorted data*)
    a[0] := 31; a[1] := 4; a[2] := 15; a[3] := 9; a[4] := 26; a[5] := 5; a[6] := 35; a[7] := 8
  END Fill;

  PROCEDURE Clear;
    VAR i: INTEGER;
  BEGIN FOR i := 0 TO N-1 DO a[i] := 0 END
  END Clear;

  PROCEDURE ClearRepeat;
    VAR i: INTEGER;
  BEGIN i := 0;
    REPEAT a[i] := 0; INC(i) UNTIL i = N
  END ClearRepeat;

  PROCEDURE WriteArray(VAR v: ARRAY OF INTEGER; n: INTEGER);
    VAR i: INTEGER;
  BEGIN
    FOR i := 0 TO n-1 DO Texts.WriteInt(W, v[i], 4) END ;
    Texts.WriteLn(W)
  END WriteArray;

  PROCEDURE SumAndMin;
    VAR i, k, sum, min: INTEGER;
  BEGIN
    sum := 0;
    FOR i := 0 TO N-1 DO sum := a[i] + sum END ;
    min := a[0]; k := 0;
    FOR i := 1 TO N-1 DO
      IF a[i] < min THEN k := i; min := a[k] END
    END ;
    Texts.WriteString(W, "sum ="); Texts.WriteInt(W, sum, 4);
    Texts.WriteString(W, " min ="); Texts.WriteInt(W, min, 4);
    Texts.WriteString(W, " at"); Texts.WriteInt(W, k, 2); Texts.WriteLn(W)
  END SumAndMin;

  PROCEDURE Sort;
    VAR i, j, k, min: INTEGER;
  BEGIN
    FOR i := 0 TO N-2 DO
      min := a[i]; k := i;
      FOR j := i TO N-1 DO
        IF a[j] < min THEN k := j; min := a[k] END
      END ;
      a[k] := a[i]; a[i] := min
    END
  END Sort;

  PROCEDURE Linear(x: INTEGER): INTEGER;
    VAR i: INTEGER;
  BEGIN i := 0;
    WHILE (i < N) & (a[i] # x) DO INC(i) END ;
    RETURN i
  END Linear;

  PROCEDURE Sentinel(x: INTEGER): INTEGER;
    VAR i: INTEGER;
  BEGIN
    s[N] := x; i := 0;
    WHILE s[i] # x DO INC(i) END ;
    RETURN i
  END Sentinel;

  PROCEDURE Binary1(x: INTEGER): INTEGER;   (* the index, or -1 *)
    VAR i, j, mid: INTEGER; found: BOOLEAN;
  BEGIN
    i := 0; j := N-1; found := FALSE;
    REPEAT mid := (i+j) DIV 2;
      IF x < a[mid] THEN j := mid -1
      ELSIF x > a[mid] THEN i := mid+1
      ELSE found := TRUE
      END
    UNTIL (i > j) OR found;
    IF ~found THEN mid := -1 END ;
    RETURN mid
  END Binary1;

  PROCEDURE Binary2(x: INTEGER): BOOLEAN;
    VAR i, j, mid: INTEGER;
  BEGIN
    i := 0; j := N-1;
    REPEAT mid := (i+j) DIV 2;
      IF x <= a[mid] THEN j := mid-1 END ;
      IF x >= a[mid] THEN i := mid+1 END
    UNTIL i > j;
    RETURN i > j+1
  END Binary2;

  PROCEDURE Binary3(x: INTEGER): BOOLEAN;
    VAR i, j, mid: INTEGER;
  BEGIN
    i := 0; j := N;
    REPEAT mid := (i+j) DIV 2;
      IF x < a[mid] THEN j := mid ELSE i := mid+1 END
    UNTIL i >= j;
    RETURN (j > 0) & (a[j-1] = x)    (*PIO writes (j < N) & (a[j] = x), which never finds x: the loop ends one past it*)
  END Binary3;

  PROCEDURE Matrices;
    VAR i, j, k: INTEGER; sum: REAL;
      p: ARRAY M, K OF REAL;
      q: ARRAY K, N OF REAL;
      c: ARRAY M, N OF REAL;
  BEGIN
    FOR i := 0 TO M-1 DO FOR j := 0 TO K-1 DO p[i, j] := FLT(i + j + 1) END END ;
    FOR i := 0 TO K-1 DO FOR j := 0 TO N-1 DO q[i, j] := FLT(i * j) + 0.5 END END ;
    FOR i := 0 TO M-1 DO
      FOR j := 0 TO N-1 DO
        sum := 0.0;
        FOR k := 0 TO K-1 DO
          sum := p[i, k]*q[k, j] + sum
        END ;
        c[i,j] := sum
      END
    END ;
    FOR i := 0 TO M-1 DO
      FOR j := 0 TO N-1 DO Texts.WriteRealFix(W, c[i, j], 8, 2) END ;
      Texts.WriteLn(W)
    END
  END Matrices;

  PROCEDURE TableSearch;
    CONST Wd = 5;
    VAR T: ARRAY 4, Wd OF CHAR; x: ARRAY Wd OF CHAR;
      i, j: INTEGER; b: BOOLEAN;
  BEGIN
    T[0] := "ape"; T[1] := "bear"; T[2] := "cat"; T[3] := "dog";
    x := "cat";
    i := 0;
    REPEAT j := 0;
      REPEAT b := T[i, j] # x[j]; INC(j)
      UNTIL b OR (j = Wd);
      INC(i)
    UNTIL ~b OR (i = 4);
    IF ~b THEN Texts.WriteString(W, "found "); Texts.WriteString(W, x); Texts.WriteInt(W, i-1, 2)
    ELSE Texts.WriteString(W, "not found") END ;
    Texts.WriteLn(W)
  END TableSearch;

  PROCEDURE Demo*;
    VAR i: INTEGER;
  BEGIN
    Fill; WriteArray(a, N); SumAndMin;
    Sort; WriteArray(a, N);
    FOR i := 0 TO N-1 DO s[i] := a[i] END ;
    Texts.WriteString(W, "linear 26:"); Texts.WriteInt(W, Linear(26), 3);
    Texts.WriteString(W, "  linear 27:"); Texts.WriteInt(W, Linear(27), 3);
    Texts.WriteString(W, "  sentinel 27:"); Texts.WriteInt(W, Sentinel(27), 3); Texts.WriteLn(W);
    Texts.WriteString(W, "binary 26:"); Texts.WriteInt(W, Binary1(26), 3);
    Texts.WriteString(W, "  binary 27:"); Texts.WriteInt(W, Binary1(27), 3);
    Texts.WriteString(W, "  b2:"); Texts.WriteInt(W, ORD(Binary2(26)), 2); Texts.WriteInt(W, ORD(Binary2(27)), 2);
    Texts.WriteString(W, "  b3:"); Texts.WriteInt(W, ORD(Binary3(26)), 2); Texts.WriteInt(W, ORD(Binary3(27)), 2); Texts.WriteLn(W);
    Matrices; TableSearch;
    ClearRepeat; WriteArray(a, N); Fill; Clear; WriteArray(a, N);
    Texts.Append(Oberon.Log, W.buf)
  END Demo;

BEGIN Texts.OpenWriter(W)
END Arrays.
