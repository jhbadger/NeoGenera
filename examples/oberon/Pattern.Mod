(* Examples from N. Wirth, "Programming in Oberon" (PIO), chapters 2, 6, 7 and 9: the commands that the tutorial
   embeds in "module Pattern".  Run them with, for example,  (oberon-call "Pattern.Gcd 12 18 ~")  or by typing
   Oberon.Call Pattern.Gcd 12 18 ~  in the Listener.  The text is PIO's, with these corrections of misprints:
   Texts,OpenWriter -> Texts.OpenWriter;  the second Power is called PowerFast, because a module cannot have two
   procedures of one name;  Oscillation's dx is the constant PIO gives. *)
MODULE Pattern;
  IMPORT Texts, Oberon, Math;
  VAR W: Texts.Writer;

  PROCEDURE Gcd*;
    VAR x, y: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); x := S.i; Texts.WriteString(W, " x ="); Texts.WriteInt(W, x, 6);
    Texts.Scan(S); y := S.i; Texts.WriteString(W, " y ="); Texts.WriteInt(W, y, 6);
    WHILE x # y DO
      IF x > y THEN x := x-y ELSE y := y-x END
    END;
    Texts.WriteString(W, " gcd ="); Texts.WriteInt(W, x, 6); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Gcd;

  PROCEDURE gcdlcm*;
    VAR x, y, u, v: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); x := S.i; Texts.WriteString(W, " x ="); Texts.WriteInt(W, x, 6);
    Texts.Scan(S); y := S.i; Texts.WriteString(W, " y ="); Texts.WriteInt(W, y, 6);
    u := x; v := y;
    WHILE x # y DO
      (*gcd(x,y) = gcd(x0,y0), x*v + y*u = 2*x0*y0*)
      IF x > y THEN x := x - y; u := u + v
      ELSE y := y - x; v := v + u
      END
    END ;
    Texts.WriteInt(W, x, 6); Texts.WriteInt(W, (u+v) DIV 2, 6); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END gcdlcm;

  PROCEDURE gcdlcm2*;   (* the extended while statement of PIO 6.2 *)
    VAR x, y, u, v: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); x := S.i;
    Texts.Scan(S); y := S.i;
    u := x; v := y;
    WHILE x > y DO x := x - y; u := u + v
    ELSIF x < y DO y := y - x; v := v + u
    END ;
    Texts.WriteInt(W, x, 6); Texts.WriteInt(W, (u+v) DIV 2, 6); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END gcdlcm2;

  PROCEDURE Power*;
    VAR i: INTEGER; x, z: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S);
    WHILE S.class = Texts.Real DO
      x := S.x; Texts.WriteString(W, " x ="); Texts.WriteReal(W, x, 16);
      Texts.Scan(S); i := S.i; Texts.WriteString(W, " i ="); Texts.WriteInt(W, i, 4);
      z := 1.0;
      WHILE i > 0 DO
        (* z * x^i = x0^i0 *)
        z := z*x; i := i-1
      END ;
      Texts.WriteReal(W, z, 16); Texts.WriteLn(W); Texts.Scan(S)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Power;

  PROCEDURE PowerFast*;
    VAR i: INTEGER; x, z: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S);
    WHILE S.class = Texts.Real DO
      x := S.x; Texts.WriteString(W, " x ="); Texts.WriteReal(W, x, 16);
      Texts.Scan(S); i := S.i; Texts.WriteString(W, " i ="); Texts.WriteInt(W, i, 4);
      z := 1.0;
      WHILE i > 0 DO
        (* z * x^i = x0^i0 *)
        IF ODD(i) THEN z := z*x END ;
        x := x*x; i := i DIV 2
      END ;
      Texts.WriteReal(W, z, 16); Texts.WriteLn(W); Texts.Scan(S)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END PowerFast;

  PROCEDURE Log2*;
    VAR x, a, b, sum: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S);
    WHILE S.class = Texts.Real DO
      x := S.x; Texts.WriteReal(W, x, 15); (*1.0 <= x < 2.0*)
      a := x; b := 1.0; sum := 0.0;
      REPEAT
        (*log2(x) = sum + b*log2(a)*)
        a := a*a; b := 0.5*b;
        IF a >= 2.0 THEN
          sum := sum + b; a := 0.5*a
        END
      UNTIL b < 1.0E-7;
      Texts.WriteReal(W, sum, 16); Texts.WriteLn(W); Texts.Scan(S)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Log2;

  PROCEDURE Oscillation*;
    CONST dx = 0.19634953; (*pi/16*)
    VAR i, n: INTEGER;
      x, y, r: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); n := S.i; Texts.WriteInt(W, n, 6);
    Texts.Scan(S); r := S.x; Texts.WriteReal(W, r, 15); Texts.WriteLn(W);
    i := 0; x := 0.0;
    REPEAT x := x + dx; i := i+1;
      y := Math.exp(-r*x) * Math.cos(x);
      Texts.WriteReal(W, x, 15); Texts.WriteReal(W, y, 15); Texts.WriteLn(W)
    UNTIL i >= n;
    Texts.Append(Oberon.Log, W.buf)
  END Oscillation;

  PROCEDURE Harmonic*;
    VAR i, n: INTEGER;
      x, d, s1, s2: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S);
    WHILE S.class = Texts.Int DO
      n := S.i; Texts.WriteString(W, "n = "); Texts.WriteInt(W, n, 6);
      s1 := 0.0; d := 0.0; i := 0;
      REPEAT
        d := d + 1.0; INC(i);
        s1 := s1 + 1.0/d;
      UNTIL i >= n;
      Texts.WriteReal(W, s1, 16);
      s2 := 0.0;
      REPEAT
        s2 := s2 + 1.0/d;
        d := d - 1.0; DEC(i)
      UNTIL i = 0;
      Texts.WriteReal(W, s2, 16); Texts.WriteLn(W); Texts.Scan(S)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Harmonic;

  PROCEDURE PowersOf2*;
    CONST M = 11; N = 32; (*M ~ N*log(2) *)
    VAR i, j, k, exp, c, r, t: INTEGER;
      d: ARRAY M OF INTEGER;
      f: ARRAY N OF INTEGER;
  BEGIN d[0] := 1; k := 1;
    FOR exp := 1 TO N-1 DO
      (* compute d = 2^exp *) c := 0; (*carry*)
      FOR i := 0 TO k-1 DO
        t := 2*d[i] + c;
        IF t >= 10 THEN d[i] := t - 10; c := 1 ELSE d[i] := t; c := 0 END
      END ;
      IF c > 0 THEN d[k] := 1; INC(k) END ;
      (*output d[k-1] ... d[0]*) i := M;
      REPEAT DEC(i); Texts.Write(W, " ") UNTIL i = k;
      REPEAT DEC(i); Texts.Write(W, CHR(d[i]+ORD("0"))) UNTIL i = 0;
      Texts.WriteInt(W, exp, 4);
      (*compute and output f = 2^(-exp) *)
      Texts.WriteString(W, " 0."); r := 0; (*remainder*)
      FOR j := 1 TO exp-1 DO
        r := 10*r + f[j]; f[j] := r DIV 2;
        r := r MOD 2; Texts.Write(W, CHR(f[j]+ORD("0")))
      END ;
      f[exp] := 5; Texts.Write(W, "5"); Texts.WriteLn(W)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END PowersOf2;

  PROCEDURE Fractions*;
    CONST Base = 10; N = 32;
    VAR i, j, m, rem: INTEGER;
      d: ARRAY N OF INTEGER; (*digits*)
      x: ARRAY N+1 OF INTEGER; (*index*)
  BEGIN
    FOR i := 2 TO N DO
      FOR j := 0 TO i-1 DO x[j] := 0 END ;
      m := 0; rem := 1;
      REPEAT m := m+1; x[rem] := m;
        rem := Base * rem; d[m] := rem DIV i; rem := rem MOD i
      UNTIL x[rem] # 0;
      Texts.WriteInt(W, i, 6); Texts.WriteString(W, " 0.");
      FOR j := 1 TO x[rem]-1 DO Texts.Write(W, CHR(d[j]+ORD("0"))) END ;
      Texts.Write(W, "'");
      FOR j := x[rem] TO m DO Texts.Write(W, CHR(d[j]+ORD("0"))) END ;
      Texts.WriteLn(W)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Fractions;

  PROCEDURE Primes*;
    CONST N = 252; M = 16; (*M ~ sqrt(N)*)
      LL = 10; (*no. of primes placed on a line*)
    VAR i, k, x: INTEGER;
      inc, lim, square, L: INTEGER;
      prime: BOOLEAN;
      P,V: ARRAY M+1 OF INTEGER;
  BEGIN L := 0; x := 1; inc := 4; lim := 1; square := 9;
    FOR i := 3 TO N DO
      (* find next prime number p[i] *)
      REPEAT x := x + inc; inc := 6 - inc;
        IF square <= x THEN
          INC(lim); V[lim] := square; square := P[lim+1] * P[lim+1]
        END ;
        k := 2; prime := TRUE;
        WHILE prime & (k < lim) DO
          INC(k);
          IF V[k] < x THEN V[k] := V[k] + 2*P[k] END ;
          prime := x # V[k]
        END
      UNTIL prime;
      IF i <= M THEN P[i] := x END ;
      Texts.WriteInt(W, x, 6); L := L+1;
      IF L = LL THEN Texts.WriteLn(W); L := 0 END
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Primes;

BEGIN Texts.OpenWriter(W)
END Pattern.
