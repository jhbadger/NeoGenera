(* matmul: dense N x N real matrix multiply, C = A*B, with 2-D arrays.  Oberon.Call Matmul.Run 200 ~  (N <= 700)
   The entries are small integers, exact in a single REAL; the checksum is summed in INTEGERs (modulo 2^32, as INTEGER wraps). *)
MODULE Matmul;
  IMPORT Texts, Oberon;
  CONST maxn = 700;
  VAR W: Texts.Writer; a, b, c: ARRAY maxn, maxn OF REAL;

  PROCEDURE Run*;
    VAR n, i, j, k, sum: INTEGER; s: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S); n := S.i;
    FOR i := 0 TO n - 1 DO
      FOR j := 0 TO n - 1 DO
        a[i, j] := FLT((i + j) MOD 7); b[i, j] := FLT((i * j) MOD 5)
      END
    END;
    FOR i := 0 TO n - 1 DO
      FOR j := 0 TO n - 1 DO
        s := 0.0;
        FOR k := 0 TO n - 1 DO s := s + a[i, k] * b[k, j] END;
        c[i, j] := s
      END
    END;
    sum := 0;
    FOR i := 0 TO n - 1 DO FOR j := 0 TO n - 1 DO sum := sum + FLOOR(c[i, j]) END END;
    Texts.WriteInt(W, n, 1); Texts.WriteString(W, " x "); Texts.WriteInt(W, n, 1); Texts.WriteString(W, ": checksum ");
    Texts.WriteInt(W, sum, 1); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Matmul.
