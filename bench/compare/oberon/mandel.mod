(* mandel: Mandelbrot set membership on an N x N grid, 100 iterations max -- floating-point loops.
   Oberon.Call Mandel.Run 400 ~   (REAL is a single in Oberon-07: counts can differ from the double-precision languages) *)
MODULE Mandel;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE Run*;
    VAR n, px, py, k, inside, total: INTEGER; cr, ci, zr, zi, t, fn: REAL; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S); n := S.i;
    fn := FLT(n); inside := 0; total := 0;
    FOR py := 0 TO n - 1 DO
      FOR px := 0 TO n - 1 DO
        cr := 3.0 * FLT(px) / fn - 2.0; ci := 2.0 * FLT(py) / fn - 1.0;
        zr := 0.0; zi := 0.0; k := 0;
        WHILE (k < 100) & (zr * zr + zi * zi <= 4.0) DO
          t := zr * zr - zi * zi + cr;
          zi := 2.0 * zr * zi + ci; zr := t; k := k + 1
        END;
        total := total + k;
        IF k = 100 THEN inside := inside + 1 END
      END
    END;
    Texts.WriteInt(W, n, 1); Texts.Write(W, "x"); Texts.WriteInt(W, n, 1); Texts.WriteString(W, ": ");
    Texts.WriteInt(W, inside, 1); Texts.WriteString(W, " points inside, "); Texts.WriteInt(W, total, 1);
    Texts.WriteString(W, " total iterations"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Mandel.
