(* fib: naive recursive Fibonacci -- function-call and integer-add speed.  Oberon.Call Fib.Run 32 ~ *)
MODULE Fib;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE f(k: INTEGER): INTEGER;
    VAR r: INTEGER;
  BEGIN
    IF k < 2 THEN r := k ELSE r := f(k - 1) + f(k - 2) END;
    RETURN r
  END f;

  PROCEDURE Run*;
    VAR n: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S); n := S.i;
    Texts.WriteString(W, "fib("); Texts.WriteInt(W, n, 1); Texts.WriteString(W, ") = "); Texts.WriteInt(W, f(n), 1);
    Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Fib.
