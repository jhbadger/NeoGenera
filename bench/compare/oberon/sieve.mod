(* sieve: Sieve of Eratosthenes over a boolean array, repeated.  Oberon.Call Sieve.Run 1000000 20 ~  (limit <= 2000000) *)
MODULE Sieve;
  IMPORT Texts, Oberon;
  CONST maxn = 2000000;
  VAR W: Texts.Writer; flags: ARRAY maxn + 1 OF BOOLEAN;

  PROCEDURE Run*;
    VAR n, reps, r, i, j, count: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos);
    Texts.Scan(S); n := S.i; Texts.Scan(S); reps := S.i;
    count := 0;
    FOR r := 1 TO reps DO
      FOR i := 0 TO n DO flags[i] := TRUE END;
      flags[0] := FALSE; flags[1] := FALSE;
      i := 2;
      WHILE i * i <= n DO
        IF flags[i] THEN
          j := i * i;
          WHILE j <= n DO flags[j] := FALSE; j := j + i END
        END;
        i := i + 1
      END;
      count := 0;
      FOR i := 0 TO n DO IF flags[i] THEN count := count + 1 END END
    END;
    Texts.WriteInt(W, count, 1); Texts.WriteString(W, " primes up to "); Texts.WriteInt(W, n, 1);
    Texts.WriteString(W, " ("); Texts.WriteInt(W, reps, 1); Texts.WriteString(W, " passes)");
    Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Sieve.
