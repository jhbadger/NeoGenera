{ sieve: Sieve of Eratosthenes over a boolean array, repeated.  Reads LIMIT and REPS from standard input (try 1000000 20). }
PROGRAM sieve;
CONST maxn = 2000000;
VAR flags : ARRAY [0..maxn] OF boolean;
    n, reps, r, i, j, count : integer;
BEGIN
  read(n, reps);
  count := 0;
  FOR r := 1 TO reps DO
  BEGIN
    FOR i := 0 TO n DO flags[i] := true;
    flags[0] := false; flags[1] := false;
    i := 2;
    WHILE i * i <= n DO
    BEGIN
      IF flags[i] THEN
      BEGIN
        j := i * i;
        WHILE j <= n DO BEGIN flags[j] := false; j := j + i END
      END;
      i := i + 1
    END;
    count := 0;
    FOR i := 0 TO n DO IF flags[i] THEN count := count + 1
  END;
  writeln(count:1, ' primes up to ', n:1, ' (', reps:1, ' passes)')
END.
