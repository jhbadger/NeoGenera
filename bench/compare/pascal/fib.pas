{ fib: naive recursive Fibonacci -- function-call and integer-add speed.  Reads N from standard input (try 32). }
PROGRAM fib;
VAR n : integer;
FUNCTION f(k : integer) : integer;
BEGIN
  IF k < 2 THEN f := k ELSE f := f(k - 1) + f(k - 2)
END;
BEGIN
  read(n);
  writeln('fib(', n:1, ') = ', f(n):1)
END.
