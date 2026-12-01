{ matmul: dense N x N real matrix multiply, C = A*B, with 2-D arrays.  Reads N from standard input (try 200; N <= 700). }
PROGRAM matmul;
CONST maxn = 700;
VAR a, b, c : ARRAY [0..maxn - 1, 0..maxn - 1] OF real;
    n, i, j, k : integer;
    s, sum : real;
BEGIN
  read(n);
  FOR i := 0 TO n - 1 DO
    FOR j := 0 TO n - 1 DO
    BEGIN
      a[i, j] := (i + j) MOD 7; b[i, j] := (i * j) MOD 5
    END;
  FOR i := 0 TO n - 1 DO
    FOR j := 0 TO n - 1 DO
    BEGIN
      s := 0.0;
      FOR k := 0 TO n - 1 DO s := s + a[i, k] * b[k, j];
      c[i, j] := s
    END;
  sum := 0.0;
  FOR i := 0 TO n - 1 DO FOR j := 0 TO n - 1 DO sum := sum + c[i, j];
  writeln(n:1, ' x ', n:1, ': checksum ', sum:0:0)
END.
