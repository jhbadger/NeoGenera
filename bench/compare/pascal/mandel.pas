{ mandel: Mandelbrot set membership on an N x N grid, 100 iterations max -- floating-point loops.
  Reads N from standard input (try 400). }
PROGRAM mandel;
VAR n, px, py, k, inside, total : integer;
    cr, ci, zr, zi, t : real;
BEGIN
  read(n);
  inside := 0; total := 0;
  FOR py := 0 TO n - 1 DO
    FOR px := 0 TO n - 1 DO
    BEGIN
      cr := 3.0 * px / n - 2.0; ci := 2.0 * py / n - 1.0;
      zr := 0.0; zi := 0.0; k := 0;
      WHILE (k < 100) AND (zr * zr + zi * zi <= 4.0) DO
      BEGIN
        t := zr * zr - zi * zi + cr;
        zi := 2.0 * zr * zi + ci; zr := t; k := k + 1
      END;
      total := total + k;
      IF k = 100 THEN inside := inside + 1
    END;
  writeln(n:1, 'x', n:1, ': ', inside:1, ' points inside, ', total:1, ' total iterations')
END.
