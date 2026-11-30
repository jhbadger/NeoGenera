{ nbody: five-body Jovian planet simulation (Computer Language Benchmarks Game) -- double-float arithmetic.
  Reads STEPS from standard input (try 100000). }
PROGRAM nbody;
CONST nb = 5; pi = 3.141592653589793; dpy = 365.24;
VAR x, y, z, vx, vy, vz, mass : ARRAY [0..4] OF real;
    solarmass : real;
    steps, s : integer;

PROCEDURE setbody(i : integer; px, py, pz, pvx, pvy, pvz, m : real);
BEGIN
  x[i] := px; y[i] := py; z[i] := pz;
  vx[i] := pvx * dpy; vy[i] := pvy * dpy; vz[i] := pvz * dpy;
  mass[i] := m * solarmass
END;

PROCEDURE init;
VAR i : integer; mx, my, mz : real;
BEGIN
  solarmass := 4.0 * pi * pi;
  setbody(0, 0, 0, 0, 0, 0, 0, 1);
  setbody(1, 4.84143144246472090e+00, -1.16032004402742839e+00, -1.03622044471123109e-01,
             1.66007664274403694e-03, 7.69901118419740425e-03, -6.90460016972063023e-05, 9.54791938424326609e-04);
  setbody(2, 8.34336671824457987e+00, 4.12479856412430479e+00, -4.03523417114321381e-01,
             -2.76742510726862411e-03, 4.99852801234917238e-03, 2.30417297573763929e-05, 2.85885980666130812e-04);
  setbody(3, 1.28943695621391310e+01, -1.51111514016986312e+01, -2.23307578892655734e-01,
             2.96460137564761618e-03, 2.37847173959480950e-03, -2.96589568540237556e-05, 4.36624404335156298e-05);
  setbody(4, 1.53796971148509165e+01, -2.59193146099879641e+01, 1.79258772950371181e-01,
             2.68067772490389322e-03, 1.62824170038242295e-03, -9.51592254519715870e-05, 5.15138902046611451e-05);
  mx := 0; my := 0; mz := 0;
  FOR i := 0 TO nb - 1 DO
  BEGIN
    mx := mx + vx[i] * mass[i]; my := my + vy[i] * mass[i]; mz := mz + vz[i] * mass[i]
  END;
  vx[0] := -mx / solarmass; vy[0] := -my / solarmass; vz[0] := -mz / solarmass
END;

PROCEDURE advance(dt : real);
VAR i, j : integer; dx, dy, dz, d2, mag : real;
BEGIN
  FOR i := 0 TO nb - 1 DO
    FOR j := i + 1 TO nb - 1 DO
    BEGIN
      dx := x[i] - x[j]; dy := y[i] - y[j]; dz := z[i] - z[j];
      d2 := dx * dx + dy * dy + dz * dz;
      mag := dt / (d2 * sqrt(d2));
      vx[i] := vx[i] - dx * mass[j] * mag; vy[i] := vy[i] - dy * mass[j] * mag; vz[i] := vz[i] - dz * mass[j] * mag;
      vx[j] := vx[j] + dx * mass[i] * mag; vy[j] := vy[j] + dy * mass[i] * mag; vz[j] := vz[j] + dz * mass[i] * mag
    END;
  FOR i := 0 TO nb - 1 DO
  BEGIN
    x[i] := x[i] + dt * vx[i]; y[i] := y[i] + dt * vy[i]; z[i] := z[i] + dt * vz[i]
  END
END;

FUNCTION energy : real;
VAR i, j : integer; e, dx, dy, dz : real;
BEGIN
  e := 0;
  FOR i := 0 TO nb - 1 DO
  BEGIN
    e := e + 0.5 * mass[i] * (vx[i] * vx[i] + vy[i] * vy[i] + vz[i] * vz[i]);
    FOR j := i + 1 TO nb - 1 DO
    BEGIN
      dx := x[i] - x[j]; dy := y[i] - y[j]; dz := z[i] - z[j];
      e := e - mass[i] * mass[j] / sqrt(dx * dx + dy * dy + dz * dz)
    END
  END;
  energy := e
END;

BEGIN
  read(steps);
  init;
  writeln(energy:0:9);
  FOR s := 1 TO steps DO advance(0.01);
  writeln(energy:0:9)
END.
