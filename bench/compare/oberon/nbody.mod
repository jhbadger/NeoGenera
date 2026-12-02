(* nbody: five-body Jovian planet simulation (Computer Language Benchmarks Game).  Oberon.Call Nbody.Run 100000 ~
   REAL is a single in Oberon-07, so the energies differ from the double-precision languages' in the later digits. *)
MODULE Nbody;
  IMPORT Texts, Oberon, Math;
  CONST nb = 5; pi = 3.141592653589793; dpy = 365.24;
  VAR W: Texts.Writer;
    x, y, z, vx, vy, vz, mass: ARRAY nb OF REAL;
    solarmass: REAL;

  PROCEDURE setbody(i: INTEGER; px, py, pz, pvx, pvy, pvz, m: REAL);
  BEGIN
    x[i] := px; y[i] := py; z[i] := pz;
    vx[i] := pvx * dpy; vy[i] := pvy * dpy; vz[i] := pvz * dpy;
    mass[i] := m * solarmass
  END setbody;

  PROCEDURE init;
    VAR i: INTEGER; mx, my, mz: REAL;
  BEGIN
    solarmass := 4.0 * pi * pi;
    setbody(0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0);
    setbody(1, 4.84143144246472090E+00, -1.16032004402742839E+00, -1.03622044471123109E-01,
               1.66007664274403694E-03, 7.69901118419740425E-03, -6.90460016972063023E-05, 9.54791938424326609E-04);
    setbody(2, 8.34336671824457987E+00, 4.12479856412430479E+00, -4.03523417114321381E-01,
               -2.76742510726862411E-03, 4.99852801234917238E-03, 2.30417297573763929E-05, 2.85885980666130812E-04);
    setbody(3, 1.28943695621391310E+01, -1.51111514016986312E+01, -2.23307578892655734E-01,
               2.96460137564761618E-03, 2.37847173959480950E-03, -2.96589568540237556E-05, 4.36624404335156298E-05);
    setbody(4, 1.53796971148509165E+01, -2.59193146099879641E+01, 1.79258772950371181E-01,
               2.68067772490389322E-03, 1.62824170038242295E-03, -9.51592254519715870E-05, 5.15138902046611451E-05);
    mx := 0.0; my := 0.0; mz := 0.0;
    FOR i := 0 TO nb - 1 DO
      mx := mx + vx[i] * mass[i]; my := my + vy[i] * mass[i]; mz := mz + vz[i] * mass[i]
    END;
    vx[0] := -mx / solarmass; vy[0] := -my / solarmass; vz[0] := -mz / solarmass
  END init;

  PROCEDURE advance(dt: REAL);
    VAR i, j: INTEGER; dx, dy, dz, d2, mag: REAL;
  BEGIN
    FOR i := 0 TO nb - 1 DO
      FOR j := i + 1 TO nb - 1 DO
        dx := x[i] - x[j]; dy := y[i] - y[j]; dz := z[i] - z[j];
        d2 := dx * dx + dy * dy + dz * dz;
        mag := dt / (d2 * Math.sqrt(d2));
        vx[i] := vx[i] - dx * mass[j] * mag; vy[i] := vy[i] - dy * mass[j] * mag; vz[i] := vz[i] - dz * mass[j] * mag;
        vx[j] := vx[j] + dx * mass[i] * mag; vy[j] := vy[j] + dy * mass[i] * mag; vz[j] := vz[j] + dz * mass[i] * mag
      END
    END;
    FOR i := 0 TO nb - 1 DO
      x[i] := x[i] + dt * vx[i]; y[i] := y[i] + dt * vy[i]; z[i] := z[i] + dt * vz[i]
    END
  END advance;

  PROCEDURE energy(): REAL;
    VAR i, j: INTEGER; e, dx, dy, dz: REAL;
  BEGIN
    e := 0.0;
    FOR i := 0 TO nb - 1 DO
      e := e + 0.5 * mass[i] * (vx[i] * vx[i] + vy[i] * vy[i] + vz[i] * vz[i]);
      FOR j := i + 1 TO nb - 1 DO
        dx := x[i] - x[j]; dy := y[i] - y[j]; dz := z[i] - z[j];
        e := e - mass[i] * mass[j] / Math.sqrt(dx * dx + dy * dy + dz * dz)
      END
    END;
    RETURN e
  END energy;

  PROCEDURE Run*;
    VAR steps, s: INTEGER; S: Texts.Scanner;
  BEGIN Texts.OpenScanner(S, Oberon.Par.text, Oberon.Par.pos); Texts.Scan(S); steps := S.i;
    init;
    Texts.WriteRealFix(W, energy(), 1, 9); Texts.WriteLn(W);
    FOR s := 1 TO steps DO advance(0.01) END;
    Texts.WriteRealFix(W, energy(), 1, 9); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END Nbody.
