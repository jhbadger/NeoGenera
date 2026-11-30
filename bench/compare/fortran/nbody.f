C     nbody: five-body Jovian planet simulation (Computer Language Benchmarks Game).
C     Double-precision arithmetic.  Reads STEPS from unit 5 (try 100000).
      PROGRAM NBODY
      DOUBLE PRECISION X(5), Y(5), Z(5), VX(5), VY(5), VZ(5), M(5)
      DOUBLE PRECISION PI, SM, DPY, E
      COMMON /BODIES/ X, Y, Z, VX, VY, VZ, M
      INTEGER STEPS, S
      PI = 3.141592653589793D0
      SM = 4.0D0 * PI * PI
      DPY = 365.24D0
      READ (*,*) STEPS
      CALL SETB(1, 0D0, 0D0, 0D0, 0D0, 0D0, 0D0, 1D0, SM, DPY)
      CALL SETB(2, 4.84143144246472090D+00, -1.16032004402742839D+00,
     &   -1.03622044471123109D-01, 1.66007664274403694D-03,
     &   7.69901118419740425D-03, -6.90460016972063023D-05,
     &   9.54791938424326609D-04, SM, DPY)
      CALL SETB(3, 8.34336671824457987D+00, 4.12479856412430479D+00,
     &   -4.03523417114321381D-01, -2.76742510726862411D-03,
     &   4.99852801234917238D-03, 2.30417297573763929D-05,
     &   2.85885980666130812D-04, SM, DPY)
      CALL SETB(4, 1.28943695621391310D+01, -1.51111514016986312D+01,
     &   -2.23307578892655734D-01, 2.96460137564761618D-03,
     &   2.37847173959480950D-03, -2.96589568540237556D-05,
     &   4.36624404335156298D-05, SM, DPY)
      CALL SETB(5, 1.53796971148509165D+01, -2.59193146099879641D+01,
     &   1.79258772950371181D-01, 2.68067772490389322D-03,
     &   1.62824170038242295D-03, -9.51592254519715870D-05,
     &   5.15138902046611451D-05, SM, DPY)
      CALL OFFSET(SM)
      CALL ENERGY(E)
      WRITE (*,100) E
      DO 10 S = 1, STEPS
         CALL ADVANCE(0.01D0)
   10 CONTINUE
      CALL ENERGY(E)
      WRITE (*,100) E
  100 FORMAT (F0.9)
      END

      SUBROUTINE SETB(I, PX, PY, PZ, PVX, PVY, PVZ, PM, SM, DPY)
      INTEGER I
      DOUBLE PRECISION PX, PY, PZ, PVX, PVY, PVZ, PM, SM, DPY
      DOUBLE PRECISION X(5), Y(5), Z(5), VX(5), VY(5), VZ(5), M(5)
      COMMON /BODIES/ X, Y, Z, VX, VY, VZ, M
      X(I) = PX
      Y(I) = PY
      Z(I) = PZ
      VX(I) = PVX * DPY
      VY(I) = PVY * DPY
      VZ(I) = PVZ * DPY
      M(I) = PM * SM
      END

      SUBROUTINE OFFSET(SM)
      DOUBLE PRECISION SM, PX, PY, PZ
      DOUBLE PRECISION X(5), Y(5), Z(5), VX(5), VY(5), VZ(5), M(5)
      COMMON /BODIES/ X, Y, Z, VX, VY, VZ, M
      INTEGER I
      PX = 0D0
      PY = 0D0
      PZ = 0D0
      DO 10 I = 1, 5
         PX = PX + VX(I) * M(I)
         PY = PY + VY(I) * M(I)
         PZ = PZ + VZ(I) * M(I)
   10 CONTINUE
      VX(1) = -PX / SM
      VY(1) = -PY / SM
      VZ(1) = -PZ / SM
      END

      SUBROUTINE ADVANCE(DT)
      DOUBLE PRECISION DT, DX, DY, DZ, D2, MAG
      DOUBLE PRECISION X(5), Y(5), Z(5), VX(5), VY(5), VZ(5), M(5)
      COMMON /BODIES/ X, Y, Z, VX, VY, VZ, M
      INTEGER I, J
      DO 20 I = 1, 4
         DO 10 J = I + 1, 5
            DX = X(I) - X(J)
            DY = Y(I) - Y(J)
            DZ = Z(I) - Z(J)
            D2 = DX*DX + DY*DY + DZ*DZ
            MAG = DT / (D2 * DSQRT(D2))
            VX(I) = VX(I) - DX * M(J) * MAG
            VY(I) = VY(I) - DY * M(J) * MAG
            VZ(I) = VZ(I) - DZ * M(J) * MAG
            VX(J) = VX(J) + DX * M(I) * MAG
            VY(J) = VY(J) + DY * M(I) * MAG
            VZ(J) = VZ(J) + DZ * M(I) * MAG
   10    CONTINUE
   20 CONTINUE
      DO 30 I = 1, 5
         X(I) = X(I) + DT * VX(I)
         Y(I) = Y(I) + DT * VY(I)
         Z(I) = Z(I) + DT * VZ(I)
   30 CONTINUE
      END

      SUBROUTINE ENERGY(E)
      DOUBLE PRECISION E, DX, DY, DZ
      DOUBLE PRECISION X(5), Y(5), Z(5), VX(5), VY(5), VZ(5), M(5)
      COMMON /BODIES/ X, Y, Z, VX, VY, VZ, M
      INTEGER I, J
      E = 0D0
      DO 20 I = 1, 5
         E = E + 0.5D0 * M(I) * (VX(I)**2 + VY(I)**2 + VZ(I)**2)
         DO 10 J = I + 1, 5
            DX = X(I) - X(J)
            DY = Y(I) - Y(J)
            DZ = Z(I) - Z(J)
            E = E - M(I) * M(J) / DSQRT(DX*DX + DY*DY + DZ*DZ)
   10    CONTINUE
   20 CONTINUE
      END
