C     mandel: Mandelbrot set membership on an N x N grid, 100 iterations max.
C     Reads N from unit 5 (try 400).
      PROGRAM MANDEL
      INTEGER N, PX, PY, K, INSIDE, TOTAL
      DOUBLE PRECISION CR, CI, ZR, ZI, T
      READ (*,*) N
      INSIDE = 0
      TOTAL = 0
      DO 20 PY = 0, N - 1
         DO 10 PX = 0, N - 1
            CR = 3D0 * PX / N - 2D0
            CI = 2D0 * PY / N - 1D0
            ZR = 0D0
            ZI = 0D0
            K = 0
   5        IF (K .GE. 100) GO TO 8
            IF (ZR*ZR + ZI*ZI .GT. 4D0) GO TO 8
            T = ZR*ZR - ZI*ZI + CR
            ZI = 2D0 * ZR * ZI + CI
            ZR = T
            K = K + 1
            GO TO 5
    8       TOTAL = TOTAL + K
            IF (K .EQ. 100) INSIDE = INSIDE + 1
   10    CONTINUE
   20 CONTINUE
      WRITE (*,100) N, N, INSIDE, TOTAL
  100 FORMAT (I0, 'x', I0, ': ', I0, ' points inside, ', I0,
     &        ' total iterations')
      END
