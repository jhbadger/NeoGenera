C     matmul: dense N x N double-precision matrix multiply, C = A*B.
C     Reads N from unit 5 (try 200; N <= 700).
      PROGRAM MATMUL
      PARAMETER (MAXN = 700)
      DOUBLE PRECISION A(MAXN,MAXN), B(MAXN,MAXN), C(MAXN,MAXN)
      DOUBLE PRECISION S, SUM
      INTEGER N, I, J, K
      READ (*,*) N
      DO 20 I = 1, N
         DO 10 J = 1, N
            A(I,J) = MOD(I + J - 2, 7)
            B(I,J) = MOD((I - 1) * (J - 1), 5)
   10    CONTINUE
   20 CONTINUE
      DO 60 I = 1, N
         DO 50 J = 1, N
            S = 0D0
            DO 40 K = 1, N
               S = S + A(I,K) * B(K,J)
   40       CONTINUE
            C(I,J) = S
   50    CONTINUE
   60 CONTINUE
      SUM = 0D0
      DO 80 I = 1, N
         DO 70 J = 1, N
            SUM = SUM + C(I,J)
   70    CONTINUE
   80 CONTINUE
      WRITE (*,100) N, N, SUM
  100 FORMAT (I0, ' x ', I0, ': checksum ', F0.0)
      END
