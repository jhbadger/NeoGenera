C     fib: naive recursive Fibonacci -- function-call and integer-add speed.
C     FORTRAN 77 has no recursion, so the recursion is replaced by an explicit stack
C     (the same work: one push/pop pair per call).  Reads N from unit 5 (try 32).
      PROGRAM FIB
      INTEGER N, SP, K, TOTAL
      INTEGER STACK(100)
      READ (*,*) N
      TOTAL = 0
      SP = 1
      STACK(1) = N
   10 IF (SP .EQ. 0) GO TO 30
      K = STACK(SP)
      SP = SP - 1
      IF (K .LT. 2) THEN
         TOTAL = TOTAL + K
      ELSE
         STACK(SP+1) = K - 1
         STACK(SP+2) = K - 2
         SP = SP + 2
      END IF
      GO TO 10
   30 WRITE (*,100) N, TOTAL
  100 FORMAT ('fib(', I0, ') = ', I0)
      END
