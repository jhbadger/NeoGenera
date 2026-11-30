C     sieve: Sieve of Eratosthenes over a logical array, repeated.
C     Reads LIMIT and REPS from unit 5 (try 1000000 20).
      PROGRAM SIEVE
      PARAMETER (MAXN = 2000000)
      LOGICAL FLAGS(0:MAXN)
      INTEGER N, REPS, R, I, J, COUNT
      READ (*,*) N, REPS
      DO 100 R = 1, REPS
         DO 10 I = 0, N
            FLAGS(I) = .TRUE.
   10    CONTINUE
         FLAGS(0) = .FALSE.
         FLAGS(1) = .FALSE.
         I = 2
   20    IF (I*I .GT. N) GO TO 40
         IF (FLAGS(I)) THEN
            DO 30 J = I*I, N, I
               FLAGS(J) = .FALSE.
   30       CONTINUE
         END IF
         I = I + 1
         GO TO 20
   40    COUNT = 0
         DO 50 I = 0, N
            IF (FLAGS(I)) COUNT = COUNT + 1
   50    CONTINUE
  100 CONTINUE
      WRITE (*,200) COUNT, N, REPS
  200 FORMAT (I0, ' primes up to ', I0, ' (', I0, ' passes)')
      END
