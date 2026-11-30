/* sieve: Sieve of Eratosthenes over a byte array, repeated.  Usage: sieve LIMIT REPS  (default 1000000 20; LIMIT <= 2000000) */
#include <stdio.h>
#include <stdlib.h>
#define MAXN 2000000
static char flags[MAXN + 1];
int main(int argc, char **argv)
{
    long n = argc > 1 ? atol(argv[1]) : 1000000;
    long reps = argc > 2 ? atol(argv[2]) : 20;
    long count = 0, r, i, j;
    for (r = 0; r < reps; r++) {
        for (i = 0; i <= n; i++) flags[i] = 1;
        flags[0] = 0; flags[1] = 0;
        for (i = 2; i * i <= n; i++)
            if (flags[i])
                for (j = i * i; j <= n; j += i) flags[j] = 0;
        count = 0;
        for (i = 0; i <= n; i++) count += flags[i];
    }
    printf("%ld primes up to %ld (%ld passes)\n", count, n, reps);
    return 0;
}
