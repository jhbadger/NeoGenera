/* matmul: dense N x N double matrix multiply, C = A*B, with 2-D arrays.  Usage: matmul N  (default 200; N <= 700) */
#include <stdio.h>
#include <stdlib.h>
#define MAXN 700
static double a[MAXN][MAXN], b[MAXN][MAXN], c[MAXN][MAXN];
int main(int argc, char **argv)
{
    int n = argc > 1 ? atoi(argv[1]) : 200, i, j, k;
    double sum = 0.0;
    for (i = 0; i < n; i++)
        for (j = 0; j < n; j++) { a[i][j] = (i + j) % 7; b[i][j] = (i * j) % 5; }
    for (i = 0; i < n; i++)
        for (j = 0; j < n; j++) {
            double s = 0.0;
            for (k = 0; k < n; k++) s += a[i][k] * b[k][j];
            c[i][j] = s;
        }
    for (i = 0; i < n; i++) for (j = 0; j < n; j++) sum += c[i][j];
    printf("%d x %d: checksum %.0f\n", n, n, sum);
    return 0;
}
