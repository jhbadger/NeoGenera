/* mandel: Mandelbrot set membership on an N x N grid, 100 iterations max -- floating-point loops.
   Usage: mandel N  (default 400) */
#include <stdio.h>
#include <stdlib.h>
int main(int argc, char **argv)
{
    long n = argc > 1 ? atol(argv[1]) : 400, inside = 0, total = 0, px, py;
    for (py = 0; py < n; py++)
        for (px = 0; px < n; px++) {
            double cr = 3.0 * px / n - 2.0, ci = 2.0 * py / n - 1.0, zr = 0.0, zi = 0.0;
            int k = 0;
            while (k < 100 && zr * zr + zi * zi <= 4.0) {
                double t = zr * zr - zi * zi + cr;
                zi = 2.0 * zr * zi + ci; zr = t; k++;
            }
            total += k;
            if (k == 100) inside++;
        }
    printf("%ldx%ld: %ld points inside, %ld total iterations\n", n, n, inside, total);
    return 0;
}
