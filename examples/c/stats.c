/* -*- Mode: C; Package: C-USER -*- */
/* Mean and standard deviation, the C way and with a Lisp function. */
#include <stdio.h>
#include <math.h>
#include <lisp.h>

double mean(const double *x, int n)
{
    double s = 0;
    int i;
    for (i = 0; i < n; i++)
        s += x[i];
    return s / n;
}

double sd(const double *x, int n)
{
    double m = mean(x, n), s = 0;
    int i;
    for (i = 0; i < n; i++)
        s += (x[i] - m) * (x[i] - m);
    return sqrt(s / (n - 1));
}

/* the median comes from Lisp: cl-user::lisp-median, defined in examples/17-c.lisp */
double median(lispobject numbers);
#pragma lisp median "cl-user::lisp-median"

int main(void)
{
    double data[] = { 2.5, 3.1, 4.7, 1.9, 5.3, 3.3, 4.1 };
    int n = sizeof data / sizeof data[0], i;
    lispobject list = lisp_nil();
    for (i = n - 1; i >= 0; i--)
        list = lisp_cons(lisp_from_double(data[i]), list);
    printf("n = %d, mean = %.4f, sd = %.4f, median = %.2f\n", n, mean(data, n), sd(data, n), median(list));
    return 0;
}
