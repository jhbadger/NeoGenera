/* -*- Mode: C; Package: C-USER -*- */
/* The eight queens: count the solutions by backtracking and print the first. */
#include <stdio.h>

#define N 8

static int col[N];          /* col[r] is the column of the queen in row r */
static int solutions;

static int safe(int row, int c)
{
    int r;
    for (r = 0; r < row; r++)
        if (col[r] == c || col[r] - c == r - row || col[r] - c == row - r)
            return 0;
    return 1;
}

static void show(void)
{
    int r, c;
    for (r = 0; r < N; r++) {
        for (c = 0; c < N; c++)
            putchar(col[r] == c ? 'Q' : '.');
        putchar('\n');
    }
}

static void place(int row)
{
    int c;
    if (row == N) {
        if (++solutions == 1)
            show();
        return;
    }
    for (c = 0; c < N; c++)
        if (safe(row, c)) {
            col[row] = c;
            place(row + 1);
        }
}

int main(void)
{
    place(0);
    printf("%d solutions to the eight queens problem\n", solutions);
    return 0;
}
