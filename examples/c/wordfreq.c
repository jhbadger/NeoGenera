/* -*- Mode: C; Package: C-USER -*- */
/* Count the words of stdin in a hash table, then print the most frequent with qsort. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

struct entry {
    char *word;
    int count;
    struct entry *next;
};

#define BUCKETS 101
static struct entry *table[BUCKETS];
static int nwords;

static unsigned hash(const char *s)
{
    unsigned h = 5381;
    while (*s)
        h = h * 33 + (unsigned char) *s++;
    return h % BUCKETS;
}

static void add(const char *w)
{
    unsigned h = hash(w);
    struct entry *e;
    for (e = table[h]; e != NULL; e = e->next)
        if (strcmp(e->word, w) == 0) {
            e->count++;
            return;
        }
    e = malloc(sizeof *e);
    e->word = strdup(w);
    e->count = 1;
    e->next = table[h];
    table[h] = e;
    nwords++;
}

static int by_count(const void *a, const void *b)
{
    const struct entry *x = *(struct entry *const *) a, *y = *(struct entry *const *) b;
    return x->count != y->count ? y->count - x->count : strcmp(x->word, y->word);
}

int main(int argc, char **argv)
{
    char word[64];
    int c, n = 0, i, k = 0, top = argc > 1 ? atoi(argv[1]) : 5;
    struct entry **all;

    while ((c = getchar()) != EOF) {
        if (isalpha(c) && n < 63)
            word[n++] = (char) tolower(c);
        else if (n > 0) {
            word[n] = '\0';
            add(word);
            n = 0;
        }
    }
    all = malloc(nwords * sizeof *all);
    for (i = 0; i < BUCKETS; i++) {
        struct entry *e;
        for (e = table[i]; e; e = e->next)
            all[k++] = e;
    }
    qsort(all, nwords, sizeof *all, by_count);
    printf("%d different words; the %d most frequent:\n", nwords, top);
    for (i = 0; i < top && i < nwords; i++)
        printf("  %-8s %3d\n", all[i]->word, all[i]->count);
    return 0;
}
