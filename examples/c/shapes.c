/* -*- Mode: C; Package: C-USER -*- */
/* Objects in C: <clos.h> adds classes, generic functions and methods, compiled into CLOS. */
#include <stdio.h>
#include <clos.h>

class shape { char *name = "shape"; };
class circle : shape { double r = 1.0; };
class rect : shape { double w, h; };
class square : rect { };

generic double area(shape *s);
generic void describe(shape *s);
generic const char *meet(shape *a, shape *b);      /* dispatches on both arguments */

method double area(circle *c) { return 3.14159265 * c->r * c->r; }
method double area(rect *r) { return r->w * r->h; }

method void describe(shape *s) { printf("%-8s %-7s area %7.3f\n", s->name, class_name(s), area(s)); }
method around void describe(square *s) {
    if (s->w != s->h) printf("(not really square) ");
    call_next_method();
}

method const char *meet(shape *a, shape *b) { return "pass by"; }
method const char *meet(circle *a, rect *b) { return "rolls off"; }
method const char *meet(rect *a, rect *b) { return "stack up"; }

int main(void) {
    shape *all[4];
    int i;
    all[0] = make(circle, .name = "wheel", .r = 0.5);
    all[1] = make(rect, .name = "door", .w = 0.9, .h = 2.0);
    all[2] = make(square, .name = "tile", .w = 0.3, .h = 0.3);
    all[3] = make(circle, .name = "coin");
    for (i = 0; i < 4; i++) describe(all[i]);
    printf("a wheel meeting a door %s; a door meeting a tile they %s\n", meet(all[0], all[1]), meet(all[1], all[2]));
    ((rect *) all[2])->w = 0.4;          /* a checked downcast */
    describe(all[2]);
    return 0;
}
