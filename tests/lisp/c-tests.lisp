;;;; c-tests.lisp -- the C Tool Kit: preprocessor, parser, compiler, run-time checks, library, units and files, and
;;;; C mode in the editor.  Uses helpers from ui-tests.lisp and tools-tests.lisp (make-editor-wm, ed-keys, ed-type).

(in-package :cl)

(defun c-run (source &rest options)
  "Compile SOURCE, run its main function and return what it wrote (and main's value)."
  (let ((out (make-string-output-stream)))
    (let ((status (apply #'c-run-string source :output out options)))
      (values (get-output-stream-string out) status))))

(defun c-main (body &rest options)
  "Run BODY as the body of main, with the usual headers included."
  (apply #'c-run (format nil "#include <stdio.h>~%#include <stdlib.h>~%#include <string.h>~%int main(void) {~%~A~%return 0;~%}" body) options))

(defun c-run-error (source &rest options)
  "The message of the run-time error running SOURCE signals (or NIL)."
  (handler-case (progn (apply #'c-run source options) nil)
    (c-runtime-error (e) (princ-to-string e))))

(defun c-main-error (body)
  (c-run-error (format nil "#include <stdio.h>~%#include <stdlib.h>~%#include <string.h>~%#include <assert.h>~%int main(void) {~%~A~%return 0;~%}" body)))

(defun c-errors (source) (nth-value 1 (c-compile-string source)))
(defun c-warnings (source) (nth-value 2 (c-compile-string source)))
(defun c-has (text part) (and text (%string-search part text 0) t))
(defun c-tmp (name) (format nil "/tmp/ng-c-~D-~D-~A" (get-universal-time) (random 1000000) name))

;;; ---- the preprocessor and the parser -----------------------------------------------------------------------------

(defun c-pp-text (source)
  (format nil "~{~A~^ ~}" (map 'list (lambda (tk) (if (eq (ctok-kind tk) :str) (format nil "~S" (map 'string #'code-char (ctok-value tk))) (ctok-text tk)))
                                (remove :eof (c-tokenize source) :key #'ctok-kind))))

(deftest c-preprocessor
  (is-equal "( ( a + 1 ) * ( a + 1 ) )" (c-pp-text (format nil "#define SQ(x) ((x)*(x))~%SQ(a+1)")))
  (is-equal "\"foo \\\"bar\\\"\" x12" (c-pp-text (format nil "#define STR(x) #x~%#define CAT(a,b) a##b~%STR(foo \"bar\") CAT(x, 12)")))
  (is-equal "g ( 0 ) g ( 0 , 1 , 2 )" (c-pp-text (format nil "#define F(...) g(0, ## __VA_ARGS__)~%F() F(1,2)")))
  (is-equal "1 + OBJ" (c-pp-text (format nil "#define OBJ 1 + OBJ~%OBJ")))           ; no recursive expansion
  (is-equal "2 * 9 * g" (c-pp-text (format nil "#define f(a) a*g~%#define g(a) f(a)~%f(2)(9)")))
  (is-equal "yes" (c-pp-text (format nil "#define A 3~%#if defined(A) && A > 2 && !defined(B)~%yes~%#elif 1~%no~%#else~%no~%#endif")))
  (is-equal "b" (c-pp-text (format nil "#ifdef X~%a~%#else~%b~%#endif")))
  (is-equal "3" (c-pp-text (format nil "~%~%__LINE__")))
  (is-equal "x" (c-pp-text (format nil "#define Y 1~%#undef Y~%#ifndef Y~%x~%#endif")))
  ;; headers are real C text
  (is (> (length (c-tokenize (format nil "#include <stdio.h>~%#include <stdlib.h>"))) 100))
  (let ((errs (nth-value 1 (c-tokenize (format nil "#error stop~%#include <nosuch.h>~%#if 1~%")))))
    (is-equal 3 (length errs))
    (is (c-has (princ-to-string (car errs)) "#error stop")))
  ;; numbers, characters and strings
  (let ((toks (c-tokenize "0x1fUL 017 42 1.5e3f 'a' '\\n' '\\377' \"a\\tb\" \"c\" L'x'")))
    (is-equal '((31 . :ulong) (15 . :int) (42 . :int) (1500.0d0 . :float) 97 10 -1 (97 9 98) (99) 120)
              (map 'list #'ctok-value (remove :eof toks :key #'ctok-kind))))
  (is-equal "x" (c-pp-text "/* comment */ x // line comment")))

(deftest c-parser
  (multiple-value-bind (decls errors) (c-parse "typedef struct node { int v; struct node *next; } Node;
int (*fp)(int, char *);
int kr(a, b) int a; char *b; { return a; }
Node *mk(int v) { Node *n = 0; T * x; return n; }")
    (is-equal '(:decl :decl :function :function) (mapcar #'car decls))
    ;; T is not a typedef name, so "T * x" is a multiplication
    (is-equal 0 (length errors))
    (is-equal "fp" (%cy-declarator-name (car (car (cnode-arg (nth 1 decls) 1)))))
    (is-equal '(:ids "a" "b") (cnode-arg (cnode-arg (nth 2 decls) 1) 0)))
  (multiple-value-bind (decls errors) (c-parse "int f(void) { x = ; y = 1 } int g(void) { return 0; }")
    (is-equal 2 (length errors))                     ; recovery: both errors are found
    (is-equal '(:function :function) (mapcar #'car decls))))

;;; ---- the language ---------------------------------------------------------------------------------------------

(deftest c-basic-programs
  (is-equal (format nil "hello, world~%") (c-run "#include <stdio.h>
int main(void) { printf(\"hello, world\\n\"); return 0; }"))
  (is-equal 3 (nth-value 1 (c-run "int main(void) { return 3; }")))
  (is-equal (format nil "fact=3628800 fib=6765~%")
            (c-run "#include <stdio.h>
int fact(int n) { return n <= 1 ? 1 : n * fact(n - 1); }
int fib(int n) { int a = 0, b = 1, t; while (n-- > 0) { t = a + b; a = b; b = t; } return a; }
int main(void) { printf(\"fact=%d fib=%d\\n\", fact(10), fib(20)); return 0; }"))
  ;; integers wrap as C says; division truncates
  (is-equal "4294967295 -2147483648 -3 -1 3 1024 -4 11 255"
            (c-main "unsigned u = 0; int x = 2147483647; unsigned char c = 511; u--; x++;
printf(\"%u %d %d %d %d %d %d %d %d\", u, x, -7 / 2, -7 % 2, 7 / 2, 1 << 10, -16 >> 2, 7 & 3 | 8 ^ 1, c);"))
  (is-equal "1 0 1 1" (c-main "printf(\"%d %d %d %d\", -1 < 1u ? 0 : 1, (unsigned char) 256, sizeof(char), (int) sizeof(long) == 8);"))
  (is-equal "0.333 1.234568e+04 0.0001 1e+20 2.5 0.1000000015"
            (c-main "float f = 0.1f; printf(\"%.3f %e %g %g %.3g %.10f\", 1.0 / 3, 12345.678, 0.0001, 1e20, 2.5, (double) f);"))
  ;; statements
  (is-equal "three four |0246|goto 3|do 0|5"
            (c-main "int i, a = 1, b = 2;
switch (3) { case 1: printf(\"one \"); case 3: printf(\"three \"); case 4: printf(\"four \"); break; default: printf(\"def\"); }
printf(\"|\"); for (i = 0; i < 10; i++) { if (i % 2) continue; if (i > 6) break; printf(\"%d\", i); }
i = 0;
again: i++; if (i < 3) goto again;
printf(\"|goto %d\", i);
do i--; while (i > 0); printf(\"|do %d|\", i);
printf(\"%d\", (a++, b++, a + b));"))
  (is-equal "2 6 big" (c-main "int n = 0; for (int i = 0; i < 4; i++) n += i; printf(\"%d \", n - 4); n = 6; printf(\"%d %s\", n, n > 5 ? \"big\" : \"small\");")))

(deftest c-data
  ;; structs, unions, enums, arrays, typedefs, bit-fields, designated initializers
  (is-equal "r=6,17 copy=1,100 sz=24 pts=2,4,6 box 4 enum=0,5,6 bits=1,31,-3 m=18"
            (c-run "#include <stdio.h>
struct point { int x, y; };
struct rect { struct point a, b; char name[8]; };
enum color { RED, GREEN = 5, BLUE };
struct flags { unsigned a : 3; unsigned b : 5; int c : 4; };
typedef struct point Point;
Point add(Point p, Point q) { Point r; r.x = p.x + q.x; r.y = p.y + q.y; return r; }
void bump(Point *p) { p->x++; (*p).y += 10; }
int main(void) {
  Point p = {1, 2}, q = {.y = 5, .x = 4}, r, s;
  struct rect rc = { {0, 0}, {3, 4}, \"box\" };
  Point pts[3] = { {1, 1}, {2, 2}, [2] = {3, 3} };
  struct flags f; int m[3][4], i, j, t = 0;
  r = add(p, q); bump(&r);
  s = p; s.y = 100;
  f.a = 9; f.b = 31; f.c = -3;
  for (i = 0; i < 3; i++) for (j = 0; j < 4; j++) m[i][j] = i * j;
  for (i = 0; i < 3; i++) for (j = 0; j < 4; j++) t += m[i][j];
  printf(\"r=%d,%d copy=%d,%d sz=%lu pts=%d,%d,%d %s %d enum=%d,%d,%d bits=%u,%u,%d m=%d\",
         r.x, r.y, p.x, s.y, (unsigned long) sizeof(struct rect), pts[0].x + pts[0].y, pts[1].x * 2, pts[2].y * 2,
         rc.name, rc.b.y, RED, GREEN, BLUE, f.a, f.b, f.c, t);
  return 0; }"))
  ;; pointers, strings and the heap
  (is-equal "sum=55 Hello, world 007 -1 world 007 Hell0, w0rld 007 gamma a copied 9"
            (c-run "#include <stdio.h>
#include <stdlib.h>
#include <string.h>
typedef struct node { int val; struct node *next; } Node;
static Node *push(Node *head, int v) { Node *n = malloc(sizeof *n); n->val = v; n->next = head; return n; }
void cp(char *d, const char *s) { while ((*d++ = *s++)) ; }
int main(void) {
  Node *l = NULL; int i, s = 0; char buf[64], *p, *names[] = {\"alpha\", \"beta\", \"gamma\"}, **pp = names; int *ip;
  for (i = 1; i <= 10; i++) l = push(l, i);
  for (Node *n = l; n; n = n->next) s += n->val;
  while (l) { Node *n = l->next; free(l); l = n; }
  printf(\"sum=%d \", s);
  strcpy(buf, \"Hello\"); strcat(buf, \", world\"); sprintf(buf + strlen(buf), \" %03d\", 7);
  printf(\"%s %d \", buf, strcmp(\"abc\", \"abd\"));
  printf(\"%s \", strchr(buf, 'w'));
  for (p = buf; *p; p++) if (*p == 'o') *p = '0';
  printf(\"%s %s %c \", buf, *(pp + 2), **pp);
  cp(buf, \"copied\"); printf(\"%s \", buf);
  ip = calloc(4, sizeof(int)); ip[3] = 9; ip = realloc(ip, 8 * sizeof(int)); printf(\"%d\", ip[0] + ip[3]); free(ip);
  return 0; }"))
  ;; function pointers, variadic functions, static variables, K&R definitions, qsort
  (is-equal "fp 10 36 14 var 10 2.33 counter 3 kr 3 sorted 1 3 5 7 9"
            (c-run "#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
static int twice(int x) { return 2 * x; }
static int square(int x) { return x * x; }
int apply(int (*f)(int), int v) { return f(v); }
int sumv(int n, ...) { va_list ap; int s = 0; va_start(ap, n); while (n-- > 0) s += va_arg(ap, int); va_end(ap); return s; }
double avg(int n, ...) { va_list ap; double s = 0; int i; va_start(ap, n); for (i = 0; i < n; i++) s += va_arg(ap, double); va_end(ap); return s / n; }
int counter(void) { static int c = 0; return ++c; }
int kr(a, b) int a; char b; { return a + b; }
int cmp(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }
int main(void) {
  int (*ops[2])(int) = { twice, square }; int v[] = {5, 3, 9, 1, 7}, i;
  printf(\"fp %d %d %d \", apply(twice, 5), ops[1](6), (*ops[0])(7));
  printf(\"var %d %.2f \", sumv(4, 1, 2, 3, 4), avg(3, 1.0, 2.0, 4.0));
  counter(); counter(); printf(\"counter %d kr %d sorted\", counter(), kr(1, 2));
  qsort(v, 5, sizeof v[0], cmp);
  for (i = 0; i < 5; i++) printf(\" %d\", v[i]);
  return 0; }"))
  ;; globals start afresh on every run
  (c-compile-string "int runs; int main(void) { return ++runs; }")
  (is-equal 1 (c-execute))
  (is-equal 1 (c-execute)))

(deftest c-library
  (is-equal "scan 3 12 abc 31 d=350 1.4142 1024 Q 2"
            (c-main "int x, y, n = 0; char w[16]; double d; char s[] = \"Hello World\";
int k = sscanf(\"12 abc 0x1f\", \"%d %s %x\", &x, w, &y);
sscanf(\"3.5e2\", \"%lf\", &d);
for (char *t = s; *t; t++) if (*t >= 'A' && *t <= 'Z') n++;
printf(\"scan %d %d %s %d d=%g %.4f %g %c %d\", k, x, w, y, d, 1.41421356, 1024.0, 'q' - 32, n);"))
  (is-equal "   ab|cd   |xy|Z|%|+5| 5|00042|0xff|010|100000 1e+06 3.14159 1.234e-05"
            (c-main "printf(\"%5s|%-5s|%.2s|%c|%%|%+d|% d|%05d|%#x|%#o|%g %g %g %g\", \"ab\", \"cd\", \"xyz\", 'Z', 5, 5, 42, 255, 8, 100000.0, 1000000.0, 3.14159265, 0.00001234);"))
  (is-equal "atoi 42 strtol 255 rest=zz atof 2.5 dup! 4 tok a,b,c len 3 found lo"
            (c-main "char *end, buf[] = \"a b  c\", *t; long v = strtol(\"0xffzz\", &end, 16); char *d = strdup(\"dup!\");
printf(\"atoi %d strtol %ld rest=%s atof %g %s %d tok \", atoi(\" 42x\"), v, end, atof(\"2.5\"), d, (int) strlen(d));
for (t = strtok(buf, \" \"); t; t = strtok(NULL, \" \")) printf(\"%s%s\", t, strlen(t) && t[0] != 'c' ? \",\" : \"\");
printf(\" len %d found %s\", (int) strlen(\"abc\"), strstr(\"hello\", \"lo\"));"))
  (is-equal "sqrt 1.4142 pow 1024 floor -2 fmod 1 isalpha 1"
            (c-run "#include <stdio.h>
#include <math.h>
#include <ctype.h>
int main(void) { printf(\"sqrt %.4f pow %g floor %g fmod %g isalpha %d\", sqrt(2.0), pow(2, 10), floor(-1.5), fmod(7, 3), isalpha('x') != 0); return 0; }"))
  ;; stdin, files and exit
  (is-equal (format nil "lines 2 words 8~%")
            (c-run "#include <stdio.h>
#include <ctype.h>
int main(void) { int c, nl = 0, nw = 0, in = 0;
  while ((c = getchar()) != EOF) { if (c == '\\n') nl++; if (isspace(c)) in = 0; else if (!in) { in = 1; nw++; } }
  printf(\"lines %d words %d\\n\", nl, nw); return 0; }"
                   :input (make-string-input-stream (format nil "the cat and the hat~%and the bat~%"))))
  (let ((f (c-tmp "io.txt")))
    (is-equal (format nil "read: first 1~%read: second line~%gone 1")
              (c-main (format nil "FILE *f = fopen(~S, \"w\"); char line[80];
fprintf(f, \"first %d\\nsecond line\\n\", 1); fclose(f);
f = fopen(~S, \"r\"); while (fgets(line, sizeof line, f)) printf(\"read: %s\", line); fclose(f);
remove(~S); printf(\"gone %d\", fopen(~S, \"r\") == NULL);" f f f f))))
  (is-equal 7 (nth-value 1 (c-main "exit(7);")))
  (is-equal (format nil "argc=3 b~%") (c-run "#include <stdio.h>
int main(int argc, char **argv) { printf(\"argc=%d %s\\n\", argc, argv[2]); return 0; }" :args '("a" "b")))
  ;; UTF-8 survives a round trip
  (is-equal "ünï 5" (c-main "char s[] = \"ünï\"; printf(\"%s %d\", s, (int) strlen(s));")))

;;; ---- the checks ------------------------------------------------------------------------------------------------

(deftest c-runtime-checks
  (is (c-has (c-main-error "int a[3]; a[3] = 1;") "index 3, outside the array of 3"))
  (is (c-has (c-main-error "int a[3]; a[3] = 1;") "(in C function main, line 6)"))
  (is (c-has (c-main-error "int *p = 0; *p = 1;") "null pointer"))
  (is (c-has (c-main-error "int x; printf(\"%d\", x);") "x is used before it has been given a value"))
  (is (c-has (c-main-error "int *p = malloc(4 * sizeof(int)); free(p); p[0] = 1;") "freed"))
  (is (c-has (c-main-error "int *p = malloc(4); free(p); free(p);") "already been freed"))
  (is (c-has (c-main-error "int a[2], b[2]; int *p = a, *q = b; if (p < q) puts(\"lt\");") "different objects"))
  (is (c-has (c-main-error "char s[3]; strcpy(s, \"hello\");") "too small"))
  (is (c-has (c-main-error "int z = 0; printf(\"%d\", 5 / z);") "Division by zero"))
  (is (c-has (c-main-error "int a[4]; int *p = a + 5;") "Pointer arithmetic leaves"))
  (is (c-has (c-main-error "int (*f)(int) = 0; f(3);") "null function pointer"))
  (is (c-has (c-main-error "printf(\"%d\\n\", 3.5);") "%d needs an integer"))
  (is (c-has (c-main-error "int *p = malloc(sizeof(int)); int v = *p;") "has not been given a value"))
  (is (c-has (c-main-error "assert(1 == 2);") "Assertion failed: 1 == 2"))
  (is (c-has (c-main-error "struct s { int a; } *sp = 0; sp->a = 1;") "null pointer"))
  (is (c-has (c-main-error "char s[2] = {'a', 'b'}; printf(\"%s\", s);") "no terminating null"))
  ;; the checks can be turned off: then uninitialised variables are not caught
  (is (c-has (let ((*c-check-uninitialized* nil)) (handler-case (c-main "int x; x = x + 1;") (error (e) (princ-to-string e)))) "")))

(deftest c-compile-errors
  (is (c-has (princ-to-string (car (c-errors "int main(void) { return y; }"))) "y is not declared"))
  (is (c-has (princ-to-string (car (c-errors "int f(int a); int main(void) { f(1, 2); return 0; }"))) "f takes 1 argument, not 2"))
  (is (c-has (princ-to-string (car (c-errors "struct p { int x; }; int main(void) { struct p v; v.z = 1; return 0; }"))) "has no member z"))
  (is (c-has (princ-to-string (car (c-errors "int main(void) { const int k = 1; k = 2; return 0; }"))) "const"))
  (is (c-has (princ-to-string (car (c-errors "int main(void) { goto nowhere; }"))) "label nowhere"))
  (is (c-has (princ-to-string (car (c-errors "int main(void) { break; }"))) "break outside"))
  (is (c-has (princ-to-string (car (c-errors "int main(void) { int *p = 5; return 0; }"))) "without a cast"))
  (let ((errs (c-errors "int main(void) {
  int x = q;
  return z;
}")))
    (is-equal 2 (length errs))
    (is-equal '(2 3) (mapcar #'c-error-line errs)))
  ;; warnings do not stop the compilation
  (let ((ws (c-warnings "int main(void) { printf(\"x\"); return 0; }")))
    (is (c-has (princ-to-string (car ws)) "without a declaration"))))

;;; ---- units, files and Lisp ---------------------------------------------------------------------------------------

(defparameter *c-shapes*
  "#include <stdio.h>
#include <clos.h>
class shape { char *name; };
class circle : shape { double r = 1.0; };
class rect : shape { double w, h; };
generic double area(shape *s);
generic void describe(shape *s);
method double area(circle *c) { return 3.0 * c->r * c->r; }
method double area(rect *r) { return r->w * r->h; }
method void describe(shape *s) { printf(\"%s %g\", s->name, area(s)); }
method before void describe(shape *s) { printf(\"[%s] \", class_name(s)); }
method around void describe(circle *c) { printf(\"<\"); call_next_method(); printf(\">\"); }
method after void describe(shape *s) { printf(\";\"); }
")

(defun c-shapes (body) (c-run (format nil "~A~A" *c-shapes* body)))
(defun c-shapes-error (body) (c-run-error (format nil "~A~A" *c-shapes* body)))
(defun c-shapes-errors (body) (mapcar #'c-error-message (c-errors (format nil "~A~A" *c-shapes* body))))

(deftest c-objects
  ;; classes, make, inheritance, dispatch and the standard method combination
  (is-equal "<[circle] disk 12;>[rect] box 7;<[circle] unit 3;>"
            (c-shapes "int main(void) {
  shape *s[3] = { make(circle, .name = \"disk\", .r = 2.0), make(rect, .name = \"box\", .w = 2, .h = 3.5), make(circle, .name = \"unit\") };
  for (int i = 0; i < 3; i++) describe(s[i]);
  return 0; }"))
  ;; checked downcasts, is_a, slots as places
  (is-equal "1 0 300 4"
            (c-shapes "int main(void) { shape *s = make(circle); rect *t = make(rect, .w = 1, .h = 1);
  circle *c = (circle *) s; c->r = 10; t->w += 3;
  printf(\"%d %d %g %g\", is_a(s, circle), is_a(t, circle), area(c), t->w); return 0; }"))
  ;; multiple dispatch, next_method_p, call_next_method with arguments, multiple inheritance, object
  (is-equal "11 2 0 | named gold thing | 2 badge 1 | 5"
            (c-shapes "generic int collide(shape *a, shape *b);
method int collide(shape *a, shape *b) { return 0; }
method int collide(circle *a, rect *b) { return 1 + 10 * next_method_p() + 100 * call_next_method(); }
method int collide(rect *a, circle *b) { return 2; }
class named { char *label = \"none\"; };
class badge : circle, named { int n; };
generic void show(object x);
method void show(object x) { printf(\"thing\"); }
method void show(named *x) { printf(\"named %s \", x->label); call_next_method(); }
generic int twice(shape *s, int n);
method int twice(shape *s, int n) { return n; }
method int twice(circle *s, int n) { return 2 + call_next_method(s, n + 1); }
int main(void) {
  shape *c = make(circle), *r = make(rect);
  printf(\"%d %d %d | \", collide(c, r), collide(r, c), collide(c, c));
  badge *b = make(badge, .r = 2, .label = \"gold\");
  show(b); printf(\" | \");
  object o = b;
  printf(\"%g %s %d | %d\", b->r, class_name(o), is_a(o, named), twice(c, 2));
  return 0; }"))
  ;; struct and array slots are fresh for every object and copied on assignment
  (is-equal "5 3 7"
            (c-run "#include <stdio.h>
#include <clos.h>
struct pt { int x, y; };
class poly { struct pt pts[3]; int n = 0; struct pt origin; };
int main(void) { poly *p = make(poly), *q = make(poly); struct pt o = {7, 8};
  p->pts[1].x = 5; p->n++; p->n += 2; p->origin = o; o.x = 0; q->n = 9;
  printf(\"%d %d %d\", p->pts[1].x, p->n, p->origin.x); return 0; }"))
  ;; a subclass redeclares an inherited slot to give it a new initial value (one slot, as in CLOS)
  (is-equal "Pico: Meow! Henry: Woof! Rex: Grr! Noise!"
            (c-run "#include <stdio.h>
#include <clos.h>
class pet { char *name = \"Petty\"; char *noise = \"Noise!\"; };
class cat : pet { char *noise = \"Meow!\"; };
class dog : pet { char *noise = \"Woof!\"; };
class puppy : dog { char *noise; };
generic void speak(pet *p);
method void speak(pet *p) { printf(\"%s: %s \", p->name, p->noise); }
int main(void) { speak(make(cat, .name = \"Pico\")); speak(make(dog, .name = \"Henry\")); speak(make(puppy, .name = \"Rex\", .noise = \"Grr!\"));
  printf(\"%s\", make(pet)->noise); return 0; }"))
  ;; but not a new type; and an error in one slot leaves the class defined, without follow-on errors
  (let ((errs (mapcar #'c-error-message (c-errors "#include <clos.h>
class pet { char *noise = \"x\"; };
class cat : pet { int noise = 3; void v; };
class a { int x; }; class b { double x; }; class c : a, b { };
int main(void) { cat *k = make(cat); pet *p = k; return 0; }"))))
    (is-equal 3 (length errs))
    (is (c-has (first errs) "The slot noise is char * in a superclass of cat; a subclass may give it a new initial value but not a new type"))
    (is (c-has (second errs) "The slot v cannot have type void"))
    (is (c-has (third errs) "c inherits the slot x as both int and double")))
  ;; run-time checks
  (is (c-has (c-shapes-error "int main(void) { shape *s = make(rect); circle *c = (circle *) s; return 0; }")
             "the object is a rect, not a circle"))
  (is (c-has (c-shapes-error "int main(void) { rect *r = make(rect, .w = 1); printf(\"%g\", r->h); return 0; }")
             "r->h is used before it has been given a value"))
  (is (c-has (c-shapes-error "int main(void) { rect *r = NULL; r->w = 1; return 0; }") "the object pointer is null"))
  (is (c-has (c-shapes-error "class tri : shape { }; int main(void) { printf(\"%g\", area(make(tri))); return 0; }")
             "No applicable method"))
  ;; compile-time checks
  (let ((errs (c-shapes-errors "class other { int x; };
circle c;
method double perimeter(circle *c) { return 0; }
method double area(other *o) { return 0; }
method before double area(circle *c) { return call_next_method(); }
method int area(rect *r) { return 0; }
int main(void) { shape *s = make(circle, .z = 1); circle *p = s; other *o = make(other); circle *q = o;
  p++; double *d = &p->r; int n = sizeof(circle); p.r = 1; object x = make(object); return 0; }")))
    (dolist (m '("The variable c cannot have the type class circle: objects are used through pointers (circle *)"
                 "perimeter is not a generic function"
                 "Parameter 1 of the method is class other *, which is not class shape * or a subclass of it"
                 "call_next_method cannot be used in a before method"
                 "The method returns int; the generic function area returns double"
                 "class circle has no slot z"
                 "class shape * becomes class circle * only with a cast"
                 "class other * cannot become class circle * (the classes are not related)"
                 "++ or -- on class circle *"
                 "The address of the slot p->r cannot be taken"
                 "sizeof cannot be applied to class circle"
                 "p is an object: its slots are reached with ->"
                 "object is the root class"))
      (is (find-if (lambda (e) (c-has e m)) errs))))
  ;; without <clos.h>, class, generic and method are ordinary names
  (is-equal 7 (nth-value 1 (c-run "int class = 3; int method(int generic) { return generic + class; } int main(void) { return method(4); }")))
  (is (c-has (c-error-message (car (c-errors "class shape { int x; };"))) "Declaration expected")))

(deftest c-objects-and-lisp
  ;; the classes and generic functions are CLOS ones: Lisp makes objects, calls methods and adds subclasses
  (c-compile-string (format nil "~Aint main(void) { return 0; }" *c-shapes*) :package "C-CLOS-TEST")
  (let ((c (make-instance (intern "circle" "C-CLOS-TEST") :|r| 1d0)))
    (is-equal 3d0 (funcall (intern "area" "C-CLOS-TEST") c)))
  (let ((tri (intern "LISP-TRI" "C-CLOS-TEST")))
    (eval `(defclass ,tri (,(intern "shape" "C-CLOS-TEST")) ()))
    (eval `(defmethod ,(intern "area" "C-CLOS-TEST") ((x ,tri)) 0.5d0)))
  (is-equal "0.5 1"
            (c-run "#include <stdio.h>
#include <lisp.h>
#include <clos.h>
class shape;
generic double area(shape *s);
int main(void) { object t = lisp_call(\"cl::make-instance\", lisp_symbol(\"c-clos-test::lisp-tri\"));
  printf(\"%g %d\", area((shape *) t), is_a(t, shape)); return 0; }" :package "C-CLOS-TEST"))
  ;; one method recompiled alone (the editor's compile definition)
  (let ((src "#include <clos.h>
class a { int v = 1; };
generic int f(a *x);
method int f(a *x) { return x->v; }
int main(void) { return f(make(a)); }"))
    (c-compile-string src :package "C-CLOS-INC")
    (is-equal 1 (c-execute :package "C-CLOS-INC"))
    (let ((src2 (%string-concat (subseq src 0 (search "x->v" src)) "x->v + 41; }
int main(void) { return f(make(a)); }")))
      (is-equal '("f") (mapcar #'symbol-name (c-compile-string src2 :package "C-CLOS-INC" :only-at (search "method" src2))))
      (is-equal 42 (c-execute :package "C-CLOS-INC")))))

(deftest c-units-and-lisp
  ;; two translation units: externs are shared, statics are not
  (c-compile-string "extern int shared; int helper(int); static int priv(void) { return 1; }
int main(void) { shared += helper(2) + priv(); return shared; }" :file "a.c" :package "C-TEST-UNITS")
  (c-compile-string "int shared = 40; static int priv(void) { return 100; } int helper(int x) { return x - 1 + priv() - 100; }"
                    :file "b.c" :package "C-TEST-UNITS")
  (is-equal 42 (c-execute :package "C-TEST-UNITS"))
  ;; incremental compilation: only the function at the offset is compiled
  (let ((src "int shared = 40; static int priv(void) { return 100; } int helper(int x) { return x * 10; }"))
    (is-equal (list (intern "helper" "C-TEST-UNITS"))
              (c-compile-string src :file "b.c" :package "C-TEST-UNITS" :only-at (search "helper" src))))
  (is-equal 61 (c-execute :package "C-TEST-UNITS"))
  ;; C functions are Lisp functions; Lisp data crosses with c-string and friends
  (is-equal 70 (funcall (intern "helper" "C-TEST-UNITS") 7))
  (c-compile-string "#include <string.h>
int count_e(const char *s) { int n = 0; while (*s) if (*s++ == 'e') n++; return n; }" :package "C-TEST-UNITS")
  (is-equal 3 (funcall (intern "count_e" "C-TEST-UNITS") (c-string "excellent")))
  (is-equal "round trip ü" (c-lisp-string (c-string "round trip ü")))
  (is-equal '(1 2 3) (c-array-elements (c-array '(1 2 3)) 3))
  ;; calling Lisp from C: #pragma lisp, and lisp.h
  (defun c-test-twice (n) (* 2 n))
  (is-equal (format nil "84 (3 2 1) 6~%")
            (c-run "#include <stdio.h>
#include <lisp.h>
int twice(int n);
#pragma lisp twice \"cl-user::c-test-twice\"
int main(void) {
  lispobject l = lisp_cons(lisp_from_int(1), lisp_cons(lisp_from_int(2), lisp_cons(lisp_from_int(3), lisp_nil())));
  printf(\"%d \", twice(42));
  lisp_print(lisp_call(\"cl:reverse\", l));
  printf(\" %ld\\n\", lisp_integer(lisp_call(\"cl:+\", lisp_from_int(1), lisp_from_int(2), lisp_from_int(3))));
  return 0; }")))

(deftest c-files-and-systems
  (let* ((dir (format nil "~A/" (c-tmp "dir"))) (main (%string-concat dir "prog.c")) (hdr (%string-concat dir "util.h"))
         (util (%string-concat dir "util.c")))
    (ensure-directories-exist main)
    (with-open-file (o hdr :direction :output :if-exists :supersede) (format o "#define GREETING \"hi from a header\"~%int triple(int);~%"))
    (with-open-file (o util :direction :output :if-exists :supersede) (format o "/* -*- Mode: C; Package: C-TEST-FILES -*- */~%#include \"util.h\"~%int triple(int x) { return 3 * x; }~%"))
    (with-open-file (o main :direction :output :if-exists :supersede)
      (format o "/* -*- Mode: C; Package: C-TEST-FILES -*- */~%#include <stdio.h>~%#include \"util.h\"~%int main(void) { printf(\"%s %d\\n\", GREETING, triple(14)); return 0; }~%"))
    (is (c-source-file-p main))
    (is-equal "C-TEST-FILES" (getf (c-file-attributes (%read-file-string main)) :package))
    (c-load-file util)
    ;; compiled to a fasl and loaded
    (let ((fasl (c-compile-file main :load t)))
      (is (probe-file fasl)))
    (is-equal (format nil "hi from a header 42~%")
              (let ((out (make-string-output-stream))) (c-execute :package "C-TEST-FILES" :output out) (get-output-stream-string out)))
    ;; a file with errors: the error names the file and line, and the warnings database keeps it
    (with-open-file (o util :direction :output :if-exists :supersede) (format o "int triple(int x) {~%  return 3 * y;~%}~%"))
    (is (c-has (handler-case (progn (c-load-file util) nil) (error (e) (princ-to-string e))) "line 2"))
    (is-equal 2 (cwarning-line (car (c-compiler-warnings util))))))

;;; ---- C mode -------------------------------------------------------------------------------------------------------

(defun c-editor ()
  (multiple-value-bind (wm ed) (make-editor-wm)
    (setf (buffer-mode (ed-buffer ed)) 'c-mode)
    (values wm ed (ed-buffer ed))))

(defun c-point (b) (cons (point-line b) (point-col b)))

(defparameter *c-demo-buffer* "#include <stdio.h>
int main(void)
{
    int i;
    for (i = 0; i < 3; i++)
        printf(\"%d\\n\", i);
    switch (i) {
    case 3:
        puts(\"three\");
        break;
    }
    return 0;
}")

(deftest c-mode-basics
  (is-equal 'c-mode (file-mode-for "/tmp/x/prog.c"))
  (is-equal 'c-mode (file-mode-for "defs.h"))
  (is-equal '((0 3 :builtin) (4 8 :defname) (9 13 :builtin) (17 20 :builtin) (25 26 :constant) (28 32 :builtin) (36 44 :comment))
            (c-line-syntax "int main(void) { int x = 1; char c; /* hi */" nil))
  (is-equal '((0 8 :builtin) (9 18 :string)) (c-line-syntax "#include <stdio.h>" nil))
  (multiple-value-bind (spans state) (c-line-syntax "x = 1; /* open" nil)
    (is-equal :block state)
    (is-equal :comment (caddr (car (last spans)))))
  (multiple-value-bind (wm ed b) (c-editor)
    ;; typing a program with C-j indents it
    (dolist (l '("#include <stdio.h>" "int main(void)" "{" "int i;" "for (i = 0; i < 3; i++)" "printf(\"%d\\n\", i);"
                 "switch (i) {" "case 3:" "puts(\"three\");" "break;" "}" "return 0;"))
      (ed-type wm l) (ed-keys wm "C-j"))
    (ed-type wm "}")
    (is-equal *c-demo-buffer* (buffer-string b))
    ;; the bracket matching the one at point
    (buf-goto b 2 0)
    (is-equal (list (buf-offset b 2 0) (buf-offset b 12 0)) (c-match-offsets b))
    ;; compiling and running from the buffer
    (ed-keys wm "C-c C-b")
    (is-equal "main compiled" (ed-message ed))
    (is-equal (format nil "0~%1~%2~%three~%")
              (let ((out (make-string-output-stream))) (c-execute :output out) (get-output-stream-string out)))
    ;; definitions
    (buffer-set-text b "int a;
int f(void) { return 1; }
int g(void) { return 2; }")
    (buf-goto b 2 5)
    (ed-keys wm "C-M-a") (is-equal '(2 . 0) (c-point b))
    (ed-keys wm "C-M-a") (is-equal '(1 . 0) (c-point b))
    (ed-keys wm "C-M-e") (is-equal '(1 . 25) (c-point b))
    ;; C-c C-c compiles only the function at point
    (buf-goto b 1 3) (ed-keys wm "C-c C-c")
    (is-equal "f compiled" (ed-message ed))))

(deftest c-mode-errors-and-warnings
  (multiple-value-bind (wm ed b) (c-editor)
    (buffer-set-text b "int main(void)
{
    int x = ;
    return y;
}")
    (buf-goto b 0 0)
    (ed-keys wm "C-c C-n") (is-equal '(2 . 12) (c-point b))
    (ed-keys wm "C-c C-b")
    (is (c-has (ed-message ed) "error"))
    (buffer-set-text b "int main(void)
{
    int x = 1;
    return y;
}")
    (ed-keys wm "C-c C-b")
    (is (c-has (ed-message ed) "1 error; line 4: y is not declared"))
    (buf-goto b 0 0)
    (ed-keys wm "C-.") (is-equal '(3 . 11) (c-point b))
    (buffer-set-text b "int main(void) { return 0; }")
    (ed-keys wm "C-c C-b")
    (is-equal "main compiled" (ed-message ed))
    ;; the attribute list
    (%c-set-attributes b :package "MYC")
    (is-equal "/* -*- Mode: C; Package: MYC -*- */" (buf-line b 0))
    (is-equal "MYC" (%c-buffer-package b))))
