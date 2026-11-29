;;; The C Tool Kit: ANSI C compiled into Lisp, with checked pointers, arrays and memory.
;;; expect: 92 solutions to the eight queens problem
(c-load-file "examples/c/queens.c")
(c-execute)

;; stdin can be a stream; argv comes from :args.
(c-load-file "examples/c/wordfreq.c")
(c-execute :args '("4")
           :input (make-string-input-stream
                   "It was the best of times, it was the worst of times, it was the age of wisdom,
it was the age of foolishness, it was the epoch of belief, it was the epoch of incredulity."))

;; C calls Lisp through #pragma lisp and <lisp.h>.
(defun lisp-median (numbers)
  (let* ((v (sort (coerce numbers 'vector) #'<)) (n (length v)))
    (if (oddp n) (aref v (floor n 2)) (/ (+ (aref v (1- (/ n 2))) (aref v (/ n 2))) 2))))
(c-load-file "examples/c/stats.c")
(c-execute)

;; <clos.h> gives C classes, generic functions and methods, compiled into CLOS.
(c-load-file "examples/c/shapes.c")
(c-execute)

;; A compiled C function is a Lisp function.
(c-compile-string "unsigned long fib(unsigned n) { unsigned long a = 0, b = 1; while (n--) { unsigned long t = a + b; a = b; b = t; } return a; }")
(format t "~&From Lisp: fib(90) = ~D~%" (c-user::|fib| 90))
(format t "From Lisp: strlen of a C string = ~D~%"
        (progn (c-compile-string "#include <string.h>
size_t len(const char *s) { return strlen(s); }")
               (c-user::|len| (c-string "héllo"))))

;; What C leaves undefined is an error here, naming the function and line.
(c-compile-string "#include <stdlib.h>
int main(void) {
    int *a = malloc(10 * sizeof *a), i, s = 0;
    for (i = 0; i <= 10; i++)
        a[i] = i;
    return s;
}")
(handler-case (c-execute)
  (c-runtime-error (e) (format t "~&Error: ~A~%" e)))
