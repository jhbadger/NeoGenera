;;;; fib: naive recursive Fibonacci -- function-call and integer-add speed.  Usage: fib N  (default 32)
#+sbcl (load (merge-pathnames "common.lisp" *load-truename*))   ; NeoGenera: run-neogenera.lisp loads it
(declaim (optimize (speed 3) (safety 0) (debug 0)))
(defun fib (n)
  (declare (fixnum n))
  (if (< n 2) n (the fixnum (+ (the fixnum (fib (- n 1))) (the fixnum (fib (- n 2)))))))
(defun bench-fib (n)
  (format t "fib(~D) = ~D~%" n (fib n)))
(bench-timed (lambda () (bench-fib (bench-arg 0 32))))
