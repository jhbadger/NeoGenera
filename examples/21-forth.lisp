;;; The Forth Tool Kit: ANS Forth in the Lisp world -- the programs of examples/forth/, and Forth and Lisp calling each other.
;;; expect: GC content:
(forth-reset)
(dolist (f '("hello" "numbers" "defining" "dna"))
  (format t "~&--- examples/forth/~A.fth~%" f)
  (forth-load-file (format nil "examples/forth/~A.fth" f)))

;; Forth from Lisp: FORTH:EVAL interprets text and returns the data stack; what Forth prints goes to *standard-output*.
(format t "~&--- from Lisp~%")
(forth:clear)
(format t "1 2 + 3 *  =>  ~S~%" (forth:eval "1 2 + 3 *"))
(forth:clear)
(multiple-value-bind (out stack) (forth:eval-output ": cube dup dup * * ; 7 cube . 1.5e0 f.")
  (format t "output ~S, stack ~S~%" out stack))

;; Lisp from Forth: FORTH:DEFINE makes a Lisp function a Forth word, and LISP-EVAL evaluates a Lisp expression.
(forth:define "LOG2" 1 1 (lambda (n) (1- (integer-length n))))
(forth:clear)
(format t "log2 of 1000000 in Forth: ~S~%" (forth:eval "1000000 LOG2"))
(forth:clear)
(format t "(expt 2 20) from Forth: ~S~%" (forth:eval "S\" (expt 2 20)\" LISP-EVAL"))

;; Errors are THROW codes: CATCH inside Forth, FORTH-ERROR in Lisp.
(forth:clear)
(format t "catch: ~S~%" (forth:eval ": risky 1 0 / ; ' risky CATCH"))
(handler-case (forth:eval "no-such-word")
  (forth-error (e) (format t "Lisp saw: ~A (code ~D)~%" e (forth-error-code e))))

;; The interactive loop reads lines from a stream; at the Listener type :Forth (BYE returns).
(forth-repl :input (make-string-input-stream (format nil "2 3 + .~%: sq dup * ;~%9 sq .~%bye~%")))

;; The Forth-level conformance suite checks the Core words in Forth itself.
(forth-reset)
(forth-load-file "tests/forth/core-tests.fth")
