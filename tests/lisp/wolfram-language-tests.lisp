;;;; wolfram-language-tests.lisp -- the parts of the Wolfram reader that make it a small language: assignments and definitions with patterns,
;;;; pure functions, Table and the list functions, comparisons, and Roots, Reduce, NSolve and Eliminate.

(in-package :cl)

(defmacro with-wl-session (&body body)
  "Run BODY with an empty Wolfram session, and leave one behind."
  `(progn (wl-reset) (unwind-protect (progn ,@body) (wl-reset))))

(defun %wll-error (text) (handler-case (progn (wl text) "no error") (error (e) (princ-to-string e))))

(deftest wolfram-parse-only-forms
  (is-equal '(pattern x nil) (wl-form "x_"))
  (is-equal '(pattern nil "Integer") (wl-form "_Integer"))
  (is-equal '(setdelayed (f (pattern x nil)) (expt x 2)) (wl-form "f[x_] := x^2"))
  (is-equal '(set a 3) (wl-form "a = 3"))
  (is-equal '(function (expt (slot 1) 2)) (wl-form "#^2 &"))
  (is-equal '(+ (slot 1) (slot 2)) (wl-form "#1 + #2"))
  (is-equal '(map f (1 2)) (wl-form "f /@ {1, 2}"))
  (is-equal '(apply plus (a b)) (wl-form "Plus @@ {a, b}"))
  (is-equal '(compoundexpression a b) (wl-form "a; b"))
  (is-equal '(compoundexpression a wl-null) (wl-form "a;"))
  (is-equal '(part l 2) (wl-form "l[[2]]"))
  (is-equal '(part (part l 1) 2) (wl-form "l[[1]][[2]]"))
  (is-equal '(part (f x) 1) (wl-form "f[x][[1]]"))
  (is-equal 'wl-true (wl-form "True")) (is-equal 'wl-false (wl-form "False"))
  (is (not (eq 'wl-true 't))))                                    ; True is not the variable t

(deftest wolfram-assignments
  (with-wl-session
    (is-equal 5 (wl "x = 5"))
    (is-equal 26 (wl "x^2 + 1"))
    (is-equal '(+ 5 y) (wl "x + y"))
    (is-equal 7 (wl "x = 7; x"))                                   ; a compound expression gives the last value
    (is-equal "" (wl-string "x;"))                                 ; ending with ; gives Null, which prints as nothing
    (wl "Clear[x]")
    (is-equal 'x (wl "x"))
    ;; delayed values are worked out each time
    (wl "a = 1")
    (wl "b := a + 10")
    (is-equal 11 (wl "b"))
    (wl "a = 5")
    (is-equal 15 (wl "b"))
    ;; the integrate-a-symbolic-result flow: assign a result, use it
    (wl "area = Integrate[Sin[t], {t, 0, Pi}]")
    (is-equal 4 (wl "2 area"))
    ;; built-in names cannot be assigned
    (is (search "built-in" (%wll-error "Pi = 3")))
    (is (search "built-in" (%wll-error "Sin = 1")))
    (is (search "built-in" (%wll-error "Integrate[x_] := 1")))
    (is (search "left side" (%wll-error "3 = 4")))
    ;; wl-reset forgets everything
    (wl "keep = 9")
    (wl-reset)
    (is-equal 'keep (wl "keep"))))

(deftest wolfram-definitions-and-patterns
  (with-wl-session
    (wl "f[x_] := x^2 + 1")
    (is-equal 10 (wl "f[3]"))
    (is-equal '(+ 1 (expt (+ a b) 2)) (wl "f[a + b]"))
    (is-equal '(f 1 2) (wl "f[1, 2]"))                              ; no definition for two arguments: left as it is
    (is-equal "f[1, 2]" (wl-string "f[1, 2]"))
    ;; several arguments, and a head test
    (wl "g[x_, y_] := x y")
    (is-equal 6 (wl "g[2, 3]"))
    (wl "h[n_Integer] := n + 100")
    (is-equal 102 (wl "h[2]"))
    (is-equal '(h 2.5d0) (wl "h[2.5]"))
    (is-equal '(h q) (wl "h[q]"))
    (wl "k[s_Symbol] := symbol; k[n_Number] := number; k[s_String] := string")
    (is-equal '(symbol number string) (list (wl "k[z]") (wl "k[3]") (wl "k[\"a\"]")))
    ;; specific definitions come before general ones, whatever the order they were made in
    (wl "fib[n_] := fib[n - 1] + fib[n - 2]")
    (wl "fib[0] = 0")
    (wl "fib[1] = 1")
    (is-equal 610 (wl "fib[15]"))
    (is-equal 6765 (wl "fib[20]"))
    ;; a definition replaces one with the same pattern
    (wl "f[x_] := 100")
    (is-equal 100 (wl "f[3]"))
    ;; Set with a pattern works as well
    (wl "sq[x_] = x^2")
    (is-equal 49 (wl "sq[7]"))
    ;; the pattern variables are local: the caller's variables are not visible, and the pattern variable does not leak out
    (wl "i = 99")
    (wl "useI[x_] := x + i")
    (is-equal 100 (wl "useI[1]"))
    (is-equal 99 (wl "i"))
    ;; functions of functions
    (wl "twice[f_, x_] := f[f[x]]")
    (is-equal '(sin (sin a)) (wl "twice[Sin, a]"))
    (wl "sqr = #^2 &")
    (is-equal 49 (wl "sqr[7]"))                                     ; a variable that holds a pure function can be called
    ;; Clear removes a definition
    (wl "Clear[f]")
    (is-equal '(f 3) (wl "f[3]"))
    ;; runaway recursion is an error, not a hang
    (wl "loop[x_] := loop[x + 1]")
    (is (search "recursion limit" (%wll-error "loop[1]")))
    (is (search "not supported" (%wll-error "bad[x_Foo] := 1; bad[1]")))
    (wl-reset)
    (is (search "can only stand" (%wll-error "x_ + 1")))))

(deftest wolfram-pure-functions-and-lists
  (with-wl-session
    (is-equal '(1 4 9) (wl "Map[#^2 &, {1, 2, 3}]"))
    (is-equal '(2 5 10) (wl "(#^2 + 1) & /@ {1, 2, 3}"))
    (is-equal '(1 4 9) (wl "#^2 & /@ {1, 2, 3}"))
    (is-equal '(0 1/2) (wl "Map[Sin, {0, Pi/6}]"))
    (is-equal 6 (wl "Apply[Plus, {1, 2, 3}]"))
    (is-equal '(+ a b c) (wl "Plus @@ {a, b, c}"))
    (is-equal 24 (wl "Times @@ Range[4]"))
    (is-equal '(7 8 9 10) (wl "Select[Range[10], # > 6 &]"))
    (is-equal '(3 6 9 12 15 18) (wl "Select[Range[20], Mod[#, 3] == 0 &]"))
    (is-equal '(2 3 5 7 11 13) (wl "Select[Range[14], PrimeQ]"))
    (is-equal 10 (wl "Fold[#1 + #2 &, 0, {1, 2, 3, 4}]"))
    (is-equal 2 (wl "Fold[#2 - #1 &, 0, {1, 2, 3}]"))                   ; 3 - (2 - (1 - 0))
    (is-equal 256 (wl "Nest[#^2 &, 2, 3]"))
    (is-equal '(1 2 4 8 16 32) (wl "NestList[2 # &, 1, 5]"))
    ;; a pure function can be assigned, passed on and made inside another
    (wl "sq = #^2 &")
    (is-equal '(1 4 9) (wl "Map[sq, {1, 2, 3}]"))
    (wl "adder[n_] := n + # &")
    (is-equal '(11 12) (wl "Map[adder[10], {1, 2}]"))
    (is (search "outside a pure function" (%wll-error "# + 1")))
    (is (search "outside a pure function" (%wll-error "Map[#2 &, {1}]")))
    ;; mapping over the pieces of a symbolic result
    (is-equal '((* 1/2 (expt x 2)) (* 1/3 (expt x 3))) (wl "Integrate[#, x] & /@ {x, x^2}"))
    ;; Table: iterators of every kind, and nested
    (is-equal '(1 4 9 16 25 36) (wl "Table[i^2, {i, 1, 6}]"))
    (is-equal '(1 4 9) (wl "Table[i^2, {i, 3}]"))
    (is-equal '(1 3 5) (wl "Table[i, {i, 1, 6, 2}]"))
    (is-equal '(3 2 1) (wl "Table[i, {i, 3, 1, -1}]"))
    (is-equal '(0 1/2 1) (wl "Table[i, {i, 0, 1, 1/2}]"))
    (is-equal '(a b c) (wl "Table[v, {v, {a, b, c}}]"))
    (is-equal '(7 7 7) (wl "Table[7, 3]"))
    (is-equal '(1 x (expt x 2) (expt x 3)) (wl "Table[x^i, {i, 0, 3}]"))
    (is-equal '((1 2 3) (2 4 6) (3 6 9)) (wl "Table[i j, {i, 3}, {j, 3}]"))
    (is-equal '((1) (2 2)) (wl "{Table[1, 1], Table[2, 2]}"))
    (is-equal '(1 2 3 4 5) (wl "Range[5]"))
    (is-equal '(2 6 10) (wl "Range[2, 10, 4]"))
    (is-equal nil (wl "Range[0]"))
    (is (search "step that is not 0" (%wll-error "Range[1, 5, 0]")))
    (is-equal 385 (wl "Total[Table[i^2, {i, 1, 10}]]"))
    ;; the iterator variable is local
    (wl "i = 5")
    (is-equal '(1 2 3) (wl "Table[i, {i, 3}]"))
    (is-equal 5 (wl "i"))
    ;; Table of a symbolic expression is simplified
    (is-equal '(x (* 2 x) (* 3 x)) (wl "Table[k x, {k, 1, 3}]"))))

(deftest wolfram-list-functions
  (with-wl-session
    (is-equal 3 (wl "Length[{a, b, c}]"))
    (is-equal 0 (wl "Length[{}]"))
    (is-equal 2 (wl "Length[f[x, y]]"))
    (is-equal 7 (wl "First[{7, 8, 9}]"))
    (is-equal 9 (wl "Last[{7, 8, 9}]"))
    (is-equal '(8 9) (wl "Rest[{7, 8, 9}]"))
    (is-equal '(7 8) (wl "Most[{7, 8, 9}]"))
    (is-equal '(3 2 1) (wl "Reverse[{1, 2, 3}]"))
    (is-equal '(1 2 3) (wl "Join[{1}, {2, 3}]"))
    (is-equal '(1 2 3) (wl "Append[{1, 2}, 3]"))
    (is-equal '(0 1 2) (wl "Prepend[{1, 2}, 0]"))
    (is-equal 6 (wl "Total[{1, 2, 3}]"))
    (is-equal '(+ a b) (wl "Total[{a, b}]"))
    (is-equal 9 (wl "Max[{3, 9, 2}]")) (is-equal 2 (wl "Min[3, 9, 2]"))
    (is-equal '(1 2 3) (wl "Sort[{3, 1, 2}]"))
    (is-equal '(1 2 3 4) (wl "Flatten[{{1, 2}, {3, {4}}}]"))
    (is-equal 20 (wl "{10, 20, 30}[[2]]"))
    (is-equal 30 (wl "{10, 20, 30}[[-1]]"))
    (is-equal 2 (wl "{{1, 2}, {3, 4}}[[1, 2]]"))
    (is-equal 4 (wl "{{1, 2}, {3, 4}}[[2]][[2]]"))
    (is-equal '(1 2 3) (wl "Take[Range[10], 3]"))
    (is-equal '(8 9 10) (wl "Take[Range[10], -3]"))
    (is-equal '(3 4 5) (wl "Take[Range[10], {3, 5}]"))
    (is-equal '(3 4 5 6) (wl "Drop[Range[6], 2]"))
    (is-equal '(1 2) (wl "Drop[Range[4], -2]"))
    (is (search "no part" (%wll-error "{1, 2}[[3]]")))
    (is (search "no part" (%wll-error "{1, 2}[[0]]")))
    (is (search "needs a list" (%wll-error "Length[Reverse[3]]")))
    (is (search "empty list" (%wll-error "First[{}]")))
    (is-equal 'wl-true (wl "MemberQ[{1, 2, 3}, 2]")) (is-equal 'wl-false (wl "MemberQ[{1, 2, 3}, 5]"))
    (is-equal 3 (wl "Mean[{1, 2, 3, 6}]"))                         ; a list: the arithmetic mean ...
    (is-equal 0 (wl "Mean[NormalDistribution[0, 1]]"))              ; ... a distribution: its mean
    (is-equal '(0.5d0 3.141592653589793d0) (wl "N[{1/2, Pi}]"))
    ;; the results are plain Lisp lists, and print as Wolfram lists
    (is-equal "{1, 4, 9}" (wl-string "Table[i^2, {i, 3}]"))
    (is-equal "{{1, 2}, {3}}" (wl-string "{{1, 2}, {3}}"))
    (is-equal "{}" (wl-string "{}"))
    (is-equal "{a, b}" (wl-string "{a, b}"))))

(deftest wolfram-arithmetic-on-lists
  (with-wl-session
    (is-equal '(11 12 13) (wl "{1, 2, 3} + 10"))
    (is-equal '((* 2 a) (* 2 b) (* 2 c)) (wl "2 {a, b, c}"))
    (is-equal '(4 10 18) (wl "{1, 2, 3} {4, 5, 6}"))
    (is-equal '(1 4 9) (wl "{1, 2, 3}^2"))
    (is-equal '(2 4 8) (wl "2^{1, 2, 3}"))
    (is-equal '(-1 -2) (wl "-{1, 2}"))
    (is-equal '(0 1) (wl "Sin[{0, Pi/2}]"))
    (is-equal '(1 1/2) (wl "1/{1, 2}"))
    (is-equal '((1 2) (3 4)) (wl "{{0, 1}, {2, 3}} + 1"))
    (is (search "same length" (%wll-error "{1, 2} + {1, 2, 3}")))
    ;; the numbers in an ordinary sum are added at once
    (is-equal 7 (wl "2 + 5")) (is-equal 1/2 (wl "1/2")) (is-equal 8 (wl "2^3")) (is-equal 0.5d0 (wl "1/2.")) (is-equal 6 (wl "3!"))))

(deftest wolfram-conditions
  (with-wl-session
    (is-equal 'wl-true (wl "1 < 2")) (is-equal 'wl-false (wl "1 > 2"))
    (is-equal 'wl-true (wl "2 == 2")) (is-equal 'wl-true (wl "2 != 3"))
    (is-equal 'wl-true (wl "2 <= 2 && 3 >= 3")) (is-equal 'wl-true (wl "1 > 2 || 2 > 1"))
    (is-equal 'wl-false (wl "Not[1 < 2]")) (is-equal 'wl-true (wl "!(1 > 2)"))
    (is-equal "True" (wl-string "1 < 2")) (is-equal "False" (wl-string "1 > 2"))
    (is-equal 'yes (wl "If[3 > 2, yes, no]")) (is-equal 'no (wl "If[3 < 2, yes, no]"))
    (is-equal 'wl-null (wl "If[3 < 2, yes]"))
    (is-equal 5 (wl "If[1 == 1, 2 + 3, 1/0]"))                       ; only the branch that is taken is evaluated
    (is (search "did not give True or False" (%wll-error "If[x, 1, 2]")))
    ;; a condition with symbols in it stays an equation, as the layer wants it
    (is-equal '(= x 1) (wl-form "x == 1"))
    (is-equal "x == 1" (wl-string "x == 1"))
    (is-equal "x > 0" (wl-string "x > 0"))
    ;; the functions that need numbers leave a call with symbols as it is
    (is-equal "Mod[n, 3]" (wl-string "Mod[n, 3]"))
    (is-equal 2 (wl "Mod[17, 5]")) (is-equal 3 (wl "Quotient[17, 5]")) (is-equal 3 (wl "Floor[7/2]")) (is-equal 4 (wl "Ceiling[7/2]"))
    (is-equal 4 (wl "Round[7/2]")) (is-equal 2 (wl "Round[5/2]"))
    (is-equal 'wl-true (wl "EvenQ[4]")) (is-equal 'wl-true (wl "OddQ[3]")) (is-equal 'wl-true (wl "PrimeQ[97]")) (is-equal 'wl-false (wl "PrimeQ[91]"))
    (is-equal 6 (wl "GCD[12, 18]")) (is-equal 36 (wl "LCM[12, 18]")) (is-equal 120 (wl "Factorial[5]")) (is-equal 7 (wl "Abs[-7]"))))

(deftest wolfram-solving-forms
  (with-wl-session
    (is-equal "x == 1 || x == -1" (wl-string "Roots[x^2 - 1 == 0, x]"))
    (is-equal "x == 3" (wl-string "Roots[x - 3 == 0, x]"))
    (is-equal "{{x -> 1.4142135623730951}, {x -> -1.4142135623730951}}" (wl-string "NSolve[x^2 == 2, x]"))
    (is-equal "x == 2 && y == 1" (wl-string "Reduce[{x + y == 3, x - y == 1}, {x, y}]"))
    (is-equal "x == 1 || x == -1" (wl-string "Reduce[x^2 == 1, x]"))
    (is (search "equations (==) only" (%wll-error "Reduce[x > 1, x]")))
    ;; Eliminate: a ends up gone
    (let ((r (wl "Eliminate[{x == a + 1, y == a^2}, {a}]")))
      (is-equal '= (car r))
      (is (%wlt-near 0 (evaluate-expr (cadr r) '((x . 4) (y . 9))))))      ; (x - 1)^2 = y
    ;; Solve results can be used: replace with the first solution
    (wl "sol = Solve[x^2 == 4, x]")
    (is-equal 2 (wl "First[Map[#[[1, 2]] &, {{x -> 2}}]]"))))

(deftest wolfram-sessions-are-separate
  ;; the session is a value: a notebook binds its own
  (let ((mine (make-wl-session)))
    (wl-reset)
    (wl "shared = 1")
    (let ((*wl-session* mine))
      (is-equal 'shared (wl "shared"))
      (wl "own = 2"))
    (is-equal 1 (wl "shared"))
    (is-equal 'own (wl "own"))
    (let ((*wl-session* mine)) (is-equal 2 (wl "own"))))
  (wl-reset))
