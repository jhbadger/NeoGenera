;;; The Oberon Tool Kit: Oberon-07 compiled into Lisp, with the examples of Wirth's "Programming in Oberon".
;;; expect: 92 solutions; the first three:
(dolist (m '("Pattern" "Arrays" "Procedures" "Permute" "Postfix" "Queens" "Buffer" "BufferTest" "TableHandler" "XREF"
             "Figures" "Rectangles" "Circles" "Blinkers" "FiguresDemo"))
  (oberon-load-file (format nil "examples/oberon/~A.Mod" m)))

;; Commands are called as a click on them would call them in the Oberon System: the text after the name is the input
;; (Oberon.Par.text from Oberon.Par.pos), and what a command writes to Oberon.Log appears here.
(oberon-call "Pattern.Gcd 12 18 ~")
(oberon-call "Pattern.PowerFast 5.0 2   2.0 5   3.0 3 ~")
(oberon-call "Permute.Go ABC ~")
(oberon-call "Postfix.Parse a+b a*b+c a+b*c a*(b/[c-d]) ~")
(oberon-call "Arrays.Demo")
(oberon-call "Procedures.Demo")

;; The eight queens: 92 solutions, one per line; here are the first three.
(oberon-clear-log)
(let ((*standard-output* (make-string-output-stream))) (oberon-call "Queens.Find"))
(let ((s (oberon-log-string)))
  (format t "~&~D solutions; the first three:~%" (count #\Newline s))
  (let ((start 0))
    (dotimes (i 3)
      (let ((e (position #\Newline s :start start)))
        (format t "~A~%" (subseq s start e))
        (setq start (+ e 1))))))

;; One definition, two implementations: BufferTest sees the fifo, then (after BufferStack is compiled) the stack.
(oberon-call "BufferTest.Run")
(oberon-load-file "examples/oberon/BufferStack.Mod")
(oberon-call "BufferTest.Run")

;; Objects: figures of several modules answer messages sent to all of them (PIO 23).
(oberon-call "FiguresDemo.Run")

;; The cross reference generator reads the selection.
(oberon-set-selection (format nil "MODULE M; (* a comment~% with words *) VAR x, y: INTEGER;~%BEGIN x := 12; y := x + x END M."))
(oberon-call "XREF.Scan ~")

;; A module is a Lisp program too: compile one from a string, call its command, and its procedures from Lisp.
(oberon-compile-string "MODULE Sq; IMPORT Texts, Oberon; VAR W: Texts.Writer;
  PROCEDURE Square*(x: INTEGER): INTEGER; BEGIN RETURN x*x END Square;
  PROCEDURE Show*; BEGIN Texts.WriteInt(W, Square(12), 1); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf) END Show;
BEGIN Texts.OpenWriter(W) END Sq.")
(oberon-call "Sq.Show")
(format t "From Lisp: Sq.Square(7) = ~D~%" (funcall (symbol-function (intern "Sq.Square" "OBERON-USER")) 7))

;; Compile errors name the line and column; run-time errors the module and line.
(multiple-value-bind (names errors) (oberon-compile-string "MODULE Bad; VAR i: INTEGER; x: REAL;
BEGIN i := x END Bad.")
  (format t "~&~S: ~A~%" names (car errors)))
(oberon-compile-string "MODULE Trap; VAR a: ARRAY 3 OF INTEGER; i: INTEGER;
PROCEDURE Go*; BEGIN i := 3; a[i] := 1 END Go; END Trap.")
(handler-case (oberon-call "Trap.Go") (oberon-runtime-error (e) (format t "~&Error: ~A~%" e)))
