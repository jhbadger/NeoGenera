;;;; fuzz-tests.lisp -- deterministic fuzzing of the reader, printer, parsers and numeric kernels.
;;;;
;;;; Random and mutated inputs are fed to every parser and C primitive.  A function may succeed or signal an
;;;; ordinary error; what it must never do is crash the process (run this file under the ASan build:
;;;; `make asan` then see CONTRIBUTING.md), loop forever, or violate a mathematical identity.

(in-package :cl)

(defvar *fuzz-rng* (make-rng 20260101))
(defvar *fuzz-chars* (coerce "abcxyz ABCXYZ 0123456789 ()'`,;\"#|\\:.-+*/<>=@[]{}~%&^$!?_
" 'list))

(defun fuzz-string (&optional (max 60))
  (let* ((n (rand-int (+ max 1) *fuzz-rng*)) (s (make-string n #\a)))
    (dotimes (i n s)
      (setf (char s i) (if (< (rand-uniform *fuzz-rng*) 0.9) (rand-choice *fuzz-chars* *fuzz-rng*) (code-char (+ 1 (rand-int 126 *fuzz-rng*))))))))

(defun fuzz-mutate (s)
  "A copy of S with a few random edits (delete, insert, replace, truncate, duplicate a slice)."
  (let ((out (copy-seq s)))
    (dotimes (k (+ 1 (rand-int 4 *fuzz-rng*)) out)
      (let ((n (length out)))
        (when (> n 0)
          (let ((p (rand-int n *fuzz-rng*)))
            (case (rand-int 5 *fuzz-rng*)
              (0 (setq out (%string-concat (subseq out 0 p) (subseq out (min n (+ p 1))))))
              (1 (setq out (%string-concat (subseq out 0 p) (string (rand-choice *fuzz-chars* *fuzz-rng*)) (subseq out p))))
              (2 (setf (char out p) (rand-choice *fuzz-chars* *fuzz-rng*)))
              (3 (setq out (subseq out 0 p)))
              (t (setq out (%string-concat out (subseq out p (min n (+ p 8)))))))))))))

(defun fuzz-lines (text) (split-lines text))

(defmacro fuzz-each ((var count generator) &body body)
  "Run BODY COUNT times with VAR bound to fresh inputs from GENERATOR; ordinary errors are fine, crashes are not."
  `(let ((ok 0) (errors 0))
     (dotimes (i ,count)
       (let ((,var ,generator))
         (handler-case (progn ,@body (incf ok)) (error (e) (declare (ignore e)) (incf errors)))))
     (values ok errors)))

(defun seed-text (name) (join-lines (read-file-lines (fixture name))))

(deftest fuzz-reader-and-printer
  (let ((*read-eval* nil))
    (multiple-value-bind (ok errors) (fuzz-each (s 4000 (fuzz-string 50)) (read-from-string s))
      (is (> (+ ok errors) 3999)) (is (> ok 100)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-mutate "(defun f (x &key (y 2)) \"doc\" #'(lambda (z) `(a ,b ,@c)) #(1 2 3) #\\a 1/2 -1.5e3 'sym :key |Odd Sym| #x1F)")) (read-from-string s))
      (is (> (+ ok errors) 1999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 40)) (with-input-from-string (in s) (loop (let ((x (read in nil :eof))) (when (eq x :eof) (return))))))
      (is (> (+ ok errors) 1499)))
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 40)) (format nil s))
      (is (> (+ ok errors) 1499)))
    (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-string 12)) (parse-integer s :junk-allowed (evenp (length s))))
      (is (> (+ ok errors) 799))))
  ;; print/read round trip of random data
  (labels ((gen (depth)
             (case (rand-int (if (> depth 3) 6 8) *fuzz-rng*)
               (0 (- (rand-int 2000000 *fuzz-rng*) 1000000)) (1 (rand-int (expt 10 25) *fuzz-rng*)) (2 (/ (+ 1 (rand-int 99 *fuzz-rng*)) (+ 2 (rand-int 99 *fuzz-rng*))))
               (3 (rand-choice '("" "abc" "with \"quote\"" "back\\slash" "line
break" "ünï") *fuzz-rng*)) (4 (rand-choice '(foo bar |Hello World| :key nil t) *fuzz-rng*)) (5 (rand-choice '(#\a #\Space #\Newline #\λ) *fuzz-rng*))
               (6 (loop repeat (rand-int 4 *fuzz-rng*) collect (gen (+ depth 1)))) (t (coerce (loop repeat (rand-int 4 *fuzz-rng*) collect (gen (+ depth 1))) 'vector)))))
    (dotimes (i 600)
      (let ((x (gen 0))) (is (equalp x (read-from-string (prin1-to-string x))))))))

(deftest fuzz-text-parsers
  (let ((fa (seed-text "tiny.fa")) (fq (seed-text "tiny.fq")) (gb (seed-text "tiny.gb")) (gff (seed-text "tiny.gff3")) (vcf (seed-text "tiny.vcf")) (sam (seed-text "tiny.sam")) (bed (seed-text "tiny.bed")))
    (dolist (case (list (cons "fasta" (cons fa #'parse-fasta)) (cons "fastq" (cons fq #'parse-fastq)) (cons "genbank" (cons gb #'parse-genbank)) (cons "gff" (cons gff #'parse-gff))
                        (cons "vcf" (cons vcf #'parse-vcf)) (cons "sam" (cons sam #'parse-sam)) (cons "bed" (cons bed #'parse-bed))))
      (multiple-value-bind (ok errors) (fuzz-each (s 500 (fuzz-mutate (cadr case))) (funcall (cddr case) (fuzz-lines s)))
        (is-equal 500 (+ ok errors)) (is (> ok 20))))
    (multiple-value-bind (ok errors) (fuzz-each (s 500 (fuzz-string 80)) (parse-fasta (fuzz-lines s)) (parse-fastq (fuzz-lines s)) (parse-genbank (fuzz-lines s)) (parse-sam (fuzz-lines s)))
      (is-equal 500 (+ ok errors))))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-mutate "((A:0.1,B:0.2):0.3,(C:0.4,D:0.5):0.6);")) (parse-newick s)) (is-equal 800 (+ ok errors)) (is (> ok 10)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-mutate "a,\"b,c\",d
1,2.5,\"x \"\"y\"\"\"
")) (parse-delimited s #\,)) (is-equal 800 (+ ok errors)) (is (> ok 400)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-string 40)) (parse-delimited s #\Tab) (dframe-from-records (parse-delimited s #\,))) (is-equal 800 (+ ok errors)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-mutate (seed-text "../../docs/manual/user-guide.md"))) (markdown->nodes (subseq s 0 (min 400 (length s))))) (is-equal 800 (+ ok errors)) (is (> ok 400)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-string 30)) (parse-genbank-location s) (parse-cigar s)) (is-equal 800 (+ ok errors))))

(deftest fuzz-binary-parsers
  (let ((good (read-gzip-string (fixture "tiny.bam"))))
    (multiple-value-bind (ok errors) (fuzz-each (s 600 (fuzz-mutate good)) (parse-bam-bytes s)) (is-equal 600 (+ ok errors)) (is (>= ok 0)))
    (multiple-value-bind (ok errors) (fuzz-each (s 400 (let ((n (rand-int (length good) *fuzz-rng*))) (subseq good 0 n))) (parse-bam-bytes s)) (is-equal 400 (+ ok errors)) (is (> errors 300)))
    (multiple-value-bind (ok errors) (fuzz-each (s 400 (let ((m (copy-seq good))) (dotimes (k 6) (setf (char m (rand-int (length m) *fuzz-rng*)) (code-char (rand-int 256 *fuzz-rng*)))) m)) (parse-bam-bytes s)) (is-equal 400 (+ ok errors)))))

(deftest fuzz-regex-and-motifs
  (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 12)) (regex-find-all s "ACGTACGTTTGACAGGATCC")) (is-equal 1500 (+ ok errors)) (is (> ok 100)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (let ((a (coerce (loop repeat 6 collect (rand-choice '("A" "C" "G" "T" "." "[AC]" "(A|C)" "A*" "G+" "T?" "N" "{2}" "^" "$") *fuzz-rng*)) 'list))) (apply #'%string-concat a)))
      (regex-find-all s "ACGTAGCTAGCTAGGATCGATCGATCGTAGCTAGCTAGC")) (is-equal 800 (+ ok errors)))
  (multiple-value-bind (ok errors) (fuzz-each (s 800 (random-string (rand-int 8 *fuzz-rng*) "ACGTRYSWKMBDHVN-X" *fuzz-rng*)) (find-iupac-motif s "ACGTAGCTAGCTAGGATC" :both-strands t)) (is-equal 800 (+ ok errors))))

(deftest fuzz-kernels
  ;; the C alignment fill and suffix array with arbitrary strings, modes and gap parameters
  (let ((alphabets '("ACGT" "ACGTN" "AC" "A" "ARNDCQEGHILKMFPSTWYV" "acgt")))
    (multiple-value-bind (ok errors)
        (fuzz-each (job 1500 (list (random-string (rand-int 40 *fuzz-rng*) (rand-choice alphabets *fuzz-rng*) *fuzz-rng*) (random-string (rand-int 40 *fuzz-rng*) (rand-choice alphabets *fuzz-rng*) *fuzz-rng*)
                                   (rand-choice '(:global :local :semiglobal) *fuzz-rng*) (+ 1 (rand-int 15 *fuzz-rng*)) (+ 1 (rand-int 5 *fuzz-rng*)) (rand-choice '(-1 -1 0 1 3 10) *fuzz-rng*)))
          (let* ((al (align (first job) (second job) :mode (third job) :gap-open (fourth job) :gap-extend (fifth job) :band (sixth job))))
            (assert (= (length (alignment-aligned-a al)) (length (alignment-aligned-b al))))
            (assert (string= (remove #\- (alignment-aligned-a al)) (subseq (string-upcase (first job)) (alignment-a-start al) (alignment-a-end al))))))
      (is-equal 1500 (+ ok errors)) (is (> ok 1000))))
  (dolist (text (list "" "a" "aaaa" "abab" (random-string 500 "AC" *fuzz-rng*) (random-string 300 "ACGTN" *fuzz-rng*) (coerce (loop for i from 0 below 100 collect (code-char (+ 1 (mod (* i 37) 250)))) 'string)))
    (let* ((sa (coerce (%suffix-array text) 'list)) (naive (sort (loop for i from 0 below (length text) collect i) (lambda (a b) (string< (subseq text a) (subseq text b))))))
      (is-equal naive sa)))
  ;; bignum identities across the schoolbook / Karatsuba boundary
  (let ((bad 0))
    (dotimes (i 300)
      (let* ((na (+ 1 (rand-int 90 *fuzz-rng*))) (nb (+ 1 (rand-int 90 *fuzz-rng*)))
             (a (let ((n 0)) (dotimes (k na n) (setq n (+ (ash n 30) (rand-int (ash 1 30) *fuzz-rng*)))))) (b (let ((n 0)) (dotimes (k nb n) (setq n (+ (ash n 30) (rand-int (ash 1 30) *fuzz-rng*))))))
             (a (if (zerop (rand-int 5 *fuzz-rng*)) (- a) a)) (ab (* a b)))
        (unless (and (= (* a b) (* b a)) (or (zerop b) (= (floor ab b) a)) (= (* (+ a 1) b) (+ ab b)) (= (- (* (+ a b) (+ a b)) (* a a) (* b b)) (* 2 ab))
                     (= (mod ab 1000000007) (mod (* (mod a 1000000007) (mod b 1000000007)) 1000000007)))
          (incf bad))))
    (is-equal 0 bad))
  ;; numeric kernels with extreme arguments must give an answer or an error
  (multiple-value-bind (ok errors) (fuzz-each (x 400 (rand-choice (list 0.0 1.0 -1.0 1e300 -1e300 1e-300 +infinity+ -infinity+ +nan+ 12345678.9 (expt 2 70) 1/3) *fuzz-rng*))
                                              (sqrt x) (exp x) (log x) (sin x) (atan x) (floor x) (round x) (float x) (* x x) (/ x 3))
    (is-equal 400 (+ ok errors))))

(deftest fuzz-tools-and-settings
  ;; arbitrary text through the data-oriented helpers must never crash
  (multiple-value-bind (ok errors) (fuzz-each (s 400 (fuzz-string 30)) (parse-blast-tabular (list s)) (parse-paf (list s)) (parse-samtools-depth (list s))) (is-equal 400 (+ ok errors)))
  (multiple-value-bind (ok errors) (fuzz-each (s 200 (fuzz-string 30)) (run-tool s nil)) (is-equal 200 (+ ok errors)) (is-equal 0 ok))
  (multiple-value-bind (ok errors) (fuzz-each (s 300 (fuzz-string 40)) (search-documentation s) (resolve-topic s)) (is-equal 300 (+ ok errors)))
  (multiple-value-bind (ok errors) (fuzz-each (s 300 (fuzz-mutate "(+ x (* 3 y) (expt z 2) (sin (* 2 x)))")) (let ((e (read-from-string s))) (simplify e) (differentiate e 'x) (expr->string e))) (is-equal 300 (+ ok errors))))

(deftest fuzz-fortran
  ;; the FORTRAN Tool Kit: card reading, squeezing, tokens, parser, FORMAT, translation and input
  (let ((seed "      PROGRAM P
      INTEGER I, A(10)
      REAL X
      CHARACTER*8 S
      COMMON /B/ X
      DATA A /10*0/
      DO 10 I = 1, 10
         A(I) = I**2 + MOD(I, 3)
   10 CONTINUE
      IF (X .GT. 1.5) THEN
         WRITE (*, 100) A(1), X
      ELSE
         S = 'it''s' // 'ok'
      END IF
  100 FORMAT (1X, I5, F8.3, 2(A, ' '), /)
      END
"))
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-mutate seed)) (f77-parse s))
      (is (> (+ ok errors) 1499)))
    (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-mutate seed)) (f77-translate s))
      (is (> (+ ok errors) 799)) (is (> ok 100)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-string 50)) (f77-tokenize (%f7-squeeze s)))
      (is (> (+ ok errors) 1999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-string 70)) (f77-read-statements s))
      (is (> (+ ok errors) 1999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-mutate "(1X,'x=',F8.3,3I5,/,2(A,I3),E12.4E2,2PF6.2,T3,TL1,Z4,BZ,5HHello)")) (f77-parse-format s))
      (is (> (+ ok errors) 1999)))
    ;; huge counts and sizes are errors, not allocations
    (signals-error (f77-parse-format "(I99999999999)"))
    (is (null (f77-translate (format nil "      INTEGER A(2000000000)~%      A(1) = 1~%      END~%"))))
    (is (null (f77-translate (format nil "      PARAMETER (N = 9**9**9)~%      END~%"))))
    (is (null (f77-translate (format nil "      INTEGER A(3)~%      DATA (A(I), I=1,1000000000) /1/~%      END~%"))))
    (is (stringp (%f7-squeeze "FORMAT(99999999999HX)")))
    (signals-error (%f7-ipow 3 100000000))
    (signals-error (%f7-ishft 1 1000000000))
    ;; every edit descriptor on odd numbers
    (dolist (x (list 0d0 1d300 -1d-300 123456789.123456789d0 1d0 0.5d0 9.9999d0 99999.5d0 -2.5d0))
      (dolist (w '(0 1 3 8 20))
        (dolist (d '(0 1 3 8))
          (%f7-edit-f x w d 0 nil) (%f7-edit-e x w d nil 0 nil #\E) (%f7-edit-e x w d 2 1 t #\D) (%f7-edit-g x w d nil 0 nil))))
    ;; formatted and list-directed input from random text
    (flet ((reading (fmt text)
             (let ((*f77-env* (%make-fenv :input (make-string-input-stream text))))
               (let ((st (%f7-begin :read 5 fmt)))
                 (%f7-get st :integer #'identity) (%f7-get st :double #'identity)
                 (%f7-get st :character #'identity 5) (%f7-get st :logical #'identity) (%f7-end st)))))
      (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 30)) (reading nil s))
        (is (> (+ ok errors) 1499)))
      (let ((fmt (f77-parse-format "(I3,F5.1,A4,L2)")))
        (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 30)) (reading fmt s))
          (is (> (+ ok errors) 1499)))))))

;;; ---- the Prolog Tool Kit ------------------------------------------------------------------------------------------------------

(defun fuzz-pl-atom ()
  (pl-atom (rand-choice '("a" "foo" "bar" "Bar" "hello world" "[]" "{}" "+" "-" "*" "=" ":-" "," ";" "|" "!" "\\+" "it's" "" "_x" "\\" "." "is" "mod" "dynamic" "0" "1a" "a.b" "-->" "->")
                        *fuzz-rng*)))

(defun fuzz-pl-term (depth vars)
  "A random Prolog term; VARS is a cell holding the variables made so far."
  (let ((k (rand-int (if (<= depth 0) 6 10) *fuzz-rng*)))
    (case k
      (0 (fuzz-pl-atom))
      (1 (rand-choice (list 0 1 -1 42 -7 1000 (expt 2 70) (- (expt 2 70))) *fuzz-rng*))
      (2 (rand-choice (list 0.5d0 -1.5d0 3.14d0 1d20 1d-7 100.0d0) *fuzz-rng*))
      (3 (rand-choice (list "str" "" "a b" "q\"uote" "line
break") *fuzz-rng*))
      (4 (if (and (car vars) (< (rand-uniform *fuzz-rng*) 0.5))
             (rand-choice (car vars) *fuzz-rng*)
             (let ((v (pl-new-var))) (push v (car vars)) v)))
      (5 *pl-nil*)
      (6 (lisp-to-pl-list (loop repeat (rand-int 4 *fuzz-rng*) collect (fuzz-pl-term (- depth 1) vars))
                          (if (< (rand-uniform *fuzz-rng*) 0.2) (fuzz-pl-term (- depth 1) vars) *pl-nil*)))
      (7 (%make-pls (fuzz-pl-atom) (coerce (loop repeat (+ 1 (rand-int 3 *fuzz-rng*)) collect (fuzz-pl-term (- depth 1) vars)) 'simple-vector)))
      (8 (%make-pls (pl-atom (rand-choice '("+" "-" "*" "/" "=" ":-" "," ";" "->" "is" "mod" "^" "**" "<" "=.." ":" "@<") *fuzz-rng*))
                    (vector (fuzz-pl-term (- depth 1) vars) (fuzz-pl-term (- depth 1) vars))))
      (t (%make-pls (pl-atom (rand-choice '("-" "+" "\\+" "\\" "dynamic" ":-" "?-") *fuzz-rng*)) (vector (fuzz-pl-term (- depth 1) vars)))))))

(deftest fuzz-prolog
  ;; the Prolog Tool Kit: reader, clause reader, consulting, writer round trips, format, text built-ins and the solver
  (pl-reset)
  (let ((seed "foo(X, [a,b|T], 'q a', \"s\", 0'c, 1.5e3) :- \\+ bar(X), ( X > 1 -> baz ; qux(Y) ), Y is X mod 3 + 2 ** 3, !.")
        (*pl-quiet* t))
    (multiple-value-bind (ok errors) (fuzz-each (s 2500 (fuzz-mutate seed)) (pl-read-term-from-string s 0))
      (is (> (+ ok errors) 2499)) (is (> ok 100)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2500 (fuzz-string 60)) (pl-read-term-from-string s 0))
      (is (> (+ ok errors) 2499)))
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-string 60)) (pl-read-clause-text (make-string-input-stream s)))
      (is (> (+ ok errors) 1499)))
    ;; consulting random text never escapes, whatever the clauses and directives are
    (let ((safe (list "a(1). b(X) :- a(X). c :- b(_)." "d(X, Y) :- X = Y, !. e --> [a], d(_, _)." ":- dynamic f/1. f(1). f(2).")))
      (multiple-value-bind (ok errors) (fuzz-each (s 600 (fuzz-mutate (rand-choice safe *fuzz-rng*)))
                                                  (pl-consult-string (substitute #\Space #\? (substitute #\Space #\! s)) :source "fuzz-source"))
        (is (> (+ ok errors) 599))))
    ;; writing a term quoted and reading it back gives a variant of the term
    (let ((bad 0) (total 0))
      (dotimes (i 1500)
        (let* ((vars (list nil)) (term (fuzz-pl-term 4 vars)))
          (handler-case
              (let ((text (pl-term-to-string term :quoted t)))
                (setq total (+ total 1))
                (unless (pl-variant-p term (pl-parse-string text))
                  (setq bad (+ bad 1))
                  (when (< bad 4) (format t "~&prolog round trip: ~A~%" text))))
            (error (e) (setq total (+ total 1) bad (+ bad 1)) (when (< bad 4) (format t "~&prolog round trip error: ~A~%" e))))))
      (is (> total 1400))
      (is-equal 0 bad))
    ;; format with random control strings and arguments
    (multiple-value-bind (ok errors) (fuzz-each (s 2500 (fuzz-mutate "~w ~q ~a ~d ~2f ~e ~t~20| ~s ~c~n~*c ~`x~t~10+ ~p ~i ~r"))
                                                (pl-format-to-string s (list 1 "ab" 2.5d0 (pl-atom "x") (lisp-to-pl-list (list 97 98)) 3 4)))
      (is (> (+ ok errors) 2499)))
    ;; text built-ins on random arguments raise ordinary errors
    (dolist (goal '("atom_codes(~A, ~A)" "atom_length(~A, ~A)" "sub_atom(~A, ~A, ~A, _, _)" "atom_concat(~A, ~A, _)" "atomic_list_concat(~A, ~A, _)"
                    "split_string(~A, ~A, \"\", _)" "number_codes(~A, ~A)" "atom_number(~A, ~A)" "char_code(~A, ~A)" "term_to_atom(~A, ~A)"
                    "arg(~A, ~A, _)" "functor(~A, ~A, ~A)" "~A =.. ~A" "msort(~A, _)" "sort(0, @>=, ~A, _)" "length(~A, ~A)" "succ(~A, ~A)"
                    "X is ~A + ~A" "string_concat(~A, ~A, _)" "nb_setval(~A, ~A)" "copy_term(~A, ~A)" "compare(_, ~A, ~A)" "between(~A, ~A, _)"))
      (multiple-value-bind (ok errors)
          ;; the arguments share no variables: a cyclic term (X =.. [a|X]) is a legitimate way to loop in a Prolog
          ;; without an occurs check, and printing or converting one recurses until the Lisp stack is gone
          (fuzz-each (g 250 (format nil goal (pl-term-to-string (fuzz-pl-term 2 (list nil)) :quoted t) (pl-term-to-string (fuzz-pl-term 2 (list nil)) :quoted t)
                                    (pl-term-to-string (fuzz-pl-term 1 (list nil)) :quoted t)))
                     (pl-query g :limit 3))
        (is (> (+ ok errors) 249))))
    ;; random terms through the solver's own primitives: unification, copying, comparison, assert/retract
    (dotimes (i 600)
      (let* ((vars (list nil)) (a (fuzz-pl-term 3 vars)) (b (fuzz-pl-term 3 vars)))
        (let ((c (pl-copy-term a)))
          (is (pl-variant-p a c))
          (is-equal 0 (if (pl-ground-p a) (pl-compare a c) 0)))
        (is-equal (- (pl-compare a b)) (pl-compare b a))
        (when (%pl-can-unify a b) (is (let ((c1 (pl-copy-term a)) (c2 (pl-copy-term b))) (declare (ignore c2)) (pl-variant-p c1 a))))))
    ;; the solver on mutated terminating goals
    (let ((goals '("X is 1 + 2 * 3" "atom_length(hello, N)" "findall(X, member(X, [1,2,3]), L)" "append(X, Y, [1,2])" "length(L, 2)"
                   "sub_atom(abc, B, 1, A, S)" "msort([c,a,b], L)" "format(atom(A), '~w', [x])" "setof(X, member(X, [b,a]), L)"
                   "catch(atom_length(X, _), error(E, _), true)" "forall(member(X, [1,2]), X > 0)" "between(1, 3, X), X > 1")))
      (multiple-value-bind (ok errors) (fuzz-each (g 1500 (fuzz-mutate (rand-choice goals *fuzz-rng*))) (pl-query g :limit 3))
        (is (> (+ ok errors) 1499)) (is (> ok 30))))
    (pl-reset)))

;;; ---- the bytecode assembler ----------------------------------------------------------------------------------------------

(defun fuzz-asm-atom ()
  (rand-choice (list 0 1 2 3 -1 100 1.5 "s" nil t 'foo 'bar :key 'l0 'l1 'l2 'x 'y (list 1 2) '(a . b) (expt 2 70) #\a) *fuzz-rng*))

(defun fuzz-asm-item ()
  "A random assembly item: a label, a junk atom, or an instruction with random operands."
  (case (rand-int 10 *fuzz-rng*)
    (0 (rand-choice '(l0 l1 l2 done top) *fuzz-rng*))
    (1 (fuzz-asm-atom))
    (t (let ((head (if (< (rand-uniform *fuzz-rng*) 0.95)
                       (intern (string-upcase (rand-choice (asm-mnemonics) *fuzz-rng*)) :cl)
                       (rand-choice (list :unsafe :var :free :lambda 'nonsense 3 nil) *fuzz-rng*)))
             (n (case (rand-int 5 *fuzz-rng*) (0 0) (1 2) (t 1))))
         (cons head (let ((ops nil)) (dotimes (i n) (push (if (< (rand-uniform *fuzz-rng*) 0.1) (list :lambda nil '(const 1) '(ret)) (fuzz-asm-atom)) ops)) ops))))))

(defvar *fuzz-asm-label* 0)

(defun fuzz-asm-snippet ()
  "A well-formed run of instructions, mostly leaving the stack one deeper: the building block of generated programs."
  (case (rand-int 8 *fuzz-rng*)
    (0 (list (list 'const (rand-choice '(0 1 2 5 -3 1.5 nil) *fuzz-rng*))))
    (1 (list '(lref 0)))
    (2 (list '(lref 0) (rand-choice '((car) (cdr) (not) (box) (chkfix) (chktype cons) (chktype list) (chkrange 0 9) (dup) (pop) (unbox)) *fuzz-rng*)))
    (3 (list '(lref 0) '(lref 0) (list (rand-choice '(add sub mul lt eq cons numeq ge addfx ltfx addfl svref schar svset remfx) *fuzz-rng*))))
    (4 (list '(lref 0) '(chkfix) '(lset 0) '(lref 0) '(const 3) (list (rand-choice '(addfx subfx mulfx logandfx ltfx remfx) *fuzz-rng*))))
    (5 (list '(lref 0) '(chktype double-float) '(lset 0) '(lref 0) '(lref 0) (list (rand-choice '(addfl subfl mulfl ltfl) *fuzz-rng*))))
    (6 (list '(lref 0) '(box) '(chktype cons) '(unbox)))
    (t (let ((l (intern (format nil "G~D" (incf *fuzz-asm-label*)) :cl)))
         (list '(lref 0) (list (rand-choice '(jnil jnnil) *fuzz-rng*) l) '(const 7) '(pop) l '(const 8))))))

(defun fuzz-asm-program ()
  "Items for a random but mostly sound routine of one parameter.  Forward jumps only, so it always terminates."
  (let ((items nil))
    (dotimes (i (+ 1 (rand-int 6 *fuzz-rng*)))
      (dolist (it (fuzz-asm-snippet)) (push it items)))
    (push '(ret) items)
    (nreverse items)))

(deftest fuzz-asm
  ;; the assembler's contract: any items assemble or signal ASM-ERROR -- nothing else, never a crash
  (let ((other 0) (accepted 0))
    (dotimes (i 4000)
      (let ((items (if (evenp i)
                       (let ((acc nil)) (dotimes (k (rand-int 9 *fuzz-rng*)) (push (fuzz-asm-item) acc)) (nreverse acc))
                       ;; a sound program with one item replaced, deleted or added
                       (let* ((p (fuzz-asm-program)) (k (rand-int (length p) *fuzz-rng*)))
                         (case (rand-int 3 *fuzz-rng*)
                           (0 (append (subseq p 0 k) (list (fuzz-asm-item)) (nthcdr (+ k 1) p)))
                           (1 (append (subseq p 0 k) (nthcdr (+ k 1) p)))
                           (t (append (subseq p 0 k) (list (fuzz-asm-item)) (nthcdr k p)))))))
            (ll (if (evenp i)
                    (rand-choice '(() (x) (x y) (x &optional y) (x &rest r) (&optional a b) (&key a) (x x) (1) foo) *fuzz-rng*)
                    '(x))))
        (handler-case (progn (asm-assemble 'fuzz-routine ll items) (incf accepted))
          (asm-error () nil)
          (error () (incf other)))))
    (is-equal 0 other)
    (is (> accepted 100)))
  ;; and what assembles runs without taking the process down, whatever the argument
  (let ((other 0) (accepted 0) (ran 0))
    (dotimes (i 3000)
      (let ((items (fuzz-asm-program)))
        (handler-case
            (let ((fn (asm-assemble 'fuzz-routine '(x) items)))
              (incf accepted)
              (dolist (arg (list 0 1 -5 1.5 nil '(1 2 3) "str" (vector 1 2) 'sym (expt 2 70)))
                (handler-case (progn (funcall fn arg) (incf ran)) (error () (incf ran)))))
          (asm-error () nil)
          (error () (incf other)))))
    (is-equal 0 other)
    (is (> accepted 500))
    (is (> ran 5000))))

(deftest fuzz-c
  ;; the C Tool Kit: preprocessor, parser, translation, printf and scanf
  (let ((seed "int printf(const char *, ...);
#define SQ(x) ((x) * (x))
#define CAT(a, b) a ## b
typedef struct node { int v; struct node *next; } Node;
static int tab[4] = {1, 2, [3] = 4};
int f(int n, char *s, ...) {
  int i, t = 0;
  for (i = 0; i < n && s[i]; i++) { switch (s[i]) { case 'a': t += SQ(i); break; default: t--; } }
  while (t > 100) t /= 2;
  return t ? tab[t & 3] : CAT(t, ab)[0];
}
int main(void) { Node n = { 1, 0 }; printf(\"%d %s\\n\", f(3, \"abc\"), n.next ? \"x\" : \"y\"); return 0; }
"))
    (multiple-value-bind (ok errors) (fuzz-each (s 1000 (fuzz-string 60)) (c-tokenize s))
      (is (> (+ ok errors) 999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 600 (fuzz-mutate seed)) (c-parse s))
      (is (> (+ ok errors) 599)))
    (multiple-value-bind (ok errors) (fuzz-each (s 300 (fuzz-mutate seed)) (c-translate s :package "C-FUZZ"))
      (is (> (+ ok errors) 299)) (is (> ok 30)))
    ;; printf with mutated formats and arguments of every kind; scanf on random text
    (let ((args (list 42 (c-string "str") 3.5d0 255 8 65 1d300 -1d-300 nil 5 7 9)))
      (multiple-value-bind (ok errors)
          (fuzz-each (s 1000 (fuzz-mutate "%d|%-5.3s|%+08.3f|%x|%#o|%c|%10.4e|%g|%p|%%|%*d|%lu"))
            (%cf-format (%cr-lisp->bytes s) args))
        (is (> (+ ok errors) 999)) (is (> ok 50))))
    (multiple-value-bind (ok errors)
        (fuzz-each (s 800 (fuzz-string 30))
          (let ((buf (c-array (make-list 64 :initial-element 0) :type :char)) (i (c-array '(0))) (d (c-array '(0) :type :double)))
            (%clib-sscanf (c-string s) (c-string "%d %lf %s %[a-z] %c %x") i d buf buf buf i)))
      (is (> (+ ok errors) 799)))
    ;; huge sizes are errors, not allocations
    (is (null (c-translate "int a[2000000000]; int main(void) { return 0; }")))
    (is (null (c-translate "char b[100000][100000];")))
    (is (null (let ((*c-max-expansion* 20000)) (c-translate (format nil "#define A B B~%#define B C C~%#define C D D~%#define D E E~%#define E F F~%#define F G G~%#define G H H~%#define H I I~%#define I J J~%#define J K K~%#define K L L~%#define L M M~%#define M N N~%#define N O O~%#define O P P~%#define P Q Q~%#define Q R R~%#define R S S~%#define S T T~%#define T U U~%#define U V V~%#define V W W~%A")))))
    (is (null (%cr-malloc 1000000000)))))

;;; ---- Joshua ---------------------------------------------------------------------------------------------------------------------------

(defun fuzz-jo-term (depth vars)
  "A random argument for a Joshua predication: atoms, strings, numbers, lists and shared named logic variables."
  (let ((k (rand-int (if (<= depth 0) 5 7) *fuzz-rng*)))
    (case k
      (0 (rand-choice '(alpha beta gamma delta |two words| nil t) *fuzz-rng*))
      (1 (rand-int 1000 *fuzz-rng*))
      (2 (rand-choice '("s" "two words" "with \"quotes\"" "back\\slash" "") *fuzz-rng*))
      (3 (* 1.5d0 (rand-int 100 *fuzz-rng*)))
      (4 (let ((n (rand-int 3 *fuzz-rng*)))
           (if (and vars (< (rand-uniform *fuzz-rng*) 0.7) (> n 0) (car vars))
               (nth (rand-int (length (car vars)) *fuzz-rng*) (car vars))
               (let ((v (%make-jv (format nil "?V~D" (length (car vars)))))) (push v (car vars)) v))))
      (5 (let ((l nil)) (dotimes (i (rand-int 4 *fuzz-rng*)) (push (fuzz-jo-term (- depth 1) vars) l)) l))
      (t (cons (fuzz-jo-term (- depth 1) vars) (fuzz-jo-term (- depth 1) vars))))))

(deftest fuzz-joshua
  ;; the Joshua reader: mutated and random text is read or rejected, never a crash
  (jo-reset)
  (let ((seed "[and [foo a ?x 3 \"s\" (l 1) ,(+ 1 2)] [not [bar ?y . ?z]] ; comment
                 [baz ? ?]]"))
    (multiple-value-bind (ok errors) (fuzz-each (s 2500 (fuzz-mutate seed)) (jo-read-from-string s))
      (is (> (+ ok errors) 2499)) (is (> ok 100)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-string 60)) (jo-read-from-string s))
      (is (> (+ ok errors) 1999))))
  ;; random rules and facts: defining and running them either works or signals an ordinary error
  (jo-define-predicate 'fz-a '(x y)) (jo-define-predicate 'fz-b '(x))
  (let ((safe (list "(jo-defrule fz-r1 (:forward) if [fz-a ?x ?y] then [fz-b ?x])"
                    "(jo-defrule fz-r2 (:backward) if [and [fz-a ?x ?y] [fz-b ?y]] then [fz-b ?x])")))
    (multiple-value-bind (ok errors)
        (fuzz-each (s 300 (fuzz-mutate (rand-choice safe *fuzz-rng*)))
          (let ((form (jo-read-from-string (substitute #\Space #\# s))))
            (when (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "JO-DEFRULE")) (eval form))))
      (is (> (+ ok errors) 299)))
    (jo-clear t t))
  ;; a printed predication reads back as a variant of itself
  (let ((bad 0) (total 0))
    (dotimes (i 800)
      (let* ((vars (list nil))
             (p (jo-make-pred 'fz-a (list (fuzz-jo-term 3 vars) (fuzz-jo-term 3 vars)) (if (zerop (rand-int 2 *fuzz-rng*)) :true :false))))
        (handler-case
            (let* ((text (princ-to-string p)) (q (eval (jo-read-from-string text))))
              (setq total (+ total 1))
              (unless (jo-variant-p p q)
                (setq bad (+ bad 1))
                (when (< bad 4) (format t "~&joshua round trip: ~A~%" text))))
          (error (e) (setq bad (+ bad 1)) (when (< bad 4) (format t "~&joshua round trip error: ~A ~A~%" (princ-to-string p) e))))))
    (is (> total 700))
    (is (= bad 0)))
  ;; unification is symmetric and a successful unifier makes both sides equal
  (let ((bad 0))
    (dotimes (i 600)
      (let* ((vars (list nil)) (a (fuzz-jo-term 3 vars)) (b (fuzz-jo-term 3 vars)) (m *jo-trail*)
             (ab (jo-unify a b)))
        (when ab (unless (jo-variant-p (jo-resolve a) (jo-resolve b)) (setq bad (+ bad 1))))
        (jo-undo m)
        (let ((ba (jo-unify b a))) (jo-undo m) (unless (eq (and ab t) (and ba t)) (setq bad (+ bad 1))))))
    (is (= bad 0)))
  (jo-reset))

;;; the Flavor / Class Examiner's option parser and its readers of method source forms
(deftest fuzz-examiner
  (let ((spec '((:brief :bool) (:levels :integer) (:match :string) (:methods :opt-string) (:sort :enum ("alphabetical" "flavor")))))
    (multiple-value-bind (ok errors) (fuzz-each (s 3000 (fuzz-string 40)) (%parse-examiner-options s spec))
      (is (> (+ ok errors) 2999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-mutate ":brief yes :levels 2 :match foo :methods step :sort fl")) (%parse-examiner-options s spec))
      (is (> (+ ok errors) 1999)) (is (> ok 20))))
  (let ((*read-eval* nil))
    (multiple-value-bind (ok errors)
        (fuzz-each (s 2500 (fuzz-mutate "(defmethod (box :after :step) (n &rest r) (list n))"))
          (let ((f (read-from-string s))) (%form-flavor-key f) (%form-clos-key f)))
      (is (> (+ ok errors) 2499)))
    (multiple-value-bind (ok errors)
        (fuzz-each (s 2500 (fuzz-mutate "(defmethod go :before ((o b) (n (eql 3)) &key k) (list o n))"))
          (let ((f (read-from-string s))) (%form-flavor-key f) (%form-clos-key f)))
      (is (> (+ ok errors) 2499)))))

(deftest fuzz-oberon
  ;; the Oberon Tool Kit: tokens, parser and translator on mutated modules and on random text
  (let ((seed "(* a module *)
MODULE Fz; IMPORT Texts, Oberon;
  CONST N = 8; M = N * 2 - 1; S = {1, 3..5};
  TYPE Vec = ARRAY N OF INTEGER; Node = POINTER TO NodeDesc; NodeDesc = RECORD key: INTEGER; next: Node END;
    Ext = POINTER TO ExtDesc; ExtDesc = RECORD (NodeDesc) val: REAL END;
  VAR W: Texts.Writer; v: Vec; p: Node; x: REAL; c: CHAR; s: SET;
  PROCEDURE F(a: INTEGER; VAR b: INTEGER; t: ARRAY OF CHAR): INTEGER;
    VAR i: INTEGER;
  BEGIN
    FOR i := 0 TO N-1 BY 2 DO IF ODD(i) & (a > 0) OR (i = 3) THEN INC(b, i) ELSIF i IN S THEN b := b DIV 2 ELSE DEC(b) END END;
    WHILE a > 0 DO a := a - 1 ELSIF b > 9 DO b := b MOD 7 END;
    REPEAT INC(a) UNTIL a >= 3;
    CASE a OF 0: b := 1 | 1..3: b := 2 ELSE b := 3 END;
    RETURN LEN(t) + a
  END F;
  PROCEDURE Run*;
    VAR n: INTEGER; e: Ext;
  BEGIN NEW(p); p.key := 1; NEW(e); p := e; IF p IS Ext THEN p(Ext).val := 2.5E1 END;
    x := FLT(F(1, n, \"text\")) / 2.0; c := \"a\"; s := {}; INCL(s, 4);
    Texts.WriteInt(W, n, 3); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;
BEGIN Texts.OpenWriter(W)
END Fz."))
    (is (null (nth-value 1 (oberon-translate seed))))
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-mutate seed)) (oberon-parse s))
      (is (> (+ ok errors) 1499)))
    (multiple-value-bind (ok errors) (fuzz-each (s 800 (fuzz-mutate seed)) (oberon-translate s))
      (is (> (+ ok errors) 799)) (is (> ok 100)))
    (multiple-value-bind (ok errors) (fuzz-each (s 2000 (fuzz-string 60)) (oberon-tokenize s))
      (is (> (+ ok errors) 1999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 1000 (fuzz-string 60)) (oberon-parse s))
      (is (> (+ ok errors) 999)))
    ;; the scanner of Texts on arbitrary text
    (multiple-value-bind (ok errors)
        (fuzz-each (s 300 (fuzz-string 40))
          (let ((sc (%olib-new "Texts" "Scanner")) (tx (oberon-make-text s)))
            (funcall (symbol-function (%olib-var "Texts.OpenScanner")) sc tx 0)
            (dotimes (k 30) (funcall (symbol-function (%olib-var "Texts.Scan")) sc))))
      (is-equal 300 (+ ok errors)))
    ;; a huge constant is an error, not an allocation
    (is (nth-value 1 (oberon-translate "MODULE H; VAR a: ARRAY 2000000000 OF INTEGER; END H.")))))

(deftest fuzz-forth
  ;; the Forth Tool Kit's text interpreter, number conversion and editor colouring on random and mutated text; the
  ;; alphabet of the random text has no loop words, so every input ends
  (let ((*forth* (forth-make-world)) (*standard-output* (make-string-output-stream))
        (seed ": sq dup * ; 3 sq . s\" abc\" type 1.5e0 f. $FF . 'A' emit ( c ) 12. d. \\ x ; 5 3 /mod . . .\" hi\" cr"))
    (is (null (nth-value 1 (handler-case (values (forth-eval seed) nil) (error (e) (values nil e))))))
    (forth-clear)
    (multiple-value-bind (ok errors) (fuzz-each (s 1500 (fuzz-mutate seed)) (%fth-reset-state *forth*) (forth-eval s))
      (is (> (+ ok errors) 1499)) (is (> ok 50)))
    (multiple-value-bind (ok errors) (fuzz-each (s 3000 (fuzz-string 50)) (%fth-reset-state *forth*) (forth-eval s))
      (is (> (+ ok errors) 2999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 3000 (fuzz-string 30)) (%fth-parse-number *forth* s))
      (is (> (+ ok errors) 2999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 3000 (fuzz-string 30)) (%fth-parse-float s))
      (is (> (+ ok errors) 2999)))
    (multiple-value-bind (ok errors) (fuzz-each (s 3000 (fuzz-string 60)) (forth-line-syntax s nil) (forth-line-syntax s :paren))
      (is-equal 3000 (+ ok errors)) (is-equal 0 errors))
    ;; the IEEE conversions round-trip, and the number printers agree with Lisp
    (dotimes (k 300)
      (let ((x (* (- (rand-uniform *fuzz-rng*) 0.5d0) (expt 10d0 (- (rand-int 40 *fuzz-rng*) 20)))))
        (is-equal x (%fth-ieee-decode (%fth-ieee-encode x 52 11) 52 11))
        (let ((y (%fth-ieee-decode (%fth-ieee-encode x 23 8) 23 8))) (is (<= (abs (- x y)) (* (abs x) 1.2d-7))))))
    (dotimes (k 300)
      (let ((n (- (rand-int 2000000000 *fuzz-rng*) 1000000000)))
        (is-equal n (car (last (let ((f *forth*)) (forth-clear f) (forth-eval (format nil "~D" n)))))))
      (let* ((n (rand-int 2000000000 *fuzz-rng*)) (base (+ 2 (rand-int 35 *fuzz-rng*))))
        (is-equal n (parse-integer (%fth-int-string n base) :radix base))))
    ;; a huge ALLOT or ALLOCATE is an error, not an allocation
    (is-equal -8 (handler-case (progn (forth-eval "2000000000 ALLOT") nil) (forth-error (c) (forth-error-code c))))
    (is-equal '(0 -59) (progn (forth-clear) (forth-eval "2000000000 ALLOCATE")))))
