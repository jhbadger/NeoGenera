;;;; vm-fast-tests.lisp -- the interpreter's fast paths: the toolkit instructions (WRAP, CHKUNDEF, CAREF, CAREFAGG, CASET,
;;;; CDIV, CREM, IXCHK), the fused instruction sequences of the quickened code, and the inline flonum arithmetic.
;;;;
;;;; The oracle is always the ordinary function (called through its symbol, which bypasses open coding) or the stage-0
;;;; evaluator (%EVAL), so these tests check that the fast path and the slow path agree, errors included.

(in-package :cl)

(defun vf-ops (fn)
  (let ((instrs (nth 4 (%code-parts fn))) (acc nil))
    (do () ((null instrs))
      (let ((e (find (car instrs) *opcodes* :key #'cadr)))
        (push (car e) acc)
        (setq instrs (nthcdr (+ 1 (caddr e)) instrs))))
    (nreverse acc)))

(defun vf-comp (form) (compile nil form))

(defun vf-fn (name &rest args)
  "Call the function NAME through its symbol-function: never open-coded, so this is the slow-path oracle."
  (apply (symbol-function name) args))

(defun vf-try (thunk)
  "The value of THUNK, or :ERROR if it signals one."
  (handler-case (funcall thunk) (error () :error)))

(defvar *vf-rng* (make-rng 20261130))
(defun vf-rand-fix () (- (rand-int (ash 1 61) *vf-rng*) (ash 1 60)))

(defparameter *vf-integers*
  (append '(0 1 -1 2 -2 7 -7 100 127 128 129 255 256 -128 -129 32767 32768 65535 65536 -32768 -32769
            2147483647 2147483648 4294967295 4294967296 -2147483648 -2147483649
            1152921504606846975 -1152921504606846976          ; most positive / negative fixnum
            1152921504606846976 -1152921504606846977          ; first bignums
            9223372036854775807 9223372036854775808 -9223372036854775808 -9223372036854775809
            18446744073709551615 18446744073709551616 340282366920938463463374607431768211456)
          (let ((acc nil)) (dotimes (i 40 acc) (push (vf-rand-fix) acc)))))

;;; ---- WRAP ---------------------------------------------------------------------------------------------------

(deftest vm-wrap-matches-the-functions
  (dolist (spec '((%cr-s8 . "s8") (%cr-u8 . "u8") (%cr-s16 . "s16") (%cr-u16 . "u16")
                  (%cr-s32 . "s32") (%cr-u32 . "u32") (%cr-s64 . "s64") (%cr-u64 . "u64")))
    (let ((f (vf-comp `(lambda (x) (,(car spec) x)))) (g (symbol-function (car spec))))
      (is (member :wrap (vf-ops f)))
      (dolist (x *vf-integers*)
        (is-equal (funcall g x) (funcall f x))))))

(deftest vm-wrap-is-open-coded-only-with-one-argument
  (is (not (member :wrap (vf-ops (vf-comp '(lambda (x y) (%cr-s32 x y)))))) )
  (is (not (member :wrap (vf-ops (vf-comp '(lambda (x) (funcall '%cr-s32 x))))))))

;;; ---- CHKUNDEF -----------------------------------------------------------------------------------------------

(deftest vm-chkundef
  (let ((f (vf-comp '(lambda (x) (%chk-undefined x '%cundef '%cr-undef "v")))))
    (is (member :chkundef (vf-ops f)))
    (is-equal 5 (funcall f 5))
    (is-equal nil (funcall f nil))
    (is-equal 'foo (funcall f 'foo))
    (signals-error (funcall f '%cundef))
    (let ((msg (handler-case (funcall f '%cundef) (error (e) (princ-to-string e)))))
      (is (%string-search "variable v" msg 0)))))

(deftest vm-chkundef-pascal-and-fortran-markers
  (let ((p (vf-comp '(lambda (x) (%pchk x |k|)))) (q (vf-comp '(lambda (x) (%f7-rd (vector x) 0 "n")))))
    (is (member :chkundef (vf-ops p)))
    (is (member :chkundef (vf-ops q)))
    (is-equal 3 (funcall p 3))
    (is-equal 3 (funcall q 3))
    (signals-error (funcall p 'pascal-undefined))
    (signals-error (funcall q 'f77-undefined))))

;;; ---- CAREF / CAREFAGG / CASET -------------------------------------------------------------------------------

(deftest vm-c-array-access-matches-the-functions
  (let ((get (vf-comp '(lambda (a i) (%cr-aref a i)))) (agg (vf-comp '(lambda (a i) (%cr-aref-agg a i))))
        (put (vf-comp '(lambda (a i v) (%cr-aset a i v)))))
    (is (member :caref (vf-ops get)))
    (is (member :carefagg (vf-ops agg)))
    (is (member :caset (vf-ops put)))
    (dolist (i '(-1 0 1 2 3 4 100 1.5 nil foo))
      (let ((a1 (vector 10 20 30 (list 'desc))) (a2 (vector 10 20 30 (list 'desc))))
        (is-equal (vf-try (lambda () (vf-fn '%cr-aref a1 i))) (vf-try (lambda () (funcall get a2 i))))
        (is-equal (vf-try (lambda () (vf-fn '%cr-aref-agg a1 i))) (vf-try (lambda () (funcall agg a2 i))))))
    ;; (the last element of a container is its descriptor, here a list: a read or write there must be an error,
    ;; and the inline bounds check must not let it through)
    ;; elements that need the slow path: symbols (NIL, the uninitialised and freed markers)
    (let ((a (vector 1 nil '%cundef '%cfreed 'desc)))
      (dolist (i '(0 1 2 3))
        (is-equal (vf-try (lambda () (vf-fn '%cr-aref a i))) (vf-try (lambda () (funcall get a i))))))
    ;; writes: in range over a number, over a marker (slow path), out of range, over a freed element
    (dolist (i '(-1 0 1 2 3 4 1.5))
      (let ((a1 (vector 1 '%cundef 3 (list 'desc))) (a2 (vector 1 '%cundef 3 (list 'desc))))
        (is-equal (vf-try (lambda () (vf-fn '%cr-aset a1 i 99))) (vf-try (lambda () (funcall put a2 i 99))))
        (is-equal (coerce a1 'list) (coerce a2 'list))))
    (let ((a1 (vector 1 '%cfreed 'desc)) (a2 (vector 1 '%cfreed 'desc)))
      (is-equal (vf-try (lambda () (vf-fn '%cr-aset a1 1 7))) (vf-try (lambda () (funcall put a2 1 7))))
      (is-equal (coerce a1 'list) (coerce a2 'list)))
    ;; a non-vector container
    (is-equal (vf-try (lambda () (vf-fn '%cr-aref 'x 0))) (vf-try (lambda () (funcall get 'x 0))))))

(deftest vm-c-array-write-keeps-the-gc-write-barrier
  ;; a young object stored into an old array must survive collections
  (let ((a (vector 0 0 0 'desc)) (put (vf-comp '(lambda (a i v) (%cr-aset a i v)))))
    (gc)
    (dotimes (i 3) (funcall put a i (list i (make-string 20 :initial-element #\x))))
    (gc) (gc)
    (is-equal 1 (car (svref a 1)))
    (is-equal 20 (length (cadr (svref a 2))))))

;;; ---- CDIV / CREM --------------------------------------------------------------------------------------------

(deftest vm-c-division-matches-the-functions
  (let ((d (vf-comp '(lambda (a b) (%cr-div a b)))) (r (vf-comp '(lambda (a b) (%cr-rem a b)))))
    (is (member :cdiv (vf-ops d)))
    (is (member :crem (vf-ops r)))
    (dolist (a '(0 1 -1 7 -7 100 -100 1152921504606846975 -1152921504606846976 9223372036854775808))
      (dolist (b '(0 1 -1 2 -2 3 -3 7 -7 1152921504606846975 -1152921504606846976 4294967296))
        (is-equal (vf-try (lambda () (vf-fn '%cr-div a b))) (vf-try (lambda () (funcall d a b))))
        (is-equal (vf-try (lambda () (vf-fn '%cr-rem a b))) (vf-try (lambda () (funcall r a b))))))
    (dotimes (i 200)
      (let ((a (vf-rand-fix)) (b (vf-rand-fix)))
        (is-equal (vf-try (lambda () (vf-fn '%cr-div a b))) (vf-try (lambda () (funcall d a b))))
        (is-equal (vf-try (lambda () (vf-fn '%cr-rem a b))) (vf-try (lambda () (funcall r a b))))))))

;;; ---- IXCHK --------------------------------------------------------------------------------------------------

(deftest vm-subscript-check-matches-the-function
  (let ((f (vf-comp '(lambda (i) (%index-check i 1 10 '%f7-bad-index 'a))))
        (g (vf-comp '(lambda (i) (%index-check i -3 nil '%f7-bad-index 'a))))
        (h (vf-comp '(lambda (i) (%index-check i -1152921504606846976 nil '%f7-bad-index 'a))))
        (p (vf-comp '(lambda (i) (%pidx i 0 599)))))
    (is (member :ixchk (vf-ops f)))
    (is (member :ixchk (vf-ops g)))
    (is (member :ixchk (vf-ops p)))
    (dolist (i '(-1000 -4 -3 -2 0 1 2 9 10 11 599 600 1152921504606846976 2.0 nil f77-undefined))
      (is-equal (vf-try (lambda () (funcall (symbol-function '%index-check) i 1 10 '%f7-bad-index 'a)))
                (vf-try (lambda () (funcall f i))))
      (is-equal (vf-try (lambda () (funcall (symbol-function '%index-check) i -3 nil '%f7-bad-index 'a)))
                (vf-try (lambda () (funcall g i))))
      (is-equal (vf-try (lambda () (funcall (symbol-function '%pidx) i 0 599))) (vf-try (lambda () (funcall p i)))))
    ;; X-LO that does not fit a fixnum (the slow path computes a bignum offset)
    (dolist (i '(-1152921504606846976 -1 0 1 1152921504606846975))
      (is-equal (vf-try (lambda () (funcall (symbol-function '%index-check) i -1152921504606846976 nil '%f7-bad-index 'a)))
                (vf-try (lambda () (funcall h i)))))
    ;; non-literal bounds are an ordinary call
    (is (not (member :ixchk (vf-ops (vf-comp '(lambda (i lo) (%index-check i lo 10 '%f7-bad-index 'a)))))))))

;;; ---- the fused sequences of the quickened code ---------------------------------------------------------------

(defvar *vf-sp* 0)
(defvar *vf-sp2* 0)

(defparameter *vf-programs*
  ;; (lambda-form . list of argument lists): every program is run compiled and by the evaluator and must agree.
  '(((lambda (a b) (+ a b)) (1 2) (-5 5) (1152921504606846975 1) (1.5 2) (1.5d0 2.5d0))
    ((lambda (a b) (- a b)) (1 2) (-1152921504606846976 1) (1.5d0 0.5d0) (3 1.5d0))
    ((lambda (a b) (* a b)) (3 4) (1152921504606846975 3) (1.5d0 4.0d0) (2 2.5d0))
    ((lambda (a) (+ a 1)) (0) (1152921504606846975) (-1) (1.5d0) (2/3))
    ((lambda (a) (- a 1)) (0) (-1152921504606846976) (1) (1.5d0))
    ((lambda (a) (declare (fixnum a)) (+ a 1)) (0) (41))
    ((lambda (a) (if (< a 10) 'small 'big)) (3) (10) (11) (9.5d0) (10.5d0) (-1152921504606846976))
    ((lambda (a b) (if (< a b) a b)) (1 2) (2 1) (1.5d0 2.5d0) (2.5d0 1.5d0) (1 2.5d0))
    ((lambda (a b) (if (>= a b) a b)) (1 2) (2 1) (2 2) (1.5d0 2.5d0) (2.5d0 1.5d0))
    ((lambda (a b) (if (= a b) 'same 'diff)) (1 1) (1 2) (1.5d0 1.5d0) (1 1.0d0) (1.5d0 2.5d0))
    ((lambda (a b) (if (<= a b) 'le 'gt)) (1 1) (2 1) (1.5d0 1.5d0) (2.5d0 1.5d0))
    ((lambda (a b) (if (> (* a 2) b) 'gt 'le)) (1 1) (1 2) (3 5) (1.5d0 2.0d0))
    ((lambda (n) (let ((s 0)) (dotimes (i n s) (setq s (+ s i))))) (0) (1) (10) (1000))
    ((lambda (n) (let ((s 0) (i 0)) (loop (when (>= i n) (return s)) (setq s (+ s (* i i))) (setq i (+ i 1))))) (0) (5) (100))
    ((lambda (n) (let ((x 0.0d0)) (dotimes (i n x) (setq x (+ x (* 0.5d0 (float i 1.0d0))))))) (0) (3) (50))
    ((lambda (v n) (let ((s 0)) (dotimes (i n s) (setq s (+ s (svref v i)))))) (#(1 2 3 4) 4) (#(1 2 3 4) 2) (#(1.5d0 2.5d0) 2))
    ((lambda (a) (let ((x 1) (y 2) (z 3)) (setq x a) (setq y (+ x 1)) (list x y z))) (7) (-1))
    ((lambda (a) (let* ((x (+ a 1)) (y (* x 2))) (progn x y a 'done))) (1) (2.5d0))
    ((lambda (a b c) (list a b c)) (1 2 3))
    ((lambda (a b c) (+ a b c)) (1 2 3) (1.5d0 2.5d0 3.5d0))
    ((lambda (a) (let ((b a) (c a) (d a)) (declare (ignorable b c d)) (progn 1 2 3 a))) (9))
    ((lambda (n) (labels ((f (k) (if (< k 2) k (+ (f (- k 1)) (f (- k 2)))))) (f n))) (0) (1) (10) (15))
    ((lambda (a) (cond ((< a 0) 'neg) ((= a 0) 'zero) ((< a 10) 'small) (t 'big))) (-5) (0) (5) (50) (0.0d0) (-0.5d0))
    ((lambda (a b) (and (< a b) (< b 100) (> a -100))) (1 2) (2 1) (1 200) (-200 5) (1.5d0 2.5d0))
    ((lambda (a b) (or (> a b) (= a 0))) (1 2) (2 1) (0 5) (0.0d0 5))
    ((lambda (a) (let ((*vf-sp* a) (*vf-sp2* 2)) (setq *vf-sp* 6) (list *vf-sp* *vf-sp2* a))) (1) (-1))
    ((lambda (a) (setq *vf-sp* 7) (+ a *vf-sp*)) (1) (2.5d0))
    ((lambda (n) (if (< n 2) n (let ((*vf-sp* n)) (setq *vf-sp* 3) (+ *vf-sp* n)))) (0) (5))
    ;; fusions added for the FORTRAN storage vectors: LREF CONST SVREF CHKUNDEF, LREF CONST LREF SVSET POP, SVSET POP, CONST ADD, LREF LREF ADD
    ((lambda (x) (let ((v (vector 1 2 x))) (list (%f7-rd v 2 "a") (%f7-rd v 0 "b")))) (7) (-3) ('f77-undefined) (2.5d0))
    ((lambda (x) (let ((v (vector 1 2 3))) (%f7-rd v 5 "a"))) (0))
    ((lambda (x) (let ((v (vector 1 2 3))) (setf (svref v 2) x) (setf (svref v 1) (+ x 1)) (list (svref v 0) (svref v 1) (svref v 2)))) (7) (2.5d0) (1152921504606846975))
    ((lambda (x) (let ((v (vector 1 2 3))) (setf (svref v 9) x) 1)) (7))
    ((lambda (x) (let ((v (vector 1 2 3))) (setf (svref v x) 0) (list (svref v 0) (svref v 1) (svref v 2)))) (0) (2) (3) (-1) (1.5d0))
    ((lambda (a b) (let ((x a) (y b)) (list (+ x y) (- x y) (* x y)))) (3 4) (1.5d0 2.5d0) (1152921504606846975 2) (-1152921504606846976 1) (1.5d0 2) (1/2 3))
    ((lambda (a) (list (+ (* a a) 5) (- (* a a) 5))) (3) (1152921504606846975) (2.5d0) (-4))
    ((lambda (a) (declare (fixnum a)) (list (+ (* a 2) 5) (- (* a 2) 5))) (3) (-4))
    ;; statements compiled for effect (GEN-EFFECT): assignments, IF with and without ELSE, LET, TAGBODY/GO, boxed variables
    ((lambda (a) (let ((x 0) (y 1)) (setq x a) (setq y (+ x y)) (setq x (* y 2)) (list x y))) (1) (5) (2.5d0))
    ((lambda (a) (let ((x 0)) (when (> a 0) (setq x 1)) (unless (> a 5) (setq x (+ x 10))) (if (= a 3) (setq x 99) (setq x (+ x 1))) x)) (0) (3) (4) (9))
    ((lambda (a) (let ((x 0)) (let ((y a) (z 2)) (setq x (+ y z)) (setq y 7)) (let ((w 5)) (declare (ignorable w)) nil) x)) (1) (10))
    ((lambda (a) (let ((x 0) (fs nil)) (dotimes (i a) (let ((j i)) (push (lambda () j) fs) (setq x (+ x j)))) (list x (mapcar #'funcall fs)))) (0) (4))
    ((lambda (a) (let ((x 0)) (let ((f (lambda () (setq x (+ x 1))))) (dotimes (i a) (funcall f)) (setq x (* x 2))) x)) (0) (3))
    ((lambda (a) (let ((x 0)) (setq *vf-sp* 1) (let ((*vf-sp* a)) (setq x *vf-sp*) (setq *vf-sp* (+ x 1))) (list x *vf-sp*))) (4) (-1))
    ((lambda (n) (let ((c 0)) (dotimes (i n) (dotimes (j n) (when (= (mod (+ i j) 3) 0) (setq c (+ c 1))))) c)) (0) (1) (7) (20))
    ((lambda (n) (let ((c 0) (i 0)) (tagbody top (when (>= i n) (go done)) (setq c (+ c i)) (setq i (+ i 1)) (go top) done) c)) (0) (5) (30))
    ((lambda (n) (let ((c 0)) (block outer (dotimes (i n) (dotimes (j n) (setq c (+ c 1)) (when (> c 10) (return-from outer nil))))) c)) (2) (10))
    ((lambda (n) (let ((c 0)) (do ((i 0 (+ i 1))) ((>= i n)) (setq c (+ c i)) (when (= i 3) (setq c (- c 100)))) c)) (0) (3) (6))
    ((lambda (n) (let ((v (make-array 5 :initial-element 0)) (s 0)) (dotimes (i n) (setf (svref v (mod i 5)) i) (setq s (+ s (svref v (mod i 5))))) (list s (svref v 0) (svref v 4)))) (0) (7))
    ((lambda (a) (let ((x 1)) (progn (setq x 2) (setq x 3) (progn (setq x (+ x a)))) x)) (1) (2.5d0))
    ((lambda (a) (let ((r nil)) (dolist (e a) (push (* e e) r) (when (> e 2) (push :big r))) r)) ((1 2 3 4)) (nil))
    ((lambda (a) (let ((x 0)) (loop (setq x (+ x 1)) (when (> x a) (return x))))) (3) (0))
    ((lambda (a) (let ((n 0)) (flet ((bump () (setq n (+ n 1)))) (bump) (bump) (when (> a 0) (bump)) n))) (0) (1))
    ((lambda (a) (let ((x 5)) (setq x (floor a 2)) (setq x (+ x 1)) x)) (7) (8))
    ((lambda (a) (values-list (list (let ((x 1)) (setq x a) x) 2))) (9))))


(defun vf-run-program (spec)
  (let* ((form (car spec)) (compiled (vf-comp form)) (interp (%eval form)))
    (dolist (args (cdr spec))
      (is-equal (vf-try (lambda () (apply interp args))) (vf-try (lambda () (apply compiled args)))))))

(deftest vm-fused-sequences-agree-with-the-evaluator
  (dolist (spec *vf-programs*) (vf-run-program spec)))

(deftest vm-quickened-code-is-a-same-length-copy
  ;; the canonical code (what the assembler, debugger and fasl files see) never contains a fused opcode
  (dolist (spec *vf-programs*)
    (let ((ops (nth 4 (%code-parts (vf-comp (car spec))))))
      (is (every (lambda (w) (and (integerp w) (>= w 0))) ops)))
    (dolist (e (vf-ops (vf-comp (car spec))))
      (is (assq e *opcodes*)))))

(deftest vm-fused-sequences-survive-fasl-and-asm-roundtrips
  ;; code loaded from a fasl file is quickened as well, and behaves the same
  (let* ((form '(lambda (n) (let ((s 0) (i 0)) (loop (when (>= i n) (return s)) (setq s (+ s i)) (setq i (+ i 1))))))
         (f (vf-comp form))
         (g (asm-assemble 'vf-g '(a) '((lref a) (const 1) (add) (dup) (lset 0) (pop) (lref a) (lref a) (lt) (jnil l) (const 1) (ret) l (const 2) (ret)))))
    (is-equal 45 (funcall f 10))
    (is-equal 2 (funcall g 5))))

;;; ---- inline flonum arithmetic -------------------------------------------------------------------------------

(deftest vm-generic-flonum-arithmetic-agrees-with-the-typed-instructions
  ;; the oracle is the same operation compiled with double-float declarations (ADDFL, LTFL ...), which was there first;
  ;; (the library function + is n-ary and starts from integer 0, so (+ -0.0 -0.0) there is 0.0, not IEEE -0.0)
  (let ((vals '(0.0d0 -0.0d0 1.0d0 -1.5d0 0.1d0 1d300 -1d300 3.141592653589793d0 1d-300)))
    (macrolet ((pair (op) `(cons (vf-comp '(lambda (a b) (,op a b)))
                                 (vf-comp '(lambda (a b) (declare (double-float a b) (optimize (safety 0))) (,op a b))))))
      (let ((ops (list (pair +) (pair -) (pair *) (pair <) (pair >=) (pair =) (pair >) (pair <=))))
        (is (member :addfl (vf-ops (cdr (car ops)))))
        (dolist (a vals)
          (dolist (b vals)
            (dolist (o ops)
              (is-equal (funcall (cdr o) a b) (funcall (car o) a b)))))))))

(deftest vm-flonum-allocation-survives-collection
  (let ((acc nil) (add (vf-comp '(lambda (a b) (+ a b)))))
    (dotimes (i 20000) (push (funcall add (float i 1.0d0) 0.5d0) acc))
    (gc)
    (is-equal 20000 (length acc))
    (is-equal 19999.5d0 (car acc))
    (is-equal 0.5d0 (car (last acc)))))

(deftest vm-call-free-loop-reaches-a-collection-point
  ;; a loop whose body allocates flonums but makes no calls: the collector must still run (at the backward jump)
  (let ((f (vf-comp '(lambda (n) (let ((x 0.5d0) (i 0)) (loop (when (>= i n) (return x)) (setq x (+ x 0.25d0)) (setq i (+ i 1))))))))
    (is-equal 2500000.5d0 (funcall f 10000000))))

(deftest vm-special-binding-unwinds-on-error-and-restores
  (defvar *vf-sp3* 'outer)
  (let ((f (vf-comp '(lambda (x) (let ((*vf-sp3* x)) (if (eq x 'boom) (error "boom") *vf-sp3*))))))
    (is-equal 'a (funcall f 'a))
    (is-equal 'outer *vf-sp3*)
    (signals-error (funcall f 'boom))
    (is-equal 'outer *vf-sp3*)))

;;; ---- the C toolkit's opt-in :FIXNUM integer mode ----------------------------------------------------------------

(defun vf-c-run (source mode &optional args)
  "The output of the C program SOURCE compiled and run with *C-INTEGERS* bound to MODE."
  (let ((*c-integers* mode) (out (make-string-output-stream)))
    (multiple-value-bind (names errors) (c-compile-string source)
      (declare (ignore names))
      (when errors (error "C errors: ~A" errors)))
    (c-execute :args args :output out)
    (get-output-stream-string out)))

(defun vf-slurp (path)
  (with-open-file (s path) (let ((str (make-string (file-length s)))) (subseq str 0 (read-sequence str s)))))

(deftest c-fixnum-mode-agrees-with-generic-on-the-benchmarks
  (dolist (spec '(("fib" "20") ("sieve" "20000" "2") ("nbody" "300") ("mandel" "30") ("matmul" "24")))
    (let ((src (vf-slurp (format nil "bench/compare/c/~A.c" (car spec)))))
      (is-equal (vf-c-run src :generic (cdr spec)) (vf-c-run src :fixnum (cdr spec))))))

(deftest c-int-arithmetic-wraps-the-same-in-both-modes
  (let ((src "#include <stdio.h>
int main(void) { int x = 2147483647; int y = -2147483647; unsigned u = 4294967295u; short s = 32767; char c = 127;
  x = x + 1; y = y - 5; u = u + 2; s = s + 1; c = c + 1;
  printf(\"%d %d %u %d %d\\n\", x, y, u, s, c); return 0; }"))
    (let ((g (vf-c-run src :generic)))
      (is-equal "-2147483648 2147483644 1 -32768 -128" (string-right-trim '(#\Newline) g))
      (is-equal g (vf-c-run src :fixnum)))))

(deftest c-long-is-exact-in-generic-mode
  ;; generic mode keeps 64-bit wraparound (bignum intermediates); :fixnum mode wraps at 61 bits and says so
  (let ((src "#include <stdio.h>
int main(void) { long x = 1; int i; for (i = 0; i < 62; i++) x = x * 2; printf(\"%ld\\n\", x); return 0; }"))
    (is-equal "4611686018427387904" (string-right-trim '(#\Newline) (vf-c-run src :generic)))
    (is (not (equal "4611686018427387904" (string-right-trim '(#\Newline) (vf-c-run src :fixnum)))))))

(deftest c-fixnum-mode-still-detects-uninitialised-pointers-and-arrays
  ;; typed integer locals start at 0; arrays, pointers and doubles keep the uninitialised-value checks
  (let ((src "#include <stdio.h>
int main(void) { double d; int a[3]; a[0] = 1; printf(\"%d\\n\", a[1]); return 0; }"))
    (signals-error (vf-c-run src :fixnum))))

;;; ---- native code (the JIT, src/jit.c and src/jit_x64.inc; aarch64 and x86-64 only: elsewhere these tests do nothing) ----------

(defmacro with-jit ((threshold) &body body)
  "Run BODY with native code switched on (functions compiled after THRESHOLD entries), then restore the previous setting.  Does
nothing where native code is not available."
  `(let ((prev (%jit-configure t ,threshold)))
     (when prev (unwind-protect (progn ,@body) (%jit-configure (eq prev t) 200)))))

(deftest jit-agrees-with-the-evaluator
  (with-jit (0) (dolist (spec *vf-programs*) (vf-run-program spec))))

(deftest jit-loop-becomes-native-mid-run
  ;; called once, so only the loop's backward jump can make it hot: the interpreter moves into native code in the middle of the run
  (with-jit (20)
    (let ((f (vf-comp '(lambda (n) (let ((s 0)) (dotimes (i n) (setq s (+ s (* i 2)))) s)))) (before (%jit-info)))
      (is-equal 9999900000 (funcall f 100000))
      (is (> (%jit-info) before)))))

(deftest jit-recursion-and-the-stack-limit
  (with-jit (0)
    (let ((fib (vf-comp '(lambda (n) (labels ((f (k) (if (< k 2) k (+ (f (- k 1)) (f (- k 2)))))) (f n)))))
          (deep (vf-comp '(lambda (n) (labels ((f (k) (if (= k 0) 0 (+ 1 (f (- k 1)))))) (f n))))))
      (is-equal 6765 (funcall fib 20))
      (is-equal 5000 (funcall deep 5000))
      (is-equal :error (vf-try (lambda () (funcall deep 100000000))))        ; the stack runs out: an error, not a crash
      (is-equal 5000 (funcall deep 5000))                                    ; and the system carries on
      (is-equal 6765 (funcall fib 20)))))

(deftest jit-errors-unwind-through-native-frames
  (with-jit (0)
    (let ((f (vf-comp '(lambda (n) (labels ((g (k) (if (= k 0) (error "boom") (+ 1 (g (- k 1))))))
                                     (handler-case (g n) (error () :caught)))))))
      (dotimes (i 5) (is-equal :caught (funcall f 50)))
      (is-equal :caught (funcall f 3))
      (is-equal :caught (funcall f 0)))))

(deftest jit-values-and-multiple-values
  (with-jit (0)
    (let ((f (vf-comp '(lambda (a) (multiple-value-bind (q r) (floor a 7) (list q r (multiple-value-list (values 1 2 3)))))))
          (g (vf-comp '(lambda (a) (values a (+ a 1) (+ a 2))))))
      (is-equal '(14 2 (1 2 3)) (funcall f 100))
      (is-equal '(5 6 7) (multiple-value-list (funcall g 5))))))

(deftest jit-survives-collections-inside-helpers
  ;; the C toolkit's wrap of a bignum runs a Lisp function from native code; allocation and collections there may move the code
  ;; object, so native code must reload what it cached
  (let ((f (vf-comp '(lambda (n) (let ((acc 0))
                                   (dotimes (i n)
                                     (setq acc (logand (+ acc (%cr-s32 (* (+ i 4294967296) 3000000007))) 1048575))
                                     (when (= (mod i 500) 0) (gc)))
                                   acc))))
        (native nil) (interpreted nil))
    (with-jit (0) (setq native (funcall f 5000)))
    (setq interpreted (funcall f 5000))
    (when native (is-equal interpreted native))))

(deftest jit-calls-primitives-and-closures
  (with-jit (0)
    (let ((f (vf-comp '(lambda (n) (let ((acc 0.0d0) (k (lambda (x) (* x 0.5d0))))
                                     (dotimes (i n) (setq acc (+ acc (funcall k (sqrt (float (+ i 1) 1.0d0))))))
                                     acc)))))
      (let ((native (funcall f 1000)))
        (%jit-configure nil 200)
        (is-equal (funcall f 1000) native)))))

(deftest jit-fixnum-arithmetic-at-the-edges
  ;; + - * and the comparisons have a fixnum fast path guarded by an overflow check (the CPU's overflow flag after ADD/SUB/IMUL on
  ;; x86-64, SMULH and the V flag on aarch64).  At and around the fixnum limits, and where a product just fits or just does not,
  ;; native code must give the exact integers, as the library functions (the oracle: called through their symbols) do.
  (let ((f (vf-comp '(lambda (a b) (list (+ a b) (- a b) (* a b) (< a b) (<= a b) (= a b) (if (> a b) 1 2) (if (>= a b) 3 4)))))
        (edge (list 0 1 -1 2 -2 3 -3 1073741824 -1073741824 2147483648 -2147483649 4294967296 (expt 2 30) (expt 2 29)
                    (expt 2 59) (- (expt 2 59)) (- (expt 2 60) 1) (expt 2 60) (- (expt 2 60)) (- -1 (expt 2 60))
                    (expt 2 61) (expt 2 62) (expt 2 63) (- (expt 2 63)) (expt 3 38))))
    (with-jit (0)
      (dolist (a edge)
        (dolist (b edge)
          (is-equal (list (vf-fn '+ a b) (vf-fn '- a b) (vf-fn '* a b) (vf-fn '< a b) (vf-fn '<= a b) (vf-fn '= a b)
                          (if (vf-fn '> a b) 1 2) (if (vf-fn '>= a b) 3 4))
                    (funcall f a b)))))))

(deftest jit-status-describes-the-state
  (let ((s (jit-status)))
    (is (member s '("JIT on" "JIT off" "JIT unavailable") :test #'string=))
    (is-equal (null (%jit-info)) (string= s "JIT unavailable"))
    (with-jit (200) (is-equal "JIT on" (jit-status)))
    (is-equal s (jit-status))))

;;; ---- two-dimensional AREF / (SETF AREF): the AREF2 and ASET2 instructions --------------------------------------------

(defun vf-make-2d-arrays ()
  "Fresh arrays of every kind the fast path must tell apart (and must hand to the generic function)."
  (list (make-array '(3 4) :initial-element 0)
        (make-array '(3 4) :element-type 'double-float :initial-element 0d0)
        (make-array '(3 4) :element-type 'fixnum :initial-element 0)
        (make-array '(3 4) :element-type '(unsigned-byte 8) :initial-element 0)
        (make-array '(2 3) :element-type 'character :initial-element #\a)
        (make-array '(2 2) :displaced-to (make-array 6 :initial-element 7) :displaced-index-offset 1)
        (make-array '(2 2 2) :initial-element 1)
        (make-array '(0 5)) (make-array '(5 0))
        (make-array 6 :initial-element 3) "abcdef" 'x nil))

(defun vf-contents (a)
  (if (arrayp a) (loop for k below (array-total-size a) collect (row-major-aref a k)) a))

(defun vf-both-modes (thunk)
  "Run THUNK interpreted, then with native code forced on (where there is any)."
  (funcall thunk)
  (with-jit (0) (funcall thunk)))

(deftest vm-2d-array-access-matches-the-functions
  (let ((get (vf-comp '(lambda (a i j) (aref a i j)))) (put (vf-comp '(lambda (a i j v) (setf (aref a i j) v)))))
    (is (member :aref2 (vf-ops get)))
    (is (member :aset2 (vf-ops put)))
    (vf-both-modes
     (lambda ()
       (let ((subs '(-1 0 1 2 3 4 100 1.5 nil x)) (vals (list 5 1.5d0 'sym nil -1 300 #\a 1152921504606846976 "s")))
         (loop for n from 0 below 13
               do (dolist (i subs)
                    (dolist (j '(0 1 2 4 -1 nil))
                      (let ((a1 (nth n (vf-make-2d-arrays))) (a2 (nth n (vf-make-2d-arrays))))
                        (is-equal (vf-try (lambda () (vf-fn 'aref a1 i j))) (vf-try (lambda () (funcall get a2 i j))))))))
         (loop for n from 0 below 13
               do (dolist (v vals)
                    (dolist (ij '((0 0) (1 2) (2 3) (3 0) (0 4) (-1 1) (1 1.5)))
                      (let ((a1 (nth n (vf-make-2d-arrays))) (a2 (nth n (vf-make-2d-arrays))))
                        (is-equal (vf-try (lambda () (vf-fn '%aset a1 (first ij) (second ij) v)))
                                  (vf-try (lambda () (funcall put a2 (first ij) (second ij) v))))
                        (is-equal (vf-contents a1) (vf-contents a2)))))))))))

(deftest vm-2d-array-write-keeps-the-gc-write-barrier
  (let ((put (vf-comp '(lambda (a i j v) (setf (aref a i j) v)))) (get (vf-comp '(lambda (a i j) (aref a i j)))))
    (vf-both-modes
     (lambda ()
       (let ((m (make-array '(4 4) :initial-element 0)))
         (gc)
         (dotimes (i 4) (dotimes (j 4) (funcall put m i j (list i j (make-string 16 :initial-element #\x)))))
         (gc) (gc)
         (is-equal 3 (car (funcall get m 3 2)))
         (is-equal 2 (cadr (funcall get m 3 2)))
         (is-equal 16 (length (caddr (funcall get m 0 0)))))))))

(deftest vm-2d-array-matrix-multiply
  ;; the benchmark's inner loop, both ways, against a straightforward computation with the generic functions
  (let ((mm (vf-comp '(lambda (n)
                        (let ((a (make-array (list n n) :initial-element 0d0)) (b (make-array (list n n) :initial-element 0d0))
                              (c (make-array (list n n) :initial-element 0d0)) (sum 0d0))
                          (dotimes (i n) (dotimes (j n) (setf (aref a i j) (float (mod (+ i j) 7) 1d0) (aref b i j) (float (mod (* i j) 5) 1d0))))
                          (dotimes (i n) (dotimes (j n) (let ((s 0d0)) (dotimes (k n) (setq s (+ s (* (aref a i k) (aref b k j))))) (setf (aref c i j) s))))
                          (dotimes (i n) (dotimes (j n) (setq sum (+ sum (aref c i j)))))
                          sum)))))
    (let ((expected (let ((n 12) (sum 0d0))
                      (dotimes (i n) (dotimes (j n)
                                       (let ((s 0d0)) (dotimes (k n) (setq s (+ s (* (float (mod (+ i k) 7) 1d0) (float (mod (* k j) 5) 1d0)))))
                                         (setq sum (+ sum s)))))
                      sum)))
      (vf-both-modes (lambda () (is-equal expected (funcall mm 12)))))))

;;; ---- the numeric instructions (DIV SQRT ZEROP FLOAT1 FLOAT2) and compare-and-branch fusion ---------------------------------

(defparameter *vf-numbers*
  (list 0 1 -1 2 7 -7 100 1152921504606846975 -1152921504606846976 1152921504606846976 -1152921504606846977
        1/2 -3/7 0d0 -0d0 1d0 -1d0 0.5d0 -2.5d0 4d0 2d0 1d300 -1d300 1d-300 3.141592653589793d0 100d0))

(deftest vm-numeric-instructions-match-the-functions
  (let ((div (vf-comp '(lambda (a b) (/ a b)))) (sqr (vf-comp '(lambda (x) (sqrt x)))) (zp (vf-comp '(lambda (x) (zerop x))))
        (fl1 (vf-comp '(lambda (x) (float x)))) (fl2 (vf-comp '(lambda (x) (float x 1d0)))))
    (is (member :div (vf-ops div))) (is (member :sqrt (vf-ops sqr))) (is (member :zerop (vf-ops zp)))
    (is (member :float1 (vf-ops fl1))) (is (member :float2 (vf-ops fl2)))
    (vf-both-modes
     (lambda ()
       (dolist (a *vf-numbers*)
         (is-equal (vf-try (lambda () (vf-fn 'sqrt a))) (vf-try (lambda () (funcall sqr a))))
         (is-equal (vf-try (lambda () (vf-fn 'zerop a))) (vf-try (lambda () (funcall zp a))))
         (is-equal (vf-try (lambda () (vf-fn 'float a))) (vf-try (lambda () (funcall fl1 a))))
         (is-equal (vf-try (lambda () (vf-fn 'float a 1d0))) (vf-try (lambda () (funcall fl2 a))))
         (dolist (b *vf-numbers*)
           (is-equal (vf-try (lambda () (vf-fn '/ a b))) (vf-try (lambda () (funcall div a b))))))
       ;; things that are not numbers: the same error either way
       (dolist (x '(nil x "s" #\a))
         (is-equal :error (vf-try (lambda () (funcall sqr x))))
         (is-equal :error (vf-try (lambda () (funcall zp x))))
         (is-equal :error (vf-try (lambda () (funcall div 1 x)))))))))

(deftest vm-compare-and-branch-matches-the-evaluator
  ;; every comparison, in every operand mix, used as an IF test, an AND/OR/COND test and a loop test
  (let ((progs '((lambda (a b) (if (< a b) 'lt 'ge))
                 (lambda (a b) (if (> a b) 'gt 'le))
                 (lambda (a b) (if (<= a b) 'le 'gt))
                 (lambda (a b) (if (>= a b) 'ge 'lt))
                 (lambda (a b) (if (= a b) 'eq 'ne))
                 (lambda (a b) (unless (< a b) 'not-lt))
                 (lambda (a b) (if (not (< a b)) 'a 'b))
                 (lambda (a b) (cond ((< a b) 1) ((= a b) 2) ((> a b) 3) (t 4)))
                 (lambda (a b) (if (or (< a b) (> a (+ b 10))) 'out 'in))
                 (lambda (a b) (if (and (<= a b) (>= a 0)) 'ok 'no))
                 (lambda (a b) (list (< a b) (if (or (= a b) (< a 0)) 1 2)))
                 (lambda (a b) (let ((n 0)) (loop (when (>= n 3) (return n)) (setq n (+ n 1)) (when (< a b) (setq n (+ n 1))))))
                 (lambda (a b) (declare (fixnum a b)) (if (< a b) 1 2))
                 (lambda (a b) (declare (double-float a b)) (if (< a b) 1 2))
                 (lambda (a b) (declare (double-float a b)) (if (>= a b) 1 2))
                 (lambda (a b) (declare (double-float a b)) (if (= a b) 1 2))
                 (lambda (a b) (declare (double-float a b)) (cond ((<= a b) 1) ((> a b) 2) (t 3)))
                 (lambda (a b) (declare (double-float a b)) (if (or (< a b) (> a 10d0)) 1 2))))
        (nan (let ((z 0d0)) (handler-case (/ z z) (error () nil))))
        (vals '(0 1 -1 5 -5 1152921504606846975 -1152921504606846976 1.5d0 -2.5d0 0d0 3d0 7d0)))
    (dolist (form progs)
      (let ((interp (%eval form)) (compiled (vf-comp form)))
        (vf-both-modes
         (lambda ()
           (dolist (a vals)
             (dolist (b vals)
               (when (or (not (eq (car (cdr (cdr form))) nil)) t)
                 (let ((decl-double (and (consp (caddr form)) (eq (car (caddr form)) 'declare) (search "DOUBLE" (princ-to-string (caddr form)))))
                       (decl-fix (and (consp (caddr form)) (eq (car (caddr form)) 'declare) (search "FIXNUM" (princ-to-string (caddr form))))))
                   (when (and (or (not decl-double) (and (floatp a) (floatp b))) (or (not decl-fix) (and (typep a 'fixnum) (typep b 'fixnum))))
                     (is-equal (vf-try (lambda () (funcall interp a b))) (vf-try (lambda () (funcall compiled a b))))))))))))
      (when nan nil))))

(defmacro without-jit (&body body)
  "Run BODY with native code switched off (where there is any), then restore the previous setting."
  `(let ((prev (%jit-configure nil 200)))
     (if prev (unwind-protect (progn ,@body) (%jit-configure (eq prev t) 200)) (progn ,@body))))

(deftest vm-float-comparisons-with-nan-and-infinity
  ;; the typed double-float comparisons follow IEEE: an unordered comparison is false, so an IF takes its else branch whatever the test
  ;; is.  Native code (and its fused compare-and-branch) must agree with the interpreter running the same compiled code.
  (let* ((inf (* 1d300 1d300)) (nan (handler-case (- inf inf) (error () 0d0)))
         (vals (list 0d0 1d0 -1d0 1d300 inf (- inf) nan)))
    (dolist (form '((lambda (a b) (declare (double-float a b)) (if (< a b) 1 2))
                    (lambda (a b) (declare (double-float a b)) (if (<= a b) 1 2))
                    (lambda (a b) (declare (double-float a b)) (if (> a b) 1 2))
                    (lambda (a b) (declare (double-float a b)) (if (>= a b) 1 2))
                    (lambda (a b) (declare (double-float a b)) (if (= a b) 1 2))
                    (lambda (a b) (declare (double-float a b)) (unless (< a b) 1))))
      (let ((compiled (vf-comp form)) (expected nil))
        (without-jit (dolist (a vals) (dolist (b vals) (push (funcall compiled a b) expected))))
        (setq expected (nreverse expected))
        (with-jit (0)
          (dolist (a vals)
            (dolist (b vals)
              (is-equal (pop expected) (funcall compiled a b)))))))
    ;; and the IEEE answer itself, pinned
    (let ((lt (vf-comp '(lambda (a b) (declare (double-float a b)) (if (< a b) 1 2))))
          (ge (vf-comp '(lambda (a b) (declare (double-float a b)) (if (>= a b) 1 2)))))
      (vf-both-modes (lambda () (is-equal 2 (funcall lt nan 1d0)) (is-equal 2 (funcall lt 1d0 nan)) (is-equal 2 (funcall ge nan 1d0))
                       (is-equal 1 (funcall lt 0d0 1d0)) (is-equal 1 (funcall ge 1d0 1d0)))))))

(deftest vm-generic-comparisons-of-nans-follow-the-library
  ;; untyped comparisons: a NaN is handled by the library functions in every mode (and the fused compare-and-branch agrees)
  (let* ((inf (* 1d300 1d300)) (nan (handler-case (- inf inf) (error () 0d0)))
         (vals (list 0d0 1d0 -1d0 5 inf nan)))
    (dolist (form '((lambda (a b) (< a b)) (lambda (a b) (<= a b)) (lambda (a b) (> a b)) (lambda (a b) (>= a b)) (lambda (a b) (= a b))
                    (lambda (a b) (if (<= a b) 1 2)) (lambda (a b) (if (>= a b) 1 2)) (lambda (a b) (if (= a b) 1 2))
                    (lambda (a b) (if (< a b) 1 2)) (lambda (a b) (unless (> a b) 1))))
      (let ((interp (%eval form)) (compiled (vf-comp form)))
        (vf-both-modes (lambda () (dolist (a vals) (dolist (b vals) (is-equal (funcall interp a b) (funcall compiled a b))))))))))

;;; ---- deferred operands in native code (a LET's variables are the values it pushed) --------------------------------------

(deftest jit-deferred-operands-and-let-variables
  (let ((progs '(((lambda () (let ((x 3)) x)))
                 ((lambda (a) (let ((x a) (y 2)) (list x y a))) (7) (2.5d0))
                 ((lambda (a b) (let ((x 3)) (psetq x 7 a b) (list x a b))) (1 2))
                 ((lambda (a b) (rotatef a b) (list a b)) (1 2) (x y))
                 ((lambda (a) (let ((x a)) (let ((y (+ x 1))) (let ((z (* y 2))) (list x y z))))) (1) (2.5d0))
                 ((lambda (a) (let ((p 1) (q 2) (r 3) (s 4) (u 5) (v 6)) (list a p q r s u v (+ p q r s u v)))) (0))   ; more than MAXPEND
                 ((lambda (a) (let ((x a)) (setq x (+ x 1)) (let ((y x)) (setq x 0) (list x y)))) (5))
                 ((lambda (a) (let ((x a) (y a)) (setq x 1 y x) (list x y))) (9))
                 ((lambda (a b) (let ((x (if (< a b) a b))) (+ x (let ((y x)) y)))) (1 2) (5 3))
                 ((lambda (i) (let* ((v (vector 1 2 3)) (x (svref v i))) (setf (svref v i) (+ x 1)) (list x (svref v i)))) (1))
                 ((lambda (a) (let ((x 1)) (dotimes (i a) (let ((y i)) (setq x (+ x y)))) x)) (0) (10))
                 ((lambda (a) (let ((f (let ((k a)) (lambda () k)))) (funcall f))) (4)))))
    (with-jit (0)
      (dolist (spec progs) (vf-run-program spec)))))

(deftest jit-results-kept-in-a-register-through-slow-paths
  ;; a result consumed by the next instruction stays in a register; when the instruction took its slow path (overflow to a bignum, a ratio,
  ;; a float, CAR of NIL, a wrapped bignum ...) the slow path must leave the result where the fast path would have
  (let ((progs '(((lambda (a b) (let ((x 0)) (setq x (+ a b)) x)) (1 2) (1152921504606846975 1) (1/2 1/3) (1.5d0 2.5d0) (1 1.5d0))
                 ((lambda (a b) (let ((x 0)) (setq x (* a b)) (setq x (- x 1)) x)) (3 4) (1152921504606846975 4) (1/2 2/3) (1.5d0 2d0))
                 ((lambda (a b) (if (+ a b) 'yes 'no)) (1 2) (1152921504606846975 1))
                 ((lambda (a b) (+ a b)) (1152921504606846975 1) (2 3))
                 ((lambda (a b) (progn (+ a b) (* a b) 'done)) (1152921504606846975 3) (1 2))
                 ((lambda (l) (let ((x (car l)) (y (cdr l))) (list x y))) ((1 2)) (nil))
                 ((lambda (l) (let ((x 0)) (setq x (car (cdr l))) x)) ((1 2 3)) (nil) ((1)))
                 ((lambda (a) (let ((x 0)) (setq x (%cr-s32 (* a 3000000007))) x)) (1) (4294967296) (-7))
                 ((lambda (a b) (let ((x 0)) (setq x (< a b)) x)) (1 2) (1.5d0 1d0) (1/2 1/3) (1152921504606846976 1))
                 ((lambda (v i) (let ((x 0)) (setq x (svref v i)) x)) (#(a b c) 1) (#(a b c) 0))
                 ((lambda (a) (let ((x 0)) (setq x (%index-check a 1 nil '%f7-bad-index 'arr)) x)) (5) (1152921504606846975))
                 ((lambda (a b) (let ((s 0)) (dotimes (i 3) (setq s (+ s (* a b)))) s)) (1152921504606846975 2) (2 3) (0.5d0 2d0)))))
    (with-jit (0) (dolist (spec progs) (vf-run-program spec)))))

(deftest jit-unboxed-float-chains
  ;; typed float instructions keep their results unboxed (a raw double) when the consumer is another typed float instruction; everything
  ;; else must see a proper boxed float: a variable, a vector, a function, a branch, a return value, a slow path
  (let* ((inf (* 1d300 1d300))
         (progs `(((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (+ (* a a) (* b b) (* a b))) (1.5d0 2.5d0) (-3d0 0d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (let ((x (* a b))) (list x (+ x a)))) (2d0 3d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (if (<= (+ (* a a) (* b b)) 4d0) 'in 'out)) (1d0 1d0) (2d0 2d0))   ; (NaN: typed comparisons are IEEE, the evaluator's are not)
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (progn (* a b) (+ a b))) (2d0 3d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (let ((v (vector 0 0))) (setf (svref v 0) (* a b) (svref v 1) (- a b)) (list (svref v 0) (svref v 1)))) (2d0 0.5d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (list (* a b) (/ a b) (sqrt (* a b)))) (2d0 8d0) (1d0 0.5d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (/ (* a a) b)) (3d0 2d0) (1d0 ,inf))
                  ((lambda (a) (declare (double-float a) (optimize (speed 3) (safety 0)))
                     (let ((zr 0d0) (zi 0d0) (k 0)) (declare (double-float zr zi) (fixnum k))
                       (loop while (and (< k 50) (<= (+ (* zr zr) (* zi zi)) 4d0))
                             do (let ((tt (+ (- (* zr zr) (* zi zi)) a))) (declare (double-float tt)) (setq zi (+ (* 2d0 zr zi) 0.3d0) zr tt k (+ k 1))))
                       (list k zr zi))) (-0.5d0) (0.3d0) (-2d0))
                  ((lambda (n) (declare (fixnum n) (optimize (speed 3) (safety 0))) (let ((s 0d0)) (declare (double-float s)) (dotimes (i n) (setq s (+ s (* (float i 1d0) 0.5d0)))) s)) (0) (10) (1000))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (let ((x (* a b))) (setq x (+ x (* x x))) x)) (0.5d0 2d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (funcall #'list (* a b) (+ a b))) (1d0 2d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (values (* a b) (- a b))) (3d0 1d0))
                  ;; an unboxed result that has to be boxed and pushed when more operands pile up above it
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (+ (* a b) (+ a b))) (1.5d0 2.5d0) (-1d0 4d0))
                  ((lambda (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (let ((x (+ a b))) (declare (double-float x)) (* x (+ x b)))) (1.5d0 2.5d0)))))
    (with-jit (0) (dolist (spec progs) (vf-run-program spec)))
    ;; many unboxed results in a row allocate nothing, and the boxes that are made survive collections
    (with-jit (0)
      (let ((f (vf-comp '(lambda (n) (declare (fixnum n) (optimize (speed 3) (safety 0)))
                           (let ((acc nil)) (dotimes (i n) (let ((x (float i 1d0))) (declare (double-float x)) (push (+ (* x x) (* 0.5d0 x)) acc))) acc)))))
        (let ((r (funcall f 20000))) (gc) (is-equal 20000 (length r)) (is-equal (+ (* 19999d0 19999d0) (* 0.5d0 19999d0)) (car r)))))))

;;; ---- compiler typing (lisp/compiler/15-specialize.lisp): what the declarations buy ---------------------------------------------

(deftest dotimes-counter-is-a-fixnum-when-the-limit-is
  ;; no declaration on the counter: the limit's type gives it (the loop never takes it past the limit), so the compare and the increment are
  ;; fixnum instructions; with an untyped limit nothing changes
  (let ((typed (vf-comp '(lambda (n) (declare (fixnum n) (optimize (speed 3) (safety 0)))
                           (let ((s 0)) (declare (fixnum s)) (dotimes (i n) (setq s (+ s i))) s))))
        (typed1 (vf-comp '(lambda (n) (declare (fixnum n)) (let ((s 0)) (dotimes (i n) (setq s (+ s i))) s))))
        (untyped (vf-comp '(lambda (n) (let ((s 0)) (dotimes (i n) (setq s (+ s i))) s)))))
    (is (member :gefx (vf-ops typed))) (is (member :incfx (vf-ops typed))) (is (not (member :ge (vf-ops typed))))
    (is (member :gefx (vf-ops typed1))) (is (not (member :ge (vf-ops typed1))))     ; (safety 1: the counter needs no check either)
    (is (member :ge (vf-ops untyped)))
    (dolist (n '(0 1 2 10 1000 -3))
      (is-equal (vf-try (lambda () (funcall (%eval '(lambda (n) (let ((s 0)) (dotimes (i n) (setq s (+ s i))) s))) n))) (funcall typed n))
      (is-equal (funcall typed n) (funcall typed1 n))
      (is-equal (funcall typed n) (funcall untyped n))))
  ;; a count that is not a fixnum is still a count: a bignum limit with an early exit, a float is compared as before
  (let ((f (vf-comp '(lambda (n) (dotimes (i n) (when (= i 5) (return i)))))))
    (is-equal 5 (funcall f (expt 2 70))) (is-equal 5 (funcall f 10)) (is-equal nil (funcall f 3)))
  (with-jit (0)
    (let ((f (vf-comp '(lambda (n v) (declare (fixnum n) (simple-vector v) (optimize (speed 3) (safety 0)))
                         (let ((s 0)) (declare (fixnum s)) (dotimes (i n) (setq s (the fixnum (+ s (the fixnum (* (the fixnum (svref v i)) 2)))))) s)))))
      (is-equal 12 (funcall f 3 (vector 1 2 3))) (is-equal 0 (funcall f 0 (vector))))))

(deftest float-and-coerce-of-typed-values-are-float-instructions
  (let ((f (vf-comp '(lambda (a n) (declare (double-float a) (fixnum n) (optimize (speed 3) (safety 0)))
                       (let ((s 0d0)) (declare (double-float s))
                         (dotimes (i n) (setq s (+ s (* a (float i 1d0)) (* a (coerce i 'double-float))))) s)))))
    (is (member :fixtofl (vf-ops f))) (is (not (member :float2 (vf-ops f)))) (is (not (member :mul (vf-ops f)))) (is (not (member :add (vf-ops f))))
    (is-equal 12d0 (funcall f 1d0 4))
    (is-equal 0d0 (funcall f 3d0 0)))
  ;; an unknown type or another float type name is left to the functions
  (let ((g (vf-comp '(lambda (x) (list (coerce x 'double-float) (coerce x 'single-float) (float x 1d0))))))
    (is-equal (list 1d0 1d0 1d0) (funcall g 1))
    (is-equal (list 2.5d0 2.5d0 2.5d0) (funcall g 2.5d0))))

(deftest subscript-check-with-literal-bounds-has-a-known-range
  ;; the offset (%index-check i lo hi ...) returns is in 0 .. hi-lo, so the address arithmetic after it is fixnum arithmetic
  (let ((f (vf-comp '(lambda (a i) (declare (simple-vector a)) (svref a (+ (* 2 (%index-check i 1 5 '%f7-bad-index 'x)) 3))))))
    (is (member :mulfx (vf-ops f))) (is (member :addfx (vf-ops f))) (is (not (member :mul (vf-ops f))))
    (is-equal 'c (funcall f (vector 0 0 0 'a 'b 'c 'd 'e 'f 'g 'h 'i) 2))
    (is-equal 'a (funcall f (vector 0 0 0 'a 'b 'c 'd 'e 'f 'g 'h 'i) 1)))
  ;; bounds that are not literal, or an open upper bound, give no range
  (let ((g (vf-comp '(lambda (i hi) (* 2 (%index-check i 1 hi '%f7-bad-index 'x))))))
    (is (member :mul (vf-ops g))) (is-equal 6 (funcall g 4 10))))

(deftest fortran-routines-share-their-frame-through-one-value
  ;; the prologue no longer receives two values: a routine called again finds its static locals, a new program starts clean
  (let ((src "      PROGRAM P
      INTEGER I
      DO 10 I = 1, 3
         CALL CNT
   10 CONTINUE
      END
      SUBROUTINE CNT
      INTEGER K, N
      DATA N /0/
      N = N + 1
      K = N
      WRITE (*,*) K
      END
"))
    (let ((out (with-output-to-string (o) (f77-run-string src :output o))))
      (is-equal (list 1 2 3) (with-input-from-string (in out) (list (read in) (read in) (read in)))))
    (let ((out (with-output-to-string (o) (f77-run-string src :output o))))
      (is-equal 1 (with-input-from-string (in out) (read in))))))

(defun vf-f77 (src &rest options)
  "The numbers the FORTRAN program SRC writes to standard output, read back as a list."
  (let ((out (with-output-to-string (o) (apply #'f77-run-string src :output o options))))
    (with-input-from-string (in out) (loop for x = (read in nil :eof) until (eq x :eof) collect x))))

(deftest fortran-scalar-locals-in-lisp-variables
  ;; a scalar local that is always assigned before it is read lives in a Lisp variable (no static storage); everything else behaves as before
  ;; 1. loops, accumulation, a DO variable after the loop, a zero-trip loop
  (is-equal (list 55 11 1 7.5d0)
            (vf-f77 "      PROGRAM P
      INTEGER I, S, J
      DOUBLE PRECISION X
      S = 0
      DO 10 I = 1, 10
         S = S + I
   10 CONTINUE
      DO 20 J = 1, 0
         S = S + 100
   20 CONTINUE
      X = 0.5D0
      X = X * 15
      WRITE (*,*) S, I, J, X
      END
"))
  ;; 2. a value left by an earlier call is still seen by a read that comes before the assignment (static locals), with and without Init to Zero
  (let ((src "      PROGRAM P
      INTEGER OUT
      COMMON /C/ OUT
      CALL CNT
      WRITE (*,*) OUT
      CALL CNT
      WRITE (*,*) OUT
      CALL CNT
      WRITE (*,*) OUT
      END
      SUBROUTINE CNT
      INTEGER N, OUT
      COMMON /C/ OUT
      N = N + 1
      OUT = N
      END
"))
    (is-equal '(1 2 3) (vf-f77 src :init-to-zero t)))
  ;; 3. assigned on one branch only: the other call sees the value the first one left
  (is-equal '(2.5d0 2.5d0)
            (vf-f77 "      PROGRAM P
      DOUBLE PRECISION OUT
      COMMON /C/ OUT
      CALL SUB(1)
      WRITE (*,*) OUT
      CALL SUB(0)
      WRITE (*,*) OUT
      END
      SUBROUTINE SUB(K)
      INTEGER K
      DOUBLE PRECISION X, OUT
      COMMON /C/ OUT
      IF (K .GT. 0) X = 2.5D0
      OUT = X
      END
"))
  ;; 4. a variable passed to another routine, or read by READ, needs its storage
  (is-equal '(5 7)
            (vf-f77 "      PROGRAM P
      INTEGER K, M
      K = 1
      CALL SETV(K)
      READ (*,*) M
      WRITE (*,*) K, M
      END
      SUBROUTINE SETV(X)
      INTEGER X
      X = 5
      END
" :input (make-string-input-stream "7")))
  ;; 4b. passed by reference inside an expression (a user function that assigns its argument): the compiler asks for the storage, and the
  ;; unit is compiled again with the variable in the frame
  (is-equal '(9 10)
            (vf-f77 "      PROGRAM P
      INTEGER K, Y, SETK, O1, O2
      COMMON /C/ O1, O2
      K = 1
      Y = SETK(K) + 1
      O1 = K
      O2 = Y
      WRITE (*,*) O1, O2
      END
      INTEGER FUNCTION SETK(X)
      INTEGER X
      SETK = X + 8
      X = 9
      END
"))
  ;; 5. a GO TO anywhere in the routine keeps everything in the frame (the analysis does not follow jumps)
  (is-equal '(3)
            (vf-f77 "      PROGRAM P
      INTEGER K
      K = 0
    5 K = K + 1
      IF (K .LT. 3) GO TO 5
      WRITE (*,*) K
      END
"))
  ;; 5b. jumps: a read that a GO TO can reach before the assignment keeps the variable in the frame (the second call sees what the first left);
  ;; a loop built from jumps with the assignment first is fine either way
  (is-equal '(1.0d0 1.0d0 6)
            (vf-f77 "      PROGRAM P
      DOUBLE PRECISION OUT
      INTEGER OS
      COMMON /C/ OUT, OS
      CALL SUB(1)
      WRITE (*,*) OUT
      CALL SUB(0)
      WRITE (*,*) OUT, OS
      END
      SUBROUTINE SUB(J)
      INTEGER J, K, S, OS
      DOUBLE PRECISION X, OUT
      COMMON /C/ OUT, OS
      K = 0
      S = 0
      IF (J .EQ. 1) GO TO 10
      GO TO 20
   10 X = 1.0D0
   20 OUT = X
   30 K = K + 1
      S = S + K
      IF (K .LT. 3) GO TO 30
      OS = S
      END
"))
  ;; 6. REAL arithmetic is still rounded to single precision, LOGICAL and mixed kinds convert as before
  (is-equal '(0.1 t 3)
            (let ((r (vf-f77 "      PROGRAM P
      REAL R
      LOGICAL B
      INTEGER I
      R = 0.1
      B = R .GT. 0.0
      I = 3.9
      WRITE (*,*) R, B, I
      END
")))
              (list (float (first r)) (and (symbolp (second r)) (not (null (second r)))) (third r)))))

(deftest compile-keeps-the-declarations-of-a-defun
  ;; a function made by DEFUN in the evaluator keeps its declarations inside a BLOCK; COMPILE must find them there
  (%eval '(defun vf-decl-fn (a b) (declare (double-float a b) (optimize (speed 3) (safety 0))) (+ (* a b) a)))
  (compile 'vf-decl-fn)
  (is (member :mulfl (vf-ops (symbol-function 'vf-decl-fn)))) (is (not (member :mul (vf-ops (symbol-function 'vf-decl-fn)))))
  (is-equal 8d0 (vf-decl-fn 2d0 3d0)))

(deftest jit-native-calls-check-the-callee-arity
  ;; a native call enters a compiled closure directly only when it takes exactly the given number of required arguments; &optional, &rest
  ;; and wrong counts must go through the interpreter (which fills in defaults, conses the rest list, or signals the error)
  (setf (symbol-function 'vf-ar-opt) (vf-comp '(lambda (a &optional (b 10)) (list a b)))
        (symbol-function 'vf-ar-rest) (vf-comp '(lambda (a &rest r) (list a r)))
        (symbol-function 'vf-ar-two) (vf-comp '(lambda (a b) (list a b)))
        (symbol-function 'vf-ar-key) (vf-comp '(lambda (a &key (k 5)) (list a k))))
  (with-jit (0)
    (dolist (spec '(((lambda (x) (list (vf-ar-opt x) (vf-ar-opt x 2) (vf-ar-opt x 3) (vf-ar-opt x 4))) (1) (7))
                    ((lambda (x) (list (vf-ar-rest x) (vf-ar-rest x 1) (vf-ar-rest x 1 2 3))) (1))
                    ((lambda (x) (list (vf-ar-two x 2) (vf-ar-two 3 x))) (1))
                    ((lambda (x) (list (vf-ar-key x) (vf-ar-key x :k 9))) (1))
                    ((lambda (x) (vf-ar-two x)) (1))
                    ((lambda (x) (vf-ar-two x 2 3)) (1))
                    ((lambda (x) (vf-ar-opt)) (1))
                    ((lambda (n) (let ((s 0)) (dotimes (i n) (setq s (+ s (car (vf-ar-opt i)) (car (vf-ar-two i 1)) (car (vf-ar-rest i))))) s)) (0) (100) (3000))))
      (vf-run-program spec))))

(deftest jit-float-variables-in-registers
  ;; a let-variable that only ever holds flonums lives unboxed in a callee-saved register (src/jit.c, "float variables"); it is stored back
  ;; boxed before anything can look at the frame (a call, a slow path, a safe point) and unboxed when native code is entered at a loop head.
  ;; Each program is run natively against the evaluator; the shapes below are the ones that could go wrong.
  (let* ((inf (* 1d300 1d300))
         (opt '(optimize (speed 3) (safety 0)))
         (progs
           `(;; the basic shape: an accumulator and a temporary, assigned in a loop
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((s 0d0) (p 1d0)) (declare (double-float s p))
                  (dotimes (i n) (let ((x (* 0.5d0 p))) (declare (double-float x)) (setq s (+ s x) p (- p (* 0.01d0 x)))))
                  (list s p))) (0) (1) (100) (5000))
             ;; the order of evaluation around an assignment: the old value is the one already read
             ((lambda (a) (declare (double-float a) ,opt)
                (let ((x (* a 1d0))) (declare (double-float x)) (+ x (progn (setq x (* x 5d0)) x)))) (1d0) (2.5d0))
             ((lambda (a) (declare (double-float a) ,opt)
                (let ((x (* a 1d0)) (y 0d0)) (declare (double-float x y)) (setq y (+ x x)) (setq x (* y y)) (list x y))) (1.5d0))
             ;; a variable alive across calls: the callee uses the same registers, and the variable comes back through the loader
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((s 0d0) (k 1d0)) (declare (double-float s k))
                  (dotimes (i n) (setq s (+ s (* k (the double-float (funcall #'identity 0.25d0))))) (setq k (+ k 1d0)))
                  (list s k))) (0) (3) (4000))
             ;; consing in the loop: allocation can collect while the variables are only in registers
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((s 0d0) (acc nil)) (declare (double-float s))
                  (dotimes (i n) (setq s (+ s 0.125d0)) (push (cons i s) acc))
                  (list s (length acc) (car acc)))) (0) (7) (30000))
             ;; an error with a variable live: the handler sees the interpreter's state, and the value is right
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((s 0d0)) (declare (double-float s))
                  (handler-case (dotimes (i n) (setq s (+ s 1d0)) (when (= i 40) (error "boom ~A" s)))
                    (error (e) (list :caught (princ-to-string e) s))))) (10) (100))
             ;; the same variable slot used for a fixnum and then for a float (two lets in sequence), and a variable that is sometimes not a float
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((r nil))
                  (let ((i 0)) (declare (fixnum i)) (loop while (< i n) do (setq i (+ i 1))) (push i r))
                  (let ((x 0d0)) (declare (double-float x)) (dotimes (j n) (setq x (+ x 0.5d0))) (push x r))
                  r)) (0) (9) (3000))
             ((lambda (n) (let ((x 0d0)) (dotimes (i n) (setq x (if (oddp i) (+ x 1d0) 7))) x)) (0) (5) (6))
             ;; a return from inside the loop, with the variables live, and a nested loop
             ((lambda (a) (declare (double-float a) ,opt)
                (let ((s 0d0)) (declare (double-float s))
                  (dotimes (i 1000) (setq s (+ s a)) (when (> s 50d0) (return (list i s)))) )) (0.5d0) (7.25d0) (0d0))
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((tot 0d0)) (declare (double-float tot))
                  (dotimes (i n) (let ((row 0d0)) (declare (double-float row))
                                   (dotimes (j n) (setq row (+ row (* 0.5d0 (float (* i j) 1d0)))))
                                   (setq tot (+ tot row))))
                  tot)) (0) (1) (40))
             ;; a float variable passed on and returned (the uses that must box)
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((x 1d0) (l nil)) (declare (double-float x))
                  (dotimes (i n) (setq x (* x 1.5d0)) (when (= (mod i 3) 0) (push x l)))
                  (values x l))) (0) (10))
             ;; special values and an overflow to infinity
             ((lambda (a) (declare (double-float a) ,opt)
                (let ((x a) (y 0d0)) (declare (double-float x y)) (dotimes (i 5) (setq y (+ y x)) (setq x (* x x))) (list x y))) (3d0) (-3d0) (,inf) (1d200))
             ;; the Mandelbrot inner loop from bench/compare, with the outer variables as let-variables too
             ((lambda (n) (declare (fixnum n) ,opt)
                (let ((inside 0) (total 0) (dn (coerce n 'double-float))) (declare (fixnum inside total) (double-float dn))
                  (dotimes (py n)
                    (dotimes (px n)
                      (let ((cr (- (/ (* 3d0 (coerce px 'double-float)) dn) 2d0)) (ci (- (/ (* 2d0 (coerce py 'double-float)) dn) 1d0))
                            (zr 0d0) (zi 0d0) (k 0))
                        (declare (double-float cr ci zr zi) (fixnum k))
                        (loop while (and (< k 100) (<= (+ (* zr zr) (* zi zi)) 4d0))
                              do (let ((tt (+ (- (* zr zr) (* zi zi)) cr))) (declare (double-float tt))
                                   (setq zi (+ (* 2d0 zr zi) ci) zr tt k (1+ k))))
                        (setq total (+ total k)) (when (= k 100) (incf inside)))))
                  (list inside total))) (1) (8) (30)))))
    (let ((before (%jit-float-variables)))
      (with-jit (0) (dolist (spec progs) (vf-run-program spec)))
      (when before (is (>= (- (%jit-float-variables) before) 10))))       ; (the shapes above really do put variables in registers)
    ;; pending entries that name a variable when it is assigned must still see the old value
    (let ((before (%jit-shadow-slots)))
     (with-jit (0)
      (dolist (spec `(;; a variable underneath other operands: its stack slot is a placeholder and the value stays in the register (a shadow slot), which
                      ;; a float instruction reads from there and anything else gets boxed first
                      ((lambda (v n) (declare (simple-vector v) (fixnum n) ,opt)
                         (let ((s 1d0) (acc nil)) (declare (double-float s))
                           (dotimes (i n) (setq s (* s 1.0001d0)) (push (+ s (svref v i)) acc))
                           acc)) (#(1d0 2d0 3d0) 3) (#(0.5d0 -2d0) 2))
                      ;; two unboxed temporaries at once (d8 and d9), a third forcing a box, and a division by zero (slow path) while one is held in a register
                      ((lambda (a b n) (declare (double-float a b) (fixnum n) ,opt)
                         (let* ((x (* a 1d0)) (y (* b 1d0)) (acc nil)) (declare (double-float x y))
                           (dotimes (i n)
                             (setq x (+ x 0.5d0))
                             (push (+ (* x x) (* y y) (* x y) (- (* x 2d0) (* y 3d0))) acc)
                             (push (+ (* x x) (/ y (- x x)) (* y y)) acc))
                           acc)) (1.5d0 2d0 3) (2d0 0d0 2))
                      ((lambda (a b n) (declare (double-float a b) (fixnum n) ,opt)
                         (let* ((x (* a 1d0)) (y (* b 1d0)) (acc nil)) (declare (double-float x y))
                           (dotimes (i n)
                             (setq x (- (* x y) (* (+ x 1d0) (- y 0.5d0))))
                             (push (list (* x x) (+ (* x y) (* y y))) acc))
                           (cons x acc))) (1.5d0 2d0 4))
                      ;; a slow path (division by zero) of an instruction whose operand is such a slot: the interpreter must find the real value there
                      ((lambda (a z n) (declare (double-float a z) (fixnum n) ,opt)
                         (let* ((a2 a) (z2 z) (s (* a2 1d0)) (acc nil)) (declare (double-float a2 z2 s))
                           (dotimes (i n) (setq s (* s 1.5d0)) (push (/ s (+ z2 0d0)) acc))
                           acc)) (2d0 4d0 3) (2d0 0d0 3))
                      ;; a copy of a variable (itself no float variable): a placeholder slot that an ordinary LREF reads
                      ((lambda (n) (declare (fixnum n) ,opt)
                         (let ((s 1d0) (acc nil)) (declare (double-float s))
                           (dotimes (i n)
                             (let ((y s)) (setq s (* s 1.5d0)) (setq s (+ s 0.25d0)) (push (cons y (+ y 1d0)) acc))
                             (let ((y s)) (push (cons y (+ (* s 1.5d0) 0.25d0)) acc) (setq s (* s 1.001d0))))
                           (list s acc))) (0) (3) (5))
                      ((lambda (a b) (declare (double-float a b) ,opt)
                         (let ((s (* a 2d0))) (declare (double-float s)) (setq s (+ s b)) (list (+ s (* a b)) s (* s s)))) (1.5d0 2d0) (-1d0 0.25d0))
                      ((lambda (a b c) (declare (double-float a b c) ,opt)
                         (let ((s (* a 2d0)) (u (* b 3d0))) (declare (double-float s u))
                           (setq s (- (* s u) (+ u (* s c)))) (setq u (+ (* u u) (* s (+ s c)))) (list s u))) (1.5d0 2d0 0.5d0) (-1d0 0.25d0 3d0))((lambda (a) (declare (double-float a) ,opt)
                         (let ((x (* a 1d0)) (s 0d0)) (declare (double-float x s)) (setq s (+ x (setq x 2d0))) (list s x (* x x)))) (1d0) (-4.5d0))
                      ((lambda (a) (declare (double-float a) ,opt)
                         (let ((x (* a 1d0)) (y (* a 2d0))) (declare (double-float x y)) (setq y (- (* x x) (progn (setq x (+ x y)) x))) (list x y))) (1.5d0) (3d0))))
        (vf-run-program spec)))
     (when before (is (>= (- (%jit-shadow-slots) before) 3))))             ; (and the first three really do leave a variable behind in a register)
    ;; calls of compiled functions (native calls: the callee uses the same registers) and of functions that are not compiled yet (the call
    ;; leaves native code, the interpreter runs the callee, native code is entered again at the loop head)
    (setf (symbol-function 'vf-fv-helper) (vf-comp `(lambda (x) (declare (double-float x) ,opt) (* x 1.0001d0))))
    (dolist (threshold '(0 25 400))
      (with-jit (threshold)
        (dolist (spec `(((lambda (n) (declare (fixnum n) ,opt)
                           (let ((s 0d0) (p 1d0)) (declare (double-float s p))
                             (dotimes (i n) (setq p (vf-fv-helper p)) (setq s (+ s (* p 0.5d0))))
                             (list s p))) (0) (1) (200) (3000))))
          (vf-run-program spec))))
    ;; a loop that is entered by the interpreter and becomes native in the middle (the loader), with the variables boxed in their slots
    (with-jit (30)
      (let ((f (vf-comp `(lambda (n) (declare (fixnum n) ,opt)
                           (let ((s 0d0) (p 1d0)) (declare (double-float s p))
                             (dotimes (i n) (setq s (+ s (* p 0.5d0)) p (* p 0.999d0)))
                             (list s p))))))
        (let ((without (without-jit (funcall f 100000))) (native (funcall f 100000)))
          (is-equal without native))))
    ;; the register copy and the slot agree when the interpreter takes over in the middle (a collection requested at a safe point)
    (with-jit (0)
      (let ((f (vf-comp `(lambda (n) (declare (fixnum n) ,opt)
                           (let ((s 0d0)) (declare (double-float s))
                             (dotimes (i n) (setq s (+ s 1d0)) (when (= (mod i 5000) 0) (gc)))
                             s)))))
        (is-equal 30000d0 (funcall f 30000))))))

;;; ---- differential fuzzing: native code against the interpreter on random bytecode -----------------------------------------

(defun vf-same (a b)
  (or (equalp a b) (and (floatp a) (floatp b) (/= a a) (/= b b))))   ; two NaNs

(deftest jit-agrees-with-the-interpreter-on-fuzzed-bytecode
  ;; random routines from the assembler fuzzer (fuzz-tests.lisp, loaded first by run-all.lisp): each one is run on the same arguments
  ;; interpreted and with native code, and must give the same values (or both signal an error).  This reaches combinations of
  ;; instructions the compiler never emits.
  (when (and (fboundp 'fuzz-asm-program) (%jit-info))
    (let ((compared 0) (args (list (lambda () 0) (lambda () 1) (lambda () -5) (lambda () 1.5d0) (lambda () -2.25d0) (lambda () nil)
                                   (lambda () (list 1 2 3)) (lambda () "str") (lambda () (vector 1 2)) (lambda () 'sym)
                                   (lambda () (expt 2 70)) (lambda () 1/3))))
      (dotimes (i 4000)
        (let ((fn (handler-case (asm-assemble 'fuzz-diff '(x) (funcall 'fuzz-asm-program)) (error () nil))))
          (when fn
            (dolist (mk args)
              (let ((interp (without-jit (vf-try (lambda () (multiple-value-list (funcall fn (funcall mk)))))))
                    (native (with-jit (0) (vf-try (lambda () (multiple-value-list (funcall fn (funcall mk))))))))
                (incf compared)
                (unless (vf-same interp native) (is-equal interp native)))))))
      (is (> compared 5000)))))

;;; ---- typed float arrays: (simple-array double-float (*)) and (* *) --------------------------------------------------------

(deftype vf-dvec () '(simple-array double-float (*)))
(deftype vf-dmat () '(simple-array double-float (* *)))
(deftype vf-loop () 'vf-loop)

(deftest typed-float-array-types
  (is-equal :dvec (parse-type '(simple-array double-float (*))))
  (is-equal :dvec (parse-type '(simple-array single-float (10))))
  (is-equal :dmat (parse-type '(simple-array double-float (* *))))
  (is-equal :dmat (parse-type '(simple-array double-float (3 4))))
  (is-equal nil (parse-type '(simple-array double-float (* * *))))
  (is-equal nil (parse-type '(simple-array double-float)))           ; the rank is unknown: no particular object
  (is-equal :svec (parse-type '(simple-array t (*))))
  (is-equal nil (parse-type '(simple-array t)))                      ; (it used to be read as a simple vector)
  (is-equal :string (parse-type '(simple-array character (*))))
  (is-equal nil (parse-type '(simple-array (unsigned-byte 8) (*))))  ; (it used to be read as a simple vector)
  ;; DEFTYPE names are expanded; a circular one gives up instead of looping
  (is-equal :dvec (parse-type 'vf-dvec))
  (is-equal :dmat (parse-type 'vf-dmat))
  (is-equal nil (parse-type 'vf-loop)))

(defun vf-float-arrays ()
  "Fresh arrays of every kind a declared float vector access might meet."
  (list (let ((v (make-array 4 :element-type 'double-float :initial-element 0d0))) (dotimes (i 4) (setf (aref v i) (+ i 0.5d0))) v)
        (make-array 3 :element-type 'single-float :initial-element 1.5)
        (let ((v (make-array 2 :element-type 'double-float :adjustable t :fill-pointer 0)))
          (vector-push-extend 1d0 v) (vector-push-extend 2d0 v) (vector-push-extend 3d0 v) v)   ; storage has a NIL past the end
        (make-array 3 :element-type 'double-float :displaced-to (make-array 5 :element-type 'double-float :initial-element 7d0) :displaced-index-offset 1)
        (make-array 3 :initial-element 2d0)                                   ; a simple vector of floats
        (make-array 3 :element-type 'fixnum :initial-element 1)
        (make-array 0 :element-type 'double-float)
        "abc" nil 5))

(deftest typed-float-vector-access-at-safety-1-matches-aref
  ;; the declaration is checked, so every array that is not a simple float vector is a type error; the rest must agree with AREF
  (let ((get (vf-comp '(lambda (v i) (declare (type (simple-array double-float (*)) v) (optimize (safety 1))) (aref v i))))
        (put (vf-comp '(lambda (v i x) (declare (type vf-dvec v) (optimize (safety 1))) (setf (aref v i) x)))))
    (is (member :dvref (vf-ops get)))
    (is (member :dvset (vf-ops put)))
    (vf-both-modes
     (lambda ()
       (loop for n from 0 below 10
             do (dolist (i '(-1 0 1 2 3 4 1.5 nil))
                  (let ((a1 (nth n (vf-float-arrays))) (a2 (nth n (vf-float-arrays))))
                    ;; only the first two (simple double- and single-float vectors) pass the check; the rest are type errors
                    (is-equal (if (< n 2) (vf-try (lambda () (vf-fn 'aref a1 i))) :error)
                              (vf-try (lambda () (funcall get a2 i)))))))
       (loop for n from 0 below 2
             do (dolist (x (list 9.5d0 7 nil 1.5))
                  (dolist (i '(-1 0 2 3 4))
                    (let ((a1 (nth n (vf-float-arrays))) (a2 (nth n (vf-float-arrays))))
                      (is-equal (vf-try (lambda () (vf-fn '%aset a1 i x))) (vf-try (lambda () (funcall put a2 i x))))
                      (is-equal (coerce a1 'list) (coerce a2 'list))))))))))

(deftest typed-float-vector-access-at-safety-0
  ;; trusted: the array is assumed to be a simple float vector (passing anything else is the caller's error), but the subscript and a
  ;; stored value are still checked -- and the long-standing bug that read the array's header is gone
  (let ((get (vf-comp '(lambda (v i) (declare (type vf-dvec v) (optimize (safety 0))) (aref v i))))
        (put (vf-comp '(lambda (v i x) (declare (type vf-dvec v) (optimize (safety 0))) (setf (aref v i) x))))
        (sum (vf-comp '(lambda (v) (declare (type vf-dvec v) (optimize (speed 3) (safety 0)))
                         (let ((s 0d0)) (declare (double-float s)) (dotimes (i (length v)) (setq s (+ s (* (aref v i) (aref v i))))) s)))))
    (is (member :dvrefx (vf-ops get)))
    (is (member :dvsetx (vf-ops put)))
    (vf-both-modes
     (lambda ()
       (dolist (n '(0 1))
         (let ((a (nth n (vf-float-arrays))))
           (dotimes (i (length a)) (is-equal (vf-fn 'aref a i) (funcall get a i)))
           (dolist (i '(-1 1000 1.5 nil)) (is-equal :error (vf-try (lambda () (funcall get a i)))))))
       (let ((a (nth 0 (vf-float-arrays))))
         (is-equal 9.5d0 (funcall put a 1 9.5d0))
         (is-equal 9.5d0 (aref a 1))
         (is-equal :error (vf-try (lambda () (funcall put a 1 7))))           ; not a float
         (is-equal :error (vf-try (lambda () (funcall put a 9 1d0))))         ; out of range
         (is-equal 9.5d0 (aref a 1)))
       (let ((a (nth 0 (vf-float-arrays))))
         (is-equal (+ (* 0.5d0 0.5d0) (* 1.5d0 1.5d0) (* 2.5d0 2.5d0) (* 3.5d0 3.5d0)) (funcall sum a)))))))

(deftest typed-float-matrix-access
  (let ((get1 (vf-comp '(lambda (m i j) (declare (type vf-dmat m) (optimize (safety 1))) (aref m i j))))
        (get0 (vf-comp '(lambda (m i j) (declare (type vf-dmat m) (optimize (safety 0))) (aref m i j))))
        (mm (vf-comp '(lambda (a b n) (declare (type vf-dmat a b) (fixnum n) (optimize (speed 3) (safety 0)))
                        (let ((s 0d0)) (declare (double-float s))
                          (dotimes (i n) (dotimes (j n) (dotimes (k n) (setq s (+ s (* (aref a i k) (aref b k j)))))))
                          s)))))
    (is (member :aref2f (vf-ops get1)))
    (is (member :aref2fx (vf-ops get0)))
    (vf-both-modes
     (lambda ()
       (let ((m (make-array '(2 3) :element-type 'double-float :initial-element 0d0)))
         (dotimes (i 2) (dotimes (j 3) (setf (aref m i j) (+ (* 10 i) j 0.5d0))))
         (dolist (ij '((0 0) (1 2) (0 2) (1 0) (2 0) (0 3) (-1 0) (0 -1) (1.5 0)))
           (is-equal (vf-try (lambda () (vf-fn 'aref m (first ij) (second ij)))) (vf-try (lambda () (funcall get1 m (first ij) (second ij)))))
           (is-equal (vf-try (lambda () (vf-fn 'aref m (first ij) (second ij)))) (vf-try (lambda () (funcall get0 m (first ij) (second ij))))))
         (is-equal :error (vf-try (lambda () (funcall get1 (make-array '(2 2) :initial-element 1) 0 0))))     ; not a float matrix: checked
         (is-equal :error (vf-try (lambda () (funcall get1 (make-array 4 :element-type 'double-float) 0 0)))))
       (let ((a (make-array '(3 3) :element-type 'double-float :initial-element 0d0)) (b (make-array '(3 3) :element-type 'double-float :initial-element 0d0)))
         (dotimes (i 3) (dotimes (j 3) (setf (aref a i j) (float (+ i j) 1d0) (aref b i j) (float (* i j) 1d0))))
         (is-equal (let ((s 0d0)) (dotimes (i 3) (dotimes (j 3) (dotimes (k 3) (incf s (* (aref a i k) (aref b k j)))))) s) (funcall mm a b 3)))))))

;;; ---- typed float arithmetic in the C, Pascal and FORTRAN toolkits ---------------------------------------------------------

(defun vf-tk-run (lang source &optional input)
  "Compile and run SOURCE in the toolkit LANG (:c :pascal :fortran); its output, or (:error message)."
  (handler-case
      (let ((out (make-string-output-stream)))
        (ecase lang
          (:c (multiple-value-bind (names errors) (c-compile-string source) (declare (ignore names)) (when errors (error "~A" errors)))
           (c-execute :output out :input (make-string-input-stream (or input ""))))
          (:pascal (multiple-value-bind (names errors) (pascal-compile-string source) (declare (ignore names)) (when errors (error "~A" errors)))
           (pascal-execute "vfp" :output out :input (make-string-input-stream (or input ""))))
          (:fortran (multiple-value-bind (names errors) (f77-compile-string source) (declare (ignore names)) (when errors (error "~A" errors)))
           (f77-execute "VFF" :output out :input (make-string-input-stream (or input "")))))
        (get-output-stream-string out))
    (error (e) (list :error (princ-to-string e)))))

(defun vf-tk-all-modes (lang source)
  "The results of SOURCE interpreted, with native code, and with every function compiled; they must agree."
  (let ((a (without-jit (vf-tk-run lang source))) (b (with-jit (200) (vf-tk-run lang source))) (c (with-jit (0) (vf-tk-run lang source))))
    (is-equal a b) (is-equal a c)
    a))

(deftest toolkit-float-arithmetic-agrees-in-every-mode
  (let ((c-ok "#include <stdio.h>
double sq(double x) { return x * x; }
int main(void) { double a = 1.5, b = -2.25, s = 0.0; int i;
  for (i = 0; i < 1000; i++) { s = s + sq(a) / (b * b) - a * 0.5; if (s > 100.0) s = s - 100.0; a = a + 0.001; }
  printf(\"%.9f %.9f %d %d\\n\", s, a / b, a < b, a >= b); return 0; }")
        (c-div0 "#include <stdio.h>
int main(void) { double a = 1.0, b = 0.0; printf(\"%f\\n\", a / b); return 0; }")
        (c-undef "#include <stdio.h>
int main(void) { double a; double b = a * 2.0; printf(\"%f\\n\", b); return 0; }")
        (p-ok "program vfp; var a, b, s : real; i : integer;
begin a := 1.5; b := -2.25; s := 0.0;
  for i := 1 to 1000 do begin s := s + a * a / (b * b) - a * 0.5; if s > 100.0 then s := s - 100.0; a := a + 0.001 end;
  writeln(s:12:9, ' ', a / b:12:9, ' ', a < b, ' ', a >= b) end.")
        (p-div0 "program vfp; var a, b : real; begin a := 1.0; b := 0.0; writeln(a / b:8:3) end.")
        (f-ok "      PROGRAM VFF
      DOUBLE PRECISION A, B, S
      INTEGER I
      A = 1.5D0
      B = -2.25D0
      S = 0.0D0
      DO 10 I = 1, 1000
         S = S + A * A / (B * B) - A * 0.5D0
         IF (S .GT. 100.0D0) S = S - 100.0D0
         A = A + 0.001D0
   10 CONTINUE
      WRITE (*,*) S, A / B, A .LT. B, A .GE. B
      END
"))
    (let ((r (vf-tk-all-modes :c c-ok))) (is (stringp r)))
    (let ((r (vf-tk-all-modes :c c-div0))) (is (consp r)))                                  ; a C double division by zero is an error here
    (let ((r (vf-tk-all-modes :c c-undef)))                                                 ; reading an unassigned double: the toolkit's own error
      (is (consp r)) (is (and (consp r) (search "before it has been given a value" (cadr r)))))
    (let ((r (vf-tk-all-modes :pascal p-ok))) (is (stringp r)))
    (let ((r (vf-tk-all-modes :pascal p-div0))) (is (consp r)))
    (let ((r (vf-tk-all-modes :fortran f-ok))) (is (stringp r)))
    ;; the float instructions are really used
    (is (search "(THE DOUBLE-FLOAT" (let ((*print-pretty* nil)) (prin1-to-string (c-translate c-ok :package (find-package "COMMON-LISP-USER") :file "x.c" :directory "")))))))

;;; ---- ROUND32: a flonum rounded to single precision (the Oberon toolkit's REAL arithmetic) ----------------------------------

(deftest vm-round32-instruction
  (let ((r (vf-comp '(lambda (x) (%round32 x))))
        ;; a typed expression: the operand is known to be a double, the result is used unboxed by the float instructions
        (poly (vf-comp '(lambda (x y) (declare (type double-float x y)) (%round32 (+ (%round32 (* x y)) (%round32 (- x y)))))))
        (loop1 (vf-comp '(lambda (n) (declare (type fixnum n))
                           (let ((s 0d0)) (declare (type double-float s))
                             (dotimes (i n s) (setq s (%round32 (+ s (%round32 (/ 1d0 (float (+ i 1) 1d0))))))))))))
    (is (member :round32 (vf-ops r))) (is (member :round32 (vf-ops poly)))
    (vf-both-modes
     (lambda ()
       ;; known single-precision roundings of doubles (nearest, ties to even)
       (is-equal 0.10000000149011612d0 (funcall r 0.1d0))
       (is-equal -0.10000000149011612d0 (funcall r -0.1d0))
       (is-equal 16777216d0 (funcall r 16777217d0))          ; 2^24 + 1 is not a single: ties to even
       (is-equal 16777220d0 (funcall r 16777219d0))
       (is-equal 1d0 (funcall r (+ 1d0 1d-9)))
       (is-equal 0d0 (funcall r 0d0))
       (is-equal 1.5d0 (funcall r 1.5d0))
       (is-equal 3.1415927410125732d0 (funcall r 3.141592653589793d0))
       (is-equal 1.0000000150474662d30 (funcall r 1d30))
       (is-equal 0.3333333432674408d0 (funcall r (/ 1d0 3d0)))
       ;; a typed expression gives the same as the function
       (is-equal (vf-fn '%round32 (+ (vf-fn '%round32 (* 1.1d0 2.3d0)) (vf-fn '%round32 (- 1.1d0 2.3d0)))) (funcall poly 1.1d0 2.3d0))
       (is-equal 14.357358d0 (/ (fround (* 1d6 (funcall loop1 1000000))) 1d6))
       ;; many values: the instruction agrees with the function (Veltkamp's splitting) on ordinary magnitudes
       (dotimes (k 300)
         (let ((x (* (- (rand-uniform *vf-rng*) 0.5d0) (expt 10d0 (- (rand-int 30 *vf-rng*) 15)))))
           (is-equal (vf-fn '%round32 x) (funcall r x))))
       ;; not a flonum: the compiled code signals a type error (the native code would not test it)
       (dolist (x '(1 1/2 nil "s")) (is-equal :error (vf-try (lambda () (funcall r x)))))))))

;;; ---- BINDFL -------------------------------------------------------------------------------------------------
;;; (let ((*a* 'k) (*b* *b*)) ...) -- the toolkits' function entry -- is one instruction; the bindings are undone on every exit.

(defvar *vf-bfa* :outer-a)
(defvar *vf-bfb* :outer-b)

(deftest vm-bindfl-function-entry
  (let ((f (vf-comp '(lambda (x) (let ((*vf-bfa* "name") (*vf-bfb* *vf-bfb*)) (setq *vf-bfb* x) (list *vf-bfa* *vf-bfb* x)))))
        (g (vf-comp '(lambda (n) (let ((*vf-bfa* :g) (*vf-bfb* *vf-bfb*))
                                   (setq *vf-bfb* n)
                                   (if (< n 1) (list *vf-bfa* *vf-bfb*) (list (funcall 'vf-bindfl-rec (- n 1)) *vf-bfa* *vf-bfb*))))))
        (h (vf-comp '(lambda (x) (let ((*vf-bfa* 1) (*vf-bfb* *vf-bfb*)) (setq *vf-bfb* x) (error "boom"))))))
    (setf (symbol-function 'vf-bindfl-rec) g)
    (is (member :bindfl (vf-ops f)))
    (is (member :bindfl (vf-ops g)))
    (dolist (mode '(:interpreter :native))
      (flet ((run (thunk) (if (eq mode :native) (with-jit (0) (funcall thunk)) (funcall thunk))))
        (run (lambda ()
               (dotimes (i 3)
                 (is-equal '("name" 7 7) (funcall f 7))
                 (is-equal :outer-a *vf-bfa*)
                 (is-equal :outer-b *vf-bfb*)           ; SYM2 is restored to the value it had
                 (is-equal '((((:g 0) :g 1) :g 2) :g 3) (funcall g 3))
                 (is-equal :outer-a *vf-bfa*)
                 (is-equal :outer-b *vf-bfb*)
                 (is-equal :error (vf-try (lambda () (funcall h 5))))     ; a non-local exit unwinds both
                 (is-equal :outer-a *vf-bfa*)
                 (is-equal :outer-b *vf-bfb*))))))))
