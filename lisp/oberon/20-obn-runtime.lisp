;;;; 20-obn-runtime.lisp -- the Oberon Tool Kit: the run-time library of compiled Oberon.
;;;;
;;;; Compiled Oberon is Lisp, so most of Oberon's data is Lisp data.  INTEGER is a Lisp integer kept in 32 bits by the
;;;; two's-complement wrap of the arithmetic (as on Wirth's RISC), REAL is a double float rounded to the 24-bit
;;;; significand of a single (so REAL arithmetic gives Wirth's results), BOOLEAN is T/NIL, CHAR is an integer 0..255
;;;; (so ORD and CHR cost nothing), SET is an integer bit mask of 32 bits, BYTE an integer 0..255, a procedure value
;;;; is a function.  An ARRAY is a simple vector (a multi-dimensional array is a vector of vectors) and a RECORD a simple
;;;; vector whose element 0 is the record's type descriptor, followed by the fields (an extension's fields follow its
;;;; base's, so a base-type access works on an extended record).  A POINTER to a record or array is that vector itself,
;;;; and NIL is NIL: pointer equality is EQ.  A character array holds character codes and ends with 0X, as in Oberon.
;;;; A VAR parameter of a structured type is the vector; of a scalar type a reference, (getter . setter).
;;;; All variables start at zero (the Oberon System zeroes module variables; for locals Oberon leaves them undefined).
;;;; Errors are OBERON-RUNTIME-ERRORs, which name the module and the source line that was running.

(in-package :cl)

(defvar *oberon-line* 0
  "The position of the Oberon statement being executed: 1000000 * (number of its module) + its source line.")
(defvar *oberon-module-names* (make-array 8 :adjustable t :fill-pointer 0)
  "The names of the compiled Oberon modules, indexed by the module number encoded in *OBERON-LINE*.")
(defvar *oberon-directory* ""
  "The directory in which Texts.Open, Files.Old, Files.New and the other Oberon file operations look for files.")

(define-condition oberon-runtime-error (error)
  ((message :initarg :message :reader oberon-error-message)
   (module :initarg :module :initform nil :reader oberon-error-module)
   (line :initarg :line :initform nil :reader oberon-error-line)
   (original :initarg :original :initform nil :reader oberon-error-original))
  (:report (lambda (c s)
             (format s "~A~@[~%  (in Oberon module ~A~]~:[~;, line ~D~]~:[~;)~]"
                     (oberon-error-message c) (oberon-error-module c)
                     (and (oberon-error-module c) (oberon-error-line c) (> (oberon-error-line c) 0)) (oberon-error-line c)
                     (oberon-error-module c)))))

(defun %oberon-module-number (name)
  "The number encoded in *OBERON-LINE* for the module NAME (assigned on first use)."
  (or (position name *oberon-module-names* :test #'string=)
      (progn (vector-push-extend name *oberon-module-names*) (- (length *oberon-module-names*) 1))))

(defun %oerror (fmt &rest args)
  "Signal an OBERON-RUNTIME-ERROR in the module and line being executed."
  (let* ((pos *oberon-line*) (k (floor pos 1000000)) (line (mod pos 1000000)))
    (error 'oberon-runtime-error :message (apply #'format nil fmt args)
                                 :module (and (> pos 0) (< k (length *oberon-module-names*)) (aref *oberon-module-names* k))
                                 :line (and (> pos 0) line))))

;;; ---- integers and reals ---------------------------------------------------------------------------------------

(defun %odiv (a b)
  "A DIV B: the quotient rounded down (so A MOD B is never negative); B must be positive."
  (when (<= b 0) (%oerror "The divisor of ~D DIV ~D is not positive" a b))
  (values (floor a b)))
(defun %omod (a b)
  "A MOD B, in 0..B-1; B must be positive."
  (when (<= b 0) (%oerror "The divisor of ~D MOD ~D is not positive" a b))
  (mod a b))

(defun %osingle (x)
  "The double X rounded to the 24-bit significand of a single-precision REAL (Veltkamp's splitting); a value too large
for a REAL is an error."
  (let* ((c (* 536870913d0 x)) (hi (- c (- c x))))
    (when (> (abs hi) 3.4028234663852886d38) (%oerror "Real overflow"))
    hi))

(defmacro %osf (form)
  "FORM, a double-float expression, rounded to single precision: the inline, typed form of %OSINGLE (Veltkamp's splitting,
which the compiler turns into float instructions), with no overflow check."
  (let ((x (gensym "X")) (c (gensym "C")))
    `(let* ((,x (the double-float ,form)) (,c (* 536870913d0 ,x))) (the double-float (- ,c (- ,c ,x))))))

(defun %ofdiv (a b)
  "A / B for REALs."
  (when (= b 0d0) (%oerror "Division by zero: ~A / 0" a))
  (%osingle (/ a b)))

(defun %ofloor (x) (values (floor x)))
(defun %oint32 (n)
  "N wrapped to a 32-bit signed INTEGER."
  (- (logand (+ n 2147483648) 4294967295) 2147483648))
(defun %oasr (x n)
  (if (>= n 0) (ash x (- (min n 31))) (%oint32 (ash x (- n)))))
(defun %olsl (x n) (%oint32 (ash x (min n 32))))
(defun %oror (x n)
  (let* ((u (logand x 4294967295)) (n (mod n 32)))
    (%oint32 (logior (ash u (- n)) (ash u (- 32 n))))))
(defun %ochr (n)
  (if (and (integerp n) (<= 0 n 255)) n (%oerror "CHR(~A): not a character code" n)))
(defun %obyte (n)
  (if (and (integerp n) (<= 0 n 255)) n (%oerror "The value ~A is out of the range of BYTE (0..255)" n)))
(defun %ocap (c) (if (and (>= c 97) (<= c 122)) (- c 32) c))

(defun %opack (x n)
  "X * 2^N as a REAL."
  (%osingle (* x (expt 2d0 n))))
(defun %ounpk-exp (x)
  "The binary exponent e of X such that X = m * 2^e with 1 <= m < 2 (0 for zero)."
  (if (= x 0d0) 0 (- (nth-value 1 (decode-float x)) 1)))
(defun %ounpk-man (x)
  (if (= x 0d0) 0d0 (%osingle (scale-float x (- (%ounpk-exp x))))))

;;; ---- arrays -------------------------------------------------------------------------------------------------------

(defun %oidx-error (i lo hi name)
  "Called by the subscript check with the offending subscript (lo is always 0)."
  (declare (ignore lo))
  (%oerror "Index ~A is out of range 0..~D of ~A" i hi name))

(defun %oidx (i len)
  "The subscript I of an open array of length LEN, checked."
  (if (and (typep i 'fixnum) (>= i 0) (< i len)) i (%oerror "Index ~A is out of range 0..~D of an open array" i (- len 1))))

(defun %onil () (%oerror "Attempt to follow the pointer NIL"))

;;; ---- sets: 32-bit integers ------------------------------------------------------------------------------------------

(defun %oset-elt (n)
  (if (and (integerp n) (<= 0 n 31)) (ash 1 n) (%oerror "~A cannot be a member of a SET (0..31)" n)))
(defun %oset-range (lo hi)
  (cond ((> lo hi) 0)
        (t (%oset-elt lo) (%oset-elt hi) (ash (- (ash 1 (+ (- hi lo) 1)) 1) lo))))
(defun %oin (n set) (and (integerp n) (<= 0 n 31) (logbitp n set)))
(defun %oset-incl (set n) (logior set (%oset-elt n)))
(defun %oset-excl (set n) (%ologandc2 set (%oset-elt n)))
(defun %ologandc2 (a b) (logand a (lognot b)))
(defun %oset-complement (s) (logxor s 4294967295))
(defun %oset-members (set)
  "The elements of SET, ascending."
  (let ((acc nil)) (dotimes (i 32) (when (logbitp i set) (push i acc))) (nreverse acc)))

;;; ---- type descriptors, records and pointers -------------------------------------------------------------------------

(defstruct (otd (:constructor %make-otd (name module base)) (:copier nil)) name module base)

(defmethod print-object ((d otd) s) (format s "#<Oberon type ~@[~A.~]~A>" (otd-module d) (otd-name d)))

(defun %otd-extends (td base)
  "True when TD is BASE or an extension of it."
  (loop (when (null td) (return nil))
        (when (eq td base) (return t))
        (setq td (otd-base td))))

(defun %ois (v td)
  "V IS T: V is a record (or a pointer to one) whose dynamic type is TD or an extension of it."
  (and v (simple-vector-p v) (> (length v) 0) (otd-p (svref v 0)) (%otd-extends (svref v 0) td)))

(defun %oguard (v td)
  "The type guard V(T): V itself if it is of type TD, else an error."
  (if (%ois v td) v
      (%oerror "Type guard failed: ~A is not of type ~A" (if v (%oabbrev v) "NIL") (otd-name td))))

(defun %oabbrev (x) (let ((s (prin1-to-string x))) (if (> (length s) 40) (%string-concat (subseq s 0 37) "...") s)))

(defun %omake (desc)
  "A fresh zeroed value for the run-time type description DESC: (:ARRAY n elem), (:RECORD td-symbol fields), or a
scalar kind."
  (if (consp desc)
      (case (car desc)
        (:array (let ((n (cadr desc)) (e (caddr desc)))
                  (if (consp e)
                      (let ((v (make-array n))) (dotimes (i n) (setf (svref v i) (%omake e))) v)
                      (make-array n :initial-element (%ozero e)))))
        (:record (let* ((fields (caddr desc)) (v (make-array (+ 1 (length fields)))))
                   (setf (svref v 0) (symbol-value (cadr desc)))
                   (let ((i 1)) (dolist (f fields) (setf (svref v i) (%omake f)) (setq i (+ i 1))))
                   v))
        (t nil))
      (%ozero desc)))

(defun %ozero (kind)
  (case kind ((:integer :char :byte :set) 0) (:real 0d0) (t nil)))

(defun %ocopy (desc dst src)
  "Assign the structured value SRC to DST (both vectors of type DESC; SRC may be an extension of a record DST)."
  (when (null src) (%onil))
  (case (car desc)
    (:array (let ((e (caddr desc)))
              (if (consp e)
                  (dotimes (i (cadr desc)) (%ocopy e (svref dst i) (svref src i)))
                  (replace dst src :end1 (cadr desc)))))
    (:record (let ((fields (caddr desc)) (i 1))
               (dolist (f fields)
                 (if (consp f) (%ocopy f (svref dst i) (svref src i)) (setf (svref dst i) (svref src i)))
                 (setq i (+ i 1)))
               ;; the type descriptor stays that of DST
               ))
    (t (%oerror "Internal error: cannot copy ~S" desc)))
  dst)

;;; ---- references (VAR parameters of scalar type) --------------------------------------------------------------------

(defun %oget (r) (funcall (car r)))
(defun %oset (r v) (funcall (cdr r) v))

;;; ---- strings: character arrays hold character codes and end with 0X ---------------------------------------------------

(defun %ostr-length (x)
  "The length of the string in X, a character array (up to its 0X) or a Lisp string."
  (if (stringp x) (length x)
      (let ((n (length x)))
        (dotimes (i n n) (when (eql (svref x i) 0) (return i))))))

(defun %ostr-ref (x i)
  "The character code at I of X (0 past its end)."
  (if (stringp x) (if (< i (length x)) (char-code (char x i)) 0)
      (if (< i (length x)) (svref x i) 0)))

(defun %ostr->vec (s &optional len)
  "A character array holding the Lisp string S (and a final 0X), of length LEN (default one more than S)."
  (let* ((n (or len (+ 1 (length s)))) (v (make-array n :initial-element 0)))
    (when (> (length s) (- n 1)) (%oerror "The string ~S is too long for a character array of length ~D" s n))
    (dotimes (i (length s)) (setf (svref v i) (char-code (char s i))))
    v))

(defun %ovec->string (v)
  "The Lisp string for the characters of V up to its 0X."
  (if (stringp v) v
      (let ((out (make-string-output-stream)))
        (dotimes (i (length v)) (let ((c (svref v i))) (when (eql c 0) (return)) (write-char (code-char c) out)))
        (get-output-stream-string out))))

(defun %ostr-compare (a b)
  "-1, 0 or 1 comparing the strings A and B (character arrays or Lisp strings), up to their 0X."
  (let ((i 0))
    (loop
      (let ((x (%ostr-ref a i)) (y (%ostr-ref b i)))
        (cond ((< x y) (return -1))
              ((> x y) (return 1))
              ((= x 0) (return 0)))
        (setq i (+ i 1))))))

(defun %ostr-assign (dst s)
  "Assign the string S (a Lisp string literal or a character array) to the character array DST (which must be big
enough for the string and its 0X)."
  (let ((n (%ostr-length s)))
    (when (>= n (length dst)) (%oerror "The string is too long: ~D characters do not fit a character array of length ~D" n (length dst)))
    (dotimes (i n) (setf (svref dst i) (%ostr-ref s i)))
    (setf (svref dst n) 0)
    dst))

(defun %ocopy-string (src dst)
  "COPY(SRC, DST): as much of the string SRC as fits in DST, then 0X."
  (let ((n (min (%ostr-length src) (- (length dst) 1))))
    (dotimes (i n) (setf (svref dst i) (%ostr-ref src i)))
    (setf (svref dst n) 0)
    nil))

(defun %oassert (ok &optional (n 0))
  (unless ok (%oerror "Assertion failed~:[ (~D)~;~*~]" (eql n 0) n))
  nil)
