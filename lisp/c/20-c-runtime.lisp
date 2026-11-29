;;;; 20-c-runtime.lisp -- the C Tool Kit: the run-time representation of C data, and its checks.
;;;;
;;;; Compiled C is Lisp, and C's data is Lisp data, as in the Symbolics C Tool Kit:
;;;;   * integers are Lisp integers kept in the range of their C type (unsigned arithmetic wraps, as C says; signed
;;;;     arithmetic wraps too, two's complement), floating values are double floats (float is rounded to single
;;;;     precision when stored), _Bool is 0 or 1;
;;;;   * every object that a pointer can point into is a Lisp simple vector -- a "container": an array of N elements
;;;;     is a vector of N+1 whose last slot, (:ELEM . desc), describes the elements; a struct or union is a vector
;;;;     whose slot 0 is its description (:STRUCT tag size field-descs...) and whose members follow; a variable whose
;;;;     address is taken lives in a one-element array (a "cell"); a global scalar variable is its own symbol;
;;;;   * a pointer is NIL (the null pointer) or a cons (container . index); a function pointer is the function's
;;;;     symbol.  Pointer arithmetic, comparison and dereferencing are checked against the container, so running off
;;;;     the end of an array, following a null or dangling pointer, comparing pointers into different objects or
;;;;     freeing memory twice are reported where they happen instead of corrupting memory;
;;;;   * a variable or element that has not been given a value holds %CUNDEF, and reading it is an error; memory that
;;;;     has been freed holds %CFREED.
;;;; Objects keep the types they were made with: memory from malloc takes the type of the first pointer it is used
;;;; as, and reading an int through a char pointer gives the whole int (there are no bytes to reinterpret).
;;;; Errors are C-RUNTIME-ERRORs, which name the function and the source line that was running.

(in-package :cl)

(defvar *c-line* 0 "The source line of the C statement being executed.")
(defvar *c-function* nil "The name of the C function being executed.")
(defvar *c-heap* (make-hash-table :test 'eq)
  "The blocks allocated by malloc, calloc and realloc: container -> (state zero raw typed), STATE :LIVE or :FREED.")
(defvar *c-addresses* (make-hash-table :test 'eq) "Fake addresses given to containers whose pointers are cast to integers.")
(defvar *c-next-address* #x100000)
(defvar *c-max-malloc* 64000000 "The largest block malloc gives (bytes); a larger request returns a null pointer.")
(defvar *c-errno* 0 "errno.")
(defvar *c-library* (make-hash-table :test 'equal)
  "The library functions of the C Tool Kit: C name -> the Lisp function implementing it.")
(defvar *c-library-variables* (make-hash-table :test 'equal)
  "Variables of the C library: C name -> the Lisp special variable holding it (stdin, stdout, stderr, errno).")

(define-condition c-runtime-error (error)
  ((message :initarg :message :reader c-error-message)
   (function :initarg :function :initform nil :reader c-error-function)
   (line :initarg :line :initform nil :reader c-error-line)
   (original :initarg :original :initform nil :reader c-error-original))
  (:report (lambda (c s)
             (format s "~A~@[~%  (in C function ~A~]~:[~;, line ~D~]~:[~;)~]"
                     (c-error-message c) (and (c-error-function c) (string (c-error-function c)))
                     (and (c-error-function c) (c-error-line c) (> (c-error-line c) 0)) (c-error-line c)
                     (c-error-function c)))))

(defun %crerror (fmt &rest args)
  "Signal a C-RUNTIME-ERROR in the function and line being executed."
  (error 'c-runtime-error :message (apply #'format nil fmt args) :function *c-function* :line *c-line*))

(defun %cr-undef (name)
  (%crerror "The variable ~A is used before it has been given a value" name))

(defmacro %cchk (form name)
  "FORM's value, which must not be the uninitialised marker."
  (let ((v (if (symbolp form) form (gensym "V"))))
    (if (symbolp form)
        `(if (eq ,v '%cundef) (%cr-undef ,name) ,v)
        `(let ((,v ,form)) (if (eq ,v '%cundef) (%cr-undef ,name) ,v)))))

(defun %cr-check-value (v what)
  (cond ((eq v '%cundef) (%crerror "~A is used before it has been given a value" what))
        ((eq v '%cfreed) (%crerror "~A is in memory that has been freed" what))
        (t v)))

;;; ---- integers and floating values -------------------------------------------------------------------------------

(defun %cr-s8 (x) (if (and (<= -128 x) (<= x 127)) x (- (logand (+ x 128) #xFF) 128)))
(defun %cr-u8 (x) (if (and (<= 0 x) (<= x 255)) x (logand x #xFF)))
(defun %cr-s16 (x) (if (and (<= -32768 x) (<= x 32767)) x (- (logand (+ x 32768) #xFFFF) 32768)))
(defun %cr-u16 (x) (if (and (<= 0 x) (<= x 65535)) x (logand x #xFFFF)))
(defun %cr-s32 (x) (if (and (<= -2147483648 x) (<= x 2147483647)) x (- (logand (+ x 2147483648) #xFFFFFFFF) 2147483648)))
(defun %cr-u32 (x) (if (and (<= 0 x) (<= x 4294967295)) x (logand x #xFFFFFFFF)))
(defun %cr-s64 (x)
  (if (and (<= -9223372036854775808 x) (<= x 9223372036854775807)) x
      (- (logand (+ x 9223372036854775808) #xFFFFFFFFFFFFFFFF) 9223372036854775808)))
(defun %cr-u64 (x) (if (and (<= 0 x) (<= x 18446744073709551615)) x (logand x #xFFFFFFFFFFFFFFFF)))

(defun %cr-div (a b)
  (when (eql b 0) (%crerror "Division by zero: ~D / 0" a))
  (values (truncate a b)))
(defun %cr-rem (a b)
  (when (eql b 0) (%crerror "Division by zero: ~D % 0" a))
  (rem a b))
(defun %cr-fdiv (a b)
  (when (zerop b) (%crerror "Floating-point division by zero: ~A / 0" (float a 1d0)))
  (/ (float a 1d0) b))
(defun %cr-shl (a n bits)
  (unless (and (<= 0 n) (< n bits)) (%crerror "The shift count ~D is out of the range 0..~D" n (- bits 1)))
  (ash a n))
(defun %cr-shr (a n bits)
  (unless (and (<= 0 n) (< n bits)) (%crerror "The shift count ~D is out of the range 0..~D" n (- bits 1)))
  (ash a (- n)))

(defun %cr-ftoi (x lo hi)
  "The float X truncated to an integer, which must be in LO..HI."
  (let ((n (values (truncate x))))
    (when (or (< n lo) (> n hi)) (%crerror "The value ~A is out of the range of the integer type (~D..~D)" x lo hi))
    n))

(defun %cr-f32 (x)
  "The double nearest to X with a 24-bit significand (the precision of float)."
  (let ((x (float x 1d0)))
    (if (zerop x) x
        (multiple-value-bind (m e s) (integer-decode-float x)
          (let* ((len (integer-length m)) (drop (max 0 (- len 24))))
            (* s (float (* (round m (expt 2 drop)) (expt 2 drop)) 1d0) (expt 2d0 e)))))))

;;; ---- descriptions of objects ------------------------------------------------------------------------------------
;;; A description (desc) is :I8 :U8 :I16 :U16 :I32 :U32 :I64 :U64 :BOOL :F32 :F64 :PTR, (:ARRAY n desc), or
;;; (:STRUCT tag size desc...) / (:UNION tag size desc...).

(defun %cr-desc-size (d)
  (cond ((consp d) (case (car d) (:array (* (cadr d) (%cr-desc-size (caddr d)))) (t (caddr d))))
        (t (case d ((:i8 :u8 :bool :raw) 1) ((:i16 :u16) 2) ((:i32 :u32 :f32) 4) (t 8)))))

(defun %cr-make (d zero)
  "A fresh value for an object described by D: uninitialised, or with ZERO, zero."
  (if (consp d)
      (case (car d)
        (:array (let* ((n (cadr d)) (e (caddr d)) (v (make-array (+ n 1))))
                  (if (consp e)
                      (dotimes (i n) (setf (svref v i) (%cr-make e zero)))
                      (let ((x (%cr-make e zero))) (dotimes (i n) (setf (svref v i) x))))
                  (setf (svref v n) (cons :elem e))
                  v))
        (t (let* ((fields (cdddr d)) (v (make-array (+ 1 (length fields)))) (i 1))
             (setf (svref v 0) d)
             (dolist (f fields) (setf (svref v i) (%cr-make f zero)) (setq i (+ i 1)))
             v)))
      (if zero (case d ((:f32 :f64) 0d0) (:ptr nil) (t 0)) '%cundef)))

(defun %cr-make-cell (value d)
  "A container of one element (an addressable variable) holding VALUE."
  (let ((v (make-array 2))) (setf (svref v 0) value (svref v 1) (cons :elem d)) v))

(defun %cr-string-literal (bytes)
  "A char array holding BYTES and a terminating null."
  (let* ((n (length bytes)) (v (make-array (+ n 2))) (i 0))
    (dolist (b bytes) (setf (svref v i) (if (> b 127) (- b 256) b)) (setq i (+ i 1)))
    (setf (svref v n) 0 (svref v (+ n 1)) (cons :elem :i8))
    v))

(defun %cr-desc-slot-p (e) (and (consp e) (keywordp (car e))))

(defun %cr-struct-p (c)
  (let ((e (svref c 0))) (and (consp e) (member (car e) '(:struct :union)))))

(defun %cr-elem-desc (c)
  "The description of the elements of the container C (NIL for a struct)."
  (cond ((symbolp c) (get c '%c-desc :i64))
        (t (let ((last (svref c (- (length c) 1)))) (and (consp last) (eq (car last) :elem) (cdr last))))))

(defun %cr-count (c) (if (symbolp c) 1 (if (%cr-struct-p c) 1 (- (length c) 1))))

(defun %cr-copy (x)
  "A copy of the C value X: arrays and structs are copied (with the arrays and structs inside them)."
  (if (simple-vector-p x)
      (let ((v (copy-seq x)))
        (dotimes (i (length v)) (let ((e (svref v i))) (when (simple-vector-p e) (setf (svref v i) (%cr-copy e)))))
        v)
      x))

(defun %cr-copy-into (dst src)
  "Copy the struct (or array) SRC into DST, keeping the identity of DST and of the aggregates inside it: struct
assignment.  Returns DST."
  (cond ((eq dst src) dst)
        ((not (simple-vector-p src)) (%cr-check-value src "The struct assigned"))
        ((not (simple-vector-p dst)) (%crerror "Assignment to ~S, which is not a struct" dst))
        (t (let ((n (min (length dst) (length src))))
             (dotimes (i n)
               (let ((s (svref src i)) (d (svref dst i)))
                 (cond ((eq d '%cfreed) (%crerror "Assignment to memory that has been freed"))
                       ((and (simple-vector-p s) (simple-vector-p d)) (%cr-copy-into d s))
                       ((%cr-desc-slot-p s) nil)
                       ((simple-vector-p s) (setf (svref dst i) (%cr-copy s)))
                       (t (setf (svref dst i) s)))))
             dst))))

(defun %cr-agg (v what)
  "V, which must be a struct or array (not uninitialised)."
  (if (simple-vector-p v) v (%cr-check-value (if (null v) (%crerror "~A is a null pointer" what) v) what)))

;;; ---- pointers -----------------------------------------------------------------------------------------------

(defun %cr-describe-pointer (p)
  (cond ((null p) "a null pointer")
        ((eq p '%cundef) "an uninitialised pointer")
        ((consp p) (format nil "a pointer to element ~D of ~A" (cdr p) (%cr-describe-container (car p))))
        ((symbolp p) (format nil "a pointer to the function ~A" p))
        (t (format nil "~S" p))))

(defun %cr-describe-container (c)
  (cond ((symbolp c) (format nil "the variable ~A" c))
        ((%cr-struct-p c) (format nil "a struct ~(~A~)" (or (cadr (svref c 0)) "")))
        ((gethash c *c-heap*) (format nil "a block from malloc (~D element~:P)" (- (length c) 1)))
        (t (format nil "an array of ~D" (- (length c) 1)))))

(defun %cr-bad-pointer (p what)
  (cond ((null p) (%crerror "~A through a null pointer" what))
        ((eq p '%cundef) (%crerror "~A through a pointer that has not been given a value" what))
        ((eq p '%cfreed) (%crerror "~A through a pointer in memory that has been freed" what))
        ((symbolp p) (%crerror "~A through a function pointer" what))
        (t (%crerror "~A through ~S, which is not a pointer" what p))))

(defun %cr-out-of-bounds (c i what)
  (cond ((symbolp c) (%crerror "~A beyond the variable ~A (offset ~D)" what c i))
        ((%cr-struct-p c) (%crerror "~A outside the struct ~(~A~)" what (or (cadr (svref c 0)) "")))
        ((gethash c *c-heap*) (%crerror "~A at index ~D, outside the block from malloc (~D element~:P)" what i (- (length c) 1)))
        (t (%crerror "~A at index ~D, outside the array of ~D element~:P" what i (- (length c) 1)))))

(defun %cr-freed-error (c what)
  (declare (ignore c))
  (%crerror "~A in memory that has been freed" what))

(defun %cr-load-at (c i)
  (if (symbolp c)
      (if (eql i 0) (%cr-check-value (symbol-value c) (format nil "The variable ~A" c)) (%cr-out-of-bounds c i "Read"))
      (if (and (fixnump i) (< -1 i (length c)))
          (let ((e (svref c i)))
            (cond ((not (symbolp e)) (if (%cr-desc-slot-p e) (%cr-out-of-bounds c i "Read") e))
                  ((eq e '%cundef) (%crerror "Read of element ~D of ~A, which has not been given a value" i (%cr-describe-container c)))
                  ((eq e '%cfreed) (%cr-freed-error c "Read"))
                  (t e)))
          (%cr-out-of-bounds c i "Read"))))

(defun %cr-load (p)
  "The value P points to (*P)."
  (if (consp p) (%cr-load-at (car p) (cdr p)) (%cr-bad-pointer p "Read")))

(defun %cr-load-record (p)
  "The struct P points to (for P->member)."
  (if (consp p) (%cr-load-at (car p) (cdr p)) (%cr-bad-pointer p "Access to a member")))

(defun %cr-loadi (p k)
  "P[K]."
  (if (consp p) (%cr-load-at (car p) (+ (cdr p) k)) (%cr-bad-pointer p "Read")))

(defun %cr-store-at (c i v)
  (if (symbolp c)
      (if (eql i 0) (setf (symbol-value c) v) (%cr-out-of-bounds c i "Write"))
      (if (and (fixnump i) (< -1 i (length c)))
          (let ((e (svref c i)))
            (cond ((eq e '%cfreed) (%cr-freed-error c "Write"))
                  ((%cr-desc-slot-p e) (%cr-out-of-bounds c i "Write"))
                  (t (setf (svref c i) v))))
          (%cr-out-of-bounds c i "Write"))))

(defun %cr-store (p v) (if (consp p) (%cr-store-at (car p) (cdr p) v) (%cr-bad-pointer p "Write")))
(defun %cr-storei (p k v) (if (consp p) (%cr-store-at (car p) (+ (cdr p) k) v) (%cr-bad-pointer p "Write")))

(defun %cr-aref (a i)
  "Element I of the array A (a container)."
  (if (and (fixnump i) (< -1 i (- (length a) 1)))
      (let ((e (svref a i)))
        (if (symbolp e)
            (cond ((eq e '%cundef) (%crerror "Read of an element (index ~D) of an array that has not been given a value" i))
                  ((eq e '%cfreed) (%cr-freed-error a "Read"))
                  (t e))
            e))
      (%cr-out-of-bounds a i "Read")))

(defun %cr-aref-agg (a i)
  "Element I of the array A, an aggregate (no uninitialised check)."
  (if (and (fixnump i) (< -1 i (- (length a) 1))) (svref a i) (%cr-out-of-bounds a i "Access")))

(defun %cr-aset (a i v)
  (if (and (fixnump i) (< -1 i (- (length a) 1)))
      (if (eq (svref a i) '%cfreed) (%cr-freed-error a "Write") (setf (svref a i) v))
      (%cr-out-of-bounds a i "Write")))

(defun %cr-index-ok (c i)
  "True when I is a valid position for a pointer into C (one past the end included)."
  (cond ((symbolp c) (or (eql i 0) (eql i 1)))
        ((%cr-struct-p c) (< 0 i (+ 1 (length c))))
        (t (<= 0 i (- (length c) 1)))))

(defun %cr-addr (c i)
  "The pointer to element I of the container C (&a[i])."
  (if (%cr-index-ok c i) (cons c i) (%cr-out-of-bounds c i "The address of an element")))

(defun %cr-ptr+ (p n)
  "P + N, N counted in elements."
  (cond ((consp p)
         (if (eql n 0) p
             (let ((c (car p)) (i (+ (cdr p) n)))
               (if (and (not (symbolp c)) (not (%cr-struct-p c)) (<= 0 i) (< i (length c)))
                   (cons c i)
                   (if (%cr-index-ok c i) (cons c i)
                       (%crerror "Pointer arithmetic leaves ~A (index ~D)" (%cr-describe-container c) i))))))
        ((and (null p) (eql n 0)) nil)
        (t (%cr-bad-pointer p "Pointer arithmetic"))))

(defun %cr-ptr- (p q)
  "P - Q in elements; P and Q must point into the same object."
  (cond ((and (consp p) (consp q) (eq (car p) (car q))) (- (cdr p) (cdr q)))
        ((and (null p) (null q)) 0)
        ((and (consp p) (consp q)) (%crerror "Subtraction of pointers into different objects"))
        (t (%cr-bad-pointer (if (consp p) q p) "Pointer subtraction"))))

(defun %cr-ptr= (p q)
  (or (eq p q) (and (consp p) (consp q) (eq (car p) (car q)) (eql (cdr p) (cdr q)))))

(defun %cr-ptr-compare (p q)
  "-1, 0 or 1 comparing the pointers P and Q into the same object."
  (cond ((and (consp p) (consp q) (eq (car p) (car q)))
         (let ((a (cdr p)) (b (cdr q))) (cond ((< a b) -1) ((> a b) 1) (t 0))))
        ((and (consp p) (consp q)) (%crerror "Comparison of pointers into different objects"))
        ((and (null p) (null q)) 0)
        (t (%cr-bad-pointer (if (consp p) q p) "Pointer comparison"))))

(defun %cr-ptr-true (p)
  "True unless P is the null pointer."
  (cond ((null p) nil) ((eq p 0) nil) ((eq p '%cundef) (%crerror "A pointer is tested before it has been given a value")) (t t)))

(defun %cr-ptr->int (p)
  "An integer standing for the pointer P (a cast from a pointer type to an integer type)."
  (cond ((null p) 0)
        ((consp p)
         (let ((base (or (gethash (car p) *c-addresses*)
                         (setf (gethash (car p) *c-addresses*) (setq *c-next-address* (+ *c-next-address* #x100000))))))
           (+ base (* (cdr p) (%cr-desc-size (or (%cr-elem-desc (car p)) :i64))))))
        ((symbolp p) (or (gethash p *c-addresses*) (setf (gethash p *c-addresses*) (setq *c-next-address* (+ *c-next-address* #x100000)))))
        (t (%cr-check-value p "The pointer converted to an integer"))))

(defun %cr-int->ptr (n)
  (if (eql n 0) nil
      (block found
        (maphash (lambda (c base)
                   (when (and (<= base n) (< n (+ base #x100000)))
                     (return-from found (if (symbolp c) c (cons c (floor (- n base) (%cr-desc-size (or (%cr-elem-desc c) :i64))))))))
                 *c-addresses*)
        (%crerror "The integer ~D does not stand for a pointer" n))))

(defun %cr-fn (f)
  "The function the function pointer F designates."
  (cond ((and f (symbolp f) (not (eq f '%cundef)) (fboundp f)) f)
        ((null f) (%crerror "Call through a null function pointer"))
        ((eq f '%cundef) (%crerror "Call through a function pointer that has not been given a value"))
        ((functionp f) f)
        ((symbolp f) (%crerror "Call of the undefined function ~A" f))
        (t (%crerror "Call through ~A, which is not a function pointer" (%cr-describe-pointer f)))))

(defun %cr-call-undefined (name)
  (%crerror "The function ~A is called but has not been defined" name))

;;; ---- the heap ---------------------------------------------------------------------------------------------------

(defun %cr-raw-p (c) (and (simple-vector-p c) (eq (%cr-elem-desc c) :raw)))

(defun %cr-malloc (n &optional zero)
  "A fresh block of N bytes: a pointer to its first byte (it takes a type when it is first used)."
  (unless (and (integerp n) (>= n 0)) (%crerror "malloc: ~A is not a size" n))
  (when (> n *c-max-malloc*) (setq *c-errno* 12) (return-from %cr-malloc nil))
  (let ((v (make-array (+ n 1) :initial-element (if zero 0 '%cundef))))
    (setf (svref v n) (cons :elem :raw))
    (setf (gethash v *c-heap*) (list :live zero nil nil))
    (cons v 0)))

(defun %cr-retype (p d size)
  "P (a pointer from a conversion of void * to a pointer to objects described by D, of SIZE bytes): when P points
into a block from malloc that has no type yet, the block takes that type."
  (if (and (consp p) (simple-vector-p (car p)) (%cr-raw-p (car p)) (not (member d '(:i8 :u8 :bool))))
      (let* ((raw (car p)) (info (gethash raw *c-heap*)) (nbytes (- (length raw) 1)))
        (when (and info (eq (car info) :freed)) (%cr-freed-error raw "Use of a block"))
        (let ((typed (or (and info (cadddr info))
                         (let ((count (floor nbytes size)))
                           (when (= count 0)
                             (%crerror "The block of ~D byte~:P from malloc is too small for an object of ~D bytes" nbytes size))
                           (let ((v (%cr-make (list :array count d) (and info (cadr info)))))
                             ;; bytes already stored (by memset or memcpy into the untyped block) do not carry over
                             (when info (setf (car (cdddr info)) v))
                             (setf (gethash v *c-heap*) (list :live (and info (cadr info)) raw nil))
                             v)))))
          (unless (equal (%cr-elem-desc typed) d)
            (unless (= (%cr-desc-size (%cr-elem-desc typed)) size)
              (%crerror "A block from malloc used for objects of two sizes")))
          (cons typed (floor (cdr p) size))))
      p))

(defun %cr-heap-info (p what)
  (unless (consp p) (%cr-bad-pointer p what))
  (let ((info (gethash (car p) *c-heap*)))
    (cond ((null info) (%crerror "~A: ~A is not memory from malloc" what (%cr-describe-pointer p)))
          ((eq (car info) :freed) (%crerror "~A: the memory has already been freed" what))
          ((not (eql (cdr p) 0)) (%crerror "~A: ~A is not the start of a block from malloc" what (%cr-describe-pointer p)))
          (t info))))

(defun %cr-mark-freed (c)
  (let ((info (gethash c *c-heap*)))
    (when info (setf (car info) :freed))
    (let ((n (if (%cr-struct-p c) (length c) (- (length c) 1))))
      (loop for i from (if (%cr-struct-p c) 1 0) below n do (setf (svref c i) '%cfreed)))))

(defun %cr-free (p)
  (when p
    (let* ((info (%cr-heap-info p "free")) (raw (caddr info)) (typed (cadddr info)))
      (%cr-mark-freed (car p))
      (when (and raw (gethash raw *c-heap*)) (%cr-mark-freed raw))
      (when (and typed (gethash typed *c-heap*)) (%cr-mark-freed typed))))
  nil)

(defun %cr-realloc (p n)
  (if (null p) (%cr-malloc n)
      (let* ((info (%cr-heap-info p "realloc")) (c (car p)) (typed (cadddr info)) (c (if (and typed (%cr-raw-p c)) typed c))
             (d (%cr-elem-desc c)) (size (%cr-desc-size d)) (count (floor n size)) (old (- (length c) 1)))
        (if (%cr-raw-p c)
            (let ((q (%cr-malloc n)))
              (replace (car q) c :end1 (min n old) :end2 (min n old))
              (%cr-free p)
              q)
            (let ((v (%cr-make (list :array count d) nil)))
              (replace v c :end1 (min count old) :end2 (min count old))
              (setf (gethash v *c-heap*) (list :live nil nil nil))
              (%cr-free (cons c 0))
              (when (and (not (eq c (car p))) (gethash (car p) *c-heap*)) (%cr-mark-freed (car p)))
              (cons v 0))))))

;;; ---- bytes: memset, memcpy and their kin ----------------------------------------------------------------------

(defun %cr-container-of (p what)
  (unless (consp p) (%cr-bad-pointer p what))
  (let ((c (car p)))
    (when (and (simple-vector-p c) (%cr-raw-p c))
      (let ((info (gethash c *c-heap*)))
        (when (and info (cadddr info)) (return-from %cr-container-of (cadddr info)))))
    c))

(defun %cr-elem-size-of (c) (if (symbolp c) (%cr-desc-size (%cr-elem-desc c)) (if (%cr-struct-p c) 1 (%cr-desc-size (%cr-elem-desc c)))))

(defun %cr-count-for (c n what)
  "The number of elements of C that N bytes cover."
  (let ((size (%cr-elem-size-of c)))
    (multiple-value-bind (q r) (floor n size)
      (unless (= r 0) (%crerror "~A: ~D bytes is not a whole number of ~D-byte elements" what n size))
      q)))

(defun %cr-byte-fill-value (d byte)
  "The value of an object described by D whose bytes are all BYTE."
  (if (consp d) nil
      (let ((b (logand byte #xFF)))
        (if (= b 0) (case d ((:f32 :f64) 0d0) (:ptr nil) (t 0))
            (case d
              ((:f32 :f64 :ptr) (%crerror "memset: a ~(~A~) cannot be filled with the byte ~D" (case d (:ptr "pointer") (t "floating value")) b))
              (:bool (if (= b 0) 0 1))
              (t (let* ((size (%cr-desc-size d)) (v 0))
                   (dotimes (i size) (setq v (logior (ash v 8) b)))
                   (if (member d '(:i8 :i16 :i32 :i64 :raw)) (if (logbitp (- (* 8 size) 1) v) (- v (ash 1 (* 8 size))) v) v))))))))

(defun %cr-fill-object (x d byte)
  (cond ((and (consp d) (eq (car d) :array))
         (dotimes (i (cadr d)) (setf (svref x i) (%cr-fill-object (svref x i) (caddr d) byte))) x)
        ((consp d) (let ((i 1)) (dolist (f (cdddr d)) (setf (svref x i) (%cr-fill-object (svref x i) f byte)) (setq i (+ i 1)))) x)
        (t (%cr-byte-fill-value d byte))))

(defun %cr-memset (p byte n)
  (when (> n 0)
    (let* ((c (%cr-container-of p "memset")) (i (if (eq c (car p)) (cdr p) 0)) (d (%cr-elem-desc c)) (count (%cr-count-for c n "memset")))
      (when (%cr-struct-p c)
        (return-from %cr-memset (progn (%cr-fill-object c (svref c 0) byte) p)))
      (unless (%cr-index-ok c (+ i count)) (%cr-out-of-bounds c (+ i count -1) "memset"))
      (dotimes (k count)
        (when (eq (svref c (+ i k)) '%cfreed) (%cr-freed-error c "memset"))
        (setf (svref c (+ i k)) (if (eq d :raw) (logand byte #xFF) (%cr-fill-object (svref c (+ i k)) d byte))))))
  p)

(defun %cr-memmove (dst src n)
  (when (> n 0)
    (let* ((s (%cr-container-of src "memcpy")) (d (if (and (consp dst) (%cr-raw-p (car dst)) (not (%cr-raw-p s)) (not (symbolp s)))
                                                     (car (%cr-retype dst (%cr-elem-desc s) (%cr-elem-size-of s)))
                                                     (%cr-container-of dst "memcpy")))
           (si (if (eq s (car src)) (cdr src) 0)) (di (if (eq d (car dst)) (cdr dst) (floor (cdr dst) (%cr-elem-size-of d))))
           (count (%cr-count-for s n "memcpy")))
      (cond ((or (%cr-struct-p s) (%cr-struct-p d) (symbolp s) (symbolp d))
             (let ((x (%cr-load-at s si))) (if (simple-vector-p x) (%cr-copy-into (%cr-load-at d di) x) (%cr-store-at d di x))))
            (t
             (unless (%cr-index-ok s (+ si count)) (%cr-out-of-bounds s (+ si count -1) "memcpy (source)"))
             (unless (%cr-index-ok d (+ di count)) (%cr-out-of-bounds d (+ di count -1) "memcpy (destination)"))
             (let ((tmp (subseq s si (+ si count))))
               (dotimes (k count)
                 (let ((x (svref tmp k)) (old (svref d (+ di k))))
                   (when (eq old '%cfreed) (%cr-freed-error d "memcpy"))
                   (when (eq x '%cfreed) (%cr-freed-error s "memcpy"))
                   (cond ((and (simple-vector-p x) (simple-vector-p old)) (%cr-copy-into old x))
                         ((simple-vector-p x) (setf (svref d (+ di k)) (%cr-copy x)))
                         (t (setf (svref d (+ di k)) x))))))))))
  dst)

(defun %cr-memcmp (a b n)
  (if (= n 0) 0
      (let* ((ca (%cr-container-of a "memcmp")) (cb (%cr-container-of b "memcmp"))
             (ia (cdr a)) (ib (cdr b)) (count (%cr-count-for ca n "memcmp")))
        (dotimes (k count 0)
          (let ((x (%cr-load-at ca (+ ia k))) (y (%cr-load-at cb (+ ib k))))
            (when (and (realp x) (realp y) (member (%cr-elem-desc ca) '(:i8 :raw)))
              (setq x (logand x #xFF) y (logand y #xFF)))
            (cond ((and (realp x) (realp y)) (cond ((< x y) (return -1)) ((> x y) (return 1))))
                  ((equalp x y) nil)
                  (t (return 1))))))))

;;; ---- strings --------------------------------------------------------------------------------------------------

(defun %cr-string-bytes (p &optional (what "string"))
  "The bytes (0..255) of the null-terminated string P, as a list."
  (unless (consp p) (%cr-bad-pointer p (format nil "Use of a ~A" what)))
  (let ((c (%cr-container-of p what)) (i (cdr p)) (acc nil))
    (when (symbolp c) (%crerror "~A is not a string" (%cr-describe-pointer p)))
    (let ((n (- (length c) 1)))
      (loop
        (when (>= i n) (%crerror "The ~A ~A has no terminating null character" what (%cr-describe-pointer p)))
        (let ((b (svref c i)))
          (cond ((eql b 0) (return (nreverse acc)))
                ((integerp b) (push (logand b #xFF) acc))
                (t (%cr-check-value b (format nil "A character of the ~A" what))
                   (%crerror "The ~A ~A holds ~S, not characters" what (%cr-describe-pointer p) b)))
          (setq i (+ i 1)))))))

(defun %cr-decode-utf8 (bytes)
  "The Lisp string whose UTF-8 encoding is BYTES (a list of bytes); invalid bytes stand for themselves."
  (let ((out (make-string-output-stream)) (bs bytes))
    (loop
      (when (null bs) (return (get-output-stream-string out)))
      (let* ((b (pop bs))
             (need (cond ((< b #x80) 0) ((= (logand b #xE0) #xC0) 1) ((= (logand b #xF0) #xE0) 2) ((= (logand b #xF8) #xF0) 3) (t -1))))
        (if (and (> need 0) (>= (length bs) need) (every (lambda (x) (= (logand x #xC0) #x80)) (subseq bs 0 need)))
            (let ((code (logand b (case need (1 #x1F) (2 #x0F) (t #x07)))))
              (dotimes (k need) (setq code (logior (ash code 6) (logand (pop bs) #x3F))))
              (write-char (code-char code) out))
            (write-char (code-char b) out))))))

(defun %cr-lisp-string (p) (%cr-decode-utf8 (%cr-string-bytes p)))

(defun %cr-lisp->bytes (s)
  (let ((acc nil)) (dotimes (i (length s)) (dolist (b (%cx-utf8-bytes (char-code (char s i)))) (push b acc))) (nreverse acc)))

(defun %cr-make-string (s)
  "A fresh char array holding the Lisp string S (UTF-8) and a null: a char * for C."
  (cons (%cr-string-literal (%cr-lisp->bytes s)) 0))

;;; ---- the Lisp interface ------------------------------------------------------------------------------------------

(defun c-string (string)
  "A C string (a char *) holding the Lisp STRING, for passing to C functions from Lisp."
  (%cr-make-string string))

(defun c-lisp-string (pointer)
  "The Lisp string the C string POINTER (a char *) holds."
  (%cr-lisp-string pointer))

(defun c-array (elements &key (type :int))
  "A C array (a pointer to its first element) holding the Lisp sequence ELEMENTS; TYPE is :INT, :LONG, :DOUBLE or
:CHAR."
  (let* ((d (ecase type (:int :i32) (:long :i64) (:double :f64) (:char :i8))) (n (length elements)) (v (%cr-make (list :array n d) t)))
    (dotimes (i n) (setf (svref v i) (let ((x (elt elements i))) (if (eq d :f64) (float x 1d0) x))))
    (cons v 0)))

(defun c-array-elements (pointer count)
  "A list of the COUNT elements of the C array POINTER points to."
  (loop for i below count collect (%cr-loadi pointer i)))

(defun %cr-null () nil)
