;;;; 00-fth-core.lisp -- the Forth Tool Kit: the machine (cells, memory, stacks), errors, the dictionary, numbers.
;;;;
;;;; The Forth system follows ANS X3.215-1994 (the Core word set and all the optional word sets except the Programming-Tools
;;;; assembler words).  A "world" is an FTH structure: a byte-addressed data space of 32-bit little-endian cells, the data,
;;;; return and floating-point stacks, the dictionary (wordlists of FWORD structures) and the state of the text interpreter.
;;;; An execution token is a small integer, an index into the world's table of words, so it can be stored in data space.
;;;; Colon definitions are compiled into vectors of "threaded code" run by %FTH-RUN (10-fth-inner.lisp).

(in-package :cl)

;;; ---- errors ---------------------------------------------------------------------------------------------------------

(defparameter *forth-throw-messages*
  '((-1 . "ABORT") (-2 . "ABORT\"") (-3 . "stack overflow") (-4 . "stack underflow") (-5 . "return stack overflow")
    (-6 . "return stack underflow") (-7 . "do-loops nested too deeply during execution") (-8 . "dictionary overflow")
    (-9 . "invalid memory address") (-10 . "division by zero") (-11 . "result out of range") (-12 . "argument type mismatch")
    (-13 . "undefined word") (-14 . "interpreting a compile-only word") (-15 . "invalid FORGET")
    (-16 . "attempt to use zero-length string as a name") (-17 . "pictured numeric output string overflow")
    (-18 . "parsed string overflow") (-19 . "definition name too long") (-20 . "write to a read-only location")
    (-21 . "unsupported operation") (-22 . "control structure mismatch") (-23 . "address alignment exception")
    (-24 . "invalid numeric argument") (-25 . "return stack imbalance") (-26 . "loop parameters unavailable")
    (-27 . "invalid recursion") (-28 . "user interrupt") (-29 . "compiler nesting") (-30 . "obsolescent feature")
    (-31 . ">BODY used on non-CREATEd definition") (-32 . "invalid name argument") (-33 . "block read exception")
    (-34 . "block write exception") (-35 . "invalid block number") (-36 . "invalid file position")
    (-37 . "file I/O exception") (-38 . "non-existent file") (-39 . "unexpected end of file")
    (-40 . "invalid BASE for floating point conversion") (-41 . "loss of precision")
    (-42 . "floating-point divide by zero") (-43 . "floating-point result out of range")
    (-44 . "floating-point stack overflow") (-45 . "floating-point stack underflow")
    (-46 . "floating-point invalid argument") (-47 . "compilation word list deleted") (-48 . "invalid POSTPONE")
    (-49 . "search-order overflow") (-50 . "search-order underflow") (-51 . "compilation word list changed")
    (-52 . "control-flow stack overflow") (-53 . "exception stack overflow") (-54 . "floating-point underflow")
    (-55 . "floating-point unidentified fault") (-56 . "QUIT") (-57 . "exception in sending or receiving a character")
    (-58 . "[IF], [ELSE], or [THEN] exception"))
  "The THROW codes of ANS Forth table 9.2 and their meanings.")

(define-condition forth-error (error)
  ((code :initarg :code :initform -1 :reader forth-error-code)
   (text :initarg :text :initform nil :reader forth-error-text)
   (where :initarg :where :initform nil :accessor forth-error-where))
  (:report (lambda (c s) (write-string (forth-error-message c) s))))

(defun forth-throw-message (code)
  "The text for the THROW code CODE."
  (let ((m (cdr (assoc code *forth-throw-messages*))))
    (cond (m m) ((> code 0) (format nil "THROW code ~D" code)) (t (format nil "unknown THROW code ~D" code)))))

(defun forth-error-message (c)
  "The message of the Forth error C: the standard text of its THROW code, the offending name if any, and where."
  (let ((code (forth-error-code c)) (text (forth-error-text c)) (where (forth-error-where c)))
    (format nil "~A~@[: ~A~]~@[ (in ~A line ~D)~]"
            (if (and (eql code -2) text) text (forth-throw-message code))
            (if (eql code -2) nil text) (car where) (cadr where))))

(defun %fth-throw (code &optional text)
  "Signal the Forth exception CODE (with TEXT, the offending name or message)."
  (error 'forth-error :code code :text text))

;;; ---- the world ----------------------------------------------------------------------------------------------------------

(defstruct (fwl (:constructor %make-fwl (name)))
  "A Forth wordlist."
  name (table (make-hash-table :test 'equal)) (words nil) (id 0))

(defstruct (fword (:constructor %make-fword))
  "A Forth word (a dictionary entry)."
  name key (xt 0) fn code kind immediate compile-only body does op value prev wl (serial 0) noname (here0 0))

(defstruct (ffile (:constructor %make-ffile))
  "An open Forth file: the whole contents in memory, written back by FLUSH-FILE and CLOSE-FILE."
  path (data nil) (size 0) (pos 0) (mode :ro) (bin nil) (dirty nil) (open t))

(defstruct (fth (:constructor %make-fth))
  "A Forth world."
  (mem nil) (msize 0) (here 0) (heap-base 0) (heap-free nil) (heap-used nil)
  (ds nil) (sp 0) (rs nil) (rsp 0) (fs nil) (fsp 0)
  (xts nil) (nxt 1)
  (forth-wl nil) (root-wl nil) (current nil) (order nil) (all-wls nil)
  (last nil) (serial 0)
  (cbuf nil) (cword nil) (clocals nil) (cleaves nil) (cmain nil) (cdoes nil)
  (src-addr 0) (src-len 0) (src-id 0) (src-name nil) (src-line 0) (line-depth 0)
  (files nil) (nfiles 1) (blocks nil) (bufs nil) (buf-next 0) (block-file nil)
  (precision 15) (included nil) (eof nil) (lines-read 0) (seed 12345) (user nil) (sys nil) (scratch nil) (wids nil) (nwl 0))

;;; addresses of the system variables and areas in data space
(defparameter +fth-a-state+ 16)
(defparameter +fth-a-base+ 20)
(defparameter +fth-a-in+ 24)
(defparameter +fth-a-blk+ 28)
(defparameter +fth-a-scr+ 32)
(defparameter +fth-a-span+ 36)
(defparameter +fth-a-ntib+ 40)
(defparameter +fth-a-hold+ 1024 "The pictured numeric output buffer: 128 bytes from here.")
(defparameter +fth-hold-size+ 128)
(defparameter +fth-a-pad+ 2048 "PAD: 256 bytes.")
(defparameter +fth-a-word+ 2304 "The buffer WORD returns its counted string in: 320 bytes.")
(defparameter +fth-a-squote+ 4096 "Two 1024-byte buffers for S\" in interpretation state.")
(defparameter +fth-a-tib+ 8192 "The terminal input buffer: 2048 bytes.")
(defparameter +fth-a-lines+ 12288 "Line buffers for nested files: 32 of 2048 bytes.")
(defparameter +fth-line-size+ 2048)
(defparameter +fth-max-depth+ 32)
(defparameter +fth-a-blocks+ 81920 "Four 1024-byte block buffers.")
(defparameter +fth-a-dict+ 90112 "The start of the dictionary's data space.")

(defparameter *forth-memory-size* 1048576 "Bytes of data space of a new Forth world (the upper half is the ALLOCATE heap).")
(defparameter *forth-stack-cells* 16384)
(defparameter *forth-return-cells* 8192)

;;; ---- cell arithmetic ----------------------------------------------------------------------------------------------------

(defmacro %fs32 (x) `(%cr-s32 ,x))
(defmacro %fu32 (x) `(%cr-u32 ,x))

(defun %fth-d (lo hi) "The signed 64-bit integer of the double (LO HI)." (+ (%cr-u32 lo) (ash hi 32)))
(defun %fth-ud (lo hi) "The unsigned 64-bit integer of the double (LO HI)." (+ (%cr-u32 lo) (ash (%cr-u32 hi) 32)))

;;; ---- the stacks ---------------------------------------------------------------------------------------------------------

(defmacro %fpush (f v)
  "Push V on the data stack of world F."
  (let ((sp (gensym)) (fv (gensym)) (val (gensym)))
    `(let* ((,fv ,f) (,val ,v) (,sp (fth-sp ,fv)))
       (when (>= ,sp *forth-stack-cells*) (%fth-throw -3))
       (setf (svref (fth-ds ,fv) ,sp) ,val)
       (setf (fth-sp ,fv) (+ ,sp 1)))))

(defmacro %fpop (f)
  "Pop the data stack of world F."
  (let ((sp (gensym)) (fv (gensym)))
    `(let* ((,fv ,f) (,sp (fth-sp ,fv)))
       (when (<= ,sp 0) (%fth-throw -4))
       (setf (fth-sp ,fv) (- ,sp 1))
       (svref (fth-ds ,fv) (- ,sp 1)))))

(defmacro %ftop (f)
  "The top of the data stack of world F."
  (let ((fv (gensym)))
    `(let ((,fv ,f)) (when (<= (fth-sp ,fv) 0) (%fth-throw -4)) (svref (fth-ds ,fv) (- (fth-sp ,fv) 1)))))

(defmacro %fpush-d (f d)
  "Push the double-cell integer D (signed or unsigned 64 bits) on the data stack."
  (let ((v (gensym)) (fv (gensym)))
    `(let ((,v ,d) (,fv ,f)) (%fpush ,fv (%cr-s32 ,v)) (%fpush ,fv (%cr-s32 (ash ,v -32))))))

(defun %fpop-d (f)
  "Pop a signed double from the data stack as an integer."
  (let* ((hi (%fpop f)) (lo (%fpop f))) (%fth-d lo hi)))

(defun %fpop-ud (f)
  "Pop an unsigned double from the data stack as an integer."
  (let* ((hi (%fpop f)) (lo (%fpop f))) (%fth-ud lo hi)))

(defmacro %rpush (f v)
  (let ((sp (gensym)) (fv (gensym)) (val (gensym)))
    `(let* ((,fv ,f) (,val ,v) (,sp (fth-rsp ,fv)))
       (when (>= ,sp *forth-return-cells*) (%fth-throw -5))
       (setf (svref (fth-rs ,fv) ,sp) ,val)
       (setf (fth-rsp ,fv) (+ ,sp 1)))))

(defmacro %rpop (f)
  (let ((sp (gensym)) (fv (gensym)))
    `(let* ((,fv ,f) (,sp (fth-rsp ,fv)))
       (when (<= ,sp 0) (%fth-throw -6))
       (setf (fth-rsp ,fv) (- ,sp 1))
       (svref (fth-rs ,fv) (- ,sp 1)))))

(defmacro %fpush-f (f v)
  (let ((sp (gensym)) (fv (gensym)) (val (gensym)))
    `(let* ((,fv ,f) (,val ,v) (,sp (fth-fsp ,fv)))
       (when (>= ,sp 256) (%fth-throw -44))
       (setf (svref (fth-fs ,fv) ,sp) ,val)
       (setf (fth-fsp ,fv) (+ ,sp 1)))))

(defmacro %fpop-f (f)
  (let ((sp (gensym)) (fv (gensym)))
    `(let* ((,fv ,f) (,sp (fth-fsp ,fv)))
       (when (<= ,sp 0) (%fth-throw -45))
       (setf (fth-fsp ,fv) (- ,sp 1))
       (svref (fth-fs ,fv) (- ,sp 1)))))

;;; ---- data space -----------------------------------------------------------------------------------------------------------

(defun %fth-check (f a n)
  "Signal -9 unless the N bytes at A lie in data space."
  (when (or (< a 0) (< n 0) (> (+ a n) (fth-msize f))) (%fth-throw -9)))

(defun %fth-cell@ (f a)
  "The signed cell at address A."
  (when (or (< a 0) (> (+ a 4) (fth-msize f))) (%fth-throw -9))
  (let ((m (fth-mem f)))
    (%cr-s32 (+ (aref m a) (ash (aref m (+ a 1)) 8) (ash (aref m (+ a 2)) 16) (ash (aref m (+ a 3)) 24)))))

(defun %fth-cell! (f a v)
  "Store the cell V (any integer, wrapped to 32 bits) at address A."
  (when (or (< a 0) (> (+ a 4) (fth-msize f))) (%fth-throw -9))
  (let ((m (fth-mem f)) (u (%cr-u32 v)))
    (setf (aref m a) (logand u 255) (aref m (+ a 1)) (logand (ash u -8) 255)
          (aref m (+ a 2)) (logand (ash u -16) 255) (aref m (+ a 3)) (ash u -24))
    v))

(defun %fth-byte@ (f a)
  (when (or (< a 0) (>= a (fth-msize f))) (%fth-throw -9))
  (aref (fth-mem f) a))

(defun %fth-byte! (f a v)
  (when (or (< a 0) (>= a (fth-msize f))) (%fth-throw -9))
  (setf (aref (fth-mem f) a) (logand v 255)))

(defun %fth-string (f a n)
  "The N bytes at address A as a Lisp string."
  (%fth-check f a n)
  (let ((s (make-string n)) (m (fth-mem f)))
    (dotimes (i n s) (setf (char s i) (code-char (aref m (+ a i)))))))

(defun %fth-put-string (f a s)
  "Store the Lisp string S at address A."
  (%fth-check f a (length s))
  (let ((m (fth-mem f)))
    (dotimes (i (length s)) (setf (aref m (+ a i)) (logand (char-code (char s i)) 255)))
    (length s)))

(defun %fth-state (f) (%fth-cell@ f +fth-a-state+))
(defun %fth-base (f) (%fth-cell@ f +fth-a-base+))
(defun %fth-in (f) (%fth-cell@ f +fth-a-in+))
(defun %fth-set-in (f v) (%fth-cell! f +fth-a-in+ v))

(defun %fth-allot (f n)
  "Reserve N bytes of data space (N may be negative); the address of the first."
  (let ((h (fth-here f)))
    (when (or (< (+ h n) +fth-a-dict+) (> (+ h n) (fth-heap-base f))) (%fth-throw -8))
    (setf (fth-here f) (+ h n))
    h))

(defun %fth-align (f)
  (setf (fth-here f) (* 4 (ceiling (fth-here f) 4))))

(defun %fth-comma (f v) (%fth-align-quiet f) (%fth-cell! f (%fth-allot f 4) v))
(defun %fth-align-quiet (f) (when (/= (mod (fth-here f) 4) 0) (%fth-align f)))

;;; ---- numbers and their text -----------------------------------------------------------------------------------------------

(defun %fth-digit-char (d) (char "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" d))

(defun %fth-int-string (n base)
  "The digits of the integer N in BASE (2..36), with a leading minus sign when negative."
  (if (zerop n) "0"
      (let ((neg (< n 0)) (n (abs n)) (acc nil))
        (loop (when (zerop n) (return))
              (multiple-value-bind (q r) (floor n base) (push (%fth-digit-char r) acc) (setq n q)))
        (when neg (push #\- acc))
        (coerce acc 'string))))

(defun %fth-digit-value (c base)
  "The value of the digit character C in BASE, or NIL."
  (let* ((code (char-code c))
         (v (cond ((and (>= code 48) (<= code 57)) (- code 48))
                  ((and (>= code 97) (<= code 122)) (+ 10 (- code 97)))
                  ((and (>= code 65) (<= code 90)) (+ 10 (- code 65)))
                  (t nil))))
    (and v (< v base) v)))

(defun %fth-parse-integer (s base)
  "Parse S (no sign handling beyond a leading minus) as an integer in BASE: (values n ok double-p).  A trailing
point makes a double-cell number."
  (let* ((n (length s)) (i 0) (neg nil) (dbl nil))
    (when (and (> n 0) (char= (char s 0) #\-)) (setq neg t i 1))
    (when (and (> n i) (char= (char s (- n 1)) #\.)) (setq dbl t n (- n 1)))
    (when (<= n i) (return-from %fth-parse-integer (values 0 nil nil)))
    (let ((v 0))
      (loop (when (>= i n) (return))
            (let ((d (%fth-digit-value (char s i) base)))
              (unless d (return-from %fth-parse-integer (values 0 nil nil)))
              (setq v (+ (* v base) d)) (setq i (+ i 1))))
      (values (if neg (- v) v) t dbl))))

;;; ---- floating point: IEEE bits, parsing, REPRESENT ------------------------------------------------------------------------------

(defun %fth-ieee-encode (x mbits ebits)
  "The IEEE-754 bit pattern (an unsigned integer) of the number X with MBITS fraction bits and EBITS exponent bits."
  (let* ((bias (- (ash 1 (- ebits 1)) 1)) (emax (- (ash 1 ebits) 1))
         (neg (or (< x 0) (and (floatp x) (zerop x) (minusp (float-sign x)))))
         (r (rational (abs x))))
    (when (zerop r) (return-from %fth-ieee-encode (if neg (ash 1 (+ mbits ebits)) 0)))
    (let* ((e (- (integer-length (numerator r)) (integer-length (denominator r)))))
      ;; e is within one of floor(log2 r); fix it
      (loop (when (>= r (expt 2 e)) (return)) (setq e (- e 1)))
      (loop (when (< r (expt 2 (+ e 1))) (return)) (setq e (+ e 1)))
      (let ((biased (+ e bias)))
        (if (<= biased 0)
            (let ((m (round (/ r (expt 2 (- 1 bias mbits))))))
              (logior (if neg (ash 1 (+ mbits ebits)) 0) m))
            (let ((m (round (/ r (expt 2 (- e mbits))))))
              (when (>= m (ash 1 (+ mbits 1))) (setq m (ash m -1) e (+ e 1) biased (+ biased 1)))
              (when (>= biased emax) (%fth-throw -43))
              (logior (if neg (ash 1 (+ mbits ebits)) 0) (ash biased mbits) (- m (ash 1 mbits)))))))))

(defun %fth-ieee-decode (bits mbits ebits)
  "The double-float with the IEEE-754 bit pattern BITS."
  (let* ((bias (- (ash 1 (- ebits 1)) 1)) (emax (- (ash 1 ebits) 1))
         (neg (logbitp (+ mbits ebits) bits))
         (e (logand (ash bits (- mbits)) emax)) (m (logand bits (- (ash 1 mbits) 1))))
    (when (= e emax) (%fth-throw -46))
    (let ((r (if (zerop e) (* m (expt 2 (- 1 bias mbits))) (* (+ m (ash 1 mbits)) (expt 2 (- e bias mbits))))))
      (let ((x (float r 1d0))) (if neg (- x) x)))))

(defun %fth-f64@ (f a)
  "The double-float stored at address A (little-endian IEEE-754 binary64)."
  (%fth-check f a 8)
  (let* ((m (fth-mem f))
         (lo (+ (aref m a) (ash (aref m (+ a 1)) 8) (ash (aref m (+ a 2)) 16) (ash (aref m (+ a 3)) 24)))
         (hi (+ (aref m (+ a 4)) (ash (aref m (+ a 5)) 8) (ash (aref m (+ a 6)) 16) (ash (aref m (+ a 7)) 24)))
         (e (logand (ash hi -20) 2047)))
    (if (and (> e 0) (< e 2047))
        ;; a normal number: the significand with its hidden bit, scaled exactly
        (let ((x (scale-float (float (+ (ash (logior (logand hi #xFFFFF) #x100000) 32) lo) 1d0) (- e 1075))))
          (if (logbitp 31 hi) (- x) x))
        (%fth-ieee-decode (+ lo (ash hi 32)) 52 11))))

(defun %fth-f64! (f a x)
  "Store the double-float X at address A."
  (%fth-check f a 8)
  (let ((bits (if (and (floatp x) (/= x 0d0) (< (abs x) 1.7976931348623157d308) (>= (abs x) 2.2250738585072014d-308))
                  (multiple-value-bind (mant ex sign) (integer-decode-float x)
                    ;; mant has 53 bits for a normal double
                    (logior (if (< sign 0) (ash 1 63) 0) (ash (+ ex 1075) 52) (logand mant #xFFFFFFFFFFFFF)))
                  (%fth-ieee-encode x 52 11)))
        (m (fth-mem f)))
    (dotimes (i 8) (setf (aref m (+ a i)) (logand (ash bits (* -8 i)) 255)))))

(defun %fth-f32@ (f a)
  (%fth-check f a 4)
  (let ((m (fth-mem f)) (b 0)) (dotimes (i 4) (setq b (+ b (ash (aref m (+ a i)) (* 8 i))))) (%fth-ieee-decode b 23 8)))
(defun %fth-f32! (f a x)
  (%fth-check f a 4)
  (let ((m (fth-mem f)) (b (%fth-ieee-encode x 23 8))) (dotimes (i 4) (setf (aref m (+ a i)) (logand (ash b (* -8 i)) 255)))))

(defun %fth-parse-float (s)
  "Parse the floating-point number S ([sign] digits [. digits] [E [sign] digits]) in base ten: a double-float or NIL.
A string with no exponent letter is not accepted here (it is an integer), but the exponent digits may be absent."
  (let* ((n (length s)) (i 0) (neg nil) (mant 0) (scale 0) (digits 0) (ex 0))
    (when (and (< i n) (member (char s i) '(#\+ #\-))) (setq neg (char= (char s i) #\-)) (setq i (+ i 1)))
    (loop (when (or (>= i n) (not (digit-char-p (char s i)))) (return))
          (setq mant (+ (* mant 10) (digit-char-p (char s i))) digits (+ digits 1) i (+ i 1)))
    (when (and (< i n) (char= (char s i) #\.))
      (setq i (+ i 1))
      (loop (when (or (>= i n) (not (digit-char-p (char s i)))) (return))
            (setq mant (+ (* mant 10) (digit-char-p (char s i))) digits (+ digits 1) scale (+ scale 1) i (+ i 1))))
    (when (zerop digits) (return-from %fth-parse-float nil))
    (unless (and (< i n) (member (char s i) '(#\e #\E))) (return-from %fth-parse-float nil))
    (setq i (+ i 1))
    (let ((eneg nil) (edigits 0))
      (when (and (< i n) (member (char s i) '(#\+ #\-))) (setq eneg (char= (char s i) #\-)) (setq i (+ i 1)))
      (loop (when (or (>= i n) (not (digit-char-p (char s i)))) (return))
            (setq ex (+ (* ex 10) (digit-char-p (char s i))) edigits (+ edigits 1) i (+ i 1)))
      (when eneg (setq ex (- ex))))
    (when (< i n) (return-from %fth-parse-float nil))
    (let ((e10 (- ex scale)))
      (when (> (abs e10) 400) (return-from %fth-parse-float (if (or (zerop mant) (< e10 0)) (if neg -0d0 0d0) nil)))
      (let ((x (float (* mant (expt 10 e10)) 1d0))) (if neg (- x) x)))))

(defun %fth-represent (x n)
  "The N leading decimal digits of |X|, correctly rounded: (values digit-string exponent), where X = 0.DIGITS * 10^EXPONENT."
  (let ((r (rational (abs x))))
    (if (zerop r) (values (make-string n :initial-element #\0) 0)
        (let ((e (+ 1 (floor (log (float r 1d0) 10)))))
          (loop (when (< r (expt 10 e)) (return)) (setq e (+ e 1)))
          (loop (when (>= r (expt 10 (- e 1))) (return)) (setq e (- e 1)))
          (let ((d (floor (+ (* r (expt 10 (- n e))) 1/2))))
            (when (>= d (expt 10 n)) (setq d (floor d 10) e (+ e 1)))
            (values (let ((s (%fth-int-string d 10))) (if (< (length s) n) (%string-concat (make-string (- n (length s)) :initial-element #\0) s) s)) e))))))

(defun %fth-float-digits-string (x ndigits)
  "Digits and exponent of X for display: trailing zeros removed (at least one digit left)."
  (multiple-value-bind (ds e) (%fth-represent x ndigits)
    (let ((end (length ds))) (loop (when (or (<= end 1) (char/= (char ds (- end 1)) #\0)) (return)) (setq end (- end 1)))
      (values (subseq ds 0 end) e))))

(defun %fth-float-fixed (x prec)
  "X in fixed-point notation with up to PREC significant digits, as F. shows it."
  (if (zerop x) "0."
      (multiple-value-bind (ds e) (%fth-float-digits-string x prec)
        (let ((sign (if (< x 0) "-" "")) (n (length ds)))
          (cond ((<= e 0) (%string-concat sign "0." (make-string (- e) :initial-element #\0) ds))
                ((>= e n) (%string-concat sign ds (make-string (- e n) :initial-element #\0) "."))
                (t (%string-concat sign (subseq ds 0 e) "." (subseq ds e))))))))

(defun %fth-float-sci (x prec)
  "X in scientific notation, d.dddE[-]n, as FS. shows it."
  (if (zerop x) "0.E0"
      (multiple-value-bind (ds e) (%fth-float-digits-string x prec)
        (format nil "~A~A.~AE~D" (if (< x 0) "-" "") (subseq ds 0 1) (subseq ds 1) (- e 1)))))

(defun %fth-float-eng (x prec)
  "X in engineering notation (the exponent a multiple of three), as FE. shows it."
  (if (zerop x) "0.E0"
      (multiple-value-bind (ds e) (%fth-float-digits-string x prec)
        (let* ((e1 (- e 1)) (e3 (* 3 (floor e1 3))) (lead (+ 1 (- e1 e3))) (ds (if (< (length ds) lead) (%string-concat ds (make-string (- lead (length ds)) :initial-element #\0)) ds)))
          (format nil "~A~A.~AE~D" (if (< x 0) "-" "") (subseq ds 0 lead) (subseq ds lead) e3)))))

;;; ---- the dictionary -------------------------------------------------------------------------------------------------------

(defun %fth-key (name) (string-upcase name))

(defun %fth-new-xt (f w)
  "Give the word W the next execution token."
  (let ((xts (fth-xts f)) (n (fth-nxt f)))
    (when (>= n (length xts))
      (let ((new (make-array (* 2 (length xts)) :initial-element nil))) (replace new xts) (setf (fth-xts f) new xts new)))
    (setf (svref xts n) w (fword-xt w) n (fth-nxt f) (+ n 1))
    w))

(defun %fth-make-word (f name kind fn &key immediate compile-only body value op)
  "A new word (not yet in any wordlist)."
  (let ((w (%make-fword :name name :key (and name (%fth-key name)) :kind kind :fn fn :immediate immediate :compile-only compile-only
                        :body body :value value :op op :noname (null name))))
    (%fth-new-xt f w)
    (setf (fword-serial w) (setf (fth-serial f) (+ (fth-serial f) 1)) (fword-here0 w) (fth-here f))
    w))

(defun %fth-link (f w &optional (wl (fth-current f)))
  "Make W findable in the wordlist WL (shadowing an older word of the same name)."
  (unless (fword-noname w)
    (setf (fword-prev w) (gethash (fword-key w) (fwl-table wl)))
    (setf (gethash (fword-key w) (fwl-table wl)) w)
    (push w (fwl-words wl))
    (setf (fword-wl w) wl))
  w)

(defun %fth-unlink (w)
  "Remove W from its wordlist (restoring the word it shadowed)."
  (let ((wl (fword-wl w)))
    (when wl
      (when (eq (gethash (fword-key w) (fwl-table wl)) w)
        (if (fword-prev w) (setf (gethash (fword-key w) (fwl-table wl)) (fword-prev w)) (remhash (fword-key w) (fwl-table wl))))
      (setf (fwl-words wl) (remove w (fwl-words wl) :test #'eq))
      (setf (fword-wl w) nil))))

(defun %fth-sysword (f name)
  "The primitive word NAME of world F, whatever has been defined since under that name."
  (or (gethash (%fth-key name) (fth-sys f)) (error "no Forth primitive ~A" name)))

(defun %fth-find-in (wl name)
  (gethash (%fth-key name) (fwl-table wl)))

(defun %fth-find (f name)
  "The word NAME found by searching the search order, or NIL."
  (let ((key (%fth-key name)))
    (dolist (wl (fth-order f) nil)
      (let ((w (gethash key (fwl-table wl)))) (when w (return w))))))

(defun %fth-xt-word (f xt)
  "The word with execution token XT."
  (if (and (integerp xt) (>= xt 1) (< xt (fth-nxt f)))
      (svref (fth-xts f) xt)
      (%fth-throw -9 (format nil "invalid execution token ~A" xt))))

(defun %fth-make-wordlist (f &optional name)
  (let ((wl (%make-fwl name)))
    (setf (fwl-id wl) (setf (fth-nwl f) (+ (fth-nwl f) 1)))
    (unless (fth-wids f) (setf (fth-wids f) (make-hash-table)))
    (setf (gethash (fwl-id wl) (fth-wids f)) wl)
    (push wl (fth-all-wls f))
    wl))

;;; ---- primitives registry ------------------------------------------------------------------------------------------------------------

(defvar *fth-prims* nil "The primitive words: a list of (name fn opts), newest first.")

(defun %fth-register (name fn opts)
  (let ((cell (assoc name *fth-prims* :test #'string=)))
    (if cell (setf (cadr cell) fn (caddr cell) opts) (push (list name fn opts) *fth-prims*)))
  name)

(defun %fth-opt (opts key)
  (let ((p (member key opts))) (and p (cadr p))))

(defmacro fdef (spec (&rest ins) &body body)
  "Define the Forth primitive SPEC, a name string or (name option ...) with the options :IMM, :CO (compile only) and
(:OP n).  INS name the data-stack items consumed (deepest first); the body pushes its results itself with %FPUSH.
The world is F."
  (let* ((spec (if (consp spec) spec (list spec))) (name (car spec)) (opts (cdr spec)) (n (length ins))
         (sp (gensym "SP")) (ds (gensym "DS")))
    `(%fth-register ,name
                    (lambda (f) (declare (ignorable f))
                      ,@(if (> n 0)
                            `((let* ((,sp (fth-sp f)) (,ds (fth-ds f)))
                                (when (< ,sp ,n) (%fth-throw -4))
                                (let* (,@(loop for v in ins for i from 0 collect `(,v (svref ,ds (- ,sp ,(- n i))))))
                                  (setf (fth-sp f) (- ,sp ,n))
                                  ,@body)))
                            body))
                    ',opts)))
