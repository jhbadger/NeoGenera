;;;; 00-gb-assembler.lisp -- the Game Boy Tool Kit: the SM83 assembler and the linker.
;;;;
;;;; The Tool Kit writes Game Boy ROMs.  A game is written in a small statically typed Lisp (20-gb-compiler.lisp) or in
;;;; assembly, and WRITE-ROM turns it into a cartridge image for any emulator or flash cartridge.  Everything Lisp can do is
;;;; available while the game is being built (macros, tables computed by Lisp code); nothing of Lisp's run time is in the ROM.
;;;;
;;;; An instruction is a list with keywords for mnemonics and registers: (:ld :a (:hl)), (:ld (:mem EXPR) :a), (:add 5),
;;;; (:jp :nz EXPR), (:bit 7 :h).  The compiler makes keywords of all the symbols in a game's source, so games are written
;;;; without the colons and in any package.  An expression EXPR is an integer, a label (a string), (:+ a b), (:- a b), (:lo e),
;;;; (:hi e) or (:frame routine offset), the address of a routine's variable.  (:label NAME) marks a place.  (:jmp cc label)
;;;; is a jump assembled as JR when it reaches and as JP when not; (:db e...) and (:dw e...) are data.
;;;;
;;;; See docs/design/gameboy.md and `:doc gameboy-manual`.

(in-package :cl)

(defpackage :gameboy
  (:nicknames :gb)
  (:use :common-lisp)
  (:export #:defgame #:defconst #:defram #:defdata #:deftiles #:defmap #:defroutine #:defcode #:defgbmacro #:defpool #:deftexts #:defsave #:defpalette #:color-bytes
           #:build-rom #:write-rom #:rom-listing #:play-rom #:*emulator* #:game-constant #:design-tiles #:gb-error #:gb-error-message))

(defpackage :gb-user (:use :common-lisp :gameboy))

(in-package :gameboy)

;;; ---- errors ----------------------------------------------------------------------------------------------------------------

(defvar *%context* nil "What is being compiled (a string), for error messages.")

(define-condition gb-error (error)
  ((message :initarg :message :reader gb-error-message) (context :initarg :context :initform nil :reader gb-error-context))
  (:report (lambda (c s) (format s "~@[In ~A: ~]~A" (gb-error-context c) (gb-error-message c)))))

(defun %fail (control &rest args)
  (error 'gb-error :message (apply #'format nil control args) :context *%context*))

;;; ---- expressions -----------------------------------------------------------------------------------------------------------

(defvar *%symbols* nil "Label (a string) -> address, while linking.")
(defvar *%frames* nil "Routine name -> address of its frame, while linking.")
(defvar *%banks* nil "Label -> the ROM bank of a table or routine that has been moved out of the first 32 KB, while linking.")

(defun %expr-value (e)
  "The value of the expression E, or NIL if it mentions a label with no address yet."
  (cond ((integerp e) e)
        ((stringp e) (gethash e *%symbols*))
        ((consp e)
         (case (car e)
           (:frame (let ((base (gethash (cadr e) *%frames*))) (and base (+ base (caddr e)))))
           (:lo (let ((v (%expr-value (cadr e)))) (and v (logand v 255))))
           (:hi (let ((v (%expr-value (cadr e)))) (and v (logand (ash v -8) 255))))
           (:bank (if *%banks* (gethash (cadr e) *%banks* 1) 1))
           ((:+ :-) (let ((a (%expr-value (cadr e))) (b (%expr-value (caddr e))))
                      (and a b (if (eq (car e) :+) (+ a b) (- a b)))))
           (t (%fail "~S is not an operand" e))))
        (t (%fail "~S is not an operand" e))))

(defun %expr+ (e n)
  "The expression E + N."
  (cond ((eql n 0) e)
        ((integerp e) (+ e n))
        ((and (consp e) (eq (car e) :frame)) (list :frame (cadr e) (+ (caddr e) n)))
        ((and (consp e) (eq (car e) :+) (integerp (caddr e))) (%expr+ (cadr e) (+ (caddr e) n)))
        (t (list :+ e n))))

(defun %high-p (e)
  "Is the address E known to be in the page FF00, which LDH reaches?  Only RAM has addresses while code is being measured."
  (let ((v (%expr-value e))) (and v (>= v #xFF00) (<= v #xFFFF))))

;;; ---- encoding --------------------------------------------------------------------------------------------------------------

(defun %r8 (x) (if (equal x '(:hl)) 6 (and x (position x '(:b :c :d :e :h :l :none :a)))))
(defun %r16 (x) (and x (position x '(:bc :de :hl :sp))))
(defun %r16-stack (x) (and x (position x '(:bc :de :hl :af))))
(defun %cc (x) (and x (position x '(:nz :z :nc :c))))
(defun %mem-p (x) (and (consp x) (eq (car x) :mem)))
(defun %expr-p (x)
  (or (integerp x) (stringp x) (and (consp x) (member (car x) '(:+ :- :lo :hi :bank :frame)) t)))

(defparameter *%plain-opcodes*
  '((:nop 0) (:halt #x76) (:stop #x10 0) (:di #xF3) (:ei #xFB) (:daa #x27) (:cpl #x2F) (:scf #x37) (:ccf #x3F)
    (:rlca 7) (:rrca #xF) (:rla #x17) (:rra #x1F) (:reti #xD9)))
(defparameter *%alu* '(:add :adc :sub :sbc :and :xor :or :cp))
(defparameter *%shifts* '(:rlc :rrc :rl :rr :sla :sra :swap :srl))

(defun %encode-ld (dst src)
  (let ((d (%r8 dst)) (s (%r8 src)))
    (cond ((and d s) (and (not (and (= d 6) (= s 6))) (list (+ #x40 (* 8 d) s))))
          ((and (eq dst :a) (consp src) (assoc (car src) '((:bc . 10) (:de . 26) (:hl+ . 42) (:hl- . 58) (:c . 242))))
           (list (cdr (assoc (car src) '((:bc . 10) (:de . 26) (:hl+ . 42) (:hl- . 58) (:c . 242))))))
          ((and (eq src :a) (consp dst) (assoc (car dst) '((:bc . 2) (:de . 18) (:hl+ . 34) (:hl- . 50) (:c . 226))))
           (list (cdr (assoc (car dst) '((:bc . 2) (:de . 18) (:hl+ . 34) (:hl- . 50) (:c . 226))))))
          ((and (eq dst :a) (%mem-p src))
           (if (%high-p (cadr src)) (list #xF0 (list :b8 (list :lo (cadr src)))) (list #xFA (list :b16 (cadr src)))))
          ((and (eq src :a) (%mem-p dst))
           (if (%high-p (cadr dst)) (list #xE0 (list :b8 (list :lo (cadr dst)))) (list #xEA (list :b16 (cadr dst)))))
          ((and (eq src :sp) (%mem-p dst)) (list 8 (list :b16 (cadr dst))))
          ((and (eq dst :sp) (eq src :hl)) (list #xF9))
          ((and (%r16 dst) (%expr-p src)) (list (+ 1 (* 16 (%r16 dst))) (list :b16 src)))
          ((and d (%expr-p src)) (list (+ 6 (* 8 d)) (list :b8 src))))))

(defun %encode-jump (args plain conditional)
  "JP, JR, CALL: (op target) or (op cc target)."
  (let ((kind (if (= plain #x18) :rel :b16)))
    (cond ((and (null (cdr args)) (%expr-p (car args))) (list plain (list kind (car args))))
          ((and (%cc (car args)) (%expr-p (cadr args)))
           (list (+ conditional (* 8 (%cc (car args)))) (list kind (cadr args)))))))

(defun %encode-1 (ins long)
  (let* ((op (car ins)) (args (cdr ins)) (a (car args)) (b (cadr args)))
    (cond
      ((assoc op *%plain-opcodes*) (and (null args) (cdr (assoc op *%plain-opcodes*))))
      ((eq op :ld) (%encode-ld a b))
      ((and (eq op :add) (eq a :hl)) (and (%r16 b) (list (+ 9 (* 16 (%r16 b))))))
      ((and (eq op :add) (eq a :sp)) (list #xE8 (list :b8 b)))
      ((member op *%alu*)
       (let* ((src (if (and (cdr args) (eq a :a)) b a)) (n (position op *%alu*)) (r (%r8 src)))
         (cond (r (list (+ #x80 (* 8 n) r)))
               ((%expr-p src) (list (+ #xC6 (* 8 n)) (list :b8 src))))))
      ((member op '(:inc :dec))
       (let ((k (if (eq op :inc) 0 1)))
         (cond ((%r8 a) (list (+ 4 k (* 8 (%r8 a)))))
               ((%r16 a) (list (+ 3 (* 8 k) (* 16 (%r16 a))))))))
      ((eq op :push) (and (%r16-stack a) (list (+ #xC5 (* 16 (%r16-stack a))))))
      ((eq op :pop) (and (%r16-stack a) (list (+ #xC1 (* 16 (%r16-stack a))))))
      ((eq op :jp) (if (or (eq a :hl) (equal a '(:hl))) (list #xE9) (%encode-jump args #xC3 #xC2)))
      ((eq op :jr) (%encode-jump args #x18 #x20))
      ((eq op :jmp) (let ((l (if a args (cdr args)))) (if long (%encode-jump l #xC3 #xC2) (%encode-jump l #x18 #x20))))
      ((eq op :call) (%encode-jump args #xCD #xC4))
      ((eq op :ret) (cond ((null args) (list #xC9)) ((%cc a) (list (+ #xC0 (* 8 (%cc a)))))))
      ((eq op :rst) (and (integerp a) (= (logand a #x38) a) (list (+ #xC7 a))))
      ((member op *%shifts*) (and (%r8 a) (list #xCB (+ (* 8 (position op *%shifts*)) (%r8 a)))))
      ((member op '(:bit :res :set))
       (and (integerp a) (<= 0 a 7) (%r8 b)
            (list #xCB (+ (* 64 (+ 1 (position op '(:bit :res :set)))) (* 8 a) (%r8 b)))))
      ((eq op :db) (mapcar (lambda (e) (if (integerp e) e (list :b8 e))) args))
      ((eq op :dw) (mapcar (lambda (e) (list :b16 e)) args)))))

(defun %encode (ins &optional long)
  "The bytes of the instruction INS: integers and (:b8 e), (:b16 e), (:rel e) for operands."
  (or (%encode-1 ins long)
      (if (member (car ins) '(:db :dw)) nil (%fail "~(~S~) is not an instruction" ins))))

(defun %encoded-size (code)
  (let ((n 0)) (dolist (b code n) (setq n (+ n (if (and (consp b) (eq (car b) :b16)) 2 1))))))

;;; ---- linking ---------------------------------------------------------------------------------------------------------------

(defun %lay-out (items origin)
  "Give the labels in ITEMS (instructions and (:label name)) addresses from ORIGIN on.  Every :JMP starts as a two-byte JR; those that
do not reach become JP, which can only push others out of reach, so repeating until nothing changes ends.  Returns the address after
the last byte, and for each item its size and whether it is a long jump, as two vectors."
  (let* ((n (length items)) (sizes (make-array n :initial-element 0)) (long (make-array n :initial-element nil)) (jumps nil) (end origin))
    (loop for i in items for k from 0
          do (unless (eq (car i) :label)
               (setf (aref sizes k) (if (eq (car i) :db) (length (cdr i)) (%encoded-size (%encode i))))
               (when (eq (car i) :jmp) (setq jumps t))))
    (loop
      (let ((pc origin) (changed nil))
        (loop for i in items for k from 0
              do (if (eq (car i) :label) (setf (gethash (cadr i) *%symbols*) pc) (setq pc (+ pc (aref sizes k)))))
        (setq end pc pc origin)
        (when jumps
          (loop for i in items for k from 0
                do (setq pc (+ pc (aref sizes k)))
                   (when (and (eq (car i) :jmp) (not (aref long k)))
                     (unless (<= -128 (- (%resolve (caddr i)) pc) 127) (setf (aref long k) t (aref sizes k) 3 changed t)))))
        (unless changed (return))))
    (values end sizes long)))

(defun %store (items origin start sizes long rom)
  "Store the code %LAY-OUT placed from ORIGIN on in the byte vector ROM from START on; returns the list of (address . instruction)."
  (let ((pc origin) (at start) (listing nil))
    (flet ((byte-out (v) (setf (aref rom at) (logand v 255) at (+ at 1))))
      (loop for i in items for k from 0
            do (push (cons pc i) listing)
               (unless (eq (car i) :label)
                 (setq pc (+ pc (aref sizes k)))
                 (dolist (b (%encode i (aref long k)))
                   (cond ((integerp b) (byte-out b))
                         ((eq (car b) :b16) (let ((v (%resolve (cadr b)))) (byte-out v) (byte-out (ash v -8))))
                         (t (let ((v (%resolve (cadr b))))
                              (when (eq (car b) :rel)
                                (setq v (- v pc))
                                (unless (<= -128 v 127) (%fail "~(~S~) does not reach; use JP" i)))
                              (unless (<= -128 v 255) (%fail "~D does not fit in the byte of ~(~S~)" v i))
                              (byte-out v))))))))
    (nreverse listing)))

(defun %link (items origin limit rom &optional too-big)
  "Place ITEMS from ORIGIN on and store the code in the byte vector ROM.  Returns the address after the last byte and the list of
(address . instruction) for a listing.  When the code ends after LIMIT, the result is that of TOO-BIG, a function of the number of
bytes, or an error without one."
  (multiple-value-bind (end sizes long) (%lay-out items origin)
    (cond ((<= end limit) (values end (%store items origin origin sizes long rom)))
          (too-big (funcall too-big (- end limit)))
          (t (%fail "The game is too big: ~D bytes more than the ~D KB cartridge holds" (- end limit) (floor limit 1024))))))

(defun %resolve (e)
  (or (%expr-value e) (%fail "Undefined label in ~(~S~)" e)))

;;; ---- the cartridge header ----------------------------------------------------------------------------------------------------

(defparameter *%logo*
  '(#xCE #xED #x66 #x66 #xCC #x0D #x00 #x0B #x03 #x73 #x00 #x83 #x00 #x0C #x00 #x0D #x00 #x08 #x11 #x1F #x88 #x89 #x00 #x0E
    #xDC #xCC #x6E #xE6 #xDD #xDD #xD9 #x99 #xBB #xBB #x67 #x63 #x6E #x0E #xEC #xCC #xDD #xDC #x99 #x9F #xBB #xB9 #x33 #x3E)
  "The bytes at 0104 that the Game Boy's boot ROM compares with its own; it will not start a cartridge without them.")

(defun %write-header (rom title &optional battery color)
  "Fill in the header at 0104-014F, checksums last.  32 KB without a BATTERY needs no mapper; everything else is an MBC5 cartridge,
with 8 KB of battery-backed memory when BATTERY is true.  COLOR is that of the game."
  (let ((banks (floor (length rom) 16384)))
    (setf (aref rom #x147) (cond (battery #x1B) ((> banks 2) #x19) (t 0))
          (aref rom #x148) (- (integer-length banks) 2)
          (aref rom #x149) (if battery 2 0)))
  (let ((a #x104)) (dolist (b *%logo*) (setf (aref rom a) b a (+ a 1))))
  (dotimes (i (min 15 (length title)))
    (let ((c (char-code (char-upcase (char title i))))) (setf (aref rom (+ #x134 i)) (if (<= 32 c 95) c 32))))
  (when color (setf (aref rom #x143) (if (eq color :only) #xC0 #x80)))
  (setf (aref rom #x14A) 1 (aref rom #x14B) #x33 (aref rom #x144) 48 (aref rom #x145) 48)
  (let ((x 0))
    (loop for a from #x134 to #x14C do (setq x (logand (- x (aref rom a) 1) 255)))
    (setf (aref rom #x14D) x))
  (let ((sum 0))
    (dotimes (a (length rom)) (unless (or (= a #x14E) (= a #x14F)) (setq sum (+ sum (aref rom a)))))
    (setf (aref rom #x14E) (logand (ash sum -8) 255) (aref rom #x14F) (logand sum 255)))
  rom)
