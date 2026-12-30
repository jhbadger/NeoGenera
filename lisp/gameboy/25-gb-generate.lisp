;;;; 25-gb-generate.lisp -- the Game Boy Tool Kit's compiler, second half: from typed nodes to SM83 instructions.
;;;;
;;;; A byte is computed in A and a word in HL.  Every node may use all the registers, except that loading a constant or a variable
;;;; (%SIMPLE-P) uses only A besides its target; the order in which operands are computed exploits that and otherwise uses the stack.

(in-package :gameboy)

(defvar *%code* nil "The instructions generated so far, last first.")
(defvar *%pushed* 0 "Words this routine has on the stack here.")
(defvar *%loop-levels* nil "Exit label -> words on the stack at the loop.")

(defun %emit (&rest instructions) (dolist (i instructions) (push i *%code*)))
(defun %emit-label (l) (%emit (list :label l)))
(defun %emit-push (r) (%emit (list :push r)) (setq *%pushed* (+ *%pushed* 1)))
(defun %emit-pop (r) (%emit (list :pop r)) (setq *%pushed* (- *%pushed* 1)))
(defun %emit-helper (name) (pushnew name (%routine-calls *%routine*)) (%emit (list :call (symbol-name name))))
(defun %word-p (n) (= (%size (%type n)) 2))
(defun %lo (e) (if (integerp e) (logand e 255) (list :lo e)))
(defun %hi (e) (if (integerp e) (logand (ash e -8) 255) (list :hi e)))

(defun %load-a (e) (%emit (if (eql e 0) '(:xor :a) (list :ld :a e))))

(defun %gen (n)
  "Code that leaves the value of N in A or HL."
  (let ((ty (cadr n)) (x (caddr n)) (y (cadddr n)))
    (ecase (car n)
      (:const (if (%word-p n) (%emit (list :ld :hl x)) (%load-a x)))
      (:var (if (%word-p n) (progn (%emit (list :ld :hl x)) (%load-word)) (%emit (list :ld :a (list :mem x)))))
      ((:elt :ind) (%gen-address n) (if (%word-p n) (%load-word) (%emit '(:ld :a (:hl)))))
      ;; the address in HL, the bank in A
      (:far (if (eq (car y) :var) (%emit (list :ld :hl (caddr y))) (%gen-address y))
            (%gen x)
            (%emit-helper (if (%word-p n) :%far-word :%far-byte)))
      (:set (%gen-set n t))
      (:bin (if (%word-p n) (%gen-word ty x y (car (cddddr n))) (%gen-byte ty x y (car (cddddr n)))))
      (:un (%gen y)                                                              ; (:un type :cpl a)
           (if (%word-p n) (%emit '(:ld :a :l) '(:cpl) '(:ld :l :a) '(:ld :a :h) '(:cpl) '(:ld :h :a)) (%emit '(:cpl))))
      (:shift (%gen y) (%gen-shift ty x))
      (:shiftv (%gen-variable-shift ty x y (car (cddddr n))))
      (:conv (%gen y) (%gen-conversion x ty))
      (:cast (%gen x))
      ((:cmp :and :or :not)
       (let ((no (%new-label)) (end (%new-label)))
         (%gen-jump n nil no)
         (%emit '(:ld :a 1) (list :jmp nil end)) (%emit-label no) (%emit '(:xor :a)) (%emit-label end)))
      (:if (let ((no (%new-label)) (end (%new-label)))
             (%gen-jump x nil no)
             (if (eq ty :void) (%gen-effect y) (%gen y))
             (if (equal (car (cddddr n)) (%void))
                 (%emit-label no)
                 (progn (%emit (list :jmp nil end)) (%emit-label no)
                        (if (eq ty :void) (%gen-effect (car (cddddr n))) (%gen (car (cddddr n))))
                        (%emit-label end)))))
      (:seq (let ((l (cddr n)))
              (loop while l do (let ((f (pop l))) (if (or l (eq ty :void)) (%gen-effect f) (%gen f))))))
      (:call (%gen-call x y))
      (:asm (dolist (i x) (%emit i)))
      (:while (let ((top (%new-label)) (*%loop-levels* (cons (cons (car (cddddr n)) *%pushed*) *%loop-levels*)))
                (%emit-label top)
                (%gen-jump x nil (car (cddddr n)))
                (%gen-effect y)
                (%emit (list :jmp nil top)) (%emit-label (car (cddddr n)))))
      (:until (let ((top (%new-label)) (*%loop-levels* (cons (cons (car (cddddr n)) *%pushed*) *%loop-levels*)))
                (%emit-label top)
                (%gen-effect x)
                (%gen-jump y nil top) (%emit-label (car (cddddr n)))))
      (:exit (when y (%gen y))
             (let ((extra (- *%pushed* (or (cdr (assoc (cadr x) *%loop-levels* :test #'equal)) 0))))
               (dotimes (i extra) (%emit '(:pop :de))))
             (%emit (list :jmp nil (cadr x)))))))

(defun %gen-effect (n)
  (case (car n)
    ((:const :var :lit) nil)
    (:set (%gen-set n nil))
    (:if (%gen (if (eq (cadr n) :void) n (cons :if (cons :void (cddr n))))))
    (:seq (dolist (f (cddr n)) (%gen-effect f)))
    (t (%gen n))))

(defun %load-word () (%emit '(:ld :a (:hl+)) '(:ld :h (:hl)) '(:ld :l :a)))

;;; ---- memory ----------------------------------------------------------------------------------------------------------------------

(defun %gen-address (n)
  "The address of the element or indirect N in HL."
  (if (eq (car n) :ind)
      (%gen (caddr n))
      (let ((base (caddr n)) (i (cadddr n)) (word (%word-p n)))
        (%gen i)
        (cond ((%word-p i) (when word (%emit '(:add :hl :hl))) (%emit (list :ld :de base) '(:add :hl :de)))
              (word (%emit '(:ld :l :a) '(:ld :h 0) '(:add :hl :hl) (list :ld :de base) '(:add :hl :de)))
              (t (%emit '(:ld :e :a) '(:ld :d 0) (list :ld :hl base) '(:add :hl :de)))))))

(defun %halves (n)
  "Forms that load the low and high bytes of the simple word N into A, as two lists of instructions."
  (ecase (car n)
    (:const (values (list :ld :a (%lo (caddr n))) (list :ld :a (%hi (caddr n)))))
    (:var (values (list :ld :a (list :mem (caddr n))) (list :ld :a (list :mem (%expr+ (caddr n) 1)))))
    (:conv (values (list :ld :a (list :mem (caddr (cadddr n)))) '(:ld :a 0)))))

(defun %gen-in-place (place value)
  "If VALUE is PLACE plus or minus something simple, code that updates PLACE without loading it into HL; returns true if done."
  (when (and (eq (car value) :bin) (member (caddr value) '(:+ :-)))
    (let ((op (caddr value)) (a (cadddr value)) (b (car (cddddr value))))
      (when (and (eq op :+) (not (equal a place)) (equal b place)) (rotatef a b))
      (when (and (equal a place) (%simple-p b) (%pure-p place))
        (let ((k (%const-int b)))
          (flet ((address () (if (eq (car place) :var) (%emit (list :ld :hl (caddr place))) (%gen-address place))))
            (if (%word-p place)
                (progn (address)
                       (multiple-value-bind (lo hi) (%halves b)
                         (if (eq op :+)
                             (%emit lo '(:add (:hl)) '(:ld (:hl+) :a) hi '(:adc (:hl)) '(:ld (:hl) :a))
                             (%emit lo '(:ld :e :a) hi '(:ld :d :a) '(:ld :a (:hl)) '(:sub :e) '(:ld (:hl+) :a)
                                    '(:ld :a (:hl)) '(:sbc :d) '(:ld (:hl) :a)))))
                (let ((k (and k (if (eq op :+) k (logand (- k) 255)))))
                  (address)
                  (cond ((eql k 1) (%emit '(:inc (:hl))))
                        ((eql k 255) (%emit '(:dec (:hl))))
                        ((eq op :+) (%gen b) (%emit '(:add (:hl)) '(:ld (:hl) :a)))
                        (t (%gen b) (%emit '(:ld :e :a) '(:ld :a (:hl)) '(:sub :e) '(:ld (:hl) :a))))))
            t))))))

(defun %gen-set (n wanted)
  "Store; WANTED says whether the value must be in A or HL afterwards."
  (let* ((place (caddr n)) (value (cadddr n)) (word (%word-p place)) (address (caddr place)))
    (cond ((and (not wanted) (%gen-in-place place value)))
          ((and (eq (car place) :var) (not word)) (%gen value) (%emit (list :ld (list :mem address) :a)))
          ((and (eq (car place) :var) (not wanted) (%simple-p value))
           (multiple-value-bind (lo hi) (%halves value)
             (%emit lo (list :ld (list :mem address) :a) hi (list :ld (list :mem (%expr+ address 1)) :a))))
          ((eq (car place) :var)
           (%gen value)
           (%emit '(:ld :a :l) (list :ld (list :mem address) :a) '(:ld :a :h) (list :ld (list :mem (%expr+ address 1)) :a)))
          ((not word)
           (%gen-address place)
           (cond ((%simple-p value) (%gen value))
                 (t (%emit-push :hl) (%gen value) (%emit-pop :hl)))
           (%emit '(:ld (:hl) :a)))
          ((and (%simple-p value) (not wanted))
           (%gen-address place)
           (multiple-value-bind (lo hi) (%halves value) (%emit lo '(:ld (:hl+) :a) hi '(:ld (:hl) :a))))
          (t (%gen-address place)
             (%emit-push :hl) (%gen value) (%emit '(:ld :d :h) '(:ld :e :l)) (%emit-pop :hl)
             (%emit '(:ld :a :e) '(:ld (:hl+) :a) '(:ld (:hl) :d))
             (when wanted (%emit '(:ld :h :d) '(:ld :l :e)))))))

;;; ---- calls -----------------------------------------------------------------------------------------------------------------------

(defun %gen-call (r args)
  "Store the arguments in R's frame and call it.  An argument waits on the stack while a later one calls something, because that call
could use the same memory."
  (let ((offset 0) (waiting nil))
    (flet ((store (place word)
             (if word
                 (%emit '(:ld :a :l) (list :ld (list :mem place) :a) '(:ld :a :h) (list :ld (list :mem (%expr+ place 1)) :a))
                 (%emit (list :ld (list :mem place) :a)))))
      (loop for (a . later) on args
            do (let ((place (list :frame (%routine-name r) offset)))
                 (cond ((some #'%calls-p later)
                        (%gen a) (%emit-push (if (%word-p a) :hl :af)) (push (list place (%word-p a)) waiting))
                       ((and (%word-p a) (%simple-p a)) (%gen-set (list :set (%type a) (list :var (%type a) place) a) nil))
                       (t (%gen a) (store place (%word-p a))))
                 (setq offset (+ offset (%size (%type a))))))
      (dolist (w waiting) (%emit-pop (if (cadr w) :hl :af)) (store (car w) (cadr w)))
      (%emit (list :call (symbol-name (%routine-name r)))))))

;;; ---- arithmetic ------------------------------------------------------------------------------------------------------------------

(defun %gen-pair (a b)
  "Compute the bytes A and B: A in A; returns what stands for B in an instruction, a constant, (:HL) or :C."
  (cond ((eq (car b) :const) (%gen a) (caddr b))
        ((eq (car b) :var) (%gen a) (%emit (list :ld :hl (caddr b))) '(:hl))
        ((or (eq (car a) :const) (and (eq (car a) :var) (%pure-p b))) (%gen b) (%emit '(:ld :c :a)) (%gen a) :c)
        (t (%gen a) (%emit-push :af) (%gen b) (%emit '(:ld :c :a)) (%emit-pop :af) :c)))

(defun %gen-word-pair (a b)
  "Compute the words A in HL and B in DE."
  (cond ((and (eq (car b) :const)) (%gen a) (%emit (list :ld :de (caddr b))))
        ((%simple-p b) (%gen a) (multiple-value-bind (lo hi) (%halves b) (%emit lo '(:ld :e :a) hi '(:ld :d :a))))
        (t (%gen a) (%emit-push :hl) (%gen b) (%emit '(:ld :d :h) '(:ld :e :l)) (%emit-pop :hl))))

(defun %to-c (operand) (unless (eq operand :c) (%emit (list :ld :c operand))))

(defun %gen-byte (ty op a b)
  (when (and (member op '(:+ :and :or :xor :*)) (eq (car a) :const)) (rotatef a b))
  (let ((k (%const-int b)))
    (cond ((and (eq op :+) (eql k 1)) (%gen a) (%emit '(:inc :a)))
          ((or (and (eq op :+) (eql k 255)) (and (eq op :-) (eql k 1))) (%gen a) (%emit '(:dec :a)))
          (t (let ((o (%gen-pair a b)))
               (ecase op
                 ((:+ :- :and :or :xor) (%emit (list (cdr (assoc op '((:+ . :add) (:- . :sub) (:and . :and) (:or . :or) (:xor . :xor)))) o)))
                 (:* (%to-c o) (%emit-helper :%mul8))
                 (:div (%to-c o) (%emit-helper :%div8))
                 (:rem (%to-c o) (%emit-helper :%div8) (%emit '(:ld :a :b)))))))))

(defun %gen-word (ty op a b)
  (when (and (member op '(:+ :and :or :xor :*)) (or (eq (car a) :const) (and (%simple-p a) (not (%simple-p b)) (%pure-p b)))) (rotatef a b))
  (let ((k (%const-int b)))
    (cond ((and (eq op :+) (member k '(1 2 3))) (%gen a) (dotimes (i k) (%emit '(:inc :hl))))
          ((and (member op '(:+ :-)) (member k (if (eq op :+) '(65535 65534 65533) '(1 2 3))))
           (%gen a) (dotimes (i (if (eq op :+) (- 65536 k) k)) (%emit '(:dec :hl))))
          ((and (eq op :-) k) (%gen a) (%emit (list :ld :de (logand (- k) 65535)) '(:add :hl :de)))
          (t (%gen-word-pair a b)
             (ecase op
               (:+ (%emit '(:add :hl :de)))
               (:- (%emit '(:ld :a :l) '(:sub :e) '(:ld :l :a) '(:ld :a :h) '(:sbc :d) '(:ld :h :a)))
               ((:and :or :xor) (%emit '(:ld :a :l) (list op :e) '(:ld :l :a) '(:ld :a :h) (list op :d) '(:ld :h :a)))
               (:* (%emit-helper :%mul16))
               (:fix* (%emit-helper (if (%signed-p ty) :%fixmul :%ufixmul)))
               (:div (%emit-helper (if (%signed-p ty) :%sdiv16 :%div16)))
               (:rem (%emit-helper (if (%signed-p ty) :%srem16 :%div16))
                     (unless (%signed-p ty) (%emit '(:ld :h :d) '(:ld :l :e)))))))))

(defun %gen-shift (ty k)
  "Shift A or HL by the constant K, left if positive."
  (let ((n (abs k)) (signed (%signed-p ty)))
    (if (= (%size ty) 1)
        (cond ((and (>= n 8) (or (> k 0) (not signed))) (%emit '(:xor :a)))
              ((> k 0) (if (>= n 4)
                           (progn (%emit '(:swap :a) '(:and #xF0)) (dotimes (i (- n 4)) (%emit '(:add :a))))
                           (dotimes (i n) (%emit '(:add :a)))))
              (signed (dotimes (i (min n 7)) (%emit '(:sra :a))))
              ((>= n 4) (%emit '(:swap :a) '(:and #x0F)) (dotimes (i (- n 4)) (%emit '(:srl :a))))
              (t (dotimes (i n) (%emit '(:srl :a)))))
        (progn
          (when (>= n 8)
            (cond ((> k 0) (%emit '(:ld :h :l) '(:ld :l 0)))
                  (signed (%emit '(:ld :a :h)) (%sign-extend))
                  (t (%emit '(:ld :l :h) '(:ld :h 0))))
            (setq n (- n 8)))
          (dotimes (i n)
            (if (> k 0) (%emit '(:add :hl :hl)) (%emit (if signed '(:sra :h) '(:srl :h)) '(:rr :l))))))))

(defun %gen-variable-shift (ty direction value count)
  (let ((top (%new-label)) (end (%new-label)) (word (= (%size ty) 2)) (signed (%signed-p ty)))
    (%gen value)
    (%emit-push (if word :hl :af))
    (%gen count)
    (%emit '(:ld :b :a))
    (%emit-pop (if word :hl :af))
    (%emit '(:inc :b) (list :jmp nil end))
    (%emit-label top)
    (cond ((eq direction :left) (%emit (if word '(:add :hl :hl) '(:add :a))))
          (word (%emit (if signed '(:sra :h) '(:srl :h)) '(:rr :l)))
          (t (%emit (if signed '(:sra :a) '(:srl :a)))))
    (%emit-label end)
    (%emit '(:dec :b) (list :jmp :nz top))))

(defun %sign-extend () (%emit '(:ld :l :a) '(:rlca) '(:sbc :a) '(:ld :h :a)))

(defun %gen-conversion (from to)
  (let ((wide (= (%size from) 2)) (to-wide (= (%size to) 2)))
    (cond ((and (%fix-p from) (not to-wide)) (%emit '(:ld :a :h)))
          ((%fix-p from) (if (%signed-p from) (progn (%emit '(:ld :a :h)) (%sign-extend)) (%emit '(:ld :l :h) '(:ld :h 0))))
          ((%fix-p to) (if wide (%emit '(:ld :h :l) '(:ld :l 0)) (%emit '(:ld :h :a) '(:ld :l 0))))
          ((and wide (not to-wide)) (%emit '(:ld :a :l)))
          ((and (not wide) to-wide) (if (%signed-p from) (%sign-extend) (%emit '(:ld :l :a) '(:ld :h 0)))))))

;;; ---- conditions ------------------------------------------------------------------------------------------------------------------

(defun %gen-jump (n sense label)
  "Jump to LABEL if the condition N is true (SENSE true) or false (SENSE NIL); otherwise go on."
  (case (car n)
    (:const (when (eq (not (eql (caddr n) 0)) (and sense t)) (%emit (list :jmp nil label))))
    (:not (%gen-jump (caddr n) (not sense) label))
    ((:and :or)
     (if (eq (eq (car n) :and) (and sense t))
         ;; AND jumping when true, OR when false: the first operand can only skip the second
         (let ((skip (%new-label)))
           (%gen-jump (caddr n) (not sense) skip) (%gen-jump (cadddr n) sense label) (%emit-label skip))
         (progn (%gen-jump (caddr n) sense label) (%gen-jump (cadddr n) sense label))))
    (:cmp (let ((op (caddr n)))
            (%gen-compare (if sense op (cdr (assoc op '((:= . :/=) (:/= . :=) (:< . :>=) (:>= . :<) (:> . :<=) (:<= . :>)))))
                          (cadddr n) (car (cddddr n)) label)))
    (t (%gen n) (%emit '(:or :a) (list :jmp (if sense :nz :z) label)))))

(defun %jump-on-flags (op label)
  "After a comparison A - B: Z if equal, C if A is less."
  (ecase op
    (:= (%emit (list :jmp :z label)))
    (:/= (%emit (list :jmp :nz label)))
    (:< (%emit (list :jmp :c label)))
    (:>= (%emit (list :jmp :nc label)))
    (:<= (%emit (list :jmp :c label) (list :jmp :z label)))
    (:> (let ((no (%new-label))) (%emit (list :jmp :z no) (list :jmp :nc label)) (%emit-label no)))))

(defun %gen-compare (op a b label)
  (let ((k (%const-int b)) (signed (%signed-p (%type a))))
    (cond
      ;; the sign bit answers these
      ((and signed (eql k 0) (member op '(:< :>=)))
       (%gen a) (%emit (list :bit 7 (if (%word-p a) :h :a)) (list :jmp (if (eq op :<) :nz :z) label)))
      ((%word-p a) (%gen-compare-words op a b k signed label))
      ((and (eql k 0) (not signed) (eq op :>=)) (%emit (list :jmp nil label)))
      ((and (eql k 0) (not signed) (eq op :<)) nil)
      ((and (eql k 0) (not signed)) (%gen a) (%emit '(:or :a)) (%emit (list :jmp (if (member op '(:= :<=)) :z :nz) label)))
      ((and (eql k 0) (member op '(:= :/=))) (%gen a) (%emit '(:or :a)) (%jump-on-flags op label))
      ((or (not signed) (member op '(:= :/=)))
       ;; against a constant, > and <= are >= and < of the next number: one jump instead of two
       (if (and k (< k 255) (member op '(:> :<=)))
           (progn (%gen a) (%emit (list :cp (+ k 1))) (%jump-on-flags (if (eq op :>) :>= :<) label))
           (progn (let ((o (%gen-pair a b))) (%emit (list :cp o))) (%jump-on-flags op label))))
      ;; signed bytes compare like unsigned ones with the top bits flipped
      (k (%gen a) (%emit '(:xor #x80) (list :cp (logxor k #x80))) (%jump-on-flags op label))
      (t (%to-c (%gen-pair a b))
         (%emit '(:xor #x80) '(:ld :b :a) '(:ld :a :c) '(:xor #x80) '(:ld :c :a) '(:ld :a :b) '(:cp :c))
         (%jump-on-flags op label)))))

(defun %gen-compare-words (op a b k signed label)
  (cond ((and (eql k 0) (or (member op '(:= :/=)) (and (not signed) (member op '(:> :<=)))))
         (%gen a) (%emit '(:ld :a :h) '(:or :l) (list :jmp (if (member op '(:= :<=)) :z :nz) label)))
        ((member op '(:= :/=))
         (%gen-word-pair a b)
         (if (eq op :/=)
             (%emit '(:ld :a :l) '(:cp :e) (list :jmp :nz label) '(:ld :a :h) '(:cp :d) (list :jmp :nz label))
             (let ((no (%new-label)))
               (%emit '(:ld :a :l) '(:cp :e) (list :jmp :nz no) '(:ld :a :h) '(:cp :d) (list :jmp :z label))
               (%emit-label no))))
        (t (%gen-word-pair a (if (and signed k) (list :const (%type b) (logxor k #x8000)) b))
           (when signed
             (%emit '(:ld :a :h) '(:xor #x80) '(:ld :h :a))
             (unless k (%emit '(:ld :a :d) '(:xor #x80) '(:ld :d :a))))
           (if (member op '(:< :>=))
               (%emit '(:ld :a :l) '(:sub :e) '(:ld :a :h) '(:sbc :d) (list :jmp (if (eq op :<) :c :nc) label))
               (%emit '(:ld :a :e) '(:sub :l) '(:ld :a :d) '(:sbc :h) (list :jmp (if (eq op :>) :c :nc) label))))))

;;; ---- the peephole optimizer ------------------------------------------------------------------------------------------------------

(defun %ends-p (i) (or (and (eq (car i) :jmp) (null (cadr i))) (and (member (car i) '(:ret :reti :jr :jp)) (null (cddr i)) (or (null (cdr i)) (not (%cc (cadr i)))))))

(defun %label-target (label items)
  "The first instruction after LABEL."
  (find-if-not (lambda (i) (eq (car i) :label)) (member-if (lambda (i) (and (eq (car i) :label) (equal (cadr i) label))) items)))

(defun %peephole (items)
  (let ((all items) (out nil))
    (loop while items
          do (let ((i (pop items)))
               ;; a jump to a return is a return
               (when (and (eq (car i) :jmp) (equal (%label-target (caddr i) all) '(:ret)))
                 (setq i (if (cadr i) (list :ret (cadr i)) '(:ret))))
               (cond
                 ;; a jump to the next instruction
                 ((and (eq (car i) :jmp)
                       (loop for j in items while (eq (car j) :label) thereis (equal (cadr j) (caddr i)))))
                 ;; reading back what was just stored (never a hardware register: those have numeric addresses)
                 ((and out (eq (car i) :ld) (eq (cadr i) :a) (%mem-p (caddr i)) (not (integerp (cadr (caddr i))))
                       (equal (car out) (list :ld (caddr i) :a))))
                 (t (push i out)
                    (when (%ends-p i)
                      (loop while (and items (not (eq (car (car items)) :label))) do (pop items)))))))
    (nreverse out)))

;;; ---- routines --------------------------------------------------------------------------------------------------------------------

(defun %never-ends-p (n)
  "Does control never come out of the end of N?"
  (case (car n)
    (:exit t)
    (:seq (some #'%never-ends-p (cddr n)))
    (:if (and (%never-ends-p (cadddr n)) (%never-ends-p (car (cddddr n)))))
    (:while (and (eql (%const-int (caddr n)) 1)
                 (not (%walk-p (lambda (x) (and (consp x) (eq (car x) :exit) (equal (cadr (caddr x)) (car (cddddr n))))) (cadddr n)))))))

(defparameter *%bank-keepers*
  (%norm
   '((%far-byte (push bc) (ld b a) (ld a (mem %bank)) (ld c a) (ld a b) (ld (mem %bank) a) (ld (mem #x2000) a) (ld l (hl))
      (ld a c) (ld (mem %bank) a) (ld (mem #x2000) a) (ld a l) (pop bc) (ret))
     (%far-word (push bc) (ld b a) (ld a (mem %bank)) (ld c a) (ld a b) (ld (mem %bank) a) (ld (mem #x2000) a) (ld a (hl+)) (ld h (hl)) (ld l a)
      (ld a c) (ld (mem %bank) a) (ld (mem #x2000) a) (pop bc) (ret))
     (%far-copy
      (ld a (mem from)) (ld l a) (ld a (mem (+ from 1))) (ld h a) (ld a (mem to)) (ld e a) (ld a (mem (+ to 1))) (ld d a)
      (ld a (mem n)) (ld c a) (ld a (mem (+ n 1))) (ld b a)
      (ld a (mem %bank)) (push af) (ld a (mem bank)) (ld (mem %bank) a) (ld (mem #x2000) a) (call %copy)
      (pop af) (ld (mem %bank) a) (ld (mem #x2000) a) (ret))))
  "What the library's readers of other banks are when code is in several banks too: they put back the bank they found, not bank 1.")

(defun %compile-routine (r)
  "Fill in R's code, frame size and calls."
  (let* ((*%routine* r) (name (%routine-name r)) (*%context* (symbol-name name)) (*%env* nil) (*%depth* 0) (*%label-count* 0) (*%code* nil)
         (*%pushed* 0) (*%loop-levels* nil) (exit (format nil "~A.exit" name)) (ty (or (%routine-returns r) :void)) (*%blocks* (list (list name exit ty))))
    (setf (%routine-calls r) nil (%routine-frame-size r) 0)
    (dolist (p (%routine-params r)) (push (list (car p) (cadr p) (%alloc (cadr p))) *%env*))
    (if (%routine-asm r)
        (setf (%routine-code r) (%asm-items (or (and *%code-banks* (cdr (assoc name *%bank-keepers*))) (%routine-body r))))
        (let* ((own (and (%routine-interrupt r) (not (eq (%routine-interrupt r) :vblank)))) (n (%analyze-body (%routine-body r))))
          (when own (%emit '(:push :af) '(:push :bc) '(:push :de) '(:push :hl)))
          (cond ((eq ty :void) (%gen-effect n))
                ;; a body that ends by returning explicitly
                ((and (eq (%type n) :void) (%never-ends-p n)) (%gen n))
                (t (%gen (%coerce n ty))))
          (%emit-label exit)
          (when own (%emit '(:pop :hl) '(:pop :de) '(:pop :bc) '(:pop :af)))
          (%emit (if own '(:reti) '(:ret)))
          (setf (%routine-code r) (%peephole (nreverse *%code*)))))
    r))
