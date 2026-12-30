;;;; gameboy-tests.lisp -- the Game Boy Tool Kit: the assembler, the header, the compiler's errors, and compiled code run on a small
;;;; SM83 interpreter (only for these tests: it has no picture and no timing) and compared with the same arithmetic done by Lisp.

(in-package :gb-user)

;;; ---- a processor to run ROMs on --------------------------------------------------------------------------------------------------

(defstruct (cpu (:constructor %cpu (mem))) mem (pc #x100) (sp #xFFFE) (a 1) (b 0) (c 0) (d 0) (e 0) (h 0) (l 0) (z nil) (n nil) (hf nil) (cy nil) (ime nil) (steps 0)
  ;; a cartridge with a mapper: its bytes, the bank at 4000, its battery-backed memory and whether that is switched on
  (rom nil) (bank 1) (ram nil) (ram-on nil)
  ;; a Game Boy Color: the second bank of video memory, and the 128 bytes of the palettes
  (vram nil) (colors nil))

(defun cpu-rd (m a)
  (let ((a (logand a #xFFFF)))
    (case a
      (#xFF44 144)                                         ; always in vertical blank
      (#xFF00 #xFF)                                        ; no buttons
      (t (cond ((or (< a #x4000) (null (cpu-rom m)) (>= a #xC000)) (aref (cpu-mem m) a))
               ((< a #x8000) (aref (cpu-rom m) (+ (* (cpu-bank m) #x4000) (- a #x4000))))
               ((< a #xA000) (aref (cpu-mem m) a))
               ((and (cpu-ram m) (cpu-ram-on m)) (aref (cpu-ram m) (- a #xA000)))
               (t #xFF))))))
(defun cpu-wr (m a v)
  (let ((a (logand a #xFFFF)))
    (cond ((and (cpu-rom m) (< a #x2000)) (setf (cpu-ram-on m) (= v 10)))
          ((and (cpu-rom m) (<= #x2000 a #x2FFF)) (setf (cpu-bank m) (mod v (floor (length (cpu-rom m)) #x4000))))
          ((and (cpu-rom m) (<= #x4000 a #x5FFF)) (unless (= v 0) (error "The cartridge has one bank of memory")))
          ((< a #x8000) (error "Write to ROM at ~X" a))
          ((<= #xA000 a #xBFFF) (when (and (cpu-ram m) (cpu-ram-on m)) (setf (aref (cpu-ram m) (- a #xA000)) (logand v 255))))
          ((= a #xFF46) (dotimes (i 160) (setf (aref (cpu-mem m) (+ #xFE00 i)) (aref (cpu-mem m) (+ (* v 256) i)))))
          ((and (cpu-vram m) (<= #x8000 a #x9FFF) (= 1 (logand 1 (aref (cpu-mem m) #xFF4F)))) (setf (aref (cpu-vram m) (- a #x8000)) (logand v 255)))
          ((and (cpu-vram m) (member a '(#xFF69 #xFF6B)))  ; each write goes to the next byte
           (let ((at (aref (cpu-mem m) (- a 1))))
             (setf (aref (cpu-colors m) (+ (logand at 63) (if (= a #xFF6B) 64 0))) (logand v 255)
                   (aref (cpu-mem m) (- a 1)) (logior #x80 (logand (+ at 1) 63)))))
          (t (setf (aref (cpu-mem m) a) (logand v 255))))))
(defun cpu-fetch (m) (prog1 (cpu-rd m (cpu-pc m)) (setf (cpu-pc m) (logand (+ (cpu-pc m) 1) #xFFFF))))
(defun cpu-fetch16 (m) (let ((lo (cpu-fetch m))) (+ lo (* 256 (cpu-fetch m)))))
(defun cpu-hl (m) (+ (* 256 (cpu-h m)) (cpu-l m)))
(defun cpu-get (m i)
  (ecase i (0 (cpu-b m)) (1 (cpu-c m)) (2 (cpu-d m)) (3 (cpu-e m)) (4 (cpu-h m)) (5 (cpu-l m)) (6 (cpu-rd m (cpu-hl m))) (7 (cpu-a m))))
(defun cpu-put (m i v)
  (let ((v (logand v 255)))
    (ecase i (0 (setf (cpu-b m) v)) (1 (setf (cpu-c m) v)) (2 (setf (cpu-d m) v)) (3 (setf (cpu-e m) v)) (4 (setf (cpu-h m) v))
      (5 (setf (cpu-l m) v)) (6 (cpu-wr m (cpu-hl m) v)) (7 (setf (cpu-a m) v)))))
(defun cpu-get16 (m i) (if (= i 3) (cpu-sp m) (+ (* 256 (cpu-get m (* 2 i))) (cpu-get m (+ 1 (* 2 i))))))
(defun cpu-put16 (m i v)
  (let ((v (logand v #xFFFF))) (if (= i 3) (setf (cpu-sp m) v) (progn (cpu-put m (* 2 i) (ash v -8)) (cpu-put m (+ 1 (* 2 i)) v)))))
(defun cpu-push (m v) (setf (cpu-sp m) (logand (- (cpu-sp m) 2) #xFFFF)) (cpu-wr m (cpu-sp m) (logand v 255)) (cpu-wr m (+ 1 (cpu-sp m)) (ash v -8)))
(defun cpu-pop (m) (prog1 (+ (cpu-rd m (cpu-sp m)) (* 256 (cpu-rd m (+ 1 (cpu-sp m))))) (setf (cpu-sp m) (logand (+ 2 (cpu-sp m)) #xFFFF))))
(defun cpu-cond (m i) (ecase i (0 (not (cpu-z m))) (1 (cpu-z m)) (2 (not (cpu-cy m))) (3 (cpu-cy m))))
(defun cpu-flags (m z n h c) (setf (cpu-z m) z (cpu-n m) n (cpu-hf m) h (cpu-cy m) c))

(defun cpu-alu (m op v)
  (let* ((a (cpu-a m)) (k (if (and (cpu-cy m) (member op '(1 3))) 1 0)))
    (ecase op
      ((0 1) (let ((r (+ a v k))) (cpu-flags m (= 0 (logand r 255)) nil (> (+ (logand a 15) (logand v 15) k) 15) (> r 255)) (setf (cpu-a m) (logand r 255))))
      ((2 3 7) (let ((r (- a v k))) (cpu-flags m (= 0 (logand r 255)) t (< (- (logand a 15) (logand v 15) k) 0) (< r 0))
                 (unless (= op 7) (setf (cpu-a m) (logand r 255)))))
      (4 (setf (cpu-a m) (logand a v)) (cpu-flags m (= 0 (cpu-a m)) nil t nil))
      (5 (setf (cpu-a m) (logxor a v)) (cpu-flags m (= 0 (cpu-a m)) nil nil nil))
      (6 (setf (cpu-a m) (logior a v)) (cpu-flags m (= 0 (cpu-a m)) nil nil nil)))))

(defun cpu-rotate (m op v)
  "RLC RRC RL RR SLA SRA SWAP SRL of V, setting the flags."
  (let* ((c (if (cpu-cy m) 1 0)) (top (ash v -7)) (low (logand v 1))
         (r (logand 255 (ecase op (0 (+ (* 2 v) top)) (1 (+ (ash v -1) (* 128 low))) (2 (+ (* 2 v) c)) (3 (+ (ash v -1) (* 128 c)))
                          (4 (* 2 v)) (5 (+ (ash v -1) (logand v 128))) (6 (+ (* 16 (logand v 15)) (ash v -4))) (7 (ash v -1))))))
    (cpu-flags m (= r 0) nil nil (= 1 (case op ((0 2 4) top) (6 0) (t low))))
    r))

(defun cpu-step (m)
  (let* ((op (cpu-fetch m)) (x (ash op -6)) (y (logand 7 (ash op -3))) (z (logand op 7)) (p (ash y -1)) (odd (= 1 (logand y 1))))
    (flet ((bad () (error "Illegal instruction ~X at ~X" op (- (cpu-pc m) 1)))
           (relative () (let ((d (cpu-fetch m))) (logand #xFFFF (+ (cpu-pc m) (if (> d 127) (- d 256) d))))))
      (ecase x
        (0 (ecase z
             (0 (cond ((= y 0)) ((= y 3) (setf (cpu-pc m) (relative))) ((>= y 4) (let ((to (relative))) (when (cpu-cond m (- y 4)) (setf (cpu-pc m) to))))
                      ((= y 1) (let ((a (cpu-fetch16 m))) (cpu-wr m a (logand (cpu-sp m) 255)) (cpu-wr m (+ a 1) (ash (cpu-sp m) -8)))) (t (bad))))
             (1 (if odd
                    (let* ((v (cpu-get16 m p)) (hl (cpu-hl m)) (r (+ hl v)))
                      (cpu-flags m (cpu-z m) nil (> (+ (logand hl #xFFF) (logand v #xFFF)) #xFFF) (> r #xFFFF)) (cpu-put16 m 2 r))
                    (cpu-put16 m p (cpu-fetch16 m))))
             (2 (let ((a (if (< p 2) (cpu-get16 m p) (cpu-hl m))))
                  (if odd (setf (cpu-a m) (cpu-rd m a)) (cpu-wr m a (cpu-a m)))
                  (when (>= p 2) (cpu-put16 m 2 (if (= p 2) (+ a 1) (- a 1))))))
             (3 (cpu-put16 m p (+ (cpu-get16 m p) (if odd -1 1))))
             (4 (let ((r (logand 255 (+ (cpu-get m y) 1)))) (cpu-put m y r) (cpu-flags m (= r 0) nil (= 0 (logand r 15)) (cpu-cy m))))
             (5 (let ((r (logand 255 (- (cpu-get m y) 1)))) (cpu-put m y r) (cpu-flags m (= r 0) t (= 15 (logand r 15)) (cpu-cy m))))
             (6 (cpu-put m y (cpu-fetch m)))
             (7 (cond ((< y 4) (setf (cpu-a m) (cpu-rotate m y (cpu-a m)) (cpu-z m) nil))
                      ((= y 5) (setf (cpu-a m) (logxor 255 (cpu-a m)) (cpu-n m) t (cpu-hf m) t))
                      ((= y 6) (cpu-flags m (cpu-z m) nil nil t))
                      ((= y 7) (cpu-flags m (cpu-z m) nil nil (not (cpu-cy m))))
                      (t (bad))))))
        (1 (if (= op #x76)
               (when (cpu-ime m) (setf (cpu-ime m) nil) (cpu-push m (cpu-pc m)) (setf (cpu-pc m) #x40))      ; HALT: straight to the next vblank
               (cpu-put m y (cpu-get m z))))
        (2 (cpu-alu m y (cpu-get m z)))
        (3 (ecase z
             (0 (cond ((< y 4) (when (cpu-cond m y) (setf (cpu-pc m) (cpu-pop m))))
                      ((= y 4) (cpu-wr m (+ #xFF00 (cpu-fetch m)) (cpu-a m)))
                      ((= y 6) (setf (cpu-a m) (cpu-rd m (+ #xFF00 (cpu-fetch m)))))
                      (t (bad))))
             (1 (cond ((not odd) (let ((v (cpu-pop m)))
                                   (if (= p 3)
                                       (progn (setf (cpu-a m) (ash v -8)) (cpu-flags m (logbitp 7 v) (logbitp 6 v) (logbitp 5 v) (logbitp 4 v)))
                                       (cpu-put16 m p v))))
                      ((= p 0) (setf (cpu-pc m) (cpu-pop m)))
                      ((= p 1) (setf (cpu-pc m) (cpu-pop m) (cpu-ime m) t))
                      ((= p 2) (setf (cpu-pc m) (cpu-hl m)))
                      (t (setf (cpu-sp m) (cpu-hl m)))))
             (2 (cond ((< y 4) (let ((a (cpu-fetch16 m))) (when (cpu-cond m y) (setf (cpu-pc m) a))))
                      ((= y 4) (cpu-wr m (+ #xFF00 (cpu-c m)) (cpu-a m)))
                      ((= y 5) (cpu-wr m (cpu-fetch16 m) (cpu-a m)))
                      ((= y 6) (setf (cpu-a m) (cpu-rd m (+ #xFF00 (cpu-c m)))))
                      (t (setf (cpu-a m) (cpu-rd m (cpu-fetch16 m))))))
             (3 (case y (0 (setf (cpu-pc m) (cpu-fetch16 m)))
                  (1 (let* ((op (cpu-fetch m)) (x (ash op -6)) (y (logand 7 (ash op -3))) (z (logand op 7)) (v (cpu-get m z)))
                       (ecase x (0 (cpu-put m z (cpu-rotate m y v)))
                         (1 (cpu-flags m (not (logbitp y v)) nil t (cpu-cy m)))
                         (2 (cpu-put m z (logandc2 v (ash 1 y))))
                         (3 (cpu-put m z (logior v (ash 1 y)))))))
                  (6 (setf (cpu-ime m) nil)) (7 (setf (cpu-ime m) t)) (t (bad))))
             (4 (if (< y 4) (let ((a (cpu-fetch16 m))) (when (cpu-cond m y) (cpu-push m (cpu-pc m)) (setf (cpu-pc m) a))) (bad)))
             (5 (cond ((not odd) (cpu-push m (if (= p 3) (+ (* 256 (cpu-a m)) (if (cpu-z m) 128 0) (if (cpu-n m) 64 0) (if (cpu-hf m) 32 0) (if (cpu-cy m) 16 0)) (cpu-get16 m p))))
                      ((= p 0) (let ((a (cpu-fetch16 m))) (cpu-push m (cpu-pc m)) (setf (cpu-pc m) a)))
                      (t (bad))))
             (6 (cpu-alu m y (cpu-fetch m)))
             (7 (cpu-push m (cpu-pc m)) (setf (cpu-pc m) (* y 8)))))))))

(defun rom-symbol (rom name) (cdr (assoc name (gameboy::%rom-symbols rom) :test #'string=)))

(defun run-rom (rom &key (limit 3000000) every ram power color)
  "Run ROM until MAIN returns; the processor.  EVERY so many instructions there is a vertical blank, besides those HALT waits for.
RAM is the cartridge's battery-backed memory.  With POWER, stop after that many instructions.
With COLOR the console is a Game Boy Color."
  (let* ((mem (make-array 65536 :initial-element #xA5)) (m (%cpu mem)) (stop (rom-symbol rom "stop")) (bytes (gameboy::%rom-bytes rom)) (n 0))
    (when color (setf (cpu-a m) #x11 (cpu-vram m) (make-array 8192 :initial-element #xA5) (cpu-colors m) (make-array 128 :initial-element #xA5)
                      (aref mem #xFF4F) #xFE))         ; the first bank, as the console's own program leaves it
    (replace mem (subseq bytes 0 32768))
    (unless (= 0 (aref bytes #x147)) (setf (cpu-rom m) bytes (cpu-ram m) ram))
    (loop repeat (or power limit)
          do (when (= (cpu-pc m) stop) (return-from run-rom m))
             (cpu-step m)
             (when (and every (cpu-ime m) (>= (incf n) every))
               (setq n 0)
               (setf (cpu-ime m) nil) (cpu-push m (cpu-pc m)) (setf (cpu-pc m) #x40)))
    (if power m (error "MAIN did not return"))))

(defun rom-peek (m rom name &optional (offset 0)) (cpu-rd m (+ (rom-symbol rom name) offset)))
(defun rom-peek16 (m rom name &optional (offset 0)) (+ (rom-peek m rom name offset) (* 256 (rom-peek m rom name (+ offset 1)))))

(defmacro with-test-game (&body definitions)
  "Build the game made by DEFINITIONS; returns the ROM."
  `(let ((gameboy::*game* nil)) (defgame test) ,@definitions (build-rom)))

(defmacro result-of (type form &rest definitions)
  "The value FORM, of TYPE, has in a game with DEFINITIONS, as an unsigned number."
  `(let* ((rom (with-test-game (defram result ,type) ,@definitions (defroutine main () (setf result ,form)))) (m (run-rom rom)))
     ,(if (member (symbol-name type) '("U8" "I8" "BOOL") :test #'string=) '(rom-peek m rom "RESULT") '(rom-peek16 m rom "RESULT"))))

(defmacro message-of (&body definitions)
  "The message of the error building the game made by DEFINITIONS gives."
  `(handler-case (progn (with-test-game ,@definitions) nil) (gb-error (e) (princ-to-string e))))
(defun has (part text) (and text (search part text) t))

;;; ---- the assembler ---------------------------------------------------------------------------------------------------------------

(defun asm-bytes (&rest instructions)
  (let ((gameboy::*%symbols* (make-hash-table :test 'equal)) (gameboy::*%frames* (make-hash-table)) (rom (make-array 1024 :initial-element 0)))
    (coerce (subseq rom 0 (values (gameboy::%link (gameboy::%norm instructions) 0 1024 rom))) 'list)))

(deftest gameboy-assembler-encodings
  (is-equal '(#x00 #x76 #xF3 #xFB #xC9 #xD9) (asm-bytes '(nop) '(halt) '(di) '(ei) '(ret) '(reti)))
  (is-equal '(#x78 #x46 #x70 #x3E 5 #x36 7) (asm-bytes '(ld a b) '(ld b (hl)) '(ld (hl) b) '(ld a 5) '(ld (hl) 7)))
  (is-equal '(#x01 #x34 #x12 #x31 0 #xE0 #xF9) (asm-bytes '(ld bc #x1234) '(ld sp #xE000) '(ld sp hl)))
  (is-equal '(#x2A #x32 #x0A #x12 #xF2 #xE2) (asm-bytes '(ld a (hl+)) '(ld (hl-) a) '(ld a (bc)) '(ld (de) a) '(ld a (c)) '(ld (c) a)))
  (is-equal '(#xF0 #x44 #xEA 0 #xC0 #xFA 0 #xC0) (asm-bytes '(ld a (mem #xFF44)) '(ld (mem #xC000) a) '(ld a (mem #xC000))))
  (is-equal '(#x80 #xCE 1 #x96 #x9F #xE6 15 #xA9 #xB6 #xFE 9) (asm-bytes '(add a b) '(adc 1) '(sub (hl)) '(sbc a) '(and 15) '(xor c) '(or (hl)) '(cp 9)))
  (is-equal '(#x34 #x3D #x13 #x2B #x09 #xF5 #xE1) (asm-bytes '(inc (hl)) '(dec a) '(inc de) '(dec hl) '(add hl bc) '(push af) '(pop hl)))
  (is-equal '(#xCB #x37 #xCB #x3C #xCB #x7E #xCB #x81 #xCB #xC7) (asm-bytes '(swap a) '(srl h) '(bit 7 (hl)) '(res 0 c) '(set 0 a)))
  (is-equal '(#xC3 0 1 #xDA 0 1 #xE9 #xCD 0 1 #xC8 #xFF) (asm-bytes '(jp #x100) '(jp c #x100) '(jp (hl)) '(call #x100) '(ret z) '(rst #x38)))
  (is-equal '(#x18 #xFE) (asm-bytes '(:label "x") '(jr "x")))
  (is (handler-case (progn (asm-bytes '(ld b (bc))) nil) (gb-error () t)))
  (is (handler-case (progn (asm-bytes '(ld a 300)) nil) (gb-error () t))))

(deftest gameboy-jumps-grow-when-they-must
  (flet ((jump (gap) (apply #'asm-bytes (append '((:jmp nil "far")) (loop repeat gap collect '(nop)) '((:label "far"))))))
    (is-equal '(#x18 127) (subseq (jump 127) 0 2))
    (is-equal '(#xC3 131 0) (subseq (jump 128) 0 3))))

(deftest gameboy-header
  (let* ((rom (gameboy::%rom-bytes (with-test-game (defroutine main ()))))
         (x 0) (sum 0))
    (is-equal 32768 (length rom))
    (is-equal '(0 #xC3 #x50 1 #xCE #xED) (coerce (subseq rom #x100 #x106) 'list))
    (is-equal "TEST" (map 'string #'code-char (subseq rom #x134 #x138)))
    (loop for i from #x134 to #x14C do (setq x (logand (- x (aref rom i) 1) 255)))
    (is-equal x (aref rom #x14D))
    (dotimes (i 32768) (unless (<= #x14E i #x14F) (incf sum (aref rom i))))
    (is-equal (logand sum #xFFFF) (+ (* 256 (aref rom #x14E)) (aref rom #x14F)))))

;;; ---- the language ----------------------------------------------------------------------------------------------------------------

(deftest gameboy-arithmetic-and-types
  (is-equal 44 (result-of u8 (+ x 100) (defram x u8 200)))
  (is-equal 300 (result-of u16 (+ (u16 x) 100) (defram x u8 200)))
  (is-equal 65535 (result-of i16 (+ x w) (defram x i8 -3) (defram w i16 2)))
  (is-equal 98 (result-of u16 (+ w d) (defram w u16 100) (defram d i8 -2)))
  (is-equal (* 256 21) (result-of ufix (+ p v 1/2) (defram p ufix 20) (defram v fix 0.5)))
  (is-equal 384 (result-of fix (* a b) (defram a fix -1.5) (defram b fix -1)))
  (is-equal (- 65536 384) (result-of fix (* a -3) (defram a fix 0.5)))
  (is-equal 250 (result-of i8 (int f) (defram f fix -5.5)))
  (is-equal 42 (result-of u8 (if (and (> x 3) (not (= x 9)) (or (< x 2) (<= x 5))) 42 7) (defram x u8 5)))
  (is-equal 1 (result-of bool (< x -1) (defram x i8 -2)))
  (is-equal 3 (result-of u8 (u8 (abs x)) (defram x i8 -3))))

(deftest gameboy-loops-and-exits
  (is-equal 45 (result-of u8 (let ((s 0)) (dotimes (i 10) (incf s i)) s)))
  (is-equal 256 (result-of u16 (let ((s u16 0)) (dotimes (i 256) (incf s)) s)))
  (is-equal 0 (result-of u16 (let ((s u16 0)) (dotimes (i n) (incf s)) s) (defram n u8 0)))
  (is-equal 300 (result-of u16 (let ((s u16 0)) (dotimes (i 300) (incf s)) s)))
  (is-equal 7 (result-of u8 (let ((i 0)) (loop (when (= i 7) (return)) (incf i)) i)))
  ;; an exit from the middle of an expression that has saved something on the stack
  (is-equal 9 (result-of u8 (f 3) (defram a (array u8 4) '(1 2 3 4))
                (defroutine f ((x u8)) (:returns u8) (+ (aref a (g x)) (if (= x 3) (return-from f 9) (g 1))))
                (defroutine g ((x u8)) (:returns u8) x)))
  (is-equal 30 (result-of u8 (case x (1 10) ((2 3) 30) (t 50)) (defram x u8 3)))
  (is-equal 50 (result-of u8 (case (+ x 5) (1 10) ((2 3) 30) (t 50)) (defram x u8 3))))

(deftest gameboy-calls-keep-their-arguments
  ;; the inner calls use the memory the outer call's arguments go to
  (is-equal 1 (result-of u8 (sub3 (sub3 9 2 1) (sub3 4 1 1) (sub3 5 2 0)) (defroutine sub3 ((a u8) (b u8) (c u8)) (:returns u8) (- a b c))))
  (is-equal 1234 (result-of u16 (second-of (second-of 5 7) (second-of 9 1234)) (defroutine second-of ((a u16) (b u16)) (:returns u16) b))))

(deftest gameboy-tables-arrays-and-macros
  (is-equal 60 (result-of u8 (aref squares-of i) (defram i u8 3) (defdata squares-of u8 (loop for i below 5 collect (+ (* i i 6) 6)))))
  (is-equal 1000 (result-of u16 (aref m j 1) (defram j u8 1) (defdata m (array u16 2 2) '((1 2) (3 1000)))))
  (is-equal 77 (result-of u16 (progn (setf (aref a i) 70) (incf (aref a i) 7) (aref a 2)) (defram i u8 2) (defram a (array u16 4))))
  (is-equal 12 (result-of u8 (twice (+ x 1)) (defram x u8 5) (defgbmacro twice (f) `(+ ,f ,f))))
  (is-equal 5 (result-of u8 (length five) (defdata five u8 (list 1 2 3 4 5)))))

(deftest gameboy-pools
  (is-equal 25 (result-of u8 (let ((s 0))
                               (spawn ball :x 10 :dx 1) (spawn ball :x 20) (spawn ball :x 15)
                               (despawn ball 0)
                               (do-pool (i ball) (incf s (int (ball-x i))))
                               (when (= (spawn ball :x 1) 0) (when (= (spawn ball) 255) (decf s 10)))
                               s)
                 (defpool ball 3 (x ufix) (dx fix)))))

(deftest gameboy-library
  (let* ((rom (with-test-game (deftiles brick "########" "#......#" "#......#" "#......#" "#......#" "#......#" "#......#" "########")
                (defmap room ((#\# brick) (#\. 0)) "#.#" ".#.")
                (defroutine main ()
                  (print-at 2 1 "HI") (print-number 5 1 407 5) (draw-map room 0 4)
                  (put-sprite 3 20 30 brick +flip-x+)
                  (wait-frame) (wait-frame))))
         (m (run-rom rom)))
    (flet ((bytes (a n) (loop for i below n collect (cpu-rd m (+ a i)))))
      (is-equal '(72 73 0 48 48 52 48 55) (bytes #x9822 8))
      (is-equal '(128 0 128) (bytes #x9880 3))
      (is-equal '(0 128 0) (bytes #x98A0 3))
      (is-equal '(46 28 128 #x20) (bytes #xFE0C 4))
      (is-equal '(255 255 129 129) (bytes #x8800 4))
      (is-equal 0 (rom-peek m rom "%QUEUED")))))

(deftest gameboy-unused-routines-are-left-out
  (let ((rom (with-test-game (defroutine used ()) (defroutine unused () (no-such-thing)) (defroutine main () (used)))))
    (is (rom-symbol rom "USED"))
    (is (not (rom-symbol rom "UNUSED")))
    (is (not (rom-symbol rom "PRINT-AT")))))

(deftest gameboy-frames-do-not-overlap
  (let* ((rom (with-test-game (defram out (array u8 3))
                (defroutine main () (let ((x 1)) (setf (aref out 0) (outer 5) (aref out 1) x)))
                (defroutine outer ((a u8)) (:returns u8) (let ((k 7)) (inner 100) (+ a k)))
                (defroutine inner ((b u8)) (let ((q (+ b 1))) (setf (aref out 2) q)))))
         (m (run-rom rom)))
    (is-equal '(12 1 101) (loop for i below 3 collect (rom-peek m rom "OUT" i)))))

(deftest gameboy-errors-say-what-to-do
  (is (has "MAIN" (message-of (defram x u8))))
  (is (has "fixed places: F calls G calls F" (message-of (defroutine main () (f)) (defroutine f () (g)) (defroutine g () (f)))))
  (is (has "convert it with (u8" (message-of (defram w u16) (defram b u8) (defroutine main () (setf b w)))))
  (is (has "In MAIN" (message-of (defroutine main () (setf nothing 1)))))
  (is (has "0 is not false" (message-of (defram b u8) (defroutine main () (when b (setf b 1))))))
  (is (has "does not fit" (message-of (defram b u8) (defroutine main () (setf b 256)))))
  (is (has "using (u16" (message-of (defram b u8) (defroutine main () (poke (+ #x9C00 b) 1)))))
  (is (has "In (say \"Hi You\"): Too long" (message-of (defgbmacro say (text) (error "Too long")) (defroutine main () (if t (say "Hi You"))))))
  (is (has "2 arguments, not 1" (message-of (defroutine f ((a u8) (b u8))) (defroutine main () (f 1)))))
  (is (has "outside" (message-of (defram a (array u8 4)) (defroutine main () (setf (aref a 4) 1)))))
  (is (has "in the ROM" (message-of (defdata a u8 '(1 2)) (defroutine main () (setf (aref a 1) 1)))))
  (is (has "too big" (message-of (defdata big u8 (make-list 33000 :initial-element 1)) (defroutine main ()))))
  (is (has "run-time library" (message-of (defroutine print-at ()) (defroutine main ()))))
  (is (has "both by MAIN and by an interrupt" (message-of (defroutine main () (f 1)) (defroutine f ((x u8))) (defroutine tick () (:interrupt :vblank) (f 2))))))

(deftest gameboy-tiles-from-a-picture
  (let ((image (make-image 8 8 (rgb 255 255 255))) (file "build/gameboy-test.png"))
    (image-fill-rect image 0 0 2 8 (rgb 0 0 0))
    (image-fill-rect image 2 0 1 8 (rgb 100 100 100))
    (write-png-file file image)
    (let ((gameboy::*game* nil))
      (defgame test)
      (eval `(deftiles picture (:png ,file)))
      (is-equal '(#xC0 #xE0 #xC0 #xE0) (subseq (car (gameboy::%game-tiles gameboy::*game*)) 0 4)))
    (delete-file file)))

(deftest gameboy-written-files-and-listing
  (let* ((file "build/gameboy-test.gb") (rom (with-test-game (defram speed u8) (defroutine main () (setf speed 3)))) (sym "build/gameboy-test.sym"))
    (is (has "bytes of code" (with-output-to-string (*standard-output*) (write-rom file :rom rom))))
    (with-open-file (i file :direction :input) (is-equal 32768 (file-length i)))
    (is (with-open-file (i sym :direction :input) (loop for l = (read-line i nil) while l thereis (has " SPEED" l))))
    (is (has "ld [SPEED], a" (with-output-to-string (s) (rom-listing rom 'main s))))
    (delete-file file) (delete-file sym)))

(deftest gameboy-manual
  (is (find-document :gameboy-manual)))

;;; ---- random expressions ----------------------------------------------------------------------------------------------------------
;;; Each expression is made twice, for the Game Boy and for Lisp, where WRAP does what the type's size does.

(defun wrap (ty n)
  (let* ((bits (if (member ty '(u8 i8)) 8 16)) (r (logand n (- (ash 1 bits) 1))))
    (if (and (member ty '(i8 i16 fix)) (logbitp (- bits 1) r)) (- r (ash 1 bits)) r)))

(defvar *seed* 1)
(defun rnd (n) (setq *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648)) (mod (ash *seed* -8) n))
(defun pick (l) (nth (rnd (length l)) l))
(defun random-value (ty) (wrap ty (if (= (rnd 3) 0) (pick '(0 1 2 -1 127 128 129 255 256 257 32767 32768 32769 65535)) (rnd 65536))))
(defun literal (ty v) (if (member ty '(fix ufix)) (/ v 256) v))

(defparameter *types* '(u8 i8 u16 i16 fix ufix))
(defun var-name (ty kind) (intern (format nil "~A-~A" ty kind)))

(defun random-expression (ty depth vars)
  "An expression of type TY and the Lisp form with the same value (fixed-point numbers as integers)."
  (flet ((sub (&optional other) (multiple-value-list (random-expression (or other ty) (- depth 1) vars))))
    (if (or (= depth 0) (= (rnd 8) 0))
        (let ((v (random-value ty)))
          (case (rnd 5)
            (0 (values (list (var-name ty 'id) (literal ty v)) v))
            (1 (values (list ty (literal ty v)) v))
            (2 (values (list 'aref (var-name ty 'table) 'one) (cdr (assoc (var-name ty 'table) vars))))
            (t (let ((n (var-name ty (pick '(local global))))) (values n (cdr (assoc n vars)))))))
        (let ((fix (member ty '(fix ufix))) (bits (if (member ty '(u8 i8)) 8 16)))
          (case (rnd 11)
            ((0 1 2) (let ((op (pick '(+ - logand logior logxor))) (a (sub)) (b (sub)))
                       (values (list op (car a) (car b)) `(wrap ',ty (,op ,(cadr a) ,(cadr b))))))
            (3 (let ((a (sub)) (b (sub)))
                 (values (list '* (car a) (car b)) `(wrap ',ty ,(if fix `(truncate (* ,(cadr a) ,(cadr b)) 256) `(* ,(cadr a) ,(cadr b)))))))
            (4 (let ((k (- (rnd (* 2 bits)) bits)) (a (sub))) (values (list 'ash (car a) k) `(wrap ',ty (ash ,(cadr a) ,k)))))
            (5 (let ((a (sub)) (n (sub 'u8)) (left (= (rnd 2) 0)))
                 (values (list 'ash (car a) (if left `(logand ,(car n) 7) `(- (logand ,(car n) 7))))
                         `(wrap ',ty (ash ,(cadr a) ,(if left `(logand ,(cadr n) 7) `(- (logand ,(cadr n) 7))))))))
            ((6 7) (let* ((cty (pick *types*)) (op (pick '(= /= < > <= >=))) (c (sub cty)) (d (if (= (rnd 3) 0) (let ((v (random-value cty))) (list (literal cty v) v)) (sub cty))) (a (sub)) (b (sub)))
                     (values `(if (,op ,(car c) ,(car d)) ,(car a) ,(car b)) `(if (,op ,(cadr c) ,(cadr d)) ,(cadr a) ,(cadr b)))))
            (8 (let* ((from (pick *types*)) (a (sub from)) (from-fix (member from '(fix ufix))))
                 (values (list ty (car a)) `(wrap ',ty ,(cond ((eq (and fix t) (and from-fix t)) (cadr a)) (fix `(* 256 ,(cadr a))) (t `(ash ,(cadr a) -8)))))))
            (9 (if fix (sub-values (sub))
                   (let ((op (pick '(truncate rem))) (a (sub)) (b (sub)))
                     (values `(,op ,(car a) (logior ,(car b) 1)) `(wrap ',ty (,op ,(cadr a) (logior ,(cadr b) 1)))))))
            (t (let ((op (pick '(min max))) (a (sub)) (b (sub))) (values (list op (car a) (car b)) (list op (cadr a) (cadr b))))))))))
(defun sub-values (l) (values (car l) (cadr l)))

(defun random-game (seed count &optional banked)
  "Define a game that computes COUNT random expressions into OUT; returns the Lisp forms and the source, for reports.  BANKED: its
tables are in the ROM, and an interrupt routine reads one of them."
  (setq *seed* seed)
  (eval (if banked `(defgame random :font nil :size ,(if (eq banked :code) 512 64)) '(defgame random :font nil)))
  (let ((vars nil) (lets nil) (forms nil))
    (eval `(defram out (array u16 ,count)))
    (eval '(defram one u8 1))
    (dolist (ty *types*)
      (let ((g (random-value ty)) (l (random-value ty)) (e (random-value ty)))
        (setq vars (list* (cons (var-name ty 'global) g) (cons (var-name ty 'local) l) (cons (var-name ty 'table) e) vars))
        (push (list (var-name ty 'local) ty (literal ty l)) lets)
        (eval `(defram ,(var-name ty 'global) ,ty ,(literal ty g)))
        (eval `(,(if banked 'defdata 'defram) ,(var-name ty 'table) (array ,ty 3) ',(list (literal ty 1) (literal ty e) 0)))
        (eval `(defroutine ,(var-name ty 'id) ((x ,ty)) (:returns ,ty) (let ((y x)) y)))))
    (dotimes (i count)
      (let ((ty (pick *types*)))
        (multiple-value-bind (gb lisp) (random-expression ty (+ 1 (rnd 3)) vars)
          (let ((raw (if (member ty '(fix ufix)) `(raw ,gb) gb)))
            (eval `(defroutine ,(intern (format nil "T~D" i)) () (let ,lets (setf (aref out ,i) (u16 ,raw)))))
            (push (list i lisp gb) forms)))))
    (when banked
      (eval '(defdata ticks u16 '(1 256)))
      (eval '(defram ticked u16))
      (eval '(defram tick-count u16))
      (eval '(defroutine tick () (:interrupt :vblank) (incf tick-count) (incf ticked (aref ticks (logand frame-count 1))))))
    (eval `(defroutine main () ,@(loop for i below count collect (list (intern (format nil "T~D" i))))))
    (nreverse forms)))

(defun random-game-differences (seed count &optional banked)
  (let* ((gameboy::*game* nil) (gameboy::*%move-everything* banked) (*package* (find-package "GB-USER")) (forms (random-game seed count banked))
         (rom (build-rom)) (m (run-rom rom :every (and banked 97))))
    (when banked
      (is-equal 7 (length (gameboy::%rom-moved rom)))
      (is (> (rom-peek16 m rom "TICK-COUNT") 20))
      ;; the routine reads 1 and 256 in turn
      (let ((n (rom-peek16 m rom "TICK-COUNT"))) (is-equal (logand 65535 (+ (floor n 2) (* 256 (ceiling n 2)))) (rom-peek16 m rom "TICKED"))))
    (loop for (i lisp gb) in forms
          for want = (logand 65535 (eval lisp)) for got = (rom-peek16 m rom "OUT" (* 2 i))
          unless (= want got) collect (list :seed seed :number i :form gb :lisp want :game-boy got))))

(deftest gameboy-random-expressions-agree-with-lisp
  (dolist (seed '(1 2 3 4)) (is-equal nil (random-game-differences seed 50))))

;;; ---- larger cartridges and saving ------------------------------------------------------------------------------------------------

(deftest gameboy-random-expressions-with-tables-in-other-banks
  (dolist (seed '(5 6)) (is-equal nil (random-game-differences seed 50 t))))

(defmacro with-everything-moved (&body body) `(let ((gameboy::*%move-everything* t)) ,@body))

(deftest gameboy-large-cartridges
  (dolist (size '(64 128 256))
    ;; 8 tables of 6000 bytes, or 16 or 30 of them: every byte arrives, with interrupts all the time
    (let* ((count (ecase size (64 8) (128 16) (256 30))) (names (loop for i below count collect (intern (format nil "DATA~D" i) "GB-USER")))
           (rom (let ((gameboy::*game* nil) (*package* (find-package "GB-USER")))
                  (eval `(defgame large :size ,size))
                  (loop for n in names for i from 0
                        do (eval `(defdata ,n u8 (loop for j below 6000 collect (mod (+ (* j ,(+ 3 (* 2 i))) ,i) 251)))))
                  (eval `(defram sums (array u16 ,count)))
                  (eval '(defram index u16))
                  (eval '(defroutine tick () (:interrupt :vblank) (incf ticks (aref data1 7))))
                  (eval '(defram ticks u8))
                  (eval `(defroutine main ()
                           ,@(loop for n in names for i from 0
                                   collect `(progn (setf index ,(* 11 i))
                                                   (while (< index 6000) (incf (aref sums ,i) (aref ,n index)) (incf index 97))))))
                  (build-rom)))
           (m (run-rom rom :every 53)))
      (is-equal (* size 1024) (length (gameboy::%rom-bytes rom)))
      (is-equal (list #x19 (ecase size (64 1) (128 2) (256 3)) 0) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))
      (is (gameboy::%rom-moved rom))
      (is (< (length (gameboy::%rom-moved rom)) (+ count 2)))              ; what fits stays beside the code
      (is-equal (loop for i below count collect (logand 65535 (loop for j from (* 11 i) below 6000 by 97 sum (mod (+ (* j (+ 3 (* 2 i))) i) 251))))
                (loop for i below count collect (rom-peek16 m rom "SUMS" (* 2 i)))))))

(deftest gameboy-largest-cartridges
  ;; a table of 16 KB, whose elements say which it is, in every bank that can have one: each is found in its own
  (dolist (size '(512 1024 2048))
    (let* ((count (- (floor size 16) 2)) (names (loop for i below count collect (intern (format nil "BIG~D" i) "GB-USER")))
           (rom (let ((gameboy::*game* nil) (*package* (find-package "GB-USER")))
                  (eval `(defgame largest :size ,size :font nil))
                  (loop for n in names for i from 0 do (gameboy::%define-data n :u8 (append (make-list 16383 :initial-element (- 255 i)) (list i))))
                  (eval `(defram firsts (array u8 ,count)))
                  (eval `(defram lasts (array u8 ,count)))
                  (eval '(defram at u16 16383))
                  (eval `(defroutine main ()
                           ,@(loop for n in names for i from 0 collect `(setf (aref firsts ,i) (aref ,n 0) (aref lasts ,i) (aref ,n at)))))
                  (build-rom)))
           (m (run-rom rom :every 53)))
      (is-equal (* size 1024) (length (gameboy::%rom-bytes rom)))
      (is-equal (list #x19 (ecase size (512 4) (1024 5) (2048 6)) 0) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))
      (is-equal (loop for i below count collect (- 255 i)) (loop for i below count collect (rom-peek m rom "FIRSTS" i)))
      (is-equal (loop for i below count collect i) (loop for i below count collect (rom-peek m rom "LASTS" i))))))

(defun library-with-tables (size)
  "What the library's table forms leave in video memory, and in an array."
  (let* ((gameboy::*game* nil) (*package* (find-package "GB-USER"))
         (rom (progn
                (eval `(defgame tables :size ,size))
                (eval '(deftiles always "33333333" "........" "........" "........" "........" "........" "........" "........"))
                (dolist (s '((forest "#" "-") (cave "+" "."))) 
                  (loop for c in (cdr s) for i from 0
                        do (eval `(deftiles ,(intern (format nil "~A-~D" (car s) i)) (:set ,(car s))
                                    ,@(loop repeat 8 collect (make-string 16 :initial-element (char c 0)))))))
                (eval '(defmap room ((#\# always) (#\. 32)) "#.#" ".#."))
                (eval '(deftexts lines "ZERO" "" "TWO IS LONGER" "3"))
                (eval '(defdata words u16 '(1 2 300 40000)))
                (eval '(defram copy (array u16 5)))
                (eval '(defram letter u8))
                (eval '(defroutine main ()
                        (draw-map room 1 2) (print-text 3 4 lines 2) (print-text 0 5 lines 1) (print-text 0 6 lines 3)
                        (setf letter (text-char lines 2 4))
                        (copy-table words copy)
                        (load-tiles forest)                       ; with the screen on
                        (wait-frame) (wait-frame)
                        (screen-off) (load-tiles cave) (screen-on)))
                (build-rom)))
         (m (run-rom rom :every 211)))
    (list (length (gameboy::%rom-moved rom))
          (loop for a from #x8200 to #x9C00 collect (cpu-rd m a))
          (loop for i below 5 collect (rom-peek16 m rom "COPY" (* 2 i)))
          (rom-peek m rom "LETTER"))))

(deftest gameboy-library-reads-tables-in-other-banks
  (let ((near (library-with-tables 32)) (far (with-everything-moved (library-with-tables 64)))
        (scattered (let ((gameboy::*%move-everything* :code)) (library-with-tables 512))))
    (is-equal 0 (car near))
    (is (equal far scattered))
    (is-equal 8 (car far))                         ; the letters, the tiles, two sets, the map, two for the texts and the words
    (is (equal (cdr near) (cdr far)))
    (is-equal '((1 2 300 40000 0) 73) (cddr far))
    (let ((video (cadr far)))
      (flet ((at (a n) (subseq video (- a #x8200) (+ (- a #x8200) n))))
        (is-equal (map 'list #'char-code "TWO IS LONGER") (at (+ #x9800 (* 4 32) 3) 13))
        (is-equal '(255 255 0 0) (at #x8800 4))
        (is-equal '(0 255 0 255) (at (+ #x8000 (* 16 254)) 4))          ; the cave's first picture is where the forest's was
        (is-equal '(0 0 0 0) (at (+ #x8000 (* 16 252)) 4))))))

;; code in several banks

(deftest gameboy-random-expressions-with-code-in-other-banks
  ;; every routine that can be is in a bank of its own, as long as there are any, and interrupts come all the time
  (dolist (seed '(7 8 9)) (is-equal nil (random-game-differences seed 50 :code))))

(defun large-code-game (size routines &optional (statements 60))
  "A game whose ROUTINES have about 27 bytes for each of their STATEMENTS."
  (eval `(defgame code :size ,size :font nil))
  (eval `(defram results (array u16 ,routines)))
  (eval '(defram total u16))
  (eval '(defram ticks u16))
  (eval '(defdata steps u8 '(1 2 3 4)))
  (eval '(defroutine tick () (:interrupt :vblank) (count-tick (aref steps 1))))
  (eval '(defroutine count-tick ((n u8)) (incf ticks n)))
  (eval '(defroutine twice ((n u16)) (:returns u16) (* n 2)))
  (eval '(defroutine odd ((n u8)) (:returns bool) (logtest n 1)))
  (dotimes (i routines)
    (eval `(defroutine ,(intern (format nil "PART~D" i) "GB-USER") ((n u16)) (:returns u16)
             ,@(loop for k below statements collect `(setf n (logxor (+ n ,(+ 1000 (* 7 i) k)) ,(* 257 (mod (+ i k) 200)))))
             (if (odd ,(mod i 256)) (twice n) ,(if (= i 0) 'n `(+ n (,(intern (format nil "PART~D" (- i (if (= (mod i 10) 0) 10 1))) "GB-USER") 5)))))))
  (eval `(defroutine main ()
           ,@(loop for i below routines collect `(setf (aref results ,i) (,(intern (format nil "PART~D" i) "GB-USER") ,(* 3 i)))))))

(defun large-code-results (routines &optional (statements 60))
  (labels ((part (i n)
             (dotimes (k statements) (setq n (logxor (logand 65535 (+ n 1000 (* 7 i) k)) (* 257 (mod (+ i k) 200)))))
             (logand 65535 (cond ((oddp (mod i 256)) (* n 2)) ((= i 0) n) (t (+ n (part (- i (if (= (mod i 10) 0) 10 1)) 5)))))))
    (loop for i below routines collect (part i (* 3 i)))))

(deftest gameboy-code-in-several-banks
  (dolist (l '((128 50 40) (2048 24 120)))
    (destructuring-bind (size routines statements) l
      (let* ((gameboy::*game* nil) (*package* (find-package "GB-USER")) (rom (progn (large-code-game size routines statements) (build-rom))) (m (run-rom rom :every 89)))
        (is (> (+ (gameboy::%rom-code-size rom) (gameboy::%rom-far-code rom)) 32768))
        (is-equal (large-code-results routines statements) (loop for i below routines collect (rom-peek16 m rom "RESULTS" (* 2 i))))
        (is (> (rom-peek16 m rom "TICKS") 100))
        (is-equal 1 (rom-peek m rom "%BANK"))
        ;; what is small and called often stays where it can be called directly
        (is (< (rom-symbol rom "TWICE") #x4000))
        (is (null (rom-symbol rom "TWICE.far")))
        (is (has "in bank 2" (with-output-to-string (s) (rom-listing rom nil s)))))))
  ;; it fits: nothing changes, whatever the size
  (is (null (gameboy::%rom-far-code (let ((gameboy::*game* nil) (*package* (find-package "GB-USER"))) (large-code-game 64 10) (build-rom)))))
  (flet ((problem (size routines statements)
           (let ((gameboy::*game* nil) (*package* (find-package "GB-USER")))
             (large-code-game size routines statements)
             (handler-case (progn (build-rom) nil) (gb-error (e) (princ-to-string e))))))
    (is (has "code and tables do not fit in the 64 KB cartridge; DEFGAME can make one with :SIZE 128" (problem 64 50 60)))
    (is (has "bytes too long: a routine can have at most 16 KB" (problem 128 3 1500)))))

(defun quoted-text-game (move)
  "The screen of a game that prints texts in quotes, whose address it also passes on, with routines of all kinds."
  (let* ((gameboy::*%move-everything* move) (gameboy::*game* nil) (*package* (find-package "GB-USER"))
         (rom (progn
                (eval '(defgame texts :size 512))
                (eval '(defram length u8))
                (eval '(defram kept u16))
                (eval '(defram sum u16))
                (eval '(defdata pinned u8 '(5 6 7)))
                (eval '(defcode answer () (:returns u8) (ld a 42) (ret)))
                (eval '(defcode by-asm () (:returns u16) (call seven) (ld l a) (ld h 1) (ret)))
                (eval '(defroutine seven () (:returns u8) 7))
                (eval '(defroutine quick ((n u8)) (:returns u8) (:near) (+ n 1)))
                (eval '(defroutine measure ((text u16)) (:returns u8) (let ((n 0)) (while (/= (peek (+ text n)) 0) (incf n)) n)))
                (eval '(defroutine show () (print-at 1 3 "PRINTED") (print-at 1 4 kept) (print-at 2 5 "PRINTED")))
                (eval '(defroutine main ()
                        (setf kept "KEPT")
                        (setf length (+ (measure "MEASURED") (measure kept)))
                        (show)
                        (setf sum (+ (u16 (answer)) (by-asm) (quick 1) (peek (+ (address-of pinned) 2)) (asm-value u8 (call seven))))
                        (print-number 1 6 (* sum 3) 5) (wait-frame) (wait-frame)))
                (build-rom)))
         (m (run-rom rom :every 97)))
    (values (list (rom-peek m rom "LENGTH") (rom-peek16 m rom "SUM") (loop for a from #x9800 below #x9A00 collect (cpu-rd m a))) rom)))

(deftest gameboy-quoted-texts-with-code-in-other-banks
  (multiple-value-bind (scattered rom) (quoted-text-game :code)
    (is-equal (list 12 (+ 42 263 2 7 7)) (subseq scattered 0 2))
    (is-equal (map 'list #'char-code "PRINTED") (subseq (caddr scattered) 97 104))
    (is (equal scattered (quoted-text-game nil)))
    (is (> (gethash "SHOW" (gameboy::%rom-banks rom)) 1))
    (is (null (gethash "QUICK" (gameboy::%rom-banks rom))))
    (is (< (rom-symbol rom "ANSWER") #x4000))))

(deftest gameboy-tables-that-cannot-be-moved
  (macrolet ((large (&body definitions)
               `(let ((gameboy::*game* nil)) (defgame test :size 64) ,@definitions (gameboy::%rom-moved (build-rom)))))
    (with-everything-moved
      (is-equal '("B") (remove "font" (large (defdata a u8 '(1 2)) (defdata b u8 '(1 2)) (defram r u8)
                                             (defroutine main () (setf r (peek (+ (address-of a) 1)) r (aref b 1))))
                               :test #'string=))
      (is-equal '("font") (large (defdata a u8 '(1 2) :near t) (defram r u8) (defroutine main () (setf r (aref a 1)))))
      (is-equal '("font") (large (defdata table u8 '(1 2)) (defroutine main () (asm (ld hl table)))))))
  (flet ((big (n) (make-list n :initial-element 1)))
    (flet ((too-many (size tables)                 ; each fills most of a bank
             (handler-case (let ((gameboy::*game* nil)) (gameboy::%start-game "TEST" t size) (dotimes (i tables) (gameboy::%define-data (intern (format nil "T~D" i)) :u8 (big 12000)))
                             (defroutine main ()) (build-rom) nil)
               (gb-error (e) (princ-to-string e)))))
      (is (has ":SIZE 128" (too-many 64 6)))
      (is (has ":SIZE 256" (too-many 128 10)))
      (is (has ":SIZE 512" (too-many 64 20)))      ; not the next size but one that is enough
      (is-equal nil (too-many 512 20))
      (let ((message (too-many 2048 135))) (is (has "2048 KB" message)) (is (not (has ":SIZE" message)))))
    (is (has "Not moved, because" (handler-case (let ((gameboy::*game* nil)) (defgame test :size 64) (defdata a u8 (big 20000)) (defdata b u8 (big 20000)) (defroutine main ()) (build-rom) nil)
                                    (gb-error (e) (princ-to-string e))))))
  (is (has "32, 64, 128, 256, 512, 1024 or 2048 KB, not 48" (handler-case (let ((gameboy::*game* nil)) (defgame test :size 48) nil) (gb-error (e) (princ-to-string e)))))
  (is (has "in the ROM" (message-of (defdata a u8 '(1 2)) (defroutine main () (setf (aref a 1) 1))))))

(deftest gameboy-other-interrupts-with-banks
  ;; the timer's routine is entered while another bank may be in the window, and must leave it there
  (dolist (gameboy::*%move-everything* '(t :code))
    (let* ((rom (let ((gameboy::*game* nil)) (defgame test :size 128) (defdata a u8 '(1 2 3 4 5 6 7 8)) (defram sum u16) (defram ticks u16)
                  (defroutine tick () (:interrupt :timer) (incf ticks (aref a 0)))
                  (defroutine main () (dotimes (k 40) (dotimes (i 8) (incf sum (aref a i)))))
                  (build-rom)))
           (bytes (gameboy::%rom-bytes rom)) (stop (rom-symbol rom "stop")) (mem (make-array 65536 :initial-element 0)) (m (%cpu mem)) (n 0))
      (replace mem (subseq bytes 0 32768)) (setf (cpu-rom m) bytes)
      (loop until (= (cpu-pc m) stop)
            do (cpu-step m)
               (when (and (cpu-ime m) (>= (incf n) 41)) (setq n 0) (setf (cpu-ime m) nil) (cpu-push m (cpu-pc m)) (setf (cpu-pc m) #x50)))
      (is-equal 1440 (rom-peek16 m rom "SUM"))
      (is (> (rom-peek16 m rom "TICKS") 50)))))

(defun save-rom (start &optional other)
  "A game that notes what it finds saved and saves START more."
  (let ((gameboy::*game* nil) (*package* (find-package "GB-USER")))
    (eval '(defgame test))
    (eval '(defsave gold u16 7))
    (eval '(defram found u8))
    (eval '(defram before u16))
    (eval (if other '(defsave things (array u8 9)) '(defsave things (array u8 8))))
    (eval `(defroutine main ()
             (when (saved-game-p) (incf found))
             (when (load-game) (incf found))
             (setf before gold)
             (incf gold ,start)
             (dotimes (i 8) (setf (aref things i) (lo gold)))
             (save-game)))
    (build-rom)))

(deftest gameboy-saved-games
  (let* ((ram (make-array 8192 :initial-element #xFF)) (rom (save-rom 100)))
    (is-equal '(#x1B 0 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))
    (is-equal 32768 (length (gameboy::%rom-bytes rom)))
    (flet ((result (m) (list (rom-peek m rom "FOUND") (rom-peek16 m rom "BEFORE") (rom-peek16 m rom "GOLD"))))
      (is-equal '(0 7 107) (result (run-rom rom :ram ram)))
      (is-equal '(2 107 207) (result (run-rom rom :ram ram)))
      (is-equal '(2 207 307) (result (run-rom rom :ram ram)))
      ;; one of the copies damaged
      (setf (aref ram 5) (logxor (aref ram 5) 1))
      (is-equal '(2 307 407) (result (run-rom rom :ram ram)))
      (setf (aref ram (+ #x1000 9)) (logxor (aref ram (+ #x1000 9)) 1))
      (is-equal '(2 407 507) (result (run-rom rom :ram ram)))
      ;; both
      (setf (aref ram 5) (logxor (aref ram 5) 1) (aref ram #x1005) (logxor (aref ram #x1005) 1))
      (is-equal '(0 7 107) (result (run-rom rom :ram ram))))
    ;; the cartridge's memory is switched off again, and another version's save is not loaded
    (is (not (cpu-ram-on (run-rom rom :ram ram))))
    (let ((other (save-rom 1 t))) (is-equal 0 (rom-peek (run-rom other :ram ram) other "FOUND")))
    (let ((ram (make-array 8192 :initial-element 0))) (is-equal 0 (rom-peek (run-rom rom :ram ram) rom "FOUND"))))
  (is (has "DEFSAVE" (message-of (defroutine main () (save-game)))))
  (is (has "4092" (message-of (defsave a (array u8 5000)) (defroutine main () (save-game))))))

(deftest gameboy-power-cuts-while-saving
  ;; whenever the power goes, the next start finds the old game or the new one, whole
  (let* ((rom (save-rom 100)) (first (make-array 8192 :initial-element 0)))
    (run-rom rom :ram first)
    (let ((steps (loop for n from 1000 by 1000 thereis (let ((m (run-rom rom :ram (copy-seq first) :power n))) (and (= (cpu-pc m) (rom-symbol rom "stop")) n)))) (seen nil))
      (dotimes (k 45)
        (let ((ram (copy-seq first)))
          (run-rom rom :ram ram :power (- steps (* k 61)))
          (let ((m (run-rom rom :ram ram)))
            (is-equal 2 (rom-peek m rom "FOUND"))
            (pushnew (rom-peek16 m rom "BEFORE") seen))))
      (is-equal '(107 207) (sort seen #'<)))))

(deftest gameboy-tile-sets
  (let ((gameboy::*game* nil))
    (defgame test)
    (deftiles a "########" "########" "########" "########" "########" "########" "########" "########")
    (eval '(deftiles b (:set one) "########" "########" "########" "########" "########" "########" "########" "#......."))
    (eval '(deftiles c (:set one) "----------------" "----------------" "----------------" "----------------" "----------------" "----------------" "----------------" "---------------#"))
    (eval '(deftiles d (:set two) "++++++++" "++++++++" "++++++++" "++++++++" "++++++++" "++++++++" "++++++++" "++++++++"))
    (is-equal '(128 255 253 255) (mapcar #'game-constant '(a b c d)))
    (is-equal "---------------#" (car (last (gameboy::%tile-rows 'c))))
    (is-equal "#......." (car (last (gameboy::%tile-rows 'b))))
    ;; drawn again, it stays where it is
    (gameboy::%define-tiles 'b (loop repeat 8 collect "-+#.-+#.") 'one)
    (is-equal 255 (game-constant 'b))
    (is-equal "-+#.-+#." (car (gameboy::%tile-rows 'b)))
    (is-equal "---------------#" (car (last (gameboy::%tile-rows 'c))))
    (is (has "those of the set ONE" (handler-case (progn (gameboy::%define-tiles 'huge (loop repeat 8 collect (make-string 1008 :initial-element #\.))) nil)
                            (gb-error (e) (princ-to-string e))))))
  (is (has "not a set" (message-of (defroutine main () (load-tiles nowhere))))))

(deftest gameboy-atlas-needs-its-cartridge
  (load "examples/gameboy/atlas.lisp")
  (let ((rom (build-rom)))
    (is-equal '(#x1B 2 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))
    (is (> (- (* 96 1024) (gameboy::%rom-bank-free rom)) 32768))))                       ; more than a 64 KB one has

;;; ---- colours -----------------------------------------------------------------------------------------------------------------------

(defmacro with-color-game (options &body definitions)
  `(let ((gameboy::*game* nil)) (defgame test :color t ,@options) ,@(mapcar (lambda (d) `(eval ',d)) definitions) (build-rom)))
(defmacro color-message (&body definitions)
  `(handler-case (progn (with-color-game () ,@definitions (defroutine main ())) nil) (gb-error (e) (princ-to-string e))))
(defun colors-shown (m number)
  "The four colours of palette NUMBER, 8 to 15 being those of sprites."
  (loop for i below 4 for at = (+ (* 8 number) (* 2 i)) collect (+ (aref (cpu-colors m) at) (* 256 (aref (cpu-colors m) (+ at 1))))))

(defparameter *painted*
  '((defpalette grass "#FFFFFF" (0 255 0) green black)
    (defpalette flame (:only background) white yellow red black)
    (defpalette coat (:only sprites) white "#0000FF" red black)
    (defpalette grass-night (:for grass) "#000000" "#0000FF" blue black)
    (deftiles turf (:palette grass) "########" "########" "########" "########" "########" "########" "########" "########")
    (deftiles fire (:palette flame) "########" "########" "########" "########" "########" "########" "########" "########")
    (deftiles man (:palette coat) "########" "########" "########" "########" "########" "########" "########" "########")
    (deftiles wall (:set inside) (:palette flame) "########" "########" "########" "########" "########" "########" "########" "########")
    (deftiles tree (:palette grass) (:set outside) "########" "########" "########" "########" "########" "########" "########" "########")
    (defmap field ((#\t turf) (#\f fire) (#\. 0)) "tf." ".ft")
    (defram seen bool)
    (defroutine main ()
      (screen-off)
      (load-tiles inside) (set-tile 0 5 wall) (load-tiles outside) (set-tile 1 5 tree)
      (screen-on)
      (draw-map field 0 0) (print-at 4 0 "A") (set-colored-tile 6 0 turf (logior flame +flip-x+ +behind+))
      (set-byte #x9C00 fire)
      (put-sprite 0 10 10 man) (put-sprite 1 10 10 man (logior +flip-y+ 5))
      (setf seen color-screen)
      (wait-frame) (wait-frame))))

(deftest gameboy-colors-of-tiles
  (dolist (size '(32 128))
    (let* ((rom (eval `(with-color-game (:size ,size) ,@*painted*))) (m (run-rom rom :color t)))
      (flet ((tiles (a n) (loop for i below n collect (cpu-rd m (+ a i)))) (attributes (a n) (loop for i below n collect (aref (cpu-vram m) (- (+ a i) #x8000)))))
        (is-equal #x80 (aref (gameboy::%rom-bytes rom) #x143))
        (is-equal 1 (rom-peek m rom "SEEN"))
        (is-equal '(128 129 0 0 65 0 128) (tiles #x9800 7))
        (is-equal '(1 2 0 0 0 0 #xA2) (attributes #x9800 7))
        (is-equal '(0 2 1) (attributes #x9820 3))
        (is-equal '(2 1) (attributes #x98A0 2))              ; the same tile number, in two sets
        (is-equal '(129) (tiles #x9C00 1)) (is-equal '(2) (attributes #x9C00 1))
        (is-equal '(26 18 130 2 26 18 130 #x45) (tiles #xFE00 8))
        (is-equal '(#x7FFF #x03E0) (subseq (colors-shown m 1) 0 2))
        (is-equal '(#x7FFF #x03E0) (subseq (colors-shown m 9) 0 2)) ; grass is also there for sprites
        (is-equal '(#x7FFF #x03E0) (subseq (colors-shown m 9) 0 2))
        (is-equal '(#x7FFF #x7C00) (subseq (colors-shown m 10) 0 2))   ; number 2 is flame in the background and coat in sprites
        (is-equal '(#x7FFF #x56B5 #x294A 0) (colors-shown m 0))))
    ;; the original console has one bank of video memory: the tiles must survive
    (let* ((rom (eval `(with-color-game (:size ,size) ,@*painted*))) (m (run-rom rom)))
      (is-equal 0 (rom-peek m rom "SEEN"))
      (is-equal '(128 129 0 0 65 0 128) (loop for i below 7 collect (cpu-rd m (+ #x9800 i)))))))

(deftest gameboy-changing-colors
  (flet ((shown (n &rest body)
           (let ((rom (eval `(with-color-game () ,@(butlast *painted*) (defroutine main () ,@body (wait-frame) (wait-frame))))))
             (colors-shown (run-rom rom :color t) n))))
    (is-equal '(0 #x7C00) (subseq (shown 1 '(load-palette grass-night)) 0 2))
    (is-equal '(0 #x7C00) (subseq (shown 9 '(load-palette grass-night)) 0 2))
    (is-equal '(#x7FFF #x03E0) (subseq (shown 1 '(load-palette grass-night) '(load-palette grass)) 0 2))
    (is-equal (list #x7FFF #x001F) (subseq (shown 1 '(set-color grass 1 (rgb 255 0 0))) 0 2))
    (is-equal '(0 0 0 0) (shown 1 '(set-brightness 0)))
    (is-equal '(#x7FFF #x7FFF #x7FFF #x7FFF) (shown 1 '(set-brightness 8)))
    (is-equal (list (+ 15 (* 32 15) (* 1024 15)) (* 32 15)) (subseq (shown 1 '(set-brightness 2)) 0 2))
    (is-equal (list #x7FFF (+ 15 (* 32 31) (* 1024 15))) (subseq (shown 1 '(set-brightness 6)) 0 2))
    ;; dimmed first and changed afterwards comes to the same
    (is-equal (shown 1 '(load-palette grass-night) '(set-brightness 3)) (shown 1 '(set-brightness 3) '(load-palette grass-night)))
    ;; a tile without a palette gets one while the game runs
    (let* ((rom (with-color-game () (defpalette ink red red red red) (defroutine main () (set-tile-palette 48 10 ink) (print-at 0 0 "A7") (wait-frame) (wait-frame))))
           (m (run-rom rom :color t)))
      (is-equal '(0 1) (coerce (subseq (cpu-vram m) #x1800 #x1802) 'list)))
    ;; on the original console, greys
    (let ((m (run-rom (with-color-game () (defroutine main () (set-brightness 5))))))
      (is-equal '(#x90 #x90 #x90) (list (cpu-rd m #xFF47) (cpu-rd m #xFF48) (cpu-rd m #xFF49))))))

(deftest gameboy-palettes-from-tables
  (is-equal '(#xFF #x7F #x1F 0 0 #x7C) (color-bytes "#FFFFFF" '(255 0 0) "#0000FF"))
  (let* ((rom (with-color-game (:size 128)
                (defdata colors (array u8 2 8) (append (color-bytes "#FF0000" "#00FF00" "#0000FF" "#FFFFFF") (color-bytes "#0000FF" "#FFFFFF" "#FF0000" "#000000")))
                (defroutine main ()
                  (dotimes (i 8) (setf (aref palette-data (+ 24 i)) (aref colors 0 i) (aref palette-data (+ 64 i)) (aref colors 1 i)))
                  (setf (aref tile-palettes 65) 3)
                  (show-palettes) (print-at 0 0 "AB") (wait-frame) (wait-frame))))
         (m (run-rom rom :color t)))
    (is-equal '(#x001F #x03E0 #x7C00 #x7FFF) (colors-shown m 3))
    (is-equal '(#x7C00 #x7FFF #x001F 0) (colors-shown m 8))
    (is-equal '(3 0) (coerce (subseq (cpu-vram m) #x1800 #x1802) 'list))))

(deftest gameboy-palette-numbers-and-errors
  (let ((gameboy::*game* nil))
    (defgame test :color t)
    (eval '(progn (defpalette a (:only sprites) white white white white) (defpalette b white white white white) (defpalette c (:only background) white white white white)
                  (defpalette d (:for b) black black black black) (defpalette b black black black black) (defpalette default red red red red)))
    (is-equal '(1 2 1 2 0) (mapcar #'game-constant '(a b c d default))))
  (is (has "Too many palettes" (color-message (defpalette a red red red red) (defpalette b red red red red) (defpalette c red red red red) (defpalette d red red red red)
                                 (defpalette e red red red red) (defpalette f red red red red) (defpalette g red red red red) (defpalette h red red red red))))
  (is (has "has 4 colours" (color-message (defpalette a red red red))))
  (is (has "not a colour" (color-message (defpalette a red red red "#12345"))))
  (is (has "not a palette" (color-message (deftiles x (:palette nowhere) "........"))))
  (is (has "something else" (color-message (deftiles x "........" "........" "........" "........" "........" "........" "........" "........") (defpalette x red red red red))))
  (is (has "name of a palette" (color-message (defpalette x red red red red) (deftiles x "........" "........" "........" "........" "........" "........" "........" "........"))))
  (is (has ":color t" (message-of (eval '(defpalette a red red red red)) (defroutine main ()))))
  ;; without colours the header and the library stay as they were
  (is-equal 0 (aref (gameboy::%rom-bytes (with-test-game (defroutine main ()))) #x143))
  (is-equal #xC0 (aref (gameboy::%rom-bytes (let ((gameboy::*game* nil)) (defgame test :color :only) (defroutine main ()) (build-rom))) #x143)))

(deftest gameboy-pictures-choose-their-palettes
  (let ((image (make-image 16 8 (rgb 255 0 0))) (file "build/gameboy-color-test.png"))
    (image-fill-rect image 8 0 8 8 (rgb 0 0 250))
    (image-fill-rect image 8 0 8 1 (rgb 0 0 90))
    (write-png-file file image)
    (let ((gameboy::*game* nil))
      (defgame test :color t)
      (eval `(progn (defpalette warm white "#FFFF00" "#FF0000" "#400000") (defpalette cold white "#00FFFF" "#0000FF" "#000060")
                    (deftiles both (:palette warm cold) (:png ,file))))
      (is-equal '(1 2) (coerce (subseq (gameboy::%game-tile-colors gameboy::*game*) 128 130) 'list))
      (is-equal '("++++++++########" "++++++++++++++++") (subseq (gameboy::%tile-rows 'both) 0 2)))
    (delete-file file)))

(deftest gameboy-lanterns-builds
  (load "examples/gameboy/lanterns.lisp")
  (let ((rom (build-rom)))
    (is-equal '(#x80 0 0 0) (list (aref (gameboy::%rom-bytes rom) #x143) (aref (gameboy::%rom-bytes rom) #x147) (aref (gameboy::%rom-bytes rom) #x148) (aref (gameboy::%rom-bytes rom) #x149)))))

(deftest gameboy-twinbrook-builds
  ;; loading it checks its rooms, doors, texts and songs against each other, and reads greyscale PNG files packed by another program
  (load "examples/gameboy/twinbrook.lisp")
  (is-equal '(160 144) (let ((title (read-png-file "examples/gameboy/twinbrook/title.png"))) (list (image-width title) (image-height title))))
  (let ((rom (build-rom)))
    (is-equal '(#x1B 2 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))
    (is-equal #x80 (aref (gameboy::%rom-bytes rom) #x143))
    (is (> (- (* 96 1024) (gameboy::%rom-bank-free rom)) 32768))))

(deftest gameboy-fittingroom-builds
  ;; loading it draws every piece and checks the lengths of its texts; for the Game Boy Color only, 128 KB, with saved games
  (load "examples/gameboy/fittingroom.lisp")
  (let ((rom (build-rom)))
    (is-equal 131072 (length (gameboy::%rom-bytes rom)))
    (is-equal #xC0 (aref (gameboy::%rom-bytes rom) #x143))
    (is-equal '(#x1B 2 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))))

(deftest gameboy-lanterntide-builds
  ;; loading it checks that every page of the story is reached and has an end after it; for the Game Boy Color only, 128 KB, with saved games
  (load "examples/gameboy/lanterntide.lisp")
  (let ((rom (build-rom)))
    (is-equal 131072 (length (gameboy::%rom-bytes rom)))
    (is-equal #xC0 (aref (gameboy::%rom-bytes rom) #x143))
    (is-equal '(#x1B 2 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))))

(deftest gameboy-bellwarden-builds
  ;; loading it checks that nobody begins a battle in a wall and that the voices of each tune are equally long; as the two above
  (load "examples/gameboy/bellwarden.lisp")
  (let ((rom (build-rom)))
    (is-equal 262144 (length (gameboy::%rom-bytes rom)))
    (is-equal #xC0 (aref (gameboy::%rom-bytes rom) #x143))
    (is-equal '(#x1B 3 2) (coerce (subseq (gameboy::%rom-bytes rom) #x147 #x14A) 'list))))

(deftest gameboy-example-games-build
  ;; every game of the guide "Writing Game Boy Games in NeoGenera", and each step of its tutorial
  (dolist (name '("bricks" "stars" "patrol" "hopper" "crates" "ember"
                  "tutorial/step1" "tutorial/step2" "tutorial/step3" "tutorial/step4" "tutorial/step5"))
    (load (format nil "examples/gameboy/~A.lisp" name))
    (is (= 32768 (length (gameboy::%rom-bytes (build-rom)))))
    ;; and as larger cartridges, with every table that can be moved in another bank
    (setf (gameboy::%game-size gameboy::*game*) 64)
    (with-everything-moved (is (= 65536 (length (gameboy::%rom-bytes (build-rom))))))))
