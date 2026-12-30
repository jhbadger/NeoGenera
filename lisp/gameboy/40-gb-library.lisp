;;;; 40-gb-library.lisp -- the Game Boy Tool Kit's run-time library, written in its own language, and DEFGAME's start.
;;;;
;;;; Each game gets a fresh copy of the definitions; what it doesn't use isn't compiled.  Routines whose names start with % are for the
;;;; compiler: they compute in registers and have no variables, so interrupt routines can use them too.

(in-package :gameboy)

(defparameter *%hardware*
  '((rp1 #xFF00) (rsb #xFF01) (rsc #xFF02) (rdiv #xFF04) (rtima #xFF05) (rtma #xFF06) (rtac #xFF07) (rif #xFF0F)
    (rnr10 #xFF10) (rnr11 #xFF11) (rnr12 #xFF12) (rnr13 #xFF13) (rnr14 #xFF14) (rnr21 #xFF16) (rnr22 #xFF17) (rnr23 #xFF18) (rnr24 #xFF19)
    (rnr30 #xFF1A) (rnr31 #xFF1B) (rnr32 #xFF1C) (rnr33 #xFF1D) (rnr34 #xFF1E) (rnr41 #xFF20) (rnr42 #xFF21) (rnr43 #xFF22) (rnr44 #xFF23)
    (rnr50 #xFF24) (rnr51 #xFF25) (rnr52 #xFF26)
    (rlcdc #xFF40) (rstat #xFF41) (rscy #xFF42) (rscx #xFF43) (rly #xFF44) (rlyc #xFF45) (rbgp #xFF47) (robp0 #xFF48) (robp1 #xFF49)
    (rwy #xFF4A) (rwx #xFF4B) (rie #xFFFF))
  "The hardware registers, as byte variables.")

(defparameter *%buttons* '((:a . 1) (:b . 2) (:select . 4) (:start . 8) (:right . 16) (:left . 32) (:up . 64) (:down . 128)))

(defun %button-mask (names)
  (reduce #'logior (mapcar (lambda (n) (or (cdr (assoc n *%buttons*)) (%fail "~A is not a button" n))) names)))

(defun %pool-size (name)
  (let ((p (gethash name (%game-consts *game*)))) (if (and (consp p) (eq (car p) :pool)) (cadr p) (%fail "~A is not a pool" name))))
(defun %pool-field (pool field) (intern (format nil "~A-~A" (symbol-name pool) (symbol-name field)) :keyword))

(defun %tone-register (hz)
  (let ((n (round (- 2048 (/ 131072 (rational hz)))))) (if (<= 0 n 2047) n (%fail "The Game Boy cannot play ~A Hz (64 is the lowest)" hz))))

(defun %text-starts (texts)
  (let ((starts (intern (format nil "~A-STARTS" texts) :keyword)))
    (unless (%find-object starts) (%fail "~A is not a table made by DEFTEXTS" texts))
    starts))

(defun %save-layout ()
  "Where the variables of DEFSAVE start, how many bytes they are and a signature, which changes when any of them does, so that a
game never loads what another version saved."
  (let ((saved (%saved-objects)) (n 0) (signature 1))
    (unless saved (%fail "There is nothing to save: DEFSAVE defines the variables SAVE-GAME keeps"))
    (dolist (o saved)
      (setq n (+ n (%object-bytes o)))
      (loop for c across (format nil "~A ~A ~S;" (%object-label o) (symbol-name (%object-type o)) (%object-dims o))
            do (setq signature (mod (+ (* signature 31) (char-code c)) 65521))))
    (when (> n 4092) (%fail "The variables of DEFSAVE have ~D bytes, and a save holds 4092" n))
    (list (list :%address (%object-name (car saved))) n (+ signature 1))))

(defparameter *%library*
  '(;; the sprite table must be first: the hardware copies it from a multiple of 256
    (defram oam (array u8 160))
    (defram %queue (array u8 120)) (defram %queued u8) (defram %new-frame bool)
    (defram frame-count u8) (defram scroll-x u8) (defram scroll-y u8)
    (defram pad u8) (defram pad-pressed u8) (defram random-seed u16)

    ;; ---- memory (used by the start-up code) ----
    (defcode %copy ()                             ; BC bytes from HL to DE
      next (ld a (hl+)) (ld (de) a) (inc de) (dec bc) (ld a b) (or c) (jr nz next) (ret))
    (defcode %clear ()                            ; BC bytes at HL; also runs before there is a stack to speak of
      next (xor a) (ld (hl+) a) (dec bc) (ld a b) (or c) (jr nz next) (ret))

    ;; ---- other banks of the ROM ----
    ;; Bank 1 is in the window at 4000 except while one of these reads another.  %BANK says which it is, and is stored first, so that
    ;; an interrupt routine can put back the bank it found.  These three must be below 4000 themselves.
    (defcode %far-byte ()                         ; A = the byte at HL in bank A
      (ld (mem %bank) a) (ld (mem #x2000) a) (ld l (hl)) (ld a 1) (ld (mem %bank) a) (ld (mem #x2000) a) (ld a l) (ret))
    (defcode %far-word ()                         ; HL = the word at HL in bank A
      (ld (mem %bank) a) (ld (mem #x2000) a) (ld a (hl+)) (ld h (hl)) (ld l a) (ld a 1) (ld (mem %bank) a) (ld (mem #x2000) a) (ret))
    (defcode %far-copy ((bank u8) (from u16) (to u16) (n u16))
      (ld a (mem from)) (ld l a) (ld a (mem (+ from 1))) (ld h a) (ld a (mem to)) (ld e a) (ld a (mem (+ to 1))) (ld d a)
      (ld a (mem n)) (ld c a) (ld a (mem (+ n 1))) (ld b a)
      (ld a (mem bank)) (ld (mem %bank) a) (ld (mem #x2000) a) (call %copy)
      (ld a 1) (ld (mem %bank) a) (ld (mem #x2000) a) (ret))
    ;; When routines are in several banks, a call from one bank to another goes through this.  Arguments are in memory, so all registers
    ;; are free on the way in; the result in A or HL is kept on the way out.
    (defcode %far-call ()                         ; call the routine at HL in bank A
      (ld b a) (ld a (mem %bank)) (push af) (ld a b) (ld (mem %bank) a) (ld (mem #x2000) a) (call enter)
      (pop bc) (ld c a) (ld a b) (ld (mem %bank) a) (ld (mem #x2000) a) (ld a c) (ret)
      enter (jp hl))
    (defcode %near-copy ((from u16) (to u16) (n u16))
      (ld a (mem from)) (ld l a) (ld a (mem (+ from 1))) (ld h a) (ld a (mem to)) (ld e a) (ld a (mem (+ to 1))) (ld d a)
      (ld a (mem n)) (ld c a) (ld a (mem (+ n 1))) (ld b a) (jp %copy))
    (defgbmacro copy-table (table array)
      (let* ((from (%need-object table)) (to (%need-object array)) (n (%object-bytes from)))
        (when (%object-rom to) (%fail "~A is in the ROM and cannot be changed" array))
        (unless (<= n (%object-bytes to)) (%fail "~A has ~D bytes and ~A only ~D" table n array (%object-bytes to)))
        (if (%far-p from)
            (list :%far-copy (list :%bank-of table) (list :%address table) (list :%address array) n)
            (list :%near-copy (list :%address table) (list :%address array) n))))

    ;; ---- arithmetic the processor lacks ----
    (defcode %mul8 ()                             ; A = A * C
      (ld d a) (xor a) (ld b 8)
      next (add a) (sla c) (jr nc skip) (add d) skip (dec b) (jr nz next) (ret))
    (defcode %mul16 ()                            ; HL = HL * DE
      (ld b h) (ld c l) (ld hl 0) (ld a 16)
      next (add hl hl) (sla e) (rl d) (jr nc skip) (add hl bc) skip (dec a) (jr nz next) (ret))
    (defcode %div8 ()                             ; A = A / C, B = remainder
      (ld d a) (xor a) (ld b 8)
      next (sla d) (rla) (jr c fits) (cp c) (jr c skip) fits (sub c) (inc d) skip (dec b) (jr nz next)
      (ld b a) (ld a d) (ret))
    (defcode %div16 ()                            ; HL = HL / DE, DE = remainder
      (ld b h) (ld c l) (ld hl 0) (ld a 16)
      next (push af) (sla c) (rl b) (rl l) (rl h) (jr c fits)
      (ld a l) (sub e) (ld a h) (sbc d) (jr c skip)
      fits (ld a l) (sub e) (ld l a) (ld a h) (sbc d) (ld h a) (inc c)
      skip (pop af) (dec a) (jr nz next)
      (ld d h) (ld e l) (ld h b) (ld l c) (ret))
    (defcode %negate () (xor a) (sub l) (ld l a) (sbc a) (sub h) (ld h a) (ret))
    (defcode %absolute ()                         ; HL and DE made positive
      (bit 7 d) (jr z hl-next) (xor a) (sub e) (ld e a) (sbc a) (sub d) (ld d a)
      hl-next (bit 7 h) (ret z) (jp %negate))
    (defcode %sdiv16 ()
      (ld a h) (xor d) (push af) (call %absolute) (call %div16) (pop af) (rla) (ret nc) (jp %negate))
    (defcode %srem16 ()
      (ld a h) (push af) (call %absolute) (call %div16) (ld h d) (ld l e) (pop af) (rla) (ret nc) (jp %negate))
    (defcode %ufixmul ()                          ; HL = HL * DE / 256
      (ld b h) (ld c l) (push de) (ld hl 0) (xor a) (ld d 8)
      low (add hl hl) (rla) (sla e) (jr nc skip) (add hl bc) (adc 0) skip (dec d) (jr nz low)
      (pop de) (ld l h) (ld h a) (push hl) (ld hl 0) (ld a 8)
      high (add hl hl) (sla d) (jr nc skip2) (add hl bc) skip2 (dec a) (jr nz high)
      (pop bc) (add hl bc) (ret))
    (defcode %fixmul ()
      (ld a h) (xor d) (push af) (call %absolute) (call %ufixmul) (pop af) (rla) (ret nc) (jp %negate))

    ;; ---- frames and buttons ----
    (defcode wait-frame ()
      wait (halt) (nop) (ld a (mem %new-frame)) (or a) (jr z wait) (xor a) (ld (mem %new-frame) a)
      (ld a #x20) (ld (mem rp1) a) (ld a (mem rp1)) (ld a (mem rp1)) (cpl) (and #x0F) (swap a) (ld b a)
      (ld a #x10) (ld (mem rp1) a) (ld a (mem rp1)) (ld a (mem rp1)) (ld a (mem rp1)) (ld a (mem rp1)) (cpl) (and #x0F) (or b) (ld b a)
      (ld a #x30) (ld (mem rp1) a)
      (ld a (mem pad)) (cpl) (and b) (ld (mem pad-pressed) a) (ld a b) (ld (mem pad) a) (ret))
    (defgbmacro held (&rest buttons) (list :logtest :pad (%button-mask buttons)))
    (defgbmacro pressed (&rest buttons) (list :logtest :pad-pressed (%button-mask buttons)))

    ;; ---- the screen ----
    (defroutine screen-off ()
      (when (logtest rlcdc #x80) (wait-frame) (asm (di)) (while (< rly 144)) (setf rlcdc (logand rlcdc #x7F)) (asm (ei))))
    (defroutine screen-on () (setf rlcdc (logior rlcdc #x80)))
    (defroutine set-byte ((address u16) (value u8))
      "Write to video memory: at once when the screen is off, otherwise in the next vertical blank."
      (if (logtest rlcdc #x80)
          (progn
            (while (>= %queued 40) (asm (halt) (nop)))
            (asm (di))
            (let ((i (* %queued 3)))
              (setf (aref %queue i) (lo address) (aref %queue (+ i 1)) (hi address) (aref %queue (+ i 2)) value))
            (incf %queued)
            (asm (ei)))
          (poke address value)))
    (defroutine set-tile ((x u8) (y u8) (tile u8))
      (set-byte (+ #x9800 (* (u16 (logand y 31)) 32) (logand x 31)) tile))
    (defroutine fill-tiles ((x u8) (y u8) (width u8) (height u8) (tile u8))
      (dotimes (j height) (dotimes (i width) (set-tile (+ x i) (+ y j) tile))))
    (defroutine %draw-map ((address u16) (x u8) (y u8) (width u8) (height u8))
      (dotimes (j height) (dotimes (i width) (set-tile (+ x i) (+ y j) (peek address)) (incf address))))
    (defroutine %draw-far-map ((bank u8) (address u16) (x u8) (y u8) (width u8) (height u8))
      (dotimes (j height) (dotimes (i width) (set-tile (+ x i) (+ y j) (%far-peek bank address)) (incf address))))
    (defgbmacro draw-map (map x y)
      (let ((size (list x y (list :array-dimension map 1) (list :array-dimension map 0))))
        (if (%far-p (%need-object map))
            (list* :%draw-far-map (list :%bank-of map) (list :%address map) size)
            (list* :%draw-map (list :%address map) size))))
    (defroutine %load-tiles ((from u16) (to u16) (n u16))
      (if (logtest rlcdc #x80)
          (while (> n 0) (set-byte to (peek from)) (incf to) (incf from) (decf n))
          (%near-copy from to n)))
    (defroutine %load-far-tiles ((bank u8) (from u16) (to u16) (n u16))
      (if (logtest rlcdc #x80)
          (while (> n 0) (set-byte to (%far-peek bank from)) (incf to) (incf from) (decf n))
          (%far-copy bank from to n)))
    (defgbmacro load-tiles (set)
      (let ((o (%tileset-object (or (%tileset set) (%fail "~A is not a set of tiles; DEFTILES makes one with (:set ~(~A~))" set set))))
            (to (+ #x8000 (* 16 (%tileset-next (%tileset set))))))
        (if (%far-p o)
            (list :%load-far-tiles (list :%bank-of-label (%object-label o)) (list :%label (%object-label o)) to (%object-bytes o))
            (list :%load-tiles (list :%label (%object-label o)) to (%object-bytes o)))))
    (defroutine clear-screen () (fill-tiles 0 0 20 18 0))

    ;; ---- text ----
    (defroutine print-at ((x u8) (y u8) (text u16))
      (let ((c (peek text))) (while (/= c 0) (set-tile x y c) (incf x) (incf text) (setf c (peek text)))))
    (defroutine print-number ((x u8) (y u8) (n u16) (digits u8))
      (while (> digits 0)
        (decf digits)
        (set-tile (+ x digits) y (+ 48 (u8 (rem n 10))))
        (setf n (truncate n 10))))

    (defroutine %print-far ((bank u8) (x u8) (y u8) (text u16))
      (let ((c (%far-peek bank text))) (while (/= c 0) (set-tile x y c) (incf x) (incf text) (setf c (%far-peek bank text)))))
    (defgbmacro print-text (x y texts i)
      (let ((from (list :+ (list :%address texts) (list :aref (%text-starts texts) i))))
        (if (%far-p (%need-object texts)) (list :%print-far (list :%bank-of texts) x y from) (list :print-at x y from))))
    (defgbmacro text-char (texts i n) (list :aref texts (list :+ (list :aref (%text-starts texts) i) n)))

    ;; ---- saving, in the cartridge's battery-backed memory ----
    ;; Two copies, each a signature that depends on what is saved, a checksum and the bytes.  Whenever the power goes, one is whole.
    (defroutine %save-copy ((to u16) (from u16) (n u16) (signature u16))
      (let ((s1 (lo signature)) (s2 (hi signature)) (at u16 (+ to 4)))
        (setf (peek16 to) 0)
        (dotimes (i n) (let ((v (peek from))) (poke at v) (incf s1 v) (incf s2 s1)) (incf from) (incf at))
        (poke (+ to 2) s1) (poke (+ to 3) s2)
        (setf (peek16 to) signature)))
    (defroutine %good-copy ((at u16) (n u16) (signature u16)) (:returns bool)
      (let ((s1 (lo signature)) (s2 (hi signature)) (from u16 (+ at 4)))
        (dotimes (i n) (incf s1 (peek from)) (incf s2 s1) (incf from))
        (and (= (peek16 at) signature) (= (peek (+ at 2)) s1) (= (peek (+ at 3)) s2))))
    (defroutine %open-save () (poke 0 10) (poke #x4000 0))
    (defroutine %close-save () (poke 0 0))
    (defroutine %save-game ((from u16) (n u16) (signature u16))
      (%open-save)
      ;; the good copy is written last
      (if (%good-copy #xA000 n signature)
          (progn (%save-copy #xB000 from n signature) (%save-copy #xA000 from n signature))
          (progn (%save-copy #xA000 from n signature) (%save-copy #xB000 from n signature)))
      (%close-save))
    (defroutine %find-save ((n u16) (signature u16)) (:returns u16)
      (%open-save)
      (cond ((%good-copy #xA000 n signature) #xA000) ((%good-copy #xB000 n signature) #xB000) (t 0)))
    (defroutine %load-game ((to u16) (n u16) (signature u16)) (:returns bool)
      (let* ((from (%find-save n signature)) (found (/= from 0)))
        (when found
          (incf from 4)
          (dotimes (i n) (poke to (peek from)) (incf to) (incf from)))
        (%close-save)
        found))
    (defroutine %saved-game-p ((n u16) (signature u16)) (:returns bool)
      (let ((from (%find-save n signature))) (%close-save) (/= from 0)))
    (defroutine erase-save () (%open-save) (setf (peek16 #xA000) 0 (peek16 #xB000) 0) (%close-save))
    (defgbmacro save-game () (cons :%save-game (%save-layout)))
    (defgbmacro load-game () (cons :%load-game (%save-layout)))
    (defgbmacro saved-game-p () (cons :%saved-game-p (cdr (%save-layout))))

    ;; ---- sprites ----
    (defcode %put-sprite ((n u8) (x u8) (y u8) (tile u8) (flags u8))
      (ld a (mem n)) (add a) (add a) (ld l a) (ld h #xC0)
      (ld a (mem y)) (add 16) (ld (hl+) a) (ld a (mem x)) (add 8) (ld (hl+) a) (ld a (mem tile)) (ld (hl+) a) (ld a (mem flags)) (ld (hl) a) (ret))
    (defgbmacro put-sprite (n x y tile &optional (flags 0)) (list '%put-sprite n x y tile flags))
    (defroutine hide-sprite ((n u8)) (setf (aref oam (* n 4)) 0))
    (defroutine hide-sprites () (dotimes (i 40) (hide-sprite i)))
    (defconst +flip-x+ #x20) (defconst +flip-y+ #x40) (defconst +behind+ #x80) (defconst +palette-1+ #x10)

    ;; ---- random numbers: a 16-bit xorshift, started from the timer ----
    (defroutine random-byte () (:returns u8)
      (when (= random-seed 0) (setf random-seed (logior (u16 rdiv) #x100)))
      (setf random-seed (logxor random-seed (ash random-seed 7)))
      (setf random-seed (logxor random-seed (ash random-seed -9)))
      (setf random-seed (logxor random-seed (ash random-seed 8)))
      (hi random-seed))
    (defroutine random-below ((n u8)) (:returns u8) (hi (* (u16 (random-byte)) n)))

    ;; ---- sound ----
    (defroutine %play-tone ((frequency u16) (decay u8))
      (setf rnr10 0 rnr11 #x80 rnr12 (logior #xF0 decay) rnr13 (lo frequency) rnr14 (logior #x80 (hi frequency))))
    (defgbmacro play-tone (hz &optional (decay 2)) (list '%play-tone (%tone-register hz) decay))
    (defroutine play-noise ((kind u8) (decay u8)) (setf rnr41 0 rnr42 (logior #xF0 decay) rnr43 kind rnr44 #x80))

    ;; ---- pools ----
    (defgbmacro spawn (pool &rest fields)
      (let ((n (%pool-size pool)) (active (%pool-field pool :active)))
        `(let ((%s u8 0))
           (while (and (< %s ,n) (aref ,active %s)) (incf %s))
           (if (< %s ,n)
               (progn (setf (aref ,active %s) t)
                      ,@(loop for (f v) on fields by #'cddr collect `(setf (aref ,(%pool-field pool f) %s) ,v))
                      %s)
               255))))
    (defgbmacro despawn (pool i) `(setf (aref ,(%pool-field pool :active) ,i) nil))
    (defgbmacro do-pool (spec &rest body)
      `(dotimes (,(car spec) ,(%pool-size (cadr spec))) (when (aref ,(%pool-field (cadr spec) :active) ,(car spec)) ,@body)))))

(defmacro %library-macros (library)
  "The DEFGBMACROs of LIBRARY, a variable, as (name . function), so that they are compiled with the system."
  `(list ,@(loop for d in (symbol-value library) when (eq (car d) 'defgbmacro) collect `(cons ',(cadr d) (lambda ,(caddr d) ,@(cdddr d))))))
(defparameter *%library-macros* (%library-macros *%library*))

(defun %load-library (library macros)
  (dolist (d library)
    (case (car d)
      (defram (%define-ram (cadr d) (caddr d) (cadddr d) (and (cdddr d) t)))
      (defconst (%define-const (cadr d) (caddr d)))
      (defcode (%define-routine (cadr d) (caddr d) (cdddr d) t))
      (defroutine (%define-routine (cadr d) (caddr d) (cdddr d) nil))))
  (dolist (m macros) (%define-macro (car m) (cdr m))))

(defun %start-game (title font &optional (size 32) color)
  (unless (member size *%sizes*) (%fail "A cartridge has ~{~D~#[~; or ~:;, ~]~} KB, not ~S" *%sizes* size))
  (unless (member color '(nil t :only)) (%fail ":COLOR is T, NIL or :ONLY, not ~S" color))
  (setq *game* (%make-game :title title :font font :size size :color color))
  (let ((*%loading-library* t))
    (dolist (h *%hardware*) (%define-hardware (car h) (cadr h)))
    (%define-hardware :%bank "%BANK")              ; BUILD-ROM gives it a place if the game has other banks
    (%load-library *%library* *%library-macros*)
    (when color (%start-colors)))
  (when color (%define-palette :default '((255 255 255) (170 170 170) (85 85 85) (0 0 0))))
  *game*)
