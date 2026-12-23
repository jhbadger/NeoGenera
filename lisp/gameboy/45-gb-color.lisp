;;;; 45-gb-color.lisp -- the Game Boy Tool Kit: games in colour on a Game Boy Color, and in greys on the original.
;;;;
;;;; A palette is four colours.  The console has eight for the background and eight for sprites, and every cell of the background and
;;;; every sprite uses one.  Here a palette belongs to TILES: (deftiles tree (:palette grass) ...).  TILE-PALETTES, in memory because
;;;; LOAD-TILES changes it, has the palette of each of the 256 tiles, and SET-BYTE and PUT-SPRITE look it up, so that everything built
;;;; on them draws in colour without being told.  Only games with :COLOR get any of this; the others are compiled as before.

(in-package :gameboy)

;;; ---- colours -----------------------------------------------------------------------------------------------------------------------------

(defparameter *%color-names*
  '((:white 255 255 255) (:black 0 0 0) (:gray 128 128 128) (:light-gray 192 192 192) (:dark-gray 80 80 80)
    (:red 224 40 40) (:orange 248 144 32) (:yellow 248 224 64) (:green 48 160 64) (:cyan 64 200 216) (:blue 48 88 208)
    (:purple 136 64 176) (:pink 248 152 184) (:brown 136 80 40) (:cream 248 240 208)))

(defun %color (x)
  "The colour X as a list of red, green and blue from 0 to 255.  X is a name, \"#RRGGBB\" or such a list."
  (cond ((and (consp x) (= (length x) 3) (every (lambda (v) (and (integerp v) (<= 0 v 255))) x)) x)
        ((and (stringp x) (= (length x) 7) (char= (char x 0) #\#) (every (lambda (c) (digit-char-p c 16)) (subseq x 1)))
         (loop for i from 1 to 5 by 2 collect (parse-integer x :start i :end (+ i 2) :radix 16)))
        ((and x (symbolp x) (cdr (assoc (%key x) *%color-names*))))
        (t (%fail "~S is not a colour: use \"#RRGGBB\", (red green blue) from 0 to 255, or one of ~{~(~A~)~^, ~}" x (mapcar #'car *%color-names*)))))

(defun %color-word (rgb)
  "RGB as the console has it: five bits each, red lowest."
  (destructuring-bind (r g b) (mapcar (lambda (v) (round (* v 31) 255)) rgb) (+ r (* 32 g) (* 1024 b))))

;;; ---- palettes ----------------------------------------------------------------------------------------------------------------------------

(defun %find-palette (name) (find (%key name) (%game-palettes (%the-game)) :key #'%palette-name))
(defun %need-palette (name)
  (or (and name (symbolp name) (%find-palette name)) (%fail "~S is not a palette; DEFPALETTE makes one" name)))

(defun %free-palette (background sprites)
  "The first number free in the background's palettes, in those of the sprites, or in both."
  (let ((all (%game-palettes (%the-game))))
    (dotimes (n 8 (%fail "Too many palettes: there are 8 for the background and 8 for sprites, and DEFAULT is one of each.  A palette can be ~
                          (:only sprites) or (:only background), or shown in place of another with (:for palette)"))
      (unless (some (lambda (p) (and (= (%palette-number p) n) (or (and background (%palette-background p)) (and sprites (%palette-sprites p))))) all)
        (return n)))))

(defun %define-palette (name parts)
  (let* ((g (%the-game)) (key (%key name)) (old (%find-palette key)) (instead nil) (only nil))
    (unless (%game-color g) (%fail "This game has no colours; (defgame name :color t) starts one that has"))
    (loop while (and (consp (car parts)) (member (caar parts) '(:for :only)))
          do (let ((o (pop parts))) (if (eq (car o) :for) (setq instead (%need-palette (cadr o))) (setq only (%key (cadr o))))))
    (unless (member only '(nil :background :sprites)) (%fail "A palette is (:only background) or (:only sprites), not ~(~A~)" only))
    (unless (= (length parts) 4) (%fail "A palette has 4 colours, from the lightest shade to the darkest, and ~A has ~D" name (length parts)))
    (when (and (not old) (nth-value 1 (gethash key (%game-consts g)))) (%fail "~A is already the name of something else; give the palette its own" name))
    (let* ((colors (mapcar #'%color parts))
           (background (if instead (%palette-background instead) (not (eq only :sprites))))
           (sprites (if instead (%palette-sprites instead) (not (eq only :background))))
           (kept (and old (eq background (%palette-background old)) (eq sprites (%palette-sprites old)) (eq (and instead t) (%palette-spare old)))))
      (setf (%game-palettes g) (remove old (%game-palettes g)))
      (let ((number (cond (instead (%palette-number instead)) (kept (%palette-number old)) (t (%free-palette background sprites)))))
        (push (%make-palette :name key :number number :colors colors :background background :sprites sprites :spare (and instead t)) (%game-palettes g))
        (setf (gethash key (%game-consts g)) number)
        (%define-data (%palette-table key) :u8 (apply #'color-bytes colors) t)))
    name))

(defun %palette-table (key) (intern (format nil "~A.COLORS" (symbol-name key)) :keyword))

(defun color-bytes (&rest colors)
  "The bytes of COLORS as they are in PALETTE-DATA, two for each, for DEFDATA.  A colour is written as in DEFPALETTE."
  (loop for c in colors for w = (%color-word (%color c)) collect (logand w 255) collect (ash w -8)))

(defmacro defpalette (name &rest colors)
  "Four colours, from that of the lightest shade to that of the darkest, for DEFTILES with (:palette name).  A colour is \"#RRGGBB\", a list
(red green blue) or a name such as RED.  There can be 8, and one called DEFAULT, of greys, is there already: it is that of the letters and of
tiles without a palette, and can be defined anew.  Before the colours, (:only sprites) or (:only background) lets each have palettes of its
own, and (:for other) makes one that (LOAD-PALETTE name) shows in place of OTHER.  In a sprite the first colour is transparent."
  `(%define-palette ',name ',colors))

(defun %palette-offsets (name)
  "Where the palette NAME is in PALETTE-DATA, for the background and for sprites; 255 where it isn't."
  (let ((p (%need-palette name)))
    (list (if (%palette-background p) (* 8 (%palette-number p)) 255) (if (%palette-sprites p) (+ 64 (* 8 (%palette-number p))) 255))))

(defun %first-colors ()
  "The bytes of all 16 palettes when the game starts."
  (let ((bytes (make-array 128 :initial-element 0)))
    (dolist (p (%game-palettes *game*))
      (unless (%palette-spare p)
        (dolist (at (%palette-offsets (%palette-name p)))
          (unless (= at 255)
            (dolist (c (%palette-colors p))
              (let ((w (%color-word c))) (setf (aref bytes at) (logand w 255) (aref bytes (+ at 1)) (ash w -8)))
              (setq at (+ at 2)))))))
    (coerce bytes 'list)))

(defun %prepare-colors ()
  "The first values of the variables that hold the palettes, and the palette of each tile."
  (setf (%object-value (%find-object :palette-data)) (%first-colors)
        (%object-value (%find-object :tile-palettes)) (coerce (%game-tile-colors *game*) 'list)))

;;; ---- pictures in colour ------------------------------------------------------------------------------------------------------------------

(defun %color-distance (c pixel)
  (let ((r (- (car c) (ash pixel -16))) (g (- (cadr c) (logand (ash pixel -8) 255))) (b (- (caddr c) (logand pixel 255))))
    (+ (* 3 r r) (* 6 g g) (* b b))))

(defun %tiles-in-palettes (image palettes)
  "The tiles of IMAGE, each in that of PALETTES whose colours come closest, and a list of the palettes chosen."
  (let ((chosen nil) (width (image-width image)))
    (unless (and (zerop (mod width 8)) (zerop (mod (image-height image) 8))) (%tiles-from-image image)) ; which says what is wrong
    (flet ((nearest (p pixel)
             (let ((best 0) (least nil) (i 0))
               (dolist (c (%palette-colors p) (values best least))
                 (let ((d (%color-distance c pixel))) (when (or (null least) (< d least)) (setq best i least d)))
                 (incf i))))
           (pixel (x y) (logand (image-pixel image x y) #xFFFFFF)))
      (dotimes (ty (floor (image-height image) 8))
        (dotimes (tx (floor width 8))
          (let ((best nil) (least nil))
            (dolist (p palettes)
              (let ((sum 0))
                (dotimes (y 8) (dotimes (x 8) (incf sum (nth-value 1 (nearest p (pixel (+ (* 8 tx) x) (+ (* 8 ty) y)))))))
                (when (or (null least) (< sum least)) (setq best p least sum))))
            (push best chosen))))
      (setq chosen (nreverse chosen))
      (let ((table (coerce chosen 'vector)))
        (values (%tiles-from-pixels width (image-height image)
                                    (lambda (x y) (nth-value 0 (nearest (aref table (+ (* (floor y 8) (floor width 8)) (floor x 8))) (pixel x y)))))
                chosen)))))

;;; ---- the library in a game with colours ----------------------------------------------------------------------------------------------------

(defparameter *%color-hardware*
  '((rkey1 #xFF4D) (rvbk #xFF4F) (rhdma1 #xFF51) (rhdma2 #xFF52) (rhdma3 #xFF53) (rhdma4 #xFF54) (rhdma5 #xFF55)
    (rbcps #xFF68) (rbcpd #xFF69) (rocps #xFF6A) (rocpd #xFF6B) (rsvbk #xFF70)))

(defparameter *%color-library*
  '((defram color-screen bool)                    ; is this a Game Boy Color?
    ;; What waits for the vertical blank: address, tile and attributes, four bytes for each.
    (defram %queue (array u8 160)) (defram %stack u16)
    (defram tile-palettes (array u8 256))
    ;; The colours as the game wants them, and as they are shown, which is something else when they are dimmed.
    (defram palette-data (array u8 128)) (defram %shown (array u8 128)) (defram %new-colors bool) (defram %brightness u8 4) (defram %levels (array u8 32))

    (defcode %show-colors ()                      ; for the vertical blank; also run by the start-up code
      (ld a #x80) (ld (mem rbcps) a) (ld (mem rocps) a) (ld hl %shown) (ld c #x69) (call half) (ld c #x6B)
      half (ld b 8)
      next (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a)
      (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a) (ld a (hl+)) (ld (c) a)
      (dec b) (jr nz next) (ret))

    ;; The attributes of a cell are in the second bank of video memory, at the address of its tile.  The original Game Boy has only one
    ;; bank, so there the tile is written twice.
    (defroutine %set-cell ((address u16) (value u8) (attributes u8))
      (unless color-screen (setf attributes value))
      (if (logtest rlcdc #x80)
          (progn
            (while (>= %queued 40) (asm (halt) (nop)))
            (asm (di))
            (let ((i (* %queued 4)))
              (setf (aref %queue i) (lo address) (aref %queue (+ i 1)) (hi address) (aref %queue (+ i 2)) value (aref %queue (+ i 3)) attributes))
            (incf %queued)
            (asm (ei)))
          (progn
            (poke address value)
            (when color-screen (setf rvbk 1) (poke address attributes) (setf rvbk 0)))))
    (defroutine set-byte ((address u16) (value u8))
      (%set-cell address value (if (>= address #x9800) (aref tile-palettes value) value)))
    (defroutine set-colored-tile ((x u8) (y u8) (tile u8) (attributes u8))
      (%set-cell (+ #x9800 (* (u16 (logand y 31)) 32) (logand x 31)) tile attributes))
    (defroutine set-tile-palette ((tile u8) (count u8) (palette u8))
      (dotimes (i count) (setf (aref tile-palettes (+ tile i)) palette)))
    (defgbmacro load-tiles (set)
      (let ((load (funcall (cdr (assoc 'load-tiles *%library-macros*)) set)) (s (%tileset set)))
        (list :progn load (list :%near-copy (list :%label (%object-label (%tileset-colors-object s)))
                                (list :+ (list :%address :tile-palettes) (%tileset-next s)) (length (%tileset-tiles s))))))

    (defcode %put-sprite ((n u8) (x u8) (y u8) (tile u8) (flags u8))
      (ld a (mem n)) (add a) (add a) (ld l a) (ld h #xC0)
      (ld a (mem y)) (add 16) (ld (hl+) a) (ld a (mem x)) (add 8) (ld (hl+) a) (ld a (mem tile)) (ld (hl+) a)
      (ld e l) (ld c a) (ld b 0) (ld hl tile-palettes) (add hl bc) (ld b (hl)) (ld l e) (ld h #xC0)
      (ld a (mem flags)) (ld c a) (and 7) (ld a c) (jr nz own) (or b)       ; a palette among the flags comes before the tile's
      own (ld (hl) a) (ret))

    ;; ---- changing the colours ----
    (defroutine show-palettes ()
      (if (= %brightness 4)
          (%near-copy (%address palette-data) (%address %shown) 128)
          (progn
            (dotimes (i 32)
              (setf (aref %levels i)
                    (if (< %brightness 4) (ash (* i %brightness) -2) (+ i (ash (* (- 31 i) (- %brightness 4)) -2)))))
            (dotimes (i 64)
              (let* ((at (* i 2)) (low (aref palette-data at)) (high (aref palette-data (+ at 1)))
                     (r (aref %levels (logand low 31)))
                     (g (aref %levels (logior (ash low -5) (ash (logand high 3) 3))))
                     (b (aref %levels (logand (ash high -2) 31))))
                (setf (aref %shown at) (logior r (ash g 5)) (aref %shown (+ at 1)) (logior (ash g -3) (ash b 2)))))))
      (setf %new-colors color-screen))
    (defroutine %load-palette ((from u16) (to u8) (also u8))
      (dotimes (i 8)
        (let ((v (peek (+ from i))))
          (when (/= to 255) (setf (aref palette-data (+ to i)) v))
          (when (/= also 255) (setf (aref palette-data (+ also i)) v))))
      (show-palettes))
    (defgbmacro load-palette (palette)
      (list* :%load-palette (list :%address (%palette-table (%palette-name (%need-palette palette)))) (%palette-offsets palette)))
    (defroutine %set-color ((to u8) (also u8) (i u8) (color u16))
      (let ((at (* (logand i 3) 2)))
        (when (/= to 255) (setf (aref palette-data (+ to at)) (lo color) (aref palette-data (+ to at 1)) (hi color)))
        (when (/= also 255) (setf (aref palette-data (+ also at)) (lo color) (aref palette-data (+ also at 1)) (hi color))))
      (show-palettes))
    (defgbmacro set-color (palette i color) (append (list :%set-color) (%palette-offsets palette) (list i color)))
    (defgbmacro rgb (red green blue) (%color-word (%color (list red green blue))))
    (defroutine set-brightness ((level u8))
      "0 is black, 4 normal and 8 white."
      (setf %brightness (min level 8))
      (if color-screen
          (show-palettes)
          (let ((greys (case %brightness (0 #xFF) (1 #xFF) (2 #xFE) (3 #xF9) (4 #xE4) (5 #x90) (6 #x40) (t 0))))
            (setf rbgp greys robp0 greys robp1 greys))))

    (defcode double-speed ()                      ; the processor of a Game Boy Color can go twice as fast
      (ld a (mem color-screen)) (or a) (ret z) (ld a (mem rkey1)) (bit 7 a) (ret nz)
      (di) (ld a (mem rie)) (push af) (xor a) (ld (mem rie) a) (ld (mem rif) a) (ld a #x30) (ld (mem rp1) a)
      (ld a 1) (ld (mem rkey1) a) (stop)
      (pop af) (ld (mem rie) a) (ei) (ret)))
  "What is different, or new, in the library of a game with colours.")

(defparameter *%color-library-macros* (%library-macros *%color-library*))

(defun %start-colors ()
  "Give the game being started the library for colours, and its first palette."
  (dolist (h *%color-hardware*) (%define-hardware (car h) (cadr h)))
  (%load-library *%color-library* *%color-library-macros*)
  (setf (%game-tile-colors *game*) (make-array 256 :initial-element 0)))
