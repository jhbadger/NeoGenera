;;;; engine.lisp -- getting dressed, the rules of Style, and the game around them.

(in-package :gb-user)

;;; ---- what is saved -------------------------------------------------------------------------------------------------------------------------

(defconst +slots+ 16)
(defsave wear (array u8 +slots+))               ; the piece in each slot
(defsave self (array u8 4))                     ; her hairdo, and the colours of her hair, skin and eyes
(defsave dyed-main (array u8 172)) (defsave dyed-trim (array u8 172)) ; a dye for each piece, or 0
(defsave best (array u8 +occasions+))           ; the most stars for each occasion
(defsave kept (array u8 3 20))                  ; three saved looks: what she wears, and herself
(defsave going u8 255)                          ; the occasion she is dressing for
(defsave finished bool)
(defsave wild u16)                              ; so that every surprise is another

;;; ---- the rest of the state -----------------------------------------------------------------------------------------------------------------

(defram w (array u8 +slots+))                   ; an outfit that is being looked at: the one she has on, or one she might
(defram section u8) (defram line u8) (defram top-line u8)
(defram back-section u8) (defram back-line u8) (defram back-top u8) ; where to return to from the dye pot and the menu
(defram trimming bool)                          ; is the trim being dyed?
(defram target u8)                              ; the piece that is dyed
(defram unsaved u8)                             ; frames until the game is saved, or 0
(defram away bool)                              ; is she out?
(defram behind bool)                            ; is her back turned?
(defram mood u8)                                ; 0 as always, 1 joy, 2 sad
(defram past (array u8 8 20)) (defram past-n u8) (defram past-at u8) ; for Undo

(defconst +outfit-section+ (section-number "Outfits")) (defconst +hair-section+ (section-number "Hair")) (defconst +looks-section+ (section-number "My looks"))
(defconst +occasion-section+ (section-number "Occasions")) (defconst +dye-section+ (section-number "Dye pot")) (defconst +menu-section+ (section-number "Menu"))
(defconst +place-section+ (section-number "Go where?"))
(defgbmacro slot-of (name) (slot name))
(defgbmacro worn (slot-name) (list :aref :wear (slot slot-name)))

;;; ---- tiles of the frame --------------------------------------------------------------------------------------------------------------------

;; For sprites, which are 8 by 16 here, so these must come first
(deftiles flake "........" "..--...." ".----..." ".----..." "..--...." "........" "........" "........" "........" "........" "........" "........" "........" "........" "........" "........")
(deftiles drop "......-." "......-." ".....-.." ".....-.." ".....-.." "....-..." "....-..." "....-..." "........" "........" "........" "........" "........" "........" "........" "........")
(deftiles more "........" "........" "........" "........" "........" "........" "........" "........" "........" "#######." ".#+++#.." "..#+#..." "...#...." "........" "........" "........")
(deftiles star "...#...." "...#...." "..#+#..." "###+###." ".#+++#.." "..#+#..." ".#+#+#.." ".##.##..")
(deftiles no-star "........" "........" "...+...." "..+.+..." ".+...+.." "..+.+..." "...+...." "........")
(deftiles worn-mark "........" ".##.##.." "#++#++#." "#+++++#." ".#+++#.." "..#+#..." "...#...." "........")
(deftiles pointer "........" "##......" "####...." "######.." "####...." "##......" "........" "........")
(deftiles tick "........" "......#." ".....##." "#...##.." "##.##..." ".###...." "..#....." "........")
(deftiles cross-mark "........" "+...+..." ".+.+...." "..+....." ".+.+...." "+...+..." "........" "........")
(deftiles rule "........" "........" "........" "++++++++" "........" "........" "........" "........")
(deftiles to-left "........" "....#..." "...##..." "..###..." "...##..." "....#..." "........" "........")
(deftiles to-right "........" "..#....." "..##...." "..###..." "..##...." "..#....." "........" "........")

;;; ---- copying -------------------------------------------------------------------------------------------------------------------------------

(defcode fill ((to u16) (n u16) (value u8))
  (ld a (mem to)) (ld l a) (ld a (mem (+ to 1))) (ld h a) (ld a (mem n)) (ld c a) (ld a (mem (+ n 1))) (ld b a) (ld a (mem value)) (ld d a)
  next (ld a d) (ld (hl+) a) (dec bc) (ld a b) (or c) (jr nz next) (ret))

(defgbmacro copy-from (table offset to n)
  "Copy N bytes of a table, wherever it is, from OFFSET on."
  (if (gb::%far-p (gb::%need-object table))
      (list :%far-copy (list :%bank-of table) (list :+ (list :%address table) offset) to n)
      (list :%near-copy (list :+ (list :%address table) offset) to n)))

(defroutine send ((from u16) (to u16) (blocks u8))
  "Blocks of 16 bytes to the second bank of video memory, by the hardware, which wants FROM to be a multiple of 16."
  (while (> blocks 0)
    (let ((n (min blocks 40)))
      (when (logtest rlcdc #x80) (wait-frame) (while (or (< rly 144) (> rly 149)) (wait-frame)))
      (setf rvbk 1 rhdma1 (hi from) rhdma2 (lo from) rhdma3 (hi to) rhdma4 (lo to) rhdma5 (- n 1) rvbk 0)
      (incf from (* (u16 n) 16)) (incf to (* (u16 n) 16)) (decf blocks n))))

;;; ---- her picture ---------------------------------------------------------------------------------------------------------------------------
;;; It is put together in DOLL-SPACE.  Palettes of the background: 0 the place, 1 her hair, 2 her face and skin, 3 top, 4 bottom, 5 coat,
;;; 6 legs, 7 shoes.  Of sprites: 0 hair, 1 eyes, 2 hat, 3 glasses, 4 neck, 5 ears and wrists, 6 scarf, 7 bag.

(defconst +most-cells+ 48)
(defram doll-space (array u8 1936)) (defram doll-at u16) ; the first multiple of 16 in it
(defram cell-space (array u8 1552)) (defram cells-at u16)
(defram owners (array u8 120))                  ; the palette of each of her tiles; 255 if there is nothing in it
(defram shown (array u8 120))                   ; the same as it is on the screen; 254 if that isn't known
(defram layer (array u8 +most-layer+))
(defram cells u8)                               ; how many cells of 8 by 16 are used
(defram sprites u8)                             ; and how many are sprites on the screen
(defram sprite-x (array u8 +most-cells+)) (defram sprite-y (array u8 +most-cells+)) (defram sprite-tile (array u8 +most-cells+)) (defram sprite-flags (array u8 +most-cells+))
(defram eyes-at u8 255) (defram blink u8)
(defram place u8) (defram doll-x u8)            ; where she is, and the column of tiles she starts at

(defcode lay-tiles ((count u8) (palette u8) (keep u8))
  "Lay the COUNT tiles in LAYER over the picture.  Unless KEEP, what is beneath them becomes colour 1."
  (ld hl layer)
  tile (ld a (mem count)) (or a) (ret z) (dec a) (ld (mem count) a)
  (ld a (hl+)) (push hl) (ld e a) (ld d 0) (ld hl owners) (add hl de) (ld a (mem palette)) (ld (hl) a)
  (ld l e) (ld h 0) (add hl hl) (add hl hl) (add hl hl) (add hl hl)
  (ld a (mem doll-at)) (ld e a) (ld a (mem (+ doll-at 1))) (ld d a) (add hl de) (ld d h) (ld e l) (pop hl)
  (ld b 8)
  row (push bc) (ld a (mem keep)) (or a) (jr nz kept-row)
  (ld a (de)) (ld b a) (inc de) (ld a (de)) (or b) (ld b a) (dec de)
  (ld a (hl+)) (ld c a) (ld a (hl)) (or c) (cpl) (and b) (or c) (ld (de) a) (inc de) (ld a (hl+)) (ld (de) a) (inc de)
  (jr row-done)
  kept-row (ld a (hl+)) (ld c a) (ld a (hl-)) (or c) (cpl) (ld b a)
  (ld a (de)) (and b) (or (hl)) (ld (de) a) (inc de) (inc hl) (ld a (de)) (and b) (or (hl)) (ld (de) a) (inc de) (inc hl)
  row-done (pop bc) (dec b) (jr nz row) (jr tile))

(defroutine lay ((n u8) (palette u8) (keep u8))
  (when (/= n 255)
    (let* ((count (aref cloth-count n)) (start (aref cloth-start n)) (bytes (+ (* (u16 count) 16) count)))
      (when (> count 0)
        (case (aref cloth-table n)
          (0 (copy-from cloth-0 start (address-of layer) bytes))
          (1 (copy-from cloth-1 start (address-of layer) bytes))
          (2 (copy-from cloth-2 start (address-of layer) bytes))
          (t (copy-from cloth-3 start (address-of layer) bytes)))
        (lay-tiles count palette keep)))))

(defroutine put-color ((palette u8) (i u8) (color u16))
  "Colour I of a palette; those of sprites are numbered from 8."
  (let ((at (+ (* palette 8) (* i 2))))
    (setf (aref palette-data at) (lo color) (aref palette-data (+ at 1)) (hi color))))

(defroutine main-of ((p u8)) (:returns u16) (let ((d (aref dyed-main p))) (if (= d 0) (aref piece-main p) (aref dye-color d))))
(defroutine trim-of ((p u8)) (:returns u16) (let ((d (aref dyed-trim p))) (if (= d 0) (aref piece-trim p) (aref dye-color d))))

(defroutine lay-piece ((p u8) (palette u8) (beneath u16))
  (when (/= p 0)
    (put-color palette 1 beneath) (put-color palette 2 (main-of p)) (put-color palette 3 (trim-of p))
    (lay (if (and (= palette 3) (/= (worn outer) 0)) (aref piece-inner p) (aref piece-cloth p)) palette 0)))

(defroutine add-cells ((n u8) (palette u8) (on-screen bool))
  "The cells of the sprites N.  Those not ON-SCREEN are only made ready."
  (when (/= n 255)
    (let ((from (aref sprite-start n)))
      (dotimes (i (aref sprite-count n))
        (when (< cells +most-cells+)
          (copy-from sprite-art (+ from 2) (+ cells-at (* (u16 cells) 32)) 32)
          (when (and on-screen (< sprites 40))
            (setf (aref sprite-x sprites) (aref sprite-art from) (aref sprite-y sprites) (aref sprite-art (+ from 1))
                  (aref sprite-tile sprites) (+ 120 (* cells 2)) (aref sprite-flags sprites) (logior palette 8))
            (incf sprites))
          (incf cells))
        (incf from 34)))))

(defroutine add-piece ((p u8) (palette u8))
  (when (/= p 0)
    (put-color (+ palette 8) 1 (main-of p)) (put-color (+ palette 8) 2 (trim-of p)) (put-color (+ palette 8) 3 (color-word "#281830"))
    (add-cells (aref piece-sprite p) palette t)))
(defgbmacro color-word (color) (word-of color))

(defroutine put-sprites ()
  (dotimes (i 40)
    (if (< i sprites)
        (let ((at (* i 4)))
          (setf (aref oam at) (aref sprite-y i) (aref oam (+ at 1)) (+ (aref sprite-x i) (* doll-x 8) 248)
                (aref oam (+ at 2)) (aref sprite-tile i) (aref oam (+ at 3)) (aref sprite-flags i)))
        (hide-sprite i))))

(defroutine kind-in ((p u8) (mask u16)) (:returns bool) (/= (logand (aref piece-kinds p) mask) 0))

(defroutine lay-clothes ((skin u16))
  (let ((top (worn top)) (bottom (worn bottom)) (swim (worn swim)) (legs (worn legs)) (warmers (worn warmers)) (outer (worn outer)) (leg-color skin)
        (white (color-word "#F8F8F8")) (grey (color-word "#C0C0D4")))
    (let ((hidden (or (kind-in bottom (kind-mask to-the-floor)) (kind-in top (kind-mask to-the-floor)))))
      (when (and (/= legs 0) (not hidden))
        (lay-piece legs 6 skin)
        (when (= legs (the-piece l-sheer)) (put-color 6 2 (color-word "#A07C70")))
        (setf leg-color (if (= legs (the-piece l-sheer)) (color-word "#A07C70") (main-of legs))))
      (when (and (/= warmers 0) (not hidden))
        (put-color 6 1 (main-of warmers))
        (lay (aref piece-cloth warmers) 6 1)))
    (lay-piece (worn shoes) 7 leg-color)
    (put-color 3 1 skin) (put-color 3 2 white) (put-color 3 3 grey)
    (put-color 4 1 skin) (put-color 4 2 white) (put-color 4 3 grey)
    (when (= swim 0)
      (when (= top 0) (lay (cloth no-top) 3 0))
      (when (and (= bottom 0) (not (kind-in top (kind-mask dress)))) (lay (cloth no-bottom) 4 0)))
    (lay-piece swim 3 skin)
    (lay-piece bottom 4 skin)
    (lay-piece top 3 skin)
    (lay-piece outer 5 (if (= top 0) white (main-of top)))))

(defroutine lay-head ((skin u16))
  (let ((hair (aref self 1)) (lips (color-word "#D86A70")))
    (when (/= (worn face) 0) (setf lips (main-of (worn face))))
    (dotimes (i 2) (put-color (+ i 1) 1 skin) (put-color (+ i 1) 3 (aref hair-colors hair 1)))
    (put-color 1 2 (aref hair-colors hair 0)) (put-color 2 2 lips)
    (lay (cloth body) 2 0)
    (if behind
        (lay (cloth hair-back) 1 0)
        (progn
          (lay (aref hairdo-cloth (aref self 0)) 1 0)
          (lay (case mood (0 (cloth smile)) (1 (cloth joy)) (t (cloth sad))) 2 1)))))

(defroutine add-sprites ()
  (setf cells 0 sprites 0 eyes-at 255)
  (let ((hair (aref self 1)))
    (put-color 8 1 (if (= hair 0) (color-word "#5a5a80") (if (= hair 1) (color-word "#5068a8") (color-word "#F0C890"))))
    (put-color 8 2 (aref hair-colors hair 0)) (put-color 8 3 (aref hair-colors hair 1)))
  (put-color 9 1 (color-word "#FFFFFF")) (put-color 9 2 (aref eye-colors (aref self 3))) (put-color 9 3 (color-word "#281830"))
  (unless behind
    (add-piece (worn specs) 3))
  (add-piece (worn hair) 2)
  (unless behind
    (let ((mask (= (worn hair) (the-piece z-mask))))
      (cond (mask nil)
            ((= mood 1) (add-cells (sprites-of eyes-joy) 1 t))
            ((= mood 2) (add-cells (sprites-of eyes-sad) 1 t))
            (t (setf eyes-at sprites) (add-cells (sprites-of eyes) 1 t) (add-cells (sprites-of eyes-shut) 1 nil))))
    ;; the ears and wrists share a palette, and so do what is at her throat and the pendant
    (when (/= (worn ears) 0)
      (add-cells (aref piece-sprite (worn ears)) 5 t))
    (add-piece (worn jewel) 4)
    (when (/= (worn pendant) 0) (put-color 12 3 (main-of (worn pendant))) (add-cells (aref piece-sprite (worn pendant)) 4 t)))
  (add-piece (worn scarf) 6)
  (add-cells (if behind (aref hairdo-behind (aref self 0)) (aref hairdo-front (aref self 0))) 0 t)
  (when (/= (worn wrist) 0) (add-cells (aref piece-sprite (worn wrist)) 5 t) (put-color 13 2 (main-of (worn wrist))) (put-color 13 3 (trim-of (worn wrist))))
  (when (/= (worn ears) 0) (put-color 13 1 (main-of (worn ears))))
  (add-piece (worn bag) 7))

(defroutine dress ()
  "Draw her as she is now."
  (let ((skin (aref skin-colors (aref self 2))) (back (+ (u16 (aref place-colors place 2)) (ash (u16 (aref place-colors place 3)) 8))))
    (fill doll-at 1920 0) (fill (address-of owners) 120 255)
    (dotimes (i 7) (put-color (+ i 1) 0 back))
    (lay-head skin)
    (lay-clothes skin)
    (add-sprites))
  (show-palettes)
  (send doll-at #x8000 120)
  (send cells-at #x8780 (* cells 2))
  (put-sprites)
  (let ((n u8 0) (row u16 0))
    (dotimes (y +doll-height+)
      (dotimes (x +doll-width+)
        (let ((owner (aref owners n)))
          (when (/= owner (aref shown n))
            (setf (aref shown n) owner)
            (if (= owner 255)
                (set-colored-tile (+ doll-x x) y (aref place-map place (+ row doll-x x)) 0)
                (set-colored-tile (+ doll-x x) y n (logior owner 8)))))
        (incf n))
      (incf row 20))))

;;; ---- frames --------------------------------------------------------------------------------------------------------------------------------

(defram weather-x (array u8 6)) (defram weather-y (array u8 6))
(defroutine draw-weather ()
  (when (and away (>= place 7) (<= sprites 33))
    (dotimes (i 6)
      (let ((at (+ 132 (* i 4))))
        (if (= place 7) (incf (aref weather-y i) 5) (when (logtest (+ frame-count i) 1) (incf (aref weather-y i))))
        (when (= place 7) (decf (aref weather-x i)))
        (when (> (aref weather-y i) 112) (setf (aref weather-y i) 0 (aref weather-x i) (random-below 160)))
        (setf (aref oam at) (+ (aref weather-y i) 8) (aref oam (+ at 1)) (+ (aref weather-x i) 8)
              (aref oam (+ at 2)) (if (= place 7) drop flake) (aref oam (+ at 3)) 1)))))

(defroutine draw-eyes ()
  (incf blink)
  (when (/= eyes-at 255)
    (when (or (= blink 200) (= blink 208))
      (dotimes (i 2)
        (setf (aref oam (+ (* (+ eyes-at i) 4) 2)) (+ (aref sprite-tile (+ eyes-at i)) (if (= blink 200) 4 0)))))))

(defroutine frame ()
  (wait-frame)
  (incf wild (+ 1 pad))
  (draw-eyes)
  (draw-weather))
(defroutine frames ((n u8)) (dotimes (i n) (frame)))

(defroutine fade-out () (dotimes (i 4) (set-brightness (+ i 5)) (frames 3)))
(defroutine fade-in () (dotimes (i 4) (set-brightness (- 7 i)) (frames 3)))

(defram repeat u8)
(defroutine stepped ((buttons u8)) (:returns bool)
  "Was one of BUTTONS pressed, or has it been held for a while?"
  (cond ((logtest pad-pressed buttons) (setf repeat 20) t)
        ((not (logtest pad buttons)) nil)
        ((> repeat 0) (decf repeat) nil)
        (t (setf repeat 5) t)))

(defroutine beep-move () (play-tone 880 1))
(defroutine beep-on () (play-tone 1175 3))
(defroutine beep-off () (play-tone 587 2))
(defroutine beep-no () (play-noise #x55 1))

(defram style i8) (defram look-of u8)           ; the sum, and the look: its number, or 8

;;; ---- words ---------------------------------------------------------------------------------------------------------------------------------

(defroutine print-line ((x u8) (y u8) (n u16) (width u8))
  "Line N of the long texts, with spaces after it."
  (let ((i u8 0) (c (text-char lines n 0)))
    (while (< i width)
      (set-tile (+ x i) y (if (= c 0) 32 c))
      (incf i)
      (when (/= c 0) (setf c (text-char lines n i))))))
(defroutine print-paragraph ((y u8) (p u16) (first u8) (rows u8))
  "ROWS rows of a paragraph, from its line FIRST on, or empty ones."
  (dotimes (i rows)
    (if (< (+ first i) (aref paragraph-size p))
        (print-line 0 (+ y i) (+ (aref paragraph-line p) (+ first i)) 20)
        (fill-tiles 0 (+ y i) 20 1 32))))
(defroutine print-name ((x u8) (y u8) (n u16))
  (let ((c (text-char names n 0)))
    (dotimes (i 10)
      (set-tile (+ x i) y (if (= c 0) 32 c))
      (when (/= c 0) (setf c (text-char names n (+ i 1)))))))
(defroutine print-signed ((x u8) (y u8) (n i8))
  (fill-tiles x y 4 1 32)
  (let ((size (u8 (abs n))))
    (set-tile x y (if (< n 0) 45 43))
    (if (> size 9) (print-number (+ x 1) y size 2) (print-number (+ x 1) y size 1))))
(defroutine print-style ((x u8) (y u8))
  (print-signed x y style)
  (when (>= style 0)                            ; without the plus
    (if (> style 9) (print-number x y (u8 style) 2) (print-number x y (u8 style) 1))
    (set-tile (+ x (if (> style 9) 2 1)) y 32)))
(defroutine print-stars ((x u8) (y u8) (n u8) (of u8)) (dotimes (i of) (set-tile (+ x i) y (if (< i n) star (if (= of 5) no-star 32)))))

(defroutine wait-for-a ()
  (frame)
  (while (not (pressed a b start))
    (setf (aref oam 156) (+ 140 (if (logtest frame-count 16) 1 0)) (aref oam 157) 160 (aref oam 158) more (aref oam 159) 1)
    (frame))
  (hide-sprite 39)
  (beep-move))

(defroutine say ((p u16))
  "What somebody says, three lines at a time, at the bottom of the screen."
  (let ((first u8 0))
    (loop
      (print-paragraph 15 p first 3)
      (wait-for-a)
      (incf first 3)
      (when (>= first (aref paragraph-size p)) (return)))))

;;; ---- places --------------------------------------------------------------------------------------------------------------------------------

(defroutine forget-shown () (fill (address-of shown) 120 254))

(defroutine show-place ((n u8) (column u8))
  "Load a place and put its picture on the screen, and her in it, with the screen dark."
  (screen-off)
  (setf place n doll-x column)
  (copy-from place-art (aref place-art-start n) (+ #x8000 (* 16 +scene-tiles+)) (aref place-art-size n))
  (dotimes (i 8) (setf (aref palette-data i) (aref place-colors n i)))
  (let ((at u16 0))
    (dotimes (y 18) (dotimes (x 20) (set-colored-tile x y (aref place-map n at) 0) (incf at))))
  (forget-shown)
  (dress)
  (screen-on))

(defroutine blank-page ()
  "An empty page for text."
  (screen-off)
  (hide-sprites) (setf sprites 0 eyes-at 255)
  (dotimes (y 18) (dotimes (x 20) (set-colored-tile x y 32 0)))
  (screen-on))

;;; ---- the rules of Style ----------------------------------------------------------------------------------------------------------------------
;;; These look at W.

(defram sum-pieces u8) (defram sum-share u8) (defram sum-odd u8) (defram sum-boyish u8) (defram sum-sets u8)
(defram counts (array u8 8))

(defroutine wear-to-w () (dotimes (i +slots+) (setf (aref w i) (aref wear i))))

(defroutine hidden-p ((slot u8)) (:returns bool)
  "Tights under trousers or a long gown don't count."
  (and (or (= slot (slot-of legs)) (= slot (slot-of warmers)))
       (or (kind-in (aref w (slot-of bottom)) (kind-mask to-the-floor)) (kind-in (aref w (slot-of top)) (kind-mask to-the-floor)))))

(defroutine in-w ((p u8)) (:returns bool)
  (dotimes (i +slots+) (when (= (aref w i) p) (return-from in-w t)))
  nil)
(defroutine set-complete ((s u8)) (:returns bool)
  (dotimes (i 4)
    (let ((p (aref set-pieces s i)))
      (when (/= p 0) (unless (in-w p) (return-from set-complete nil)))))
  t)

(defroutine score ()
  (let ((n u8 0))
    (setf sum-pieces 0 sum-share 0 sum-boyish 0 sum-sets 0 look-of 8)
    (dotimes (i 8) (setf (aref counts i) 0))
    (dotimes (slot +slots+)
      (let ((p (aref w slot)))
        (when (and (/= p 0) (not (hidden-p slot)))
          (incf n)
          (incf sum-pieces (aref piece-stars p))
          (let ((looks (aref piece-looks p)))
            (dotimes (i 8) (when (logtest looks 1) (incf (aref counts i))) (setf looks (ash looks -1)))))))
    (dotimes (i 8)
      (when (and (/= i 6) (> (aref counts i) sum-share)) (setf sum-share (aref counts i) look-of i)))
    (setf sum-odd (if (= look-of 8) 0 (- n sum-share)))
    (when (>= (aref counts 6) 2) (incf sum-boyish))
    (when (and (> (aref counts 6) 0) (> (aref counts 0) 0)) (incf sum-boyish))
    (dotimes (s +sets+) (when (set-complete s) (incf sum-sets (aref set-worth s))))
    (setf style (i8 (- (+ sum-pieces (ash sum-share -1) sum-sets) (+ sum-odd sum-boyish))))))

(defroutine put-on ((p u8))
  "Put P on in W, or take it off if it is on already."
  (let ((slot (aref piece-slot p)))
    (if (= (aref w slot) p)
        (setf (aref w slot) 0)
        (progn
          (when (and (= slot (slot-of bottom)) (kind-in (aref w (slot-of top)) (kind-mask dress))) (setf (aref w (slot-of top)) 0))
          (when (= slot (slot-of top))
            (setf (aref w (slot-of swim)) 0)
            (when (kind-in p (kind-mask dress)) (setf (aref w (slot-of bottom)) 0)))
          (when (= slot (slot-of swim))
            (setf (aref w (slot-of top)) 0 (aref w (slot-of bottom)) 0 (aref w (slot-of outer)) 0 (aref w (slot-of legs)) 0 (aref w (slot-of warmers)) 0))
          (setf (aref w slot) p)))))

;;; ---- what people wish for: these look at WEAR ------------------------------------------------------------------------------------------------

(defgbmacro on (slot) `(/= (worn ,slot) 0))
(defgbmacro off (slot) `(= (worn ,slot) 0))
(defgbmacro cut (slot cut) `(= (aref piece-cut (worn ,slot)) (cut-number ,cut)))
(defgbmacro kind (slot kind) `(kind-in (worn ,slot) (kind-mask ,kind)))
(defgbmacro look (name) `(= look-of ,(place-in name *looks*)))
(defgbmacro is-on (slot piece) `(= (worn ,slot) (the-piece ,piece)))

(defroutine dressed () (:returns bool)
  (or (on swim) (kind top dress) (and (on top) (on bottom))))
(defroutine skirted () (:returns bool)
  (and (dressed) (off swim) (not (kind-in (if (on bottom) (worn bottom) (worn top)) (kind-mask nightwear))) (not (kind bottom trousers))))
(defroutine hues-of ((p u8)) (:returns u8)
  (let ((hues (aref piece-hues p)) (a (aref dyed-main p)) (b (aref dyed-trim p)))
    (logior (if (= a 0) (logand hues 15) (aref dye-bits a)) (if (= b 0) (ash hues -4) (aref dye-bits b)))))
(defroutine colored ((hue u8)) (:returns bool)
  "Is anything that shows of that colour?  Make-up doesn't count."
  (dotimes (slot (- +slots+ 1))
    (let ((p (aref wear slot))) (when (and (/= p 0) (not (hidden-p slot))) (when (logtest (hues-of p) hue) (return-from colored t)))))
  nil)
(defroutine not-white () (:returns bool)
  (let* ((p (worn top)) (a (aref dyed-main p)))
    (and (/= p 0) (not (logtest (if (= a 0) (logand (aref piece-hues p) 15) (aref dye-bits a)) 4)))))
(defroutine hair-tied () (:returns bool) (aref hairdo-tied (aref self 0)))
(defroutine covered () (:returns bool) (and (on top) (or (not (kind top bare-shoulders)) (on outer))))
(defroutine in-nightwear () (:returns bool) (and (kind top nightwear) (or (off bottom) (kind bottom nightwear))))
(defroutine warm-legs () (:returns bool) (or (and (on legs) (not (is-on legs l-sheer))) (kind bottom to-the-floor)))
(defroutine wears-set () (:returns bool)
  (dotimes (s +sets+) (when (set-complete s) (return-from wears-set t)))
  nil)

(defmacro define-tests ()
  "WISH, which is true if she has met wish N, the four of each occasion one after another."
  `(defroutine wish ((n u8)) (:returns bool)
     (case n
       ,@(loop for test in (loop for o in *occasions* append (mapcar #'second (subseq (nthcdr 6 o) 0 4))) for i from 0 collect (list i test))
       (t nil))))
(define-tests)

(defram met (array bool 5)) (defram stars u8)
(defroutine judge ()
  "How she has done: which wishes are met, the last being her Style, and how many."
  (wear-to-w) (score)
  (let ((fit (dressed))
        (in-bed (and (/= (aref occasion-place going) 3) (or (kind top nightwear) (kind bottom nightwear) (kind outer nightwear)))))
    (setf stars 0)
    (dotimes (i 4) (setf (aref met i) (and fit (wish (+ (* going 4) i)))))
    (setf (aref met 4) (and fit (not in-bed) (>= style (i8 (aref occasion-style going)))))
    (dotimes (i 5) (when (aref met i) (incf stars)))))

;;; ---- the list ------------------------------------------------------------------------------------------------------------------------------

(defroutine piece-here () (:returns u8)
  "The piece that the list is at, or 0."
  (if (< section +clothes-sections+) (+ (u8 (aref section-first section)) line 1) 0))

(defroutine line-mark ((n u8)) (:returns u8)
  "The mark beside line N of the list."
  (let ((yes nil))
    (cond ((< section +clothes-sections+) (let ((p (+ (u8 (aref section-first section)) n 1))) (setf yes (= (aref wear (aref piece-slot p)) p))))
          ((and (>= section +hair-section+) (< section +looks-section+)) (setf yes (= (aref self (- section +hair-section+)) n)))
          ((= section +looks-section+) (setf yes (and (< n 3) (/= (aref kept n 19) 0))))
          ((= section +occasion-section+) (when (> (aref best n) 0) (return-from line-mark (+ 48 (aref best n)))))
          ((= section +dye-section+) (setf yes (= n (if trimming (aref dyed-trim target) (aref dyed-main target))))))
    (if yes worn-mark 32)))

(defroutine show-line ((n u8))
  (let ((y (+ 2 (- n top-line))))
    (if (< n (aref section-size section))
        (progn (set-tile 8 y (if (= n line) pointer 32)) (set-tile 9 y (line-mark n)) (print-name 10 y (+ (aref section-first section) n)))
        (fill-tiles 8 y 12 1 32))))
(defroutine show-lines () (dotimes (i 10) (show-line (+ top-line i))))

(defroutine show-heading ()
  (fill-tiles 8 0 12 1 32)
  (when (<= section +occasion-section+) (set-tile 8 0 to-left) (set-tile 19 0 to-right))
  (if (= section +dye-section+)
      (print-at 9 0 (if trimming "Dye: trim" "Dye: main"))
      (print-text 9 0 headings section))
  (fill-tiles 8 1 12 1 rule)
  (when (/= going 255) (fill-tiles 8 1 12 1 32) (set-tile 9 1 star) (print-name 10 1 (+ (aref section-first +occasion-section+) going))))

(defroutine show-style ()
  "Her Style as she is, and what the piece in the list would do to it."
  (wear-to-w) (score)
  (let ((now style) (p (piece-here)))
    (print-at 9 13 "Style") (print-style 15 13)
    (fill-tiles 9 14 11 1 32) (print-text 9 14 look-names look-of)
    (fill-tiles 8 12 12 1 32)
    (cond ((/= p 0)
           (print-stars 9 12 (aref piece-stars p) 4)
           (if (= (aref wear (aref piece-slot p)) p)
               (print-at 15 12 "on")
               (progn (put-on p) (score) (print-signed 15 12 (- style now)))))
          ((= section +occasion-section+) (print-stars 9 12 (aref best line) 5)))))

(defroutine show-words ()
  "The whole name of what the list is at."
  (cond ((< section +clothes-sections+) (print-paragraph 15 (+ (u16 (text-of :piece 1)) (- (piece-here) 1)) 0 3))
        ((= section +outfit-section+) (print-paragraph 15 (+ (u16 (text-of :outfit)) line) 0 3))
        ((= section +occasion-section+) (print-paragraph 15 (+ (u16 (text-of :title)) (* (u16 line) 6)) 0 3))
        (t (fill-tiles 0 15 20 3 32)
           (cond ((= section +dye-section+) (print-at 0 16 "LEFT, RIGHT: main or") (print-at 0 17 "trim.  A: done"))
                 ((= section +menu-section+) (print-at 0 17 "B: back"))
                 ((= section +place-section+) (print-at 0 17 "A: go   B: stay"))))))

(defroutine show-list () (show-heading) (show-lines) (show-style) (show-words))

(defroutine enter ((n u8) (at u8))
  "Turn to section N, with the list at line AT."
  (setf section n line at)
  (setf top-line (if (< at 10) 0 (- at 9)))
  (show-list))

(defroutine move ((down bool))
  (let ((old line) (last (- (aref section-size section) 1)))
    (if down (setf line (if (= line last) 0 (+ line 1))) (setf line (if (= line 0) last (- line 1))))
    (beep-move)
    (if (or (< line top-line) (> line (+ top-line 9)))
        (progn (setf top-line (if (< line top-line) line (- line 9))) (show-lines))
        (progn (set-tile 8 (+ 2 (- old top-line)) 32) (set-tile 8 (+ 2 (- line top-line)) pointer)))
    (show-style)
    (show-words)))

(defroutine tell ((text u16))
  "A word at the bottom, for a moment."
  (fill-tiles 0 15 20 3 32) (print-at 0 16 text) (frames 90) (show-words))

;;; ---- changing ------------------------------------------------------------------------------------------------------------------------------

(defroutine remember ()
  "Keep what she has on for Undo."
  (dotimes (i 16) (setf (aref past past-at i) (aref wear i)))
  (dotimes (i 4) (setf (aref past past-at (+ i 16)) (aref self i)))
  (setf past-at (logand (+ past-at 1) 7) past-n (min 8 (+ past-n 1))))

(defroutine changed () (setf unsaved 100) (dress))
(defroutine w-to-wear () (dotimes (i +slots+) (setf (aref wear i) (aref w i))))

(defroutine undo ()
  (if (= past-n 0)
      (beep-no)
      (progn
        (decf past-n) (setf past-at (logand (- past-at 1) 7))
        (dotimes (i 16) (setf (aref wear i) (aref past past-at i)))
        (dotimes (i 4) (setf (aref self i) (aref past past-at (+ i 16))))
        (beep-off) (changed))))

(defroutine turn-round () (setf behind (not behind)) (dress))
(defroutine twirl ()
  (dotimes (i 4) (play-tone 1568 2) (turn-round) (frames 7)))

(defroutine wear-outfit ((n u8))
  (dotimes (i +slots+) (setf (aref wear i) 0))
  (dotimes (i 8)
    (let ((p (aref outfit-pieces n i)))
      (when (/= p 0) (setf (aref wear (aref piece-slot p)) p (aref dyed-main p) 0 (aref dyed-trim p) 0)))))

(defroutine something ((from u8) (looks u8))
  "Put on, in W, a piece of the section FROM with stars, if possible with one of LOOKS."
  (dotimes (try 60)
    (let ((p (+ (u8 (aref section-first from)) (random-below (aref section-size from)) 1)))
      (when (and (> (aref piece-stars p) 0) (or (> try 40) (logtest (aref piece-looks p) looks)) (/= (aref w (aref piece-slot p)) p))
        (put-on p)
        (return-from something))))
  nil)
(defgbmacro one-of (heading) `(something (section-of ,heading) looks))
(defroutine surprise ()
  (remember)
  (setf random-seed (logxor random-seed wild))
  (when (= random-seed 0) (setf random-seed 1))
  (let ((looks (ash (u8 1) (random-below 6))))
    (dotimes (i +slots+) (setf (aref w i) 0))
    (if (< (random-byte) 102) (one-of "Dresses") (progn (one-of "Tops") (one-of "Bottoms")))
    (one-of "Shoes")
    (when (< (random-byte) 72) (one-of "Coats"))
    (when (< (random-byte) 90) (one-of "Tights"))
    (when (< (random-byte) 154) (one-of "Hats"))
    (when (< (random-byte) 128) (one-of "Extras"))
    (when (< (random-byte) 180) (one-of "Jewels"))
    (when (< (random-byte) 102) (one-of "Make-up")))
  (when (< (random-byte) 77) (setf (aref self 0) (random-below 10)))
  (w-to-wear)
  (setf unsaved 100))

;;; ---- pages ---------------------------------------------------------------------------------------------------------------------------------

(defroutine return-to-room ()
  (setf away nil mood 0 behind nil)
  (fade-out) (show-place 0 0) (start-song 1) (show-list) (fade-in))

(defram page-row u8)
(defroutine write-paragraph ((p u16))
  (print-paragraph page-row p 0 (aref paragraph-size p))
  (incf page-row (+ (aref paragraph-size p) 1)))

(defroutine invitation ((n u8)) (:returns bool)
  "Somebody asks.  True if she'll go."
  (fade-out) (blank-page)
  (let ((title (+ (u16 (text-of :title)) (* (u16 n) 6))))
    (print-paragraph 0 title 0 1) (fill-tiles 0 1 20 1 rule)
    (print-line 0 2 (aref paragraph-line (+ title 1)) 20)
    (print-stars 15 2 (aref best n) 5)
    (print-paragraph 4 (+ title 2) 0 (aref paragraph-size (+ title 2))))
  (print-at 0 17 "A: yes      B: later")
  (fade-in)
  (loop (frame)
        (when (pressed a start) (beep-on) (return-from invitation t))
        (when (pressed b) (beep-off) (return-from invitation nil)))
  nil)

(defroutine sum-line ((y u8) (text u16) (n u8) (minus bool))
  (print-at 4 y text) (set-tile 0 y (if minus 45 43)) (print-number 1 y n (if (> n 9) 2 1)))

(defroutine style-page ()
  (fade-out) (blank-page)
  (wear-to-w) (score)
  (print-at 0 0 "HOW IT ADDS UP") (fill-tiles 0 1 20 1 rule)
  (sum-line 3 "the pieces" sum-pieces nil)
  (sum-line 4 "share the look" (ash sum-share -1) nil)
  (sum-line 5 "don't go with it" sum-odd t)
  (sum-line 6 "boyish" sum-boyish t)
  (sum-line 7 "in sets:" sum-sets nil)
  (let ((y u8 8))
    (dotimes (s +sets+) (when (set-complete s) (when (< y 12) (print-text 4 y set-names s) (incf y)))))
  (fill-tiles 0 12 20 1 rule)
  (print-at 0 13 "Style") (print-style 6 13) (print-text 11 13 look-names look-of)
  (let ((money u16 0))
    (dotimes (i +slots+) (incf money (aref piece-price (aref wear i))))
    (print-at 0 15 "It would cost $") (print-number 15 15 money (cond ((> money 999) 4) ((> money 99) 3) ((> money 9) 2) (t 1))))
  (fade-in) (wait-for-a) (return-to-room))

(defroutine tell-story ((p u16) (count u8))
  (blank-page)
  (setf page-row 0)
  (dotimes (i count)
    (when (> (+ page-row (aref paragraph-size (+ p i))) 17)
      (fade-in) (wait-for-a) (fade-out) (blank-page) (setf page-row 0))
    (write-paragraph (+ p i)))
  (fade-in) (wait-for-a))

(defroutine go-out ((n u8))
  "Take her to place N."
  (setf away t behind nil)
  (dotimes (i 6) (setf (aref weather-x i) (* i 27) (aref weather-y i) (* i 18)))
  (fade-out) (show-place n 6) (start-song 2) (fade-in))

(defroutine ask-them ()
  (if (= going 255)
      (progn (beep-no) (tell "Nobody's asked yet."))
      (if (not (dressed))
          (progn (beep-no) (tell "She needs more on."))
          (progn
            (judge)
            (setf mood (cond ((= stars 5) 1) ((< stars 3) 2) (t 0)))
            (go-out (aref occasion-place going))
            (when (= stars 5) (twirl))
            (let ((title (+ (u16 (text-of :title)) (* (u16 going) 6))))
              (say (+ title 3 (cond ((= stars 5) 0) ((>= stars 3) 1) (t 2))))
              (fade-out) (setf away nil) (blank-page)
              (print-paragraph 0 title 0 1) (fill-tiles 0 1 20 1 rule))
            (dotimes (i 5)
              (let ((y (+ 3 (* i 2))))
                (set-tile 0 y (if (aref met i) tick cross-mark))
                (if (< i 4)
                    (print-text 2 y wish-names (+ (* (u16 going) 4) i))
                    (progn (print-at 2 y "Style    or more") (let ((n (aref occasion-style going))) (print-number (if (> n 9) 8 9) y n (if (> n 9) 2 1)))))))
            (print-stars 7 14 stars 5)
            (if (= stars 5) (print-at 5 16 "Five stars!") (print-at 1 16 "Change something?"))
            (fade-in)
            (when (= stars 5) (play-tone 1047 5) (frames 8) (play-tone 1319 5) (frames 8) (play-tone 1568 6))
            (when (> stars (aref best going)) (setf (aref best going) stars))
            (when (= stars 5) (setf going 255))
            (setf unsaved 1)
            (wait-for-a)
            (unless finished
              (let ((all t))
                (dotimes (i +occasions+) (when (< (aref best i) 5) (setf all nil)))
                (when all
                  (setf finished t)
                  (start-song 3) (fade-out)
                  (tell-story (text-of :end) +ending+))))
            (return-to-room)))))

(defroutine look-around ((n u8))
  (if (and (/= n 0) (not (dressed)))
      (progn (beep-no) (tell "She needs more on."))
      (progn
        (when (/= n 0)
          (go-out n)
          (print-paragraph 15 0 0 0)
          (loop (frame)
                (when (pressed b) (turn-round))
                (when (stepped #x10) (setf mood (if (= mood 2) 0 (+ mood 1))) (dress))
                (when (stepped #x20) (twirl))
                (when (pressed a start) (return))))
        (setf section back-section line back-line top-line back-top)
        (return-to-room))))

;;; ---- choosing ------------------------------------------------------------------------------------------------------------------------------

(defroutine open-panel ((n u8))
  "Turn to one of the lists that left and right don't go to."
  (when (<= section +occasion-section+) (setf back-section section back-line line back-top top-line))
  (enter n 0))
(defroutine close-panel () (beep-off) (setf section back-section line back-line top-line back-top) (show-list))

(defroutine choose-look ((n u8))
  (if (< n 3)
      (if (= (aref kept n 19) 0)
          (progn (beep-no) (tell "Nothing kept there."))
          (progn
            (remember) (beep-on)
            (dotimes (i 16) (setf (aref wear i) (aref kept n i)))
            (dotimes (i 4) (setf (aref self i) (if (= i 3) (- (aref kept n 19) 1) (aref kept n (+ i 16)))))
            (changed)))
      (progn
        (decf n 3) (beep-on)
        (dotimes (i 16) (setf (aref kept n i) (aref wear i)))
        (dotimes (i 4) (setf (aref kept n (+ i 16)) (if (= i 3) (+ (aref self 3) 1) (aref self i)))) ; the last is never 0 in one that is kept
        (setf unsaved 1)
        (tell "Kept."))))

(defram leave bool)
(defroutine choose-menu ((n u8))
  (case n
    (0 (setf section back-section line back-line top-line back-top) (ask-them))
    (1 (if (= going 255)
           (progn (beep-no) (tell "Nobody's asked yet."))
           (let ((yes (invitation going))) (unless yes (setf going 255)) (setf section back-section line back-line top-line back-top) (return-to-room))))
    (2 (enter +place-section+ 0))
    (3 (surprise) (twirl) (show-style))
    (4 (setf section back-section line back-line top-line back-top) (style-page))
    (5 (undo) (show-style))
    (6 (dotimes (i 172) (setf (aref dyed-main i) 0 (aref dyed-trim i) 0)) (beep-on) (changed))
    (7 (remember) (dotimes (i +slots+) (setf (aref wear i) 0)) (beep-off) (changed) (show-style))
    (t (setf leave t))))

(defroutine choose ()
  (let ((p (piece-here)))
    (cond ((/= p 0)
           (remember) (wear-to-w) (put-on p) (w-to-wear)
           (if (= (aref wear (aref piece-slot p)) p) (beep-on) (beep-off))
           (changed) (show-lines) (show-style))
          ((= section +outfit-section+) (remember) (beep-on) (wear-outfit line) (changed) (show-style))
          ((< section +looks-section+)
           (remember) (beep-on) (setf (aref self (- section +hair-section+)) line) (changed) (show-lines))
          ((= section +looks-section+) (choose-look line) (show-lines) (show-style))
          ((= section +occasion-section+)
           (let ((yes (invitation line))) (when yes (setf going line unsaved 1)) (return-to-room)))
          ((= section +dye-section+) (close-panel))
          ((= section +place-section+) (look-around line))
          (t (choose-menu line)))))

(defroutine open-dyes ()
  (let ((p (piece-here)))
    (if (or (= p 0) (/= (aref wear (aref piece-slot p)) p))
        (progn (beep-no) (tell "Dye what she has on."))
        (progn (beep-on) (setf target p trimming nil) (open-panel +dye-section+) (enter +dye-section+ (aref dyed-main p))))))

(defroutine dye-it ()
  (if trimming (setf (aref dyed-trim target) line) (setf (aref dyed-main target) line))
  (changed) (show-lines))

(defroutine room ()
  (setf leave nil)
  (show-place 0 0) (start-song 1)
  (enter 0 0)
  (fade-in)
  (while (not leave)
    (frame)
    (when (> unsaved 0) (decf unsaved) (when (= unsaved 0) (save-game)))
    (cond ((stepped #x80) (move t) (when (= section +dye-section+) (dye-it)))
          ((stepped #x40) (move nil) (when (= section +dye-section+) (dye-it)))
          ((stepped #x10)
           (cond ((<= section +occasion-section+) (beep-move) (enter (if (= section +occasion-section+) 0 (+ section 1)) 0))
                 ((= section +dye-section+) (setf trimming (not trimming)) (beep-move) (enter section (if trimming (aref dyed-trim target) (aref dyed-main target))))))
          ((stepped #x20)
           (cond ((<= section +occasion-section+) (beep-move) (enter (if (= section 0) +occasion-section+ (- section 1)) 0))
                 ((= section +dye-section+) (setf trimming (not trimming)) (beep-move) (enter section (if trimming (aref dyed-trim target) (aref dyed-main target))))))
          ((pressed a) (choose))
          ((pressed b) (if (<= section +occasion-section+) (progn (beep-move) (turn-round)) (close-panel)))
          ((pressed select) (if (= section +dye-section+) (close-panel) (when (<= section +occasion-section+) (open-dyes))))
          ((pressed start) (if (<= section +occasion-section+) (progn (beep-on) (open-panel +menu-section+)) (close-panel))))))

;;; ---- the beginning -------------------------------------------------------------------------------------------------------------------------

(defroutine new-game ()
  (dotimes (i 172) (setf (aref dyed-main i) 0 (aref dyed-trim i) 0))
  (setf (aref self 0) 1 (aref self 1) 2 (aref self 2) 0 (aref self 3) 0)
  (wear-outfit 0))

(defroutine title ()
  "She shows a few outfits on the street until somebody presses START."
  (setf away t behind nil mood 0)
  (let ((n u8 0) (wait u8 0) (going-on t))
    (new-game)
    (show-place 5 6) (start-song 3)
    (fill-tiles 0 15 20 3 32)
    (print-at 2 15 "THE FITTING ROOM") (print-at 4 17 "PRESS START")
    (fade-in)
    (while going-on
      (frame)
      (incf wait)
      (when (= wait 180)
        (setf wait 0 n (if (= n (- +outfits+ 1)) 0 (+ n 1)))
        (setf (aref self 0) (random-below 10) (aref self 1) (random-below 12))
        (wear-outfit n) (dress))
      (when (pressed start a) (setf going-on nil)))
    (beep-on) (setf away nil) (fade-out)))

(defroutine need-color ()
  (screen-off) (clear-screen)
  (print-at 2 7 "THE FITTING ROOM") (print-at 2 9 "needs a Game Boy") (print-at 7 10 "Color.")
  (screen-on) (loop (wait-frame)))

(defroutine main ()
  (unless color-screen (need-color))
  (double-speed)
  (setf rnr52 #x80 rnr50 #x55 rnr51 #xFF)
  (load-wave)
  (setf doll-at (logand (+ (address-of doll-space) 15) #xFFF0) cells-at (logand (+ (address-of cell-space) 15) #xFFF0))
  (screen-off)
  (setf rlcdc (logior rlcdc 4))                 ; sprites of 8 by 16
  (set-brightness 8)
  (loop
    (title)
    (unless (load-game)
      (new-game)
      (setf going 255 finished nil)
      (dotimes (i +occasions+) (setf (aref best i) 0))
      (dotimes (i 3) (setf (aref kept i 19) 0))
      (tell-story (text-of :how) +how-to+) (fade-out))
    (room)
    (fade-out)))
