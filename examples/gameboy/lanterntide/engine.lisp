;;;; engine.lisp -- turning the pages, choosing, changing shape, the title and the album.

(in-package :gb-user)

;;; ---- what is saved -------------------------------------------------------------------------------------------------------------------------

(defsave playing bool)                          ; is there a night to go on with?
(defsave here u8) (defsave facts u16) (defsave form u8) ; the page she is on, and what was true and what she was when she came to it
(defsave last-page u8) (defsave last-facts u16) (defsave last-form u8) ; the same for her last choice
(defsave shapes-seen (array u8 +shapes+)) (defsave ends-seen (array u8 +endings+))

;;; ---- tiles, of which there are few: the pictures are in the second bank of video memory ---------------------------------------------------------

;; The letters are light on dark, and so is everything in palette 0.
(defpalette default "#141030" "#584C88" "#F8B848" "#FFF4D8")
(deftiles spark-1 "...#...." "...#...." "..+#+..." "###-###." "..+#+..." "...#...." "...#...." "........")
(deftiles spark-2 "........" "........" "...+...." "..+#+..." "...+...." "........" "........" "........")
(deftiles pointer "........" ".+......" ".+++...." ".+++++.." ".+++...." ".+......" "........" "........")
(deftiles more-text "........" "........" "+++++++." ".+++++.." "..+++..." "...+...." "........" "........")
(deftiles rule "........" "........" "--------" "........" "+..-+..-" "........" "--------" "........")
(deftiles no-gift "........" "........" "...--..." "..-..-.." "..-..-.." "...--..." "........" "........")
(deftiles gifts "...#...." ".+.#.+.." "..###..." ".+.#.+.." "..###..." "...#...." "...+...." "...+...." ; a sprig, a rope, a needle and a mask
                "..###..." ".#...#.." ".#+++#.." "..###..." ".+...+.." "..+++..." "....#..." "...#...."
                "......##" ".....#.#" ".....##." "....#..." "...#...." "..#....." ".+......" "+......."
                "........" ".######." "########" "#..##..#" "#..##..#" "########" ".##++##." "..####..")
(deftiles left-arrow "........" "....+..." "..+++..." "+++++..." "..+++..." "....+..." "........" "........")

(defdata place-song u8 (loop for (name) in *scenes* collect (cond ((member name '(meadow sky underwater dawn title) :test #'same) 1) ((member name '(workshop square boat shop clock) :test #'same) 2) (t 3))) :near t)
(defdata place-floats u8 (loop for (name) in *scenes* collect (if (member name '(sky underwater) :test #'same) 1 0)) :near t)
(defdata floating u8 (loop for i below 32 collect (round (+ 4 (* 4 (sin (/ (* 6.2832 i) 32)))))) :near t)
(defgbmacro place-named (name) (scene name))
(defgbmacro page-named (name) (page-number name))
(defgbmacro figure-named (name) (figure name))
(defgbmacro fact (name) (fact-mask name))

;;; ---- copying -------------------------------------------------------------------------------------------------------------------------------

(defgbmacro copy-from (table offset to n)
  "Copy N bytes of a table, wherever it is, from OFFSET on."
  (if (gb::%far-p (gb::%need-object table))
      (list :%far-copy (list :%bank-of table) (list :+ (list :%address table) offset) to n)
      (list :%near-copy (list :+ (list :%address table) offset) to n)))

(defram space (array u8 272)) (defram buffer u16) ; 256 bytes from a multiple of 16 on

(defroutine send ((to u16))
  "The 256 bytes at BUFFER to the second bank of video memory, by the hardware."
  (when (logtest rlcdc #x80) (wait-frame) (while (or (< rly 144) (> rly 149)) (wait-frame)))
  (setf rvbk 1 rhdma1 (hi buffer) rhdma2 (lo buffer) rhdma3 (hi to) rhdma4 (lo to) rhdma5 15 rvbk 0))

;;; ---- figures -------------------------------------------------------------------------------------------------------------------------------
;;; Three can be ready at once: 0 and 1 are Fen as she is and as she is about to be, 2 is who she talks to.  Each has 16 tiles from 200 on
;;; and two palettes.  Palette 6 is that of the sparks, and 7 is one color, for silhouettes.

(defram looks (array u8 3))                     ; which figure, or 255
(defram own u8)                                 ; 0 or 1
(defram silhouette bool)
(defram figure-x (array u8 3)) (defram figure-y (array u8 3))
(defram floats bool)

(defroutine load-figure ((slot u8) (n u8))
  (setf (aref looks slot) n)
  (when (/= n 255)
    (copy-from figure-art (* (u16 n) 256) buffer 256)
    (send (+ #x8C80 (* (u16 slot) 256)))
    (dotimes (i 16) (setf (aref palette-data (+ 64 (* slot 16) i)) (aref figure-colors n i)))
    (show-palettes)))

(defroutine silhouette-color ((low u8) (high u8))
  (dotimes (i 4) (setf (aref palette-data (+ 120 (* i 2))) low (aref palette-data (+ 121 (* i 2))) high))
  (show-palettes))

(defroutine put-figure ((slot u8) (first u8) (x u8) (y u8))
  (let ((n (aref looks slot)) (at (* first 4)) (i u8 0))
    (dotimes (row 4)
      (dotimes (column 4)
        (let ((cell (if (= n 255) 2 (aref figure-cells n i))))
          (setf (aref oam at) (if (= cell 2) 0 (+ y 16 (* row 8)))
                (aref oam (+ at 1)) (+ x 8 (* column 8))
                (aref oam (+ at 2)) (+ 200 (* slot 16) i)
                (aref oam (+ at 3)) (logior 8 (if silhouette 7 (+ (* slot 2) cell)))))
        (incf at 4) (incf i)))))

(defroutine put-figures ()
  (let* ((n (logand (ash frame-count -2) 31))
         (one (if floats (aref floating n) (if (< n 16) 0 1))) (two (if floats (aref floating (logxor n 16)) (if (< (logand (+ n 8) 31) 16) 0 1))))
    (put-figure own 8 (aref figure-x 0) (+ (aref figure-y 0) one))
    (unless silhouette (put-figure 2 24 (aref figure-x 2) (+ (aref figure-y 2) two)))))

(defroutine no-figures () (setf (aref looks 0) 255 (aref looks 1) 255 (aref looks 2) 255) (hide-sprites))

(defram showing bool)                           ; are there figures?
(defroutine frame ()
  (wait-frame)
  (when showing (when (= (logand frame-count 3) 0) (put-figures))))
(defroutine frames ((n u8)) (dotimes (i n) (frame)))

(defroutine fade-out () (dotimes (i 4) (set-brightness (- 3 i)) (frames 2)))
(defroutine fade-in () (dotimes (i 4) (set-brightness (+ i 1)) (frames 2)))

;;; ---- sounds --------------------------------------------------------------------------------------------------------------------------------

(defroutine beep-move () (play-tone 880 1))
(defroutine beep-on () (play-tone 1175 3))
(defroutine beep-off () (play-tone 587 2))
(defroutine chime ((n u8))
  "Note N of the scale in PITCH."
  (let ((f (aref pitch n))) (setf rnr10 0 rnr11 #x80 rnr12 #xA2 rnr13 (lo f) rnr14 (logior #x80 (hi f)))))

;;; ---- changing shape ------------------------------------------------------------------------------------------------------------------------

(defdata ring-x u8 (loop for i below 32 collect (mod (round (* 20 (cos (/ (* 6.2832 i) 32)))) 256)) :near t)
(defdata ring-y u8 (loop for i below 32 collect (mod (round (* 20 (sin (/ (* 6.2832 i) 32)))) 256)) :near t)
(defdata change-wait u8 '(14 13 11 10 9 8 7 6 5 4 4 3 3 2 2 2 2 2 2 2) :near t)
(defdata change-note u8 '(13 16 20 23 25 20 23 25 28 32 25 28 32 35 28 32 35 32 35 36) :near t)

(defroutine put-sparks ((turn u8))
  (dotimes (i 8)
    (let ((n (logand (+ (* i 4) turn) 31)) (at (* i 4)))
      (setf (aref oam at) (+ (aref figure-y 0) 28 (aref ring-y n)) (aref oam (+ at 1)) (+ (aref figure-x 0) 20 (aref ring-x n))
            (aref oam (+ at 2)) (if (logtest (+ i (ash turn -2)) 1) spark-1 spark-2) (aref oam (+ at 3)) 6))))
(defroutine hide-sparks () (dotimes (i 8) (hide-sprite i)))

(defroutine change-shape ((n u8))
  "Between what she is and figure N, faster and faster, and then she is N."
  (let ((new (logxor own 1)) (turn u8 0))
    (load-figure new n)
    (silhouette-color #xFF #x7F)
    (dotimes (i 24) (put-sparks turn) (incf turn) (frame))
    (setf silhouette t)
    (dotimes (i (length change-wait))
      (chime (aref change-note i))
      (put-figures)
      (dotimes (j (aref change-wait i)) (put-sparks turn) (incf turn) (wait-frame))
      (setf own (logxor own 1)))
    (setf own new silhouette nil)
    (play-noise #x44 4)
    (set-brightness 8)
    (put-figures)
    (dotimes (i 4) (set-brightness (- 7 i)) (put-sparks turn) (incf turn 2) (frames 3))
    (dotimes (i 24) (put-sparks turn) (incf turn) (frame))
    (hide-sparks)
    (setf form n (aref shapes-seen n) 1)))

;;; ---- words ---------------------------------------------------------------------------------------------------------------------------------

(defram words (array u8 160))
(defroutine fetch-piece ((n u16))
  (let ((at (aref piece-start n)))
    (case (aref piece-table n)
      (0 (copy-from words-0 at (address-of words) 140))
      (1 (copy-from words-1 at (address-of words) 140))
      (t (copy-from words-2 at (address-of words) 140)))))

(defroutine print-piece ((x u8) (y u8) (n u16) (slowly bool))
  "Letter by letter if SLOWLY, until A or B is pressed."
  (fetch-piece n)
  (let ((i u8 0) (column u8 x))
    (loop
      (let ((c (aref words i)))
        (when (= c 0) (return))
        (if (= c 10)
            (setf column x y (+ y 1))
            (progn (set-tile column y c) (incf column)
                   (when slowly (frame) (when (pressed a b) (setf slowly nil))))))
      (incf i))))

(defroutine clear-box () (fill-tiles 0 11 20 7 32))

(defroutine wait-for-a ()
  (frame)
  (while (not (pressed a b start)) (set-tile 18 17 (if (logtest frame-count 16) more-text 32)) (frame))
  (set-tile 18 17 32)
  (beep-move))

(defroutine show-gifts ()
  "The line between the picture and the words, with what the four crafts gave her."
  (fill-tiles 0 10 20 1 rule)
  (dotimes (i 4)
    (set-tile (+ 14 i) 10 (if (logtest facts (case i (0 (fact sprig)) (1 (fact rope)) (2 (fact needle)) (t (fact mask)))) (+ gifts i) no-gift))))

;;; ---- choosing ------------------------------------------------------------------------------------------------------------------------------

(defram option-row (array u8 6)) (defram option-id (array u8 6)) (defram options u8) (defram option-at u8) (defram option-x u8) ; the column of the pointer

(defroutine add-option ((id u8) (lines u8))
  (setf (aref option-row options) option-at (aref option-id options) id)
  (incf options) (incf option-at lines))
(defroutine no-options ((row u8)) (setf options 0 option-at row option-x 0))

(defroutine pick () (:returns u8)
  "The ID of what is chosen, 254 for B, or 255 for START."
  (let ((n u8 0))
    (set-tile option-x (aref option-row 0) pointer)
    (loop
      (frame)
      (when (pressed up down)
        (set-tile option-x (aref option-row n) 32)
        (if (pressed down) (setf n (if (= (+ n 1) options) 0 (+ n 1))) (setf n (if (= n 0) (- options 1) (- n 1))))
        (set-tile option-x (aref option-row n) pointer)
        (beep-move))
      (when (pressed a) (beep-on) (return-from pick (aref option-id n)))
      (when (pressed b) (beep-off) (return-from pick 254))
      (when (pressed start) (beep-off) (return-from pick 255))))
  0)

;;; ---- places --------------------------------------------------------------------------------------------------------------------------------

(defram place u8) (defram who u8)

(defroutine load-place ((n u8))
  "Its picture at the top; the screen must be off."
  (setf place n rvbk 1)
  (let ((at (* (u16 (logand n 3)) 3200)))
    (case (ash n -2)
      (0 (copy-from scene-art-0 at #x8000 3200))
      (1 (copy-from scene-art-1 at #x8000 3200))
      (2 (copy-from scene-art-2 at #x8000 3200))
      (t (copy-from scene-art-3 at #x8000 3200))))
  (setf rvbk 0)
  (dotimes (i 56) (setf (aref palette-data (+ i 8)) (aref scene-colors n i)))
  (let ((i u8 0))
    (dotimes (y 10) (dotimes (x 20) (set-colored-tile x y i (aref scene-cells n i)) (incf i))))
  (show-palettes))

(defroutine spark-colors ()
  (setf (aref palette-data 114) #x7F (aref palette-data 115) #x2F (aref palette-data 116) #xDF (aref palette-data 117) #x1A (aref palette-data 118) #xFF (aref palette-data 119) #x7F))

(defroutine show-place ((n u8) (other u8))
  "Go to a place where OTHER is, with everything dark in between."
  (fade-out)
  (screen-off)
  (setf showing nil who other)
  (hide-sprites)
  (load-place n)
  (fill-tiles 0 10 20 8 32)
  (if (= other 255) (setf (aref figure-x 0) 64) (setf (aref figure-x 0) 32))
  (setf floats (= (aref place-floats n) 1))
  (setf (aref figure-x 2) 96 (aref figure-y 0) (if floats 28 42) (aref figure-y 2) 42)
  (setf own 0) (load-figure 0 form) (load-figure 2 other)
  (spark-colors) (show-palettes)
  (show-gifts)
  (screen-on)
  (setf showing t) (put-figures)
  (start-song (aref place-song n))
  (fade-in))

;;; ---- the pages -----------------------------------------------------------------------------------------------------------------------------

(defroutine hours () (:returns u8)
  (let ((n u8 0))
    (when (logtest facts (fact at-hedge)) (incf n)) (when (logtest facts (fact at-tide)) (incf n))
    (when (logtest facts (fact at-shop)) (incf n)) (when (logtest facts (fact at-tower)) (incf n))
    n))
(defroutine gifts-held () (:returns u8)
  (let ((n u8 0))
    (when (logtest facts (fact sprig)) (incf n)) (when (logtest facts (fact rope)) (incf n))
    (when (logtest facts (fact needle)) (incf n)) (when (logtest facts (fact mask)) (incf n))
    n))

(defroutine true-now ((mask u16)) (:returns bool) (/= (logand facts mask) 0))

(defroutine open-p ((c u8)) (:returns bool)
  "Can she make choice C?"
  (and (or (= (aref choice-if c) 0) (true-now (aref choice-if c))) (not (true-now (aref choice-unless c)))))

(defroutine tell-page ((again bool))
  "Everything that is read on this page; the second time nothing happens to her."
  (let ((first (aref page-first here)) (turn-at (aref page-turn-at here)))
    (dotimes (i (aref page-count here))
      (clear-box)
      (when (and (= i turn-at) (not again)) (change-shape (aref page-turn-to here)))
      (print-piece 1 11 (+ first i) t)
      (wait-for-a))))

(defroutine offer ()
  "The choices that are open to her."
  (clear-box) (no-options 11)
  (let ((first (aref page-choice here)) (n u8 0) (lines u8 0) (gap u8 0))
    (dotimes (i (aref page-choices here)) (when (open-p (+ first i)) (incf n) (incf lines (aref choice-lines (+ first i)))))
    (when (<= (+ lines n) 7) (setf gap 1) (incf option-at)) ; there is room for empty lines
    (dotimes (i (aref page-choices here))
      (let ((c (+ first i)))
        (when (open-p c)
          (print-piece 2 option-at (aref choice-piece c) nil)
          (add-option c (+ (aref choice-lines c) gap)))))))

(defroutine stop-here () (:returns bool)
  "The small menu: does she want the title?"
  (clear-box) (no-options 12)
  (print-at 2 12 "Go on") (add-option 0 2) (print-at 2 14 "Stop for tonight") (print-at 2 15 "(it is saved)") (add-option 1 1)
  (= (pick) 1))

(defroutine go-to ((n u8))
  (when (= n +back+)
    (setf n (case (hours) (0 (page-named hub-1)) (1 (page-named hub-2)) (2 (page-named hub-3)) (t (page-named wall)))))
  (setf here n)
  (save-game))

(defroutine the-end ((n u8)) (:returns bool)
  "An ending; true if she goes back to her last choice."
  (setf (aref ends-seen n) 1 playing nil)
  (save-game)
  (clear-box)
  (print-at 1 11 "THE END, No.") (print-number 14 11 (+ n 1) 2)
  (print-text 1 12 ending-names n)
  (dotimes (i 4) (chime (case i (0 20) (1 25) (2 29) (t 32))) (frames 9))
  (let ((found u8 0))
    (dotimes (i +endings+) (when (= (aref ends-seen i) 1) (incf found)))
    (print-at 1 14 "Found    of") (print-number 7 14 found 2) (print-number 13 14 +endings+ 2))
  (no-options 16)
  (print-at 2 16 "Take that back") (add-option 0 1) (print-at 2 17 "Good night") (add-option 1 1)
  (let ((answer u8 254))
    (while (= answer 254) (setf answer (pick)))
    (= answer 0)))

(defroutine night ()
  "The story, from the page HERE until an end or START."
  (setf place 255)
  (loop
    (let ((before facts) (as form) (again nil))
      (when (or (/= place (aref page-place here)) (/= who (aref page-who here))) (show-place (aref page-place here) (aref page-who here)))
      (setf facts (logior facts (aref page-gain here)))
      (when (>= (gifts-held) 3) (setf facts (logior facts (fact all-three))))
      (loop
        (tell-page again)
        (setf again t)
        (show-gifts)
        (cond ((/= (aref page-end here) 255)
               (if (the-end (aref page-end here))
                   (progn (setf here last-page facts last-facts form last-form playing t place 255) (save-game) (return))
                   (return-from night)))
              ((/= (aref page-next here) 255) (go-to (aref page-next here)) (return))
              (t (let ((c u8 255))
                   (while (= c 255)
                     (offer)
                     (setf c (pick))
                     (when (and (= c 255) (stop-here)) (setf facts before form as) (save-game) (return-from night)))
                   (when (/= c 254)
                     (setf last-page here last-facts before last-form as)
                     (go-to (aref choice-to c))
                     (return)))))))))

;;; ---- the album -----------------------------------------------------------------------------------------------------------------------------

(defroutine blank-page ()
  (fade-out) (screen-off) (setf showing nil) (no-figures)
  (dotimes (y 18) (dotimes (x 20) (set-colored-tile x y 32 0)))
  (fill-tiles 0 1 20 1 rule) (fill-tiles 0 16 20 1 rule)
  (set-tile 0 17 left-arrow) (set-tile 19 17 pointer) (print-at 5 17 "B: closes"))

(defconst +end-pages+ (ceiling (length *endings*) 7))
(defroutine album-page ((n u8))
  (blank-page)
  (if (< n +end-pages+)
      (progn
        (print-at 0 0 "ENDINGS")
        (dotimes (i 7)
          (let ((e (+ (* n 7) i)) (y (+ 2 (* i 2))))
            (when (< e +endings+)
              (print-number 0 y (+ e 1) 2)
              (if (= (aref ends-seen e) 1)
                  (print-text 3 y ending-names e)
                  (print-at 3 y ". . . . . . ."))))))
      (let ((s (+ (- n +end-pages+) 1)))
        (print-at 0 0 "SHAPES") (print-number 12 0 s 2) (print-at 15 0 "of") (print-number 18 0 (- +shapes+ 1) 2)
        (load-figure 0 s)
        (setf own 0 floats nil silhouette (= (aref shapes-seen s) 0) (aref figure-x 0) 64 (aref figure-y 0) 52)
        (silhouette-color #x08 #x25)
        (put-figure 0 8 64 52)
        (if silhouette (print-at 8 13 "? ? ?") (print-text (- 10 (ash (name-size s) -1)) 13 shape-names s))))
  (screen-on) (fade-in))
(defroutine name-size ((s u8)) (:returns u8) (let ((n u8 0)) (while (/= (text-char shape-names s n) 0) (incf n)) n))

(defroutine album ()
  (let ((n u8 0) (most (+ +end-pages+ (- +shapes+ 2))))
    (loop
      (album-page n)
      (loop
        (wait-frame)
        (when (pressed right a) (beep-move) (setf n (if (= n most) 0 (+ n 1))) (return))
        (when (pressed left) (beep-move) (setf n (if (= n 0) most (- n 1))) (return))
        (when (pressed b start) (beep-off) (setf silhouette nil) (no-figures) (return-from album))))))

;;; ---- the beginning -------------------------------------------------------------------------------------------------------------------------

(defroutine title () (:returns u8)
  "0 to go on, 1 for a new night, 2 for the album."
  (fade-out) (screen-off)
  (setf showing nil) (no-figures)
  (load-place (place-named title))
  (fill-tiles 0 10 20 8 32) (fill-tiles 0 10 20 1 rule)
  (no-options 12) (setf option-x 4)
  (when playing (print-at 6 option-at "Go on") (add-option 0 1))
  (print-at 6 option-at "New night") (add-option 1 1)
  (print-at 6 option-at "Album") (add-option 2 1)
  (print-at 1 17 "a pick-a-path tale")
  (start-song 1)
  (screen-on) (fade-in)
  (let ((answer u8 255))
    (while (>= answer 254) (setf answer (pick)))
    answer))

(defroutine need-color ()
  (screen-off) (clear-screen)
  (print-at 4 7 "LANTERN TIDE") (print-at 2 9 "needs a Game Boy") (print-at 7 10 "Color.")
  (screen-on) (loop (wait-frame)))

(defroutine main ()
  (unless color-screen (need-color))
  (double-speed)
  (setf rnr52 #x80 rnr50 #x55 rnr51 #xFF)
  (load-wave)
  (setf buffer (logand (+ (address-of space) 15) #xFFF0))
  (load-game)
  (loop
    (case (title)
      (0 (night))
      (1 (setf here 0 facts 0 form 0 last-page 0 last-facts 0 last-form 0 playing t)
         (save-game)
         (night))
      (t (album)))))
