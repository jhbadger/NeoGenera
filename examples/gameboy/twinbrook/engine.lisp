;;;; engine.lisp -- the working parts of Snow Depth at Twinbrook, and the story that uses them.

(in-package :gb-user)

;;; Numbers the engine takes from the tables.
(defgbmacro sheet-number (name) (sheet name))
(defconst +court+ (area 'court)) (defconst +street+ (area 'street)) (defconst +basin+ (area 'basin)) (defconst +drains+ (area 'drains))
(defconst +tracks+ (piece 'court #\%))

;;; ---- what is saved ---------------------------------------------------------------------------------------------------------------------

(defsave stage u8)                              ; how far the story has come; the goals of story.lisp say what each stage is
(defsave place u8)                              ; the room
(defsave hero-x u8) (defsave hero-y u8)         ; pixels in the room, of the top left corner of the hero
(defsave most-hearts u8) (defsave hearts u8)
(defsave keys u8)
(defsave flags (array bool 32))
(defsave unlocked (array bool 16))
(defsave done (array bool 64))                  ; rooms whose shutters are open

;;; ---- the rest of the state -------------------------------------------------------------------------------------------------------------

(defconst +down+ 0) (defconst +up+ 1) (defconst +left+ 2) (defconst +right+ 3)

(defram facing u8)
(defram stride u8)
(defram safe u8)                                ; frames for which nothing can hurt the hero
(defram pushed u8) (defram push-way u8)         ; frames left of being knocked back, and where to
(defram swing u8)                               ; frames left of a blow with the ruler
(defram ball-out u8) (defram ball-x u8) (defram ball-y u8) (defram ball-way u8)         ; frames the ball has flown
(defram here (array u8 80))                     ; the ground of the room
(defram kinds (array u8 +pieces+))              ; what the pieces of this area do
(defram area u8 255)                            ; whose tiles are loaded
(defram hero-sheet u8 255)
(defram pending u8 255)                         ; a talk that has ended and may have consequences
(defram box-top u8 255)                         ; the row of the text box, or 255
(defram enemies u8)

(defconst +others+ 7)
(defram kind (array u8 +others+))               ; what is in each of the places for people, things and enemies; 255 nothing
(defram x-of (array u8 +others+)) (defram y-of (array u8 +others+))
(defram way (array u8 +others+))
(defram timer (array u8 +others+))
(defram mode (array u8 +others+))
(defram strength (array u8 +others+))
(defram hurt (array u8 +others+))               ; frames until it can be hit again
(defram tile-of (array u8 +others+))
(defram what (array u8 +others+))
(defram flag-of (array u8 +others+))
(defram cast-sheet (array u8 10)) (defram cast-size u8) (defram cast-tile u8)

;;; ---- frames ----------------------------------------------------------------------------------------------------------------------------

(defroutine frame () (wait-frame) (play-song))
(defroutine frames ((n u8)) (dotimes (i n) (frame)))

(defroutine lights ((light u8))
  "0 is white, 3 is normal."
  (if color-screen
      (set-brightness (case light (0 8) (1 7) (2 6) (t 4)))
      (case light
        (0 (setf rbgp #x00 robp0 #x00))
        (1 (setf rbgp #x40 robp0 #x40))
        (2 (setf rbgp #x94 robp0 #x90))
        (t (setf rbgp #xE4 robp0 #xE0 robp1 #x2C)))))
(defroutine fade-out () (lights 2) (frames 3) (lights 1) (frames 3) (lights 0) (frames 2))
(defroutine fade-in () (lights 1) (frames 3) (lights 2) (frames 3) (lights 3))

;;; ---- tiles -----------------------------------------------------------------------------------------------------------------------------

(defroutine tile-address ((tile u8)) (:returns u16) (+ #x8000 (* (u16 tile) 16)))

(defroutine load-figure ((sheet u8) (first u8) (tile u8) (count u8))
  "COUNT pictures of 16 by 16 of a sheet, from the picture FIRST on, with the screen off."
  (let ((to (tile-address tile)) (from (+ (* (u16 sheet) 256) (* (u16 first) 64))))
    (dotimes (i (* (u16 count) 64)) (poke to (aref people-art 0 (+ from i))) (incf to)))
  (dotimes (i (* count 4)) (setf (aref tile-palettes (+ tile i)) (aref people-color sheet (logand (ash i -1) 1)))))

(defroutine load-icons ()
  (dotimes (i 352) (poke (+ #x8800 i) (aref icon-art i)))
  (when (= hero-sheet (sheet-number tamsin))    ; her rolling pin instead of the ruler
    (dotimes (i 64) (poke (+ #x8820 (u16 i)) (aref icon-art (+ (u16 i) 288)))))
  (set-tile-palette +ball+ 12 0)                ; the ball, the key, the frame, the arrow and the snow
  (load-figure (sheet-number i-bun) 0 +bun+ 1)
  (load-palette scarlet)
  (set-tile-palette +heart+ 2 scarlet)
  (set-tile-palette +blade+ 4 5))

(defroutine load-face ((face u8))
  "While the screen is on."
  (dotimes (i 16)
    (setf (aref palette-data (+ 48 i)) (aref face-colors face i) (aref tile-palettes (+ 16 i)) (aref face-palettes face i)))
  (show-palettes)
  (dotimes (i 256) (set-byte (+ #x8100 (u16 i)) (if color-screen (aref face-art-2 face i) (aref face-art face i)))))

(defroutine load-hero ()
  (let ((sheet (cond ((= stage 3) (sheet-number carry)) ((and (>= stage 15) (< stage 18)) (sheet-number tamsin)) (t (sheet-number tim)))))
    (when (/= sheet hero-sheet)
      (setf hero-sheet sheet)
      (load-figure sheet 0 0 4)
      (load-icons))))

(defroutine load-area ()
  (let ((new (aref room-area place)))
    (when (/= new area)
      (setf area new)
      (dotimes (i 1024) (poke (+ #x8C00 i) (aref area-art new i)))
      (dotimes (i +pieces+) (setf (aref kinds i) (aref area-kind new i)))
      (dotimes (i 64) (setf (aref tile-palettes (+ +ground+ i)) (aref area-palettes new i)))
      (when (and (= new +court+) (< stage 5)) (setf new +areas+))         ; the last row has its colours at night
      (dotimes (i 40) (setf (aref palette-data (if (< i 32) (+ i 16) (+ i 32))) (aref area-colors new i))))))

(defroutine cast-member ((sheet u8) (count u8)) (:returns u8)
  "The first tile of COUNT pictures of SHEET, which are loaded if they are not there yet."
  (dotimes (i cast-size) (when (= (aref cast-sheet i) sheet) (return-from cast-member (aref cast-first i))))
  (let ((tile cast-tile))
    (setf (aref cast-sheet cast-size) sheet (aref cast-first cast-size) tile)
    (incf cast-size)
    (load-figure sheet 0 tile count)
    (incf cast-tile (* count 4))
    tile))
(defram cast-first (array u8 10))

;;; ---- the ground ------------------------------------------------------------------------------------------------------------------------

(defroutine ten-times ((n u8)) (:returns u8) (+ (ash n 3) (ash n 1)))
(defroutine spot-at ((x u8) (y u8)) (:returns u8) (+ (ash x -4) (ten-times (ash y -4))))
(defroutine kind-at ((x u8) (y u8)) (:returns u8) (aref kinds (aref here (spot-at x y))))

(defroutine draw-spot ((spot u8))
  (let* ((row (truncate spot 10)) (x (* 2 (- spot (ten-times row)))) (y (+ 2 (* 2 row))) (piece (* 4 (aref here spot))))
    (set-tile x y (aref area-piece area piece))
    (set-tile (+ x 1) y (aref area-piece area (+ piece 1)))
    (set-tile x (+ y 1) (aref area-piece area (+ piece 2)))
    (set-tile (+ x 1) (+ y 1) (aref area-piece area (+ piece 3)))))

(defroutine change-spot ((spot u8) (piece u8)) (setf (aref here spot) piece) (draw-spot spot))

(defroutine set-ground ()
  "The room as it is now: without what is unlocked, and with the tracks in the snow only on that night."
  (dotimes (i 80)
    (let ((piece (aref room-ground place i)))
      (when (and (= (aref kinds piece) +shutter+) (aref done place)) (setf piece 0))
      (when (and (= (aref kinds piece) +switch+) (aref done place)) (setf piece 1))
      (when (and (= area +court+) (= piece +tracks+) (/= stage 2) (/= stage 3)) (setf piece 0))
      (setf (aref here i) piece)))
  (dotimes (i +locks+)
    (when (and (= (aref lock-room i) place) (aref unlocked (aref lock-number i))) (setf (aref here (aref lock-spot i)) 0))))

;;; ---- the line at the top ---------------------------------------------------------------------------------------------------------------

(defroutine show-status ()
  (dotimes (i 10) (set-tile i 0 (cond ((< i hearts) +heart+) ((< i most-hearts) +no-heart+) (t 32))))
  (set-tile 15 0 (if (> keys 0) +key+ 32))
  (set-tile 16 0 (if (> keys 0) (+ 48 keys) 32))
  (set-tile 18 0 (if (aref flags +flag-got-ball+) +ball+ 32)))


;;; ---- sprites ---------------------------------------------------------------------------------------------------------------------------
;;; 0-3 the hero, 4-5 the ruler, 6 the ball, 7-34 the others, four each (or one with sixteen, from 19), 35-39 snowflakes.

(defroutine put-figure ((n u8) (x u8) (y u8) (tile u8) (flags u8))
  "A 16 by 16 picture; Y counts from the top of the room."
  (let ((left (if (logtest flags +flip-x+) 1 0)) (top (+ y 16)))
    (if (and (/= box-top 255) (< y (+ box-top 32)) (> (+ y 16) box-top))
        (dotimes (i 4) (hide-sprite (+ n i)))
        (progn
          (put-sprite n x top (+ tile left) flags)
          (put-sprite (+ n 1) (+ x 8) top (+ tile (logxor left 1)) flags)
          (put-sprite (+ n 2) x (+ top 8) (+ tile 2 left) flags)
          (put-sprite (+ n 3) (+ x 8) (+ top 8) (+ tile 2 (logxor left 1)) flags)))))

(defroutine figure-frame ((way u8) (stride u8)) (:returns u8)
  "The first tile, within its sheet, of somebody who walks."
  (cond ((= way +down+) 0) ((= way +up+) 4) ((logtest stride 8) 12) (t 8)))
(defroutine figure-flags ((way u8) (stride u8)) (:returns u8)
  (cond ((= way +right+) +flip-x+) ((= way +left+) 0) ((logtest stride 8) +flip-x+) (t 0)))

(defroutine draw-hero ()
  (if (logtest safe 4)
      (dotimes (i 4) (hide-sprite i))
      (put-figure 0 hero-x hero-y (figure-frame facing stride) (if (and (= hero-sheet (sheet-number tamsin)) (< facing +left+)) 0 (figure-flags facing stride))))
  (hide-sprite 4) (hide-sprite 5)
  (when (> swing 0)
    (let ((y (+ hero-y 16)))
      (case facing
        (0 (put-sprite 4 (+ hero-x 4) (+ y 14) (+ +blade+ 1) +flip-y+) (put-sprite 5 (+ hero-x 4) (+ y 22) +blade+ +flip-y+))
        (1 (put-sprite 4 (+ hero-x 4) (- y 14) +blade+) (put-sprite 5 (+ hero-x 4) (- y 6) (+ +blade+ 1)))
        (2 (put-sprite 4 (- hero-x 14) (+ y 5) (+ +blade+ 2)) (put-sprite 5 (- hero-x 6) (+ y 5) (+ +blade+ 3)))
        (t (put-sprite 4 (+ hero-x 14) (+ y 5) (+ +blade+ 3) +flip-x+) (put-sprite 5 (+ hero-x 22) (+ y 5) (+ +blade+ 2) +flip-x+)))))
  (if (> ball-out 0) (put-sprite 6 ball-x (+ ball-y 16) +ball+ 3) (hide-sprite 6)))

(defroutine draw-large ((i u8))
  (let ((flags (+ (if (logtest (aref hurt i) 2) +struck+ 0) (if (and (= (aref kind i) +thing-van+) (= (aref way i) +right+)) +flip-x+ 0)))
        (x (aref x-of i)) (y (aref y-of i)) (tile (aref tile-of i)))
    (let ((far (if (logtest flags +flip-x+) 16 0)))
      (put-figure 19 (+ x far) y tile flags)
      (put-figure 23 (+ x (logxor far 16)) y (+ tile 4) flags)
      (put-figure 27 (+ x far) (+ y 16) (+ tile 8) flags)
      (put-figure 31 (+ x (logxor far 16)) (+ y 16) (+ tile 12) flags))))
(defroutine hide-large () (dotimes (i 16) (hide-sprite (+ i 19))))

(defroutine draw-other ((i u8))
  (let ((n (+ 7 (* i 4))) (k (aref kind i)) (tile (aref tile-of i)) (flags 0))
    (cond ((or (= k 255) (= k +thing-look+)) (dotimes (j 4) (hide-sprite (+ n j))))
          ((and (>= k +thing-raccoon+) (<= k +thing-van+)) (if (and (= k +thing-blank+) (= (aref mode i) 1)) (hide-large) (draw-large i)))
          (t
           (cond ((= k +thing-lanyard+)
                  (setf flags (figure-flags (aref way i) (aref timer i)))
                  (incf tile (figure-frame (aref way i) (aref timer i))))
                 ((and (>= k +thing-crow+) (<= k +thing-null+) (/= k +thing-outlier+))
                  (when (logtest frame-count 8) (incf tile 4))
                  (when (= (aref way i) +right+) (setf flags +flip-x+))))
           (when (logtest (aref hurt i) 2) (setf flags (logior flags +struck+)))
           (put-figure n (aref x-of i) (aref y-of i) tile flags)))))

(defram flake-x (array u8 5)) (defram flake-y (array u8 5))
(defroutine draw-snow ()
  "Snow, or in April petals."
  (dotimes (i 5)
    (if (and (or (= area +court+) (= area +street+) (= area +basin+)) (= box-top 255))
        (progn
          (when (logtest (+ frame-count i) 1) (incf (aref flake-y i)))
          (when (= (logand (+ frame-count (* i 16)) 15) 0) (incf (aref flake-x i)))
          (when (> (aref flake-y i) 127) (setf (aref flake-y i) 0 (aref flake-x i) (random-below 152)))
          (when (> (aref flake-x i) 152) (setf (aref flake-x i) 0))
          (put-sprite (+ 35 i) (aref flake-x i) (+ (aref flake-y i) 16) +flake+))
        (hide-sprite (+ 35 i)))))

(defroutine draw-all ()
  (draw-hero)
  (if (aref room-boss place)
      (dotimes (i 3) (draw-other i))
      (dotimes (i +others+) (draw-other i)))
  (draw-snow))

;;; ---- talking ---------------------------------------------------------------------------------------------------------------------------

(defroutine box-frame ()
  (dotimes (x 20)
    (set-tile x box-top-tile (if (= x 0) +frame+ (if (= x 19) (+ +frame+ 2) (+ +frame+ 1))))
    (set-tile x (+ box-top-tile 5) (if (= x 0) (+ +frame+ 5) (if (= x 19) (+ +frame+ 7) (+ +frame+ 6)))))
  (dotimes (y 4) (set-tile 0 (+ box-top-tile y 1) (+ +frame+ 3)) (set-tile 19 (+ box-top-tile y 1) (+ +frame+ 4))))
(defram box-top-tile u8)

(defram speaker u8 255)
(defram telling bool)                           ; a story picture is shown, and the words are below it, without a box

(defroutine open-box ()
  (if (> hero-y 48) (setf box-top 0 box-top-tile 2) (setf box-top 80 box-top-tile 12))
  (draw-all)
  (frame)
  (box-frame)
  (setf speaker 255))

(defroutine close-box ()
  (let ((from (if (= box-top 0) 0 50)))
    (dotimes (i 30) (draw-spot (+ from i))))
  (frames 2)
  (setf box-top 255))

(defroutine wait-for-a ((x u8) (y u8))
  (loop
    (frame)
    (set-tile x y (if (logtest frame-count 16) (if telling 118 +more+) 32))      ; under a story picture a V is the arrow
    (when (or (pressed a) (pressed b)) (return)))
  (set-tile x y 32))

(defroutine show-page ((page u16))
  (let* ((at (aref pages-starts page)) (who (- (aref pages at) 64)) (left u8 1) (top u8 (+ box-top-tile 1)))
    (if telling
        (progn (setf left (if (= who 0) 1 3) top 12) (fill-tiles 0 11 20 6 32))
        (progn
          (fill-tiles 1 top 18 4 32)
          (when (> who 0)
            (when (/= who speaker) (setf speaker who) (load-face (- who 1)))
            (dotimes (i 16) (set-tile (+ 1 (logand i 3)) (+ top (ash i -2)) (+ 16 i)))
            (setf left 6))))
    (when (and telling (> who 0))
      (print-text 3 11 speaker-names (- who 1)))
    (let ((x left) (y top) (letter u8 0) (quick nil))
      (loop
        (incf at)
        (setf letter (aref pages at))
        (cond ((= letter 0) (return))
              ((= letter 124) (setf x left) (incf y))           ; |
              (t (set-tile x y letter) (incf x)
                 (unless quick
                   (when (logtest x 1) (blip))
                   (frame)
                   (when (pressed a) (setf quick t)))))))
    (if telling (wait-for-a 18 16) (wait-for-a 18 (+ top 3)))))
(deftexts speaker-names "TIM:" "TAMSIN:" "MRS. PELL:" "SARTORI:" "FERGUS:" "PRIYA:" "KERENSA:" "MR. PYM:" "LORRAINE:" "FISH MAN:" "LOOMIS:"
  "DENNING:" "MAN:" "CASHIER:" "MOTHER:" "NEIGHBOR:")

(defroutine blip () (setf rnr10 0 rnr11 #x80 rnr12 #x41 rnr13 #x80 rnr14 #x87))

(defroutine tell ((talk u8))
  "All pages of TALK."
  (let ((page (aref talk-start talk)) (end (aref talk-start (+ (u16 talk) 1))))
    (while (< page end) (show-page page) (incf page))))

(defroutine say-in-box ((talk u8)) (setf swing 0) (open-box) (tell talk) (close-box))
(defgbmacro say (name) (list 'say-in-box (say name)))

;;; ---- story pictures --------------------------------------------------------------------------------------------------------------------

(defroutine show-scene ((scene u8) (talk u8))
  "A picture that fills the upper half of the screen, and what is said to it.  The room must be entered again afterwards."
  (fade-out)
  (hide-sprites)
  (screen-off)
  (fill-tiles 0 0 20 18 32)
  (dotimes (i 56) (setf (aref palette-data (+ i 8)) (aref scene-colors scene i)))
  (let ((at u16 0) (tile u8 0) (to u16 #x8000) (row (if color-screen (aref scene-redrawn scene) scene)))
    (dotimes (i 160)
      (setf tile (if (< i 32) i (+ i 96)))
      (setf to (tile-address tile) at (aref scene-tiles row i))
      (dotimes (j 16)
        (poke to (if (< at +half+) (aref scene-art-1 at j) (aref scene-art-2 (+ (* (- at +half+) 16) j))))
        (incf to))
      (setf (aref tile-palettes tile) (aref scene-palettes scene i))
      (set-tile (rem i 20) (+ 1 (truncate i 20)) tile)))
  (setf area 255 hero-sheet 255 telling t box-top 255)
  (screen-on)
  (fade-in)
  (tell talk)
  (setf telling nil)
  (fade-out))
(defgbmacro scene (picture talk) (list 'show-scene (scene picture) (say talk)))

;;; ---- entering a room -------------------------------------------------------------------------------------------------------------------

(defroutine add-other ((i u8) (at u16))
  "Put the thing of the table at row AT in place I."
  (let ((k (aref things at 0)) (spot (aref things at 2)) (row u8 0))
    (setf row (truncate spot 10))
    (setf (aref kind i) k
          (aref x-of i) (* 16 (- spot (ten-times row))) (aref y-of i) (* 16 row)
          (aref what i) (aref things at 3) (aref flag-of i) (aref things at 6)
          (aref way i) 0 (aref timer i) (random-byte) (aref mode i) 0 (aref hurt i) 0
          (aref strength i) (cond ((= k +thing-raccoon+) 6) ((>= k +thing-blank+) 7) ((= k +thing-lanyard+) 3) ((= k +thing-drift+) 2) ((= k +thing-null+) 2) (t 1)))
    (when (>= k +thing-crow+) (incf enemies))
    (when (/= k +thing-look+)
      (setf (aref tile-of i)
            (cast-member (aref things at 1)
                         (cond ((>= k +thing-raccoon+) 4) ((= k +thing-lanyard+) 4) ((>= k +thing-crow+) 2) (t 1)))))))

(defroutine fill-room ()
  "Everybody and everything of this room at this stage."
  (setf cast-size 0 cast-tile +cast+ enemies 0 ball-out 0 swing 0)
  (dotimes (i +others+) (setf (aref kind i) 255))
  (let ((n u8 0) (at u8 (aref thing-start place)) (end u8 (aref thing-start (+ place 1))))
    (while (< at end)
      (let ((flag (aref things at 6)) (k (aref things at 0)))
        (when (and (>= stage (aref things at 4)) (<= stage (aref things at 5))
                   (or (= flag 0) (if (>= flag 64) (aref flags (- flag 64)) (not (aref flags flag))))
                   (or (/= k +thing-prize+) (aref done place))
                   ;; a room whose shutters are open stays quiet, and nothing bothers somebody whose arms are full
                   (or (< k +thing-crow+) (not (or (aref done place) (= stage 3)))))
          (add-other n (u16 at))
          (incf n)))
      (incf at))))

(defroutine enter ()
  "Show the room PLACE."
  (hide-sprites)
  (screen-off)
  (load-hero)
  (load-area)
  (set-ground)
  (dotimes (i 80) (draw-spot i))
  (fill-room)
  (fill-tiles 0 0 20 2 32)
  (print-text 0 1 room-names (aref room-name place))
  (show-status)
  (screen-on)
  (start-song (cond ((aref room-boss place) (if (aref done place) 3 6)) ((= area +court+) (if (< stage 5) 5 1)) (t (aref area-song area))))
  (draw-all)
  (fade-in))

(defroutine go-to ((room u8) (spot u8))
  (fade-out)
  (setf place room)
  (let ((row (truncate spot 10))) (setf hero-y (* 16 row) hero-x (* 16 (- spot (ten-times row)))))
  (enter))
(defgbmacro go (room x y) (list 'go-to (room room) (spot x y)))

;;; ---- walking ---------------------------------------------------------------------------------------------------------------------------

(defgbmacro near (a b distance) `(or (< (- ,a ,b) ,distance) (< (- ,b ,a) ,distance)))

(defroutine bars ((x u8) (y u8)) (:returns bool)
  (let ((k (kind-at x y))) (and (/= k +open+) (/= k +door+))))

(defroutine fits ((x u8) (y u8)) (:returns bool)
  "Could a figure stand there?  Only its lower half counts."
  (not (or (bars (+ x 3) (+ y 8)) (bars (+ x 12) (+ y 8)) (bars (+ x 3) (+ y 15)) (bars (+ x 12) (+ y 15)))))

(defroutine hero-fits ((x u8) (y u8)) (:returns bool)
  (unless (fits x y) (return-from hero-fits nil))
  (dotimes (i +others+)
    (when (and (= (aref kind i) +thing-person+) (near x (aref x-of i) 12) (near y (aref y-of i) 10)
               (not (and (near hero-x (aref x-of i) 12) (near hero-y (aref y-of i) 10))))
      (return-from hero-fits nil)))
  t)

(defroutine leave ((way u8))
  "Go over the edge, if there is something."
  (let ((to (aref room-exit place way)))
    (when (/= to 255)
      (fade-out)
      (setf place to)
      (case way (0 (setf hero-y 0)) (1 (setf hero-y 112)) (2 (setf hero-x 144)) (t (setf hero-x 0)))
      (enter))))

(defroutine step-hero ((way u8))
  "One pixel.  At a corner the hero slips around it."
  (case way
    (0 (cond ((= hero-y 112) (leave way))
             ((hero-fits hero-x (+ hero-y 1)) (incf hero-y))
             (t (slip-x (+ hero-y 1)))))
    (1 (cond ((= hero-y 0) (leave way))
             ((hero-fits hero-x (- hero-y 1)) (decf hero-y))
             (t (slip-x (- hero-y 1)))))
    (2 (cond ((= hero-x 0) (leave way))
             ((hero-fits (- hero-x 1) hero-y) (decf hero-x))
             (t (slip-y (- hero-x 1)))))
    (t (cond ((= hero-x 144) (leave way))
             ((hero-fits (+ hero-x 1) hero-y) (incf hero-x))
             (t (slip-y (+ hero-x 1)))))))
(defroutine slip-x ((y u8))
  (cond ((and (>= hero-x 6) (fits (- hero-x 6) y) (hero-fits (- hero-x 1) hero-y)) (decf hero-x))
        ((and (<= hero-x 138) (fits (+ hero-x 6) y) (hero-fits (+ hero-x 1) hero-y)) (incf hero-x))))
(defroutine slip-y ((x u8))
  (cond ((and (>= hero-y 6) (fits x (- hero-y 6)) (hero-fits hero-x (- hero-y 1))) (decf hero-y))
        ((and (<= hero-y 106) (fits x (+ hero-y 6)) (hero-fits hero-x (+ hero-y 1))) (incf hero-y))))

(defroutine try-door ()
  (when (= (kind-at (+ hero-x 8) (+ hero-y 12)) +door+)
    (let ((spot (spot-at (+ hero-x 8) (+ hero-y 12))))
      (dotimes (i +doors+)
        (when (and (= (aref door-room i) place) (= (aref door-spot i) spot) (>= stage (aref door-stage i)))
          (play-noise #x55 2)
          (go-to (aref door-to i) (aref door-at i))
          (return))))))

(defroutine ahead-x ((distance u8)) (:returns u8)
  (case facing (2 (- (+ hero-x 8) distance)) (3 (+ hero-x 8 distance)) (t (+ hero-x 8))))
(defroutine ahead-y ((distance u8)) (:returns u8)
  (case facing (0 (+ hero-y 10 distance)) (1 (- (+ hero-y 10) distance)) (t (+ hero-y 10))))

(defroutine try-lock ()
  "Walking against a locked door with a key opens it."
  (let ((x (ahead-x 10)) (y (ahead-y 10)))
    (when (and (< x 160) (< y 128) (= (kind-at x y) +lock+) (> keys 0))
      (let ((spot (spot-at x y)))
        (dotimes (i +locks+)
          (when (and (= (aref lock-room i) place) (= (aref lock-spot i) spot))
            (setf (aref unlocked (aref lock-number i)) t)
            (decf keys)
            (change-spot spot 0)
            (play-noise #x37 3)
            (show-status)
            (return)))))))

(defroutine walk ()
  (let ((way u8 255))
    (cond ((held :down) (setf way +down+)) ((held :up) (setf way +up+)) ((held :left) (setf way +left+)) ((held :right) (setf way +right+)))
    (when (/= way 255)
      (let ((before place))
        (setf facing way)
        (incf stride)
        (step-hero way)
        ;; three pixels in two frames, but two in three with somebody in one's arms
        (when (and (= place before) (/= stage 3) (logtest stride 1)) (step-hero way))
        (when (= place before) (try-lock) (try-door))))))

;;; ---- blows -----------------------------------------------------------------------------------------------------------------------------

(defroutine open-room ()
  "The room is done: open its shutters and bring its prize."
  (setf (aref done place) t)
  (play-tone 784 4)
  (dotimes (i 80)
    (let ((k (aref kinds (aref here i))))
      (cond ((= k +shutter+) (change-spot i 0)) ((= k +switch+) (change-spot i 1)))))
  (frames 2)
  (let ((pending-before pending)) (fill-prizes) (setf pending pending-before)))

(defroutine fill-prizes ()
  (let ((at u8 (aref thing-start place)) (end u8 (aref thing-start (+ place 1))) (away nil))
    (while (< at end)
      (when (and (= (aref things at 0) +thing-prize+) (>= stage (aref things at 4)) (<= stage (aref things at 5)) (not (aref flags (aref things at 6))))
        (setf away t))
      (incf at))
    (when away
      (screen-off)
      (fill-room)
      (screen-on))))

(defroutine harm-other ((i u8))
  (let ((k (aref kind i)))
    (when (and (>= k +thing-crow+) (/= k 255) (/= k +thing-shot+) (= (aref hurt i) 0)
               ;; the large ones can be hit only at the right time
               (or (< k +thing-raccoon+) (and (= k +thing-blank+) (= (aref mode i) 0)) (and (/= k +thing-blank+) (= (aref mode i) 2))))
      (play-noise #x44 2)
      (setf (aref hurt i) 24)
      (decf (aref strength i))
      (when (= (aref strength i) 0)
        (setf (aref kind i) 255)
        (play-noise #x63 4)
        (decf enemies)
        (cond ((>= k +thing-raccoon+) (hide-large) (dotimes (j +others+) (setf (aref kind j) 255)) (setf enemies 0) (beat-boss))
              ((and (= (logand (random-byte) 3) 0) (< hearts most-hearts))
               (setf (aref kind i) +thing-item+ (aref what i) +item-bun+ (aref flag-of i) 0 (aref tile-of i) +bun+)))
        (when (and (= enemies 0) (= (aref room-rule place) 1) (not (aref done place))) (open-room))))))

(defroutine flash ((greys u8) (brightness u8)) (if color-screen (set-brightness brightness) (setf rbgp greys)))

(defroutine beat-boss ()
  (start-song 0)
  (dotimes (i 6) (play-noise #x73 2) (flash #x1B 6) (frames 4) (flash #xE4 4) (frames 4))
  (when (= place +in-data-8+) (setf stage 14 pending +say-blank-gone+))
  (when (= place +in-drive+) (setf pending +say-van+)))

(defroutine hit-at ((x u8) (y u8))
  "Something hard comes down at X, Y."
  (dotimes (i +others+)
    (let ((k (aref kind i)))
      (when (/= k 255)
        (if (and (>= k +thing-raccoon+) (<= k +thing-van+))
            (when (and (near x (+ (aref x-of i) 16) 20) (near y (+ (aref y-of i) 16) 20)) (harm-other i))
            (when (and (near x (+ (aref x-of i) 8) 13) (near y (+ (aref y-of i) 8) 13)) (harm-other i))))))
  (when (and (< x 160) (< y 128) (= (kind-at x y) +switch+)) (open-room)))

(defroutine swing-at-ground ()
  (let ((x (ahead-x 14)) (y (ahead-y 12)))
    (when (and (< x 160) (< y 128) (= (kind-at x y) +breaks+))
      (change-spot (spot-at x y) 0)
      (play-noise #x55 2))))

(defroutine update-blows ()
  (when (> swing 0)
    (when (= swing 7) (hit-at (ahead-x 18) (ahead-y 16)) (swing-at-ground))
    (when (> swing 0) (decf swing)))
  (when (> ball-out 0)
    (incf ball-out)
    (if (< ball-out 32)
        (progn
          (case ball-way (0 (incf ball-y 3)) (1 (decf ball-y 3)) (2 (decf ball-x 3)) (t (incf ball-x 3)))
          (if (or (> ball-x 155) (> ball-y 123))
              (setf ball-out 32)
              (let ((k (kind-at (+ ball-x 4) (+ ball-y 4))))
                (when (or (= k +solid+) (= k +breaks+) (= k +shutter+) (= k +lock+) (= k +switch+)) (setf ball-out 32)))))
        ;; on the way back it goes through everything
        (progn
          (dotimes (j 3)
            (cond ((< ball-x (+ hero-x 4)) (incf ball-x)) ((> ball-x (+ hero-x 4)) (decf ball-x)))
            (cond ((< ball-y (+ hero-y 6)) (incf ball-y)) ((> ball-y (+ hero-y 6)) (decf ball-y))))
          (when (and (near ball-x (+ hero-x 4) 6) (near ball-y (+ hero-y 6) 6)) (setf ball-out 0))
          (when (> ball-out 200) (setf ball-out 0))))
    (when (> ball-out 0) (hit-at (+ ball-x 4) (+ ball-y 4)))))

(defroutine harm-hero ((from-x u8) (from-y u8))
  (when (and (= safe 0) (> hearts 0))
    (decf hearts)
    (play-noise #x71 3)
    (show-status)
    (setf safe 70 pushed 8)
    (setf push-way (if (near hero-x from-x 9) (if (< hero-y from-y) +up+ +down+) (if (< hero-x from-x) +left+ +right+)))))

;;; ---- the others ------------------------------------------------------------------------------------------------------------------------

(defroutine step-other ((i u8) (way u8)) (:returns bool)
  "One pixel, if there is room and it is not over the edge."
  (let ((x (aref x-of i)) (y (aref y-of i)))
    (case way (0 (incf y)) (1 (decf y)) (2 (decf x)) (t (incf x)))
    (if (and (<= x 144) (<= y 112) (fits x y) (/= (kind-at (+ x 8) (+ y 12)) +door+))
        (progn (setf (aref x-of i) x (aref y-of i) y) t)
        nil)))

(defroutine way-to-hero ((x u8) (y u8)) (:returns u8)
  "Along the longer distance."
  (let ((dx (if (> hero-x x) (- hero-x x) (- x hero-x))) (dy (if (> hero-y y) (- hero-y y) (- y hero-y))))
    (if (> dx dy) (if (> hero-x x) +right+ +left+) (if (> hero-y y) +down+ +up+))))

(defroutine wander ((i u8) (chance u8))
  "Go on, and turn now and then."
  (when (or (not (step-other i (aref way i))) (< (random-byte) chance)) (setf (aref way i) (logand (random-byte) 3))))

(defroutine drift-to-hero ((i u8))
  "Straight at the hero, over everything."
  (cond ((< (aref x-of i) hero-x) (incf (aref x-of i)) (setf (aref way i) +right+))
        ((> (aref x-of i) hero-x) (decf (aref x-of i)) (setf (aref way i) +left+)))
  (cond ((< (aref y-of i) hero-y) (incf (aref y-of i))) ((> (aref y-of i) hero-y) (decf (aref y-of i)))))

(defroutine bounce ((i u8))
  "Slantwise; MODE has a bit for each direction."
  (let ((m (aref mode i)))
    (unless (step-other i (if (logtest m 1) +right+ +left+)) (setf m (logxor m 1)))
    (unless (step-other i (if (logtest m 2) +down+ +up+)) (setf m (logxor m 2)))
    (setf (aref mode i) m)))

(defroutine move-lanyard ((i u8))
  (let ((x (aref x-of i)) (y (aref y-of i)))
    (if (or (near x hero-x 12) (near y hero-y 12) (> (aref hurt i) 0))
        (progn                                  ; he sees you
          (setf (aref way i) (way-to-hero x y))
          (when (logtest (aref timer i) 3) (step-other i (aref way i))))
        (when (logtest (aref timer i) 1) (wander i 6)))))

(defroutine throw-shot ((i u8) (sheet-tile u8))
  "A number, thrown at the hero from the middle of I."
  (dotimes (j 3)
    (when (= (aref kind j) 255)
      (setf (aref kind j) +thing-shot+ (aref x-of j) (+ (aref x-of i) 8) (aref y-of j) (+ (aref y-of i) 8) (aref tile-of j) sheet-tile
            (aref timer j) 0 (aref hurt j) 0 (aref way j) (way-to-hero (+ (aref x-of i) 8) (+ (aref y-of i) 8)))
      (return))))

(defroutine move-raccoon ((i u8))
  "He watches, he runs, he hits the wall; and then he can be hit."
  (let ((x (aref x-of i)) (y (aref y-of i)))
    (case (aref mode i)
      (0 (when (> (aref timer i) 50) (setf (aref way i) (way-to-hero (+ x 8) (+ y 8)) (aref mode i) 1 (aref timer i) 0)))
      (1 (dotimes (n 2)
           (case (aref way i)
             (0 (if (< y 80) (incf y) (setf (aref mode i) 2))) (1 (if (> y 10) (decf y) (setf (aref mode i) 2)))
             (2 (if (> x 16) (decf x) (setf (aref mode i) 2))) (t (if (< x 112) (incf x) (setf (aref mode i) 2)))))
         (setf (aref x-of i) x (aref y-of i) y)
         (when (= (aref mode i) 2) (play-noise #x72 3) (setf (aref timer i) 0)))
      (t (when (> (aref timer i) 70) (setf (aref mode i) 0 (aref timer i) 0))))))

(defroutine move-blank ((i u8))
  "Now it is there, and now it isn't."
  (case (aref mode i)
    (0 (when (= (aref timer i) 40) (throw-shot i (aref tile-of 1)))
       (when (> (aref timer i) 90) (setf (aref mode i) 1 (aref timer i) 0)))
    (t (when (> (aref timer i) 45)
         (setf (aref mode i) 0 (aref timer i) 0
               (aref x-of i) (+ 16 (random-below 96)) (aref y-of i) (+ 12 (random-below 66)))))))

(defroutine move-van ((i u8))
  "Two crossings of the drive, where the hero is; then the engine dies for a while."
  (let ((x (aref x-of i)))
    (case (aref mode i)
      (2 (when (> (aref timer i) 110) (setf (aref mode i) 0 (aref timer i) 0)))
      (t (when (> (aref timer i) 30)
           (if (= (aref way i) +left+)
               (if (> x 3) (decf x 3) (setf (aref way i) +right+ (aref timer i) 0))
               (if (< x 125) (incf x 3) (setf (aref way i) +left+ (aref timer i) 0)))
           (when (= (aref timer i) 0)
             (incf (aref mode i))
             (setf (aref y-of i) (if (< hero-y 40) 32 (if (> hero-y 76) 76 hero-y)))
             (when (= (aref mode i) 2) (setf x (if (= x 0) 0 x)) (play-noise #x75 5)))
           (setf (aref x-of i) x))))))

(defroutine move-other ((i u8))
  (let ((k (aref kind i)) (tick (aref timer i)))
    (incf (aref timer i))
    (when (> (aref hurt i) 0)
      (decf (aref hurt i))
      (when (and (< k +thing-raccoon+) (> (aref hurt i) 15)) ; knocked back, away from the hero
        (let ((back (logxor (way-to-hero (aref x-of i) (aref y-of i)) 1)))
          (step-other i back)
          (step-other i back))
        (return-from move-other)))
    (cond ((= k +thing-crow+)
           (when (> (aref mode i) 0) (when (logtest tick 1) (drift-to-hero i)))
           (when (and (near (aref x-of i) hero-x 56) (near (aref y-of i) hero-y 56)) (setf (aref mode i) 1))
           (when (= tick 0) (setf (aref mode i) 0)))
          ((= k +thing-drift+) (when (= (logand tick 3) 0) (wander i 8)))
          ((= k +thing-rat+) (when (logtest tick 3) (wander i 10)))
          ((= k +thing-lanyard+) (move-lanyard i))
          ((= k +thing-outlier+) (bounce i))
          ((= k +thing-null+) (when (= (logand tick 3) 0) (drift-to-hero i)))
          ((= k +thing-raccoon+) (move-raccoon i))
          ((= k +thing-blank+) (move-blank i))
          ((= k +thing-van+) (move-van i))
          ((= k +thing-shot+) (unless (and (step-other i (aref way i)) (step-other i (aref way i))) (setf (aref kind i) 255))))))

(defroutine touch-other ((i u8))
  (let ((k (aref kind i)) (x (aref x-of i)) (y (aref y-of i)))
    (cond ((or (= k 255) (= k +thing-person+) (= k +thing-look+)))
          ((or (= k +thing-item+) (= k +thing-prize+))
           (when (and (near x hero-x 12) (near y hero-y 12)) (take i)))
          ((and (>= k +thing-raccoon+) (<= k +thing-van+))
           (when (and (near (+ x 8) hero-x 20) (near (+ y 8) hero-y 18) (/= (aref mode i) (if (= k +thing-blank+) 1 2)))
             (harm-hero (+ x 8) (+ y 8))))
          (t (when (and (near x hero-x 11) (near y hero-y 11) (= (aref hurt i) 0)) (harm-hero x y))))))

;;; ---- things ----------------------------------------------------------------------------------------------------------------------------

(defroutine more-hearts () (when (< most-hearts 10) (incf most-hearts)) (setf hearts most-hearts))

(defroutine take ((i u8))
  "Pick up thing I."
  (let ((item (aref what i)) (flag (aref flag-of i)))
    (setf (aref kind i) 255)
    (when (> flag 0) (setf (aref flags flag) t))
    (play-tone 1047 4)
    (case item
      (+item-bun+ (setf hearts (min most-hearts (+ hearts 2))))
      (+item-key+ (incf keys))
      (+item-ruler+ (setf stage 1 pending +say-ruler+))
      (+item-flour+ (setf pending +say-flour+))
      (+item-butter+ (setf pending +say-butter+))
      (+item-sock+ (setf stage 10 pending +say-sock+))
      (+item-ball+ (setf pending +say-ball+))
      (+item-thermos+ (more-hearts) (setf pending +say-thermos+))
      (+item-scone+ (more-hearts) (setf pending +say-scone+)))
    (show-status)))

(defroutine use-board ()
  "Measure the snow, which saves the game."
  (cond ((= stage 0) (say no-ruler))
        ((= stage 3) (say goal-3))
        (t
         (when (= stage 1) (if (= place +in-yard+) (setf stage 2) (progn (say goal-1) (return-from use-board))))
         (setf hearts most-hearts)
         (show-status)
         (save-game)
         (play-tone 880 5)
         (if (and (= stage 2) (= place +in-yard+))
             (progn (say measure-first) (fade-out) (enter))
             (say measured)))))

(defroutine use-a ()
  "Talk to whoever is there, or read, or measure; and otherwise swing."
  (let ((x (ahead-x 14)) (y (ahead-y 12)))
    (dotimes (i +others+)
      (when (and (<= (aref kind i) +thing-look+) (near x (+ (aref x-of i) 8) 11) (near y (+ (aref y-of i) 8) 11))
        (setf pending (aref what i))
        (return-from use-a)))
    (cond ((and (< x 160) (< y 128) (= (kind-at x y) +board+)) (use-board))
          ((and (/= stage 0) (/= stage 3) (= swing 0)) (setf swing 10) (play-noise #x22 1)))))

(defroutine use-b ()
  (when (and (aref flags +flag-got-ball+) (= ball-out 0) (/= stage 3))
    (setf ball-out 1 ball-x (+ hero-x 4) ball-y (+ hero-y 6) ball-way facing)
    (play-noise #x21 1)))

;;; ==== the story ==================================================================================================================

(defroutine shopping-done () (:returns bool)
  (and (aref flags +flag-got-flour+) (aref flags +flag-got-butter+) (aref flags +flag-got-salmon+) (aref flags +flag-got-sweater+)))

(defroutine happen ((talk u8))
  "Say TALK, and do what follows from it."
  (when (and (= talk +say-not-yet+) (shopping-done))
    (scene feast feast)
    (scene platform platform)
    (setf stage 6)
    (more-hearts)
    (setf facing +up+)
    (go hall 4 5)
    (return-from happen))
  (case talk
    (+say-van+ (say van-gone)
               (scene peacocks peacocks)
               (scene envelope envelope)
               (setf stage 18 hearts most-hearts facing +right+)
               (go basin-1 1 2)
               (return-from happen))
    (+say-notebook+ nil)
    (t (say-in-box talk)))
  (case talk
    (+say-find+ (setf stage 3) (fade-out) (enter))
    (+say-bring+ (scene couch couch) (setf stage 4 facing +down+) (go apartment 3 5))
    (+say-list+ (setf stage 5) (fade-out) (enter))
    (+say-fishman+ (setf (aref flags +flag-got-salmon+) t) (play-tone 1047 4) (say salmon) (fade-out) (enter))
    (+say-shopgirl+ (setf (aref flags +flag-got-sweater+) t) (play-tone 1047 4) (say sweater) (fade-out) (enter))
    (+say-lorraine+ (setf stage 7))
    (+say-marjorie+ (setf stage 8) (fade-out) (enter))
    (+say-thirty+ (setf stage 9) (fade-out) (enter))
    (+say-library+ (setf stage 11) (fade-out) (enter))
    (+say-catalogued+ (scene notebook notebook) (setf stage 12) (more-hearts) (go pell 5 2))
    (+say-car-go+ (setf facing +up+) (go garrett 5 5))
    (+say-sartori+ (setf stage 13 facing +up+) (go pell 4 5))
    (+say-plug+ (setf facing +up+) (go data-2 4 5))
    (+say-patches+ (scene heart heart) (scene convoy convoy)
                   (setf stage 15 keys 0 hearts most-hearts facing +up+) (go gate 4 5))
    (+say-bell+ (when (= stage 15) (setf stage 16)))
    (+say-loomis+ (setf (aref flags +flag-met-loomis+) t) (fade-out) (enter))
    (+say-kerensa+ (scene sisters sisters) (setf stage 17 facing +right+ hearts most-hearts) (go drive 1 4) (say van))
    (+say-none+ (scene blossoms blossoms) (the-end))))

(defroutine the-end ()
  (say-credits)
  (setf stage 0)
  (start-over))

(defroutine say-credits ()
  "The remarks and the credits, on an empty page."
  (hide-sprites)
  (screen-off)
  (fill-tiles 0 0 20 18 32)
  (screen-on)
  (setf telling t)
  (fade-in)
  (tell +say-remarks+)
  (tell +say-credits+)
  (setf telling nil)
  (fade-out))

;; Like switching off and on.  The number in A is how the start-up code knows the console.
(defroutine start-over () (if color-screen (asm (ld a #x11) (jp #x0100)) (asm (ld a 1) (jp #x0100))))

(defroutine fall ()
  "Out of hearts: back to where the snow was last measured, or to where this part began, with everything found so far."
  (start-song 0)
  (say fall)
  (setf hearts most-hearts safe 0 pushed 0)
  (cond ((= stage 3) (go yard-w 2 4))
        ((< stage 9) (go hall 4 5))
        ((= stage 9) (if (= area +drains+) (go drain-2 3 3) (go hall 4 5)))
        ((< stage 13) (go hall 4 5))
        ((< stage 15) (go data-2 4 5))
        ((= stage 16) (go rest-1 4 5))
        (t (go drive 1 4))))

;;; ---- the title -------------------------------------------------------------------------------------------------------------------------

(defram letters (array u8 1536))                ; the letters, while the title has their tiles

(defroutine show-title ()
  (lights 0)
  (screen-off)
  (dotimes (i 1536) (setf (aref letters i) (peek (+ #x8200 i))))
  (if color-screen
      (progn
        (dotimes (i (length title-art-2)) (poke (+ #x8000 i) (aref title-art-2 i)))
        (dotimes (i (length title-palettes)) (setf (aref tile-palettes i) (aref title-palettes i)))
        (dotimes (i 56) (setf (aref palette-data (+ i 8)) (aref title-colors i))))
      (dotimes (i (length title-art)) (poke (+ #x8000 i) (aref title-art i))))
  (dotimes (i 360) (set-tile (u8 (rem i 20)) (u8 (truncate i 20)) (if color-screen (aref title-map-2 i) (aref title-map i))))
  (screen-on)
  (start-song 1)
  (fade-in)
  (loop (frame) (random-byte) (when (or (pressed start) (pressed a)) (return)))
  (play-tone 1047 4)
  (fade-out)
  (screen-off)
  (dotimes (i 1536) (poke (+ #x8200 i) (aref letters i)))
  (set-tile-palette 32 96 0)
  (dotimes (i 64) (setf (aref palette-data (+ i 64)) (aref sprite-colors i)))
  (fill-tiles 0 0 20 18 32)
  (screen-on))

(defroutine choose () (:returns bool)
  "Continue the saved game?"
  (let ((again t))
    (print-at 3 4 "BASED ON THE")
    (print-at 3 5 "NOVEL BY")
    (print-at 3 6 "VIOLET G. SMITH")
    (print-at 5 10 "CONTINUE")
    (print-at 5 12 "NEW GAME")
    (fade-in)
    (loop
      (set-tile 3 10 (if again 62 32))
      (set-tile 3 12 (if again 32 62))
      (frame)
      (when (or (pressed up) (pressed down) (pressed select)) (setf again (not again)) (blip))
      (when (or (pressed start) (pressed a)) (return)))
    (fade-out)
    again))

(defroutine new-game ()
  (setf stage 0 place +in-apartment+ hero-x 64 hero-y 80 most-hearts 4 hearts 4 keys 0 facing +up+)
  (dotimes (i 32) (setf (aref flags i) nil))
  (dotimes (i 16) (setf (aref unlocked i) nil))
  (dotimes (i 64) (setf (aref done i) nil))
  (scene courtyard prologue))

(defroutine play ()
  (loop
    (frame)
    (draw-all)
    (when (> safe 0) (decf safe))
    (if (> pushed 0)
        (let ((before place) (x hero-x) (y hero-y))
          (decf pushed)
          (case push-way (0 (incf y 2)) (1 (decf y 2)) (2 (decf x 2)) (t (incf x 2)))
          (when (and (= place before) (<= x 144) (<= y 112) (fits x y)) (setf hero-x x hero-y y)))
        (when (= swing 0) (walk)))
    (when (pressed a) (use-a))
    (when (pressed b) (use-b))
    (when (pressed start) (say-in-box stage))
    (update-blows)
    (dotimes (i +others+)
      (when (>= (aref kind i) +thing-crow+) (when (/= (aref kind i) 255) (move-other i)))
      (touch-other i))
    (when (= hearts 0) (fall))
    (when (/= pending 255)
      (let ((talk pending)) (setf pending 255) (happen talk)))))

(defroutine main ()
  (double-speed)
  (setf rnr52 #x80 rnr51 #xFF rnr50 #x77)
  (load-wave)
  (dotimes (i 5) (setf (aref flake-x i) (* i 31) (aref flake-y i) (* i 25)))
  (show-title)
  (if (and (saved-game-p) (choose))
      (load-game)
      (new-game))
  (setf hearts most-hearts)
  (enter)
  (play))
