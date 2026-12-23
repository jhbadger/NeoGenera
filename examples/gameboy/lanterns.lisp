;;;; lanterns.lisp -- Lanterns: a small game in colour.  Light all eight lanterns before the night is over; moths put them out.
;;;;
;;;; Write the ROM with (gb:write-rom "lanterns.gb").  The arrows walk, and walking into a lantern lights it.  A catches a moth nearby.
;;;; On a Game Boy Color the garden goes from day to dusk to night; on the original it is the same game in greys.
;;;;
;;;; What to look at: DEFPALETTE, (:palette ...) in DEFTILES, and SHOW-HOUR.  Nothing else in the game knows about colours.

(in-package :gb-user)

(defgame lanterns :color t)

;;; ---- palettes: from the lightest shade to the darkest ------------------------------------------------------------------------------------

(defpalette default "#F8F0D0" "#C8B070" "#685038" "#302018")            ; the letters, and whatever has no palette
(defpalette leaves  "#D0F090" "#80C848" "#308838" "#104020")
(defpalette petals  "#D0F090" "#F8A0C0" "#D83070" "#308838")
(defpalette sand    "#F0E0B0" "#D8B878" "#A07848" "#604028")
(defpalette iron    "#D0F090" "#A0A8B0" "#586070" "#202028")
(defpalette flame   "#FFF8B0" "#FFD040" "#F07818" "#402010")

;; What LOAD-PALETTE puts in their place.  FLAME has no such versions: that is what makes the lanterns shine.
(defpalette leaves-dusk  (:for leaves) "#C8A878" "#88804C" "#405840" "#182830")
(defpalette petals-dusk  (:for petals) "#C8A878" "#E07888" "#983060" "#405840")
(defpalette sand-dusk    (:for sand)   "#E0A878" "#B87C58" "#785048" "#382838")
(defpalette iron-dusk    (:for iron)   "#C8A878" "#887880" "#504858" "#201828")
(defpalette leaves-night (:for leaves) "#285070" "#203C60" "#142848" "#080C20")
(defpalette petals-night (:for petals) "#285070" "#505090" "#383068" "#142848")
(defpalette sand-night   (:for sand)   "#486088" "#384C70" "#283454" "#101428")
(defpalette iron-night   (:for iron)   "#285070" "#486080" "#283850" "#080C18")

;; Sprites have eight palettes of their own.  Their first colour is never seen.
(defpalette coat (:only sprites) white "#F8C898" "#C83830" "#281828")
(defpalette wing (:only sprites) white "#F0F0FF" "#A898D8" "#483870")

;;; ---- tiles -------------------------------------------------------------------------------------------------------------------------------

(deftiles grass (:palette leaves) "........" "..-....." "..-....." "........" "......-." "......-." "........" "........")
(deftiles hedge (:palette leaves) ".-++-++-" "-+++++++" "++#+++#+" "+++++++#" "+#++#+++" "++++++#+" "+#+++++#" "##+##+##")
(deftiles flower (:palette petals) "........" "..--...." ".-++-..." ".-++-..." "..--...." "...#..#." "...#.#.." "...##...")
(deftiles gravel (:palette sand) "........" "...-...." "........" "......+." "-......." "........" "...+...." "........")
(deftiles dark-lantern (:palette iron) "...##..." "..####.." ".##++##." ".#++++#." ".##++##." "..####.." "...##..." "...##...")
(deftiles lit-lantern (:palette flame) "+..##..+" "..####.." ".#-..-#." ".#....#." ".#-..-#." "..####.." "+..##..+" "...##...")
(deftiles gardener (:palette coat)
  "........" "........" "........" "........" "..####.." ".######." ".#----#." ".#-##-#." "..----.." ".++++++." "+-++++-+" "+-++++-+" "..++++.." "..++++.." "..#..#.." ".##..##.")
(deftiles moth (:palette wing) "........" "-......-" "--....--" "-+-##-+-" ".-+##+-." "..-##-.." ".-....-." "........")

(defmap garden ((#\. grass) (#\# hedge) (#\* flower) (#\: gravel) (#\o dark-lantern))
  "####################"
  "#..*......:....*...#"
  "#.o.......:......o.#"
  "#....###..:..###...#"
  "#....#*...:...*#...#"
  "#.........:........#"
  "#..*....o.:.o....*.#"
  "#.........:........#"
  "#::::::::::::::::::#"
  "#.........:........#"
  "#..*....o.:.o....*.#"
  "#.........:........#"
  "#....#*...:...*#...#"
  "#....###..:..###...#"
  "#.o.......:......o.#"
  "#...*.....:.....*..#"
  "####################")
(defconst +lanterns+ 8)
(defdata lantern-x u8 '(2 17 8 12 8 12 2 17))
(defdata lantern-y u8 '(2 2 6 6 10 10 14 14))

;;; ---- the game ----------------------------------------------------------------------------------------------------------------------------

(defram lit (array bool +lanterns+))
(defram shining u8)                             ; how many are lit
(defram hero-x u8) (defram hero-y u8)           ; the feet, in pixels
(defram hour u8) (defram minutes u16)           ; 0 day, 1 dusk, 2 night, 3 morning
(defpool moths 3 (x u8) (y u8) (goal u8) (wait u8))

(defconst +hour+ 1200)                          ; frames

(defroutine show-hour ()
  "Give the garden the colours of the hour."
  (case hour
    (0 (load-palette leaves) (load-palette petals) (load-palette sand) (load-palette iron))
    (1 (load-palette leaves-dusk) (load-palette petals-dusk) (load-palette sand-dusk) (load-palette iron-dusk))
    (2 (load-palette leaves-night) (load-palette petals-night) (load-palette sand-night) (load-palette iron-night))))

(defroutine frames ((n u8)) (dotimes (i n) (wait-frame)))
(defroutine fade-out () (dotimes (i 5) (set-brightness (- 4 i)) (frames 4)))
(defroutine fade-in () (dotimes (i 5) (set-brightness i) (frames 4)))

(defroutine set-lantern ((i u8) (on bool))
  (when (/= (if on 1 0) (if (aref lit i) 1 0))
    (setf (aref lit i) on)
    (if on (incf shining) (decf shining))
    (set-tile (aref lantern-x i) (+ 1 (aref lantern-y i)) (if on lit-lantern dark-lantern))
    (set-tile 9 0 (+ 48 shining))
    (if on (play-tone 1047 3) (play-noise #x44 2))))

(defroutine free ((x u8) (y u8)) (:returns bool)
  (let ((tile (aref garden (ash y -3) (ash x -3)))) (and (/= tile hedge) (/= tile dark-lantern))))

(defroutine walk ()
  (let ((x hero-x) (y hero-y))
    (cond ((held left) (decf x)) ((held right) (incf x)))
    (when (and (free (- x 2) hero-y) (free (+ x 2) hero-y)) (setf hero-x x))
    (cond ((held up) (decf y)) ((held down) (incf y)))
    (when (and (free (- hero-x 2) y) (free (+ hero-x 2) y)) (setf hero-y y))))

(defgbmacro near (a b distance) `(or (< (- ,a ,b) ,distance) (< (- ,b ,a) ,distance)))

(defroutine light ()
  (dotimes (i +lanterns+)
    (when (and (near hero-x (+ 4 (* 8 (aref lantern-x i))) 9) (near hero-y (+ 4 (* 8 (aref lantern-y i))) 9)) (set-lantern i t))))

(defroutine move-moths ()
  (do-pool (m moths)
    (let ((x (moths-x m)) (y (moths-y m)) (goal (moths-goal m)))
      (when (logtest frame-count 1)
        (let ((to-x (* 8 (aref lantern-x goal))) (to-y (* 8 (aref lantern-y goal))))
          (cond ((< x to-x) (incf x)) ((> x to-x) (decf x)))
          (cond ((< y to-y) (incf y)) ((> y to-y) (decf y)))
          (when (and (= x to-x) (= y to-y))
            (incf (moths-wait m))
            (when (= (moths-wait m) 90) (set-lantern goal nil) (setf (moths-wait m) 0 (moths-goal m) (random-below +lanterns+))))))
      (setf (moths-x m) x (moths-y m) y)
      (when (and (pressed a) (near x hero-x 16) (near y hero-y 16)) (play-tone 1568 2) (despawn moths m)))))

(defroutine draw-sprites ()
  (put-sprite 0 (- hero-x 4) (- hero-y 7) gardener)
  (put-sprite 1 (- hero-x 4) (+ hero-y 1) (+ gardener 1))
  (dotimes (m 3)
    (if (moths-active m)
        (put-sprite (+ m 2) (moths-x m) (+ (moths-y m) 8 (if (logtest frame-count 8) 1 0)) moth)
        (hide-sprite (+ m 2)))))

(defroutine play ()
  "One night."
  (hide-sprites)
  (screen-off)
  (clear-screen)
  (draw-map garden 0 1)
  (print-at 0 0 "LANTERNS 0 OF 8")
  (setf shining 0 hour 0 minutes 0 hero-x 84 hero-y 76)
  (dotimes (i +lanterns+) (setf (aref lit i) nil))
  (dotimes (m 3) (despawn moths m))
  (show-hour)
  (screen-on)
  (fade-in)
  (while (and (< shining +lanterns+) (< hour 3))
    (wait-frame)
    (walk)
    (when (logtest frame-count 1) (walk))      ; three pixels in two frames
    (light)
    (move-moths)
    (draw-sprites)
    (incf minutes)
    (when (= (logand minutes 511) 0) (spawn moths :x 76 :y 0 :goal (random-below +lanterns+) :wait 0))
    (when (= minutes +hour+) (setf minutes 0) (incf hour) (show-hour)))
  (if (= shining +lanterns+)
      (print-at 0 0 "THE GARDEN SHINES  ")
      (print-at 0 0 "IT IS MORNING      "))
  (loop (wait-frame) (when (pressed start a) (return)))
  (fade-out))

(defroutine main ()
  (set-brightness 0)
  (loop (play)))
