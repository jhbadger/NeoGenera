;;;; ember.lisp -- a small role-playing game: a village, a wild field, a cave, and a dragon.  The RPG of the guide "Writing Game Boy
;;;; Games in NeoGenera".  Arrows walk (hold B to run), A talks, opens and chooses, START begins.

(in-package :gb-user)

(defgame ember :title "EMBER")

;;; ==== pictures ===================================================================================================================

(defmacro mirrored-tiles (name &rest rows)
  "DEFTILES for a symmetrical picture, of which only the left half is written."
  `(deftiles ,name ,@(mapcar (lambda (row) (concatenate 'string row (reverse row))) rows)))

(deftiles grass-tiles
  "................" "..-............." ".-.-......-....." ".........-.-...." "................" "................" "................" "....-..........."
  "...-.-.......-.." "............-.-." "................" "................" ".-........-....." "-.-......-.-...." "................" "................")
(deftiles tall-tiles
  "...#.......#...." ".#.#.#...#.#.#.." ".#+#+#...#+#+#.." "..#+#.....#+#..." "..#+#.....#+#..." "...#.......#...." "................" ".......#.......#"
  ".#...#.#.#...#.#" "+#...#+#+#...#+#" "#.....#+#.....#+" "#.....#+#.....#+" ".......#.......#" "................" "................" "................")
(mirrored-tiles tree-tiles
  "......##" "....##++" "...#++-+" "..#+-++-" "..#++-++" ".#+-+++-" ".#++-+-+" "#+-+++++"
  "#++++-+-" "#+#++++#" ".##+##++" "...##.##" "......#+" "......#+" ".....#++" "....####")
(deftiles water-tiles
  "----------------" "--++------------" "-+--+-----++----" "-----++--+--+---" "-------++----++-" "----------------" "----------------" "-----------++---"
  "+---------+--+--" "-++------+----++" "---++--++-------" "-----++---------" "----------------" "---++-----------" "--+--+-----++---" "++----+++-+--+++")
(deftiles path-tiles
  "----------------" "----------.-----" "--.-------------" "----------------" "-------------.--" "-----.----------" "----------------" "----------------"
  "-.---------.----" "----------------" "----------------" "------.---------" "--------------.-" "---.------------" "----------.-----" "----------------")
(deftiles wall-tiles
  "################" "................" "................" "...##########..." "...#--#--#--#..." "...#--#--#--#..." "...##########..." "...#--#--#--#..."
  "...#--#--#--#..." "...##########..." "................" "................" "++++++++++++++++" "+..+..+..+..+..+" "++++++++++++++++" "################")
(deftiles roof-tiles
  "################" "#+++#+++#+++#+++" "#+++#+++#+++#+++" "################" "++#+++#+++#+++#+" "++#+++#+++#+++#+" "################" "#+++#+++#+++#+++"
  "#+++#+++#+++#+++" "################" "++#+++#+++#+++#+" "++#+++#+++#+++#+" "################" "#+++#+++#+++#+++" "#+++#+++#+++#+++" "################")
(deftiles door-tiles
  "################" "................" "....########...." "...#++++++++#..." "...#+######+#..." "...#+#++++#+#..." "...#+#++++#+#..." "...#+######+#..."
  "...#++++++++#..." "...#++++++-+#..." "...#++++++-+#..." "...#++++++++#..." "+++#+######+#+++" "+..#+#++++#+#..+" "+++#++++++++#+++" "################")
(deftiles rock-tiles
  "+++#++++++++#+++" "+++#+++++++#++++" "++#-#+++++#-#+++" "##---#####---###" "#-----#-------#+" "-------#-----#++" "+-----+#----+#++" "++---++#+--++#++"
  "#++++++##++++###" "+######--####--#" "#+---#-----#----" "#-----#----#----" "-------#--+#+---" "+-----+#-++#++--" "++---++#+++#++++" "+++++++#++++####")
(deftiles floor-tiles
  "................" "................" ".....-.........." "................" "............-..." "................" "................" "..-............."
  "................" ".........-......" "................" "................" "....-..........." "..............-." "................" "................")
(mirrored-tiles entrance-tiles
  "....####" "..######" ".#######" ".#######" "########" "########" "########" "########"
  "########" "########" "########" "########" "########" "########" "########" "########")
(mirrored-tiles chest-tiles
  "........" "........" "..######" ".#++++++" "#+++++++" "#+++++++" "#++++++#" "#######-"
  "#+++++#-" "#++++++#" "#+++++++" "#+++++++" "#+++++++" "########" ".##....." "........")
(mirrored-tiles gate-tiles
  "########" "#--#--#-" "#--#--#-" "########" "#--#--#-" "#--#--#-" "#--#--#-" "#--#--##"
  "#--#--#+" "#--#--#+" "########" "#--#--#-" "#--#--#-" "#--#--#-" "########" "#--#--#-")

(mirrored-tiles hero-down
  "........" ".....###" "....#+++" "...#++++" "...#####" "...#--#-" "...#-#--" "....#---"
  "....####" "...#++++" "..#-#+++" "..#-#+##" "...##+++" "....#++#" "....#+#." "....###.")
(mirrored-tiles hero-up
  "........" ".....###" "....#+++" "...#++++" "...#++++" "...#++++" "...#++++" "....#+++"
  "....####" "...#++++" "..#-#+++" "..#-#+##" "...##+++" "....#++#" "....#+#." "....###.")
(deftiles hero-side                     ; facing left; the other side is this one flipped
  "................" ".....#####......" "....#+++++#....." "...#+++++++#...." "..##########...." "....#-#--++#...." "....#-#---+#...." "....#-----#....."
  ".....######....." "....#++++++#...." "....#+#-#++#...." "....##--#++#...." "....#+##+++#...." ".....#++#++#...." "....#++##++#...." "....###.####....")
(mirrored-tiles folk-tiles
  "........" ".....###" "....#..." "...#...." "...#.###" "...##---" "...##-#-" "...#----"
  "....#..." "...##..." "..#-#..." "..#-##.." "..##--##" "...#----" "...#----" "...#####")
(mirrored-tiles trader-tiles
  "........" "....####" "...#++++" "..######" "....#---" "....#-#-" "....#---" ".....###"
  "....#--+" "...#---+" "..#+#--+" "..#+#--+" "...##--+" "....#--#" "....#++#" "....####")
(mirrored-tiles dragon-small
  "..#....." "..##...#" "...##.#+" "#...#++#" "##..#+++" "#+#..#+-" "#++#.#+#" "#+++##++"
  "#+++#+--" "#+#+#+--" "##.##++-" "#...#+++" "...#++##" "..#++#.#" "..#-#-#." "..#####.")

;; Monsters are part of the background: 24x24 pixels, and the dragon 32x32.
(mirrored-tiles slime-picture
  "............" "............" "............" "............" "............" "............" "............" ".........###"
  ".......##..." "......#....." ".....#...---" "....#..-----" "...#..---##-" "...#.---#.##" "..#..---#.##" "..#.----####"
  ".#..-----##-" ".#.---------" "#.--------##" "#.-------#++" "#+--------##" "#++---------" ".##+++++++++" "...#########")
(mirrored-tiles bat-picture
  "............" "............" "............" "..#.....#..." ".##.....##.." ".#+#....#+#." "#++#....#++#" "#+++#...#+++"
  "#++++#.#++++" "#+++++##+..+" "#+++++#+.#.+" "#++++++#+..+" "#+#+++++++++" "##.#++##++##" "#...##..#+#." "#...#...#+#."
  "........#+++" ".........#++" ".........#+#" "..........#." "............" "............" "............" "............")
(mirrored-tiles ghost-picture
  "............" "........####" "......##...." ".....#......" "....#......." "....#..##..." "...#..####.." "...#..####.."
  "...#..####.." "...#...##..." "...#........" "..##......##" ".#.#.....###" "#..#.....###" "#..#......##" ".#.#........"
  "..##........" "...#........" "...#-......." "...#-......." "...#--..--.." "...#--#---#-" "....##.###.#" "............")
(mirrored-tiles dragon-picture
  "................" "....#..........." "....##........##" ".....##......#++" ".....#+#....#+++" "......#+#..#++++" "......#++##+++++" "#......#+++++++#"
  "##.....#++++++#." "#+#.....#+++++#." "#+##....#+++++##" "#++##...#+++++++" "#+++##..#++++++#" "#++++##.#+++++#+" "#+++++##.#++++++" "#+++++++##+#.#.#"
  "#++++#+++##+++++" "#+++#.#+++###+++" "#++#...#++#+####" "#+#....#+#++----" "##.....##+++----" "#.......#++-----" "#.......#++-----" "........#++-----"
  ".......##+++----" "......#++#++----" ".....#++++#++---" "....#+++++#+++++" "....#++++#+#++++" "....#++++#..####" "...#-#-#-#......" "...#######......")

(deftiles edge-tile "........" "########" "........" "########" "........" "........" "........" "........")

;;; ==== the world ==================================================================================================================

;; Each kind of ground: its letter in the maps, its picture, and whether one can walk there.
(defparameter *ground*
  '((#\. grass-tiles t) (#\, tall-tiles t) (#\: path-tiles t) (#\_ floor-tiles t) (#\O entrance-tiles t)
    (#\T tree-tiles nil) (#\~ water-tiles nil) (#\H wall-tiles nil) (#\^ roof-tiles nil) (#\D door-tiles nil)
    (#\# rock-tiles nil) (#\C chest-tiles nil) (#\K gate-tiles nil)))

(defun ground (letter) (or (position letter *ground* :key #'first) (error "No ground is written ~S" letter)))

(defconst +tall+ (ground #\,))
(defconst +path+ (ground #\:))
(defconst +floor+ (ground #\_))
(defconst +walkable+ 5)                 ; the kinds below this one
(defconst +chest+ (ground #\C))
(defconst +gate+ (ground #\K))
(defdata ground-tile u8 (loop for (nil picture) in *ground* collect (game-constant picture)))

(defparameter *places*
  '(;; 0: the village
    ("TTTTTTTTTTTTTTTT"
     "T..^^......^^..T"
     "T..HD......DH..T"
     "T...:......:...T"
     "T...::::::::...T"
     "T......::......T"
     "T.~~~..::..^^..T"
     "T.~~~..::..DH..T"
     "T.~~~..:::::...T"
     "T......::......T"
     "T.T....::....T.T"
     "T......::......T"
     "T...T..::..T...T"
     "T......::......T"
     "TTT....::....TTT"
     "TTTTTTT::TTTTTTT")
    ;; 1: the field
    ("TTTTTTT::TTTTTTT"
     "T......::......T"
     "T.,,,..::..,,,.T"
     "T.,,,,.::.,,,,.T"
     "T.,,,,.::.,,T..T"
     "T..,,..::..TTT.T"
     "T.~~~~.::.,,,,.T"
     "T.~~~~.:::,,,,.T"
     "T.,,~~..,::,,,.T"
     "T.,,,~~..,:,,,.T"
     "TTT,,,~~..::::.T"
     "T,,,,,,~~.,,,:.T"
     "T,TTTTT~~####K##"
     "T,,,,,T~~####O##"
     "TC,,,,T~~#######"
     "TTTTTTTTTTTTTTTT")
    ;; 2: the cave
    ("################"
     "#______##C____##"
     "#______######_##"
     "#______######_##"
     "###_#####_____##"
     "###_#####_######"
     "#___##____######"
     "#_####_##_######"
     "#_#____##_######"
     "#_#_#####_######"
     "#___#####_######"
     "#####______#####"
     "#####_####____##"
     "##____#######_##"
     "##C##########O##"
     "################")))

(defconst +village+ 0)
(defconst +field+ 1)
(defconst +cave+ 2)

(defdata places (array u8 3 256)
  (loop for place in *places* collect (loop for row in place append (map 'list #'ground row))))

;; Steps from one place to another: place, x and y, then the same for where one arrives.
(defparameter *ways*
  '((0 7 15 1 7 1) (0 8 15 1 8 1) (1 7 0 0 7 14) (1 8 0 0 8 14) (1 13 13 2 13 13) (2 13 14 1 13 12)))
(defconst +ways+ (length *ways*))
(defdata ways (array u8 +ways+ 6) *ways*)

;; Who stands where: place, x, y, picture.
(defparameter *people*
  '((0 7 6 folk-tiles) (0 11 3 trader-tiles) (0 4 3 trader-tiles) (0 11 8 folk-tiles) (0 5 10 folk-tiles)
    (1 9 3 trader-tiles) (2 3 1 dragon-small)))
(defconst +people+ (length *people*))
(defconst +dragon+ 6)
(defdata people-place u8 (mapcar #'first *people*))
(defdata people-x u8 (mapcar #'second *people*))
(defdata people-y u8 (mapcar #'third *people*))
(defdata people-tile u8 (mapcar (lambda (p) (game-constant (fourth p))) *people*))

;;; Checked while the game is built: from the place where the hero starts, everyone and every chest can be reached.

(defun check-world ()
  (let ((seen (make-hash-table :test 'equal)) (todo (list '(0 7 8))))
    (loop while todo
          do (destructuring-bind (place x y) (pop todo)
               (when (and (<= 0 x 15) (<= 0 y 15) (not (gethash (list place x y) seen)))
                 (setf (gethash (list place x y) seen) t)
                 (when (or (< (ground (char (nth y (nth place *places*)) x)) 5) (eql (char (nth y (nth place *places*)) x) #\K))
                   (loop for (dx dy) in '((0 1) (0 -1) (1 0) (-1 0)) do (push (list place (+ x dx) (+ y dy)) todo))
                   (loop for (p wx wy . to) in *ways* when (equal (list p wx wy) (list place x y)) do (push to todo))))))
    (loop for (place x y) in *people*
          unless (gethash (list place x y) seen) do (error "Nobody can reach the person at ~D ~D ~D" place x y))
    (loop for rows in *places* for place from 0
          do (loop for row in rows for y from 0
                   do (loop for c across row for x from 0
                            when (and (eql c #\C) (not (gethash (list place x y) seen)))
                              do (error "Nobody can reach the chest at ~D ~D ~D" place x y))))))
(check-world)

;;; ==== the numbers ================================================================================================================

;; For each level: the most HP, the most MP, attack, defence, and the experience needed to get there.
(defparameter *levels*
  '((20 4 5 2 0) (26 8 7 3 10) (33 8 9 4 28) (41 12 11 6 60) (50 12 14 7 110) (60 16 17 9 180) (71 16 20 10 280) (83 20 24 12 420)))
(defconst +top-level+ (length *levels*))
(defdata level-hp u8 (mapcar #'first *levels*))
(defdata level-mp u8 (mapcar #'second *levels*))
(defdata level-attack u8 (mapcar #'third *levels*))
(defdata level-defence u8 (mapcar #'fourth *levels*))
(defdata level-xp u16 (mapcar #'fifth *levels*))

;; Each monster: name, HP, attack, defence, experience, gold.
(defparameter *monsters*
  '(("Slime" 8 5 1 3 4) ("Bat" 13 9 2 7 6) ("Ghost" 24 14 6 16 11) ("Dragon" 95 22 9 0 0)))
(defdata monster-name (array u8 4 6) (loop for (name) in *monsters* collect (map 'list #'char-code (format nil "~6A" name))))
(defdata monster-hp u8 (mapcar #'second *monsters*))
(defdata monster-attack u8 (mapcar #'third *monsters*))
(defdata monster-defence u8 (mapcar #'fourth *monsters*))
(defdata monster-xp u8 (mapcar #'fifth *monsters*))
(defdata monster-gold u8 (mapcar #'sixth *monsters*))
(defdata monster-tile u8 (mapcar #'game-constant '(slime-picture bat-picture ghost-picture dragon-picture)))
(defdata monster-size u8 '(3 3 3 4))

(defconst +dragon-monster+ 3)
(defdata meetings (array u8 3 4) '((0 0 0 0) (0 0 0 1) (1 1 2 2)))      ; whom one meets in each place

(defconst +sword+ 5)                    ; what the sword adds to attack
(defconst +shield+ 5)                   ; what the shield adds to defence
(defconst +potion+ 30)                  ; the HP a potion gives back
(defconst +spark-cost+ 4)

(defun chance-to-win (monster level &key sword shield (potions 0) (fights 1000))
  "Play FIGHTS battles in Lisp with the game's numbers.  Returns the percentage won and the average HP lost in those."
  (destructuring-bind (most-hp most-mp attack defence xp) (nth (1- level) *levels*)
    (declare (ignore xp))
    (destructuring-bind (name foe-hp foe-attack foe-defence &rest reward) (nth monster *monsters*)
      (declare (ignore name reward))
      (when sword (incf attack 5))
      (when shield (incf defence 5))
      (let ((won 0) (lost-hp 0))
        (dotimes (i fights)
          (let ((hp most-hp) (mp most-mp) (foe foe-hp) (left potions))
            (loop
              (cond ((and (> left 0) (<= hp (+ 4 (- foe-attack defence)))) (decf left) (setq hp (min most-hp (+ hp 30))))
                    ((and (>= mp 4) (> (+ 6 (* 2 level)) (- attack foe-defence))) (decf mp 4) (decf foe (+ 6 (* 2 level) (random 4))))
                    (t (decf foe (max 1 (- (+ attack (random 4)) foe-defence)))))
              (when (<= foe 0) (incf won) (incf lost-hp (- most-hp hp)) (return))
              (decf hp (max 1 (- (+ foe-attack (random 4)) defence)))
              (when (<= hp 0) (return)))))
        (values (round (* 100 won) fights) (if (> won 0) (round lost-hp won) 0))))))

;;; ==== the state of the game ======================================================================================================

(defram ground-here (array u8 256))     ; the present place, from which opened chests disappear
(defram place u8)
(defram hero-x u8) (defram hero-y u8)   ; in cells of 16 pixels
(defram pixel-x u8) (defram pixel-y u8)
(defram facing u8)                      ; 0 down, 1 up, 2 left, 3 right
(defram stride u8)
(defram until-fight u8)                 ; steps on wild ground until the next monster
(defram box-open bool)

(defram level u8)                       ; from 0
(defram hp u8) (defram mp u8)
(defram xp u16) (defram gold u16)
(defram potions u8)
(defram has-sword bool) (defram has-shield bool) (defram has-key bool) (defram has-fire bool)
(defram opened (array bool 3))          ; the chest of the field, and the two of the cave
(defram gate-open bool)

(defram foe u8) (defram foe-hp u8)
(defram choice u8)

;;; ==== words ======================================================================================================================
;;; The box is the console's window, which lies over the bottom of the screen and does not scroll.

(defconst +window+ #x9C00)

(defroutine wait-frames ((n u8)) (dotimes (i n) (wait-frame)))

(defroutine box-byte ((x u8) (y u8) (byte u8))
  (set-byte (+ +window+ (u16 x) (* 32 (u16 y))) byte))

(defroutine clear-box ()
  (dotimes (y 4) (dotimes (x 20) (box-byte x (+ y 1) 0))))

(defroutine open-box ()
  (unless box-open
    (clear-box)
    (setf box-open t)
    (draw-sprites)
    (wait-frame)
    (setf rwy 104)))

(defroutine close-box ()
  (setf rwy 144 box-open nil))

;; SHOW, SAY and ASK are macros only so that Lisp can check the words while the game is built.
(defun checked-text (text)
  (let ((lines (loop with start = 0 for end = (position #\| text :start start)
                     collect (subseq text start end) while end do (setq start (1+ end)))))
    (when (or (> (length lines) 4) (some (lambda (line) (> (length line) 19)) lines))
      (error "This does not fit in the box (4 lines of 19 letters): ~S" text))
    text))
(defgbmacro show (text) (list 'show-text (checked-text text)))
(defgbmacro say (text) (list 'say-text (checked-text text)))
(defgbmacro ask (text) (list 'ask-text (checked-text text)))

(defroutine show-text ((text u16))
  "Write TEXT in the box letter by letter.  A | in it starts a new line."
  (open-box)
  (clear-box)
  (let ((x u8 1) (y u8 1))
    (while (/= (peek text) 0)
      (let ((letter (peek text)))
        (if (= letter #\|)
            (setf x 1 y (+ y 1))
            (progn (box-byte x y letter) (incf x)))
        (incf text)
        (unless (held b) (wait-frame))))))

(defroutine say-text ((text u16))
  (show-text text)
  (loop (wait-frame) (when (pressed a) (return))))

(defroutine ask-text ((text u16)) (:returns bool)
  "Show TEXT and wait for A, which is yes, or B, which is no."
  (show-text text)
  (loop
    (wait-frame)
    (when (pressed a) (return-from ask-text t))
    (when (pressed b) (return-from ask-text nil))))

;;; ==== the place on the screen ====================================================================================================

(defroutine cell ((x u8) (y u8)) (:returns u8) (+ x (ash y 4)))

(defroutine draw-ground ((c u8))
  (let ((x (* 2 (logand c 15))) (y (* 2 (ash c -4))) (tile (aref ground-tile (aref ground-here c))))
    (set-tile x y tile) (set-tile (+ x 1) y (+ tile 1))
    (set-tile x (+ y 1) (+ tile 2)) (set-tile (+ x 1) (+ y 1) (+ tile 3))))

(defroutine draw-place ()
  "Put the present place on the screen, without its opened chests and gate."
  (screen-off)
  (let ((c u8 0))
    (loop
      (setf (aref ground-here c) (aref places place c))
      (incf c)
      (when (= c 0) (return)))
    (when (= place +field+)
      (when (aref opened 0) (setf (aref ground-here (cell 1 14)) +tall+))
      (when gate-open (setf (aref ground-here (cell 13 12)) +path+)))
    (when (= place +cave+)
      (when (aref opened 1) (setf (aref ground-here (cell 9 1)) +floor+))
      (when (aref opened 2) (setf (aref ground-here (cell 2 14)) +floor+)))
    (loop
      (draw-ground c)
      (incf c)
      (when (= c 0) (return))))
  (setf pixel-x (* hero-x 16) pixel-y (* hero-y 16))
  (draw-sprites)
  (screen-on))

(defroutine put-figure ((n u8) (x u8) (y u8) (tile u8) (flags u8))
  "A 16x16 picture from four sprites; flipped, its halves change places."
  (let ((left (if (= flags 0) 0 1)))
    (put-sprite n x y (+ tile left) flags)
    (put-sprite (+ n 1) (+ x 8) y (+ tile (logxor left 1)) flags)
    (put-sprite (+ n 2) x (+ y 8) (+ tile 2 left) flags)
    (put-sprite (+ n 3) (+ x 8) (+ y 8) (+ tile 2 (logxor left 1)) flags)))

(defroutine here ((i u8)) (:returns bool)
  "Is person I in this place?  The dragon is gone once it is beaten."
  (and (= (aref people-place i) place) (not (and (= i +dragon+) has-fire))))

(defroutine draw-hero ((x u8) (y u8))
  (case facing
    (0 (put-figure 0 x y hero-down 0))
    (1 (put-figure 0 x y hero-up 0))
    (2 (put-figure 0 x y hero-side 0))
    (t (put-figure 0 x y hero-side +flip-x+)))
  ;; at every second quarter of a step the hero is one pixel higher
  (when (logtest stride 4) (put-figure 0 x (- y 1) (case facing (0 hero-down) (1 hero-up) (t hero-side)) (if (= facing 3) +flip-x+ 0))))

(defroutine draw-sprites ()
  "Follow the hero with the camera, as far as the edges of the place, and draw everyone in sight."
  (setf scroll-x (cond ((< pixel-x 72) 0) ((> pixel-x 168) 96) (t (- pixel-x 72))))
  (setf scroll-y (cond ((< pixel-y 64) 0) ((> pixel-y 176) 112) (t (- pixel-y 64))))
  (hide-sprites)
  (let ((bottom (if box-open 88 144)))
    (when (<= (- pixel-y scroll-y) bottom) (draw-hero (- pixel-x scroll-x) (- pixel-y scroll-y)))
    (dotimes (i +people+)
      (when (here i)
        (let ((x (- (* 16 (aref people-x i)) scroll-x)) (y (- (* 16 (aref people-y i)) scroll-y)))
          (when (and (< (+ x 16) 176) (<= (+ y 16) (+ bottom 16)))
            (put-figure (+ 4 (* i 4)) x y (aref people-tile i) 0)))))))

;;; ==== battle =====================================================================================================================

(defroutine attack () (:returns u8) (+ (aref level-attack level) (if has-sword +sword+ 0)))
(defroutine defence () (:returns u8) (+ (aref level-defence level) (if has-shield +shield+ 0)))

(defroutine damage ((attack u8) (defence u8)) (:returns u8)
  "Attack, plus luck, less defence; but always something."
  (let ((blow (+ attack (random-below 4))))
    (if (> blow defence) (- blow defence) 1)))

(defroutine take-from ((points u8) (harm u8)) (:returns u8)
  (if (> points harm) (- points harm) 0))

(defroutine clear-message () (fill-tiles 0 10 20 2 0))

(defroutine pause ()
  "Time to read a message; A hurries it."
  (dotimes (i 50) (wait-frame) (when (pressed a) (return))))

(defroutine tell ((text u16))
  (clear-message)
  (print-at 1 10 text)
  (pause))

(defroutine print-foe ((x u8) (y u8))
  (dotimes (i 6) (set-tile (+ x i) y (aref monster-name foe i))))

(defroutine tell-harm ((text u16) (harm u8))
  (clear-message)
  (print-at 1 10 text)
  (print-number 1 11 (u16 harm) 2)
  (print-at 4 11 "damage")
  (pause))

(defroutine draw-points ()
  (print-at 1 13 "HP") (print-number 4 13 (u16 hp) 2)
  (print-at 8 13 "MP") (print-number 11 13 (u16 mp) 2)
  (print-at 15 13 "Lv") (print-number 18 13 (u16 (+ level 1)) 1))

(defroutine draw-choice ()
  (print-at 1 15 " Fight    Spark")
  (print-at 1 16 " Potion   Run")
  (print-number 9 16 (u16 potions) 1)
  (set-tile (if (logtest choice 1) 10 1) (if (logtest choice 2) 16 15) 62))

(defroutine choose ()
  (clear-message)
  (loop
    (draw-choice)
    (wait-frame)
    (when (or (pressed left) (pressed right)) (setf choice (logxor choice 1)))
    (when (or (pressed up) (pressed down)) (setf choice (logxor choice 2)))
    (when (pressed a) (return))))

(defroutine draw-foe ()
  (let ((size (aref monster-size foe)) (tile (aref monster-tile foe)))
    (dotimes (y size)
      (dotimes (x size)
        (set-tile (+ x 8) (+ y 4) tile)
        (incf tile)))))

(defroutine flash ()
  (dotimes (i 6) (setf rbgp (logxor rbgp #xFF)) (wait-frames 2)))

(defroutine hero-turn () (:returns bool)
  "Let the player choose until something is done.  True if the hero got away."
  (loop
    (choose)
    (case choice
      (0 (let ((harm (damage (attack) (aref monster-defence foe))))
           (setf foe-hp (take-from foe-hp harm))
           (play-noise #x44 2)
           (tell-harm "You strike:" harm)
           (return-from hero-turn nil)))
      (1 (if (< mp +spark-cost+)
             (tell "No MP left.")
             (let ((harm (+ 8 (* 2 level) (random-below 4))))
               (decf mp +spark-cost+)
               (setf foe-hp (take-from foe-hp harm))
               (draw-points)
               (flash)
               (tell-harm "Sparks fly:" harm)
               (return-from hero-turn nil))))
      (2 (if (= potions 0)
             (tell "No potions left.")
             (progn
               (decf potions)
               (setf hp (min (aref level-hp level) (+ hp +potion+)))
               (draw-points)
               (play-tone 880 3)
               (tell "You feel better.")
               (return-from hero-turn nil))))
      (t (cond ((= foe +dragon-monster+) (tell "No way out!"))
               ((< (random-below 4) 3) (tell "You got away.") (return-from hero-turn t))
               (t (tell "You can't get away!") (return-from hero-turn nil)))))))

(defroutine foe-turn ()
  (let ((harm (damage (aref monster-attack foe) (defence))))
    (setf hp (take-from hp harm))
    (play-noise #x63 3)
    (dotimes (i 8) (setf scroll-x (if (logtest i 1) 3 253)) (wait-frame))
    (setf scroll-x 0)
    (draw-points)
    (tell-harm "You are hit:" harm)))

(defroutine win-battle ()
  (play-tone 1047 6)
  (when (< foe +dragon-monster+)
    (incf xp (u16 (aref monster-xp foe)))
    (incf gold (u16 (aref monster-gold foe)))
    (clear-message)
    (print-at 1 10 "You win!")
    (print-at 1 11 "XP +") (print-number 5 11 (u16 (aref monster-xp foe)) 2)
    (print-at 9 11 "Gold +") (print-number 15 11 (u16 (aref monster-gold foe)) 2)
    (pause)
    (while (and (< (+ level 1) +top-level+) (>= xp (aref level-xp (+ level 1))))
      (incf level)
      (setf hp (aref level-hp level) mp (aref level-mp level))
      (draw-points)
      (play-tone 1318 10)
      (tell "You are stronger!"))))

(defroutine battle ((monster u8)) (:returns bool)
  "Fight.  False if the hero falls."
  (setf foe monster foe-hp (aref monster-hp monster) choice 0)
  (flash)
  (hide-sprites)
  (screen-off)
  (setf scroll-x 0 scroll-y 0 rwy 144 box-open nil)
  (clear-screen)
  (fill-tiles 31 0 1 18 0)              ; the column left of the screen, which shows when it shakes
  (draw-foe)
  (print-foe 7 2)
  (fill-tiles 0 12 20 1 edge-tile)
  (draw-points)
  (screen-on)
  (loop
    (when (hero-turn) (return))
    (when (= foe-hp 0) (win-battle) (return))
    (foe-turn)
    (when (= hp 0) (tell "You fall...") (return)))
  (> hp 0))

(defroutine carry-home ()
  "What losing costs: half of the gold.  Everything learnt and found is kept."
  (setf hp (aref level-hp level) mp (aref level-mp level) gold (ash gold -1))
  (setf place +village+ hero-x 7 hero-y 8 facing 1)
  (draw-place)
  (say "You wake up in the|village. Your purse|feels lighter.")
  (close-box))

(defroutine reset-meeting () (setf until-fight (+ 6 (random-below 12))))

(defroutine fight ((monster u8))
  (let ((alive (battle monster)))
    (reset-meeting)
    (if alive (draw-place) (carry-home))))

;;; ==== people and things ==========================================================================================================

(defroutine buy ((price u16)) (:returns bool)
  (if (>= gold price)
      (progn (decf gold price) (play-tone 1175 4) t)
      (progn (say "You need more gold.") nil)))

(defroutine show-purse ()
  (show "Gold       HP|Level      XP|")
  (box-byte 6 1 (+ 48 (u8 (rem (truncate gold 100) 10))))
  (box-byte 7 1 (+ 48 (u8 (rem (truncate gold 10) 10))))
  (box-byte 8 1 (+ 48 (u8 (rem gold 10))))
  (box-byte 15 1 (+ 48 (truncate hp 10))) (box-byte 16 1 (+ 48 (rem hp 10)))
  (box-byte 8 2 (+ 49 level))
  (box-byte 15 2 (+ 48 (u8 (rem (truncate xp 100) 10))))
  (box-byte 16 2 (+ 48 (u8 (rem (truncate xp 10) 10))))
  (box-byte 17 2 (+ 48 (u8 (rem xp 10))))
  (loop (wait-frame) (when (or (pressed a) (pressed b) (pressed start)) (return))))

(defroutine talk-to-elder ()
  (cond (has-fire
         (say "The fire! Our lamp|will burn again.")
         (say "The village will|tell your story for|a hundred years.")
         (close-box)
         (the-end))
        (has-key (say "The cave is in the|south-east. Take|potions with you!"))
        (t (say "Our great lamp has|gone out, and the|nights are long.")
           (say "Only the dragon in|the cave has fire|that can light it.")
           (say "The key to the cave|was hidden beyond|the river, west."))))

(defroutine talk-to-smith ()
  (cond (has-sword (say "Keep it sharp!"))
        ((ask "A good sword for 40|gold?|  A yes    B no")
         (when (buy 40)
           (setf has-sword t)
           (say "You feel stronger|already.")))))

(defroutine talk-to-trader ()
  (cond ((= potions 9) (say "You can't carry any|more potions."))
        ((ask "One potion, 8 gold?||  A yes    B no")
         (when (buy 8) (incf potions) (say "It tastes awful,|which is how you|know it works.")))))

(defroutine talk-to-host ()
  (when (ask "A bed for tonight,|5 gold?|  A yes    B no")
    (when (buy 5)
      (setf hp (aref level-hp level) mp (aref level-mp level))
      (play-tone 660 10)
      (say "Good morning! You|look much better."))))

(defroutine talk ((i u8))
  (case i
    (0 (talk-to-elder))
    (1 (talk-to-smith))
    (2 (talk-to-trader))
    (3 (talk-to-host))
    (4 (say "I walk on the short|grass. Things hide|in the tall grass!"))
    (5 (say "Ghosts laugh at my|sword. Sparks scare|them, though."))
    (t (say "WHO DARES WAKE ME?")
       (close-box)
       (if (battle +dragon-monster+)
           (progn
             (setf has-fire t)
             (reset-meeting)
             (draw-place)
             (say "The dragon bows and|breathes on your|torch. It burns!"))
           (carry-home))))
  (close-box))

(defroutine person-at ((x u8) (y u8)) (:returns u8)
  "The number of the person there, or 255."
  (dotimes (i +people+)
    (when (and (here i) (= (aref people-x i) x) (= (aref people-y i) y)) (return-from person-at i)))
  255)

(defroutine open-chest ((c u8))
  (play-tone 1318 6)
  (cond ((= place +field+)
         (setf (aref opened 0) t has-key t (aref ground-here c) +tall+)
         (draw-ground c)
         (say "An old iron key!"))
        ((= c (cell 9 1))
         (setf (aref opened 1) t has-shield t (aref ground-here c) +floor+)
         (draw-ground c)
         (say "A shield! Blows|will hurt less now."))
        (t (setf (aref opened 2) t potions (min 9 (+ potions 3)) (aref ground-here c) +floor+)
           (draw-ground c)
           (say "Three potions!")))
  (close-box))

(defroutine try-gate ((c u8))
  (if has-key
      (progn
        (setf gate-open t (aref ground-here c) +path+)
        (draw-ground c)
        (play-noise #x55 6)
        (say "The key turns. The|gate falls open."))
      (say "The gate is locked."))
  (close-box))

;;; ==== walking ====================================================================================================================

(defdata step-x u8 '(0 0 255 1))        ; down, up, left, right; adding 255 to a byte takes 1 away
(defdata step-y u8 '(1 255 0 0))

(defroutine look ()
  "A was pressed: do something with whatever is in front of the hero."
  (let* ((x (+ hero-x (aref step-x facing))) (y (+ hero-y (aref step-y facing))) (who (person-at x y)) (c (cell x y)))
    (cond ((< who 255) (talk who))
          ((= (aref ground-here c) +chest+) (open-chest c))
          ((= (aref ground-here c) +gate+) (try-gate c)))))

(defroutine arrive ()
  "The hero has come to a new cell."
  (dotimes (i +ways+)
    (when (and (= (aref ways i 0) place) (= (aref ways i 1) hero-x) (= (aref ways i 2) hero-y))
      (setf place (aref ways i 3) hero-x (aref ways i 4) hero-y (aref ways i 5))
      (play-noise #x37 4)
      (draw-place)
      (return-from arrive)))
  (let ((ground (aref ground-here (cell hero-x hero-y))))
    (when (or (= ground +tall+) (= ground +floor+))
      (decf until-fight)
      (when (= until-fight 0) (fight (aref meetings place (random-below 4)))))))

(defroutine walk ((direction u8))
  (setf facing direction)
  (let ((x (+ hero-x (aref step-x direction))) (y (+ hero-y (aref step-y direction))))
    (if (and (< x 16) (< y 16) (< (aref ground-here (cell x y)) +walkable+) (= (person-at x y) 255))
        (let ((speed (if (held b) 2 1)))
          (dotimes (i (if (= speed 2) 8 16))
            (incf pixel-x (* speed (aref step-x direction)))
            (incf pixel-y (* speed (aref step-y direction)))
            (incf stride speed)
            (draw-sprites)
            (wait-frame))
          (setf hero-x x hero-y y stride 0)
          (arrive))
        (wait-frame))
    (draw-sprites)))

;;; ==== the game ===================================================================================================================

(defroutine wait-for-start ()
  (loop (wait-frame) (random-byte) (when (pressed start) (return))))

(defroutine the-end ()
  (hide-sprites)
  (setf scroll-x 0 scroll-y 0)
  (clear-screen)
  (print-at 6 7 "The End")
  (print-at 2 10 "Thanks for playing")
  (loop (wait-frame)))

(defroutine new-game ()
  (setf place +village+ hero-x 7 hero-y 8 facing 1 stride 0)
  (setf level 0 hp (aref level-hp 0) mp (aref level-mp 0) xp 0 gold 10 potions 1)
  (setf has-sword nil has-shield nil has-key nil has-fire nil gate-open nil)
  (dotimes (i 3) (setf (aref opened i) nil))
  (reset-meeting))

(defroutine main ()
  (dotimes (x 20) (box-byte x 0 edge-tile))
  (setf rwx 7 rwy 144)
  (setf rlcdc (logior rlcdc #x60))
  (print-at 7 6 "Ember")
  (print-at 4 10 "Press START")
  (wait-for-start)
  (new-game)
  (draw-place)
  (loop
    (wait-frame)
    (cond ((pressed a) (look))
          ((pressed start) (show-purse) (close-box) (draw-sprites))
          ((held down) (walk 0))
          ((held up) (walk 1))
          ((held left) (walk 2))
          ((held right) (walk 3)))
    (draw-sprites)))
