;;;; patrol.lisp -- a shooting game: hold the sky against waves of attackers.  The first action game of the guide "Writing Game Boy
;;;; Games in NeoGenera".  Arrows fly, A fires (hold it down), START begins and pauses.

(in-package :gb-user)

(defgame patrol :title "PATROL")

;;; ---- pictures -------------------------------------------------------------------------------------------------------------------

(deftiles ship-tiles
  ".......##......."
  "......#--#......"
  ".#....#--#....#."
  ".#...#+--+#...#."
  ".##.##+##+##.##."
  ".#+#++####++#+#."
  ".####++##++####."
  "...##.####.##...")
(deftiles drone-tiles
  "..##........##.."
  "...##########..."
  ".##++++++++++##."
  "#++##++++++##++#"
  "#++##++++++##++#"
  ".##++++++++++##."
  "...###.##.###..."
  "..##........##..")
(deftiles weaver-tiles
  "......####......"
  "....##----##...."
  "..##--------##.."
  "##############.#"
  "#-+-+-+-+-+-+-##"
  "..############.."
  "....##.##.##...."
  "................")
(deftiles hunter-tiles
  "#..............#"
  "##....####....##"
  "#+#..#++++#..#+#"
  "#++##+#++#+##++#"
  "#++++++++++++++#"
  ".##+++####+++##."
  "...###....###..."
  "....#......#....")
(deftiles blast-tiles
  "...#....#....#.."
  "#....#+....#...."
  "...+..##.#...+.#"
  "..#..#--##+....."
  ".....##--#..#..."
  ".#..+.##.#+....#"
  "....#...+...#..."
  "..#....#...#....")
(deftiles shot-tile "...##..." "...##..." "...##..." "...##..." "...##..." "...##..." "........" "........")
(deftiles bullet-tile "........" "..####.." ".#+--+#." ".#-..-#." ".#-..-#." ".#+--+#." "..####.." "........")
(deftiles far-star "........" "........" "...-...." "........" "........" "........" "........" "........")
(deftiles near-star "........" "...+...." "..+-+..." "...+...." "........" "........" "......-." "........")

;;; ---- tables computed while the game is built ------------------------------------------------------------------------------------

;; One turn of a sine, 64 steps, 24 pixels to each side.
(defdata sine i8 (loop for i below 64 collect (round (* 24 (sin (* i 2 3.14159265 1/64))))))

;; The attack, written for people: (pause kind column...).  Each group is one kind of attacker, a new one every 16 frames after the
;; pause.  Kinds: 0 drones fall, 1 weavers swing from side to side, 2 hunters turn towards the ship and shoot.
(defparameter *groups*
  '((60 0 40 104) (50 0 24 72 120) (70 1 72) (50 1 40 104) (70 0 16 48 80 112 144) (90 2 72)
    (80 1 48 48 48 96 96) (70 0 32 32 104 104 72) (100 2 32 112) (60 1 72 72 72 72) (90 0 8 40 72 104 136 104 72 40)
    (110 2 72 24 120) (120 1 40 104 40 104 72)))

(defparameter *attack*
  (loop for (pause kind . columns) in *groups*
        append (loop for x in columns for wait = pause then 16 collect (list wait kind x))))

(defconst +attackers+ (length *attack*))
(defdata attack-wait u8 (mapcar #'first *attack*))
(defdata attack-kind u8 (mapcar #'second *attack*))
(defdata attack-x u8 (mapcar #'third *attack*))

(defdata sky (array u8 32 32)
  (loop for i below 1024
        collect (case (mod (* (+ i 11) (+ i 5) 31) 61) (0 (game-constant 'near-star)) ((7 20) (game-constant 'far-star)) (t 0))))

;;; ---- the state of the game ------------------------------------------------------------------------------------------------------

(defconst +blast+ 3)                    ; the kind of an attacker that has been hit

(defram ship-x u8) (defram ship-y u8)
(defram safe u8)                        ; frames for which the ship cannot be hit
(defram reload u8)                      ; frames until it can fire again
(defram shake u8)
(defram lives u8) (defram score u16) (defram rank u8)
(defram next u8) (defram next-wait u8)  ; the next attacker, and the frames until it comes
(defram clock u8)

(defpool shot 4 (x u8) (y u8))
(defpool foe 8 (kind u8) (x ufix) (y ufix) (home u8) (age u8))
(defpool bullet 4 (x ufix) (y ufix) (dx fix))

;;; ---- the score, in the window, which does not scroll ----------------------------------------------------------------------------

(defroutine status-number ((x u8) (n u16) (digits u8))
  (while (> digits 0)
    (decf digits)
    (set-byte (+ #x9C00 (u16 (+ x digits))) (+ 48 (u8 (rem n 10))))
    (setf n (truncate n 10))))

(defroutine status-text ((x u8) (text u16))
  (while (/= (peek text) 0)
    (set-byte (+ #x9C00 (u16 x)) (peek text))
    (incf x) (incf text)))

(defroutine draw-status ()
  (status-number 6 score 5)
  (status-number 19 (u16 lives) 1))

;;; ---- the ship -------------------------------------------------------------------------------------------------------------------

(defroutine move-ship ()
  (when (and (held left) (> ship-x 1)) (decf ship-x 2))
  (when (and (held right) (< ship-x 143)) (incf ship-x 2))
  (when (and (held up) (> ship-y 64)) (decf ship-y))
  (when (and (held down) (< ship-y 124)) (incf ship-y))
  (when (> safe 0) (decf safe))
  (cond ((> reload 0) (decf reload))
        ((held a)
         (when (< (spawn shot :x (+ ship-x 4) :y (- ship-y 6)) 255)
           (setf reload 9)
           (play-tone 1400 1)))))

(defroutine move-shots ()
  (do-pool (i shot)
    (if (< (shot-y i) 8) (despawn shot i) (decf (shot-y i) 5))))

(defroutine hurt-ship ()
  (when (= safe 0)
    (decf lives)
    (setf safe 100 shake 16)
    (play-noise #x63 4)
    (draw-status)))

(defroutine near ((a u8) (b u8) (distance u8)) (:returns bool)
  "Are A and B less than DISTANCE apart?  Works because bytes wrap round."
  (< (+ (- a b) (- distance 1)) (- (* 2 distance) 1)))

;;; ---- the attackers --------------------------------------------------------------------------------------------------------------

(defroutine send-attackers ()
  (if (> next-wait 0)
      (decf next-wait)
      (when (< (spawn foe :kind (aref attack-kind next) :x (ufix (aref attack-x next)) :home (aref attack-x next) :y 0 :age 0) 255)
        (incf next)
        (when (= next +attackers+) (setf next 0) (when (< rank 3) (incf rank)))
        (setf next-wait (- (aref attack-wait next) (min (aref attack-wait next) (* rank 4)))))))

(defroutine shoot-at-ship ((x ufix) (y ufix))
  (when (< y 90)
    (let ((dx fix 0))
      (cond ((> (int x) (+ ship-x 16)) (setf dx -0.75))
            ((< (+ (int x) 16) ship-x) (setf dx 0.75)))
      (when (< (spawn bullet :x (+ x 4) :y (+ y 8) :dx dx) 255) (play-tone 300 1)))))

(defdata falls ufix '(1 1.25 1.5 1.75))         ; a drone's speed at each rank

(defroutine move-foe ((i u8))
  (incf (foe-age i))
  (case (foe-kind i)
    (0 (incf (foe-y i) (aref falls rank)))
    (1 (incf (foe-y i) 0.75)
       (setf (foe-x i) (ufix (+ (foe-home i) (aref sine (logand (foe-age i) 63))))))
    (2 (incf (foe-y i) 0.5)
       (if (< (int (foe-x i)) ship-x) (incf (foe-x i) 0.5) (decf (foe-x i) 0.5))
       (when (= (logand (foe-age i) 63) 40) (shoot-at-ship (foe-x i) (foe-y i))))
    (t (when (> (foe-age i) 14) (despawn foe i))))
  (when (> (foe-y i) 144) (despawn foe i)))

(defroutine hit-foe ((i u8))
  "Has a shot hit attacker I?  If so it blows up."
  (let ((x (int (foe-x i))) (y (int (foe-y i))))
    (do-pool (s shot)
      (when (and (near (+ (shot-x s) 4) (+ x 8) 9) (near (shot-y s) y 8))
        (despawn shot s)
        (incf score (if (= (foe-kind i) 2) 25 10))
        (setf (foe-kind i) +blast+ (foe-age i) 0)
        (play-noise #x44 2)
        (draw-status)
        (return)))))

(defroutine move-foes ()
  (do-pool (i foe)
    (move-foe i)
    (when (and (foe-active i) (< (foe-kind i) +blast+))
      (hit-foe i)
      (when (and (< (foe-kind i) +blast+) (near (int (foe-x i)) ship-x 11) (near (int (foe-y i)) ship-y 6))
        (setf (foe-kind i) +blast+ (foe-age i) 0)
        (hurt-ship)))))

(defroutine move-bullets ()
  (do-pool (i bullet)
    (incf (bullet-x i) (bullet-dx i))
    (incf (bullet-y i) 1.5)
    (cond ((> (bullet-y i) 136) (despawn bullet i))
          ;; the bullet has to reach the middle of the ship: a near miss is a miss
          ((and (near (int (bullet-x i)) (+ ship-x 4) 5) (near (int (bullet-y i)) ship-y 4))
           (despawn bullet i)
           (hurt-ship)))))

;;; ---- drawing --------------------------------------------------------------------------------------------------------------------

(defroutine put-pair ((n u8) (x u8) (y u8) (tile u8))
  (put-sprite n x y tile)
  (put-sprite (+ n 1) (+ x 8) y (+ tile 1)))

(defdata foe-pictures u8 (mapcar #'game-constant '(drone-tiles weaver-tiles hunter-tiles blast-tiles)))

(defroutine draw-everything ()
  (put-pair 0 ship-x (if (logtest safe 4) 160 ship-y) ship-tiles)         ; blinks while it is safe
  (dotimes (i 4)
    (if (shot-active i) (put-sprite (+ i 2) (shot-x i) (shot-y i) shot-tile) (hide-sprite (+ i 2)))
    (if (bullet-active i)
        (put-sprite (+ i 6) (int (bullet-x i)) (int (bullet-y i)) bullet-tile)
        (hide-sprite (+ i 6))))
  (dotimes (i 8)
    (let ((n (+ 10 (* i 2))))
      (put-pair n (int (foe-x i)) (if (foe-active i) (int (foe-y i)) 160) (aref foe-pictures (foe-kind i)))))
  (when (logtest clock 1) (decf scroll-y))
  (if (> shake 0)
      (progn (decf shake) (setf scroll-x (if (logtest shake 2) 2 254)))
      (setf scroll-x 0)))

;;; ---- the game -------------------------------------------------------------------------------------------------------------------

(defroutine wait-for-start ()
  (loop (wait-frame) (when (pressed start) (return))))

(defroutine start-game ()
  (screen-off)
  (draw-map sky 0 0)
  (dotimes (i 20) (set-byte (+ #x9C00 (u16 i)) 0))
  (status-text 0 "Score") (status-text 13 "Ships")
  (setf rwx 7 rwy 136 scroll-x 0 scroll-y 0)
  (setf rlcdc (logior rlcdc #x60))                        ; show the window, with its map at 9C00
  (dotimes (i 8) (despawn foe i))
  (dotimes (i 4) (despawn shot i) (despawn bullet i))
  (setf ship-x 72 ship-y 116 safe 60 reload 0 shake 0 lives 3 score 0 rank 0 next 0 next-wait 60)
  (draw-status)
  (screen-on))

(defroutine play ()
  (start-game)
  (while (> lives 0)
    (wait-frame)
    (incf clock)
    (when (pressed start) (play-tone 600 2) (wait-for-start))
    (move-ship)
    (move-shots)
    (send-attackers)
    (move-foes)
    (move-bullets)
    (draw-everything)))

(defroutine main ()
  (print-at 7 6 "Patrol")
  (print-at 4 10 "Press START")
  (loop
    (wait-for-start)
    (play)
    (hide-sprites)
    (setf scroll-x 0 scroll-y 0)
    (print-at 5 7 "Game over")
    (print-at 4 10 "Press START")))
