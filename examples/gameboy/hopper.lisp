;;;; hopper.lisp -- a platform game: run, jump, gather the coins, reach the flag.  The second action game of the guide "Writing Game Boy
;;;; Games in NeoGenera".  Left and right run, A jumps (hold it to jump higher), START begins.

(in-package :gb-user)

(defgame hopper :title "HOPPER")

;;; ---- pictures -------------------------------------------------------------------------------------------------------------------

(deftiles hero-tiles                    ; 8x16: a head and a body
  ".#####.."
  "#+++++#."
  "########"
  ".#-#-#.."
  ".#----#."
  ".#-##-#."
  "..####.."
  ".#++++#."
  "#-#++#-#"
  "#-#++#-#"
  ".######."
  ".#++++#."
  ".#+##+#."
  ".#+##+#."
  ".##..##."
  "###..###")
(deftiles walker-tile "..####.." ".#++++#." "#+#++#+#" "#+#++#+#" "#++++++#" "########" ".#.##.#." "##.##.##")
(deftiles ground-tile "########" "#+#++#+#" "##++++##" "#-+--+-#" "-----+--" "--+-----" "------+-" "-+------")
(deftiles block-tile "########" "#-----+#" "#-----+#" "#-----+#" "#-----+#" "#-----+#" "#++++++#" "########")
(deftiles coin-tile "..####.." ".#----#." "#--##--#" "#--##--#" "#--##--#" "#--##--#" ".#----#." "..####..")
(deftiles spike-tile "........" "...#...." "...#...#" "..##...#" "..###.##" ".#+##.##" ".#+###+#" "########")
(deftiles flag-tile "##......" "####...." "######.." "########" "######.." "####...." "##......" "##......")
(deftiles pole-tile "##......" "##......" "##......" "##......" "##......" "##......" "##......" "##......")

;;; ---- the level: as wide as the console's background, 32 tiles, so it can scroll without being redrawn --------------------------

(defconst +columns+ 32)
(defconst +rows+ 17)

(defmap level ((#\Space 0) (#\# ground-tile) (#\= block-tile) (#\o coin-tile) (#\^ spike-tile) (#\F flag-tile) (#\| pole-tile))
  "                                "
  "                                "
  "                                "
  "                                "
  "                                "
  "              o                 "
  "             ===        o       "
  "          o            ===      "
  "         ===                 F  "
  "                   o         |  "
  "     o       o    ===        |  "
  "    ===     ===             ### "
  "                         o  ### "
  "  o      o       o     ==   ### "
  "       ==     =^^       ^^  ### "
  "##########  ########  ##########"
  "##########  ########  ##########")

(defconst +coins+ 10)

;;; ---- the state of the game ------------------------------------------------------------------------------------------------------

(defram tiles (array u8 +rows+ +columns+))      ; a copy of the level, from which coins disappear

(defram x ufix) (defram y ufix)                 ; the hero's top left corner, in the level
(defram dx fix) (defram dy fix)
(defram on-ground bool)
(defram facing-left bool)
(defram grace u8)                               ; frames since leaving the ground in which a jump still counts
(defram wish u8)                                ; frames for which a press of A is remembered
(defram camera u8)
(defram coins u8) (defram lives u8)
(defram dead bool) (defram won bool)
(defram clock u8)

(defpool walker 2 (x ufix) (y u8) (dx fix))

;;; ---- the level under the hero's feet ---------------------------------------------------------------------------------------------

(defroutine tile-at ((px u8) (py u8)) (:returns u8)
  (if (< py 136) (aref tiles (ash py -3) (ash px -3)) 0))

(defroutine solid-at ((px u8) (py u8)) (:returns bool)
  (let ((tile (tile-at px py))) (or (= tile ground-tile) (= tile block-tile))))

;;; ---- the hero -------------------------------------------------------------------------------------------------------------------

(defconst +run-speed+ 1.25)
(defconst +push+ 0.125)                         ; how quickly the hero reaches that speed
(defconst +gravity+ 0.1875)
(defconst +jump+ -3.25)
(defconst +top-fall+ 3)

(defroutine run ()
  "Speed up while a direction is held; slow down otherwise."
  (cond ((held right) (setf facing-left nil) (setf dx (min (+ dx +push+) +run-speed+)))
        ((held left) (setf facing-left t) (setf dx (max (- dx +push+) (- +run-speed+))))
        ((> dx 0) (decf dx +push+))
        ((< dx 0) (incf dx +push+)))
  (incf x dx)
  (let ((px (int x)) (py (int y)))
    (cond ((> px 247) (setf x (if (< dx 0) (ufix 0) 247) dx 0))        ; the ends of the level
          ((and (> dx 0) (or (solid-at (+ px 7) (+ py 2)) (solid-at (+ px 7) (+ py 14))))
           (setf x (ufix (- (logand (+ px 7) #xF8) 8)) dx 0))
          ((and (< dx 0) (or (solid-at px (+ py 2)) (solid-at px (+ py 14))))
           (setf x (ufix (+ (logand px #xF8) 8)) dx 0)))))

(defroutine jump ()
  ;; a press of A counts for six frames, and the edge of a platform lasts six frames longer than it looks
  (cond ((pressed a) (setf wish 6)) ((> wish 0) (decf wish)))
  (cond (on-ground (setf grace 6)) ((> grace 0) (decf grace)))
  (when (and (> wish 0) (> grace 0))
    (setf dy +jump+ wish 0 grace 0)
    (play-tone 520 2))
  ;; letting go early makes a low jump
  (when (and (< dy -1) (not (held a))) (setf dy -1)))

(defroutine rise-and-fall ()
  (setf dy (min (+ dy +gravity+) +top-fall+))
  (incf y dy)
  (setf on-ground nil)
  (when (> y 200) (setf y 0 dy 0))              ; above the top of the screen Y wraps round
  (let ((left (+ (int x) 1)) (right (+ (int x) 6)))
    (if (>= dy 0)
        (let ((feet (+ (int y) 16)))
          (when (or (solid-at left feet) (solid-at right feet))
            (setf y (ufix (- (logand feet #xF8) 16)) dy 0 on-ground t)))
        (when (or (solid-at left (int y)) (solid-at right (int y)))
          (setf y (ufix (+ (logand (int y) #xF8) 8)) dy 0)))))

(defroutine touch-tiles ()
  "What the middle of the hero, head and feet, touches."
  (let ((px (+ (int x) 4)))
    (dotimes (i 2)
      (let* ((py (+ (int y) (if (= i 0) 5 12))) (tile (tile-at px py)))
        (cond ((= tile coin-tile)
               (setf (aref tiles (ash py -3) (ash px -3)) 0)
               (set-tile (ash px -3) (ash py -3) 0)
               (incf coins)
               (draw-status)
               (play-tone 1318 2))
              ((= tile spike-tile) (setf dead t))
              ((or (= tile flag-tile) (= tile pole-tile)) (setf won t))))))
  (when (> y 134) (setf dead t)))

;;; ---- the walkers ----------------------------------------------------------------------------------------------------------------

(defroutine move-walkers ()
  (do-pool (i walker)
    (incf (walker-x i) (walker-dx i))
    (let* ((px (int (walker-x i))) (py (walker-y i)) (front (if (> (walker-dx i) 0) (+ px 7) px)))
      ;; turn round at a wall and at an edge
      (when (or (solid-at front (+ py 4)) (not (solid-at front (+ py 8))))
        (setf (walker-dx i) (- (walker-dx i))))
      (when (and (< (+ (- (int x) px) 6) 13) (> (+ (int y) 15) py) (< (int y) (+ py 6)))
        (if (and (> dy 0) (< (+ (int y) 10) py))
            (progn (despawn walker i) (setf dy -2) (play-noise #x33 2))         ; landed on it
            (setf dead t))))))

;;; ---- drawing --------------------------------------------------------------------------------------------------------------------

(defroutine draw-status ()
  (set-byte #x9C06 (+ 48 (truncate coins 10)))
  (set-byte #x9C07 (+ 48 (rem coins 10)))
  (set-byte #x9C12 (+ 48 lives)))

(defroutine draw-everything ()
  (let ((px (int x)) (flags (if facing-left +flip-x+ 0)))
    (setf camera (cond ((< px 76) 0) ((> px 172) 96) (t (- px 76))))
    (setf scroll-x camera)
    (put-sprite 0 (- px camera) (int y) hero-tiles flags)
    ;; the legs swap while running
    (put-sprite 1 (- px camera) (+ (int y) 8) (+ hero-tiles 1)
                (if (and on-ground (/= dx 0) (logtest clock 4)) (logxor flags +flip-x+) flags))
    (dotimes (i 2)
      (let ((sx (- (int (walker-x i)) camera)))
        (if (and (walker-active i) (>= (int (walker-x i)) camera) (< sx 160))
            (put-sprite (+ i 2) sx (walker-y i) walker-tile)
            (hide-sprite (+ i 2)))))))

;;; ---- the game -------------------------------------------------------------------------------------------------------------------

(defroutine status-text ((x u8) (text u16))
  (while (/= (peek text) 0) (set-byte (+ #x9C00 (u16 x)) (peek text)) (incf x) (incf text)))

(defroutine wait-for-start ()
  (loop (wait-frame) (when (pressed start) (return))))

(defroutine load-level ()
  (screen-off)
  (dotimes (r +rows+) (dotimes (c +columns+) (setf (aref tiles r c) (aref level r c)) (set-tile c r (aref level r c))))
  (dotimes (i 20) (set-byte (+ #x9C00 (u16 i)) 0))
  (status-text 0 "Coins") (status-text 12 "Lives")
  (setf coins 0 rwx 7 rwy 136 rlcdc (logior rlcdc #x60))
  (draw-status)
  (screen-on))

(defroutine start-hero ()
  (setf x 8 y 100 dx 0 dy 0 dead nil won nil grace 0 wish 0 facing-left nil)
  (despawn walker 0) (despawn walker 1)
  (spawn walker :x 100 :y 80 :dx 0.25)
  (spawn walker :x 184 :y 112 :dx 0.5))

(defroutine play-life ()
  (start-hero)
  (while (not (or dead won))
    (wait-frame)
    (incf clock)
    (run)
    (jump)
    (rise-and-fall)
    (touch-tiles)
    (move-walkers)
    (draw-everything)))

(defroutine play ()
  (setf lives 3)
  (load-level)
  (loop
    (play-life)
    (when won (return))
    (decf lives)
    (draw-status)
    (play-noise #x55 4)
    (dotimes (i 40) (wait-frame))
    (when (= lives 0) (return))))

(defroutine main ()
  (print-at 7 6 "Hopper")
  (print-at 4 10 "Press START")
  (loop
    (wait-for-start)
    (play)
    (hide-sprites)
    (setf scroll-x 0)
    (hide-window)
    (clear-screen)
    (cond ((not won) (print-at 5 7 "Game over"))
          ((= coins +coins+) (print-at 3 7 "Every coin! Wow"))
          (t (print-at 6 7 "Well done")))
    (print-at 4 10 "Press START")))

(defroutine hide-window () (setf rlcdc (logand rlcdc #xDF)))
