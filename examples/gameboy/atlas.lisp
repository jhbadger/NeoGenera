;;;; atlas.lisp -- Atlas: eight worlds to walk through, in a 128 KB cartridge that remembers where you were.
;;;;
;;;; Write the ROM with (gb:write-rom "atlas.gb").  The arrows walk; a doorway leads to the next world; START saves, and so does each
;;;; doorway.  SELECT and START together, when the game starts, forget the saved game.
;;;;
;;;; Each world is a map of 120 by 102 tiles, 12 KB, computed by Lisp while the game is built.  They do not fit in 32 KB, so the Tool Kit
;;;; moves them to other banks of the ROM; nothing in the game has to know.  See "Larger cartridges" in :doc gameboy-manual.

(in-package :gb-user)

(defgame atlas :title "ATLAS" :size 128)

(defconst +columns+ 120)                        ; six screens
(defconst +rows+ 102)                           ; six screens of 17 rows; the last row of the screen is for words

;;; ---- pictures --------------------------------------------------------------------------------------------------------------------------
;;; The walker is always there.  Ground, wall and door come from the set of the world one is in; both sets use the same three numbers.

(deftiles walker
  "..####.."
  ".#++++#."
  ".#.++.#."
  "..####.."
  ".#+##+#."
  ".#+##+#."
  "..####.."
  ".##..##.")

(deftiles meadow-tiles (:set meadow)
  "................-+-..-+-.######."
  "......-.........+#+--+#+#++++++#"
  ".-.............-#+##+#+##+....+#"
  "..-.............+##++##.#+....+#"
  "................-#+--+#-#+....+#"
  "....-..........--+##+#+-#+..#.+#"
  "...-............-.##.#-.#+....+#"
  "..................##.#..#+....+#")

(deftiles cave-tiles (:set cave)
  "--------------------+###.######."
  "-------.--------#+++##########+#"
  "--+--------------##+++##+#....##"
  "----------------+##+####.#....##"
  "----------------+++##+++##....##"
  "-----+----------####+##+##....##"
  "--------------.-##+++#######..##"
  "----------------+##+####.#....##")

(defconst +ground+ (game-constant 'meadow-tiles))
(defconst +plain+ (+ (game-constant '+ground+) 1))
(defconst +wall+ (+ (game-constant '+ground+) 2))
(defconst +door+ (+ (game-constant '+ground+) 3))

;;; ---- the worlds ------------------------------------------------------------------------------------------------------------------------

(defun hash (x y world)
  "A number below 100 that looks random, always the same one for the same place."
  (let ((n (+ (* x 7919) (* y 104729) (* world 1299709) 17)))
    (dotimes (i 3) (setq n (logand (* (logxor n (ash n -13)) 1274126177) #xFFFFFFFF)))
    (mod (ash n -8) 100)))

(defun world-tile (x y world)
  "Walls around the world and scattered over it, but never on the paths; one door."
  (cond ((and (= x 110) (= y 94)) (game-constant '+door+))
        ((or (= x 0) (= y 0) (= x 119) (= y 101)) (game-constant '+wall+))
        ((or (= (mod x 10) 5) (= (mod y 9) 4)) (game-constant '+plain+))         ; paths, everywhere within reach of each other
        ((< (hash x y world) (+ 20 (* 5 world))) (game-constant '+wall+))
        (t (game-constant '+ground+))))

(defun world-map (world)
  (loop for y below 102 append (loop for x below 120 collect (world-tile x y world))))

(defdata world-0 (array u8 +rows+ +columns+) (world-map 0))
(defdata world-1 (array u8 +rows+ +columns+) (world-map 1))
(defdata world-2 (array u8 +rows+ +columns+) (world-map 2))
(defdata world-3 (array u8 +rows+ +columns+) (world-map 3))
(defdata world-4 (array u8 +rows+ +columns+) (world-map 4))
(defdata world-5 (array u8 +rows+ +columns+) (world-map 5))
(defdata world-6 (array u8 +rows+ +columns+) (world-map 6))
(defdata world-7 (array u8 +rows+ +columns+) (world-map 7))

(deftexts world-names
  "THE GREEN MEADOWS"
  "THE UPPER CAVES"
  "THE FAR HILLS"
  "THE DEEP CAVES"
  "THE WINDY PLAINS"
  "THE CRYSTAL CAVES"
  "THE LAST GARDEN"
  "THE BOTTOM")

;;; ---- what is saved ---------------------------------------------------------------------------------------------------------------------

(defsave world u8 0)
(defsave hero-x u8 5)
(defsave hero-y u8 4)
(defsave steps u16)

(defram screen-x u8)                            ; the column and row at the top left of the screen
(defram screen-y u8)

(defroutine tile-at ((x u8) (y u8)) (:returns u8)
  (case world
    (0 (aref world-0 y x))
    (1 (aref world-1 y x))
    (2 (aref world-2 y x))
    (3 (aref world-3 y x))
    (4 (aref world-4 y x))
    (5 (aref world-5 y x))
    (6 (aref world-6 y x))
    (t (aref world-7 y x))))

;;; ---- the game --------------------------------------------------------------------------------------------------------------------------

(defroutine find-screen ()
  (setf screen-x (* (truncate hero-x 20) 20)
        screen-y (* (truncate hero-y 17) 17)))

(defroutine show-steps () (print-number 15 17 steps 5))

(defroutine show-screen ()
  "The part of the world the walker is in."
  (screen-off)
  (dotimes (y 17)
    (dotimes (x 20) (set-tile x y (tile-at (+ screen-x x) (+ screen-y y)))))
  (screen-on))

(defroutine show-world ()
  (hide-sprites)
  (screen-off)
  (if (logtest world 1) (load-tiles cave) (load-tiles meadow))
  (fill-tiles 0 17 20 1 32)
  (print-text 0 17 world-names world)
  (screen-on)
  (find-screen)
  (show-screen))

(defroutine show-walker () (put-sprite 0 (* (- hero-x screen-x) 8) (* (- hero-y screen-y) 8) walker))

(defroutine walk-to ((x u8) (y u8))
  (let ((tile (tile-at x y)) (old-x screen-x) (old-y screen-y))
    (when (/= tile +wall+)
      (setf hero-x x hero-y y)
      (incf steps)
      (cond ((= tile +door+)
             (setf world (logand (+ world 1) 7) hero-x 5 hero-y 4)
             (save-game)
             (play-tone 880 4)
             (show-world))
            (t (find-screen)
               (when (or (/= screen-x old-x) (/= screen-y old-y)) (show-screen)))))))

(defroutine main ()
  (wait-frame)
  (when (and (held :start) (held :select)) (erase-save))
  (when (load-game) (play-tone 660 3))
  (show-world)
  (let ((wait 0) (shown 0))
    (loop
      (wait-frame)
      (show-walker)
      (when (> wait 0) (decf wait))
      (when (= wait 0)
        (cond ((held :left) (walk-to (- hero-x 1) hero-y) (setf wait 5))
              ((held :right) (walk-to (+ hero-x 1) hero-y) (setf wait 5))
              ((held :up) (walk-to hero-x (- hero-y 1)) (setf wait 5))
              ((held :down) (walk-to hero-x (+ hero-y 1)) (setf wait 5))))
      (when (pressed :start)
        (save-game)
        (play-tone 440 4)
        (fill-tiles 0 17 20 1 32)
        (print-at 0 17 "SAVED")
        (show-steps)
        (setf shown 90))
      (when (> shown 0)
        (decf shown)
        (when (= shown 0) (fill-tiles 0 17 20 1 32) (print-text 0 17 world-names world))))))
