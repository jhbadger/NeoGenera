;;;; bricks.lisp -- a complete Game Boy game in the Game Boy Tool Kit's Lisp: knock out the bricks with the ball.
;;;; Left and right move the paddle, A serves the ball, START begins a game.
;;;;
;;;;   (load "examples/gameboy/bricks.lisp")  (gb:write-rom "bricks.gb")
;;;;
;;;; See `:doc gameboy-manual`.

(in-package :gb-user)

(defgame bricks :title "BRICKS")

;;; ---- pictures: the four shades are . - + # -------------------------------------------------------------------------------

(deftiles ball
  "........"
  "..####.."
  ".#++++#."
  ".#+--+#."
  ".#+--+#."
  ".#++++#."
  "..####.."
  "........")
(deftiles paddle                        ; three tiles
  "..######################"
  ".#++++++++++++++++++++++"
  "#+----------------------"
  "#+++++++++++++++++++++++"
  ".#++++++++++++++++++++++"
  "..######################"
  "........................"
  "........................")
(deftiles brick                         ; two tiles for each of two kinds of brick
  "################"
  "#-------------+#"
  "#-------------+#"
  "#-------------+#"
  "#-------------+#"
  "#-------------+#"
  "#++++++++++++++#"
  "################")
(deftiles dark-brick
  "################"
  "#+++++++++++++##"
  "#+++++++++++++##"
  "#+++++++++++++##"
  "#+++++++++++++##"
  "#+++++++++++++##"
  "################"
  "################")
(deftiles line "........" "........" "........" "........" "........" "........" "########" "........")

;;; ---- the state of the game -----------------------------------------------------------------------------------------------

(defconst +rows+ 4)
(defconst +columns+ 10)
(defconst +top+ 3)                      ; the row of tiles the bricks start at
(defconst +paddle-y+ 132)

(defram bricks (array bool +rows+ +columns+))
(defram bricks-left u8)
(defram paddle-x u8 68)
(defram x ufix) (defram y ufix)         ; the ball: 8.8 fixed point, so it can move by fractions of a pixel
(defram dx fix) (defram dy fix)
(defram moving bool)
(defram score u16)
(defram lives u8)

;; The sideways speed for each place the ball can hit the paddle, computed while the game is built.
(defdata bounce fix (loop for i below 32 collect (* 1.7 (sin (* (- i 15.5) (/ 3.14159 48))))))

;;; ---- drawing -------------------------------------------------------------------------------------------------------------

(defroutine draw-brick ((row u8) (column u8))
  (let ((tx (* column 2)) (ty (+ row +top+)) (tile (if (< row 2) dark-brick brick)))
    (if (aref bricks row column)
        (progn (set-tile tx ty tile) (set-tile (+ tx 1) ty (+ tile 1)))
        (progn (set-tile tx ty 0) (set-tile (+ tx 1) ty 0)))))

(defroutine draw-score ()
  (print-number 6 0 score 4)
  (print-number 19 0 (u16 lives) 1))

(defroutine draw-sprites ()
  (put-sprite 0 (int x) (int y) ball)
  (put-sprite 1 paddle-x +paddle-y+ paddle)
  (put-sprite 2 (+ paddle-x 8) +paddle-y+ (+ paddle 1))
  (put-sprite 3 (+ paddle-x 16) +paddle-y+ paddle +flip-x+))

;;; ---- playing -------------------------------------------------------------------------------------------------------------

(defroutine new-wall ()
  (dotimes (row +rows+) (dotimes (column +columns+) (setf (aref bricks row column) t) (draw-brick row column)))
  (setf bricks-left (* +rows+ +columns+)))

(defroutine new-game ()
  (screen-off)
  (fill-tiles 0 0 20 18 0)
  (fill-tiles 0 1 20 1 line)
  (print-at 0 0 "Score") (print-at 13 0 "Balls")
  (setf score 0 lives 3 moving nil paddle-x 68)
  (new-wall)
  (draw-score)
  (screen-on))

(defroutine move-paddle ()
  (when (and (held left) (> paddle-x 0)) (decf paddle-x 2))
  (when (and (held right) (< paddle-x 136)) (incf paddle-x 2)))

(defroutine hit-brick () (:returns bool)
  "Knock out the brick at the middle of the ball, if there is one."
  (let ((row (- (ash (+ (int y) 4) -3) +top+)) (column (ash (+ (int x) 4) -4)))   ; above the wall ROW wraps round to a large number
    (if (and (< row +rows+) (< column +columns+) (aref bricks row column))
        (progn
          (setf (aref bricks row column) nil)
          (draw-brick row column)
          (incf score (if (< row 2) 5 1))
          (decf bricks-left)
          (draw-score)
          (play-tone 880 1)
          t)
        nil)))

(defroutine move-ball ()
  (incf x dx)
  (cond ((or (> x 200) (< x 1)) (setf x 1 dx (abs dx)) (play-tone 330 1))         ; past the left edge X wraps round
        ((> x 151) (setf x 151 dx (- (abs dx))) (play-tone 330 1)))
  (when (hit-brick) (setf dx (- dx)))
  (incf y dy)
  (when (< y 14) (setf y 14 dy (abs dy)) (play-tone 330 1))
  (when (hit-brick) (setf dy (- dy)))
  (when (and (> dy 0) (>= y (- +paddle-y+ 7)) (< y +paddle-y+))
    (let ((place (- (+ (int x) 8) paddle-x)))           ; 0 to 31 when the ball touches the paddle
      (when (< place 32)
        (setf dy (- (abs dy)) dx (aref bounce place) y (- +paddle-y+ 7))
        (play-tone 440 1))))
  (when (> y 150)
    (setf moving nil)
    (decf lives)
    (draw-score)
    (play-noise #x55 3)))

(defroutine serve ()
  (setf x (ufix (+ paddle-x 8)) y (- +paddle-y+ 7))
  (when (pressed a)
    (setf moving t dy -1.5 dx (aref bounce (+ 8 (random-below 16))))))

(defroutine play ()
  (new-game)
  (while (> lives 0)
    (wait-frame)
    (move-paddle)
    (if moving (move-ball) (serve))
    (when (= bricks-left 0) (setf moving nil) (new-wall))
    (draw-sprites)))

(defroutine main ()
  (print-at 7 6 "Bricks")
  (print-at 4 10 "Press START")
  (loop
    (wait-frame)
    (when (pressed start)
      (play)
      (hide-sprites)
      (print-at 5 9 "Game over")
      (print-at 4 11 "Press START"))))
