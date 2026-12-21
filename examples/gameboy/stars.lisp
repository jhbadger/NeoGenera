;;;; stars.lisp -- Star Catcher, step 6: a night sky, a rising challenge and a best score.

(in-package :gb-user)

(defgame stars :title "STARS")

(deftiles basket                        ; 16 pixels wide, so two tiles
  "##............##"
  "#+#..........#+#"
  "#++##########++#"
  "#+-+-+-+-+-+-++#"
  ".#+-+-+-+-+-++#."
  ".#++-+-+-+-+-+#."
  "..#++++++++++#.."
  "...##########...")
(deftiles star-tile
  "...##..."
  "...##..."
  "########"
  ".######."
  "..####.."
  ".######."
  ".##..##."
  "##....##")

;; The sky: three kinds of tile, mostly empty, the same every time the game is built.
(deftiles sky-dot "........" "........" "..-....." "........" "........" "......-." "........" "........")
(deftiles sky-twinkle "........" "...-...." "..-+-..." "...-...." "........" "........" "........" "........")
(deftiles hill
  "........" "........" "........" "...##..." "..####.." ".######." "########" "########")
(defdata sky (array u8 15 20)
  (let ((seed 7))
    (loop for i below 300
          collect (progn (setq seed (mod (+ (* seed 75) 74) 65537))
                         (case (mod (ash seed -4) 12) (0 (game-constant 'sky-dot)) (1 (game-constant 'sky-twinkle)) (t 0))))))

(defconst +basket-y+ 128)
(defram basket-x u8 72)

(defpool star 6 (x u8) (y ufix) (speed ufix))
(defram next-star u8)                   ; frames until the next one falls
(defram score u16)
(defram lives u8)
(defram best u16)                       ; kept until the console is switched off

(defroutine move-basket ()
  (when (and (held left) (> basket-x 0)) (decf basket-x 2))
  (when (and (held right) (< basket-x 144)) (incf basket-x 2)))

(defroutine draw-basket ()
  (put-sprite 0 basket-x +basket-y+ basket)
  (put-sprite 1 (+ basket-x 8) +basket-y+ (+ basket 1)))

(defroutine caught ((x u8) (y u8)) (:returns bool)
  "Does a star at X, Y touch the basket?"
  (and (>= y (- +basket-y+ 6)) (< y (+ +basket-y+ 4))
       (< (- (+ x 7) basket-x) 23)))

(defroutine level () (:returns u8)
  "0 to 7: one more for every eight stars caught."
  (min 7 (u8 (min 255 (floor score 8)))))

(defdata speeds ufix '(0 0.125 0.25 0.375 0.5 0.625 0.75 0.875))
(defroutine level-speed () (:returns ufix) (aref speeds (level)))

(defroutine drop-stars ()
  "Let a new star fall when its time has come."
  (if (> next-star 0)
      (decf next-star)
      (progn
        (spawn star :x (random-below 152) :y 8 :speed (+ 0.75 (level-speed) (ufix (random-below 2))))
        (setf next-star (- 50 (* 4 (level)))))))

(defroutine draw-status ()
  (print-number 7 0 score 4)
  (print-number 18 0 (u16 lives) 1))

(defroutine move-stars ()
  (do-pool (i star)
    (incf (star-y i) (star-speed i))
    (cond ((caught (star-x i) (int (star-y i)))
           (incf score)
           (draw-status)
           (play-tone 1047 2)
           (despawn star i))
          ((> (star-y i) 144)
           (decf lives)
           (draw-status)
           (play-noise #x55 2)
           (despawn star i)))))

(defroutine draw-stars ()
  (dotimes (i 6)
    (if (star-active i)
        (put-sprite (+ i 2) (star-x i) (int (star-y i)) star-tile)
        (hide-sprite (+ i 2)))))

(defroutine wait-for-start ()
  (loop
    (wait-frame)
    (when (pressed start) (return))))

(defroutine play ()
  (screen-off)
  (clear-screen)
  (draw-map sky 0 2)
  (fill-tiles 0 17 20 1 hill)
  (screen-on)
  (print-at 1 0 "Score") (print-at 12 0 "Lives")
  (setf score 0 lives 5 next-star 30 basket-x 72)
  (dotimes (i 6) (despawn star i))
  (draw-status)
  (while (> lives 0)
    (wait-frame)
    (move-basket)
    (drop-stars)
    (move-stars)
    (draw-basket)
    (draw-stars)))

(defroutine main ()
  (print-at 4 6 "Star Catcher")
  (print-at 4 10 "Press START")
  (loop
    (wait-for-start)
    (play)
    (hide-sprites)
    (when (> score best) (setf best score))
    (print-at 5 12 "Best") (print-number 10 12 best 4)
    (print-at 5 8 "Game over")
    (print-at 4 10 "Press START")))
