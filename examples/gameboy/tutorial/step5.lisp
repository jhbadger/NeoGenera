;;;; step5.lisp -- Star Catcher, step 5: a title, lives, sound, and an end.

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

(defconst +basket-y+ 128)
(defram basket-x u8 72)

(defpool star 6 (x u8) (y ufix) (speed ufix))
(defram next-star u8)                   ; frames until the next one falls
(defram score u16)
(defram lives u8)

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

(defroutine drop-stars ()
  "Let a new star fall when its time has come."
  (if (> next-star 0)
      (decf next-star)
      (progn
        (spawn star :x (random-below 152) :y 8 :speed (+ 0.75 (ufix (random-below 2))))
        (setf next-star 45))))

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
  (clear-screen)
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
    (print-at 5 8 "Game over")
    (print-at 4 10 "Press START")))
