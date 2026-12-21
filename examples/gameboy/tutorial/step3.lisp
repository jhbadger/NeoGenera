;;;; step3.lisp -- Star Catcher, step 3: one falling star, and a score for catching it.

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
(deftiles star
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

(defram star-x u8)
(defram star-y ufix)
(defram score u16)

(defroutine move-basket ()
  (when (and (held left) (> basket-x 0)) (decf basket-x 2))
  (when (and (held right) (< basket-x 144)) (incf basket-x 2)))

(defroutine draw-basket ()
  (put-sprite 0 basket-x +basket-y+ basket)
  (put-sprite 1 (+ basket-x 8) +basket-y+ (+ basket 1)))

(defroutine new-star ()
  (setf star-x (random-below 152) star-y 8))

(defroutine caught ((x u8) (y u8)) (:returns bool)
  "Does a star at X, Y touch the basket?"
  (and (>= y (- +basket-y+ 6)) (< y (+ +basket-y+ 4))
       (< (- (+ x 7) basket-x) 23)))

(defroutine move-star ()
  (incf star-y 1.25)
  (cond ((caught star-x (int star-y))
         (incf score)
         (print-number 7 0 score 4)
         (new-star))
        ((> star-y 144) (new-star)))
  (put-sprite 2 star-x (int star-y) star))

(defroutine main ()
  (print-at 1 0 "Score 0000")
  (new-star)
  (loop
    (wait-frame)
    (move-basket)
    (draw-basket)
    (move-star)))
