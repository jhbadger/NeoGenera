;;;; step2.lisp -- Star Catcher, step 2: a basket that moves.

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

(defconst +basket-y+ 128)
(defram basket-x u8 72)

(defroutine move-basket ()
  (when (and (held left) (> basket-x 0)) (decf basket-x 2))
  (when (and (held right) (< basket-x 144)) (incf basket-x 2)))

(defroutine draw-basket ()
  (put-sprite 0 basket-x +basket-y+ basket)
  (put-sprite 1 (+ basket-x 8) +basket-y+ (+ basket 1)))

(defroutine main ()
  (loop
    (wait-frame)
    (move-basket)
    (draw-basket)))
