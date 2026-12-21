;;;; step1.lisp -- Star Catcher, step 1: words on the screen.

(in-package :gb-user)

(defgame stars :title "STARS")

(defroutine main ()
  (print-at 4 8 "Star Catcher")
  (loop (wait-frame)))
