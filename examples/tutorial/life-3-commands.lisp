;;; Life, stage 3: a command interface.  Load life-1-basic.lisp (and optionally life-2-graphics.lisp) first.
;;; After loading, type   :Play Life 3   (or  :pl l 3 )  at the Listener.

(define-command (play-life :documentation "Play the game of Life for some generations")
    ((generations (integer 1 *) :prompt "Number of generations" :default 3))
  (play-life-game generations))

(define-command (step-life :documentation "Calculate and show more generations of the current game")
    ((generations (integer 1 *) :prompt "Number of generations" :default 1))
  (step-generation generations))

(define-command (show-life :documentation "Show the current Life board again") ()
  (display-game-board))
