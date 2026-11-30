;;; Life, stage 2: a graphic display.  Load life-1-basic.lisp first; this file redefines DISPLAY-GAME-BOARD.
;;; Compile just that definition (C-c C-c in the editor) and the next game uses it.

(defparameter *cell-size* 6
  "Pixels per cell side.")

(defun draw-game-board (&optional (board *game-board*))
  "Return an image of BOARD: live cells are dark squares on a light ground."
  (let* ((side (* *cell-size* *number-cells-on-axis*))
         (image (make-image side side (rgb 245 245 235))))
    (do-over-board (x y)
      (when (= 1 (aref board x y))
        (image-fill-rect image
                         (* (- x 1) *cell-size*) (* (- y 1) *cell-size*)
                         (- *cell-size* 1) (- *cell-size* 1)
                         (rgb 30 60 120))))
    image))

(defun display-game-board ()
  (format t "~&Generation ~D~%" *generation*)
  (draw-image (draw-game-board)))
