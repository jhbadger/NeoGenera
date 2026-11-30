;;; Life, stage 1: the game of Life as plain Common Lisp, printed as text.
;;; This is the program of the Program Development Tutorial (docs/manual/program-development-tutorial.md).

;;; Both *game-board* and *next-game-board* are 2-d arrays that store the state of the Life game board.  They both
;;; have an outer border of dead cells, which makes it convenient to count live neighbours.  The inner part holds
;;; cells that are dead or alive.  A live cell has the value 1; a dead cell has the value 0.

;;; This variable controls the size of the Life game board.
(defvar *number-cells-on-axis* 30
  "Number of cells on each axis of the game board.")

(defun make-game-board ()
  (make-array (list (+ 2 *number-cells-on-axis*)
                    (+ 2 *number-cells-on-axis*))
              :initial-element 0))                    ; all dead cells to start

;;; *game-board* stores the current state of the Life game board.
(defvar *game-board* (make-game-board))

;;; *next-game-board* stores the upcoming state of the Life game board.
(defvar *next-game-board* (make-game-board))

;;; How many generations have been calculated since the board was initialized.
(defvar *generation* 0)

(defmacro do-over-board ((x y) &body body)
  "Run BODY with X and Y bound to the coordinates of every cell of the inner board."
  `(do ((,y 1 (+ 1 ,y)))
       ((> ,y *number-cells-on-axis*))
     (do ((,x 1 (+ 1 ,x)))
         ((> ,x *number-cells-on-axis*))
       ,@body)))

(defun initialize-board-with-cells (board)
  "Initialize the inner part of the array with cells.
Cells are randomly chosen to be alive or dead."
  (do-over-board (x y)
    (setf (aref board x y)
          (random 2))))

(defun display-game-board ()
  (format t "~&Generation ~D~%" *generation*)
  (do-over-board (x y)
    (when (= x 1) (terpri))
    (let ((cell-status (aref *game-board* x y)))
      (cond ((= 0 cell-status) (format t " "))
            ((= 1 cell-status) (format t "X"))
            (t (error "Unrecognized cell status.")))))
  (terpri))

(defun play-life-game (&optional (generations 3))
  (setq *generation* 0)
  (initialize-board-with-cells *game-board*)
  (display-game-board)                                ; display the 0th generation
  (step-generation generations))

(defun step-generation (&optional (generations 1))
  (do ((i 0 (+ i 1)))
      ((= i generations))
    (calculate-next-board)
    (setq *generation* (+ *generation* 1))
    (display-game-board)))

(defun calculate-next-board ()
  (do-over-board (x y)
    ;; For each cell, count the number of live neighbours, and apply the Life rules to see whether the cell
    ;; should live or die in the next generation.
    (let* ((live-neighbors
             (+ (aref *game-board* x (1- y))
                (aref *game-board* x (1+ y))
                (aref *game-board* (1- x) y)
                (aref *game-board* (1+ x) y)
                (aref *game-board* (1- x) (1- y))
                (aref *game-board* (1- x) (1+ y))
                (aref *game-board* (1+ x) (1- y))
                (aref *game-board* (1+ x) (1+ y))))
           (next-status
             (cond ((= 0 (aref *game-board* x y))     ; dead cell
                    (if (= live-neighbors 3) 1 0))
                   (t                                 ; live cell
                    (if (or (= live-neighbors 2)
                            (= live-neighbors 3))
                        1 0)))))
      (setf (aref *next-game-board* x y) next-status)))
  ;; Switch the next and current boards.
  (rotatef *game-board* *next-game-board*))
